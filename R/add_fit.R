#' Add predicted values with standard errors to a data.frame
#'
#' In order to obtain predictions from a regression model, you need to first
#' create a data.frame with combinations of values of the variables in the
#' model, feed it to some function for prediction (e.g., predict.gam), and add
#' upper and lower boundaries for confidence intervals yourself. This function
#' takes such a data.frame (i.e., "ndat") and add predicted values and standard
#' errors based on the model provided through "mdl". "ndat" can be created by
#' gamutil::to_ndat.
#'
#' @param ndat A data.frame, which should already contain combinations of
#' values of the predictors in the model.
#' @param mdl A GAM object, from which predicted values are taken.
#' @param terms A character string, which specifies which terms in the model
#' you would like to use to obtain predicted values.
#' @param cond A list, whose names are variable names and whose values are
#' their corresponding values.
#' @param terms.size A character of length 1, which is "min" (default),
#' "medium", or "max". "min" selects only one term that exactly contains the
#' variables specified by "terms" and "cond" (i.e. the target variables) with
#' no other variable. Therefore, it corresponds to a partial effect by the
#' term, as produced by mgcv::plot.gam or itsadug::pvisgam. "medium" selects
#' the terms that contain at least one of the target variables but no other.
#' This option is useful to see the sum of partial effects, e.g. s(x0) + s(x1)
#' + ti(x0,x1). "max" selects all the terms that contain at least one of the
#' target variables even if the term has other variables than given by "terms"
#' and "cond". For example, terms=c(x0,x1) and cond=list(fac='a') with
#' terms.size='max' also selects ti(x0,x2,by=fac), which contains "x2" that are
#' not specified by either "terms" or "cond", in addition to s(x0,by=fac),
#' s(x1,by=fac), ti(x0,x1,by=fac), and so on.
#' @param ci.mult A numeric to multiply standard errors.
#' @param verbose Logical. With this argument TRUE, it is printed out which
#' terms are selected to calculate predicted values and some explanations will
#' be printed when an error occurs.
#' @param include.parametric Logical. With TRUE (default), parametric terms
#' (e.g., main effects like \code{x} or \code{:}-interactions like \code{fac:x})
#' are eligible for inclusion in the partial effect, just like smooth terms.
#' With FALSE, only smooth terms are kept. This is useful for visualizing the
#' smooth-only contribution in models that mix parametric and smooth
#' predictors.
#' @param joint.se Logical. With FALSE (default), the standard error reported
#' for the summed partial effect is the square root of the sum of per-term
#' variances returned by \code{predict.gam(type='terms')}, which assumes the
#' selected terms are independent. With TRUE, the joint standard error is
#' computed via the lpmatrix and full \code{vcov(mdl)}, accounting for
#' cross-term covariances. This is the statistically correct SE when the
#' selected terms are correlated (e.g., when a parametric main effect and a
#' \code{:}-interaction are summed). The fit is unchanged. Has no effect
#' when \code{terms} is \code{NULL}.
#' @return The data.frame provided through "ndat" with additional columns for
#' predicted values (i.e., fit) and upper and lower confidence interval
#' boundaries (i.e., upr and lwr).
#' @author Motoki Saito, \email{motoki.saito@uni-oldenburg.de}
#' @keywords utilities
#' @examples
#' \donttest{
#' library(mgcv)
#' set.seed(534)
#' dat <- gamSim(eg=6, verbose=FALSE)
#' model <- gam(y ~ s(x0) + s(x1) + s(x2) + s(x3)
#'                + ti(x0,x1) + ti(x0,x2) + ti(x0,x3)
#'                + ti(x1,x2) + ti(x1,x3) + ti(x2,x3), data=dat)
#' target_to_vary <- c('x0','x1')
#' ndat <- mdl_to_ndat(mdl=model, target=target_to_vary, len=4, method=median)
#' terms_to_predict <- target_to_vary
#' # Prediction of the summed effect by all the terms:
#' ndat1 <- add_fit(ndat, model, verbose=TRUE)
#' # Partial effect of ti(x0, x1):
#' ndat2 <- add_fit(ndat, model, terms=terms_to_predict, terms.size="min",
#'                  verbose=TRUE)
#' # Sum of subordinate partial effects (i.e., s(x0), s(x1), ti(x0,x1)):
#' ndat3 <- add_fit(ndat, model, terms=terms_to_predict, terms.size="medium",
#'                  verbose=TRUE)
#' # Sum of all the pertinent partial effects (i.e., s(x0), s(x1), ti(x0,x1),
#' # ti(x0,x2), ti(x0,x3), ti(x1,x2), ti(x1,x3)):
#' ndat4 <- add_fit(ndat, model, terms=terms_to_predict, terms.size="max",
#'                  verbose=TRUE)
#' }
#' @importFrom mgcv predict.gam
#' @importFrom stats qnorm coef vcov model.matrix
#' @export
add_fit <- function (ndat, mdl, terms=NULL, cond=list(), terms.size='min',
		     ci.mult=qnorm(0.975), verbose=FALSE,
		     include.parametric=TRUE, joint.se=FALSE) {
	if (is.null(terms)) {
		if (verbose) {
			cat('Selected: All (summed effect).\n')
		}
		pred <- predict.gam(mdl, newdata=ndat, se.fit=TRUE)
		ndat$fit <- pred$fit
		ndat$se  <- pred$se.fit
	} else if (joint.se) {
		# Joint-SE path: identify lpmatrix columns directly via
		# mdl$pterms and mdl$smooth, then compute fit and SE from
		# the lpmatrix and full vcov so cross-term covariances
		# are accounted for. Bypasses the cols-string parsing.
		keep <- find_kept_cols(mdl, terms, cond, terms.size,
				       include.parametric = include.parametric)
		if (!any(keep)) {
			if (verbose) {
				cat('No term matched (joint.se path).\n')
			}
			stop('No term matched.')
		}
		X <- predict.gam(mdl, newdata = ndat, type = 'lpmatrix')
		X[, !keep] <- 0
		b <- coef(mdl)
		V <- vcov(mdl)
		ndat$fit <- as.numeric(X %*% b)
		ndat$se  <- sqrt(rowSums((X %*% V) * X))
		if (verbose) {
			kept_names <- colnames(X)[keep]
			cat(sprintf('Selected (joint.se):\n%s\n',
				    paste(kept_names, collapse='\n')))
		}
	} else {
		cols <- as.character(mdl$formula)[3]
		# Long formulas get line-wrapped by R's deparser, inserting
		# "\n    " inside terms (e.g., "s(x, by = f, \n    k = 3)").
		# The downstream regexes only handle plain spaces, so collapse
		# all whitespace runs to a single space before parsing.
		cols <- gsub('[[:space:]]+', ' ', cols)
		cols <- split_rhs_terms(cols)
		pos <- find.pos(cols, terms, cond, terms.size,
				include.parametric)
		if (!any(pos)) {
			if (verbose) {
				print_verbose(terms, terms.size, cols)
			}
			stop('No term matched.')
		}
		cols <- cols[pos]
		byvar <- find.by(cols)
		if ( (nchar(byvar)>0) & !(byvar%in%names(cond)) ) {
			stop('"by" must be included in "cond".')
		}
		cols <- gsub(' ','', cols)
		if (byvar!='') {
			# Rewrite "s(x,by=f,k=3)" -> "s(x,k=3):f" so the by-smooth
			# columns line up with predict.gam(type='terms')'s
			# per-level naming after expansion.
			cols <- gsub('^(.+),by=(.+?)([,\\)].*)$', '\\1\\3:\\2',
				     cols)
			# Only by-smooth columns end in ":<byvar>" after the
			# rewrite; the parametric main effect of byvar (if
			# present) keeps its bare term name and must NOT be
			# per-level expanded -- mgcv's terms matrix has only
			# one column for it (e.g. "f"), not per-level columns
			# ("fA", "fB", ...).
			by_re <- paste0(':', byvar, '$')
			cols.expand <- grep(by_re, cols, value=TRUE)
			cols.other  <- setdiff(cols, cols.expand)
			if (length(cols.expand) > 0) {
				cols.expand <- expand.grid(cols.expand,
							    cond[[byvar]])
				cols.expand <- apply(cols.expand, 1,
						     paste, collapse='')
			}
			cols <- c(cols.expand, cols.other)
		}
		cols <- remove.k(cols)
		sw   <- suppressWarnings
		pg   <- predict.gam
		pred <- sw(pg(mdl, ndat, se.fit=TRUE,
			      terms=cols, type='terms'))
		ndat$fit <- rowSums(pred$fit)
		ndat$se  <- sqrt(rowSums(pred$se.fit^2))

		if (verbose) {
			txt <- paste(cols, collapse='\n')
			cat(sprintf('Selected:\n%s\n', txt))
		}
	}
	ndat$upr <- ndat$fit + ci.mult * ndat$se
	ndat$lwr <- ndat$fit - ci.mult * ndat$se
	return(ndat)
}
find.pos <- function (cols, terms, cond, terms.size,
		      include.parametric=TRUE) {
	pos <- cols
	pos <- remove.k(pos)
	pos <- gsub(', *bs *= *"re"', '',pos)
	pos <- gsub('by *= *', '',pos)
	pos <- gsub('^[a-z]+\\((.+)\\)$', '\\1', pos)
	# Split smooth-arg lists by ", " and parametric ":"-interactions
	# by ":" so that e.g. "fac:x0" decomposes into c("fac","x0").
	pos <- strsplit(pos, split=', |:')
	tms <- c(terms, names(cond))
	if (terms.size=='max') {
		pos <- vapply(pos, pos.max, tms, FUN.VALUE=logical(1),
			      USE.NAMES=FALSE)
	} else if (terms.size=='medium') {
		pos <- vapply(pos, pos.medium, tms, FUN.VALUE=logical(1),
			      USE.NAMES=FALSE)
	} else if (terms.size=='min') {
		pos <- vapply(pos, pos.min, tms, FUN.VALUE=logical(1),
			      USE.NAMES=FALSE)
	} else {
		stop('"terms.size" must be "max", "medium", or "min".')
	}
	if (!include.parametric) {
		# Drop anything that isn't a smooth wrapper s(...)/te(...)/
		# ti(...)/t2(...). Identifies smooths off the *original* cols
		# strings (the gsubs above stripped the wrapper from `pos`).
		is.smooth <- grepl('^(s|te|ti|t2) *\\(', cols)
		pos <- pos & is.smooth
	}
	return(pos)
}
# Track parenthesis/bracket/brace depth and quote state across characters.
# Opening delimiters receive the outer depth before incrementing; closing
# delimiters receive the outer depth after decrementing, so top-level ',' in
# a smooth call has depth == 1 and top-level '+' on a formula RHS has depth == 0.
scan_char_state <- function (chars) {
	n <- length(chars)
	depths <- integer(n)
	in_q <- logical(n)
	depth <- 0L
	quote_char <- ''
	escaped <- FALSE
	for (i in seq_len(n)) {
		ch <- chars[i]
		if (nzchar(quote_char)) {
			in_q[i] <- TRUE
			depths[i] <- depth
			if (escaped) {
				escaped <- FALSE
			} else if (ch == '\\') {
				escaped <- TRUE
			} else if (ch == quote_char) {
				quote_char <- ''
			}
		} else if (ch == '"' || ch == "'") {
			quote_char <- ch
			in_q[i] <- TRUE
			depths[i] <- depth
		} else if (ch == '(' || ch == '[' || ch == '{') {
			depths[i] <- depth
			depth <- depth + 1L
		} else if (ch == ')' || ch == ']' || ch == '}') {
			depth <- depth - 1L
			depths[i] <- depth
		} else {
			depths[i] <- depth
		}
	}
	list(depth=depths, in_quote=in_q)
}
# Split a collapsed formula RHS on top-level '+' operators so '+' inside
# smooth arguments (e.g., s(x, k = kn + 1)) does not split a term.
split_rhs_terms <- function (rhs) {
	chars <- strsplit(rhs, '', fixed=TRUE)[[1]]
	n <- length(chars)
	if (n == 0L) return(character(0))
	state <- scan_char_state(chars)
	split_idx <- which(chars == '+' & state$depth == 0L &
			   !state$in_quote)
	bounds <- c(0L, split_idx, n + 1L)
	out <- character(length(bounds) - 1L)
	for (idx in seq_along(out)) {
		lo <- bounds[idx] + 1L
		hi <- bounds[idx + 1L] - 1L
		if (lo <= hi) {
			out[idx] <- trimws(paste(chars[lo:hi], collapse=''))
		}
	}
	out[nzchar(out)]
}
remove.k <- function (pos) {
	vapply(pos, remove_k_one, character(1), USE.NAMES=FALSE)
}
# Strip top-level ", k = <expr>" arguments from smooth terms regardless of
# whether <expr> is a literal integer, a variable name, or a call such as
# c(kn1, kn2).
remove_k_one <- function (s) {
	if (is.na(s) || !grepl('^(s|te|ti|t2)[[:space:]]*\\(', s)) {
		return(s)
	}
	chars <- strsplit(s, '', fixed=TRUE)[[1]]
	n <- length(chars)
	if (n == 0L) return(s)

	state <- scan_char_state(chars)
	keep <- rep(TRUE, n)
	i <- 1L
	while (i <= n) {
		if (chars[i] == ',' && state$depth[i] == 1L &&
		    !state$in_quote[i]) {
			rest <- paste(chars[i:n], collapse='')
			m <- regexpr('^,[[:space:]]*k[[:space:]]*=([^=]|$)',
				     rest)
			if (m > 0L) {
				eq_pos <- regexpr('=', rest, fixed=TRUE)
				j <- i + eq_pos
				while (j <= n) {
					if (!state$in_quote[j] &&
					    (state$depth[j] == 0L ||
					     (state$depth[j] == 1L &&
					      chars[j] == ','))) {
						break
					}
					j <- j + 1L
				}
				keep[i:(j - 1L)] <- FALSE
				i <- j
				next
			}
		}
		i <- i + 1L
	}
	paste(chars[keep], collapse='')
}
pos.max <- function (x, terms) {
	return(any(x%in%terms))
}
pos.medium <- function (x, terms) {
	return(all(x%in%terms))
}
pos.min <- function (x, terms) {
	if (length(x)!=length(terms)) {
		return(FALSE)
	} else {
		return(all(sort(x)==sort(terms)))
	}
}
# Identify the lpmatrix column indices that belong to the terms whose
# variables are fully contained in `terms` + names(`cond`), honouring
# `terms.size`. Walks mdl$pterms (parametric assign attribute) and
# mdl$smooth[[i]]$first.para/$last.para. Used by joint.se = TRUE in
# add_fit() and plot_contour() to compute the joint SE of a sum of
# partial effects via the lpmatrix instead of summing per-term SEs.
find_kept_cols <- function (mdl, terms, cond, terms.size,
			    include.parametric = TRUE,
			    include.intercept  = FALSE) {
	tms <- c(terms, names(cond))
	# Build a 1-row template lpmatrix to learn its column count.
	template <- predict.gam(mdl, newdata = mdl$model[1, , drop = FALSE],
				type = 'lpmatrix')
	keep <- logical(ncol(template))

	if (include.intercept) {
		intc <- which(colnames(template) == '(Intercept)')
		if (length(intc) > 0) keep[intc] <- TRUE
	}

	pmm <- model.matrix(mdl$pterms, mdl$model[1, , drop = FALSE])
	n_para <- ncol(pmm)
	p_lab  <- attr(mdl$pterms, 'term.labels')
	if (include.parametric && length(p_lab) > 0) {
		p_asg <- attr(pmm, 'assign')
		for (i in seq_len(n_para)) {
			ti <- p_asg[i]
			if (ti == 0L) next
			tv <- all.vars(parse(text = p_lab[ti])[[1]])
			if (length(tv) == 0) next
			sel <- switch(terms.size,
				max    = any(tv %in% tms),
				medium = all(tv %in% tms),
				min    = length(tv) == length(tms) &&
					 all(sort(tv) == sort(tms)),
				stop('"terms.size" must be "max", "medium", or "min".'))
			if (sel) keep[i] <- TRUE
		}
	}

	for (sm in mdl$smooth) {
		sv <- sm$term
		if (!is.null(sm$by) && !identical(sm$by, 'NA')) {
			sv <- c(sv, sm$by)
		}
		if (length(sv) == 0) next
		sel <- switch(terms.size,
			max    = any(sv %in% tms),
			medium = all(sv %in% tms),
			min    = length(sv) == length(tms) &&
				 all(sort(sv) == sort(tms)))
		if (sel) keep[sm$first.para:sm$last.para] <- TRUE
	}

	return(keep)
}
find.by <- function (xxx) {
	xxx <- grep('by *= *', xxx, value=TRUE)
	xxx <- gsub('^.+by *= *(.+?)[,\\)].*$', '\\1', xxx)
	xxx <- unique(xxx)
	if (length(xxx)==0) {
		xxx <- ''
	} else if (length(xxx)>1) {
		stop('Multiple "by" found.')
	}
	return(xxx)
}
print_verbose <- function (terms, terms.size, cols) {
	cat('\n###### VERBOSE ######\n')
	cat('ERROR: No term is matched.\n\n')
	cat(sprintf('terms = c(%s)\n', paste(terms, collapse=', ')))
	cat(sprintf('terms.size = %s\n', terms.size))
	cat(sprintf('Available terms:\n--> %s\n', paste(cols, collapse=', ')))
	if (terms.size=='min') { verb.min(terms, terms.size) }
	else if (terms.size=='medium') { verb.medium(terms, terms.size) }
	else if (terms.size=='max') { verb.max(terms, terms.size) }
	cat('\nDid you maybe forget to specify ')
	cat('a level of the "by" variable?\n')
	cat('"by" variables need to be included in "cond".\n')
	cat('e.g., ti(x0,x1,by=fac)\n')
	cat('--> view/terms=c("x0","x1"), cond=list(fac="1").\n')
	cat('\nOr maybe did you include unnecessary variables in "cond"?\n')
	cat('e.g., view/terms=c("x0","x1"), cond=list(fac="1", x2=0.5)\n')
	cat('--> The terms that also contain "x2" are searched ')
	cat('such as ti(x0,x1,x2,by=fac)\n')
	cat('--> Then ti(x0,x1,by=fac) would be excluded for example ')
	cat('when terms.size="min".\n\n')
	cat('I hope this explanation helps!.\n')
	cat('###### VERBOSE ######\n\n')
}
verb.min <- function (terms, terms.size) {
	cat(sprintf('\nSince terms.size=%s, ', terms.size))
	cat('the only one term that matches exactly ')
	cat(sprintf('c(%s) ', paste(terms,collapse=', ')))
	cat('was searched.\n')
}
verb.medium <- function (terms, terms.size) {
	cat(sprintf('\nSince terms.size=%s, ', terms.size))
	cat('the terms were searched that contain ')
	cat('only the elements in ')
	cat(sprintf('c(%s).\n',paste(terms,collapse=', ')))
}
verb.max <- function (terms, terms.size) {
	cat(sprintf('\nSince terms.size=%s, ', terms.size))
	cat('the terms were searched that contain ')
	cat('at least one of the elements in ')
	cat(sprintf('c(%s).\n', paste(terms,collapse=', ')))
}
