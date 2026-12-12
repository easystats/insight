# Methods for models of class `SaemixObject` (package *saemix*). These are S4
# objects without `formula()`, `coef()` or `family()` methods that insight can
# use, so all information is read from the object's slots.

#' @export
model_info.SaemixObject <- function(x, verbose = TRUE, ...) {
  # saemix fits nonlinear mixed models. The response may be continuous,
  # categorical, count or time-to-event data, given by a user-defined model
  # function. Only the structural (continuous response) model type is
  # described as Gaussian.
  fitfam <- if (identical(x@model@modeltype, "structural")) "gaussian" else NULL
  out <- .retrieve_model_info(x, fitfam = fitfam, verbose = verbose, ...)
  out$is_mixed <- TRUE
  out$is_linear <- FALSE
  out$is_nonlinear <- TRUE
  out
}


#' @export
find_formula.SaemixObject <- function(x, verbose = TRUE, ...) {
  d <- x@data
  fixed <- paste(c(d@name.predictors, d@name.covariates), collapse = " + ")
  f <- list(conditional = stats::as.formula(paste(d@name.response, "~", fixed)))
  if (length(d@name.group)) {
    f$random <- stats::as.formula(paste("~ 1 |", d@name.group[1]))
  }
  .find_formula_return(f, verbose = verbose)
}


#' @export
find_parameters.SaemixObject <- function(
  x,
  effects = "all",
  flatten = FALSE,
  ...
) {
  effects <- validate_argument(effects, c("all", "fixed", "random"))
  l <- list(conditional = .saemix_fixed_names(x))
  if (effects != "fixed") {
    l$random <- x@results@name.random
  }
  if (effects == "random") {
    l$conditional <- NULL
  }
  if (flatten) unique(unlist(l, use.names = FALSE)) else l
}


#' @export
get_parameters.SaemixObject <- function(x, effects = "fixed", ...) {
  effects <- validate_argument(effects, c("fixed", "random"))
  if (effects == "fixed") {
    out <- data.frame(
      Parameter = .saemix_fixed_names(x),
      Estimate = unname(x@results@fixed.effects),
      stringsAsFactors = FALSE
    )
  } else {
    out <- data.frame(
      Parameter = x@results@name.random,
      Estimate = unname(diag(x@results@omega)),
      stringsAsFactors = FALSE
    )
  }
  out
}


#' @export
get_data.SaemixObject <- function(x, ...) {
  d <- x@data
  model_data <- as.data.frame(d@data)
  cols <- c(d@name.group, d@name.predictors, d@name.response, d@name.covariates)
  model_data <- model_data[, intersect(cols, colnames(model_data)), drop = FALSE]
  rownames(model_data) <- NULL
  model_data
}


#' @export
n_obs.SaemixObject <- function(x, ...) {
  as.integer(x@data@ntot.obs)
}


#' @export
link_function.SaemixObject <- function(x, ...) {
  stats::gaussian(link = "identity")$linkfun
}


#' @export
link_inverse.SaemixObject <- function(x, ...) {
  stats::gaussian(link = "identity")$linkinv
}


.saemix_fixed_names <- function(x) {
  nm <- names(x@results@fixed.effects)
  if (is.null(nm)) {
    nm <- x@results@name.fixed
  }
  nm
}
