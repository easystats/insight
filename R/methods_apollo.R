# Models from package *apollo* (`apollo::apollo_estimate()`) -------------------
#
# `apollo_estimate()` returns a list of class `c("apollo", "bgw_mle")` (or
# `c("apollo", "maxLik")`). It stores the estimates (`estimate`), the names of
# fixed parameters (`apollo_fixed`), the classical covariance matrix (`varcov`,
# based on the Hessian), the robust (sandwich) covariance matrix (`robvarcov`)
# and, if requested, the bootstrap covariance matrix (`bootvarcov`). These
# matrices hold the free parameters only. The model
# formulation is an R function and the data are a user-defined global object,
# so neither a formula nor the data are stored in the fitted object.


#' @export
model_info.apollo <- function(x, verbose = TRUE, ...) {
  model_type <- .apollo_model_type(x)
  if (is.na(model_type)) {
    return(.retrieve_model_info(x, verbose = verbose, ...))
  }
  if (model_type %in% c("MNL", "EL")) {
    # discrete choice models with logit kernel and coefficients only. Apollo
    # estimates one set of coefficients, not one set per response level, so the
    # family is not "categorical". NL and CNL models have nesting or allocation
    # parameters that are not logit coefficients and get the generic info.
    .retrieve_model_info(
      x,
      fitfam = "logit",
      logit.link = TRUE,
      link.fun = "logit",
      verbose = verbose,
      ...
    )
  } else if (model_type == "OL") {
    .retrieve_model_info(
      x,
      fitfam = "ordinal",
      logit.link = TRUE,
      link.fun = "logit",
      verbose = verbose,
      ...
    )
  } else if (model_type == "OP") {
    .retrieve_model_info(
      x,
      fitfam = "ordinal",
      link.fun = "probit",
      verbose = verbose,
      ...
    )
  } else {
    .retrieve_model_info(x, verbose = verbose, ...)
  }
}


#' @export
find_parameters.apollo <- function(x, flatten = FALSE, ...) {
  out <- list(conditional = .apollo_parameter_names(x))
  if (flatten) {
    unique(unlist(out, use.names = FALSE))
  } else {
    out
  }
}


#' @export
get_parameters.apollo <- function(x, ...) {
  params <- .apollo_parameter_names(x)
  data.frame(
    Parameter = params,
    Estimate = unname(x$estimate[params]),
    stringsAsFactors = FALSE,
    row.names = NULL
  )
}


#' @export
get_varcov.apollo <- function(x, vcov = NULL, verbose = TRUE, ...) {
  # like `summary.apollo()`: bootstrap if available, robust otherwise
  if (is.null(vcov)) {
    vcov <- if (!is.null(x$bootvarcov)) {
      "bootstrap"
    } else if (!is.null(x$robvarcov)) {
      "robust"
    } else {
      "classical"
    }
  }
  if (!is.character(vcov) || length(vcov) != 1L || !vcov %in% c("classical", "robust", "bootstrap")) {
    format_error(
      "For models from package *apollo*, `vcov` must be `\"classical\"`, `\"robust\"` or `\"bootstrap\"`."
    )
  }
  vc <- switch(vcov,
    classical = x$varcov,
    robust = x$robvarcov,
    bootstrap = x$bootvarcov
  )
  if (is.null(vc)) {
    format_error(sprintf(
      "The %s covariance matrix is not available in this model.",
      vcov
    ))
  }
  params <- .apollo_parameter_names(x)
  vc <- as.matrix(vc)
  if (is.null(rownames(vc)) || is.null(colnames(vc))) {
    dimnames(vc) <- list(params, params)
  }
  vc <- vc[params, params, drop = FALSE]
  .process_vcov(vc, verbose, ...)
}


#' @export
get_statistic.apollo <- function(x, vcov = NULL, ...) {
  params <- get_parameters(x)
  se <- sqrt(diag(get_varcov(x, vcov = vcov, verbose = FALSE)))
  out <- data.frame(
    Parameter = params$Parameter,
    Statistic = params$Estimate / unname(se),
    stringsAsFactors = FALSE,
    row.names = NULL
  )
  attr(out, "statistic") <- find_statistic(x)
  out
}


#' @export
get_data.apollo <- function(x, verbose = TRUE, ...) {
  if (verbose) {
    format_warning(
      "Data are not stored in models from package *apollo*. Returning `NULL`."
    )
  }
  NULL
}


#' @export
n_obs.apollo <- function(x, ...) {
  as.integer(x$nObs)
}


# helper ----------------------------------------------------------------------

.apollo_parameter_names <- function(x) {
  # fixed parameters have an estimate, but no standard error
  setdiff(names(x$estimate), x$apollo_fixed)
}


.apollo_model_type <- function(x) {
  model_type <- as.character(unname(x$modelTypeList))
  # mixed logit models and models that combine several likelihoods have no
  # single model type; their parameters (e.g. standard deviations of random
  # coefficients) must not be treated as logit coefficients
  if (length(model_type) != 1L || isTRUE(x$apollo_control$mixing)) {
    return(NA_character_)
  }
  model_type
}
