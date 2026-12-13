# Models from `rethinking::ulam()` ------------------------------------------
#
# `ulam()` describes a model by a list of formulas (`x@formula`). The first
# formula is the likelihood of the outcome, e.g. `y ~ dnorm(mu, sigma)`. Later
# formulas define the linear model (`logit(p) <- a + b * x`) and the priors.
# The data are stored in `x@data`. Models fitted with cmdstanr store the
# `CmdStanFit` object in the "cstanfit" attribute. Models fitted with rstan, or
# with `rstanout = TRUE`, store an rstan `stanfit` object in the "stanfit"
# attribute. `x@coef` holds no estimates for models fitted with cmdstanr.


#' @export
model_info.ulam <- function(x, verbose = TRUE, ...) {
  likelihood <- .ulam_likelihood(x)
  distribution <- likelihood$distribution
  model_family <- .ulam_family(likelihood)
  link <- .ulam_link(x, likelihood)
  .retrieve_model_info(
    x,
    fitfam = model_family,
    zero.inf = distribution %in% c("dzipois", "dzigampois", "dzibinom"),
    logit.link = link == "logit",
    link.fun = link,
    verbose = verbose,
    ...
  )
}


#' @export
find_response.ulam <- function(x, combine = TRUE, ...) {
  .ulam_likelihood(x)$response
}


#' @export
get_response.ulam <- function(x, select = NULL, verbose = TRUE, ...) {
  x@data[[find_response(x)[1]]]
}


#' @export
get_data.ulam <- function(x, verbose = TRUE, ...) {
  model_data <- x@data
  n <- length(get_response(x))
  # keep the variables with one value per observation
  per_observation <- vapply(
    model_data,
    function(i) is.null(dim(i)) && length(i) == n,
    logical(1)
  )
  if (verbose && !all(per_observation)) {
    format_alert(paste0(
      "Variables without one value per observation are not returned: ",
      toString(names(model_data)[!per_observation]),
      "."
    ))
  }
  as.data.frame(model_data[per_observation], stringsAsFactors = FALSE)
}


#' @export
n_obs.ulam <- function(x, ...) {
  length(get_response(x))
}


#' @export
find_parameters.ulam <- function(x, flatten = FALSE, ...) {
  out <- list(conditional = .ulam_parameter_names(x))
  if (flatten) {
    unique(unlist(out, use.names = FALSE))
  } else {
    out
  }
}


#' @export
get_parameters.ulam <- function(
  x,
  parameters = NULL,
  summary = FALSE,
  centrality = "mean",
  verbose = TRUE,
  ...
) {
  out <- .ulam_draws(x)
  out <- out[intersect(.ulam_parameter_names(x), colnames(out))]
  if (!is.null(parameters)) {
    out <- out[grepl(parameters, colnames(out), perl = TRUE)]
  }
  if (isTRUE(summary)) {
    out <- .summary_of_posteriors(out, centrality = centrality)
  }
  out
}


#' @export
find_algorithm.ulam <- function(x, ...) {
  find_algorithm(.ulam_fit(x), ...)
}


# helper ------------------------------------------------------------------

# outcome, distribution and parameters of the first formula, e.g.
# `y ~ dnorm(mu, sigma)` gives "y", "dnorm" and the arguments `mu` and `sigma`
.ulam_likelihood <- function(x) {
  f <- x@formula[[1]]
  rhs <- f[[3]]
  list(
    response = all.vars(f[[2]]),
    distribution = safe_deparse(rhs[[1]]),
    arguments = as.list(rhs)[-1]
  )
}


.ulam_family <- function(likelihood) {
  distribution <- likelihood$distribution
  # `dbinom(1, p)` is a Bernoulli likelihood
  size <- if (length(likelihood$arguments)) likelihood$arguments[[1]]
  if (
    distribution %in% c("dbinom", "binomial") &&
      is.numeric(size) &&
      identical(as.numeric(size), 1)
  ) {
    return("bernoulli")
  }
  # likelihoods of `ulam()`, by their R and Stan names
  switch(
    distribution,
    dnorm = ,
    normal = "gaussian",
    dstudent = ,
    student_t = "Student's-t",
    dlnorm = ,
    lognormal = "lognormal",
    dbinom = ,
    binomial = ,
    binomial_logit = ,
    dzibinom = "binomial",
    dbern = ,
    bernoulli = ,
    bernoulli_logit = "bernoulli",
    dpois = ,
    poisson = ,
    poisson_log = ,
    dzipois = "poisson",
    dgampois = ,
    neg_binomial_2 = ,
    dzigampois = "negbinomial",
    dbetabinom = ,
    beta_binomial = "betabinomial",
    dbeta = ,
    dbeta2 = ,
    beta = "beta",
    dgamma = ,
    dgamma2 = ,
    gamma = "Gamma",
    dexp = ,
    exponential = "exponential",
    dordlogit = ,
    ordered_logistic = "cumulative",
    dcategorical = ,
    categorical = ,
    categorical_logit = "categorical",
    distribution
  )
}


# position of the argument that the linear model predicts, e.g. `p` in
# `dbinom(n, p)` or `lambda` in `dzipois(p, lambda)`
.ulam_location_argument <- function(distribution) {
  switch(
    distribution,
    dbinom = ,
    binomial = ,
    dzipois = ,
    dzigampois = ,
    dstudent = ,
    student_t = ,
    dbetabinom = ,
    beta_binomial = 2L,
    dzibinom = 3L,
    1L
  )
}


# link function of the linear model of the location parameter, e.g. "logit"
# for `logit(p) <- a + b * x`
.ulam_link <- function(x, likelihood = .ulam_likelihood(x)) {
  if (likelihood$distribution %in% c("dordlogit", "ordered_logistic")) {
    return("logit")
  }
  if (likelihood$distribution %in% c("dcategorical", "categorical")) {
    return("softmax")
  }
  arguments <- likelihood$arguments
  position <- .ulam_location_argument(likelihood$distribution)
  if (length(arguments) < position) {
    return("identity")
  }
  location <- all.vars(arguments[[position]])
  for (f in x@formula[-1]) {
    lhs <- if (is.call(f) && identical(f[[1]], as.name("<-"))) f[[2]]
    if (is.call(lhs) && identical(all.vars(lhs), location[1])) {
      return(safe_deparse(lhs[[1]]))
    }
  }
  "identity"
}


# the Stan fit of the model
.ulam_fit <- function(x) {
  fit <- attr(x, "cstanfit")
  if (is.null(fit)) {
    fit <- attr(x, "stanfit")
  }
  fit
}


# parameters of the model, without the pointwise log-likelihood
.ulam_parameters <- function(x) {
  setdiff(x@pars, "log_lik")
}


# names of the parameters in the order of the Stan program, with one name per
# element, e.g. "a[1]", "a[2]" and "sigma"
.ulam_parameter_names <- function(x) {
  fit <- .ulam_fit(x)
  if (inherits(fit, "CmdStanFit")) {
    nm <- fit$metadata()$model_params
  } else {
    nm <- fit@sim$fnames_oi
  }
  nm[gsub("\\[.*$", "", nm) %in% .ulam_parameters(x)]
}


# posterior draws as a data frame, one column per parameter
.ulam_draws <- function(x) {
  fit <- .ulam_fit(x)
  if (inherits(fit, "CmdStanFit")) {
    check_if_installed("cmdstanr")
    out <- as.data.frame(fit$draws(
      variables = .ulam_parameters(x),
      format = "draws_df"
    ))
    out[c(".chain", ".iteration", ".draw")] <- NULL
  } else {
    check_if_installed("rstan")
    out <- as.data.frame(fit, pars = .ulam_parameters(x))
  }
  out
}
