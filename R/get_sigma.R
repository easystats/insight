#' @title Get residual standard deviation from models
#'
#' @description Returns `sigma`, which corresponds the estimated standard
#' deviation of the residuals. This function extends the `sigma()` base R
#' generic for models that don't have implemented it. It also computes the
#' confidence interval (CI), which is stored as an attribute.
#'
#' Sigma is a key-component of regression models, and part of the so-called
#' auxiliary parameters that are estimated. Indeed, linear models for instance
#' assume that the residuals comes from a normal distribution with mean 0 and
#' standard deviation `sigma`. See the details section below for more
#' information about its interpretation and calculation.
#'
#' @name get_sigma
#'
#' @param x A model.
#' @param ci Scalar, the CI level. The default (`NULL`) returns no CI. CIs are
#' based on the chi-squared distribution of the residual sum of squares with the
#' residual degrees of freedom. They are only available for models that estimate
#' sigma from the deviance and these degrees of freedom, such as `lm()`.
#' @param ... For internal use.
#' @inheritParams find_parameters
#'
#' @return The residual standard deviation (sigma), or `NULL` if this
#' information could not be accessed.
#'
#' @section Interpretation of Sigma:
#' The residual standard deviation, \ifelse{html}{\out{&sigma;}}{\eqn{\sigma}},
#' indicates that the predicted outcome will be within +/-
#' \ifelse{html}{\out{&sigma;}}{\eqn{\sigma}} units of the linear predictor for
#' approximately `68%` of the data points (_Gelman, Hill & Vehtari 2020, p.84_).
#' In other words, the residual standard deviation indicates the accuracy for a
#' model to predict scores, thus it can be thought of as "a measure of the
#' average distance each observation falls from its prediction from the model"
#' (_Gelman, Hill & Vehtari 2020, p.168_).
#' \ifelse{html}{\out{&sigma;}}{\eqn{\sigma}} can be considered as a measure of
#' the unexplained variation in the data, or of the precision of inferences
#' about regression coefficients.
#'
#' @section Calculation of Sigma:
#' By default, `get_sigma()` tries to extract sigma by calling `stats::sigma()`.
#' If the model-object has no `sigma()` method, the next step is calculating
#' sigma as square-root of the model-deviance divided by the residual degrees of
#' freedom. Finally, if even this approach fails, and `x` is a mixed model, the
#' residual standard deviation is accessed using the square-root from
#' `get_variance_residual()`.
#'
#' For `survreg` and `gamlss` models, the scale parameter of the model is
#' returned. This is the residual standard deviation for Gaussian models. If
#' the residual standard deviation varies between observations, for example in
#' `mmrm` models with one variance per visit, `get_sigma()` returns `NULL`.
#'
#' @references Gelman, A., Hill, J., & Vehtari, A. (2020). Regression and Other
#' Stories. Cambridge University Press.
#'
#' @examples
#' data(mtcars)
#' m <- lm(mpg ~ wt + cyl + vs, data = mtcars)
#' get_sigma(m)
#' @export
get_sigma <- function(x, ci = NULL, verbose = TRUE, ...) {
  s <- .get_sigma(x, verbose = verbose, ...)

  # Confidence interval for sigma
  ci <- .safe(.get_sigma_ci(x, s, ci = ci))

  if (!is.null(ci)) {
    attributes(s) <- c(attributes(s), ci)
  }

  s
}


# Retrieve sigma ----------------------------------------------------------

.get_sigma <- function(x, ...) {
  UseMethod(".get_sigma")
}


# special handling ---------------

.get_sigma.glmerMod <- function(x, ...) {
  check_if_installed("lme4")
  if (startsWith(stats::family(x)$family, "Negative Binomial(")) {
    lme4::getME(x, "glmer.nb.theta")
  } else {
    stats::sigma(x)
  }
}


.get_sigma.glmmadmb <- function(x, ...) {
  check_if_installed("lme4")
  vc <- lme4::VarCorr(x)
  s <- attr(vc, "sc")
  # sanity check
  if (is.null(s)) {
    s <- .safe(x$alpha)
  }
  s
}


.get_sigma.glmmTMB <- function(x, ...) {
  # The commented code is what MuMIn returns for sigma for nbinom1 models.
  # However, I think this is wrong. Nakagawa et al. (2017) used this in their
  # code because glmmadmb models with nbinom1 family are actually Quasi-Poisson
  # models (see also Supplement 2). Thus, we revert and just use "sigma()" again.
  # This will return results for `get_variance()` that are in line with the code
  # in the Supplement 2 from Nakaawa et al. (2017).
  # if (stats::family(x)$family == "nbinom1") {
  #   add_value <- 1
  # } else {
  #   add_value <- 0
  # }
  # stats::sigma(x) + add_value
  stats::sigma(x)
}


.get_sigma.merMod <- function(x, ...) {
  stats::sigma(x)
}


.get_sigma.svy2lme <- function(x, ...) {
  sqrt(as.vector(x$s2))
}


.get_sigma.svyglm <- function(x, ...) {
  # `survey::sigma.svyglm()` returns the dispersion, which is a variance
  s <- .safe(sqrt(as.numeric(summary(x)$dispersion)))
  if (is_empty_object(s)) {
    return(NULL)
  }
  class(s) <- c("insight_aux", class(s))
  s
}


.get_sigma.afex_aov <- function(x, verbose = TRUE, ...) {
  s <- .safe({
    model_deviance <- get_deviance(x, verbose = verbose)
    residual_df <- suppressWarnings(get_df(x, type = "residual", model = "univariate"))
    sqrt(abs(model_deviance) / residual_df)
  })
  if (is_empty_object(s)) {
    return(NULL)
  }
  class(s) <- c("insight_aux", class(s))
  s
}


.get_sigma.model_fit <- function(x, verbose = TRUE, ...) {
  .get_sigma(x$fit, verbose = verbose)
}


.get_sigma.lrm <- function(x, ...) {
  s <- stats::sigma(x)
  s <- s[length(s)]
  class(s) <- c("insight_aux", class(s))
  s
}


.get_sigma.fastglm <- function(x, ...) {
  # fits from the matrix interface, streaming fits and negative binomial fits
  # don't inherit from glm, so stats::sigma() would return the square root of
  # the deviance per residual degree of freedom rather than of the dispersion,
  # which is what sigma() returns for glm()
  if (is.null(x$dispersion)) {
    return(NULL)
  }
  s <- sqrt(x$dispersion)
  class(s) <- c("insight_aux", class(s))
  s
}


.get_sigma.vglm <- function(x, verbose = TRUE, ...) {
  # VGAM families with a standard deviation parameter name it "sd", or "sd1",
  # "sd2", ... for multivariate families and multiple responses
  links <- x@misc$link
  sd_index <- grep("^sd[0-9]*$", names(links))
  if (!length(sd_index)) {
    return(.get_sigma.default(x, verbose = verbose, ...))
  }
  check_if_installed("VGAM")

  s <- .safe(vapply(
    sd_index,
    function(i) {
      values <- VGAM::eta2theta(
        x@predictors[, i],
        link = links[[i]],
        earg = x@misc$earg[[i]]
      )
      # if sigma is modelled with predictors, there is no single sigma
      if (isTRUE(all.equal(min(values), max(values)))) {
        values[1]
      } else {
        NA_real_
      }
    },
    numeric(1)
  ))

  if (is_empty_object(s) || anyNA(s)) {
    return(NULL)
  }
  if (length(s) > 1) {
    names(s) <- names(links)[sd_index]
  }
  class(s) <- c("insight_aux", class(s))
  s
}


.get_sigma.merModList <- function(x, ...) {
  s <- suppressWarnings(summary(x))
  s <- s$residError
  class(s) <- c("insight_aux", class(s))
  s
}


.get_sigma.summary.lm <- function(x, ...) {
  s <- x$sigma
  class(s) <- c("insight_aux", class(s))
  s
}


.get_sigma.selection <- function(x, ...) {
  s <- unname(stats::coef(x)["sigma"])
  class(s) <- c("insight_aux", class(s))
  s
}


.get_sigma.cgam <- function(x, verbose = TRUE, ...) {
  s <- .safe(
    sqrt(
      get_deviance(x, verbose = verbose) / get_df(x, type = "residual", verbose = verbose)
    )
  )

  if (is_empty_object(s)) {
    return(NULL)
  }

  class(s) <- c("insight_aux", class(s))
  s
}


# `deviance()` returns minus twice the log-likelihood, or the sum of the squared
# deviance residuals, for the next three classes. Thus, `stats::sigma()` does not
# return the residual standard deviation.

.get_sigma.survreg <- function(x, ...) {
  # one scale per stratum for models with `strata()`
  .constant_sigma(x$scale)
}


.get_sigma.gamlss <- function(x, ...) {
  # fitted values, which vary if sigma is modelled with predictors
  .constant_sigma(x$sigma.fv)
}


.get_sigma.mmrm_tmb <- function(x, ...) {
  check_if_installed("mmrm")
  # a list of covariance matrices for models with groups
  vc <- mmrm::component(x, "varcor")
  if (!is.list(vc)) {
    vc <- list(vc)
  }
  .constant_sigma(sqrt(unlist(lapply(vc, diag))))
}


.get_sigma.cpglmm <- function(x, ...) {
  s <- .safe(stats::deviance(x)[["sigmaML"]])
  if (!is.null(s)) {
    class(s) <- c("insight_aux", class(s))
  }
  s
}


.get_sigma.lme <- function(x, ...) {
  .safe(x$sigma)
}


.get_sigma.geeglm <- function(x, ...) {
  out <- .safe(stats::sigma(x))
  if (is.data.frame(out)) {
    out <- out$Estimate
  }
  out
}


.get_sigma.mjoint <- function(x, ...) {
  .safe(x$coef$sigma2[[1]])
}


.get_sigma.glmmPQL <- function(x, ...) {
  switch(x$family$family, gaussian = , Gamma = x$sigma, x$sigma^2)
}


.get_sigma.brmsfit <- function(x, ...) {
  s <- tryCatch(
    {
      dat <- as.data.frame(x)
      sigma_column <- grep("sigma", colnames(dat), fixed = TRUE)
      if (length(sigma_column) == 1) {
        mean(dat[[sigma_column]])
      } else if (length(sigma_column)) {
        # if more than one sigma column, there isn't a traditional sigma for
        # the model - unless sigma is modelled as intercept-only distributional
        # parameter (`sigma ~ 1`), which is a single sigma on the link-scale
        s_intercept <- .brms_sigma_intercept(x, dat)
        if (is.null(s_intercept)) {
          return(NULL)
        }
        s_intercept
      } else {
        NULL
      }
    },
    error = function(e) {
      NULL
    }
  )
  # compute sigma manually ---------------
  if (is_empty_object(s)) {
    # default sigma ---------------
    s <- .safe(stats::sigma(x))
  }

  if (is_empty_object(s)) {
    info <- model_info(x, response = 1, verbose = FALSE)
    if (!is.null(info) && info$is_mixed) {
      dots <- list(...)
      # in "get_variance()", we call "get_sigma()" - make sure we avoid
      # recursion and infinite loops
      if (!isTRUE(dots$no_recursion)) {
        s <- .safe(sqrt(get_variance_residual(x, verbose = FALSE)))
      }
    }
  }

  if (is_empty_object(s)) {
    return(NULL)
  }
  class(s) <- c("insight_aux", class(s))
  s
}


# for brms-models where sigma is modelled as intercept-only distributional
# parameter (`sigma ~ 1`), returns the mean of the posterior draws of sigma
# on the response scale, or `NULL` for all other models
.brms_sigma_intercept <- function(x, dat) {
  sigma_columns <- grep("sigma", colnames(dat), fixed = TRUE, value = TRUE)
  # "Intercept_sigma" is the intercept of the centered design matrix, which
  # equals "b_sigma_Intercept" when sigma has no predictors
  if (!identical(setdiff(sigma_columns, "Intercept_sigma"), "b_sigma_Intercept")) {
    return(NULL)
  }
  link <- .safe(brms::brmsterms(stats::formula(x))$dpars$sigma$family$link)
  if (!is.character(link) || length(link) != 1) {
    return(NULL)
  }
  linkinv <- switch(
    link,
    log = exp,
    identity = identity,
    # written to avoid overflow for large positive `eta`, and cancellation
    # for large negative `eta`
    softplus = function(eta) pmax(eta, 0) + log1p(exp(-abs(eta))),
    squareplus = function(eta) {
      ifelse(eta >= 0, (eta + sqrt(eta^2 + 4)) / 2, 2 / (sqrt(eta^2 + 4) - eta))
    },
    NULL
  )
  if (is.null(linkinv)) {
    return(NULL)
  }
  mean(linkinv(dat$b_sigma_Intercept))
}


# returns `NULL` if there is more than one residual standard deviation
.constant_sigma <- function(s) {
  if (is_empty_object(s) || !isTRUE(all.equal(min(s), max(s)))) {
    return(NULL)
  }
  s <- as.vector(s)[1]
  class(s) <- c("insight_aux", class(s))
  s
}


# default handling ---------------

.get_sigma.default <- function(x, verbose = TRUE, ...) {
  if (inherits(x, c("mipo", "mira", "riskRegression"))) {
    return(NULL)
  }

  # default sigma ---------------
  s <- .safe(stats::sigma(x))

  # compute sigma manually ---------------
  if (is_empty_object(s)) {
    info <- model_info(x, verbose = FALSE)
    if (!is.null(info) && info$is_dispersion) {
      return(NULL)
    }
  }

  if (is_empty_object(s)) {
    s <- .safe({
      model_deviance <- get_deviance(x, verbose = verbose)
      residual_df <- get_df(x, type = "residual", verbose = verbose)
      sqrt(abs(model_deviance) / residual_df)
    })
  }

  if (is_empty_object(s)) {
    return(NULL)
  }

  class(s) <- c("insight_aux", class(s))
  s
}


# Methods -----------------------------------------------------------------

.get_sigma_ci <- function(x, s, ci = 0.95, ...) {
  if (is.null(ci) || is.na(ci)) {
    return(NULL)
  }

  dev <- get_deviance(x, verbose = FALSE)
  dof <- get_df(x, type = "residual", verbose = FALSE)

  # The deviance is not a residual sum of squares for all models, and sigma is
  # not always based on it, e.g. for robust or mixed models. The chi-squared
  # distribution does not apply to these models.
  if (!isTRUE(all.equal(as.numeric(s)^2 * dof, dev))) {
    return(NULL)
  }

  alpha <- 1 - ci
  low <- dev / stats::qchisq(1 - alpha / 2, dof)
  high <- dev / stats::qchisq(alpha / 2, dof)
  list(CI_low = sqrt(low), CI_high = sqrt(high))
}


#' @export
as.double.insight_aux <- function(x, ...) {
  if (is.null(x) || all(is.na(x)) || all(is.infinite(x)) || !is.numeric(x)) {
    return(NULL)
  }
  mean(x, na.rm = TRUE)
}

#' @export
as.numeric.insight_aux <- as.double.insight_aux
