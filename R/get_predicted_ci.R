#' Confidence intervals around predicted values
#'
#' @inheritParams get_predicted
#' @param predictions A vector of predicted values (as obtained by
#'   `stats::fitted()`, `stats::predict()` or [get_predicted()]). For multivariate
#' linear models, supply a prediction matrix from `stats::predict()` or a data
#' frame with `Row`, `Response` and `Predicted` columns from [get_predicted()].
#' Supply the same `data` used to obtain the predictions.
#' @param se Numeric vector of standard error of predicted values. If `NULL`,
#'   standard errors are calculated based on the variance-covariance matrix.
#' @inheritParams get_predicted
#'
#' @details
#' Typically, `get_predicted()` returns confidence intervals based on the standard
#' errors as returned by the `predict()`-function, assuming normal distribution
#' (`+/- 1.96 * SE`) resp. a Student's t-distribution (if degrees of freedom are
#' available). If `predict()` for a certain class does _not_ return standard
#' errors (for example, *merMod*-objects), these are calculated manually, based
#' on following steps: matrix-multiply `X` by the parameter vector `B` to get the
#' predictions, then extract the variance-covariance matrix `V` of the parameters
#' and compute `XVX'` to get the variance-covariance matrix of the predictions.
#' The square-root of the diagonal of this matrix represent the standard errors
#' of the predictions, which are then multiplied by the critical test-statistic
#' value (e.g., ~1.96 for normal distribution) for the confidence intervals.
#'
#' If `ci_type = "prediction"`, prediction intervals are calculated. These are
#' wider than confidence intervals, because they also take into account the
#' uncertainty of the model itself. Before taking the square-root of the
#' diagonal of the variance-covariance matrix, `get_predicted_ci()` adds the
#' residual variance to these values. For mixed models, `get_variance_residual()`
#' is used, while `get_sigma()^2` is used for non-mixed models.
#'
#' Nonlinear mixed models of class `nlme` (from `nlme::nlme()`) have no model
#' matrix `X`. For these models, the standard errors are calculated with the
#' delta method: `X` is replaced by the Jacobian of the predictions with respect
#' to the fixed effects, computed by central differences of `predict()`, with
#' the random effects held at their predicted values. So the standard errors do
#' not include the uncertainty of the random effects. `get_predicted()` uses the
#' level of its predictions. A direct call to `get_predicted_ci()` uses the
#' `level` argument, or the default level of `predict()` if `level` is missing.
#' Only Wald confidence intervals are available. Prediction intervals, the
#' `vcov` and `vcov_args` arguments, other values of `ci_method` and a `level`
#' with more than one value are not yet supported for these models.
#'
#' For multivariate linear models, Wald confidence intervals are computed for
#' each response separately. The result includes `Row` and `Response` columns to
#' identify each interval. The intervals use the fitted model's standard errors
#' and variance-covariance matrix.
#'
#' The standard errors are on the link scale. For models with a link function,
#' like `glm()` or `glmer()`, `predictions` must therefore be on the link scale
#' as well, for example from `predict(x, type = "link")` or
#' `get_predicted(x, predict = "link")`. Predictions on the response scale give
#' wrong intervals. Because `get_predicted_ci()` always uses the
#' variance-covariance matrix of the coefficients, its standard errors differ
#' from those of `get_predicted()` for models whose `predict()` method returns
#' its own standard errors, like *glmmTMB* models.
#'
#' It is preferred to rely on standard errors returned by `get_predicted()` (i.e.
#' returned by the `predict()`-function), because these are more accurate than
#' manually calculated standard errors. Use `get_predicted_ci()` only if standard
#' errors are not available otherwise. An exception are Bayesian models or
#' bootstrapped predictions, where `get_predicted_ci()` returns quantiles of the
#' posterior distribution or bootstrapped samples of the predictions. These are
#' actually accurate standard errors resp. confidence (or uncertainty) intervals.
#'
#' @examplesIf require("boot") && require("datawizard") && require("bayestestR")
#' # Confidence Intervals for Model Predictions
#' # ------------------------------------------
#'
#' data(mtcars)
#'
#' # Linear model
#' # ------------
#' x <- lm(mpg ~ cyl + hp, data = mtcars)
#' predictions <- predict(x)
#' ci_vals <- get_predicted_ci(x, predictions, ci_type = "prediction")
#' head(ci_vals)
#' ci_vals <- get_predicted_ci(x, predictions, ci_type = "confidence")
#' head(ci_vals)
#' ci_vals <- get_predicted_ci(x, predictions, ci = c(0.8, 0.9, 0.95))
#' head(ci_vals)
#'
#' # Bootstrapped
#' # ------------
#' predictions <- get_predicted(x, iterations = 500)
#' get_predicted_ci(x, predictions)
#'
#' ci_vals <- get_predicted_ci(x, predictions, ci = c(0.80, 0.95))
#' head(ci_vals)
#' datawizard::reshape_ci(ci_vals)
#'
#' ci_vals <- get_predicted_ci(x,
#'   predictions,
#'   dispersion_method = "MAD",
#'   ci_method = "HDI"
#' )
#' head(ci_vals)
#'
#'
#' # Logistic model
#' # --------------
#' x <- glm(vs ~ wt, data = mtcars, family = "binomial")
#' predictions <- predict(x, type = "link")
#' ci_vals <- get_predicted_ci(x, predictions, ci_type = "prediction")
#' head(ci_vals)
#' ci_vals <- get_predicted_ci(x, predictions, ci_type = "confidence")
#' head(ci_vals)
#' @export
get_predicted_ci <- function(x, ...) {
  UseMethod("get_predicted_ci")
}


# General method ----------------------------------------------------------

#' @rdname get_predicted_ci
#' @export
get_predicted_ci.default <- function(
  x,
  predictions = NULL,
  data = NULL,
  se = NULL,
  ci = 0.95,
  ci_type = "confidence",
  ci_method = NULL,
  dispersion_method = "sd",
  vcov = NULL,
  vcov_args = NULL,
  verbose = TRUE,
  ...
) {
  # validation check, if CI should be skipped
  if (is.null(ci)) {
    return(ci)
  }

  # default ci_method depends on the type of predictions and model
  if (is.null(ci_method)) {
    if ("iterations" %in% names(attributes(predictions))) {
      ci_method <- "quantile"
    } else {
      ci_method <- "wald"
    }
  }

  # If draws are present (bootstrapped or Bayesian)
  if ("iterations" %in% names(attributes(predictions))) {
    iter <- attributes(predictions)$iterations
    se <- .get_predicted_se_from_iter(iter = iter, dispersion_method)
    out <- .get_predicted_ci_from_iter(iter = iter, ci = ci, ci_method = ci_method)
    out <- cbind(se, out)
    # outcome is multinomial/ordinal/cumulative, Component for Wiener models,
    # Class for mixture models
    if (
      inherits(predictions, "data.frame") &&
        any(c("Component", "Response", "Class") %in% colnames(predictions)) &&
        "Row" %in% colnames(predictions)
    ) {
      if ("Response" %in% colnames(predictions)) {
        by_columns <- c("Row", "Response")
      } else if ("Class" %in% colnames(predictions)) {
        by_columns <- c("Row", "Class")
      } else {
        by_columns <- c("Row", "Component")
      }
      out <- cbind(predictions[, by_columns], out)
    }
    return(out)
  }

  # Analytical solution
  ci_type <- .get_predicted_pi_fallback(x, ci_type, se, vcov, verbose)

  # 1. Find appropriate interval function
  if (!is.null(se)) {
    ci_function <- .get_predicted_se_to_ci
  } else if (
    ci_type == "confidence" ||
      identical(get_family(x)$family, "gaussian") ||
      isTRUE(.safe(model_info(x, verbose = FALSE)$is_linear)) ||
      (!is.null(vcov) && is.matrix(vcov))
  ) {
    # gaussian or CI
    se <- get_predicted_se(
      x,
      data = data,
      ci_type = ci_type,
      vcov = vcov,
      vcov_args = vcov_args,
      ci_method = ci_method,
      verbose = verbose,
      ...
    )
    ci_function <- .get_predicted_se_to_ci
  } else {
    se <- rep(NA, length(predictions))
    ci_function <- .get_predicted_pi_glm
  }

  # 2. Run it once or multiple times if multiple CI levels are requested
  if (is.null(ci)) {
    out <- data.frame(SE = se)
  } else if (length(ci) == 1) {
    out <- ci_function(
      x,
      predictions,
      ci = ci,
      se = se,
      ci_method = ci_method,
      data = data,
      verbose = verbose,
      ...
    )
  } else {
    out <- data.frame(SE = se)
    for (ci_val in ci) {
      temp <- ci_function(
        x,
        predictions,
        ci = ci_val,
        se = se,
        ci_method = ci_method,
        data = data,
        verbose = verbose,
        ...
      )
      temp$SE <- NULL
      names(temp) <- paste0(names(temp), "_", ci_val)
      out <- cbind(out, temp)
    }
  }

  out
}

#' @export
get_predicted_ci.mlm <- function(
  x,
  predictions = NULL,
  data = NULL,
  se = NULL,
  ci = 0.95,
  ci_type = "confidence",
  ci_method = NULL,
  vcov = NULL,
  vcov_args = NULL,
  verbose = TRUE,
  ...
) {
  if (is.null(ci)) {
    return(NULL)
  }
  if (
    ci_type != "confidence" ||
      (!is.null(ci_method) && ci_method != "wald") ||
      !is.null(se) ||
      !is.null(vcov) ||
      !is.null(vcov_args)
  ) {
    if (verbose) {
      format_alert(
        "Only Wald confidence intervals are available for multivariate linear models."
      )
    }
    return(NULL)
  }

  if (is.null(predictions)) {
    predictions <- do.call(stats::predict, compact_list(list(x, newdata = data)))
  }
  responses <- colnames(x$coefficients)
  if (is.matrix(predictions)) {
    predictions <- data.frame(
      Row = rep(seq_len(nrow(predictions)), times = ncol(predictions)),
      Response = rep(colnames(predictions), each = nrow(predictions)),
      Predicted = as.vector(predictions)
    )
  }
  if (
    !is.data.frame(predictions) ||
      !all(c("Row", "Response", "Predicted") %in% names(predictions)) ||
      !all(predictions$Response %in% responses)
  ) {
    format_error(
      "Supply multivariate predictions from `stats::predict()` or `get_predicted()`."
    )
  }

  selected_responses <- unique(as.character(predictions$Response))
  if (!length(selected_responses)) {
    # Use the first response to construct the interval columns for empty predictions.
    selected_responses <- responses[1L]
  }

  # The outcome models share the design, QR decomposition and degrees of freedom.
  intervals <- lapply(selected_responses, function(response) {
    model <- x
    class(model) <- "lm"
    model$coefficients <- x$coefficients[, response]
    model$residuals <- x$residuals[, response]
    model$fitted.values <- x$fitted.values[, response]
    model$effects <- x$effects[, response]

    result <- stats::predict(model, newdata = data, se.fit = TRUE)
    index <- which(predictions$Response == response)
    rows <- predictions$Row[index]
    if (
      !is.numeric(rows) ||
        anyNA(rows) ||
        any(rows < 1 | rows > length(result$se.fit) | rows %% 1 != 0)
    ) {
      format_error("Prediction row indices must refer to rows in the prediction data.")
    }

    bounds <- get_predicted_ci.default(
      model,
      predictions$Predicted[index],
      se = result$se.fit[rows],
      ci = ci
    )
    cbind(Index = index, bounds)
  })

  intervals <- do.call(rbind, intervals)
  cbind(
    predictions[c("Row", "Response")],
    intervals[order(intervals$Index), -1, drop = FALSE]
  )
}

.get_predicted_ci_unsupported <- function(x, verbose = TRUE, ...) {
  if (verbose) {
    format_alert(paste0(
      "Confidence intervals are not yet supported for models of class `",
      class(x)[1],
      "`."
    ))
  }
  NULL
}


# The probability of a response level depends on the coefficients and on the
# thresholds, so we use the delta method. Confidence intervals are computed on the
# logit scale, as in `ordinal::predict.clm()`.
#' @export
get_predicted_ci.polr <- function(
  x,
  predictions = NULL,
  data = NULL,
  ci = 0.95,
  type = NULL,
  vcov = NULL,
  vcov_args = NULL,
  verbose = TRUE,
  ...
) {
  # no CI for predicted classes
  if (!identical(type, "probs")) {
    return(NULL)
  }
  se <- tryCatch(
    .standard_error_polr(x, data, vcov = vcov, vcov_args = vcov_args),
    error = function(e) e
  )
  if (inherits(se, "error")) {
    if (isTRUE(verbose)) {
      format_warning(
        "Could not compute standard errors or confidence intervals. The reason was:",
        conditionMessage(se)
      )
    }
    return(NULL)
  }

  out <- data.frame(Row = predictions$Row, Response = predictions$Response, SE = se)
  probabilities <- predictions$Predicted
  se_logit <- se / (probabilities * (1 - probabilities))
  # no margin for probabilities of zero or one
  se_logit[probabilities %in% c(0, 1)] <- 0
  for (i in ci) {
    margin <- stats::qnorm((1 + i) / 2) * se_logit
    limits <- data.frame(
      CI_low = stats::plogis(stats::qlogis(probabilities) - margin),
      CI_high = stats::plogis(stats::qlogis(probabilities) + margin)
    )
    if (length(ci) > 1L) {
      names(limits) <- paste0(names(limits), "_", i)
    }
    out <- cbind(out, limits)
  }
  out
}

# Standard errors of the probabilities of all response levels:
# P(y = k) = F(threshold[k] - eta) - F(threshold[k - 1] - eta)
.standard_error_polr <- function(x, data = NULL, vcov = NULL, vcov_args = NULL) {
  density_function <- switch(
    x$method,
    logistic = stats::dlogis,
    probit = stats::dnorm,
    cloglog = function(q) exp(q - exp(q)),
    loglog = function(q) exp(-q - exp(-q)),
    cauchit = stats::dcauchy
  )

  # same model matrix as in `MASS:::predict.polr()`
  model_terms <- stats::delete.response(stats::terms(x))
  if (is.null(data)) {
    model_frame <- stats::model.frame(x)
  } else {
    model_frame <- stats::model.frame(
      model_terms,
      data,
      na.action = stats::na.pass,
      xlev = x$xlevels
    )
  }
  mm <- stats::model.matrix(model_terms, model_frame, contrasts.arg = x$contrasts)
  mm <- mm[, names(x$coefficients), drop = FALSE]
  eta <- if (is.null(data)) x$lp else drop(mm %*% x$coefficients)

  # coefficients and thresholds
  vcovmat <- get_varcov(x, vcov = vcov, vcov_args = vcov_args, verbose = FALSE)
  params <- text_remove_backticks(names(c(x$coefficients, x$zeta)))
  if (is.null(dimnames(vcovmat)) && ncol(vcovmat) == length(params)) {
    dimnames(vcovmat) <- list(params, params)
  }
  dimnames(vcovmat) <- lapply(dimnames(vcovmat), text_remove_backticks)
  vcovmat <- vcovmat[params, params, drop = FALSE]

  # density at the thresholds. The first and last level have one threshold only
  dens <- cbind(0, density_function(outer(-eta, x$zeta, "+")), 0)
  thresholds <- seq_along(x$zeta)

  se <- vapply(
    seq_along(x$lev),
    function(k) {
      gradient <- cbind(
        (dens[, k] - dens[, k + 1]) * mm,
        outer(dens[, k + 1], thresholds == k) - outer(dens[, k], thresholds == k - 1)
      )
      sqrt(rowSums((gradient %*% vcovmat) * gradient))
    },
    numeric(nrow(mm))
  )
  se <- matrix(se, nrow = nrow(mm))
  # `predict()` returns `NA` for the rows that "na.exclude" dropped
  if (is.null(data)) {
    se <- stats::napredict(x$na.action, se)
  }
  as.vector(se)
}


#' @export
get_predicted_ci.multinom <- .get_predicted_ci_unsupported

#' @export
get_predicted_ci.bracl <- .get_predicted_ci_unsupported

# nonlinear mixed models have no linear model matrix. We use the delta method:
# the Jacobian of predict() with respect to the fixed effects, at the level of
# the predictions, takes the place of the model matrix. The random effects are
# held at their predicted values.
#' @export
get_predicted_ci.nlme <- function(
  x,
  predictions = NULL,
  data = NULL,
  ci = 0.95,
  ci_type = "confidence",
  ci_method = NULL,
  vcov = NULL,
  vcov_args = NULL,
  level = NULL,
  verbose = TRUE,
  ...
) {
  if (is.null(ci)) {
    return(NULL)
  }
  unsupported <- NULL
  if (identical(ci_type, "prediction")) {
    unsupported <- paste(
      "Prediction intervals (`ci_type = \"prediction\"`, or",
      "`predict = \"prediction\"` in `get_predicted()`) are"
    )
  } else if (!is.null(vcov)) {
    unsupported <- "The `vcov` argument is"
  } else if (!is.null(vcov_args)) {
    unsupported <- "The `vcov_args` argument is"
  } else if (!is.null(ci_method) && !identical(tolower(ci_method), "wald")) {
    unsupported <- "The `ci_method` argument is"
  } else if (length(level) > 1L) {
    # predict() returns one column of predictions per level
    unsupported <- "A `level` with more than one value is"
  }
  if (!is.null(unsupported)) {
    if (isTRUE(verbose)) {
      format_alert(
        paste(unsupported, "not yet supported for models of class `nlme`."),
        "Only Wald confidence intervals based on `vcov()` of the model are available."
      )
    }
    return(NULL)
  }

  # without new data, predict() returns the fitted values, which do not
  # change with the fixed effects
  if (is.null(data)) {
    data <- .safe(get_data(x, verbose = FALSE))
  }
  se <- .safe(.get_predicted_se_nlme(x, data, level))
  if (is.null(se)) {
    if (isTRUE(verbose)) {
      format_alert(
        "Could not compute standard errors of the predictions for this model of class `nlme`."
      )
    }
    return(NULL)
  }

  get_predicted_ci.default(
    x,
    predictions = predictions,
    data = data,
    se = se,
    ci = ci,
    ci_method = "wald",
    verbose = verbose,
    ...
  )
}

# standard errors of nlme predictions, from the central-difference Jacobian of
# predict() with respect to the fixed effects
.get_predicted_se_nlme <- function(x, data, level = NULL) {
  predict_args <- list(newdata = data)
  if (!is.null(level)) {
    predict_args$level <- level
  }
  predict_fixed <- function(coefs) {
    x$coefficients$fixed <- coefs
    as.vector(do.call(stats::predict, c(list(x), predict_args)))
  }
  coefs <- x$coefficients$fixed
  .get_predicted_se_delta(predict_fixed, coefs, stats::vcov(x), nrow(data))
}


# Apply the delta method to a prediction function on the coefficient scale.
.get_predicted_se_delta <- function(predict_at, coefs, covariance, n) {
  steps <- pmax(abs(coefs), 1) * .Machine$double.eps^(1 / 3)
  jacobian <- vapply(
    seq_along(coefs),
    function(i) {
      h <- replace(numeric(length(coefs)), i, steps[i])
      (predict_at(coefs + h) - predict_at(coefs - h)) / (2 * steps[i])
    },
    numeric(n)
  )
  jacobian <- matrix(jacobian, nrow = n)
  sqrt(rowSums((jacobian %*% covariance) * jacobian))
}


## Convert to CI -----------

.get_predicted_se_to_ci <- function(
  x,
  predictions = NULL,
  se = NULL,
  ci = 0.95,
  ci_method = "wald",
  data = NULL,
  ...
) {
  # TODO: Prediction interval for binomial: https://fromthebottomoftheheap.net/2017/05/01/glm-prediction-intervals-i/
  # TODO: Prediction interval for poisson: https://fromthebottomoftheheap.net/2017/05/01/glm-prediction-intervals-ii/

  dots <- list(...)

  # validation checks
  if (!is.null(se)) {
    se <- as.numeric(se)
  }
  if (is.null(predictions)) {
    return(data.frame(SE = se))
  }
  if (is.null(ci)) {
    # Same as predicted
    return(data.frame(CI_low = predictions, CI_high = predictions))
  }
  if (is.null(ci_method)) {
    ci_method <- "wald"
  }

  # data is required for satterthwaite
  if (isTRUE(ci_method %in% c("satterthwaite", "kr", "kenward", "kenward-roger"))) {
    dof <- .satterthwaite_kr_df_per_obs(x, type = ci_method, data = data)
  } else if (inherits(x, "mmrm")) {
    # `mmrm` models have one df per coefficient, so we need one df per
    # prediction. Else, the df vector is recycled against the predictions.
    dof <- .mmrm_df_per_obs(x, data = data)
  } else {
    dof <- get_df(x, type = .check_df_type(ci_method))
    # lme models have one df per coefficient, not one per prediction, so we
    # use the smallest one. Else, the df vector is recycled against the
    # predictions.
    if (inherits(x, "lme") && length(dof) > 1L) {
      dof <- min(dof)
    }
  }

  # Return NA
  if (is.null(se)) {
    se <- ci_low <- ci_high <- rep(NA, length(predictions))

    # Get CI
    # TODO: Does this cover all the model families?
  } else {
    # use `all()` because `dof` can be a vector with satterthwaite
    if (is.null(dof) || all(is.infinite(dof)) || find_statistic(x) == "z-statistic") {
      crit_val <- stats::qnorm(p = (1 + ci) / 2)
    } else {
      crit_val <- stats::qt(p = (1 + ci) / 2, df = dof)
    }

    if (length(predictions) != length(se)) {
      # multiple length?
      if (length(predictions) %% length(se) == 0) {
        # for multiple length, SE and predictions may match, could be intended?
        # could there be any cases where we have twice or x times the length of
        # predictions as standard errors?
        format_warning(
          "Predictions and standard errors are not of the same length. Please check if you need the `data` argument."
        ) # nolint
      } else {
        format_error(
          "Predictions and standard errors are not of the same length. Please specify the `data` argument."
        )
      }
    }

    ci_low <- as.numeric(predictions - (se * crit_val))
    ci_high <- as.numeric(predictions + (se * crit_val))
  }

  data.frame(SE = se, CI_low = ci_low, CI_high = ci_high)
}


.satterthwaite_kr_df_per_obs <- function(x, type, data = NULL) {
  if (type %in% c("kr", "kenward")) {
    type <- "kenward-roger"
  }
  check_if_installed("lmerTest")
  type <- tools::toTitleCase(type) # lmerTest wants title case
  if (!inherits(data, "data.frame")) {
    format_error("The `data` argument should be a data frame.")
  }
  mm <- get_modelmatrix(x, data = data)
  n_rows <- seq_len(nrow(mm))

  # one row at a time with lmerTest, which also handles errors and warnings
  row_df <- function(i) {
    suppressMessages(
      lmerTest::contestMD(x, mm[i, , drop = FALSE], ddf = type)[["DenDF"]]
    )
  }

  # `contestMD()` repeats the slow steps for each row: it converts the model
  # for Satterthwaite, and it adjusts the vcov for Kenward-Roger. These steps
  # do not depend on the row, so we do them once and get the same df.
  if (type == "Satterthwaite") {
    if (!inherits(x, "lmerModLmerTest")) {
      x <- suppressMessages(lmerTest::as_lmerModLmerTest(x))
    }
    return(vapply(
      n_rows,
      function(i) lmerTest::contest1D(x, mm[i, ], ddf = type)[["df"]],
      numeric(1)
    ))
  }

  check_if_installed("pbkrtest")
  vcov_adjusted <- NULL
  if (isTRUE(lme4::getME(x, "is_REML"))) {
    vcov_adjusted <- tryCatch(pbkrtest::vcovAdj(x), error = function(e) NULL)
  }
  # ML fits and failed adjustments go to lmerTest for its error or fallback
  if (is.null(vcov_adjusted)) {
    return(vapply(n_rows, row_df, numeric(1)))
  }
  vcov_unadjusted <- stats::vcov(x)
  vapply(
    n_rows,
    function(i) {
      if (anyNA(mm[i, ])) {
        return(row_df(i))
      }
      tryCatch(
        pbkrtest::Lb_ddf(mm[i, ], V0 = vcov_unadjusted, Vadj = vcov_adjusted),
        error = function(e) row_df(i)
      )
    },
    numeric(1)
  )
}


.mmrm_df_per_obs <- function(x, data = NULL) {
  check_if_installed("mmrm")
  if (is.null(data)) {
    data <- get_data(x, verbose = FALSE)
  }
  if (!inherits(data, "data.frame")) {
    format_error("The `data` argument should be a data frame.")
  }
  # the model matrix of mmrm models requires the response, which data grids
  # usually do not have. we use a fake response, as for standard errors
  resp <- find_response(x, combine = FALSE)
  if (!all(resp %in% colnames(data))) {
    data[resp] <- 0
  }
  mm <- get_modelmatrix(x, data = data)
  # `df_1d()` uses the method that was chosen when fitting the model, e.g.
  # Satterthwaite or Kenward-Roger
  vapply(
    seq_len(nrow(mm)),
    function(i) mmrm::df_1d(x, mm[i, ])$df,
    numeric(1)
  )
}


.get_predicted_se_to_ci_zeroinfl <- function(
  x,
  predictions = NULL,
  se = NULL,
  ci = 0.95,
  link_inv = NULL,
  ...
) {
  # validation checks
  if (is.null(predictions)) {
    return(data.frame(SE = se))
  }

  if (is.null(ci)) {
    return(data.frame(CI_low = predictions, CI_high = predictions))
  } # Same as predicted

  # Return NA
  if (is.null(se)) {
    se <- ci_low <- ci_high <- rep(NA, length(predictions))

    # Get CI
    # TODO: Does this cover all the model families?
  } else {
    crit_val <- stats::qnorm(p = (1 + ci) / 2)

    if (length(predictions) != length(se)) {
      # multiple length?
      if (length(predictions) %% length(se) == 0) {
        # for multiple length, SE and predictions may match, could be intended?
        # could there be any cases where we have twice or x times the length of
        # predictions as standard errors?
        format_warning(
          "Predictions and standard errors are not of the same length. Please check if you need the `data` argument."
        ) # nolint
      } else {
        format_error(
          "Predictions and standard errors are not of the same length. Please specify the `data` argument."
        )
      }
    }

    ci_low <- link_inv(predictions - (se * crit_val))
    ci_high <- link_inv(predictions + (se * crit_val))
  }

  data.frame(SE = se, CI_low = ci_low, CI_high = ci_high)
}


# Get PI ------------------------------------------------------------------

# Family for which `get_predicted()` computes prediction intervals of models
# that provide only standard errors of the linear predictor (GAMs, glmmTMB).
# Gaussian with identity link: normal intervals with the residual variance
# added. Binomial and Poisson: quantiles of the response distribution, as
# for `glm` and `merMod` models. Other families: `NULL`.
.get_predicted_pi_family <- function(x) {
  if (inherits(x, c("gamm", "list")) && !is.null(x$gam)) {
    x <- x$gam
  }
  model_family <- .safe(stats::family(x))
  if (is.null(model_family) || isTRUE(.safe(model_info(x, verbose = FALSE)$is_zero_inflated))) {
    return(NULL)
  }
  if (identical(model_family$family, "gaussian") && identical(model_family$link, "identity")) {
    return("gaussian")
  }
  if (model_family$family %in% c("binomial", "poisson")) {
    return(model_family$family)
  }
  NULL
}


.get_predicted_pi_glm <- function(x, predictions, ci = 0.95, data = NULL, verbose = TRUE, ...) {
  info <- model_info(x)
  linkfun <- link_function(x)
  linkinv <- link_inverse(x)
  alpha <- 1 - ci
  prob <- c(alpha / 2, 1 - alpha / 2)

  if (info$is_binomial) {
    p <- linkinv(predictions)
    size <- .get_predicted_binomial_size(x, length(predictions), data, verbose)
    # quantiles of the number of successes, divided by the number of trials,
    # so that they are on the scale of the predicted probabilities
    ci_low <- stats::qbinom(prob[1], size = size, prob = p) / size
    ci_high <- stats::qbinom(prob[2], size = size, prob = p) / size
  } else if (info$is_poisson) {
    rate <- linkinv(predictions)
    ci_low <- stats::qpois(prob[1], lambda = rate)
    ci_high <- stats::qpois(prob[2], lambda = rate)
  } else {
    # Gamma: variance is `dispersion * mean^2`, so shape is `1 / dispersion`
    # and scale is `mean * dispersion`
    mu <- linkinv(predictions)
    dispersion <- get_dispersion(x, verbose = FALSE)
    ci_low <- stats::qgamma(prob[1], shape = 1 / dispersion, scale = mu * dispersion)
    ci_high <- stats::qgamma(prob[2], shape = 1 / dispersion, scale = mu * dispersion)
  }

  data.frame(
    CI_low = linkfun(ci_low),
    CI_high = linkfun(ci_high)
  )
}


# prediction intervals are available for gaussian, binomial, Poisson and Gamma
# models. For other families, we return confidence intervals and warn.
.get_predicted_pi_fallback <- function(x, ci_type, se = NULL, vcov = NULL, verbose = TRUE) {
  if (
    ci_type != "prediction" ||
      !is.null(se) ||
      (!is.null(vcov) && is.matrix(vcov)) ||
      .get_predicted_pi_glm_family(x) ||
      isTRUE(.safe(model_info(x, verbose = FALSE)$is_linear))
  ) {
    return(ci_type)
  }
  if (verbose) {
    family_name <- .safe(get_family(x)$family)
    if (is.null(family_name)) {
      family_name <- class(x)[1]
    }
    format_warning(
      paste0(
        "Prediction intervals are not available for models with family `",
        family_name,
        "`."
      ),
      "Returning confidence intervals."
    )
  }
  "confidence"
}


.get_predicted_pi_glm_family <- function(x) {
  family_name <- .safe(get_family(x)$family)
  isTRUE(family_name %in% c("gaussian", "binomial", "quasibinomial", "poisson", "quasipoisson", "Gamma"))
}


# Number of trials of binomial models. This is 1 for binary responses. For
# `cbind(successes, failures)` responses, it is the sum of both columns of
# `data`, and for proportions with prior weights, it is the weights. If the
# number of trials is not available in `data`, we use 1 and warn.
.get_predicted_binomial_size <- function(x, n, data = NULL, verbose = TRUE) {
  lhs <- .safe(stats::formula(x)[[2]])
  size <- NULL
  if (!is.null(lhs) && inherits(data, "data.frame")) {
    if (is.call(lhs) && identical(as.character(lhs[[1]]), "cbind")) {
      size <- .safe(rowSums(as.matrix(eval(lhs, data, environment(stats::formula(x))))))
    } else if (all(all.vars(lhs) %in% names(data))) {
      prior_weights <- .safe(as.numeric(stats::weights(x, type = "prior")))
      if (length(prior_weights) == n) {
        size <- prior_weights
      }
    }
  }
  if (length(size) == n && !anyNA(size) && all(size > 0)) {
    return(size)
  }
  aggregated <- (!is.null(lhs) && is.call(lhs) && identical(as.character(lhs[[1]]), "cbind")) ||
    isTRUE(any(.safe(stats::weights(x, type = "prior")) != 1))
  if (aggregated && isTRUE(verbose)) {
    format_warning(
      "The number of trials of the binomial response is not available in `data`.",
      "Prediction intervals assume one trial per observation."
    )
  }
  1
}


# Interval helpers --------------------------------------------------------

.get_predicted_se_from_iter <- function(iter, dispersion_method = "SD") {
  reshaped_data <- as.data.frame(t(iter)) # Reshape

  # Dispersion
  if (is.character(dispersion_method)) {
    dispersion_method <- match.arg(tolower(dispersion_method), c("sd", "mad"))
    if (dispersion_method == "sd") {
      se <- apply(reshaped_data, 2, stats::sd)
    } else if (dispersion_method == "mad") {
      se <- apply(reshaped_data, 2, stats::mad)
    } else {
      format_error("`dispersion_method` argument not recognized.")
    }
  } else {
    se <- apply(reshaped_data, 2, dispersion_method)
  }
  data.frame(SE = se, row.names = seq_along(se))
}


.get_predicted_ci_from_iter <- function(iter, ci = 0.95, ci_method = "quantile") {
  # Interval
  ci_method <- match.arg(
    tolower(ci_method),
    c("quantile", "hdi", "eti", "spi", "bci", "satterthwaite", "normal", "wald")
  )

  if (ci_method == "quantile") {
    out <- data.frame(Parameter = seq_len(nrow(iter)))
    for (i in ci) {
      temp <- data.frame(
        CI_low = apply(iter, 1, stats::quantile, probs = (1 - i) / 2, na.rm = TRUE),
        CI_high = apply(iter, 1, stats::quantile, probs = (1 + i) / 2, na.rm = TRUE)
      )
      names(temp) <- paste0(c("CI_low_", "CI_high_"), i)
      out <- cbind(out, temp)
    }
    if (length(ci) == 1) names(out) <- c("Parameter", "CI_low", "CI_high")
  } else {
    check_if_installed(c("bayestestR", "datawizard"))
    out <- as.data.frame(bayestestR::ci(
      as.data.frame(t(iter)),
      ci = ci,
      method = ci_method
    ))
    if (length(ci) > 1L) out <- datawizard::reshape_ci(out)
  }
  out$Parameter <- out$CI <- NULL
  row.names(out) <- NULL
  out
}
