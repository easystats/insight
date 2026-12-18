# Mixed Models (lme4, glmmTMB, MixMod, ...) -----------------------------
# =======================================================================

#' @rdname get_predicted
#' @export
get_predicted.lmerMod <- function(
  x,
  data = NULL,
  predict = "expectation",
  ci = NULL,
  ci_method = NULL,
  include_random = "default",
  iterations = NULL,
  verbose = TRUE,
  ...
) {
  # Sanitize input
  my_args <- .get_predicted_args(
    x,
    data = data,
    predict = predict,
    ci = ci,
    ci_method = ci_method,
    include_random = include_random,
    verbose = verbose,
    ...
  )

  # Make prediction only using random if only random
  if (all(names(my_args$data) %in% find_random(x, flatten = TRUE))) {
    random.only <- TRUE
  } else {
    random.only <- FALSE
  }

  # predict() for nlmer models fails for new data, so we use the model data
  predict_data <- if (inherits(x, "nlmerMod") && is.null(data)) NULL else my_args$data

  # Prediction function
  predict_function <- function(x, ...) {
    stats::predict(
      x,
      newdata = predict_data,
      type = my_args$type,
      re.form = my_args$re.form,
      random.only = random.only,
      allow.new.levels = my_args$allow_new_levels,
      ...
    )
  }

  # 1. step: predictions
  if (is.null(iterations)) {
    predictions <- predict_function(x)
  } else {
    predictions <- .get_predicted_boot(
      x,
      data = my_args$data,
      predict_function = predict_function,
      iterations = iterations,
      verbose = verbose,
      ...
    )
  }

  # 2. step: confidence intervals
  ci_data <- get_predicted_ci(
    x,
    predictions,
    data = my_args$data,
    ci = ci,
    ci_method = ci_method,
    ci_type = my_args$ci_type,
    ...
  )

  # 3. step: back-transform
  out <- .get_predicted_transform(
    x,
    predictions,
    my_args,
    ci_data,
    verbose = verbose,
    ...
  )

  # 4. step: final preparation
  .get_predicted_out(out$predictions, my_args = my_args, ci_data = out$ci_data)
}

#' @export
get_predicted.merMod <- get_predicted.lmerMod


# nlme ------------------------------------------------------------------
# =======================================================================

#' @export
get_predicted.lme <- function(
  x,
  data = NULL,
  predict = "expectation",
  ci = NULL,
  ci_type = "confidence",
  ci_method = NULL,
  dispersion_method = "sd",
  vcov = NULL,
  vcov_args = NULL,
  verbose = TRUE,
  ...
) {
  dots <- list(...)
  if (is.null(data) && !is.null(dots$newdata)) {
    data <- dots$newdata
  }
  # gnls models have no terms, so they use the default method
  if (inherits(x, "gnls")) {
    return(get_predicted.default(
      x,
      data = data,
      predict = predict,
      ci = ci,
      ci_type = ci_type,
      ci_method = ci_method,
      dispersion_method = dispersion_method,
      vcov = vcov,
      vcov_args = vcov_args,
      verbose = verbose,
      ...
    ))
  }
  # predict() for lme and gls stops for rows with missing values or with factor
  # levels that the model data does not have, so we predict the other rows only.
  # Without new data, .get_predicted_args() uses the model data.
  bad_rows <- FALSE
  predict_data <- NULL
  if (!is.null(data)) {
    data <- as.data.frame(data)
    bad_rows <- .lme_unusable_rows(x, data, verbose = verbose)
    if (all(bad_rows)) {
      return(NULL)
    }
    predict_data <- data[!bad_rows, , drop = FALSE]
  }

  my_args <- .get_predicted_args(
    x,
    data = predict_data,
    predict = predict,
    verbose = verbose,
    ...
  )

  # 1. step: predictions. An explicit `level` is used as given. Else, if
  # grouping columns are missing or have new levels, .get_predicted_args()
  # sets them to NA, and we return population-level predictions, as for lme4
  # models
  predict_args <- list(x, newdata = my_args$data)
  if (inherits(x, "lme")) {
    if (!is.null(dots$level)) {
      predict_args$level <- dots$level
    } else if (isFALSE(my_args$include_random)) {
      predict_args$level <- 0
    }
  }
  predictions <- .safe(do.call(stats::predict, predict_args))
  if (is.null(predictions)) {
    if (isTRUE(verbose)) {
      format_warning(
        paste0("Could not compute predictions for model of class `", class(x)[1], "`.")
      )
    }
    return(NULL)
  }

  # 2. step: confidence intervals. The standard errors of nlme models depend
  # on the level of the predictions
  ci_args <- list(
    x,
    predictions,
    data = my_args$data,
    ci = ci,
    ci_type = my_args$ci_type,
    ci_method = ci_method,
    vcov = vcov,
    vcov_args = vcov_args,
    verbose = verbose
  )
  if (inherits(x, "nlme")) {
    dots$level <- predict_args$level
  }
  ci_data <- .safe(do.call(get_predicted_ci, c(ci_args, dots)))

  # 3. step: back-transform, 4. step: final preparation
  out <- .get_predicted_transform(x, predictions, my_args = my_args, ci_data, verbose = verbose, ...)
  out <- .get_predicted_out(out$predictions, my_args = my_args, ci_data = out$ci_data)
  if (!any(bad_rows)) {
    return(out)
  }

  # return one row per row of `data`, with NA for the rows we did not predict
  expand_rows <- function(values) {
    full <- rep(NA, nrow(data))
    full[!bad_rows] <- values
    full
  }
  predictions <- expand_rows(as.vector(out))
  attributes(predictions) <- attributes(out)[setdiff(names(attributes(out)), "names")]
  ci_data <- attr(out, "ci_data")
  if (!is.null(ci_data)) {
    attr(predictions, "ci_data") <- as.data.frame(lapply(ci_data, expand_rows))
  }
  attr(predictions, "data") <- data
  predictions
}

#' @export
get_predicted.gls <- get_predicted.lme


# rows of `data` with missing values or factor levels that the model data does
# not have. We only check the columns of the fixed effects, because
# .get_predicted_args() sets missing grouping columns to NA.
.lme_unusable_rows <- function(x, data, verbose = TRUE) {
  model_data <- get_data(x, verbose = FALSE)
  if (inherits(x, "nlme")) {
    # nlme models have no terms. The fixed-effect variables are the covariates
    # of the parameter formulas and the variables of the nonlinear model, less
    # the parameter names, which `data` can also have as columns.
    f <- find_formula(x, verbose = FALSE)
    model_vars <- setdiff(
      c(all.vars(f$conditional[[3]]), all.vars(f$nonlinear)),
      names(x$plist)
    )
  } else {
    model_vars <- all.vars(stats::delete.response(stats::terms(x)))
  }
  fixed_vars <- intersect(model_vars, colnames(data))
  bad_rows <- rep(FALSE, nrow(data))
  bad_columns <- NULL
  for (i in fixed_vars) {
    bad <- is.na(data[[i]])
    if (is.factor(model_data[[i]]) || is.character(model_data[[i]])) {
      bad <- bad | !as.character(data[[i]]) %in% levels(factor(model_data[[i]]))
    }
    if (any(bad)) {
      bad_rows <- bad_rows | bad
      bad_columns <- c(bad_columns, i)
    }
  }
  if (any(bad_rows) && isTRUE(verbose)) {
    format_warning(paste0(
      "Could not compute predictions for ",
      sum(bad_rows),
      " row(s) of `data`, because of missing values or factor levels",
      " that are not in the model data, in ",
      toString(paste0("`", bad_columns, "`")),
      ".",
      if (!all(bad_rows)) " The predictions for these rows are `NA`."
    ))
  }
  bad_rows
}


# glmmTMB ---------------------------------------------------------------
# =======================================================================

#' @export
get_predicted.glmmTMB <- function(
  x,
  data = NULL,
  predict = "expectation",
  ci = NULL,
  include_random = "default",
  iterations = NULL,
  verbose = TRUE,
  ...
) {
  # ordinal family: "expectation" returns per-category probabilities (like
  # `clm`), not `plogis()` of the linear predictor. As in `.get_predicted_args()`,
  # a `type` argument takes precedence over `predict`
  dots <- list(...)
  if (.is_glmmtmb_ordinal(x)) {
    if (is.null(dots$type)) {
      requested <- predict[1]
    } else {
      requested <- dots$type[1]
    }
    ordinal_types <- c(
      "expectation",
      "expected",
      "response",
      "prediction",
      "predicted",
      "classification",
      "probs"
    )
    if (isTRUE(requested %in% ordinal_types)) {
      if (!is.null(iterations) && verbose) {
        format_warning(
          "Bootstrapped predictions are currently not supported for `glmmTMB` models with `ordinal()` family.",
          "Ignoring the `iterations` argument."
        )
      }
      return(.get_predicted_glmmtmb_ordinal(
        x,
        data = data,
        predict = predict,
        ci = ci,
        include_random = include_random,
        verbose = verbose,
        dots = dots
      ))
    }
  }

  # Gaussian intervals add residual variance to prediction variance.
  # Binomial and Poisson intervals use quantiles of the response distribution.
  gaussian_pi <- .is_glmmtmb_gaussian_identity(x)
  discrete_pi <- isTRUE(.get_predicted_pi_family(x) %in% c("binomial", "poisson"))
  if (
    !is.null(predict) &&
      predict %in% c("prediction", "predicted", "classification") &&
      !((gaussian_pi || discrete_pi) && predict %in% c("prediction", "predicted"))
  ) {
    predict <- "expectation"
    if (verbose) {
      format_warning(
        "\"prediction\" and \"classification\" are currently not supported by the `predict` argument for `glmmTMB` models.",
        "Changing to `predict=\"expectation\"`."
      )
    }
  }

  # Sanitize input
  my_args <- .get_predicted_args(
    x,
    data = data,
    predict = predict,
    ci = ci,
    include_random = include_random,
    verbose = verbose,
    ...
  )

  # remove arguments that would be duplicated in the `predict()` calls
  pred_dots <- dots
  pred_dots[["newdata"]] <- NULL
  pred_dots[["type"]] <- NULL

  # Prediction function
  predict_function <- function(x, data, ...) {
    stats::predict(
      x,
      newdata = data,
      type = my_args$type,
      re.form = my_args$re.form,
      allow.new.levels = my_args$allow_new_levels,
      ...
    )
  }

  # 1. step: predictions
  rez <- predict_function(x, data = my_args$data, se.fit = TRUE)

  if (is.null(iterations)) {
    predictions <- as.numeric(rez$fit)
  } else {
    predictions <- do.call(
      .get_predicted_boot,
      c(
        list(
          x,
          data = my_args$data,
          predict_function = predict_function,
          iterations = iterations,
          verbose = verbose
        ),
        pred_dots
      )
    )
  }

  # "expectation" for zero-inflated? we need a special handling
  # for predictions and CIs here.

  # truncated families (hurdle models): `predict(type = "response")` returns
  # the mean of the truncated distribution, times the probability of a non-zero
  # from the zero-inflation component. The SE from `predict(se.fit = TRUE)`
  # refers to this quantity. Simulating from the conditional and
  # zero-inflation parameters and applying the inverse link would give
  # the untruncated mean, see #681. These models use the else-branch below.
  is_truncated_family <- isTRUE(my_args$info$is_hurdle)

  if (my_args$scale == "response" && my_args$info$is_zero_inflated && !is_truncated_family) {
    # intermediate step: prediction from ZI model, for non-truncated families!
    # for truncated family, behaviour in glmmTMB changed in 1.1.5  to correct
    # conditional and response predictions
    if (!my_args$info$is_hurdle) {
      # `data` can be NULL, and then glmmTMB re-reads the data object of the
      # model call, so we use the data from `.get_predicted_args()`
      zi_predictions <- do.call(
        stats::predict,
        c(
          list(x, newdata = my_args$data, type = "zprob", re.form = my_args$re.form),
          pred_dots
        )
      )
      predictions <- link_inverse(x)(predictions) * (1 - as.vector(zi_predictions))
    }

    # 2. and 3. step: confidence intervals and back-transform
    ci_data <- .simulate_zi_predictions(
      model = x,
      newdata = my_args$data,
      predictions = predictions,
      nsim = iterations,
      ci = ci
    )

    out <- list(predictions = predictions, ci_data = ci_data)
  } else {
    # 2. step: confidence or prediction intervals
    se <- .glmmtmb_prediction_se(x, rez$se.fit, my_args, gaussian_pi)
    if (discrete_pi && identical(my_args$ci_type, "prediction")) {
      ci_data <- get_predicted_ci(
        x,
        predictions,
        data = my_args$data,
        ci = ci,
        ci_type = "prediction",
        verbose = verbose
      )
    } else {
      ci_data <- .get_predicted_se_to_ci(
        x,
        predictions = predictions,
        se = se,
        ci = ci,
        verbose = verbose,
        ...
      )
    }

    # 3. step: back-transform
    out <- .get_predicted_transform(
      x,
      predictions,
      my_args,
      ci_data,
      verbose = verbose,
      ...
    )
  }

  # 4. step: final preparation
  .get_predicted_out(out$predictions, my_args = my_args, ci_data = out$ci_data)
}


.glmmtmb_prediction_se <- function(x, se, my_args, gaussian_pi) {
  prediction_interval <- gaussian_pi && identical(my_args$ci_type, "prediction")
  # For REML fits, `predict(se.fit = TRUE, re.form = NA)` of glmmTMB returns
  # standard errors that differ from the ones of the fixed-effects vcov (for
  # ML fits, they are identical; glmmTMB issues #983 and #1143). We use the
  # vcov for population-level predictions on the link scale. Standard errors
  # of conditional predictions (`re.form = NULL`) are close to the ones of ML
  # fits, so we keep them, also for prediction intervals.
  population_level <- .is_re_form_none(my_args$re.form)
  reml_population <- isTRUE(x$modelInfo$REML) &&
    population_level &&
    (identical(my_args$type, "link") || gaussian_pi)
  if (reml_population || (prediction_interval && population_level)) {
    se_fixed <- .safe(.glmmtmb_fixed_se(x, data = my_args$data))
    if (!is.null(se_fixed) && length(se_fixed) == length(se)) {
      se <- se_fixed
    }
  }
  if (prediction_interval) {
    # add the residual variance to the variance of the prediction
    se <- sqrt(se^2 + .glmmtmb_sigma(x, data = my_args$data, re.form = my_args$re.form)^2)
  }
  se
}


# `re.form = NA` and `re.form = ~0` both request population-level predictions
.is_re_form_none <- function(re.form) {
  identical(re.form, NA) ||
    (inherits(re.form, "formula") && identical(format(re.form), "~0"))
}


# gaussian family with identity link
.is_glmmtmb_gaussian_identity <- function(x) {
  model_family <- x$modelInfo$family
  identical(model_family$family, "gaussian") &&
    identical(model_family$link, "identity") &&
    !isTRUE(model_info(x, verbose = FALSE)$is_zero_inflated)
}


# Standard errors of the fixed-effects predictions, sqrt(diag(X V X')), with
# the conditional-model vcov, as for lme4 models. The terms carry the "predvars"
# attribute, so transformed predictors like `poly(x, 2)` or `log(x)` are
# evaluated on `data` with the coefficients of the fitted model.
.glmmtmb_fixed_se <- function(x, data) {
  tt <- stats::delete.response(
    stats::terms(x, component = "cond", fixed.only = TRUE)
  )
  # keep missing values, so that each row of `data` gets a standard error
  mf <- stats::model.frame(
    tt,
    data,
    na.action = stats::na.pass,
    xlev = stats::.getXlevels(tt, stats::model.frame(x))
  )
  mm <- stats::model.matrix(
    tt,
    mf,
    contrasts.arg = attr(stats::model.matrix(x), "contrasts")
  )
  vcovmat <- stats::vcov(x)$cond
  sqrt(rowSums((mm %*% vcovmat) * mm))
}


# Residual standard deviation of each observation. This is one value, unless
# the model has a dispersion formula, where `predict(type = "disp")` returns
# the standard deviation for each row of `data`.
.glmmtmb_sigma <- function(x, data = NULL, re.form = NULL) {
  resid_sd <- .safe(as.numeric(stats::predict(
    x,
    newdata = data,
    type = "disp",
    re.form = re.form,
    allow.new.levels = TRUE
  )))
  if (is.null(resid_sd) || anyNA(resid_sd)) {
    resid_sd <- get_sigma(x, verbose = FALSE)
  }
  # keep the length of the output if the residual SD is unavailable
  if (!length(resid_sd) || anyNA(resid_sd)) {
    resid_sd <- NA_real_
  }
  resid_sd
}


# GLMMadaptive: mixed_model (class MixMod) ------------------------------
# =======================================================================

#' @export
get_predicted.MixMod <- function(
  x,
  data = NULL,
  predict = "expectation",
  ci = NULL,
  include_random = "default",
  iterations = NULL,
  verbose = TRUE,
  ...
) {
  # validation checks
  if (!is.null(predict) && predict %in% c("prediction", "predicted", "classification")) {
    predict <- "expectation"
    if (verbose) {
      format_warning(
        "\"prediction\" and \"classification\" are currently not supported by the `predict` argument for `GLMMadaptive` models.",
        "Changing to `predict=\"expectation\"`."
      )
    }
  }

  # Sanitize input
  my_args <- .get_predicted_args(
    x,
    data = data,
    predict = predict,
    ci = ci,
    include_random = include_random,
    verbose = verbose,
    ...
  )

  # Prediction function
  predict_function <- function(x, data, ...) {
    stats::predict(
      x,
      newdata = data,
      type_pred = my_args$type,
      type = ifelse(isTRUE(my_args$include_random), "subject_specific", "mean_subject"),
      ...
    )
  }

  # 1. step: predictions
  rez <- predict_function(x, data = my_args$data)

  if (is.null(iterations)) {
    predictions <- as.numeric(rez)
  } else {
    predictions <- .get_predicted_boot(
      x,
      data = my_args$data,
      predict_function = predict_function,
      iterations = iterations,
      verbose = verbose,
      ...
    )
  }

  # "expectation" for zero-inflated? we need a special handling
  # for predictions and CIs here.

  if (my_args$scale == "response" && my_args$info$is_zero_inflated) {
    # 2. and 3. step: confidence intervals and back-transform
    ci_data <- .simulate_zi_predictions(
      model = x,
      newdata = data,
      predictions = predictions,
      nsim = iterations,
      ci = ci
    )
    out <- list(predictions = predictions, ci_data = ci_data)
  } else {
    # 2. step: confidence intervals
    ci_data <- get_predicted_ci(
      x,
      predictions,
      data = my_args$data[colnames(my_args$data) != find_response(x)],
      ci = ci,
      ci_type = my_args$ci_type,
      ...
    )

    # 3. step: back-transform
    out <- .get_predicted_transform(
      x,
      predictions,
      my_args,
      ci_data,
      verbose = verbose,
      ...
    )
  }

  # 4. step: final preparation
  .get_predicted_out(out$predictions, my_args = my_args, ci_data = out$ci_data)
}


# HGLM: mixed_model (class hglm) ------------------------------
# =============================================================

#' @export
get_predicted.hglm <- function(x, verbose = TRUE, ...) {
  # hglm only provide fitted values
  x$fv
}
