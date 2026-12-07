# fastglm ---------------------------------------------------------------
# =======================================================================

# Predictions and their standard errors come from the predict() methods of
# fastglm, which use the delta method. Confidence intervals are formed on the
# log scale for means and on the logit scale for probabilities, so that they
# stay within the range of the predictions.

# hurdle, zero-inflated, two-part and zero-truncated count models

#' @export
get_predicted.fastglm_hurdle <- function(
  x,
  data = NULL,
  predict = "expectation",
  ci = NULL,
  verbose = TRUE,
  ...
) {
  # "expectation" is the mean of the response, which combines both components
  # of hurdle, zero-inflated and two-part models; "link" is the linear
  # predictor of the count component
  type_arg <- .fastglm_predict_type(
    x,
    predict,
    list(...),
    c(expectation = "response", link = "link"),
    not_available = c("prediction", "classification")
  )
  pred <- .fastglm_predict(x, data, type_arg, ci)

  # two-component models return the linear predictors of both components
  if (is.matrix(pred$fit) && "count" %in% colnames(pred$fit)) {
    count_column <- which(colnames(pred$fit) == "count")
    pred$fit <- pred$fit[, count_column]
    if (!is.null(pred$se.fit)) {
      pred$se.fit <- pred$se.fit[, count_column]
    }
  }

  ci_scale <- switch(
    type_arg,
    link = "identity",
    zero = ,
    binary = ,
    prob = "logit",
    "log"
  )
  ci_data <- .fastglm_ci_data(pred, ci, ci_scale)

  .get_predicted_out(
    pred$fit,
    my_args = list(data = data, ci = ci, predict = predict),
    ci_data = ci_data
  )
}

#' @export
get_predicted.fastglm_zi <- get_predicted.fastglm_hurdle

#' @export
get_predicted.fastglm_truncated <- get_predicted.fastglm_hurdle


# ordinal and multinomial models

#' @export
get_predicted.fastglm_ordinal <- function(
  x,
  data = NULL,
  predict = "expectation",
  ci = NULL,
  verbose = TRUE,
  ...
) {
  # "expectation" gives the probability of each response category,
  # "classification" the most probable category
  type_arg <- .fastglm_predict_type(
    x,
    predict,
    list(...),
    c(expectation = "probability", classification = "class", link = "link"),
    not_available = "prediction"
  )
  pred <- .fastglm_predict(x, data, type_arg, ci)

  ci_scale <- switch(
    type_arg,
    probability = ,
    response = ,
    cumulative = "logit",
    "identity"
  )
  ci_data <- .fastglm_ci_data(pred, ci, ci_scale)

  out <- .get_predicted_out(
    pred$fit,
    my_args = list(data = data, ci = ci, predict = predict)
  )
  # predictions for several response levels are reshaped to long format, which
  # drops attributes, so the intervals are added afterwards
  if (!is.null(ci_data)) {
    attr(out, "ci_data") <- ci_data
  }
  out
}

#' @export
get_predicted.fastglm_multinom <- get_predicted.fastglm_ordinal


# helper ----------------------------------------------------------------

.fastglm_predict_type <- function(x, predict, dots, types, not_available = NULL) {
  if (is.null(predict)) {
    if (is.null(dots$type)) {
      format_error("Please specify the `predict` argument.")
    }
    return(dots$type)
  }
  if (predict %in% not_available) {
    format_error(sprintf(
      "`predict = \"%s\"` is not available for models of class `%s`.",
      predict,
      class(x)[1]
    ))
  }
  if (predict %in% names(types)) {
    types[[predict]]
  } else {
    # other values are passed to the `type` argument of `predict()`
    predict
  }
}


.fastglm_predict <- function(x, data, type, ci) {
  se_fit <- !is.null(ci) && type != "class"
  pred <- stats::predict(x, newdata = data, type = type, se.fit = se_fit)

  if (se_fit) {
    fit <- pred$fit
    se <- pred$se.fit
  } else {
    fit <- pred
    se <- NULL
  }

  # drop attributes such as the prediction type, but keep matrix dimensions
  # and factors of predicted classes
  if (is.numeric(fit) && !is.matrix(fit)) {
    fit <- as.vector(fit)
  }
  list(fit = fit, se.fit = se)
}


.fastglm_ci_data <- function(pred, ci, scale) {
  if (is.null(ci) || is.null(pred$se.fit)) {
    return(NULL)
  }
  fit <- pred$fit
  se <- pred$se.fit
  crit <- stats::qnorm((1 + ci) / 2)

  # the standard error on the scale of the interval follows from the delta method
  if (scale == "log") {
    se_scale <- se / fit
    ci_low <- exp(log(fit) - crit * se_scale)
    ci_high <- exp(log(fit) + crit * se_scale)
  } else if (scale == "logit") {
    se_scale <- se / (fit * (1 - fit))
    ci_low <- stats::plogis(stats::qlogis(fit) - crit * se_scale)
    ci_high <- stats::plogis(stats::qlogis(fit) + crit * se_scale)
  } else {
    ci_low <- fit - crit * se
    ci_high <- fit + crit * se
  }

  out <- data.frame(
    SE = as.vector(se),
    CI_low = as.vector(ci_low),
    CI_high = as.vector(ci_high)
  )

  # predictions for several response levels are returned in long format
  if (is.matrix(fit)) {
    out <- cbind(
      Row = rep(seq_len(nrow(fit)), times = ncol(fit)),
      Response = rep(colnames(fit), each = nrow(fit)),
      out,
      stringsAsFactors = FALSE
    )
  }
  out
}
