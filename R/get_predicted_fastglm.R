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
  dots <- list(...)
  if (is.null(data)) {
    data <- dots$newdata
  }

  # "expectation" is the mean of the response, which combines both components
  # of hurdle, zero-inflated and two-part models; "link" is the linear
  # predictor of the count component
  type_arg <- .fastglm_predict_type(
    x,
    predict,
    dots,
    c(expectation = "response", link = "link"),
    not_available = c("prediction", "classification")
  )
  ci <- .fastglm_check_ci_args(x, ci, dots, verbose)
  pred <- .fastglm_predict(x, data, type_arg, ci, dots, verbose)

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

  .fastglm_predicted_out(pred, data, ci, predict, ci_data)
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
  dots <- list(...)
  if (is.null(data)) {
    data <- dots$newdata
  }

  # "expectation" gives the probability of each response category,
  # "classification" the most probable category
  type_arg <- .fastglm_predict_type(
    x,
    predict,
    dots,
    c(expectation = "probability", classification = "class", link = "link"),
    not_available = "prediction"
  )
  ci <- .fastglm_check_ci_args(x, ci, dots, verbose)
  pred <- .fastglm_predict(x, data, type_arg, ci, dots, verbose)

  ci_scale <- switch(
    type_arg,
    probability = ,
    response = ,
    cumulative = "logit",
    "identity"
  )
  ci_data <- .fastglm_ci_data(pred, ci, ci_scale)

  .fastglm_predicted_out(pred, data, ci, predict, ci_data)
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


.fastglm_check_ci_args <- function(x, ci, dots, verbose) {
  if (is.null(ci)) {
    return(NULL)
  }
  # standard errors come from the predict() methods of fastglm, which use the
  # covariance matrix of the model
  unsupported <- NULL
  if (identical(dots$ci_type, "prediction")) {
    unsupported <- "Prediction intervals (`ci_type = \"prediction\"`) are"
  } else if (!is.null(dots$vcov)) {
    unsupported <- "The `vcov` argument is"
  } else if (!is.null(dots$vcov_args)) {
    unsupported <- "The `vcov_args` argument is"
  } else if (!is.null(dots$ci_method) && !identical(tolower(dots$ci_method), "wald")) {
    unsupported <- "The `ci_method` argument is"
  }
  if (is.null(unsupported)) {
    return(ci)
  }
  if (verbose) {
    format_alert(
      paste(
        unsupported,
        sprintf("not yet supported for models of class `%s`.", class(x)[1])
      ),
      "Only Wald confidence intervals based on `vcov()` of the model are available."
    )
  }
  NULL
}


.fastglm_predict <- function(x, data, type, ci, dots, verbose = TRUE) {
  # only arguments of the predict() method, such as `at` for count
  # probabilities or `offset`, are passed on, because some of these methods
  # reject arguments they don't use
  predict_method <- NULL
  for (model_class in class(x)) {
    predict_method <- utils::getS3method("predict", model_class, optional = TRUE)
    if (!is.null(predict_method)) {
      break
    }
  }
  allowed <- setdiff(
    names(formals(predict_method)),
    c("object", "newdata", "type", "se.fit", "...")
  )
  dots <- compact_list(dots[intersect(names(dots), allowed)])

  predict_fastglm <- function(newdata, se_fit) {
    do.call(
      stats::predict,
      c(list(x, newdata = newdata, type = type, se.fit = se_fit), dots)
    )
  }

  se_fit <- !is.null(ci) && type != "class"
  pred <- NULL
  if (se_fit) {
    # some types of predictions have no standard errors
    pred <- tryCatch(predict_fastglm(data, TRUE), error = function(e) {
      if (verbose) {
        format_alert(
          paste(
            "Confidence intervals could not be computed, because standard",
            "errors are not available."
          ),
          conditionMessage(e)
        )
      }
      NULL
    })
    se_fit <- !is.null(pred)
  }
  if (is.null(pred)) {
    pred <- predict_fastglm(data, FALSE)
  }

  if (se_fit) {
    fit <- pred$fit
    se <- pred$se.fit

    # when any row of `newdata` has missing values, fastglm returns standard
    # errors of zero for every row, so they are computed from the complete
    # rows; rows with a missing value in either component of a two-component
    # model have no standard error
    complete <- if (is.matrix(fit)) stats::complete.cases(fit) else !is.na(fit)
    if (!is.null(data) && !all(complete)) {
      se <- matrix(NA_real_, nrow = NROW(fit), ncol = NCOL(fit))
      if (any(complete)) {
        se[complete, ] <- predict_fastglm(data[complete, , drop = FALSE], TRUE)$se.fit
      }
      if (!is.matrix(fit)) {
        se <- as.vector(se)
      }
    }
  } else {
    fit <- pred
    se <- NULL
  }

  # count probabilities of zero-truncated models have no column names
  if (is.matrix(fit) && is.null(colnames(fit)) && identical(type, "prob")) {
    at <- dots$at
    if (is.null(at)) {
      at <- formals(predict_method)$at
    }
    colnames(fit) <- as.character(eval(at))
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
  fit <- as.vector(pred$fit)
  se <- as.vector(pred$se.fit)

  # the standard error on the scale of the interval follows from the delta method
  if (scale == "log") {
    to_scale <- log
    from_scale <- exp
    se_scale <- se / fit
  } else if (scale == "logit") {
    to_scale <- stats::qlogis
    from_scale <- stats::plogis
    se_scale <- se / (fit * (1 - fit))
  } else {
    to_scale <- from_scale <- identity
    se_scale <- se
  }

  # several confidence levels give one pair of limits per level, named as in
  # get_predicted_ci()
  out <- data.frame(SE = se)
  for (ci_level in ci) {
    crit <- stats::qnorm((1 + ci_level) / 2)
    limits <- data.frame(
      CI_low = from_scale(to_scale(fit) - crit * se_scale),
      CI_high = from_scale(to_scale(fit) + crit * se_scale)
    )
    if (length(ci) > 1L) {
      names(limits) <- paste0(names(limits), "_", ci_level)
    }
    out <- cbind(out, limits)
  }

  # predictions for several response levels are returned in long format
  if (is.matrix(pred$fit)) {
    out <- cbind(
      Row = rep(seq_len(nrow(pred$fit)), times = ncol(pred$fit)),
      Response = rep(colnames(pred$fit), each = nrow(pred$fit)),
      out,
      stringsAsFactors = FALSE
    )
  }
  out
}


.fastglm_predicted_out <- function(pred, data, ci, predict, ci_data) {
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
