#' @rdname get_predicted
#' @section Extended-support beta regression:
#' Expected values for extended-support beta regression from *betareg* are the
#' means of the censored response distribution. Confidence intervals use the
#' delta method and the covariance of all estimated parameters. Predictions on
#' new data require *betareg* 3.2-4 or later.
#'
#' @export
get_predicted.betareg <- function(
  x,
  data = NULL,
  predict = "expectation",
  ci = 0.95,
  ci_type = "confidence",
  ci_method = NULL,
  dispersion_method = "sd",
  vcov = NULL,
  vcov_args = NULL,
  verbose = TRUE,
  ...
) {
  dots <- list(...)
  requested <- if (is.null(dots$type)) predict else dots$type
  if (
    !isTRUE(x$dist %in% c("xbeta", "xbetax")) ||
      length(requested) == 0L || !requested[1L] %in% c("expectation", "expected", "response", "mean") ||
      !identical(ci_type, "confidence")
  ) {
    return(NextMethod())
  }

  my_args <- .get_predicted_args(
    x,
    data = data,
    predict = predict,
    ci = ci,
    verbose = verbose,
    ...
  )
  predict_response <- function(model) {
    do.call(
      stats::predict,
      compact_list(list(
        model,
        newdata = if (is.null(data)) dots$newdata else data,
        type = "response",
        na.action = dots$na.action
      ))
    )
  }

  # Censoring makes the response mean depend on more than the mean predictor.
  predictions <- predict_response(x)
  ci_data <- NULL
  if (!is.null(ci)) {
    se <- .get_predicted_se_extended_betareg(
      x,
      predict_response,
      predictions,
      vcov,
      vcov_args,
      verbose
    )
    ci_data <- get_predicted_ci.default(
      x,
      predictions,
      data = my_args$data,
      se = se,
      ci = ci,
      ci_method = ci_method,
      verbose = verbose
    )
  }
  .get_predicted_out(predictions, my_args = my_args, ci_data = ci_data)
}


.get_predicted_se_extended_betareg <- function(
  x,
  predict_response,
  predictions,
  vcov,
  vcov_args,
  verbose
) {
  valid <- is.finite(predictions)
  se <- rep(NA_real_, length(predictions))
  if (!any(valid)) {
    return(se)
  }

  coefs <- stats::coef(x, model = "full")
  covariance <- if (is.null(vcov)) {
    stats::vcov(x, model = "full")
  } else {
    get_varcov.default(x, verbose = verbose, vcov = vcov, vcov_args = vcov_args)
  }
  if (!identical(dim(covariance), rep(length(coefs), 2L))) {
    format_error(
      "The covariance matrix must include all extended beta regression coefficients."
    )
  }
  if (!is.null(rownames(covariance)) && !is.null(colnames(covariance))) {
    parameters <- text_remove_backticks(names(coefs))
    rows <- match(parameters, text_remove_backticks(rownames(covariance)))
    columns <- match(parameters, text_remove_backticks(colnames(covariance)))
    if (anyNA(rows) || anyNA(columns)) {
      format_error(
        "The covariance matrix names must match all extended beta regression coefficients."
      )
    }
    covariance <- covariance[rows, columns, drop = FALSE]
  }

  mu <- seq_along(x$coefficients$mu)
  phi <- length(mu) + seq_along(x$coefficients$phi)
  nu <- length(mu) + length(phi) + seq_along(x$coefficients$nu)
  predict_at <- function(parameters) {
    model <- x
    model$coefficients$mu[] <- parameters[mu]
    model$coefficients$phi[] <- parameters[phi]
    if (length(nu)) {
      model$coefficients$nu[] <- parameters[nu]
      # The covariance is on the log scale, while predict() uses nu.
      model$nu <- unname(exp(parameters[nu]))
    }
    predict_response(model)[valid]
  }

  se[valid] <- .get_predicted_se_delta(predict_at, coefs, covariance, sum(valid))
  se
}
