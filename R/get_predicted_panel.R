# panel data models: plm (package plm) and wbm (package panelr)
# =======================================================================
# The model matrices of these models are transformed (e.g., demeaned) and
# cannot be rebuilt from new data with `get_modelmatrix()`. We therefore rely
# on the `predict()` methods of the packages. These do not return standard
# errors, so no confidence intervals are computed.

#' @export
get_predicted.plm <- function(
  x,
  data = NULL,
  predict = "expectation",
  ci = NULL,
  verbose = TRUE,
  ...
) {
  .get_predicted_panel(
    x,
    data = data,
    predict = predict,
    ci = ci,
    use_type = FALSE,
    verbose = verbose,
    ...
  )
}


#' @export
get_predicted.wbm <- function(
  x,
  data = NULL,
  predict = "expectation",
  ci = NULL,
  verbose = TRUE,
  ...
) {
  .get_predicted_panel(
    x,
    data = data,
    predict = predict,
    ci = ci,
    use_type = TRUE,
    verbose = verbose,
    ...
  )
}


#' @export
get_predicted.wblm <- get_predicted.wbm


.get_predicted_panel <- function(x, data, predict, ci, use_type, verbose, ...) {
  if (!is.null(predict)) {
    predict <- match.arg(predict, choices = c("expectation", "link"))
  } else {
    predict <- "expectation"
  }
  if (!is.null(ci) && isTRUE(verbose)) {
    format_warning(
      "Confidence intervals are not available for this model class. Argument `ci` is ignored."
    )
  }

  my_args <- list(object = x)
  if (!is.null(data)) {
    my_args[["newdata"]] <- data
  }
  if (use_type) {
    my_args[["type"]] <- ifelse(predict == "expectation", "response", "link")
  }
  dots <- list(...)
  dots <- dots[names(dots) %in% "na.action"]

  predictions <- do.call("predict", c(my_args, dots))
  # keep names of the predictions out of the result, to return a plain vector
  predictions <- as.vector(predictions)

  .get_predicted_out(
    predictions,
    my_args = list(data = data, ci = NULL, predict = predict),
    ci_data = NULL
  )
}
