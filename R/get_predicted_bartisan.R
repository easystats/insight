# bartisan ---------------------------------------------------------------
# =======================================================================

# A forest has no coefficients, so predictions are summaries of the posterior
# draws of the rstantools methods of bartisan, as for models from rstanarm and
# brms. get_predicted.stanreg() cannot be reused, because the arguments it
# passes on are matched to those of predict.bartisan_fit().

#' @export
get_predicted.bartisan_fit <- function(
  x,
  data = NULL,
  predict = "expectation",
  iterations = NULL,
  ci = NULL,
  ci_method = NULL,
  verbose = TRUE,
  ...
) {
  check_if_installed("rstantools")

  if (is.null(ci_method)) {
    ci_method <- "quantile"
  }
  ci_method <- validate_argument(tolower(ci_method), c("quantile", "eti", "hdi"))

  # resolves `type`, and aliases such as "response" and "predicted", into `predict`
  my_args <- .get_predicted_args(
    x,
    data = data,
    predict = predict,
    ci = ci,
    verbose = verbose,
    ...
  )
  predict <- my_args$predict
  predict <- validate_argument(predict, c("expectation", "link", "prediction"))

  # .get_predicted_args() fills in missing data with the model frame, but
  # bartisan predicts from its stored in-sample fits only when `newdata` is NULL
  dots <- list(...)
  if (is.null(data)) {
    data <- dots$newdata
  }

  # remaining arguments, such as `offset` and `weights`, go on to bartisan,
  # except those set here or that bartisan would read differently
  dots[c("newdata", "type", "draws", "transform")] <- NULL

  draw_function <- switch(
    predict,
    link = rstantools::posterior_linpred,
    prediction = rstantools::posterior_predict,
    rstantools::posterior_epred
  )
  draws <- do.call(draw_function, c(list(x, newdata = data), dots))

  # families with more than one linear predictor have no single link scale
  if (!is.numeric(draws) || is.null(dim(draws))) {
    format_error(sprintf(
      "`predict = \"%s\"` is not available for this model's family.",
      predict
    ))
  }

  # `iterations` is the number of draws to use, spread evenly over the chains
  if (!is.null(iterations) && iterations < nrow(draws)) {
    keep <- unique(round(seq(1, nrow(draws), length.out = iterations)))
    draws <- if (length(dim(draws)) == 3L) {
      draws[keep, , , drop = FALSE]
    } else {
      draws[keep, , drop = FALSE]
    }
  }

  predictions <- .get_predicted_centrality_from_draws(
    x,
    iter = draws,
    datagrid = data,
    ...
  )

  ci_data <- get_predicted_ci(
    x,
    predictions = predictions,
    data = data,
    ci = ci,
    ci_method = ci_method,
    ...
  )

  .get_predicted_out(
    predictions,
    my_args = list(data = data, ci = ci, predict = predict),
    ci_data = ci_data
  )
}
