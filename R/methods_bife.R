# Average partial effects from package *bife*: objects of class `bifeAPEs`
# (from `bife::get_APEs()`). They store the effects (`delta`) and their
# covariance matrix, but neither the model family nor the data. `summary()` of
# such an object is a matrix of class `summary.bifeAPEs`.

#' @export
model_info.bifeAPEs <- function(x, ...) {
  # average partial effects are on the response scale (e.g. probabilities for
  # a logit model), so they are treated as linear coefficients
  .retrieve_model_info(x, fitfam = "gaussian", ...)
}


#' @export
get_statistic.bifeAPEs <- function(x, ...) {
  out <- data.frame(
    Parameter = names(x$delta),
    Statistic = as.vector(x$delta / sqrt(diag(x$vcov))),
    stringsAsFactors = FALSE,
    row.names = NULL
  )
  attr(out, "statistic") <- find_statistic(x)
  out
}


#' @export
model_info.summary.bifeAPEs <- model_info.bifeAPEs
