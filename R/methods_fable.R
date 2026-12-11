# Methods for time series models of class `mdl_ts` (package *fable*), as
# returned by `fabletools::model()`. Each column of the resulting "mable" is a
# list of `mdl_ts` objects.

#' @export
model_info.mdl_ts <- function(x, verbose = TRUE, ...) {
  .retrieve_model_info(x, fitfam = "gaussian", verbose = verbose, ...)
}


#' @export
find_formula.mdl_ts <- function(x, verbose = TRUE, ...) {
  f <- .safe(stats::as.formula(x$model$formula, env = globalenv()))
  # models without formula interface, e.g. `ETS(y)`, have only a response
  if (is.null(f)) {
    resp <- .safe(all.vars(x$response[[1]]))
    if (is.null(resp) || length(resp) != 1L) {
      return(NULL)
    }
    f <- stats::as.formula(paste(resp, "~ 1"), env = globalenv())
  }
  .find_formula_return(list(conditional = f), verbose = verbose)
}


#' @export
find_parameters.mdl_ts <- function(x, flatten = FALSE, ...) {
  p <- get_parameters(x, verbose = FALSE)
  if (is.null(p)) {
    return(NULL)
  }
  l <- list(conditional = p$Parameter)
  if (flatten) unique(unlist(l, use.names = FALSE)) else l
}


#' @export
get_data.mdl_ts <- function(x, ...) {
  out <- as.data.frame(x$data)
  rownames(out) <- NULL
  out
}


#' @export
n_obs.mdl_ts <- function(x, ...) {
  NROW(x$data)
}


#' @export
link_function.mdl_ts <- function(x, ...) {
  stats::gaussian(link = "identity")$linkfun
}


#' @export
link_inverse.mdl_ts <- function(x, ...) {
  stats::gaussian(link = "identity")$linkinv
}
