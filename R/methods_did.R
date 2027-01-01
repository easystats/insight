# Models from package *did*: objects of class `MP` (from `att_gt()`) and
# `AGGTEobj` (from `aggte()`). Parameters are group-time average treatment
# effects, or the aggregated effects.

#' @export
model_info.MP <- function(x, ...) {
  .retrieve_model_info(x, fitfam = "gaussian", ...)
}

#' @export
model_info.AGGTEobj <- model_info.MP


#' @export
find_formula.MP <- function(x, verbose = TRUE, ...) {
  yname <- x$DIDparams$yname
  rhs <- x$DIDparams$xformla
  if (is.null(yname)) {
    return(NULL)
  }
  rhs <- if (is.null(rhs)) "1" else paste(deparse(rhs[[2L]]), collapse = " ")
  f <- list(conditional = stats::as.formula(paste(yname, "~", rhs)))
  .find_formula_return(f, verbose = verbose)
}

#' @export
find_formula.AGGTEobj <- find_formula.MP


#' @export
get_data.MP <- function(x, ...) {
  out <- x$DIDparams$data
  if (is.null(out)) {
    return(NULL)
  }
  as.data.frame(out, stringsAsFactors = FALSE)
}

#' @export
get_data.AGGTEobj <- get_data.MP


# parameters -----------------------------------------------------------------

.did_estimates <- function(x) {
  if (inherits(x, "MP")) {
    out <- data.frame(
      Parameter = paste0("g", x$group, ".t", x$t),
      Estimate = x$att,
      SE = x$se,
      stringsAsFactors = FALSE
    )
  } else if (is.null(x$egt)) {
    out <- data.frame(
      Parameter = "ATT",
      Estimate = x$overall.att,
      SE = x$overall.se,
      stringsAsFactors = FALSE
    )
  } else {
    prefix <- switch(x$type, group = "g", calendar = "t", "e")
    out <- data.frame(
      Parameter = paste0(prefix, x$egt),
      Estimate = x$att.egt,
      SE = x$se.egt,
      stringsAsFactors = FALSE
    )
  }
  out
}

#' @export
get_parameters.MP <- function(x, ...) {
  .did_estimates(x)[c("Parameter", "Estimate")]
}

#' @export
get_parameters.AGGTEobj <- get_parameters.MP

#' @export
find_parameters.MP <- function(x, flatten = FALSE, ...) {
  pars <- list(conditional = .did_estimates(x)$Parameter)
  if (flatten) unlist(pars, use.names = FALSE) else pars
}

#' @export
find_parameters.AGGTEobj <- find_parameters.MP

#' @export
get_statistic.MP <- function(x, ...) {
  est <- .did_estimates(x)
  out <- data.frame(
    Parameter = est$Parameter,
    Statistic = est$Estimate / est$SE,
    stringsAsFactors = FALSE
  )
  attr(out, "statistic") <- "z-statistic"
  out
}

#' @export
get_statistic.AGGTEobj <- get_statistic.MP

#' @export
find_statistic.MP <- function(x, ...) "z-statistic"

#' @export
find_statistic.AGGTEobj <- find_statistic.MP

#' @export
get_varcov.MP <- function(x, ...) {
  .check_get_varcov_dots(x, ...)
  out <- as.matrix(x$V_analytical)
  dimnames(out) <- list(.did_estimates(x)$Parameter, .did_estimates(x)$Parameter)
  out
}

#' @export
n_obs.MP <- function(x, ...) x$n

#' @export
n_obs.AGGTEobj <- function(x, ...) x$DIDparams$n
