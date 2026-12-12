# Methods for models of class `unmarkedFit` (package *unmarked*). These S4
# objects have no `formula()`, `nobs()` or `family()` methods that insight can
# use. All fits have a "state" submodel (occupancy, abundance) and a "det"
# submodel (detection). Further submodels (e.g. colonization, extinction) are
# named as in the object. The state submodel is returned as component
# "conditional", the detection submodel as component "detection".

#' @export
model_info.unmarkedFit <- function(x, verbose = TRUE, ...) {
  link <- .unmarked_link(x)
  if (identical(link, "logit")) {
    fitfam <- "binomial"
  } else if (isTRUE(.safe(identical(x@mixture, "NB")))) {
    fitfam <- "negbin"
  } else {
    fitfam <- "poisson"
  }
  .retrieve_model_info(
    x,
    fitfam = fitfam,
    logit.link = identical(link, "logit"),
    link.fun = link,
    verbose = verbose,
    ...
  )
}


#' @export
find_formula.unmarkedFit <- function(x, verbose = TRUE, ...) {
  f <- lapply(x@formlist, function(i) stats::as.formula(i, env = globalenv()))
  names(f) <- .unmarked_component(names(f))
  # put the state submodel first
  f <- f[unique(c("conditional", names(f)))]
  .find_formula_return(compact_list(f), verbose = verbose)
}


#' @export
find_response.unmarkedFit <- function(x, combine = TRUE, ...) {
  # the response is the detection history matrix, which has no name
  NULL
}


#' @export
find_parameters.unmarkedFit <- function(x, flatten = FALSE, ...) {
  l <- lapply(.unmarked_estimates(x), function(i) names(i@estimates))
  names(l) <- .unmarked_component(names(l))
  if (flatten) unique(unlist(l, use.names = FALSE)) else l
}


#' @export
get_parameters.unmarkedFit <- function(x, component = "all", ...) {
  est <- .unmarked_estimates(x)
  names(est) <- .unmarked_component(names(est))
  out <- do.call(rbind, lapply(names(est), function(i) {
    data.frame(
      Parameter = names(est[[i]]@estimates),
      Estimate = unname(est[[i]]@estimates),
      Component = i,
      stringsAsFactors = FALSE
    )
  }))
  if (!identical(component, "all")) {
    out <- out[out$Component %in% component, , drop = FALSE]
  }
  rownames(out) <- NULL
  out
}


#' @export
get_varcov.unmarkedFit <- function(x, component = "all", ...) {
  .check_get_varcov_dots(x, ...)
  est <- names(.unmarked_estimates(x))
  type <- if (identical(component, "all")) NULL else est[.unmarked_component(est) %in% component]
  check_if_installed("unmarked")
  if (is.null(type)) {
    unmarked::vcov(x)
  } else {
    unmarked::vcov(x, type = type[1])
  }
}


#' @export
get_data.unmarkedFit <- function(x, ...) {
  y <- x@data@y
  site <- as.data.frame(x@data@siteCovs)
  obs <- as.data.frame(x@data@obsCovs)
  n_site <- nrow(y)
  n_occ <- ncol(y)
  # long format with one row per site and occasion, if there are observation
  # covariates. Otherwise one row per site.
  if (nrow(obs) == n_site * n_occ) {
    out <- data.frame(y = as.vector(t(y)))
    if (ncol(site) > 0) {
      out <- cbind(out, site[rep(seq_len(n_site), each = n_occ), , drop = FALSE])
    }
    out <- cbind(out, obs)
  } else {
    out <- cbind(data.frame(y = I(y)), site)
  }
  rownames(out) <- NULL
  out
}


#' @export
n_obs.unmarkedFit <- function(x, ...) {
  nrow(x@data@y) - length(x@sitesRemoved)
}


#' @export
link_function.unmarkedFit <- function(x, ...) {
  if (identical(.unmarked_link(x), "logit")) stats::qlogis else base::log
}


#' @export
link_inverse.unmarkedFit <- function(x, ...) {
  if (identical(.unmarked_link(x), "logit")) stats::plogis else base::exp
}


.unmarked_estimates <- function(x) {
  x@estimates@estimates
}


.unmarked_link <- function(x) {
  invlink <- x@estimates@estimates$state@invlink
  if (identical(invlink, "logistic")) "logit" else "log"
}


.unmarked_component <- function(x) {
  x[x == "state"] <- "conditional"
  x[x == "det"] <- "detection"
  x
}
