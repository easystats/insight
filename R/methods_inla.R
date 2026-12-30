# Methods for models of class `inla` (package *INLA*, `INLA::inla()`). INLA
# is not on CRAN. The fitted object stores the call arguments in `x$.args`,
# the fixed effects summaries in `x$summary.fixed` and, if requested, the
# configurations needed for joint posterior draws in `x$misc$configs`.

# state to show the marginal-draws message once per session
.inla_state <- new.env(parent = emptyenv())


#' @export
model_info.inla <- function(x, verbose = TRUE, ...) {
  fam <- .inla_family(x)
  link <- .inla_link(x)
  .retrieve_model_info(
    x = x,
    fitfam = fam,
    logit.link = identical(link, "logit"),
    link.fun = link,
    verbose = verbose,
    ...
  )
}


#' @export
find_formula.inla <- function(x, verbose = TRUE, ...) {
  f <- x$.args$formula
  if (is.null(f)) {
    return(NULL)
  }
  f <- stats::as.formula(f)
  tt <- stats::terms(f)
  term_labels <- attr(tt, "term.labels")
  is_latent <- startsWith(term_labels, "f(")

  # fixed part: all terms that are no `f()` terms
  lhs <- if (length(f) == 3L) f[[2]] else NULL
  fixed_labels <- term_labels[!is_latent]
  rhs <- if (length(fixed_labels)) fixed_labels else "1"
  if (length(fixed_labels) && attr(tt, "intercept") == 0) {
    rhs <- c(rhs, "-1")
  }
  fixed <- stats::reformulate(
    paste(rhs, collapse = " + "),
    response = lhs,
    env = environment(f)
  )

  # random part: each `f()` term is a latent effect, represented by its
  # first argument, i.e. the covariate or grouping variable
  random <- NULL
  if (any(is_latent)) {
    groups <- vapply(
      term_labels[is_latent],
      function(i) {
        cl <- str2lang(i)
        # `f(x = ...)` or `f(x, ...)`
        arg <- cl[[2]]
        names_cl <- names(cl)
        if (!is.null(names_cl) && any(names_cl == "x")) {
          arg <- cl[["x"]]
        }
        safe_deparse(arg)
      },
      character(1)
    )
    random <- lapply(unique(groups), function(i) {
      stats::as.formula(paste("~ 1 |", i), env = environment(f))
    })
    if (length(random) == 1L) {
      random <- random[[1]]
    }
  }

  out <- compact_list(list(conditional = fixed, random = random))
  .find_formula_return(out, verbose = verbose)
}


#' @export
find_parameters.inla <- function(
  x,
  effects = "all",
  component = "all",
  flatten = FALSE,
  ...
) {
  effects <- validate_argument(effects, c("all", "fixed", "random"))
  l <- list(conditional = rownames(x$summary.fixed))
  if (effects == "random") {
    l <- NULL
  }
  if (is.null(l) || !length(l$conditional)) {
    return(NULL)
  }
  if (flatten) {
    unique(unlist(l, use.names = FALSE))
  } else {
    l
  }
}


#' @rdname get_parameters.BGGM
#' @section INLA models:
#' INLA returns marginal posterior distributions, not samples. Models of class
#' `inla` (**INLA**) use `iterations` (default 4000) draws.
#' If the model was fitted with `control.compute = list(config = TRUE)`,
#' joint draws of the fixed effects are generated with
#' `INLA::inla.posterior.sample()`. Otherwise, each fixed effect is drawn
#' independently from its marginal with `INLA::inla.rmarginal()`, which
#' ignores posterior correlations between parameters.
#' @export
get_parameters.inla <- function(
  x,
  effects = "fixed",
  component = "all",
  iterations = 4000,
  summary = FALSE,
  centrality = "mean",
  verbose = TRUE,
  ...
) {
  check_if_installed("INLA")
  effects <- validate_argument(effects, c("fixed", "all", "random"))
  if (effects == "random") {
    return(NULL)
  }

  nm <- rownames(x$summary.fixed)
  has_config <- !is.null(x$misc$configs) && length(x$misc$configs$config)

  if (has_config) {
    sel <- stats::setNames(as.list(rep(1, length(nm))), nm)
    draws <- INLA::inla.posterior.sample(
      n = iterations,
      result = x,
      selection = sel,
      verbose = FALSE
    )
    out <- do.call(cbind, lapply(draws, function(i) i$latent[, 1]))
    out <- as.data.frame(t(out))
    # latent names have the format "<name>:1"
    colnames(out) <- sub(":1$", "", rownames(draws[[1]]$latent))
    out <- out[, nm, drop = FALSE]
  } else {
    if (verbose && !isTRUE(.inla_state$message_shown)) {
      format_alert(
        paste(
          "Posterior draws are generated independently from the marginal",
          "distribution of each parameter and ignore posterior correlations."
        ),
        "Fit the model with `control.compute = list(config = TRUE)` to get joint draws."
      )
      .inla_state$message_shown <- TRUE
    }
    out <- lapply(nm, function(i) {
      INLA::inla.rmarginal(iterations, x$marginals.fixed[[i]])
    })
    names(out) <- nm
    out <- as.data.frame(out, check.names = FALSE)
  }
  rownames(out) <- NULL

  if (isTRUE(summary)) {
    out <- .summary_of_posteriors(out, centrality = centrality)
  }
  out
}


#' @export
get_data.inla <- function(x, verbose = TRUE, ...) {
  vars <- find_variables(x, flatten = TRUE, verbose = FALSE)
  d <- x$.args$data
  if (is.null(d)) {
    # variables were taken from the environment of the formula
    env <- environment(x$.args$formula)
    if (is.null(env)) {
      env <- parent.frame()
    }
    d <- lapply(stats::setNames(vars, vars), function(i) {
      .safe(get(i, envir = env))
    })
    d <- d[!vapply(d, is.null, logical(1))]
  }
  d <- as.list(d)
  d <- d[intersect(vars, names(d))]
  if (!length(d)) {
    return(NULL)
  }
  n <- unique(lengths(d))
  if (length(n) != 1L) {
    # lists with elements of different lengths, e.g. for several likelihoods
    return(NULL)
  }
  out <- as.data.frame(d, stringsAsFactors = FALSE, check.names = FALSE)
  rownames(out) <- NULL
  out
}


#' @export
n_obs.inla <- function(x, ...) {
  # observations with missing response are prediction slots in INLA
  d <- .safe(get_data(x, verbose = FALSE))
  f <- find_formula(x, verbose = FALSE)
  resp <- all.vars(f$conditional[[2]])
  if (!is.null(d) && length(resp) && all(resp %in% colnames(d))) {
    return(sum(stats::complete.cases(d[, resp, drop = FALSE])))
  }
  if (!is.null(d)) {
    return(nrow(d))
  }
  nrow(x$model.matrix)
}


#' @export
link_function.inla <- function(x, ...) {
  .inla_make_link(.inla_link(x))$linkfun
}


#' @export
link_inverse.inla <- function(x, ...) {
  .inla_make_link(.inla_link(x))$linkinv
}


#' @export
find_algorithm.inla <- function(x, ...) {
  ctrl <- x$.args$control.inla
  list(
    algorithm = "INLA",
    approximation = ctrl$strategy,
    integration = ctrl$int.strategy,
    version = x$version$inla.version
  )
}


#' @export
get_priors.inla <- function(x, verbose = TRUE, ...) {
  ctrl <- x$.args$control.fixed
  nm <- rownames(x$summary.fixed)
  is_int <- nm == "(Intercept)"

  # `mean` and `prec` are numbers or lists with an element `default` and
  # named elements for single parameters
  pick <- function(arg, name, default) {
    if (is.list(arg)) {
      if (!is.null(arg[[name]])) {
        return(arg[[name]])
      }
      if (!is.null(arg$default)) {
        return(arg$default)
      }
      return(default)
    }
    if (is.null(arg)) default else arg[1]
  }

  loc <- prec <- numeric(length(nm))
  for (i in seq_along(nm)) {
    if (is_int[i]) {
      loc[i] <- pick(ctrl$mean.intercept, nm[i], 0)
      prec[i] <- pick(ctrl$prec.intercept, nm[i], 0)
    } else {
      loc[i] <- pick(ctrl$mean, nm[i], 0)
      prec[i] <- pick(ctrl$prec, nm[i], 0.001)
    }
  }

  # a precision of zero is an improper flat prior
  flat <- prec == 0
  data.frame(
    Parameter = nm,
    Distribution = ifelse(flat, "uniform", "normal"),
    Location = ifelse(flat, NA_real_, loc),
    Scale = ifelse(flat, NA_real_, 1 / sqrt(prec)),
    stringsAsFactors = FALSE
  )
}


# helpers ------------------------------------------------------------------

.inla_family <- function(x) {
  fam <- x$.args$family
  if (is.null(fam)) {
    fam <- "gaussian"
  }
  # several likelihoods: the first one defines the model
  as.character(fam)[1]
}


.inla_link <- function(x) {
  link <- x$misc$linkfunctions$names[1]
  if (is.null(link) || is.na(link) || link == "default") {
    link <- x$.args$control.family[[1]]$link
  }
  if (is.null(link) || link == "default") {
    # the first link after "default" is the default link of the likelihood
    links <- .safe(INLA::inla.models()$likelihood[[.inla_family(x)]]$link)
    link <- setdiff(links, "default")[1]
  }
  if (is.null(link) || is.na(link)) {
    link <- "identity"
  }
  # INLA's name for the log link is "loga" in some link lists
  if (link == "loga") "log" else link
}


.inla_make_link <- function(link) {
  if (link %in% c("identity", "log", "logit", "probit", "cloglog", "cauchit")) {
    stats::make.link(link)
  } else {
    format_error(paste0("Link function `", link, "` is not supported."))
  }
}
