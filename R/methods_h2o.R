# Methods for models of class `H2OModel` (package *h2o*). These S4 objects
# have no formula, `coef()`, `family()` or `nobs()` methods that insight can
# use, and the data live in the H2O cluster. All information is read from the
# slots `@algorithm`, `@parameters` and `@model` of the object, and from the
# training frame in the cluster. The cluster must be running.
#
# Response and predictors are given by `@parameters$y` and `@parameters$x`.
# These are the names of the columns of the training frame, so a formula
# `y ~ x1 + x2` is constructed from them. Factors are expanded to dummy
# variables by H2O, with coefficient names like "cyl.6" (original name, a dot,
# and the level).
#
# Coefficients exist only for GLMs (`h2o::h2o.glm()`). They are returned on the
# original scale of the predictors (`h2o::h2o.coef()`), not on the standardized
# scale (`h2o::h2o.coef_norm()`). Other algorithms (`h2o::h2o.gbm()`,
# `h2o::h2o.randomForest()`) have no parameters, so the methods for parameters
# return `NULL` with a warning.

# model information ----------------------------------------------------

#' @export
model_info.H2OModel <- function(x, verbose = TRUE, ...) {
  fitfam <- .h2o_family(x)
  link <- .h2o_link_name(x)
  out <- .retrieve_model_info(
    x,
    fitfam = fitfam,
    logit.link = identical(link, "logit"),
    link.fun = link,
    verbose = verbose,
    ...
  )
  # only GLMs are linear in their parameters
  if (!.h2o_is_glm(x)) {
    out$is_linear <- FALSE
  }
  out
}


#' @export
find_algorithm.H2OModel <- function(x, ...) {
  if (.h2o_is_glm(x)) {
    solver <- x@parameters$solver
    if (is.null(solver)) {
      solver <- x@allparameters$solver
    }
    list(algorithm = solver)
  } else {
    list(algorithm = toupper(x@algorithm))
  }
}


# formula, variables ---------------------------------------------------

#' @export
find_formula.H2OModel <- function(x, verbose = TRUE, ...) {
  resp <- find_response(x)
  predictors <- .h2o_predictors(x)
  f <- stats::reformulate(.h2o_backtick(predictors), response = .h2o_backtick(resp))
  environment(f) <- globalenv()
  .find_formula_return(list(conditional = f), verbose = verbose)
}


#' @export
find_response.H2OModel <- function(x, combine = TRUE, ...) {
  x@parameters$y
}


# data and observations ------------------------------------------------

#' @export
get_data.H2OModel <- function(x, source = "environment", verbose = TRUE, ...) {
  check_if_installed("h2o")
  # Factors keep their levels. String columns stay character, and integer
  # columns are returned as integer.
  out <- .safe({
    train <- h2o::h2o.getFrame(.h2o_id(x@parameters$training_frame))
    as.data.frame(train)
  })
  if (is.null(out)) {
    if (isTRUE(verbose)) {
      format_warning(paste(
        "Could not retrieve the training frame from the H2O cluster.",
        "Is the cluster running and the frame still available?"
      ))
    }
    return(NULL)
  }
  vars <- unique(c(find_response(x), .h2o_predictors(x)))
  out[, intersect(vars, colnames(out)), drop = FALSE]
}


#' @export
n_obs.H2OModel <- function(x, ...) {
  # number of rows used for training. GLMs report it. The training metrics of
  # random forests are computed on the out-of-bag rows, so they are not used.
  n <- NULL
  if (.h2o_is_glm(x)) {
    n <- .safe(x@model$training_metrics@metrics$nobs)
  }
  if (is.null(n)) {
    # rows with a response
    resp <- get_data(x, verbose = FALSE)[[find_response(x)]]
    n <- sum(!is.na(resp))
  }
  as.numeric(n)
}


# parameters -----------------------------------------------------------

#' @export
find_parameters.H2OModel <- function(x, flatten = FALSE, verbose = TRUE, ...) {
  params <- .h2o_coefficients(x, verbose = verbose)
  if (is.null(params)) {
    return(NULL)
  }
  out <- list(conditional = unique(params$Parameter))
  if (flatten) {
    unique(unlist(out, use.names = FALSE))
  } else {
    out
  }
}


#' @export
get_parameters.H2OModel <- function(x, verbose = TRUE, ...) {
  .h2o_coefficients(x, verbose = verbose)
}


#' @export
find_statistic.H2OModel <- function(x, ...) {
  if (!.h2o_is_glm(x)) {
    return(NULL)
  }
  # H2O uses the t-distribution for families with an estimated dispersion
  # and the normal distribution for all others
  if (.h2o_family(x) %in% c("gaussian", "Gamma", "tweedie", "quasibinomial")) {
    "t-statistic"
  } else {
    "z-statistic"
  }
}


#' @export
get_statistic.H2OModel <- function(x, verbose = TRUE, ...) {
  tab <- .safe(as.data.frame(x@model$coefficients_table))
  # test statistics are only available for GLMs fit with
  # `compute_p_values = TRUE` (and `lambda = 0`)
  if (!.h2o_is_glm(x) || is.null(tab) || !"z_value" %in% colnames(tab)) {
    if (isTRUE(verbose)) {
      format_warning(paste(
        "Could not access test statistic of model parameters.",
        "H2O computes them only for GLMs fit with `compute_p_values = TRUE`",
        "and `lambda = 0`."
      ))
    }
    return(NULL)
  }
  out <- data.frame(
    Parameter = .h2o_parameter_names(tab$names),
    Statistic = tab$z_value,
    stringsAsFactors = FALSE,
    row.names = NULL
  )
  attr(out, "statistic") <- find_statistic(x)
  out
}


# link functions -------------------------------------------------------

#' @export
link_function.H2OModel <- function(x, ...) {
  .h2o_make_link(x)$linkfun
}


#' @export
link_inverse.H2OModel <- function(x, ...) {
  .h2o_make_link(x)$linkinv
}


# predictions ----------------------------------------------------------

#' @export
get_predicted.H2OModel <- function(
  x,
  data = NULL,
  predict = "expectation",
  ci = NULL,
  verbose = TRUE,
  ...
) {
  check_if_installed("h2o")
  dots <- list(...)
  if (is.null(data)) {
    data <- dots$newdata
  }
  predict <- validate_argument(predict, c("expectation", "link"))

  if (!is.null(ci) && isTRUE(verbose)) {
    format_warning(paste(
      "H2O models do not provide standard errors of predictions.",
      "Confidence intervals are not returned."
    ))
    ci <- NULL
  }

  # for multidimensional predictions, `.get_predicted_out()` adds the
  # predictors of user-supplied data
  user_data <- data
  if (is.null(data)) {
    data <- get_data(x, verbose = FALSE)
  }
  frame_data <- data
  # H2O would convert character columns to a type that does not match the
  # factors of the training frame
  chars <- vapply(frame_data, is.character, logical(1))
  frame_data[chars] <- lapply(frame_data[chars], as.factor)
  pred <- as.data.frame(h2o::h2o.predict(x, h2o::as.h2o(frame_data)))

  # The first column is the predicted value (regression) or class. For
  # classification, it is followed by one column of probabilities per level of
  # the response. Further columns (e.g., standard errors) are ignored.
  classes <- .h2o_response_levels(x)
  if (is.null(classes)) {
    pred <- pred$predict
  } else if (length(classes) == 2) {
    # binary classification: probability of the second level, as for `glm()`
    pred <- pred[[3]]
  } else {
    # one column per level of the response
    pred <- as.matrix(pred[, seq_along(classes) + 1, drop = FALSE])
    colnames(pred) <- classes
  }

  if (predict == "link") {
    if (is.matrix(pred)) {
      format_error("`predict = \"link\"` is not available for multinomial models.")
    }
    pred <- link_function(x)(pred)
  }

  out <- .get_predicted_out(
    pred,
    my_args = list(data = user_data, ci = ci, predict = predict)
  )
  attr(out, "data") <- data
  out
}


# helpers --------------------------------------------------------------

.h2o_is_glm <- function(x) {
  identical(x@algorithm, "glm")
}


# the id of a frame can be a string or an object with the slot `name`
.h2o_id <- function(id) {
  if (is.list(id) && !is.null(id$name)) id$name else as.character(id)
}


.h2o_backtick <- function(x) {
  ifelse(make.names(x) == x, x, paste0("`", x, "`"))
}


.h2o_predictors <- function(x) {
  predictors <- x@parameters$x
  if (is.null(predictors)) {
    # `x` was not specified, so all other columns are predictors
    predictors <- setdiff(x@model$names, c(x@parameters$y, x@parameters$ignored_columns))
  }
  predictors
}


# levels of the response of classification models, `NULL` for regression
.h2o_response_levels <- function(x) {
  if (inherits(x, "H2ORegressionModel")) {
    return(NULL)
  }
  x@model$domains[[match(x@parameters$y, x@model$names)]]
}


.h2o_parameter_names <- function(x) {
  sub("^Intercept$", "(Intercept)", x)
}


# family names as used by `stats::family()`
.h2o_family <- function(x) {
  if (.h2o_is_glm(x)) {
    fam <- x@parameters$family
  } else {
    fam <- x@parameters$distribution
    if (is.null(fam) || fam == "AUTO") {
      fam <- if (inherits(x, "H2OBinomialModel")) {
        "binomial"
      } else if (inherits(x, "H2OMultinomialModel")) {
        "multinomial"
      } else {
        "gaussian"
      }
    }
  }
  switch(
    fam,
    bernoulli = ,
    fractionalbinomial = "binomial",
    gamma = "Gamma",
    negativebinomial = "negbin",
    # losses of regression trees that are not a family
    huber = ,
    laplace = ,
    quantile = "gaussian",
    fam
  )
}


.h2o_link_name <- function(x) {
  if (.h2o_is_glm(x)) {
    link <- x@parameters$link
    if (is.null(link) || link %in% c("family_default", "multinomial")) {
      link <- switch(
        .h2o_family(x),
        gaussian = "identity",
        binomial = ,
        quasibinomial = ,
        multinomial = "logit",
        poisson = ,
        negbin = "log",
        Gamma = "inverse",
        tweedie = "tweedie",
        ordinal = "ologit",
        "identity"
      )
    }
    return(link)
  }
  # GBM models the transformed mean, other algorithms return the mean
  if (identical(x@algorithm, "gbm")) {
    switch(
      .h2o_family(x),
      binomial = ,
      multinomial = "logit",
      poisson = ,
      Gamma = ,
      tweedie = "log",
      "identity"
    )
  } else {
    "identity"
  }
}


.h2o_make_link <- function(x) {
  link <- .h2o_link_name(x)
  if (link == "tweedie") {
    return(stats::power(x@parameters$tweedie_link_power))
  }
  link <- switch(link, ologit = "logit", oprobit = "probit", link)
  stats::make.link(link)
}


# coefficients on the original scale. Multinomial models return one set of
# coefficients per level of the response, with column "Response".
.h2o_coefficients <- function(x, verbose = TRUE) {
  if (!.h2o_is_glm(x)) {
    if (isTRUE(verbose)) {
      format_warning(sprintf(
        "Parameters are only available for GLMs, but not for models of algorithm `%s`.",
        x@algorithm
      ))
    }
    return(NULL)
  }
  if (identical(.h2o_family(x), "ordinal")) {
    if (isTRUE(verbose)) {
      format_warning("Parameters of ordinal H2O models are not supported.")
    }
    return(NULL)
  }
  check_if_installed("h2o")
  coefs <- h2o::h2o.coef(x)
  if (is.list(coefs)) {
    # multinomial
    nms <- coefs$coefficient_names
    coefs$coefficient_names <- NULL
    classes <- .h2o_response_levels(x)
    out <- do.call(
      rbind,
      lapply(seq_along(coefs), function(i) {
        data.frame(
          Parameter = .h2o_parameter_names(nms),
          Estimate = coefs[[i]],
          Response = classes[i],
          stringsAsFactors = FALSE,
          row.names = NULL
        )
      })
    )
  } else {
    out <- data.frame(
      Parameter = .h2o_parameter_names(names(coefs)),
      Estimate = unname(coefs),
      stringsAsFactors = FALSE,
      row.names = NULL
    )
  }
  out
}
