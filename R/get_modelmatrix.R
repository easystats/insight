#' Model Matrix
#'
#' Creates a design matrix from the description. Any character variables are coerced to factors.
#'
#' @param x An object.
#' @param ... Passed down to other methods (mainly `model.matrix()`).
#'
#' @return A model matrix. For multivariate *brms* models, a named list with
#'   one model matrix per response. For nonlinear *brms* models, a named list
#'   with one model matrix per nonlinear parameter. These lists correspond to
#'   the matrices `X_<response>` and `X_<parameter>` of `brms::standata()`.
#'
#' @examples
#' data(mtcars)
#'
#' model <- lm(am ~ vs, data = mtcars)
#' get_modelmatrix(model)
#' @export
get_modelmatrix <- function(x, ...) {
  UseMethod("get_modelmatrix")
}

#' @export
get_modelmatrix.default <- function(x, data = NULL, ...) {
  if (is.null(data)) {
    mm <- stats::model.matrix(object = x, ...)
  } else {
    mm <- .pad_modelmatrix_unpad(x, data, ...)
  }
  mm
}


#' @export
get_modelmatrix.lm <- function(x, data = NULL, ...) {
  # other classes that extend "lm" or "glm" can have own model.matrix() methods
  if (is.null(data) || !class(x)[1] %in% c("lm", "glm", "negbin", "geeglm")) {
    return(get_modelmatrix.default(x, data = data, ...))
  }
  get_modelmatrix.rq(x, data = data, ...)
}

#' @export
get_modelmatrix.gam <- function(x, data = NULL, ...) {
  # "gamlss" also extends "gam", but has an own model.matrix() method
  if (is.null(data) || inherits(x, "gamlss")) {
    return(get_modelmatrix.default(x, data = data, ...))
  }
  # model.matrix() for gam objects ignores the `data` argument
  stats::predict(x, newdata = data, type = "lpmatrix", ...)
}

#' @export
get_modelmatrix.merMod <- function(x, data = NULL, ...) {
  mm <- stats::model.matrix(object = x, ...)
  if (is.null(data)) {
    return(mm)
  }
  if (inherits(x, "nlmerMod")) {
    format_error("The `data` argument is not supported for nonlinear mixed models.")
  }
  .modelmatrix_model_contrasts(
    model = x,
    object = stats::delete.response(stats::terms(x)),
    model_data = stats::model.frame(x),
    model_contrasts = attr(mm, "contrasts"),
    data = data,
    ...
  )
}

#' @export
get_modelmatrix.glmmTMB <- function(x, data = NULL, component = "cond", ...) {
  # model.matrix() for glmmTMB objects ignores the `data` argument
  mm <- stats::model.matrix(object = x, component = component, ...)
  # models without this component have no columns
  if (is.null(data) || ncol(mm) == 0) {
    return(mm)
  }
  .modelmatrix_model_contrasts(
    model = x,
    object = stats::delete.response(stats::terms(x, component = component)),
    model_data = stats::model.frame(x),
    model_contrasts = attr(mm, "contrasts"),
    data = data,
    ...
  )
}

#' @export
get_modelmatrix.MixMod <- function(x, data = NULL, type = "fixed", ...) {
  mm <- stats::model.matrix(object = x, type = type, ...)
  if (is.null(data)) {
    return(mm)
  }
  type <- validate_argument(type, c("fixed", "zi_fixed"))
  zero_part <- type == "zi_fixed"
  model_terms <- if (zero_part) x$Terms$termsX_zi else x$Terms$termsX
  .modelmatrix_model_contrasts(
    model = x,
    object = stats::delete.response(model_terms),
    model_data = if (zero_part) x$model_frames$mfX_zi else x$model_frames$mfX,
    model_contrasts = attr(mm, "contrasts"),
    data = data,
    ...
  )
}

#' @export
get_modelmatrix.rq <- function(x, data = NULL, ...) {
  if (is.null(data)) {
    return(stats::model.matrix(object = x, ...))
  }
  .modelmatrix_model_contrasts(
    model = x,
    object = stats::delete.response(stats::terms(x)),
    model_data = .safe(stats::model.frame(x)),
    model_contrasts = x$contrasts,
    data = as.data.frame(data),
    ...
  )
}

#' @export
get_modelmatrix.lmrob <- get_modelmatrix.rq

#' @export
get_modelmatrix.glmrob <- get_modelmatrix.rq

#' @export
get_modelmatrix.svyglm <- get_modelmatrix.rq

#' @export
get_modelmatrix.svyolr <- get_modelmatrix.rq

#' @export
get_modelmatrix.svycoxph <- get_modelmatrix.rq

#' @export
get_modelmatrix.svysurvreg <- get_modelmatrix.rq

#' @export
get_modelmatrix.zeroinfl <- function(x, data = NULL, model = "count", ...) {
  # the model matrix of the count or the zero component, as for model.matrix()
  model <- validate_argument(model, c("count", "zero"))
  if (is.null(data)) {
    return(stats::model.matrix(object = x, model = model, ...))
  }
  # models fitted with `model = FALSE` have no model frame
  model_data <- x$model
  if (is.null(model_data)) {
    model_data <- lapply(x$levels, function(i) factor(i, levels = i))
  }
  # only the terms of the full model have the basis of terms like poly()
  .modelmatrix_model_contrasts(
    model = x,
    object = stats::delete.response(x$terms[[model]]),
    frame_terms = stats::delete.response(x$terms$full),
    model_data = model_data,
    model_contrasts = x$contrasts[[model]],
    data = data,
    ...
  )
}

#' @export
get_modelmatrix.hurdle <- get_modelmatrix.zeroinfl

#' @export
get_modelmatrix.fastglm <- function(x, data = NULL, ...) {
  # the model.matrix() methods of fastglm return the design matrix of the fit
  # and ignore `data`
  if (is.null(data)) {
    return(stats::model.matrix(object = x, ...))
  }
  .fastglm_modelmatrix(stats::terms(x), data, x$xlevels, x$contrasts)
}

#' @export
get_modelmatrix.fastglmFit <- get_modelmatrix.fastglm

#' @export
get_modelmatrix.fastglm_truncated <- get_modelmatrix.fastglm

#' @export
get_modelmatrix.fastglm_multinom <- get_modelmatrix.fastglm

#' @export
get_modelmatrix.fastglm_ordinal <- function(x, data = NULL, ...) {
  mm <- get_modelmatrix.fastglm(x, data = data, ...)
  # the thresholds take the place of the intercept
  mm[, colnames(mm) != "(Intercept)", drop = FALSE]
}

#' @export
get_modelmatrix.fastglm_hurdle <- function(x, data = NULL, model = "count", ...) {
  # the model matrix of the count or the zero component, as for model.matrix()
  model <- validate_argument(model, c("count", "zero"))
  if (is.null(data)) {
    return(stats::model.matrix(object = x, model = model, ...))
  }
  .fastglm_modelmatrix(x$terms[[model]], data, x$levels, x$contrasts[[model]])
}

#' @export
get_modelmatrix.fastglm_zi <- get_modelmatrix.fastglm_hurdle

.fastglm_modelmatrix <- function(model_terms, data, xlev, contrasts) {
  model_terms <- stats::delete.response(model_terms)
  # rows with missing values are kept, as in the predictions of fastglm, so
  # that each row of `data` has a row in the model matrix
  mf <- stats::model.frame(
    model_terms,
    data = data,
    xlev = xlev,
    na.action = stats::na.pass
  )
  stats::model.matrix(model_terms, mf, contrasts.arg = contrasts)
}

#' @export
get_modelmatrix.coxme <- function(x, ...) {
  model_terms <- stats::terms(x)
  dots <- list(...)
  if ("data" %in% names(dots)) {
    stats::model.matrix(model_terms, data = dots$data, ...)
  } else {
    stats::model.matrix(model_terms, data = get_data(x), ...)
  }
}

#' @export
get_modelmatrix.bracl <- function(x, ...) {
  dots <- list(...)
  if ("data" %in% names(dots)) {
    mm <- stats::model.matrix(object = x, data = dots$data, ...)
  } else {
    format_error("The `data` argument is required to return the model matrix.")
  }

  mm
}

#' @export
get_modelmatrix.serp <- function(x, ...) {
  dots <- list(...)
  if ("data" %in% names(dots)) {
    mm <- stats::model.matrix(object = x$Terms, data = dots$data, ...)
  } else {
    mm <- stats::model.matrix(object = x$Terms, data = get_data(x), ...)
  }

  mm
}

#' @export
get_modelmatrix.iv_robust <- function(x, ...) {
  dots <- list(...)
  model_terms <- stats::terms(x)
  if ("data" %in% names(dots)) {
    # validation check - model matrix needs response vector!
    resp <- find_response(x)
    d <- dots$data
    dots$data <- NULL
    if (!is.null(resp) && !resp %in% names(d)) {
      # fake response
      d[[resp]] <- 0
    }
    mm <- do.call(stats::model.matrix, compact_list(list(model_terms, data = d, dots)))
  } else {
    mm <- stats::model.matrix(model_terms, data = get_data(x, verbose = FALSE), ...)
  }

  mm
}

#' @export
get_modelmatrix.lm_robust <- function(x, ...) {
  dots <- list(...)
  if ("data" %in% names(dots)) {
    # validation check - model matrix needs response vector!
    resp <- find_response(x)
    d <- dots$data
    dots$data <- NULL
    if (!is.null(resp) && !resp %in% names(d)) {
      # fake response
      d[[resp]] <- 0
    }
    mm <- do.call(stats::model.matrix, compact_list(list(x, data = d, dots)))
  } else {
    mm <- stats::model.matrix(x, data = get_data(x, verbose = FALSE), ...)
  }
  mm
}

#' @export
get_modelmatrix.ivreg <- get_modelmatrix.iv_robust


#' @export
get_modelmatrix.lme <- function(x, ...) {
  # we use the terms, not the model object: their "predvars" keep the basis
  # of terms like poly() for new data, and model.matrix() methods for lme
  # objects from other packages (like MuMIn) ignore `data` and `contrasts.arg`
  .modelmatrix_model_contrasts(
    model = x,
    object = stats::terms(x),
    model_data = get_data(x, verbose = FALSE),
    model_contrasts = x$contrasts,
    ...
  )
}

#' @export
get_modelmatrix.gls <- get_modelmatrix.lme

#' @export
get_modelmatrix.glmmPQL <- function(x, ...) {
  # the terms of glmmPQL models have the working response "zz" of the PQL
  # fit, which is not in the data. The model matrix does not need the
  # response, so we remove it from the terms.
  .modelmatrix_model_contrasts(
    model = x,
    object = stats::delete.response(stats::terms(x)),
    model_data = get_data(x, verbose = FALSE),
    model_contrasts = x$contrasts,
    ...
  )
}

#' @export
get_modelmatrix.clmm <- function(x, ...) {
  # model.matrix() for clmm objects ignores the `data` and `contrasts.arg`
  # arguments, so we use the terms of the fixed effects. The response is
  # removed, because new data may not contain it. Models fitted with
  # `model = FALSE` store no model frame, so we use get_data() instead.
  model_data <- x$model
  if (is.null(model_data)) {
    model_data <- get_data(x, verbose = FALSE)
  }
  .modelmatrix_model_contrasts(
    model = x,
    object = stats::delete.response(stats::terms(x)),
    model_data = model_data,
    model_contrasts = x$contrasts,
    ...
  )
}

#' @export
get_modelmatrix.Arima <- function(x, data = NULL, ...) {
  if (!is.null(data)) {
    format_error("New data is not supported for arima models.")
  }
  # in `coef()`, the regression coefficients follow the AR, MA, SAR and SMA
  # coefficients. arima() names the intercept "intercept", the other
  # coefficients take the column names of `xreg`, or the deparsed `xreg`
  # argument when it has no column names.
  params <- stats::coef(x)
  regression_names <- names(params)[seq_along(params) > sum(x$arma[1:4])]
  n_obs <- length(x$residuals)

  # forecast::Arima() fits store `xreg`, stats::arima() fits only the call.
  # We use `[[` to avoid partial matching by `$`.
  xreg <- x[["xreg"]]
  xreg_call <- x$call[["xreg"]]
  xreg_label <- if (is.null(xreg) && !is.null(xreg_call)) {
    safe_deparse(xreg_call)
  } else {
    "xreg"
  }
  if (is.null(xreg) && !is.null(xreg_call)) {
    # first try, parent frame, second try, global env. A function of the
    # same name, like `q()`, is not the regressor. An object that holds NULL
    # means that the model has no regressors.
    candidates <- list()
    for (envir in list(parent.frame(), globalenv())) {
      value <- tryCatch(eval(xreg_call, envir = envir), error = function(e) e)
      if (!inherits(value, "error") && !is.function(value)) {
        candidates[length(candidates) + 1] <- list(value)
      }
    }
    if (!length(candidates)) {
      format_error(paste0(
        "Could not find the regressors `",
        xreg_label,
        "` of the arima model. The object must be visible from where",
        " `get_modelmatrix()` is called, or from the global environment."
      ))
    }
    # the parent frame can hold another object of the same name, for example
    # a local variable of a function that calls `get_modelmatrix()`. So we
    # take the first object whose size matches the model.
    matching <- vapply(
      candidates,
      .arima_xreg_matches,
      logical(1),
      n_obs = n_obs,
      regression_names = regression_names
    )
    xreg <- candidates[[if (any(matching)) which(matching)[1] else 1]]
  }
  if (is.null(xreg)) {
    xreg <- matrix(numeric(0), nrow = n_obs, ncol = 0)
  }
  xreg <- as.matrix(xreg)

  # an object of the same name may hold other values than those used to fit
  # the model, so we check the number of rows and columns
  if (nrow(xreg) != n_obs) {
    format_error(paste0(
      "The regressors `",
      xreg_label,
      "` have ",
      nrow(xreg),
      " rows, but the model has ",
      n_obs,
      " observations."
    ))
  }
  has_intercept <- length(regression_names) == ncol(xreg) + 1 &&
    regression_names[1] == "intercept"
  if (!has_intercept && length(regression_names) != ncol(xreg)) {
    format_error(paste0(
      "The regressors `",
      xreg_label,
      "` have ",
      ncol(xreg),
      " columns, but the model has ",
      length(regression_names),
      " regression coefficients."
    ))
  }
  if (has_intercept) {
    xreg <- cbind(1, xreg)
  }
  matrix(
    as.numeric(xreg),
    nrow = n_obs,
    dimnames = list(NULL, regression_names)
  )
}

# TRUE if `value` has one row per observation and one column per regression
# coefficient, or one column less when the first coefficient is the intercept
.arima_xreg_matches <- function(value, n_obs, regression_names) {
  if (is.null(value)) {
    n_rows <- n_obs
    n_cols <- 0
  } else {
    n_rows <- NROW(value)
    n_cols <- NCOL(value)
  }
  one_per_coef <- n_cols == length(regression_names)
  intercept_and_one_per_coef <- n_cols + 1 == length(regression_names) &&
    regression_names[1] == "intercept"
  n_rows == n_obs && (one_per_coef || intercept_and_one_per_coef)
}

#' @export
get_modelmatrix.brmsfit <- function(x, ...) {
  model_data <- get_data(x, verbose = FALSE)
  model_formula <- find_formula(x, verbose = FALSE)
  if (is_multivariate(x)) {
    # one model matrix per response, as in `brms::standata()`
    brms_forms <- x$formula$forms
    out <- lapply(seq_along(model_formula), function(i) {
      .brms_modelmatrix_response(x, model_formula[[i]], brms_forms[[i]], model_data, ...)
    })
    names(out) <- names(model_formula)
    out
  } else {
    .brms_modelmatrix_response(x, model_formula, x$formula, model_data, ...)
  }
}


# the model matrix of one response. A nonlinear formula gets one model matrix
# per nonlinear parameter, as in `brms::standata()`. `find_formula()` returns
# the population-level part of each parameter formula as one-sided formula.
.brms_modelmatrix_response <- function(x, model_formula, brms_formula, model_data, ...) {
  if (isTRUE(attr(brms_formula$formula, "nl"))) {
    nlpars <- intersect(names(model_formula), names(brms_formula$pforms))
    nlpars <- intersect(nlpars, all.vars(model_formula$conditional[[3]]))
    out <- lapply(nlpars, function(i) {
      .brms_modelmatrix(x, model_formula[[i]], model_data, ...)
    })
    names(out) <- nlpars
    out
  } else {
    .brms_modelmatrix(x, model_formula$conditional, model_data, ...)
  }
}


# the model matrix for the population-level terms of one formula
.brms_modelmatrix <- function(x, conditional_formula, model_data, ...) {
  dots <- list(...)
  n_rows <- nrow(model_data)
  if (!is.null(dots$data)) {
    n_rows <- nrow(dots$data)
  }
  # the right-hand side, also of one-sided formulas
  formula_rhs <- safe_deparse(conditional_formula[[length(conditional_formula)]])
  # exception: for null-models, we need different handling, else `reformulate()`
  # will not work.
  if (identical(formula_rhs, "1")) {
    matrix(1, nrow = n_rows, dimnames = list(NULL, "(Intercept)"))
  } else {
    intercept <- .check_for_intercept(
      list(conditional = conditional_formula),
      x,
      verbose = FALSE
    )
    predictors <- .brms_fixed_terms(stats::as.formula(paste0("~", formula_rhs)))
    # `Intercept` in a formula like `0 + x + Intercept + z` is a variable of
    # ones, so that it is a column at its position in the formula, as in brms.
    # brms codes factors as in a model with an intercept, so we build the
    # matrix with an intercept and drop that column.
    intercept_variable <- "Intercept" %in% all.vars(stats::reformulate(predictors))
    if (intercept_variable) {
      intercept <- TRUE
      if (!"Intercept" %in% names(model_data)) {
        model_data$Intercept <- 1
      }
      if (!is.null(dots$data) && !"Intercept" %in% names(dots$data)) {
        dots$data$Intercept <- 1
      }
    }
    if (length(predictors)) {
      # terms from a model frame keep the basis of poly() or scale(), which
      # is needed for new data
      # the environment of the model formula, so that functions used in
      # the formula, like `log()` or a function the user wrote, are found
      formula_env <- environment(conditional_formula)
      if (is.null(formula_env)) {
        formula_env <- environment()
      }
      model_frame <- stats::model.frame(
        stats::reformulate(predictors, intercept = intercept, env = formula_env),
        data = model_data
      )
      # brms takes the contrasts from the factors in the data. Re-leveling
      # new data drops this attribute, so we pass the contrasts explicitly.
      # They are read from the model frame, because model.matrix() warns about
      # contrasts for variables that are not in the formula, like `cyl` in
      # `factor(cyl)`.
      model_contrasts <- compact_list(lapply(
        Filter(is.factor, model_frame),
        attr,
        which = "contrasts"
      ))
      mm <- do.call(
        .modelmatrix_model_contrasts,
        c(
          list(
            model = x,
            object = attr(model_frame, "terms"),
            model_data = model_data,
            model_contrasts = model_contrasts
          ),
          dots
        )
      )
      # brms names the coefficients after the columns of its model matrix,
      # with special characters replaced, e.g. "logBase" for `log(Base)`. We
      # keep "(Intercept)", which brms renames to "Intercept".
      not_intercept <- !colnames(mm) %in% c("(Intercept)", "Intercept")
      colnames(mm)[not_intercept] <- .brms_rename(colnames(mm)[not_intercept])
      if (intercept_variable) {
        mm <- mm[, colnames(mm) != "(Intercept)", drop = FALSE]
      }
      colnames(mm)[colnames(mm) == "Intercept"] <- "(Intercept)"
      mm
    } else if (intercept) {
      matrix(1, nrow = n_rows, dimnames = list(NULL, "(Intercept)"))
    } else {
      matrix(nrow = n_rows, ncol = 0)
    }
  }
}


# the formula used in model.matrix() is not allowed to have special functions,
# like brms::mo() and similar. Terms with these functions, or with the
# `Intercept` variable of brms, are replaced by their variables. All other
# terms are kept as they are, so that interactions and transformations are
# kept.
.brms_fixed_terms <- function(f) {
  # the special functions that brms looks for in population-level terms (brms
  # stops with an error for te() and ti())
  specials <- c(
    "mo",
    "me",
    "mi",
    "s",
    "t2",
    "te",
    "ti",
    "gp",
    "cs",
    "cse",
    "mmc"
  )
  # autocorrelation terms have no columns in the model matrix of brms
  autocor <- c("arma", "ar", "ma", "cosy", "unstr", "sar", "car", "fcor")
  # a function call, not a variable that has the name of a function
  make_pattern <- function(i) {
    paste0("(^|[^[:alnum:]._])(", paste(i, collapse = "|"), ")\\(")
  }
  specials_pattern <- make_pattern(specials)
  autocor_pattern <- make_pattern(autocor)
  term_labels <- attr(stats::terms(f), "term.labels")
  out <- lapply(term_labels, function(i) {
    if (grepl(autocor_pattern, i)) {
      return(character(0))
    }
    term_vars <- all.vars(str2lang(i))
    if (grepl(specials_pattern, i)) {
      term_vars <- setdiff(term_vars, "Intercept")
      vapply(
        term_vars,
        function(v) deparse(as.name(v), backtick = TRUE),
        character(1),
        USE.NAMES = FALSE
      )
    } else {
      i
    }
  })
  unique(unlist(out, use.names = FALSE))
}


# the default renaming of brms' internal `rename()` (brms 2.23.0), which brms
# uses for the names of the coefficients
.brms_rename <- function(x) {
  pattern <- c(
    " ",
    "(",
    ")",
    "[",
    "]",
    ",",
    "\"",
    "'",
    "?",
    "+",
    "-",
    "*",
    "/",
    "^",
    "=",
    "$"
  )
  replacement <- c(rep("", 9), "P", "M", "MU", "D", "E", "EQ", "USD")
  for (i in seq_along(pattern)) {
    x <- gsub(pattern[i], replacement[i], x, fixed = TRUE)
  }
  x
}

#' @export
get_modelmatrix.rlm <- function(x, ...) {
  dots <- list(...)
  # `rlm` objects can inherit to model.matrix.lm, but that function does
  # not accept the `data` argument for `rlm` objects
  if (is.null(dots$data)) {
    mf <- stats::model.frame(x, xlev = x$xlevels, ...)
  } else {
    mf <- stats::model.frame(x, xlev = x$xlevels, data = dots$data, ...)
  }
  mm <- stats::model.matrix.default(x, data = mf, contrasts.arg = x$contrasts)
  mm
}


#' @export
get_modelmatrix.betareg <- function(x, ...) {
  dots <- list(...)
  if (is.null(dots$data)) {
    mm <- stats::model.matrix(x, ...)
  } else {
    element_name <- .betareg_mean_element(x)
    # adapted from betareg::predict.betareg()
    # suppress contrasts dropped from factor
    mf <- suppressWarnings(stats::model.frame(
      stats::delete.response(x$terms[["mean"]]),
      dots$data,
      na.action = stats::na.pass,
      xlev = x$levels[["mean"]]
    ))
    mm <- stats::model.matrix(stats::delete.response(x$terms[[element_name]]), mf)
  }
  mm
}


#' @export
get_modelmatrix.cpglmm <- function(x, ...) {
  check_if_installed("cplm")
  cplm::model.matrix(x, ...)
}

#' @export
get_modelmatrix.afex_aov <- function(x, ...) {
  stats::model.matrix(object = x$lm, ...)
}


#' @export
get_modelmatrix.BFBayesFactor <- function(x, ...) {
  check_if_installed("BayesFactor")
  BayesFactor::model.matrix(x, ...)
}


# helper ----------------

# `object` is passed to model.matrix(), `model_data` is the data used when the
# user provides no `data` argument, `model_contrasts` are the contrasts the
# model was fitted with, and `frame_terms` are the terms for the model frame.
.modelmatrix_model_contrasts <- function(
  model,
  object,
  model_data,
  model_contrasts = NULL,
  frame_terms = object,
  ...
) {
  dots <- list(...)
  # model.matrix() does not use the contrasts stored in the model object,
  # so we pass them explicitly, unless the user provides own contrasts
  if (!"contrasts.arg" %in% names(dots) && length(model_contrasts)) {
    dots$contrasts.arg <- model_contrasts
  }
  if (is.null(dots$data)) {
    dots$data <- model_data
  } else {
    # new data may not contain all factor levels, which the contrasts
    # require, so we use the factor levels from the model data. Character
    # vectors are converted to factors by model.matrix(), so they need
    # the levels from the model data, too. Ordered factors stay ordered,
    # so that they get the polynomial contrasts of the model.
    # The model frame has the levels of terms like factor(x), but not of the
    # variables in terms like relevel(x, ref = "a").
    model_data <- c(as.list(model_data), as.list(get_data(model, verbose = FALSE)))
    is_categorical <- function(i) is.factor(i) || is.character(i)
    for (i in intersect(names(Filter(is_categorical, model_data)), colnames(dots$data))) {
      dots$data[[i]] <- factor(
        dots$data[[i]],
        levels = levels(factor(model_data[[i]])),
        ordered = is.ordered(model_data[[i]])
      )
    }
    # model.matrix() drops rows with missing values, which includes levels
    # that the model data does not have. We keep these rows, so that the
    # model matrix has one row per row of the new data. Model frames also have
    # the levels of terms like factor(x). The contrasts are set below, so we
    # suppress the warning that they are dropped here.
    dots$data <- suppressWarnings(stats::model.frame(
      frame_terms,
      data = dots$data,
      na.action = stats::na.pass,
      xlev = .safe(stats::.getXlevels(frame_terms, model_data))
    ))
  }
  do.call(stats::model.matrix, c(list(object = object), dots))
}


.pad_modelmatrix_unpad <- function(x, data, ...) {
  data <- .pad_modelmatrix(x = x, data = data)
  for (n in names(data)) {
    if (all(is.na(data[[n]]))) {
      data[[n]] <- 1
    }
  }
  # keep rows with missing values (as NA), so the rows of the model matrix still
  # match the rows of `data` (and the padding rows can be removed)
  attr(data, "na.action") <- stats::na.pass
  # model.matrix() ignores `data` if the model has a stored design matrix
  if (inherits(x, "lm")) {
    x$x <- NULL
  }
  mm <- stats::model.matrix(object = x, data = data, ...)
  .unpad_modelmatrix(mm = mm, data = data)
}


.pad_modelmatrix <- function(x, data, ...) {
  # recycle to include all factors from all variables
  # min_levels is insufficient when used in stats::model.matrix
  modeldata <- get_data(x, verbose = FALSE)
  # model.matrix() also converts character vectors into factors
  fac <- Filter(function(i) is.factor(i) || is.character(i), modeldata)
  fac <- lapply(fac[intersect(names(fac), names(data))], function(i) {
    unique(as.factor(i))
  })

  # no factor
  if (length(fac) == 0) {
    out <- data
    attr(out, "pad") <- 0
    return(out)
  }

  maxlev <- max(lengths(fac, use.names = FALSE))
  pad <- data[rep(1, maxlev), , drop = FALSE]
  for (n in names(fac)) {
    # factors in `data` may have fewer levels than in the model data. The
    # levels of the model data come first: some model.matrix() methods, e.g.
    # for glm(), take the reference level from the data
    if (is.factor(pad[[n]]) || is.character(pad[[n]])) {
      data_levels <- levels(as.factor(pad[[n]]))
      pad[[n]] <- factor(pad[[n]], levels = union(levels(fac[[n]]), data_levels))
    }
    pad[[n]][seq_along(fac[[n]])] <- fac[[n]]
  }
  out <- rbind(pad, data)
  row.names(out) <- NULL
  attr(out, "pad") <- nrow(pad)
  out
}


.unpad_modelmatrix <- function(mm, data) {
  npad <- attr(data, "pad")
  idx <- npad + seq_len(max(0L, nrow(mm) - npad))
  mm[idx, , drop = FALSE]
}
