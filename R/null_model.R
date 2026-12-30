#' @title Compute intercept-only model for regression models
#' @name null_model
#'
#' @description This function computes the null-model (i.e. `(y ~ 1)`) of
#'   a model. For mixed models, the null-model takes random effects into account.
#'
#' @param model A (mixed effects) model.
#' @param verbose Toggle off warnings.
#' @param ... Arguments passed to or from other methods.
#'
#' @return The null-model of `x`
#'
#' @examplesIf require("lme4", quietly = TRUE)
#' data(sleepstudy)
#' m <- lmer(Reaction ~ Days + (1 + Days | Subject), data = sleepstudy)
#' summary(m)
#' summary(null_model(m))
#'
#' @export
null_model <- function(model, ...) {
  # don't fit the same model again, which can be slow for mixed or Bayesian models
  if (isTRUE(.safe(.is_own_null_model(model)))) {
    return(model)
  }
  UseMethod("null_model")
}


#' @rdname null_model
#' @export
null_model.default <- function(model, verbose = TRUE, ...) {
  # sanity check, if we missed adding a method. rstanarm and brms can both
  # have mixed and non-mixed models, these are captured here as well
  if (is_mixed_model(model)) {
    return(null_model.glmmTMB(model, verbose, ...))
  }

  model_formula <- find_formula(model, verbose = verbose)
  offset_term <- .grep_offset_term(model_formula)

  # get model data and variables
  model_data <- get_data(model, verbose = FALSE)
  update_data <- .prepare_update_data(model, model_data)

  # base arguments for call to `update()`
  base_args <- list(model, ~1, evaluate = FALSE)

  # add data, if any, and select appropriate environment for "eval()"
  if (is.null(update_data)) {
    env <- parent.frame()
  } else {
    base_args$data <- update_data
    env <- NULL
  }

  # add offset, if any
  if (!is.null(offset_term)) {
    base_args$offset <- str2lang(offset_term)
  }

  out <- tryCatch(
    suppressWarnings(do.call(stats::update, base_args)),
    error = function(e) {
      if (verbose && !is.null(offset_term)) {
        format_warning(
          "Model contains offset-terms, which could not be considered in the returned null-model.",
          "Coefficients might be inaccurate."
        )
      }
      base_args$offset <- NULL
      suppressWarnings(do.call(stats::update, base_args))
    }
  )

  .eval_null_model(out, model, env)
}


#' @export
null_model.brmsfit <- function(model, verbose = TRUE, ...) {
  # `update.brmsfit()` can't update the formulas of multivariate models
  if (is_multivariate(model)) {
    if (verbose) {
      format_warning("Can't calculate null-model for multivariate brms models.")
    }
    return(NULL)
  }

  model_formula <- find_formula(model, verbose = verbose)
  offset_term <- .grep_offset_term(model_formula)

  # `update.brmsfit()` has no `evaluate` argument and always refits the model,
  # using the data stored in the model object. Offset terms are part of the
  # formula, and the left-hand side keeps addition terms like `trials()`.
  f <- stats::formula(model)$formula
  re_terms <- vapply(.findbars(f), safe_deparse, character(1))
  rhs <- c(
    if (length(re_terms)) paste0("(", re_terms, ")") else "1",
    if (!is.null(offset_term)) sprintf("offset(%s)", offset_term)
  )
  nullform <- stats::reformulate(rhs, response = f[[2]])

  tryCatch(
    suppressWarnings(suppressMessages(
      stats::update(model, formula. = nullform, refresh = 0)
    )),
    error = function(e) {
      if (verbose) {
        format_warning(paste0(
          "Can't calculate null-model (",
          e$message,
          ")."
        ))
      }
      NULL
    }
  )
}


#' @export
null_model.multinom <- function(model, verbose = TRUE, ...) {
  model_formula <- find_formula(model, verbose = verbose)
  offset_term <- .grep_offset_term(model_formula)

  # get model data and variables
  model_data <- get_data(model, verbose = FALSE)
  update_data <- .prepare_update_data(model, model_data)

  # base arguments for call to `update()`
  base_args <- list(model, ~1, evaluate = FALSE, trace = FALSE)

  # add data, if any, and select appropriate environment for "eval()"
  if (is.null(update_data)) {
    env <- parent.frame()
  } else {
    base_args$data <- update_data
    env <- NULL
  }

  out <- suppressWarnings(do.call(stats::update, base_args))
  .eval_null_model(out, model, env)
}


# `formula()` of a `DirichletRegModel` has one part per component (`Y ~ x | x | x`
# for the common parametrization), and `update(model, ~1)` replaces only the
# first part. The null model has an intercept-only mean model for all
# components. For the alternative parametrization, the precision model is kept.

#' @export
null_model.DirichletRegModel <- function(model, verbose = TRUE, ...) {
  f <- find_formula(model, verbose = FALSE)
  null_formula <- paste(safe_deparse(f$conditional[[2]]), "~ 1")
  if (!is.null(f$precision)) {
    null_formula <- paste(null_formula, "|", safe_deparse(f$precision[[2]]))
  }
  model_call <- model$call
  model_call$formula <- stats::as.formula(null_formula)
  .eval_null_model(model_call, model, parent.frame())
}


#' @export
null_model.clm2 <- function(model, verbose = TRUE, ...) {
  model_formula <- find_formula(model, verbose = verbose)
  offset_term <- .grep_offset_term(model_formula)

  # get model data and variables
  model_data <- get_data(model, verbose = FALSE)
  update_data <- .prepare_update_data(model, model_data)

  # base arguments for call to `update()`
  base_args <- list(model, ~1, evaluate = FALSE, location = ~1, scale = ~1)

  # add data, if any, and select appropriate environment for "eval()"
  if (is.null(update_data)) {
    env <- parent.frame()
  } else {
    base_args$data <- update_data
    env <- NULL
  }

  out <- suppressWarnings(do.call(stats::update, base_args))
  .eval_null_model(out, model, env)
}


#' @export
null_model.MixMod <- function(model, verbose = TRUE, ...) {
  model_formula <- find_formula(model, verbose = verbose)
  offset_term <- .grep_offset_term(model_formula)

  # get model data and variables
  model_data <- get_data(model, verbose = FALSE)
  update_data <- .prepare_update_data(model, model_data)

  nullform <- stats::as.formula(paste(find_response(model), "~ 1"))

  # base arguments for call to `update()`
  base_args <- list(model, fixed = nullform, evaluate = FALSE)

  # add data, if any, and select appropriate environment for "eval()"
  if (is.null(update_data)) {
    env <- parent.frame()
  } else {
    base_args$data <- update_data
    env <- NULL
  }

  out <- suppressWarnings(do.call(stats::update, base_args))
  null.model <- .eval_null_model(out, model, env)
  # fix fixed effects formula
  null.model$call$fixed <- nullform

  null.model
}


#' @export
null_model.lme <- function(model, verbose = TRUE, ...) {
  model_formula <- find_formula(model, verbose = verbose)
  offset_term <- .grep_offset_term(model_formula)

  # get model data and variables
  model_data <- get_data(model, verbose = FALSE)
  update_data <- .prepare_update_data(model, model_data)

  # the random effects are a separate argument, so only the fixed effects
  # formula changes. Offset terms are part of that formula.
  nullform <- stats::as.formula(paste(
    safe_deparse(model_formula$conditional[[2]]),
    "~",
    paste(
      c("1", if (!is.null(offset_term)) sprintf("offset(%s)", offset_term)),
      collapse = " + "
    )
  ))

  # base arguments for call to `update()`
  base_args <- list(model, fixed = nullform, evaluate = FALSE)
  # glmmPQL prints the iterations unless verbose is FALSE
  if (inherits(model, "glmmPQL")) {
    base_args$verbose <- FALSE
  }

  # add data, if any, and select appropriate environment for "eval()"
  if (is.null(update_data)) {
    env <- parent.frame()
  } else {
    base_args$data <- update_data
    env <- NULL
  }

  out <- suppressWarnings(do.call(stats::update, base_args))
  # the call of lme models is "lme.formula()", which is not exported, and
  # packages may not be attached, so we name the function with its package
  if (inherits(model, "glmmPQL")) {
    check_if_installed(c("MASS", "nlme"))
    out[[1]] <- quote(MASS::glmmPQL)
  } else {
    check_if_installed("nlme")
    out[[1]] <- quote(nlme::lme)
  }
  .eval_null_model(out, model, env)
}


#' @export
null_model.cpglmm <- function(model, verbose = TRUE, ...) {
  model_formula <- find_formula(model, verbose = verbose)
  offset_term <- .grep_offset_term(model_formula)

  # get model data and variables
  model_data <- get_data(model, verbose = FALSE)
  update_data <- .prepare_update_data(model, model_data)

  nullform <- model_formula[["random"]]

  # base arguments for call to `update()`
  base_args <- list(model, nullform, evaluate = FALSE)

  # add data, if any, and select appropriate environment for "eval()"
  if (is.null(update_data)) {
    env <- parent.frame()
  } else {
    base_args$data <- update_data
    env <- NULL
  }

  out <- suppressWarnings(do.call(stats::update, base_args))
  .eval_null_model(out, model, env)
}


#' @export
null_model.glmmTMB <- function(model, verbose = TRUE, ...) {
  # sanity check, some moodels of class glmmTMB may not be mixed models
  if (!is_mixed_model(model)) {
    return(null_model.default(model, verbose, ...))
  }

  model_formula <- find_formula(model, verbose = verbose)
  offset_term <- .grep_offset_term(model_formula)

  # get model data and variables
  model_data <- get_data(model, verbose = FALSE)
  update_data <- .prepare_update_data(model, model_data)

  if (inherits(model, "glmmTMB") && !is.null(model_formula$zero_inflated)) {
    insight::check_if_installed("glmmTMB")
    # for zero-inflated models, we need to create the NULL model for the
    # zero-inflation part as well. Since "update()" won't work here, we need
    # to extract all elements from the call and modify the formulas there
    model_args <- lapply(get_call(model), safe_deparse)[-1]
    formula_args <- endsWith(names(model_args), "formula")
    resp <- find_response(model)
    model_args[formula_args] <- lapply(
      names(model_args[formula_args]),
      function(f_names) {
        f <- model_args[[f_names]]
        re_string <- sapply(.findbars(stats::as.formula(f)), safe_deparse)
        if (is_empty_object(re_string)) {
          stats::as.formula("~1")
        } else if (any(startsWith(f_names, c("zi", "disp")))) {
          stats::reformulate(paste0("(", re_string, ")"), response = NULL)
        } else {
          stats::reformulate(paste0("(", re_string, ")"), response = resp)
        }
      }
    )
    model_args[!formula_args] <- lapply(model_args[!formula_args], str2lang)
    # add offset back
    if (!is.null(offset_term)) {
      model_args$offset <- str2lang(offset_term)
    }
    # add corrected data from model frame
    if (!is.null(update_data)) {
      model_args$data <- update_data
    }
    null.model <- .eval_null_model(
      as.call(c(list(quote(glmmTMB::glmmTMB)), model_args)),
      model,
      environment()
    )
  } else {
    f <- stats::formula(model)
    resp <- find_response(model)
    re.terms <- paste0("(", sapply(.findbars(f), safe_deparse), ")")
    nullform <- stats::reformulate(re.terms, response = resp)

    null.model <- tryCatch(
      {
        fun_args <- list(model, formula = nullform, evaluate = FALSE)
        if (!is.null(offset_term)) {
          fun_args$offset <- str2lang(offset_term)
        }
        if (is.null(update_data)) {
          env <- parent.frame()
        } else {
          fun_args$data <- update_data
          env <- NULL
        }
        out <- suppressWarnings(do.call(stats::update, fun_args))
        .eval_null_model(out, model, env)
      },
      error = function(e) {
        msg <- e$message
        if (verbose) {
          if (grepl("(^object)(.*)(not found$)", msg)) {
            print_color(
              paste0(
                "Can't calculate null-model. Probably the data or another object ",
                "that was used to fit the model cannot be found (",
                msg,
                ").\n"
              ),
              "red"
            )
          } else if (startsWith(msg, "could not find function")) {
            print_color(
              "Can't calculate null-model. Probably you need to load the package that was used to fit the model.\n",
              "red"
            )
          }
        }
        NULL
      }
    )
  }

  null.model
}

#' @export
null_model.merMod <- null_model.glmmTMB

#' @export
null_model.lmerMod <- null_model.glmmTMB

#' @export
null_model.glmerMod <- null_model.glmmTMB

#' @export
null_model.rlmerMod <- null_model.glmmTMB

#' @export
null_model.nlmerMod <- null_model.glmmTMB

#' @export
null_model.cpglmm <- null_model.glmmTMB

#' @export
null_model.mixed <- null_model.glmmTMB

#' @export
null_model.coxme <- null_model.glmmTMB

#' @export
null_model.glmmadmb <- null_model.glmmTMB


# helper -------------------------------

# A model is its own null model if all parts of its formula, except the random
# effects, have an intercept and no predictors.
.is_own_null_model <- function(model) {
  if (is_multivariate(model)) {
    return(FALSE)
  }
  model_formula <- find_formula(model, verbose = FALSE)
  model_formula <- model_formula[!grepl("random", names(model_formula), fixed = TRUE)]
  !is.null(model_formula$conditional) &&
    all(vapply(
      model_formula,
      function(f) {
        inherits(f, "formula") &&
          length(attr(stats::terms(f), "term.labels")) == 0L &&
          attr(stats::terms(f), "intercept") == 1 &&
          is.null(attr(stats::terms(f), "offset"))
      },
      logical(1)
    ))
}

# Evaluate the updated model call. Objects in the call other than the data,
# such as `family = fam`, may exist only where the model was fitted, for
# example inside a function. That is the environment of the model formula, so
# the call is evaluated there first, and in `env` if that fails.
.eval_null_model <- function(call, model, env) {
  if (is.null(env)) {
    env <- parent.frame()
  }
  model_env <- tryCatch(environment(stats::formula(model)), error = function(e) NULL)
  if (is.environment(model_env)) {
    out <- tryCatch(
      suppressWarnings(eval(call, envir = model_env)),
      error = function(e) NULL
    )
    if (!is.null(out)) {
      return(out)
    }
  }
  suppressWarnings(eval(call, envir = env))
}

.grep_offset_term <- function(model_formula) {
  tryCatch(
    {
      f <- model_formula$conditional
      if (is.null(f)) {
        return(NULL)
      }
      # Walk the formula's language tree to find the offset() call and return
      # its argument. A regex on the deparsed formula cannot reliably extract
      # the offset expression when that expression contains nested parentheses
      # (e.g. `offset(log(x))`) or when further terms follow the offset in the
      # formula (e.g. `... + offset(log(x)) + factor(year)`): the closing paren of
      # `offset(` is then no longer the last `)` in the string, so the old regex
      # captured an unbalanced, unparseable substring.
      .find_offset_call <- function(e) {
        # If the current element is not a call (e.g., a symbol or a constant),
        # it cannot be an offset() call, so we return NULL.
        if (!is.call(e)) {
          return(NULL)
        }

        # Check if the current call is `offset(...)`
        # We ensure it's exactly the function 'offset' and has at least one argument.
        if (identical(e[[1L]], as.name("offset")) && length(e) >= 2L) {
          # Return the argument passed to offset()
          return(e[[2L]])
        }

        # Recursively walking the syntax tree. If it's not the offset call,
        # recursively check all components of the current call. We iterate over
        # all elements (e.g., in `y ~ x + offset(z)`, `e` is a call to `~` with
        # arguments `y` and `x + offset(z)`)
        for (i in seq_along(e)) {
          res <- .find_offset_call(e[[i]])
          # If a non-NULL result is found in any of the child nodes, immediately
          # return it up the call stack.
          if (!is.null(res)) {
            return(res)
          }
        }

        # If the offset call is not found in this branch, return NULL
        return(NULL)
      }
      # Executing the search and formatting the result. Start the recursive
      # search on the formula 'f'
      offset_expr <- .find_offset_call(f)

      if (is.null(offset_expr)) {
        NULL
      } else {
        safe_deparse(offset_expr)
      }
    },
    error = function(e) {
      NULL
    }
  )
}


.prepare_update_data <- function(model, model_data) {
  tryCatch(
    {
      model_vars <- find_variables(
        model,
        effects = "all",
        component = "all",
        flatten = TRUE,
        verbose = FALSE
      )
      # offset?
      model_vars <- c(model_vars, find_offset(model))
      # weights?
      model_vars <- c(model_vars, find_weights(model))
      # columns in model and data - we need to pass the filtered data set
      cols <- intersect(model_vars, colnames(model_data))
      model_data[stats::complete.cases(model_data[cols]), cols, drop = FALSE]
    },
    error = function(e) {
      NULL
    }
  )
}
