#' @title Find possible transformation of model variables
#' @name find_transformation
#'
#' @description This functions checks whether any transformation, such as log-
#'   or exp-transforming, was applied to the response variable (dependent
#'   variable) in a regression formula. Optionally, all model terms can also be
#'   checked for any such transformation. Currently, following patterns are
#'   detected: `log`, `log1p`, `log2`, `log10`, `exp`, `expm1`, `sqrt`,
#'   `log(y+<number>)`, `log-log`, `log(y,base=<number>)`, `power` (e.g. to 2nd
#'   power, like `I(y^2)`), `inverse` (like `1/y`), `scale` (e.g., `y/3`), and
#'   `box-cox` (e.g., `(y^lambda - 1) / lambda`).
#'
#' @param x A regression model or a character string of the formulation of the
#' (response) variable.
#' @param include_all Logical, if `TRUE`, does not only check the response
#' variable, but all model terms.
#' @param ... Currently not used.
#'
#' @return A string, with the name of the function of the applied transformation.
#'   Returns `"identity"` for no transformation, and e.g. `"log(y+3)"` when
#'   a specific values was added to the response variables before
#'   log-transforming. A subtracted value is returned as negative number,
#'   e.g. `"log(x+-2)"` for `log(y - 2)`. For unknown transformations, returns
#'   `NULL`, including `sqrt(2 - y)` and shifted logarithms with an explicit
#'   base, such as `log(y - 1, base = 2)`. A reflected log-response
#'   `log(2 - y)` returns `"log(2-x)"`.
#'   With `include_all = TRUE`, unknown transformations are represented by
#'   `NA_character_` in the named vectors of model terms.
#'
#' @examples
#' # identity, no transformation
#' model <- lm(Sepal.Length ~ Species, data = iris)
#' find_transformation(model)
#'
#' # log-transformation
#' model <- lm(log(Sepal.Length) ~ Species, data = iris)
#' find_transformation(model)
#'
#' # log+2
#' model <- lm(log(Sepal.Length + 2) ~ Species, data = iris)
#' find_transformation(model)
#'
#' # find transformation for all model terms
#' model <- lm(mpg ~ log(wt) + I(gear^2) + exp(am), data = mtcars)
#' find_transformation(model, include_all = TRUE)
#'
#' # inverse, response provided as character string
#' find_transformation("1 / y")
#' @export
find_transformation <- function(x, ...) {
  UseMethod("find_transformation")
}


#' @rdname find_transformation
#' @export
find_transformation.default <- function(x, include_all = FALSE, ...) {
  # validation check
  if (is.null(x) || is.data.frame(x) || !is_model(x)) {
    return(NULL)
  }

  model_terms <- .find_transformation_terms(x, verbose = FALSE)

  # sanity check for multivariate models
  if (is_multivariate(x)) {
    result <- lapply(model_terms, function(i) {
      find_transformation(i[["response"]])
    })
    unlist(result)
  } else if (include_all) {
    lapply(model_terms, function(i) {
      stats::setNames(
        vapply(
          i,
          function(term) {
            transformation <- find_transformation(term)
            if (is.null(transformation)) NA_character_ else transformation
          },
          character(1),
          USE.NAMES = FALSE
        ),
        clean_names(i)
      )
    })
  } else {
    find_transformation(model_terms[["response"]])
  }
}


#' @export
find_transformation.character <- function(x, ...) {
  calls <- vapply(
    x,
    function(term) .transformation_call(.safe(str2lang(term), on_error = "")),
    character(1),
    USE.NAMES = FALSE
  )
  transformed <- !calls %in%
    c(
      "",
      "[",
      "[[",
      "$",
      "@",
      "cbind",
      "Surv",
      "Hist",
      "Event",
      "mvbind",
      "Pair",
      "factor",
      "as.factor",
      "ordered",
      "as.ordered",
      "identity"
    )
  supported <- calls %in%
    c("log", "log1p", "log2", "log10", "exp", "expm1", "sqrt", "/", "^", "**")
  if (any(transformed & !supported)) {
    return(NULL)
  }

  transform_fun <- "identity"

  # remove whitespaces
  x <- gsub(" ", "", x, fixed = TRUE)

  log_shift <- .find_response_shift(x, "log")
  sqrt_shift <- .find_response_shift(x, "sqrt")
  if (isTRUE(log_shift$unsupported) || isTRUE(sqrt_shift$unsupported)) {
    return(NULL)
  }

  # log-transformation
  if (any(grepl("log\\((.*)\\)", x))) {
    # do we have log-log models?
    if (grepl("log\\(log\\((.*)\\)\\)", x)) {
      transform_fun <- "log-log"
    } else {
      transform_fun <- .find_log_transformation(x, log_shift)
    }
  } else if (any(grepl("log1p\\((.*)\\)", x))) {
    # log1p-transformation
    transform_fun <- "log1p"
  } else if (any(grepl("expm1\\((.*)\\)", x))) {
    # expm1-transformation
    transform_fun <- "expm1"
  } else if (any(grepl("log2\\((.*)\\)", x))) {
    # log2/log10-transformation
    transform_fun <- "log2"
  } else if (any(grepl("log10\\((.*)\\)", x))) {
    transform_fun <- "log10"
  } else if (any(grepl("exp\\((.*)\\)", x))) {
    # exp-transformation
    transform_fun <- "exp"
  } else if (any(grepl("sqrt\\((.*)\\)", x))) {
    # sqrt-transformation
    plus_minus <- sqrt_shift
    if (is.null(plus_minus)) {
      transform_fun <- "sqrt"
    } else if (plus_minus$sign < 0) {
      # sqrt(number - x) cannot be back-transformed
      return(NULL)
    } else {
      transform_fun <- paste0("sqrt(x+", plus_minus$constant, ")")
    }
  } else if (any(startsWith(x, "1/"))) {
    # inverse-transformation
    transform_fun <- "inverse"
  } else if (.is_division(x)) {
    # scale or Box-Cox transformation
    if (.is_box_cox(x)) {
      transform_fun <- "box-cox"
    } else {
      transform_fun <- "scale"
    }
  } else if (any(grepl("(.*)(\\^|\\*\\*)\\s?-?(\\d+|[()])", x))) {
    # power-transformation
    transform_fun <- "power"
  } else if (any(transformed) || any(grepl("I\\((.*)\\)", x))) {
    transform_fun <- NULL
  }

  transform_fun
}


# helper -----------------------------

# log(y + c), log(c + y), log(y - c), log(c - y) and log(y, base = b)
.find_log_transformation <- function(x, plus_minus) {
  base_value <- NULL
  # log(number - x) is a reflected response
  if (!is.null(plus_minus) && plus_minus$sign < 0) {
    return(paste0("log(", plus_minus$constant, "-x)"))
  }
  if (is.null(plus_minus) && !grepl("+", x, fixed = TRUE) && grepl(",", x, fixed = TRUE)) {
    # check if we have log() with base-definition (e.g. `log(x, base = 5)`)
    base_value <- trim_ws(gsub(
      ",",
      "",
      gsub("log\\(([^,\\+)]*)(.*)\\)", "\\2", x),
      fixed = TRUE
    ))
    if (startsWith(base_value, "base")) {
      base_value <- suppressWarnings(as.numeric(trim_ws(
        gsub("base", "", gsub("=", "", base_value, fixed = TRUE), fixed = TRUE)
      )))
    }
  }
  if (is.null(plus_minus) && (is.null(base_value) || is.na(base_value))) {
    "log"
  } else if (!is.null(base_value) && !is.na(base_value)) {
    paste0("log(x,base=", base_value, ")")
  } else {
    paste0("log(x+", plus_minus$constant, ")")
  }
}


# Find a finite scalar shift in `fun(y + c)` or its other spellings.
# A shifted logarithm with a base, an invalid constant, or a nested
# response call has no supported inverse.
.find_response_shift <- function(term, fun) {
  shift <- NULL
  for (i in term) {
    expr <- .unwrap_transformation_call(.safe(str2lang(i), on_error = NULL))
    if (
      !is.call(expr) || !identical(.transformation_call(expr), fun) || length(expr) < 2L
    ) {
      next
    }
    has_base <- identical(fun, "log") && length(expr) > 2L
    if (has_base) {
      matched <- .safe(match.call(args(base::log), expr), on_error = NULL)
      if (is.null(matched$x) || identical(matched$x, quote(expr = ))) {
        return(list(unsupported = TRUE))
      }
      response <- .unwrap_transformation_call(matched$x)
    } else {
      response <- expr[[2L]]
    }

    summands <- .signed_summands(response)
    if (length(summands) < 2L) {
      next
    }
    if (has_base) {
      return(list(unsupported = TRUE))
    }

    value <- .response_shift_value(summands)
    if (isTRUE(value$unsupported)) {
      return(value)
    }
    if (is.null(shift)) {
      shift <- value
    }
  }
  shift
}


.response_shift_value <- function(summands) {
  values <- lapply(summands, function(s) .shift_constant_value(s$expr))
  constant <- vapply(values, .is_constant, logical(1))
  nested <- setdiff(
    unlist(lapply(summands[!constant], function(s) {
      setdiff(all.names(s$expr), all.vars(s$expr))
    })),
    c("(", "$", "[[", "[", "@")
  )
  if (length(nested) > 0L || any(!constant & lengths(values) > 0L)) {
    return(list(unsupported = TRUE))
  }
  if (sum(!constant) != 1L) {
    return(NULL)
  }
  total <- sum(
    unlist(values[constant]) * vapply(summands[constant], function(s) s$sign, numeric(1))
  )
  if (!is.finite(total)) {
    return(list(unsupported = TRUE))
  }
  list(constant = total, sign = summands[[which(!constant)]]$sign)
}


# Interpret only numeric literals, pi and the listed arithmetic operations.
.shift_constant_value <- function(e) {
  if (is.numeric(e)) {
    return(e)
  }
  if (identical(e, quote(pi))) {
    return(pi)
  }
  if (!is.call(e) || !is.symbol(e[[1L]])) {
    return(NULL)
  }
  operation <- switch(
    as.character(e[[1L]]),
    "(" = identity,
    "+" = `+`,
    "-" = `-`,
    "*" = `*`,
    "/" = `/`,
    "^" = `^`,
    sqrt = sqrt,
    exp = exp,
    NULL
  )
  if (is.null(operation)) {
    return(NULL)
  }
  operands <- lapply(as.list(e)[-1L], .shift_constant_value)
  if (any(vapply(operands, is.null, logical(1)))) {
    return(NULL)
  }
  if (!all(vapply(operands, .is_constant, logical(1)))) {
    return(NA_real_)
  }
  .safe(suppressWarnings(do.call(operation, operands)), on_error = NA_real_)
}


.is_constant <- function(value) {
  is.numeric(value) && length(value) == 1L && is.finite(value)
}


.signed_summands <- function(e, sign = 1) {
  while (is.call(e) && length(e) == 2L && identical(e[[1L]], quote(`(`))) {
    e <- e[[2L]]
  }
  if (
    is.call(e) &&
      length(e) == 3L &&
      (identical(e[[1L]], quote(`+`)) || identical(e[[1L]], quote(`-`)))
  ) {
    c(
      .signed_summands(e[[2L]], sign),
      .signed_summands(e[[3L]], if (identical(e[[1L]], quote(`-`))) -sign else sign)
    )
  } else {
    list(list(expr = e, sign = sign))
  }
}


.find_transformation_terms <- function(x, verbose = TRUE) {
  model_terms <- find_terms(x, verbose = verbose)
  if (is.null(model_terms)) {
    return(model_terms)
  }

  model_formula <- find_formula(x, verbose = verbose)
  if (is_multivariate(model_formula)) {
    return(Map(.restore_transformation_response, model_terms, model_formula))
  }

  .restore_transformation_response(model_terms, model_formula)
}

.restore_transformation_response <- function(model_terms, model_formula) {
  # find_terms() can split arithmetic responses and discard their operators.
  # `Formula` objects (e.g., from mlogit) return one length per part, so we
  # check the length of the plain call
  conditional <- model_formula$conditional
  if (
    !is.null(model_terms[["response"]]) &&
      inherits(conditional, "formula") &&
      length(unclass(conditional)) == 3L &&
      (.transformation_call(conditional[[2L]]) %in% c("+", "-", "*", "/", "^", "**", ":") ||
        .has_unbalanced_parentheses(model_terms[["response"]]))
  ) {
    model_terms[["response"]] <- safe_deparse(conditional[[2L]])
  }
  model_terms
}

# find_terms() splits `log(1 + sqrt(y))` into "log(1" and "sqrt(y))"
.has_unbalanced_parentheses <- function(x) {
  any(lengths(regmatches(x, gregexpr("(", x, fixed = TRUE))) !=
    lengths(regmatches(x, gregexpr(")", x, fixed = TRUE))))
}


.unwrap_transformation_call <- function(expr) {
  while (
    is.call(expr) &&
      length(expr) == 2L &&
      (identical(expr[[1L]], quote(`(`)) || identical(expr[[1L]], quote(I)))
  ) {
    expr <- expr[[2L]]
  }
  expr
}


.transformation_call <- function(expr) {
  expr <- .unwrap_transformation_call(expr)
  if (!is.call(expr)) {
    return("")
  }

  fn <- expr[[1L]]
  if (
    is.call(fn) &&
      (identical(fn[[1L]], quote(`::`)) || identical(fn[[1L]], quote(`:::`)))
  ) {
    fn <- fn[[3L]]
  }
  if (is.symbol(fn)) as.character(fn) else NA_character_
}

.is_division <- function(x) {
  any(grepl("(.*)/([0-9\\.\\+\\-]+)(\\)*)$", x)) &&
    !any(grepl("(.*)(\\^|\\*\\*)\\((.*)/(.*)\\)", x))
}

.is_box_cox <- function(x) {
  any(grepl("\\((.*)\\^[0-9\\.\\+\\-]+-1\\)", x))
}
