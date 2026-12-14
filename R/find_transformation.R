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
#'   `NULL`, including `sqrt(2 - y)`. A reflected log-response `log(2 - y)`
#'   returns `"log(2-x)"`.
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

  # log-transformation
  if (any(grepl("log\\((.*)\\)", x))) {
    # do we have log-log models?
    if (grepl("log\\(log\\((.*)\\)\\)", x)) {
      transform_fun <- "log-log"
    } else if (.has_nested_call(x, "log")) {
      # shifted calls like log(scale(y) + 3): keep the previous result
      transform_fun <- .legacy_log_transformation(x)
    } else {
      plus_minus <- NULL
      base_value <- NULL
      # log(x + number), log(number + x), log(x - number), log(number - x)
      if (any(grepl("[+-]", x))) {
        plus_minus <- .arithmetic_constant(x, "log")
        # log(number - x) is a reflected response
        if (!is.null(plus_minus) && plus_minus$sign < 0) {
          return(paste0("log(", plus_minus$constant, "-x)"))
        }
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
        transform_fun <- "log"
      } else if (!is.null(base_value) && !is.na(base_value)) {
        transform_fun <- paste0("log(x,base=", base_value, ")")
      } else {
        transform_fun <- paste0("log(x+", plus_minus$constant, ")")
      }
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
    if (.has_nested_call(x, "sqrt")) {
      # shifted calls like sqrt(abs(y) + 1): keep the previous result
      plus_minus <- .safe(eval(parse(text = gsub("sqrt\\(([^,\\+)]*)(.*)\\)", "\\2", x))))
      if (is.null(plus_minus) || is.function(plus_minus)) {
        transform_fun <- "sqrt"
      } else {
        transform_fun <- paste0("sqrt(x+", plus_minus, ")")
      }
    } else {
      plus_minus <- .arithmetic_constant(x, "sqrt")
      if (is.null(plus_minus)) {
        transform_fun <- "sqrt"
      } else if (plus_minus$sign < 0) {
        # sqrt(number - x) cannot be back-transformed
        return(NULL)
      } else {
        transform_fun <- paste0("sqrt(x+", plus_minus$constant, ")")
      }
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

# TRUE if the shifted term inside `fun(...)` contains a call to a function other
# than arithmetic operators and parentheses, e.g. `log(scale(y) + 3)`.
.has_nested_call <- function(term, fun) {
  for (i in term) {
    expr <- .safe(str2lang(i), on_error = NULL)
    while (
      is.call(expr) &&
        length(expr) == 2L &&
        (identical(expr[[1L]], quote(`(`)) || identical(expr[[1L]], quote(I)))
    ) {
      expr <- expr[[2L]]
    }
    if (is.call(expr) && identical(as.character(expr[[1L]]), fun) && length(expr) == 2L) {
      summands <- .signed_summands(expr[[2L]])
      if (length(summands) > 1L) {
        nested <- setdiff(
          unlist(lapply(summands, function(s) setdiff(all.names(s$expr), all.vars(s$expr)))),
          c("+", "-", "*", "/", "^", "(")
        )
        return(length(nested) > 0L)
      }
    }
  }
  FALSE
}


# result of find_transformation() for log() before constants were parsed
.legacy_log_transformation <- function(x) {
  plus_minus <- NULL
  base_value <- NULL
  if (grepl("+", x, fixed = TRUE)) {
    plus_minus <- .safe(eval(parse(text = gsub("log\\(([^,\\+)]*)(.*)\\)", "\\2", x))))
    if (is.null(plus_minus)) {
      plus_minus <- .safe(eval(parse(text = gsub("log\\(([^,\\+)]*)(.*)\\)", "\\1", x))))
    }
  } else if (grepl(",", x, fixed = TRUE)) {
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
  if (
    (is.null(plus_minus) || is.function(plus_minus)) && (is.null(base_value) || is.na(base_value))
  ) {
    "log"
  } else if (!is.null(base_value) && !is.na(base_value)) {
    paste0("log(x,base=", base_value, ")")
  } else {
    paste0("log(x+", plus_minus, ")")
  }
}


# Constant `c` in `fun(y + c)`, `fun(c + y)`, `fun(y - c)` (returned as `-c`)
# and `fun(c - y)`. The argument is split into signed summands. Exactly one
# summand must be non-constant. Returns a list with the summed constant and the
# sign of the non-constant summand (-1 for `c - y`), or NULL if the argument
# is not a shifted response.
.arithmetic_constant <- function(term, fun) {
  for (i in term) {
    expr <- .safe(str2lang(i), on_error = NULL)
    # unwrap `(` and `I()` as .transformation_call() does
    while (
      is.call(expr) &&
        length(expr) == 2L &&
        (identical(expr[[1L]], quote(`(`)) || identical(expr[[1L]], quote(I)))
    ) {
      expr <- expr[[2L]]
    }
    value <- .constant_of_call(expr, fun)
    if (!is.null(value)) {
      return(value)
    }
  }
  NULL
}


# numeric expression without data variables. Names from base R, such as `pi`,
# are constants
.is_constant <- function(e) {
  all(vapply(all.vars(e), exists, logical(1), envir = baseenv(), inherits = FALSE)) &&
    is.numeric(.safe(eval(e, baseenv())))
}


.signed_summands <- function(e, sign = 1) {
  if (is.call(e) && length(e) == 3L && as.character(e[[1L]]) %in% c("+", "-")) {
    c(
      .signed_summands(e[[2L]], sign),
      .signed_summands(e[[3L]], if (identical(as.character(e[[1L]]), "-")) -sign else sign)
    )
  } else {
    list(list(expr = e, sign = sign))
  }
}


.constant_of_call <- function(expr, fun) {
  if (!is.call(expr) || !identical(as.character(expr[[1L]]), fun) || length(expr) != 2L) {
    return(NULL)
  }
  summands <- .signed_summands(expr[[2L]])
  if (length(summands) < 2L) {
    return(NULL)
  }
  constant <- vapply(summands, function(s) .is_constant(s$expr), logical(1))
  if (sum(!constant) != 1L) {
    return(NULL)
  }
  list(
    constant = sum(vapply(
      summands[constant],
      function(s) s$sign * eval(s$expr, baseenv()),
      numeric(1)
    )),
    sign = summands[[which(!constant)]]$sign
  )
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
      .transformation_call(conditional[[2L]]) %in% c("+", "-", "*", "/", "^", "**", ":")
  ) {
    model_terms[["response"]] <- safe_deparse(conditional[[2L]])
  }
  model_terms
}

.transformation_call <- function(expr) {
  while (
    is.call(expr) &&
      length(expr) == 2L &&
      (identical(expr[[1L]], quote(`(`)) || identical(expr[[1L]], quote(I)))
  ) {
    expr <- expr[[2L]]
  }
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
