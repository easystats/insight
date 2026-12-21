# GAM -------------------------------------------------------------------
# =======================================================================
#' @rdname get_predicted
#' @export
get_predicted.gam <- function(
  x,
  data = NULL,
  predict = "expectation",
  ci = NULL,
  include_random = TRUE,
  include_smooth = TRUE,
  iterations = NULL,
  verbose = TRUE,
  ...
) {
  # allow users to set `predict=NULL` and specify `type` directly
  if (!is.null(predict)) {
    predict <- match.arg(
      predict,
      choices = c(
        "expectation",
        "expected",
        "link",
        "prediction",
        "predicted",
        "classification"
      )
    )

    # validation checks. Prediction intervals are available for the gaussian
    # family with identity link, and for the binomial and Poisson family, as
    # for `glm` models. For other families, we fall back to confidence
    # intervals.
    if (predict %in% c("prediction", "predicted") && is.null(.get_predicted_pi_family(x))) {
      if (verbose) {
        format_warning(
          "`predict=\"prediction\"` is currently not available for GAM models with this family.",
          "Changing to `predict=\"expectation\"`."
        )
      }
      predict <- "expectation"
    }
  }

  # Sanitize input
  my_args <- .get_predicted_args(
    x,
    data = data,
    predict = predict,
    ci = ci,
    include_random = include_random,
    include_smooth = include_smooth,
    verbose = verbose,
    ...
  )

  if (inherits(x, c("gamm", "list"))) {
    x <- x$gam
  }
  pi_family <- .get_predicted_pi_family(x)

  # Prediction function
  predict_function <- function(x, data, se.fit = TRUE, ...) {
    dot_args <- list(...)
    dot_args[["type"]] <- NULL
    predict_args <- list(
      x,
      newdata = data,
      type = my_args$type,
      re.form = my_args$re.form,
      unconditional = FALSE,
      se.fit = se.fit
    )
    predict_args <- c(predict_args, dot_args)
    do.call(stats::predict, compact_list(predict_args))
  }

  boot_function <- function(x, data, ...) {
    predict_function(x, data, se.fit = FALSE, ...)
  }

  # Get prediction
  if (is.null(ci)) {
    rez <- predict_function(x, data = my_args$data, se.fit = FALSE, ...)
    rez <- list(fit = rez)
  } else {
    rez <- predict_function(x, data = my_args$data, se.fit = TRUE, ...)
  }

  if (is.null(iterations)) {
    predictions <- rez$fit
  } else {
    predictions <- .get_predicted_boot(
      x,
      data = my_args$data,
      predict_function = boot_function,
      iterations = iterations,
      verbose = verbose,
      ...
    )
  }

  # Get CI
  if (is.null(ci)) {
    ci_data <- NULL
  } else {
    se <- rez$se.fit
    if (identical(my_args$ci_type, "prediction") && !is.null(pi_family)) {
      if (pi_family == "gaussian") {
        # add the residual variance to the variance of the prediction
        resid_sd <- .safe(sqrt(x$sig2))
        if (is.null(resid_sd)) {
          resid_sd <- get_sigma(x, verbose = FALSE)
        }
        se <- sqrt(se^2 + resid_sd^2)
      } else {
        # binomial and Poisson: quantiles of the response distribution
        se <- NULL
      }
    }
    if (identical(my_args$ci_type, "prediction") && !is.null(pi_family)) {
      # also used for several `ci` levels
      ci_data <- get_predicted_ci(
        x,
        predictions,
        data = my_args$data,
        se = se,
        ci = ci,
        ci_type = "prediction",
        verbose = verbose
      )
    } else {
      ci_data <- .get_predicted_se_to_ci(
        x,
        predictions = predictions,
        se = se,
        ci = ci,
        verbose = verbose
      )
    }
  }
  out <- .get_predicted_transform(
    x,
    predictions,
    my_args,
    ci_data,
    verbose = verbose,
    ...
  )
  .get_predicted_out(out$predictions, my_args = my_args, ci_data = out$ci_data)
}

#' @export
get_predicted.gamm <- get_predicted.gam

#' @export
get_predicted.Gam <- get_predicted.gam

#' @export
get_predicted.list <- get_predicted.gam # gamm4


# GAMLSS -----------------------------------------------------------------
# =======================================================================

#' @export
get_predicted.gamlss <- function(
  x,
  data = NULL,
  predict = "expectation",
  ci = NULL,
  include_smooth = TRUE,
  iterations = NULL,
  verbose = TRUE,
  ...
) {
  get_predicted.default(
    x,
    data = NULL,
    predict = "expectation",
    ci = NULL,
    include_smooth = include_smooth,
    iterations = iterations,
    verbose = FALSE,
    ...
  )
}
