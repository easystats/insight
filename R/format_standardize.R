#' Format a standardized vector
#'
#' Transform a numeric vector into labels in units of the standard deviation
#' (or of the median absolute deviation), e.g. `c("-1 SD", "Mean", "+1 SD")`.
#' This is useful to label the values of a moderator in plots.
#'
#' @param x A numeric vector. If `reference` is not supplied, `x` must already
#'   be standardized, e.g. the output of [datawizard::standardize()]. If
#'   `reference` is supplied, `x` is on the scale of `reference` and is
#'   standardized with the center and the scale of `reference`.
#' @param reference A numeric vector from which the center (mean or median) and
#'   the scale (SD or MAD) are computed. If it has the attributes `center` and
#'   `scale`, e.g. from [datawizard::standardize()], these are used instead.
#' @param robust Logical. If `TRUE`, the median and the median absolute
#'   deviation (MAD) are used instead of the mean and the SD. If `reference`
#'   has the attribute `robust`, e.g. from [datawizard::standardize()], that
#'   attribute is used instead.
#' @param digits Number of digits for rounding the standardized values.
#' @param protect_integers Logical. If `TRUE`, whole numbers are printed
#'   without decimals, e.g. `"+1 SD"` instead of `"+1.0 SD"`.
#' @param ... Other arguments passed to [format_value()].
#'
#' @return A factor of labels, with the levels ordered from the largest to the
#'   smallest value. Missing values in `x` remain `NA`.
#'
#' @examples
#' format_standardize(c(-1, 0, 1))
#' format_standardize(c(-1, 0, 1), protect_integers = FALSE)
#'
#' # x on the scale of the reference
#' format_standardize(c(2, 3, 4), reference = mtcars$wt)
#' format_standardize(c(2, 3, 4), reference = mtcars$wt, robust = TRUE)
#'
#' @examplesIf requireNamespace("datawizard", quietly = TRUE)
#' # standardized values with their center and scale as attributes
#' format_standardize(datawizard::standardize(mtcars$wt), digits = 1)
#' @export
format_standardize <- function(
  x,
  reference = x,
  robust = FALSE,
  digits = 1,
  protect_integers = TRUE,
  ...
) {
  if (!is.numeric(x)) {
    format_error("`x` must be a numeric vector.")
  }
  # without a reference, `x` is already standardized
  is_standardized <- missing(reference)

  # check if robust info is stored in attributes
  if ("robust" %in% names(attributes(reference))) {
    robust <- isTRUE(attributes(reference)$robust)
  }

  # find parameters and their names
  if (robust) {
    central <- stats::median(reference, na.rm = TRUE)
    central_name <- "Median"
    deviation <- stats::mad(reference, na.rm = TRUE)
    deviation_name <- "MAD"
  } else {
    central <- mean(reference, na.rm = TRUE)
    central_name <- "Mean"
    deviation <- stats::sd(reference, na.rm = TRUE)
    deviation_name <- "SD"
  }

  # use center and scale if they are stored as attributes
  if ("center" %in% names(attributes(reference))) {
    central <- attributes(reference)$center
  }
  if ("scale" %in% names(attributes(reference))) {
    deviation <- attributes(reference)$scale
  }

  # express in deviations
  if (!is_standardized) {
    x <- (x - central) / deviation
  }
  x <- round(as.vector(x), digits = digits)

  # format vector as character
  out <- format_value(
    x,
    digits = digits,
    protect_integers = protect_integers,
    ...
  )
  positive <- !is.na(x) & x > 0
  out[positive] <- paste0("+", out[positive])
  out <- paste(out, deviation_name)
  out[which(x == 0)] <- central_name
  out[is.na(x)] <- NA

  # levels are ordered from the largest to the smallest value
  factor(out, levels = unique(out[order(x, decreasing = TRUE)]))
}
