# Format a standardized vector

Transform a numeric vector into labels in units of the standard
deviation (or of the median absolute deviation), e.g.
`c("-1 SD", "Mean", "+1 SD")`. This is useful to label the values of a
moderator in plots.

## Usage

``` r
format_standardize(
  x,
  reference = x,
  robust = FALSE,
  digits = 1,
  protect_integers = TRUE,
  ...
)
```

## Arguments

- x:

  A numeric vector. If `reference` is not supplied, `x` must already be
  standardized, e.g. the output of
  [`datawizard::standardize()`](https://easystats.github.io/datawizard/reference/standardize.html).
  If `reference` is supplied, `x` is on the scale of `reference` and is
  standardized with the center and the scale of `reference`.

- reference:

  A numeric vector from which the center (mean or median) and the scale
  (SD or MAD) are computed. If it has the attributes `center` and
  `scale`, e.g. from
  [`datawizard::standardize()`](https://easystats.github.io/datawizard/reference/standardize.html),
  these are used instead.

- robust:

  Logical. If `TRUE`, the median and the median absolute deviation (MAD)
  are used instead of the mean and the SD. If `reference` has the
  attribute `robust`, e.g. from
  [`datawizard::standardize()`](https://easystats.github.io/datawizard/reference/standardize.html),
  that attribute is used instead.

- digits:

  Number of digits for rounding the standardized values.

- protect_integers:

  Logical. If `TRUE`, whole numbers are printed without decimals, e.g.
  `"+1 SD"` instead of `"+1.0 SD"`.

- ...:

  Other arguments passed to
  [`format_value()`](https://easystats.github.io/insight/reference/format_value.md).

## Value

A factor of labels, with the levels ordered from the largest to the
smallest value. Missing values in `x` remain `NA`.

## Examples

``` r
format_standardize(c(-1, 0, 1))
#> [1] -1 SD Mean  +1 SD
#> Levels: +1 SD Mean -1 SD
format_standardize(c(-1, 0, 1), protect_integers = FALSE)
#> [1] -1.0 SD Mean    +1.0 SD
#> Levels: +1.0 SD Mean -1.0 SD

# x on the scale of the reference
format_standardize(c(2, 3, 4), reference = mtcars$wt)
#> [1] -1.2 SD -0.2 SD +0.8 SD
#> Levels: +0.8 SD -0.2 SD -1.2 SD
format_standardize(c(2, 3, 4), reference = mtcars$wt, robust = TRUE)
#> [1] -1.7 MAD -0.4 MAD +0.9 MAD
#> Levels: +0.9 MAD -0.4 MAD -1.7 MAD

# standardized values with their center and scale as attributes
format_standardize(datawizard::standardize(mtcars$wt), digits = 1)
#>  [1] -0.6 SD -0.3 SD -0.9 SD Mean    +0.2 SD +0.2 SD +0.4 SD Mean    -0.1 SD
#> [10] +0.2 SD +0.2 SD +0.9 SD +0.5 SD +0.6 SD +2.1 SD +2.3 SD +2.2 SD -1.0 SD
#> [19] -1.6 SD -1.4 SD -0.8 SD +0.3 SD +0.2 SD +0.6 SD +0.6 SD -1.3 SD -1.1 SD
#> [28] -1.7 SD Mean    -0.5 SD +0.4 SD -0.4 SD
#> 23 Levels: +2.3 SD +2.2 SD +2.1 SD +0.9 SD +0.6 SD +0.5 SD +0.4 SD ... -1.7 SD
```
