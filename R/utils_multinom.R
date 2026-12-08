.check_multinom_link_input <- function(values, n_classes) {
  if (!is.matrix(values) || !is.numeric(values) || ncol(values) != n_classes) {
    received <- if (is.matrix(values)) {
      sprintf("Received a matrix with %d columns and storage type %s.", ncol(values), typeof(values))
    } else {
      sprintf("Received an object of type %s without matrix dimensions.", typeof(values))
    }
    format_error(
      sprintf("Supply a numeric matrix with %d columns, one per outcome class.", n_classes),
      "Use one row per observation, including a one-row matrix for a single observation.",
      received
    )
  }
}
