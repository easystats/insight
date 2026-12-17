#' @keywords internal
.degrees_of_freedom_betwithin <- function(x, ...) {
  UseMethod(".degrees_of_freedom_betwithin")
}

#' @keywords internal
.degrees_of_freedom_betwithin.default <- function(x, ...) {
  if (!is_mixed_model(x)) {
    format_error("Model must be a mixed model.")
  }

  # models with one grouping factor: SAS "DDFM=BETWITHIN" rule
  out <- .betwithin_sas(x)
  if (!is.null(out)) {
    return(out)
  }

  ngrps <- sum(.n_randomeffects(x))
  parameters <- find_parameters(x, effects = "fixed")[["conditional"]]
  within_effects <- unlist(find_random_slopes(x))
  has_intcp <- has_intercept(x)

  ddf_within <- ngrps - n_parameters(x)
  ddf_between <- n_obs(x, disaggregate = TRUE) - ngrps - n_parameters(x)

  if (has_intcp) {
    ddf_between <- ddf_between - 1
    ddf_within <- ddf_within - 1
  }

  within_index <- match(within_effects, parameters)
  within_index <- within_index[!is.na(within_index)]
  ddf <- stats::setNames(seq_along(parameters), parameters)

  if (length(within_index) > 0) {
    ddf[match(within_effects, parameters)] <- ddf_within
    ddf[-match(within_effects, parameters)] <- ddf_between
  } else {
    ddf <- ddf_between
  }

  ddf
}


# SAS PROC MIXED DDFM=BETWITHIN for one grouping factor (the "subject").
# Terms that vary within a cluster get N - clusters - rank(within columns).
# All other terms, including the intercept, get clusters - rank(between
# columns). Returns NULL if the rule cannot be applied, e.g. for several
# grouping factors.
.betwithin_sas <- function(x) {
  groups <- find_random(x, split_nested = TRUE, flatten = TRUE)
  if (length(groups) != 1) {
    return(NULL)
  }
  model_matrix <- tryCatch(get_modelmatrix(x), error = function(e) NULL)
  dat <- tryCatch(get_data(x, verbose = FALSE), error = function(e) NULL)
  parameters <- find_parameters(x, effects = "fixed")[["conditional"]]
  assigned <- attr(model_matrix, "assign")
  usable <- !is.null(model_matrix) &&
    !is.null(dat) &&
    !is.null(assigned) &&
    groups %in% colnames(dat) &&
    nrow(model_matrix) == nrow(dat) &&
    all(parameters %in% colnames(model_matrix))
  if (!usable) {
    return(NULL)
  }
  grp <- dat[[groups]]
  varies <- vapply(
    seq_len(ncol(model_matrix)),
    function(i) {
      any(stats::ave(model_matrix[, i], grp, FUN = function(v) length(unique(v))) > 1)
    },
    logical(1)
  )
  # a term is a within term if any of its columns varies within a cluster
  within_terms <- unique(assigned[varies & assigned > 0])
  is_within <- assigned %in% within_terms
  n_groups <- n_unique(grp)
  rank_of <- function(i) {
    if (any(i)) qr(model_matrix[, i, drop = FALSE])$rank else 0
  }
  ddf_within <- nrow(model_matrix) - n_groups - rank_of(is_within)
  ddf_between <- n_groups - rank_of(!is_within)
  out <- ifelse(is_within, ddf_within, ddf_between)
  stats::setNames(out, colnames(model_matrix))[parameters]
}


.n_randomeffects <- function(x) {
  vapply(
    get_data(x, verbose = FALSE)[find_random(x, split_nested = TRUE, flatten = TRUE)],
    n_unique,
    numeric(1)
  )
}
