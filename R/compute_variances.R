.compute_variances <- function(
  model,
  component,
  name_fun = "get_variance",
  name_full = "random effect variances",
  verbose = TRUE,
  tolerance = 1e-8,
  model_component = "full",
  model_null = NULL,
  approximation = "lognormal",
  ...
) {
  ## Original code taken from GitGub-Repo of package glmmTMB
  ## Author: Ben Bolker, who used an cleaned-up/adapted
  ## version of Jon Lefcheck's code from SEMfit

  ## Revisions and adaption to more complex models and other packages
  ## by Daniel Lüdecke

  # sanity check - only proceed for mixed models
  if (!is_mixed_model(model)) {
    if (verbose) {
      format_warning(
        "This function only works for mixed models, i.e. models with random effects."
      )
    }
    return(NULL)
  }

  faminfo <- model_info(model, response = 1, verbose = FALSE)

  # check argument
  approx_method <- validate_argument(
    approximation,
    c("lognormal", "delta", "trigamma", "observation_level")
  )

  # check whether R2 should be calculated for the full model, or the
  # conditional model only
  if (is.null(model_component) || model_component %in% c("zi", "zero_inflated")) {
    model_component <- "full"
  }

  # a zero-truncated glmmTMB model without zero-inflation part has no zero
  # part, so its conditional component is the whole model
  if (
    !identical(model_component, "full") &&
      inherits(model, "glmmTMB") &&
      any(startsWith(faminfo$family, "truncated_")) &&
      is.null(find_formula(model, verbose = FALSE)$zero_inflated)
  ) {
    model_component <- "full"
  }

  # sanity checks - distribution supported with requested component?
  if (
    (any(startsWith(faminfo$family, "truncated_")) ||
      any(startsWith(faminfo$family, "hurdle"))) &&
      model_component != "full"
  ) {
    if (verbose) {
      format_warning(
        "Truncated or hurdle families are only supported for `model_component = \"full\"`."
      )
    }
    return(NA)
  }

  # zero-inflated model, but not conditioning on full model?
  if (
    !identical(model_component, "full") &&
      (faminfo$is_zero_inflated || faminfo$is_hurdle) &&
      verbose
  ) {
    format_alert(
      "Zero-inflation part of the model is not considered for variance decomposition. Use `model_component = \"full\"` to take both the conditional and the zero-inflation model into account."
    )
  }

  # zero-inflated and hurdle models of brms: the residual variance of the
  # response is not available, see #889
  if (
    inherits(model, "brmsfit") &&
      (isTRUE(faminfo$is_zero_inflated) || isTRUE(faminfo$is_hurdle))
  ) {
    if (verbose) {
      format_alert(
        paste(
          "The distribution-specific variance of zero-inflated and hurdle",
          "`brms` models is not available. Returning `NULL` instead."
        )
      )
    }
    return(NULL)
  }

  # rename lme4 neg-binom family
  if (startsWith(faminfo$family, "Negative Binomial")) {
    faminfo$family <- "negative binomial"
  }

  # get necessary model information, like fixed and random effects,
  # variance-covariance matrix etc.
  mixed_effects_info <- get_mixed_info(model, verbose = verbose, ...)

  # the null model, its mixed-model information and its random effect
  # variances are only needed for the distribution-specific variance of some
  # families (count, Tweedie, beta, beta-binomial, log-normal, and the
  # observation-level approximation of binomial models). They are fitted
  # lazily, on first use. Gaussian models use the standard deviation on the
  # data scale. Cumulative brms models use a constant on the link scale.
  linear_data_variance <- faminfo$is_linear &&
    !faminfo$is_tweedie &&
    !identical(faminfo$family, "lognormal")
  cumulative_link_variance <- .is_brms_cumulative(model) &&
    approx_method != "observation_level"
  needs_null_model <- !linear_data_variance && !cumulative_link_variance
  null_supplied <- model_null
  delayedAssign(
    "model_null",
    if (!needs_null_model || !is.null(null_supplied)) {
      null_supplied
    } else {
      .safe(null_model(model, verbose = FALSE))
    }
  )
  delayedAssign(
    "me_info_null",
    if (needs_null_model) get_mixed_info(model_null, verbose = verbose, ...)
  )

  # Test for non-zero random effects ((near) singularity)
  no_random_variance <- FALSE
  singular_fit <- isTRUE(.safe(performance::check_singularity(
    model,
    tolerance = tolerance
  )))

  if (singular_fit && !(component %in% c("slope", "intercept"))) {
    if (verbose) {
      format_warning(
        sprintf(
          "Can't compute %s. Some variance components equal zero. Your model may suffer from singularity (see `?lme4::isSingular` and `?performance::check_singularity`).",
          name_full
        ),
        "Decrease the `tolerance` level to force the calculation of random effect variances, or impose priors on your random effects parameters (using packages like `brms` or `glmmTMB`)."
      )
    }
    no_random_variance <- TRUE
  }

  # initialize return values, if not all components are requested
  var.fixed <- NULL
  var.random <- NULL
  var.residual <- NULL
  var.distribution <- NULL
  var.dispersion <- NULL
  var.intercept <- NULL
  var.slope <- NULL
  cor.slope_intercept <- NULL
  cor.slopes <- NULL

  # Get variance of fixed effects: multiply coefs by design matrix
  if (component %in% c("fixed", "all")) {
    var.fixed <- .compute_variance_fixed(model, mixed_effects_info)
  }

  # Are random slopes present as fixed effects? Warn.
  if (!.random_slopes_in_fixed(model) && verbose) {
    format_warning(
      sprintf(
        "Random slopes not present as fixed effects. This artificially inflates the conditional %s.",
        name_full
      ),
      "Respecify the fixed effects structure of your model (add random slopes as fixed effects)."
    )
  }

  # Separate observation variance from variance of random effects, e.g.
  # if we have a random effects term that has one observation per group
  # (i.e. number of random effects "groups" is the same as number of
  # observations in the model)
  nr <- vapply(mixed_effects_info$re, nrow, numeric(1))
  not_obs_terms <- names(nr[nr != n_obs(model)])
  obs_terms <- names(nr[nr == n_obs(model)])

  # Variance of random effects
  if (component %in% c("random", "all") && isFALSE(no_random_variance)) {
    var.random <- .compute_variance_random(model, not_obs_terms, mixed_effects_info)
  }

  # Variance of random effects for NULL model (lazy, see above)
  delayedAssign(
    "var.random_null",
    if (!singular_fit && !is.null(me_info_null)) {
      # Separate observation variance from variance of random effects
      nr_null <- vapply(me_info_null$re, nrow, numeric(1))
      not_obs_terms_null <- names(nr_null[nr_null != n_obs(model_null)])
      .compute_variance_random(
        model = model_null,
        not_obs_terms_null,
        mixed_effects_info = me_info_null
      )
    }
  )

  # Residual variance, which is defined as the variance due to
  # additive dispersion and the distribution-specific variance (Johnson et al. 2014)

  if (component %in% c("residual", "distribution", "all")) {
    var.distribution <- .compute_variance_distribution(
      model,
      faminfo,
      model_null = model_null,
      revar_null = var.random_null,
      approx_method = approximation,
      name = name_full,
      model_component = model_component,
      verbose = verbose
    )
  }

  if (component %in% c("residual", "dispersion", "all")) {
    var.dispersion <- .compute_variance_dispersion(
      model,
      mixed_effects_info = mixed_effects_info,
      faminfo = faminfo,
      obs_terms = obs_terms
    )
  }

  if (component %in% c("residual", "all")) {
    var.residual <- var.distribution + var.dispersion
  }

  if (isTRUE(faminfo$is_mixed) || inherits(model, c("wblm", "wbgee"))) {
    if (component %in% c("intercept", "all")) {
      var.intercept <- .between_subject_variance(mixed_effects_info)
    }

    if (component %in% c("slope", "all")) {
      var.slope <- .random_slope_variance(model, mixed_effects_info)
    }

    if (component %in% c("rho01", "all")) {
      cor.slope_intercept <- .random_slope_intercept_corr(model, mixed_effects_info)
    }

    if (component %in% c("rho00", "all")) {
      cor.slopes <- .random_slopes_corr(model, mixed_effects_info)
    }
  } else {
    var.intercept <- NULL
    var.slope <- NULL
    cor.slope_intercept <- NULL
    cor.slopes <- NULL
  }

  # if we only need residual variance, we can delete those
  # values again...
  if (component == "residual") {
    var.distribution <- NULL
    var.dispersion <- NULL
  }

  compact_list(list(
    var.fixed = var.fixed,
    var.random = var.random,
    var.residual = var.residual,
    var.distribution = var.distribution,
    var.dispersion = var.dispersion,
    var.intercept = var.intercept,
    var.slope = var.slope,
    cor.slope_intercept = cor.slope_intercept,
    cor.slopes = cor.slopes
  ))
}


# helper-function, telling user if family / distribution
# is supported or not
.badlink <- function(link, family, verbose = TRUE) {
  if (verbose) {
    format_warning(sprintf(
      "Model link `%s` is not yet supported for the %s distribution.",
      link,
      family
    ))
  }
  return(NA)
}


# glmmTMB returns a list of model information, one for conditional
# and one for zero-inflated part, so here we "unlist" it, returning
# only the conditional part.
.collapse_cond <- function(x) {
  if (is.list(x) && "cond" %in% names(x)) {
    x[["cond"]]
  } else {
    x
  }
}


# same as above, but for the zero-inflation component
.collapse_zi <- function(x) {
  if (is.list(x) && "zi" %in% names(x)) {
    x[["zi"]]
  } else {
    x
  }
}


# fixed effects variance ------------------------------------------------------
#
# This is in line with Nakagawa et al. 2017, Suppl. 2
# see https://royalsocietypublishing.org/action/downloadSupplement?doi=10.1098%2Frsif.2017.0213&file=rsif20170213supp2.pdf
#
# However, package MuMIn differs and uses "fitted()" instead, leading to minor
# deviations
# -----------------------------------------------------------------------------
.compute_variance_fixed <- function(model, mixed_effects_info) {
  if (inherits(model, "brmsfit")) {
    # population-level linear predictor, which includes terms like `mo()`,
    # `s()`, `me()` and `gp()` that are not part of the model matrix. For
    # ordinal models, the thresholds are not part of the linear predictor.
    check_if_installed("brms")
    linpred <- brms::posterior_linpred(model, re_formula = NA)
    stats::var(colMeans(linpred))
  } else if (inherits(model, "coxme")) {
    mixed_effects_info$X <- mixed_effects_info$X[, -1, drop = FALSE] # remove intercept
    with(mixed_effects_info, stats::var(as.vector(beta %*% t(X))))
  } else {
    with(mixed_effects_info, stats::var(as.vector(beta %*% t(X))))
  }
}


# brms models with a cumulative family, for which the latent variable has a
# fixed residual variance, as for binomial models
.is_brms_cumulative <- function(model) {
  inherits(model, "brmsfit") && identical(model$family$family, "cumulative")
}


# dispersion-specific variance ----
# ---------------------------------
.compute_variance_dispersion <- function(model, mixed_effects_info, faminfo, obs_terms) {
  if (faminfo$is_linear) {
    0
  } else if (length(obs_terms) == 0) {
    0
  } else {
    .compute_variance_random(model, obs_terms, mixed_effects_info)
  }
}


# variance associated with a random-effects term (Johnson 2014) --------------
#
# This is in line with Nakagawa et al. 2017, Suppl. 2, and package MuMIm
# see https://royalsocietypublishing.org/action/downloadSupplement?doi=10.1098%2Frsif.2017.0213&file=rsif20170213supp2.pdf
# ----------------------------------------------------------------------------
.compute_variance_random <- function(model, terms, mixed_effects_info) {
  if (is.null(terms)) {
    return(NULL)
  }
  # fix for models w/o intercept
  X <- mixed_effects_info$X
  if (!any(startsWith(colnames(X), "(Intercept)"))) {
    X <- cbind("(Intercept)" = 1, X)
  }
  delayedAssign("random_matrices", .random_effects_modelmatrices(model, nrow(X)))

  .sigma_sum <- function(Sigma) {
    rn <- rownames(Sigma)

    # The model matrix of the fixed effects doesn't have random slopes that are
    # not present as fixed effects, or all columns of terms like `(0 + f | g)`.
    # The smallest matrix with all columns is the one of this term.
    if (!all(rn == "(Intercept)")) {
      Z <- Filter(function(i) all(rn %in% colnames(i)), random_matrices)
      if (length(Z) > 0L) {
        X <- Z[[which.min(vapply(Z, ncol, integer(1)))]]
      }
    }

    valid <- rn %in% colnames(X)
    if (!all(valid)) {
      rn <- rn[valid]
      Sigma <- Sigma[valid, valid, drop = FALSE]
    }

    Z <- X[, rn, drop = FALSE]
    Z.m <- Z %*% Sigma
    sum(diag(crossprod(Z.m, Z))) / n_obs(model)
  }

  # if (inherits(x, "MixMod")) {
  #   .sigma_sum(mixed_effects_info$vc)
  # } else {
  #   sum(sapply(mixed_effects_info$vc[terms], .sigma_sum))
  # }
  vc_terms <- .vc_random_terms(mixed_effects_info)
  sum(sapply(mixed_effects_info$vc[vc_terms %in% terms], .sigma_sum))
}


# Model matrices of the random effects, one for each term. The column names are
# the names of the random effects in the covariance matrices. Columns of two
# terms can have the same name, but another coding. With sum contrasts, both
# terms of `(0 + f | g) + (f | h)` have a column "f1". `find_formula()` splits
# `(f || g)` into two terms, but glmmTMB has one covariance matrix for them. So
# there is also a matrix for all terms with the same group. Matrices that can't
# be created are left out.
.random_effects_modelmatrices <- function(model, n) {
  random_formula <- .safe(find_formula(model, verbose = FALSE)$random)
  if (inherits(random_formula, "formula")) {
    random_formula <- list(random_formula)
  }
  # from `~ x | group` to `~ x`
  slopes <- lapply(random_formula, function(f) {
    f[[2]] <- f[[2]][[2]]
    f
  })
  groups <- vapply(random_formula, function(f) safe_deparse(f[[2]][[3]]), character(1))
  same_group <- Filter(function(f) length(f) > 1L, split(slopes, groups))
  joined <- lapply(same_group, function(f) {
    term_labels <- unlist(lapply(f, function(i) labels(stats::terms(i))))
    stats::reformulate(c("1", term_labels), env = environment(f[[1]]))
  })

  # lme4 and glmmTMB ignore the argument `contrasts` for random slopes
  model_contrasts <- if (inherits(model, "lme")) model$contrasts
  # the model frame also has the transformed variables, like `log(x)`
  model_frame <- .safe(stats::model.frame(model))
  delayedAssign("model_data", .safe(get_data(model, verbose = FALSE)))

  out <- lapply(c(slopes, joined), function(f) {
    contr <- model_contrasts[names(model_contrasts) %in% all.vars(f)]
    Z <- .safe(stats::model.matrix(f, data = model_frame, contrasts.arg = contr))
    if (is.null(Z) || nrow(Z) != n) {
      Z <- .safe(stats::model.matrix(f, data = model_data, contrasts.arg = contr))
    }
    if (!is.null(Z) && nrow(Z) == n) Z
  })
  compact_list(out)
}


# map each element of VarCorr() to its term in ranef(). lme4 splits
# uncorrelated terms like (x || g) into several VarCorr() elements ("g",
# "g.1"), and names nested terms with make.names() ("subgrp.grp"), while
# ranef() returns one element "g" or "subgrp:grp"
.vc_random_terms <- function(mixed_effects_info) {
  vc_names <- names(mixed_effects_info$vc)
  re_names <- names(mixed_effects_info$re)
  idx <- match(vc_names, re_names)
  no_match <- is.na(idx)
  idx[no_match] <- match(vc_names[no_match], make.names(re_names))
  no_match <- is.na(idx)
  idx[no_match] <- match(
    sub("\\.[0-9]+$", "", vc_names[no_match]),
    make.names(re_names)
  )
  re_names[idx]
}


# distribution-specific (residual) variance (Nakagawa et al. 2017) ------------
# (also call obersvation level variance).
#
# This is in line with Nakagawa et al. 2017, Suppl. 2, and package MuMIm
# see https://royalsocietypublishing.org/action/downloadSupplement?doi=10.1098%2Frsif.2017.0213&file=rsif20170213supp2.pdf
#
# We need:
# - the overdispersion parameter / sigma
# - the null model for the conditional mean (for the observation level variance)
#
# There may be small deviations to Nakagawa et al. for the null-model, which
# despite being correctly re-formulated in "null_model()", returns slightly
# different values for the log/delta/trigamma approximation.
# -----------------------------------------------------------------------------
.compute_variance_distribution <- function(
  model,
  faminfo,
  model_null = NULL,
  revar_null = NULL,
  name,
  approx_method = "lognormal",
  model_component = NULL,
  verbose = TRUE
) {
  # get overdispersion parameter / sigma
  sig <- .safe(.get_sigma(model, no_recursion = TRUE))

  if (is.null(sig)) {
    # for brms-models, when sigma is modeled, there is no longer a
    # single sigma parameter. in this case, we can't calculate residual
    # variance and return NULL. intercept-only sigma (`sigma ~ 1`) is
    # handled in ".get_sigma()", so we only get here when sigma varies
    if (inherits(model, "brmsfit")) {
      model_params <- find_parameters(model)
      params <- unlist(
        compact_list(model_params[c("conditional", "sigma")]),
        use.names = FALSE
      )
      sigma_params <- grepl("b_sigma", params, fixed = TRUE)
      # random-only sigma (`sigma ~ 0 + (1 | g)`) has no "b_sigma" parameter
      if (any(sigma_params) || length(model_params$sigma_random)) {
        if (verbose) {
          format_alert(
            "`sigma` is modeled directly, and hence there is no longer a single sigma parameter to calculate the residual variance. Returning `NULL` instead."
          )
        }
        return(NULL)
      }
    }
    sig <- 1
  }

  if (inherits(model, "lme") && !is.null(model$modelStruct$varStruct)) {
    # nlme stores the inverse residual standard deviation multipliers.
    var_weights <- nlme::varWeights(model$modelStruct$varStruct)
    return(mean((sig / var_weights)^2))
  }

  # ------------------------------------------------------------------
  # With a modeled dispersion (`dispformula = ~ x`), glmmTMB's sigma() is NA
  # and there is no single dispersion parameter. Without this check, some
  # families return 0 (a conditional R2 of 1), and others NA without a
  # message about the cause.
  # ------------------------------------------------------------------
  if (inherits(model, "glmmTMB") && !(length(sig) == 1L && is.finite(sig))) {
    if (verbose) {
      format_warning(
        paste0(
          "The distribution-specific variance is not available for `",
          faminfo$family,
          "` models with a modeled dispersion (`dispformula`). Returning `NA`."
        ),
        "Variance-based indices such as R2 and ICC cannot be computed for this model."
      )
    }
    return(NA_real_)
  }

  # ------------------------------------------------------------------
  # The variance of the Conway-Maxwell-Poisson distribution has no closed
  # form. For glmmTMB's compois(), the variance is computed numerically from
  # the mean and sigma() (= 1 / nu) with `family(model)$variance(mu, sigma)`.
  # See https://github.com/easystats/insight/issues/1127
  # The truncated variant has no variance function in glmmTMB, and the
  # zero-inflated variant needs a mixture variance. For both, we return NA,
  # so that R2 and ICC are NA instead of wrong.
  # ------------------------------------------------------------------
  is_zi_compois <- isTRUE(faminfo$family == "compois") &&
    (isTRUE(faminfo$is_zero_inflated) || isTRUE(faminfo$is_hurdle))

  if (isTRUE(faminfo$family == "truncated_compois") || is_zi_compois) {
    if (verbose) {
      format_warning(
        paste0(
          "The distribution-specific variance is not available for the `",
          faminfo$family,
          "` family. Returning `NA`."
        ),
        "Variance-based indices such as R2 and ICC cannot be computed for this model."
      )
    }
    return(NA_real_)
  }

  # Distribution-specific variance depends on the model-family
  # and the related link-function

  if (identical(faminfo$family, "lognormal")) {
    # log-normal ----
    # ---------------

    resid.variance <- .variance_distributional(
      model,
      faminfo = faminfo,
      sig = sig,
      model_null = model_null,
      revar_null = revar_null,
      approx_method = approx_method,
      name = name,
      model_component = model_component,
      verbose = verbose
    )
  } else if (faminfo$is_linear && !faminfo$is_tweedie) {
    # linear / Gaussian ----
    # ----------------------

    resid.variance <- sig^2
  } else if (isTRUE(faminfo$family %in% c("t", "student"))) {
    # Student's t ----
    # ----------------

    resid.variance <- switch(
      faminfo$link_function,
      identity = .variance_family_student(model, sig, verbose = verbose),
      .badlink(faminfo$link_function, faminfo$family, verbose = verbose)
    )
  } else if (
    faminfo$is_binomial ||
      faminfo$is_betabinomial ||
      (faminfo$is_ordinal && inherits(model, "glmmTMB")) ||
      .is_brms_cumulative(model)
  ) {
    # binomial / bernoulli / cumulative link  ----
    # -------------------------------------------

    # we need this to adjust for "cbind()" outcomes
    y_factor <- .binomial_response_weight(model)

    # for observation level approximation, when we don't want the "fixed"
    # residual variance, pi^2/3, but the variance based on the distribution
    # of the response. Ordinal models have no meaningful pmean (glmmTMB fixes
    # the null model's intercept to zero, the thresholds absorb it). pmean is
    # also used for the beta-binomial overdispersion. It needs the null model,
    # which is fitted only if one of the two is requested
    pmean <- NULL
    if (
      !faminfo$is_ordinal &&
        (identical(approx_method, "observation_level") || isTRUE(faminfo$is_betabinomial))
    ) {
      pmean <- .obs_level_variance(
        model_null,
        revar_null,
        model = model,
        verbose = verbose
      )
    }

    # sanity check - clmm-models are "binomial" but have no pmean
    if (is.null(pmean) && identical(approx_method, "observation_level")) {
      approx_method <- "lognormal" # we don't have lognormal, it's just the default
    }

    resid.variance <- switch(
      faminfo$link_function,
      logit = switch(
        approx_method,
        observation_level = 1 / (y_factor * pmean * (1 - pmean)),
        pi^2 / (3 * y_factor)
      ),
      probit = switch(
        approx_method,
        observation_level = 2 *
          pi /
          y_factor *
          pmean *
          (1 - pmean) *
          exp((stats::qnorm(pmean) / sqrt(2))^2)^2,
        1 / y_factor
      ),
      cloglog = ,
      clogloglink = switch(
        approx_method,
        observation_level = pmean / y_factor / log(1 - pmean)^2 / (1 - pmean),
        pi^2 / (6 * y_factor)
      ),
      # cumulative link models only
      loglog = pi^2 / (6 * y_factor),
      .badlink(faminfo$link_function, faminfo$family, verbose = verbose)
    )

    # the beta-binomial adds the variance of the beta-distributed success
    # probability on the link scale to the binomial variance
    if (isTRUE(faminfo$is_betabinomial)) {
      resid.variance <- resid.variance +
        .variance_betabinomial_overdispersion(
          model,
          model_null = model_null,
          faminfo = faminfo,
          phi = sig,
          pmean = pmean,
          verbose = verbose
        )
    }
  } else if (faminfo$is_tweedie) {
    # Tweedie  ----
    # -------------

    resid.variance <- .variance_distributional(
      model,
      faminfo = faminfo,
      sig = sig,
      model_null = model_null,
      revar_null = revar_null,
      approx_method = approx_method,
      name = name,
      verbose = verbose
    )
  } else if (faminfo$is_count || faminfo$family == "compois") {
    # count  ----
    # -----------

    resid.variance <- switch(
      faminfo$link_function,
      log = .variance_distributional(
        model,
        faminfo = faminfo,
        sig = sig,
        model_null = model_null,
        revar_null = revar_null,
        approx_method = approx_method,
        name = name,
        model_component = model_component,
        verbose = verbose
      ),
      sqrt = 0.25 * sig,
      .badlink(faminfo$link_function, faminfo$family, verbose = verbose)
    )
  } else if (faminfo$family %in% c("Gamma", "gamma")) {
    # Gamma  ----
    # -----------

    resid.variance <- switch(
      faminfo$link_function,
      inverse = ,
      identity = stats::family(model)$variance(sig),
      log = switch(
        approx_method,
        delta = 1 / sig^-2,
        trigamma = trigamma(sig^-2),
        log1p(1 / sig^-2)
      ),
      .badlink(faminfo$link_function, faminfo$family, verbose = verbose)
    )
  } else if (faminfo$family == "beta" || faminfo$is_orderedbeta) {
    # (Ordered) Beta  ----
    # --------------------

    # beta models with logit or cloglog link, see `.variance_family_beta_link()`.
    # Ordered beta models only have a logit link. They keep the log-link
    # approximation, see `.variance_family_orderedbeta()`.
    resid.variance <- switch(
      faminfo$link_function,
      logit = ,
      cloglog = ,
      clogloglink = if (faminfo$link_function != "logit" && faminfo$is_orderedbeta) {
        .badlink(faminfo$link_function, faminfo$family, verbose = verbose)
      } else {
        .variance_distributional(
          model,
          faminfo = faminfo,
          sig = sig,
          model_null = model_null,
          revar_null = revar_null,
          name = name,
          approx_method = approx_method,
          model_component = model_component,
          verbose = verbose
        )
      },
      .badlink(faminfo$link_function, faminfo$family, verbose = verbose)
    )
  } else {
    resid.variance <- sig
  }

  resid.variance
}


# helper for .compute_variance_distribution()
#
# calculate weight if we have a "cbind()" response for binomial models
# needed to weight the residual variance
.binomial_response_weight <- function(model) {
  # we need this to adjust for "cbind()" outcomes
  resp_value <- .safe(stats::model.frame(model)[, find_response(model)])
  # sanity check
  if (is.null(resp_value)) {
    resp_value <- .safe(get_data(model, source = "frame")[, find_response(model)])
  }
  if (!is.null(resp_value) && !is.null(ncol(resp_value)) && ncol(resp_value) > 1) {
    mean(rowSums(resp_value, na.rm = TRUE))
  } else {
    1
  }
}


# helper for .compute_variance_distribution()
#
# for observation level approximation, when we don't want the "fixed"
# residual variance, pi^2/3, but the variance based on the distribution
# of the response
.obs_level_variance <- function(model_null, revar_null, model = NULL, verbose = FALSE) {
  fe_null <- .safe(as.numeric(.collapse_cond(.fixef_cond(model_null))))
  .pmean <- function(eta) {
    stats::plogis(
      eta - 0.5 * sum(revar_null) * tanh(eta * (1 + 2 * exp(-0.5 * sum(revar_null))) / 6)
    )
  }
  # for models with offset, we average the expected means of all observations,
  # see ".variance_distributional()"
  offset_null <- .null_model_offset(model_null, model = model, verbose = verbose)
  if (is.null(offset_null) || length(fe_null) != 1L) {
    .safe(as.numeric(.pmean(fe_null)))
  } else {
    .safe(mean(.pmean(fe_null + offset_null)))
  }
}


# helper for .compute_variance_distribution()
#
# returns the offset of the null model (one value per observation), or `NULL`
# if the null model has no offset. If the model has an offset that the null
# model lacks (e.g. because `null_model()` dropped it when refitting) or that
# we cannot extract, the result depends on the scale of the offset, so we warn.
.null_model_offset <- function(model_null, model = NULL, verbose = TRUE) {
  if (is.null(model_null)) {
    return(NULL)
  }
  out <- .offset_values(model_null)
  if (any(out != 0)) {
    return(out)
  }
  if (verbose) {
    offset_model <- if (is.null(model)) NULL else .offset_values(model)
    has_offset <- any(offset_model != 0) ||
      (is.null(out) && !is.null(.safe(find_offset(model_null)))) ||
      (is.null(offset_model) && !is.null(model) && !is.null(.safe(find_offset(model))))
    if (has_offset) {
      format_warning(
        "Could not extract the offset of the null model.",
        "The distribution-specific variance, and hence r-squared and ICC, depend on the scale of the offset."
      )
    }
  }
  NULL
}


# returns the offset of a model (one value per observation, zero for models
# without offset), or `NULL` if it cannot be extracted. For glmmTMB, we take the
# offset that is passed to TMB, because `stats::model.offset()` counts an offset
# given in the `offset` argument twice.
.offset_values <- function(model) {
  out <- .safe(
    if (inherits(model, "glmmTMB")) {
      model$obj$env$data$offset
    } else if (inherits(model, "merMod")) {
      lme4::getME(model, "offset")
    } else {
      stats::model.offset(stats::model.frame(model))
    }
  )
  if (!is.numeric(out) || !length(out) || !all(is.finite(out))) {
    return(NULL)
  }
  as.vector(out)
}


# This is the core-function to calculate the distribution-specific variance
# (also call obersvation level variance). Nakagawa et al. 2017 propose three
# different methods, which are now also implemented here.
#
# This is in line with Nakagawa et al. 2017, Suppl. 2, and package MuMIm
# see https://royalsocietypublishing.org/action/downloadSupplement?doi=10.1098%2Frsif.2017.0213&file=rsif20170213supp2.pdf
#
# There may be small deviations to Nakagawa et al. for the null-model, which
# despite being correctly re-formulated in "null_model()", returns slightly
# different values for the log/delta/trigamma approximation.
#
# what we get here is the following rom the Nakagawa et al. Supplement:
# VarOdF <- 1 / lambda + 1 / thetaF # the delta method
# VarOlF <- log(1 + (1 / lambda) + (1 / thetaF)) # log-normal approximation
# VarOtF <- trigamma((1 / lambda + 1 / thetaF)^(-1)) # trigamma function
# -----------------------------------------------------------------------------
.variance_distributional <- function(
  model,
  faminfo,
  sig,
  model_null = NULL,
  revar_null = NULL,
  name,
  approx_method = "lognormal",
  model_component = NULL,
  verbose = TRUE
) {
  check_if_installed("lme4", "to compute variances for mixed models")

  # cpglmm() models always have a Tweedie distribution. model_info() labels the
  # link as "tweedie" only if it was given as a number, so we also need to check
  # for the log link ("log" or the default), which has a link power of 0
  tweedie_link <- identical(faminfo$link_function, "tweedie") ||
    .is_cpglmm_log_link(model)

  # ------------------------------------------------------------------
  # approximation of distributional variance, see Nakagawa et al. 2017
  # in general want something like log(1+var(x)/mu^2) for log-approximation,
  # and for the other approximations accordingly. Therefore, we need
  # "mu" (the conditional mean of the null model - that's why we need
  # the null model here) and the overdispersion / sigma parameter
  # ------------------------------------------------------------------

  # check if null-model could be computed
  if (is.null(model_null)) {
    mu <- NA
  } else {
    if (inherits(model_null, "cpglmm")) {
      check_if_installed("cplm")
      null_fixef <- unname(cplm::fixef(model_null))
    } else {
      null_fixef <- unname(.collapse_cond(.fixef_cond(model_null)))
    }
    # brmsfit also returns SE and CI, so we just need the first value
    if (inherits(model_null, "brmsfit")) {
      null_fixef <- as.vector(null_fixef)[1]
    }
    mu <- null_fixef
  }

  if (is.na(mu)) {
    if (verbose) {
      format_warning(
        "Can't calculate model's distribution-specific variance. Results are not reliable.",
        "A reason can be that the null model could not be computed manually. Try to fit the null model manually and pass it to `null_model`."
      )
    }
    return(0)
  }

  # the intercept of the null model refers to an offset of zero, so the
  # expected mean would depend on the scale of the offset. For models with
  # offset, we add the offset to the intercept and average the expected means
  # of all observations. Nakagawa et al. 2017 (eq. 5.8, 5.9) define lambda as
  # this mean, E[lambda_ij] = E[y_ij] (#1332)
  offset_null <- .null_model_offset(model_null, model = model, verbose = verbose)
  if (!is.null(offset_null)) {
    mu <- mu + offset_null
  }

  # transform expected mean of the null model
  if (is.null(faminfo$family)) {
    mu <- link_inverse(model)(mu)
  } else {
    # transform mu
    mu <- switch(
      faminfo$family,
      # beta-alike (betabinomial also allows probit and cloglog links,
      # so it uses the model's inverse link below)
      beta = if (faminfo$link_function %in% c("cloglog", "clogloglink")) {
        link_inverse(model)(mu)
      } else {
        stats::plogis(mu)
      },
      ordbeta = stats::plogis(mu),
      # for count models, Nakagawa et al. suggest this transformation
      poisson = ,
      quasipoisson = ,
      genpois = ,
      nbinom = ,
      nbinom1 = ,
      nbinom2 = ,
      nbinom12 = ,
      negbinomial = ,
      tweedie = ,
      compois = ,
      lognormal = ,
      truncated_poisson = ,
      truncated_nbinom1 = ,
      truncated_nbinom2 = ,
      `negative binomial` = exp(mu + 0.5 * as.vector(revar_null)),
      # all other models
      link_inverse(model)(mu)
    )
  }

  # average over observations for models with offset
  if (length(mu) > 1L) {
    mu <- mean(mu)
  }

  # ------------------------------------------------------------------
  # we have to make exception and check for tweedie-link_function here.
  # Some models from tweedie family have saved this information in
  # "faminfo$family", but some also in "faminfo$link_function" (with a different
  # family). So we have to check for both.
  # Same applies to zero-inflated models, that's why we better double-check here.
  # If variances for conditional model only are requested, we check the same
  # families below again.
  # ------------------------------------------------------------------

  # for some glmmTMB families, the squared coefficient of variation of the
  # response is computed directly, see ".variance_cv2_glmmTMB()"
  cv2_direct <- tryCatch(
    .variance_cv2_glmmTMB(
      model,
      model_null = model_null,
      faminfo = faminfo,
      mu = mu,
      sig = sig,
      model_component = model_component,
      verbose = verbose
    ),
    error = function(e) {
      if (verbose) {
        format_warning(
          "Can't calculate model's distribution-specific variance. Results are not reliable.",
          paste("The following error occured: ", e$message)
        )
      }
      0
    }
  )

  # beta models with logit or cloglog link: variance of the linked response,
  # see `.variance_family_beta_link()`. The log-link approximations
  # of Nakagawa et al. (2017) below are not valid for these links.
  if (
    identical(faminfo$family, "beta") &&
      faminfo$link_function %in% c("logit", "cloglog", "clogloglink")
  ) {
    return(.variance_family_beta_link(mu, sig, faminfo$link_function, approx_method))
  }

  cvsquared <- if (!is.null(cv2_direct)) {
    # for the trigamma approximation, we need the inverse
    if (identical(approx_method, "trigamma")) 1 / cv2_direct else cv2_direct
  } else {
    tryCatch(
      {
        if (tweedie_link) {
          # Tweedie models ------------------------------------------------------
          # ---------------------------------------------------------------------
          dispersion_param <- .variance_family_tweedie(model, mu, sig)
        } else if (
          identical(model_component, "full") &&
            (faminfo$is_zero_inflated || faminfo$is_hurdle)
        ) {
          # Zero Inflated models ------------------------------------------------
          # ---------------------------------------------------------------------
          dispersion_param <- switch(
            faminfo$family,

            # (zero-inflated) poisson ----
            # ----------------------------
            poisson = ,
            `zero-inflated poisson` = .variance_family_poisson(model, mu, faminfo),

            # (zero-inflated) negative binomial ----
            # --------------------------------------
            genpois = ,
            nbinom = ,
            nbinom1 = ,
            nbinom2 = ,
            nbinom12 = ,
            negbinomial = ,
            `negative binomial` = ,
            `zero-inflated negative binomial` = .variance_family_nbinom(
              model,
              mu,
              sig,
              faminfo
            ),

            # hurdle and Gamma ----
            # -------------------------
            gamma = ,
            Gamma = ,
            `hurdle poisson` = ,
            truncated_poisson = stats::family(model)$variance(mu),
            truncated_nbinom2 = stats::family(model)$variance(mu, sig),

            # others ----
            # -----------
            sig
          )
        } else {
          # All other families (or conditional model only) ------------------
          # -----------------------------------------------------------------
          dispersion_param <- switch(
            faminfo$family,

            # (compoised) poisson ----
            # ------------------------
            poisson = 1,
            `zero-inflated poisson` = 1,

            # Gamma, exponential ----
            # -----------------------
            gamma = ,
            Gamma = stats::family(model)$variance(sig),

            # negative binomial ----
            # --------------------------------------
            nbinom = ,
            nbinom1 = ,
            nbinom2 = ,
            nbinom12 = ,
            quasipoisson = ,
            negbinomial = ,
            `negative binomial` = ,
            genpois = ,
            `zero-inflated negative binomial` = sig,

            # Conway-Maxwell-Poisson ----
            # ---------------------------
            compois = .variance_family_compois(mu, sig),
            
            # beta-alike ----
            # ---------------
            beta = .variance_family_beta(model, mu, sig),
            ordbeta = .variance_family_orderedbeta(model, mu, sig),
            betabinomial = .variance_family_betabinom(model, mu, sig),

            ## TODO: check alternatives, but probably less accurate
            # betabinomial = .variance_family_beta(model, mu, sig),
            # betabinomial = stats::family(model)$variance(mu, sig),

            # tweed distributions ----
            # ------------------------
            tweedie = .variance_family_tweedie(model, mu, sig),

            # default variance for non-captured distributions ----
            # ----------------------------------------------------
            .variance_family_default(model, mu, verbose)
          )
        }

        if (dispersion_param < 0 && isTRUE(verbose)) {
          format_warning(
            "Model's distribution-specific variance is negative. Results are not reliable."
          )
        }

        # now compute cvsquared -------------------------------------------

        # for cpglmm with tweedie link, the model is not of tweedie family,
        # only the link function is tweedie
        if (tweedie_link) {
          dispersion_param
        } else if (identical(approx_method, "trigamma")) {
          switch(
            faminfo$family,
            nbinom = ,
            nbinom1 = ,
            nbinom2 = ,
            nbinom12 = ,
            negbinomial = ,
            genpois = ,
            `negative binomial` = ((1 / mu) + (1 / dispersion_param))^-1,
            poisson = ,
            quasipoisson = mu / dispersion_param,
            mu^2 / dispersion_param
          )
        } else {
          switch(
            faminfo$family,
            nbinom = ,
            nbinom1 = ,
            nbinom2 = ,
            nbinom12 = ,
            negbinomial = ,
            genpois = ,
            `negative binomial` = (1 / mu) + (1 / dispersion_param),
            poisson = ,
            quasipoisson = dispersion_param / mu,
            dispersion_param / mu^2
          )
        }
      },
      error = function(e) {
        if (verbose) {
          format_warning(
            "Can't calculate model's distribution-specific variance. Results are not reliable.",
            paste("The following error occured: ", e$message)
          )
        }
        0
      }
    )
  }

  switch(
    approx_method,
    delta = cvsquared,
    trigamma = trigamma(cvsquared),
    log1p(cvsquared)
  )
}


# Squared coefficient of variation, Var(y) / E(y)^2, of the response of some
# glmmTMB families, evaluated at the mean "mu" of the null model (as in
# Nakagawa et al. 2017 for Poisson and negative binomial models). Returns NULL
# for all other models and families.
#
# - lognormal: glmmTMB parameterizes the mean and the standard deviation on the
#   data scale, so Var(y) = sigma^2. On the log scale, log(1 + sigma^2 / mu^2)
#   is the variance of the latent normal distribution.
# - genpois: Var(y) = sigma * mu (?glmmTMB::family_glmmTMB).
# - zero-inflated and hurdle count models (full model): with P(y = 0) = p, and
#   mean m and variance v of the conditional (untruncated or zero-truncated)
#   distribution, E(y) = (1 - p) * m and Var(y) = (1 - p) * v + p * (1 - p) * m^2.
#   For the Poisson and the negative binomial family, this is the variance of
#   Zuur et al. (2012) for zero-inflated models.
# -----------------------------------------------------------------------------
.variance_cv2_glmmTMB <- function(
  model,
  model_null,
  faminfo,
  mu,
  sig,
  model_component,
  verbose = TRUE
) {
  if (!inherits(model, "glmmTMB")) {
    return(NULL)
  }
  fam <- faminfo$family
  is_full <- identical(model_component, "full")
  has_zero_part <- is_full && (isTRUE(faminfo$is_zero_inflated) || isTRUE(faminfo$is_hurdle))

  if (identical(fam, "lognormal")) {
    return(sig^2 / mu^2)
  }
  if (identical(fam, "genpois") && !has_zero_part) {
    return(sig / mu)
  }
  if (!has_zero_part) {
    return(NULL)
  }

  # variance and probability of a zero of the untruncated distribution
  untruncated <- switch(
    fam,
    poisson = ,
    truncated_poisson = list(v = mu, p0 = exp(-mu)),
    nbinom2 = ,
    truncated_nbinom2 = list(v = mu * (1 + mu / sig), p0 = (1 + mu / sig)^-sig),
    nbinom1 = ,
    truncated_nbinom1 = list(v = mu * (1 + sig), p0 = (1 + sig)^(-mu / sig)),
    genpois = list(v = mu * sig, p0 = NA_real_)
  )
  if (is.null(untruncated)) {
    return(NULL)
  }

  # mean and variance of the conditional distribution
  if (startsWith(fam, "truncated_")) {
    moments <- .moments_zero_truncated(mu, untruncated$v, untruncated$p0)
    m <- moments$mean
    v <- moments$variance
  } else {
    m <- mu
    v <- untruncated$v
  }

  # probability of a zero from the zero-part of the null model. Random effects
  # in the zero-part are ignored
  zi_intercept <- if (!is.null(model_null)) .safe(.collapse_zi(lme4::fixef(model_null)))
  if (is.null(model_null) || is.null(zi_intercept)) {
    if (verbose) {
      format_warning(
        "Can't calculate model's distribution-specific variance. Results are not reliable.",
        paste(
          "A reason can be that the null model could not be computed manually.",
          "Try to fit the null model manually and pass it to `null_model`."
        )
      )
    }
    return(NA_real_)
  }
  p <- if (length(zi_intercept) > 0) stats::plogis(unname(zi_intercept[1])) else 0

  (v / m^2 + p) / (1 - p)
}


# Mean and variance of a zero-truncated distribution, given the mean "mu",
# the variance "v" and the probability of a zero "p0" of the untruncated
# distribution: E(y | y > 0) = mu / (1 - p0) and
# E(y^2 | y > 0) = (v + mu^2) / (1 - p0).
# -----------------------------------------------------------------------------
.moments_zero_truncated <- function(mu, v, p0) {
  m <- mu / (1 - p0)
  list(mean = m, variance = (v + mu^2) / (1 - p0) - m^2)
}


# Variance of the beta-distributed success probability of beta-binomial models
# on the link scale. The success probability has mean mu and variance
# mu * (1 - mu) / (1 + phi), i.e. it follows a Beta(mu * phi, (1 - mu) * phi)
# distribution. For the logit link, the variance of the log-odds is
# trigamma(mu * phi) + trigamma((1 - mu) * phi) (easystats/performance#291). We
# evaluate it at `pmean`, the mean of the null model marginalized over the
# random effects, which the binomial part uses as well. `.obs_level_variance()`
# approximates this mean for the logit link only, so for other links we use the
# delta method at the inverse link of the null model's intercept.
# -----------------------------------------------------------------------------
.variance_betabinomial_overdispersion <- function(
  model,
  model_null,
  faminfo,
  phi,
  pmean = NULL,
  verbose = TRUE
) {
  # without the precision parameter, or for the logit link without the mean of
  # the null model, the variance is not defined
  if (
    length(phi) != 1L ||
      !is.finite(phi) ||
      phi <= 0 ||
      (identical(faminfo$link_function, "logit") && (length(pmean) != 1L || !is.finite(pmean)))
  ) {
    if (verbose) {
      format_warning(
        "Can't calculate model's distribution-specific variance. Results are not reliable.",
        "The precision parameter of the beta-binomial model or the mean of the null model is missing."
      )
    }
    return(NA_real_)
  }
  b0 <- .safe(as.numeric(.collapse_cond(lme4::fixef(model_null))))
  if (is.null(b0) || length(b0) != 1 || is.na(b0)) {
    if (verbose) {
      format_warning(
        "Can't calculate model's distribution-specific variance. Results are not reliable.",
        paste(
          "A reason can be that the null model could not be computed manually.",
          "Try to fit the null model manually and pass it to `null_model`."
        )
      )
    }
    return(NA_real_)
  }
  # for models with offset, we average the expected means of all observations,
  # as in `.obs_level_variance()` (#1332)
  offset_null <- .null_model_offset(model_null, verbose = FALSE)
  mu <- mean(link_inverse(model)(b0 + if (is.null(offset_null)) 0 else offset_null))
  var_p <- mu * (1 - mu) / (1 + phi)
  switch(
    faminfo$link_function,
    logit = trigamma(pmean * phi) + trigamma((1 - pmean) * phi),
    probit = var_p / stats::dnorm(stats::qnorm(mu))^2,
    cloglog = ,
    clogloglink = var_p / ((1 - mu) * log(1 - mu))^2,
    NA_real_
  )
}


# Get distributional variance for poisson-family
# ----------------------------------------------
.variance_family_poisson <- function(model, mu, faminfo) {
  if (faminfo$is_zero_inflated) {
    .variance_zip(model, faminfo, family_var = mu)
  } else if (inherits(model, "MixMod")) {
    mu
  } else if (inherits(model, "cpglmm")) {
    .get_cplm_family(model)$variance(mu)
  } else {
    stats::family(model)$variance(mu)
  }
}


# Get distributional variance for Student's t models
# ----------------------------------------------
# The variance of Student's t distribution is `sigma^2 * df / (df - 2)`. It is not
# finite for two or fewer degrees of freedom.
.variance_family_student <- function(model, sig, verbose = TRUE) {
  dof <- .safe(
    if (inherits(model, "brmsfit")) {
      # `nu` is no parameter of the model if the formula has a fixed value
      nu <- stats::formula(model)$pfix$nu
      if (is.null(nu)) mean(as.matrix(model, variable = "nu")) else nu
    } else {
      unname(glmmTMB::family_params(model))
    }
  )
  if (length(dof) != 1L || !is.finite(dof) || dof <= 2) {
    if (verbose) {
      format_warning(
        "Can't calculate model's distribution-specific variance. Returning `NA`.",
        "The variance of Student's t distribution is only finite for more than two degrees of freedom."
      )
    }
    return(NA_real_)
  }
  sig^2 * dof / (dof - 2)
}


# Get distributional variance for beta-family
# ----------------------------------------------
.variance_family_beta <- function(model, mu, phi) {
  mu * (1 - mu) / (1 + phi)
  # was:
  # stats::family(model)$variance(mu)
  # But the conditional variance should definitely be divided by (1+phi)
  # see also https://github.com/easystats/performance/issues/742
}


# Distribution-specific variance of a beta model on the link scale, for the
# logit and cloglog link. Let Y ~ Beta(mu * phi, (1 - mu) * phi), so that
# Var(Y) = mu * (1 - mu) / (1 + phi), as in `.variance_family_beta()`, and
# let g be the link function. The approximations of Nakagawa et al. (2017),
# cv^2 = Var(Y) / mu^2 with log1p(), delta, or trigamma(), are derived for the
# log link. They do not hold for other links.
#
# - "delta" and "lognormal": first-order delta method,
#   Var(g(Y)) = g'(mu)^2 * Var(Y) (Casella & Berger, 2002, Statistical
#   Inference, Sec. 5.5.4). For the logit link, g'(mu) = 1 / (mu * (1 - mu)),
#   so Var(g(Y)) = 1 / (mu * (1 - mu) * (1 + phi)). For the cloglog link,
#   g(mu) = log(-log(1 - mu)) and g'(mu) = -1 / ((1 - mu) * log(1 - mu)).
# - "trigamma": exact variance of g(Y). For the logit link,
#   Var(logit(Y)) = trigamma(mu * phi) + trigamma((1 - mu) * phi), because
#   logit(Y) is the difference of two log-gamma variables. For the cloglog
#   link, the variance has no closed form, so we integrate over the beta
#   density with `stats::integrate()`, and use the delta method if the
#   integration fails.
.variance_family_beta_link <- function(mu, phi, link, approx_method = "lognormal") {
  is_logit <- identical(link, "logit")
  if (identical(approx_method, "trigamma")) {
    if (is_logit) {
      return(trigamma(mu * phi) + trigamma((1 - mu) * phi))
    }
    return(.variance_beta_cloglog_exact(mu, phi))
  }
  if (is_logit) {
    1 / (mu * (1 - mu) * (1 + phi))
  } else {
    (mu * (1 - mu) / (1 + phi)) / ((1 - mu) * log1p(-mu))^2
  }
}


# exact variance of cloglog(Y), Y ~ Beta(mu * phi, (1 - mu) * phi), by numerical
# integration. We integrate over t = cloglog(y), where y = 1 - exp(-exp(t)) and
# dy / dt = exp(t - exp(t)), because the beta density can be singular at 0 and 1
# but the density of t is smooth. The integration range is split around the
# delta-method mean and standard deviation, to not miss the peak.
.variance_beta_cloglog_exact <- function(mu, phi) {
  phi <- rep_len(phi, length(mu))
  vapply(
    seq_along(mu),
    function(i) {
      m <- mu[i]
      p <- phi[i]
      a <- m * p
      b <- (1 - m) * p
      if (!is.finite(m) || !is.finite(p)) {
        return(NA_real_)
      }
      delta_var <- .variance_family_beta_link(m, p, "cloglog", "delta")
      tryCatch(
        {
          t0 <- log(-log1p(-m))
          s <- sqrt(delta_var)
          lower <- t0 - 60 / min(a, 1)
          # integrate (t - t0) / sc, to avoid cancellation in the variance and keep the
          # integrand of order 1 if the left tail is wide
          sc <- 1 / min(a, 1)
          # The delta-method sd is far too large on the right side for small mu (the
          # right tail of t is bounded), so cap the upper limit. Beyond log(60 / b) the
          # density decays like exp(-b * exp(t)).
          upper <- min(t0 + 8 * s + 10, max(t0, log(60 / b)) + 15)
          # for small mu * phi, the left tail of t is wide, so add breaks that grow
          # geometrically with the distance from t0
          left <- t0 - 8 * s * 4^seq_len(max(0, ceiling(log(max(t0 - lower, 1) / (8 * s), 4))))
          breaks <- sort(unique(pmin(pmax(
            c(lower, left, t0 - 8 * s, t0 - 2 * s, t0, t0 + 2 * s, t0 + 8 * s, upper),
            lower
          ), upper)))
          moment <- function(k) {
            sum(vapply(
              seq_len(length(breaks) - 1),
              function(j) {
                stats::integrate(
                  function(t) {
                    # log(y) = log(-expm1(-exp(t))). For t < -30, y = exp(t) to double precision,
                    # and exp(t) underflows for t < -745. The log density of t is
                    # (a - 1) * log(y) + t - b * exp(t) - lbeta(a, b). Write it as
                    # a * log(y) + (t - log(y)) to avoid cancellation for large negative t.
                    log_y <- ifelse(t < -30, t, log(-expm1(-exp(t))))
                    log_dens <- a * log_y + ifelse(t < -30, 0, t - log_y) - b * exp(t) - lbeta(a, b)
                    ((t - t0) / sc)^k * exp(log_dens)
                  },
                  breaks[j],
                  breaks[j + 1],
                  rel.tol = 1e-10,
                  abs.tol = 1e-14,
                  subdivisions = 500L,
                  stop.on.error = FALSE
                )$value
              },
              numeric(1)
            ))
          }
          out <- sc^2 * (moment(2) - moment(1)^2)
          if (is.finite(out) && out > 0) out else delta_var
        },
        error = function(e) delta_var
      )
    },
    numeric(1)
  )
}


# Get distributional variance for ordered beta-family
# ----------------------------------------------
.variance_family_orderedbeta <- function(model, mu, phi) {
  if (inherits(model, "MixMod")) {
    stats::family(model)$variance(mu)
  } else {
    mu * (1 - mu) / (1 + phi)
  }
}


# Get distributional variance for beta-family
# ----------------------------------------------
.variance_family_betabinom <- function(model, mu, phi) {
  if (inherits(model, "MixMod")) {
    stats::family(model)$variance(mu)
  } else {
    mu * (1 - mu) / (1 + phi)
    # n <- .binomial_response_weight(x)
    # mu * (1 - mu) * (n * (phi + n) / (1 + phi))
  }
}


# Get distributional variance for the (mean-parameterized) Conway-Maxwell-Poisson
# family of glmmTMB, which has no closed form (Huang 2017). The probability mass
# function is P(Y = y) = lambda^y / (y!)^nu / Z(lambda, nu). We find lambda such
# that E(Y) = mu, and sum the moments over a range that covers the mass.
# glmmTMB's `sigma()` is 1 / nu (Var(Y) is approximately mu * sigma).
# ----------------------------------------------
.variance_family_compois <- function(mu, sig) {
  nu <- 1 / sig
  y <- seq.int(0, ceiling(mu + 40 * sqrt(mu * max(sig, 1)) + 40))
  lfact <- lgamma(y + 1)
  moments <- function(log_lambda) {
    lw <- y * log_lambda - nu * lfact
    w <- exp(lw - max(lw))
    p <- w / sum(w)
    m1 <- sum(y * p)
    c(mean = m1, var = sum((y - m1)^2 * p))
  }
  start <- nu * log(mu)
  root <- stats::uniroot(
    function(l) moments(l)[["mean"]] - mu,
    interval = c(start - 5, start + 5),
    extendInt = "upX",
    tol = 1e-10
  )
  moments(root$root)[["var"]]
}


# cpglmm() with a log link, written as "log", as 0, or left at the default
# ----------------------------------------------------------------------------
.is_cpglmm_log_link <- function(model) {
  inherits(model, "cpglmm") && isTRUE(.safe(model@link.power) == 0)
}


# Get distributional variance for tweedie-family
# ----------------------------------------------
.variance_family_tweedie <- function(model, mu, phi) {
  if (inherits(model, "cpglmm")) {
    phi <- model@phi
    p <- model@p - 2
  } else {
    check_if_installed("glmmTMB")
    p <- unname(unlist(glmmTMB::family_params(model)))
  }
  phi * mu^p
}


# Get distributional variance for nbinom-family
# ----------------------------------------------
.variance_family_nbinom <- function(model, mu, sig, faminfo) {
  if (faminfo$is_zero_inflated) {
    if (missing(sig)) {
      sig <- 0
    }
    .variance_zinb(model, sig, faminfo, family_var = mu * (1 + sig))
  } else if (inherits(model, "MixMod")) {
    if (missing(sig)) {
      return(rep(1e-16, length(mu)))
    }
    mu * (1 + sig)
  } else if (identical(faminfo$family, "nbinom12")) {
    # nbinom12-family from glmmTMB requires psi-parameter
    if ("psi" %in% names(model$fit$par)) {
      psi <- model$fit$par["psi"]
    } else {
      format_error(
        "Could not extract psi-parameter for the distributional variance for nbinom12-family."
      )
    }
    stats::family(model)$variance(mu, sig, psi)
  } else {
    stats::family(model)$variance(mu, sig)
  }
}


# For zero-inflated negative-binomial models,
# the distributional variance is based on Zuur et al. 2012
# ----------------------------------------------
.variance_zinb <- function(model, sig, faminfo, family_var) {
  if (inherits(model, "glmmTMB")) {
    if (identical(faminfo$family, "nbinom12")) {
      # nbinom12-family from glmmTMB requires psi-parameter
      if ("psi" %in% names(model$fit$par)) {
        psi <- model$fit$par["psi"]
      } else {
        format_error(
          "Could not extract psi-parameter for the distributional variance for nbinom12-family."
        )
      }
    }
    v <- stats::family(model)$variance
    # zi probability
    p <- stats::predict(model, type = "zprob")
    # mean of conditional distribution
    mu <- stats::predict(model, type = "conditional")
    # sigma
    betadisp <- model$fit$par["betadisp"]
    k <- switch(
      faminfo$family,
      gaussian = exp(0.5 * betadisp),
      Gamma = exp(-0.5 * betadisp),
      exp(betadisp)
    )
    if (identical(faminfo$family, "nbinom12")) {
      pvar <- (1 - p) * v(mu, k, psi) + mu^2 * (p^2 + p)
    } else {
      pvar <- (1 - p) * v(mu, k) + mu^2 * (p^2 + p)
    }
  } else if (inherits(model, "MixMod")) {
    v <- family_var
    p <- stats::plogis(stats::predict(model, type_pred = "link", type = "zero_part"))
    mu <- suppressWarnings(stats::predict(
      model,
      type_pred = "link",
      type = "mean_subject"
    ))
    k <- sig
    pvar <- (1 - p) * v(mu, k) + mu^2 * (p^2 + p)
  } else {
    pvar <- family_var
  }

  mean(pvar)

  # pearson residuals
  # pred <- predict(model, type = "response") ## (1 - p) * mu
  # pred <- stats::predict(model, type_pred = "response", type = "mean_subject")
  # (get_response(model) - pred) / sqrt(pvar)
}


# For zero-inflated poisson models, the
# distributional variance is based on Zuur et al. 2012
# ----------------------------------------------
.variance_zip <- function(model, faminfo, family_var) {
  if (inherits(model, "glmmTMB")) {
    p <- stats::predict(model, type = "zprob")
    mu <- stats::predict(model, type = "conditional")
    pvar <- (1 - p) * (mu + p * mu^2)
  } else if (inherits(model, "MixMod")) {
    p <- stats::plogis(stats::predict(model, type_pred = "link", type = "zero_part"))
    mu <- suppressWarnings(stats::predict(model, type = "mean_subject"))
    pvar <- (1 - p) * (mu + p * mu^2)
  } else {
    pvar <- family_var
  }

  mean(pvar)
}


# Get distribution-specific variance for general and
# undefined families / link-functions
# ----------------------------------------------
.variance_family_default <- function(model, mu, verbose) {
  check_if_installed("lme4")

  tryCatch(
    if (inherits(model, "merMod")) {
      mu * (1 + mu / lme4::getME(model, "glmer.nb.theta"))
    } else if (inherits(model, "MixMod")) {
      stats::family(model)$variance(mu)
    } else if (inherits(model, "glmmTMB")) {
      if (is.null(model$theta)) {
        theta <- lme4::getME(model, "theta")
      } else {
        theta <- model$theta
      }
      mu * (1 + mu / theta)
    } else {
      mu * (1 + mu / model$theta)
    },
    error = function(e) {
      if (verbose) {
        format_warning(
          "Can't calculate model's distribution-specific variance. Results are not reliable."
        )
      }
      0
    }
  )
}


# return existence of random slopes ----
# ----------------------------------------------
.random_slopes_in_fixed <- function(model) {
  rs <- find_random_slopes(model)
  fe <- find_predictors(model, effects = "fixed", component = "all")

  # if model has no random slopes, there are no random slopes that
  # are *not* present as fixed effects
  if (is.null(rs)) {
    return(TRUE)
  }

  # NULL models have no predictors, so no fixed effect as random slope
  if (is.null(fe)) {
    return(FALSE)
  }

  # make sure we have identical subcomponents between random and
  # fixed effects
  fe <- compact_list(fe[c("conditional", "zero_inflated")])
  if (length(rs) > length(fe)) {
    rs <- rs[seq_along(fe)]
  }
  if (length(fe) > length(rs)) {
    fe <- fe[seq_along(rs)]
  }

  all(mapply(function(r, f) all(r %in% f), rs, fe, SIMPLIFY = TRUE))
}


# random intercept-variances, i.e.
# between-subject-variance (tau 00) ----
# ----------------------------------------------
.between_subject_variance <- function(mixed_effects_info) {
  # the intercept need not be the first term of a block, for example in
  # nlme::pdBlocked(). Blocks without an intercept have no intercept variance.
  vars <- lapply(mixed_effects_info$vc, function(i) {
    pos <- which(startsWith(dimnames(i)[[1]], "(Intercept)"))
    if (length(pos)) {
      i[pos[1], pos[1]]
    } else {
      NULL
    }
  })
  vars <- compact_list(vars)

  sapply(vars, function(i) i)
}


# random slope-variances (tau 11) ----
# ----------------------------------------------
.random_slope_variance <- function(model, mixed_effects_info) {
  if (inherits(model, "lme")) {
    # every term but the intercept is a random slope, also in blocks
    # without an intercept
    unlist(lapply(mixed_effects_info$vc, function(i) {
      d <- diag(i)
      if (is.null(names(d))) {
        d[-1]
      } else {
        d[names(d) != "(Intercept)"]
      }
    }))
  } else {
    # random slopes for correlated slope-intercept
    out <- unlist(lapply(mixed_effects_info$vc, function(i) diag(i)[-1]))
    # check for uncorrelated random slopes-intercept
    non_intercepts <- which(sapply(mixed_effects_info$vc, function(i) {
      !startsWith(dimnames(i)[[1]][1], "(Intercept)")
    }))
    if (length(non_intercepts) == length(mixed_effects_info$vc)) {
      out <- unlist(lapply(mixed_effects_info$vc, diag))
    } else if (length(non_intercepts)) {
      dn <- unlist(lapply(mixed_effects_info$vc, function(i) dimnames(i)[1])[
        non_intercepts
      ])
      rndslopes <- unlist(lapply(mixed_effects_info$vc, function(i) {
        if (is.null(dim(i)) || identical(dim(i), c(1, 1))) {
          as.vector(i)
        } else {
          as.vector(diag(i))
        }
      })[non_intercepts])
      # random slopes for uncorrelated slope-intercept
      names(rndslopes) <- gsub("(.*)\\.\\d+$", "\\1", names(rndslopes))
      rndslopes <- stats::setNames(rndslopes, paste0(names(rndslopes), ".", dn))
      # anything missing? (i.e. correlated slope-intercept slopes)
      missig_rnd_slope <- setdiff(names(out), names(rndslopes))
      if (length(missig_rnd_slope)) {
        # validation check
        to_remove <- NULL
        for (j in seq_along(out)) {
          # identical random slopes might have different names, so
          # we here check if random slopes from correlated and uncorrelated
          # are duplicated (i.e. their difference is 0 - including a tolerance)
          # and then remove duplicated elements
          the_same <- which(abs(outer(out[j], rndslopes, `-`)) < 0.0001)
          if (length(the_same) && grepl(dn[the_same], names(out[j]), fixed = TRUE)) {
            to_remove <- c(to_remove, j)
          }
        }
        if (length(to_remove)) {
          out <- out[-to_remove]
        }
        out <- c(out, rndslopes)
      } else {
        out <- rndslopes
      }
    }
    out
  }
}


# slope-intercept-correlations (rho 01) ----
# ----------------------------------------------
.random_slope_intercept_corr <- function(model, mixed_effects_info) {
  if (inherits(model, "lme")) {
    rho01 <- unlist(lapply(mixed_effects_info$vc, attr, which = "cor_slope_intercept"))
    # nested models have the attribute only for blocks with an intercept, so
    # the fallback is for models that are not nested. Without an intercept,
    # the "Corr" column holds correlations of slopes.
    if (!length(rho01) && !.is_nested_lme(model)) {
      rho01 <- NULL
      vc <- lme4::VarCorr(model)
      if ("Corr" %in% colnames(vc) && "(Intercept)" %in% rownames(vc)) {
        re_name <- find_random(model, split_nested = FALSE, flatten = TRUE)
        rho01 <- as.vector(suppressWarnings(stats::na.omit(as.numeric(vc[, "Corr"]))))
        if (length(re_name) == length(rho01)) {
          names(rho01) <- re_name
        }
      }
    }
    rho01
  } else {
    corrs <- lapply(mixed_effects_info$vc, attr, "correlation")
    rho01 <- sapply(corrs, function(i) {
      if (!is.null(i) && colnames(i)[1] == "(Intercept)") {
        i[-1, 1]
      } else {
        NULL
      }
    })
    unlist(rho01)
  }
}


# slope-slope-correlations (rho 01) ----
# ----------------------------------------------
.random_slopes_corr <- function(model, mixed_effects_info) {
  corrs <- lapply(mixed_effects_info$vc, attr, "correlation")
  rnd_slopes <- unlist(find_random_slopes(model))

  # check if any categorical random slopes. we then have
  # correlation among factor levels
  cat_random_slopes <- tryCatch(
    {
      d <- get_data(model, verbose = FALSE)[rnd_slopes]
      any(vapply(d, is.factor, logical(1)))
    },
    error = function(e) {
      NULL
    }
  )

  # check if any polynomial / I term in random slopes.
  # we then have correlation among levels
  rs_names <- unique(unlist(lapply(corrs, colnames)))
  pattern <- paste0("(I|poly)(.*)(", paste(rnd_slopes, collapse = "|"), ")")
  poly_random_slopes <- any(grepl(pattern, rs_names))

  if (
    length(rnd_slopes) < 2 && !isTRUE(cat_random_slopes) && !isTRUE(poly_random_slopes)
  ) {
    return(NULL)
  }

  rho00 <- tryCatch(
    compact_list(lapply(corrs, function(d) {
      d[upper.tri(d, diag = TRUE)] <- NA
      d <- as.data.frame(d)

      d <- .reshape_longer(d, colnames_to = "Parameter1", rows_to = "Parameter2")
      d <- d[stats::complete.cases(d), ]
      d <- d[!d$Parameter1 %in% c("Intercept", "(Intercept)"), ]

      if (nrow(d) == 0) {
        return(NULL)
      }

      d$Parameter <- paste0(d$Parameter1, "-", d$Parameter2)
      d$Parameter1 <- d$Parameter2 <- NULL
      stats::setNames(d$Value, d$Parameter)
    })),
    error = function(e) {
      NULL
    }
  )

  # rho01 <- tryCatch(
  #   {
  #     sapply(corrs, function(i) {
  #       if (!is.null(i)) {
  #         slope_pairs <- utils::combn(model = rnd_slopes, m = 2, simplify = FALSE)
  #         lapply(slope_pairs, function(j) {
  #           stats::setNames(i[j[1], j[2]], paste0("..", paste0(j, collapse = "-")))
  #         })
  #       } else {
  #         NULL
  #       }
  #     })
  #   },
  #   error = function(e) {
  #     NULL
  #   }
  # )

  unlist(rho00)
}


# helper --------------------------

.reshape_longer <- function(data, colnames_to = "Name", rows_to = NULL) {
  cols <- names(data)
  values_to <- "Value"

  # save attribute of each variable
  variable_attr <- lapply(data, attributes)

  # Create Index column as needed by reshape
  data[["_Row"]] <- .to_numeric(row.names(data))

  # Reshape
  long <- stats::reshape(
    data,
    varying = cols,
    idvar = "_Row",
    v.names = values_to,
    timevar = colnames_to,
    direction = "long"
  )

  # Sort the dataframe (to match pivot_longer's output)
  long <- long[order(long[["_Row"]], long[[colnames_to]]), ]

  # Remove or rename the row index
  if (is.null(rows_to)) {
    long[["_Row"]] <- NULL
  } else {
    names(long)[names(long) == "_Row"] <- rows_to
  }

  # Re-insert col names as levels
  long[[colnames_to]] <- cols[long[[colnames_to]]]

  # Reset row names
  row.names(long) <- NULL

  # Remove reshape attributes
  attributes(long)$reshapeLong <- NULL

  # add back attributes where possible
  for (i in colnames(long)) {
    attributes(long[[i]]) <- variable_attr[[i]]
  }

  long
}


.to_numeric <- function(x) {
  tryCatch(as.numeric(as.character(x)), error = function(e) x, warning = function(w) x)
}


.fixef_cond <- function(model) {
  if (inherits(model, "HLfit")) {
    spaMM::fixef(model)
  } else {
    lme4::fixef(model)
  }
}


# spaMM models -------------------------------------------------------

# variance of random effects (Johnson 2014), based on the variance-covariance
# matrix of each random-effects group
.hlfit_random_variance <- function(model) {
  vc <- spaMM::VarCorr(model)
  vc <- vc[vc$Group != "Residual", , drop = FALSE]
  X <- get_modelmatrix(model)
  if (!"(Intercept)" %in% colnames(X)) {
    X <- cbind("(Intercept)" = 1, X)
  }
  groups <- unique(vc$Group)
  # `rand.family` gives the distribution of each random effect `u`, and its
  # link gives `v`, the random effect on the scale of the linear predictor.
  # `lambda` (the variance in `VarCorr()`) is the variance of `u`.
  rand_families <- vapply(
    model$rand.families,
    function(f) paste0(f$family, "(", f$link, ")"),
    character(1)
  )
  unsupported <- .hlfit_unsupported_families(rand_families, vc, groups)
  if (!is.null(unsupported)) {
    return(list(total = NA_real_, intercept = NA_real_, unsupported = unsupported))
  }
  total <- 0
  intercept <- numeric(0)
  for (i_group in seq_along(groups)) {
    group <- groups[i_group]
    g <- vc[vc$Group == group, , drop = FALSE]
    # With `Gamma(log)`, `u` has a gamma distribution with mean 1 and variance
    # `lambda`, i.e. shape `1 / lambda`, so that `Var(log(u)) = trigamma(1 / lambda)`
    if (isTRUE(rand_families[i_group] == "Gamma(log)")) {
      g$Variance <- trigamma(1 / g$Variance)
      g$Std.Dev. <- sqrt(g$Variance)
    }
    k <- nrow(g)
    sigma_g <- diag(g$Variance, k)
    for (i in seq_len(k)) {
      for (j in seq_len(i - 1)) {
        cor_col <- paste0("Cor.", j)
        if (cor_col %in% names(g) && !is.na(g[i, cor_col])) {
          sigma_g[i, j] <- sigma_g[j, i] <- g[i, cor_col] * g$Std.Dev.[i] * g$Std.Dev.[j]
        }
      }
    }
    dimnames(sigma_g) <- list(g$Term, g$Term)
    Z <- X[, g$Term, drop = FALSE]
    total <- total + sum(diag(crossprod(Z %*% sigma_g, Z))) / nrow(X)
    intercept[group] <- if ("(Intercept)" %in% g$Term) {
      g$Variance[g$Term == "(Intercept)"]
    } else {
      0
    }
  }
  list(total = total, intercept = intercept)
}


# random-effect families that `.hlfit_random_variance()` cannot handle. Supported
# are `gaussian(identity)`, and `Gamma(log)` for random intercepts.
.hlfit_unsupported_families <- function(rand_families, vc, groups) {
  non_gaussian <- rand_families[rand_families != "gaussian(identity)"]
  if (!length(non_gaussian)) {
    return(NULL)
  }
  n_terms <- vapply(groups, function(group) sum(vc$Group == group), integer(1))
  supported <- length(rand_families) == length(groups) &&
    all(
      rand_families == "gaussian(identity)" |
        (rand_families == "Gamma(log)" & n_terms == 1L)
    )
  if (supported) {
    return(NULL)
  }
  toString(unique(non_gaussian))
}


# null model with the random effects (and offset) of the model
.hlfit_null_model <- function(model) {
  f <- stats::formula(model)
  fixed <- attr(
    stats::terms(find_formula(model, verbose = FALSE)$conditional),
    "term.labels"
  )
  fixed <- fixed[!startsWith(fixed, "offset(")]
  null_formula <- f
  if (length(fixed)) {
    null_formula <- stats::update(
      f,
      stats::as.formula(paste(". ~ . -", paste(fixed, collapse = " - ")))
    )
  }
  suppressWarnings(stats::update(
    model,
    formula. = null_formula
  ))
}
