# Get Variance-covariance Matrix ---------------------------------------------------

.get_varcov_sandwich <- function(
  x,
  vcov_fun = NULL,
  vcov_args = NULL,
  verbose = TRUE,
  ...
) {
  dots <- list(...)

  # make sure we have a "matrix" class
  if (inherits(vcov_fun, "Matrix") || inherits(vcov_fun, "dpoMatrix")) {
    check_if_installed("Matrix")
    vcov_fun <- as.matrix(vcov_fun)
  }

  if (is.null(vcov_args)) {
    vcov_args <- list()
  }

  # vcov_fun is a matrix
  if (is.matrix(vcov_fun)) {
    return(vcov_fun)
  }

  # vcov_fun is a function
  if (is.function(vcov_fun)) {
    if (is.null(vcov_args) || !is.list(vcov_args)) {
      my_args <- list(x)
    } else {
      my_args <- c(list(x), vcov_args)
    }
    .vcov <- do.call("vcov_fun", my_args)
    return(.vcov)
  }

  # fmt: skip
  vcov_type_shortcuts <- c(
    "HC0", "HC1", "HC2", "HC3", "HC4", "HC4m", "HC5", "CR0", "CR1",
    "CR1p", "CR1S", "CR2", "CR3", "xy", "residual", "wild", "mammen",
    "webb", "fractional", "jackknife", "norm"
  )

  # type shortcuts: overwrite only if not supplied explicitly by the user
  if (!"type" %in% names(vcov_args)) {
    if (isTRUE(vcov_fun %in% vcov_type_shortcuts)) {
      vcov_args[["type"]] <- vcov_fun
    } else if (is.null(vcov_fun)) {
      # set defaults
      vcov_args[["type"]] <- switch(vcov_fun, CR = "CR3", NULL)
    }
  }

  # default vcov matrix
  if (is.null(vcov_fun)) {
    .vcov <- get_varcov(x, ...)
    return(.vcov)
  }

  ## TODO: what about Sattherthwaite? @vincentarelbundock

  if (grepl("^(vcov|kernHAC|NeweyWest)", vcov_fun)) {
    vcov_fun_clean <- vcov_fun
  } else {
    vcov_fun_clean <- switch(
      vcov_fun,
      HC0 = ,
      HC1 = ,
      HC2 = ,
      HC3 = ,
      HC4 = ,
      HC4m = ,
      HC5 = ,
      HC = "vcovHC",
      CR0 = ,
      CR1 = ,
      CR1p = ,
      CR1S = ,
      CR2 = ,
      CR3 = ,
      CR = "vcovCR",
      xy = ,
      residual = ,
      norm = ,
      jackknife = ,
      fractional = ,
      wild = ,
      mammen = ,
      webb = ,
      BS = "vcovBS",
      OPG = "vcovOPG",
      HAC = "vcovHAC",
      PC = "vcovPC",
      CL = "vcovCL",
      PL = "vcovPL",
      `kenward-roger` = "vcovAdj",
      FPC = ,
      fpc = "vcovFPC"
    )
  }

  # check if required package is available
  if (is.character(vcov_fun) && is.null(vcov_fun_clean)) {
    format_error(sprintf(
      "`%s` is not a recognized value for the `vcov` argument.",
      vcov_fun[1]
    ))
  } else if (isTRUE(vcov_fun_clean == "vcovAdj")) {
    if (inherits(x, "glmmTMB")) {
      # for glmmTMB, we have the KR-adjusted vcov as attributed saved
      # in the degrees of freedom
      dof <- .degrees_of_freedom_kr(x, verbose = verbose)
      return(attributes(dof)$vcov)
    } else {
      # for other packages, we need pbkrtest
      check_if_installed("pbkrtest")
      fun <- try(get(vcov_fun_clean, asNamespace("pbkrtest")), silent = TRUE)
    }
  } else if (isTRUE(vcov_fun_clean == "vcovCR")) {
    check_if_installed("clubSandwich", reason = "to get cluster-robust standard errors")
    fun <- try(get(vcov_fun_clean, asNamespace("clubSandwich")), silent = TRUE)
  } else if (isTRUE(vcov_fun_clean == "vcovFPC")) {
    fun <- try(get(vcov_fun_clean, asNamespace("insight")), silent = TRUE)
  } else {
    check_if_installed("sandwich", reason = "to get robust standard errors")
    fun <- try(get(vcov_fun_clean, asNamespace("sandwich")), silent = TRUE)
    if (!is.function(fun) && is.character(vcov_fun)) {
      format_error(sprintf(
        "`%s` is not a function exported by the `sandwich` package.",
        vcov_fun[1]
      ))
    }
  }

  vcov_fun <- vcov_fun_clean

  # for glmmTMB models, we allow "full = TRUE" to get the full vcov matrix
  if (isTRUE(dots$full) && inherits(x, "glmmTMB")) {
    vcov_args[["full"]] <- TRUE
  }

  ## TODO: remove once "pscl" is fixed
  # pscl:::coef.zeroinfl(x) throws warning:
  # Replacing special names '.Names' is deprecated; use 'names' instead.

  # try with arguments
  .vcov <- suppressWarnings(try(do.call(fun, c(list(x), vcov_args)), silent = TRUE))
  if (!inherits(.vcov, "try-error")) {
    .vcov <- as.matrix(.vcov) # weird matrix classes in clubSandwich and vcovAdj
    error_msg <- NULL
  } else {
    error_msg <- gsub("  ", " ", gsub("\n", "", attr(.vcov, "condition")$message))
  }

  # extract variance-covariance matrix
  if (!inherits(.vcov, "matrix")) {
    msg <- sprintf(
      "Unable to extract a variance-covariance matrix for model object of class `%s`. Different values of the `vcov` argument trigger calls to the `sandwich` or `clubSandwich` packages in order to extract the matrix (see `?insight::get_varcov`). Your model or the requested estimation type may not be supported by one or both of those packages, or you were missing one or more required arguments in `vcov_args` (like `cluster`).",
      class(x)[1]
    )
    if (inherits(.vcov, "try-error")) {
      msg <- c(msg, "", "This error was raised:", error_msg)
    }
    format_error(msg)
  }

  .vcov
}
