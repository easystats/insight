# fmt: skip file

#' @title Checks if a regression model object is supported by the insight package
#' @name is_model_supported
#'
#' @description Small helper that checks if a model is a *supported*
#'  (regression) model object. `supported_models()` prints a list
#'  of currently supported model classes.
#'
#' @inheritParams is_model
#'
#' @return A logical, `TRUE` if `x` is a (supported) model object.
#'
#' @details
#'
#' This function returns `TRUE` if `x` is a model object that works with the
#' package's functions. A list of supported models can also be found here:
#' <https://github.com/easystats/insight>.
#'
#' @examples
#'
#' data(mtcars)
#' m <- lm(mpg ~ wt + cyl + vs, data = mtcars)
#'
#' is_model_supported(m)
#' is_model_supported(mtcars)
#'
#' # to see all supported models
#' supported_models()
#'
#' @export
is_model_supported <- function(x) {
  inherits(x, .supported_models_list())
}


#' @rdname is_model_supported
#' @export
supported_models <- function() {
  sort(unique(.supported_models_list()))
}


.supported_models_list <- function() {
  c(
    # a ----------------------------
    "asym", "aareg", "afex_aov", "aov", "aovlist", "AKP", "Anova.mlm",
    "anova.rms", "Arima", "averaging",

    # b ----------------------------
    "bamlss", "bamlss.frame", "bayesx", "bayesQR", "BBmm", "BBreg", "bcplm",
    "betamfx", "betaor", "betareg", "bfsl", "BFBayesFactor", "BGGM", "bife",
    "bifeAPEs", "biglm", "bigglm", "blavaan", "blrm", "bracl", "brglm", "brmsfit",
    "brmultinom", "btergm", "bartisan_fit",

    # c ----------------------------
    "censReg", "cgam", "cgamm", "cglm", "clm", "clm2", "clmm", "clmm2",
    "clogit", "coeftest", "complmrob", "confusionMatrix", "coxme", "coxph",
    "coxph.penal", "coxr", "cpglm", "cpglmm", "crch", "crq", "crqs", "crr",
    "coxph_weightit",

    # d ----------------------------
    "dep.effect", "DirichletRegModel", "draws", "drc",

    # e ----------------------------
    "earth", "eglm", "elm", "epi.2by2", "ergm", "emmGrid", "externX", "externVar",
    "estimate_means", "estimate_slopes", "estimate_contrasts",

    # f ----------------------------
    "fdm", "feis", "felm", "feglm", "fitdistr", "fixest", "flexsurvreg",
    "flac", "flic",
    "fastglm", "fastglmFit", "fastglm_hurdle", "fastglm_multinom", "fastglm_nb",
    "fastglm_ordinal", "fastglm_ordinal_partial", "fastglm_ordinal_stream",
    "fastglm_stream", "fastglm_truncated", "fastglm_twopart", "fastglm_zi",

    # g ----------------------------
    "gam", "Gam", "gamlss", "gamm", "gamm4", "garch", "gbm", "gee", "geeglm",
    "glht", "glimML", "glmm", "glm", "Glm", "glmmadmb", "glmmPQL", "glmmTMB",
    "glmrob", "glmRob", "glmx", "gls", "gmnl", "glmgee", "ggcomparisons",
    "glmerMod", "glm_weightit",

    # h ----------------------------
    "H2OModel", "HLfit", "htest", "hurdle", "hglm",

    # i ----------------------------
    "inla", "ivFixed", "iv_robust", "ivreg", "ivprobit",

    # j ----------------------------
    "joint",

    # l ----------------------------
    "lavaan", "lm", "lm_robust", "lme", "lmrob", "lmRob", "lmerMod", "mdl_ts",
    "lmerModLmerTest", "lmodel2", "logitmfx", "logitor", "logistf", "logitr",
    "LORgee", "lqm", "lqmm", "lrm", "lcmm",

    # m ----------------------------
    "manova", "MANOVA", "margins", "marginaleffects", "marginaleffects.summary",
    "maxLik", "mcmc", "MCMCglmm", "mcp12", "mcp1", "mcp2", "med1way", "mediate",
    "metaplus", "MP", "AGGTEobj", "merMod", "merModList", "mipo", "mira", "mixed", "mixor", "MixMod",
    "mhurdle", "mjoint", "mle", "mle2", "mlm", "mblogit", "mclogit", "mcmc.list",
    "meta_bma", "meta_fixed", "meta_random", "mlogit", "mmlogit", "model_fit",
    "multinom", "mvord", "mmclogit", "mmrm", "mmrm_fit", "mmrm_tmb", "multinom_weightit",

    # n ----------------------------
    "negbinmfx", "negbinirr", "nestedLogit", "nlme", "nlrob", "nls",

    # o ----------------------------
    "ols", "onesampb", "orm", "ordinal_weightit", "oohbchoice",

    # p ----------------------------
    "PMCMR", "poissonmfx", "poissonirr", "pgmm", "plm", "polr", "psm",
    "probitmfx", "phyloglm", "phylolm",

    # r ----------------------------
    "Rchoice", "ridgelm", "riskRegression", "rjags", "rlm", "rlmerMod", "rms",
    "robtab", "RM", "rma", "rma.uni", "robmixglm", "rq", "rqs", "rqss", "rvar",

    # s ----------------------------
    "SaemixObject",
    "Sarlm", "scam", "selection", "sem", "semLm", "semLme", "SemiParBIV", "serp",
    "slm", "speedlm", "speedglm", "stanfit", "stanmvreg", "stanreg", "summary.bifeAPEs", "summary.lm",
    "survfit", "survreg", "svy_vglm", "svychisq", "svyglm", "svyolr", "svy2lme",
    "svycoxph", "seqanova.svyglm", "sdmTMB", "systemfit", "svysurvreg",

    # t ----------------------------
    "t1way", "tobit", "trimcibt", "truncreg",

    # u ----------------------------
    "ulam", "unmarkedFit",

    # v ----------------------------
    "vgam", "vglm",

    # w ----------------------------
    "wbm", "wblm", "wbgee", "wmcpAKP",

    # y ----------------------------
    "yuen", "yuend",

    # z ----------------------------
    "zcpglm", "zeroinfl", "zerotrunc"
  )
}
