# insight

[![DOI](https://joss.theoj.org/papers/10.21105/joss.01412/status.svg)](https://doi.org/10.21105/joss.01412)
[![downloads](https://cranlogs.r-pkg.org/badges/insight)](https://cranlogs.r-pkg.org/)
[![total](https://cranlogs.r-pkg.org/badges/grand-total/insight)](https://cranlogs.r-pkg.org/)

**Gain insight into your models!**

When fitting any statistical model, there are many useful pieces of
information that are simultaneously calculated and stored beyond
coefficient estimates and general model fit statistics. Although there
exist some generic functions to obtain model information and data, many
package-specific modelling functions do not provide such methods to
allow users to access such valuable information.

**insight** is an R-package that fills this important gap by providing a
suite of functions to support almost any model (see a list of the many
models supported below in the **List of Supported Packages and Models**
section). The goal of **insight**, then, is to provide tools to provide
*easy*, *intuitive*, and *consistent* access to information contained in
model objects. These tools aid applied research in virtually any field
who fit, diagnose, and present statistical models by streamlining access
to every aspect of many model objects via consistent syntax and output.

## Installation

[![CRAN_Status_Badge](https://www.r-pkg.org/badges/version/insight)](https://cran.r-project.org/package=insight)
[![insight status
badge](https://easystats.r-universe.dev/badges/insight)](https://easystats.r-universe.dev)
[![codecov](https://codecov.io/gh/easystats/insight/branch/main/graph/badge.svg)](https://app.codecov.io/gh/easystats/insight)

The *insight* package is available on CRAN, while its latest development
version is available on R-universe (from *rOpenSci*).

| Type | Source | Command |
|----|----|----|
| Release | CRAN | `install.packages("insight")` |
| Development | r-universe | `install.packages("insight", repos = "https://easystats.r-universe.dev")` |

Once you have downloaded the package, you can then load it using:

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`"insight"`](https://easystats.github.io/insight/)`)`

> **Tip**
>
> Instead of [`library(insight)`](https://easystats.github.io/insight/),
> use [`library(easystats)`](https://easystats.github.io/easystats/).
> This will make all features of the easystats-ecosystem available.
>
> To stay updated, use `easystats::install_latest()`.

## Documentation

[![Documentation](https://img.shields.io/badge/documentation-insight-orange.svg?colorB=E91E63)](https://easystats.github.io/insight/)
[![Blog](https://img.shields.io/badge/blog-easystats-orange.svg?colorB=FF9800)](https://easystats.github.io/blog/posts/)
[![Features](https://img.shields.io/badge/features-insight-orange.svg?colorB=2196F3)](https://easystats.github.io/insight/reference/index.html)

Built with non-programmers in mind, **insight** offers a broad toolbox
for making model and data information easily accessible. While
**insight** offers many useful functions for working with and
understanding model objects (discussed below), we suggest users start
with
[`model_info()`](https://easystats.github.io/insight/reference/model_info.md),
as this function provides a clean and consistent overview of model
objects (e.g., functional form of the model, the model family, link
function, number of observations, variables included in the
specification, etc.). With a clear understanding of the model
introduced, users are able to adapt other functions for more nuanced
exploration of and interaction with virtually any model object.Please
visit <https://easystats.github.io/insight/> for documentation.

### Definition of Model Components

The functions from **insight** address different components of a model.
In an effort to avoid confusion about specific “targets” of each
function, in this section we provide a short explanation of
**insight**’s definitions of regression model components.

#### Data

The dataset used to fit the model.

#### Parameters

Values estimated or learned from data that capture the relationship
between variables. In regression models, these are usually referred to
as *coefficients*.

#### Response and Predictors

- **response**: the outcome or response variable (dependent variable) of
  a regression model.
- **predictor**: independent variables of (the *fixed* part of) a
  regression model. For mixed models, variables that are only in the
  *random effects* part (i.e. grouping factors) of the model are not
  returned as predictors by default. However, these can be included
  using additional arguments in the function call, treating predictors
  are “unique”. As such, if a variable appears as a fixed effect and a
  random slope, it is treated as one (the same) predictor.

#### Variables

Any unique variable names that appear in a regression model, e.g.,
response variable, predictors or random effects. A “variable” only
relates to the unique occurrence of a term, or the term name. For
instance, the expression `x + poly(x, 2)` has only the variable `x`.

#### Terms

Terms themselves consist of variable and factor names separated by
operators, or involve arithmetic expressions. For instance, the
expression `x + poly(x, 2)` has *one* variable `x`, but *two* terms `x`
and `poly(x, 2)`.

#### Random Effects

- **random slopes**: variables that are specified as random slopes in a
  mixed effects model.
- **random or grouping factors**: variables that are specified as
  grouping variables in a mixed effects model.

*Aren’t the predictors, terms and parameters the same thing?*

In some cases, yes. But not in all cases. Find out more by [**clicking
here to access the
documentation**](https://easystats.github.io/insight/articles/insight.html).

### Functions

The package revolves around two key prefixes: `get_*` and `find_*`. The
`get_*` prefix extracts *values* (or *data*) associated with
model-specific objects (e.g., parameters or variables), while the
`find_*` prefix *lists* model-specific objects (e.g., priors or
predictors). These are powerful families of functions allowing for great
flexibility in use, whether at a high, descriptive level (`find_*`) or
narrower level of statistical inspection and reporting (`get_*`).

![](https://raw.githubusercontent.com/easystats/insight/master/paper/figure1_small.png)

In total, the **insight** package includes 16 core functions:
[get_data()](https://easystats.github.io/insight/reference/get_data.html),
[get_priors()](https://easystats.github.io/insight/reference/get_priors.html),
[get_variance()](https://easystats.github.io/insight/reference/get_variance.html),
[get_parameters()](https://easystats.github.io/insight/reference/get_parameters.html),
[get_predictors()](https://easystats.github.io/insight/reference/get_predictors.html),
[get_random()](https://easystats.github.io/insight/reference/get_random.html),
[get_response()](https://easystats.github.io/insight/reference/get_response.html),
[find_algorithm()](https://easystats.github.io/insight/reference/find_algorithm.html),
[find_formula()](https://easystats.github.io/insight/reference/find_formula.html),
[find_variables()](https://easystats.github.io/insight/reference/find_variables.html),
[find_terms()](https://easystats.github.io/insight/reference/find_terms.html),
[find_parameters()](https://easystats.github.io/insight/reference/find_parameters.html),
[find_predictors()](https://easystats.github.io/insight/reference/find_predictors.html),
[find_random()](https://easystats.github.io/insight/reference/find_random.html),
[find_response()](https://easystats.github.io/insight/reference/find_response.html),
and
[model_info()](https://easystats.github.io/insight/reference/model_info.html).
In all cases, users must supply at a minimum, the name of the model fit
object. In several functions, there are additional arguments that allow
for more targeted returns of model information. For example, the
[`find_terms()`](https://easystats.github.io/insight/reference/find_terms.md)
function’s `effects` argument allows for the extraction of “fixed
effects” terms, “random effects” terms, or by default, “all” terms in
the model object. We point users to the package documentation or the
complementary package website, <https://easystats.github.io/insight/>,
for a detailed list of the arguments associated with each function as
well as the returned values from each function.

### Examples of Use Cases in R

We now would like to provide examples of use cases of the **insight**
package. These examples probably do not cover typical real-world
problems, but serve as illustration of the core idea of this package:
The unified interface to access model information. **insight** should
help both users and package developers in order to reduce the hassle
with the many exceptions from various modelling packages when accessing
model information.

#### Making Predictions at Specific Values of a Term of Interest

Say, the goal is to make predictions for a certain term, holding
remaining co-variates constant. This is achieved by calling
[`predict()`](https://rdrr.io/r/stats/predict.html) and feeding the
`newdata`-argument with the values of the term of interest as well as
the “constant” values for remaining co-variates. The functions
[`get_data()`](https://easystats.github.io/insight/reference/get_data.md)
and
[`find_predictors()`](https://easystats.github.io/insight/reference/find_predictors.md)
are used to get this information, which then can be used in the call to
[`predict()`](https://rdrr.io/r/stats/predict.html).

In this example, we fit a simple linear model, but it could be replaced
by (m)any other models, so this approach is “universal” and applies to
many different model objects.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`insight`](https://easystats.github.io/insight/)`)`\
`m`` ``<-`` `[`lm`](https://rdrr.io/r/stats/lm.html)`(`\
`  ``Sepal.Length`` ``~`` ``Species`` ``+`` ``Petal.Width`` ``+`` ``Sepal.Width``,`\
`  data ``=`` ``iris`\
`)`\
\
`dat`` ``<-`` `[`get_data`](https://easystats.github.io/insight/reference/get_data.md)`(``m``)`\
`pred`` ``<-`` `[`find_predictors`](https://easystats.github.io/insight/reference/find_predictors.md)`(``m``, flatten ``=`` ``TRUE``)`\
\
`l`` ``<-`` `[`lapply`](https://rdrr.io/r/base/lapply.html)`(``pred``, ``function``(``x``)`` ``{`\
`  ``if`` ``(`[`is.numeric`](https://rdrr.io/r/base/numeric.html)`(``dat``[[``x``]``]``)``)`` ``{`\
`    `[`mean`](https://rdrr.io/r/base/mean.html)`(``dat``[[``x``]``]``)`\
`  ``}`` ``else`` ``{`\
`    `[`unique`](https://rdrr.io/r/base/unique.html)`(``dat``[[``x``]``]``)`\
`  ``}`\
`}``)`\
\
[`names`](https://rdrr.io/r/base/names.html)`(``l``)`` ``<-`` ``pred`\
`l`` ``<-`` `[`as.data.frame`](https://rdrr.io/r/base/as.data.frame.html)`(``l``)`\
\
[`cbind`](https://rdrr.io/r/base/cbind.html)`(``l``, predictions ``=`` `[`predict`](https://rdrr.io/r/stats/predict.html)`(``m``, newdata ``=`` ``l``)``)`\
`#>      Species Petal.Width Sepal.Width predictions`\
`#> 1     setosa         1.2         3.1         5.1`\
`#> 2 versicolor         1.2         3.1         6.1`\
`#> 3  virginica         1.2         3.1         6.3`

#### Printing Model Coefficients

The next example should emphasize the possibilities to generalize
functions to many different model objects using **insight**. The aim is
simply to print coefficients in a complete, human readable sentence.

The first approach uses the functions that are available for some, but
obviously not for all models, to access the information about model
coefficients.

\
`print_params`` ``<-`` ``function``(``model``)`` ``{`\
`  `[`paste0`](https://rdrr.io/r/base/paste.html)`(`\
`    ``"My parameters are "``,`\
`    `[`toString`](https://rdrr.io/r/base/toString.html)`(`[`row.names`](https://rdrr.io/r/base/row.names.html)`(`[`summary`](https://rdrr.io/r/base/summary.html)`(``model``)``$``coefficients``)``)``,`\
`    ``", thank you for your attention!"`\
`  ``)`\
`}`\
\
`m1`` ``<-`` `[`lm`](https://rdrr.io/r/stats/lm.html)`(``Sepal.Length`` ``~`` ``Petal.Width``, data ``=`` ``iris``)`\
`print_params``(``m1``)`\
`#> [1] "My parameters are (Intercept), Petal.Width, thank you for your attention!"`\
\
`# obviously, something is missing in the output`\
`m2`` ``<-`` ``mgcv``::`[`gam`](https://rdrr.io/pkg/mgcv/man/gam.html)`(``Sepal.Length`` ``~`` ``Petal.Width`` ``+`` ``s``(``Petal.Length``)``, data ``=`` ``iris``)`\
`print_params``(``m2``)`\
`#> [1] "My parameters are , thank you for your attention!"`

As we can see, the function fails for *gam*-models. As the access to
models depends on the type of the model in the R ecosystem, we would
need to create specific functions for all models types. With
**insight**, users can write a function without having to worry about
the model type.

\
`print_params`` ``<-`` ``function``(``model``)`` ``{`\
`  `[`paste0`](https://rdrr.io/r/base/paste.html)`(`\
`    ``"My parameters are "``,`\
`    `[`toString`](https://rdrr.io/r/base/toString.html)`(``insight``::`[`find_parameters`](https://easystats.github.io/insight/reference/find_parameters.md)`(``model``, flatten ``=`` ``TRUE``)``)``,`\
`    ``", thank you for your attention!"`\
`  ``)`\
`}`\
\
`m1`` ``<-`` `[`lm`](https://rdrr.io/r/stats/lm.html)`(``Sepal.Length`` ``~`` ``Petal.Width``, data ``=`` ``iris``)`\
`print_params``(``m1``)`\
`#> [1] "My parameters are (Intercept), Petal.Width, thank you for your attention!"`\
\
`m2`` ``<-`` ``mgcv``::`[`gam`](https://rdrr.io/pkg/mgcv/man/gam.html)`(``Sepal.Length`` ``~`` ``Petal.Width`` ``+`` ``s``(``Petal.Length``)``, data ``=`` ``iris``)`\
`print_params``(``m2``)`\
`#> [1] "My parameters are (Intercept), Petal.Width, s(Petal.Length), thank you for your attention!"`

## Contributing and Support

In case you want to file an issue or contribute in another way to the
package, please follow [this
guide](https://github.com/easystats/insight/blob/master/.github/CONTRIBUTING.md).
For questions about the functionality, you may either contact us via
email or also file an issue.

## List of Supported Models by Class

Currently, about 276 model classes are supported.

\
[`supported_models`](https://easystats.github.io/insight/reference/is_model_supported.md)`(``)`\
`#>   [1] "aareg"                   "afex_aov"               `\
`#>   [3] "AGGTEobj"                "AKP"                    `\
`#>   [5] "Anova.mlm"               "anova.rms"              `\
`#>   [7] "aov"                     "aovlist"                `\
`#>   [9] "Arima"                   "asym"                   `\
`#>  [11] "averaging"               "bamlss"                 `\
`#>  [13] "bamlss.frame"            "bartisan_fit"           `\
`#>  [15] "bayesQR"                 "bayesx"                 `\
`#>  [17] "BBmm"                    "BBreg"                  `\
`#>  [19] "bcplm"                   "betamfx"                `\
`#>  [21] "betaor"                  "betareg"                `\
`#>  [23] "BFBayesFactor"           "bfsl"                   `\
`#>  [25] "BGGM"                    "bife"                   `\
`#>  [27] "bifeAPEs"                "bigglm"                 `\
`#>  [29] "biglm"                   "blavaan"                `\
`#>  [31] "blrm"                    "bracl"                  `\
`#>  [33] "brglm"                   "brmsfit"                `\
`#>  [35] "brmultinom"              "btergm"                 `\
`#>  [37] "censReg"                 "cgam"                   `\
`#>  [39] "cgamm"                   "cglm"                   `\
`#>  [41] "clm"                     "clm2"                   `\
`#>  [43] "clmm"                    "clmm2"                  `\
`#>  [45] "clogit"                  "coeftest"               `\
`#>  [47] "complmrob"               "confusionMatrix"        `\
`#>  [49] "coxme"                   "coxph"                  `\
`#>  [51] "coxph_weightit"          "coxph.penal"            `\
`#>  [53] "coxr"                    "cpglm"                  `\
`#>  [55] "cpglmm"                  "crch"                   `\
`#>  [57] "crq"                     "crqs"                   `\
`#>  [59] "crr"                     "dep.effect"             `\
`#>  [61] "DirichletRegModel"       "draws"                  `\
`#>  [63] "drc"                     "earth"                  `\
`#>  [65] "eglm"                    "elm"                    `\
`#>  [67] "emmGrid"                 "epi.2by2"               `\
`#>  [69] "ergm"                    "estimate_contrasts"     `\
`#>  [71] "estimate_means"          "estimate_slopes"        `\
`#>  [73] "externVar"               "externX"                `\
`#>  [75] "fastglm"                 "fastglm_hurdle"         `\
`#>  [77] "fastglm_multinom"        "fastglm_nb"             `\
`#>  [79] "fastglm_ordinal"         "fastglm_ordinal_partial"`\
`#>  [81] "fastglm_ordinal_stream"  "fastglm_stream"         `\
`#>  [83] "fastglm_truncated"       "fastglm_twopart"        `\
`#>  [85] "fastglm_zi"              "fastglmFit"             `\
`#>  [87] "fdm"                     "feglm"                  `\
`#>  [89] "feis"                    "felm"                   `\
`#>  [91] "fitdistr"                "fixest"                 `\
`#>  [93] "flac"                    "flexsurvreg"            `\
`#>  [95] "flic"                    "gam"                    `\
`#>  [97] "Gam"                     "gamlss"                 `\
`#>  [99] "gamm"                    "gamm4"                  `\
`#> [101] "garch"                   "gbm"                    `\
`#> [103] "gee"                     "geeglm"                 `\
`#> [105] "ggcomparisons"           "glht"                   `\
`#> [107] "glimML"                  "glm"                    `\
`#> [109] "Glm"                     "glm_weightit"           `\
`#> [111] "glmerMod"                "glmgee"                 `\
`#> [113] "glmm"                    "glmmadmb"               `\
`#> [115] "glmmPQL"                 "glmmTMB"                `\
`#> [117] "glmrob"                  "glmRob"                 `\
`#> [119] "glmx"                    "gls"                    `\
`#> [121] "gmnl"                    "H2OModel"               `\
`#> [123] "hglm"                    "HLfit"                  `\
`#> [125] "htest"                   "hurdle"                 `\
`#> [127] "inla"                    "iv_robust"              `\
`#> [129] "ivFixed"                 "ivprobit"               `\
`#> [131] "ivreg"                   "joint"                  `\
`#> [133] "lavaan"                  "lcmm"                   `\
`#> [135] "lm"                      "lm_robust"              `\
`#> [137] "lme"                     "lmerMod"                `\
`#> [139] "lmerModLmerTest"         "lmodel2"                `\
`#> [141] "lmrob"                   "lmRob"                  `\
`#> [143] "logistf"                 "logitmfx"               `\
`#> [145] "logitor"                 "logitr"                 `\
`#> [147] "LORgee"                  "lqm"                    `\
`#> [149] "lqmm"                    "lrm"                    `\
`#> [151] "manova"                  "MANOVA"                 `\
`#> [153] "marginaleffects"         "marginaleffects.summary"`\
`#> [155] "margins"                 "maxLik"                 `\
`#> [157] "mblogit"                 "mclogit"                `\
`#> [159] "mcmc"                    "mcmc.list"              `\
`#> [161] "MCMCglmm"                "mcp1"                   `\
`#> [163] "mcp12"                   "mcp2"                   `\
`#> [165] "mdl_ts"                  "med1way"                `\
`#> [167] "mediate"                 "merMod"                 `\
`#> [169] "merModList"              "meta_bma"               `\
`#> [171] "meta_fixed"              "meta_random"            `\
`#> [173] "metaplus"                "mhurdle"                `\
`#> [175] "mipo"                    "mira"                   `\
`#> [177] "mixed"                   "MixMod"                 `\
`#> [179] "mixor"                   "mjoint"                 `\
`#> [181] "mle"                     "mle2"                   `\
`#> [183] "mlm"                     "mlogit"                 `\
`#> [185] "mmclogit"                "mmlogit"                `\
`#> [187] "mmrm"                    "mmrm_fit"               `\
`#> [189] "mmrm_tmb"                "model_fit"              `\
`#> [191] "MP"                      "multinom"               `\
`#> [193] "multinom_weightit"       "mvord"                  `\
`#> [195] "negbinirr"               "negbinmfx"              `\
`#> [197] "nestedLogit"             "nlme"                   `\
`#> [199] "nlrob"                   "nls"                    `\
`#> [201] "ols"                     "onesampb"               `\
`#> [203] "oohbchoice"              "ordinal_weightit"       `\
`#> [205] "orm"                     "pgmm"                   `\
`#> [207] "phyloglm"                "phylolm"                `\
`#> [209] "plm"                     "PMCMR"                  `\
`#> [211] "poissonirr"              "poissonmfx"             `\
`#> [213] "polr"                    "probitmfx"              `\
`#> [215] "psm"                     "Rchoice"                `\
`#> [217] "ridgelm"                 "riskRegression"         `\
`#> [219] "rjags"                   "rlm"                    `\
`#> [221] "rlmerMod"                "RM"                     `\
`#> [223] "rma"                     "rma.uni"                `\
`#> [225] "rms"                     "robmixglm"              `\
`#> [227] "robtab"                  "rq"                     `\
`#> [229] "rqs"                     "rqss"                   `\
`#> [231] "rvar"                    "SaemixObject"           `\
`#> [233] "Sarlm"                   "scam"                   `\
`#> [235] "sdmTMB"                  "selection"              `\
`#> [237] "sem"                     "SemiParBIV"             `\
`#> [239] "semLm"                   "semLme"                 `\
`#> [241] "seqanova.svyglm"         "serp"                   `\
`#> [243] "slm"                     "speedglm"               `\
`#> [245] "speedlm"                 "stanfit"                `\
`#> [247] "stanmvreg"               "stanreg"                `\
`#> [249] "summary.lm"              "survfit"                `\
`#> [251] "survreg"                 "svy_vglm"               `\
`#> [253] "svy2lme"                 "svychisq"               `\
`#> [255] "svycoxph"                "svyglm"                 `\
`#> [257] "svyolr"                  "svysurvreg"             `\
`#> [259] "systemfit"               "t1way"                  `\
`#> [261] "tobit"                   "trimcibt"               `\
`#> [263] "truncreg"                "ulam"                   `\
`#> [265] "unmarkedFit"             "vgam"                   `\
`#> [267] "vglm"                    "wbgee"                  `\
`#> [269] "wblm"                    "wbm"                    `\
`#> [271] "wmcpAKP"                 "yuen"                   `\
`#> [273] "yuend"                   "zcpglm"                 `\
`#> [275] "zeroinfl"                "zerotrunc"`

- **Didn’t find a model?** [File an
  issue](https://github.com/easystats/insight/issues) and request
  additional model-support in *insight*!

## Citation

If this package helped you, please consider citing as follows:

Lüdecke D, Waggoner P, Makowski D. insight: A Unified Interface to
Access Information from Model Objects in R. Journal of Open Source
Software 2019;4:1412. doi:
[10.21105/joss.01412](https://doi.org/10.21105/joss.01412)

## Code of Conduct

Please note that the insight project is released with a [Contributor
Code of
Conduct](https://contributor-covenant.org/version/2/1/CODE_OF_CONDUCT.html).
By contributing to this project, you agree to abide by its terms.
