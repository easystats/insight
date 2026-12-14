# Checks if a regression model object is supported by the insight package

Small helper that checks if a model is a *supported* (regression) model
object. `supported_models()` prints a list of currently supported model
classes.

## Usage

``` r
is_model_supported(x)

supported_models()
```

## Arguments

- x:

  An object.

## Value

A logical, `TRUE` if `x` is a (supported) model object.

## Details

This function returns `TRUE` if `x` is a model object that works with
the package's functions. A list of supported models can also be found
here: <https://github.com/easystats/insight>.

## Examples

``` r

data(mtcars)
m <- lm(mpg ~ wt + cyl + vs, data = mtcars)

is_model_supported(m)
#> [1] TRUE
is_model_supported(mtcars)
#> [1] FALSE

# to see all supported models
supported_models()
#>   [1] "AGGTEobj"                "AKP"                    
#>   [3] "Anova.mlm"               "Arima"                  
#>   [5] "BBmm"                    "BBreg"                  
#>   [7] "BFBayesFactor"           "BGGM"                   
#>   [9] "DirichletRegModel"       "Gam"                    
#>  [11] "Glm"                     "H2OModel"               
#>  [13] "HLfit"                   "LORgee"                 
#>  [15] "MANOVA"                  "MCMCglmm"               
#>  [17] "MP"                      "MixMod"                 
#>  [19] "PMCMR"                   "RM"                     
#>  [21] "Rchoice"                 "SaemixObject"           
#>  [23] "Sarlm"                   "SemiParBIV"             
#>  [25] "aareg"                   "afex_aov"               
#>  [27] "anova.rms"               "aov"                    
#>  [29] "aovlist"                 "asym"                   
#>  [31] "averaging"               "bamlss"                 
#>  [33] "bamlss.frame"            "bartisan_fit"           
#>  [35] "bayesQR"                 "bayesx"                 
#>  [37] "bcplm"                   "betamfx"                
#>  [39] "betaor"                  "betareg"                
#>  [41] "bfsl"                    "bife"                   
#>  [43] "bifeAPEs"                "bigglm"                 
#>  [45] "biglm"                   "blavaan"                
#>  [47] "blrm"                    "bracl"                  
#>  [49] "brglm"                   "brmsfit"                
#>  [51] "brmultinom"              "btergm"                 
#>  [53] "censReg"                 "cgam"                   
#>  [55] "cgamm"                   "cglm"                   
#>  [57] "clm"                     "clm2"                   
#>  [59] "clmm"                    "clmm2"                  
#>  [61] "clogit"                  "coeftest"               
#>  [63] "complmrob"               "confusionMatrix"        
#>  [65] "coxme"                   "coxph"                  
#>  [67] "coxph.penal"             "coxph_weightit"         
#>  [69] "coxr"                    "cpglm"                  
#>  [71] "cpglmm"                  "crch"                   
#>  [73] "crq"                     "crqs"                   
#>  [75] "crr"                     "dep.effect"             
#>  [77] "draws"                   "drc"                    
#>  [79] "earth"                   "eglm"                   
#>  [81] "elm"                     "emmGrid"                
#>  [83] "epi.2by2"                "ergm"                   
#>  [85] "estimate_contrasts"      "estimate_means"         
#>  [87] "estimate_slopes"         "externVar"              
#>  [89] "externX"                 "fastglm"                
#>  [91] "fastglmFit"              "fastglm_hurdle"         
#>  [93] "fastglm_multinom"        "fastglm_nb"             
#>  [95] "fastglm_ordinal"         "fastglm_ordinal_partial"
#>  [97] "fastglm_ordinal_stream"  "fastglm_stream"         
#>  [99] "fastglm_truncated"       "fastglm_twopart"        
#> [101] "fastglm_zi"              "fdm"                    
#> [103] "feglm"                   "feis"                   
#> [105] "felm"                    "fitdistr"               
#> [107] "fixest"                  "flac"                   
#> [109] "flexsurvreg"             "flic"                   
#> [111] "gam"                     "gamlss"                 
#> [113] "gamm"                    "gamm4"                  
#> [115] "garch"                   "gbm"                    
#> [117] "gee"                     "geeglm"                 
#> [119] "ggcomparisons"           "glht"                   
#> [121] "glimML"                  "glm"                    
#> [123] "glmRob"                  "glm_weightit"           
#> [125] "glmerMod"                "glmgee"                 
#> [127] "glmm"                    "glmmPQL"                
#> [129] "glmmTMB"                 "glmmadmb"               
#> [131] "glmrob"                  "glmx"                   
#> [133] "gls"                     "gmnl"                   
#> [135] "hglm"                    "htest"                  
#> [137] "hurdle"                  "inla"                   
#> [139] "ivFixed"                 "iv_robust"              
#> [141] "ivprobit"                "ivreg"                  
#> [143] "joint"                   "lavaan"                 
#> [145] "lcmm"                    "lm"                     
#> [147] "lmRob"                   "lm_robust"              
#> [149] "lme"                     "lmerMod"                
#> [151] "lmerModLmerTest"         "lmodel2"                
#> [153] "lmrob"                   "logistf"                
#> [155] "logitmfx"                "logitor"                
#> [157] "logitr"                  "lqm"                    
#> [159] "lqmm"                    "lrm"                    
#> [161] "manova"                  "marginaleffects"        
#> [163] "marginaleffects.summary" "margins"                
#> [165] "maxLik"                  "mblogit"                
#> [167] "mclogit"                 "mcmc"                   
#> [169] "mcmc.list"               "mcp1"                   
#> [171] "mcp12"                   "mcp2"                   
#> [173] "mdl_ts"                  "med1way"                
#> [175] "mediate"                 "merMod"                 
#> [177] "merModList"              "meta_bma"               
#> [179] "meta_fixed"              "meta_random"            
#> [181] "metaplus"                "mhurdle"                
#> [183] "mipo"                    "mira"                   
#> [185] "mixed"                   "mixor"                  
#> [187] "mjoint"                  "mle"                    
#> [189] "mle2"                    "mlm"                    
#> [191] "mlogit"                  "mmclogit"               
#> [193] "mmlogit"                 "mmrm"                   
#> [195] "mmrm_fit"                "mmrm_tmb"               
#> [197] "model_fit"               "multinom"               
#> [199] "multinom_weightit"       "mvord"                  
#> [201] "negbinirr"               "negbinmfx"              
#> [203] "nestedLogit"             "nlme"                   
#> [205] "nlrob"                   "nls"                    
#> [207] "ols"                     "onesampb"               
#> [209] "oohbchoice"              "ordinal_weightit"       
#> [211] "orm"                     "pgmm"                   
#> [213] "phyloglm"                "phylolm"                
#> [215] "plm"                     "poissonirr"             
#> [217] "poissonmfx"              "polr"                   
#> [219] "probitmfx"               "psm"                    
#> [221] "ridgelm"                 "riskRegression"         
#> [223] "rjags"                   "rlm"                    
#> [225] "rlmerMod"                "rma"                    
#> [227] "rma.uni"                 "rms"                    
#> [229] "robmixglm"               "robtab"                 
#> [231] "rq"                      "rqs"                    
#> [233] "rqss"                    "rvar"                   
#> [235] "scam"                    "sdmTMB"                 
#> [237] "selection"               "sem"                    
#> [239] "semLm"                   "semLme"                 
#> [241] "seqanova.svyglm"         "serp"                   
#> [243] "slm"                     "speedglm"               
#> [245] "speedlm"                 "stanfit"                
#> [247] "stanmvreg"               "stanreg"                
#> [249] "summary.lm"              "survfit"                
#> [251] "survreg"                 "svy2lme"                
#> [253] "svy_vglm"                "svychisq"               
#> [255] "svycoxph"                "svyglm"                 
#> [257] "svyolr"                  "svysurvreg"             
#> [259] "systemfit"               "t1way"                  
#> [261] "tobit"                   "trimcibt"               
#> [263] "truncreg"                "ulam"                   
#> [265] "unmarkedFit"             "vgam"                   
#> [267] "vglm"                    "wbgee"                  
#> [269] "wblm"                    "wbm"                    
#> [271] "wmcpAKP"                 "yuen"                   
#> [273] "yuend"                   "zcpglm"                 
#> [275] "zeroinfl"                "zerotrunc"              
```
