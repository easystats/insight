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
#>  [11] "Glm"                     "HLfit"                  
#>  [13] "LORgee"                  "MANOVA"                 
#>  [15] "MCMCglmm"                "MP"                     
#>  [17] "MixMod"                  "PMCMR"                  
#>  [19] "RM"                      "Rchoice"                
#>  [21] "SaemixObject"            "Sarlm"                  
#>  [23] "SemiParBIV"              "aareg"                  
#>  [25] "afex_aov"                "anova.rms"              
#>  [27] "aov"                     "aovlist"                
#>  [29] "asym"                    "averaging"              
#>  [31] "bamlss"                  "bamlss.frame"           
#>  [33] "bartisan_fit"            "bayesQR"                
#>  [35] "bayesx"                  "bcplm"                  
#>  [37] "betamfx"                 "betaor"                 
#>  [39] "betareg"                 "bfsl"                   
#>  [41] "bife"                    "bifeAPEs"               
#>  [43] "bigglm"                  "biglm"                  
#>  [45] "blavaan"                 "blrm"                   
#>  [47] "bracl"                   "brglm"                  
#>  [49] "brmsfit"                 "brmultinom"             
#>  [51] "btergm"                  "censReg"                
#>  [53] "cgam"                    "cgamm"                  
#>  [55] "cglm"                    "clm"                    
#>  [57] "clm2"                    "clmm"                   
#>  [59] "clmm2"                   "clogit"                 
#>  [61] "coeftest"                "complmrob"              
#>  [63] "confusionMatrix"         "coxme"                  
#>  [65] "coxph"                   "coxph.penal"            
#>  [67] "coxph_weightit"          "coxr"                   
#>  [69] "cpglm"                   "cpglmm"                 
#>  [71] "crch"                    "crq"                    
#>  [73] "crqs"                    "crr"                    
#>  [75] "dep.effect"              "draws"                  
#>  [77] "drc"                     "earth"                  
#>  [79] "eglm"                    "elm"                    
#>  [81] "emmGrid"                 "epi.2by2"               
#>  [83] "ergm"                    "estimate_contrasts"     
#>  [85] "estimate_means"          "estimate_slopes"        
#>  [87] "externVar"               "externX"                
#>  [89] "fastglm"                 "fastglmFit"             
#>  [91] "fastglm_hurdle"          "fastglm_multinom"       
#>  [93] "fastglm_nb"              "fastglm_ordinal"        
#>  [95] "fastglm_ordinal_partial" "fastglm_ordinal_stream" 
#>  [97] "fastglm_stream"          "fastglm_truncated"      
#>  [99] "fastglm_twopart"         "fastglm_zi"             
#> [101] "fdm"                     "feglm"                  
#> [103] "feis"                    "felm"                   
#> [105] "fitdistr"                "fixest"                 
#> [107] "flac"                    "flexsurvreg"            
#> [109] "flic"                    "gam"                    
#> [111] "gamlss"                  "gamm"                   
#> [113] "gamm4"                   "garch"                  
#> [115] "gbm"                     "gee"                    
#> [117] "geeglm"                  "ggcomparisons"          
#> [119] "glht"                    "glimML"                 
#> [121] "glm"                     "glmRob"                 
#> [123] "glm_weightit"            "glmerMod"               
#> [125] "glmgee"                  "glmm"                   
#> [127] "glmmPQL"                 "glmmTMB"                
#> [129] "glmmadmb"                "glmrob"                 
#> [131] "glmx"                    "gls"                    
#> [133] "gmnl"                    "hglm"                   
#> [135] "htest"                   "hurdle"                 
#> [137] "ivFixed"                 "iv_robust"              
#> [139] "ivprobit"                "ivreg"                  
#> [141] "joint"                   "lavaan"                 
#> [143] "lcmm"                    "lm"                     
#> [145] "lmRob"                   "lm_robust"              
#> [147] "lme"                     "lmerMod"                
#> [149] "lmerModLmerTest"         "lmodel2"                
#> [151] "lmrob"                   "logistf"                
#> [153] "logitmfx"                "logitor"                
#> [155] "logitr"                  "lqm"                    
#> [157] "lqmm"                    "lrm"                    
#> [159] "manova"                  "marginaleffects"        
#> [161] "marginaleffects.summary" "margins"                
#> [163] "maxLik"                  "mblogit"                
#> [165] "mclogit"                 "mcmc"                   
#> [167] "mcmc.list"               "mcp1"                   
#> [169] "mcp12"                   "mcp2"                   
#> [171] "mdl_ts"                  "med1way"                
#> [173] "mediate"                 "merMod"                 
#> [175] "merModList"              "meta_bma"               
#> [177] "meta_fixed"              "meta_random"            
#> [179] "metaplus"                "mhurdle"                
#> [181] "mipo"                    "mira"                   
#> [183] "mixed"                   "mixor"                  
#> [185] "mjoint"                  "mle"                    
#> [187] "mle2"                    "mlm"                    
#> [189] "mlogit"                  "mmclogit"               
#> [191] "mmlogit"                 "mmrm"                   
#> [193] "mmrm_fit"                "mmrm_tmb"               
#> [195] "model_fit"               "multinom"               
#> [197] "multinom_weightit"       "mvord"                  
#> [199] "negbinirr"               "negbinmfx"              
#> [201] "nestedLogit"             "nlme"                   
#> [203] "ols"                     "onesampb"               
#> [205] "oohbchoice"              "ordinal_weightit"       
#> [207] "orm"                     "pgmm"                   
#> [209] "phyloglm"                "phylolm"                
#> [211] "plm"                     "poissonirr"             
#> [213] "poissonmfx"              "polr"                   
#> [215] "probitmfx"               "psm"                    
#> [217] "ridgelm"                 "riskRegression"         
#> [219] "rjags"                   "rlm"                    
#> [221] "rlmerMod"                "rma"                    
#> [223] "rma.uni"                 "rms"                    
#> [225] "robmixglm"               "robtab"                 
#> [227] "rq"                      "rqs"                    
#> [229] "rqss"                    "rvar"                   
#> [231] "scam"                    "sdmTMB"                 
#> [233] "selection"               "sem"                    
#> [235] "semLm"                   "semLme"                 
#> [237] "seqanova.svyglm"         "serp"                   
#> [239] "slm"                     "speedglm"               
#> [241] "speedlm"                 "stanfit"                
#> [243] "stanmvreg"               "stanreg"                
#> [245] "summary.lm"              "survfit"                
#> [247] "survreg"                 "svy2lme"                
#> [249] "svy_vglm"                "svychisq"               
#> [251] "svycoxph"                "svyglm"                 
#> [253] "svyolr"                  "svysurvreg"             
#> [255] "systemfit"               "t1way"                  
#> [257] "tobit"                   "trimcibt"               
#> [259] "truncreg"                "unmarkedFit"            
#> [261] "vgam"                    "vglm"                   
#> [263] "wbgee"                   "wblm"                   
#> [265] "wbm"                     "wmcpAKP"                
#> [267] "yuen"                    "yuend"                  
#> [269] "zcpglm"                  "zeroinfl"               
#> [271] "zerotrunc"              
```
