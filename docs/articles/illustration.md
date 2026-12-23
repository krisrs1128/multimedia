# Illustration with Nonlinear Effects

This vignette gives a simplified example similar to the “Quick Start
with Random Data,” except in this simulated dataset, there are true
direct and indirect effects. The data are low dimensional, which also
makes it easy to visualize our model’s behavior and the effect of
various alterations. Before discussing data and models, let’s load
libraries and define helper functions that will be used for reorganizing
the data later in this vignette.

``` r

library(glue)
library(tidyverse)
library(multimedia)
set.seed(20240111)

#' Helper to plot the real data
plot_exper <- function(fit, profile) {
    pivot_samples(fit, profile) |>
        ggplot() +
        geom_point(aes(mediator, value, col = factor(treatment))) +
        facet_grid(. ~ outcome) +
        theme(legend.position = "bottom")
}

#' Convert a SummarizedExperiment to long form
pivot_samples <- function(fit, profile) {
    exper_sample <- sample(fit, profile = profile)
    outcomes(exper_sample) |>
        bind_cols(mediators(exper_sample), t_outcome) |>
        pivot_longer(starts_with("outcome"), names_to = "outcome")
}
```

We will consdier a mediation analysis with two outcomes and a single
mediator. The toy dataset below is included in the package – you can
vary the number of samples and true direct effect size by passing in
arguments.

the treatment, mediator, and outcomes. We use random spline functions
for the direct effect.

``` r

xy_data <- demo_spline()
xy_long <- list(
    true = pivot_longer(xy_data, starts_with("outcome"), names_to = "outcome")
)
```

The block below estimates a random forest model on these randomly
generated data (after first converting them into an object of class
`mediation_data`). We can vary `ranger` parameters using the arguments
to
[`rf_model()`](https://krisrs1128.github.io/multimedia/reference/rf_model.md).

``` r

exper <- mediation_data(
    xy_data, starts_with("outcome"), "treatment", "mediator"
)

fit <- multimedia(
    exper,
    outcome_estimator = rf_model(num.trees = 1e3)
) |>
    estimate(exper)
```

Let’s look at the estimated effects.

``` r

direct_effect(fit) |>
    effect_summary()
```

``` r-output
#> # A tibble: 2 × 2
#>   outcome   direct_effect
#>                
#> 1 outcome_1         -1.57
#> 2 outcome_2         -2.16
```

``` r


indirect_overall(fit) |>
    effect_summary()
```

``` r-output
#> # A tibble: 2 × 2
#>   outcome   indirect_effect
#>                  
#> 1 outcome_1           0.732
#> 2 outcome_2          -1.53
```

Mediation analysis depends on untestable assumptions on the absence of
confounders that influence both the mediators and outcome. For this
reason, we can run a sensitivity analysis: How strong would the
confounder have to be before we would observe a flipped indirect effect
estimate?

``` r

confound_ix <- expand.grid(mediator = 1, outcome = 1:2)
# sensitivity_curve <- sensitivity(fit, exper, confound_ix)
sensitivity_curve <- read_csv("https://go.wisc.edu/0xcyr1")
plot_sensitivity(sensitivity_curve)
```

![](illustration_files/figure-html/sensitivity_analysis-1.png)

``` r

perturb <- matrix(
    c(
        0, 3, 0,
        3, 0, 0,
        0, 0, 0
    ),
    nrow = 3, byrow = TRUE
)
# sensitivity_curve <- sensitivity_perturb(fit, exper, perturb)
sensitivity_curve <- read_csv("https://go.wisc.edu/75mz1b")
plot_sensitivity(sensitivity_curve, x_var = "nu")
```

![](illustration_files/figure-html/unnamed-chunk-2-1.png)

If we want to look at samples at new treatment assignments, we have to
first construct a new treatment profile. We can accomplish this using
the `setup_profile` object.

``` r

t_mediator <- tibble(treatment = factor(rep(0:1, each = nrow(exper) / 2)))
t_outcome <- tibble(treatment = factor(rep(0:1, each = nrow(exper) / 2)))
profile <- setup_profile(fit, t_mediator, t_outcome)
xy_long[["fitted"]] <- pivot_samples(fit, profile)
```

Let’s estimate three altered models. The first two nullify the effects
in the mediation and outcome models, respectively. The third assumes a
linear, rather than random forest, outcome model.

``` r

altered_m <- nullify(fit, "T->M") |>
    estimate(exper)
altered_ty <- nullify(fit, "T->Y") |>
    estimate(exper)

fit_lm <- multimedia(
    exper,
    outcome_estimator = lm_model()
) |>
    estimate(exper)
```

We can sample from these models and organize the results into one long
data.frame. The function `pivot_samples` is defined at the top of the
script.

``` r

pretty_labels <- c(
    "Original Data", "RF (Full)", "RF (T-\\->M)", "RF (T-\\->Y)", "Linear Model"
)

xy_long <- c(
    xy_long,
    list(
        altered_m = pivot_samples(altered_m, profile),
        altered_ty = pivot_samples(altered_ty, profile),
        linear = pivot_samples(fit_lm, profile)
    )
) |>
    bind_rows(.id = "fit_type") |>
    mutate(
        fit_type = case_when(
            fit_type == "linear" ~ "Linear Model",
            fit_type == "true" ~ "Original Data",
            fit_type == "fitted" ~ "RF (Full)",
            fit_type == "altered_ty" ~ "RF (T-\\->Y)",
            fit_type == "altered_m" ~ "RF (T-\\->M)"
        ),
        fit_type = factor(fit_type, levels = pretty_labels),
        outcome = case_when(
            outcome == "outcome_1" ~ "Y[1]",
            outcome == "outcome_2" ~ "Y[2]"
        )
    )
```

The figure below compares the original data and model with the various
nullified versions, using the combined `xy_long` dataset constructed
above.

``` r

xy_long |>
    sample_frac(size = 0.1) |>
    ggplot(aes(mediator, col = treatment)) +
    geom_point(aes(y = value), size = 0.4, alpha = 0.9) +
    geom_rug(alpha = 0.99, linewidth = 0.1) +
    facet_grid(outcome ~ fit_type) +
    labs(x = expression("Mediator M"), y = "Outcome", col = "Treatment") +
    theme(
        strip.text = element_text(size = 11),
        axis.title = element_text(size = 14),
        legend.title = element_text(size = 12)
    )
```

![](illustration_files/figure-html/visualize_long-1.png)

We can calculate bootstrap confidence intervals for the direct and
overall indirect effects using the block below.

``` r

fs <- list(direct_effect = direct_effect, indirect_overall = indirect_overall)
# bootstraps <- bootstrap(fit, exper, fs = fs)
bootstraps <- readRDS(url("https://go.wisc.edu/977l04"))

ggplot(bootstraps$direct_effect) +
    geom_histogram(aes(direct_effect)) +
    facet_wrap(~outcome)
```

![](illustration_files/figure-html/bootstraps-1.png)

``` r


ggplot(bootstraps$indirect_overall) +
    geom_histogram(aes(indirect_effect)) +
    facet_wrap(~outcome)
```

![](illustration_files/figure-html/bootstraps-2.png)

``` r

sessionInfo()
```

``` r-output
#> R version 4.6.0 (2026-04-24)
#> Platform: aarch64-apple-darwin23
#> Running under: macOS Tahoe 26.6.2
#> 
#> Matrix products: default
#> BLAS:   /Library/Frameworks/R.framework/Versions/4.6/Resources/lib/libRblas.0.dylib 
#> LAPACK: /Library/Frameworks/R.framework/Versions/4.6/Resources/lib/libRlapack.dylib;  LAPACK version 3.12.1
#> 
#> locale:
#> [1] en_US.UTF-8/en_US.UTF-8/en_US.UTF-8/C/en_US.UTF-8/en_US.UTF-8
#> 
#> time zone: America/Los_Angeles
#> tzcode source: internal
#> 
#> attached base packages:
#> [1] stats     graphics  grDevices utils     datasets  methods   base     
#> 
#> other attached packages:
#>  [1] multimedia_0.3.0  tidyselect_1.2.1  ranger_0.18.0     glmnetUtils_1.1.9
#>  [5] brms_2.23.0       Rcpp_1.1.2        lubridate_1.9.5   forcats_1.0.1    
#>  [9] stringr_1.6.0     dplyr_1.2.1       purrr_1.2.2       readr_2.2.0      
#> [13] tidyr_1.3.2       tibble_3.3.1      tidyverse_2.0.0   glue_1.8.1       
#> [17] ggplot2_4.0.3    
#> 
#> loaded via a namespace (and not attached):
#>   [1] RColorBrewer_1.1-3          tensorA_0.36.2.1           
#>   [3] jsonlite_2.0.0              shape_1.4.6.1              
#>   [5] magrittr_2.0.5              estimability_2.0.0         
#>   [7] farver_2.1.2                rmarkdown_2.32             
#>   [9] fs_2.1.0                    ragg_1.5.2                 
#>  [11] vctrs_0.7.3                 multtest_2.68.0            
#>  [13] htmltools_0.5.9             S4Arrays_1.12.0            
#>  [15] progress_1.2.3              distributional_0.8.1       
#>  [17] curl_8.0.0                  SparseArray_1.12.2         
#>  [19] sass_0.4.10                 StanHeaders_2.39.1         
#>  [21] bslib_0.12.0                htmlwidgets_1.6.4          
#>  [23] desc_1.4.3                  plyr_1.8.9                 
#>  [25] emmeans_2.0.4               cachem_1.1.0               
#>  [27] igraph_2.3.3                lifecycle_1.0.5            
#>  [29] iterators_1.0.14            pkgconfig_2.0.3            
#>  [31] Matrix_1.7-6                R6_2.6.1                   
#>  [33] fastmap_1.2.0               MatrixGenerics_1.24.0      
#>  [35] digest_0.6.39               patchwork_1.3.2            
#>  [37] S4Vectors_0.50.2            textshaping_1.0.5          
#>  [39] miniLNM_0.1.2               GenomicRanges_1.64.0       
#>  [41] vegan_2.7-6                 labeling_0.4.3             
#>  [43] fansi_1.0.7                 timechange_0.4.0           
#>  [45] abind_1.4-8                 mgcv_1.9-4                 
#>  [47] compiler_4.6.0              bit64_4.8.6                
#>  [49] withr_3.0.3                 S7_0.2.2                   
#>  [51] backports_1.5.1             inline_0.3.21              
#>  [53] QuickJSR_1.11.0             pkgbuild_1.4.8             
#>  [55] MASS_7.3-66                 DelayedArray_0.38.2        
#>  [57] biomformat_1.40.0           loo_2.10.1                 
#>  [59] permute_0.9-10              tools_4.6.0                
#>  [61] otel_0.2.0                  ape_5.8-1                  
#>  [63] nlme_3.1-171                grid_4.6.0                 
#>  [65] checkmate_2.3.4             cluster_2.1.8.3            
#>  [67] reshape2_1.4.5              ade4_1.7-24                
#>  [69] generics_0.1.4              operator.tools_1.6.3.1     
#>  [71] gtable_0.3.6                tzdb_0.5.0                 
#>  [73] formula.tools_1.7.1         data.table_1.18.6.1        
#>  [75] hms_1.1.4                   tidygraph_1.3.1            
#>  [77] utf8_1.2.6                  XVector_0.52.0             
#>  [79] BiocGenerics_0.58.1         foreach_1.5.2              
#>  [81] pillar_1.11.1               vroom_1.7.1                
#>  [83] posterior_1.7.0             splines_4.6.0              
#>  [85] lattice_0.23-1              survival_3.8-11            
#>  [87] bit_4.6.0                   Biostrings_2.80.2          
#>  [89] knitr_1.51                  gridExtra_2.3.1            
#>  [91] V8_8.2.0                    phyloseq_1.56.0            
#>  [93] IRanges_2.46.0              Seqinfo_1.2.0              
#>  [95] SummarizedExperiment_1.42.0 stats4_4.6.0               
#>  [97] xfun_0.60                   bridgesampling_1.2-1       
#>  [99] Biobase_2.72.0              matrixStats_1.5.0          
#> [101] rstan_2.32.7                stringi_1.8.9              
#> [103] yaml_2.3.12                 evaluate_1.0.5             
#> [105] codetools_0.2-20            cli_3.6.6                  
#> [107] RcppParallel_6.2.1          xtable_1.8-8               
#> [109] systemfonts_1.3.2           jquerylib_0.1.4            
#> [111] coda_0.19-4.1               parallel_4.6.0             
#> [113] rstantools_2.7.1            pkgdown_2.2.1              
#> [115] prettyunits_1.2.0           bayesplot_1.16.0           
#> [117] Brobdingnag_1.2-9           glmnet_5.0                 
#> [119] mvtnorm_1.4-2               scales_1.4.0               
#> [121] crayon_1.5.3                rlang_1.3.0
```
