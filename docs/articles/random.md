# Quick Start with Random Data

``` r

library(multimedia)
library(ggplot2)
library(ggraph)
```

This vignette gives a brief introduction using simulated that resemble a
mediation analysis of the gut-brain axis. The basic question is – we
know that meditation can reduce depression and anxiety symptoms, so is
it possible that microbiome shifts might play a role? In the language of
mediation analysis, does the microbiome mediate Public Health
Questionnaire-9 (PHQ) score?

``` r

demo_joy()
```

``` r-output
#> class: SummarizedExperiment 
#> dim: 5 100 
#> metadata(0):
#> assays(1): counts
#> rownames(5): ASV1 ASV2 ASV3 ASV4 ASV5
#> rowData names(0):
#> colnames: NULL
#> colData names(2): treatment PHQ
```

For mediation analysis, we distinguish between the different variable
types. This data structures defines treatment, mediator, and outcome
group using tidyselect-style notation.

``` r

exper <- mediation_data(demo_joy(), "PHQ", "treatment", starts_with("ASV"))
exper
```

``` r-output
#> [Mediation Data] 
#> 100 samples with measurements for, 
#> 1 treatment: treatment 
#> 5 mediators: ASV1, ASV2, ... 
#> 1 outcome: PHQ
```

This is the main estimation function. By default, we fit a separate
linear regression model for each mediation and outcome variable.

``` r

model <- multimedia(exper) |>
    estimate(exper)

model
```

``` r-output
#> [Multimedia Analysis] 
#> Treatments: treatment 
#> Outcomes: PHQ 
#> Mediators: ASV1, ASV2, ... 
#>   
#> [Models] 
#> mediation: A fitted lm_model(). 
#> outcome: A fitted lm_model().
```

The `edges` slot tracks all the variable relationships, and it can be
accessed using the `edges` method. For example, we can visualize the
causal graph using the `ggraph` code below.

``` r

ggraph(edges(model)) +
    geom_edge_link(arrow = arrow()) +
    geom_node_label(aes(label = name, fill = node_type))
```

![](random_files/figure-html/graph-1.png)

Now that we’ve coupled the mediation and outcome models, we can
propogate predictions and samples through them. That is, we can define
certain configurations of the treatment (and pretreatments, if we have
them) and then use the fitted models to simulate new mediation and
outcome samples. By default, it will sample at the template data that
was used to fit the model, just like the `predict` method for `lm`.

``` r

sample(model)
```

``` r-output
#> [Mediation Data] 
#> 2 samples with measurements for, 
#> 1 treatment: treatment 
#> 5 mediators: ASV1, ASV2, ... 
#> 1 outcome: PHQ
```

``` r

predict(model)
```

``` r-output
#> $mediators
#> # A tibble: 2 × 5
#>     ASV1   ASV2   ASV3    ASV4   ASV5
#>             
#> 1 0.0733 -0.356 0.0738 -0.244  -0.180
#> 2 0.0336  0.207 0.216  -0.0296 -0.241
#> 
#> $outcomes
#> # A tibble: 2 × 1
#>       PHQ
#>     
#> 1 -0.129 
#> 2 -0.0472
```

Things get more interesting when we sample at new treatment and
pretreatment configurations. We need to be careful with our accounting,
because we want the flexibility to provide different combinations of
treatments to different sets of edges. For example, we may want to
imagine that the edge for one particular mediator was set to treatment
while all others were left at control. The example below has one sample
with this kind of configuration and three others that keep all edges at
control.

``` r

t_mediator <- factor(c("Treatment", rep("Control", 3)))
t_outcome <- factor(rep("Control", 4), levels = c("Treatment", "Control"))

profile <- setup_profile(model, t_mediator, t_outcome)
sample(model, profile = profile)
```

``` r-output
#> [Mediation Data] 
#> 4 samples with measurements for, 
#> 1 treatment: treatment 
#> 5 mediators: ASV1, ASV2, ... 
#> 1 outcome: PHQ
```

``` r

predict(model, profile = profile)
```

``` r-output
#> $mediators
#> # A tibble: 4 × 5
#>     ASV1   ASV2   ASV3    ASV4   ASV5
#>             
#> 1 0.0336  0.207 0.216  -0.0296 -0.241
#> 2 0.0733 -0.356 0.0738 -0.244  -0.180
#> 3 0.0733 -0.356 0.0738 -0.244  -0.180
#> 4 0.0733 -0.356 0.0738 -0.244  -0.180
#> 
#> $outcomes
#> # A tibble: 4 × 1
#>      PHQ
#>    
#> 1 -0.134
#> 2 -0.129
#> 3 -0.129
#> 4 -0.129
```

``` r


setup_profile(model, t_mediator, t_outcome)
```

``` r-output
#> An object of class "treatment_profile"
#> Slot "t_mediator":
#> $ASV1
#>   treatment
#> 1 Treatment
#> 2   Control
#> 3   Control
#> 4   Control
#> 
#> $ASV2
#>   treatment
#> 1 Treatment
#> 2   Control
#> 3   Control
#> 4   Control
#> 
#> $ASV3
#>   treatment
#> 1 Treatment
#> 2   Control
#> 3   Control
#> 4   Control
#> 
#> $ASV4
#>   treatment
#> 1 Treatment
#> 2   Control
#> 3   Control
#> 4   Control
#> 
#> $ASV5
#>   treatment
#> 1 Treatment
#> 2   Control
#> 3   Control
#> 4   Control
#> 
#> 
#> Slot "t_outcome":
#> $PHQ
#>   treatment
#> 1   Control
#> 2   Control
#> 3   Control
#> 4   Control
```

We can also contrast the predictions and samples under different
profiles.

``` r

profile_control <- setup_profile(model, t_outcome, t_outcome)
contrast_predictions(model, profile, profile_control)
```

``` r-output
#> $mediators
#>          ASV1      ASV2      ASV3      ASV4        ASV5
#> 1 -0.03966196 0.5628434 0.1422071 0.2142301 -0.06050224
#> 2  0.00000000 0.0000000 0.0000000 0.0000000  0.00000000
#> 3  0.00000000 0.0000000 0.0000000 0.0000000  0.00000000
#> 4  0.00000000 0.0000000 0.0000000 0.0000000  0.00000000
#> 
#> $outcomes
#>            PHQ
#> 1 -0.004711189
#> 2  0.000000000
#> 3  0.000000000
#> 4  0.000000000
```

``` r

contrast_samples(model, profile, profile_control)
```

``` r-output
#> $mediators
#>         ASV1        ASV2       ASV3       ASV4       ASV5
#> 1 -0.5824589 -1.31174550 -1.1535975 -2.0415285  0.2491817
#> 2 -1.3890991 -0.09735162 -0.6391102  2.8177793 -2.1016418
#> 3  0.2027900  0.29022594 -1.2864539 -1.8812498 -0.4874635
#> 4 -2.9809633  0.28255206 -0.7501835  0.2447107 -2.1785355
#> 
#> $outcomes
#>          PHQ
#> 1  0.9445916
#> 2  2.8118436
#> 3 -0.8467963
#> 4  0.7034690
```

## Effect Estimates

It’s a small step from contrasting different configurations to asking
for the direct and indirect treatments effects. The direct effect is
defined as the average of
``` math
\hat{Y}\left(\hat{M}\left(t'\right), 1\right) -  
\hat{Y}\left(\hat{M}\left(t'\right), 0\right)
```
across mediator treatment effects $`t'`$. The hats mean that we use the
predicted values from the mediation and outcome values. I’ve
distinguished between “overall” and “pathwise” indirect effects because
we’re working with high-dimensional mediators. In the overall effect, we
toggle treatment/control status for incoming edges to all mediators. In
pathwise indirect effects, we toggle only the treatment going into one
mediator.

``` r

direct_effect(model, exper)
```

``` r-output
#>   outcome indirect_setting            contrast direct_effect
#> 1     PHQ          Control Control - Treatment   -0.08646108
#> 2     PHQ        Treatment Control - Treatment   -0.08646108
```

``` r

indirect_overall(model, exper)
```

``` r-output
#>   outcome direct_setting            contrast indirect_effect
#> 1     PHQ        Control Control - Treatment     0.004711189
#> 2     PHQ      Treatment Control - Treatment     0.004711189
```

``` r

indirect_pathwise(model, exper)
```

``` r-output
#>    outcome mediator direct_setting            contrast indirect_effect
#> 1      PHQ     ASV1        Control Control - Treatment     0.002020718
#> 2      PHQ     ASV2        Control Control - Treatment    -0.022797615
#> 3      PHQ     ASV3        Control Control - Treatment     0.036157236
#> 4      PHQ     ASV4        Control Control - Treatment     0.005179493
#> 5      PHQ     ASV5        Control Control - Treatment    -0.015848643
#> 6      PHQ     ASV1      Treatment Control - Treatment     0.002020718
#> 7      PHQ     ASV2      Treatment Control - Treatment    -0.022797615
#> 8      PHQ     ASV3      Treatment Control - Treatment     0.036157236
#> 9      PHQ     ASV4      Treatment Control - Treatment     0.005179493
#> 10     PHQ     ASV5      Treatment Control - Treatment    -0.015848643
```

So far, we’ve done everything using just linear models. We could
actually have computed all these effects just by looking at parameter
estimates. What’s nice is that we can plug in many differnet kinds of
mediation or outcome models. The package already includes interfaces to
the logistic-normal multinomial, sparse regression with glmnet, random
forests with ranger, and bayesian models with brms. It’s also not too
difficult to extend to new model types (we should add a vignette).
Here’s an example of everything we did above but for glmnet. The fact
that all the estimates are 0 is a good thing – there are no real effects
in the simulated data.

``` r

model <- multimedia(exper, glmnet_model(lambda = .1)) |>
    estimate(exper)

direct_effect(model, exper)
```

``` r-output
#>   outcome indirect_setting            contrast direct_effect
#> 1     PHQ          Control Control - Treatment             0
#> 2     PHQ        Treatment Control - Treatment             0
```

``` r

indirect_overall(model, exper)
```

``` r-output
#>   outcome direct_setting            contrast indirect_effect
#> 1     PHQ        Control Control - Treatment        0.010956
#> 2     PHQ      Treatment Control - Treatment        0.010956
```

``` r

indirect_pathwise(model, exper)
```

``` r-output
#>    outcome mediator direct_setting            contrast indirect_effect
#> 1      PHQ     ASV1        Control Control - Treatment      0.00000000
#> 2      PHQ     ASV2        Control Control - Treatment      0.00000000
#> 3      PHQ     ASV3        Control Control - Treatment      0.02102845
#> 4      PHQ     ASV4        Control Control - Treatment      0.00000000
#> 5      PHQ     ASV5        Control Control - Treatment     -0.01007245
#> 6      PHQ     ASV1      Treatment Control - Treatment      0.00000000
#> 7      PHQ     ASV2      Treatment Control - Treatment      0.00000000
#> 8      PHQ     ASV3      Treatment Control - Treatment      0.02102845
#> 9      PHQ     ASV4      Treatment Control - Treatment      0.00000000
#> 10     PHQ     ASV5      Treatment Control - Treatment     -0.01007245
```

## Inference

Effect estimates are rarely enough on their own. We need some
uncertainty assessments to set appropriate expectations. The most
straightforward approach is to use the bootstrap. Each function in the
third argument, `fs`, will get its own data.frame with the bootstrap
distribution for that estimator.

``` r

bootstrap(model, exper, c(direct_effect = direct_effect))$direct_effect |>
    head(10)
```

``` r-output
#>    bootstrap outcome indirect_setting            contrast direct_effect
#> 1          1     PHQ          Control Control - Treatment    0.00000000
#> 2          1     PHQ        Treatment Control - Treatment    0.00000000
#> 3          2     PHQ          Control Control - Treatment   -0.13247640
#> 4          2     PHQ        Treatment Control - Treatment   -0.13247640
#> 5          3     PHQ          Control Control - Treatment   -0.04366267
#> 6          3     PHQ        Treatment Control - Treatment   -0.04366267
#> 7          4     PHQ          Control Control - Treatment   -0.09318640
#> 8          4     PHQ        Treatment Control - Treatment   -0.09318640
#> 9          5     PHQ          Control Control - Treatment   -0.01232346
#> 10         5     PHQ        Treatment Control - Treatment   -0.01232346
```

We can also generate synthetic nulls to calibrate selection sets. The
third argument says which set of edges we want to remove under the null.
In this case we will generate synthetic null data where there is known
to be no relationship between the mediators and outcome. The fourth
argument says which effect estimates we should evaluate. We then fit the
full model on both the original and the synthetic null data. We can
define false discovery rate thresholds by ranking estimates across the
two data sets. If we see many null effects mixed in among the strong
effects in real data, we know to trust only the very strongest real
effects (if any).

``` r

contrast <- null_contrast(model, exper, "M->Y", indirect_pathwise)
fdr <- fdr_summary(contrast, "indirect_pathwise", 0.05)
fdr
```

``` r-output
#> # A tibble: 10 × 7
#>    source    outcome mediator indirect_effect  rank fdr_hat keep 
#>                               
#>  1 synthetic PHQ     ASV4              0.0231     1   1     FALSE
#>  2 real      PHQ     ASV3              0.0210     2   0.5   FALSE
#>  3 synthetic PHQ     ASV3              0.0142     3   0.667 FALSE
#>  4 real      PHQ     ASV5             -0.0101     4   0.5   FALSE
#>  5 real      PHQ     ASV1              0          5   0.4   FALSE
#>  6 real      PHQ     ASV2              0          6   0.333 FALSE
#>  7 real      PHQ     ASV4              0          7   0.286 FALSE
#>  8 synthetic PHQ     ASV1              0          8   0.375 FALSE
#>  9 synthetic PHQ     ASV2              0          9   0.444 FALSE
#> 10 synthetic PHQ     ASV5              0         10   0.5   FALSE
```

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
#> [1] ggraph_2.2.2      multimedia_0.3.0  tidyselect_1.2.1  ranger_0.18.0    
#> [5] glmnetUtils_1.1.9 brms_2.23.0       Rcpp_1.1.2        ggplot2_4.0.3    
#> 
#> loaded via a namespace (and not attached):
#>   [1] RColorBrewer_1.1-3          tensorA_0.36.2.1           
#>   [3] jsonlite_2.0.0              shape_1.4.6.1              
#>   [5] magrittr_2.0.5              estimability_2.0.0         
#>   [7] farver_2.1.2                rmarkdown_2.32             
#>   [9] fs_2.1.0                    ragg_1.5.2                 
#>  [11] vctrs_0.7.3                 multtest_2.68.0            
#>  [13] memoise_2.0.1               htmltools_0.5.9            
#>  [15] S4Arrays_1.12.0             progress_1.2.3             
#>  [17] distributional_0.8.1        curl_8.0.0                 
#>  [19] SparseArray_1.12.2          sass_0.4.10                
#>  [21] StanHeaders_2.39.1          bslib_0.12.0               
#>  [23] htmlwidgets_1.6.4           desc_1.4.3                 
#>  [25] plyr_1.8.9                  emmeans_2.0.4              
#>  [27] cachem_1.1.0                igraph_2.3.3               
#>  [29] lifecycle_1.0.5             iterators_1.0.14           
#>  [31] pkgconfig_2.0.3             Matrix_1.7-6               
#>  [33] R6_2.6.1                    fastmap_1.2.0              
#>  [35] MatrixGenerics_1.24.0       digest_0.6.39              
#>  [37] patchwork_1.3.2             S4Vectors_0.50.2           
#>  [39] textshaping_1.0.5           miniLNM_0.1.2              
#>  [41] GenomicRanges_1.64.0        vegan_2.7-6                
#>  [43] labeling_0.4.3              fansi_1.0.7                
#>  [45] polyclip_1.10-7             abind_1.4-8                
#>  [47] mgcv_1.9-4                  compiler_4.6.0             
#>  [49] withr_3.0.3                 S7_0.2.2                   
#>  [51] backports_1.5.1             inline_0.3.21              
#>  [53] viridis_0.6.5               QuickJSR_1.11.0            
#>  [55] pkgbuild_1.4.8              ggforce_0.5.0              
#>  [57] MASS_7.3-66                 DelayedArray_0.38.2        
#>  [59] biomformat_1.40.0           loo_2.10.1                 
#>  [61] permute_0.9-10              tools_4.6.0                
#>  [63] otel_0.2.0                  ape_5.8-1                  
#>  [65] glue_1.8.1                  nlme_3.1-171               
#>  [67] grid_4.6.0                  checkmate_2.3.4            
#>  [69] cluster_2.1.8.3             reshape2_1.4.5             
#>  [71] ade4_1.7-24                 generics_0.1.4             
#>  [73] operator.tools_1.6.3.1      gtable_0.3.6               
#>  [75] formula.tools_1.7.1         tidyr_1.3.2                
#>  [77] data.table_1.18.6.1         hms_1.1.4                  
#>  [79] tidygraph_1.3.1             utf8_1.2.6                 
#>  [81] XVector_0.52.0              BiocGenerics_0.58.1        
#>  [83] ggrepel_0.9.8               foreach_1.5.2              
#>  [85] pillar_1.11.1               stringr_1.6.0              
#>  [87] posterior_1.7.0             splines_4.6.0              
#>  [89] dplyr_1.2.1                 tweenr_2.0.3               
#>  [91] lattice_0.23-1              survival_3.8-11            
#>  [93] Biostrings_2.80.2           knitr_1.51                 
#>  [95] gridExtra_2.3.1             V8_8.2.0                   
#>  [97] phyloseq_1.56.0             IRanges_2.46.0             
#>  [99] Seqinfo_1.2.0               SummarizedExperiment_1.42.0
#> [101] stats4_4.6.0                xfun_0.60                  
#> [103] graphlayouts_1.2.5          bridgesampling_1.2-1       
#> [105] Biobase_2.72.0              matrixStats_1.5.0          
#> [107] rstan_2.32.7                stringi_1.8.9              
#> [109] yaml_2.3.12                 evaluate_1.0.5             
#> [111] codetools_0.2-20            tibble_3.3.1               
#> [113] cli_3.6.6                   RcppParallel_6.2.1         
#> [115] xtable_1.8-8                systemfonts_1.3.2          
#> [117] jquerylib_0.1.4             coda_0.19-4.1              
#> [119] parallel_4.6.0              rstantools_2.7.1           
#> [121] pkgdown_2.2.1               prettyunits_1.2.0          
#> [123] bayesplot_1.16.0            Brobdingnag_1.2-9          
#> [125] glmnet_5.0                  viridisLite_0.4.3          
#> [127] mvtnorm_1.4-2               scales_1.4.0               
#> [129] purrr_1.2.2                 crayon_1.5.3               
#> [131] rlang_1.3.0
```
