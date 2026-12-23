# multimedia <img src="man/figures/logo.png" align="right" width="200" alt=""/>

<!-- badges: start -->

[![R-CMD-check](https://github.com/krisrs1128/multimedia/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/krisrs1128/multimedia/actions/workflows/R-CMD-check.yaml)
[![codecov](https://codecov.io/github/krisrs1128/multimedia/graph/badge.svg?token=XB865GLQ8B)](https://app.codecov.io/github/krisrs1128/multimedia/)
[![Launch
binder](https://mybinder.org/badge_logo.svg)](https://mybinder.org/v2/gh/krisrs1128/multimedia/main/)
<!-- badges: end -->

`multimedia` is an R package for **multi**modal **media**tion analysis
of microbiome data. It streamlines data curation, mediation and outcome
model specification, and statistical inference for direct and indirect
effects. By defining causal relationships across data modalities, it can
support principled data integration. You can read more about the package
in our paper:

[Jiang H, Miao X, Thairu MW, Beebe M, Grupe DW, Davidson RJ, Handelsman
J, Sankaran K. Multimedia: multimodal mediation analysis of microbiome
data. Microbiology Spectrum
0:e01131-24.](https://doi.org/10.1128/spectrum.01131-24)

The paper describes the scientific context and interpretation for two of
the vignettes in this package. One gives a multi-omics analysis of IBD,
and the other describes how to simultaneously model 16S profiles and
survey responses in a mindfulness intervention study.

<center>
<img src="man/figures/overview_figure-extended.png" width=400/>
</center>

## Installation

You can install the stable [CRAN
version](https://cran.r-project.org/package=multimedia) with:

    install.packages("multimedia")

You can install the development version from
[GitHub](https://github.com/krisrs1128/multimedia) with:

    # install.packages("devtools")
    devtools::install_github("krisrs1128/multimedia")

## Example

Here is a simple example of estimating direct and indirect effects. The
data are randomly generated (no real effects), but we imagine that the
ASV columns mediate the relationship between `treatment` and `PHQ`. This
is mimics the possibility that the microbiome (ASV = Amplicon Sequence
Variant) mediates the relationship between a treatment and depression
(PHQ = Patient Health Questionnaire). You can find more details in the
`random.Rmd` vignette.

The original data here are a `SummarizedExperiment`. The package can
also take phyloseq objects and data.frames.

    library(multimedia)
    demo_joy()

<pre class="r-output"><code>## class: SummarizedExperiment 
## dim: 5 100 
## metadata(0):
## assays(1): counts
## rownames(5): ASV1 ASV2 ASV3 ASV4 ASV5
## rowData names(0):
## colnames: NULL
## colData names(2): treatment PHQ
</code></pre>

Next, we specify which columns are the treatment, mediators, and
outcomes. Notice that we can use `tidyselect` syntax to match multiple
columns.

    exper <- mediation_data(demo_joy(), "PHQ", "treatment", starts_with("ASV"))
    exper

<pre class="r-output"><code>## <span style='color: #BB00BB;'>[Mediation Data]</span> 
## 100 samples with measurements for, 
## 1 treatment: treatment 
## 5 mediators: ASV1, ASV2, ... 
## 1 outcome: PHQ
</code></pre>

Next, we fit all mediation analysis components and estimate effects. By
default, the package uses linear models – see the vignettes for examples
using sparse regression, random forests, and bayesian hierarchical
models instead.

    model <- multimedia(exper) |>
        estimate(exper)
    model

<pre class="r-output"><code>## <span style='color: #BB00BB;'>[Multimedia Analysis]</span> 
## Treatments: treatment 
## Outcomes: PHQ 
## Mediators: ASV1, ASV2, ... 
##   
## <span style='color: #BB00BB;'>[Models]</span> 
## mediation: A fitted lm_model(). 
## outcome: A fitted lm_model().
</code></pre>

In any mediation analysis, there are several types of effects that could
be interesting, each corresponding to different ways of traveling from
the treatment to the outcome in the mediation analysis causal graph. In
the block below, `direct_effect` captures treatment effects that bypass
the microbiome; `indirect_effect` are effects that are mediated by ASV
relative abundances. Since this example uses a linear model, the effects
are identical for the two indirect settings.

    direct_effect(model, exper)

<pre class="r-output"><code>##   outcome indirect_setting            contrast direct_effect
## 1     PHQ          Control Control - Treatment    0.09314376
## 2     PHQ        Treatment Control - Treatment    0.09314376
</code></pre>

    indirect_overall(model, exper)

<pre class="r-output"><code>##   outcome direct_setting            contrast indirect_effect
## 1     PHQ        Control Control - Treatment      0.02256029
## 2     PHQ      Treatment Control - Treatment      0.02256029
</code></pre>

The package also includes helpers to visualize and perform inference on
these effects. For example,

    boot <- bootstrap(model, exper, c(direct = direct_effect))

    library(ggplot2)
    ggplot(boot$direct) +
        geom_histogram(aes(direct_effect), bins = 20) +
        scale_y_continuous(expand = c(0, 0)) +
        theme_classic() +
        labs(x = "Direct Effect", y = "Frequency", title = "Bootstrap Distribution")

<img src="man/figures/README-unnamed-chunk-6-1.png" alt="" width="500" style="display: block; margin: auto;" />

If we want to use a different type of model, we can just modify the
original `multimedia` specification. Below we use a sparse regression
model, which correctly recovers that the direct effects are 0.

    multimedia(exper, glmnet_model(lambda = .1)) |>
        estimate(exper) |>
        direct_effect()

<pre class="r-output"><code>##   outcome indirect_setting            contrast direct_effect
## 1     PHQ          Control Control - Treatment             0
## 2     PHQ        Treatment Control - Treatment             0
</code></pre>

## Help

We welcome questions and comments about the package either through
[github](https://github.com/krisrs1128/multimedia/issues) or
[email](mailto:ksankaran@wisc.edu).

    sessionInfo()

<pre class="r-output"><code>## R version 4.6.0 (2026-04-24)
## Platform: aarch64-apple-darwin23
## Running under: macOS Tahoe 26.6.2
## 
## Matrix products: default
## BLAS:   /Library/Frameworks/R.framework/Versions/4.6/Resources/lib/libRblas.0.dylib 
## LAPACK: /Library/Frameworks/R.framework/Versions/4.6/Resources/lib/libRlapack.dylib;  LAPACK version 3.12.1
## 
## locale:
## [1] en_US.UTF-8/en_US.UTF-8/en_US.UTF-8/C/en_US.UTF-8/en_US.UTF-8
## 
## time zone: America/Los_Angeles
## tzcode source: internal
## 
## attached base packages:
## [1] stats     graphics  grDevices utils     datasets  methods   base     
## 
## other attached packages:
## [1] ggplot2_4.0.3     multimedia_0.3.0  tidyselect_1.2.1  ranger_0.18.0    
## [5] glmnetUtils_1.1.9 brms_2.23.0       Rcpp_1.1.2       
## 
## loaded via a namespace (and not attached):
##   [1] gridExtra_2.3.1             inline_0.3.21              
##   [3] permute_0.9-10              rlang_1.3.0                
##   [5] magrittr_2.0.5              ade4_1.7-24                
##   [7] otel_0.2.0                  matrixStats_1.5.0          
##   [9] compiler_4.6.0              mgcv_1.9-4                 
##  [11] loo_2.10.1                  vctrs_0.7.3                
##  [13] reshape2_1.4.5              stringr_1.6.0              
##  [15] pkgconfig_2.0.3             shape_1.4.6.1              
##  [17] crayon_1.5.3                fastmap_1.2.0              
##  [19] backports_1.5.1             XVector_0.52.0             
##  [21] labeling_0.4.3              rmarkdown_2.32             
##  [23] purrr_1.2.2                 xfun_0.60                  
##  [25] glmnet_5.0                  jsonlite_2.0.0             
##  [27] progress_1.2.3              biomformat_1.40.0          
##  [29] DelayedArray_0.38.2         prettyunits_1.2.0          
##  [31] parallel_4.6.0              cluster_2.1.8.3            
##  [33] R6_2.6.1                    stringi_1.8.9              
##  [35] RColorBrewer_1.1-3          StanHeaders_2.39.1         
##  [37] GenomicRanges_1.64.0        estimability_2.0.0         
##  [39] Seqinfo_1.2.0               rstan_2.32.7               
##  [41] SummarizedExperiment_1.42.0 iterators_1.0.14           
##  [43] knitr_1.51                  IRanges_2.46.0             
##  [45] bayesplot_1.16.0            Matrix_1.7-6               
##  [47] splines_4.6.0               igraph_2.3.3               
##  [49] abind_1.4-8                 yaml_2.3.12                
##  [51] vegan_2.7-6                 codetools_0.2-20           
##  [53] curl_8.0.0                  pkgbuild_1.4.8             
##  [55] lattice_0.23-1              tibble_3.3.1               
##  [57] plyr_1.8.9                  withr_3.0.3                
##  [59] Biobase_2.72.0              bridgesampling_1.2-1       
##  [61] S7_0.2.2                    posterior_1.7.0            
##  [63] coda_0.19-4.1               evaluate_1.0.5             
##  [65] survival_3.8-11             RcppParallel_6.2.1         
##  [67] Biostrings_2.80.2           pillar_1.11.1              
##  [69] phyloseq_1.56.0             MatrixGenerics_1.24.0      
##  [71] tensorA_0.36.2.1            checkmate_2.3.4            
##  [73] foreach_1.5.2               stats4_4.6.0               
##  [75] distributional_0.8.1        generics_0.1.4             
##  [77] hms_1.1.4                   S4Vectors_0.50.2           
##  [79] rstantools_2.7.1            scales_1.4.0               
##  [81] xtable_1.8-8                glue_1.8.1                 
##  [83] emmeans_2.0.4               tools_4.6.0                
##  [85] data.table_1.18.6.1         mvtnorm_1.4-2              
##  [87] tidygraph_1.3.1             grid_4.6.0                 
##  [89] tidyr_1.3.2                 ape_5.8-1                  
##  [91] QuickJSR_1.11.0             miniLNM_0.1.2              
##  [93] nlme_3.1-171                formula.tools_1.7.1        
##  [95] patchwork_1.3.2             cli_3.6.6                  
##  [97] fansi_1.0.7                 S4Arrays_1.12.0            
##  [99] Brobdingnag_1.2-9           dplyr_1.2.1                
## [101] V8_8.2.0                    gtable_0.3.6               
## [103] digest_0.6.39               operator.tools_1.6.3.1     
## [105] BiocGenerics_0.58.1         SparseArray_1.12.2         
## [107] farver_2.1.2                htmltools_0.5.9            
## [109] multtest_2.68.0             lifecycle_1.0.5            
## [111] MASS_7.3-66
</code></pre>
