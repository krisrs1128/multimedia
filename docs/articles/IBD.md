# Microbiome - Metabolome Mediation Analysis

Joint microbiome-metabolome experiments can give a view into how
microbes shape their environments. `multimedia` lets us analyze
high-dimensional outcome and mediation variables simultaneously. This
allows us to analyze treatment $`\to`$ microbiome $`\to`$ metabolome and
treatment $`\to`$ metabolome $`\to`$ microbiome paths. The methodology
only allows us to analyze one kind of path at a time; in any case, it’s
impossible to completely disambiguate the directionality of the
association from a single timepoint without prior knowledge. That said,
the relationships that are uncovered from either of these directions can
already suggest novel microbe-metabolite relationships.

``` r

library(brms)
library(compositions)
library(ggdist)
library(glue)
library(patchwork)
library(tidyverse)
library(vroom)
library(multimedia)
set.seed(20231222)
```

## Data Processing

We’ll load data from the Borenstein Lab’s [microbiome-metabolome curated
data](https://go.wisc.edu/582dhj) repository. This is a great resource
that consistently documents each study and ensures uniform data
processing. Our data is from [Franzosa et
al.’s](https://go.wisc.edu/14b4a2) study of intestinal bowel disease.
We’ll treat disease status as the treatment, the microbiome as
mediators, and metabolites as the outcome, in the spirit of that study’s
discussion:

> Together, these findings suggest that yet-to-be characterized
> molecules in the gut metabolome, linked to inflammation and ultimately
> IBD, may be largely microbially derived or modified.

``` r

Sys.setenv("VROOM_CONNECTION_SIZE" = 5e6)
taxa <- read_tsv("https://go.wisc.edu/l015v0")[, -1]
metabolites <- read_tsv("https://go.wisc.edu/0t3gs3")[, -1]
metadata <- read_tsv("https://go.wisc.edu/9z36wr")
```

We’ll filter quite aggressively so that the examples in this vignette
run quickly. We then compile everything into a `mediation_data` object
that organizes the treatment, mediators, and outcomes. We apply a
centered log transform to the microbiome relative abundance and a log
transform to the metabolite expression levels. Note that I’ve hidden
some of the preprocessing functions (e.g., `simplify_tax_names`); these
do what you expect, and you can read them in the `.Rmd` source.

``` r

taxa <- clr(taxa) |>
    filter_mean() |>
    simplify_tax_names()

metabolites <- log(1 + metabolites) |>
    filter_mean(threshold = 6) |>
    select(matches(annotated_metabolites(metabolites))) |>
    simplify_metab_names()

combined <- metabolites |>
    bind_cols(taxa, metadata) |>
    as_tibble()

exper <- mediation_data(
    combined,
    colnames(metabolites),
    "Study.Group",
    colnames(taxa)
)

exper
```

``` r-output
#> [Mediation Data] 
#> 220 samples with measurements for, 
#> 1 treatment: Study.Group 
#> 173 mediators: gSutterella, gMarvinbryantia, ... 
#> 155 outcomes: m0031_phenyllactate, m0045_azelate, ...
```

## Lasso Approach

We will fit sparse regression models for each outcome so that, for any
metabolite, only a subset of microbes is expected to influence its
abundance.

``` r

model <- multimedia(exper, glmnet_model(lambda = 0.1)) |>
    estimate(exper)
```

We can have different direct effects depending on the treatment
assignments of the mediators. Here we’ll average over all mediator
settings and plot the features with the largest direct effects. Note
that the boxplots can reflect indirect effects as well, and this is why
the ordering below (based on direct effect estimate) doesn’t exactly
correspond to the distance between the boxplots.

``` r

direct <- list(
    CD = direct_effect(model, exper),
    UC = direct_effect(model, exper, 3, 2)
) |>
    map_dfr(effect_summary, .id = "treatment")

vis_direct <- direct |>
    slice_max(abs(direct_effect), n = 20) |>
    pull(outcome)

combined |>
    select(any_of(vis_direct), Study.Group) |>
    pivot_longer(-Study.Group, names_to = "feature") |>
    ggplot() +
    geom_boxplot(
        aes(value, reorder(feature, value, median),
            fill = Study.Group
        )
    ) +
    labs(
        x = "log(1 + intensity)",
        y = "Metabolite",
        fill = "Group"
    )
```

![](IBD_files/figure-html/lasso_direct-1.png)

The block below calculates the analogous overall indirect effects. We’re
particularly interested in the difference between metabolites that have
strong indirect vs. direct effects, because these are expected to have
different relationships with the microbiome. To simplify this
comparison, we combine the top direct and indirect effects in the object
`top_effects`.

``` r

indirect_effect <- list(
    CD = indirect_overall(model, exper),
    UC = indirect_overall(model, exper, 3, 2)
)

top_direct <- dplyr::rename(direct, effect = direct_effect)
top_indirect <- dplyr::rename(bind_rows(indirect_effect),
    effect = indirect_effect
)
top_effects <- list(direct = top_direct, indirect = top_indirect) |>
    bind_rows(.id = "type")

vis_outcomes <- c(
    "m0181_hydrocinnamic_acid", "m1303_lithocholate",
    "m0036_creatinine", "m0253_sphingosine", "m1478_C182_CE",
    "m0295_arginine"
)
top_effects <- bind_rows(
    filter(top_effects, outcome %in% vis_outcomes[1:3], type == "indirect"),
    filter(top_effects, outcome %in% vis_outcomes[4:6], type == "direct"),
)
```

The plot below is an MDS of microbiome compositions where point sizes
represent metabolite abundances. Notice that the for indirect effects,
there is a clear relationship between metabolites and microbiome
composition. This is consistent with what we expect from a mediation
analysis: Indirect effects have to travel through the mediators, which
in this case are microbiome compositions.

``` r

eig <- \(x, k) 100 * round(x[k] / sum(x), 4)

mds <- cmdscale(dist(mediators(exper)), eig = TRUE, k = 2)
coords <- data.frame(mds$points) |>
    bind_cols(treatments(exper)) |>
    bind_cols(outcomes(exper)[, vis_outcomes]) |>
    pivot_longer(top_effects$outcome,
        names_to = "outcome",
        values_to = "abundance"
    ) |>
    left_join(top_effects) |>
    group_by(outcome) |>
    mutate(abundance_quantile = as.integer(as.factor(cut(abundance, 10))) / 10)

ggplot(coords) +
    geom_point(aes(X1, X2, col = Study.Group, size = abundance_quantile)) +
    scale_size_area(max_size = 1.5, breaks = c(0.25, 0.5, 0.75)) +
    labs(
        x = glue("MDS1 [{eig(mds$eig, 1)}%]"),
        y = glue("MDS2 [{eig(mds$eig, 2)}%]"),
        size = "Metabolite Abundance Quantile",
        col = "Group"
    ) +
    facet_wrap(~ type + reorder(outcome, -abundance))
```

![](IBD_files/figure-html/unnamed-chunk-3-1.png)

Mediation analysis hinges on the assumption that mediators and outcomes
don’t share any unobserved confounding. This assumption can’t be
directly tested with data, but it is possible to see how sensitive
conclusions are to violations of this assumption. Specifically, in
sensitivity analysis, we deliberately imagine that model assumptions are
violated, and examine the extent to which indirect effect estimates
change. `multimedia` implements several types of experimental
sensitivity analyses (functions starting `sensitivity_*`). However,
here, we’ll use a more standard approach that correlates the errors
between subsets of mediators and outcomes, implemented in the
[`sensitivity()`](https://krisrs1128.github.io/multimedia/reference/sensitivity.md)
function. Specifically, we’ll correlate the mediator model error for
`gEnterocloster` and the outcomes visualized above
(`m0181_hydrocinnamic_acid`, `m1303_lithocholate`, etc.) to see whether
our estimated overall indirect effects are sensitivity to violations in
assumptions for this selection of mediators and outcomes.

``` r

confound_ix <- data.frame(
    outcome = vis_outcomes,
    mediator = "gEnterocloster"
)
rho_seq <- seq(-0.5, 0.5, length.out = 10)
# sensitivity_overall <- sensitivity(
#     model, exper, confound_ix, n_boot = 100, rho_seq = rho_seq, t1 = 1, t2 = 2
# )
sensitivity_overall <- read_csv("https://go.wisc.edu/aj4vg9")
```

We visualize the results below. Across correlations strengths from -0.5
to 0.5, none of the overall indirect effects seem sensitive: Though
magnitudes of the estimated effects may change slightly, the sign of the
estimates remain unchanged for all the mediator-outcome pairs that we
tested. Only the association between `gEnterocloster` and
`m0295_arginine` seems at risk of switching, and this mainly seems to be
related to the large variance in its estimate.

``` r

sensitivity_overall |>
    filter(outcome %in% vis_outcomes) |>
    ggplot(aes(rho, indirect_effect)) +
    geom_line(linewidth = 1.5) +
    geom_ribbon(
        aes(
            ymin = indirect_effect - 2 * indirect_effect_standard_error, 
            ymax = indirect_effect + 2 * indirect_effect_standard_error
        ),
        alpha = 0.2, linewidth = 1
    ) +
    scale_x_continuous(expand = c(0, 0)) +
    facet_wrap(~ reorder(outcome, indirect_effect)) +
    geom_hline(yintercept = 0, linetype = 3, linewidth = 1) +
    labs(
        x = expression("Confounder Correlation Strength" ~ rho),
        y = "Estimated Overall Indirect Effect"
    )
```

![](IBD_files/figure-html/visualize_sensitivity_overall-1.png)

Pathwise indirect effects are those that appear when modifying the
treatment status for a single mediator. Unlike overall indirect effects,
they give us effects for individual mediator-outcome pairs. Now, instead
of averaging over mediator treatment assignments, we average over direct
edge treatment assignments. The block below is time-consuming, so if you
are following along, you can just read in the pre-computed result in the
next block.

``` r

# indirect_sorted <- list(
#     CD = indirect_pathwise(model, exper),
#     UC = indirect_pathwise(model, exper, 3, 2)
# ) |>
#     map_dfr(effect_summary, .id = "treatment")
indirect_sorted <- read_csv("https://go.wisc.edu/0c6qkt")
```

We can look at the effects which have the strongest indirect effects.
These make sense. For example, genus Biophila seems to have a negative
relationship with Taurine. Maybe that metabolite is produced by a
competitor? Or maybe the microbe eats the metabolite. In any case, IBD
seems to decrease the abundance of Biophila, which consequently
increases the abundance of the metabolite.

``` r

p <- indirect_sorted %>%
    split(.$treatment) |>
    map(~ arrange(., -indirect_effect) |>
        plot_mediators(exper, treatment = "Study.Group", nrow = 2))

p[["CD"]]
```

![](IBD_files/figure-html/lasso_mediators_plot-1.png)

We can create models where the effects have been deliberately removed,
which can be used for synthetic null testing. Here are simulated samples
from a “nullified” model without direct effects, a full model with
direct effects, and the original samples. To the extent that the altered
and fitted models differ, the direct treatment edge is needed to improve
model fit.

``` r

altered <- model |>
    nullify("T->Y") |>
    estimate(exper)

# sample at original treatment assignments
profile <- setup_profile(model, treatments(exper), treatments(exper))
samples <- list(
    real = outcomes(exper),
    fitted = outcomes(sample(model, profile = profile)),
    altered = outcomes(sample(altered, profile = profile))
) |>
    bind_rows(.id = "source") |>
    bind_cols(treatment = rep(treatments(exper)$Study.Group, 3)) |>
    pivot_longer(direct$outcome) |>
    mutate(name = factor(name, levels = unique(direct$outcome)))

# visualize
ggplot(filter(samples, samples$name %in% unique(samples$name)[1:20])) +
    geom_boxplot(aes(value, name, fill = treatment)) +
    facet_wrap(~source)
```

![](IBD_files/figure-html/lasso_synthetic-1.png)

How can we understand the uncertainty of the estimated models? One
approach is to form the bootstrap distribution of the effects that we
care about. It’s a little problematic to form bootstrap confidence
intervals for sparse regression. We can still interpret the full
bootstrap distributions, though. Effects that have large nonzero
components have more evidence of being real. This block is again slow,
so you can skip ahead and load a pre-computed version.

``` r

fs <- list(direct = direct_effect, indirect = indirect_overall)
# inference <- bootstrap(model, exper, fs, B = 1000)
inference <- readRDS(url("https://go.wisc.edu/08o4l0"))
```

``` r

filter_outcomes <- inference$indirect |>
    effect_summary() |>
    group_by(outcome) |>
    summarise(indirect_effect = median(indirect_effect)) |>
    slice_max(abs(indirect_effect), n = 20) |>
    pull(outcome)

p1 <- filter(inference$indirect, outcome %in% filter_outcomes) |>
    ggplot() +
    geom_vline(xintercept = 0) +
    stat_slabinterval(
        aes(indirect_effect, reorder(outcome, indirect_effect, median)),
        .width = c(.66, .95)
    ) +
    labs(x = "Indirect Effect", y = "Metabolite")

filter_outcomes <- inference$direct |>
    group_by(outcome) |>
    summarise(direct_effect = median(direct_effect)) |>
    slice_max(abs(direct_effect), n = 20) |>
    pull(outcome)
p2 <- filter(inference$direct, outcome %in% filter_outcomes) |>
    ggplot() +
    geom_vline(xintercept = 0) +
    stat_slabinterval(
        aes(direct_effect, reorder(outcome, direct_effect, median)),
        .width = c(.66, .95)
    ) +
    labs(x = "Direct Effect", y = "Metabolite")

p1 | p2
```

![](IBD_files/figure-html/lasso_bootstrap_vis-1.png)

Finally, let’s revisit the indirect effects that seem to be traveling
through specific microbe-metabolite pairs, which we recovered using
[`indirect_pathwise()`](https://krisrs1128.github.io/multimedia/reference/indirect_pathwise.md).
As with the overall indirect effects, we can carry out a sensitvity
analysis, asking how conclusions would have changed if there had in fact
been a confounder between specific mediators and metabolites. In this
example, we will look at the strongest pathwise indirect effects that
were related to Crohns Disease. The block below correlates the pairs in
each row of the `confound_ix` data.frame. We use the same range of
correlation strengths `rho_seq` as before. Since estimating pathwise
indirect effects is more consuming than computing overall effects, we
will settle with `n_boot = 1`, which unfortunately means we won’t have
confidence bands around our sensitivity curve.

``` r

confound_ix <- data.frame(
    mediator = c("gCholadousia", "gBilophila", "gCAG103"),
    outcome = c(
        "m0066_taurine", "m0066_taurine", "m0900_ketodeoxycholate"
    )
)

#sensitivity_path <- sensitivity_pathwise(model, exper, confound_ix, rho_seq, 1)
sensitivity_path <- read_csv("https://go.wisc.edu/ph7ek4")
```

The results are given below. It seems that the estimated taurine
$`\iff`$ Biophila effect is quite robust: even if there had been an
unobserved confounder that correlates the mediator and outcome with
strength $`\rho = 0.5`$, we still see a clear indirect effect. The other
two estimates require a bit more interpretation. The taurine $`\iff`$
Choladousia effect seems highly variable for small levels of $`\rho`$,
and for larger values, the estimate completely vanishes. We should not
have too much confidence in this result, even for low levels of
confounding. On the other hand, the ketodeoxycholate $`\iff`$ CAG103
seems quite robust for smaller values of $`\rho`$, but weakens under
very strong confounding. This situation is more ambiguous. It’s possible
that a confounder could be responsible for the indirect effect; however,
it would have to be quite strong, perhaps stronger than is plausible.

``` r

confound_ix |>
    left_join(sensitivity_path) |>
    ggplot(aes(rho, indirect_effect, group = contrast)) +
    geom_hline(yintercept = 0, linetype = 3, linewidth = 1) +
    geom_vline(xintercept = 0, linetype = 3, linewidth = 1) +
    geom_line(linewidth = 2) +
    labs(
        x = expression("Confounding parameter"~ rho),
        y = "Estimated Indirect Effect"
    ) +
    theme(
        axis.title = element_text(size = 16),
        strip.text = element_text(size = 14)
    ) +
    facet_wrap(
        reorder(outcome, indirect_effect) ~ reorder(mediator, indirect_effect),
        scales = "free_y"
    )
```

![](IBD_files/figure-html/unnamed-chunk-6-1.png)

## Hurdle-Lognormal Approach

There are many zeros in the metabolites data, and sparse regression is
not the best approach for modeling these kinds of outcomes. Indeed, we
seem to have been most sensitive to indirect effects for highly abundant
metabolites (which are present in most samples), and this raises the
question of whether we might have missed true indirect effects where
that model’s linearity assumptions were not appropriate.

As an alternative, we can work with a hurdle model, which explicitly
models zeros together with a nonnegative component. For this, we’ll
return the outcomes to their original (unlogged) scaling. We’ll apply a
BRMS hurdle model. So that this isn’t too slow during the indirect
effect estimation, I’ve further reduced the number of taxa and
metabolites in this analysis.

``` r

exper2 <- exper
outcomes(exper2) <- exp(outcomes(exper2)[, 1:50]) - 1
mediators(exper2) <- mediators(exper2)[, 1:50]
```

``` r

# model <- multimedia(
#     exper2,
#     brms_model(family = hurdle_lognormal())
# ) |>
#     estimate(exper2)
model <- readRDS(url("https://go.wisc.edu/wj197j"))
```

With the updated model, we can again compute pathwise indirect effects.
This time, we are more sensitive to metabolites that completely vanish
in the IBD (treatment) group. In all of the selected pairs, there is
also a treatment effect on microbe abundance. If this hadn’t been
present, and if the metabolite simply vanished, then that would be a
direct effect.

``` r

#indirect_sorted <- indirect_pathwise(model, exper2) |>
indirect_sorted <- read_csv("https://go.wisc.edu/r269qh") |>
    effect_summary()
plot_mediators(indirect_sorted, exper2, treatment = "Study.Group")
```

![](IBD_files/figure-html/hurdle_indirect-1.png)

We can see how well the hurdle model captured the zero pattern by
simulating data from the fitted model. There are a few outliers, which
is why I’ve trimmed the $`y`$-axis. The model has not captured the
specific shape of the treatment group scatterplots above, which tends to
have regions with only zeros for some metabolites. In retrospect, this
is natural. The hurdle model can only increase the zero probability as a
linear function of species abundance. We would need a step function
preidctor to support the kinds of transitions we see above.

``` r

profile <- setup_profile(model, treatments(exper), treatments(exper))
samples <- sample(model, profile = profile, pretreatment = pretreatments(exper))
colnames(outcomes(samples)) <- colnames(outcomes(exper2))
plot_mediators(indirect_sorted, samples, treatment = "Study.Group")
```

![](IBD_files/figure-html/hurdle_synthetic-1.png)

Finally, we can look at direct effects from this model, which can be
compared to the analogous figure for the sparse regression. Now, many
outcomes with exact zeros under treatment have been detected, which is
consistent with the the hurdle model’s effectiveness in accurately
reflecting features that influence zero-inflation.

``` r

#direct <- direct_effect(model, exper) |>
direct <- read_csv("https://go.wisc.edu/28ft5e") |>
    effect_summary() |>
    slice_max(abs(direct_effect), n = 6)

combined |>
    select(any_of(direct$outcome), Study.Group) |>
    pivot_longer(-Study.Group, names_to = "feature") |>
    mutate(feature = factor(feature, levels = unique(direct$outcome))) |>
    ggplot() +
    geom_boxplot(aes(value, feature, fill = Study.Group))
```

![](IBD_files/figure-html/hurdle_direct-1.png)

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
#>  [1] multimedia_0.3.0   tidyselect_1.2.1   ranger_0.18.0      glmnetUtils_1.1.9 
#>  [5] vroom_1.7.1        lubridate_1.9.5    forcats_1.0.1      stringr_1.6.0     
#>  [9] dplyr_1.2.1        purrr_1.2.2        readr_2.2.0        tidyr_1.3.2       
#> [13] tibble_3.3.1       tidyverse_2.0.0    patchwork_1.3.2    glue_1.8.1        
#> [17] ggdist_3.3.3       compositions_2.0-9 brms_2.23.0        Rcpp_1.1.2        
#> [21] ggplot2_4.0.3     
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
#>  [35] digest_0.6.39               S4Vectors_0.50.2           
#>  [37] textshaping_1.0.5           miniLNM_0.1.2              
#>  [39] GenomicRanges_1.64.0        vegan_2.7-6                
#>  [41] labeling_0.4.3              fansi_1.0.7                
#>  [43] timechange_0.4.0            abind_1.4-8                
#>  [45] mgcv_1.9-4                  compiler_4.6.0             
#>  [47] bit64_4.8.6                 withr_3.0.3                
#>  [49] S7_0.2.2                    backports_1.5.1            
#>  [51] inline_0.3.21               QuickJSR_1.11.0            
#>  [53] pkgbuild_1.4.8              MASS_7.3-66                
#>  [55] bayesm_3.1-7                DelayedArray_0.38.2        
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
#>  [77] XVector_0.52.0              BiocGenerics_0.58.1        
#>  [79] foreach_1.5.2               pillar_1.11.1              
#>  [81] posterior_1.7.0             robustbase_0.99-7          
#>  [83] splines_4.6.0               lattice_0.23-1             
#>  [85] bit_4.6.0                   survival_3.8-11            
#>  [87] Biostrings_2.80.2           knitr_1.51                 
#>  [89] gridExtra_2.3.1             V8_8.2.0                   
#>  [91] phyloseq_1.56.0             IRanges_2.46.0             
#>  [93] Seqinfo_1.2.0               SummarizedExperiment_1.42.0
#>  [95] stats4_4.6.0                xfun_0.60                  
#>  [97] bridgesampling_1.2-1        Biobase_2.72.0             
#>  [99] matrixStats_1.5.0           DEoptimR_1.2-1             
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
