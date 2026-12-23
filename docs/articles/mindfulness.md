# The Mindfulness Study

In most microbiome mediation analysis studies, microbiome composition is
thought to mediate some outcome of interest. Sometimes, though, we might
want to treat the microbiome as an outcome. Our motivating example here
looks at the relationship between mindfulness and the microbiome. In
this setting, we might imagine that mindfulness training influences
behaviors (diet, sleep, exercise) that could then change the microbiome.
Clinical surveys that gauge those behaviors now play the role of
mediator. Alternatively, mindfulness could trigger neurophysiological
changes that influence the microbiome in more subtle ways. The point of
mediation analysis is to provide evidence for one or the other of these
possibilities.

``` r

library(ggdist)
library(ggrepel)
library(phyloseq)
library(tidyverse)
library(multimedia)
data(mindfulness)
set.seed(20231228)
```

This package needs a `mediation_data` object to organize the
pretreatment, treatment, mediator, and outcome variables.
`taxa_names(mindfulness)` specifies that we want all the taxa names to
be outcome variables. We’ve already appended all the mediator variable
names with the prefix “mediator,” so we can specify them using the
`starts_with` selector. We’ll treat the `subject` column as pretreatment
variables. The study tracked participants across a few timepoints, and
we want to control for different baseline behavioral and microbiome
profiles.

``` r

exper <- mediation_data(
    mindfulness,
    taxa_names(mindfulness),
    "treatment",
    starts_with("mediator"),
    "subject"
)

exper
```

``` r-output
#> [Mediation Data] 
#> 307 samples with measurements for, 
#> 1 treatment: treatment 
#> 4 mediators: mediator.sleepDistRaw, mediator.fatigueRaw, ... 
#> 55 outcomes: Defluviitalea, Gordonibacter, ... 
#> 1 pretreatment: subject
```

This block applies a logistic-normal multinomial model to the microbiome
outcome. This is an example where the response variables are all modeled
jointly. We’ll use a ridge regression model for each of the mediators.
This is a better choice than ordinary linear models because we have to
estimate many subject-level parameters, and our sample size is not that
large.

``` r

# use Flavonifractor as the reference for the log-ratio transform
outcomes(exper) <- outcomes(exper) |>
    select(Flavonifractor, everything())

model <- multimedia(
    exper,
    lnm_model(seed = .Random.seed[1]),
    glmnet_model(lambda = 0.5, alpha = 0)
) |>
    estimate(exper)
```

``` r-output
#> Chain 1: ------------------------------------------------------------
#> Chain 1: EXPERIMENTAL ALGORITHM:
#> Chain 1:   This procedure has not been thoroughly tested and may be unstable
#> Chain 1:   or buggy. The interface is subject to change.
#> Chain 1: ------------------------------------------------------------
#> Chain 1: 
#> Chain 1: 
#> Chain 1: 
#> Chain 1: Gradient evaluation took 0.009908 seconds
#> Chain 1: 1000 transitions using 10 leapfrog steps per transition would take 99.08 seconds.
#> Chain 1: Adjust your expectations accordingly!
#> Chain 1: 
#> Chain 1: 
#> Chain 1: Begin eta adaptation.
#> Chain 1: Iteration:   1 / 250 [  0%]  (Adaptation)
#> Chain 1: Iteration:  50 / 250 [ 20%]  (Adaptation)
#> Chain 1: Iteration: 100 / 250 [ 40%]  (Adaptation)
#> Chain 1: Iteration: 150 / 250 [ 60%]  (Adaptation)
#> Chain 1: Iteration: 200 / 250 [ 80%]  (Adaptation)
#> Chain 1: Success! Found best value [eta = 1] earlier than expected.
#> Chain 1: 
#> Chain 1: Begin stochastic gradient ascent.
#> Chain 1:   iter             ELBO   delta_ELBO_mean   delta_ELBO_med   notes 
#> Chain 1:    100      -243307.612             1.000            1.000
#> Chain 1:    200       -99580.409             1.222            1.443
#> Chain 1:    300       -90008.408             0.850            1.000
#> Chain 1:    400       -87376.289             0.645            1.000
#> Chain 1:    500       -85962.756             0.519            0.106
#> Chain 1:    600       -85132.538             0.434            0.106
#> Chain 1:    700       -84674.011             0.373            0.030
#> Chain 1:    800       -84249.244             0.327            0.030
#> Chain 1:    900       -84035.521             0.291            0.016
#> Chain 1:   1000       -83782.160             0.262            0.016
#> Chain 1:   1100       -83487.854             0.163            0.010   MEDIAN ELBO CONVERGED
#> Chain 1: 
#> Chain 1: Drawing a sample of size 1000 from the approximate posterior... 
#> Chain 1: COMPLETED.
```

## Evaluating Effects

With this model, we can estimate direct and indirect effects. We’re
averaging over different settings of the mediator treatment variables.
Since the LNM model outputs relative abundance profiles, all the
estimated effects should be interpreted on a probability scale.

``` r

direct <- direct_effect(model, exper) |>
    group_by(outcome) |>
    summarise(direct_effect = mean(direct_effect)) |>
    arrange(-abs(direct_effect))
```

These are the indirect effects when we set mediators to the treatment
setting one at a time.

``` r

indirect <- indirect_pathwise(model, exper) |>
    group_by(mediator, outcome) |>
    summarise(indirect_effect = mean(indirect_effect)) |>
    arrange(-abs(indirect_effect))
indirect
```

``` r-output
#> # A tibble: 220 × 3
#> # Groups:   mediator [4]
#>    mediator                    outcome          indirect_effect
#>                                                 
#>  1 mediator.Fruit..not.juices. Faecalibacterium         0.00866
#>  2 mediator.sleepDistRaw       Faecalibacterium        -0.00837
#>  3 mediator.sleepDistRaw       Roseburia               -0.00736
#>  4 mediator.fatigueRaw         Blautia                 -0.00697
#>  5 mediator.fatigueRaw         Faecalibacterium         0.00557
#>  6 mediator.fatigueRaw         Roseburia                0.00478
#>  7 mediator.Fruit..not.juices. Ruminococcus             0.00378
#>  8 mediator.sleepDistRaw       Blautia                  0.00309
#>  9 mediator.Cold.cereal        Blautia                  0.00241
#> 10 mediator.Fruit..not.juices. Blautia                  0.00225
#> # ℹ 210 more rows
```

`plot_mediators` visualizes the relationship between mediator and
outcome variables. The title for each subplot is the estimated indirect
effect (note that it’s `Control` - `Treatment` in the current
definition). For example, in the panel relating sleep disturbances and
Blautia, there is a rough positive association between these variables.
The control group has a higher number of sleep disturbances, which is
translated into a positive indirect effect for this pair. The model
accounts for more than these pairwise relationships, though – it
controls for subject-level baselines and includes direct effects of
treatment – so these figures should be interpreted within the larger
model context.

``` r

exper_rela <- exper
outcomes(exper_rela) <- normalize(outcomes(exper))
plot_mediators(indirect, exper_rela)
```

![](mindfulness_files/figure-html/mediator_plot-1.png)

## Model Alterations

Hypothesis testing is built on the idea that a simple submodel might
explain the data just as well as a full, more complicated one. In
mediation analysis, we can zero out sets of edges to define submodels.
For example, we can re-estimate a model that does not allow any
relationship between the treatment and the mediators.

``` r

altered <- model |>
    nullify("T->M") |>
    estimate(exper)
```

``` r-output
#> Chain 1: ------------------------------------------------------------
#> Chain 1: EXPERIMENTAL ALGORITHM:
#> Chain 1:   This procedure has not been thoroughly tested and may be unstable
#> Chain 1:   or buggy. The interface is subject to change.
#> Chain 1: ------------------------------------------------------------
#> Chain 1: 
#> Chain 1: 
#> Chain 1: 
#> Chain 1: Gradient evaluation took 0.038072 seconds
#> Chain 1: 1000 transitions using 10 leapfrog steps per transition would take 380.72 seconds.
#> Chain 1: Adjust your expectations accordingly!
#> Chain 1: 
#> Chain 1: 
#> Chain 1: Begin eta adaptation.
#> Chain 1: Iteration:   1 / 250 [  0%]  (Adaptation)
#> Chain 1: Iteration:  50 / 250 [ 20%]  (Adaptation)
#> Chain 1: Iteration: 100 / 250 [ 40%]  (Adaptation)
#> Chain 1: Iteration: 150 / 250 [ 60%]  (Adaptation)
#> Chain 1: Iteration: 200 / 250 [ 80%]  (Adaptation)
#> Chain 1: Success! Found best value [eta = 1] earlier than expected.
#> Chain 1: 
#> Chain 1: Begin stochastic gradient ascent.
#> Chain 1:   iter             ELBO   delta_ELBO_mean   delta_ELBO_med   notes 
#> Chain 1:    100      -243307.612             1.000            1.000
#> Chain 1:    200       -99580.409             1.222            1.443
#> Chain 1:    300       -90008.408             0.850            1.000
#> Chain 1:    400       -87376.289             0.645            1.000
#> Chain 1:    500       -85962.756             0.519            0.106
#> Chain 1:    600       -85132.538             0.434            0.106
#> Chain 1:    700       -84674.011             0.373            0.030
#> Chain 1:    800       -84249.244             0.327            0.030
#> Chain 1:    900       -84035.521             0.291            0.016
#> Chain 1:   1000       -83782.160             0.262            0.016
#> Chain 1:   1100       -83487.854             0.163            0.010   MEDIAN ELBO CONVERGED
#> Chain 1: 
#> Chain 1: Drawing a sample of size 1000 from the approximate posterior... 
#> Chain 1: COMPLETED.
```

These modified models can be used to simulate synthetic null data that
help contextualize the effects seen in real data. For example, we can
compare imaginary cohort drawn from the original and the altered models.
Notice that I re-assigned all the treatments. This removes potential
confounding between the treatment and subject level effects – this
effect doesn’t exist on average across the population because the study
was randomized, but we want to remove any associations present in our
finite sample.

``` r

new_assign <- treatments(exper)[sample(nrow(treatments(exper))), , drop = FALSE]
profile <- setup_profile(model, new_assign, new_assign)
m1 <- sample(model, profile = profile, pretreatment = pretreatments(exper))
m2 <- sample(altered, profile = profile, pretreatment = pretreatments(exper))
```

The sampled objects above have the same class as `exper`. We can extract
the real and simulated mediator data to see the treatment effects along
those edges. As expected, the altered model has no systematic difference
between treatment groups. This lends some evidence to the conclusion
that mindfulness does influence the mediators, which was implicit in our
discussion of indirect effects above.

``` r

list(
    `Real` = bind_cols(treatments(exper), mediators(exper), pretreatments(exper)),
    `Full Model` = bind_cols(new_assign, mediators(m1), pretreatments(exper)),
    `Null Model` = bind_cols(new_assign, mediators(m2), pretreatments(exper))
) |>
    bind_rows(.id = "source") |>
    pivot_longer(starts_with("mediator"), names_to = "mediator") |>
    ggplot() +
    geom_boxplot(
        aes(value, reorder(mediator, value, median), fill = treatment)
    ) +
    labs(
        y = "Mediator",
        x = "Mediator Value",
        fill = "Status"
    ) +
    facet_grid(~source)
```

![](mindfulness_files/figure-html/synthetic_mediation_plot-1.png)

Here is the analogous alteration that removes all direct effects. The
$`x`$-axis is on a log scale, and the LNM’s estimated treatment effects
for rare taxa are not practically significant. It’s interesting that
even though the original data don’t show much difference between
treatment groups, the model suggests that there are real effects, even
for the abundant taxa. It’s possible that, in the raw boxplots,
heterogeneity across subjects and mediators masks true effects, and the
LNM is able to detect these effects by appropriately accounting for
sources of heterogeneity.

``` r

altered_direct <- model |>
    nullify("T->Y") |>
    estimate(exper)
```

``` r-output
#> Chain 1: ------------------------------------------------------------
#> Chain 1: EXPERIMENTAL ALGORITHM:
#> Chain 1:   This procedure has not been thoroughly tested and may be unstable
#> Chain 1:   or buggy. The interface is subject to change.
#> Chain 1: ------------------------------------------------------------
#> Chain 1: 
#> Chain 1: 
#> Chain 1: 
#> Chain 1: Gradient evaluation took 0.012078 seconds
#> Chain 1: 1000 transitions using 10 leapfrog steps per transition would take 120.78 seconds.
#> Chain 1: Adjust your expectations accordingly!
#> Chain 1: 
#> Chain 1: 
#> Chain 1: Begin eta adaptation.
#> Chain 1: Iteration:   1 / 250 [  0%]  (Adaptation)
#> Chain 1: Iteration:  50 / 250 [ 20%]  (Adaptation)
#> Chain 1: Iteration: 100 / 250 [ 40%]  (Adaptation)
#> Chain 1: Iteration: 150 / 250 [ 60%]  (Adaptation)
#> Chain 1: Iteration: 200 / 250 [ 80%]  (Adaptation)
#> Chain 1: Success! Found best value [eta = 1] earlier than expected.
#> Chain 1: 
#> Chain 1: Begin stochastic gradient ascent.
#> Chain 1:   iter             ELBO   delta_ELBO_mean   delta_ELBO_med   notes 
#> Chain 1:    100      -286918.019             1.000            1.000
#> Chain 1:    200      -104917.320             1.367            1.735
#> Chain 1:    300       -92595.460             0.956            1.000
#> Chain 1:    400       -88954.112             0.727            1.000
#> Chain 1:    500       -87383.372             0.585            0.133
#> Chain 1:    600       -86258.965             0.490            0.133
#> Chain 1:    700       -85569.685             0.421            0.041
#> Chain 1:    800       -84971.656             0.369            0.041
#> Chain 1:    900       -84708.412             0.329            0.018
#> Chain 1:   1000       -84309.170             0.296            0.018
#> Chain 1:   1100       -84071.410             0.197            0.013
#> Chain 1:   1200       -83880.348             0.023            0.008   MEDIAN ELBO CONVERGED
#> Chain 1: 
#> Chain 1: Drawing a sample of size 1000 from the approximate posterior... 
#> Chain 1: COMPLETED.
```

``` r


altered_indirect <- model |>
    nullify("M->Y") |>
    estimate(exper)
```

``` r-output
#> Chain 1: ------------------------------------------------------------
#> Chain 1: EXPERIMENTAL ALGORITHM:
#> Chain 1:   This procedure has not been thoroughly tested and may be unstable
#> Chain 1:   or buggy. The interface is subject to change.
#> Chain 1: ------------------------------------------------------------
#> Chain 1: 
#> Chain 1: 
#> Chain 1: 
#> Chain 1: Gradient evaluation took 0.009281 seconds
#> Chain 1: 1000 transitions using 10 leapfrog steps per transition would take 92.81 seconds.
#> Chain 1: Adjust your expectations accordingly!
#> Chain 1: 
#> Chain 1: 
#> Chain 1: Begin eta adaptation.
#> Chain 1: Iteration:   1 / 250 [  0%]  (Adaptation)
#> Chain 1: Iteration:  50 / 250 [ 20%]  (Adaptation)
#> Chain 1: Iteration: 100 / 250 [ 40%]  (Adaptation)
#> Chain 1: Iteration: 150 / 250 [ 60%]  (Adaptation)
#> Chain 1: Iteration: 200 / 250 [ 80%]  (Adaptation)
#> Chain 1: Success! Found best value [eta = 1] earlier than expected.
#> Chain 1: 
#> Chain 1: Begin stochastic gradient ascent.
#> Chain 1:   iter             ELBO   delta_ELBO_mean   delta_ELBO_med   notes 
#> Chain 1:    100      -266185.924             1.000            1.000
#> Chain 1:    200      -103322.121             1.288            1.576
#> Chain 1:    300       -90720.935             0.905            1.000
#> Chain 1:    400       -87659.862             0.688            1.000
#> Chain 1:    500       -86393.749             0.553            0.139
#> Chain 1:    600       -85556.774             0.462            0.139
#> Chain 1:    700       -84583.951             0.398            0.035
#> Chain 1:    800       -84086.834             0.349            0.035
#> Chain 1:    900       -83825.808             0.311            0.015
#> Chain 1:   1000       -83560.389             0.280            0.015
#> Chain 1:   1100       -83420.529             0.180            0.012
#> Chain 1:   1200       -83137.414             0.023            0.010   MEDIAN ELBO CONVERGED
#> Chain 1: 
#> Chain 1: Drawing a sample of size 1000 from the approximate posterior... 
#> Chain 1: COMPLETED.
```

``` r


profile <- setup_profile(model, treatments(exper), treatments(exper))
y1 <- sample(model, profile = profile, pretreatment = pretreatments(exper))
y2 <- sample(
    altered_direct,
    profile = profile,
    pretreatment = pretreatments(exper)
)
y3 <- sample(
    altered_indirect,
    profile = profile,
    pretreatment = pretreatments(exper)
)
```

``` r

taxa_order <- normalize(outcomes(exper)) |>
    log() |>
    apply(2, \(x) {
        x[is.infinite(x)] <- NA
        median(x, na.rm = TRUE)
    }) |>
    order()

combined_samples <- list(
    "Original Data" = normalize(outcomes(exper)),
    "Full Model" = normalize(outcomes(y1)),
    "No Direct Effect" = normalize(outcomes(y2)),
    "No Indirect Effect" = normalize(outcomes(y3))
) |>
    bind_rows(.id = "source") |>
    mutate(treatment = rep(treatments(exper)$treatment, 4)) |>
    pivot_longer(colnames(outcomes(exper))) |>
    mutate(name = factor(name, levels = colnames(outcomes(exper))[taxa_order]))

ggplot(combined_samples) +
    geom_boxplot(
        aes(log(value), name, fill = treatment),
        size = 0.4, outlier.size = 0.8, position = "identity",
        alpha = 0.7
    ) +
    labs(x = "log(Relative Abundance)", y = "Genus", fill = "", col = "") +
    facet_grid(~source, scales = "free") +
    theme(panel.border = element_rect(fill = NA))
```

![](mindfulness_files/figure-html/alteration_plot-1.png)

``` r

combined_samples |>
    group_by(name, source, treatment) |>
    summarise(presence = mean(value > 0)) |>
    ggplot() +
    geom_col(
        aes(presence, name, fill = treatment, col = treatment),
        position = "identity", width = 1,
        alpha = 0.7
    ) +
    facet_grid(~source, scales = "free") +
    scale_x_continuous(expand = c(0, 0)) +
    theme(panel.border = element_rect(fill = NA))
```

![](mindfulness_files/figure-html/alteration_presence-1.png)

## Synthetic Null Testing

A standard approach to inference is to apply a bootstrap (this is done
at the end of the vignette). An alternative, which is less common, but
well-suited to high-dimensions is to calibrate variable selection sets
using synthetic null data. For example, this is the intuition behind the
knockoff, Clipper, and mirror statistic algorithms. The general recipe
is:

1.  Simulate synthetic null data from a model/sampling mechanism where
    we know for certain that an effect does not exist.
2.  Use the full model to estimate effects on this synthetic null data.
3.  Define a selection rule so that the fraction of selected synthetic
    null effects is kept below an false discovery rate threshold.

The synthetic null effects essentially serve as negative controls to
calibrate inference.

In `multimedia`, `null_contrast` estimates effects on real and synthetic
null data, while `fdr_summary` ranks and selects features. Each point in
the figure below is the directed effect for a single feature in either
real or synthetic data. We rank features according to their absolute
effect size, and as soon as negative control features enter, we begin
increasing the estimated false discovery rate for the rule that selects
features up to that point.

``` r

contrast <- null_contrast(model, exper, "T->Y", direct_effect)
```

``` r-output
#> Chain 1: ------------------------------------------------------------
#> Chain 1: EXPERIMENTAL ALGORITHM:
#> Chain 1:   This procedure has not been thoroughly tested and may be unstable
#> Chain 1:   or buggy. The interface is subject to change.
#> Chain 1: ------------------------------------------------------------
#> Chain 1: 
#> Chain 1: 
#> Chain 1: 
#> Chain 1: Gradient evaluation took 0.010193 seconds
#> Chain 1: 1000 transitions using 10 leapfrog steps per transition would take 101.93 seconds.
#> Chain 1: Adjust your expectations accordingly!
#> Chain 1: 
#> Chain 1: 
#> Chain 1: Begin eta adaptation.
#> Chain 1: Iteration:   1 / 250 [  0%]  (Adaptation)
#> Chain 1: Iteration:  50 / 250 [ 20%]  (Adaptation)
#> Chain 1: Iteration: 100 / 250 [ 40%]  (Adaptation)
#> Chain 1: Iteration: 150 / 250 [ 60%]  (Adaptation)
#> Chain 1: Iteration: 200 / 250 [ 80%]  (Adaptation)
#> Chain 1: Success! Found best value [eta = 1] earlier than expected.
#> Chain 1: 
#> Chain 1: Begin stochastic gradient ascent.
#> Chain 1:   iter             ELBO   delta_ELBO_mean   delta_ELBO_med   notes 
#> Chain 1:    100      -286918.019             1.000            1.000
#> Chain 1:    200      -104917.320             1.367            1.735
#> Chain 1:    300       -92595.460             0.956            1.000
#> Chain 1:    400       -88954.112             0.727            1.000
#> Chain 1:    500       -87383.372             0.585            0.133
#> Chain 1:    600       -86258.965             0.490            0.133
#> Chain 1:    700       -85569.685             0.421            0.041
#> Chain 1:    800       -84971.656             0.369            0.041
#> Chain 1:    900       -84708.412             0.329            0.018
#> Chain 1:   1000       -84309.170             0.296            0.018
#> Chain 1:   1100       -84071.410             0.197            0.013
#> Chain 1:   1200       -83880.348             0.023            0.008   MEDIAN ELBO CONVERGED
#> Chain 1: 
#> Chain 1: Drawing a sample of size 1000 from the approximate posterior... 
#> Chain 1: COMPLETED.
```

``` r-output
#> Chain 1: ------------------------------------------------------------
#> Chain 1: EXPERIMENTAL ALGORITHM:
#> Chain 1:   This procedure has not been thoroughly tested and may be unstable
#> Chain 1:   or buggy. The interface is subject to change.
#> Chain 1: ------------------------------------------------------------
#> Chain 1: 
#> Chain 1: 
#> Chain 1: 
#> Chain 1: Gradient evaluation took 0.009612 seconds
#> Chain 1: 1000 transitions using 10 leapfrog steps per transition would take 96.12 seconds.
#> Chain 1: Adjust your expectations accordingly!
#> Chain 1: 
#> Chain 1: 
#> Chain 1: Begin eta adaptation.
#> Chain 1: Iteration:   1 / 250 [  0%]  (Adaptation)
#> Chain 1: Iteration:  50 / 250 [ 20%]  (Adaptation)
#> Chain 1: Iteration: 100 / 250 [ 40%]  (Adaptation)
#> Chain 1: Iteration: 150 / 250 [ 60%]  (Adaptation)
#> Chain 1: Iteration: 200 / 250 [ 80%]  (Adaptation)
#> Chain 1: Success! Found best value [eta = 1] earlier than expected.
#> Chain 1: 
#> Chain 1: Begin stochastic gradient ascent.
#> Chain 1:   iter             ELBO   delta_ELBO_mean   delta_ELBO_med   notes 
#> Chain 1:    100      -439725.705             1.000            1.000
#> Chain 1:    200      -126857.022             1.733            2.466
#> Chain 1:    300      -104329.979             1.227            1.000
#> Chain 1:    400       -99809.166             0.932            1.000
#> Chain 1:    500       -97780.733             0.750            0.216
#> Chain 1:    600       -96495.718             0.627            0.216
#> Chain 1:    700       -95812.284             0.538            0.045
#> Chain 1:    800       -95200.539             0.472            0.045
#> Chain 1:    900       -94686.750             0.420            0.021
#> Chain 1:   1000       -94389.363             0.378            0.021
#> Chain 1:   1100       -94016.599             0.279            0.013
#> Chain 1:   1200       -93747.310             0.032            0.007   MEDIAN ELBO CONVERGED
#> Chain 1: 
#> Chain 1: Drawing a sample of size 1000 from the approximate posterior... 
#> Chain 1: COMPLETED.
```

``` r

fdr_direct <- fdr_summary(contrast, "direct_effect") |>
    dplyr::rename(effect = direct_effect)
```

The indirect effect analog is shown below. It seems we have more
evidence for direct than indirect effects. This is consistent with
literature on the difficulty of estimating indirect effects in mediation
analysis.

``` r

contrast <- null_contrast(model, exper, "M->Y", indirect_overall)
```

``` r-output
#> Chain 1: ------------------------------------------------------------
#> Chain 1: EXPERIMENTAL ALGORITHM:
#> Chain 1:   This procedure has not been thoroughly tested and may be unstable
#> Chain 1:   or buggy. The interface is subject to change.
#> Chain 1: ------------------------------------------------------------
#> Chain 1: 
#> Chain 1: 
#> Chain 1: 
#> Chain 1: Gradient evaluation took 0.020016 seconds
#> Chain 1: 1000 transitions using 10 leapfrog steps per transition would take 200.16 seconds.
#> Chain 1: Adjust your expectations accordingly!
#> Chain 1: 
#> Chain 1: 
#> Chain 1: Begin eta adaptation.
#> Chain 1: Iteration:   1 / 250 [  0%]  (Adaptation)
#> Chain 1: Iteration:  50 / 250 [ 20%]  (Adaptation)
#> Chain 1: Iteration: 100 / 250 [ 40%]  (Adaptation)
#> Chain 1: Iteration: 150 / 250 [ 60%]  (Adaptation)
#> Chain 1: Iteration: 200 / 250 [ 80%]  (Adaptation)
#> Chain 1: Success! Found best value [eta = 1] earlier than expected.
#> Chain 1: 
#> Chain 1: Begin stochastic gradient ascent.
#> Chain 1:   iter             ELBO   delta_ELBO_mean   delta_ELBO_med   notes 
#> Chain 1:    100      -266185.924             1.000            1.000
#> Chain 1:    200      -103322.121             1.288            1.576
#> Chain 1:    300       -90720.935             0.905            1.000
#> Chain 1:    400       -87659.862             0.688            1.000
#> Chain 1:    500       -86393.749             0.553            0.139
#> Chain 1:    600       -85556.774             0.462            0.139
#> Chain 1:    700       -84583.951             0.398            0.035
#> Chain 1:    800       -84086.834             0.349            0.035
#> Chain 1:    900       -83825.808             0.311            0.015
#> Chain 1:   1000       -83560.389             0.280            0.015
#> Chain 1:   1100       -83420.529             0.180            0.012
#> Chain 1:   1200       -83137.414             0.023            0.010   MEDIAN ELBO CONVERGED
#> Chain 1: 
#> Chain 1: Drawing a sample of size 1000 from the approximate posterior... 
#> Chain 1: COMPLETED.
```

``` r-output
#> Chain 1: ------------------------------------------------------------
#> Chain 1: EXPERIMENTAL ALGORITHM:
#> Chain 1:   This procedure has not been thoroughly tested and may be unstable
#> Chain 1:   or buggy. The interface is subject to change.
#> Chain 1: ------------------------------------------------------------
#> Chain 1: 
#> Chain 1: 
#> Chain 1: 
#> Chain 1: Gradient evaluation took 0.009929 seconds
#> Chain 1: 1000 transitions using 10 leapfrog steps per transition would take 99.29 seconds.
#> Chain 1: Adjust your expectations accordingly!
#> Chain 1: 
#> Chain 1: 
#> Chain 1: Begin eta adaptation.
#> Chain 1: Iteration:   1 / 250 [  0%]  (Adaptation)
#> Chain 1: Iteration:  50 / 250 [ 20%]  (Adaptation)
#> Chain 1: Iteration: 100 / 250 [ 40%]  (Adaptation)
#> Chain 1: Iteration: 150 / 250 [ 60%]  (Adaptation)
#> Chain 1: Iteration: 200 / 250 [ 80%]  (Adaptation)
#> Chain 1: Success! Found best value [eta = 1] earlier than expected.
#> Chain 1: 
#> Chain 1: Begin stochastic gradient ascent.
#> Chain 1:   iter             ELBO   delta_ELBO_mean   delta_ELBO_med   notes 
#> Chain 1:    100      -496373.802             1.000            1.000
#> Chain 1:    200      -131195.277             1.892            2.783
#> Chain 1:    300      -104738.525             1.345            1.000
#> Chain 1:    400       -99859.600             1.021            1.000
#> Chain 1:    500       -97665.340             0.821            0.253
#> Chain 1:    600       -96350.808             0.687            0.253
#> Chain 1:    700       -95432.222             0.590            0.049
#> Chain 1:    800       -94788.739             0.517            0.049
#> Chain 1:    900       -94509.230             0.460            0.022
#> Chain 1:   1000       -94130.011             0.414            0.022
#> Chain 1:   1100       -93611.883             0.315            0.014
#> Chain 1:   1200       -93544.007             0.037            0.010   MEDIAN ELBO CONVERGED
#> Chain 1: 
#> Chain 1: Drawing a sample of size 1000 from the approximate posterior... 
#> Chain 1: COMPLETED.
```

``` r

fdr_indirect <- fdr_summary(contrast, "indirect_overall") |>
    dplyr::rename(effect = indirect_effect)
```

``` r

fdr_data <- bind_rows(fdr_direct, fdr_indirect, .id = "effect_type") |>
    mutate(effect_type = c("Direct", "Indirect")[as.integer(effect_type)])
ggplot(fdr_data, aes(effect, fdr_hat)) +
    geom_text_repel(
        data = filter(fdr_data, keep),
        aes(label = outcome, col = source),
        size = 3, force = 10, max.overlaps = 10
    ) +
    labs(x = "Effect", y = expression(widehat(FDR)), col = "Data Source") +
    geom_point(aes(col = source, size = keep)) +
    scale_size_discrete("Selected", range = c(.5, 3), guide = "none") +
    scale_y_continuous(limits = c(-0.1, 0.55)) +
    facet_wrap(~effect_type, scales = "free_x") +
    theme(
        axis.text.x = element_text(size = 12),
        axis.text.y = element_text(size = 12),
        strip.text = element_text(size = 14),
        legend.text = element_text(size = 12)
    )
```

![](mindfulness_files/figure-html/contrast_plot-1.png)

``` r

bind_mediation(exper_rela) |>
    select(
        subject, starts_with("mediator"), treatment, Roseburia, Blautia,
        Faecalibacterium
    ) |>
    pivot_longer(starts_with("mediator"), names_to = "mediator") |>
    mutate(mediator = str_remove(mediator, "mediator.")) |>
    pivot_longer(
        Roseburia:Faecalibacterium,
        names_to = "taxon", values_to = "abundance"
    ) |>
    group_by(subject, mediator, treatment, taxon) |>
    summarise(abundance = mean(abundance), value = mean(value)) |>
    ggplot() +
    geom_point(aes(value, abundance, col = treatment)) +
    facet_grid(taxon ~ mediator, scales = "free") +
    labs(y = "Relative Abundance", x = "Mediator Value", col = "") +
    theme(
        axis.title = element_text(size = 14),
        strip.text = element_text(size = 12),
        strip.text.y = element_text(size = 12, angle = 0),
        legend.text = element_text(size = 12),
        panel.border = element_rect(fill = NA)
    )
```

![](mindfulness_files/figure-html/unnamed-chunk-1-1.png)

Here is the analog for indirect pathwise effects. Since these effects
distinguish between individual mediators, we can facet by these
variables.

``` r

contrast <- null_contrast(model, exper, "M->Y", indirect_pathwise)
```

``` r-output
#> Chain 1: ------------------------------------------------------------
#> Chain 1: EXPERIMENTAL ALGORITHM:
#> Chain 1:   This procedure has not been thoroughly tested and may be unstable
#> Chain 1:   or buggy. The interface is subject to change.
#> Chain 1: ------------------------------------------------------------
#> Chain 1: 
#> Chain 1: 
#> Chain 1: 
#> Chain 1: Gradient evaluation took 0.019365 seconds
#> Chain 1: 1000 transitions using 10 leapfrog steps per transition would take 193.65 seconds.
#> Chain 1: Adjust your expectations accordingly!
#> Chain 1: 
#> Chain 1: 
#> Chain 1: Begin eta adaptation.
#> Chain 1: Iteration:   1 / 250 [  0%]  (Adaptation)
#> Chain 1: Iteration:  50 / 250 [ 20%]  (Adaptation)
#> Chain 1: Iteration: 100 / 250 [ 40%]  (Adaptation)
#> Chain 1: Iteration: 150 / 250 [ 60%]  (Adaptation)
#> Chain 1: Iteration: 200 / 250 [ 80%]  (Adaptation)
#> Chain 1: Success! Found best value [eta = 1] earlier than expected.
#> Chain 1: 
#> Chain 1: Begin stochastic gradient ascent.
#> Chain 1:   iter             ELBO   delta_ELBO_mean   delta_ELBO_med   notes 
#> Chain 1:    100      -266185.924             1.000            1.000
#> Chain 1:    200      -103322.121             1.288            1.576
#> Chain 1:    300       -90720.935             0.905            1.000
#> Chain 1:    400       -87659.862             0.688            1.000
#> Chain 1:    500       -86393.749             0.553            0.139
#> Chain 1:    600       -85556.774             0.462            0.139
#> Chain 1:    700       -84583.951             0.398            0.035
#> Chain 1:    800       -84086.834             0.349            0.035
#> Chain 1:    900       -83825.808             0.311            0.015
#> Chain 1:   1000       -83560.389             0.280            0.015
#> Chain 1:   1100       -83420.529             0.180            0.012
#> Chain 1:   1200       -83137.414             0.023            0.010   MEDIAN ELBO CONVERGED
#> Chain 1: 
#> Chain 1: Drawing a sample of size 1000 from the approximate posterior... 
#> Chain 1: COMPLETED.
```

``` r-output
#> Chain 1: ------------------------------------------------------------
#> Chain 1: EXPERIMENTAL ALGORITHM:
#> Chain 1:   This procedure has not been thoroughly tested and may be unstable
#> Chain 1:   or buggy. The interface is subject to change.
#> Chain 1: ------------------------------------------------------------
#> Chain 1: 
#> Chain 1: 
#> Chain 1: 
#> Chain 1: Gradient evaluation took 0.009457 seconds
#> Chain 1: 1000 transitions using 10 leapfrog steps per transition would take 94.57 seconds.
#> Chain 1: Adjust your expectations accordingly!
#> Chain 1: 
#> Chain 1: 
#> Chain 1: Begin eta adaptation.
#> Chain 1: Iteration:   1 / 250 [  0%]  (Adaptation)
#> Chain 1: Iteration:  50 / 250 [ 20%]  (Adaptation)
#> Chain 1: Iteration: 100 / 250 [ 40%]  (Adaptation)
#> Chain 1: Iteration: 150 / 250 [ 60%]  (Adaptation)
#> Chain 1: Iteration: 200 / 250 [ 80%]  (Adaptation)
#> Chain 1: Success! Found best value [eta = 1] earlier than expected.
#> Chain 1: 
#> Chain 1: Begin stochastic gradient ascent.
#> Chain 1:   iter             ELBO   delta_ELBO_mean   delta_ELBO_med   notes 
#> Chain 1:    100      -439252.809             1.000            1.000
#> Chain 1:    200      -127322.964             1.725            2.450
#> Chain 1:    300      -103848.065             1.225            1.000
#> Chain 1:    400       -99206.949             0.931            1.000
#> Chain 1:    500       -96993.330             0.749            0.226
#> Chain 1:    600       -95782.940             0.626            0.226
#> Chain 1:    700       -95048.179             0.538            0.047
#> Chain 1:    800       -94383.243             0.472            0.047
#> Chain 1:    900       -94141.492             0.420            0.023
#> Chain 1:   1000       -93747.040             0.378            0.023
#> Chain 1:   1100       -93336.353             0.278            0.013
#> Chain 1:   1200       -93141.436             0.034            0.008   MEDIAN ELBO CONVERGED
#> Chain 1: 
#> Chain 1: Drawing a sample of size 1000 from the approximate posterior... 
#> Chain 1: COMPLETED.
```

``` r

fdr <- fdr_summary(contrast, "indirect_pathwise")
ggplot(fdr, aes(indirect_effect, fdr_hat)) +
    geom_text_repel(
        data = filter(fdr, keep),
        aes(label = outcome, fill = source), size = 4
    ) +
    labs(x = "Indirect Effect", y = "Estimated False Discovery Rate") +
    geom_point(aes(col = source, size = keep)) +
    scale_size_discrete(range = c(.2, 3)) +
    facet_wrap(~mediator)
```

![](mindfulness_files/figure-html/indirect_pathwise_contrast-1.png)

## Random Forests

The LNM makes relatively strong assumptions on the outcome model: The
effects must enter linearly through a multinomial likelihood. As a
nonparametric alternative, we can fit separate random forest models to
each microbe’s abundance. Since this model doesn’t directly account for
compositions, it will help to transform the response to relative
abundances.

``` r

model <- multimedia(
    exper_rela,
    rf_model(num.trees = 50),
    glmnet_model(lambda = 0.5, alpha = 0)
) |>
    estimate(exper_rela)
```

We can compute direct and indirect effects from the estimated model.

``` r

direct <- direct_effect(model, exper_rela)
direct_sorted <- direct |>
    group_by(outcome, contrast) |>
    summarise(direct_effect = mean(direct_effect)) |>
    arrange(-direct_effect)

indirect_sorted <- indirect_pathwise(model, exper_rela) |>
    group_by(outcome, mediator, contrast) |>
    summarise(indirect_effect = mean(indirect_effect)) |>
    arrange(-abs(indirect_effect))

direct_sorted
```

``` r-output
#> # A tibble: 55 × 3
#> # Groups:   outcome [55]
#>    outcome               contrast            direct_effect
#>                                            
#>  1 Ruminococcus          Control - Treatment      0.00277 
#>  2 Roseburia             Control - Treatment      0.00277 
#>  3 Coprococcus           Control - Treatment      0.00185 
#>  4 Blautia               Control - Treatment      0.00175 
#>  5 Parabacteroides       Control - Treatment      0.00147 
#>  6 Clostridium_XlVa      Control - Treatment      0.000438
#>  7 Phascolarctobacterium Control - Treatment      0.000343
#>  8 Dorea                 Control - Treatment      0.000227
#>  9 Sporobacter           Control - Treatment      0.000181
#> 10 Paraprevotella        Control - Treatment      0.000163
#> # ℹ 45 more rows
```

``` r

indirect_sorted
```

``` r-output
#> # A tibble: 220 × 4
#> # Groups:   outcome, mediator [220]
#>    outcome          mediator                    contrast         indirect_effect
#>                                                             
#>  1 Ruminococcus     mediator.Cold.cereal        Control - Treat…        -0.0130 
#>  2 Blautia          mediator.sleepDistRaw       Control - Treat…         0.00750
#>  3 Faecalibacterium mediator.Fruit..not.juices. Control - Treat…         0.00615
#>  4 Clostridium_IV   mediator.Cold.cereal        Control - Treat…        -0.00499
#>  5 Blautia          mediator.Cold.cereal        Control - Treat…         0.00480
#>  6 Bacteroides      mediator.Cold.cereal        Control - Treat…         0.00452
#>  7 Prevotella       mediator.Cold.cereal        Control - Treat…         0.00445
#>  8 Bacteroides      mediator.fatigueRaw         Control - Treat…        -0.00385
#>  9 Prevotella       mediator.sleepDistRaw       Control - Treat…        -0.00325
#> 10 Prevotella       mediator.Fruit..not.juices. Control - Treat…        -0.00312
#> # ℹ 210 more rows
```

We can visualize some of the features with the largest direct and
indirect effects. Nonlinearity seems to have helped uncover a few
mediator to microbe relationships, for example, the relationships
between sleep disturbance/Ruminococcus2 and cereal/Faecalibacterium.

``` r

plot_mediators(indirect_sorted, exper_rela)
```

![](mindfulness_files/figure-html/rf_mediation_plots-1.png)

## Bootstrap

The bootstrap can help evaluate uncertainty for more complex statistics,
and it’s a good option for our random forest analysis. In each
iteration, we randomly subsample timepoints from the original experiment
and compute a list of estimates, specified by the list `funs` below. The
output concatenates output across all bootstrap iterations.

``` r

funs <- list(direct = direct_effect, indirect = indirect_overall)
# inference <- bootstrap(model, exper_rela, funs, B = 1e3)
inference <- readRDS(url("https://go.wisc.edu/ba3e87"))
```

We can now visualize the bootstrap confidence intervals associated with
the estimated effects. The largest interval corresponds to a 90%
bootstrap confidence interval. The inner interval covers the median +/-
one-third of the bootstrap distribution’s mass. Some associations
certainly seem worth following up on, though more data will be needed
for validation.

Notice that the direct effects seem generally stronger than indirect
effects. Even with a flexible random forest model, it seems that changes
in diet and sleep alone are not enough to explain the changes in
microbiome composition seen in this study. This suggests that mechanisms
related to the gut-brain axis may be at play, lying behind the observed
direct effects.

``` r

p1 <- ggplot(inference$indirect) +
    geom_vline(xintercept = 0) +
    stat_slabinterval(
        aes(indirect_effect, reorder(outcome, indirect_effect, median)),
        .width = c(.66, .95)
    ) +
    labs(
        title = "Indirect Effects", y = "Taxon", x = "Effect (Rel. Abund Scale)"
    )

p2 <- ggplot(inference$direct) +
    geom_vline(xintercept = 0) +
    stat_slabinterval(
        aes(direct_effect, reorder(outcome, direct_effect, median)),
        .width = c(.66, .95)
    ) +
    labs(title = "Direct Effects", y = "Taxon", x = "Effect (Rel. Abund Scale)")

p1 | p2
```

![](mindfulness_files/figure-html/rf_bootstrap_figures-1.png)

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
#> [13] tidyr_1.3.2       tibble_3.3.1      tidyverse_2.0.0   phyloseq_1.56.0  
#> [17] ggrepel_0.9.8     ggdist_3.3.3      ggplot2_4.0.3    
#> 
#> loaded via a namespace (and not attached):
#>   [1] gridExtra_2.3.1             inline_0.3.21              
#>   [3] permute_0.9-10              rlang_1.3.0                
#>   [5] magrittr_2.0.5              ade4_1.7-24                
#>   [7] otel_0.2.0                  matrixStats_1.5.0          
#>   [9] compiler_4.6.0              mgcv_1.9-4                 
#>  [11] loo_2.10.1                  systemfonts_1.3.2          
#>  [13] vctrs_0.7.3                 reshape2_1.4.5             
#>  [15] pkgconfig_2.0.3             shape_1.4.6.1              
#>  [17] crayon_1.5.3                fastmap_1.2.0              
#>  [19] backports_1.5.1             XVector_0.52.0             
#>  [21] labeling_0.4.3              utf8_1.2.6                 
#>  [23] rmarkdown_2.32              tzdb_0.5.0                 
#>  [25] ragg_1.5.2                  xfun_0.60                  
#>  [27] glmnet_5.0                  cachem_1.1.0               
#>  [29] jsonlite_2.0.0              progress_1.2.3             
#>  [31] biomformat_1.40.0           DelayedArray_0.38.2        
#>  [33] prettyunits_1.2.0           cluster_2.1.8.3            
#>  [35] parallel_4.6.0              R6_2.6.1                   
#>  [37] bslib_0.12.0                stringi_1.8.9              
#>  [39] RColorBrewer_1.1-3          StanHeaders_2.39.1         
#>  [41] GenomicRanges_1.64.0        jquerylib_0.1.4            
#>  [43] estimability_2.0.0          Seqinfo_1.2.0              
#>  [45] rstan_2.32.7                SummarizedExperiment_1.42.0
#>  [47] iterators_1.0.14            knitr_1.51                 
#>  [49] IRanges_2.46.0              bayesplot_1.16.0           
#>  [51] timechange_0.4.0            igraph_2.3.3               
#>  [53] Matrix_1.7-6                splines_4.6.0              
#>  [55] abind_1.4-8                 yaml_2.3.12                
#>  [57] vegan_2.7-6                 codetools_0.2-20           
#>  [59] curl_8.0.0                  pkgbuild_1.4.8             
#>  [61] lattice_0.23-1              plyr_1.8.9                 
#>  [63] withr_3.0.3                 Biobase_2.72.0             
#>  [65] bridgesampling_1.2-1        S7_0.2.2                   
#>  [67] posterior_1.7.0             coda_0.19-4.1              
#>  [69] evaluate_1.0.5              desc_1.4.3                 
#>  [71] survival_3.8-11             RcppParallel_6.2.1         
#>  [73] Biostrings_2.80.2           pillar_1.11.1              
#>  [75] MatrixGenerics_1.24.0       tensorA_0.36.2.1           
#>  [77] checkmate_2.3.4             foreach_1.5.2              
#>  [79] stats4_4.6.0                distributional_0.8.1       
#>  [81] generics_0.1.4              hms_1.1.4                  
#>  [83] S4Vectors_0.50.2            rstantools_2.7.1           
#>  [85] scales_1.4.0                xtable_1.8-8               
#>  [87] glue_1.8.1                  emmeans_2.0.4              
#>  [89] tools_4.6.0                 data.table_1.18.6.1        
#>  [91] fs_2.1.0                    mvtnorm_1.4-2              
#>  [93] tidygraph_1.3.1             grid_4.6.0                 
#>  [95] ape_5.8-1                   QuickJSR_1.11.0            
#>  [97] miniLNM_0.1.2               nlme_3.1-171               
#>  [99] formula.tools_1.7.1         patchwork_1.3.2            
#> [101] cli_3.6.6                   textshaping_1.0.5          
#> [103] fansi_1.0.7                 S4Arrays_1.12.0            
#> [105] Brobdingnag_1.2-9           V8_8.2.0                   
#> [107] gtable_0.3.6                sass_0.4.10                
#> [109] digest_0.6.39               operator.tools_1.6.3.1     
#> [111] BiocGenerics_0.58.1         SparseArray_1.12.2         
#> [113] htmlwidgets_1.6.4           farver_2.1.2               
#> [115] multtest_2.68.0             htmltools_0.5.9            
#> [117] pkgdown_2.2.1               lifecycle_1.0.5            
#> [119] MASS_7.3-66
```
