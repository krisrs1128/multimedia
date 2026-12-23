# Sensitivity Analysis for Overall Indirect Effect

For causal identification, mediation analysis relies on several
untestable assumptions. One important one is that there is no
confounding between the counterfactual mediator and outcome variables.
Even though we can never know whether this exists, we can measure the
sensitivity of our conclusions to the existence/strength of such a
confounder. In this function, we approach this by inducing (unallowable)
correlation between the mediator and outcome model residuals, simulate
forward, and see how the estimated overall indirect effect changes.

## Usage

``` r
sensitivity(
  model,
  exper,
  confound_ix = NULL,
  rho_seq = NULL,
  n_bootstrap = 100,
  progress = TRUE,
  ...
)
```

## Arguments

- model:

  A `multimedia` object containing the fitted models for sensitivity
  analysis. Note that since our approach relies on correlating simulated
  residual error, it is only applicable to models of class
  [`lm_model()`](https://krisrs1128.github.io/multimedia/reference/lm_model.md),
  [`glmnet_model()`](https://krisrs1128.github.io/multimedia/reference/glmnet_model.md)
  and
  [`rf_model()`](https://krisrs1128.github.io/multimedia/reference/rf_model.md).

- exper:

  The original `mediation_data` class object used to fit `model`. These
  observations will be resampled to support bootstrap confidence
  interval construction of the sensitivity curve.

- confound_ix:

  A data.frame specifying which mediator/outcome should be allowed to be
  correlated. Should have two columns: 'mediator' and 'outcome'
  specifying which pairs of mediators and outcomes should be correlated.
  Defaults to NULL, which creates a data.frame with no rows (and so
  enforcing independence between mediators and outcomes)

- rho_seq:

  We will evaluate correlations Cor(e', e) between mediation and outcome
  model errors ranging along this grid. Defaults to NULL, which
  internally sets the sequence to rho = (-0.9, -0.7 ..., 0.7, 0.9).

- n_bootstrap:

  The number of bootstrap resamples used to build confidence bands
  around the sensitivity curves. Defaults to 100.

- progress:

  A logical indicating whether to show a progress bar.

- ...:

  Additional keyword arguments passed to `indirect_overall`.

## Value

A `data.frame` giving the outputs of `indirect_overall` across many
values of the correlation rho.

## Examples

``` r
xy_data <- demo_spline()
exper <- mediation_data(
    xy_data, starts_with("outcome"), "treatment", "mediator"
)
model <- multimedia(
    exper,
    outcome_estimator = glmnet_model(lambda = 1e-2)
) |>
    estimate(exper)
rho_seq <- c(-0.2, 0, 0.2)
confound_ix <- expand.grid(mediator = 1, outcome = 1:2)
sensitivity(model, exper, confound_ix, rho_seq, n_bootstrap = 2)
#> # A tibble: 12 × 6
#> # Groups:   outcome, direct_setting, contrast [4]
#>      rho outcome  direct_setting contrast indirect_effect indirect_effect_stan…¹
#>    <dbl> <chr>    <fct>          <chr>              <dbl>                  <dbl>
#>  1  -0.2 outcome… 0              0 - 1              0.284                0.00175
#>  2   0   outcome… 0              0 - 1              0.249                0.0406 
#>  3   0.2 outcome… 0              0 - 1              0.252                0.0222 
#>  4  -0.2 outcome… 1              0 - 1              0.284                0.00175
#>  5   0   outcome… 1              0 - 1              0.249                0.0406 
#>  6   0.2 outcome… 1              0 - 1              0.252                0.0222 
#>  7  -0.2 outcome… 0              0 - 1             -0.223                0.00986
#>  8   0   outcome… 0              0 - 1             -0.222                0.0135 
#>  9   0.2 outcome… 0              0 - 1             -0.235                0.0111 
#> 10  -0.2 outcome… 1              0 - 1             -0.223                0.00986
#> 11   0   outcome… 1              0 - 1             -0.222                0.0135 
#> 12   0.2 outcome… 1              0 - 1             -0.235                0.0111 
#> # ℹ abbreviated name: ¹​indirect_effect_standard_error
```
