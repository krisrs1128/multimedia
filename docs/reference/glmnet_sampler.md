# Sample from a 'Glmnet' Package Model

This assumes a continuous response, so that the out-of-sample MSE can be
used to estimate the outcome variability sigma.

## Usage

``` r
glmnet_sampler(fits, newdata = NULL, indices = NULL, lambda_ix = 1, ...)
```

## Arguments

- fits:

  The fitted 'glmnet' package model model from which to draw samples.

- newdata:

  A data.frame containing new inputs from which to sample responses. If
  NULL, defaults to the data used to estimate fit.

- indices:

  The coordinates of the response from which to draw samples.

- lambda_ix:

  A regularization strength parameter used to maintain consistency with
  estimation. Not used during sampling.

- ...:

  Additional parameters to pass to predict.glmnet

## Value

y_star A data.frame of samples y associated with the new inputs.

## Examples

``` r
m <- glmnet_model()
fit <- estimator(m)(mpg ~ hp + wt, data = mtcars)
glmnet_sampler(fit, mtcars)
#> # A tibble: 32 × 1
#>      mpg
#>    <dbl>
#>  1  21.9
#>  2  14.6
#>  3  26.0
#>  4  20.0
#>  5  23.1
#>  6  18.2
#>  7  17.3
#>  8  22.2
#>  9  21.3
#> 10  20.3
#> # ℹ 22 more rows

plm <- parallelize(glmnetUtils::glmnet)
fit <- plm(mpg + disp ~ hp + wt, data = mtcars)
glmnet_sampler(fit, mtcars)
#> # A tibble: 32 × 2
#>      mpg  disp
#>    <dbl> <dbl>
#>  1  36.3  64.1
#>  2  25.1 257. 
#>  3  18.3 387. 
#>  4  20.2 259. 
#>  5  18.5 301. 
#>  6  32.6 273. 
#>  7  18.3 174. 
#>  8  18.8 214. 
#>  9  15.1 283. 
#> 10  22.8 229. 
#> # ℹ 22 more rows
```
