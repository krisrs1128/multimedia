# Sample from a Random Forest Model

This assumes a continuous response, so that the out-of-sample MSE can be
used to estimate the outcome variability \\\sigma\\.

## Usage

``` r
rf_sampler(fits, newdata = NULL, indices = NULL, ...)
```

## Arguments

- fits:

  The fitted RF model from which to draw samples.

- newdata:

  A data.frame containing new inputs from which to sample responses. If
  NULL, defaults to the data used to estimate fit.

- indices:

  The coordinates of the response from which to draw samples.

- ...:

  Additional parameters passed to rf_model's predict method.

## Value

y_star A data.frame of samples y associated with the new inputs.

## Examples

``` r
m <- rf_model()
fit <- estimator(m)(mpg ~ hp + wt, data = mtcars)
rf_sampler(fit, mtcars)
#> # A tibble: 32 × 1
#>      mpg
#>    <dbl>
#>  1  21.9
#>  2  21.5
#>  3  27.0
#>  4  22.5
#>  5  18.7
#>  6  19.0
#>  7  13.9
#>  8  24.8
#>  9  18.3
#> 10  19.6
#> # ℹ 22 more rows

prf <- parallelize(ranger::ranger)
fit <- prf(mpg + disp ~ hp + wt, data = mtcars)
rf_sampler(fit, mtcars)
#> # A tibble: 32 × 2
#>      mpg  disp
#>    <dbl> <dbl>
#>  1  23.3 112. 
#>  2  22.6  69.6
#>  3  23.3 103. 
#>  4  21.2 213. 
#>  5  19.6 391. 
#>  6  17.0 257. 
#>  7  13.4 369. 
#>  8  26.9 168. 
#>  9  22.4 248. 
#> 10  14.7 191. 
#> # ℹ 22 more rows
```
