# Accessor for Estimators

Accessor for Estimators

## Usage

``` r
# S4 method for class 'model'
estimator(object)
```

## Arguments

- object:

  An object of class `model`, whose estimator function we want access
  to.

## Value

A fitted version of the input model class.

## Examples

``` r
m <- rf_model()
fit <- estimator(m)(mpg ~ hp + wt, data = mtcars)
```
