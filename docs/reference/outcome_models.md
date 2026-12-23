# Accessor for Outcome Models

Accessor for Outcome Models

## Usage

``` r
outcome_models(object)
```

## Arguments

- object:

  An object of class multimedia whose outcome model estimates we would
  like to extract.

## Value

A list containing all the fitted outcome models.

## Examples

``` r
data(mindfulness)
exper <- mediation_data(
    mindfulness,
    phyloseq::taxa_names(mindfulness),
    "treatment",
    starts_with("mediator"),
    "subject"
)

m <- multimedia(exper)
outcome_models(m)
#> NULL
```
