# Accessor for Outcome Models

Accessor for Outcome Models

## Usage

``` r
mediation_models(object)
```

## Arguments

- object:

  An object of class multimedia whose outcome model estimates we would
  like to extract.

## Value

A list containing all the fitted mediation models.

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
mediation_models(m)
#> NULL
```
