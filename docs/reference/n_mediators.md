# Number of Mediators in a Multimedia Object

Number of Mediators in a Multimedia Object

## Usage

``` r
n_mediators(object)
```

## Arguments

- object:

  An object of class multimedia.

## Value

An integer specifying the number of mediators.

## Examples

``` r
exper <- demo_joy() |>
    mediation_data("PHQ", "treatment", starts_with("ASV"))
multimedia(exper) |>
    n_mediators()
#> [1] 5
```
