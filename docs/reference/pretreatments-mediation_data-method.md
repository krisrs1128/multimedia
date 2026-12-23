# Pretreatments in a Mediation Data Object

This is an accessor function to the @pretreatments slot in a mediation
data object. It returns the entire set of observed pretreatments, in
contrast to pretreatments() applied to a multimedia object, which only
returns the names of the pretreatment variables.

## Usage

``` r
# S4 method for class 'mediation_data'
pretreatments(object)
```

## Arguments

- object:

  An object of class mediation_data.

## Value

A data.frame whose rows are samples and columns different pretreatments.

## Examples

``` r
exper <- demo_joy() |>
    mediation_data("PHQ", "treatment", starts_with("ASV"))
pretreatments(exper)
#> NULL
```
