# Set Treatments This is an setter method for treatments in an S4 object, usually of class mediation_data.

Set Treatments This is an setter method for treatments in an S4 object,
usually of class mediation_data.

## Usage

``` r
treatments(object) <- value
```

## Arguments

- object:

  An object whose treatments slot to modify.

- value:

  The new treatment values to set within object.

## Value

Modifies the treatments slot of the input object in place.

## Examples

``` r
exper <- demo_joy() |>
    mediation_data("PHQ", "treatment", starts_with("ASV"))
treatments(exper) <- data.frame(new_treatment = rnorm(100))
```
