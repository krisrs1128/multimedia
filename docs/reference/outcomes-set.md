# Set Outcomes This is an setter method for outcomes in an S4 object, usually of class mediation_data.

Set Outcomes This is an setter method for outcomes in an S4 object,
usually of class mediation_data.

## Usage

``` r
outcomes(object) <- value
```

## Arguments

- object:

  An object whose outcomes slot to modify.

- value:

  The new outcome values to set within object.

## Value

Modifies the outcomes slot of the input object in place.

## Examples

``` r
exper <- demo_joy() |>
    mediation_data("PHQ", "treatment", starts_with("ASV"))
outcomes(exper) <- data.frame(new_PHQ = rnorm(100))
```
