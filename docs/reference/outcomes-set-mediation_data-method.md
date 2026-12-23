# Set the Outcomes in a Mediation Data Object

This is an setter method for the outcomes slot in a mediation data
object. It lets you supply a new outcomes data.frame for the object.

## Usage

``` r
# S4 method for class 'mediation_data'
outcomes(object) <- value
```

## Arguments

- object:

  An object of class mediation_data.

- value:

  The new outcome values for the object.

## Value

A version of `object` whose outcomes slot has been replaced.

## Examples

``` r
exper <- demo_joy() |>
    mediation_data("PHQ", "treatment", starts_with("ASV"))
outcomes(exper) <- data.frame(y = 1:10)
exper
#> [Mediation Data] 
#> 10 samples with measurements for, 
#> 1 treatment: treatment 
#> 5 mediators: ASV1, ASV2, ... 
#> 1 outcome: y 
```
