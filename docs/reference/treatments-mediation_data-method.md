# Treatments in a Mediation Data Object

This is an accessor function to the @treatments slot in a mediation data
object. It returns the entire set of observed treatments, in contrast to
treatments() applied to a multimedia object, which only returns the
names of the treatment variables.

## Usage

``` r
# S4 method for class 'mediation_data'
treatments(object)
```

## Arguments

- object:

  An object of class mediation_data.

## Value

A data.frame whose rows are samples and columns different treatments.

## Examples

``` r
exper <- demo_joy() |>
    mediation_data("PHQ", "treatment", starts_with("ASV"))
treatments(exper)
#>     treatment
#> 1   Treatment
#> 2   Treatment
#> 3     Control
#> 4   Treatment
#> 5   Treatment
#> 6     Control
#> 7   Treatment
#> 8     Control
#> 9     Control
#> 10  Treatment
#> 11    Control
#> 12  Treatment
#> 13  Treatment
#> 14  Treatment
#> 15  Treatment
#> 16    Control
#> 17  Treatment
#> 18    Control
#> 19    Control
#> 20    Control
#> 21  Treatment
#> 22    Control
#> 23    Control
#> 24    Control
#> 25  Treatment
#> 26    Control
#> 27  Treatment
#> 28    Control
#> 29  Treatment
#> 30    Control
#> 31  Treatment
#> 32    Control
#> 33    Control
#> 34  Treatment
#> 35  Treatment
#> 36  Treatment
#> 37    Control
#> 38    Control
#> 39  Treatment
#> 40  Treatment
#> 41  Treatment
#> 42  Treatment
#> 43    Control
#> 44  Treatment
#> 45    Control
#> 46  Treatment
#> 47    Control
#> 48  Treatment
#> 49  Treatment
#> 50    Control
#> 51  Treatment
#> 52  Treatment
#> 53  Treatment
#> 54    Control
#> 55  Treatment
#> 56    Control
#> 57  Treatment
#> 58  Treatment
#> 59  Treatment
#> 60  Treatment
#> 61  Treatment
#> 62  Treatment
#> 63    Control
#> 64  Treatment
#> 65    Control
#> 66    Control
#> 67  Treatment
#> 68    Control
#> 69  Treatment
#> 70  Treatment
#> 71    Control
#> 72    Control
#> 73  Treatment
#> 74    Control
#> 75    Control
#> 76    Control
#> 77    Control
#> 78  Treatment
#> 79    Control
#> 80  Treatment
#> 81    Control
#> 82  Treatment
#> 83    Control
#> 84  Treatment
#> 85  Treatment
#> 86  Treatment
#> 87    Control
#> 88    Control
#> 89  Treatment
#> 90    Control
#> 91  Treatment
#> 92    Control
#> 93  Treatment
#> 94  Treatment
#> 95    Control
#> 96    Control
#> 97    Control
#> 98    Control
#> 99  Treatment
#> 100 Treatment
```
