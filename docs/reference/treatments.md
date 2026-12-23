# Access Treatments

This is an getter method for treatments in an S4 object, usually of
class mediation_data.

## Usage

``` r
treatments(object)
```

## Arguments

- object:

  An object whose treatments slot to modify.

## Value

The output depends on the S4 class of the input object. If it is a
multimedia model object, it will return a character vector of the
outcome variable names. Otherwise it returns the outcome data.

## Examples

``` r
exper <- demo_joy() |>
    mediation_data("PHQ", "treatment", starts_with("ASV"))
treatments(exper)
#>     treatment
#> 1     Control
#> 2   Treatment
#> 3   Treatment
#> 4     Control
#> 5     Control
#> 6     Control
#> 7     Control
#> 8   Treatment
#> 9     Control
#> 10    Control
#> 11    Control
#> 12    Control
#> 13    Control
#> 14    Control
#> 15  Treatment
#> 16    Control
#> 17  Treatment
#> 18  Treatment
#> 19    Control
#> 20    Control
#> 21    Control
#> 22  Treatment
#> 23  Treatment
#> 24    Control
#> 25  Treatment
#> 26  Treatment
#> 27  Treatment
#> 28  Treatment
#> 29  Treatment
#> 30    Control
#> 31  Treatment
#> 32    Control
#> 33    Control
#> 34    Control
#> 35    Control
#> 36  Treatment
#> 37  Treatment
#> 38  Treatment
#> 39  Treatment
#> 40    Control
#> 41    Control
#> 42  Treatment
#> 43    Control
#> 44  Treatment
#> 45    Control
#> 46    Control
#> 47    Control
#> 48  Treatment
#> 49    Control
#> 50  Treatment
#> 51  Treatment
#> 52    Control
#> 53  Treatment
#> 54  Treatment
#> 55  Treatment
#> 56    Control
#> 57  Treatment
#> 58  Treatment
#> 59    Control
#> 60    Control
#> 61    Control
#> 62  Treatment
#> 63  Treatment
#> 64    Control
#> 65    Control
#> 66  Treatment
#> 67  Treatment
#> 68  Treatment
#> 69  Treatment
#> 70    Control
#> 71  Treatment
#> 72  Treatment
#> 73  Treatment
#> 74  Treatment
#> 75    Control
#> 76  Treatment
#> 77    Control
#> 78    Control
#> 79  Treatment
#> 80    Control
#> 81    Control
#> 82  Treatment
#> 83  Treatment
#> 84    Control
#> 85    Control
#> 86    Control
#> 87    Control
#> 88  Treatment
#> 89  Treatment
#> 90    Control
#> 91  Treatment
#> 92    Control
#> 93  Treatment
#> 94    Control
#> 95  Treatment
#> 96    Control
#> 97    Control
#> 98    Control
#> 99  Treatment
#> 100   Control
```
