# Pretty Printing

Helper function for printing ANSI in Rmarkdown output. Use this at the
start of your Rmarkdown files to include colors in the printed object
names in the final compiled output.

## Usage

``` r
ansi_aware_handler(x, options)
```

## Arguments

- x:

  A character vector potentially including ANSI.

- options:

  Unused placeholder argument.

## Value

A string with HTML reformatted to ensure colors appear in printed code
blocks in rmarkdown output.

## Details

Taken from the post at

https://blog.djnavarro.net/posts/2021-04-18_pretty-little-clis/

## Examples

``` r
knitr::knit_hooks$set(output = ansi_aware_handler)
options(crayon.enabled = TRUE)
```
