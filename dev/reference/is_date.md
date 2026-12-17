# Verify date class

Small helper function to verify whether an object is of class Date or
POSIXct.

## Usage

``` r
is_date(x)
```

## Arguments

- x:

  An atomic object (a vector).

## Value

a logical of length one.

## Examples

``` r
if (FALSE) { # \dontrun{
is_date(as.Date("2023-09-03"))
} # }
```
