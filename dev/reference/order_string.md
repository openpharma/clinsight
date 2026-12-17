# Order string

Small helper function to define the proper order per individual/site, to
arrange the sites/individuals properly within the application. Arranges
first on all string letters, and then on the numbers.

## Usage

``` r
order_string(string = appdata$`CBC regular`$subject_id)
```

## Arguments

- string:

  Character string to be used.

## Value

An ordered string.

## Examples

``` r
if (FALSE) { # \dontrun{
order_string(rownames(mtcars))
} # }
```
