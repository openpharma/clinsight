# Adjust column names

Small helper function to adjust column names in a data frame. Can be
used in a `magrittr` or native `R` pipe.

## Usage

``` r
adjust_colnames(data, pattern, replacement = "")
```

## Arguments

- data:

  A data frame

- pattern:

  Pattern to search for in the names.

- replacement:

  Replacement for the pattern. Default to empty (thus, removing the
  pattern from the data frame names).

## Value

A data frame with adjusted column names.

## Details

Used in the application in the
[`create_table()`](https://openpharma.github.io/clinsight/dev/reference/create_table.md)
form-specific S3 methods to remove common prefixes for better table
layout. For example, the prefix "AE" in front of all column names of the
Adverse event table can be removed with this function.

## Examples

``` r
if (FALSE) { # \dontrun{
adjust_colnames(head(iris), "^Sepal", "Flower")
} # }
```
