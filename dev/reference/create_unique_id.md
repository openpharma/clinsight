# Create Unique ID

Creates a unique Identifier. Adapted from `crosstalk:::createUniqueId()`
since it is not an exported function. This id needs to be refreshed at
certain times to ensure that the crosstalk widgets stay connected (see
also
[here](https://github.com/rstudio/crosstalk/issues/132#issue-1393291183)).

## Usage

``` r
create_unique_id(bytes = 5)
```

## Arguments

- bytes:

  An integer. Controls the size of the unique id.

## Value

A unique character vector.

## Examples

``` r
if (FALSE) { # \dontrun{
create_unique_id(5)
} # }
```
