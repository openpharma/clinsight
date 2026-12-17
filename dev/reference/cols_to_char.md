# Convert non-numeric columns to character

Convert non-numeric columns to character

## Usage

``` r
cols_to_char(data)
```

## Arguments

- data:

  A data frame with columns that need to be converted.

## Value

A data frame with all non-numeric columns converted to character.

## Examples

``` r
if (FALSE) { # \dontrun{
df <- cols_to_char(iris)
class(df$Species)
} # }
```
