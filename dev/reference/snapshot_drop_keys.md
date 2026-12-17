# Create a snapshot transform that removes JSON keys

Create a snapshot transform that removes JSON keys

## Usage

``` r
snapshot_drop_keys(keys = c("deps", "evals", "jsHooks"))
```

## Arguments

- keys:

  Character vector of key names to remove at any nesting level.

## Value

A function(lines) -\> lines, usable as `transform` in
`app$expect_values()`.
