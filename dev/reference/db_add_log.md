# Add Logging Table

Both creates the logging table and the trigger to update it for
all_review_data.

## Usage

``` r
db_add_log(con, key_cols = c("id", key_columns))
```

## Arguments

- con:

  A DBI Connection to the SQLite DB

- key_cols:

  An optional character vector specifying which columns should not be
  updated in a table. If unset, defaults to 'id' and the package-defined
  [`key_columns()`](https://openpharma.github.io/clinsight/dev/reference/key_columns.md).
