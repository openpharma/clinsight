# UPSERT to all_review_data

Performs an UPSERT on all_review_data. New records will be appended to
the table. Changed/updated records will be applied to the table based on
the index column constraint.

## Usage

``` r
db_upsert(con, data, key_cols = key_columns)
```

## Arguments

- con:

  A DBI Connection to the SQLite DB

- data:

  A data frame containing the data to UPSERT into all_review_data

- key_cols:

  A character vector specifying which columns define a unique index for
  a row. Defaults to `ClinSight`
  [`key_columns()`](https://openpharma.github.io/clinsight/dev/reference/key_columns.md).

## Value

invisibly returns TRUE. Is run for it's side effects on the DB.
