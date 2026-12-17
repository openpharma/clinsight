# Rename raw data

Helper function to rename raw data

## Usage

``` r
rename_raw_data(data, column_names = metadata$column_names)
```

## Arguments

- data:

  A data frame with raw study data.

- column_names:

  A data frame with column names. Should have at least the columns
  `name_raw`, containing the current column names, and `name_new`,
  containing the new column names. `name_new` should contain all names
  that are required for ClinSight to function properly
  (`required_col_names`).

## Value

A data frame
