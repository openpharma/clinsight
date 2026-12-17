# Get form-level data.

Internal function to clean form-level data and return a data frame with
all forms that should be specified, and include form-level data for all
of them. Will also set default values (as defined in the package) if the
value is not set and/or is missing.

## Usage

``` r
get_form_level_data(data, all_forms, form_column = "item_group")
```

## Arguments

- data:

  A data frame with form-level data. Should at least contain the
  `form_column`.

- all_forms:

  A character vector containing the names of all forms for which
  form-level data should be specified.

- form_column:

  Character string with the column in which the form names are stored in
  `data`.

## Value

A cleaned data frame with form-level data.
