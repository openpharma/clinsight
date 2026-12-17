# Get available data

Creates a data frame containing info about available data per
individual, such as visits, adverse events, etc. Will be used in module
[`mod_queries_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_queries_server.md),
to select available items to create a query for per individual and per
form. Required columns are the ones distinctively identifying an item.
For now that are site_code, event_name, subject_id, event_label,
item_group, item_name.

## Usage

``` r
get_available_data(data, form_repeat_name = "N")
```

## Arguments

- data:

  list of data frames to be used. Will be used for extracting the
  variables of interest from the study-specific forms.

- form_repeat_name:

  A character string with the name of the `form_repeat` variable. This
  variable (with this name) will be added to the item name if duplicate
  names exist for each participant.

## Value

A data frame with available data points per form.
