# Get form table

Get form table

## Usage

``` r
get_form_table(
  form_data,
  form_review_data,
  form,
  form_items,
  transformation = "none",
  show_limits = FALSE,
  active_subject,
  pending_form_review_status = NULL,
  is_SAE = NULL,
  key_cols = key_columns
)
```

## Arguments

- form_data:

  A data frame with the study data of the respective form.

- form_review_data:

  A data frame with he review data of the form.

- form:

  A character string with the name of the form.

- form_items:

  Named character vector with all form_items to display.

- transformation:

  A character value. If this is 'none' then the columns `item_value` and
  `item_unit` will be used in the table. Otherwise, `value_standardized`
  and `unit_standardized` will be used.

- show_limits:

  Logical, indicating whether laboratory limits will be added to the
  table.

- active_subject:

  A character string with the active subject id.

- pending_form_review_status:

  A logical, indicating whether all items of the entire form for the
  active subject id are reviewed. Note that the logical can have three
  statuses, namely TRUE (=reviewed), FALSE (=not reviewed), and
  indeterminate (=partially reviewed).

- is_SAE:

  A logical, indicating whether the form is a SAE form. If TRUE, will
  make some adjustments to the columns to display.

- key_cols:

  Columns that identify a unique row in the data. Defaults to
  `ClinSight`
  [`key_columns()`](https://openpharma.github.io/clinsight/dev/reference/key_columns.md).
