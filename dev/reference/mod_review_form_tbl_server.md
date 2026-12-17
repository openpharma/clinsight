# Review forms table - Shiny module Server

Shiny module. Used to handle the logic and presentation of form review
data.

## Usage

``` r
mod_review_form_tbl_server(
  id,
  form,
  form_data,
  form_review_data,
  form_items,
  transformation = NULL,
  show_limits = NULL,
  active_subject,
  show_all,
  enable_text_wrap = reactive(FALSE),
  table_names = NULL,
  title = NULL
)
```

## Arguments

- id:

  Character string, used to connect the module UI with the module
  Server.

- form:

  A character string with the name of the form to display.

- form_data:

  Common reactive value. Used to manage the server data displayed in the
  DataTable.

- form_review_data:

  Common reactive value containing the review data of the form.

- form_items:

  Named character vector with all form_items to display.

- transformation:

  A reactive value. If this is 'none' then the columns `item_value` and
  `item_unit` will be used in the table. Otherwise, `value_standardized`
  and `unit_standardized` will be used.

- show_limits:

  Optional reactive value containing a logical. If the logical inside is
  `TRUE`, laboratory limits will be added to the table shown in the
  module.

- active_subject:

  Reactive value containing the active subject id.

- show_all:

  Common reactive value, a logical indicating whether all records should
  be displayed.

- enable_text_wrap:

  A reactive value, to enable/disable multi-line table rows. Usually
  disabled so that deferred rendering is possible, but can be enabled
  for better viewing experience.

- table_names:

  An optional character vector. If provided, will be used within
  [`datatable_custom()`](https://openpharma.github.io/clinsight/dev/reference/datatable_custom.md),
  to improve the column names in the final interactive tables.

- title:

  An optional character vector. If provided, will be used within
  [`datatable_custom()`](https://openpharma.github.io/clinsight/dev/reference/datatable_custom.md),
  as the title for the table.

## Details

This module handles the logic associated with the form review tables. It
handles all the logic associated with the table check boxes and the
observers needed to keep the browser table in-synch with the server
table.

## See also

[`mod_review_form_tbl_ui()`](https://openpharma.github.io/clinsight/dev/reference/mod_review_form_tbl_ui.md),
[`mod_common_forms_ui()`](https://openpharma.github.io/clinsight/dev/reference/mod_common_forms_ui.md),
[`mod_common_forms_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_common_forms_server.md),
[`mod_study_forms_ui()`](https://openpharma.github.io/clinsight/dev/reference/mod_study_forms_ui.md),
[`mod_study_forms_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_study_forms_server.md)
