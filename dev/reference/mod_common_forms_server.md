# Common forms - Shiny module Server

Shiny module. Used to display common form data in the dedicated tab.

## Usage

``` r
mod_common_forms_server(
  id,
  form,
  form_data,
  form_review_data,
  form_items,
  active_subject,
  id_item = c("subject_id", "event_name", "item_group", "form_repeat", "item_name"),
  table_names = NULL
)
```

## Arguments

- id:

  Character string, used to connect the module UI with the module
  Server.

- form:

  A character string with the name of the form to display.

- form_data:

  A reactive value containing the study data of the respective form.

- form_review_data:

  A reactive value containing the review data of the respective form.

- form_items:

  A named character vector with the names of the expected variables
  defined in the applicable `form`. Used in the UI to create a filter
  with drop-down menu, to select the desired variables in a figure. Used
  in the module Server to make sure that all expected columns are always
  created, even if some variables are implicitly missing (which might
  occur if there are not yet any values available for a specific
  variable). Also, implicitly missing variables might give errors if
  part of the script relies on the variables' presence. See also the
  parameter `expected_columns` in
  [`create_table.default()`](https://openpharma.github.io/clinsight/dev/reference/create_table.default.md).

- active_subject:

  A reactive value containing the active subject ID.

- id_item:

  Character vector containing the column names of the columns that can
  uniquely identify one item/row.

- table_names:

  An optional character vector. If provided, will be used within
  [`datatable_custom()`](https://openpharma.github.io/clinsight/dev/reference/datatable_custom.md),
  to improve the column names in the final interactive tables.

## Details

The module displays tables of common form data in a wide format.
Included common forms are currently: `Adverse events`,
`Medical History`, `Medication`, and `Conc. Procedures`. The applicable
forms can be flexibly changed in the metadata. The tables shown are
overview tables in wide format, similar to the ones in
[`mod_study_forms_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_study_forms_server.md).
When the common form `Adverse events` is selected, the module will show
an additional table with Severe Adverse Events above the table with
Adverse Events. The `common forms` module is used in the main server to
create all applicable common form pages.

## See also

[`mod_common_forms_ui()`](https://openpharma.github.io/clinsight/dev/reference/mod_common_forms_ui.md),
[`mod_timeline_ui()`](https://openpharma.github.io/clinsight/dev/reference/mod_timeline_ui.md),
[`mod_timeline_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_timeline_server.md),
[`mod_review_form_tbl_ui()`](https://openpharma.github.io/clinsight/dev/reference/mod_review_form_tbl_ui.md),
[`mod_review_form_tbl_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_review_form_tbl_server.md)
