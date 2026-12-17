# Study forms - Shiny module UI

Shiny module. Used to display common form data in the dedicated tab.

## Usage

``` r
mod_study_forms_ui(id, form, form_items)
```

## Arguments

- id:

  Character string, used to connect the module UI with the module
  Server.

- form:

  A character string with the name of the form to display.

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

[`mod_study_forms_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_study_forms_server.md)
