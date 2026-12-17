# Navigate participants - Shiny module Server

A `shiny` module. Used to show participant information in a
[`bslib::value_box()`](https://rstudio.github.io/bslib/reference/value_box.html).
By clicking on the
[`bslib::value_box()`](https://rstudio.github.io/bslib/reference/value_box.html),
additional participant information will be shown, as well as a selection
menu to select a different subject. Once the subject is changed, the
active `subject_id` will be changed in the application.

## Usage

``` r
mod_navigate_participants_server(id, r, static_overview_data = NULL)
```

## Arguments

- id:

  Character string, used to connect the module UI with the module
  Server.

- r:

  Common `reactiveValues`. Used to access `filtered_tables$General`,
  containing a data frame with general data to be displayed in the
  participant selection modal. In addition, it will be used to access
  the list of `filtered_subjects` (character vector), and the currently
  active `subject_id` (character string). The only parameter that the
  module will change, if requested by the user, is `subject_id`.

- static_overview_data:

  Data frame created with
  [`get_static_overview_data()`](https://openpharma.github.io/clinsight/dev/reference/get_static_overview_data.md).

## See also

[`mod_navigate_participants_ui()`](https://openpharma.github.io/clinsight/dev/reference/mod_navigate_participants_ui.md)
for the UI function
