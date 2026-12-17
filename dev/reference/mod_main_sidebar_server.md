# App sidebar - Shiny module Server

A shiny module. Used to create the sidebar in the main application.

## Usage

``` r
mod_main_sidebar_server(
  id,
  r,
  navinfo,
  app_data,
  app_vars,
  db_path,
  forms_to_review,
  available_data
)
```

## Arguments

- id:

  Character string, used to connect the module UI with the module
  Server.

- r:

  Common reactivevalues. Will be passed on to
  [`mod_query_add_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_query_add_server.md).

- navinfo:

  Reactive values created with
  [`shiny::reactiveValues()`](https://rdrr.io/pkg/shiny/man/reactiveValues.html).
  Used to send back information about the page change to the server,
  when clicking on the adverse event box. Required for
  [`mod_navigate_forms_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_navigate_forms_server.md).
  Furthermore, it contains the currently active form
  (`navinfo$active_form`), needed for
  [`mod_review_forms_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_review_forms_server.md)
  and
  [`mod_query_add_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_query_add_server.md),
  and the currently active tab (`navinfo$active_tab`), needed for
  [`mod_review_forms_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_review_forms_server.md).
  These are reactive values containing a character vector with the
  currently active tab or form. `navinfo$active_tab` is also used to
  only show review controls when a the tab is either common events or
  study data. Other active tab values are, for example, `Start` (start
  page), or `Queries`.

- app_data:

  List of data frames. Contains the application data, with data of each
  form stored in a data frame. Required to set the review configuration
  in
  [`mod_review_config_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_review_config_server.md).

- app_vars:

  A list with common variables found in the data and metadata. Required
  to set the review configuration in
  [`mod_review_config_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_review_config_server.md).

- db_path:

  Character vector with the path to the app database. Required in
  [`mod_query_add_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_query_add_server.md).

- forms_to_review:

  A reactive value containing a character vector with the forms that
  need review of the active participant.

- available_data:

  A data frame containing all available data, usually created with the
  function
  [`get_available_data()`](https://openpharma.github.io/clinsight/dev/reference/get_available_data.md).
  The data frame will be passed on to the module
  [`mod_query_add_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_query_add_server.md),
  which requires this data frame and is embedded in
  `mod_main_sidebar_server()`.

## Details

This sidebar contains the main controls for the application. In the
sidebar, a panel is available which allows the user to apply a review to
the active form and patient (forms can be marked as reviewed, a comment
can be added, and the review can be saved. In addition, it contains
buttons to navigate to the next/previous forms and to add a query to the
active form.

## See also

[`mod_main_sidebar_ui()`](https://openpharma.github.io/clinsight/dev/reference/mod_main_sidebar_ui.md),
[`mod_query_add_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_query_add_server.md)
