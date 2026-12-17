# Start page - Shiny module UI

A Shiny module. Start page of the main application.

## Usage

``` r
mod_start_page_ui(id)
```

## Arguments

- id:

  Character string, used to connect the module UI with the module
  Server.

## Details

The start page contains navigation buttons and a table that shows one
row per patient. The table shows general study information such as study
status (active or inactive participant), main diagnosis, age, sex,
number of conducted study visits, and the patient's data status (new
data, updated data, or old data). In addition, in the module there are
two navigation options. First, the user can navigate to the selected
patient directly. Secondly, the user can indirectly call the module
[`mod_navigate_review_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_navigate_review_server.md)
to open a modal in which all the forms are shown that need review of the
selected patient. navigate to patient that is currently highlighted.
highlighted to a participant study and options to navigate directly to
the selected forms/patients n the overview tables.

## See also

[`mod_start_page_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_start_page_server.md)
