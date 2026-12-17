# Navigate review tables - Shiny module UI

A shiny Module.

## Usage

``` r
mod_navigate_review_ui(id)
```

## Arguments

- id:

  Character string, used to connect the module UI with the module
  Server.

## Details

The module will be called from the main server and will open a modal
with two tables: a table with forms that need to be reviewed and a table
with queries that are raised. There is a switch in the modal, which can
toggle the tables to only show data of the currently active and selected
participant, or to show data of all the participants that need to be
reviewed. There is a button to navigate to the form of a selected data
frame. Once clicked, this will activate the module
[`mod_go_to_form_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_go_to_form_server.md),
which is a low-level helper module to change the active participant and
active review form to the one in the selected table row.

## See also

[`mod_navigate_review_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_navigate_review_server.md)
