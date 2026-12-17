# Queries - Shiny module Server

A Shiny module. Used to display all raised queries.

## Usage

``` r
mod_queries_server(id, r, navinfo, all_forms, db_path, table_names)
```

## Arguments

- id:

  Character string, used to connect the module UI with the module
  Server.

- r:

  Common reactive values. Used to access the data frame `query_data`,
  and the reviewers' `user_name`. User name is needed for creating a
  follow-up to an existing query.

- navinfo:

  Common reactive values. Used to send back the request for the change
  in form/subject id back to the server. Contains the character strings
  `active_form`, `active_tab`, and `trigger_page_change`. The module
  will create these variables if they are not yet available in
  `navinfo`.

- all_forms:

  A data frame containing two columns: a column named "form" with all
  the form to navigate through in the correct order, and a column named
  "main_tab", showing the name of the main_tab in which the form can be
  found.

- db_path:

  A character string with the path to the database.

- table_names:

  An optional character vector. If provided, will be used within
  [`datatable_custom()`](https://openpharma.github.io/clinsight/dev/reference/datatable_custom.md),
  to improve the column names in the final interactive tables.

## Details

The module displays all raised queries in a table. Upon clicking on a
query, the query follow-up messages will be shown. In addition, it will
be possible to write a follow-up message. The logic for writing the
follow-up message is extracted in a different module, named
[`mod_query_follow_up_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_query_follow_up_server.md).
New queries are created in the module
[`mod_query_add_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_query_add_server.md).
The button to initiate this module can be found in the main sidebar
[`mod_main_sidebar_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_main_sidebar_server.md).

## See also

[`mod_queries_ui()`](https://openpharma.github.io/clinsight/dev/reference/mod_queries_ui.md),
[`mod_go_to_form_ui()`](https://openpharma.github.io/clinsight/dev/reference/mod_go_to_form_ui.md),
[`mod_go_to_form_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_go_to_form_server.md),
[`mod_query_follow_up_ui()`](https://openpharma.github.io/clinsight/dev/reference/mod_query_follow_up_ui.md),
[`mod_query_follow_up_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_query_follow_up_server.md),
[`mod_query_add_ui()`](https://openpharma.github.io/clinsight/dev/reference/mod_query_add_ui.md),
[`mod_query_add_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_query_add_server.md).
