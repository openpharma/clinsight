# App Server

Main server of the Shiny application.

## Usage

``` r
app_server(input, output, session)
```

## Arguments

- input, output, session:

  Internal parameters for `shiny`.

## Details

Prepares the app data and connects all the Shiny modules. Main modules
used in the application are the `common_form` pages
([`mod_common_forms_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_common_forms_server.md)),
`study form` pages
([`mod_study_forms_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_study_forms_server.md)),
the `sidebar`
([`mod_main_sidebar_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_main_sidebar_server.md)),
the `start page`
([`mod_start_page_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_start_page_server.md)),
the `header widgets`
([`mod_header_widgets_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_header_widgets_server.md)),
and the `query page`
([`mod_queries_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_queries_server.md))

## See also

[`app_ui()`](https://openpharma.github.io/clinsight/dev/reference/app_ui.md),
[`run_app()`](https://openpharma.github.io/clinsight/dev/reference/run_app.md)
