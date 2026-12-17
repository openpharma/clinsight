# Navigate participants - Shiny module UI

A `shiny` module. Used to show participant information in a
[`bslib::value_box()`](https://rstudio.github.io/bslib/reference/value_box.html).
By clicking on the
[`bslib::value_box()`](https://rstudio.github.io/bslib/reference/value_box.html),
additional participant information will be shown, as well as a selection
menu to select a different subject. Once the subject is changed, the
active `subject_id` will be changed in the application.

## Usage

``` r
mod_navigate_participants_ui(id)
```

## Arguments

- id:

  Character string, used to connect the module UI with the module
  Server.

## See also

[`mod_navigate_participants_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_navigate_participants_server.md)
for the server function.
