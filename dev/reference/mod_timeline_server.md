# Interactive timeline - Shiny module Server

A shiny module. Creates an interactive timeline. Used to provide a quick
overview of adverse events, severe adverse events, and study activities
such as Investigational Product administration. Helpful to judge whether
for example an event is related to an Investigational Product.

## Usage

``` r
mod_timeline_server(id, form_review_data, timeline_data, active_subject)
```

## Arguments

- id:

  Character string, used to connect the module UI with the module
  Server.

- form_review_data:

  A reactive value containing the review data of the respective form.

- timeline_data:

  A reactive with a data frame containing the timeline data. Used to
  create the timeline figure. Created with
  [`get_timeline_data()`](https://openpharma.github.io/clinsight/dev/reference/get_timeline_data.md).

- active_subject:

  A reactive value containing the active subject ID.

## See also

[`mod_timeline_ui()`](https://openpharma.github.io/clinsight/dev/reference/mod_timeline_ui.md),
[`mod_header_widgets_ui()`](https://openpharma.github.io/clinsight/dev/reference/mod_header_widgets_ui.md),
[`mod_header_widgets_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_header_widgets_server.md)
