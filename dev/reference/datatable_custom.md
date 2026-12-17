# Custom interactive datatable

Small wrapper around
[`DT::datatable()`](https://rdrr.io/pkg/DT/man/datatable.html). Will be
used to create tables in a consistent style.

## Usage

``` r
datatable_custom(
  data,
  rename_vars = NULL,
  title = NULL,
  selection = "single",
  extensions = c("Scroller", "ColReorder"),
  dom = "fti",
  options = list(),
  allow_listing_download = NULL,
  export_label = NULL,
  escape = TRUE,
  enable_text_wrap = FALSE,
  ...
)
```

## Arguments

- data:

  A data frame to use within the application.

- rename_vars:

  An optional named character vector. If provided, it will rename any
  column names found in this vector to the provided name.

- title:

  Optional. Character string with the title of the table.

- selection:

  See [`DT::datatable()`](https://rdrr.io/pkg/DT/man/datatable.html).
  Default set to 'single'.

- extensions:

  See [`DT::datatable()`](https://rdrr.io/pkg/DT/man/datatable.html).
  Default set to 'Scroller'.

- dom:

  See <https://datatables.net/reference/option/dom>. A div element will
  be inserted before the table for the table title. Default set to 'fti'
  resulting in 'f\<"header h5"\>ti'.

- options:

  See [`DT::datatable()`](https://rdrr.io/pkg/DT/man/datatable.html).
  Must be a list.

  - Modifiable defaults:

    - `scrollY = '400px'`

    - `scrollX = TRUE`

    - `scroller = TRUE`

    - `deferREnder = TRUE`

    - `scrollResize = TRUE`

    - `scrollCollapse = TRUE`

    - `colReorder = TRUE`

  - Non-modifiable defaults:

    - `dom`: Defined by the `dom` parameter.

    - `initComplete`: Defaults to a function to insert table title into
      dataTable container.

- allow_listing_download:

  Logical, whether to allow the user to download the table as an Excel
  file. Defaults to the `allow_listing_download` configuration option in
  `golem-config.yml`, but can be overwritten here if needed.

- export_label:

  Character string with the table export label. Only used for
  downloadable tables (if `allow_listing_download` is `TRUE`).

- escape:

  Whether to escape HTML entities in the table. See
  [`DT::datatable()`](https://rdrr.io/pkg/DT/man/datatable.html).

- enable_text_wrap:

  Logical, whether to enable text wrapping in the table. If TRUE,
  pagination will be used and `deferRender` disabled.

- ...:

  Other optional arguments that will be passed to
  [`DT::datatable()`](https://rdrr.io/pkg/DT/man/datatable.html).

## Value

A [`DT::datatable`](https://rdrr.io/pkg/DT/man/datatable.html) object.

## Examples

``` r
if (FALSE) { # \dontrun{
datatable_custom(mtcars)
} # }
```
