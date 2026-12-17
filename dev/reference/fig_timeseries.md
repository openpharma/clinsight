# time series figure

Creates a ggplot2 faceted time series line plot. Can be called within
[`plotly_figure()`](https://openpharma.github.io/clinsight/dev/reference/plotly_figure.md)
to create an interactive figure.

## Usage

``` r
fig_timeseries(
  data,
  xval = "day",
  id = "subject_id",
  id_to_highlight,
  color_fill = "significance",
  point_size = "reviewed",
  label = "text_label",
  show_all_participants = TRUE,
  show_all_hover_labels = FALSE,
  yval = "item_value",
  use_unscaled_limits = FALSE
)
```

## Arguments

- data:

  A data frame containing the data of interest.

- xval:

  x-value to be used.

- id:

  Character string. Column containing the unique Patient IDs.

- id_to_highlight:

  Character vector. Unique Patient ID. Connects the lines in the time
  series.

- color_fill:

  Character vector. Column name of the variable to be used for filling
  color in the figure.

- point_size:

  character vector. Column in the data frame that controls the point
  size in the figure.

- label:

  Character vector. Label to be used for each data point. Will only be
  visible if the ggplot object is converted to an interactive plot using
  [`plotly::ggplotly()`](https://rdrr.io/pkg/plotly/man/ggplotly.html).
  See
  [`plotly_figure()`](https://openpharma.github.io/clinsight/dev/reference/plotly_figure.md)

- show_all_participants:

  Logical to toggle background patterns.

- show_all_hover_labels:

  Logical to toggle hover labels.

- yval:

  Character vector with the column name with the values. Must be
  numeric.

- use_unscaled_limits:

  If TRUE, limits provided in the data frame will be used. This
  parameter will be ignored if scaled is set to `TRUE`.

## Value

A faceted ggplot2 time series figure.

## See also

[`plotly_figure()`](https://openpharma.github.io/clinsight/dev/reference/plotly_figure.md)

## Examples

``` r
if (FALSE) { # \dontrun{
set.seed(2025)
mock_data <- lapply(paste0("Subject", 1:10) , \(x){
  data.frame(
    subject_id = x,
    day = sample(1:25, 10),
    item_name = sample(c("item1", "item2"), 10, replace = TRUE),
    item_value = runif(10, 0 , 50),
    significance = sample(
      c("limits unknown", "out of limits, clinically significant",
        "out of limits, clinically insignificant"),
      10,
      replace = TRUE
    ),
    text_label = "test text",
    reviewed = sample(c("Yes", "No"), replace = TRUE)
  )
}) |>
  dplyr::bind_rows()
fig_timeseries(mock_data, id_to_highlight = "Subject10")
} # }
```
