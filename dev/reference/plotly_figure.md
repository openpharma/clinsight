# Plotly figure

Makes a ggplot2 figure interactive using plotly

## Usage

``` r
plotly_figure(data, fig = "timeseries_fig", height = NULL, ...)
```

## Arguments

- data:

  Data frame to use.

- fig:

  A character vector with the figure function to use.

- height:

  Height of the plot.

- ...:

  Other variables, passed onto the figure functions that are called to
  create the plots.

## See also

[`fig_timeseries()`](https://openpharma.github.io/clinsight/dev/reference/fig_timeseries.md),
[`fig_boxplots()`](https://openpharma.github.io/clinsight/dev/reference/fig_boxplots.md)
