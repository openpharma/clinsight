# Remove boxplot outliers

Function to remove boxplot outliers and hover info from a
[`plotly::ggplotly()`](https://rdrr.io/pkg/plotly/man/ggplotly.html)
object. Only boxplot layers will be altered. Works also in faceted
`ggplotly` figures. This is needed since boxplot outliers will cannot be
removed in interactive `plotly` figures due to a bug. See also

## Usage

``` r
remove_boxplot_outliers(fig)
```

## Arguments

- fig:

  A `plotly` object created with
  [`plotly::ggplotly()`](https://rdrr.io/pkg/plotly/man/ggplotly.html).

## Value

The same
[`plotly::ggplotly()`](https://rdrr.io/pkg/plotly/man/ggplotly.html)
object, now with outliers in boxplots deleted.

## Examples

``` r
if (FALSE) { # \dontrun{
library(ggplot2)
library(plotly)
set.seed(2023) # for reproducible jitter
fig <- ggplotly({
  ggplot(iris, aes(factor(1), Petal.Width)) + geom_boxplot(outlier.shape = NA) + 
    geom_jitter(col = "red") + 
    facet_wrap(~Species)
 })
 # Outliers are visible in black in the plotly figure, even though they should not:
fig

#The function `remove_boxplot_outliers()` corrects for this:
remove_boxplot_outliers(ggplotly(fig))
} # }
```
