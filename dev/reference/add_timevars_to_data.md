# Add time vars to raw data

Add time vars to raw data

## Usage

``` r
add_timevars_to_data(data, events)
```

## Arguments

- data:

  A data frame

- events:

  A data frame with events. Expected to be cleaned with the function
  [`clean_event_metadata()`](https://openpharma.github.io/clinsight/dev/reference/clean_event_metadata.md).

## Value

A data frame, with derivative time and event variables, needed for
ClinSight to function properly.

## See also

[`clean_event_metadata()`](https://openpharma.github.io/clinsight/dev/reference/clean_event_metadata.md)
