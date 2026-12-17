# Merge event data from study data with metadata

Collects all available events. Defines the correct order of events, and
creates event labels if needed.

## Usage

``` r
add_events_to_data(data, events)
```

## Arguments

- data:

  A data frame with study data. Should contain columns `event_id` and
  `vis_num` column.

- events:

  A data frame with events metadata, created with
  [`get_metadata()`](https://openpharma.github.io/clinsight/dev/reference/get_metadata.md).

## Value

A data frame with clean event data, with event_label column as a factor
with correct event_label levels.
