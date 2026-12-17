# Count Adverse Events

Simple helper function to count Adverse Events (AEs) and Serious Adverse
Events (SAEs).

## Usage

``` r
count_adverse_events(
  data,
  all_ids = NULL,
  SAE_column_name = "Serious Adverse Event"
)
```

## Arguments

- data:

  A data frame with Adverse Event data. Required columns are the
  clinsight `key_cols` and the column `item_value`.

## Value

A data frame with the columns `subject_id`, `AEs` (number of AEs per
subject), `SAEs` (number of SAEs per subject).
