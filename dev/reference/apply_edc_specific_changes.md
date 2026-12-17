# Apply EDC-specific suffix fixes

These changes are study/EDC-specific and part of the legacy code for
ClinSight.

## Usage

``` r
apply_edc_specific_changes(
  data,
  expected_columns = c("LBORNR_Lower", "LBORNR_Upper", "LBORRESU", "LBORRESUOTH",
    "LBCLSIG", "LBREASND")
)
```

## Arguments

- data:

  A data frame

- expected_columns:

  A character vector with the columns that should be expected in the
  data frame. If missing, these columns will be added with missing data
  (thus, will be made explicitly missing).

## Value

A data frame.
