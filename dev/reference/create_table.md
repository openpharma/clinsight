# Create table

Creates a wide form data table based on custom S3 classes.

## Usage

``` r
create_table(data, ...)
```

## Arguments

- data:

  A data frame to be converted. Based on the custom class assigned to
  the table, a different transformation will be used.

- ...:

  Other possible options

## Value

A table in wide format.

## See also

[`create_table.default()`](https://openpharma.github.io/clinsight/dev/reference/create_table.default.md),
[`create_table.continuous()`](https://openpharma.github.io/clinsight/dev/reference/create_table.continuous.md),
[`create_table.adverse_events()`](https://openpharma.github.io/clinsight/dev/reference/create_table.adverse_events.md),
[`create_table.medication()`](https://openpharma.github.io/clinsight/dev/reference/create_table.medication.md),
[`create_table.medical_history()`](https://openpharma.github.io/clinsight/dev/reference/create_table.medical_history.md),
[`create_table.bm_cytology()`](https://openpharma.github.io/clinsight/dev/reference/create_table.bm_cytology.md),
[`create_table.conc_procedures()`](https://openpharma.github.io/clinsight/dev/reference/create_table.conc_procedures.md).
