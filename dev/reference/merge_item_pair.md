# Merge a pair of items

Merge a pair of items

## Usage

``` r
merge_item_pair(
  data,
  item_name,
  item_name_other,
  merge_action = c("combine", "replace"),
  name_column = "item_name",
  value_column = "item_value",
  key_cols = key_columns
)
```

## Arguments

- data:

  A data frame.

- item_name:

  A character string with the name of the item to merge.

- item_name_other:

  A character string with the name of the item to merge with.

- merge_action:

  A character string with the action to take when merging.

- name_column:

  A character string with the name of the column containing the item
  names.

- value_column:

  A character string with the name of the column containing the item
  values.

- key_cols:

  A character vector with the names of the key columns that uniquely
  identify a row. Defaults to `ClinSight`
  [`key_columns()`](https://openpharma.github.io/clinsight/dev/reference/key_columns.md).
  Note that the string with `name_column` will be removed from
  `key_cols`, since it differs for an item pair (`item_name` and
  `item_name_other`) and thus cannot be used to identify a unique pair.

## Value

A data frame with the merged items.
