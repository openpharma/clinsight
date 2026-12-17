# Merge items by suffix

Merges items with a suffix in their name with the item without the
suffix.

## Usage

``` r
merge_item_pairs_by_suffix(data, suffix = "_ITEM_TO_MERGE_WITH_PAIR", ...)
```

## Arguments

- data:

  A data frame.

- suffix:

  A character string with the suffix to merge.

- ...:

  Additional arguments passed to
  [merge_item_pair](https://openpharma.github.io/clinsight/dev/reference/merge_item_pair.md).

## Value

A data frame with the merged items.
