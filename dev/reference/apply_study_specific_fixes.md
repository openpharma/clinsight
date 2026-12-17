# Apply study-specific fixes

These changes are probably study-specific and need to be changed
accordingly. The function is still needed for recreating internal data.
It mainly fixes the significance values for ECG data (only if
available), and adds a variable named `Weight change since screening` if
the variable named `Weight` is available.

## Usage

``` r
apply_study_specific_fixes(
  data,
  form_id_vars = c("subject_id", "event_name", "item_group")
)
```

## Arguments

- data:

  A data frame (for example, raw data merged).

- form_id_vars:

  A character vector with the names of the columns that identify a form.

## Value

A data frame.
