# Review configuration - Shiny module Server

A Shiny module. Used to set the desired review configuration for the
active user.

## Usage

``` r
mod_review_config_server(id, r, app_data, sites, subject_ids)
```

## Arguments

- id:

  Character string, used to connect the module UI with the module
  Server.

- r:

  Common reactiveValues. Used to pass on filtered data and filtered
  subjects (based on selected sites/regions) to the main server. Expects
  to contain `r$filtered_data`, `r$filtered_subjects` and `r$subject_id`
  (the ' active/current subject id'). The latter is needed because the
  `r$subject_id` needs to be set to the first ID in the filtered
  selection to prevent a non-selected subject_id to be active.

- app_data:

  List of data frames with the app data.

- sites:

  A data frame with columns "site_code", with all unique site
  identifiers, and "region", the region of the study site.

- subject_ids:

  Character vector containing all subject ids. Used for filtering
  subject ids. Using this string so that the correct order will be
  retained. Dependency could be removed in future version.

## Details

When the module is called from the main server, it will show options to
select regions and sites of interest to the user. The user sets these
filters at the beginning of their session, to select the study sites
that need review. After selecting the appropriate filter settings and
confirming the review by clicking on the confirm review button, the
internal data sets will be filtered on the selected filter settings and
only the selected data will be shown in the application.

## See also

[`mod_review_config_ui()`](https://openpharma.github.io/clinsight/dev/reference/mod_review_config_ui.md)
