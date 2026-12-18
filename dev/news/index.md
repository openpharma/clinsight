# Changelog

## clinsight (development version)

### Changed

- The default state of the timeline switches can now be set in the
  config with `show_timeline_common_forms` and
  `show_timeline_study_forms`
  ([\#274](https://github.com/openpharma/clinsight/issues/274)). The
  defaults are unchanged: the timeline is shown for common forms and
  hidden for study forms.
- Figures in study forms are taller. A single figure is now 425 pixels
  high. With more items, the height is 200 pixels plus 150 pixels for
  each row of two figures
  ([\#273](https://github.com/openpharma/clinsight/issues/273)).

### Bug fixes

- Missing values in tables are now shown as missing when laboratory
  limits are shown, instead of as `NA (lower-upper)`.
- Database connections now wait up to 5 seconds for a lock instead of
  failing immediately with ‘database is locked’ when multiple users save
  at the same time.

## clinsight 0.4.0

### Changed

- Implemented a `line-clamp` on table column names that wrap to more
  than 6 lines
  ([\#253](https://github.com/openpharma/clinsight/issues/253)).
- Added a toggle to switch data transformation
  ([\#110](https://github.com/openpharma/clinsight/issues/110),
  [\#261](https://github.com/openpharma/clinsight/issues/261)).
- Added functionality to show data transformed to standard values so
  that all are shown in the same unit
  ([\#110](https://github.com/openpharma/clinsight/issues/110),
  [\#261](https://github.com/openpharma/clinsight/issues/261)).
- Figures now also show patient-specific lab limits in the figures when
  data is not transformed (if available)
  ([\#249](https://github.com/openpharma/clinsight/issues/249)).
- Improved the time-series on-hover label so that limits and
  significance are also shown
  ([\#249](https://github.com/openpharma/clinsight/issues/249)).
- Added a toggle to enable/disable background patterns in figures
  ([\#249](https://github.com/openpharma/clinsight/issues/249)).
- Added a toggle to enable hover labels of background patterns in the
  figures ([\#249](https://github.com/openpharma/clinsight/issues/249)).
- Added additional navigation buttons next to more easily navigate
  between between common forms and study forms
  ([\#255](https://github.com/openpharma/clinsight/issues/255)).
- Added a toggle to enable text wrapping in tables
  ([\#252](https://github.com/openpharma/clinsight/issues/252)).
- Added a toggle to show laboratory limits in the tables
  ([\#110](https://github.com/openpharma/clinsight/issues/110)).  
- The timeline is now available in all forms and can be toggled on or
  off ([\#258](https://github.com/openpharma/clinsight/issues/258)).
- Visually updated table and figure switches to native `bslib` switches
  and added icons to them
  ([\#268](https://github.com/openpharma/clinsight/issues/268)).

### Bug fixes

- \[fix_multiple_choice_vars()\] now also fixes long-format multiple
  choice variables that end with a number
  ([\#247](https://github.com/openpharma/clinsight/issues/247)).
- Added date origin to
  [`as.Date()`](https://rdrr.io/r/base/as.Date.html) in
  [`get_timeline_data()`](https://openpharma.github.io/clinsight/dev/reference/get_timeline_data.md)
  that Posit Connect couldn’t handle without
  ([\#269](https://github.com/openpharma/clinsight/issues/269)).
- Switched to server-side table downloads to ensure that always all data
  is included in the table
  ([\#240](https://github.com/openpharma/clinsight/issues/240),
  [\#241](https://github.com/openpharma/clinsight/issues/241),
  [\#250](https://github.com/openpharma/clinsight/issues/250)).
- Data from before baseline events (which is counted as day zero) are
  now also shown in figures. Now the baseline event can for example be
  set on the first treatment day, and the screening data will show as a
  negative day in the figures
  ([\#242](https://github.com/openpharma/clinsight/issues/242)).

### Developer notes

- Updated role of long-term contributors to co-authors in Description
  field ([\#246](https://github.com/openpharma/clinsight/issues/246)).
- Refactored some functions so that it is no longer needed to create an
  `apptables` object when starting the application, improving start up
  efficiency
  ([\#251](https://github.com/openpharma/clinsight/issues/251)).
- Refactored function to retrieve summary data to improve efficiency
  ([\#263](https://github.com/openpharma/clinsight/issues/263)).
- Replaced
  [`dplyr::case_when()`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html)
  with [`ifelse()`](https://rdrr.io/r/base/ifelse.html) in the row
  review status calculation for efficiency
  ([\#243](https://github.com/openpharma/clinsight/issues/243)).
- `ClinSight` now also looks for a `clinsight-config.yml` file in the
  current working directory and uses it as custom configuration
  ([\#256](https://github.com/openpharma/clinsight/issues/256)).
- Added better control of role privileges - `allowed_to_review` and
  `allowed_to_query` can now be set per role in the `config.yml` file
  ([\#17](https://github.com/openpharma/clinsight/issues/17),
  [\#256](https://github.com/openpharma/clinsight/issues/256)).
- Several test snapshots are now much smaller, with better focus on the
  feature being tested so that they are easier to maintain
  ([\#259](https://github.com/openpharma/clinsight/issues/259)).

## clinsight 0.3.0

### Developer notes

- Added unit tests to cover more edge cases, improve code coverage
  ([\#219](https://github.com/openpharma/clinsight/issues/219),
  [\#234](https://github.com/openpharma/clinsight/issues/234),
  [\#236](https://github.com/openpharma/clinsight/issues/236)).
- It is now easier to adjust the status label of each participant
  ([\#217](https://github.com/openpharma/clinsight/issues/217)). If a
  column named subject_status is found in the General metadata tab, this
  one will be directly used for displaying the subjects status in the
  study and thus the subject status will not be calculated anymore
  ([\#217](https://github.com/openpharma/clinsight/issues/217)).

This way, you could also create your own study_status labels by
adjusting the study_data with a custom script after merging data with
metadata, but before using the data with clinsight. See below for an
example script:

``` r

status_items <- c("Eligible", "StudyCompleted", "DiscontinuationDate",
                  "DiscontinuationReason", "RandomizationDate")
status_data <- study_data |> 
  dplyr::select(subject_id, item_group, edit_date_time, item_name, item_value) |> 
  subset(item_group == "General" & item_name %in% status_items) |> 
  create_table(
    keep_vars = c("subject_id", "item_group", "edit_date_time"), 
    expected_columns = status_items
  ) |> 
  calculate_subject_status()

study_data <- study_data |> 
  dplyr::bind_rows(status_data)
```

Here is `calculate_subject_status` a function with custom logic that
calculates the needed status category per patient, based on other
variables in the data.

- Re-assessed export of several package functions
  ([\#144](https://github.com/openpharma/clinsight/issues/144)).
- Updated snapshot to a more recent version since updated versions of
  some packages were needed (in particular the `chromote` package that
  is needed for development)
  ([\#231](https://github.com/openpharma/clinsight/issues/231)).

### Changed

- A double click on a row in the start page now shows a modal with all
  data that needs review instead of directly going to the first page of
  the patient even if there is no new data on that page
  ([\#216](https://github.com/openpharma/clinsight/issues/216)).
- Removed the requirement for common_forms to have a ‘Name’ column. In
  addition, a ‘Name’ column can be provided in study data tabs,
  indicating a common name per row, which will improve the query
  selector items
  ([\#207](https://github.com/openpharma/clinsight/issues/207)).
- Improved branding with new ClinSight Logo, added favicon, and allowed
  for study logos, when available
  ([\#214](https://github.com/openpharma/clinsight/issues/214)).
- Added options to review on form level. With form-level review,
  subject-level graphics and tiles will be hidden, and all data will be
  shown in the tables, and review is enable on all rows. All data in a
  form can be reviewed at once; if a user tries to do so, an additional
  confirmation will be requested
  ([\#198](https://github.com/openpharma/clinsight/issues/198)).
- Adjusted the label of ‘Review Status’ in the ClinSight tables to
  ‘Reviewed’ for consistency, and added event date to the
  `create_table.continuous` S3 class
  ([\#228](https://github.com/openpharma/clinsight/issues/228)).

### Bug fixes

- The event label order calculation is now calculated as intended in the
  rare cases where it needs to be estimated (for example when the order
  of occurrence of the events differs per patient)
  ([\#225](https://github.com/openpharma/clinsight/issues/225)).
- Exported ClinSight’s `key_columns` object within the R folder to
  prevent name spacing errors
  ([\#232](https://github.com/openpharma/clinsight/issues/232)).

## clinsight 0.2.0

### Changed

- Added a feature where, in applicable tables, a user can navigate to a
  form by double-clicking a table row
  ([\#103](https://github.com/openpharma/clinsight/issues/103)).
- Merging raw study data with metadata is made more flexible. It is now
  possible to run multiple user-defined, custom functions during the
  process of creating clinsight-compatible user data. These custom
  functions can be declared in the metadata’s `settings` tab
  ([\#119](https://github.com/openpharma/clinsight/issues/119),
  [\#120](https://github.com/openpharma/clinsight/issues/120)).
- Functionality is added to declare item pairs in metadata that will be
  merged if needed. Useful to add additional information to a variable
  in a table that is only sometimes available
  ([\#171](https://github.com/openpharma/clinsight/issues/171)).
- The standard interactive tables are now more flexible. For example,
  the columns can now be re-organized by the user
  ([\#124](https://github.com/openpharma/clinsight/issues/124)).
- Added form type as a class to be used in
  [`create_table()`](https://openpharma.github.io/clinsight/dev/reference/create_table.md)
  to display tables, enabling more flexibility in creating study data
  tables.
- The way data is stored and pulled from the database is simplified by
  leveraging native SQL table update logging mechanisms
  ([\#115](https://github.com/openpharma/clinsight/issues/115),
  [\#135](https://github.com/openpharma/clinsight/issues/135)), and by
  reviewing records by IDs instead of subject and form  
- Reviewing data is simplified by reviewing data by records IDs instead
  of subject & form
  ([\#135](https://github.com/openpharma/clinsight/issues/135)).
- It is now much easier to select which event names should show up in
  the application and in which order. In addition, it is easier to edit
  the event’s short and long labels
  ([\#140](https://github.com/openpharma/clinsight/issues/140)).
- Query handling is now a configurable option
  ([\#156](https://github.com/openpharma/clinsight/issues/156)).
- Figure legend is improved to display ‘significance pending’ instead of
  ‘significance unknown’
  ([\#154](https://github.com/openpharma/clinsight/issues/154)).
- It is now possible to enable a button for downloading tables in
  ClinSight
  ([\#153](https://github.com/openpharma/clinsight/issues/153)).
- The interactive timeline now has more consistent labels, will center
  an item on click, and has customizable treatment labels (by setting
  `settings$treatment_label` in the metadata)
  ([\#152](https://github.com/openpharma/clinsight/issues/152)).
- Filters in mod_study_forms are now only triggered after a delay,
  improving the user experience when trying to select/deselect multiple
  items ([\#168](https://github.com/openpharma/clinsight/issues/168)).
- A company-independent graphic is now shown as a logo in the top left
  corner ([\#184](https://github.com/openpharma/clinsight/issues/184)).
- The version of ClinSight will now show up in the application’s sidebar
  ([\#194](https://github.com/openpharma/clinsight/issues/194)).
- Settings and data/clinsight information in the sidebar is now aligned
  at the bottom
  ([\#194](https://github.com/openpharma/clinsight/issues/194)).
- Tables in all forms now keep showing data of the active subject first
  by default, even when changing table view to show all subject’s data
  in the table
  ([\#190](https://github.com/openpharma/clinsight/issues/190)).
- Engineered a `study_name` field in `meta$settings` to display an
  official study name in the app
  ([\#197](https://github.com/openpharma/clinsight/issues/197)).

### Bug fixes

- The test-coverage GHA workflow is updated so that codecov uploads work
  again ([\#139](https://github.com/openpharma/clinsight/issues/139)).
- Display all rows for tables where `Scroller` is disabled
  ([\#150](https://github.com/openpharma/clinsight/issues/150)).
- Tables with continuous data now show reason for missing data again
  when this information is new, instead of showing `NA`
  ([\#168](https://github.com/openpharma/clinsight/issues/168)).
- Fixed ordering for adverse events when bold HTML tags are added.
  Adverse events now show the newest event first again by default
  ([\#168](https://github.com/openpharma/clinsight/issues/168)).
- Fixed issue that newly added columns for the SAE table do not show up
  ([\#206](https://github.com/openpharma/clinsight/issues/206)).
- Items that are not yet reviewed and are displayed in bold will now
  again show up as intended, by removing some custom logic in
  `create_table`
  ([\#168](https://github.com/openpharma/clinsight/issues/168)).

### Developer notes

- Added a more recent repo snapshot for `chromote` v0.5.0 used in Shiny
  tests ([\#180](https://github.com/openpharma/clinsight/issues/180)).
  This [resolves errors](https://github.com/rstudio/chromote/issues/204)
  when using the latest version of Chrome (v135 or later) for shinytest2
  tests.
- Added the
  [`test_clinsight()`](https://openpharma.github.io/clinsight/dev/reference/test_clinsight.md)
  function for developing and testing custom data and metadata for use
  with ClinSight
  ([\#185](https://github.com/openpharma/clinsight/issues/185)).
- From now on,the new Chrome headless browser mode will be used for
  `shinytest2` tests so that unit tests can be run with Chrome v132 or
  later ([\#161](https://github.com/openpharma/clinsight/issues/161)).
- Added raw data that can be used to completely recreate the internal
  dataset (`clinsightful_data`) with the merge functions in the package
  ([\#162](https://github.com/openpharma/clinsight/issues/162)).
- Refactored `mod_study_forms`, `mod_common_forms`, and
  `mod_review_forms_tbl`, so that they now only need data of one form
  instead of all study data. Moved some business logic for the form
  tables to helper functions for `mod_review_forms_tbl`. This reduces
  unnecessary refreshing of data after saving a review.
- Added two helper functions
  ([`create_clinsight_metadata()`](https://openpharma.github.io/clinsight/dev/reference/create_clinsight_metadata.md)
  and `create_clinsight_config`) to create custom `ClinSight` metadata
  and config files
  ([\#175](https://github.com/openpharma/clinsight/issues/175)).
- Added a feature test for row level review
  ([\#182](https://github.com/openpharma/clinsight/issues/182)).
- Added a “deploy” profile for deployments. Includes additional
  dependencies not included in the “deploy_minimal” profile for
  deployments utilizing `shinymanager` or the `app.R` file, while being
  more restrictive than the “full” profile
  ([\#191](https://github.com/openpharma/clinsight/issues/191)).
- Renamed some internal review record objects for improved clarity
  ([\#202](https://github.com/openpharma/clinsight/issues/202)).

## clinsight 0.1.1

### Changed

- Added `pkgdown` GHA workflow to automatically update documentation
  site with pushes to `main`

### Bug fixes

- Fixed inconsistencies in app messages when saving a review for a form
  with items with different review states (with some items reviewed
  previously by a different reviewer, and some items being completely
  new).
- Fixed a bug where clinsight deployed with `shinyproxy` would crash
  when a user with non-ASCII letters in their name would attempt to
  login. In this new version, when using the `shinyproxy` deployment
  configuration, the user name is now expected to be base64 encoded, and
  will now be base64 encoded by `clinsight` by default, so that the app
  can also handle non-ASCII signs in user names that are stored in HTTP
  headers. To display the user name correctly, use base64 encoding in
  the `application.yml` in ShinyProxy settings (for example:
  `http-headers.X_SP_USERNAME: "#{T(java.util.Base64).getEncoder().encodeToString(oidcUser.getFullName().getBytes())}"`).

## clinsight 0.1.0

### Changed

- Improved metadata so that external file can be used.
- Improved data loading by using a config file.
- Created two renv profiles, one for development and one for production.
  Goal is to minimize the package dependencies of the production
  version.
- Removed development package dependencies (for example devtools) that
  were not needed to run the application.  
- Improved data anonymization.
- Changed license.
- Updated Description file.
- Improved reading of data files within clinsight::run_app()
- Improved creating test result report.
- Added data specification to
  [`run_app()`](https://openpharma.github.io/clinsight/dev/reference/run_app.md)
  documentation
- Improved function
  [`get_test_results()`](https://openpharma.github.io/clinsight/dev/reference/get_test_results.md).
- Merged data now has an attribute ‘synch_time’ which will be used to
  update the synchronization information in the side bar.
- user roles as defined in the config.yml will now be shown at several
  places in the application and will be documented alongside the user
  name if needed.
- Provided scaffolding for developers who plan to deploy on Posit
  Connect
- Improved dataTable outputs
- Move `shinymanager` to suggests since it is optional to use it.
- Add functionality to mark which forms are required to review and which
  are not.
- Improved required column verification of metadata columns when reading
  metadata using
  [`get_metadata()`](https://openpharma.github.io/clinsight/dev/reference/get_metadata.md).
- Improved visibility of queries, especially with longer query text and
  with smaller screen resolutions. Adds option to view query details in
  full screen.

### Bug fixes

- Fixed error of creating adverse events table with empty data frame
  input.
- Properly handled zero regions selected in review configuration and
  provided user feedback.
- Fixed issue with the timeline figure when a subject had no completed
  events.
- Fixed pre-processing bug where
  [`get_metadata()`](https://openpharma.github.io/clinsight/dev/reference/get_metadata.md)
  would error when a metadata.xlsx tab exist, but were empty
- Fixed error when running
  [`golem::run_dev()`](https://thinkr-open.github.io/golem/reference/run_dev.html)
  when `clinsight` was not installed.
- Fixed error that the app did not recognize the user roles when using
  `shinymanager`.
- Fixed issue that item names and query types were not showing up in
  queries in PDF report.
- Fixed an issue in the query system that duplicate item names in the
  same person and same form could not be distinguished from each other.
