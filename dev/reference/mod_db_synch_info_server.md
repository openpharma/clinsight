# Database Synchronization information - Shiny module Server

A shiny module. Used to display database synchronization information/

## Usage

``` r
mod_db_synch_info_server(
  id,
  app_data,
  db_path,
  current_date = Sys.Date(),
  show_synch_warning = isTRUE(get_golem_config("app_prod"))
)
```

## Arguments

- id:

  Character string, used to connect the module UI with the module
  Server.

- app_data:

  List of data frames. Contains the application data, with data of each
  form stored in a data frame. Required to derive the latest EDC date.

- db_path:

  Character vector with the path to the app database. Required to
  retrieve the latest database synch date that is stored in the data
  frame "db_synch_time".

- current_date:

  Current date. Standard
  [`Sys.Date()`](https://rdrr.io/r/base/Sys.time.html). Can be useful to
  set for testing purposes.

- show_synch_warning:

  Logical. Whether to show a pop-up message with a warning if database
  synchronization did not happen on the current day. Will normally be
  shown if in the configuration the app is set to production.

## Details

The module is currently initiated in the main sidebar. It shows the time
at which the database was synchronized last, and the time of the latest
EDC data entry (or data edit). In addition, a warning message will pop
up if the synchronization date is either unknown or older than one day.

## See also

[`mod_db_synch_info_ui()`](https://openpharma.github.io/clinsight/dev/reference/mod_db_synch_info_ui.md)
