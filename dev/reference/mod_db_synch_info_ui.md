# Database Synchronization information - Shiny module UI

A shiny Module.

## Usage

``` r
mod_db_synch_info_ui(id)
```

## Arguments

- id:

  Character string, used to connect the module UI with the module
  Server.

## Details

The module is currently initiated in the main sidebar. It shows the time
at which the database was synchronized last, and the time of the latest
EDC data entry (or data edit). In addition, a warning message will pop
up if the synchronization date is either unknown or older than one day.

## See also

[`mod_db_synch_info_server()`](https://openpharma.github.io/clinsight/dev/reference/mod_db_synch_info_server.md)
