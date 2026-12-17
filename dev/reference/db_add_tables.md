# Add new tables to DB

Add new tables to DB

## Usage

``` r
db_add_tables(con, pk_data, unique_cols, other_data)
```

## Arguments

- con:

  A DBI Connection to the SQLite DB

- pk_data:

  A named list of data frames to add a primary key field to DB table.
  Names will correspond to the DB table names.

- unique_cols:

  A named list of the fields defining unique records for a table. Names
  will correspond to the table to apply the index constraint.

- other_data:

  A named list of other data frames to add to the DB. Names will
  correspond to the DB table names.
