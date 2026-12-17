# Add primary key field

Add primary key field

## Usage

``` r
db_add_primary_key(con, name, value, keys = NULL)
```

## Arguments

- con:

  A DBI Connection to the SQLite DB

- name:

  The table name

- value:

  A data.frame to add to the table

- keys:

  A character vector specifying which columns define a unique row for
  the table. If `NULL`, no unique index will be created.
