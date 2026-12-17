# Time stamp

Simple wrapper around Sys.time to get a time stamp in unified timezone
and format.

## Usage

``` r
time_stamp(form = "%Y-%m-%d %H:%M:%S %Z", timezone = "UTC")
```

## Arguments

- form:

  Format to be used for the time stamp. See also
  [`base::strptime()`](https://rdrr.io/r/base/strptime.html) for the
  possible formats.

- timezone:

  Timezone to use.

## Value

A character string with time stamp in it.

## Examples

``` r
if (FALSE) { # \dontrun{
time_stamp()
} # }
```
