# Get valid roles

Helper function to retrieve all roles that are relevant for the
application.

## Usage

``` r
get_valid_roles(roles, all_roles = get_roles_from_config())
```

## Arguments

- roles:

  A character vector. Will be converted to lower case.

- all_roles:

  A named character vector with all applicable roles.

## Value

A named character vector with the roles applicable for the application
and available for the current user.
