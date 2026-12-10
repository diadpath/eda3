# Connect the database

Connect the database

Open a DBI connection from the credentials stored in an Eda object

## Usage

``` r
eda_connect(object, ...)

# S4 method for class 'Eda'
eda_connect(object, ...)
```

## Arguments

- object:

  an object inheriting from class `Eda`.

- ...:

  Additional arguments.

## Value

A DBI connection (RPostgres). The caller must disconnect it.

## Note

stores the result in one of the class slot

## Examples

``` r
if (FALSE) { # \dontrun{
# This will also work with inherited classes River ....
# new("Eda")
# will work if the credentials file is placed at the root of the project,
# see ? credentials
eda <- new("Eda")
con <- eda_connect(eda)
dbDisconnect(con)
} # }
```
