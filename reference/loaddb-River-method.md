# loaddb method for class Rivers

loaddb method for class Rivers

## Usage

``` r
# S4 method for class 'River'
loaddb(object, schema, table, selected_eda_columns, limit = 0)
```

## Arguments

- object:

  An object of class River

- schema:

  the schema in the database from `schema`.`table`

- table:

  the table in the database from `schema`.`table`

- selected_eda_columns:

  A vector of eda columns following the eda naming

- limit:

  Limit (mainly used for test) default 0

## Value

An object of class River with data loaded.

## Note

Connection information comes from `object@base` (see class `Eda`) and
the method uses the river_network defined in the class. Set
`options(eda3.verbose_sql = TRUE)` to print the query, and
`options(eda3.verbose = TRUE)` to see other messages.

## See also

[column_mapping](https://diadpath.github.io/eda3/reference/column_mapping.md)
the column names to be used in further modelling when loading one of the
river networks (sudoang, hydrosheds, amber_salmon)

## Examples

``` r
try({
  # this code assumes that you have credentials.yml set and a connection to the database
  # The credentials point to the diaspara databse, we need to change it.
  base_eda <- eda_from_yml()
  # this changes the name of base$database to eda2.3
  riv <- new("River", river_network = "sudoang", country = "FR", base = base_eda)
  # note the columns below must be present in the river format
  riv <- loaddb(riv,
                 schema = "france",
                 table = "rn",
                 selected_eda_columns= c("idsegment", "seaidsegment"),
                  limit = 10)
 # This will load the default view for SUDOANG
 riv <- loaddb(riv, schema = "dbeel_rivers",
               table = "view_eda23_river",
               selected_eda_columns= c("idsegment", "seaidsegment"),
               limit = 1)
})
#> Warning: cannot open file '/home/runner/work/eda3/eda3/credentials.yml': No such file or directory
#> Error in file(file, "rt", encoding = fileEncoding) : 
#>   cannot open the connection
```
