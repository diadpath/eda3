# loadshp method for class River

Fills `@shp` with the primary key and the geometry of the river
segments. Connection information comes from `object@base`.

## Usage

``` r
# S4 method for class 'River'
loadshp(object, schema, table, key = "idsegment", geom = "geom", limit = 0)
```

## Arguments

- object:

  an object of class River.

- schema:

  the schema in the database from `schema`.`table`

- table:

  the table in the database from `schema`.`table`

- key:

  the primary key inthe th

- geom:

  name of the geometry column default geom.

- limit:

  Default zero used for tests

## Examples

``` r
try({
 base_eda <- eda_from_yml()
riv <- new("River",
           river_network = "sudoang",
           base = base_eda,
           area = "FR_Bret")
loadshp(riv,
                        schema = "dbeel_rivers",
                        table = "view_eda23_river")
 })
#> Warning: cannot open file '/home/runner/work/eda3/eda3/credentials.yml': No such file or directory
#> Error in file(file, "rt", encoding = fileEncoding) : 
#>   cannot open the connection
```
