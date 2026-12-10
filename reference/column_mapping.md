# River column names

Provides the correspondence between EDA standard field names and field
names used in external hydrographic datasets.

## Usage

``` r
column_mapping
```

## Format

A data frame with columns:

- dataset:

  The name of the dataset, "sudoang", "amber_salmon", "ccm"

- eda_name:

  Column name for EDA - and later standard use in the package

- source_column:

  Column name in the source dataset

- source_table:

  Table name

- source_schema:

  Schema name

- source_database:

  The database used as source

- comment:

  Comments incl. changes in original datasets when creating views

## Examples

``` r
column_mapping
#> # A tibble: 574 × 7
#>    dataset eda_name     source_column source_table source_schema source_database
#>    <chr>   <chr>        <chr>         <chr>        <chr>         <chr>          
#>  1 sudoang idsegment    idsegment     rn           dbeel_rivers  eda2.3         
#>  2 sudoang idlake       idlake        NA           NA            NA             
#>  3 sudoang source       source        rn           dbeel_rivers  eda2.3         
#>  4 sudoang target       target        rn           dbeel_rivers  eda2.3         
#>  5 sudoang lengthm      lengthm       rn           dbeel_rivers  eda2.3         
#>  6 sudoang nextdownids… nextdownidse… rn           dbeel_rivers  eda2.3         
#>  7 sudoang downstreami… downstreamids rn           dbeel_rivers  eda2.3         
#>  8 sudoang upstreamids  upstreamids   NA           NA            NA             
#>  9 sudoang issea        issea         rn           dbeel_rivers  eda2.3         
#> 10 sudoang seaidsegment seaidsegment  rn           dbeel_rivers  eda2.3         
#> # ℹ 564 more rows
#> # ℹ 1 more variable: comment <chr>
```
