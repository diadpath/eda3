# Country codes and names

Using ISO-3166‑1 codes. ¨Provides iso2 and iso3 code and names taken
from the diadromous DB (DIASPARA)

## Usage

``` r
countrycode
```

## Format

A data frame with columns:

- iso2:

  The Alpha‑2 letter codes for country e.g. "FR"

- name:

  Country name e.g. "France"

- iso3:

  The Alpha‑3 letter codes for country e.g. "FRA"

## Examples

``` r
countrycode
#> # A tibble: 44 × 3
#>    iso2  name               iso3 
#>    <chr> <chr>              <chr>
#>  1 AX    Åland              ALA  
#>  2 GR    Greece             GRC  
#>  3 GB    Great Britain      GBR  
#>  4 AL    Albania            ALB  
#>  5 BA    Bosnia-Herzegovina BIH  
#>  6 BE    Belgium            BEL  
#>  7 CY    Cyprus             CYP  
#>  8 CZ    Czech republic     CZE  
#>  9 DE    Germany            DEU  
#> 10 DK    Denmark            DNK  
#> # ℹ 34 more rows
```
