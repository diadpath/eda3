# Method to calculate the silver eel production, adapted from stream_order

Method to calculate the silver eel production, adapted from stream_order

## Usage

``` r
# S4 method for class 'River'
silver_eel_production(object, checksegment = NULL)
```

## Arguments

- object:

  an object of class `River`

- checksegment:

  A vector of idsegments for which a check the column to fill

## Value

River pour debug object\<-rios_surf

## Note

the function will select upstream segments and process from the source
to the sea
