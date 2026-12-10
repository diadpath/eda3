# River class

River class

## Usage

``` r
# S4 method for class 'River'
show(object)
```

## Arguments

- object:

  An object of class River

## Slots

- `base`:

  `list` inherited from Eda (database, host, port, user, password)

- `root_path`:

  `character` inherited from Eda

- `river`:

  `data.frame` containing the data loaded from the rivers

- `country`:

  `character` A vector of country to limit the size of the loaded data

- `river_network`:

  The river network used to build the object, "sudoang", "hydrosheds"
  and "amber_salmon"

- `area`:

  `character`A vector of area loaded from the diadromous database

- `shp`:

  A table with key and geometry loaded for maps

## Note

Class inherited from `Eda` adapted to work with different river layers

## Author

Cedric Briand <cedric.briand@eaux-et-vilaine.bzh>

## Examples
