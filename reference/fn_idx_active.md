# Finds next segments (active segment) when coming from the upper levels function for two vectors of the same length which returns the index of active segments in the dataset argument keep the index removing all segments with problems (sea, frontier or NA)

Finds next segments (active segment) when coming from the upper levels
function for two vectors of the same length which returns the index of
active segments in the dataset argument keep the index removing all
segments with problems (sea, frontier or NA)

## Usage

``` r
fn_idx_active(rios, mtchup, keep, checksegment)
```

## Arguments

- rios:

  The river dataset because it's more fun to name it in Spanish

- mtchup:

  A logical index indicating which segments are referenced from upstream

- keep:

  A logical indicating which segments to keep, must be of the same
  length as matchup

- checksegment:

  An idsegment to be checked when running the algorithm

## Value

A vector with active idx
