
<!-- README.md is generated from README.Rmd. Please edit that file -->

# eda3

<!-- badges: start -->

[![R-CMD-check](https://github.com/diadpath/eda/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/diadpath/eda/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/diadpath/eda/graph/badge.svg)](https://app.codecov.io/gh/diadpath/eda)
<!-- badges: end -->

This package corresponds to eda3.0 - multispecific EDA model adapted to
multiple river networks

THIS PACKAGE IS UNDER DEVELOPMENT =\> ***shifting from eda2.3 to
eda3.0.***

## Installation

You can install the development version of eda3 from
[GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pak("diadpath/eda")
```

## Class structure

    #> Google Chrome was not found. Try setting the `CHROMOTE_CHROME` environment variable to the executable of a Chromium-based browser, such as Google Chrome, Chromium or Brave.

<div class="grViz html-widget html-fill-item" id="htmlwidget-5b66ae0ac5c96be29d96" style="width:100%;height:480px;"></div>
<script type="application/json" data-for="htmlwidget-5b66ae0ac5c96be29d96">{"x":{"diagram":"\ndigraph UML {\n\nrankdir=TB\n\nnode [\n  shape=record,\n  fontname=Helvetica,\n  style=filled,\n  fillcolor=white\n]\n\nEda [label=\"{Eda}\"]\nRiver [label=\"{River}\"]\n\nDam [label=\"{Dam}\"]\nHydropower [label=\"{Hydropower}\"]\n\nSampling [label=\"{Sampling}\"]\nElectrofishing [label=\"{Electrofishing}\"]\nGearFishing [label=\"{Gear fishing}\"]\n\nEel [label=\"{Eel}\"]\nSilverEel [label=\"{Silver eel}\"]\n\nSalmon [label=\"{Salmon}\"]\nSmolt [label=\"{Smolt}\"]\n\nedge [\n  arrowhead=empty,\n  arrowsize=1.5\n]\n\nRiver -> Eda\n\nDam -> River\nHydropower -> Dam\n\nSampling -> River\nElectrofishing -> Sampling\nGearFishing -> Sampling\n\nEel -> River\nSilverEel -> Eel\n\nSalmon -> River\nSmolt -> Salmon\n}\n","config":{"engine":"dot","options":null}},"evals":[],"jsHooks":[]}</script>

## Data

This package contains the following data tables

column_mapping: correspondence between sudoang (base eda format - and
format for national tables), hydroshed and amber_salmon (mostly
EU-hydro).

## Example

This is a basic example which shows you how to solve a common problem:
