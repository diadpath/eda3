#' @include Sampling-Class.R
NULL


#' @title Electrofishing class
#' @note Electrofishing and Gear-fishing are close and share the same tables
#' in Sampling but each has its own specific methods.
#' @slot base `list` inherited from Eda (database, host, port, user, password)
#' @slot root_path `character` inherited from Eda
#' @slot river `data.frame` containing the data loaded from the rivers
#' @slot river_network The river network used to build the object, "sudoang",
#' "hydrosheds" and "amber_salmon"
#' @slot country `character` A vector of country to limit the size of the loaded data
#' @slot area `character`A vector of area loaded from the diadromous database
#' @slot shp_river A table with key and geometry loaded for maps of rivers
#' @slot join_station_river A table spatially joining the station and river
#' @slot operation A table with electrofishing operations
#' @slot biological_characteristics A table containing biological characteristics
#' @examples object=new("Electrofishing")
setClass(
  Class = "Electrofishing",
  representation = representation(
  ) ,
  prototype = prototype(
    ),
  validity = function(object) {
    msg <- character()
    # TODO develop validity
    if (length(msg)) return(msg) else return(TRUE)
  },
  contains = "Sampling"
)


#' initialize method for class \linkS4class{Electrofishing}

#' @param .Object An object of class Electrofishing
#' @param river_network The name of the river network
#' @param country The Iso2c code of the country
#' @param area Area code
#' @param ... Additional arguments passed to \linkS4class{Eda}
#' @export
setMethod("initialize", "Electrofishing",
          function(.Object,
                   ...
          ) {
            .Object <- callNextMethod(.Object, ...)
            validObject(.Object)
            .Object
          })




#' Builds an Electrofishing object
#' @param river_network The river network used to build the object, "sudoang",
#' "hydrosheds" and "amber_salmon"
#' @param ... Additional arguments passed to the river, country, area see \linkS4Class{River}
Electrofishing <- function(river_network, ...) {
  if (missing(river_network)) stop("river_network is required", call. = FALSE)
  new("Electrofishing", river_network = river_network, ...)
}





