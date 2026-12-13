#' @include River-Class.R
NULL


#' @title Sampling class
#' @note daughter class of Rivers
#' @slot base `list` inherited from Eda (database, host, port, user, password)
#' @slot root_path `character` inherited from Eda
#' @slot river `data.frame` containing the data loaded from the rivers
#' @slot river_network The river network used to build the object, "sudoang",
#' "hydrosheds" and "amber_salmon"
#' @slot country `character` A vector of country to limit the size of the loaded data
#' @slot area `character`A vector of area following the format of the diadromous database
#' @slot shp_river A table with key and geometry loaded for river
#' @slot join_station_river A table spatially joining the station and river
#' @slot station A table with stations
#' @slot operation A table with operation (either Sampling or Electrofishing)
#' @slot biological_characteristics A table containing biological characteristics
#' @examples object <- new("Sampling")
setClass(
  Class = "Sampling",
  representation = representation(
    join_station_river = "data.frame",
    station = "data.frame",
    operation = "data.frame",
    biological_characteristics = "data.frame"
  ),
  prototype = prototype(
    join_station_river = data.frame(),
    station = data.frame(),
    operation = data.frame(),
    biological_characterisics = data.frame()),
  validity = function(object) {
    msg <- character()
    # TODO develop validity
    if (length(msg)) return(msg) else return(TRUE)
  },
  contains = "River"
)

#' initialize method for class \linkS4class{Sampling}

#' @param .Object An object of class Sampling
#' @param river_network The name of the river network
#' @param country The Iso2c code of the country
#' @param area Area code
#' @param ... Additional arguments passed to \linkS4class{Eda}
#' @export
setMethod("initialize", "Sampling",
          function(.Object,
                   ...
          ) {
            .Object <- callNextMethod(.Object, ...)
            validObject(.Object)
            .Object
          })




#' Constructor function for Sampling
#' @param river_network The river network used to build the object, "sudoang",
#' "hydrosheds" and "amber_salmon"
#' @param ... Additional arguments passed to the river, country, area see \linkS4Class{River}
Sampling <- function(river_network, ...) {
  if (missing(river_network)) stop("river_network is required", call. = FALSE)
  new("Sampling", river_network = river_network, ...)
}



#' @rdname Sampling-class
#' @aliases show,Sampling-method
#' @param object An object of class Sampling
#' @export
setMethod("show", "Sampling", function(object) {
  callNextMethod()
  cat("------\n")
  cat("<Sampling>\n")
  cat("  join_station_river table")
  cat("    Number of rows: ", nrow(object@join_station_river), "\n", sep = "")
  cat("  Operation table\n")
  cat("    Number of rows: ", nrow(object@operation), "\n", sep = "")
  cat("  biological_characterisics table \n")
  cat("    Number of rows: ", nrow(object@biological_characteristics), "\n", sep = "")
  invisible(NULL)
})
