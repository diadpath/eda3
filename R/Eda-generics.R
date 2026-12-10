

#' Load the table of an EDA object from the database
#'
#' @note stores the result in one of the class slot
#' @param object An [Eda-class] object.
#' @param ... Additional arguments.
#' @export
setGeneric("loaddb", function(object, ...) standardGeneric("loaddb"))

#' Connect the database
#'
#' @note stores the result in one of the class slot
#' @param object An [Eda-class] object.
#' @param ... Additional arguments.
#' @export
setGeneric("eda_connect", function(object, ...) standardGeneric("eda_connect"))

#' Get the rivers
#' @param object An [Eda-class] or inherited object.
#' @param ... Further arguments passed to methods.
#' @return The [Eda-class] object with one or several slots filled.
#' @export
setGeneric("get_river", function(object, ...) standardGeneric("get_river"))

#' Calculates distance to the sea
#'
#' @param object An [Eda-class] or inherited object.
#' @param ... Further arguments passed to methods.
#' @return The [Eda-class] object with one or several slots filled.
#' @export
setGeneric("distance_sea", def = function(object, ...) standardGeneric("distance_sea"))

#' Calculates the distance to the source
#'
#' @param object An [Eda-class] or inherited object.
#' @param ... Further arguments passed to methods.
#' @return The [Eda-class] object with one or several slots filled.
#' @export
setGeneric("distance_source", def = function(object, ...) standardGeneric("distance_source"))

#' Calculates the upstream area
#'
#' @param object An [Eda-class] or inherited object.
#' @param ... Further arguments passed to methods.
#' @return The [Eda-class] object with one or several slots filled.
#' @export
setGeneric("upstream_area", def = function(object, ...) standardGeneric("upstream_area"))

#' Extract the upstream segments
#'
#' @param object An [Eda-class] or inherited object.
#' @param ... Further arguments passed to methods.
#' @return The [Eda-class] object with one or several slots filled.
#' @export
setGeneric("upstream_segments", def = function(object, ...) standardGeneric("upstream_segments"))

#' Calculates stream order
#'
#' @param object An [Eda-class] or inherited object.
#' @param ... Further arguments passed to methods.
#' @return The [Eda-class] object with one or several slots filled.
#' @export
setGeneric("stream_order", def = function(object, ...) standardGeneric("stream_order"))

#' Calculates basin area
#'
#' @param object An [Eda-class] or inherited object.
#' @param ... Further arguments passed to methods.
#' @return The [Eda-class] object with one or several slots filled.
#' @export
setGeneric("bassin_area", def = function(object, ...) standardGeneric("bassin_area"))

#' Calculate densities
#'
#' @param object An [Eda-class] or inherited object.
#' @param ... Further arguments passed to methods.
#' @return The [Eda-class] object with one or several slots filled.
#' @export
setGeneric("calculatedensities", def = function(object, ...) standardGeneric("calculatedensities"))

#' Calculates distance upstream between stations
#'
#' @param object An [Eda-class] or inherited object.
#' @param ... Further arguments passed to methods.
#' @return The [Eda-class] object with one or several slots filled.
#' @export
setGeneric("distance_upstream_between_stations", def = function(object, ...) standardGeneric("distance_upstream_between_stations"))

#' Create a map of the object
#'
#' @param object An [Eda-class] or inherited object.
#' @param ... Further arguments passed to methods.
#' @return The [Eda-class] object with one or several slots filled.
#' @export
setGeneric("eda_map", def = function(object, ...) standardGeneric("eda_map"))


#' loads spatial attributes in the @shp slot
#'
#' @param object An [Eda-class] or inherited object.
#' @param ... Further arguments passed to methods.
#' @return The [Eda-class] object with one or several slots filled.
#' @export
setGeneric("loadshp",def=function(object,...) standardGeneric("loadshp"))

#' Calculate downstream migratory fish mortality per idsegment
#'
#' @param object An [Eda-class] or inherited object.
#' @param ... Further arguments passed to methods.
#' @return The [Eda-class] object with one or several slots filled.
#' @export
setGeneric("segment_mortality",def=function(object,...) standardGeneric("segment_mortality"))

#' Calculates silver eel production
#'
#' @param object An [Eda-class] or inherited object.
#' @param ... Further arguments passed to methods.
#' @return The [Eda-class] object with one or several slots filled.
#' @export
setGeneric("silver_eel_production", def = function(object, ...) standardGeneric("silver_eel_production"))


