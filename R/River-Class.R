#' @include Eda-Class.R Eda-generics.R
NULL


#' @title River class
#' @note Class inherited from `Eda` adapted to work with different river layers
#' @author Cedric Briand \email{cedric.briand@@eaux-et-vilaine.bzh}
#' @slot base `list` inherited from Eda (database, host, port, user, password)
#' @slot root_path `character` inherited from Eda
#' @slot river `data.frame` containing the data loaded from the rivers
#' @slot country `character` A vector of country to limit the size of the loaded data
#' @slot river_network The river network used to build the object, "sudoang",
#' "hydrosheds" and "amber_salmon"
#' @slot area `character`A vector of area loaded from the diadromous database
#' @slot shp A table with key and geometry loaded for maps
#' @examples
#' \dontrun{
#' # credentials read from credentials.yml at the project root
#' riv <- new("River", country = "France")
#' # or supplied explicitly
#' riv <- new("River",
#'   base = list(database = "sudoang", host = "localhost", port = 5432,
#'               user = "postgres", password = "secret"),
#'   country = "France",
#'   river_network = "sudoang")
#'  # loads the the data see ? "loaddb-River-method"
#'  try({
#'  base_eda <- eda_from_yml()
#'  # this changes the name of base[["database"]] to eda2.3
#'  riv <- new("River",
#'            river_network = "sudoang",
#'            country = "FR",
#'            base = base_eda)
#'  riv <- loaddb(riv,
#'               schema = "dbeel_rivers",
#'               table = "view_eda23_river",
#'               selected_eda_columns= c("idsegment", "seaidsegment"))
#' # load the spatial attributes see ? "loadshp-River-method"
#' riv <- loadshp(riv,
#'                schema = "dbeel_rivers",
#'                table = "view_eda23_river")
#' })
#' riv <- river_sudoang # this is a test example dataset
#' eda_map(riv, "strahler") # quick map
#' # starting from sea nodes run the river graph in R
#' riv <- distance_sea(riv) # fill in the distance and path in river
#' riv <- stream_order(riv)
#' river <- get_river(riv)
#' head(river)

#' To run some examples type river_sudoang, a class aready loaded
#' }
#' @export
setClass(
  Class = "River",
  representation = representation(
    river = "ANY",
    river_network = "character",
    country = "character",
    area = "character",
    shp = "ANY"
  ),
  prototype = prototype(
    river = data.frame(),
    river_network = character(),
    country = character(),
    area = character()),
  validity = function(object) {
    msg <- character()
    if (length(object@river_network) != 1L) {
      msg <- c(msg, "@river_network must have length 1")
    } else {
      allowed_networks = c("sudoang", "hydrosheds", "amber_salmon")
      if (!(object@river_network %in% allowed_networks)) {
        msg <- c(
          msg,
          sprintf(
            "'source' must be one of: %s",
            paste(shQuote(allowed_networks), collapse = ", ")
          )
        )
      }
    }
    if (any(nchar(object@country) != 2)) {
      msg <- c(msg, "@country must be characters of length 2")
    }
    allowed_cou_codes <- eda3::countrycode$iso2
    wrong_cou_code <- object@country[!object@country %in% allowed_cou_codes]
    if (length(wrong_cou_code) > 0) {
      msg <- c(
        msg,
        sprintf(
          "'object@country' %s is not a valid iso2 code see ? country_code",
          wrong_cou_code
          )
        )
    }
    if (length(msg)) return(msg) else return(TRUE)
  },
  contains = "Eda"
)



#' initialize method for class \linkS4class{River}

#' @param .Object An object of class River
#' @param river_network The name of the river network
#' @param country The Iso2c code of the country
#' @param area Area code
#' @param ... Additional arguments passed to \linkS4class{Eda}
#' @export
setMethod("initialize", "River",
          function(.Object,
                   river_network = as.character(NULL),
                   country = as.character(NULL),
                   area = as.character(NULL),
                   ...
          ) {
            .Object <- callNextMethod(.Object, ...)
            #  It then results in a call to the first inherited method after the current method,
            #  with the arguments to the current method passed down to the next method


            # if (length(area) > 0) {
            #   requete <- new("RequeteDB")
            #   base <- c(
            #     getOption("eda.dbname"),
            #     getOption("eda.host"),
            #     getOption("eda.port"),
            #     getOption("eda.user"),
            #     getOption("eda.password"))
            #   requete@sql <-
            #     paste0("select distinct on (basin) basin from dbeel_rivers.rna")
            #   requete <- stacomirtools::query(requete, base)
            #   the_basins <- requete@query
            #   if (!all(basin %in% the_basins$basin))
            #     stop(paste(
            #       "basin not found=",
            #       basin[!basin %in% the_basins$basin],
            #       " possible values ",
            #       paste(the_basins, collapse = ",")
            #     ))
            # }
            # # check that emu are existing
            # if (length(emu) > 0) {
            #   if(!require(stacomirtools)) stop("stacomirtools needed to initialize BaseEdaRios")
            #   requete <- new("RequeteDB")
            #   base <- c(
            #     getOption("eda.dbname"),
            #     getOption("eda.host"),
            #     getOption("eda.port"),
            #     getOption("eda.user"),
            #     getOption("eda.password"))
            #   requete@sql <-
            #     paste0("select distinct on (emu) emu from dbeel_rivers.rna")
            #   requete <- stacomirtools::query(requete, base)
            #   the_emus <- requete@query
            #   if (!all(emu %in% the_emus$emu))
            #     stop(paste(
            #       "emu not found=",
            #       emu[!emu %in% the_emus$emu],
            #       " possible values ",
            #       paste(the_emus, collapse = ",")
            #     ))
            # }


            # schema <- .Object@schema
            #      rep1 <- schema%in%c("spain","portugal","france","dbeel","dbeel_rivers")
            #	  tx1 <- "You should be using spain or france or portugal, dbeel or dbeel_rivers schema"
            #      if (!rep1) stop(tx1)
            # if (length(zonegeo) > 0) {
            #   if (!all(zonegeo %in% c("all", "Spain", "France", "Portugal", "Sweden", "Finland", "Norway")))
            #     stop(
            #       "zonegeo should be one of 'all','Spain','France','Portugal', 'Sweden', 'Finland', 'Norway' "
            #     )
            #   #if (length(zonegeo)>1) warning ("You are using multiple choices currently developped for emu, not at the national level")
            # }
            #      if (length(basin)>0){
            #      if (!(length(basin)==0) & !(length(emu)==0)) stop("Choose either basin or emu, both cannot be there")
            #       }
            .Object@river_network <- river_network
            .Object@country <- country
            .Object@area <- area
            validObject(.Object)
            .Object
          })

#' @rdname River-class
#' @aliases show,River-method
#' @param object An object of class River
#' @export
setMethod("show", "River", function(object) {
  callNextMethod()
  cat("------\n")
  cat("<River>\n")
  cat("  river_network @river_network: ", object@river_network, "\n", sep = "")
  cat("  river dataset @river:\n")
  cat("    Number of rows: ", nrow(object@river), "\n", sep = "")
  cat("  @shp:\n")
  cat("    Number of rows: ", nrow(object@shp), "\n", sep = "")
  invisible(NULL)
})

