#' @include River-Class.R River-utils.R
NULL

#' loaddb method for class Rivers
#'
#'@aliases loaddb-River
#' @note Connection information comes from `object@base` (see class `Eda`) and the
#' method uses the river_network defined in the class. Set `options(eda3.verbose_sql = TRUE)`
#' to print the query, and `options(eda3.verbose = TRUE)` to see other messages.
#' @param object An object of class River
#' @param schema the schema in the database from `schema`.`table`
#' @param table the table in the database from `schema`.`table`
#' @param selected_eda_columns A vector of eda columns following the eda naming
#' @param limit Limit (mainly used for test) default 0
#' @seealso [column_mapping] the column names to be used in further modelling when loading
#' one of the river networks (sudoang,  hydrosheds, amber_salmon)
#' @examples
#' try({
#'   # this code assumes that you have credentials.yml set and a connection to the database
#'   # The credentials point to the diaspara databse, we need to change it.
#'   base_eda <- eda_from_yml()
#'   # this changes the name of base$database to eda2.3
#'   riv <- new("River", river_network = "sudoang", country = "FR", base = base_eda)
#'   # note the columns below must be present in the river format
#'   riv <- loaddb(riv,
#'                  schema = "france",
#'                  table = "rn",
#'                  selected_eda_columns= c("idsegment", "seaidsegment"),
#'                   limit = 10)
#'  # This will load the default view for SUDOANG
#'  riv <- loaddb(riv, schema = "dbeel_rivers",
#'                table = "view_eda23_river",
#'                selected_eda_columns= c("idsegment", "seaidsegment"),
#'                limit = 1)
#' })
#'
#' @return An object of class River with data loaded.
setMethod(
  "loaddb",
  signature = signature("River"),
  definition = function(object,
                        schema,
                        table,
                        selected_eda_columns,
                        limit = 0
  ) {
    if (is.null(selected_eda_columns)) stop("Provide a vector of the selected columns")
    river_network <- object@river_network
    con <- eda_connect(object)
    on.exit(DBI::dbDisconnect(con), add = TRUE)


    select_clause <- .build_select_mapping(
      con,
      selected_eda_columns,
      river_network
    )
    # Build the filters as a list of conditions combined first with WHERE THEN AND
    conditions <- list()
    if (length(object@country) > 0) {
      conditions <- c(conditions,
                        glue::glue_sql("country IN ({object@country*})", .con = con))
    }

    if (length(object@area) > 0) {
      # need to use the name of column corresponding to area within the dataset
      conditions <- c(conditions,
                        glue::glue_sql("area IN ({object@area*})", .con = con))
    }

    if (length(conditions) > 0) {
      where_clause <- glue::glue_sql("WHERE ", glue::glue_sql_collapse(conditions, sep = "\n AND "), .con = con)
    } else {
      where_clause <- DBI::SQL("")
    }

    if (limit > 0) {
      limit_clause <-  glue::glue_sql("limit {as.integer(limit)}", .con = con)
    } else {
      limit_clause <- DBI::SQL("")
    }

    sql <- glue::glue_sql(
      "{select_clause}\n FROM {`schema`}.{`table`}\n {where_clause} \n {limit_clause}",
      .con = con
    )

    .message_if_verbose_sql(sql)
    t1 <- Sys.time()
    object@river <- DBI::dbGetQuery(con, sql)
    if (isTRUE(getOption("eda3.verbose")))
    cat(paste("time for query (mins)",
              round(difftime(Sys.time(), t1, units = "mins"), 1), "\n"))
    return(object)
  }
)




#' loadshp method for class River
#'
#' Fills `@shp_river` with the primary key and the geometry of the river segments.
#' Connection information comes from `object@base`.
#' @param object an object of class River.
#' @param schema the schema in the database from `schema`.`table`
#' @param table the table in the database from `schema`.`table`
#' @param key the primary key inthe th
#' @param geom name of the geometry column default geom.
#' @param limit Default zero used for tests
#' @importFrom stringr str_c
#' @importFrom sf st_read
#' @examples
#' try({
#'  base_eda <- eda_from_yml()
#' riv <- new("River",
#'            river_network = "sudoang",
#'            base = base_eda,
#'            area = "FR_Bret")
#' loadshp(riv,
#'                         schema = "dbeel_rivers",
#'                         table = "view_eda23_river")
#'  })

setMethod(
  "loadshp",
  signature = signature("River"),
  definition = function(object,
                        schema,
                        table,
                        key = "idsegment",
                        geom = "geom",
                        limit = 0) {

    if (is.null(schema)) stop("Schema is empty did you forget to provide a schema argument in the loadshp method ?")
    if (is.null(table)) stop("Table is empty did you forget to provide a schema argument in the loadshp method ?")

    con <- eda_connect(object)
    on.exit(DBI::dbDisconnect(con), add = TRUE) # single disconnect


    conditions <- list()
    if (length(object@country) > 0) {
      conditions <- c(conditions,
                      glue::glue_sql("country IN ({object@country*})", .con = con))
    }

    if (length(object@area) > 0) {
      # need to use the name of column corresponding to area within the dataset
      conditions <- c(conditions,
                      glue::glue_sql("area IN ({object@area*})", .con = con))
    }

    if (length(conditions) > 0) {
      where_clause <- glue::glue_sql("WHERE ", glue::glue_sql_collapse(conditions, sep = "\n AND "), .con = con)
    } else {
      where_clause <- DBI::SQL("")
    }

    if (limit > 0) {
      limit_clause <-  glue::glue_sql("limit {as.integer(limit)}", .con = con)
    } else {
      limit_clause <- DBI::SQL("")
    }

    select_clause <- glue::glue_sql(
      "SELECT r.{`key`}, {`geom`}",
      .con = con
    )

    sql <- glue::glue_sql(
      "{select_clause}\n FROM {`schema`}.{`table`} r\n {where_clause} \n {limit_clause}",
      .con = con
    )

    object@shp_river <- sf::st_read(dsn = con, query = sql)
    return(object)
  }
)

#' Method to calculate the distances from the sea and the path to the sea
#' @param object An object of class \linkS4class{River}
#' @param datafrontier A data frame with columns
#'   \code{distanceseam} and \code{idsegment} identifying segments
#'   located at the border.#'
#'
#' @return An object of class River
#' @author Cedric Briand \email{cedric.briand@@eaux-et-vilaine.bzh}
#' @examples
#' riv <- river_sudoang # get data from existing oject
#' riv@river$distanceseam <- NA
#' riv@river$path <- NA
#'  riv <- distance_sea(riv)
setMethod(
  "distance_sea",
  signature = signature("River"),
  definition = function(object, datafrontier = NULL) {
    # colonnes utiles
    # gid
    # nextdowid l'gid du tronon aval
    # length(m)
    if (!is.null(datafrontier)) {
      if (!all(c("distanceseam", "idsegment") %in% colnames(datafrontier))) {
        stop("colnames distanceseam, and idsegment should be in the data frame datafrontier")
      }
    }
    riosdata <-
      object@river # plus facile pour la dbug d'avoir le nom utilis dans le prg de test

    if (is.null(datafrontier)) {
      troncons_bordure <- riosdata[riosdata$isfrontier, "idsegment"]
    } else {
      troncons_bordure <- datafrontier$idsegment
    }

    # fonction qui renvoit l'index pour extraire de la table riosdata les donnes correspondant aux tronons tr pour une colonne donne
    # tr peut tre rpt mais chaque instance n'a qu'une ligne (cl primaire) dans la table
    mtch <- function(tr, col) {
      return(match(tr, riosdata[, col])[!is.na(match(tr, riosdata[, col]))])
    }
    # fonction qui renvoit logique pour extraire de la table riosdata les donnes correspondant aux tronons tr pour une colonne donne
    # tr ne peut pas avoir de repetitions mais peut correspondre  plusieurs lignes dans riosdata
    drain_in_tr <- function(tr, col) {
      return(riosdata[, col] %in% tr)
    }
    # Creation d'un barre de progression
    progres <- utils::txtProgressBar(
      min = 0,
      max = 1,
      title = "Progress of river mapping",
      label = "Init ...",
      initial = 0,
      style = 3
    )
    troncon_mer <- riosdata[as.logical(riosdata$issea), "idsegment"]
    cur_seg <- c(troncons_bordure, troncon_mer)
    traveled_segments <- c(troncons_bordure, troncon_mer)
    riosdata$distanceseam <- NA
    riosdata$path <- NA
    # first step in the routine uses sea segments and frontier
    riosdata[mtch(troncons_bordure, "idsegment"), "path"] <-
      riosdata[mtch(troncons_bordure, "idsegment"), "idsegment"]
    if (!is.null(datafrontier)) {
      riosdata[mtch(troncons_bordure, "idsegment"), "distanceseam"] <-
        datafrontier$distanceseam
    }
    # it's the same in the ccm the closest ccm segment includes its own distance
    #+ 			riosdata[mtch(troncons_bordure,"idsegment"),"lengthm"]

    riosdata[mtch(troncon_mer, "idsegment"), "distanceseam"] <-
      riosdata[mtch(troncon_mer, "idsegment"), "lengthm"]
    riosdata[mtch(troncon_mer, "idsegment"), "path"] <-
      riosdata[mtch(troncon_mer, "idsegment"), "idsegment"]

    step <- 0
    while (length(cur_seg) != 0) {
      step <- step + 1
      # set progress bar
      utils::setTxtProgressBar(
        progres,
        length(traveled_segments) / nrow(riosdata),
        label = paste(
          "lev=",
          step,
          "sgcur",
          length(cur_seg),
          "segcum",
          length(traveled_segments),
          "/",
          nrow(riosdata)
        )
      )
      # Segments immediately upstream from the current segment.
      upst_seg <-
        riosdata[drain_in_tr(cur_seg, "nextdownidsegment"), "idsegment"]
      # segments immediately downstream from the upstream segments
      # (this is not exactly the same as the previous step
      # as some are not continued upstream...
      # downst_seg can have repeated values....
      downst_seg <-
        riosdata[mtch(upst_seg, "idsegment"), "nextdownidsegment"]
      stopifnot(length(downst_seg) == length(upst_seg))
      # creation des ltree
      riosdata[mtch(upst_seg, "idsegment"), "path"] <-
        str_c(
          riosdata[mtch(downst_seg, "idsegment"), "path"],
          ".",
          riosdata[mtch(upst_seg, "idsegment"), "idsegment"]
        )
      # remplissage des distances

      riosdata[mtch(upst_seg, "idsegment"), "distanceseam"] <-
        riosdata[mtch(downst_seg, "idsegment"), "distanceseam"] +
        riosdata[mtch(upst_seg, "idsegment"), "lengthm"]
      # to avoid going two times in the same place
      # saving the id of traveled segments
      traveled_segments <- unique(c(traveled_segments, upst_seg))
      # loop
      cur_seg <- upst_seg
    } # end while
    close(progres)
    # stopifnot(length(unique(traveled_segments))==nrow(riosdata))
    object@river <- riosdata
    return(object)
  }
)


#' Method to calculate the Shreve order and strahler cumulated water surface
#' @note the function will select upstream segments and process from the source to the sea
#' the column to fill in are called strahler, shreeve and surfacebvm2
#' the surface of the unit bv is stored in surfavebvunitm2
#' @param object An object inheriting from class river
#' @param plot_me  If TRUE graphs are returned, default FALSE.
#' @param checksegment An idsegment (seaidsegment) to check only on a smaller basin,
#'  this will launch a graph from fn_idx_active and a message indicating at what level
#'  this segment is encountered.
#' @importFrom grDevices dev.list dev.set dev.prev dev.off graphics.off
#' @examples
#' stream_order(river_sudoang)
#' # you can set more options with option(eda3.verbose = TRUE)
#' \dontrun{
#' stream_order(river_sudoang, plot_me = FALSE)
#' }
setMethod(
  "stream_order",
  signature = signature("River"),
  definition = function(object,
                        plot_me = FALSE,
                        checksegment = NULL) {


    rios <- object@river
    rios <-
      rios[order(rios$idsegment), ] # As I'm adding later some values from tapply, this is very important
    traveled_segments <- vector()
    upstream_segments <-
      rios$idsegment[(as.logical(rios$issource) &
                        !as.logical(rios$isendoreic)) %in% TRUE]
    seaidsegments <- rios$idsegment[as.logical(rios$issea) %in% TRUE]
    frontieridsegments <-
      rios$idsegment[as.logical(rios$isfrontier) &
                       !is.na(rios$isfrontier) %in% TRUE]
    frontieridsegmentsdownstream <-
      rios$nextdownidsegment[as.logical(rios$isfrontier) %in% TRUE]
    # need also to remove those segments that will be called as nextdownidsegment
    frontieridsegmentsdownstream <-
      frontieridsegmentsdownstream[!is.na(frontieridsegmentsdownstream)]
    mtchup <- rios$idsegment %in% upstream_segments # segments at source


    # here I'm running the international script
    # so I don't have values from stream param such as surface... coming from Italy or swizerland... I'm ignoring those for the moment
    rios$shreeve <- 0
    # rios$shreeve[!as.logical(rios$isfrontier)]<-0 # rank of shreve
    rios$shreeve[mtchup] <- 1 # fill in the sources as shreeve 1

    rios$strahler <- 0
    # rios$strahler[!as.logical(rios$isfrontier)]<-0 # rank of strahler initiated to zero for most except frontier
    rios$strahler[mtchup] <- 1

    rios$surfacebvm2 <- 0
    # rios$surfacebvm2[!as.logical(rios$isfrontier)]<-0
    rios$surfacebvm2[mtchup] <- rios$surfaceunitbvm2[mtchup]

    rios$distancesourcem <- 0
    # rios$distancesourcem[!as.logical(rios$isfrontier)]<-0
    rios$distancesourcem[mtchup] <- rios$lengthm[mtchup]

    mtchup <- rios$idsegment %in% upstream_segments # | rios$idsegment%in%frontieridsegments
    current_segments <- upstream_segments
    if (plot_me) {
      graphics.off()
      nf <- layout(matrix(c(1, 2, 3)))
      # layout.show(nf)
      hist(rios$strahler[current_segments %in% rios$idsegment])
      hist(rios$shreeve[current_segments %in% rios$idsegment])
      hist(log(rios$surfacebvm2[current_segments %in% rios$idsegment]))

      shp <-
        merge(object@shp_river, rios[, c(
          "idsegment",
          "strahler",
          "shreeve",
          "surfacebvm2",
          "distancesourcem"
        )], by = "idsegment")
      grDevices::dev.new()
      graphics::plot(shp[c("strahler")], lwd = 2)
      grDevices::dev.new()
      graphics::plot(shp[c("shreeve")], lwd = 2)
      grDevices::dev.new()
      shp$surfacebvm2 <- shp$surfacebvm2 + 0.1
      graphics::plot(shp[c("surfacebvm2")], logz = TRUE, lwd = 2)
      grDevices::dev.new()
      graphics::plot(shp[c("distancesourcem")], lwd = 2)
      # Sys.sleep(10)
    }

    if (!is.null(checksegment)) {
      theseaidsegment <- rios[rios$idsegment == checksegment, "seaidsegment"]
      grDevices::dev.new()
      nf <- layout(matrix(c(1, 2, 3)))
      # layout.show(nf)
      hist(rios$strahler[current_segments %in% rios$idsegment])
      hist(rios$shreeve[current_segments %in% rios$idsegment])
      hist(log(rios$surfacebvm2[current_segments %in% rios$idsegment]))

      # layout(matrix(1:3),1,3)
      if (is.null(object@shp_river)) stop("Load the shp using loadshp before setting plotme = TRUE")
      shp <-
        merge(object@shp_river, rios[rios$seaidsegment == theseaidsegment &
                                 !is.na(rios$seaidsegment), c(
                                   "idsegment",
                                   "strahler",
                                   "shreeve",
                                   "surfacebvm2",
                                   "distancesourcem"
                                 )], by = "idsegment")
      grDevices::dev.new()
      graphics::plot(shp[c("strahler")])
      grDevices::dev.new()
      graphics::plot(shp[c("shreeve")])
      shp$surfacebvm2 <- shp$surfacebvm2 + 0.1
      grDevices::dev.new()
      graphics::plot(shp[c("surfacebvm2")], logz = TRUE)
      grDevices::dev.new()
      graphics::plot(shp[c("distancesourcem")])
      grDevices::dev.off()
    }
    # initialize variables
    traveled_segments <- current_segments
    i <- 0
    level <- 0
    upstream_segments_left <- upstream_segments
    nb <- length(current_segments)
    countforbreakfinal <- 0

    print("Progress \n")
    progres <- utils::txtProgressBar(
      title = "progress nodes",
      label = "progress nodes",
      initial = 0,
      style = 3
    )
    ###------------------ Loop -------------------------------------------------
    while (length(current_segments) > 0) {
      level <- level + 1
      i <- length(traveled_segments)
      utils::setTxtProgressBar(
        progres,
        i / length(rios$idsegment),
        label = paste(
          "length current seg=",
          length(current_segments),
          "level=",
          level)
      )

      downstream_segments_init <-
        rios$nextdownidsegment[mtchup] # this is now downstream 1 rank from the first segments
      if (!is.null(checksegment)) {
        if (checksegment %in% downstream_segments_init) {
          cat(
            sprintf(
              "segment %s is in downstream segments init at level %s \n",
              checksegment,
              level
            )
          )
        }
      }
      # this is already so when level=1
      upstream_segments <- rios$idsegment[mtchup]
      # test <- 'SP298445'%in%downstream_segments_init | 'PT76749'%in%downstream_segments_init

      # we need to remove NA, frontier, the sea idsegments and the frontier idsegments, here we stop
      nonna <- !is.na(downstream_segments_init)
      # if (level==1){
      # allow frontier segments on the first run
      # nonfrontierdownstream<- rep(TRUE, length(downstream_segments_init))
      # } else {
      # 	nonfrontierdownstream <- !downstream_segments_init%in%frontieridsegmentsdownstream
      # }

      keep <-
        nonna # &  nonfrontierdownstream	 #nonsea & nonfrontier &
      # returns an index calculated based on downstream_segments and indicating which downstreamsegments have all ancestors
      activeidx <- fn_idx_active(rios, mtchup, keep, checksegment)
      # from now on only working with those ancestors
      # test <- 'SP298445'%in%rios$nextdownidsegment[activeidx]| 'PT76749'%in%rios$nextdownidsegment[activeidx]
      # 	if (test) browser()

      sum_shreeve_rank <-
        tapply(rios$shreeve[activeidx], rios$nextdownidsegment[activeidx], sum,
               na.rm =
                 TRUE
        )
      sum_strahler_rank <-
        tapply(rios$strahler[activeidx], rios$nextdownidsegment[activeidx], sumstrahler)
      sum_surfacebvm2 <-
        tapply(rios$surfacebvm2[activeidx], rios$nextdownidsegment[activeidx], sum,
               na.rm =
                 TRUE
        )
      sum_distancesourcem <-
        tapply(rios$distancesourcem[activeidx], rios$nextdownidsegment[activeidx], max)

      # this is now downstream from the previous step, in first line only the segments with all ancestors are keep
      downstream_segments <-
        rios$nextdownidsegment[activeidx] # this is now downstream 1 rank from the first segments
      uk_downstream_segments <- unique(downstream_segments)
      # downstream_segments_left<-unique(downstream_segments_all[!downstream_segments_all%in%uk_downstream_segments])

      # upstream segments where all ancestor are found downstream
      # the following are using as idsegment is a primary keep
      upstream_segments_done <- rios$idsegment[activeidx]
      # upstream segments without all ancestor at this step
      upstream_segments_left <-
        upstream_segments[!upstream_segments %in% upstream_segments_done]


      # mtchdown <- rios$idsegment%in%uk_downstream_segments	# within the entire vector, which are in 'downstream_segments'


      # To take care of routing problems
      # 				if(!sum(mtchdown)==length(sum_shreeve_rank)){
      # 					lostones <-names(sum_shreeve_rank)[!names(sum_shreeve_rank)%in%rios$idsegment[activeidx]]
      # 					sum_shreeve_rank<- sum_shreeve_rank[!names(sum_shreeve_rank)%in%lostones]
      # 					sum_strahler_rank<- sum_strahler_rank[!names(sum_strahler_rank)%in%lostones]
      # 					sum_surfacebvm2<- sum_surfacebvm2[!names(sum_surfacebvm2)%in%lostones]
      # 					warnings(sprintf("level=%s,removed from stream routing %s", level,paste(lostones,collapse=",")))
      # 				}
      nam <- match(names(sum_shreeve_rank), rios$idsegment)
      # if (any(is.na(nam))) stop("NA names these should have been removed by the function before : check")

      # set sheeve and strahler
      rios$shreeve[nam[!is.na(nam)]] <- sum_shreeve_rank[!is.na(nam)]
      rios$strahler[nam[!is.na(nam)]] <- sum_strahler_rank[!is.na(nam)]
      surfaceunitnam <- rios$surfaceunitbvm2[nam[!is.na(nam)]]
      surfaceunitnam[is.na(surfaceunitnam)] <-
        0 # bug in portugal some surface are zero
      rios$surfacebvm2[nam[!is.na(nam)]] <-
        sum_surfacebvm2[!is.na(nam)] + surfaceunitnam
      lengthnam <- rios$lengthm[nam[!is.na(nam)]]
      lengthnam[is.na(lengthnam)] <- 0
      rios$distancesourcem[nam[!is.na(nam)]] <-
        sum_distancesourcem[!is.na(nam)] + lengthnam

      if (plot_me) {
        dev.set(dev.list()[1])
        hist(rios$strahler[current_segments %in% rios$idsegment])
        hist(rios$shreeve[current_segments %in% rios$idsegment])
        hist(log(rios$surfacebvm2[current_segments %in% rios$idsegment]))
        shp <- merge(object@shp_river,
                     rios[
                       ,
                       c(
                         "idsegment",
                         "strahler",
                         "shreeve",
                         "surfacebvm2",
                         "distancesourcem"
                       )
                     ],
                     by = "idsegment"
        )
        grDevices::dev.new()
        graphics::plot(shp[c("strahler")],
                       main = str_c("strahler, level ", level),
                       lwd = 2
        )
        grDevices::dev.new()
        graphics::plot(shp[c("shreeve")],
                       main = str_c("shreeve , level ", level),
                       lwd = 2
        )
        grDevices::dev.new()
        shp$surfacebvm2 <- shp$surfacebvm2 / 10^6 + 0.1
        graphics::plot(
          shp[c("surfacebvm2")],
          logz = TRUE,
          main = str_c("Surface km2 log scale, level ", level),
          lwd = 2
        )
        grDevices::dev.new()
        graphics::plot(shp[c("distancesourcem")],
                       main = str_c("distance source (m) , level ", level),
                       lwd = 2
        )
        # Sys.sleep(2)
      }
      if (!is.null(checksegment)) {
        theupstreamsegments <-
          rios[rios$nextdownidsegment == checksegment &
                 !is.na(rios$nextdownidsegment), "idsegment"]
        # this will display at previous step
        if (any(uk_downstream_segments %in% theupstreamsegments)) {
          theseaidsegment <- rios[rios$idsegment == checksegment, "seaidsegment"]
          shp <- merge(object@shp_river,
                       rios[
                         rios$seaidsegment == theseaidsegment &
                           !is.na(rios$seaidsegment),
                         c(
                           "idsegment",
                           "strahler",
                           "shreeve",
                           "surfacebvm2",
                           "distancesourcem"
                         )
                       ],
                       by = "idsegment"
          )
          grDevices::dev.new()
          graphics::plot(shp[c("strahler")], main = str_c("strahler, level ", level))
          grDevices::dev.new()
          graphics::plot(shp[c("shreeve")], main = str_c("shreeve , level ", level))
          grDevices::dev.new()
          shp$surfacebvm2 <- shp$surfacebvm2 / 10^6 + 0.1
          graphics::plot(shp[c("surfacebvm2")],
                         logz = TRUE,
                         main = str_c("Surface km2 log scale, level ", level)
          )
          grDevices::dev.new()
          graphics::plot(shp[c("distancesourcem")], main = str_c("distance source (m) , level ", level))

        }
      }
      traveled_segments <-
        unique(c(traveled_segments, downstream_segments)) # to change the progress bar in the next loop
      old_current_segments <- current_segments # used for break below
      current_segments <-
        unique(c(uk_downstream_segments, upstream_segments_left))
      nonsea <- !current_segments %in% seaidsegments
      # nonfrontier <- !current_segments%in%frontieridsegments
      current_segments <- current_segments[nonsea]
      mtchup <-
        rios$idsegment %in% current_segments # changing the vector of match to the new level
      oldnb <- nb
      nb <- sum(mtchup)
      if (oldnb == nb &
          identical(old_current_segments, current_segments)) {
        countforbreakfinal <- countforbreakfinal + 1
      }
      if (countforbreakfinal == 2) {
        break
      }
      if (isTRUE(getOption("eda3.verbose"))){
       cat("\n")
       cat(sprintf("remaining upstreamsegments : %i",nb))
      }
    }
    close(progres)
    if (!is.null(checksegment)) {
      theseaidsegment <- rios[rios$idsegment == checksegment, "seaidsegment"]
      shp <- merge(object@shp_river,
                   rios[
                     rios$seaidsegment == theseaidsegment &
                       !is.na(rios$seaidsegment),
                     c(
                       "idsegment",
                       "strahler",
                       "shreeve",
                       "surfacebvm2",
                       "distancesourcem"
                     )
                   ],
                   by = "idsegment"
      )
      grDevices::dev.new()
      graphics::plot(shp[c("strahler")], main = str_c("strahler, level ", level))
      grDevices::dev.new()
      graphics::plot(shp[c("shreeve")], main = str_c("shreeve , level ", level))
      grDevices::dev.new()
      shp$surfacebvm2 <- shp$surfacebvm2 / 10^6 + 0.1
      graphics::plot(shp[c("surfacebvm2")],
                     logz = TRUE,
                     main = str_c("Surface km2 log scale, level ", level)
      )
      grDevices::dev.new()
      graphics::plot(shp[c("distancesourcem")], main = str_c("distance source (m) , level ", level))
    }


    object@river <- rios
    return(object)
  }
)



#' eda_map method for Rivers
#' @note first load the shp corresponding to bv then plots the variable
#' @param object An object of class `River`
#' @param var The name of the variable, one of shreeve or strahler
#' @return NULL
setMethod(
  "eda_map",
  signature = signature("River"),
  definition = function(object,
                        var = c("shreeve", "strahler")) {
    var <- match.arg(var)
    # cat(str_c("1- loading data from postgis using loadshp method ))
    if (is.null(object@river)) stop("river is empty, you probably want to run loaddb first")
    if (is.null(object@shp_river)) stop("shp_river is empty, you probably want to run loadshp first")
    shp <-
      merge(object@shp_river, object@river[, c("idsegment", var)], by = "idsegment")
    graphics::layout(matrix(1:2, ncol = 2, nrow = length(var)))
    graphics::plot(shp[var], breaks = "hclust")
    # sf.colors(10)
    NULL
  }
)

#' get_river method
#' @param object An object of class `River`
#' @return The data frame of rivers
setMethod(
  "get_river",
  signature = signature("River"),
  definition = function(object) {
    object@river
  }
)
