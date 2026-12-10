#' @include River-Class.R River-utils.R  Eda-Class.R Eda-generics.R
NULL

#' loaddb method for class Rivers
#'
#' @note Connection information comes from `object@base` (see class `Eda`) and the
#' method uses the river_network defined in the class.
#' @param object An object of class River
#' @param schema the schema in the database from `schema`.`table`
#' @param table the table in the database from `schema`.`table`
#' @param selected_eda_columns A vector of eda columns following the eda naming
#' convention (see `column_mapping`) to be used in further modelling when loading
#' one of the river networks
#' default sudoang, possible values hydrosheds
#' @return An object of class River with data loaded.
setMethod(
  "loaddb",
  signature = signature("River"),
  definition = function(object,
                        schema,
                        table,
                        selected_eda_columns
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
      select <- glue::glue_sql(
      "SELECT  {select_clause}",
      .con = con)

    # Build the filters as a list of conditions combined first with WHERE THEN AND



    message(paste(sql, "\n"))
    t1 <- Sys.time()
    object@river <- DBI::dbGetQuery(con, sql)

    cat(paste("time for query (mins)",
              round(difftime(Sys.time(), t1, units = "mins"), 1), "\n"))
    return(object)
  }
)




#' loadshp method for class River
#'
#' Fills `@shp` with the primary key and the geometry of the river segments.
#' Connection information comes from `object@base`.
#' @param object an object of class River.
#' @param schema the schema in the database from `schema`.`table`
#' @param table the table in the database from `schema`.`table`
#' @param key the primary key inthe th
#' @param geom name of the geometry column default geom.
#' @importFrom stringr str_c
#' @importFrom sf st_read
setMethod(
  "loadshp",
  signature = signature("River"),
  definition = function(object,
                        schema,
                        table,
                        key = "idsegment",
                        geom = "geom") {
    con <- .eda_connect(object)
    on.exit(DBI::dbDisconnect(con), add = TRUE) # single disconnect

    country    <- object@country
    area <- object@area
    country   <- .eda_country(object@country) # see River-utils.R


    select <- glue::glue_sql(
      "SELECT r.{`key`}, {`geom`} FROM {`schema`}.{`table`} r",
       .con = con
    )
    where <- if (length(country) > 0L) {
      glue::glue_sql(" WHERE country IN ({country*})", .con = con)
    } else {
      " WHERE TRUE"
    }
    and1 <- if (length(area) > 0L) {
      glue::glue_sql(" AND area IN ({area*})", .con = con)
    } else {
      " AND TRUE"
    }
    query <- paste0(select, where, and1)
    object@shp <- sf::st_read(dsn = con, query = query)
    return(object)
  }
)

#' Method to calculate the distances from the sea
#' @param object An object of class `River`
#' @param datafrontier A data frame with distanceseam and idsegment identifying idegment localted at the border.
#' @return An object of class River
#' @author Cedric Briand \email{cedric.briand@@eaux-et-vilaine.bzh}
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
    progres <- txtProgressBar(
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
    # browser()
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
      utils::settxtProgressBar(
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
    object@traveled_segments <- traveled_segments
    return(object)
  }
)


#' Method to calculate the Shreve order and strahler cumulated water surface
#' @note the function will select upstream segments and process from the source to the sea
#' the column to fill in are called strahler, shreeve and surfacebvm2
#' the surface of the unit bv is stored in surfavebvunitm2
#' @param plot_me If TRUE graphs are returned
#' @param from the first line
#' @param to the last line
#' @param checksegment An idsegment to check, this will launch a graph of all the basin, provide
#' outputs from .fn_idx_active and a message indicating at what level this segment is encountered.
#' @importFrom grDevices dev.list dev.set dev.prev dev.off graphics.off
setMethod(
  "stream_order",
  signature = signature("River"),
  definition = function(object,
                        plot_me = TRUE,
                        from = 1,
                        to = nrow(object@river),
                        checksegment = NULL) {
    progres <- utils::txtProgressBar(
      title = "progression noeuds",
      initial = 0,
      style = 3
    )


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
    if (!plot_me) {
      graphics.off()
      nf <- layout(matrix(c(1, 2, 3)))
      # layout.show(nf)
      hist(rios$strahler[current_segments %in% rios$idsegment])
      hist(rios$shreeve[current_segments %in% rios$idsegment])
      hist(log(rios$surfacebvm2[current_segments %in% rios$idsegment]))

      # layout(matrix(1:3),1,3)
      object <-
        loadshp(object) # remplit le @shp avec juste id_segment et geom
      shp <-
        merge(object@shp, rios[, c(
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
      object <-
        loadshp(object) # remplit le @shp avec juste id_segment et geom
      shp <-
        merge(object@shp, rios[rios$seaidsegment == theseaidsegment &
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
    print("sum of upstream segments")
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
          level
        )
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
      activeidx <- .fn_idx_active(mtchup, keep, checksegment)
      # from now on only working with those ancestors
      # test <- 'SP298445'%in%rios$nextdownidsegment[activeidx]| 'PT76749'%in%rios$nextdownidsegment[activeidx]
      # 	if (test) browser()

      sum_shreeve_rank <-
        tapply(rios$shreeve[activeidx], rios$nextdownidsegment[activeidx], sum,
               na.rm =
                 TRUE
        )
      sum_strahler_rank <-
        tapply(rios$strahler[activeidx], rios$nextdownidsegment[activeidx], .sumstrahler)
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

      if (!plot_me) {
        dev.set(dev.list()[1])
        hist(rios$strahler[current_segments %in% rios$idsegment])
        hist(rios$shreeve[current_segments %in% rios$idsegment])
        hist(log(rios$surfacebvm2[current_segments %in% rios$idsegment]))
        shp <- merge(object@shp,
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
        grDevices::dev.set(grDevices::dev.next())
        graphics::plot(shp[c("strahler")],
             main = str_c("strahler, level ", level),
             lwd = 2
        )
        grDevices::dev.set(grDevices::dev.next())
        graphics::plot(shp[c("shreeve")],
             main = str_c("shreeve , level ", level),
             lwd = 2
        )
        grDevices::dev.set(grDevices::dev.next())
        shp$surfacebvm2 <- shp$surfacebvm2 / 10^6 + 0.1
        graphics::plot(
          shp[c("surfacebvm2")],
          logz = TRUE,
          main = str_c("Surface km2 log scale, level ", level),
          lwd = 2
        )
        dev.set(dev.next())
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
          shp <- merge(object@shp,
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
          # browser()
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
      print(nb)
    }
    close(progres)
    if (!is.null(checksegment)) {
      theseaidsegment <- rios[rios$idsegment == checksegment, "seaidsegment"]
      shp <- merge(object@shp,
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


#' Method to calculate the silver eel production, adapted from stream_order
#' @note the function will select upstream segments and process from the source to the sea
#' @param object an object of class `River`
#' @param checksegment A vector of idsegments for which a check
#' the column to fill

#' @return River
#' pour debug
#' object<-rios_surf
#' @importFrom utils txtProgressBar setTxtProgressBar
#'
setMethod(
  "silver_eel_production",
  signature = signature("River"),
  definition = function(object, checksegment = NULL) {
    progres <- utils::txtProgressBar(
      title = "progression noeuds",
      initial = 0,
      style = 3
    )

    required <- c("nextdownidsegment",
               "wettedsurfaceotherm2",
               "wettedsurfacem2",
               "isfrontier",
               "isendoreic",
               "isea")
    missing <- required[!required %in% colnames(object@river)]
    if (length(missing) > 0){
      stop(sprintf("column %s required in River@river to calculate the Silver eel production", paste(missisng, collapse = ", ")))
    }

    rios <- object@river
    rios <-
      rios[order(rios$idsegment), ] # As I'm adding later some values from tapply, this is very important
    traveled_segments <- vector()
    upstream_segments <-
      rios$idsegment[(as.logical(rios$issource) &
                        !as.logical(rios$isendoreic))]
    seaidsegments <- rios$idsegment[as.logical(rios$issea)]
    frontieridsegments <-
      rios$idsegment[as.logical(rios$isfrontier) &
                       !is.na(rios$isfrontier)]
    frontieridsegmentsdownstream <-
      rios$nextdownidsegment[as.logical(rios$isfrontier)]
    # need also to remove those segments that will be called as nextdownidsegment
    frontieridsegmentsdownstream <-
      frontieridsegmentsdownstream[!is.na(frontieridsegmentsdownstream)]
    mtchup <- rios$idsegment %in% upstream_segments

    # calculation nsilver in many categories
    rios$wettedsurfaceotherm2[is.na(rios$wettedsurfaceotherm2)] <- 0
    rios$wettedsurfacem2[is.na(rios$wettedsurfacem2)] <- 0
    rios$coeffwettedsurfaceother[is.na(rios$coeffwettedsurfaceother)] <-  1
    classes <- c("female300450",
                 "female450600",
                 "female600750",
                 "female750",
                 "male150300",
                 "male300450",
                 "male450600",
                 "nsilver150300",
                 "nsilver300450",
                 "nsilver450600",
                 "nsilver600750",
                 "nsilver750",
                 "nsilver")
    eff <- rios$density * (rios$wettedsurfaceotherm2 * rios$coeffwettedsurfaceother +
                             rios$wettedsurfacem2)
    for (cl in classes) rios[[stringr::str_c("n", cl)]] <- rios[[stringr::str_c("p", cl)]] * eff


    # to check that sums are OK
    # ex(head(cbind(rios[,c("psilver150300","psilver300450", "psilver450600","psilver600750","psilver750")],rios$psilver),50))

    # here I'm running the international script
    # so I don't have values from stream param such as surface... coming from Italy or swizerland... I'm ignoring those for the moment

    # cumulated numbers init with 0

    rios$cnfemale300450 <- 0
    rios$cnfemale450600 <- 0
    rios$cnfemale600750 <- 0
    rios$cnfemale750 <- 0
    rios$cnmale150300 <- 0
    rios$cnmale300450 <- 0
    rios$cnmale450600 <- 0
    rios$cnsilver150300 <- 0
    rios$cnsilver300450 <- 0
    rios$cnsilver450600 <- 0
    rios$cnsilver600750 <- 0
    rios$cnsilver750 <- 0
    rios$cnsilver <- 0

    rios$cnfemale300450[mtchup] <- rios$nfemale300450[mtchup]
    rios$cnfemale450600[mtchup] <- rios$nfemale450600[mtchup]
    rios$cnfemale600750[mtchup] <- rios$nfemale600750[mtchup]
    rios$cnfemale750[mtchup] <- rios$nfemale750[mtchup]
    rios$cnmale150300[mtchup] <- rios$nmale150300[mtchup]
    rios$cnmale300450[mtchup] <- rios$nmale300450[mtchup]
    rios$cnmale450600[mtchup] <- rios$nmale450600[mtchup]
    rios$cnsilver150300[mtchup] <- rios$nsilver150300[mtchup]
    rios$cnsilver300450[mtchup] <- rios$nsilver300450[mtchup]
    rios$cnsilver450600[mtchup] <- rios$nsilver450600[mtchup]
    rios$cnsilver600750[mtchup] <- rios$nsilver600750[mtchup]
    rios$cnsilver750[mtchup] <- rios$nsilver750[mtchup]
    rios$cnsilver[mtchup] <- rios$nsilver[mtchup]

    mtchup <- rios$idsegment %in% upstream_segments
    current_segments <- upstream_segments

    # initialize variables
    traveled_segments <- current_segments
    i <- 0
    level <- 0
    upstream_segments_left <- upstream_segments
    nb <- length(current_segments)
    countforbreakfinal <- 0
    print("sum of upstream segments")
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
          level
        )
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
      activeidx <- .fn_idx_active(mtchup, keep, checksegment)
      # from now on only working with those ancestors
      # test <- 'SP298445'%in%rios$nextdownidsegment[activeidx]| 'PT76749'%in%rios$nextdownidsegment[activeidx]
      # 	if (test) browser()



      # this is now downstream from the previous step, in first line only the segments with all ancestors are kept
      downstream_segments <-
        rios$nextdownidsegment[activeidx] # this is now downstream 1 rank from the first segments
      uk_downstream_segments <- unique(downstream_segments)
      # downstream_segments_left<-unique(downstream_segments_all[!downstream_segments_all%in%uk_downstream_segments])

      # upstream segments where all ancestor are found downstream
      # the following are using idsegment as a primary key
      upstream_segments_done <- rios$idsegment[activeidx]
      # upstream segments without all ancestor at this step
      upstream_segments_left <-
        upstream_segments[!upstream_segments %in% upstream_segments_done]


      # mtchdown <- rios$idsegment%in%uk_downstream_segments	# within the entire vector, which are in 'downstream_segments'



      # if (any(is.na(nam))) stop("NA names these should have been removed by the function before : check")

      # calculate cumulated values

      fncalccumul <- function(rios, lab, cumlab) {
        sum_silver_upstream <-
          tapply(rios[, cumlab][activeidx], rios$nextdownidsegment[activeidx], sum,
                 na.rm =
                   TRUE
          )

        nam <- match(names(sum_silver_upstream), rios$idsegment)
        sum_silver_upstream <- sum_silver_upstream[!is.na(nam)]



        silver_current <- rios[, lab][nam]
        silver_current[is.na(silver_current)] <- 0
        silver_current <- silver_current[!is.na(nam)]

        nam <- nam[!is.na(nam)]
        rios[, cumlab][nam] <- sum_silver_upstream + silver_current
        return(rios)
      }

      thelabs <- c(
        "nfemale300450",
        "nfemale450600",
        "nfemale600750",
        "nfemale750",
        "nmale150300",
        "nmale300450",
        "nmale450600",
        "nsilver150300",
        "nsilver300450",
        "nsilver450600",
        "nsilver600750",
        "nsilver750",
        "nsilver"
      )

      thecumlabs <- c(
        "cnfemale300450",
        "cnfemale450600",
        "cnfemale600750",
        "cnfemale750",
        "cnmale150300",
        "cnmale300450",
        "cnmale450600",
        "cnsilver150300",
        "cnsilver300450",
        "cnsilver450600",
        "cnsilver600750",
        "cnsilver750",
        "cnsilver"
      )

      for (i in seq_along(thelabs)) {
        thelab <- thelabs[i]
        thecumlab <- thecumlabs[i]
        rios <- fncalccumul(rios, lab = thelab, cumlab = thecumlab)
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
      print(nb)
    }
    close(progres)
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
    object <-
      loadshp(object) # fills  @shp with just idsegment and geom
    shp <-
      merge(object@shp, object@river[, c("idsegment", var)], by = "idsegment")
    graphics::layout(matrix(1:2, ncol = 2, nrow = length(var)))
    graphics::plot(shp[var], breaks = "hclust")
    # sf.colors(10)
    NULL
  }
)

#' eda_river method
#' @param object An object of class `River`
#' @return The data frame of rivers
setMethod(
  "eda_river",
  signature = signature("River"),
  definition = function(object, ...) {
    object@river
  }
)
