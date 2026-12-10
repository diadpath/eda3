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
      stop(sprintf("column %s required in River@river to calculate the Silver eel production", paste(missing, collapse = ", ")))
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
      activeidx <- fn_idx_active(mtchup, keep, checksegment)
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
