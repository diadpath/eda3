#' @include Electrofishing-Class.R
NULL
#' load method for Sampling , this method will load stations and related segment
#'
#' @return Electrofishing
#' @export
setMethod(
  "loaddb",
  signature = signature("Electrofishing"),
  definition = function(object,
                        schema_river,
                        table_river,
                        selected_eda_columns,
                        joinschema_ele,
                        jointable_ele,
                        schema_ope,
                        table_ope,
                        schema_biol,
                        table_biol,
                        limit = 0) {

    cat("Loading rivers \n")
    #loading rivers
    object <- callNextMethod(object,
                             schema  = schema_river,
                             table = table_river,
                             selected_eda_columns,
                             limit)
    con <- eda_connect(object)
    on.exit(DBI::dbDisconnect(con), add = TRUE)

    # Table joining electrofishing and rivers join_station_river
    cat("Loading join_station_river \n")
    select_clause <- glue::glue_sql("SELECT * ", .con = con)


    if (limit > 0) {
      limit_clause <-  glue::glue_sql("limit {as.integer(limit)}", .con = con)
    } else {
      limit_clause <- DBI::SQL("")
    }

    sql <- glue::glue_sql(
      "{select_clause}\n FROM {`joinschema_ele`}.{`jointable_ele`}\n {limit_clause}",
      .con = con
    )

    .message_if_verbose_sql(sql)
    t1 <- Sys.time()
    object@join_station_river <- DBI::dbGetQuery(con, sql)
    if (isTRUE(getOption("eda3.verbose")))
      cat(paste("time for query (mins)",
                round(difftime(Sys.time(), t1, units = "mins"), 1), "\n"))

    # Operation
    cat("Loading operations \n")
    sql <- glue::glue_sql(
      "{select_clause}\n FROM {`schema_ope`}.{`table_ope`}\n {limit_clause}",
      .con = con
    )

    .message_if_verbose_sql(sql)
    t1 <- Sys.time()
    object@operation <- DBI::dbGetQuery(con, sql)
    if (isTRUE(getOption("eda3.verbose")))
      cat(paste("time for query (mins)",
                round(difftime(Sys.time(), t1, units = "mins"), 1), "\n"))

    # Biological characteristics
    cat("Biological characteristics \n")

    sql <- glue::glue_sql(
      "{select_clause}\n FROM {`schema_biol`}.{`table_biol`}\n {limit_clause}",
      .con = con
    )

    .message_if_verbose_sql(sql)
    t1 <- Sys.time()
    object@biological_characteristics <- DBI::dbGetQuery(con, sql)
    if (isTRUE(getOption("eda3.verbose")))
      cat(paste("time for query (mins)",
                round(difftime(Sys.time(), t1, units = "mins"), 1), "\n"))

    return(object)
  }
)



#' This method will calculate densities using the FSA package
#' @param estimate1pass : should we estimate first pass
#' @return An object of class Electrofishing
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' for debug object <- dbeel
setMethod(
  "calculatedensities",
  signature = signature("Electrofishing"),
  definition = function(object, vvv, estimate1pass = TRUE) {
    if (!"densities" %in% names(vvv))
      vvv$densities <- list()
    vvv$densities[[object@zonegeo]] <- list()
    ele <- object@datadbeel # 16288
    if (!"FSA" %in% installed.packages())
      source("EDACCM/FSA_install_help.R")
    #  CALCULATION OF DENSITIES ---------------------------------------------
    require(FSA)
    ele$NCS <- NA
    ele$LCI <- NA
    ele$UCI <- NA
    ele$p <- NA
    ele$densCS <- NA
    if (!"data_provider" %in% colnames(ele)) {
      ele$data_provider <- ele$ob_dp_name
    }
    # correcting the number of pass
    #TODO correct dbeel
    ele$ef_nbpas[!is.na(ele$nbp2) &
                   (ele$ef_nbpas == 1 & !is.na(ele$ef_nbpas))] <- 2
    ele$ef_nbpas[!is.na(ele$nbp3) &
                   ((ele$ef_nbpas == 1 |
                       ele$ef_nbpas == 2) & !is.na(ele$ef_nbpas))] <-
      2
    ele$nbp2[ele$ef_nbpas == 1] <- NA
    ele$nbp3[ele$ef_nbpas == 1] <- NA
    ele$nbp3[ele$ef_nbpas == 2] <- NA
    ele[rowSums(ele[, c("nbp1", "nbp2", "nbp3")], na.rm = TRUE) == 0, "NCS"] <-
      0
    ele[rowSums(ele[, c("nbp1", "nbp2", "nbp3")], na.rm = TRUE) == 0, "densCS"] <-
      0
    ele[, "totalnumber"] <-
      rowSums(ele[, c("nbp1", "nbp2", "nbp3")], na.rm = TRUE)
    index <- !is.na(ele$nbp2) #If no second passage no calculation
    ele_calc <- subset(ele, index) # 4561
    vvv$densities[[object@zonegeo]]$full_calc_set <-
      table(ele_calc$op_gis_layername)
    ele_noncalc <-
      subset(ele,!index) # 11727 where calculation is not possible
    progres <- winProgressBar(
      title = "progression",
      label = "progression %",
      min = 1,
      max = nrow(ele_calc),
      initial = 1,
      width = 400
    )
    for (i in 1:nrow(ele_calc)) {
      info <-
        sprintf("%d dataset calculation", round(100 * i / nrow(ele_calc)))
      setWinProgressBar(progres, value = i, label = info)
      vec <- ele_calc[i, c("nbp1", "nbp2", "nbp3")]
      vec <- vec[!is.na(vec)]
      if (!all(is.na(vec))) {
        if (sum(vec) == 0) {
          ele_calc$NCS[i] <- 0
        } else {
          p <- removal(vec, method = "CarleStrub")
          ele_calc$NCS[i] <- p$est["No"]
          ele_calc$LCI[i] <- confint(p)[1, 1]
          ele_calc$UCI[i] <- confint(p)[1, 2]
          ele_calc$p[i] <- p$est["p"]
        }
      } else {
        ele_calc$NCS[i] <- NA
      }
    }
    close(progres)
    ele_calc$densCS <- ele_calc$NCS / ele_calc$ef_wetted_area

    #  CALCULATION OF DENSITIES IF SINGLE PASS ---------------------------------------------

    ## MODEL OF EFFICIENCY
    if (estimate1pass) {
      model_data <- ele_calc

      ta <- table(model_data$data_provider)
      # removing all data where less than 10 operations
      tana <- names(ta[ta <= 10])
      model_data <-
        model_data[!model_data$data_provider %in% tana,]
      model_data$source <- model_data$data_provider

      model_data$data_provider <-
        as.factor(model_data$data_provider)
      nco <- length(levels(model_data$data_provider))
      # contrast helmert is used so that the intercept provides the general average over all levels...
      contr <- contr.helmert(nco)
      g0 <-
        glm(p ~ data_provider,
            data = model_data,
            contrasts = list(data_provider = contr))
      average_eff <- coefficients(g0)[1]
      levels(model_data$data_provider)
      ele_noncalc$data_provider <-
        as.factor(ele_noncalc$data_provider)
      testincluded <-
        ele_noncalc$data_provider %in% model_data$data_provider
      # pour ceux qui n'ont pas de correspondance dans le jeu de donnes  prdire on met la moyenne
      ele_noncalc$p[!testincluded] <- average_eff
      ele_noncalc$p[testincluded] <-
        predict(g0, newdata = ele_noncalc[testincluded,])
      vvv$densities[[object@zonegeo]]$nb_two_passages <-
        nrow(ele_calc)
      vvv$densities[[object@zonegeo]]$nb_one_passage <-
        nrow(ele_noncalc)
      vvv$densities[[object@zonegeo]]$average_efficiency <-
        average_eff
      vvv$densities[[object@zonegeo]]$glm <- g0
      cat (sprintf("creating the graph, efficiency_per_data_provider.png in %s", imgwd))
      png(
        str_c(imgwd, "efficiency_per_dataprovider.png"),
        7,
        5,
        units = "in",
        res = 300
      )
      g <-
        ggplot(ele_calc) + geom_point(aes(x = data_provider, y = p), position =
                                        "jitter") +
        geom_boxplot(aes(x = data_provider, y = p),
                     alpha = 0.5,
                     fill = greensudo) +
        geom_hline(
          yintercept = vvv$densities$Spain$glm$coefficients["(Intercept)"],
          col = "red",
          lty = 2
        ) +
        #ggthemes::scale_fill_gdocs("data_provider")+
        theme_bw() +
        xlab("data provider") +
        ggpubr::rotate()

      print(g)
      dev.off()

      # N1 = pN
      # N2 = p(N-N1)= pN-pN1=N1-pN1=N1(1-p)
      # N=N1+N2=N1(2-p)
      ele_noncalc$NCS <- ele_noncalc$nbp1 * (2 - ele_noncalc$p)
      ele_noncalc$densCS <-
        ele_noncalc$NCS / ele_noncalc$ef_wetted_area

    }
    ele <- rbind(ele_calc, ele_noncalc)

    #			png(str_c(ddatawd,"density_and_densityrecalculated"))
    #			g<-ggplot(ele[!is.na(ele$density),])+geom_jitter(aes(x=density,y=densCS, fill=ob_dp_name),pch=21)+
    #                geom_abline(slope=1)+scale_x_continuous(trans = 'sqrt')+
    #                scale_y_continuous(trans="sqrt")
    #			print(g)
    #			dev.off()
    #          when data from the NCS are 0 or NA are there and there is a density in the SIBIC we use it


    test0 <-
      ele$NCS == 0 &
      !is.na(ele$NCS) & ele$density > 0 & !is.na(ele$density)
    test1 <- is.na(ele$NCS) & !is.na(ele$density)

    sum(test0 | test1) # 1224
    ele$densCS[test0 | test1] <- ele$density[test0 | test1]

    #			ggplot(ele)+geom_jitter(aes(x=density,y=densCS, fill=op_gis_layername),pch=21)+
    #                geom_abline(slope=1)+scale_x_continuous(trans = 'sqrt')+
    #                scale_y_continuous(trans="sqrt")


    test <- ele$ef_nbpas >= 2 & is.na(ele$nbp2)
    test[is.na(test)] <- FALSE
    ele[test, "nbp2"] <- 0

    test <- ele$ef_nbpas >= 3 & is.na(ele$nbp3)
    test[is.na(test)] <- FALSE
    ele[test, "nbp3"] <- 0

    test = rowSums(ele[, c("nbp1", "nbp2", "nbp3")], na.rm = TRUE) == 0 &
      is.na(ele$totalnumber)
    ele[test, "totalnumber"] <- 0
    object@datadbeel <- ele
    vvv <<- vvv
    return(object)
  }
)
