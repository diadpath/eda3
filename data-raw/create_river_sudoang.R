river_sudoang <- new("River", river_network = "sudoang",
                     area = c("FR_Bret", "Fr_Loir"),
                     base = base_eda)
# this is a bit like what was loaded by the loaddb method in eda 2.3
base_eda <- eda_from_yml()
river_sudoang <- loaddb(river_sudoang, schema = "dbeel_rivers", table = "view_eda23_river",
       selected_eda_columns =
         c("idsegment", "lengthm", "nextdownidsegment", "downstreamids", "issea",
           "seaidsegment", "isfrontier", "issource", "isendoreic",
           "isinternational", "area", "basin", "cumnbdam", "medianflowm3ps",
           "surfaceunitbvm2", "surfacebvm2", "strahler", "shreeve", "searegion",
           "riverwidthm", "wettedsurfacem2", "wettedsurfaceotherm2",
           "lengthriverm", "cumheightdam", "slope", "dis_m3_pyr_riveratlas",
           "drought", "area_sudo", "dist_from_gibraltar_km"),
       )
river_sudoang <- loadshp(river_sudoang, schema = "dbeel_rivers", table = "view_eda23_river")
river_sudoang@base$password <- "*********"
river_sudoang@base$host <- "*********"
river_sudoang@base$user <- "*********"
usethis::use_data(river_sudoang, overwrite = TRUE)
# see data-river_sudoang.R
# cat(paste0("#'   \\item{", paste(colnames(river_sudoang@river), collapse = "}{  }\n #'   \\item{"),"}{  }"))
