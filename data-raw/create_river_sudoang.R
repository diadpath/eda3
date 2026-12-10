river_sudoang <- new("River", river_network = "sudoang")
# this is a bit like what was loaded by the loaddb method in eda 2.3
loaddb(river_sudoang, schema = "dbeel_rivers", table = "view_eda23_river",
       selected_eda_columns =
         c("idsegment", "lengthm", "nextdownidsegment", "path", "issea",
           "seaidsegment", "isfrontier", "issource", "isendoreic",
           "isinternational", "emu", "basin", "cumnbdam", "medianflowm3ps",
           "surfaceunitbvm2", "surfacebvm2", "strahler", "shreeve", "codesea",
           "riverwidthm", "wettedsurfacem2", "wettedsurfaceotherm2",
           "lengthriverm", "cumheightdam", "slope", "dis_m3_pyr_riveratlas",
           "drought", "area_sudo", "dist_from_gibraltar_km"))
