# ---- class -----------------------------------------------------------------


test_that("Electrofishing can be instantiated and is valid", {
  ele <- new("Electrofishing")
  expect_s4_class(ele, "Electrofishing")
  expect_true(validObject(ele))
})

test_that("Electrofishing can be built from constructor and is valid", {
  ele <- Electrofishing(river_network = "sudoang")
  expect_s4_class(ele, "Electrofishing")
  expect_s4_class(ele, "Sampling")
  expect_s4_class(ele, "River")
  expect_true(validObject(ele))
  ele <- Electrofishing(river_network = "sudoang", area = "FR_Bret")
  expect_s4_class(ele, "Electrofishing")
  expect_true(validObject(ele))
})

test_that("Electrofishing validity requires exactly one river_network", {
  expect_error(new("Electrofishing", river_network = c("sudoang", "hydrosheds")),
               "length 1")
  expect_error(new("Electrofishing", river_network = character()), "length 1")
})


test_that("show works ", {
  ele <- new("Sampling", river_network = "sudoang")
  expect_output(show(ele), "<Sampling>")
  expect_output(show(ele), "sudoang")
})

# ---- loaddb -----------------------------------------------------------------

test_that("Electrofishing can get a connexion to the database",{
  skip_if_not(file.exists(file.path(here::here(), "credentials.yml")), message = "Need a yml to run the connection")
  skip_on_cran()
  riv <- new("Electrofishing", river_network = "sudoang", country = "FR")
  expect_s4_class( con <- eda_connect(riv),'PqConnection')
  DBI::dbDisconnect(con)
})

test_that("Loaddb method gets Electrofishing and river data",{
  skip_if_not(file.exists(file.path(here::here(), "credentials.yml")), message = "Need a yml to run the connection")
  skip_on_cran()
  base_eda <- eda_from_yml()
  # In this test data are loaded from eda2.3 in the future it will be from diaspara ?
  ele <- new("Electrofishing",
             river_network = "sudoang",
             area = "FR_Bret",
             base = base_eda)
  ele <- loaddb(ele,
                schema_river = "dbeel_rivers",
                table_river = "view_eda23_river",
                selected_eda_columns = c("idsegment", "seaidsegment"),
                joinschema_ele = "france",
                jointable_ele = "join_station_rn",
                schema_ope = "sudoang",
                table_ope = "view_electrofishing",
                schema_biol = "sudoang",
                table_biol = "view_electrofishing_size",
                limit = 1)
  expect_s4_class(ele, "River")
  expect_true(nrow(ele@river) > 0)
  expect_true(nrow(ele@join_station_river) > 0)
  expect_true(nrow(ele@operation) > 0)
  expect_true(nrow(ele@biological_characteristics) > 0)
})



