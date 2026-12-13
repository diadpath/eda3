# tests/testthat/test-River.R



# ---- class -----------------------------------------------------------------


test_that("River can be instantiated and is valid", {
  riv <- new("River", river_network = "sudoang", country = "FR")
  expect_s4_class(riv, "River")
  expect_true( validObject(riv))
})

test_that("River validity requires exactly one river_network", {
  expect_error(new("River", river_network = c("sudoang", "hydrosheds")),
               "length 1")
  expect_error(new("River", river_network = character()), "length 1")
})

test_that("River validity rejects unknown networks", {
  expect_error(new("River", river_network = "foo"))
})

test_that("River contructor works", {
  expect_error(River(river_network = "sudaong"))
  expect_no_error(River(river_network = "sudoang"))
  riv <- River(river_network="hydrosheds")
})

test_that("every slot used by the methods is declared", {
  used <- c("river", "river_network", "country", "area", "shp_river", "base", "root_path")
  expect_setequal(setdiff(used, slotNames("River")), character(0))
})

test_that("show works with an empty shp", {
  riv <- new("River", river_network = "sudoang")
  expect_output(show(riv), "<River>")
  expect_output(show(riv), "sudoang")
})


# ----loaddb and connect -----------------------------------------------------

test_that("River can get a connexion to the database",{
    skip_if_not(file.exists(file.path(here::here(), "credentials.yml")), message = "Need a yml to run the connection")
  skip_on_cran()
  riv <- new("River", river_network = "sudoang", country = "FR")
  expect_s4_class( con <- eda_connect(riv),'PqConnection')
  DBI::dbDisconnect(con)
})

test_that("Loaddb method gets some data in the river",{
    skip_if_not(file.exists(file.path(here::here(), "credentials.yml")), message = "Need a yml to run the connection")
  skip_on_cran()
  base_eda <- eda_from_yml()
  riv <- new("River", river_network = "sudoang", country = "FR", base = base_eda)
  riv <- loaddb(riv, schema = "france", table = "rn", selected_eda_columns= c("idsegment", "seaidsegment"))
  expect_s4_class(riv, "River")
  expect_true(nrow(riv@river) > 0)
  })

test_that("Loaddb method gives the sql query when options(eda3.verbose_sql=TRUE)",{
    skip_if_not(file.exists(file.path(here::here(), "credentials.yml")), message = "Need a yml to run the connection")
  skip_on_cran()
  base_eda <- eda_from_yml()
  options(eda3.verbose_sql = TRUE)
  riv <- new("River", river_network = "sudoang", country = "FR", base = base_eda)
  out <- capture.output(
    riv <- loaddb(riv,
           schema = "france",
           table = "rn",
           selected_eda_columns= c("idsegment", "seaidsegment"),
           limit = 10),
    type = "message")
  expect_true(any(grepl("SELECT", out)))
  options(eda3.verbose_sql = FALSE)
})

test_that("Loaddb method gives the system time when option options(eda3.verbose=TRUE) ",{
    skip_if_not(file.exists(file.path(here::here(), "credentials.yml")), message = "Need a yml to run the connection")
  skip_on_cran()
  base_eda <- eda_from_yml()
  riv <- new("River", river_network = "sudoang", country = "FR", base = base_eda)
  riv <- loaddb(riv,
                schema = "france",
                table = "rn",
                selected_eda_columns = c("idsegment", "seaidsegment"),
                limit = 10)
  expect_s4_class(riv, "River")
  expect_true(nrow(riv@river) > 0)
})

test_that("Loaddb works with area",{
    skip_if_not(file.exists(file.path(here::here(), "credentials.yml")), message = "Need a yml to run the connection")
  skip_on_cran()
  base_eda <- eda_from_yml()
  riv <- new("River",
             river_network = "sudoang",
             base = base_eda,
             area = "FR_Bret")
  riv <- loaddb(riv, schema = "dbeel_rivers",
                table = "view_eda23_river",
                selected_eda_columns= c("idsegment", "seaidsegment"),
                limit = 1)

  expect_equal(nrow(riv@river), 1)
})

# ---- distance_sea ----------------------------------------------------------

test_that("distance_sea computes cumulated distances and ltree paths", {
  riv <- river_sudoang
  riv@river$distanceseam <- NA
  riv@river$path <- NA
  nothing <- capture_output(riv <- distance_sea(riv))
  expect_gt(round(sum(riv@river$distanceseam, na.rm = TRUE)),4*10^8)
  expect_equal(riv@river$path[50], "FR200043.FR200046.FR200050")
})


# ---- stream_order ----------------------------------------------------------
test_that("stream_order computes shreve, strahler, surface, distance", {
  riv <- river_sudoang
  expect_no_error(capture_output(riv <- stream_order(riv)))
})

test_that("stream_order: works when setting a ", {
  expect_no_error(capture_output(stream_order(river_sudoang, checksegment = "FR212340")))
})




# ---- loadshp / map ---------------------------------------------------------
test_that("loadshp can be called with the rivect only", {
  skip_if_not(file.exists(file.path(here::here(), "credentials.yml")), message = "Need a yml to run the connection")
  skip_on_cran()
  base_eda <- eda_from_yml()
  riv <- new("River",
             river_network = "sudoang",
             base = base_eda,
             area = "FR_Bret")
  expect_no_error(loadshp(riv,
                          schema = "dbeel_rivers",
                          table = "view_eda23_river",
                          limit = 1))
})

test_that("eda_map method work", {
  expect_no_error(eda_map(river_sudoang, var = "strahler"))
})
test_that("eda_map fails when called with no river or no shp_river", {
  riv <-   river_sudoang
  riv@shp_river <- NULL
  expect_snapshot_error(eda_map(riv, var = "strahler"), class = "error")
  riv <-   river_sudoang
  riv@river <- NULL
  expect_snapshot_error(eda_map(riv, var = "strahler"), class = "error")
})

test_that("map rejects an unknown variable", {
  expect_error(map(make_river(), var = "toto"))
})
