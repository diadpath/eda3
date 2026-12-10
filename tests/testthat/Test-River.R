# tests/testthat/test-River.R
library(testthat)

# ---- fixtures --------------------------------------------------------------
# A, B -> C ; C, D -> E ; E -> S (sea)
make_rios <- function() {
  data.frame(
    idsegment         = c("A", "B", "C", "D", "E", "S"),
    nextdownidsegment = c("C", "C", "E", "E", "S", NA),
    lengthm           = c(10, 20, 5, 7, 3, 100),
    surfaceunitbvm2   = c(1, 2, 0.5, 1, 0.1, 0),
    issource          = c(TRUE, TRUE, FALSE, TRUE, FALSE, FALSE),
    isendoreic        = FALSE,
    issea             = c(rep(FALSE, 5), TRUE),
    isfrontier        = FALSE,
    stringsAsFactors  = FALSE
  )
}

make_river <- function(data = make_rios()) {
  obj <- new("River", river_network = "sudoang")
  obj@data <- data
  obj
}

# progress bars / print() write to stdout: keep the test log clean
quiet <- function(expr) {
  res <- NULL
  utils::capture.output(res <- expr)
  res
}
val <- function(d, id, col) d[[col]][d$idsegment == id]

# ---- class -----------------------------------------------------------------

context("Class river")

test_that("River can be instantiated and is valid", {
  env_set_test_eda3()
  obj <- new("River", river_network = "sudoang", country = "France")
  expect_s4_class(obj, "River")
  expect_true(validObject(obj))
})

test_that("River validity requires exactly one river_network", {
  expect_error(new("River", river_network = c("sudoang", "hydrosheds")),
               "length 1")
  expect_error(new("River", river_network = character()), "length 1")
})

test_that("River validity rejects unknown networks", {
  expect_error(new("River", river_network = "foo"))
})

test_that("every slot used by the methods is declared", {
  used <- c("river", "river_network", "country", "area", "shp", "base", "root_path")
  expect_setequal(setdiff(used, slotNames("River")), character(0))
})

test_that("show works with an empty shp", {
  obj <- new("River", river_network = "sudoang")
  expect_output(show(obj), "<River>")
  expect_output(show(obj), "sudoang")
})

context("Methods for class river")

# ----loaddb and connect -----------------------------------------------------

test_that("River can get a connexion to the database",{
  obj <- new("River", river_network = "sudoang", country = "France")
  expect_s4_class( con <- eda_connect(obj),'PqConnection')
  DBI::dbDisconnect(con)
})

test_that("Loaddb method",{
  obj <- new("River", river_network = "sudoang", country = "France")
  loaddb(obj, schema = "France", table = "rn", selected_eda_columns= c("idsegment", "seaidsegment"))
  DBI::dbDisconnect(con)
})


# ---- distance_sea ----------------------------------------------------------
test_that("distance_sea computes cumulated distances and ltree paths", {
  res <- quiet(distance_sea(make_river()))
  d <- res@data
  expect_equal(val(d, "S", "distanceseam"), 100)
  expect_equal(val(d, "E", "distanceseam"), 103)
  expect_equal(val(d, "C", "distanceseam"), 108)
  expect_equal(val(d, "D", "distanceseam"), 110)
  expect_equal(val(d, "A", "distanceseam"), 118)
  expect_equal(val(d, "B", "distanceseam"), 128)
  expect_equal(val(d, "S", "path"), "S")
  expect_equal(val(d, "A", "path"), "S.E.C.A")
  expect_equal(val(d, "D", "path"), "S.E.D")
})

test_that("distance_sea stores traveled segments", {
  res <- quiet(distance_sea(make_river()))
  expect_setequal(res@traveled_segments, c("A", "B", "C", "D", "E", "S"))
})

test_that("distance_sea validates datafrontier", {
  expect_error(quiet(distance_sea(make_river(), data.frame(a = 1))),
               "distanceseam")
})

test_that("distance_sea uses the distance given for frontier segments", {
  d <- make_rios()
  d$isfrontier[d$idsegment == "D"] <- TRUE
  df <- data.frame(idsegment = "D", distanceseam = 500)
  res <- quiet(distance_sea(make_river(d), df))@data
  expect_equal(val(res, "D", "distanceseam"), 500)
})

test_that("distance_sea tolerates NA in isfrontier", {
  d <- make_rios(); d$isfrontier[1] <- NA
  expect_no_error(quiet(distance_sea(make_river(d))))
})

test_that("distance_sea terminates on a cyclic network", {
  skip("enable once a cycle guard is implemented")
  d <- make_rios(); d$nextdownidsegment[d$idsegment == "S"] <- "E"
  R.utils::withTimeout(quiet(distance_sea(make_river(d))), timeout = 5)
})

# ---- stream_order ----------------------------------------------------------
test_that("stream_order computes shreve, strahler, surface, distance", {
  res <- quiet(stream_order(make_river(), silent = TRUE))@data
  expect_equal(res$shreeve[match(c("A", "B", "C", "D", "E", "S"), res$idsegment)],
               c(1, 1, 2, 1, 3, 3))
  expect_equal(res$strahler[match(c("A", "B", "C", "D", "E", "S"), res$idsegment)],
               c(1, 1, 2, 1, 2, 2))
  expect_equal(val(res, "C", "surfacebvm2"), 3.5)
  expect_equal(val(res, "E", "surfacebvm2"), 4.6)
  expect_equal(val(res, "C", "distancesourcem"), 25)
  expect_equal(val(res, "E", "distancesourcem"), 28)
})

test_that("stream_order: confluence of unequal orders keeps the max", {
  # E receives C (strahler 2) and D (strahler 1) -> 2, not 3
  res <- quiet(stream_order(make_river()))@data
  expect_equal(val(res, "E", "strahler"), 2)
})

test_that("stream_order does not need a Windows progress bar", {
  skip_on_os("windows")
  expect_no_error(quiet(stream_order(make_river())))
})

test_that("stream_order handles NA in isendoreic / issea", {
  d <- make_rios(); d$isendoreic[2] <- NA
  expect_no_error(quiet(stream_order(make_river(d))))
  d <- make_rios(); d$issea[1] <- NA
  expect_no_error(quiet(stream_order(make_river(d))))
})

test_that("stream_order handles an NA unit surface (treated as 0)", {
  d <- make_rios(); d$surfaceunitbvm2[3] <- NA   # C
  res <- quiet(stream_order(make_river(d)))@data
  expect_equal(val(res, "C", "surfacebvm2"), 3)
})

test_that("stream_order does not alter the number of rows", {
  res <- quiet(stream_order(make_river()))@data
  expect_equal(nrow(res), 6L)
})

# ---- silver_eel_production -------------------------------------------------
make_silver_river <- function() {
  d <- make_rios()
  pcols <- c("pfemale300450", "pfemale450600", "pfemale600750", "pfemale750",
             "pmale150300", "pmale300450", "pmale450600", "psilver150300",
             "psilver300450", "psilver450600", "psilver600750", "psilver750",
             "psilver")
  for (p in pcols) d[[p]] <- 0
  d$psilver <- 0.5
  d$psilver300450 <- 0.5
  d$density <- 2
  d$wettedsurfacem2 <- 10
  d$wettedsurfaceotherm2 <- NA_real_   # must be treated as 0
  d$coeffwettedsurfaceother <- NA_real_
  make_river(d)
}

test_that("silver_eel_production computes n and cumulated n", {
  res <- quiet(silver_eel_production(make_silver_river()))@data
  expect_equal(val(res, "A", "nsilver"), 10)         # 0.5 * 2 * 10
  expect_equal(val(res, "C", "cnsilver"), 30)        # A + B + C
  expect_equal(val(res, "E", "cnsilver"), 50)        # C + D + E
  expect_equal(val(res, "S", "cnsilver"), 60)
  expect_equal(val(res, "E", "cnsilver300450"), 50)
})

test_that("silver_eel_production: classes sum to the total", {
  res <- quiet(silver_eel_production(make_silver_river()))@data
  expect_equal(res$cnsilver300450, res$cnsilver)
})

test_that("silver_eel_production fails clearly when columns are missing", {
  d <- make_silver_river()
  d@data$density <- NULL
  expect_error(quiet(silver_eel_production(d)))
})

test_that("silver_eel_production does not need a Windows progress bar", {
  skip_on_os("windows")
  expect_no_error(quiet(silver_eel_production(make_silver_river())))
})

# ---- loaddb (SQLite in memory + mocked helpers) -----------------------------
test_that("loaddb builds a valid query with FROM and ORDER BY (EXPECTED TO FAIL TODAY)", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  DBI::dbWriteTable(con, "rn",
                    data.frame(idsegment = c("A", "B"),
                               country = c("FR", "SP")))
  local_mocked_bindings(
    .eda_connect          = function(object) con,
    .build_select_mapping = function(con, cols, network) "idsegment",
    .eda_country          = function(x) "FR",
    .package = "eda3"
  )
  obj <- new("River", river_network = "sudoang", country = "France")
  out <- quiet(loaddb(obj, selected_eda_columns = "idsegment"))
  expect_equal(nrow(out@data), 1L)
  expect_equal(out@data$idsegment, "A")
})

# ---- loadshp / map ---------------------------------------------------------
test_that("loadshp can be called with the object only (used by stream_order and map)", {
  skip("needs a PostGIS test database; run in integration tests")
  expect_no_error(loadshp(make_river()))
})

test_that("map rejects an unknown variable", {
  expect_error(map(make_river(), var = "foo"))
})
