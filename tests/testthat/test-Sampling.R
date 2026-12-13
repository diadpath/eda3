# ---- class -----------------------------------------------------------------


test_that("Sampling can be instantiated and is valid", {
  sam <- new("Sampling")
  expect_s4_class(sam, "Sampling")
  expect_true(validObject(sam))
})

test_that("Sampling can be built from constructor and is valid", {
  sam <- Sampling(river_network = "sudoang")
  expect_s4_class(sam, "Sampling")
  expect_true(validObject(sam))
  sam <- Sampling(river_network = "sudoang", area = "FR_Bret")
  expect_s4_class(sam, "Sampling")
  expect_true(validObject(sam))
})

test_that("Sampling validity requires exactly one river_network", {
  expect_error(new("Sampling", river_network = c("sudoang", "hydrosheds")),
               "length 1")
  expect_error(new("Sampling", river_network = character()), "length 1")
})

test_that("Sampling validity rejects unknown networks", {
  expect_error(new("Sampling", river_network = "foo"))
})


test_that("show works ", {
  sam <- new("Sampling", river_network = "sudoang")
  expect_output(show(sam), "<Sampling>")
  expect_output(show(sam), "sudoang")
})
