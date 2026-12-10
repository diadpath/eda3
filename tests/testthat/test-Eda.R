good <- list(database = "superchouettedb", host = "localhost", port = 5432,
             user = "moidabord", password = "monpetitsecret")

test_that("Eda is created from a base list", {
  obj <- new("Eda", base = good, root_path = tempdir())
  expect_s4_class(obj, "Eda")
  expect_equal(obj@base$host, "localhost")
})

test_that("Eda is created from credentials.yml", {
  skip_if_not_installed("yaml")
  dir <- withr::local_tempdir()
  yaml::write_yaml(good, file.path(dir, "credentials.yml"))
  obj <- new("Eda", root_path = dir)
  expect_equal(obj@base$database, "superchouettedb")
})

test_that("missing credentials file gives a clear error", {
  dir <- withr::local_tempdir()
  expect_error(new("Eda", root_path = dir), "No `base` supplied")
})

test_that("validity catches bad base", {
  expect_error(new("Eda", base = as.list(unlist(good)[-1])), "database")
  bad <- good; bad$port <- "x" # A character
  expect_error(new("Eda", base = bad), "port")
})

test_that("show hides the password", {
  obj <- new("Eda", base = good, root_path = tempdir())
  out <- capture.output(show(obj))
  # there shouldn't be anything other than stars in the show method
  expect_false(any(grepl("^\\s*password:\\s*[^*]+$", out[grepl("password", out)])))
  expect_true(any(grepl("^\\s*password: \\*{4}$", out)))
})


test_that("Test eda3 connects with the database",{
  skip_on_cran()
  # when running in test env, the credentials won't be ther
  skip_if_not(file.exists(file.path(here::here(),"credentials.yml")))
  base <- diaspara_from_yml() # in helper this will load the yml at the base and load "base"
  # in the environment
  eda <- new("Eda", base = base)
  con <- eda_connect(eda)
  expect_s4_class(con,'PqConnection')
  # same without setting base
  base_eda <- eda_from_yml() # in helper this will load the yml at the base and load "base"
  # in the environment
  eda <- new("Eda", base = base_eda)
  con <- eda_connect(eda)
  expect_s4_class(con,'PqConnection')

  eda <- new("Eda")
  con <- eda_connect(eda)
  expect_s4_class(con,'PqConnection')
  DBI::dbDisconnect(con)
}
)
