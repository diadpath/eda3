# Global variables for test

# this file is called before testhat so funcion will be available in all test
# https://testthat.r-lib.org/articles/test-fixtures.html#withr-defer-
# if the yaml is present at the root of the project this should read it

env_set_test_eda3 <- function(env = parent.frame()) {
  cred <- read_yaml("credentials.yml")
  base <- as.list(cred)
  assign("base", base, envir=env)
}
