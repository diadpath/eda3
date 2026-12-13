#' Print the sql query
#'
#' @param ... A list of character
#'
#' @returns nothing called for the side effect of printing the message
#' @noRd
.message_if_verbose_sql <- function(...) {
  if (isTRUE(getOption("eda3.verbose_sql"))) {
    message("SQL query:\n",...)
  }
}

#' Print the sql query
#'
#' @param ... A list of character
#'
#' @returns nothing called for the side effect of printing the message
#' @noRd
.message_if_verbose <- function(...) {
  if (isTRUE(getOption("eda3.verbose"))) {
    message(...)
  }
}


#' Get the data from credentatials as a vector compatible with base format
#'
#' @param env Default runs on parent.frame
#'
#' @returns The base vector
#' @export
#'
#' @examples
#' \dontrun{
#' diaspara_from_yml()
#' }
diaspara_from_yml <- function(env = parent.frame()) {
  cred <- read_yaml(file.path(here::here(),"credentials.yml"))
  base <- as.list(cred)
  return(base)
}

#' et the data from credentatials as a vector compatible with base format, adapted to eda2.3
#'
#' @param env Default runs on parent.frame
#'
#' @returns The base vector
#' @export
#'
#' @examples
#'  \dontrun{
#' eda_from_yml()
#'  }
eda_from_yml <- function(env = parent.frame()) {
  cred <- read_yaml(file.path(here::here(),"credentials.yml"))
  base_eda <- as.list(cred)
  base_eda$database <- "eda2.3"
  return(base_eda)
}



