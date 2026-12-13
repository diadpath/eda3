#' @include Eda-Class.R Eda-generics.R
NULL


#' credential file and its use in eda3
#'
#' A credential called `credentials.yml` must be placed at the root of your project.
#' Create it as a text file, it must contain the following structure.
#'
#'  * database: diaspara
#'  * host: 00.000.000.00
#'  * port: 5432
#'  * user: yourusername
#'  * password: ***************
#'
#'  Ask Cedric to create a user and a password to grant you access to the database.
#' @name credentials
#'
NULL


#' Open a DBI connection from the credentials stored in an Eda object
#'
#' @param object an object inheriting from class `Eda`.
#' @return A DBI connection (RPostgres). The caller must disconnect it.
#' @examples
#' \dontrun{
#' # This will also work with inherited classes River ....
#' # new("Eda")
#' # will work if the credentials file is placed at the root of the project,
#' # see ? credentials
#' eda <- new("Eda")
#' con <- eda_connect(eda)
#' dbDisconnect(con)
#' }
#' @rdname eda_connect
#' @export
setMethod("eda_connect", signature = signature("Eda"), definition = function(object, ...) {
  b <- object@base
  DBI::dbConnect(
    drv      = RPostgres::Postgres(),
    host     = b$host,
    dbname   = b$database,
    port     = as.integer(b$port),
    user     = b$user,
    password = b$password
  )
})


