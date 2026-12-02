# DB connection
# con <- DBI::dbConnect(RPostgres::Postgres(), dbname = "your_db", ...)

db_postgis <- function() {
  con <- dbConnect(
    RPostgres::Postgres(),
    host = db_config$host,
    port = db_config$port,
    dbname = db_config$dbname,
    user = db_config$user,
    password = db_config$password
  )
  return(con)
}