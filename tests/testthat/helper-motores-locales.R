# Una conexion de prueba a cada motor, con el controlador que usa la gente. Se
# saltea si falta el paquete, la clave o el servidor.
.mlo_conectar <- function(motor) {
  skip_if_not_installed("DBI")
  paquete <- switch(
    motor, sqlite = "RSQLite", duckdb = "duckdb", pg = , pg93 = "RPostgres",
    mysql = "RMySQL", mariadb = "RMariaDB", mssql = "odbc"
  )
  skip_if_not_installed(paquete)
  clave <- switch(
    motor, mysql = Sys.getenv("LUPA_MYSQL_PWD"),
    mariadb = Sys.getenv("LUPA_MARIADB_PWD"),
    mssql = Sys.getenv("LUPA_MSSQL_PWD"),
    pg = , pg93 = Sys.getenv("LUPA_PG_PASSWORD", "lupa"), "ninguna"
  )
  if (!nzchar(clave)) skip(paste("falta la clave de", motor))
  con <- tryCatch(switch(
    motor,
    sqlite = DBI::dbConnect(RSQLite::SQLite(), ":memory:"),
    duckdb = DBI::dbConnect(.duckdb_prueba(), dbdir = ":memory:"),
    pg = , pg93 = DBI::dbConnect(
      RPostgres::Postgres(), host = Sys.getenv("LUPA_PG_HOST", "127.0.0.1"),
      port = as.integer(if (motor == "pg") {
        Sys.getenv("LUPA_PG_PORT", "55432")
      } else Sys.getenv("LUPA_PG93_PORT", "55493")),
      user = Sys.getenv("LUPA_PG_USER", "postgres"), password = clave,
      dbname = Sys.getenv("LUPA_PG_DBNAME", "lupa")
    ),
    mysql = DBI::dbConnect(
      RMySQL::MySQL(), host = Sys.getenv("LUPA_MYSQL_HOST", "127.0.0.1"),
      port = as.integer(Sys.getenv("LUPA_MYSQL_PORT", "33307")),
      dbname = Sys.getenv("LUPA_MYSQL_NAME", "lupa"),
      username = Sys.getenv("LUPA_MYSQL_USER", "root"), password = clave
    ),
    mariadb = DBI::dbConnect(
      RMariaDB::MariaDB(), host = Sys.getenv("LUPA_MARIA_HOST", "127.0.0.1"),
      port = as.integer(Sys.getenv("LUPA_MARIA_PORT", "33306")),
      dbname = Sys.getenv("LUPA_MARIA_NAME", "lupa"),
      username = Sys.getenv("LUPA_MARIA_USER", "root"), password = clave
    ),
    mssql = DBI::dbConnect(
      odbc::odbc(), Driver = "FreeTDS",
      Server = Sys.getenv("LUPA_MSSQL_HOST", "127.0.0.1"),
      Port = as.integer(Sys.getenv("LUPA_MSSQL_PORT", "1433")),
      UID = Sys.getenv("LUPA_MSSQL_USER", "sa"), PWD = clave,
      Database = Sys.getenv("LUPA_MSSQL_NAME", "lupa_pruebas"),
      TDS_Version = "8.0", TrustServerCertificate = "yes", timeout = 5
    )
  ), error = function(e) NULL)
  if (is.null(con)) skip(paste(motor, "no disponible"))
  con
}

.mlo_desconectar <- function(con) {
  try(if (inherits(con, "duckdb_connection")) {
    DBI::dbDisconnect(con, shutdown = TRUE)
  } else DBI::dbDisconnect(con), silent = TRUE)
}

.mlo_borrar <- function(con, tablas) {
  for (tabla in tablas) {
    existe <- tryCatch(DBI::dbExistsTable(con, tabla), error = function(e) TRUE)
    if (existe) try(suppressMessages(
      DBI::dbExecute(con, paste("DROP TABLE", tabla))
    ), silent = TRUE)
  }
}

# `codigo(con)` con las tablas borradas antes y despues, aunque falle.
.mlo_con_tablas <- function(motor, tablas, codigo) {
  con <- .mlo_conectar(motor)
  on.exit({
    .mlo_borrar(con, tablas)
    .mlo_desconectar(con)
  })
  .mlo_borrar(con, tablas)
  codigo(con)
}

.mlo_callar <- function(expr) suppressWarnings(suppressMessages(expr))
