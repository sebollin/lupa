# SQL Server: una tabla con un punto dentro del nombre ([a.b]) conserva en
# medir_dbi() los tipos y la identidad del catalogo: la consulta de columnas
# busca la tabla con el mismo nombre citado con que se la lee, y no `a.b`, que
# el motor entiende como la tabla `b` del esquema `a`. Se saltea sin el motor.
testthat::skip_on_cran()
skip_if_not_installed("DBI")
skip_if_not_installed("odbc")

.pmss_conectar <- function() {
  clave <- Sys.getenv("LUPA_MSSQL_PWD", unset = "")
  skip_if(!nzchar(clave), "Sin clave de SQL Server.")
  con <- tryCatch(DBI::dbConnect(
    odbc::odbc(), Driver = "FreeTDS",
    Server = Sys.getenv("LUPA_MSSQL_HOST", "127.0.0.1"),
    Port = as.integer(Sys.getenv("LUPA_MSSQL_PORT", "1433")),
    UID = Sys.getenv("LUPA_MSSQL_USER", "sa"), PWD = clave,
    Database = Sys.getenv("LUPA_MSSQL_NAME", "lupa_pruebas"),
    TDS_Version = "8.0", TrustServerCertificate = "yes", timeout = 5
  ), error = function(e) NULL)
  skip_if(is.null(con), "SQL Server no disponible.")
  con
}

test_that("una tabla con un punto en el nombre conserva tipos e identidad", {
  con <- .pmss_conectar()
  tabla <- "lupa_punto_a.b"
  simple <- "lupa_punto_simple"
  citar <- function(x) as.character(DBI::dbQuoteIdentifier(con, x))
  borrar <- function() {
    for (t in c(tabla, simple)) {
      try(DBI::dbExecute(con, paste0("DROP TABLE ", citar(t))), silent = TRUE)
    }
  }
  borrar()
  on.exit({ borrar(); DBI::dbDisconnect(con) }, add = TRUE)
  DBI::dbExecute(con, paste0("CREATE TABLE ", citar(tabla), " (x INT, y VARCHAR(10))"))
  DBI::dbExecute(con, paste0("INSERT INTO ", citar(tabla), " VALUES (1, 'a'), (2, 'b')"))
  DBI::dbExecute(con, paste0("CREATE TABLE ", citar(simple), " (x INT, y VARCHAR(10))"))
  DBI::dbExecute(con, paste0("INSERT INTO ", citar(simple), " VALUES (1, 'a'), (2, 'b')"))
  sesion <- lupa:::.verificar_sesion_medicion_dbi(con, "sqlserver")
  e <- lupa:::.esquema_medicion_dbi(con, tabla, "sqlserver", sesion = sesion)
  expect_identical(unname(e$tipos), c("INT", "VARCHAR"))
  expect_false(is.na(e$identidad))
  expect_true(grepl("lupa_punto_a.b", e$identidad, fixed = TRUE))
  # Dos rotulos de la misma tabla son una tabla; el nombre sin punto no cambia.
  e2 <- lupa:::.esquema_medicion_dbi(
    con, DBI::Id(table = tabla), "sqlserver", sesion = sesion
  )
  expect_identical(e2$identidad, e$identidad)
  s <- lupa:::.esquema_medicion_dbi(con, simple, "sqlserver", sesion = sesion)
  expect_identical(unname(s$tipos), c("INT", "VARCHAR"))
  expect_true(grepl("lupa_punto_simple", s$identidad, fixed = TRUE))
  # Y medir_dbi() la registra.
  nuc <- metricas_nucleo()
  m <- suppressWarnings(medir_dbi(
    modelo(instanciar(especializar(nuc$NoNulo, "N"), "P", "x")), con,
    tablas = list(P = tabla), id_medicion = "j", fecha = as.Date("2026-01-01")
  ))
  expect_false(is.na(attr(m, "lecturas", exact = TRUE)$tabla[[1L]]))
})
