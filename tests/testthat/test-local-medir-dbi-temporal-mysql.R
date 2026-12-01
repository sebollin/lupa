# MySQL y MariaDB: una tabla temporal que tapa a la permanente del mismo nombre
# no toma sus tipos ni su identidad en medir_dbi(). El catalogo de MySQL no lista
# las temporales; se pregunta con SHOW CREATE TABLE. Archivo local (los
# controladores no los declara el paquete); se saltea sin el motor.
testthat::skip_on_cran()
skip_if_not_installed("DBI")

.tmy_conectar <- function(maria) {
  paquete <- if (maria) "RMariaDB" else "RMySQL"
  skip_if_not_installed(paquete)
  variable <- if (maria) "LUPA_MARIADB_PWD" else "LUPA_MYSQL_PWD"
  clave <- Sys.getenv(variable, unset = "")
  skip_if(!nzchar(clave), paste0("Sin ", variable, "."))
  puerto <- as.integer(Sys.getenv(
    if (maria) "LUPA_MARIADB_PORT" else "LUPA_MYSQL_PORT",
    Sys.getenv("LUPA_DB_PORT", if (maria) "33306" else "33307")
  ))
  con <- tryCatch({
    if (maria) {
      DBI::dbConnect(
        RMariaDB::MariaDB(),
        host = Sys.getenv("LUPA_MARIADB_HOST", Sys.getenv("LUPA_DB_HOST", "127.0.0.1")),
        port = puerto,
        dbname = Sys.getenv("LUPA_MARIADB_DB", Sys.getenv("LUPA_DB_NAME", "lupa")),
        username = Sys.getenv("LUPA_MARIADB_USER", Sys.getenv("LUPA_DB_USER", "root")),
        password = clave
      )
    } else {
      DBI::dbConnect(
        RMySQL::MySQL(),
        host = Sys.getenv("LUPA_MYSQL_HOST", Sys.getenv("LUPA_DB_HOST", "127.0.0.1")),
        port = puerto,
        dbname = Sys.getenv("LUPA_MYSQL_DB", Sys.getenv("LUPA_DB_NAME", "lupa")),
        username = Sys.getenv("LUPA_MYSQL_USER", Sys.getenv("LUPA_DB_USER", "root")),
        password = clave
      )
    }
  }, error = function(e) NULL)
  skip_if(is.null(con), paste0(if (maria) "MariaDB" else "MySQL", " no disponible."))
  con
}

.tmy_probar <- function(maria) {
  con <- .tmy_conectar(maria)
  motor <- if (maria) "mariadb" else "mysql"
  tabla <- "lupa_tmpmy_tmp"
  citar <- function(x) as.character(DBI::dbQuoteIdentifier(con, x))
  borrar <- function() {
    try(DBI::dbExecute(con, paste0("DROP TEMPORARY TABLE ", citar(tabla))), silent = TRUE)
    try(DBI::dbExecute(con, paste0("DROP TABLE ", citar(tabla))), silent = TRUE)
  }
  borrar()
  cerrar <- function() { borrar(); DBI::dbDisconnect(con) }
  on.exit(cerrar(), add = TRUE)
  DBI::dbExecute(con, paste0("CREATE TABLE ", citar(tabla), " (x INT)"))
  DBI::dbExecute(con, paste0("INSERT INTO ", citar(tabla), " VALUES (1), (2), (3)"))
  sesion <- lupa:::.verificar_sesion_medicion_dbi(con, motor)
  permanente <- lupa:::.esquema_medicion_dbi(con, tabla, motor, sesion = sesion)
  expect_match(unname(permanente$tipos[["x"]]), "^INT")
  expect_false(is.na(permanente$identidad))
  DBI::dbExecute(con, paste0("CREATE TEMPORARY TABLE ", citar(tabla), " (x VARCHAR(5))"))
  DBI::dbExecute(con, paste0("INSERT INTO ", citar(tabla), " VALUES ('a'), ('b')"))
  temporal <- lupa:::.esquema_medicion_dbi(con, tabla, motor, sesion = sesion)
  expect_true(is.na(temporal$tipos[["x"]]))
  expect_true(is.na(temporal$identidad))
  # La medicion lee la temporal: dos filas, sin la identidad de la permanente.
  nuc <- metricas_nucleo()
  m <- suppressWarnings(medir_dbi(
    modelo(instanciar(especializar(nuc$NoNulo, "N"), "P", "x")), con,
    tablas = list(P = tabla), id_medicion = "j", fecha = as.Date("2026-01-01")
  ))
  expect_identical(m$n_filas_leidas[[1L]], 2)
  expect_true(is.na(attr(m, "lecturas", exact = TRUE)$tabla[[1L]]))
  DBI::dbExecute(con, paste0("DROP TEMPORARY TABLE ", citar(tabla)))
  sin_temporal <- lupa:::.esquema_medicion_dbi(con, tabla, motor, sesion = sesion)
  expect_identical(sin_temporal$identidad, permanente$identidad)
}

test_that("MySQL: una temporal que tapa a la permanente no toma su catalogo", {
  .tmy_probar(maria = FALSE)
})

test_that("MariaDB: lo mismo, sin cambio", {
  .tmy_probar(maria = TRUE)
})
