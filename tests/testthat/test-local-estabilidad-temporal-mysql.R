# La verificacion de estabilidad de una tabla temporal con clave en MySQL y
# MariaDB. MySQL no deja nombrar una temporal dos veces en una sentencia
# ("Can't reopen table"): el conteo y el maximo de la clave van en un solo
# SELECT. Aparte porque sus controladores no estan en Suggests.
testthat::skip_on_cran()

.etm_mysql <- function(maria) {
  skip_if_not_installed("RMySQL")
  clave <- Sys.getenv(if (maria) "LUPA_MARIADB_PWD" else "LUPA_MYSQL_PWD")
  if (!nzchar(clave)) skip("falta la clave del motor")
  tryCatch(
    DBI::dbConnect(
      RMySQL::MySQL(), host = "127.0.0.1",
      port = as.integer(Sys.getenv(
        if (maria) "LUPA_MARIA_PORT" else "LUPA_MYSQL_PORT",
        if (maria) "33306" else "33307"
      )),
      dbname = Sys.getenv(if (maria) "LUPA_MARIA_NAME" else "LUPA_MYSQL_NAME", "lupa"),
      username = Sys.getenv(if (maria) "LUPA_MARIA_USER" else "LUPA_MYSQL_USER", "root"),
      password = clave
    ),
    error = function(e) skip("motor local no disponible")
  )
}

test_that("MySQL y MariaDB: la temporal con clave verifica su estabilidad", {
  for (maria in c(FALSE, TRUE)) {
    con <- .etm_mysql(maria)
    tabla <- "lupa_etm_temporal"
    DBI::dbExecute(con, paste0("DROP TEMPORARY TABLE IF EXISTS ", tabla))
    DBI::dbExecute(con, paste0(
      "CREATE TEMPORARY TABLE ", tabla, " (k INT PRIMARY KEY, v VARCHAR(10))"
    ))
    DBI::dbExecute(con, paste0(
      "INSERT INTO ", tabla, " VALUES (1, 'a'), (2, 'b'), (3, 'a')"
    ))
    perfil <- suppressWarnings(perfilar_dbi(
      con, tabla, proteger_datos_personales = FALSE
    ))
    estabilidad <- perfil$resumen_tabla$meta$estabilidad
    expect_identical(estabilidad$estado, "sin_cambio_en_los_controles",
                     info = if (maria) "MariaDB" else "MySQL")
    expect_false(grepl("reopen", estabilidad$motivo %||% "", fixed = TRUE))
    DBI::dbExecute(con, paste0("DROP TEMPORARY TABLE IF EXISTS ", tabla))
    DBI::dbDisconnect(con)
  }
})
