# La ausencia declarada y lo que un motor guarda y R no lee igual: instantes que
# el doble no distingue, fechas infinitas. Una cifra que el SQL no puede decidir
# sale de la muestra, y tiene que ser la que contaria el motor.

conexion_instantes <- function() {
  testthat::skip_if_not_installed("duckdb")
  DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), ":memory:")
}

perfil_instantes <- function(con, tabla, ...) {
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, tabla, fecha = "2026-01-15", analizar_dependencias = FALSE, ...
  )))
}

test_that("la moda de la muestra lee la regla sin la ausencia declarada", {
  con <- conexion_instantes()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # La regla lee `e`, donde el 5 es ausencia: las tres filas mas repetidas de `n`
  # y de `f` no entran.
  datos <- data.frame(
    e = c(5, 5, 5, 1, 1, 2), n = c(999, 999, 999, 1.5, 1.5, 7),
    f = as.Date(c(rep("2020-01-01", 3), "2021-01-01", "2021-01-01", "2022-01-01"))
  )
  DBI::dbExecute(con, "CREATE TABLE t (e INTEGER, n DECIMAL(10,2), f DATE)")
  DBI::dbExecute(con, paste(
    "INSERT INTO t VALUES (5, 999, 'infinity'), (5, 999, 'infinity'),",
    "(5, 999, 'infinity'), (1, 1.5, '2021-01-01'), (1, 1.5, '2021-01-01'),",
    "(2, 7, '2022-01-01')"
  ))
  declaracion <- list(
    sentinelas_numericos = list(e = 5),
    aplicabilidad = list(n = ~ !is.na(e), f = ~ !is.na(e))
  )
  memoria <- suppressWarnings(do.call(perfilar, c(
    list(datos, fecha = "2026-01-15", analizar_dependencias = FALSE), declaracion
  )))$columnas
  for (modo in list(list(), list(
    universo = "muestra_motor", muestra_motor = 100, bloque_muestra = "con_muestra"
  ))) {
    x <- do.call(perfil_instantes, c(
      list(con, "t"), declaracion, modo
    ))$resumen_tabla$columnas
    for (campo in c("moda", "frecuencia_moda")) {
      expect_equal(as.character(x[[campo]][2:3]),
                   as.character(memoria[[campo]][2:3]),
                   info = paste(campo, names(modo)[1]))
    }
  }
  expect_identical(as.character(memoria$moda[2:3]), c("1.5", "2021-01-01"))
})
