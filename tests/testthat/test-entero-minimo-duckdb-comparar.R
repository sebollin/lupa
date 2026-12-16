# El entero -2^31 que una version anterior contaba como faltante y esta lee: entre un perfil
# de cada una, sus cifras no son un cambio de los datos. Entre dos de esta, si.
testthat::skip_on_cran()
testthat::skip_if_not_installed("duckdb")

.tec_perfil <- function(valor, fecha) {
  con <- DBI::dbConnect(.duckdb_prueba(), dbdir = ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t (x INTEGER, y INTEGER)")
  DBI::dbExecute(con, paste0(
    "INSERT INTO t VALUES (", valor, ", 1), (2, 2), (3, 3), (4, 4), (NULL, 5)"
  ))
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", fecha = as.POSIXct(fecha, tz = "UTC")
  )))
}

.tec_comparar <- function(anterior, actual) {
  suppressWarnings(suppressMessages(comparar_perfiles(anterior, actual)))
}

.tec_version_anterior <- function(perfil) {
  # Los mismos datos, con la muestra leyendo el valor como faltante.
  perfil$perfil_muestra$meta$lectura_listas <- NULL
  perfil$resumen_tabla$meta$entero_minimo <- NULL
  filas <- perfil$perfil_muestra$columnas$columna == "x"
  perfil$perfil_muestra$columnas$n_distintos[filas] <- 3
  perfil$perfil_muestra$columnas$tasa_distintos[filas] <- 1
  perfil$perfil_muestra$columnas$minimo[filas] <- 2
  perfil$perfil_muestra$columnas$maximo[filas] <- 4
  perfil
}

test_that("contra una version que lo contaba como faltante no se inventan cambios", {
  con <- .tec_perfil("-2147483648", "2026-11-02 12:00:00")
  expect_identical(con$resumen_tabla$meta$entero_minimo, "x")
  antes <- .tec_version_anterior(.tec_perfil("-2147483648", "2026-11-01 12:00:00"))
  despues <- .tec_version_anterior(.tec_perfil("-2147483648", "2026-11-03 12:00:00"))
  for (d in list(.tec_comparar(antes, con), .tec_comparar(con, despues))) {
    expect_false(any(d$columna %in% "x" & d$cambio %in% "modificado"))
    nc <- d[d$cambio %in% "no_comparable", , drop = FALSE]
    expect_true(all(c("cardinalidad", "rango", "faltantes") %in% nc$aspecto))
    expect_true(any(grepl("x: entero_minimo", nc$evidencia, fixed = TRUE)))
    expect_false(any(d$columna %in% "y"))
  }
})

test_that("entre dos perfiles de esta version se compara como cualquier valor", {
  sin <- .tec_perfil("1", "2026-11-01 12:00:00")
  con <- .tec_perfil("-2147483648", "2026-11-02 12:00:00")
  expect_null(sin$resumen_tabla$meta$entero_minimo)
  d <- .tec_comparar(sin, con)
  expect_true(any(d$columna %in% "x" & d$aspecto %in% "rango"))
  expect_false(any(d$cambio %in% "no_comparable"))
  expect_identical(nrow(.tec_comparar(con, .tec_perfil(
    "-2147483648", "2026-11-03 12:00:00"
  ))), 0L)
})

test_that("sin -2^31 en ningun lado no cambia nada", {
  a <- .tec_perfil("1", "2026-11-01 12:00:00")
  b <- .tec_perfil("1", "2026-11-02 12:00:00")
  expect_identical(nrow(.tec_comparar(a, b)), 0L)
})
