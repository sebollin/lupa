# Una columna que el perfil declara con el entero -2^31 de DuckDB leido como
# faltante no publica las cifras de su muestra: comparar la entrega con otra, con
# o sin ese valor, no puede leerlas como un cambio de los datos.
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

.tec_sin_cambios_de_x <- function(d) {
  expect_false(any(d$columna %in% "x" & d$cambio %in% "modificado"))
  nc <- d[d$cambio %in% "no_comparable", , drop = FALSE]
  expect_true(all(c("cardinalidad", "rango", "faltantes") %in% nc$aspecto))
  expect_true(all(grepl("x: entero_minimo_duckdb", nc$evidencia, fixed = TRUE)))
}

test_that("con y sin -2^31 entre entregas no hay cambios inventados", {
  sin <- .tec_perfil("1", "2026-11-01 12:00:00")
  con <- .tec_perfil("-2147483648", "2026-11-02 12:00:00")
  expect_identical(
    as.character(con$resumen_tabla$meta$entero_minimo_duckdb), "x"
  )
  expect_null(sin$resumen_tabla$meta$entero_minimo_duckdb)
  .tec_sin_cambios_de_x(.tec_comparar(sin, con))
  # Al reves: la entrega vieja con el valor y la nueva sin el.
  con_vieja <- .tec_perfil("-2147483648", "2026-11-01 12:00:00")
  sin_nueva <- .tec_perfil("1", "2026-11-02 12:00:00")
  .tec_sin_cambios_de_x(.tec_comparar(con_vieja, sin_nueva))
  # Las dos entregas con el valor: tampoco se compara la muestra.
  con2 <- .tec_perfil("-2147483648", "2026-11-03 12:00:00")
  .tec_sin_cambios_de_x(.tec_comparar(con, con2))
  # La columna sana se compara como siempre.
  d <- .tec_comparar(sin, con)
  expect_false(any(d$columna %in% "y" & d$cambio %in% "modificado"))
  expect_false(any(d$columna %in% "y"))
})

test_that("un perfil sin la declaracion contra uno con ella no inventa cambios", {
  # El perfil anterior es el de otra version: mismos datos, sin la declaracion,
  # con la muestra leyendo el valor como faltante.
  con <- .tec_perfil("-2147483648", "2026-11-02 12:00:00")
  anterior <- con
  anterior$resumen_tabla$meta$entero_minimo_duckdb <- NULL
  filas <- anterior$perfil_muestra$columnas$columna == "x"
  anterior$perfil_muestra$columnas$n_distintos[filas] <- 3
  anterior$perfil_muestra$columnas$tasa_distintos[filas] <- 1
  anterior$perfil_muestra$columnas$minimo[filas] <- 2
  anterior$perfil_muestra$columnas$maximo[filas] <- 4
  .tec_sin_cambios_de_x(.tec_comparar(anterior, con))
})

test_that("sin -2^31 en ningun lado no cambia nada", {
  a <- .tec_perfil("1", "2026-11-01 12:00:00")
  b <- .tec_perfil("1", "2026-11-02 12:00:00")
  expect_identical(nrow(.tec_comparar(a, b)), 0L)
})
