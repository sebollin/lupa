# El entero -2^31 es el faltante de los enteros de R: de una columna INTEGER de DuckDB el
# resumen publicaba el minimo sin valor, y la muestra lo contaba como faltante. Los dos
# lo leen. Una columna BIGINT, o INTEGER sin ese valor, no cambia.
testthat::skip_on_cran()
testthat::skip_if_not_installed("duckdb")

.ted_perfil <- function(tipo, valores, via = list()) {
  con <- DBI::dbConnect(.duckdb_prueba(), dbdir = ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, paste0("CREATE TABLE t (x ", tipo, ", y INTEGER)"))
  filas <- paste0("(", valores, ", ", seq_along(valores), ")", collapse = ", ")
  DBI::dbExecute(con, paste0("INSERT INTO t VALUES ", filas))
  suppressWarnings(suppressMessages(do.call(perfilar_dbi, c(list(con, "t"), via))))
}

.ted_fila <- function(x, columna = "x") x[x$columna == columna, , drop = FALSE]

.ted_vias <- list(
  tabla = list(), motor = list(universo = "muestra_motor", muestra_motor = 100),
  con_muestra = list(universo = "muestra_motor", muestra_motor = 100,
                     bloque_muestra = "con_muestra")
)

test_that("una columna INTEGER con -2^31 lo cuenta como el valor que es", {
  for (via in names(.ted_vias)) {
    r <- .ted_perfil("INTEGER", c("-2147483648", "-2147483648", "3", "NULL"),
                     .ted_vias[[via]])
    for (parte in c("resumen_tabla", "perfil_muestra")) {
      info <- paste(via, parte)
      f <- .ted_fila(r[[parte]]$columnas)
      expect_equal(c(f$minimo, f$maximo, f$media), c(-2^31, 3, (3 - 2^32) / 3), info = info)
      expect_equal(c(f$n_faltantes, f$n_distintos, f$frecuencia_moda), c(1, 2, 2),
                   info = info)
      expect_equal(as.numeric(f$moda), -2^31, info = info)
      # La otra columna sigue siendo entera.
      expect_equal(.ted_fila(r[[parte]]$columnas, "y")$maximo, 4, info = info)
    }
    sql <- r$resumen_tabla$sql
    estados <- sql$estado[sql$columna == "x" & sql$metrica %in% c("minimo", "moda")]
    expect_true(all(estados %in% c("calculado", "estimado")), label = via)
    expect_identical(r$resumen_tabla$meta$entero_minimo, "x", info = via)
    expect_true(r$resumen_tabla$meta$corroboracion_bloques$divergencias %in% c(0, NA),
                label = via)
  }
  # El unico valor de la columna es tambien su maximo.
  f <- .ted_fila(.ted_perfil("INTEGER", c("-2147483648", "NULL"))$resumen_tabla$columnas)
  expect_equal(c(f$minimo, f$maximo), c(-2^31, -2^31))
})

test_that("BIGINT, e INTEGER sin -2^31, no cambian", {
  r <- .ted_perfil("BIGINT", c("-2147483648", "2", "3"))
  f <- r$resumen_tabla$columnas
  f <- f[f$columna == "x", , drop = FALSE]
  expect_identical(f$minimo, -2147483648)
  for (valores in list(c("-2147483647", "2", "3"), c("2147483647", "1"),
                       c("NULL", "NULL"))) {
    r <- .ted_perfil("INTEGER", valores)
    expect_null(r$resumen_tabla$meta$entero_minimo)
    f <- r$resumen_tabla$columnas
    f <- f[f$columna == "x", , drop = FALSE]
    n <- suppressWarnings(as.numeric(valores))
    if (any(!is.na(n))) expect_identical(f$minimo, min(n, na.rm = TRUE))
  }
})
