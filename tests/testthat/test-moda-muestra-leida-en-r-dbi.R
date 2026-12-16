# La moda de la muestra leida en R (`bloque_muestra = "con_muestra"`) sigue la
# regla de la via SQL: es una celda o no se publica. Antes no:
# - un `TIMESTAMP_NS` salia redondeado a microsegundos (`...00.123457`), que no
#   es ninguna celda, con frecuencia 3 (tres celdas distintas que R lee iguales);
# - un `DECIMAL(18,2)` de `1234567890123456.78` salia `1234567890123456.8`: la
#   muestra lo convertia a doble.
testthat::skip_on_cran()

.mlr_resumen <- function(con) {
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", fecha = "2026-01-15", muestra = 4L, universo = "muestra_motor",
    muestra_motor = 4L, bloque_muestra = "con_muestra",
    avisar_costo_distintos = FALSE, avisar_costo_moda = FALSE,
    avisar_costo_mediana = FALSE
  )))$resumen_tabla
}

.mlr_fila <- function(resumen, columna, metrica) {
  sql <- resumen$sql
  sql[sql$columna == columna & sql$metrica == metrica, , drop = FALSE]
}

test_that("la moda de un instante con nanosegundos de la muestra no se publica", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t (x TIMESTAMP_NS)")
  DBI::dbExecute(con, paste(
    "INSERT INTO t VALUES ('2024-02-29 10:13:00.123456789'),",
    "('2024-02-29 10:13:00.123456789'), ('2024-02-29 10:13:00.123456788'),",
    "('2024-02-29 10:13:00.987654321')"
  ))
  r <- .mlr_resumen(con)
  moda <- .mlr_fila(r, "x", "moda")
  expect_identical(moda$estado, "no_disponible")
  expect_identical(moda$motivo, lupa:::.MOTIVO_MODA_NANOSEGUNDOS)
  expect_true(is.na(r$columnas$moda[r$columnas$columna == "x"]))
  # R lee iguales tres celdas, y son dos: se cuentan como las escribio el motor.
  frecuencia <- .mlr_fila(r, "x", "frecuencia_moda")
  expect_identical(frecuencia$estado, "observado_muestra")
  expect_equal(r$columnas$frecuencia_moda[r$columnas$columna == "x"], 2)
  expect_equal(r$columnas$n_distintos[r$columnas$columna == "x"], 3)
})

test_that("la moda de un decimal ancho de la muestra es la celda del motor", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, paste(
    "CREATE TABLE t (d DECIMAL(18,2), casi DECIMAL(18,2), corto DECIMAL(10,2))"
  ))
  DBI::dbExecute(con, paste(
    "INSERT INTO t VALUES",
    "(1234567890123456.78, 1234567890123456.78, 12.50),",
    "(1234567890123456.78, 1234567890123456.77, 12.50),",
    "(1.50, 1234567890123456.76, 3.25), (NULL, NULL, NULL)"
  ))
  r <- .mlr_resumen(con)
  columnas <- r$columnas
  expect_identical(columnas$moda[columnas$columna == "d"], "1234567890123456.78")
  expect_equal(as.numeric(columnas$frecuencia_moda[columnas$columna == "d"]), 2)
  # Tres celdas distintas que el doble lee iguales: ninguna se repite.
  expect_true(is.na(columnas$moda[columnas$columna == "casi"]))
  expect_identical(.mlr_fila(r, "casi", "moda")$estado, "no_disponible")
  expect_equal(as.numeric(columnas$frecuencia_moda[columnas$columna == "casi"]), 1)
  # Un decimal que entra en el doble sigue como siempre.
  expect_identical(columnas$moda[columnas$columna == "corto"], "12.5")
})
