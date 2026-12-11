# La moda publicada es una de las celdas, escrita como el paquete escribe ese
# valor, o no se publica y se dice por que:
# - un instante con fraccion de segundo se escribe con su fraccion, como en todo
#   el paquete (`.texto_instante_utc()`); al segundo solo, la moda no era la
#   celda. Uno con nanosegundos (`TIMESTAMP_NS`), que R lee con microsegundos,
#   no se publica;
# - un arreglo de largo fijo leido como matriz (`array = "matrix"`) publicaba su
#   primer elemento; es un compuesto;
# - la frecuencia de la moda de un compuesto o de un BLOB tiene un solo estado
#   en `resumen_tabla$sql`: salia `no_disponible` y `calculado` a la vez.
testthat::skip_on_cran()

.mec_perfil <- function(con) {
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", fecha = "2026-01-15", avisar_costo_distintos = FALSE,
    avisar_costo_moda = FALSE, avisar_costo_mediana = FALSE
  )))
}

test_that("la moda de un instante con fraccion de segundo conserva la fraccion", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t (i TIMESTAMP, n TIMESTAMP_NS)")
  DBI::dbExecute(con, paste(
    "INSERT INTO t VALUES",
    "('2024-02-29 10:13:00.123456', '2024-02-29 10:13:00.123456789'),",
    "('2024-02-29 10:13:00.123456', '2024-02-29 10:13:00.123456789'),",
    "('2024-02-29 10:13:00.654321', '2024-02-29 10:13:00.987654321')"
  ))
  r <- .mec_perfil(con)
  columnas <- r$resumen_tabla$columnas
  sql <- r$resumen_tabla$sql
  moda <- columnas$moda[columnas$columna == "i"]
  expect_true(startsWith(moda, "2024-02-29 10:13:00.123456"))
  expect_false(identical(moda, "2024-02-29 10:13:00 UTC"))
  expect_true(is.na(columnas$moda[columnas$columna == "n"]))
  expect_identical(
    sql$estado[sql$columna == "n" & sql$metrica == "moda"], "no_disponible"
  )
  expect_equal(as.numeric(columnas$frecuencia_moda[columnas$columna == "n"]), 2)
  # En memoria, la misma escritura.
  instantes <- as.POSIXct(c("2024-02-29 10:13:00.5", "2024-02-29 10:13:00.5",
                            "2024-02-29 10:13:01"), tz = "UTC")
  perfil <- suppressWarnings(perfilar(data.frame(i = instantes),
                                      fecha = "2026-01-15"))
  expect_true(startsWith(perfil$columnas$moda, "2024-02-29 10:13:00.5"))
})

test_that("un arreglo leido como matriz no publica su primer elemento", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:", array = "matrix")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t (x INTEGER[2])")
  DBI::dbExecute(con, "INSERT INTO t VALUES ([11, 17]), ([11, 17]), ([20, 31])")
  r <- .mec_perfil(con)
  columnas <- r$resumen_tabla$columnas
  sql <- r$resumen_tabla$sql
  expect_true(is.na(columnas$moda[columnas$columna == "x"]))
  expect_identical(
    sql$estado[sql$columna == "x" & sql$metrica == "moda"], "no_disponible"
  )
  expect_true("x::moda" %in% r$resumen_tabla$cobertura$elemento)
})

test_that("la frecuencia de la moda de un compuesto o un BLOB tiene un solo estado", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, paste(
    "CREATE TABLE t (l INTEGER[], s STRUCT(a INTEGER), m MAP(VARCHAR, INTEGER),",
    "b BLOB)"
  ))
  DBI::dbExecute(con, paste(
    "INSERT INTO t VALUES",
    "([1], {'a': 1}, MAP {'k': 1}, 'AB'::BLOB),",
    "([1], {'a': 1}, MAP {'k': 1}, 'AB'::BLOB),",
    "([2], {'a': 2}, MAP {'j': 2}, 'C'::BLOB)"
  ))
  sql <- .mec_perfil(con)$resumen_tabla$sql
  for (columna in c("l", "s", "m", "b")) {
    estados <- sql$estado[sql$columna == columna &
                            sql$metrica == "frecuencia_moda"]
    expect_identical(estados, "calculado", info = columna)
    expect_identical(
      sql$estado[sql$columna == columna & sql$metrica == "moda"],
      "no_disponible", info = columna
    )
  }
})
