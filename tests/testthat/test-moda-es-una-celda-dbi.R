# La moda publicada es una de las celdas, escrita como el paquete escribe ese
# valor, o no se publica y se dice por que:
# - un instante con fraccion de segundo se escribe con su fraccion, como en todo
#   el paquete (`.texto_instante_utc()`); al segundo solo, la moda no era la
#   celda. Uno con nanosegundos (`TIMESTAMP_NS`), que R lee con microsegundos,
#   no se publica, salvo que el motor escriba que la celda no los tiene;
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

test_that("un `TIMESTAMP_NS` sin nanosegundos en la celda publica su moda", {
  .saltar_con_duckdb_viejo()
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  moda <- function(...) {
    celdas <- c(...)
    DBI::dbExecute(con, "CREATE OR REPLACE TABLE t (x TIMESTAMP_NS)")
    DBI::dbExecute(con, paste0("INSERT INTO t VALUES ", paste0(
      "(TIMESTAMP_NS '", celdas, "')", collapse = ", "
    )))
    r <- .mec_perfil(con)$resumen_tabla
    expect_equal(as.numeric(r$columnas$frecuencia_moda), max(table(celdas)))
    c(r$columnas$moda, r$sql$estado[r$sql$metrica == "moda"])
  }
  # Un segundo justo, tambien en una tabla de una fila, y hasta el microsegundo.
  expect_identical(moda("2024-01-01 00:00:00"),
                   c("2024-01-01 00:00:00 UTC", "calculado"))
  expect_identical(
    moda(rep("2024-01-01 00:00:00.123456", 2), "2024-01-02 00:00:00"),
    c("2024-01-01 00:00:00.123456 UTC", "calculado")
  )
  # Otra celda de la columna con nanosegundos no cambia cual es la mas frecuente.
  expect_identical(
    moda(rep("2024-01-01 00:00:00", 2), "2024-01-01 00:00:00.000000001"),
    c("2024-01-01 00:00:00 UTC", "calculado")
  )
  expect_identical(
    moda(rep("2024-01-01 00:00:00.000000001", 2), "2024-01-01 00:00:00"),
    c(NA, "no_disponible")
  )
  expect_true(.instante_sin_nanosegundos_dbi("2024-01-01 00:00:00.123456000"))
  expect_false(.instante_sin_nanosegundos_dbi("2024-01-01 00:00:00.123456001"))
  for (texto in list(NA, "", "2024-01-01", character())) {
    expect_false(.instante_sin_nanosegundos_dbi(texto))
  }
  # Un infinito es la celda misma, como en `DATE` y en `TIMESTAMP`.
  expect_true(.instante_sin_nanosegundos_dbi("infinity"))
  expect_identical(moda(rep("infinity", 2), "2024-01-01 00:00:00"),
                   c("infinity", "calculado"))
})

test_that("la muestra leida en R decide la moda de un `TIMESTAMP_NS` por la celda", {
  .saltar_con_duckdb_viejo()
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  cifras <- function(...) {
    DBI::dbExecute(con, "CREATE OR REPLACE TABLE t (x TIMESTAMP_NS)")
    DBI::dbExecute(con, paste0("INSERT INTO t VALUES ", paste0(
      "(TIMESTAMP_NS '", c(...), "')", collapse = ", "
    )))
    r <- suppressWarnings(suppressMessages(perfilar_dbi(
      con, "t", fecha = "2026-01-15", universo = "muestra_motor",
      muestra_motor = 100, bloque_muestra = "con_muestra"
    )))$resumen_tabla
    fila <- r$sql[r$sql$metrica == "moda", ]
    c(r$columnas$moda, r$columnas$frecuencia_moda, r$columnas$n_distintos,
      grepl("nanosegundos", fila$motivo))
  }
  segundo <- "2024-01-01 00:00:00"
  expect_identical(cifras(segundo, segundo, "2024-01-02 00:00:00"),
                   c("2024-01-01 00:00:00 UTC", "2", "2", "FALSE"))
  # La celda con nanosegundos que R lee igual se cuenta aparte.
  ns <- "2024-01-01 00:00:00.000000001"
  expect_identical(cifras(segundo, segundo, ns),
                   c("2024-01-01 00:00:00 UTC", "2", "2", "FALSE"))
  expect_identical(cifras(ns, ns, segundo), c(NA, "2", "2", "TRUE"))
  expect_identical(cifras("infinity", "infinity", segundo),
                   c("infinity", "2", "2", "FALSE"))
})

test_that("un arreglo leido como matriz no publica su primer elemento", {
  .saltar_con_duckdb_viejo()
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

test_that("el perfil de la muestra cuenta un `TIMESTAMP_NS` por la celda", {
  .saltar_con_duckdb_viejo()
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  perfil <- function(valores, ...) {
    DBI::dbExecute(con, "CREATE OR REPLACE TABLE t (a INTEGER, x TIMESTAMP_NS, y TIMESTAMP_NS)")
    DBI::dbExecute(con, paste("INSERT INTO t VALUES", paste(valores, collapse = ", ")))
    suppressWarnings(suppressMessages(perfilar_dbi(con, "t", fecha = "2026-01-15", ...)))
  }
  fila <- function(a, x, y = x) paste0("(", a, ", '", x, "', '", y, "')")
  uno <- "2024-01-01 00:00:00.000000001"
  dos <- "2024-01-01 00:00:00.000000002"
  vias <- list(list(), list(universo = "muestra_motor", muestra_motor = 100))
  for (via in vias) {
    info <- paste(names(via), collapse = " ")
    con_via <- function(valores) do.call(perfil, c(list(valores), via))
    # Dos celdas que R lee iguales: ni una columna constante, ni filas repetidas.
    r <- con_via(c(fila(1, uno), fila(1, dos)))
    m <- r$perfil_muestra
    x <- m$columnas[m$columnas$columna == "x", ]
    expect_equal(c(x$n_distintos, x$frecuencia_moda, m$general$filas_duplicadas),
                 c(2, 1, 0), info = info)
    expect_true(is.na(x$moda), info = info)
    tipos <- m$hallazgos$tipo_hallazgo[m$hallazgos$columna %in% c("x", NA)]
    expect_false(any(c("constante", "filas_duplicadas") %in% tipos), info = info)
    # Una fila repetida de verdad, y otra que parecia repetida.
    r <- con_via(c(fila(1, uno), fila(1, uno), fila(1, dos)))
    m <- r$perfil_muestra
    x <- m$columnas[m$columnas$columna == "x", ]
    expect_equal(c(x$n_distintos, x$frecuencia_moda), c(2, 2), info = info)
    expect_true(is.na(x$moda), info = info)
    expect_equal(unlist(m$general[c("filas_duplicadas", "filas_en_grupos_duplicados")]),
                 c(1, 2), ignore_attr = TRUE, info = info)
    repetidas <- m$hallazgos[m$hallazgos$tipo_hallazgo == "filas_duplicadas", ]
    expect_match(repetidas$evidencia, "^2 filas en grupos duplicados \\(1 excedente\\)")
    motivos <- m$cobertura_diagnosticos
    expect_match(motivos$motivo[motivos$diagnostico == "moda" & motivos$columna == "x"],
                 "nanosegundos", fixed = TRUE)
    # Dos columnas que solo difieren en los nanosegundos no son la misma.
    r <- con_via(c(fila(1, uno, dos), fila(2, "2024-01-02 00:00:00")))$perfil_muestra
    expect_false("columnas_duplicadas" %in% r$hallazgos$tipo_hallazgo, info = info)
    expect_identical(nrow(r$general$columnas_duplicadas), 0L, info = info)
    # Sin nanosegundos en ninguna celda, todo como siempre.
    r <- con_via(rep(fila(1, "2024-01-01 00:00:00"), 3))$perfil_muestra
    x <- r$columnas[r$columnas$columna == "x", ]
    expect_identical(x$moda, "2024-01-01 00:00:00 UTC", info = info)
    expect_equal(c(x$n_distintos, x$frecuencia_moda, r$general$filas_duplicadas),
                 c(1, 3, 2), info = info)
  }
  # El resumen y la muestra dicen lo mismo.
  r <- perfil(c(fila(1, uno), fila(2, dos), fila(3, "2024-01-01 10:00:00.5")))
  expect_false("corroboracion" %in% r$resumen_tabla$cobertura$bloque)
  # Y con una parte de la tabla tambien se sabe que filas son iguales.
  r <- perfil(rep(fila(1, uno), 6), muestra = 4)$perfil_muestra$general
  expect_equal(r$filas_duplicadas, 3)
})
