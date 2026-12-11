# La moda de un instante es la celda del motor: la fraccion redondeada a la
# rejilla del tipo, sin las cifras de mas del doble, o no se publica si el
# doble no la distingue. `TIMESTAMP '2500-01-17 05:12:03.000001'` dos veces
# publicaba `2500-01-17 05:12:03 UTC`, un valor que el motor no encuentra, y
# `2024-02-29 10:13:00.123456` salia `...00.12345600128173828`. En la muestra
# leida en R, la moda de un compuesto o de un BLOB no se publica con el motivo
# de la via SQL, y su frecuencia se cuenta donde la lectura la distingue.
testthat::skip_on_cran()

.mic_vias <- list(
  omision = list(),
  moda_sola = list(metricas = "moda"),
  muestra_con = list(universo = "muestra_motor", muestra_motor = 4L,
                     bloque_muestra = "con_muestra"),
  muestra_sql = list(universo = "muestra_motor", muestra_motor = 4L,
                     bloque_muestra = "solo_agregados")
)

.mic_resumen <- function(con, via) {
  suppressWarnings(suppressMessages(do.call(perfilar_dbi, c(
    list(con, "t", fecha = "2026-01-15", muestra = 4L,
         avisar_costo_distintos = FALSE, avisar_costo_moda = FALSE,
         avisar_costo_mediana = FALSE),
    via
  ))))$resumen_tabla
}

.mic_fila <- function(resumen, columna, metrica) {
  sql <- resumen$sql
  sql[sql$columna == columna & sql$metrica == metrica, , drop = FALSE]
}

test_that("la moda de un instante es la celda o no se publica", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, paste(
    "CREATE TABLE t (lejos TIMESTAMP, cerca TIMESTAMP, siglo TIMESTAMP,",
    "milesimas TIMESTAMP_MS, fin TIMESTAMP_S, vigencia TIMESTAMP)"
  ))
  DBI::dbExecute(con, paste(
    "INSERT INTO t VALUES",
    "('2500-01-17 05:12:03.000001', '2024-02-29 10:13:00.123456',",
    " '2100-06-01 01:02:03.000001', '2024-02-29 10:13:00.123',",
    " '9999-12-31 23:59:59', '9999-12-31 23:59:59'),",
    "('2500-01-17 05:12:03.000001', '2024-02-29 10:13:00.123456',",
    " '2100-06-01 01:02:03.000001', '2024-02-29 10:13:00.123',",
    " '9999-12-31 23:59:59', '9999-12-31 23:59:59'),",
    "('2500-01-17 05:12:03.000003', '2024-02-29 10:13:00.654321',",
    " '2100-06-01 01:02:03.000002', '2024-02-29 10:13:00.456',",
    " '2000-01-01 00:00:00', '2000-01-01 00:00:00'),",
    "(NULL, NULL, NULL, NULL, NULL, NULL)"
  ))
  esperadas <- c(
    cerca = "2024-02-29 10:13:00.123456 UTC",
    siglo = "2100-06-01 01:02:03.000001 UTC",
    milesimas = "2024-02-29 10:13:00.123 UTC",
    fin = "9999-12-31 23:59:59 UTC"
  )
  tipos <- c(cerca = "TIMESTAMP", siglo = "TIMESTAMP",
             milesimas = "TIMESTAMP_MS", fin = "TIMESTAMP_S")
  for (nombre in names(.mic_vias)) {
    r <- .mic_resumen(con, .mic_vias[[nombre]])
    columnas <- r$columnas
    for (columna in names(esperadas)) {
      moda <- columnas$moda[columnas$columna == columna]
      expect_identical(moda, esperadas[[columna]], info = paste(nombre, columna))
      # El motor encuentra la celda escrita: las dos filas de la moda.
      literal <- DBI::dbQuoteString(con, sub(" UTC$", "", moda))
      n <- DBI::dbGetQuery(con, sprintf(
        "SELECT COUNT(*) AS n FROM t WHERE %s = TRY_CAST(%s AS %s)",
        columna, literal, tipos[[columna]]
      ))$n
      expect_equal(as.numeric(n), 2, info = paste(nombre, columna))
    }
    # En el 2500 y en un `9999-12-31 23:59:59` de microsegundos el doble no
    # distingue la fraccion: la celda podria tener microsegundos que R no ve.
    for (columna in c("lejos", "vigencia")) {
      fila <- .mic_fila(r, columna, "moda")
      expect_identical(fila$estado, "no_disponible", info = paste(nombre, columna))
      expect_identical(fila$motivo, lupa:::.MOTIVO_MODA_INSTANTE_INEXACTO,
                       info = paste(nombre, columna))
      expect_true(is.na(columnas$moda[columnas$columna == columna]),
                  info = paste(nombre, columna))
      expect_equal(
        as.numeric(columnas$frecuencia_moda[columnas$columna == columna]), 2,
        info = paste(nombre, columna)
      )
    }
  }
})

test_that("la muestra leida en R calla la moda de un compuesto con el motivo de la via SQL", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, paste(
    "CREATE TABLE t (l INTEGER[], b BLOB, m MAP(VARCHAR, INTEGER),",
    "s STRUCT(a INTEGER))"
  ))
  DBI::dbExecute(con, paste(
    "INSERT INTO t VALUES",
    "([1, 2], 'AB'::BLOB, MAP {'x': 1}, {'a': 1}),",
    "([1, 2], 'AB'::BLOB, MAP {'x': 1}, {'a': 1}),",
    "([3], 'XYZ'::BLOB, MAP {'y': 2}, {'a': 2}),",
    "(NULL, NULL, NULL, NULL)"
  ))
  sql_via <- .mic_resumen(con, .mic_vias$muestra_sql)
  r <- .mic_resumen(con, .mic_vias$muestra_con)
  for (columna in c("l", "b", "m", "s")) {
    moda <- .mic_fila(r, columna, "moda")
    expect_identical(moda$estado, "no_disponible", info = columna)
    # El mismo motivo que la via SQL sobre la misma muestra.
    expect_identical(moda$motivo, .mic_fila(sql_via, columna, "moda")$motivo,
                     info = columna)
    expect_true(is.na(r$columnas$moda[r$columnas$columna == columna]),
                info = columna)
  }
  for (columna in c("l", "b", "m")) {
    expect_equal(
      as.numeric(r$columnas$frecuencia_moda[r$columnas$columna == columna]), 2,
      info = columna
    )
    expect_identical(.mic_fila(r, columna, "frecuencia_moda")$estado,
                     "observado_muestra", info = columna)
  }
  # Una estructura nula y una con sus campos nulos se leen igual en R: la
  # frecuencia no se cuenta, y se dice por que.
  frecuencia_s <- .mic_fila(r, "s", "frecuencia_moda")
  expect_identical(frecuencia_s$estado, "no_disponible")
  expect_match(frecuencia_s$motivo, "solo_agregados", fixed = TRUE)
})
