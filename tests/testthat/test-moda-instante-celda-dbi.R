# La moda de un instante es la celda del motor: la consulta de la moda la pide
# escrita por el motor, asi que no depende de que el doble de R distinga la
# fraccion. `TIMESTAMP '2500-01-17 05:12:03.000001'` dos veces publicaba
# `2500-01-17 05:12:03 UTC`, un valor que el motor no encuentra, y
# `2024-02-29 10:13:00.123456` salia `...00.12345600128173828`. La muestra leida
# en R no tiene esa escritura: ahi la fraccion se redondea a la rejilla del tipo
# si el doble la distingue, y si no la moda no se publica. En la muestra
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
    fin = "9999-12-31 23:59:59 UTC",
    lejos = "2500-01-17 05:12:03.000001 UTC",
    vigencia = "9999-12-31 23:59:59 UTC"
  )
  tipos <- c(cerca = "TIMESTAMP", siglo = "TIMESTAMP",
             milesimas = "TIMESTAMP_MS", fin = "TIMESTAMP_S",
             lejos = "TIMESTAMP", vigencia = "TIMESTAMP")
  for (nombre in names(.mic_vias)) {
    r <- .mic_resumen(con, .mic_vias[[nombre]])
    columnas <- r$columnas
    # En la muestra leida en R el 2500 y el `9999-12-31 23:59:59` de
    # microsegundos quedan sin publicar: el doble no distingue la fraccion.
    leida_en_r <- identical(nombre, "muestra_con")
    publicadas <- if (leida_en_r) {
      setdiff(names(esperadas), c("lejos", "vigencia"))
    } else names(esperadas)
    for (columna in publicadas) {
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
    if (leida_en_r) {
      for (columna in c("lejos", "vigencia")) {
        fila <- .mic_fila(r, columna, "moda")
        expect_identical(fila$estado, "no_disponible",
                         info = paste(nombre, columna))
        expect_identical(fila$motivo, lupa:::.MOTIVO_MODA_INSTANTE_INEXACTO,
                         info = paste(nombre, columna))
        expect_true(is.na(columnas$moda[columnas$columna == columna]),
                    info = paste(nombre, columna))
      }
    }
    for (columna in c("lejos", "vigencia")) {
      frecuencia <- as.numeric(columnas$frecuencia_moda[columnas$columna == columna])
      if (leida_en_r) {
        # La frecuencia que cuenta R puede juntar celdas que el doble no separa.
        expect_true(is.na(frecuencia), info = paste(nombre, columna))
        expect_identical(.mic_fila(r, columna, "frecuencia_moda")$estado,
                         "no_disponible", info = paste(nombre, columna))
      } else {
        expect_equal(frecuencia, 2, info = paste(nombre, columna))
      }
    }
  }
})

test_that("la escritura del motor de un instante se lee con su desfase", {
  escribir <- lupa:::.texto_instante_motor_dbi
  expect_identical(escribir("0001-01-01 00:00:00"),
                   lupa:::.texto_instante_utc(
                     as.POSIXct("0001-01-01 00:00:00", tz = "UTC")))
  expect_identical(escribir("2024-02-29 10:13:00.1234560"),
                   "2024-02-29 10:13:00.123456 UTC")
  expect_identical(escribir("2024-02-29 07:13:00.5-03"),
                   "2024-02-29 10:13:00.5 UTC")
  expect_identical(escribir("2024-02-29 12:43:00 +02:30"),
                   "2024-02-29 10:13:00 UTC")
  expect_identical(escribir("2024-02-29T10:13:00Z"), "2024-02-29 10:13:00 UTC")
  expect_true(is.na(escribir("infinity")))
  expect_true(is.na(escribir("0044-03-15 00:00:00 BC")))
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

test_that("en SQLite la moda de un instante es el numero que guarda", {
  # SQLite no tiene un tipo de instante: guarda un entero o un real, y el doble
  # que lee R es ese numero. Un `0001-01-01` guardado como entero es la celda,
  # aunque este lejos de 1970.
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:", extended_types = TRUE)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  inicio <- as.POSIXct("0001-01-01 00:00:00", tz = "UTC")
  real <- as.POSIXct("2024-02-29 10:13:00", tz = "UTC") + 0.123456
  DBI::dbWriteTable(con, "t", data.frame(
    x = c(inicio, inicio, as.POSIXct("2024-02-29 10:13:00", tz = "UTC"), NA),
    y = c(real, real, as.POSIXct("2000-01-01", tz = "UTC"), NA)
  ))
  guardado <- DBI::dbGetQuery(con, "SELECT y FROM t LIMIT 1")$y
  for (nombre in c("omision", "moda_sola", "muestra_con", "muestra_sql")) {
    r <- .mic_resumen(con, .mic_vias[[nombre]])
    columnas <- r$columnas
    expect_identical(columnas$moda[columnas$columna == "x"],
                     lupa:::.texto_instante_utc(inicio), info = nombre)
    expect_identical(columnas$moda[columnas$columna == "y"],
                     lupa:::.texto_instante_utc(guardado), info = nombre)
    expect_false(.mic_fila(r, "x", "moda")$estado %in% "no_disponible",
                 info = nombre)
  }
})

test_that("es instante lo dice el prototipo o el tipo del motor, salvo en SQLite", {
  # El prototipo de MariaDB no trae `POSIXct`: sin el tipo del motor, la moda
  # de un `datetime` no se pedia escrita por el motor y el `9999-12-31` lejano
  # quedaba sin publicar. La regla es una, anclada al comienzo del tipo.
  instantes <- c(
    "timestamp", "timestamp(3)", "timestamp without time zone",
    "timestamp with time zone", "timestamptz", "TIMESTAMP", "TIMESTAMP_S",
    "TIMESTAMP_MS", "TIMESTAMP_NS", "TIMESTAMP WITH TIME ZONE", "datetime",
    "datetime(6)", "DATETIME", "datetime2", "datetime2(7)", "datetimeoffset",
    "smalldatetime"
  )
  no_instantes <- c(
    "date", "DATE", "time", "time(6)", "TIME", "timetz",
    "time with time zone", "TIME WITH TIME ZONE", "interval", "INTERVAL",
    "year", "text", "varchar(20)", "my_timestamp", "uptimestamp", NA
  )
  for (tipo in instantes) {
    expect_true(lupa:::.tipo_instante_motor_dbi(tipo), info = tipo)
  }
  for (tipo in no_instantes) {
    expect_false(lupa:::.tipo_instante_motor_dbi(tipo), info = tipo)
  }
  testthat::local_mocked_bindings(
    .senas_conexion_dbi = function(conexion) conexion, .package = "lupa"
  )
  mariadb <- "mariadbconnection rmariadb 11.8"
  sqlite <- "sqliteconnection rsqlite"
  expect_true(lupa:::.es_instante_dbi(character(), "datetime", mariadb))
  expect_identical(
    lupa:::.valor_instante_moda_dbi(
      mariadb, lupa:::.es_instante_dbi(character(), "datetime", mariadb)
    ),
    "CAST(%s AS CHAR)"
  )
  expect_false(lupa:::.es_instante_dbi(character(), "date", mariadb))
  # En SQLite el tipo declarado no decide; el prototipo si.
  expect_false(lupa:::.es_instante_dbi(numeric(), "TIMESTAMP", sqlite))
  expect_true(lupa:::.es_instante_dbi(
    as.POSIXct(character(), tz = "UTC"), "TIMESTAMP", sqlite
  ))
})
