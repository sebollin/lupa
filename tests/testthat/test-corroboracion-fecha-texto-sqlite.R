# SQLite no tiene tipo fecha: una columna declarada `DATETIME` o `DATE` es de
# afinidad numerica y guarda el texto que le escriben. El resumen deja sus
# magnitudes sin publicar, con el motivo, y la muestra lee ese texto como fechas:
# su `desvio` y sus ceros no son los de una columna numerica, y la corroboracion
# los declaraba tres divergencias en una tabla comun.
testthat::skip_on_cran()

.cft_corrida <- function(tipo, valores, ...) {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, paste("CREATE TABLE t (id INTEGER PRIMARY KEY, x", tipo, ")"))
  DBI::dbExecute(con, paste0(
    "INSERT INTO t VALUES ",
    paste0("(", seq_along(valores), ", ", valores, ")", collapse = ", ")
  ))
  r <- suppressWarnings(suppressMessages(
    perfilar_dbi(con, "t", fecha = "2026-01-15", ...)
  ))
  cobertura <- r$resumen_tabla$cobertura
  meta <- r$resumen_tabla$meta$corroboracion_bloques
  list(
    divergen = cobertura$elemento[cobertura$estado == "divergencia"],
    no_comparadas = meta$no_comparadas, meta = meta,
    sql = r$resumen_tabla$sql, muestra = r$perfil_muestra$columnas
  )
}

.cft_escritas <- list(
  instante = c("'2024-01-01 10:20:30'", "'2024-03-01 00:00:00'",
               "'2024-05-09 01:02:03'", "'2024-01-01 10:20:30'", "NULL"),
  fecha = c("'2024-01-01'", "'2024-03-01'", "'2024-05-09'", "'2024-01-01'", "NULL"),
  iso = c("'2024-01-01T10:20:30'", "'2024-03-01T00:00:00'",
          "'2024-05-09T01:02:03'", "'2024-01-01T10:20:30'", "NULL")
)

test_that("una DATETIME de SQLite guardada como texto no diverge", {
  for (tipo in c("DATETIME", "DATE", "TIMESTAMP", "datetime(6)", "TIMESTAMP WITH TIME ZONE")) {
    for (forma in names(.cft_escritas)) {
      info <- paste(tipo, forma)
      r <- .cft_corrida(tipo, .cft_escritas[[forma]])
      expect_identical(r$divergen, character(), info = info)
      # Lo que no se comparo se dice, con su causa, y lo demas se comparo.
      de_x <- r$no_comparadas[r$no_comparadas$columna == "x", ]
      expect_true(all(c("desvio", "n_ceros", "n_negativos") %in% de_x$metrica),
                  info = info)
      expect_identical(unique(de_x$causa), "no_disponible_en_resumen", info = info)
      expect_false(any(c("n_faltantes", "n_distintos", "moda", "frecuencia_moda") %in%
                         de_x$metrica), info = info)
      # El resumen sigue diciendo por que no las publica.
      motivo <- r$sql$motivo[r$sql$columna == "x" & r$sql$metrica == "desvio"]
      expect_match(motivo, "no se pudo leer como n\u00famero", info = info)
    }
  }
})

test_that("fuera de una columna de fecha que guarda solo fechas, si diverge", {
  magnitudes <- paste0("x::", c("desvio", "n_ceros", "n_negativos"))
  fechas <- .cft_escritas$fecha
  # Declarada de numero, el texto es la diferencia que hay que declarar.
  for (tipo in c("INTEGER", "REAL", "NUMERIC", "TIME")) {
    expect_setequal(.cft_corrida(tipo, fechas)$divergen, magnitudes)
  }
  # Declarada de fecha, con numeros o con un texto que no es una fecha.
  muchas <- paste0("'2024-01-", sprintf("%02d", 1:18), "'")
  con_numeros <- .cft_corrida("DATETIME", c(muchas, "5", "6"))
  expect_identical(con_numeros$muestra$tipo_inferido[2L], "fecha")
  expect_setequal(con_numeros$divergen, magnitudes)
  con_texto <- .cft_corrida("DATETIME", c(muchas, "'sin dato'"))
  expect_identical(con_texto$muestra$tipo_inferido[2L], "fecha")
  expect_setequal(con_texto$divergen, magnitudes)
})

test_that("con `TIME` en el nombre, solo un instante es de fecha", {
  columnas <- c("a", "b", "c", "d", "e", "f")
  preparacion <- list(
    tipo_mixto = data.frame(columna = columnas, solo_texto = c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE)),
    tipos_pragma = c(a = "TIMESTAMP", b = "time", c = "TIME(3)", d = "DATETIME",
                     e = "NUMERIC", f = "DATE")
  )
  expect_identical(.columnas_fecha_como_texto_dbi(preparacion), c("a", "d"))
  expect_identical(.columnas_fecha_como_texto_dbi(list()), character())
})

test_that("declarada TEXT, la misma columna tampoco diverge", {
  for (valores in .cft_escritas) {
    expect_identical(.cft_corrida("TEXT", valores)$divergen, character())
  }
})

test_that("un numero guardado como texto en una columna numerica si diverge", {
  # La muestra lee `1,5` y el motor no: esa diferencia es la que se declara.
  r <- .cft_corrida("NUMERIC", c("'1,5'", "'2,5'", "'4,25'", "'1,5'"))
  expect_identical(r$muestra$tipo_inferido[r$muestra$columna == "x"], "doble")
  expect_true("x::maximo" %in% r$divergen)
})
