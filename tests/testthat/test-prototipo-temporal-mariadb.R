# RMariaDB entrega sin clase la columna de una lectura sin filas: un `DATETIME`
# es `numeric(0)`. Quien decide si una columna es numerica mira esa lectura, y el
# resumen publicaba la media de los digitos de la fecha (`20240101102030`) como
# calculada. Sin servidor: lo que el paquete hace con lo que el controlador da.
testthat::skip_on_cran()

.ptm_conexion <- function(clase = "MariaDBConnection") structure(list(), class = clase)

test_that("la lectura sin filas de MariaDB lleva la clase que informa el controlador", {
  crudo <- data.frame(i = integer(), g = numeric(), f = numeric(), t = numeric(),
                      h = numeric(), x = character())
  tipos <- c("integer", "integer64", "Date", "POSIXct", "hms", "string")
  salida <- .prototipo_temporal_dbi(.ptm_conexion(), crudo, tipos)
  expect_identical(
    lapply(salida, class),
    list(i = "integer", g = "numeric", f = "Date", t = c("POSIXct", "POSIXt"),
         h = c("hms", "difftime"), x = "character")
  )
  expect_identical(nrow(salida), 0L)
  # La que ya trae su clase, y la de otro controlador, quedan como estan.
  expect_identical(.prototipo_temporal_dbi(.ptm_conexion(), salida, tipos), salida)
  expect_identical(
    .prototipo_temporal_dbi(.ptm_conexion("SQLiteConnection"), crudo, tipos), crudo
  )
  expect_identical(.prototipo_temporal_dbi(.ptm_conexion(), crudo, NULL), crudo)
  expect_null(.prototipo_temporal_dbi(.ptm_conexion(), NULL, tipos))
})

test_that("un tipo de tiempo manda sobre un prototipo numerico, tambien si llega como clase de R", {
  for (tipo in c("Date", "POSIXct", "hms", "difftime", "datetime", "DATETIME(6)",
                 "timestamp", "time", "timestamp without time zone")) {
    expect_false(.es_numerico_dbi(numeric(), tipo), info = tipo)
  }
  for (tipo in c("integer", "integer64", "double", "decimal(10,2)", NA)) {
    expect_true(.es_numerico_dbi(numeric(), tipo), info = tipo)
  }
})
