testthat::skip_on_cran()

# NoNulo con `valores_nulos` sobre una columna de texto: `medir_dbi()` pide los
# valores crudos distintos y R decide cuales son ausencia. Cuando ninguno lo
# es, ninguna celda deja de cumplir: `medir()` cuenta todas las presentes.
.sin_crudos_conexiones <- function() {
  salida <- list()
  if (requireNamespace("RSQLite", quietly = TRUE)) {
    salida$sqlite <- function() DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  }
  if (requireNamespace("duckdb", quietly = TRUE)) {
    salida$duckdb <- function() DBI::dbConnect(
      duckdb::duckdb(shared_home = FALSE), ":memory:"
    )
  }
  salida
}

testthat::test_that(
  "NoNulo cuenta todas las celdas cuando ningun crudo es ausencia", {
    testthat::skip_if_not_installed("DBI")
    conexiones <- .sin_crudos_conexiones()
    testthat::skip_if(!length(conexiones), "no hay un controlador local")
    casos <- list(
      numero_como_texto = list(x = c("-9.0", "1", "2", "3", "4"), vn = -9),
      cadena_ausente = list(x = c("a", "b", NA, "c"), vn = "xx"),
      con_una_presente = list(x = c("xx", "a", "b", NA), vn = c("xx", "zz"))
    )
    fecha <- as.POSIXct("2026-01-01", tz = "UTC")
    for (motor in names(conexiones)) {
      con <- conexiones[[motor]]()
      for (nombre in names(casos)) {
        caso <- casos[[nombre]]
        datos <- data.frame(x = caso$x, stringsAsFactors = FALSE)
        DBI::dbWriteTable(con, "d", datos, overwrite = TRUE)
        mod <- modelo(instanciar(
          especializar(metricas_nucleo()$NoNulo, "NN",
                       valores_nulos = caso$vn),
          "d", "x"
        ))
        memoria <- medir(
          mod, list(d = DBI::dbReadTable(con, "d")), id_medicion = "mem",
          detalle = "resumen", fecha = fecha
        )
        en_motor <- medir_dbi(mod, con, id_medicion = "dbi", fecha = fecha)
        testthat::expect_identical(
          as.numeric(en_motor$numerador), as.numeric(memoria$numerador),
          info = paste(motor, nombre)
        )
        testthat::expect_identical(
          as.numeric(en_motor$resultado), as.numeric(memoria$resultado),
          info = paste(motor, nombre)
        )
      }
      if (identical(motor, "duckdb")) {
        DBI::dbDisconnect(con, shutdown = TRUE)
      } else {
        DBI::dbDisconnect(con)
      }
    }
  }
)
