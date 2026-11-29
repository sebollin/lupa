testthat::test_that("NoNulo usa la lista cruda que decide R", {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("DBI")
  testthat::skip_if_not_installed("RSQLite")
  datos <- data.frame(x = c("NA", "na", "dato", NA), stringsAsFactors = FALSE)
  mod <- modelo(instanciar(
    especializar(metricas_nucleo()$NoNulo, "NN", valores_nulos = "na"),
    "d", "x"
  ))
  memoria <- medir(
    mod, list(d = datos), id_medicion = "mem", detalle = "resumen",
    fecha = as.POSIXct("2026-01-01", tz = "UTC")
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "d", datos)
  motor <- medir_dbi(
    mod, con, id_medicion = "dbi",
    fecha = as.POSIXct("2026-01-01", tz = "UTC")
  )
  testthat::expect_equal(motor$resultado, memoria$resultado)
  sentencias <- attr(motor, "ejecucion_dbi")$sql
  testthat::expect_true(length(sentencias) >= 2L)
  testthat::expect_match(sentencias[[1L]], "COLLATE BINARY")
  testthat::expect_match(sentencias[[2L]], "IN \\('NA', 'na'\\)")
  testthat::expect_false(grepl("LOWER|TRIM|REPLACE", paste(sentencias, collapse = " ")))
})

testthat::test_that("los motores de NoNulo fijan el cotejamiento binario", {
  testthat::skip_on_cran()
  testthat::expect_match(
    .sql_texto_binario_dbi("x", "postgresql"), "COLLATE \\\"C\\\""
  )
  testthat::expect_match(
    .sql_texto_binario_dbi("x", "mysql"), "utf8mb4_bin"
  )
  testthat::expect_match(
    .sql_texto_binario_dbi("x", "mariadb"), "utf8mb4_bin"
  )
  testthat::expect_match(
    .sql_texto_binario_dbi("x", "sqlserver"), "BIN2"
  )
})
