testthat::test_that("la cuenta textual pliega en R los crudos binarios", {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("DBI")
  testthat::skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t (x TEXT)")
  datos <- data.frame(
    x = c("NA", "na", paste0(" SIN INFORMACI", intToUtf8(211), "N "),
          "sin informacion", "dato", NA),
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "t", datos, append = TRUE)
  memoria <- perfilar(
    datos, proteger_datos_personales = FALSE,
    analizar_dependencias = FALSE
  )
  sql <- perfilar_dbi(
    con, "t", muestra = 1, bloque_muestra = "solo_agregados",
    proteger_datos_personales = FALSE, analizar_dependencias = FALSE
  )
  fila_memoria <- memoria$columnas[memoria$columnas$columna == "x", ]
  fila_sql <- sql$resumen_tabla$columnas[
    sql$resumen_tabla$columnas$columna == "x", ]
  testthat::expect_equal(
    fila_sql$n_faltantes_disfrazados,
    fila_memoria$n_faltantes_disfrazados
  )
  registro <- sql$resumen_tabla$sql[
    sql$resumen_tabla$sql$columna == "x" &
      sql$resumen_tabla$sql$metrica == "n_faltantes_disfrazados", ,
    drop = FALSE
  ]
  testthat::expect_equal(registro$estado, "calculado")
  testthat::expect_match(registro$sql, "COLLATE BINARY")
  testthat::expect_false(grepl("LOWER|TRIM|REPLACE", registro$sql))
})

testthat::test_that("la cota de crudos declara la cuenta", {
  testthat::skip_on_cran()
  policy <- list(cadenas = character(), numericos = numeric())
  datos <- data.frame(
    raw = paste0("v", seq_len(.COTA_CARDINALIDAD_AUSENCIA_DBI + 1L)),
    n = 1,
    stringsAsFactors = FALSE
  )
  salida <- .plegar_distintos_faltantes_dbi(
    datos, policy, "tabla_completa", "SELECT", "sqlite",
    .COTA_CARDINALIDAD_AUSENCIA_DBI
  )
  testthat::expect_false(salida$ok)
  testthat::expect_false(salida$decision$exacta)
  testthat::expect_match(salida$decision$motivo, "supera la cota")
})

testthat::test_that("RMySQL distingue texto de binario declarado", {
  testthat::skip_on_cran()
  testthat::expect_true(.faltantes_dbi_tipo_texto(character(), "BLOB/TEXT"))
  testthat::expect_false(.faltantes_dbi_tipo_texto(raw(), "VARBINARY"))
})
