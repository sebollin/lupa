# La moda publicada es una de las celdas. En DuckDB una lista, un arreglo, una
# estructura o un mapa se agrupan enteros, pero el valor llega a R como lista o
# como tabla y se escribia su primer elemento: `[1,2],[1,2],[3]` publicaba la
# moda `1`, `calculado`. Como la de un BLOB, esa moda no se publica: queda
# `no_disponible`, la cobertura lo dice y `frecuencia_moda` es la que cuenta el
# motor sobre el valor entero.
testthat::skip_on_cran()

test_that("la moda de una columna compuesta de DuckDB no es un fragmento de celda", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, paste(
    "CREATE TABLE t (lista INTEGER[], textos VARCHAR[], anidada INTEGER[][],",
    "estructura STRUCT(a INTEGER, b VARCHAR), mapa MAP(VARCHAR, INTEGER),",
    "control INTEGER)"
  ))
  DBI::dbExecute(con, paste(
    "INSERT INTO t VALUES",
    "([1,2], ['a','b'], [[1],[2]], {'a':1,'b':'uno'}, MAP {'k': 1}, 7),",
    "([1,2], ['a','b'], [[1],[2]], {'a':1,'b':'uno'}, MAP {'k': 1}, 7),",
    "([3], ['c'], [[3]], {'a':2,'b':'dos'}, MAP {'j': 2}, 8),",
    "(NULL, NULL, NULL, NULL, NULL, NULL)"
  ))
  compuestas <- c("lista", "textos", "anidada", "estructura", "mapa")
  for (via in c("con_muestra", "solo_agregados")) {
    r <- suppressWarnings(suppressMessages(perfilar_dbi(
      con, "t", bloque_muestra = via, fecha = "2026-01-15",
      avisar_costo_distintos = FALSE, avisar_costo_moda = FALSE,
      avisar_costo_mediana = FALSE
    )))
    columnas <- r$resumen_tabla$columnas
    sql <- r$resumen_tabla$sql
    for (columna in compuestas) {
      fila <- columnas[columnas$columna == columna, ]
      expect_true(is.na(fila$moda), info = paste(via, columna))
      expect_equal(as.numeric(fila$frecuencia_moda), 2, info = paste(via, columna))
      estado <- sql$estado[sql$columna == columna & sql$metrica == "moda"]
      expect_identical(estado, "no_disponible", info = paste(via, columna))
      expect_true(paste0(columna, "::moda") %in% r$resumen_tabla$cobertura$elemento,
                  info = paste(via, columna))
      # El motor distingue los valores enteros: dos distintos.
      expect_equal(as.numeric(fila$n_distintos), 2, info = paste(via, columna))
    }
    expect_identical(as.character(columnas$moda[columnas$columna == "control"]), "7")
  }
})
