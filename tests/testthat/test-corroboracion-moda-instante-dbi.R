# La moda del resumen SQL es la celda que escribe el motor (`...00.123456`) y la
# del perfil de la muestra, el doble con que R la leyo
# (`...00.12345600128173828`): son el mismo instante. Comparadas como texto, toda
# columna `TIMESTAMP` con fraccion y un valor repetido -las filas de una misma
# transaccion- declaraba una divergencia entre los dos bloques, con su aviso.
testthat::skip_on_cran()

test_that("la moda de un instante con fraccion no es una divergencia", {
  # El motor escribe `infinity` y R, `Inf`: son el mismo valor.
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  divergencias <- function(valor) {
    con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
    DBI::dbExecute(con, "CREATE TABLE t (x TIMESTAMP)")
    DBI::dbExecute(con, paste0(
      "INSERT INTO t VALUES ('", valor, "'), ('", valor,
      "'), ('2024-01-01'), ('2024-02-01')"
    ))
    r <- suppressWarnings(suppressMessages(perfilar_dbi(
      con, "t", fecha = "2026-01-15"
    )))$resumen_tabla
    list(n = r$meta$corroboracion_bloques$divergencias,
         detalle = paste(unlist(r$cobertura), collapse = " "))
  }
  for (valor in c("2024-02-29 10:13:00.123456", "2500-01-17 05:12:03.000001",
                  "0900-01-01 00:00:00.000001", "1969-12-31 23:59:59.999999",
                  "9999-12-31 23:59:59.999999", "2024-02-29 10:13:00")) {
    expect_equal(divergencias(valor)$n, 0, info = valor)
  }
  for (valor in c("infinity", "-infinity")) {
    expect_equal(divergencias(valor)$n, 0, info = valor)
  }
  mismo <- lupa:::.mismo_instante_dbi
  expect_false(mismo("2024-02-29 10:13:00.123456 UTC", "2024-02-29 10:13:00.123457 UTC"))
  expect_false(mismo("2024-02-29 10:13:00 UTC", NA))
  expect_false(mismo("2024-02-29", "2024-03-01"))
  expect_true(mismo("infinity", "Inf UTC"))
  expect_true(mismo("-infinity", "-Inf"))
  expect_false(mismo("infinity", "-Inf UTC"))
  # Una fecha que un controlador invente en lugar del infinito no lo es.
  expect_false(mismo("infinity", "294247-01-10 04:00:54.775390625 UTC"))
})

test_that("un texto con forma de instante se compara como texto", {
  # Cinco `...T00:00:00` y cinco `... 00:00:00`: el mismo instante en dos celdas
  # de texto distintas. La muestra lee solo las primeras.
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  corroborada <- function(tipo) {
    DBI::dbExecute(con, "DROP TABLE IF EXISTS t")
    DBI::dbExecute(con, paste0("CREATE TABLE t (id INTEGER, x ", tipo, ")"))
    DBI::dbExecute(con, paste0(
      "INSERT INTO t SELECT i, CASE WHEN i <= 5 THEN '2024-01-01T00:00:00' ",
      "ELSE '2024-01-01 00:00:00' END FROM range(1, 11) AS r(i)"
    ))
    r <- suppressWarnings(suppressMessages(perfilar_dbi(
      con, "t", fecha = "2026-01-15", muestra = 5L, orden_muestra = "id"
    )))
    expect_identical(
      r$perfil_muestra$columnas$tipo_inferido[[2L]], "fecha-hora"
    )
    !any(grepl("x::moda", as.character(r$resumen_tabla$cobertura$elemento),
               fixed = TRUE))
  }
  expect_false(corroborada("VARCHAR"))
  expect_true(corroborada("TIMESTAMP"))
})
