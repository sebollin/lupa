# La moda del resumen SQL es la celda que escribe el motor (`...00.123456`) y la
# del perfil de la muestra, el doble con que R la leyo
# (`...00.12345600128173828`): son el mismo instante. Comparadas como texto, toda
# columna `TIMESTAMP` con fraccion y un valor repetido -las filas de una misma
# transaccion- declaraba una divergencia entre los dos bloques, con su aviso.
testthat::skip_on_cran()

test_that("la moda de un instante con fraccion no es una divergencia", {
  # Una fecha que el controlador inventa en lugar de `infinity` no es el mismo
  # instante, y se declara.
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
  infinita <- divergencias("infinity")
  expect_equal(infinita$n, 1)
  expect_match(infinita$detalle, "(SQL) = infinity", fixed = TRUE)
  mismo <- lupa:::.mismo_instante_dbi
  expect_false(mismo("2024-02-29 10:13:00.123456 UTC", "2024-02-29 10:13:00.123457 UTC"))
  expect_false(mismo("2024-02-29 10:13:00 UTC", NA))
  expect_false(mismo("2024-02-29", "2024-03-01"))
})
