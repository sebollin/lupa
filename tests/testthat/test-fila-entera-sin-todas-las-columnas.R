# Contar filas repetidas, completas o vacias necesita todas las columnas. Con una que no
# se lee, `perfil_muestra` comparaba las demas y daba filas duplicadas que no hay, con su
# hallazgo de error. El resumen ya no las contaba.
testthat::skip_on_cran()
skip_if_not_installed("duckdb")

test_that("con una columna que no se lee no se afirman filas repetidas ni vacias", {
  .saltar_con_duckdb_viejo()
  con <- DBI::dbConnect(.duckdb_prueba(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  # El controlador no trae un arreglo de largo fijo.
  DBI::dbExecute(con, "CREATE TABLE t (a INTEGER, b VARCHAR, fija INTEGER[2])")
  DBI::dbExecute(con, paste(
    "INSERT INTO t VALUES (1, 'x', [1, 2]), (1, 'x', [3, 4]), (NULL, NULL, [5, 6]),",
    "(2, 'y', NULL)"
  ))
  perfil <- function(tabla, ...) suppressWarnings(suppressMessages(perfilar_dbi(
    con, tabla, fecha = "2026-01-15", ...
  )))$perfil_muestra
  for (via in list(list(), list(universo = "muestra_motor", muestra_motor = 100))) {
    r <- do.call(perfil, c(list("t"), via))
    expect_false("fija" %in% r$columnas$columna)
    expect_true(all(is.na(unlist(r$general[c(
      "filas_completas", "filas_duplicadas", "filas_en_grupos_duplicados"
    )]))))
    expect_false(any(c("filas_duplicadas", "filas_vacias") %in% r$hallazgos$tipo_hallazgo))
    dichos <- r$cobertura_diagnosticos
    dichos <- dichos$motivo[dichos$diagnostico %in% c("filas_duplicadas", "filas_vacias")]
    expect_length(dichos, 2L)
    expect_match(dichos, "`fija`", fixed = TRUE)
  }
  # Un cero vale: distintas en dos columnas, distintas en todas.
  DBI::dbExecute(con, "DELETE FROM t WHERE a = 1 AND fija = [3, 4]")
  expect_identical(as.numeric(perfil("t")$general$filas_duplicadas), 0)
  # Y con todas las columnas se cuentan como siempre.
  DBI::dbExecute(con, "CREATE TABLE entera AS SELECT * FROM (VALUES (1, 'x'), (1, 'x')) v(a, b)")
  r <- perfil("entera")
  expect_identical(as.numeric(r$general$filas_duplicadas), 1)
  expect_true("filas_duplicadas" %in% r$hallazgos$tipo_hallazgo)
})
