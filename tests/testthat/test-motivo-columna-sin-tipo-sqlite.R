# Una columna de SQLite sin tipo declarado no recibe agregados cuantitativos, y
# su motivo dice por que: no declara tipo, y el controlador la expone como
# `logical` porque asi lee una tabla sin filas. No dice que DBI "expuso" un tipo
# como si fuera el de lo que guarda.
testthat::skip_on_cran()
testthat::skip_if_not_installed("RSQLite")

.mst_motivos <- function(con) {
  r <- suppressWarnings(suppressMessages(perfilar_dbi(con, "t")))
  s <- as.data.frame(r$resumen_tabla$sql)
  s <- s[s$metrica == "minimo", , drop = FALSE]
  stats::setNames(as.character(s$motivo), as.character(s$columna))
}

test_that("la columna sin tipo con enteros anchos declara el motivo verdadero", {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t (a, b TEXT, c INTEGER)")
  DBI::dbExecute(con, paste(
    "INSERT INTO t VALUES (9007199254740993, 'z', 5), (2.5, 'y', 6), (1, 'w', 7)"
  ))
  m <- .mst_motivos(con)
  expect_match(m[["a"]], "no declara tipo en SQLite", fixed = TRUE)
  expect_false(grepl("DBI expuso", m[["a"]], fixed = TRUE))
  # El de un texto conserva lo que dijo el controlador.
  expect_match(m[["b"]], "DBI expuso la columna como `character`", fixed = TRUE)
  # Una columna con tipo se calcula como siempre.
  expect_true(is.na(m[["c"]]))
})

test_that("una columna logica de otro motor conserva su texto", {
  testthat::skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(.duckdb_prueba(), dbdir = ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t (b BOOLEAN)")
  DBI::dbExecute(con, "INSERT INTO t VALUES (TRUE), (FALSE), (TRUE)")
  m <- .mst_motivos(con)
  expect_match(m[["b"]], "DBI expuso la columna como `logical`", fixed = TRUE)
})
