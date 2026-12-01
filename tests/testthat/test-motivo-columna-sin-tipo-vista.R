# El motivo de una columna sin tipo vale para una tabla y para una vista: no dice
# como se guardan los valores.
testthat::skip_on_cran()
testthat::skip_if_not_installed("RSQLite")

.mtv_motivo <- function(con, tabla) {
  r <- suppressWarnings(suppressMessages(perfilar_dbi(con, tabla)))
  s <- as.data.frame(r$resumen_tabla$sql)
  s <- s[s$metrica == "minimo" & s$columna == "x", , drop = FALSE]
  as.character(s$motivo[[1L]])
}

test_that("el texto es cierto en una vista calculada y en una vista de una sin tipo", {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t0 (a INTEGER)")
  DBI::dbExecute(con, "INSERT INTO t0 VALUES (1), (2), (3)")
  DBI::dbExecute(con, "CREATE VIEW v1 AS SELECT a = 1 AS x FROM t0")
  DBI::dbExecute(con, "CREATE TABLE t1 (x)")
  DBI::dbExecute(con, "INSERT INTO t1 VALUES (9007199254740993), (2.5), (1)")
  DBI::dbExecute(con, "CREATE VIEW v2 AS SELECT x FROM t1")
  for (tabla in c("v1", "v2", "t1")) {
    m <- .mtv_motivo(con, tabla)
    expect_match(m, "no declara tipo en SQLite", fixed = TRUE, info = tabla)
    expect_false(grepl("guarda su propio tipo", m, fixed = TRUE), info = tabla)
    expect_false(grepl("se miden aparte", m, fixed = TRUE), info = tabla)
    expect_false(grepl("DBI expuso", m, fixed = TRUE), info = tabla)
  }
})
