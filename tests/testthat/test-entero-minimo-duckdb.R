# El cliente de R entrega el entero -2^31 de una columna INTEGER de DuckDB como
# NA. El resumen publicaba el minimo sin valor sin decir por que, y la muestra
# lo contaba como faltante. Se declara en la cobertura con su causa, y lo que la
# muestra calcula sobre esa lectura no se publica como calculado. Una columna
# BIGINT, o INTEGER sin ese valor, no cambia.
testthat::skip_on_cran()
testthat::skip_if_not_installed("duckdb")

.ted_perfil <- function(tipo, valores) {
  con <- DBI::dbConnect(.duckdb_prueba(), dbdir = ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, paste0("CREATE TABLE t (x ", tipo, ", y INTEGER)"))
  filas <- paste0("(", valores, ", ", seq_along(valores), ")", collapse = ", ")
  DBI::dbExecute(con, paste0("INSERT INTO t VALUES ", filas))
  suppressWarnings(suppressMessages(perfilar_dbi(con, "t")))
}

.ted_declarada <- function(r, columna = "x") {
  cob <- r$resumen_tabla$cobertura
  cob[cob$elemento == columna & cob$estado == "degradado" &
        grepl("-2^31", cob$motivo, fixed = TRUE), , drop = FALSE]
}

test_that("una columna INTEGER con -2^31 se declara con su causa", {
  r <- .ted_perfil("INTEGER", c("-2147483648", "2", "3", "NULL"))
  expect_identical(nrow(.ted_declarada(r)), 1L)
  expect_identical(nrow(.ted_declarada(r, "y")), 0L)
  sql <- r$resumen_tabla$sql
  fila <- sql[sql$columna == "x" & sql$metrica == "minimo", , drop = FALSE]
  expect_identical(as.character(fila$estado), "no_disponible")
  expect_match(fila$motivo, "-2^31", fixed = TRUE)
  # La muestra no publica como calculado lo que depende de ese valor.
  m <- r$perfil_muestra$columnas
  fx <- m[m$columna == "x", , drop = FALSE]
  for (campo in intersect(c("minimo", "maximo", "n_faltantes", "n_distintos"),
                          names(fx))) {
    expect_true(is.na(fx[[campo]]), info = campo)
  }
  # La otra columna se perfila como siempre.
  fy <- m[m$columna == "y", , drop = FALSE]
  expect_identical(as.numeric(fy$n_faltantes), 0)
  expect_identical(as.numeric(fy$maximo), 4)
  # Sin divergencias de la corroboracion sobre la columna declarada.
  cob <- r$resumen_tabla$cobertura
  expect_false(any(grepl("^x::", cob$elemento) & cob$estado == "divergencia"))
})

test_that("BIGINT, e INTEGER sin -2^31, no cambian", {
  r <- .ted_perfil("BIGINT", c("-2147483648", "2", "3"))
  expect_identical(nrow(.ted_declarada(r)), 0L)
  f <- r$resumen_tabla$columnas
  f <- f[f$columna == "x", , drop = FALSE]
  expect_identical(f$minimo, -2147483648)
  for (valores in list(c("-2147483647", "2", "3"), c("2147483647", "1"),
                       c("NULL", "NULL"))) {
    r <- .ted_perfil("INTEGER", valores)
    expect_identical(nrow(.ted_declarada(r)), 0L)
    f <- r$resumen_tabla$columnas
    f <- f[f$columna == "x", , drop = FALSE]
    n <- suppressWarnings(as.numeric(valores))
    if (any(!is.na(n))) expect_identical(f$minimo, min(n, na.rm = TRUE))
  }
})
