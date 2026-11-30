# El entero -2^31 es el faltante de los enteros de R: RSQLite lo entrega como
# NA en un agregado de una columna INTEGER. El resumen de la tabla lo lee como
# doble cuando la columna lo guarda, sin tocar las columnas que no, y sin
# convertir a doble un entero ancho, que redondearia.
testthat::skip_on_cran()
testthat::skip_if_not_installed("RSQLite")

.tem_perfil <- function(valores, tipo = "INTEGER") {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, paste0("CREATE TABLE t (x ", tipo, ")"))
  for (v in valores) {
    DBI::dbExecute(con, paste0("INSERT INTO t VALUES (", v, ")"))
  }
  suppressWarnings(suppressMessages(perfilar_dbi(con, "t")))
}

.tem_fila <- function(r) {
  col <- r$resumen_tabla$columnas
  col[col$columna == "x", , drop = FALSE]
}

.tem_estado <- function(r, metrica) {
  sql <- r$resumen_tabla$sql
  as.character(sql$estado[sql$columna == "x" & sql$metrica == metrica][[1L]])
}

.tem_usa_real <- function(r) {
  any(grepl("AS REAL", r$resumen_tabla$sql$sql, fixed = TRUE))
}

test_that("el resumen publica -2^31 como valor y no como faltante", {
  # Solo.
  r <- .tem_perfil(c("-2147483648", "-2147483648"))
  f <- .tem_fila(r)
  expect_identical(f$minimo, -2147483648)
  expect_identical(f$maximo, -2147483648)
  expect_identical(as.numeric(f$moda), -2147483648)
  expect_identical(f$n_faltantes, 0)
  expect_identical(.tem_estado(r, "minimo"), "calculado")
  expect_identical(.tem_estado(r, "moda"), "calculado")
  # Junto a otros enteros.
  r <- .tem_perfil(c("-2147483648", "2", "3"))
  f <- .tem_fila(r)
  expect_identical(f$minimo, -2147483648)
  expect_identical(f$maximo, 3)
  expect_identical(.tem_estado(r, "minimo"), "calculado")
  # Junto a un real.
  r <- .tem_perfil(c("-2147483648", "2.5"))
  f <- .tem_fila(r)
  expect_identical(f$minimo, -2147483648)
  expect_identical(f$maximo, 2.5)
  # Concuerda con el perfil en memoria.
  m <- perfilar(data.frame(x = c(-2147483648, 2, 3)))$columnas
  m <- m[m$columna == "x", , drop = FALSE]
  r <- .tem_perfil(c("-2147483648", "2", "3"))
  f <- .tem_fila(r)
  expect_identical(f$minimo, m$minimo)
  expect_identical(f$maximo, m$maximo)
  expect_equal(f$media, m$media)
})

test_that("las columnas sin -2^31 se leen como siempre", {
  for (valores in list(c("-2147483647", "2", "5"),
                       c("2147483647", "-2147483647", "1"),
                       c("2147483648", "1"))) {
    r <- .tem_perfil(valores)
    f <- .tem_fila(r)
    num <- as.numeric(valores)
    expect_identical(f$minimo, min(num))
    expect_identical(f$maximo, max(num))
    expect_false(.tem_usa_real(r))
  }
  r <- .tem_perfil(c("-2147483648", "2"))
  expect_true(.tem_usa_real(r))
})

test_that("un entero ancho no se convierte a doble", {
  # 2^53 + 1 no cabe exacto en un doble: el resumen no lo publica, y la
  # sentencia no lo lee como doble.
  for (valores in list(c("9007199254740993", "5"),
                       c("9007199254740993", "9007199254740995"),
                       c("-2147483648", "9007199254740993"))) {
    r <- .tem_perfil(valores)
    expect_false(.tem_usa_real(r))
    expect_identical(.tem_estado(r, "minimo"), "no_disponible")
    expect_true(is.na(.tem_fila(r)$minimo))
  }
})
