# Dos cuentas se repetian por cada columna sobre toda la tabla, y el tiempo por
# columna crecia con la cantidad de columnas: los nombres de las demas, para saber
# si hay una coordenada, y el `CREATE TABLE`, para saber el tipo declarado.
testthat::skip_on_cran()

test_that("los nombres de las otras columnas se miran solo si hace falta", {
  miradas <- 0L
  original <- lupa:::.dominio_tokens
  testthat::local_mocked_bindings(.dominio_tokens = function(nombre) {
    miradas <<- miradas + 1L
    original(nombre)
  }, .package = "lupa")
  contar <- function(n) {
    miradas <<- 0L
    datos <- as.data.frame(stats::setNames(
      rep(list(c("2025-01-01", "2024-03-04", "2024-03-04")), n), paste0("f", seq_len(n))
    ))
    perfilar(datos, fecha = "2026-01-15")
    miradas
  }
  # Lineal: con el doble de columnas, el doble. Era el cuadruple.
  expect_lte(contar(40L), 2 * contar(20L))
})

test_that("una coordenada abreviada sigue mirando a su pareja", {
  regla <- function(nombres, indice, contenido = function(j) TRUE) {
    resultados <- rep(list(list(inferencia = list(tipo = "doble"))), length(nombres))
    lupa:::.dominio_regla_inferida(
      nombres[[indice]], lupa:::.dominio_tokens(nombres[[indice]]), nombres, indice,
      resultados, contenido
    )
  }
  pareja <- regla(c("id", "lat", "lon"), 2L)
  expect_identical(pareja$tipo_dominio, "latitud")
  expect_null(pareja$solo_aviso)
  expect_true(regla(c("id", "lat", "total"), 2L)$solo_aviso)
  # Con la latitud completa aparte, la abreviatura no es de ese par.
  expect_null(regla(c("latitud", "lat", "lon"), 2L))
  expect_null(regla(c("longitud", "ancho"), 1L))
  expect_identical(regla(c("longitud", "latitud"), 1L)$tipo_dominio, "longitud")
  # `long` es pareja solo si su contenido lo parece.
  expect_null(regla(c("lat", "long"), 1L)$solo_aviso)
  expect_true(regla(c("lat", "long"), 1L, function(j) FALSE)$solo_aviso)
})

test_that("el `CREATE TABLE` se parte una vez por tabla y da las mismas definiciones", {
  sql <- paste0(
    "CREATE TABLE t (\"a, b\" CHAR(5), `e f` CHAR(3), [g, h] NCHAR(4), ",
    "i DECIMAL(10, 2), j CHAR(4) CHECK (j IN ('x', 'y, (z')), Sin, ",
    "CONSTRAINT u UNIQUE (i, j))"
  )
  tipo <- lupa:::.tipo_declarado_sql_columna_dbi
  declaradas <- lupa:::.definiciones_sql_tabla_dbi(sql)
  esperado <- c(i = "DECIMAL(10, 2)", I = "DECIMAL(10, 2)",
                j = "CHAR(4) CHECK (j IN ('x', 'y, (z'))", Sin = NA, u = NA, no = NA)
  for (campo in names(esperado)) {
    expect_identical(tipo(sql, campo), esperado[[campo]], info = campo)
    expect_identical(tipo(declaradas, campo), esperado[[campo]], info = campo)
  }
  for (malo in list(NULL, "", NA_character_, "sin parentesis", c("a", "b"))) {
    expect_identical(tipo(malo, "i"), NA_character_)
  }
  skip_if_not_installed("RSQLite")
  partidas <- 0L
  original <- lupa:::.definiciones_sql_tabla_dbi
  testthat::local_mocked_bindings(.definiciones_sql_tabla_dbi = function(sql_tabla) {
    if (is.character(sql_tabla)) partidas <<- partidas + 1L
    original(sql_tabla)
  }, .package = "lupa")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  contar <- function(n) {
    nombre <- paste0("t", n)
    DBI::dbExecute(con, paste0("CREATE TABLE ", nombre, " (",
                               paste0("c", seq_len(n), " CHAR(3)", collapse = ", "), ")"))
    DBI::dbExecute(con, paste0("INSERT INTO ", nombre, " (c1) VALUES ('x'), ('x '), ('y')"))
    partidas <<- 0L
    suppressWarnings(suppressMessages(perfilar_dbi(con, nombre, fecha = "2026-01-15")))
    partidas
  }
  pocas <- contar(5L)
  expect_gt(pocas, 0L)
  expect_identical(contar(25L), pocas)
})
