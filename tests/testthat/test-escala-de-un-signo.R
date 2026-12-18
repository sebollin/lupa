# Una marca del catalogo hecha de un signo repetido (`*`, `-`, `.`) es el primer
# escalon de una escala cuando la columna trae otras dos repeticiones del mismo
# signo que no son marcas. En una puntuacion de `*` a `*****`, contar la `*`
# como faltante hacia que el plan por omision borrara la nota mas baja.

.eus_perfil <- function(x, ...) {
  suppressWarnings(suppressMessages(perfilar(
    data.frame(id = seq_along(x), puntaje = x, stringsAsFactors = FALSE),
    fecha = as.POSIXct("2026-01-15", tz = "UTC"),
    analizar_dependencias = FALSE, ...
  )))
}
.eus_disfrazados <- function(p) {
  p$columnas$n_faltantes_disfrazados[p$columnas$columna == "puntaje"]
}

test_that("la escala de estrellas no pierde su primer escalon", {
  for (borde in c("", " ")) {
    x <- rep(c("*", "**", "***", "****", "*****"), 5)
    x[x == "*"] <- paste0("*", borde)
    p <- .eus_perfil(x)
    expect_identical(.eus_disfrazados(p), 0L, info = borde)
    d <- data.frame(id = seq_along(x), puntaje = x, stringsAsFactors = FALSE)
    plan <- suppressWarnings(suppressMessages(planificar_limpieza(p, d)))
    expect_false(any(plan$columna %in% "puntaje" &
                       plan$estrategia %in% "convertir_ausencias_textuales"),
                 info = borde)
    r <- suppressWarnings(suppressMessages(aplicar(plan, d)))
    expect_false(anyNA(r$datos$puntaje), info = borde)
  }
  # Las otras marcas de la columna se siguen contando.
  x <- c(rep(c("*", "**", "***", "****", "*****"), 5), "s/d", "-")
  expect_identical(.eus_disfrazados(.eus_perfil(x)), 2L)
})

test_that("sin escala, la marca de un signo sigue siendo una ausencia", {
  # Una sola repeticion mas no es una escala.
  expect_identical(.eus_disfrazados(.eus_perfil(c(rep("-", 3), "--", "a", "b"))), 3L)
  # `.`, `..` y `...` son todas marcas: ninguna es un escalon de otra.
  expect_identical(.eus_disfrazados(.eus_perfil(c(".", "..", "...", "a", "b"))), 3L)
  # Una `*` sola, sin el resto de la escala.
  expect_identical(.eus_disfrazados(.eus_perfil(c("*", "*", "a", "b", "c"))), 2L)
  # Declarada, cuenta aunque haya escala: quien la declara conoce el dato.
  x <- rep(c("*", "**", "***", "****", "*****"), 5)
  expect_identical(.eus_disfrazados(.eus_perfil(x, cadenas_ausencia = "*")), 5L)
})

test_that("el motor cuenta la misma escala que la memoria", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(.duckdb_prueba(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  n <- 150000L
  x <- rep_len(c("*", "**", "***", "****", "*****", "s/d", "*", "**"), n)
  datos <- data.frame(
    id = seq_len(n), puntaje = x, a = seq_len(n) / 7, b = seq_len(n) %% 97,
    c = rep_len(c("norte", "sur", "este"), n), d = seq_len(n) * 3,
    e = seq_len(n) %% 13, f = seq_len(n) / 11, g = seq_len(n) %% 29,
    h = seq_len(n) / 3, i = seq_len(n) %% 7, j = seq_len(n) / 5,
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "t", datos)
  b <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", fecha = as.POSIXct("2026-01-15", tz = "UTC"),
    analizar_dependencias = FALSE
  )))
  # La muestra no cubre la tabla: la cuenta es la del motor.
  expect_lt(b$perfil_muestra$meta$filas_analizadas, n)
  r <- b$resumen_tabla$columnas
  expect_equal(r$n_faltantes_disfrazados[r$columna == "puntaje"], sum(x == "s/d"))
})
