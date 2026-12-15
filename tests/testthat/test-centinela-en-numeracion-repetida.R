# Un 999 dentro de una numeracion que se repite cuenta como faltante disfrazado:
# una columna que cubre su tramo con valores repetidos no se distingue de una
# magnitud que lo lleno, y `?perfilar` lo dice. La misma cuenta en memoria y por
# la via que cuenta en el motor.
testthat::skip_on_cran()

.cnr_motor <- function(x, motor, ...) {
  con <- if (motor == "duckdb") {
    skip_if_not_installed("duckdb")
    DBI::dbConnect(.duckdb_prueba(), dbdir = ":memory:")
  } else {
    skip_if_not_installed("RSQLite")
    DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  }
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(id = seq_along(x), x = x))
  z <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", fecha = "2026-01-15", universo = "muestra_motor",
    muestra_motor = 5000, bloque_muestra = "solo_agregados", ...
  )))$resumen_tabla$columnas
  as.numeric(z$n_faltantes_disfrazados[z$columna == "x"])
}

.cnr_memoria <- function(x, ...) {
  as.numeric(perfilar(data.frame(x = x), fecha = "2026-01-15", ...)$columnas$
               n_faltantes_disfrazados)
}

test_that("un 999 en una numeracion que se repite se cuenta, en memoria y en el motor", {
  repetida <- rep(990:1010, 3L)
  casos <- list(
    repetida = list(x = repetida, n = 3),
    # Sin repetirse, el 999 es un valor mas de la numeracion.
    sin_repetir = list(x = 985:1015, n = 0),
    # Escrita como texto, con textos y celdas en blanco al lado.
    texto = list(x = c(repetida, rep("abc", 12L), rep(" ", 36L)), n = 39),
    texto_duro = list(x = c(repetida, rep("abc", 12L), rep(intToUtf8(160L), 36L)), n = 39)
  )
  for (nombre in names(casos)) {
    caso <- casos[[nombre]]
    expect_equal(.cnr_memoria(caso$x), caso$n, info = nombre)
    for (motor in c("duckdb", "sqlite")) {
      expect_equal(.cnr_motor(caso$x, motor), caso$n, info = paste(nombre, motor))
    }
  }
})

test_that("el veredicto no cambia cuando mas filas llenan el tramo", {
  # Una magnitud entera con tres 999 que eran «sin dato»: con 100 filas cubre una
  # parte del tramo y con 1000, entero. Mirando solo los distintos, ahi se callaba.
  magnitud <- function(n) c(rep(999L, 3L), 900L + (seq_len(n - 3L) * 37L) %% 201L)
  for (n in c(100L, 1000L)) {
    x <- magnitud(n)
    expect_equal(.cnr_memoria(x), sum(x == 999L), info = n)
    expect_equal(.cnr_motor(x, "duckdb"), sum(x == 999L), info = n)
  }
})

test_that("quien tiene un codigo con 999 lo dice con `sentinelas_numericos`", {
  x <- rep(990:1010, 3L)
  expect_equal(.cnr_memoria(x, sentinelas_numericos = -1), 0)
  expect_equal(.cnr_motor(x, "duckdb", sentinelas_numericos = -1), 0)
})
