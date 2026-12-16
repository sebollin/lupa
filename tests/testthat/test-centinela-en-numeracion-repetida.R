# Un 999 dentro de una numeracion que se repite es un valor mas si se repite como
# sus vecinos, y un faltante disfrazado si sobresale: `?perfilar` lo dice. La misma
# cuenta en memoria y por la via que cuenta en el motor.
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

test_that("un 999 en una numeracion que se repite, en memoria y en el motor", {
  repetida <- rep(990:1010, 3L)
  casos <- list(
    repetida = list(x = repetida, n = 0),
    # El que se repite mucho mas que el 998 y el 1001, no es uno mas.
    sobresale = list(x = c(repetida, rep(999L, 10L)), n = 13),
    sin_repetir = list(x = 985:1015, n = 0),
    # Escrita como texto, con textos y celdas en blanco al lado.
    texto = list(x = c(repetida, rep("abc", 12L), rep(" ", 36L)), n = 36),
    texto_duro = list(x = c(repetida, rep("abc", 12L), rep(intToUtf8(160L), 36L)), n = 36)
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
  # Una magnitud entera con 999 que eran "sin dato": con 100 filas cubre una parte
  # del tramo y con 1000, entero. Mirando solo los distintos, ahi se callaba. Los que
  # sobresalen se ven con las dos, y los que no, con ninguna.
  magnitud <- function(n, centinelas) {
    c(rep(999L, centinelas), 900L + (seq_len(n - centinelas) * 37L) %% 201L)
  }
  for (n in c(100L, 1000L)) {
    x <- magnitud(n, n / 10L)
    expect_equal(.cnr_memoria(x), sum(x == 999L), info = as.character(n))
    expect_equal(.cnr_motor(x, "duckdb"), sum(x == 999L), info = as.character(n))
    x <- magnitud(n, 3L)
    expect_equal(.cnr_memoria(x), 0, info = as.character(n))
    expect_equal(.cnr_motor(x, "duckdb"), 0, info = as.character(n))
  }
})

test_that("quien sabe que es el 999 lo dice con `sentinelas_numericos`", {
  x <- rep(990:1010, 3L)
  expect_equal(.cnr_memoria(x, sentinelas_numericos = 999), 3)
  expect_equal(.cnr_motor(x, "duckdb", sentinelas_numericos = 999), 3)
  x <- c(x, rep(999L, 10L))
  expect_equal(.cnr_memoria(x, sentinelas_numericos = -1), 0)
  expect_equal(.cnr_motor(x, "duckdb", sentinelas_numericos = -1), 0)
})
