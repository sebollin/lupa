# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

# Dos centinelas de fecha son iguales para la comparacion si y solo si la regla
# que el paquete aplica los lee igual: la comparacion usa la misma funcion.
.tcr_datos <- function() {
  data.frame(f = as.Date("2002-01-01") + c(0, 0, 0, 1, 1, 1, 1, 366, 366, 366))
}
.tcr_perfil <- function(centinela, fecha) {
  suppressWarnings(suppressMessages(perfilar(
    .tcr_datos(), fecha = fecha, centinelas_fecha = centinela,
    resumen_fechas = TRUE, analizar_dependencias = FALSE
  )))
}
.tcr_filas <- function(a, b) {
  d <- suppressWarnings(suppressMessages(comparar_perfiles(a, b)))
  d[d$aspecto %in% "configuracion_centinelas_fecha", , drop = FALSE]
}
.tcr_n <- function(a, b) nrow(.tcr_filas(.tcr_perfil(a, "2026-01-01"),
                                         .tcr_perfil(b, "2026-02-01")))
leer <- function(x) .dominio_fecha_numero(x, "centinelas_fecha")

test_that("un cambio real que la regla lee distinto se publica", {
  # La regla lee 23:59:60 y 24:00:00 como el 2002-01-01, y el 2002-01-02 es otra.
  expect_false(leer("2002-01-01 23:59:60") == leer("2002-01-02 00:00:00"))
  expect_identical(.tcr_n("2002-01-01 23:59:60", "2002-01-02 00:00:00"), 1L)
  expect_false(leer("2002-01-01 24:00:00") == leer("2002-01-02 00:00:00"))
  expect_identical(.tcr_n("2002-01-01 24:00:00", "2002-01-02 00:00:00"), 1L)
})

test_that("lo que la regla lee igual no es un cambio", {
  # Otra hora el mismo dia, sufijo de zona, horas que la regla acepta.
  for (par in list(
    c("2002-01-01", "2002-01-01 12:00:00"),
    c("2002-01-01 12:00:00", "2002-01-01 13:00:00"),
    c("2002-01-01 00:00:00-03:00", "2002-01-01"),
    c("2002-01-01 00:60:00", "2002-01-01 01:00:00"),
    c("2002-1-1", "2002-01-01")
  )) {
    expect_identical(leer(par[[1L]]), leer(par[[2L]]), info = par[[1L]])
    expect_identical(.tcr_n(par[[1L]], par[[2L]]), 0L, info = par[[1L]])
  }
})

test_that("un texto que la regla no lee solo se iguala a si mismo", {
  a <- .tcr_perfil("2002-01-01", "2026-01-01")
  b <- .tcr_perfil("2002-01-01", "2026-02-01")
  b$meta$centinelas_fecha <- "01/02/2002"
  expect_identical(nrow(.tcr_filas(a, b)), 1L)
  a$meta$centinelas_fecha <- "02/01/2002"
  expect_identical(nrow(.tcr_filas(a, b)), 1L)
  a$meta$centinelas_fecha <- "01/02/2002"
  expect_identical(nrow(.tcr_filas(a, b)), 0L)
})
