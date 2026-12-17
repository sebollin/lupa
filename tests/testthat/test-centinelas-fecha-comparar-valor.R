# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

# La misma fecha centinela declarada escrita distinto no es un cambio de
# configuracion: se compara por su valor, no por su texto.
.tcf_datos <- function() {
  data.frame(
    f = as.Date("2020-01-01") + 0:39,
    id = seq_len(40L)
  )
}

.tcf_perfil <- function(centinelas, fecha) {
  suppressWarnings(suppressMessages(perfilar(
    .tcf_datos(), fecha = fecha, centinelas_fecha = centinelas,
    analizar_dependencias = FALSE
  )))
}

.tcf_fila <- function(anterior, actual) {
  d <- suppressWarnings(suppressMessages(comparar_perfiles(anterior, actual)))
  d[d$aspecto %in% "configuracion_centinelas_fecha", , drop = FALSE]
}

test_that("la misma fecha escrita distinto no es un cambio", {
  a <- .tcf_perfil(c("2001-01-01", "2002-1-1"), "2026-01-01")
  b <- .tcf_perfil(c("2002-01-01", "2001-01-01"), "2026-02-01")
  expect_identical(nrow(.tcf_fila(a, b)), 0L)
  # Fecha contra la misma fecha con hora de medianoche.
  c1 <- .tcf_perfil("2002-01-01", "2026-01-01")
  c2 <- .tcf_perfil("2002-01-01 00:00:00", "2026-02-01")
  expect_identical(nrow(.tcf_fila(c1, c2)), 0L)
})

test_that("un cambio real de la configuracion se sigue publicando", {
  base <- .tcf_perfil(c("2001-01-01", "2002-1-1"), "2026-01-01")
  otra <- .tcf_perfil(c("2001-01-01", "2002-01-02"), "2026-02-01")
  agregada <- .tcf_perfil(c("2001-01-01", "2002-01-01", "2003-01-01"),
                          "2026-02-01")
  quitada <- .tcf_perfil("2001-01-01", "2026-02-01")
  for (actual in list(otra, agregada, quitada)) {
    expect_identical(nrow(.tcf_fila(base, actual)), 1L)
  }
})

test_that("una fecha ilegible no se iguala a otra", {
  a <- .tcf_perfil("2002-01-01", "2026-01-01")
  b <- .tcf_perfil("2002-01-01", "2026-02-01")
  b$meta$centinelas_fecha <- "no-es-una-fecha"
  expect_identical(nrow(.tcf_fila(a, b)), 1L)
  a$meta$centinelas_fecha <- "no-es-una-fecha"
  expect_identical(nrow(.tcf_fila(a, b)), 0L)
  a$meta$centinelas_fecha <- "otro-texto"
  expect_identical(nrow(.tcf_fila(a, b)), 1L)
})
