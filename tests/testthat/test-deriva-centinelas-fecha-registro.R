# `perfilar()` registra las fechas centinela siempre, vacias si no se declara
# ninguna. Un perfil sin el campo no lo registra: no se sabe que fechas declaro.

.registro_perfil <- function(fecha, ...) {
  d <- data.frame(
    id = seq_len(60L),
    fe = as.Date("2026-01-01") + c(seq_len(55L), rep(359L, 5L)),
    v = c(rep(10, 50L), 900, 950, rep(10, 8L))
  )
  suppressWarnings(suppressMessages(perfilar(
    d, fecha = as.POSIXct(fecha, tz = "UTC"), nombre = "t",
    analizar_dependencias = FALSE, ...
  )))
}

.registro_comparar <- function(a, b) {
  as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
}

test_that("las fechas centinela se registran tambien vacias", {
  skip_on_cran()
  p <- .registro_perfil("2026-01-01")
  expect_true("centinelas_fecha" %in% names(p$meta))
  expect_identical(p$meta$centinelas_fecha, character())
})

test_that("un perfil sin las fechas centinela registradas sale no_registrado", {
  skip_on_cran()
  a <- .registro_perfil("2026-01-01", centinelas_fecha = "2026-12-26")
  b <- .registro_perfil("2026-02-01", centinelas_fecha = "2026-12-26")
  b$meta$centinelas_fecha <- NULL
  r <- .registro_comparar(a, b)
  fila <- r[r$aspecto == "configuracion_centinelas_fecha", , drop = FALSE]
  expect_identical(as.character(fila$cambio), "no_comparable")
  expect_identical(as.character(fila$valor_actual), "no_registrado")
  expect_identical(sum(r$aspecto %in% c("hallazgo", "severidad_hallazgo", "conteo_hallazgo") &
                         !as.character(r$cambio) %in% c("no_comparable", "no_evaluado")), 0L)
  # Al reves tambien.
  a2 <- .registro_perfil("2026-01-01", centinelas_fecha = "2026-12-26")
  b2 <- .registro_perfil("2026-02-01", centinelas_fecha = "2026-12-26")
  a2$meta$centinelas_fecha <- NULL
  r <- .registro_comparar(a2, b2)
  fila <- r[r$aspecto == "configuracion_centinelas_fecha", , drop = FALSE]
  expect_identical(as.character(fila$valor_anterior), "no_registrado")
  # Sin el campo contra uno sin fechas: tampoco se sabe. Sin el campo en los
  # dos, se comparan como antes.
  c1 <- .registro_perfil("2026-01-01")
  c2 <- .registro_perfil("2026-02-01")
  c1$meta$centinelas_fecha <- NULL
  r <- .registro_comparar(c1, c2)
  fila <- r[r$aspecto == "configuracion_centinelas_fecha", , drop = FALSE]
  expect_identical(as.character(fila$cambio), "no_comparable")
  c2$meta$centinelas_fecha <- NULL
  expect_identical(nrow(.registro_comparar(c1, c2)), 0L)
  # Y una fecha declarada en una sola corrida es otra politica.
  r <- .registro_comparar(.registro_perfil("2026-01-01", centinelas_fecha = "2026-12-26"),
                          .registro_perfil("2026-02-01"))
  fila <- r[r$aspecto == "configuracion_centinelas_fecha", , drop = FALSE]
  expect_identical(as.character(fila$cambio), "modificado")
})

test_that("un perfil sin la declaracion por columna registrada sale no_registrado", {
  skip_on_cran()
  # `perfilar()` la registra siempre, vacia si no se declaro nada por columna.
  p <- .registro_perfil("2026-01-01")
  expect_true("ausencias_por_columna" %in% names(p$meta))
  a <- .registro_perfil("2026-01-01", sentinelas_numericos = list(v = -9))
  b <- .registro_perfil("2026-02-01", sentinelas_numericos = list(v = -9))
  b$meta$ausencias_por_columna <- NULL
  r <- .registro_comparar(a, b)
  fila <- r[r$aspecto == "configuracion_sentinelas_numericos", , drop = FALSE]
  expect_true(nrow(fila) >= 1L)
  expect_true(all(as.character(fila$cambio) == "no_comparable"))
  expect_true("no_registrado" %in% as.character(fila$valor_actual))
  expect_false("modificado" %in% as.character(r$cambio[startsWith(r$aspecto, "configuracion_")]))
  expect_identical(sum(r$aspecto %in% c("hallazgo", "severidad_hallazgo", "conteo_hallazgo") &
                         !as.character(r$cambio) %in% c("no_comparable", "no_evaluado")), 0L)
  # Con la misma declaracion en los dos, nada.
  expect_identical(nrow(.registro_comparar(
    .registro_perfil("2026-01-01", sentinelas_numericos = list(v = -9)),
    .registro_perfil("2026-02-01", sentinelas_numericos = list(v = -9))
  )), 0L)
})
