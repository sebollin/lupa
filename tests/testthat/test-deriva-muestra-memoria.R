# Dos perfiles en memoria que no leyeron las mismas filas no pueden afirmar que
# un hallazgo de contenido se resolvio o aparecio: el valor puede seguir en la
# tabla, fuera de las filas que la muestra leyo.

.datos_muestra_memoria <- function(extra = 150) {
  data.frame(
    proporcion = c(seq(0.01, 0.99, length.out = 196), rep(extra, 4)),
    otra = seq_len(200)
  )
}

.perfil_muestra_memoria <- function(datos, ...) {
  suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.Date("2026-11-19"), analizar_dependencias = FALSE, ...
  )))
}

.comparar_muestra_memoria <- function(a, b) {
  as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
}

test_that("otra muestra no publica resuelto ni aparecido para lo que el perfil calcula sobre la muestra", {
  skip_on_cran()
  for (extra in c(1.5, 150)) {
    d <- .datos_muestra_memoria(extra)
    ancha <- .perfil_muestra_memoria(d, muestra = 200)
    corta <- .perfil_muestra_memoria(d, muestra = 20)
    for (par in list(list(ancha, corta), list(corta, ancha))) {
      r <- .comparar_muestra_memoria(par[[1L]], par[[2L]])
      expect_false(any(r$aspecto == "hallazgo" &
                         r$cambio %in% c("resuelto", "aparecido")))
      fila <- r[r$aspecto == "muestra", , drop = FALSE]
      expect_equal(nrow(fila), 1L)
      expect_identical(fila$cambio, "no_comparable")
    }
  }
})

test_that("otra muestra sigue comparando columnas, tipos y filas de la tabla", {
  skip_on_cran()
  d <- .datos_muestra_memoria()
  ancha <- .perfil_muestra_memoria(d, muestra = 200)
  d2 <- cbind(d, nueva = letters[(seq_len(200) %% 26L) + 1L])
  corta <- .perfil_muestra_memoria(d2, muestra = 20)
  r <- .comparar_muestra_memoria(ancha, corta)
  expect_true(any(r$aspecto == "columnas" | r$columna %in% "nueva"))
  expect_false(any(r$aspecto == "filas" & r$cambio == "no_comparable"))
})

test_that("uno que muestrea y otro que no tampoco comparan el contenido", {
  skip_on_cran()
  d <- .datos_muestra_memoria()
  completo <- .perfil_muestra_memoria(d)
  corto <- .perfil_muestra_memoria(d, muestra = 20)
  r <- .comparar_muestra_memoria(completo, corto)
  expect_false(any(r$aspecto == "hallazgo" &
                     r$cambio %in% c("resuelto", "aparecido")))
  expect_true("muestra" %in% r$aspecto)
})

test_that("la misma muestra o sin muestreo compara como siempre", {
  skip_on_cran()
  d <- .datos_muestra_memoria()
  d_b <- d
  d_b$proporcion[197:200] <- 0.5
  mismo <- .comparar_muestra_memoria(
    .perfil_muestra_memoria(d, muestra = 200),
    .perfil_muestra_memoria(d_b, muestra = 200)
  )
  expect_false("muestra" %in% mismo$aspecto)
  expect_true(any(mismo$aspecto == "hallazgo" & mismo$cambio == "resuelto"))
  sin <- .comparar_muestra_memoria(
    .perfil_muestra_memoria(d), .perfil_muestra_memoria(d_b)
  )
  expect_false("muestra" %in% sin$aspecto)
  expect_true(any(sin$aspecto == "hallazgo" & sin$cambio == "resuelto"))
  # Dos lecturas de la misma cantidad de filas no agregan la fila `muestra`.
  igual <- .comparar_muestra_memoria(
    .perfil_muestra_memoria(d, muestra = 20),
    .perfil_muestra_memoria(d, muestra = 20)
  )
  expect_false("muestra" %in% igual$aspecto)
})
