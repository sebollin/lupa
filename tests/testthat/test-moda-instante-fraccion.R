# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

# La moda de una fecha-hora se publica con la fraccion mas corta que vuelve al
# mismo instante, y no con todas las cifras del doble.

.mif_instante <- function(x) as.POSIXct(x, origin = "1970-01-01", tz = "UTC")

test_that("la moda lleva la fraccion que se escribio", {
  base <- as.numeric(as.POSIXct("2024-02-29 10:13:00", tz = "UTC"))
  moda <- function(fraccion) {
    x <- .mif_instante(c(rep(base + fraccion, 3L), base + 3600 * 1:4))
    p <- suppressWarnings(suppressMessages(perfilar(
      data.frame(x = x), fecha = "2026-01-15"
    )))
    p$columnas$moda
  }
  expect_identical(moda(0), "2024-02-29 10:13:00 UTC")
  expect_identical(moda(0.5), "2024-02-29 10:13:00.5 UTC")
  expect_identical(moda(0.123), "2024-02-29 10:13:00.123 UTC")
  expect_identical(moda(0.123456), "2024-02-29 10:13:00.123456 UTC")
})

test_that("lo publicado vuelve al mismo instante, y si no alcanza va la exacta", {
  base <- as.numeric(as.POSIXct("2024-02-29 10:13:00", tz = "UTC"))
  x <- .mif_instante(c(base + c(0, 0.25, 0.001, 0.999999), -0.25, NA, Inf))
  escrito <- .texto_instante_publicado(x)
  expect_identical(escrito, c(
    "2024-02-29 10:13:00 UTC", "2024-02-29 10:13:00.25 UTC",
    "2024-02-29 10:13:00.001 UTC", "2024-02-29 10:13:00.999999 UTC",
    "1969-12-31 23:59:59.75 UTC", NA, "Inf"
  ))
  # Dos instantes que difieren en menos de un microsegundo no se escriben igual.
  vecinos <- .mif_instante(base + c(0.1234567, 0.1234567 + 2^-22))
  expect_false(identical(
    .texto_instante_publicado(vecinos[1L]), .texto_instante_publicado(vecinos[2L])
  ))
  expect_identical(.texto_instante_publicado(x[0L]), character())
})

test_that("una fecha-hora protegida no se publica en ninguna de sus dos formas", {
  base <- as.numeric(as.POSIXct("1980-02-29 10:13:00", tz = "UTC"))
  datos <- data.frame(
    nacimiento = .mif_instante(c(rep(base + 0.123, 5L), base + 86400 * 1:45)),
    grupo = rep(c("a", "b"), 25L)
  )
  p <- suppressWarnings(suppressMessages(perfilar(
    datos, fecha = "2026-01-15", proteger_datos_personales = TRUE,
    columnas_personales = "nacimiento"
  )))
  texto <- unlist(rapply(
    unclass(p)[c("columnas", "hallazgos", "general")], as.character,
    classes = c("character", "factor"), how = "unlist"
  ))
  expect_false(any(grepl("10:13:00.12", texto, fixed = TRUE)))
})
