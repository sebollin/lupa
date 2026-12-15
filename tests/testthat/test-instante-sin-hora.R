# Un infinito no tiene hora ni zona: se escribe `Inf` o `-Inf` en la moda, en
# `distribucion_valores()` y donde el paquete escriba un instante, como el de una
# fecha. Y un instante que `format()` no sabe escribir no tiene texto: salia como
# el texto `NA UTC`, que ningun `is.na()` reconoce.
testthat::skip_on_cran()

.ish_instante <- function(x, tz = "UTC") as.POSIXct(x, origin = "1970-01-01", tz = tz)

# Los segundos con que un controlador entrega el infinito de un tipo de 64 bits.
.ish_lejos <- 9.2e18

test_that("un instante infinito se escribe sin zona", {
  x <- .ish_instante(c(Inf, -Inf, 0, 1.5, NA, .ish_lejos))
  escritos <- c("Inf", "-Inf", "1970-01-01 00:00:00 UTC",
                "1970-01-01 00:00:01.5 UTC", NA, NA)
  expect_identical(lupa:::.texto_instante_utc(x), escritos)
  expect_identical(lupa:::.texto_valor_vector(x), escritos)
  # Igual que el de una fecha, y en cualquier huso.
  expect_identical(
    lupa:::.texto_valor_vector(as.Date(c(Inf, -Inf), origin = "1970-01-01")),
    c("Inf", "-Inf")
  )
  expect_identical(
    lupa:::.texto_instante_utc(.ish_instante(c(Inf, -Inf), "America/Montevideo")),
    c("Inf", "-Inf")
  )
  expect_identical(lupa:::.texto_que_distingue_senal(.ish_instante(Inf)), "Inf")
  expect_identical(
    lupa:::.texto_que_distingue_senal(.ish_instante(.ish_lejos)), NA_character_
  )
})

test_that("la moda y la distribucion escriben igual un infinito", {
  for (infinito in c(Inf, -Inf)) {
    datos <- data.frame(x = .ish_instante(c(infinito, infinito, 0)))
    moda <- perfilar(datos, fecha = "2026-01-15")$columnas
    expect_identical(moda$moda, as.character(infinito))
    expect_equal(moda$frecuencia_moda, 2)
    expect_identical(distribucion_valores(datos)$frecuencias$valor[[1L]],
                     as.character(infinito))
  }
  # Sin texto no hay moda escrita, y su frecuencia se cuenta.
  moda <- perfilar(
    data.frame(x = .ish_instante(c(.ish_lejos, .ish_lejos, 0))),
    fecha = "2026-01-15"
  )$columnas
  expect_identical(moda$moda, NA_character_)
  expect_equal(moda$frecuencia_moda, 2)
})

test_that("un grupo cuyo instante no se puede escribir no es el de los ausentes", {
  g <- c(.ish_lejos, 9.1e18, Inf, 0, NA)
  grupos <- function(x) {
    r <- suppressWarnings(perfilar_por(
      data.frame(g = rep(x, each = 10L), v = rep(1:10, length(x))), "g",
      fecha = "2026-01-15"
    ))
    attr(r, "cobertura_grupos")$grupo
  }
  expect_setequal(grupos(.ish_instante(g)), c(
    "9.2e+18 segundos desde 1970", "9.1e+18 segundos desde 1970", "Inf",
    "1970-01-01 00:00:00 UTC", "(ausente)"
  ))
  expect_length(unique(grupos(as.Date(c(1e15, 2e15, NA), origin = "1970-01-01"))), 3L)
})

test_that("una moda infinita guardada antes no cambia", {
  # `Inf` es como la guardaron las versiones publicadas.
  datos <- data.frame(x = .ish_instante(c(Inf, Inf, 0)), y = c(1, 1, 2))
  perfil <- perfilar(datos, fecha = "2026-01-15")
  guardado <- perfil
  guardado$columnas$moda[guardado$columnas$columna == "x"] <- "Inf"
  expect_equal(nrow(as.data.frame(comparar_perfiles(guardado, perfil))), 0)
  comparada <- comparar_equivalencia(guardado, perfil, tolerancia = 1e-9)
  comparada <- comparada[comparada$campo == "moda", ]
  expect_identical(as.character(comparada$veredicto), rep("identico", 2L))
})

test_that("la corroboracion reconoce el infinito del motor y el de R", {
  mismo <- lupa:::.mismo_instante_dbi
  expect_true(mismo("infinity", "Inf"))
  expect_true(mismo("-infinity", "-Inf"))
  expect_false(mismo("infinity", "-Inf"))
  expect_false(mismo("infinity", NA_character_))
})
