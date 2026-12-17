# Un infinito no tiene hora ni zona: se escribe `Inf` o `-Inf` en la moda, en
# `distribucion_valores()` y donde el paquete escriba un instante, como el de una
# fecha. Y una fecha o un instante que `format()` no sabe escribir -tan lejos que
# no tiene ano- se escribe por su numero: sin texto, la moda salia `NA` con su
# frecuencia, y `detectar_discordancias()` contaba y citaba una `fila NA`.
testthat::skip_on_cran()

.ish_instante <- function(x, tz = "UTC") as.POSIXct(x, origin = "1970-01-01", tz = tz)

# Los segundos con que un controlador entrega el infinito de un tipo de 64 bits.
.ish_lejos <- 9.2e18

test_that("un instante infinito se escribe sin zona", {
  x <- .ish_instante(c(Inf, -Inf, 0, 1.5, NA, .ish_lejos))
  escritos <- c("Inf", "-Inf", "1970-01-01 00:00:00 UTC",
                "1970-01-01 00:00:01.5 UTC", NA, "9.2e+18 segundos desde 1970")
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
    lupa:::.texto_que_distingue_senal(.ish_instante(.ish_lejos)),
    "9.2e+18 segundos desde 1970"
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
})

test_that("una fecha o un instante sin ano se escribe por su numero en toda salida", {
  .saltar_con_r_viejo()
  lejanas <- list(
    "9.2e+18 segundos desde 1970" = .ish_instante(c(.ish_lejos, .ish_lejos, 0)),
    "-1e+20 segundos desde 1970" = .ish_instante(c(-1e20, -1e20, 0)),
    "1e+15 d\u00edas desde 1970" = as.Date(c(1e15, 1e15, 0), origin = "1970-01-01")
  )
  for (escrita in names(lejanas)) {
    datos <- data.frame(x = lejanas[[escrita]])
    columna <- perfilar(datos, fecha = "2026-01-15")$columnas
    expect_identical(columna$moda, escrita)
    expect_equal(columna$frecuencia_moda, 2)
    expect_equal(columna$n_faltantes, 0)
    expect_identical(distribucion_valores(datos)$frecuencias$valor[[1L]], escrita)
    expect_identical(lupa:::.texto_valor(datos$x), escrita)
    expect_identical(lupa:::.texto_valor_vector(datos$x)[[1L]], escrita)
    expect_identical(lupa:::.etiqueta_numero_reversible(datos$x)[[1L]], escrita)
  }
})

test_that("una fila con un instante sin ano se compara y se cita por su numero", {
  .saltar_con_r_viejo()
  datos <- data.frame(
    a = .ish_instante(c(Inf, .ish_lejos, .ish_lejos, 0, NA)),
    b = .ish_instante(c(0, 0, .ish_lejos, 0, NA))
  )
  r <- detectar_discordancias(datos, list(senal_redundante(c("a", "b"))))
  expect_equal(r$n_evaluadas, 4)
  # Las dos primeras; la tercera es el mismo instante en las dos columnas.
  expect_equal(r$n_discordantes, 2)
  expect_false(grepl("NA", r$evidencia, fixed = TRUE))
  expect_match(r$evidencia, paste0(
    "fila 2: a=9.2e+18 segundos desde 1970; b=1970-01-01 00:00:00 UTC"
  ), fixed = TRUE)
  # Con fechas, igual.
  datos <- data.frame(a = as.Date(c(1e15, 1e15), origin = "1970-01-01"),
                      b = as.Date(c(0, 1e15), origin = "1970-01-01"))
  r <- detectar_discordancias(datos, list(senal_redundante(c("a", "b"))))
  expect_equal(r$n_discordantes, 1)
  expect_match(r$evidencia, "fila 1: a=1e+15 d\u00edas desde 1970", fixed = TRUE)
})

test_that("las fechas con ano se escriben como antes", {
  .saltar_con_r_viejo()
  x <- c(a = as.Date("2024-05-01"), b = as.Date(NA), c = as.Date(1e9, origin = "1970-01-01"))
  expect_identical(lupa:::.texto_fecha(x), format(x, "%Y-%m-%d"))
  expect_identical(lupa:::.etiqueta_numero_reversible(x), as.character(x))
  expect_identical(lupa:::.texto_valor(x[2L]), NA_character_)
})

test_that("un grupo cuyo instante no se puede escribir no es el de los ausentes", {
  .saltar_con_r_viejo()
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

test_that("el resumen y la muestra de SQLite escriben igual un instante sin ano", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:", extended_types = TRUE)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t (id INTEGER, x DATETIME)")
  DBI::dbExecute(con, paste(
    "INSERT INTO t VALUES (1, 9200000000000000000), (2, 9200000000000000000),",
    "(3, 0), (4, 60), (5, NULL)"
  ))
  for (via in list(list(), list(bloque_filas = 2L),
                   list(universo = "muestra_motor", muestra_motor = 100))) {
    r <- suppressWarnings(suppressMessages(do.call(
      perfilar_dbi, c(list(con, "t", fecha = "2026-01-15"), via)
    )))
    info <- paste(names(via), collapse = " ")
    for (bloque in c("resumen_tabla", "perfil_muestra")) {
      z <- r[[bloque]]$columnas
      expect_identical(z$moda[z$columna == "x"], "9.2e+18 segundos desde 1970",
                       info = paste(info, bloque))
    }
    cobertura <- r$resumen_tabla$cobertura
    expect_false("divergencia" %in% cobertura$estado, info = info)
  }
})
