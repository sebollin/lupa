test_that("los patrones expandidos siguen la convención documentada", {
  valores <- c(
    "2020-01-31", "31/01/2020", "4.123.456-3", "ABC1234",
    "juan.perez@x.uy"
  )
  esperado <- c(
    "9999-99-99", "99/99/9999", "9.999.999-9", "AAA9999",
    "aaaa.aaaaa@a.aa"
  )
  resultado <- descubrir_patrones(valores, expandir = TRUE)

  expect_setequal(resultado$patron, esperado)
  expect_equal(sum(resultado$n), length(valores))
  expect_equal(sum(resultado$proporcion), 1)
})

test_that("los patrones colapsan repeticiones y pueden ignorar mayúsculas", {
  resultado <- descubrir_patrones(c("Juan", "JUAN"), expandir = FALSE)
  expect_true(all(c("Aa+", "A+") %in% resultado$patron))

  sin_caso <- descubrir_patrones(
    c("Juan", "JUAN"), distinguir_mayusculas = FALSE, expandir = FALSE
  )
  expect_equal(sin_caso$patron, "a+")
  expect_equal(sin_caso$n, 2L)
})

test_that("el muestreo y los ausentes quedan documentados", {
  resultado <- descubrir_patrones(
    c(rep("AB12", 20), NA_character_), muestra = 10, na.rm = FALSE
  )
  expect_true(attr(resultado, "muestreado"))
  expect_equal(attr(resultado, "total"), 21L)
  expect_equal(attr(resultado, "analizados"), 10L)

  sin_na <- descubrir_patrones(c("A1", NA_character_), na.rm = TRUE)
  con_na <- descubrir_patrones(c("A1", NA_character_), na.rm = FALSE)
  expect_equal(sum(sin_na$n), 1L)
  expect_equal(sum(con_na$n), 2L)
  expect_true(anyNA(con_na$patron))
})

test_that("se validan los argumentos de patrones", {
  expect_error(descubrir_patrones(list(1, 2)), "vector at.*mico")
  expect_error(descubrir_patrones("a", max_patrones = 0), "positivo")
  expect_error(descubrir_patrones("a", muestra = 0), "positivo")
  expect_error(descubrir_patrones("a", umbral_raro = 2), "entre 0 y 1")
})

test_that("el resumen interno de patrones está acotado", {
  valores <- paste0(
    rep(c("A", "b", "-", "."), 100),
    rep(seq_len(100), each = 4L)
  )
  resultado <- descubrir_patrones(valores, expandir = TRUE, max_patrones = 5)
  resumen <- attr(resultado, "resumen_patrones")

  expect_lte(nrow(resultado), 5L)
  expect_lte(nrow(resumen), 7L)
  expect_null(attr(resultado, "patrones_completos"))
})

test_that("el texto ASCII da el mismo patron por su camino que por el de Unicode", {
  set.seed(12)
  bytes <- function(n) rawToChar(as.raw(sample(1:127, n, TRUE)))
  x <- c(
    "", NA, "Jose 123", "ABCabc012", "a+9+A+",
    vapply(sample(0:40, 300L, TRUE), bytes, character(1L)),
    # Mezclado con lo que no es ASCII, marcado y sin marcar.
    paste0("Jos", intToUtf8(0xE9), " 12"), intToUtf8(c(0x661, 0x662, 0x41)),
    rawToChar(as.raw(c(0x4e, 0x69, 0xc3, 0xb1, 0x61))), strrep("Ab9-", 5000L)
  )
  for (mayusculas in c(TRUE, FALSE)) {
    for (expandir in c(TRUE, FALSE)) {
      expect_identical(
        lupa:::.generalizar_a_patron(x, mayusculas, expandir),
        lupa:::.generalizar_a_patron_unicode(x, mayusculas, expandir)
      )
    }
  }
})
