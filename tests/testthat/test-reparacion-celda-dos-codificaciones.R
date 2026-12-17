# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

# Una celda con dos codificaciones: el mojibake se repara y el texto bien
# escrito que tambien forma UTF-8 valido (una letra latina con un espacio duro
# detras) no se arrastra a otra letra.
u <- function(...) intToUtf8(c(...))
rep1 <- function(x) .ftfy_reparar_uno(x)$texto

test_that("el texto latino legitimo no se arrastra con el mojibake", {
  cafe_roto <- paste0("caf", u(0xC3, 0xA9))
  cafe <- paste0("caf", u(0xE9))
  sueco <- paste0("SN", u(0xD6, 0xA0), "X")
  expect_identical(rep1(paste(sueco, cafe_roto)), paste(sueco, cafe))
  expect_false(grepl(u(0x5A0), rep1(paste(sueco, cafe_roto)), fixed = TRUE))
  entre <- paste0("(SN", u(0xD6, 0xBB), ")")
  expect_identical(rep1(paste(cafe_roto, entre)), paste(cafe, entre))
  # El orden de las partes no cambia nada.
  expect_identical(rep1(paste(cafe_roto, sueco)), paste(cafe, sueco))
})

test_that("lo que se reparaba sigue reparandose", {
  cafe_roto <- paste0("caf", u(0xC3, 0xA9))
  cafe <- paste0("caf", u(0xE9))
  nina_rota <- paste0("ni", u(0xC3, 0xB1), "a")
  nina <- paste0("ni", u(0xF1), "a")
  expect_identical(rep1(cafe_roto), cafe)
  expect_identical(rep1(paste(cafe_roto, nina_rota)), paste(cafe, nina))
  comillas <- paste0(u(0xE2, 0x20AC, 0x153), "hola", u(0xE2, 0x20AC, 0x9D))
  expect_identical(
    rep1(paste(cafe_roto, comillas)),
    paste0(cafe, " ", u(0x201C), "hola", u(0x201D))
  )
  # Una celda de texto bien escrito, sin mojibake, no cambia.
  limpio <- paste0("SN", u(0xD6, 0xA0), "X ", u(0xF1))
  expect_identical(rep1(limpio), limpio)
})
