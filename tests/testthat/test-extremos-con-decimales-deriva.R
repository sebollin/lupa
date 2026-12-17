test_that("la diferencia entre numeros escritos con todas sus cifras es exacta", {
  casos <- list(
    list("9007199254740993.03", "9007199254740993.02", 0.01),
    list("9007199254740993.5", "9007199254740993", 0.5),
    list("-3.5", "3.25", -6.75), list("0.1", "0.1", 0),
    list("10", "9.999", 0.001), list("-0.5", "-0.75", 0.25),
    list("1152921504606847976", "1152921504606846996", 980)
  )
  for (caso in casos) {
    expect_equal(.diferencia_entera_exacta(caso[[1L]], caso[[2L]]), caso[[3L]],
                 info = paste(caso[1:2], collapse = " "))
  }
  fila <- function(x) data.frame(maximo_exacto = x, stringsAsFactors = FALSE)
  extremo <- function(x) .extremo_exacto_deriva(fila(x), "maximo_exacto")
  expect_identical(extremo("+0012.500"), "12.5")
  expect_identical(extremo("-100.00"), "-100")
  expect_identical(extremo("-0.0"), "0")
  expect_identical(extremo("1e5"), NA_character_)
})

test_that("comparar_perfiles() ve un extremo con decimales que cambio", {
  perfil <- function(ultimo) {
    suppressMessages(suppressWarnings(perfilar(data.frame(
      v = c(sprintf("9007199254740993.%04d", 1:199), ultimo),
      stringsAsFactors = FALSE
    ))))
  }
  antes <- perfil("9007199254740993.0200")
  despues <- perfil("9007199254740993.9000")
  expect_identical(antes$columnas$maximo_exacto, "9007199254740993.02")
  expect_identical(despues$columnas$maximo_exacto, "9007199254740993.9")
  r <- suppressMessages(suppressWarnings(comparar_perfiles(antes, despues)))
  expect_true("rango" %in% r$aspecto)
  igual <- suppressMessages(suppressWarnings(comparar_perfiles(antes, antes)))
  expect_false("rango" %in% igual$aspecto)
})
