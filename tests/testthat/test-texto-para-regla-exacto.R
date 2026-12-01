# La escritura de un doble para una regla de texto recupera su valor exacto y
# no depende de ninguna opcion.
test_that("un casi entero no se escribe como el entero", {
  expect_identical(.texto_para_regla(2.9999999999999996), "2.9999999999999996")
  expect_identical(.texto_para_regla(3), "3")
  for (opciones in list(list(), list(scipen = -5), list(scipen = 100),
                        list(digits = 3), list(OutDec = ","))) {
    previas <- do.call(options, opciones)
    expect_identical(.texto_para_regla(2.9999999999999996),
                     "2.9999999999999996", info = names(opciones))
    options(previas)
  }
  nuc <- metricas_nucleo()
  mod <- modelo(instanciar(
    especializar(nuc$Formato, "F", expresion_regular = "^[0-9]+$"), "t", "x"
  ))
  d <- list(t = data.frame(x = c(3, 2.9999999999999996)))
  for (opciones in list(list(), list(scipen = -5))) {
    previas <- do.call(options, opciones)
    m <- suppressWarnings(suppressMessages(medir(mod, d)))
    expect_identical(sum(m$resultado %in% c(TRUE, 1)), 1L)
    options(previas)
  }
})

test_that("todo doble finito entero se escribe con sus digitos", {
  expect_identical(.texto_para_regla(1e20), "100000000000000000000")
  expect_identical(.texto_para_regla(-1e20), "-100000000000000000000")
  expect_identical(nchar(.texto_para_regla(1e300)), 301L)
  expect_identical(.texto_para_regla(2^63), "9223372036854775808")
  expect_identical(
    .texto_para_regla(c(Inf, -Inf, NaN, NA)), c("Inf", "-Inf", "NaN", NA)
  )
})

test_that("los no enteros: punto decimal, sin notacion cientifica", {
  x <- c(2.5, 1 / 3, 0.1 + 0.2, 1e-5, 123456.789, -2.5e-8)
  esperado <- c("2.5", "0.3333333333333333", "0.30000000000000004",
                "0.00001", "123456.789", "-0.000000025")
  expect_identical(.texto_para_regla(x), esperado)
  for (opciones in list(list(scipen = -5), list(scipen = 100),
                        list(digits = 3), list(OutDec = ","))) {
    previas <- do.call(options, opciones)
    expect_identical(.texto_para_regla(x), esperado, info = names(opciones))
    options(previas)
  }
  # Un valor que se escribe igual vuelve al mismo doble.
  y <- c(0.1, 0.7, 1 / 7, 123456.789, 1e-7 * 3)
  expect_identical(as.numeric(.texto_para_regla(y)), y)
})

test_that("una regla escrita con coma decimal ya no reconoce el numero", {
  nuc <- metricas_nucleo()
  mod <- modelo(instanciar(
    especializar(nuc$Formato, "F", expresion_regular = "^[0-9]+,[0-9]+$"),
    "t", "x"
  ))
  d <- list(t = data.frame(x = c(2.5, 3.25)))
  previas <- options(OutDec = ",")
  on.exit(options(previas), add = TRUE)
  m <- suppressWarnings(suppressMessages(medir(mod, d)))
  expect_identical(sum(m$resultado %in% c(TRUE, 1)), 0L)
})
