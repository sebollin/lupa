# La proteccion de una accion de texto calcula las posiciones ambiguas solo de las
# celdas que la accion toca, y recorre solo las que pueden tener alguna.

test_that("las celdas con posicion ambigua son las de la definicion celda por celda", {
  nombres <- names(c(
    lupa:::.ftfy_pares_invisibles_ambiguos, lupa:::.ftfy_pares_signos_caja_ambiguos
  ))
  tabla <- lupa:::.ftfy_tablas_bytes[["sloppy-windows-1252"]]
  pares <- vapply(strsplit(nombres, " ", fixed = TRUE), function(par) {
    bytes <- strtoi(par, 16L)
    codigos <- ifelse(bytes < 0xA0L, tabla[pmax(bytes - 0x7FL, 1L)], bytes)
    intToUtf8(c(bytes[[1L]], codigos[[2L]]))
  }, character(1L))
  sueltas <- c(intToUtf8(0xC4L), intToUtf8(0xC5L), intToUtf8(0xEDL), "a", " ", "x")
  set.seed(3)
  mezcla <- vapply(1:400, function(i) {
    paste(sample(c(pares, sueltas), sample(1:6, 1), TRUE), collapse = "")
  }, character(1L))
  textos <- lupa:::.texto_para_operar(c(pares, sueltas, mezcla, NA, ""))
  directa <- vapply(
    textos, function(x) any(lupa:::.ftfy_posiciones_ambiguas(x)), logical(1L),
    USE.NAMES = FALSE
  )
  expect_identical(lupa:::.celdas_con_posicion_ambigua(textos), directa)
  expect_true(all(directa[seq_along(pares)]))
  expect_true(any(!directa))
  expect_identical(lupa:::.celdas_con_posicion_ambigua(character()), logical())
})

test_that("con las claves de la columna entera la particion es la misma", {
  x <- c("a", NA, intToUtf8(c(0xD1L, 0x61L)), "a\\b", "a", "b", "b")
  y <- c(1.5, 2, NA, 1.5, 1.5, 3, 4)
  claves <- lapply(list(x, y), lupa:::.valores_relacion)
  expect_identical(
    lupa:::.particion_dependencia(x, y, claves[[1L]], claves[[2L]]),
    lupa:::.particion_dependencia(x, y)
  )
})
