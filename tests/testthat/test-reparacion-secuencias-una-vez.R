# Las secuencias de todas las tablas de una celda se leen una vez y se reusan:
# el resultado tiene que ser el mismo que leerlas de nuevo, tambien cuando se
# alternan celdas distintas.
u <- function(...) intToUtf8(c(...))

test_that("leer las secuencias de una celda da lo mismo la primera vez y las siguientes", {
  duro <- u(0xA0)
  celdas <- list(
    utf8ToInt(paste0("caf", u(0xC3, 0xA9), " ", u(0x139), duro, "KOLA")),
    utf8ToInt(paste0("x ", u(0x43F, 0x457, 0x455), " y ", u(0x41D), duro, "z")),
    utf8ToInt(paste0(u(0x395, 0x3BB), " ", u(0xC3, 0xA9)))
  )
  referencia <- lapply(celdas, function(cps) {
    list(todas = .ftfy_secuencias_utf8(cps, verosimiles = FALSE),
         texto = .ftfy_secuencias_utf8(cps))
  })
  for (k in c(1L, 2L, 1L, 3L, 3L, 2L, 1L)) {
    expect_identical(.ftfy_secuencias_utf8(celdas[[k]], verosimiles = FALSE),
                     referencia[[k]]$todas)
    expect_identical(.ftfy_secuencias_utf8(celdas[[k]]), referencia[[k]]$texto)
  }
  # Solo las que pueden ser texto: la pe, la yi y la dze cirilicas leen un
  # no caracter y no quedan; la N cirilica con el espacio duro lee una marca
  # y queda, como la L con acento agudo con el espacio duro.
  texto <- .ftfy_solo_texto(referencia[[2L]]$todas)
  expect_identical(texto, referencia[[2L]]$texto)
  expect_false(which(celdas[[2L]] == 0x43FL) %in% texto$inicio)
  expect_true(which(celdas[[2L]] == 0x41DL) %in% texto$inicio)
  expect_true(which(celdas[[1L]] == 0x139L) %in% referencia[[1L]]$texto$inicio)
})
