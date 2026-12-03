test_that("las cadenas numericas declaradas salen del resumen", {
  skip_on_cran()
  perfil <- perfilar(
    data.frame(t = c("-1", "-1", "5", "6", "7", "8", "9")),
    cadenas_ausencia = "-1"
  )
  fila <- perfil$columnas
  expect_identical(as.integer(fila$n_faltantes_disfrazados), 2L)
  expect_identical(as.numeric(fila$minimo), 5)
  expect_equal(as.numeric(fila$media), 7)
  expect_identical(as.integer(fila$n_negativos), 0L)
  expect_identical(as.integer(fila$n_valores_excluidos_resumen), 2L)

  perfil_cero <- perfilar(
    data.frame(t = c("-0", "-0", "1", "2")),
    cadenas_ausencia = "-0"
  )
  fila_cero <- perfil_cero$columnas
  expect_identical(as.integer(fila_cero$n_ceros), 0L)
  expect_identical(
    as.integer(fila_cero$n_valores_excluidos_resumen), 2L
  )
})
