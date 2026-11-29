test_that("la regla interna clasifica y compara centinelas", {
  skip_on_cran()
  expect_identical(
    .clase_comparacion_ausencia(integer(), "BIGINT", "postgres"),
    "entero64"
  )
  expect_identical(
    .centinela_ausencia(c(-9, 4), c(-9, 99)),
    c(1L, NA_integer_)
  )
  regla <- .regla_ausencia("x", "entero", sentinelas_numericos = -9)
  expect_identical(regla[["numeros"]][["lista"]], -9)
  expect_identical(regla[["clase"]], "entero")
})
