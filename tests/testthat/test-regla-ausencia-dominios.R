test_that("los dominios leen los centinelas de la regla", {
  skip_on_cran()
  regla <- .regla_ausencia(
    "edad", "numero", sentinelas_numericos = 8888
  )
  expect_true(
    9999 %in% regla[["dominios"]][["sentinelas_incorporados"]]
  )
  expect_true(8888 %in% .sentinelas_dominio_ausencia(regla))

  dias <- 3650 + seq(0, 3650, length.out = 20)
  perfil <- perfilar(
    data.frame(edad = c(dias, rep(8888, 21))),
    sentinelas_numericos = 8888
  )
  fuera <- perfil$hallazgos[
    perfil$hallazgos$tipo_hallazgo == "valor_fuera_dominio", , drop = FALSE
  ]
  expect_true(nrow(fuera) >= 1L)
  expect_false(any(grepl(
    "expresada en dias", fuera$evidencia, fixed = TRUE, useBytes = TRUE
  )))
})
