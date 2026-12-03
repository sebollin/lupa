test_that("la regla interna conserva los efectos de memoria", {
  skip_on_cran()
  regla <- .regla_ausencia(
    "x", "numero", sentinelas_numericos = -9
  )
  expect_true(is.list(regla[["efectos"]]))
  expect_true(isTRUE(
    regla[["efectos"]][["nulo"]][["n_faltantes"]]
  ))
  expect_true(isTRUE(
    regla[["efectos"]][["centinela_declarado"]][[
      "n_valores_excluidos_resumen"
    ]]
  ))
  expect_false(isTRUE(
    regla[["efectos"]][["centinela_incorporado"]][[
      "n_valores_excluidos_resumen"
    ]]
  ))

  texto <- .regla_ausencia("x", "texto")
  expect_false(isTRUE(
    texto[["efectos"]][["cadena_incorporada"]][[
      "n_valores_excluidos_resumen"
    ]]
  ))
})
