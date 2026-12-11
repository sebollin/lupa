# El importe con moneda y ceros de relleno es aislado si, entre los importes
# aplicables, a lo sumo el umbral (20 %) lo lleva: cero de cinco tambien. Con
# cinco importes aplicables sin relleno y tres con relleno fuera de la regla de
# `aplicabilidad`, la guarda exigia al menos uno dentro del universo y dejaba la
# conversion destructiva y sin activar. La conversion opera sobre la columna
# entera: se recomienda y declara las tres perdidas.
testthat::skip_on_cran()

test_that("sin relleno en el universo aplicable la conversion se recomienda y cuenta las perdidas", {
  libres <- sprintf("USD %d,25", c(28, 41, 58, 63, 75, 83, 95))
  d <- data.frame(
    importe = c(libres[1:5], "USD 008,50", "USD 009,75", "USD 002,35",
                libres[6:7]),
    usa = c(rep(TRUE, 5), rep(FALSE, 5))
  )
  p <- suppressWarnings(perfilar(d, fecha = as.Date("2026-11-21"),
                                 aplicabilidad = list(importe = ~ usa)))
  plan <- suppressWarnings(planificar_limpieza(p, d))
  fila <- as.data.frame(plan)
  fila <- fila[fila$columna == "importe" &
                 fila$estrategia == "convertir_numero_regional", ]
  expect_equal(nrow(fila), 1L)
  expect_identical(as.character(fila$estado), "lista")
  expect_true(fila$recomendada)
  expect_true(fila$aplicar)
  expect_false(fila$destructiva)
  expect_false(fila$reversible)
  expect_match(fila$justificacion, "3 importes", fixed = TRUE)
  aplicado <- suppressWarnings(aplicar(plan, d))
  expect_type(aplicado$datos$importe, "double")
  expect_equal(aplicado$datos$importe[6:8], c(8.5, 9.75, 2.35))
  registro <- aplicado$registro
  registro <- registro[registro$estrategia == "convertir_numero_regional", ]
  expect_equal(as.numeric(registro$n_no_reversibles), 3)
})
