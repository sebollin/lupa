# La conversion regional decide en el universo aplicable, como la forma de los
# importes: con `aplicabilidad`, dos `USD 000101` fuera de la regla colisionaban
# con los `USD 101` de adentro y la conversion quedaba destructiva aunque dentro
# del universo no pierde nada. Se recomienda y declara lo de afuera: la
# conversion cambia la columna entera.
testthat::skip_on_cran()

test_that("lo de fuera del universo aplicable no bloquea la conversion regional", {
  d <- data.frame(
    importe = c(rep("USD 101", 5), "USD 000101", "USD 000101"),
    extra = c(rep("si", 5), "no", "no")
  )
  fila <- function(perfil) {
    plan <- as.data.frame(suppressWarnings(planificar_limpieza(perfil, d)))
    plan[plan$columna == "importe" &
           plan$estrategia == "convertir_numero_regional", ]
  }
  p <- suppressWarnings(perfilar(d, fecha = as.Date("2026-11-21"),
                                 aplicabilidad = list(importe = ~ extra == "si")))
  conversion <- fila(p)
  expect_equal(nrow(conversion), 1L)
  expect_true(conversion$recomendada)
  expect_true(conversion$aplicar)
  expect_false(conversion$destructiva)
  expect_false(conversion$reversible)
  expect_match(conversion$justificacion, "Dentro del universo aplicable",
               fixed = TRUE)
  plan <- suppressWarnings(planificar_limpieza(p, d))
  aplicado <- suppressWarnings(aplicar(plan, d))
  expect_equal(aplicado$datos$importe, rep(101, 7))
  registro <- aplicado$registro
  registro <- registro[registro$estrategia == "convertir_numero_regional", ]
  expect_equal(as.numeric(registro$n_no_reversibles), 7)
  # Sin `aplicabilidad`, dos de siete con relleno no son aislados: sigue
  # destructiva.
  sin_regla <- fila(suppressWarnings(perfilar(d, fecha = as.Date("2026-11-21"))))
  expect_true(sin_regla$destructiva)
  expect_false(sin_regla$aplicar)
})
