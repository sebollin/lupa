# Toda conversion que pierde ceros de relleno lo declara: `reversible = FALSE`
# y los cuenta en `n_no_reversibles`, en el plan y en el registro, tambien con
# la moneda delante y activada a mano. Con la moneda delante el relleno puede
# ser un codigo de documento o un importe mal escrito, y lo decide la columna:
# un importe AISLADO entre importes sin relleno se convierte con los demas
# (la perdida se declara igual), con el umbral de forma dominante de
# `inferir_tipo()`; si los que llevan relleno pasan de ese margen, la
# conversion queda sin activar. Con `aplicabilidad`, la proporcion se mide en
# el universo aplicable. Antes publicaba `reversible = TRUE` con cero perdidas,
# y con mayoria simple convertia hasta la mitad.
testthat::skip_on_cran()

.cdm_plan <- function(datos, aplicabilidad = NULL) {
  perfil <- suppressWarnings(perfilar(
    datos, fecha = "2026-01-15", aplicabilidad = aplicabilidad
  ))
  plan <- planificar_limpieza(perfil, datos)
  list(
    plan = plan,
    fila = plan[plan$estrategia == "convertir_numero_regional" &
                  plan$columna == "v", , drop = FALSE]
  )
}

.cdm_registro <- function(plan, datos, activar = FALSE, ids = NULL) {
  if (activar) plan$aplicar[plan$id_accion %in% ids] <- TRUE
  registro <- suppressWarnings(aplicar(plan, datos))$registro
  registro[registro$estrategia == "convertir_numero_regional", , drop = FALSE]
}

test_that("la perdida de los ceros con la moneda delante se declara y se cuenta", {
  datos <- data.frame(v = c("$ 0012,50", "$ 0021,75", "$ 0030,25"),
                      stringsAsFactors = FALSE)
  caso <- .cdm_plan(datos)
  fila <- caso$fila
  expect_identical(nrow(fila), 1L)
  expect_false(fila$reversible)
  expect_false(fila$aplicar)
  expect_identical(as.integer(fila$parametros[[1L]]$n_no_reversibles), 3L)
  registro <- .cdm_registro(caso$plan, datos, activar = TRUE, ids = fila$id_accion)
  expect_identical(as.integer(registro$n_no_reversibles), 3L)
})

test_that("solo el importe aislado se convierte con los demas, y su perdida se cuenta", {
  aislado <- data.frame(
    v = c(sprintf("USD %d.25", 1:119), "USD 000101"), stringsAsFactors = FALSE
  )
  caso <- .cdm_plan(aislado)
  expect_true(caso$fila$aplicar)
  expect_false(caso$fila$reversible)
  expect_false(caso$fila$destructiva)
  expect_identical(as.integer(caso$fila$parametros[[1L]]$n_no_reversibles), 1L)
  registro <- .cdm_registro(caso$plan, aislado)
  expect_identical(as.integer(registro$n_no_reversibles), 1L)
  # La mitad no es un importe aislado.
  mitad <- data.frame(
    v = paste("USD", c("001,50", "002,75", "003,25", "5,25", "6,50", "7,50")),
    stringsAsFactors = FALSE
  )
  caso <- .cdm_plan(mitad)
  expect_false(caso$fila$aplicar)
  expect_false(caso$fila$reversible)
  expect_identical(
    suppressWarnings(aplicar(caso$plan, mitad))$datos$v, mitad$v
  )
})

test_that("con aplicabilidad la forma de los importes se mide en el universo aplicable", {
  datos <- data.frame(
    usa = c(TRUE, TRUE, TRUE, rep(FALSE, 17)),
    v = c("USD 001,50", "USD 002,75", "USD 3,25",
          sprintf("USD %d,25", 4:20)),
    stringsAsFactors = FALSE
  )
  # En la columna entera dos de veinte llevan relleno: aisladas.
  expect_true(.cdm_plan(datos)$fila$aplicar)
  # En el universo aplicable son dos de tres.
  caso <- .cdm_plan(datos, aplicabilidad = list(v = ~ usa))
  expect_false(caso$fila$aplicar)
  expect_false(caso$fila$reversible)
})
