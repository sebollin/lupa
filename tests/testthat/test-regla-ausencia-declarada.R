# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

testthat::test_that("las cadenas numericas salen del resumen y del hallazgo", {
  datos <- data.frame(
    valor = c("-1", "-1", "9007199254740993", "9007199254740994",
              "9007199254740995"),
    stringsAsFactors = FALSE
  )
  perfil <- perfilar(datos, cadenas_ausencia = "-1",
                     analizar_dependencias = FALSE)
  fila <- perfil$columnas[1L, , drop = FALSE]
  testthat::expect_equal(fila$n_valores_excluidos_resumen, 2L)
  testthat::expect_equal(fila$n_negativos, 0)
  testthat::expect_equal(fila$minimo_exacto, "9007199254740993")
  testthat::expect_equal(fila$maximo_exacto, "9007199254740995")
})

testthat::test_that("los dominios excluyen las ausencias declaradas", {
  datos <- data.frame(
    porcentaje = c(seq(1000, 9000, length.out = 20), rep(8888, 25))
  )
  perfil <- perfilar(datos, sentinelas_numericos = 8888,
                     analizar_dependencias = FALSE)
  hallazgo <- perfil$hallazgos[
    perfil$hallazgos$tipo_hallazgo == "valor_fuera_dominio", , drop = FALSE
  ]
  testthat::expect_equal(hallazgo$n_evaluados, 20)
  testthat::expect_equal(hallazgo$n_afectados, 20)
  testthat::expect_equal(
    hallazgo$trazabilidad[[1L]]$indices_fila,
    seq_len(20L)
  )
})

testthat::test_that("el plan conserva el orden de los datos", {
  datos <- data.frame(
    estado = c("zeta", "alfa", "s/d", "beta", "n/a"),
    stringsAsFactors = FALSE
  )
  perfil <- perfilar(datos, cadenas_ausencia = c("zeta", "alfa", "s/d",
                                                  "beta", "n/a"),
                     analizar_dependencias = FALSE)
  extraer <- function(plan) {
    accion <- plan[plan$estrategia == "convertir_ausencias_textuales", ,
                   drop = FALSE]
    accion$parametros[[1L]]$valores
  }
  esperado <- c("zeta", "alfa", "s/d", "beta", "n/a")
  testthat::expect_equal(extraer(planificar_limpieza(perfil, datos)), esperado)
  testthat::expect_equal(extraer(planificar_limpieza(perfil)), esperado)
})
