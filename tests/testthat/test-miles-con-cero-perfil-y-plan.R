# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

# Un telefono `099.123.456` entre importes `1.234,56` tiene la forma de un numero
# con miles, pero la columna no lo lee: los miles no empiezan con cero. El perfil
# lo contaba igual (`n_numeros_texto = 10` de 10, `numero_texto_seguro = TRUE`) y
# sugeria convertir; el plan bloqueaba la conversion por ese valor. Los dos
# preguntan ahora lo mismo.
.mcpp_importes <- c("1.234,56", "2.345,67", "3.456,78", "4.567,89", "5.678,90",
                    "6.789,01", "7.890,12", "8.901,23", "9.012,34")
.mcpp_ver <- function(x) {
  datos <- data.frame(v = x, stringsAsFactors = FALSE)
  perfil <- suppressWarnings(perfilar(datos))
  plan <- suppressWarnings(planificar_limpieza(perfil, datos))
  hallazgo <- which(perfil$hallazgos$tipo_hallazgo == "numero_como_texto")
  list(fila = perfil$columnas, hallazgo = perfil$hallazgos[hallazgo, ],
       accion = plan[plan$estrategia == "convertir_numero_regional", ])
}

test_that("el perfil y el plan dicen lo mismo de un telefono entre importes", {
  punto <- chartr(".,", ",.", .mcpp_importes)
  casos <- list(
    coma = list(.mcpp_importes, "099.123.456"), punto = list(punto, "099,123,456"),
    moneda = list(paste("USD", .mcpp_importes), "USD 099.123.456"),
    unidad = list(paste(.mcpp_importes, "kg"), "099.123.456 kg")
  )
  for (caso in names(casos)) {
    r <- .mcpp_ver(c(casos[[caso]][[1]], casos[[caso]][[2]]))
    expect_equal(r$fila$n_numeros_texto, 9, info = caso)
    expect_equal(r$fila$proporcion_numeros_texto, 0.9, info = caso)
    expect_false(r$fila$numero_texto_seguro, info = caso)
    # La convencion de los importes no es ambigua por el telefono.
    expect_false(r$fila$numero_texto_ambiguo, info = caso)
    expect_equal(r$hallazgo$n_afectados, 9, info = caso)
    expect_identical(r$hallazgo$trazabilidad[[1]]$indices_fila, 1:9, info = caso)
    expect_match(r$hallazgo$sugerencia, "Confirmar", info = caso)
    expect_match(r$hallazgo$evidencia, "1 valor agrupa de a tres", info = caso)
    expect_false(grepl("sufijo", r$hallazgo$evidencia), info = caso)
    expect_identical(as.character(r$accion$estado), "bloqueada", info = caso)
    expect_false(r$accion$aplicar, info = caso)
  }
})

test_that("seguro en el perfil es ejecutable en el plan, y al reves", {
  casos <- list(
    .mcpp_importes, c(.mcpp_importes, "099.123.456"), c(.mcpp_importes, "12,5"),
    c(.mcpp_importes, "012,5"), c(.mcpp_importes, "1.23.456"), c(.mcpp_importes, "Ana"),
    c(.mcpp_importes, "-099.123,5"), c(.mcpp_importes, "0,5"), c("1,5", "2,5", "0.123")
  )
  for (x in casos) {
    r <- .mcpp_ver(x)
    expect_identical(r$fila$numero_texto_seguro,
                     as.character(r$accion$estado) == "lista", info = utils::tail(x, 1))
  }
})

test_that("unos telefonos no apagan el hallazgo de los importes", {
  r <- .mcpp_ver(c(.mcpp_importes, rep(c("099.123.456", "098.765.432"), 3)))
  expect_equal(r$hallazgo$n_afectados, 9)
  expect_identical(r$hallazgo$trazabilidad[[1]]$indices_fila, 1:9)
  expect_match(r$hallazgo$evidencia, "6 valores agrupan de a tres")
})

test_that("con mas filas que la muestra la traza nombra las mismas filas", {
  x <- rep(c(.mcpp_importes, "099.123.456"), 30)
  datos <- data.frame(v = x, stringsAsFactors = FALSE)
  h <- suppressWarnings(perfilar(datos, muestra = 100))$hallazgos
  h <- h[h$tipo_hallazgo == "numero_como_texto", ]
  expect_false(any(h$trazabilidad[[1]]$indices_fila %% 10 == 0))
})
