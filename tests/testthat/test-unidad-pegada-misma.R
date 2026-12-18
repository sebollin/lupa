# Una columna de numeros con la misma unidad pegada (`5ml`, `10ml`), todos
# distintos, salia `identificador` desde cinco filas. Son cantidades: se leen
# como numeros escritos como texto. Un entero con unidad sigue siendo un codigo
# si la columna mezcla unidades o trae otras formas, si la unidad no esta escrita
# como en la lista (en minusculas), si tiene una sola letra, o si algun numero
# trae ceros a la izquierda.

.upm_tipo <- function(x) {
  suppressWarnings(suppressMessages(perfilar(
    data.frame(v = x, stringsAsFactors = FALSE),
    fecha = as.POSIXct("2026-01-15", tz = "UTC"), analizar_dependencias = FALSE
  )))$columnas
}

test_that("los numeros con la misma unidad son cantidades y no codigos", {
  for (k in c(5L, 8L, 20L)) {
    fila <- .upm_tipo(paste0(seq(5L, by = 5L, length.out = k), "ml"))
    expect_identical(fila$tipo_inferido, "texto", info = k)
    expect_identical(fila$n_numeros_texto, k, info = k)
  }
  # Con decimales de la misma unidad entre los enteros, igual.
  expect_identical(.upm_tipo(c("5ml", "10ml", "2.5ml", "20ml", "25ml"))$tipo_inferido, "texto")
})

test_that("con otra unidad o con otra forma, sigue siendo un codigo", {
  expect_identical(.upm_tipo(c("5ml", "10g", "15ml", "20ml", "25ml"))$tipo_inferido,
                   "identificador")
  expect_identical(.upm_tipo(c("5ml", "10ml", "15ml", "20ml", "x25"))$tipo_inferido,
                   "identificador")
  expect_identical(.upm_tipo(c("101a", "102b", "103c", "104d", "105e"))$tipo_inferido,
                   "identificador")
  expect_identical(.upm_tipo(c("A12", "A13", "A14", "A15", "A16"))$tipo_inferido,
                   "identificador")
})

test_that("relleno de ceros, mayusculas o una sola letra son sufijos de codigo", {
  codigos <- list(
    relleno = sprintf("%03dkg", 7:12), matricula = paste0(1234:1239, "CC"),
    mayusculas = paste0(11:16, "KG"), version = paste0(1:6, "v"),
    area = paste0(11:16, "m2"), mezcla = paste0(11:16, c("W", "w"))
  )
  for (k in names(codigos)) {
    expect_identical(.upm_tipo(codigos[[k]])$tipo_inferido, "identificador", info = k)
  }
  # Las cantidades con la unidad bien escrita siguen siendo cantidades.
  for (x in list(paste0(11:16, "kwh"), paste0(11:16, "ml"), paste0(11:16, "kg"))) {
    expect_identical(.upm_tipo(x)$tipo_inferido, "texto", info = x[[1L]])
  }
})

test_that("las etiquetas sin cifras no deciden si los numeros con unidad son cantidades", {
  # Una columna de pesos con dos anotaciones sigue siendo de cantidades: la
  # condicion es sobre los valores que mezclan cifras y letras. La conversion no
  # es segura, porque las anotaciones pasarian a faltantes.
  fila <- .upm_tipo(c(paste0(1:18, "kg"), "SIN PESAR", "REVISAR"))
  expect_identical(fila$tipo_inferido, "texto")
  expect_identical(fila$numero_texto_unidad, "kg")
  expect_identical(fila$n_numeros_texto, 18L)
  expect_false(fila$numero_texto_seguro)
  # Con otra forma que mezcla cifras y letras, la columna es de codigos.
  expect_identical(
    .upm_tipo(c(paste0(1:18, "kg"), "SIN PESAR", "A12"))$tipo_inferido, "identificador"
  )
})
