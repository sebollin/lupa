# Un numero escrito con ceros de relleno los pierde al convertirse: `0012,50` y
# `-0012,50` vuelven como 12,5 y -12,5. El signo no cambia nada: la conversion
# no es reversible ni se recomienda, igual que sin signo, y tampoco con una
# unidad, el porcentaje o un espacio al borde. Antes solo se miraba el comienzo
# del texto: con signo la conversion regional salia recomendada, reversible y
# perdia los ceros, y con el porcentaje se ofrecia reversible y el registro
# decia que no perdia nada. Un importe con la moneda delante tiene su propia
# regla (`test-importes-unidades-y-centinelas-exactos.R`): no se activa cuando
# domina la forma con ceros.
testthat::skip_on_cran()

.cdr_conversion <- function(valores) {
  datos <- data.frame(valor = c(valores, "4,25", NA), stringsAsFactors = FALSE)
  perfil <- suppressWarnings(perfilar(
    datos, fecha = "2026-01-15", analizar_dependencias = FALSE
  ))
  plan <- planificar_limpieza(perfil, datos)
  fila <- plan[plan$estrategia %in% c("convertir_numero_regional",
                                      "convertir_tipo"), , drop = FALSE]
  list(datos = datos, plan = plan, fila = fila)
}

test_that("ningun relleno de ceros sale reversible ni recomendado", {
  formas <- list(
    con_signo = c("-0012,50", "+0021,75", "-0030,25"),
    entero_con_signo = c("-007", "+012", "-030"),
    sin_signo = c("0012,50", "0021,75", "0030,25"),
    espacio_al_borde = c(" -0012,50 ", " +0021,75", "-0030,25 "),
    moneda_detras_con_signo = c("-0012,50 $", "+0021,75 $", "-0030,25 $"),
    porcentaje_con_signo = c("-0012%", "+0021%", "-0030%"),
    unidad = c("-0012,5 kg", "0021,5 kg", "-0030,5 kg")
  )
  for (nombre in names(formas)) {
    caso <- .cdr_conversion(formas[[nombre]])
    fila <- caso$fila
    expect_true(nrow(fila) >= 1L, info = nombre)
    expect_false(any(fila$recomendada), info = nombre)
    expect_false(any(fila$aplicar), info = nombre)
    expect_false(any(fila$reversible), info = nombre)
    # Por omision la columna queda como texto con sus ceros: a lo sumo se le
    # recortan los espacios del borde.
    salida <- suppressWarnings(aplicar(caso$plan, caso$datos))$datos$valor
    expect_identical(trimws(salida), trimws(caso$datos$valor), info = nombre)
    # Activada a mano, el registro cuenta los tres valores que pierden ceros.
    listas <- fila$id_accion[fila$estado == "lista"]
    if (length(listas)) {
      plan <- caso$plan
      plan$aplicar[plan$id_accion %in% listas] <- TRUE
      registro <- suppressWarnings(aplicar(plan, caso$datos))$registro
      registro <- registro[registro$estrategia %in% fila$estrategia, ]
      expect_identical(as.integer(registro$n_no_reversibles), 3L, info = nombre)
    }
  }
})

test_that("con la moneda delante y todos con ceros, tampoco se activa", {
  for (valores in list(c("$ 0012,50", "$ 0021,75", "$ 0030,25"),
                       c("$ -0012,50", "$ -0021,75", "$ -0030,25"),
                       c("USD 0012,50", "USD 0021,75", "USD 0030,25"))) {
    caso <- .cdr_conversion(valores)
    expect_false(any(caso$fila$recomendada), info = valores[[1L]])
    expect_false(any(caso$fila$aplicar), info = valores[[1L]])
    salida <- suppressWarnings(aplicar(caso$plan, caso$datos))$datos$valor
    expect_identical(salida, caso$datos$valor, info = valores[[1L]])
  }
})

test_that("un cero solo o delante de la coma decimal no es relleno", {
  for (valores in list(c("-0,50", "+0,75", "0,25"),
                       c("-12,50", "+21,75", "-30,25"))) {
    fila <- .cdr_conversion(valores)$fila
    expect_identical(fila$estrategia, "convertir_numero_regional")
    expect_true(fila$reversible)
    expect_true(fila$recomendada)
  }
})

test_that("convertir_tipo tampoco pierde el relleno de un centinela escrito", {
  datos <- data.frame(valor = c("-0999", "-0999", "10", "20", "30", "40"),
                      stringsAsFactors = FALSE)
  perfil <- perfilar(datos, fecha = "2026-01-15", analizar_dependencias = FALSE)
  plan <- planificar_limpieza(perfil, datos)
  fila <- plan[plan$estrategia == "convertir_tipo", , drop = FALSE]
  expect_identical(nrow(fila), 1L)
  expect_false(fila$recomendada)
  expect_false(fila$reversible)
  salida <- suppressWarnings(aplicar(plan, datos))$datos$valor
  expect_identical(salida[1:2], c("-0999", "-0999"))
})
