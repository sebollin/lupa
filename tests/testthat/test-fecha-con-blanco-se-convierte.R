# Una columna de fechas con una celda en blanco se convierte, como dice la
# evidencia del hallazgo ("la conversion no pierde ningun valor"): el blanco es
# un faltante disfrazado para el perfil y no es un valor presente para la
# conversion. La conversion a fecha contaba como presente todo lo que no era
# `NA`, y la inferencia contaba la celda de solo un espacio duro: el plan
# bloqueaba la conversion ("1 de 13 valores presentes no se lee"). La regla de
# presentes es una, la de la conversion a numero.
testthat::skip_on_cran()

test_that("doce fechas y un blanco se convierten a fecha", {
  dias <- as.Date("2020-01-01") + 0:11
  for (blanco in c("", " ", "\t", intToUtf8(0xa0), intToUtf8(c(0x3000, 0x20)))) {
    d <- data.frame(x = c(as.character(dias), blanco), stringsAsFactors = FALSE)
    info <- paste(utf8ToInt(blanco), collapse = ",")
    p <- suppressWarnings(perfilar(d, fecha = as.Date("2026-01-15")))
    expect_identical(as.character(p$columnas$tipo_inferido), "fecha", info = info)
    plan <- suppressWarnings(planificar_limpieza(p, d))
    conversion <- as.data.frame(plan)
    conversion <- conversion[conversion$estrategia == "convertir_tipo", ]
    expect_identical(as.character(conversion$estado), "lista", info = info)
    expect_true(conversion$recomendada, info = info)
    aplicado <- suppressWarnings(aplicar(plan, d))$datos
    expect_s3_class(aplicado$x, "Date")
    expect_identical(aplicado$x, c(dias, as.Date(NA)), info = info)
  }
})
