test_that("una columna de fechas compactas con ausencias declaradas no sale como documento", {
  set.seed(3)
  fechas <- format(as.Date("2012-01-01") + sample(4000L, 118L, TRUE), "%Y%m%d")
  for (marca in c("S/D", "0")) {
    datos <- data.frame(
      valor = sample(c(rep(marca, 882L), fechas)), stringsAsFactors = FALSE
    )
    perfil <- suppressMessages(suppressWarnings(
      perfilar(datos, cadenas_ausencia = marca)
    ))
    expect_false(perfil$columnas$dato_personal_posible[[1L]], info = marca)
  }
})

test_that("los documentos de ocho cifras con ausencias declaradas se siguen viendo", {
  set.seed(4)
  # El segundo rango empieza como un anio, y casi ninguno es una fecha.
  for (rango in list(c(30000000, 59999999), c(19000000, 20999999))) {
    documentos <- sprintf("%.0f", floor(stats::runif(118L, rango[[1L]], rango[[2L]])))
    datos <- data.frame(
      valor = sample(c(rep("S/D", 882L), documentos)), stringsAsFactors = FALSE
    )
    perfil <- suppressMessages(suppressWarnings(
      perfilar(datos, cadenas_ausencia = "S/D")
    ))
    expect_true(perfil$columnas$dato_personal_posible[[1L]])
    expect_identical(
      perfil$columnas$tipo_dato_personal[[1L]], "documento_identidad"
    )
  }
})
