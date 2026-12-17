# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

# Una celda que no es UTF-8 valido, en otra fila, dejaba `fallida` a la accion
# entera: `convertir_sentinelas_numericos`, `marcar_outliers` y
# `winsorizar_outliers` leian la columna de texto como esta, y la expresion
# regular se detenia en esa celda. El perfil la saca antes de leer, y el plan
# ofrecia la accion como `lista`.
.aci_mala <- rawToChar(as.raw(c(0x4a, 0x6f, 0x73, 0xe9)))
.aci_mala_numero <- rawToChar(as.raw(c(0x2d, 0x39, 0x39, 0x39, 0xe9)))

# La accion sola, con sus avisos: ninguno tiene que hablar de bytes.
.aci_aplicar <- function(x, estrategia) {
  datos <- data.frame(x = x, stringsAsFactors = FALSE)
  plan <- suppressWarnings(planificar_limpieza(suppressWarnings(perfilar(datos)), datos))
  accion <- which(plan$estrategia == estrategia)
  plan$aplicar <- seq_len(nrow(plan)) %in% accion
  avisos <- character()
  r <- withCallingHandlers(aplicar(plan, datos), warning = function(w) {
    avisos <<- c(avisos, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  list(plan = plan[accion, ], registro = r$registro, datos = r$datos, avisos = avisos)
}
.aci_bytes <- function(x) lapply(as.character(x), charToRaw)

test_that("los centinelas se convierten y la celda ilegible queda como esta", {
  numeros <- as.character(1:20)
  casos <- list(
    texto = c("-999", "-999", "10", "20", .aci_mala, "Ana"),
    entero = c("-999", "-999", numeros, .aci_mala),
    coma = c("-999,00", "-999,00", paste0(numeros, ",50"), .aci_mala),
    parece_numero = c("-999", "-999", numeros, .aci_mala_numero),
    factor = factor(c("-999", "-999", numeros, .aci_mala))
  )
  for (caso in names(casos)) {
    x <- casos[[caso]]
    r <- .aci_aplicar(x, "convertir_sentinelas_numericos")
    expect_identical(as.character(r$registro$estado), "ejecutada", info = caso)
    expect_equal(r$registro$n_cambiadas, 2, info = caso)
    expect_equal(r$registro$n_cambiadas, r$plan$n_afectadas, info = caso)
    expect_equal(r$registro$n_no_reversibles, 2, info = caso)
    expect_identical(which(is.na(r$datos$x)), 1:2, info = caso)
    expect_identical(.aci_bytes(r$datos$x[-(1:2)]), .aci_bytes(x[-(1:2)]), info = caso)
    expect_false(any(grepl("invalid|multibyte", r$avisos)), info = caso)
  }
})

test_that("los atipicos de una columna de texto se marcan con una celda ilegible en otra fila", {
  x <- c(paste0(1:40, ",5"), "9000,5", .aci_mala)
  marca <- .aci_aplicar(x, "marcar_outliers")
  expect_identical(as.character(marca$registro$estado), "ejecutada")
  expect_equal(marca$registro$n_cambiadas, 1)
  expect_identical(which(marca$datos$.outlier_x), 41L)
  expect_identical(.aci_bytes(marca$datos$x), .aci_bytes(x))
  recorte <- .aci_aplicar(x, "winsorizar_outliers")
  expect_identical(as.character(recorte$registro$estado), "ejecutada")
  expect_equal(recorte$registro$n_cambiadas, 1)
  expect_identical(.aci_bytes(recorte$datos$x[-41]), .aci_bytes(x[-41]))
  expect_false(any(grepl("invalid|multibyte", c(marca$avisos, recorte$avisos))))
})

test_that("en el locale C la respuesta es la misma", {
  antes <- Sys.getlocale("LC_CTYPE")
  on.exit(suppressWarnings(Sys.setlocale("LC_CTYPE", antes)))
  suppressWarnings(Sys.setlocale("LC_CTYPE", "C"))
  r <- .aci_aplicar(c("-999,00", "-999,00", paste0(1:20, ",50"), .aci_mala),
                    "convertir_sentinelas_numericos")
  expect_identical(as.character(r$registro$estado), "ejecutada")
  expect_equal(r$registro$n_cambiadas, 2)
})
