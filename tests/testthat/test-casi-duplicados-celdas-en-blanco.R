# Dos celdas sin texto no son un duplicado sino dos ausencias, y una celda de
# solo un espacio duro -la que deja una planilla- no tiene texto. Con el borde de
# `trimws()` contaba presente, la normalizacion la dejaba vacia y las dos salian
# como un par `exacto_normalizado`.
testthat::skip_on_cran()

.cdb_blancos <- list(
  vacia = "", comun = " ", tabulador = "\t", duro = intToUtf8(0xA0L),
  ideografico = intToUtf8(0x3000L), vertical = intToUtf8(0x0BL),
  pagina = intToUtf8(0x0CL), mezcla = intToUtf8(c(0x20L, 0xA0L))
)

test_that("dos celdas de solo blancos no son un par de casi duplicados", {
  textos <- c("hola mundo", "hola mundi", "otra cosa", "distinta")
  for (normalizar in c(TRUE, FALSE)) {
    for (nombre in names(.cdb_blancos)) {
      blanco <- .cdb_blancos[[nombre]]
      r <- suppressWarnings(suppressMessages(detectar_duplicados_aproximados(
        data.frame(id = 1:6, x = c(blanco, blanco, textos),
                   stringsAsFactors = FALSE),
        columnas = "x", normalizar = normalizar
      )))
      info <- paste(nombre, normalizar)
      expect_identical(nrow(r$pares), 1L, info = info)
      expect_equal(r$alcance$n_filas_validas, 4, info = info)
      expect_equal(r$alcance$n_pares_exactos_normalizados, 0, info = info)
    }
  }
  # Los blancos distintos entre si tampoco son un par.
  r <- suppressWarnings(suppressMessages(detectar_duplicados_aproximados(
    data.frame(x = c(unlist(.cdb_blancos, use.names = FALSE), textos),
               stringsAsFactors = FALSE), columnas = "x"
  )))
  expect_identical(nrow(r$pares), 1L)
})

test_that("un texto con blancos en el borde sigue entrando en la comparacion", {
  duro <- intToUtf8(0xA0L)
  r <- suppressWarnings(suppressMessages(detectar_duplicados_aproximados(
    data.frame(x = c(paste0(duro, "hola mundo", duro), "hola mundo", "otra",
                     "distinta"), stringsAsFactors = FALSE), columnas = "x"
  )))
  expect_identical(nrow(r$pares), 1L)
  expect_equal(r$alcance$n_filas_validas, 4)
})
