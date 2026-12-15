# Dos celdas sin texto no son un duplicado sino dos ausencias, y una celda de
# solo un espacio duro -la que deja una planilla- no tiene texto. Con el borde de
# `trimws()` contaba presente, la normalizacion la dejaba vacia y las dos salian
# como un par `exacto_normalizado`. Lo mismo las que solo tienen caracteres que no
# se ven, que la normalizacion quita: se decide sobre el texto que se compara.
testthat::skip_on_cran()

.cdb_blancos <- list(
  vacia = "", comun = " ", tabulador = "\t", duro = intToUtf8(0xA0L),
  ideografico = intToUtf8(0x3000L), vertical = intToUtf8(0x0BL),
  pagina = intToUtf8(0x0CL), mezcla = intToUtf8(c(0x20L, 0xA0L)),
  ancho_cero = intToUtf8(0x200BL), orden_de_bytes = intToUtf8(0xFEFFL),
  no_unir = intToUtf8(0x200CL), unir = intToUtf8(0x200DL),
  une_palabras = intToUtf8(0x2060L), guion_optativo = intToUtf8(0xADL),
  linea_siguiente = intToUtf8(0x85L), vocal_mongola = intToUtf8(0x180EL),
  control = intToUtf8(0x01L), invisibles = intToUtf8(c(0x200BL, 0x20L, 0xFEFFL))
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

test_that("una celda que la normalizacion deja vacia no es un par de otra igual", {
  # Solo una marca combinante, que la normalizacion por omision quita: sin ella
  # no queda nada; con `normalizar = FALSE` es el texto que se compara.
  marca <- intToUtf8(0x301L)
  validas <- function(normalizar) detectar_duplicados_aproximados(
    data.frame(x = c(marca, marca, "otra", "distinta"), stringsAsFactors = FALSE),
    columnas = "x", normalizar = normalizar
  )
  expect_equal(validas(TRUE)$alcance$n_filas_validas, 2)
  expect_identical(nrow(validas(TRUE)$pares), 0L)
  expect_equal(validas(FALSE)$alcance$n_filas_validas, 4)
})

test_that("un caracter que no se ve no saca del cotejo a una celda con texto", {
  invisible <- intToUtf8(0x200BL)
  r <- detectar_duplicados_aproximados(
    data.frame(x = c(paste0("hola", invisible, " mundo"), "hola mundo",
                     intToUtf8(c(0x6F22L, 0x5B57L)), "otra cosa"),
               stringsAsFactors = FALSE), columnas = "x"
  )
  expect_identical(nrow(r$pares), 1L)
  expect_equal(r$alcance$n_filas_validas, 4)
  # Ni a la fila que tiene texto en otra columna.
  r <- detectar_duplicados_aproximados(
    data.frame(a = c(invisible, invisible, "X", "Y"),
               b = c("Juan Perez", "Juan Perez", "Maria", "Pedro"),
               stringsAsFactors = FALSE), columnas = c("a", "b")
  )
  expect_identical(nrow(r$pares), 1L)
})
