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
  variacion = intToUtf8(0xFE0EL), variacion_emoji = intToUtf8(0xFE0FL),
  tecla = intToUtf8(0x20E3L), unidor = intToUtf8(0x34FL), braille = intToUtf8(0x2800L),
  hangul = intToUtf8(0x115FL), hangul_medio = intToUtf8(0x1160L),
  hangul_relleno = intToUtf8(0x3164L), hangul_angosto = intToUtf8(0xFFA0L),
  etiqueta = intToUtf8(0xE0041L), anotacion = intToUtf8(0xFFF9L),
  musical = intToUtf8(0x1D173L), jemer = intToUtf8(0x17B4L), mongol = intToUtf8(0x180BL),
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

test_that("los caracteres sin texto salen de las listas del paquete", {
  for (lista in list(.codigos_espacios_invisibles, .codigos_invisibles_eliminables,
                     .codigos_invisibles_significativos, .codigos_etiquetas_unicode)) {
    expect_false(any(.con_texto_visible(intToUtf8(lista, multiple = TRUE))))
  }
  # Un vector todo ASCII no rompe el patron, ni bajo otro orden de argumentos.
  expect_identical(.con_texto_visible(c("\001", "", NA, "a")), c(FALSE, FALSE, FALSE, TRUE))
  # Con algo que dibuja, hay texto: un emoji con su selector, braille, arabe,
  # una letra sola, la marca arabe de numero, que es de formato y se ve.
  con_texto <- list(c(0x2764L, 0xFE0FL), c(0x2800L, 0x2801L), 0x627L, 0x6F22L, 0x600L,
                    c(0x31L, 0xFE0FL, 0x20E3L), c(0x1F3F4L, 0xE0067L))
  for (codigos in con_texto) {
    expect_true(.con_texto_visible(intToUtf8(codigos)), info = codigos[[1L]])
  }
})
