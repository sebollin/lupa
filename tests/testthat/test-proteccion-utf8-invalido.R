# Un CSV latin1 leido con `read.csv(encoding = "UTF-8")` deja celdas MARCADAS
# UTF-8 cuyos bytes no son UTF-8 valido. La proteccion de datos personales las
# recortaba con `gsub(perl = TRUE)` y `perfilar()` abortaba con "input string 1
# is invalid UTF-8"; la 0.1.2 perfilaba la misma tabla.

tabla_marcada_invalida <- function() {
  nombre <- c(
    rawToChar(as.raw(c(0x4a, 0x6f, 0x73, 0xe9, 0x20, 0x50, 0xe9, 0x72, 0x65, 0x7a))),
    "ANA GOMEZ", "ana gomez", "Ana Gomez", " Luis Sosa", "Marta Silva"
  )
  Encoding(nombre[1]) <- "UTF-8"
  data.frame(id = 1:6, nombre = nombre, stringsAsFactors = FALSE)
}

test_that("lo marcado UTF-8 que no es UTF-8 valido cuenta como ilegible", {
  x <- tabla_marcada_invalida()$nombre
  expect_false(validUTF8(x[1]))
  expect_identical(Encoding(x[1]), "UTF-8")
  expect_identical(.sin_marca_ilegible(x), c(TRUE, rep(FALSE, 5)))
  latin <- x[1]
  Encoding(latin) <- "latin1"
  expect_false(.sin_marca_ilegible(latin))
})

test_that("perfilar() con proteccion no aborta y no publica los nombres", {
  x <- tabla_marcada_invalida()
  p <- expect_no_error(perfilar(x, proteger_datos_personales = TRUE))
  valores <- unlist(rapply(unclass(p), function(v) {
    if (is.character(v) || is.factor(v)) as.character(v) else NULL
  }, how = "unlist"))
  Encoding(valores) <- "bytes"
  expect_false(any(grepl("Luis|Marta|GOMEZ|Gomez", valores, useBytes = TRUE)))
})

test_that("sin proteccion la misma tabla sigue perfilando", {
  expect_no_error(perfilar(tabla_marcada_invalida()))
})

test_that("las acciones de texto se ejecutan y dejan intacta la celda ilegible", {
  x <- tabla_marcada_invalida()
  pl <- planificar_limpieza(perfilar(x), x)
  for (e in intersect(c("convertir_titulo", "recortar_espacios"), pl$estrategia)) {
    q <- pl
    q$aplicar <- q$estrategia == e
    if ("decision_grupo" %in% names(q)) {
      q$decision_grupo[q$grupo %in% q$grupo[q$aplicar]] <- "elegida"
    }
    r <- expect_no_warning(aplicar(q, x))
    reg <- as.data.frame(r$registro)
    expect_true(all(reg$estado[reg$estrategia == e] == "ejecutada"))
    expect_identical(charToRaw(r$datos$nombre[1]), charToRaw(x$nombre[1]))
    expect_identical(Encoding(r$datos$nombre[1]), "UTF-8")
  }
})
