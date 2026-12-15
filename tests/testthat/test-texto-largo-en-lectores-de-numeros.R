# Los lectores de numeros miran el final del texto: la unidad, la moneda, el borde.
# Probaban cada corrida de letras o de espacios desde todos sus caracteres, y el
# costo crecia con el cuadrado del largo: tres segundos por un texto de diez mil
# espacios seguidos de otra cosa.
testthat::skip_on_cran()

test_that("un texto largo no cuesta el cuadrado de su largo", {
  # Con veinte mil caracteres, antes entre dos y veinte segundos cada uno.
  largo <- 20000L
  duro <- intToUtf8(0xA0L)
  textos <- list(
    letras = strrep("a", largo), espacios = paste0("12", strrep(" ", largo)),
    duros = paste0("12", strrep(duro, largo)), tabs = paste0("12", strrep("\t", largo)),
    alternados = strrep("a ", largo %/% 2L), numero = paste0("12", strrep("a", largo))
  )
  for (caso in names(textos)) {
    x <- paste0(textos[[caso]], "!!")
    expect_lt(system.time(.componentes_numero_texto(x))[["user.self"]], 1)
    expect_lt(system.time(.recortar_borde_texto(x))[["user.self"]], 1)
    expect_identical(.recortar_borde_texto(x), x, info = caso)
    expect_false(.componentes_numero_texto(x)$compatible, info = caso)
  }
})

test_that("el borde y la unidad se sacan igual que antes", {
  duro <- intToUtf8(0xA0L)
  fino <- intToUtf8(0x202FL)
  expect_identical(
    .recortar_borde_texto(c(paste0(duro, " a b", fino, "\n"), "   ", "a", NA,
                            paste0("a", duro, duro, "b"))),
    c("a b", "", "a", NA, paste0("a", duro, duro, "b"))
  )
  unidades <- .componentes_numero_texto(c("12 kg", "12kg", "12 %", "12%", "12  k", "kg", "12"))
  expect_identical(unidades$unidad, c("kg", "kg", "%", "%", "k", "", ""))
  expect_identical(unidades$cuerpo[1:5], rep("12", 5L))
})

test_that("una unidad separada por un espacio duro es la misma", {
  valores <- c("1.234,50", "2.345,75", "10,25", "99,99", "1.000,00", "5,10")
  convertir <- function(detras) {
    datos <- data.frame(id = 1:6, v = paste0(valores, detras), stringsAsFactors = FALSE)
    perfil <- suppressWarnings(suppressMessages(perfilar(datos, fecha = "2026-01-15")))
    plan <- suppressWarnings(suppressMessages(planificar_limpieza(perfil, datos)))
    salida <- suppressWarnings(suppressMessages(aplicar(plan, datos)))
    if (is.data.frame(salida)) salida$v else salida$datos$v
  }
  for (unidad in c("USD", "%", "kg")) {
    comun <- convertir(paste0(" ", unidad))
    expect_type(comun, "double")
    for (espacio in c(0xA0L, 0x202FL)) {
      expect_identical(convertir(paste0(intToUtf8(espacio), unidad)), comun,
                       info = paste(unidad, espacio))
    }
  }
})

test_that("una celda de espacios de Unicode es un blanco", {
  x <- c("a", "b", "  ", intToUtf8(0xA0L), intToUtf8(c(0x3000L, 0x20L)), "c")
  z <- suppressMessages(perfilar(data.frame(x = x), fecha = "2026-01-15"))$columnas
  expect_equal(z$n_blancos, 3)
})
