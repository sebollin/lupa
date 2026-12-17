# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

# Una secuencia leida con cualquiera de las tablas cuenta como letra que pudo
# quedar sin decodificar salvo que lo que lee no pueda ser texto en ninguna
# version de Unicode (un no caracter). Leer con todas las tablas encuentra
# tambien texto bien
# escrito, pero con los mismos bytes el mojibake de verdad lee lo mismo, y lo
# que lee puede ser una letra de otro alfabeto, una marca de combinacion, un
# digito, una moneda, un control o un caracter mas nuevo que la version de
# Unicode de PCRE: la celda se declara.
u <- function(...) intToUtf8(c(...))
duro <- u(0xA0)
blando <- u(0xAD)
roto <- function(x, tabla = "sloppy-windows-1252") {
  t <- .ftfy_tablas_bytes[[tabla]]
  b <- as.integer(charToRaw(enc2utf8(x)))
  alto <- b >= 0x80L
  b[alto] <- t[b[alto] - 0x7FL]
  intToUtf8(b)
}
cafe <- paste0("caf", u(0xE9))
cafe_roto <- roto(cafe)
# El flujo por omision: perfilar, planificar la limpieza y aplicarla.
por_omision <- function(celda) {
  datos <- data.frame(x = celda, stringsAsFactors = FALSE)
  perfil <- suppressWarnings(perfilar(datos, fecha = "2026-01-15", muestra = Inf))
  plan <- suppressWarnings(planificar_limpieza(perfil, datos))
  suppressWarnings(aplicar(plan, datos))$datos$x[[1L]]
}

test_that("una lectura que no puede ser texto no frena la reparacion", {
  # En Windows-1251, la pe, la yi y la dze cirilicas son los bytes de U+FFFE,
  # y la pe, el punto medio y la dje, los de U+FDD0: dos no caracteres.
  casos <- list(
    paste0(" ", u(0x43F, 0x457, 0x455), " fin"),
    paste0(" ", u(0x43F, 0xB7, 0x452), "x")
  )
  for (resto in casos) {
    r <- .ftfy_reparar_uno(paste0(cafe_roto, resto))
    expect_identical(r$estado, "reparado",
                     label = paste(utf8ToInt(resto), collapse = " "))
    expect_identical(r$texto, paste0(cafe, resto))
  }
  expect_identical(por_omision(paste0(cafe_roto, " ", u(0x43F, 0x457, 0x455), " fin")),
                   paste0(cafe, " ", u(0x43F, 0x457, 0x455), " fin"))
})

test_that("el mojibake de otra tabla sigue declarandose", {
  # Lo que lee es una letra (la S con caron de Windows-1250, las letras
  # griegas, la r cirilica, la a con acento grave leida en Windows-1253, una
  # palabra griega leida en Windows-1251, que se ve cirilica), una marca de
  # combinacion (el acento agudo y el punto de abajo del vietnamita
  # descompuesto, el qamats hebreo), un digito arabe o una moneda.
  ellada <- u(0x395, 0x3BB, 0x3BB, 0x3AC, 0x3B4, 0x3B1)
  casos <- list(
    paste0(" ", roto(paste0(u(0x160), "KOLA"), "sloppy-windows-1250")),
    paste0(duro, roto(ellada, "sloppy-windows-1253")),
    paste0(" ", roto(u(0x440), "sloppy-windows-1251")),
    paste0(" ", roto(u(0xE0), "sloppy-windows-1253")),
    paste0(" anka", roto(u(0x16D), "sloppy-windows-1250")),
    paste0(" ", roto(ellada, "sloppy-windows-1251")),
    paste0(" ", roto(u(0x420), "sloppy-windows-1257")),
    paste0(" ", roto(u(0x301), "sloppy-windows-1251")),
    paste0(" a", roto(u(0x323), "sloppy-windows-1250")),
    paste0(" ", roto(u(0x5B8), "sloppy-windows-1251")),
    paste0(" ", roto(u(0x660), "sloppy-windows-1251")),
    paste0(" 100 ", roto(u(0x20BD), "sloppy-windows-1251")),
    # Un control C1 y un emoji de Unicode 15, que PCRE puede no conocer.
    paste0(" ", roto(u(0x85), "sloppy-windows-1251")),
    paste0(" ", roto(u(0x1F6DC), "sloppy-windows-1251")),
    paste0(u(0x1F600), roto(ellada, "sloppy-windows-1251"))
  )
  for (resto in casos) {
    r <- .ftfy_reparar_uno(paste0(cafe_roto, resto))
    expect_identical(r$estado, "reparado_parcialmente",
                     label = paste(utf8ToInt(resto), collapse = " "))
  }
  # Sus bytes no se tocan al limpiar invisibles, y el plan no aplica la
  # reparacion sola.
  for (resto in list(paste0(" ", roto(paste0(u(0x160), "KOLA"), "sloppy-windows-1250")),
                     paste0(" ", roto(ellada, "sloppy-windows-1251")),
                     paste0(" ", roto(u(0x660), "sloppy-windows-1251")))) {
    celda <- paste0(cafe_roto, resto)
    expect_identical(por_omision(celda), celda)
  }
})

test_that("con los mismos bytes, el texto bien escrito tambien se declara", {
  # La A con anillo y el espacio duro son la S con caron de Windows-1252; la
  # a cirilica, el espacio duro y la raya, en Windows-1251, una marca
  # samaritana. El texto puede estar bien escrito o roto: la celda se declara,
  # con la reparacion entera como propuesta, y el espacio duro queda.
  r <- .ftfy_reparar_uno(paste0(cafe_roto, u(0x1F600, 0xC5), duro))
  expect_identical(r$estado, "reparado_parcialmente")
  expect_identical(r$texto, paste0(cafe, u(0x1F600, 0xC5), duro))
  moskva <- paste0(" ", u(0x41C, 0x43E, 0x441, 0x43A, 0x432, 0x430), duro, u(0x2014), " capital")
  r <- .ftfy_reparar_uno(paste0(cafe_roto, moskva))
  expect_identical(r$estado, "reparado_parcialmente")
  expect_identical(r$texto, paste0(cafe, moskva))
})

test_that("la lectura cuenta salvo que no pueda ser texto, sin mirar a los vecinos", {
  # Marcas, digitos, monedas, letras de cualquier alfabeto, controles y
  # codigos que una version vieja de Unicode da por sin asignar pueden ser
  # texto; los no caracteres, no.
  expect_identical(
    .ftfy_puede_ser_texto(c(0x360L, 0x817L, 0x1817L, 0x66DL, 0x301L, 0x660L, 0x20BDL,
                            0x160L, 0x420L, 0x80L, 0x85L, 0x9FL, 0x378L, 0x1F6DCL, 0x1C89L,
                            0xFDD0L, 0xFDEFL, 0xFFFEL, 0xFFFFL, 0x1FFFEL, 0x10FFFFL)),
    c(rep(TRUE, 15L), rep(FALSE, 6L))
  )
  cps <- utf8ToInt(paste0("x ", u(0x412, 0x2026), " y ", u(0x139), duro, "KOLA ",
                          u(0x43F, 0x457, 0x455), " z ", u(0x41D), duro, "w"))
  # Las secuencias de todas las tablas solo traen las que pueden ser texto;
  # para partir una corrida en piezas, todas.
  todas <- .ftfy_secuencias_utf8(cps, verosimiles = FALSE)
  texto <- .ftfy_secuencias_utf8(cps)
  pe <- which(cps == 0x43FL)
  expect_true(pe %in% todas$inicio)
  expect_false(pe %in% texto$inicio)
  expect_true(which(cps == 0x412L) %in% texto$inicio)
  expect_true(which(cps == 0x139L) %in% texto$inicio)
  expect_true(max(which(cps == 0x41DL)) %in% texto$inicio)
})

test_that("una corrida larga sin anclas no decide por su largo", {
  # La primera letra griega rota detras de un espacio duro queda sin
  # decodificar. Detras de dos letras rotas se veia; detras de ciento treinta,
  # la corrida era demasiado larga para alinearla y la celda salia `reparado`.
  e_roto <- roto(u(0xE9))
  griego <- u(0x395, 0x3BB, 0x3BB, 0x3AC, 0x3B4, 0x3B1)
  cola <- paste0(duro, u(0x39E, 0x2022),
                 roto(u(0x3BB, 0x3BB, 0x3AC, 0x3B4, 0x3B1), "sloppy-windows-1253"))
  for (k in c(2L, 127L, 130L, 200L)) {
    r <- .ftfy_reparar_uno(paste0(strrep(e_roto, k), cola))
    expect_identical(r$estado, "reparado_parcialmente", label = k)
  }
  # Lo que se repara entero sigue saliendo `reparado`, tambien detras de una
  # corrida larga.
  r <- .ftfy_reparar_uno(paste0(strrep(e_roto, 200L), " ",
                                roto(griego, "sloppy-windows-1253")))
  expect_identical(r$estado, "reparado")
  expect_identical(r$texto, paste0(strrep(u(0xE9), 200L), " ", griego))
  r <- .ftfy_reparar_uno(paste0(strrep(e_roto, 200L), duro, "x"))
  expect_identical(r$estado, "reparado")
})
