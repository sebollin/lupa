# Una celda sale `reparado` solo si la reparacion es unica: ninguna otra lectura
# de los mismos bytes que el motor ya considera da otro texto. Con dos lecturas
# el texto queda como propuesta y la celda sale `reparado_parcialmente`; el
# plan no la aplica sola. Lo que se reparaba con una sola lectura sigue
# saliendo `reparado`.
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
estado <- function(x) .ftfy_reparar_uno(x)$estado

test_that("una pasada mas sobre la salida es otra lectura", {
  skip_on_cran()
  # La OE y la I con circunflejo rotas dos veces: tras la primera pasada queda
  # una A con anillo y una comilla (o una A con tilde y una Z con caron) que el
  # detector no acusa, y que Windows-1252 todavia lee como la letra.
  palabras <- list(u(0x152, 0x75, 0x76, 0x72, 0x65), u(0x152, 0x64, 0x69, 0x70, 0x65),
                   u(0x152, 0x55, 0x56, 0x52, 0x45), u(0x43, 0x152, 0x55, 0x52),
                   u(0xCE, 0x6C, 0x65), u(0xCE, 0x4C, 0x45))
  for (p in palabras) {
    r <- .ftfy_reparar_uno(roto(roto(p)))
    expect_identical(r$estado, "reparado_parcialmente")
    # La propuesta es la de siempre; solo cambia el estado.
    expect_identical(r$texto, roto(p))
  }
  # Los mismos bytes bien escritos, sin mojibake al lado, no se tocan.
  expect_identical(estado(paste0("LULE", u(0xC5, 0x2019), "ll be there")), "no_parece_roto")
  expect_identical(estado(paste0("P", u(0xC5, 0x2019), "ET")), "no_parece_roto")
  expect_identical(estado(paste0("IRM", u(0xC3, 0x17D))), "no_parece_roto")
  # La doble codificacion corriente sigue reparada.
  for (p in list(paste0("Jos", u(0xE9), " Mu", u(0xF1), "oz"), paste0("v", u(0x153), "u"),
                 paste0("L", u(0x2019), u(0x152), "uvre de Moli", u(0xE8), "re"),
                 paste0("informa", u(0xE7, 0xE3), "o"))) {
    r <- .ftfy_reparar_uno(roto(roto(p)))
    expect_identical(r$texto, p)
    expect_identical(r$estado, "reparado")
  }
})

test_that("otra tabla que lee la misma corrida es otra lectura", {
  skip_on_cran()
  # La `a`, la `c` y la `e` lituanas rotas en Windows-1257: la dieresis suelta
  # es otro byte en Windows-1252, que se prueba antes y lee una I con tilde.
  lt <- u(0x105, 0x10D, 0x119)
  for (celda in list(roto(lt, "sloppy-windows-1257"),
                     paste0(cafe_roto, " ", roto(lt, "sloppy-windows-1257")))) {
    r <- .ftfy_reparar_uno(celda)
    expect_identical(r$estado, "reparado_parcialmente")
  }
  # Rota en Windows-1252 no tiene otra lectura.
  r <- .ftfy_reparar_uno(paste0(cafe_roto, " ", roto(lt)))
  expect_identical(r$texto, paste0(cafe, " ", lt))
  expect_identical(r$estado, "reparado")
  # Una L con acento agudo y un espacio comun son, en Windows-1250, la S con
  # caron rota con el espacio duro vuelto comun.
  for (celda in list(paste0(cafe_roto, " ", u(0x139), " KOLA"),
                     paste0(cafe_roto, " ", u(0x139), " KOLA ", u(0x1F600)),
                     paste0(strrep(roto(u(0xE9)), 130L), duro, u(0x139), " KOLA"))) {
    expect_identical(estado(celda), "reparado_parcialmente")
  }
})

test_that("un C1 suelto junto al mojibake tiene dos lecturas", {
  skip_on_cran()
  e_roto <- roto(u(0xE9))
  for (celda in list(paste0("x", u(0x82), e_roto), paste0("x", u(0x93), e_roto),
                     paste0(cafe_roto, u(0x85), "precio"),
                     paste0(cafe_roto, " ", u(0x97), "dato"),
                     paste0(cafe_roto, u(0x97, 0xC5, 0x92)))) {
    expect_identical(estado(celda), "reparado_parcialmente")
  }
  # Una corrida larga, un C1 y una letra china rota: la otra lectura armaba
  # otra letra con la ultima letra reparada.
  for (punto in c(0x6282, 0x63A3, 0x63B9)) {
    celda <- paste0(strrep(e_roto, 250L), u(0x97), roto(u(punto)))
    expect_identical(estado(celda), "reparado_parcialmente")
    # Con la raya rota en vez del C1 la lectura es una sola.
    celda <- paste0(strrep(e_roto, 250L), roto(u(0x2014, punto)))
    r <- .ftfy_reparar_uno(celda)
    expect_identical(r$texto, paste0(strrep(u(0xE9), 250L), u(0x2014, punto)))
    expect_identical(r$estado, "reparado")
  }
  # Si los C1 son lo unico que hay que arreglar, no hay otra reparacion.
  for (caso in list(c(paste0("Hola ", u(0x93), "mundo", u(0x94)), paste0("Hola ", u(0x201C), "mundo", u(0x201D))),
                    c(paste0("l", u(0x92), "homme"), paste0("l", u(0x2019), "homme")),
                    c(paste0(u(0x85), "precio"), paste0(u(0x2026), "precio")))) {
    r <- .ftfy_reparar_uno(caso[[1L]])
    expect_identical(r$texto, caso[[2L]])
    expect_identical(r$estado, "reparado")
  }
  # Un C1 que es la continuacion de una letra rota no esta suelto.
  for (caso in list(c(paste0("ESPA", u(0xC3, 0x91), "A"), paste0("ESPA", u(0xD1), "A")),
                    c(paste0(u(0xC5, 0x92), "uvre"), paste0(u(0x152), "uvre")))) {
    r <- .ftfy_reparar_uno(caso[[1L]])
    expect_identical(r$texto, caso[[2L]])
    expect_identical(r$estado, "reparado")
  }
})

test_that("lo que la reparacion por subcadenas no toco no queda en una celda reparada", {
  skip_on_cran()
  # Una A con anillo y un guion blando detras de una minuscula (la u con breve,
  # que solo acusa una extension) y la S con caron de Windows-1250: la
  # reparacion por subcadenas no los decodifica y la regla base ya no los acusa.
  celda <- paste0(cafe_roto, " x", u(0xC5), blando, u(0x139), duro)
  expect_identical(estado(celda), "reparado_parcialmente")
})

test_that("el plan no aplica sola una reparacion con dos lecturas", {
  skip_on_cran()
  celdas <- c(paste0("x", u(0x82), roto(u(0xE9))),
              roto(roto(u(0x152, 0x75, 0x76, 0x72, 0x65))),
              paste0(cafe_roto, " ", roto(u(0x105, 0x10D, 0x119), "sloppy-windows-1257")),
              cafe_roto)
  datos <- data.frame(t = celdas, stringsAsFactors = FALSE)
  perfil <- perfilar(datos, fecha = as.POSIXct("2026-01-15 12:00:00", tz = "UTC"))
  plan <- suppressWarnings(planificar_limpieza(perfil, datos))
  salida <- suppressWarnings(aplicar(plan, datos))
  # Las tres con dos lecturas quedan con sus bytes; la que tiene una sola se
  # repara.
  expect_identical(salida$datos$t[1:3], celdas[1:3])
  expect_identical(salida$datos$t[[4L]], cafe)
})

test_that("un signo o una letra de otro alfabeto tambien son otra lectura", {
  skip_on_cran()
  # Signos rotos dos veces en Windows-1250, Windows-1253 o ISO-8859-2: tras la
  # primera pasada quedan como letras que el detector no acusa, y la lectura
  # verdadera es el signo.
  for (tabla in c("sloppy-windows-1250", "sloppy-windows-1253", "iso-8859-2")) {
    for (p in list(paste0(u(0xBF), "italiano?"), paste0(u(0xAB), "caf", u(0xE9, 0xBB)),
                   paste0(u(0xA1), "italiano!"))) {
      r <- .ftfy_reparar_uno(roto(roto(p, tabla), tabla))
      expect_false(identical(r$estado, "reparado") && !identical(r$texto, p))
    }
  }
  r <- .ftfy_reparar_uno(roto(roto(paste0(u(0xBF), "italiano?"), "sloppy-windows-1250"),
                              "sloppy-windows-1250"))
  expect_identical(r$estado, "reparado_parcialmente")
  # Un nombre hebreo roto en ISO-8859-2 entre palabras latinas: Windows-1252
  # lo lee como puntos sin asignar.
  for (frase in list(c("el nombre ", " quedo"), c("dijo ", " ayer"), c("", ""))) {
    celda <- paste0(frase[[1L]], roto(u(0x5E9, 0x5E9), "iso-8859-2"), frase[[2L]])
    r <- .ftfy_reparar_uno(celda)
    expect_identical(r$estado, "reparado_parcialmente")
  }
  # Lo comun de una tabla web no se declara: una vocal acentuada, un espacio
  # duro y una raya, un euro o un signo de apertura no son una letra china.
  for (resto in list(u(0x2014), u(0x20AC), paste0(u(0xA1), "ojo!"))) {
    p <- paste0(cafe, duro, resto, " dato")
    for (celda in list(roto(p), roto(roto(p)))) {
      r <- .ftfy_reparar_uno(celda)
      expect_identical(r$texto, p)
      expect_identical(r$estado, "reparado")
    }
  }
})

test_that("un signo atado a otro sistema no es otra lectura de una celda latina", {
  skip_on_cran()
  # Una vocal acentuada, un espacio duro y un signo forman una secuencia de tres
  # bytes: los cuatro puntos mongoles (U+1805) con unos puntos suspensivos, el
  # birga mongol (U+1800) con un euro. Unicode los da como escritura comun, pero
  # con extension mongola; en una celda latina no son otra lectura.
  for (vocal in c(0xE1, 0xE0)) {
    for (signo in list(u(0x2026), u(0x20AC), u(0xA1), "?", "!", u(0xBF))) {
      p <- paste0("est", u(vocal), duro, signo, " dato")
      for (celda in list(roto(p), roto(p, "latin-1"), roto(roto(p)))) {
        r <- .ftfy_reparar_uno(celda)
        expect_identical(r$texto, p)
        expect_identical(r$estado, "reparado")
      }
    }
  }
  # Las tablas salen de la base de datos de Unicode.
  expect_identical(.ftfy_escritura_de(c(0x41L, 0x5D0L, 0xBFL, 0x301L, 0x378L)),
                   c("Latn", "Hebr", "Zyyy", "Zinh", "Zzzz"))
  expect_true("Mong" %in% .ftfy_extensiones_de(0x1805L)[[1L]])
  expect_identical(.ftfy_extensiones_de(0xBFL)[[1L]], "Zyyy")
})
