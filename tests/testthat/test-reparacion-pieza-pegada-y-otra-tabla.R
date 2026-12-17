# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

# Una corrida de caracteres no ASCII puede juntar mojibake y texto bien escrito
# pegados por algo que no es parte de ninguna secuencia: un espacio duro o un
# guion blando agregados despues, un signo, un emoji. Que haya mojibake al lado
# no es evidencia sobre el resto. Y una celda puede mezclar mojibake de dos
# tablas: lo que la tabla de la reparacion no lee sigue roto. En los dos casos
# la celda no sale `reparado`, y las acciones de invisibles no rompen lo que
# quedo sin reparar.
u <- function(...) intToUtf8(c(...))
duro <- u(0xA0)
blando <- u(0xAD)
# Los bytes UTF-8 de un texto leidos con una tabla de un byte.
roto <- function(x, tabla = "sloppy-windows-1252") {
  t <- .ftfy_tablas_bytes[[tabla]]
  b <- as.integer(charToRaw(enc2utf8(x)))
  alto <- b >= 0x80L
  b[alto] <- t[b[alto] - 0x7FL]
  intToUtf8(b)
}
cafe <- paste0("caf", u(0xE9))
cafe_roto <- roto(cafe)
# Ninguna celda sale `reparado` con un texto distinto del esperado.
no_publica_mal <- function(celda, verdad) {
  r <- .ftfy_reparar_uno(celda)
  expect_false(identical(r$estado, "reparado") && !identical(r$texto, verdad),
               label = paste(utf8ToInt(celda), collapse = " "))
}

test_that("una letra pegada al mojibake por un separador no cambia callada", {
  # Texto bien escrito cuyos bytes tambien forman UTF-8: dos, tres y cuatro
  # bytes, y una E aguda con una Z con caron.
  piezas <- list(
    paste0(u(0xC5), duro, "gen"),
    paste0(u(0xC5), blando, "SE"),
    paste0(u(0xC4), duro, "x"),
    u(0xE9, 0x2026, 0x201D),
    u(0xF0, 0xA0, 0xA0, 0xA0),
    u(0xCD, 0x2026),
    u(0xC9, 0x17D)
  )
  separadores <- list(duro, blando, u(0xB0), u(0x2026), u(0x2014),
                      u(0x1F600), u(0x1D11E))
  for (pieza in piezas) {
    for (s in separadores) {
      no_publica_mal(paste0(cafe_roto, s, pieza), paste0(cafe, s, pieza))
      no_publica_mal(paste0(pieza, s, cafe_roto), paste0(pieza, s, cafe))
    }
  }
  # Los casos con que se encontro: la A con anillo queda.
  r <- .ftfy_reparar_uno(paste0(cafe_roto, duro, u(0xC5), duro))
  expect_identical(r$estado, "reparado_parcialmente")
  r <- .ftfy_reparar_uno(paste0("50", roto(u(0xB0)), duro, u(0xC5), duro))
  expect_identical(r$estado, "reparado_parcialmente")
})

test_that("con los mismos bytes, el mojibake de verdad tambien se declara", {
  # El gemelo: la pieza era una S con caron rota. Con los mismos bytes la celda
  # no puede salir `reparado` para las dos lecturas; se declara, con la
  # reparacion entera como propuesta.
  celda <- paste0(cafe_roto, duro, roto(u(0x160)), "KOLA")
  r <- .ftfy_reparar_uno(celda)
  expect_identical(r$texto, paste0(cafe, duro, u(0x160), "KOLA"))
  expect_identical(r$estado, "reparado_parcialmente")
})

test_that("una tabla que lee cualquier texto no decide por la letra de al lado", {
  # En MacRoman la letra bien escrita y su separador forman una secuencia: la
  # celda entera salia como una marca de combinacion y una letra extendida.
  for (letra in list(u(0xF1), u(0xE9), u(0xFC), u(0xF8), paste0(u(0xB0), "C"))) {
    for (s in list(duro, u(0x2026), u(0x2014))) {
      no_publica_mal(paste0(cafe_roto, s, letra), paste0(cafe, s, letra))
    }
  }
})

test_that("el contexto del detector no entra en la corrida de al lado", {
  # El control C1 del final de unas comillas rotas, un espacio, y una A con
  # anillo con su guion blando bien escrita.
  comillas <- roto(u(0x201C, 0x68, 0x6F, 0x6C, 0x61, 0x201D))
  celda <- paste0(comillas, " ", u(0xC5), blando, "SE")
  no_publica_mal(celda, paste0(u(0x201C), "hola", u(0x201D), " ", u(0xC5), blando, "SE"))
})

test_that("una celda con mojibake de dos tablas no sale `reparado`", {
  # latin-1 o Windows-1252 junto a Windows-1250, 1251, 1253 o 1257, con o sin
  # emoji, separados por un espacio o por un espacio duro.
  otras <- list(
    c("sloppy-windows-1250", paste0(u(0x160), "KOLA")),
    c("sloppy-windows-1250", paste0("anka", u(0x16D))),
    c("sloppy-windows-1251", u(0x440, 0x443, 0x441)),
    c("sloppy-windows-1253", u(0x395, 0x3BB, 0x3BB, 0x3AC, 0x3B4, 0x3B1)),
    c("sloppy-windows-1257", paste0("Lietuv", u(0x105)))
  )
  for (o in otras) {
    for (s in list(" ", duro)) {
      for (cola in list("", paste0(" ", u(0x1F600)))) {
        celda <- paste0(cafe_roto, s, roto(o[[2L]], o[[1L]]), cola)
        r <- .ftfy_reparar_uno(celda)
        if (identical(r$estado, "reparado")) {
          expect_identical(r$texto, paste0(cafe, s, o[[2L]], cola),
                           label = paste(utf8ToInt(celda), collapse = " "))
        } else {
          succeed()
        }
      }
    }
  }
  r <- .ftfy_reparar_uno(paste0(cafe_roto, " ", roto(u(0x160), "sloppy-windows-1250"),
                                "KOLA"))
  expect_identical(r$estado, "reparado_parcialmente")
})

test_that("las acciones de invisibles no rompen la secuencia que quedo sin reparar", {
  regional <- paste0(cafe_roto, " ", roto(u(0x160), "sloppy-windows-1250"), "KOLA")
  datos <- data.frame(
    t = c(regional, paste("Jos", cafe_roto), paste0("a", duro, "b"), "ok"),
    stringsAsFactors = FALSE
  )
  perfil <- perfilar(datos, fecha = "2026-01-15", muestra = Inf)
  plan <- planificar_limpieza(perfil, datos)
  r <- suppressWarnings(aplicar(plan, datos))
  # La L aguda y el espacio duro que son una S con caron en Windows-1250
  # siguen juntos: la celda conserva sus bytes y se puede reparar despues.
  expect_true(grepl(u(0x139, 0xA0), r$datos$t[[1L]], fixed = TRUE))
  # Lo demas de la columna se limpia como siempre.
  expect_identical(r$datos$t[[2L]], paste("Jos", cafe))
  expect_identical(r$datos$t[[3L]], "a b")
})

test_that("lo que se reparaba entero sigue saliendo `reparado`", {
  casos <- list(
    cafe,
    paste0("Jos", u(0xE9), " N", u(0xFA, 0xF1), "ez"),
    paste0(cafe, " ", u(0xF1), "and", u(0xFA)),
    paste0(cafe, duro, "con leche"),
    u(0x41F, 0x440, 0x438, 0x432, 0x435, 0x442),
    paste0(u(0x201C), "hola", u(0x201D), " ", u(0x2014), " 10 ", u(0x20AC))
  )
  for (verdad in casos) {
    r <- .ftfy_reparar_uno(roto(verdad))
    expect_identical(r[c("texto", "estado")], list(texto = verdad, estado = "reparado"),
                     label = paste(utf8ToInt(verdad), collapse = " "))
  }
  # Texto bien escrito con espacios duros y signos no se toca.
  for (bien in list(paste0("50", duro, u(0xB0), "C"), paste0("S", u(0xED, 0x2026), " ",
                                                          u(0xBF), "qu", u(0xE9), "?"))) {
    expect_identical(.ftfy_reparar_uno(bien)$estado, "no_parece_roto")
  }
})
