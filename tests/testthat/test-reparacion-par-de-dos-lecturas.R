# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

# Una celda con mojibake puede tener, al lado, texto bien escrito que leido
# como bytes tambien forma UTF-8 valido, y con los mismos bytes el texto solo
# no dice cual de las dos lecturas vale. La celda se repara entera, como
# siempre, y el estado dice si esa reparacion toco algo de lo que no hay
# evidencia: `reparado` solo si decodificar la celda entera no cambio nada que
# el detector no acuse, no quedo ninguna secuencia sin decodificar y el
# detector no acusa nada en la salida. Si no, `reparado_parcialmente`: el plan
# no la aplica sola y el texto queda como propuesta.
u <- function(...) intToUtf8(c(...))
motor <- function(x) .ftfy_reparar_uno(x)[c("texto", "estado")]
sale <- function(texto, estado) list(texto = texto, estado = estado)
# UTF-8 leido como Windows-1252: los bytes 80 a 9F que la tabla define.
cp1252 <- c(
  0x20AC, 0x81, 0x201A, 0x192, 0x201E, 0x2026, 0x2020, 0x2021, 0x2C6, 0x2030,
  0x160, 0x2039, 0x152, 0x8D, 0x17D, 0x8F, 0x90, 0x2018, 0x2019, 0x201C,
  0x201D, 0x2022, 0x2013, 0x2014, 0x2DC, 0x2122, 0x161, 0x203A, 0x153, 0x9D,
  0x17E, 0x178
)
roto <- function(x) {
  bytes <- as.integer(charToRaw(enc2utf8(x)))
  altos <- bytes >= 0x80L & bytes <= 0x9FL
  bytes[altos] <- cp1252[bytes[altos] - 0x7FL]
  intToUtf8(bytes)
}
duro <- u(0xA0)
cafe <- paste0("caf", u(0xE9))
cafe_roto <- roto(cafe)

test_that("lo que el detector acusa entero sale `reparado`", {
  expect_identical(motor(cafe_roto), sale(cafe, "reparado"))
  nombre <- paste0("Jos", u(0xE9), " N", u(0xFA, 0xF1), "ez")
  expect_identical(motor(roto(nombre)), sale(nombre, "reparado"))
  shalom <- u(0x5E9, 0x5DC, 0x5D5, 0x5DD)
  expect_identical(motor(roto(shalom)), sale(shalom, "reparado"))
  expect_identical(motor(roto(roto(cafe))), sale(cafe, "reparado"))
  # Sin mojibake, la celda no se toca.
  paseo <- paste0("P", u(0xC5), duro, "TUR")
  expect_identical(motor(paseo), sale(paseo, "no_parece_roto"))
})

test_that("una reparacion que cambia lo que el detector no acusa no sale `reparado`", {
  # Texto bien escrito junto a mojibake: decodificar la celda entera cambia una
  # letra, o pega dos palabras. La celda se declara, por cualquier camino.
  casos <- list(
    paste0("SN", u(0xC5), duro, " i Lofoten"),      # A con anillo y espacio duro
    paste0("G", u(0xC5), " P", u(0xC5), " SKI"),    # ... y espacio comun
    paste0("SM", u(0xC5, 0x2026), " OCH"),          # ... y puntos suspensivos
    paste0("SN", u(0xD8), duro),                    # O con barra: letra arabe
    paste0("T", u(0xC9, 0x17D)),                    # E aguda y Z con caron
    paste0("IRM", u(0xC3), " DA MA", u(0xC7, 0xC3)),
    paste0("caf", u(0xE9, 0x2026, 0x201D)),         # tres bytes
    paste0("DA", u(0x11E), " MI")                   # otra tabla: Windows-1254
  )
  for (legitimo in casos) {
    for (celda in c(paste(legitimo, cafe_roto), paste0(legitimo, "-", cafe_roto),
                    paste(cafe_roto, legitimo))) {
      expect_identical(motor(celda)$estado, "reparado_parcialmente",
                       info = paste(utf8ToInt(celda), collapse = " "))
    }
  }
})

test_that("con los mismos bytes, el mojibake de verdad se declara con su reparacion como propuesta", {
  # No se pierde ninguna reparacion: el texto es el de siempre.
  casos <- list(
    paste0(u(0x160), "KOLA A ", u(0x17D), "IVOT"),
    paste0("MILO", u(0x160), " NOV", u(0xC1), "K"),
    paste0(u(0x15E), "anl", u(0x131), "urfa"),
    paste0("M", u(0xF3), "wi", u(0x119), " po polsku")
  )
  for (verdad in casos) {
    expect_identical(motor(roto(verdad)), sale(verdad, "reparado_parcialmente"),
                     info = paste(utf8ToInt(verdad), collapse = " "))
  }
  # Tambien con el espacio duro vuelto espacio comun.
  suiza <- paste0(u(0x160), "veices ba", u(0x146, 0x137), "ieri")
  expect_identical(
    motor(sub(duro, " ", roto(suiza), fixed = TRUE)),
    sale(suiza, "reparado_parcialmente")
  )
})

test_that("si queda una secuencia sin decodificar, la celda no sale `reparado`", {
  # La parte bien escrita no deja decodificar la celda entera; las subcadenas
  # reparan lo acusado y dejan el par.
  escuela <- roto(paste0(u(0x160), "KOLA A ", u(0x17D), "IVOT"))
  ciudad <- paste0(u(0x141, 0xF3), "d", u(0x17A), " | ")
  expect_identical(
    motor(paste0(ciudad, escuela)),
    sale(paste0(ciudad, u(0xC5), duro, "KOLA A ", u(0x17D), "IVOT"),
         "reparado_parcialmente")
  )
  # Una letra con un espacio duro que daria una marca queda como esta.
  sueco <- paste0("SN", u(0xD6), duro, "X")
  expect_identical(
    motor(paste(sueco, cafe_roto)),
    sale(paste(sueco, cafe), "reparado_parcialmente")
  )
  # Sin ninguna, sale `reparado`.
  expect_identical(
    motor(paste0(ciudad, cafe_roto)), sale(paste0(ciudad, cafe), "reparado")
  )
})

test_that("una celda con todos los controles se juzga igual", {
  todos <- paste0(u(1:31), " SN", u(0xD8), duro)
  expect_identical(motor(paste(todos, cafe_roto))$estado, "reparado_parcialmente")
  expect_identical(
    motor(paste(u(1:31), cafe_roto)), sale(paste(u(1:31), cafe), "reparado")
  )
})

test_that("el plan no aplica sola una celda declarada y la propuesta es la reparacion entera", {
  noruego <- paste0("SN", u(0xC5), duro, " i Lofoten")
  escuela <- paste0(u(0x160), "KOLA A ", u(0x17D), "IVOT")
  datos <- data.frame(
    x = c(paste(noruego, cafe_roto), roto(escuela), cafe_roto, "limpio"),
    stringsAsFactors = FALSE
  )
  perfil <- perfilar(datos)
  plan <- planificar_limpieza(perfil, datos)
  fila <- which(plan$estrategia == "reparar_codificacion")
  expect_length(fila, 1L)
  expect_true(plan$aplicar[[fila]])
  expect_false(isTRUE(plan$parametros[[fila]]$aplicar_parciales))

  # El plan tal como sale no toca las celdas declaradas.
  entero <- aplicar(plan, datos)$datos$x
  expect_identical(entero[1:2], datos$x[1:2])

  # Solo la accion de codificacion: repara la entera y deja las declaradas.
  plan$aplicar <- plan$estrategia == "reparar_codificacion"
  expect_identical(
    aplicar(plan, datos)$datos$x, c(datos$x[[1L]], datos$x[[2L]], cafe, "limpio")
  )
  # Con las parciales se aplica la propuesta, que es la reparacion entera:
  # acierta el texto checo y cambia la letra noruega.
  plan$parametros[[fila]]$aplicar_parciales <- TRUE
  expect_identical(
    aplicar(plan, datos)$datos$x,
    c(paste0("SN", u(0x160), " i Lofoten ", cafe), escuela, cafe, "limpio")
  )
})

test_that("comparar las dos reparaciones de un texto largo no crece de forma cuadratica", {
  skip_on_cran()
  unidad <- paste0("P", u(0xC5), duro, "TUR ", cafe_roto, " ")
  medir <- function(n) {
    texto <- paste(rep(unidad, n), collapse = "")
    system.time(.ftfy_reparar_uno(texto))[["elapsed"]]
  }
  corto <- medir(2000L)
  largo <- medir(8000L)
  skip_if(corto < 0.02, "la maquina es demasiado rapida para medir la curva")
  expect_lt(largo / corto, 10)
})
