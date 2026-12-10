# Reparacion de texto: una celda cuyos bytes tienen otra lectura de texto no
# sale `reparado`. Las entradas se arman con `intToUtf8()`: el archivo es ASCII.

testthat::skip_on_cran()

.armado_u <- function(...) intToUtf8(c(...))

# Planifica una columna con la celda rota y una sana, y comprueba la promesa
# publica: la reparacion queda como propuesta y no se aplica sola.
.armado_parcial <- function(roto) {
  datos <- data.frame(t = c(roto, "ok"), stringsAsFactors = FALSE)
  perfil <- suppressWarnings(perfilar(datos, fecha = "2026-01-15", muestra = Inf))
  plan <- suppressWarnings(planificar_limpieza(perfil, datos))
  i <- which(plan$estrategia == "reparar_codificacion")
  expect_length(i, 1L)
  expect_identical(as.character(plan$estado_reparacion[[i]]),
                   "reparado_parcialmente")
  expect_false(plan$aplicar[[i]])
  expect_true(isTRUE(plan$parametros[[i]]$aplicar_parciales))

  # Por omision no se toca la celda.
  aplicado <- suppressWarnings(aplicar(plan, datos))
  expect_identical(aplicado$datos$t, datos$t)

  # Pedida la propuesta, se aplica y el estado sigue declarando la duda.
  plan$parametros[[i]]$aplicar_parciales <- TRUE
  plan$aplicar[[i]] <- TRUE
  aplicado <- suppressWarnings(aplicar(plan, datos))
  registro <- aplicado$registro[
    aplicado$registro$estrategia == "reparar_codificacion", , drop = FALSE
  ]
  expect_identical(as.character(registro$estado_reparacion),
                   "reparado_parcialmente")
  expect_false(identical(aplicado$datos$t[[1L]], datos$t[[1L]]))
}

# Planifica una columna con celdas rotas y sanas, y comprueba que la
# reparacion es unica: se aplica por omision y deja el texto esperado.
.armado_repara <- function(rotos, verdades) {
  datos <- data.frame(t = c(rotos, "ok"), stringsAsFactors = FALSE)
  perfil <- suppressWarnings(perfilar(datos, fecha = "2026-01-15", muestra = Inf))
  plan <- suppressWarnings(planificar_limpieza(perfil, datos))
  i <- which(plan$estrategia == "reparar_codificacion")
  expect_length(i, 1L)
  expect_identical(as.character(plan$estado_reparacion[[i]]), "reparado")
  expect_true(plan$aplicar[[i]])

  aplicado <- suppressWarnings(aplicar(plan, datos))
  expect_identical(aplicado$datos$t[seq_along(rotos)], verdades)
  expect_identical(aplicado$datos$t[[length(rotos) + 1L]], "ok")
}

test_that("una segunda pasada no sostiene el reparado si consume letras bien formadas", {
  # `caf` + e acentuada + espacio duro + ligadura OE: la segunda pasada arma un
  # ideograma con los bytes ya reparados.
  roto <- .armado_u(0x63, 0x61, 0x66, 0xC3, 0xA9, 0xC2, 0xA0, 0xC5, 0x2019,
                    0x20, 0x64, 0x61, 0x74, 0x6F)
  .armado_parcial(roto)
})

test_that("un C1 con otra evidencia de C1 como dato deja dos lecturas", {
  # `S` + A con anillo y NEL + espacio + U+0096: el NEL es a la vez la
  # continuacion de la letra lituana y un control, y el U+0096 prueba que la
  # celda trae controles como dato.
  roto <- .armado_u(0x53, 0xC5, 0x85, 0x20, 0x96)
  .armado_parcial(roto)
})

test_that("partir por unidad no acusa lo que la celda entera no acusa", {
  # Un par sustituto de un emoji en CESU-8: al partir la corrida, cada pieza se
  # acusaba sola y la celda salia `reparado` con un texto falso.
  roto <- .armado_u(0x63, 0x61, 0x66, 0xC3, 0xA9, 0xED, 0xA0, 0xBD, 0xED,
                    0xB4, 0x17D, 0xC3, 0xA1, 0xC3, 0xA5, 0x31, 0x30, 0x30)
  .armado_parcial(roto)
})

test_that("la tabla dudosa mira la escritura fuera de la corrida de mojibake", {
  # MacRoman de `media ` + mas-menos + sigma: la sigma sale de una corrida que
  # trae letras latinas de la tabla, y el mas-menos sigue en la salida. No hay
  # una escritura legitima que desaparezca.
  roto <- .armado_u(0x6D, 0x65, 0x64, 0x69, 0x61, 0x20, 0xAC, 0xB1, 0x153,
                    0xC9)
  verdad <- .armado_u(0x6D, 0x65, 0x64, 0x69, 0x61, 0x20, 0xB1, 0x3C3)
  .armado_repara(roto, verdad)
})

test_that("el contexto del arrastre no entra en la corrida vecina", {
  # `F` + E con circunflejo + `T` + e acentuada en Windows-1252: el segundo
  # byte de la E, filtrado por una letra ASCII, marcaba como rota la corrida
  # vecina y la celda quedaba sin reparar.
  roto <- .armado_u(0x46, 0xC3, 0x160, 0x54, 0xC3, 0xA9)
  verdad <- .armado_u(0x46, 0xCA, 0x54, 0xE9)
  .armado_repara(roto, verdad)
})

test_that("el texto comun de una sola tabla se sigue reparando", {
  # Una pasada de latin-1 o Windows-1252 de texto comun y de letras de otras
  # escrituras: la reparacion tiene que ser unica y aplicarse por omision.
  verdades <- c(
    .armado_u(0xC5, 0x6E, 0x67, 0x73, 0x74, 0x72, 0xF6, 0x6D),
    .armado_u(0x105, 0x17E, 0x75, 0x6F, 0x6C, 0x61, 0x73),
    .armado_u(0x43, 0x61, 0x66, 0xE9, 0x2122, 0x20, 0x64, 0x65, 0x20,
              0x43, 0x6F, 0x6C, 0x6F, 0x6D, 0x62, 0x69, 0x61),
    .armado_u(0x645, 0x62D, 0x645, 0x62F)
  )
  rotos <- c(
    .armado_u(0xC3, 0x85, 0x6E, 0x67, 0x73, 0x74, 0x72, 0xC3, 0xB6, 0x6D),
    .armado_u(0xC4, 0x2026, 0xC5, 0xBE, 0x75, 0x6F, 0x6C, 0x61, 0x73),
    .armado_u(0x43, 0x61, 0x66, 0xC3, 0xA9, 0xE2, 0x201E, 0xA2, 0x20,
              0x64, 0x65, 0x20, 0x43, 0x6F, 0x6C, 0x6F, 0x6D, 0x62,
              0x69, 0x61),
    .armado_u(0xD9, 0x85, 0xD8, 0xAD, 0xD9, 0x85, 0xD8, 0xAF)
  )
  .armado_repara(rotos, verdades)
})

test_that("MacRoman como tabla del paso no vuelve unico lo que no lo es", {
  # `a` + enie de MacRoman + espacio duro + enie y o: la enie bien escrita
  # tambien forma una unidad en la tabla del paso.
  roto <- .armado_u(0x61, 0x221A, 0xB1, 0xA0, 0xF1, 0x6F)
  .armado_parcial(roto)
})

test_that("una secuencia de cuatro bytes con F4 no vuelve unico el tramo", {
  # `caf` + mojibake de e + F4 con tres euros: el tramo entero decodifica a un
  # caracter del plano 16 que la celda no trae en ningun otro lado.
  roto <- .armado_u(0x63, 0x61, 0x66, 0xC3, 0xA9, 0xF4, 0x20AC, 0x20AC,
                    0x20AC)
  .armado_parcial(roto)
})

test_that("el mojibake comun de una tabla web se repara entero", {
  # Cirilico en Windows-1251 y en KOI8-R, griego en Windows-1253, una frase
  # sueca con raya, puntos suspensivos con espacio duro y signo de numero,
  # checo con comillas en Windows-1250, polaco roto dos veces en ISO-8859-2 y
  # una letra griega pegada a un signo en texto latino: en todas, el detector
  # acusa solo algunas letras de la corrida y la lectura entera es la unica.
  verdades <- c(
    .armado_u(0x41F, 0x440, 0x438, 0x432, 0x435, 0x442),
    .armado_u(0x421, 0x447, 0x451, 0x442, 0x20, 0x401, 0x43B, 0x43A, 0x430),
    .armado_u(0x39A, 0x3B1, 0x3BB, 0x3B7, 0x3BC, 0x3AD, 0x3C1, 0x3B1),
    .armado_u(0x52, 0x65, 0x73, 0x61, 0x20, 0x66, 0x72, 0xE5, 0x6E, 0x20,
              0x4C, 0x75, 0x6C, 0x65, 0xE5, 0x3A, 0x20, 0x4C, 0x55, 0x4C,
              0x45, 0xC5, 0x2014, 0x66, 0x69, 0x6E),
    .armado_u(0x63, 0x61, 0x66, 0xE9, 0x2026, 0xA0, 0x2116, 0x20, 0x35),
    .armado_u(0x201E, 0x42, 0x52, 0x4E, 0x11A, 0x201C),
    .armado_u(0x41A, 0x430, 0x437, 0x430, 0x43D, 0x44C),
    .armado_u(0x5A, 0x61, 0x17C, 0xF3, 0x142, 0x107, 0x20, 0x67, 0x119, 0x15B,
              0x6C, 0x105),
    .armado_u(0xBD, 0x3C0, 0x20, 0x72, 0x61, 0x64)
  )
  rotos <- c(
    .armado_u(0x420, 0x45F, 0x421, 0x402, 0x420, 0x451, 0x420, 0x406, 0x420,
              0xB5, 0x421, 0x201A),
    .armado_u(0x420, 0x40E, 0x421, 0x2021, 0x421, 0x2018, 0x421, 0x201A, 0x20,
              0x420, 0x403, 0x420, 0xBB, 0x420, 0x454, 0x420, 0xB0),
    .armado_u(0x39E, 0x9A, 0x39E, 0xB1, 0x39E, 0xBB, 0x39E, 0xB7, 0x39E,
              0x38C, 0x39E, 0xAD, 0x39F, 0x81, 0x39E, 0xB1),
    .armado_u(0x52, 0x65, 0x73, 0x61, 0x20, 0x66, 0x72, 0xC3, 0xA5, 0x6E,
              0x20, 0x4C, 0x75, 0x6C, 0x65, 0xC3, 0xA5, 0x3A, 0x20, 0x4C,
              0x55, 0x4C, 0x45, 0xC3, 0x2026, 0xE2, 0x20AC, 0x201D, 0x66,
              0x69, 0x6E),
    .armado_u(0x63, 0x61, 0x66, 0xC3, 0xA9, 0xE2, 0x20AC, 0xA6, 0xC2, 0xA0,
              0xE2, 0x201E, 0x2013, 0x20, 0x35),
    .armado_u(0xE2, 0x20AC, 0x17E, 0x42, 0x52, 0x4E, 0xC4, 0x161, 0xE2,
              0x20AC, 0x15B),
    .armado_u(0x43F, 0xA0, 0x43F, 0x255F, 0x43F, 0x2565, 0x43F, 0x255F,
              0x43F, 0x256B, 0x44F, 0x2584),
    .armado_u(0x5A, 0x61, 0xC4, 0x161, 0x139, 0x15F, 0xC4, 0x82, 0x139, 0x82,
              0xC4, 0x161, 0xC2, 0x82, 0x102, 0x84, 0xC2, 0x87, 0x20, 0x67,
              0x102, 0x84, 0xC2, 0x99, 0xC4, 0x161, 0xC2, 0x9B, 0x6C, 0x102,
              0x84, 0xC2, 0x85),
    .armado_u(0xC2, 0xBD, 0xCF, 0x20AC, 0x20, 0x72, 0x61, 0x64)
  )
  for (k in seq_along(rotos)) {
    r <- .ftfy_reparar_uno(rotos[[k]])
    expect_identical(r$estado, "reparado", info = as.character(k))
    expect_identical(r$texto, verdades[[k]], info = as.character(k))
  }
  .armado_repara(rotos, verdades)
})

test_that("un texto legitimo pegado al mojibake no sube a reparado", {
  # `caf` + e rota + un multiplicador y un euro legitimos, que leidos como
  # bytes son un signo hebreo.
  .armado_parcial(.armado_u(0x63, 0x61, 0x66, 0xC3, 0xA9, 0x20, 0x32, 0xD7,
                            0x20AC, 0x31, 0x30))
  # Un nombre de calle lituano cortado con puntos suspensivos junto a una
  # palabra rota en Windows-1257: la E con punto y los puntos son un signo.
  .armado_parcial(.armado_u(0x50, 0x49, 0x4C, 0x49, 0x45, 0x53, 0x20, 0x47,
                            0x41, 0x54, 0x56, 0x116, 0x2026, 0x20, 0x52, 0xC4,
                            0xAB, 0x67, 0x61))
  # La preposicion cirilica con espacio duro junto a una palabra rota dos
  # veces: la primera pasada la lee como espacio duro solo.
  .armado_parcial(.armado_u(0x4D, 0x41, 0x412, 0xA0, 0x20, 0x420, 0x40E,
                            0x432, 0x402, 0xA6, 0x420, 0xA0, 0x421, 0x2022,
                            0x420, 0x40E, 0x420, 0x201A, 0x420, 0xA0, 0x421,
                            0x2022, 0x420, 0x40E, 0x432, 0x201A, 0xAC, 0x420,
                            0xA0, 0x421, 0x2022))
})

test_that("lo que el camino acusado aparta en cualquier pasada se prueba", {
  # `cafe` roto dos veces, espacio duro y un multiplicador con espacio duro
  # roto una vez: el camino acusado aparta en la segunda pasada, y antes eso
  # contaba como prueba y la celda salia con una letra hebrea.
  # El espacio duro suelto lo toca otra accion del plan: se mira el motor y la
  # accion de reparacion.
  roto <- .armado_u(0x63, 0x61, 0x66, 0xC3, 0x192, 0xC2, 0xA9, 0xA0, 0xC3,
                    0x2014, 0xC2, 0xA0)
  expect_identical(.ftfy_reparar_uno(roto)$estado, "reparado_parcialmente")
  datos <- data.frame(t = c(roto, "ok"), stringsAsFactors = FALSE)
  perfil <- suppressWarnings(perfilar(datos, fecha = "2026-01-15",
                                      muestra = Inf))
  plan <- suppressWarnings(planificar_limpieza(perfil, datos))
  i <- which(plan$estrategia == "reparar_codificacion")
  expect_length(i, 1L)
  expect_identical(as.character(plan$estado_reparacion[[i]]),
                   "reparado_parcialmente")
  expect_false(plan$aplicar[[i]])
  # Una raya rota dos veces, un espacio duro y una e acentuada, unos puntos y
  # una comilla rotos una vez: la segunda pasada armaba un ideograma.
  .armado_parcial(.armado_u(0x48, 0x6F, 0x6C, 0x61, 0x20, 0xC3, 0xA2, 0xE2,
                            0x201A, 0xAC, 0xE2, 0x20AC, 0x9D, 0xC2, 0xA0, 0xC3,
                            0xA9, 0xE2, 0x20AC, 0xA6, 0xE2, 0x20AC, 0x9D, 0x20,
                            0x66, 0x69, 0x6E))
  # Un texto lituano roto dos veces junto a una C con acento, unos puntos, una
  # E con punto y una comilla legitimos, separados por un espacio comun: que
  # la segunda pasada vuelva a consumir su lectura no prueba que sean mojibake.
  .armado_parcial(.armado_u(0x52, 0x106, 0x201E, 0x100, 0xAB, 0x67, 0x61,
                            0x20, 0x106, 0x2026, 0x116, 0x203A))
})

test_that("una celda que mezcla pasadas se repara", {
  # Una palabra rota una vez y otra dos; una palabra sueca entre comillas
  # angulares rota dos veces; cirilico roto dos veces en KOI8-R; un grado y una
  # a con acento grave en Windows-1257; una pi mayuscula detras de una raya
  # en un texto latino; dos katakana iguales detras de una raya.
  verdades <- c(
    .armado_u(0x63, 0x61, 0x66, 0xE9, 0x20, 0x6E, 0x69, 0xF1, 0x6F),
    .armado_u(0xAB, 0x70, 0xE5, 0x73, 0x6B, 0x65, 0xBB),
    .armado_u(0x41F, 0x440, 0x438, 0x432, 0x435, 0x442),
    .armado_u(0x35, 0x30, 0xB0, 0xE0),
    .armado_u(0x63, 0x61, 0x66, 0xE9, 0x2014, 0x3A0),
    .armado_u(0x2014, 0x30AB, 0x30AB)
  )
  rotos <- c(
    .armado_u(0x63, 0x61, 0x66, 0xC3, 0xA9, 0x20, 0x6E, 0x69, 0xC3, 0x192,
              0xC2, 0xB1, 0x6F),
    .armado_u(0xC3, 0x201A, 0xC2, 0xAB, 0x70, 0xC3, 0x192, 0xC2, 0xA5, 0x73,
              0x6B, 0x65, 0xC3, 0x201A, 0xC2, 0xBB),
    .armado_u(0x43F, 0xA9, 0x446, 0x2565, 0x44F, 0x2590, 0x411, 0x25A0,
              0x2500, 0x43F, 0xA9, 0x411, 0x2219, 0x2555, 0x43F, 0xA9, 0x411,
              0x2219, 0x2551, 0x43F, 0xA9, 0x411, 0x2219, 0x451, 0x44F,
              0x2590, 0x411, 0x25A0, 0x2584),
    .armado_u(0x35, 0x30, 0x100, 0xB0, 0x106, 0xA0),
    .armado_u(0x63, 0x61, 0x66, 0xC3, 0xA9, 0xE2, 0x20AC, 0x201D, 0xCE, 0xA0),
    .armado_u(0xE2, 0x20AC, 0x201D, 0xE3, 0x201A, 0xAB, 0xE3, 0x201A, 0xAB)
  )
  for (k in seq_along(rotos)) {
    r <- .ftfy_reparar_uno(rotos[[k]])
    expect_identical(r$estado, "reparado", info = as.character(k))
    expect_identical(r$texto, verdades[[k]], info = as.character(k))
  }
  .armado_repara(rotos, verdades)
})

test_that("lo que los dos caminos leen distinto no sube a reparado", {
  # Una comilla rota dos veces y una cita legitima rota una vez, junto a una
  # raya y otra cita: la celda entera armaba un ideograma.
  .armado_parcial(.armado_u(0xC3, 0xA2, 0xE2, 0x201A, 0xAC, 0xC5, 0x201C,
                            0xC2, 0xAB, 0xC3, 0xA9, 0xE2, 0x20AC, 0xA6, 0xE2,
                            0x20AC, 0x9D, 0x20, 0xC3, 0xA2, 0xE2, 0x201A, 0xAC,
                            0xE2, 0x20AC, 0x9D, 0xC3, 0xA9, 0xE2, 0x20AC, 0xA6,
                            0xE2, 0x20AC, 0x9D))
  # La misma cita junto a `cafe` roto dos veces con una eszet y un espacio
  # duro legitimos: salia una letra NKo.
  .armado_parcial(.armado_u(0xC3, 0xA2, 0xE2, 0x201A, 0xAC, 0xC5, 0x201C,
                            0xC2, 0xAB, 0xC3, 0xA9, 0xE2, 0x20AC, 0xA6, 0xE2,
                            0x20AC, 0x9D, 0x20, 0x63, 0x61, 0x66, 0xC3, 0x192,
                            0xC2, 0xA9, 0xC3, 0x178, 0xC2, 0xA0))
  # Una u con circunflejo, una p y una E acentuada con un euro, rotas dos veces
  # en MacRoman: la segunda pasada armaba una letra del latin extendido B.
  .armado_parcial(.armado_u(0x221A, 0xC9, 0xAC, 0xAA, 0x70, 0x221A, 0xE2,
                            0x201A, 0xC7, 0xA8))
})

test_that("ninguna regla que baja el estado pierde texto comun roto", {
  # Una tilde suelta con espacio duro rota dos veces en Windows-1257, dos
  # signos arabes sueltos en un texto latino, un multiplicador con guion
  # blando en Windows-1250 junto a una palabra rota una vez, y `cafe` roto dos
  # veces en MacRoman.
  verdades <- c(
    .armado_u(0x76, 0x6F, 0x69, 0x6C, 0xE0, 0xA0, 0x2DC),
    .armado_u(0x64, 0x61, 0x74, 0x6F, 0x20, 0x610, 0x615, 0x20, 0x66, 0x69,
              0x6E, 0x61, 0x6C),
    .armado_u(0x63, 0x61, 0x66, 0xE9, 0x20, 0xD7, 0xAD),
    .armado_u(0x63, 0x61, 0x66, 0xE9)
  )
  rotos <- c(
    .armado_u(0x76, 0x6F, 0x69, 0x6C, 0xC4, 0x2020, 0x100, 0xA0, 0xC4,
              0x20AC, 0x100, 0xA0, 0xC4, 0x2013, 0x100, 0x9C),
    .armado_u(0x64, 0x61, 0x74, 0x6F, 0x20, 0xD8, 0x90, 0xD8, 0x2022, 0x20,
              0x66, 0x69, 0x6E, 0x61, 0x6C),
    .armado_u(0x63, 0x61, 0x66, 0x102, 0xA9, 0x20, 0xC4, 0x201A, 0xE2,
              0x20AC, 0x201D, 0x102, 0x201A, 0xC2, 0xAD),
    .armado_u(0x63, 0x61, 0x66, 0x201A, 0xE0, 0xF6, 0xAC, 0xA9)
  )
  for (k in seq_along(rotos)) {
    r <- .ftfy_reparar_uno(rotos[[k]])
    expect_identical(r$estado, "reparado", info = as.character(k))
    expect_identical(r$texto, verdades[[k]], info = as.character(k))
  }
  .armado_repara(rotos, verdades)
})
