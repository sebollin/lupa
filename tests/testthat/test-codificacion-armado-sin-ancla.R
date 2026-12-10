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
