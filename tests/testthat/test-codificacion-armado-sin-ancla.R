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

test_that("un caracter que solo existe en la segunda pasada no sostiene el reparado", {
  # `caf` + e acentuada + espacio duro + ligadura OE: la segunda pasada arma un
  # ideograma con los bytes ya reparados.
  roto <- .armado_u(0x63, 0x61, 0x66, 0xC3, 0xA9, 0xC2, 0xA0, 0xC5, 0x2019,
                    0x20, 0x64, 0x61, 0x74, 0x6F)
  .armado_parcial(roto)
})

test_that("MacRoman como tabla del paso no vuelve unico lo que no lo es", {
  # `a` + enie de MacRoman + espacio duro + enie y o: la enie bien escrita
  # tambien forma una unidad en la tabla del paso.
  roto <- .armado_u(0x61, 0x221A, 0xB1, 0xA0, 0xF1, 0x6F)
  .armado_parcial(roto)
})

test_that("un NEL que continua una secuencia UTF-8 valida deja dos lecturas", {
  # `caf` + mojibake de e + espacio + A con anillo y NEL: los dos caracteres
  # tambien son la letra lituana con cedilla.
  roto <- .armado_u(0x63, 0x61, 0x66, 0xC3, 0xA9, 0x20, 0xC5, 0x85)
  .armado_parcial(roto)
})

test_that("una secuencia de cuatro bytes con F4 no vuelve unico el tramo", {
  # `caf` + mojibake de e + F4 con tres euros: el tramo entero decodifica a un
  # caracter del plano 16 que la celda no trae en ningun otro lado.
  roto <- .armado_u(0x63, 0x61, 0x66, 0xC3, 0xA9, 0xF4, 0x20AC, 0x20AC,
                    0x20AC)
  .armado_parcial(roto)
})
