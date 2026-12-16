# Con `bloque_filas`, cada bloque pedia una recoleccion de memoria completa, que cuesta lo
# mismo con diez filas que con cien mil: en bloques chicos era casi todo el tiempo. Ahora
# la pide la cantidad de bytes leidos, y las cifras son las mismas.
testthat::skip_on_cran()
skip_if_not_installed("RSQLite")

.cpb_perfil <- function(con, filas) {
  r <- .mlo_callar(perfilar_dbi(
    con, "t", bloque_filas = filas, bloque_muestra = "solo_agregados",
    fecha = "2026-01-15"
  ))$resumen_tabla
  list(columnas = r$columnas, sql = r$sql[c("columna", "metrica", "estado", "motivo")],
       eventos = r$meta$eventos, rss = r$meta$bytes$rss_maximo)
}

test_that("la recoleccion la pide lo leido, no cada bloque, y no cambia las cifras", {
  .mlo_con_tablas("sqlite", "t", function(con) {
    i <- 1:300
    DBI::dbWriteTable(con, "t", data.frame(
      id = i, real = i / 7, entero = i %% 5L, texto = paste0("c", i %% 12L),
      vacia = NA_character_
    ))
    ahora <- .cpb_perfil(con, 30L)
    de_bloque <- ahora$eventos$fase == "bloque"
    expect_identical(max(ahora$eventos$bloque_id), 10L)
    expect_false(any(ahora$eventos$gc[de_bloque]))
    expect_true(all(ahora$eventos$gc[!de_bloque]))
    # El tope en cero es lo que se hacia antes: en todos los bloques.
    testthat::local_mocked_bindings(
      .BYTES_ENTRE_RECOLECCIONES_BLOQUES = 0, .package = "lupa"
    )
    siempre <- .cpb_perfil(con, 30L)
    expect_true(all(siempre$eventos$gc))
    expect_identical(ahora$columnas, siempre$columnas)
    expect_identical(ahora$sql, siempre$sql)
    distintas <- c("gc", "lectura_proceso", "corrida_id", "evento_id")
    expect_identical(ahora$eventos[setdiff(names(ahora$eventos), distintas)],
                     siempre$eventos[setdiff(names(siempre$eventos), distintas)])
    if (is.finite(ahora$rss)) {
      expect_identical(ahora$rss, max(ahora$eventos$lectura_proceso))
    }
  })
})

test_that("los eventos del vigilante son la misma tabla, con o sin eventos", {
  vigilante <- .iniciar_vigilante("prueba", tope_bytes = 1)
  campos <- c(
    "corrida_id", "fase", "familia", "bloque_id", "bytes_retenidos", "bytes_resultado",
    "gc", "lectura_proceso", "factor_pico", "memoria_max_intervalo", "sonda_proceso",
    "residentes_lsh", "evento_id", "tipo_evento", "motivo"
  )
  sin_eventos <- .eventos_vigilante(vigilante)
  expect_identical(dim(sin_eventos), c(0L, 15L))
  expect_named(sin_eventos, campos)
  acumulador <- .iniciar_acumulador("x", "numeric", familia = "cuantitativos")
  for (bloque in 1:3) .registrar_barrera_vigilante(
    vigilante, "bloque", "cuantitativos", bloque, acumulador, recolectado = bloque == 2L
  )
  eventos <- .eventos_vigilante(vigilante)
  expect_named(eventos, campos)
  expect_identical(eventos$evento_id, paste0("prueba-", 1:3))
  expect_identical(eventos$bloque_id, 1:3)
  expect_identical(eventos$gc, c(FALSE, TRUE, FALSE))
  expect_identical(vapply(sin_eventos, typeof, ""), vapply(eventos, typeof, ""))
})
