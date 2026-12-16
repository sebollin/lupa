# Dos cifras que `bloque_filas` daba distinto del resumen sin bloques:
# `n_valores_excluidos_resumen` solo aparecia con centinelas declarados -y lo mismo en
# la muestra del motor-, y con `metricas = "moda"` sola una columna sin repetidos
# publicaba como moda el primer valor.
testthat::skip_on_cran()
skip_if_not_installed("RSQLite")

.bem_perfil <- function(con, ...) suppressWarnings(suppressMessages(
  perfilar_dbi(con, "t", fecha = "2026-01-15", ...)
))$resumen_tabla

test_that("los excluidos de las magnitudes se publican por todas las vias", {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(
    id = 1:6, x = c(1, Inf, 999, -Inf, 5, NA), entero = c(1:5, NA),
    texto = c("a", "b", "c", "d", "e", "f"), vacia = NA_real_
  ))
  for (declaradas in list(list(), list(sentinelas_numericos = 999),
                          list(columnas_opcionales = "entero"))) {
    info <- names(declaradas)
    esperado <- do.call(.bem_perfil, c(list(con), declaradas))$columnas
    expect_equal(esperado$n_valores_excluidos_resumen[2L],
                 if (is.null(declaradas$sentinelas_numericos)) 2 else 3, info = info)
    r <- do.call(.bem_perfil, c(list(con, bloque_filas = 2L), declaradas))$columnas
    expect_equal(r$n_valores_excluidos_resumen, esperado$n_valores_excluidos_resumen,
                 info = info)
    motor <- do.call(.bem_perfil, c(
      list(con, universo = "muestra_motor", muestra_motor = 100), declaradas
    ))$columnas
    # En la muestra del motor los cuenta `perfilar()`, que en un texto da cero.
    expect_equal(motor$n_valores_excluidos_resumen[1:3],
                 esperado$n_valores_excluidos_resumen[1:3], info = info)
  }
  # Sin magnitudes pedidas no hay cuenta, pero la columna esta.
  r <- .bem_perfil(con, bloque_filas = 2L, metricas = "validos")$columnas
  expect_true(all(is.na(r$n_valores_excluidos_resumen)))
})

test_that("por bloques no hay moda si nada se repite, aunque no se pidan los validos", {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(
    id = 1:4, repite = c("a", "b", "b", "c"), una = c(NA, NA, 7, NA)
  ))
  for (metricas in list("moda", c("validos", "moda"))) {
    sin <- .bem_perfil(con, metricas = metricas)
    con_bloques <- .bem_perfil(con, metricas = metricas, bloque_filas = 2L)
    for (r in list(sin, con_bloques)) {
      expect_identical(r$columnas$moda[1:2], c(NA, "b"))
      expect_equal(as.numeric(r$columnas$frecuencia_moda), c(1, 2, 1))
      estado <- r$sql$estado[r$sql$metrica == "moda"]
      expect_identical(estado[1:2], c("no_aplica", "calculado"))
    }
    expect_identical(con_bloques$columnas$moda, sin$columnas$moda)
  }
})
