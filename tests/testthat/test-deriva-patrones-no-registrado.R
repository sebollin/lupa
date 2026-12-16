# Un campo de la configuracion de patrones que un perfil no registra no se sabe
# si cambio: la fila lo dice `no_registrado`, nombrando el argumento, como las
# demas politicas.

test_that("un campo de patrones que un perfil no registra sale no_registrado", {
  skip_on_cran()
  d <- data.frame(codigo = rep(c("A-1", "B-22", "c-3"), 20L), v = seq_len(60L),
                  stringsAsFactors = FALSE)
  perfil <- function() suppressWarnings(suppressMessages(perfilar(
    d, fecha = as.POSIXct("2026-01-01", tz = "UTC"), nombre = "t",
    analizar_dependencias = FALSE
  )))
  a <- perfil()
  b <- perfil()
  b$meta$distinguir_mayusculas <- NULL
  r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
  fila <- r[r$aspecto == "configuracion_patrones", , drop = FALSE]
  expect_identical(nrow(fila), 1L)
  expect_identical(as.character(fila$cambio), "no_comparable")
  expect_identical(as.character(fila$severidad), "sospechoso")
  expect_identical(fila$valor_actual, "no_registrado (distinguir_mayusculas)")
  expect_match(fila$descripcion, "meta$distinguir_mayusculas", fixed = TRUE)
  a$meta$expandir <- NULL
  r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
  fila <- r[r$aspecto == "configuracion_patrones", , drop = FALSE]
  expect_identical(fila$valor_anterior, "no_registrado (expandir)")
  expect_identical(fila$valor_actual, "no_registrado (distinguir_mayusculas)")
  expect_identical(as.character(fila$severidad), "sospechoso")
  expect_false(any(r$aspecto == "patron" & !r$cambio %in% c("no_comparable", "no_evaluado")))
})
