testthat::skip_on_cran()

testthat::test_that("una columna solo con ausencias no cuenta signos", {
  datos <- data.frame(
    texto = rep("-999", 6L),
    texto_cadena = rep("-1", 6L),
    stringsAsFactors = FALSE
  )
  perfil <- perfilar(
    datos, sentinelas_numericos = -999, cadenas_ausencia = "-1",
    analizar_dependencias = FALSE
  )
  filas <- perfil$columnas[match(names(datos), perfil$columnas$columna), ,
                           drop = FALSE]
  testthat::expect_true(all(is.na(filas$n_ceros)))
  testthat::expect_true(all(is.na(filas$n_negativos)))

  testthat::skip_if_not_installed("bit64")
  i64 <- data.frame(x = bit64::as.integer64(rep(-999, 6L)))
  perfil_i64 <- perfilar(
    i64, sentinelas_numericos = -999, analizar_dependencias = FALSE
  )
  fila_i64 <- perfil_i64$columnas[1L, , drop = FALSE]
  testthat::expect_true(is.na(fila_i64$n_ceros))
  testthat::expect_true(is.na(fila_i64$n_negativos))
})

testthat::test_that("el orden del plan sale del universo perfilado", {
  datos <- data.frame(
    g = c("no", "no", "no", rep("si", 43L)),
    v = c("n/a", "s/d", "sin dato", as.character(1:40), "sin dato", "s/d", "n/a"),
    stringsAsFactors = FALSE
  )
  perfil <- suppressWarnings(perfilar(
    datos, aplicabilidad = list(v = ~ g == "si"),
    cadenas_ausencia = "sin dato", analizar_dependencias = FALSE
  ))
  plan <- suppressWarnings(planificar_limpieza(perfil, datos))
  accion <- plan[plan$estrategia == "convertir_ausencias_textuales", ,
                 drop = FALSE]
  testthat::expect_length(accion$parametros, 1L)
  testthat::expect_identical(
    accion$parametros[[1L]]$valores,
    c("sin dato", "s/d", "n/a")
  )

  perfil_parcial <- suppressWarnings(perfilar(
    datos[4:46, "v", drop = FALSE], cadenas_ausencia = "sin dato",
    analizar_dependencias = FALSE
  ))
  plan_parcial <- suppressWarnings(planificar_limpieza(
    perfil_parcial, datos[, "v", drop = FALSE]
  ))
  accion_parcial <- plan_parcial[
    plan_parcial$estrategia == "convertir_ausencias_textuales", , drop = FALSE
  ]
  testthat::expect_length(accion_parcial$parametros, 1L)
  testthat::expect_identical(
    accion_parcial$parametros[[1L]]$valores,
    c("sin dato", "s/d", "n/a")
  )
})

testthat::test_that("el resumen SQL y la muestra comparten signos ausentes", {
  testthat::skip_if_not_installed("DBI")
  testthat::skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(
    ent = rep(-999L, 6L), dbl = rep(-999, 6L),
    txt = rep("-999", 6L), stringsAsFactors = FALSE
  ))
  perfil <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", sentinelas_numericos = -999,
    analizar_dependencias = FALSE
  )))
  sql <- perfil$resumen_tabla$columnas
  muestra <- perfil$perfil_muestra$columnas
  testthat::expect_true(all(is.na(sql$n_ceros)))
  testthat::expect_true(all(is.na(sql$n_negativos)))
  testthat::expect_true(all(is.na(muestra$n_ceros)))
  testthat::expect_true(all(is.na(muestra$n_negativos)))
})
