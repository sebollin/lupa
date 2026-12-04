testthat::test_that("los dominios respetan la clase de la regla", {
  testthat::skip_on_cran()
  regla_numero <- .regla_ausencia(
    "edad", "numero", cadenas_ausencia = "365"
  )
  regla_numero_texto <- .regla_ausencia(
    "edad", "numero_texto", cadenas_ausencia = "365"
  )
  regla_texto <- .regla_ausencia(
    "codigo", "texto", cadenas_ausencia = "365"
  )
  testthat::expect_false(
    365 %in% .sentinelas_dominio_ausencia(regla_numero)
  )
  testthat::expect_true(
    365 %in% .sentinelas_dominio_ausencia(regla_numero_texto)
  )
  testthat::expect_true(
    365 %in% .sentinelas_dominio_ausencia(regla_texto)
  )

  datos <- data.frame(
    edad = c(rep(365, 6L), 730, 1095, 1460, 1825),
    codigo = c(rep("365", 6L), "A", "B", "C", "D"),
    stringsAsFactors = FALSE
  )
  perfil <- perfilar(
    datos, cadenas_ausencia = "365", analizar_dependencias = FALSE
  )
  fuera <- perfil$hallazgos[
    perfil$hallazgos$tipo_hallazgo == "valor_fuera_dominio" &
      perfil$hallazgos$columna == "edad", , drop = FALSE
  ]
  testthat::expect_true(any(grepl(
    "dividir por 52 o 365", fuera$evidencia, fixed = TRUE, useBytes = TRUE
  )))
})

testthat::test_that("el plan conserva el orden de una columna protegida", {
  testthat::skip_on_cran()
  datos <- data.frame(
    titular = c(
      "Juan Perez", "Maria Gomez", "Ana Lopez", "Carlos Ruiz", "Luis Diaz",
      "zeta", "alfa", "beta", "gamma", "delta", "epsilon", "theta",
      "Pedro Silva", "Laura Sosa", "Marta Vega", "Diego Cruz", "Sofia Paz"
    ),
    stringsAsFactors = FALSE
  )
  perfil <- perfilar(
    datos, columnas_personales = "titular", proteger_datos_personales = TRUE,
    cadenas_ausencia = c("zeta", "alfa", "beta", "gamma", "delta",
                         "epsilon", "theta"),
    analizar_dependencias = FALSE,
    fecha = as.POSIXct("2026-12-03 12:00:00", tz = "UTC")
  )
  plan <- planificar_limpieza(perfil)
  accion <- plan[plan$estrategia == "convertir_ausencias_textuales", ,
                 drop = FALSE]
  testthat::expect_length(accion$parametros, 1L)
  testthat::expect_identical(
    accion$parametros[[1L]]$valores,
    c("zeta", "alfa", "beta", "gamma", "delta", "epsilon", "theta")
  )
})

testthat::test_that("el plan conserva el orden de una muestra inestable", {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("DBI")
  testthat::skip_if_not_installed("RSQLite")
  datos <- data.frame(
    m7 = c("zeta", "alfa", "theta", "beta", "gamma", "delta", "epsilon",
           "dato1", "dato2"),
    stringsAsFactors = FALSE
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", datos)
  muestra <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", universo = "muestra_motor", muestra_motor = 100L,
    muestra = 100L, bloque_muestra = "con_muestra",
    cadenas_ausencia = c("zeta", "alfa", "theta", "beta", "gamma",
                         "delta", "epsilon"),
    analizar_dependencias = FALSE
  )))
  plan <- planificar_limpieza(muestra$perfil_muestra)
  traza <- muestra$perfil_muestra$hallazgos$trazabilidad[[which(
    muestra$perfil_muestra$hallazgos$tipo_hallazgo == "faltantes_disfrazados"
  )[1L]]]
  accion <- plan[plan$estrategia == "convertir_ausencias_textuales", ,
                 drop = FALSE]
  testthat::expect_length(accion$parametros, 1L)
  esperado <- attr(traza, "orden_marcadores_plan")$marcadores
  testthat::expect_identical(
    accion$parametros[[1L]]$valores,
    esperado
  )
})

testthat::test_that("una columna sin valores tras excluir deja los signos sin medir", {
  testthat::skip_on_cran()
  datos <- data.frame(
    id = rep("9007199254740993", 5L),
    stringsAsFactors = FALSE
  )
  perfil <- perfilar(
    datos, cadenas_ausencia = "9007199254740993",
    analizar_dependencias = FALSE
  )
  fila <- perfil$columnas[1L, , drop = FALSE]
  testthat::expect_identical(as.integer(fila$n_ceros), NA_integer_)
  testthat::expect_identical(as.integer(fila$n_negativos), NA_integer_)
})
