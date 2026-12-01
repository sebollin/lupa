# Las cuentas del motor deben tomar la misma decision que el perfil en R.

testthat::test_that("la cuenta del motor coincide con la cuenta en memoria", {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("DBI")
  testthat::skip_if_not_installed("RSQLite")
  testthat::skip_if_not_installed("duckdb")

  casos <- list(
    data.frame(x = c(-1500:1500, rep(c(-999, -99, -9, 999), each = 100))),
    data.frame(v = c(1:1000, rep(999, 3), 0.5)),
    data.frame(v = c(1:1000, rep(999, 9), rep(500, 9)))
  )
  esperados <- c(404, 4, 10)

  comparar <- function(motor) {
    con <- if (motor == "sqlite") {
      DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    } else {
      DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), ":memory:")
    }
    on.exit(DBI::dbDisconnect(con, shutdown = motor == "duckdb"), add = TRUE)

    for (i in seq_along(casos)) {
      datos <- casos[[i]]
      DBI::dbWriteTable(con, "lupa_ausencia_numeracion", datos, overwrite = TRUE)
      leida <- DBI::dbReadTable(con, "lupa_ausencia_numeracion")
      memoria <- suppressWarnings(perfilar(
        leida, proteger_datos_personales = FALSE,
        analizar_dependencias = FALSE
      ))
      columna <- names(datos)[[1L]]
      esperado <- memoria$columnas$n_faltantes_disfrazados[
        memoria$columnas$columna == columna
      ]
      motor_datos <- suppressWarnings(perfilar_dbi(
        con, "lupa_ausencia_numeracion", muestra = 1000000L,
        proteger_datos_personales = FALSE,
        analizar_dependencias = FALSE
      ))
      obtenido <- motor_datos$resumen_tabla$columnas$n_faltantes_disfrazados[
        motor_datos$resumen_tabla$columnas$columna == columna
      ]
      testthat::expect_equal(obtenido, esperado, info = paste(motor, i))
      testthat::expect_equal(obtenido, esperados[[i]], info = paste(motor, i))
      DBI::dbRemoveTable(con, "lupa_ausencia_numeracion")
    }
  }
  for (motor in c("sqlite", "duckdb")) comparar(motor)
})
