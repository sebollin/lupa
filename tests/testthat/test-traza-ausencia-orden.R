testthat::skip_on_cran()

testthat::test_that("la traza ordena sus marcadores por bytes", {
  fechas <- format(as.Date("2024-01-01") + seq_len(300) %% 365)
  datos <- data.frame(
    fecha = c(
      rep("N/A", 2L), rep("S/D", 2L), rep("NULL", 2L),
      rep("9999-99-99", 3L), rep("0000-00-00", 3L), fechas
    ),
    stringsAsFactors = FALSE
  )
  perfil <- perfilar(
    datos, proteger_datos_personales = FALSE,
    analizar_dependencias = FALSE
  )
  fila <- perfil$hallazgos[
    perfil$hallazgos$tipo_hallazgo == "faltantes_disfrazados" &
      perfil$hallazgos$columna == "fecha", , drop = FALSE
  ]
  testthat::expect_equal(nrow(fila), 1L)
  traza <- fila$trazabilidad[[1L]]
  testthat::expect_identical(
    traza$marcadores_contados, c("n/a", "null", "s/d")
  )
  testthat::expect_identical(
    traza$centinelas_fecha_contados,
    c("0000-00-00", "9999-99-99")
  )
})
