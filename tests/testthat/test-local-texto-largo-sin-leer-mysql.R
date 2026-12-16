# Los textos que el motor manda sin contenido, en MySQL y MariaDB: lo mismo que
# `test-texto-largo-sin-leer.R` prueba en los demas.
testthat::skip_on_cran()

.tlm_probar <- function(motor) {
  .mlo_con_tablas(motor, "lupa_tsl", function(con) {
    largo <- strrep("palabra larga ", 900)
    DBI::dbExecute(con, "CREATE TABLE lupa_tsl (id INT, v MEDIUMTEXT)")
    valores <- c(rep(largo, 6), paste0(largo, 1:6), rep("alta", 5))
    for (i in seq_along(valores)) {
      DBI::dbExecute(con, sprintf("INSERT INTO lupa_tsl VALUES (%d, '%s')", i,
                                  valores[[i]]))
    }
    memoria <- .mlo_callar(perfilar(
      data.frame(id = seq_along(valores), v = valores), fecha = "2026-01-15"
    ))$columnas[2L, ]
    for (opciones in list(list(), list(bloque_filas = 5L), list(
      universo = "muestra_motor", muestra_motor = length(valores)
    ))) {
      p <- .mlo_callar(do.call(perfilar_dbi, c(
        list(con, "lupa_tsl", fecha = "2026-01-15"), opciones
      )))
      k <- p$perfil_muestra$columnas[2L, ]
      for (campo in c("tipo_inferido", "n_distintos", "frecuencia_moda",
                      "longitud_minima", "longitud_maxima", "longitud_media")) {
        expect_equal(k[[campo]], memoria[[campo]], label = paste(motor, campo))
      }
      expect_true(is.na(k$moda))
      expect_true("texto_largo_no_evaluado" %in%
                    p$perfil_muestra$cobertura_diagnosticos$diagnostico)
      expect_false("divergencia" %in% p$resumen_tabla$cobertura$estado)
    }
  })
}

test_that("un texto largo se publica por lo que mide, en MySQL", {
  .tlm_probar("mysql")
})

test_that("un texto largo se publica por lo que mide, en MariaDB", {
  .tlm_probar("mariadb")
})
