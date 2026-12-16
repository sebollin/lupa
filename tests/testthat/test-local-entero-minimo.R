# El menor entero -2^31 en 32 bits, -2^63 en 64- es el faltante de R, y el controlador lo
# entrega como tal: el perfil de la muestra, y el de la lectura por bloques y la muestra
# del motor enteros, contaban un faltante que no existe. La verdad es lo que guarda la
# tabla.
testthat::skip_on_cran()

.lem_probar <- function(motor, tipos) {
  .mlo_con_tablas(motor, c("lupa_lem", "lupa_lem2"), function(con) {
    valores <- list(c("-2147483648", "-2147483648", "NULL", "7", "8"),
                    c("-9223372036854775808", "-9223372036854775808", "NULL", "7", "8"))
    DBI::dbExecute(con, paste0("CREATE TABLE lupa_lem (id INT PRIMARY KEY, ", paste0(
      "v", seq_along(tipos), " ", tipos, collapse = ", "), ")"))
    for (i in 1:5) DBI::dbExecute(con, paste0("INSERT INTO lupa_lem VALUES (", i, ", ", paste(
      vapply(seq_along(tipos), function(k) valores[[k]][[i]], ""), collapse = ", "), ")"))
    vias <- list(
      tabla = list(), bloques = list(bloque_filas = 2L),
      spool = list(universo = "muestra_motor", muestra_motor = 1000)
    )
    for (via in names(vias)) {
      r <- .mlo_callar(do.call(perfilar_dbi, c(list(con, "lupa_lem"), vias[[via]])))
      for (parte in c("resumen_tabla", "perfil_muestra")) for (k in seq_along(tipos)) {
        z <- r[[parte]]$columnas
        f <- z[z$columna == paste0("v", k), , drop = FALSE]
        info <- paste(motor, via, parte, tipos[[k]])
        menor <- if (k == 1L) -2^31 else -2^63
        expect_equal(c(f$n_faltantes, f$frecuencia_moda), c(1, 2), info = info)
        # Un entero de 64 bits que un doble no distingue queda sin cifra.
        expect_true(f$n_distintos %in% c(3, if (k == 2L) NA), label = info)
        expect_true(f$minimo %in% c(menor, if (k == 2L) NA), label = info)
        if (k == 1L) {
          expect_equal(c(f$maximo, f$media), c(8, (2 * menor + 15) / 4), info = info)
          expect_equal(as.numeric(f$moda), menor, info = info)
        }
      }
      expect_true(r$resumen_tabla$meta$corroboracion_bloques$divergencias %in% c(0, NA),
                  label = paste(motor, via))
    }
    # Y en las relaciones y las reglas, que leen los valores por su lado.
    DBI::dbExecute(con, "CREATE TABLE lupa_lem2 (id INT PRIMARY KEY, g BIGINT, w INT)")
    DBI::dbExecute(con, paste(
      "INSERT INTO lupa_lem2 VALUES (1, -2147483648, -2147483648), (2, 7, 7), (3, 9, 9)"
    ))
    z <- .mlo_callar(relaciones_coleccion(
      coleccion(con, data.frame(esquema = NA, tabla = c("lupa_lem", "lupa_lem2"),
                                tipo = "tabla")),
      pares = data.frame(tabla_1 = "lupa_lem", tabla_2 = "lupa_lem2"),
      umbral_cobertura = 0, podar = FALSE
    ))$relaciones
    z <- z[z$columna_tabla1 == "v1" & z$columna_tabla2 == "g", , drop = FALSE]
    expect_equal(z$n_valores_comunes, 2, info = motor)
    m <- modelo(instanciar(especializar(
      metricas_nucleo()$ReglaIntegridadIntraEntidad, "bajo", regla = ~ w %% 2 == 0
    ), "lupa_lem2", c("id", "w")))
    medido <- .mlo_callar(medir_dbi(m, con, estrategia_no_sql = "bloques"))
    expect_equal(medido$resultado, 1 / 3, info = motor)
  })
}

test_that("el menor entero es un valor, en todos los motores", {
  .lem_probar("pg", c("integer", "bigint"))
  .lem_probar("mariadb", c("INT", "BIGINT"))
  .lem_probar("mssql", c("int", "bigint"))
})

test_that("tambien con RMySQL", {
  .lem_probar("mysql", "INT")
})
