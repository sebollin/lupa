# Lo que comparten las pruebas de `medir_dbi()` sobre un `BIT`: `medir()` sobre los
# numeros que guarda la tabla, contra la base en las dos estrategias.
.mbm_probar <- function(motor) {
  .mlo_con_tablas(motor, "lupa_mbm", function(con) {
    DBI::dbExecute(con, paste(
      "CREATE TABLE lupa_mbm (id INTEGER, b1 BIT(1), b8 BIT(8), b40 BIT(40),",
      "b64 BIT(64), f FLOAT)"
    ))
    DBI::dbExecute(con, paste(
      "INSERT INTO lupa_mbm VALUES (1, 1, 5, 5, 9223372036854775809, 1.1),",
      "(2, 0, 0, 0, 7, 2.5), (3, 1, 5, 5, 5, 1.1), (4, NULL, NULL, NULL, NULL, NULL)"
    ))
    # Lo que guarda la tabla, como numero.
    datos <- data.frame(
      id = 1:4, b1 = c(TRUE, FALSE, TRUE, NA), b8 = c(5, 0, 5, NA),
      b40 = c(5, 0, 5, NA), b64 = c(9223372036854775809, 7, 5, NA),
      f = DBI::dbReadTable(con, "lupa_mbm")$f
    )
    nucleo <- metricas_nucleo()
    cuentas <- function(x) {
      if (nrow(x)) paste0(x$numerador, "/", x$denominador) else "sin medir"
    }
    for (columna in setdiff(names(datos), "id")) {
      valor <- if (columna == "b1") TRUE else if (columna == "f") datos$f[[1L]] else 5
      metricas <- list(
        nulo = instanciar(especializar(nucleo$NoNulo, "N"), "lupa_mbm", columna),
        valores = instanciar(especializar(
          nucleo$ValoresPosiblesPorExtension, "V", valores = valor
        ), "lupa_mbm", columna),
        regla = instanciar(especializar(
          nucleo$ReglaIntegridadIntraEntidad, "R", regla = eval(substitute(
            ~ is.na(COLUMNA) | COLUMNA == VALOR,
            list(COLUMNA = as.name(columna), VALOR = valor)
          ))
        ), "lupa_mbm", c("id", columna))
      )
      for (metrica in names(metricas)) {
        info <- paste(motor, columna, metrica)
        esperada <- cuentas(.mlo_callar(medir(
          modelo(metricas[[metrica]]), list(lupa_mbm = datos),
          fecha = as.Date("2026-01-15"), detalle = "resumen"
        )))
        expect_match(esperada, "^[0-9]+/[34]$", info = info)
        for (estrategia in c("no_medible", "bloques")) {
          salida <- .mlo_callar(medir_dbi(
            modelo(metricas[[metrica]]), con, fecha = as.Date("2026-01-15"),
            estrategia_no_sql = estrategia
          ))
          if (motor == "mysql" && columna != "f" && metrica != "nulo") {
            # RMySQL lee un `BIT` como 0: se abstiene, y el motivo lo nombra.
            expect_identical(cuentas(salida), "sin medir", info = info)
            expect_match(paste(attr(salida, "cobertura_metricas")$motivo, collapse = " "),
                         "RMySQL", fixed = TRUE)
          } else if (columna == "b64" && metrica != "nulo" && estrategia == "no_medible") {
            # Un entero de 64 bits contra un doble no se compara en la base.
            expect_identical(cuentas(salida), "sin medir", info = info)
          } else {
            expect_identical(cuentas(salida), esperada, info = paste(info, estrategia))
          }
        }
      }
    }
  })
}
