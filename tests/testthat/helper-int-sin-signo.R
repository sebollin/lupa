# Un entero de 32 bits sin signo que el controlador da vuelta: la tabla, y lo que
# cada via tiene que publicar de ella.
.iss_valores <- c(3232235777, 3232235777, 3232235777, 2147483648, 4294967295, 3232235778)

.iss_crear <- function(con, tabla, tipos, temporal = FALSE) {
  DBI::dbExecute(con, paste0(
    "CREATE ", if (temporal) "TEMPORARY ", "TABLE ", tabla,
    " (id INT PRIMARY KEY, n INT, ",
    paste0("u", seq_along(tipos), " ", tipos, collapse = ", "), ")"
  ))
  DBI::dbExecute(con, paste0("INSERT INTO ", tabla, " VALUES ", paste0(
    "(", seq_along(.iss_valores), ", ", c(-1062731519, 1, 2, 3, 4, 5), ", ",
    vapply(sprintf("%.0f", .iss_valores), function(v) {
      paste(rep(v, length(tipos)), collapse = ", ")
    }, character(1L)), ")", collapse = ", "
  )))
}

.iss_comprobar <- function(con, tabla, tipos, vias, motor) {
  x <- .iss_valores
  for (via in names(vias)) {
    r <- .mlo_callar(do.call(perfilar_dbi, c(
      list(con, tabla, fecha = "2026-01-15"), vias[[via]]
    )))
    partes <- list(resumen = r$resumen_tabla$columnas, muestra = r$perfil_muestra$columnas)
    for (parte in names(partes)) for (i in seq_along(tipos)) {
      z <- partes[[parte]]
      f <- z[z$columna == paste0("u", i), , drop = FALSE]
      info <- paste(motor, tabla, via, parte, tipos[[i]])
      expect_equal(
        c(f$minimo, f$maximo, f$media, f$mediana, f$desvio),
        c(min(x), max(x), mean(x), stats::median(x), stats::sd(x)), info = info
      )
      expect_equal(c(f$n_faltantes, f$n_distintos, f$frecuencia_moda), c(0, 4, 3),
                   info = info)
      expect_equal(as.numeric(f$moda), x[[1L]], info = info)
    }
    expect_true(r$resumen_tabla$meta$corroboracion_bloques$divergencias %in% c(0, NA),
                label = paste(motor, via))
  }
}

.iss_probar <- function(motor, tipos) {
  .mlo_con_tablas(motor, c("lupa_iss", "lupa_iss2"), function(con) {
    .iss_crear(con, "lupa_iss", tipos)
    .iss_comprobar(con, "lupa_iss", tipos, list(
      tabla = list(), bloques = list(bloque_filas = 4L),
      spool = list(universo = "muestra_motor", muestra_motor = 1000)
    ), motor)
    # Las relaciones comparan los valores guardados: `n` guarda el negativo con que
    # el controlador los confundia.
    DBI::dbExecute(con, "CREATE TABLE lupa_iss2 (id INT PRIMARY KEY, g BIGINT, n INT)")
    DBI::dbExecute(con, paste0("INSERT INTO lupa_iss2 VALUES ", paste0(
      "(", 1:4, ", ", sprintf("%.0f", unique(.iss_valores)), ", ",
      c(-1062731519, -1, -1062731518, 7), ")", collapse = ", "
    )))
    z <- .mlo_callar(relaciones_coleccion(
      coleccion(con, data.frame(esquema = NA, tabla = c("lupa_iss", "lupa_iss2"),
                                tipo = "tabla")),
      pares = data.frame(tabla_1 = "lupa_iss", tabla_2 = "lupa_iss2"),
      umbral_cobertura = 0, podar = FALSE
    ))$relaciones
    par <- function(b) z[z$columna_tabla1 == "u1" & z$columna_tabla2 == b, , drop = FALSE]
    expect_equal(par("g")$n_valores_comunes, 4, info = motor)
    expect_equal(max(par("n")$n_valores_comunes, 0), 0, info = motor)
    # `medir_dbi()`, en el motor y trayendo los valores.
    nucleo <- metricas_nucleo()
    m <- modelo(
      instanciar(especializar(nucleo$NoNulo, "presente"), "lupa_iss", "u1"),
      instanciar(especializar(nucleo$ReglaIntegridadIntraEntidad, "mayor",
                              regla = ~ u1 >= 2147483648), "lupa_iss", c("id", "u1"))
    )
    for (estrategia in c("no_medible", "bloques")) {
      medido <- .mlo_callar(medir_dbi(m, con, estrategia_no_sql = estrategia))
      # La regla que el motor no traduce se mide por bloques.
      expect_true(nrow(medido) >= if (estrategia == "bloques") 2L else 1L)
      expect_equal(unique(medido$resultado), 1, info = paste(motor, estrategia))
    }
  })
}
