# Un `BIGINT UNSIGNED` desde 2^63 no entra en un entero de 64 bits con signo.
# RMariaDB lo da vuelta -`18446744073709551615` llega `-1`- y 2^63 justo llega
# ausente. La verdad es lo que guarda la tabla, escrita con sus cifras.
.bss_grandes <- c("18446744073709551615", "9223372036854775808", "9223372036854775807")

.bss_crear <- function(con, tabla, grande = .bss_grandes[[1L]]) {
  DBI::dbExecute(con, paste0(
    "CREATE TABLE ", tabla, " (id INT PRIMARY KEY, u BIGINT UNSIGNED, ",
    "todas BIGINT UNSIGNED, chica BIGINT UNSIGNED, s BIGINT, b BIT(64))"
  ))
  u <- rep(c(grande, .bss_grandes[[2L]], "5"), c(12L, 5L, 3L))
  DBI::dbExecute(con, paste0(
    "INSERT INTO ", tabla, " VALUES ", paste0(
      "(", 1:20, ", ", u, ", ",
      rep(c("18446744073709551615", "18446744073709551613"), c(11L, 9L)),
      ", ", rep(c(7, 8), 10L), ", -1, ", u, ")", collapse = ", "
    )
  ))
  u
}

.bss_probar <- function(motor) {
  .mlo_con_tablas(motor, c("lupa_bss", "lupa_bss2"), function(con) {
    u <- .bss_crear(con, "lupa_bss")
    vias <- list(
      tabla = list(), moda = list(metricas = "moda"), bloques = list(bloque_filas = 7L),
      spool = list(universo = "muestra_motor", muestra_motor = 1000),
      muestra = list(muestra = 10L, clave = "id")
    )
    for (via in names(vias)) {
      r <- .mlo_callar(do.call(perfilar_dbi, c(
        list(con, "lupa_bss", fecha = "2026-01-15"), vias[[via]]
      )))
      partes <- list(resumen = r$resumen_tabla$columnas, muestra = r$perfil_muestra$columnas)
      for (parte in names(partes)) {
        z <- partes[[parte]]
        fila <- function(columna) z[z$columna == columna, , drop = FALSE]
        for (columna in c("u", "todas", "b")) {
          f <- fila(columna)
          etiqueta <- paste(motor, via, parte, columna)
          # La moda es una celda de la tabla, o no se publica.
          expect_true(f$moda %in% c(.bss_grandes[1:2], "18446744073709551613", NA),
                      label = etiqueta)
          # Ninguna magnitud da la vuelta, y nadie inventa un faltante.
          for (campo in c("minimo", "maximo", "media", "mediana")) {
            expect_true(is.na(f[[campo]]) || f[[campo]] > 0, label = paste(etiqueta, campo))
          }
          expect_true(f$n_negativos %in% c(0, NA), label = etiqueta)
          expect_true(f$n_faltantes %in% c(0, NA), label = etiqueta)
          expect_true(f$n_distintos %in% c(1:3, NA), label = etiqueta)
        }
        chica <- fila("chica")
        if (via != "moda" || parte == "muestra") {
          expect_equal(c(chica$minimo, chica$maximo, chica$n_distintos), c(7, 8, 2),
                       label = paste(motor, via, parte))
        }
      }
      if (via == "tabla") {
        z <- partes$resumen
        expect_identical(z$moda[match(c("u", "todas", "b"), z$columna)],
                         rep("18446744073709551615", 3L), label = motor)
      }
      expect_true(r$resumen_tabla$meta$corroboracion_bloques$divergencias %in% c(0, NA),
                  label = paste(motor, via))
    }
    # Un sin signo enorme no es el negativo con que el controlador lo confunde.
    otra <- .bss_crear(con, "lupa_bss2", grande = .bss_grandes[[3L]])
    for (podar in c(FALSE, TRUE)) {
      z <- .mlo_callar(relaciones_coleccion(
        coleccion(con, data.frame(esquema = NA, tabla = c("lupa_bss", "lupa_bss2"),
                                  tipo = "tabla")),
        pares = data.frame(tabla_1 = "lupa_bss", tabla_2 = "lupa_bss2"),
        umbral_cobertura = 0, podar = podar
      ))$relaciones
      par <- function(a, b) z[z$columna_tabla1 == a & z$columna_tabla2 == b, , drop = FALSE]
      expect_equal(max(par("u", "s")$n_valores_comunes, 0), 0, label = motor)
      # Donde se comparan, se cuentan por sus cifras: 2^63 y 5, en ocho filas.
      if (nrow(par("u", "u"))) {
        expect_equal(par("u", "u")$n_valores_comunes, length(intersect(u, otra)),
                     label = motor)
        expect_equal(par("u", "u")$cobertura_tabla1_en_tabla2, mean(u %in% otra),
                     label = motor)
      }
    }
    nucleo <- metricas_nucleo()
    m <- modelo(
      instanciar(especializar(nucleo$NoNulo, "presente"), "lupa_bss", "u"),
      instanciar(especializar(nucleo$ReglaIntegridadIntraEntidad, "mayor",
                              regla = ~ u > 10), "lupa_bss", c("id", "u"))
    )
    for (estrategia in c("no_medible", "bloques")) {
      medido <- .mlo_callar(medir_dbi(m, con, estrategia_no_sql = estrategia))
      esperado <- c(NoNulo = 1, ReglaIntegridadIntraEntidad = 17 / 20)
      expect_equal(medido$resultado, unname(esperado[medido$metrica]),
                   label = paste(motor, estrategia))
    }
  })
}
