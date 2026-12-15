# Un `BIT` de MySQL y MariaDB se publica por el valor que guarda, y lo mismo con
# cada controlador: `BIT(1)` es un logico y uno de mas bits, un entero.
.bit_filas <- 20L

.bit_datos <- function() {
  i <- seq_len(.bit_filas)
  datos <- data.frame(
    id = i, uno = rep(c(TRUE, TRUE, TRUE, FALSE), 5L),
    tres = as.integer(c(3, 1, 3, 0)[(i - 1L) %% 4L + 1L]),
    # 49 y 50 son los bytes de "1" y "2".
    ocho = as.integer(c(49, 50, 49, 200)[(i - 1L) %% 4L + 1L]),
    treinta = as.integer(c(513, 7, 513, 1073741823)[(i - 1L) %% 4L + 1L])
  )
  datos$uno[5L] <- NA
  datos$ocho[6L] <- NA
  datos
}

.bit_crear <- function(con, tabla) {
  datos <- .bit_datos()
  DBI::dbExecute(con, paste0(
    "CREATE TABLE ", tabla, " (id INT PRIMARY KEY, uno BIT(1), tres BIT(3), ",
    "ocho BIT(8), treinta BIT(30), todo BIT(64))"
  ))
  celda <- function(x) ifelse(is.na(x), "NULL", as.character(as.integer(x)))
  DBI::dbExecute(con, paste0(
    "INSERT INTO ", tabla, " VALUES ", paste0(
      "(", datos$id, ", ", celda(datos$uno), ", ", celda(datos$tres), ", ",
      celda(datos$ocho), ", ", celda(datos$treinta), ", ",
      rep(c("18446744073709551615", "9007199254740993"), c(15L, 5L)), ")",
      collapse = ", "
    )
  ))
  datos
}

.bit_vias <- list(
  tabla = list(), bloques = list(bloque_filas = 7L),
  spool = list(universo = "muestra_motor", muestra_motor = 1000)
)

.bit_probar <- function(motor) {
  .mlo_con_tablas(motor, c("lupa_bit", "lupa_bit2"), function(con) {
    datos <- .bit_crear(con, "lupa_bit")
    .bit_crear(con, "lupa_bit2")
    memoria <- .mlo_callar(perfilar(datos, fecha = "2026-01-15"))
    columnas <- names(datos)
    for (via in names(.bit_vias)) {
      r <- .mlo_callar(do.call(perfilar_dbi, c(
        list(con, "lupa_bit", fecha = "2026-01-15"), .bit_vias[[via]]
      )))
      muestra <- r$perfil_muestra$columnas
      muestra <- muestra[match(columnas, muestra$columna), ]
      resumen <- r$resumen_tabla$columnas
      # Lo leido en R es lo que guarda la tabla, con su tipo.
      for (campo in c("tipo_declarado", "tipo_inferido", "n_faltantes", "n_distintos",
                      "moda", "frecuencia_moda", "minimo", "maximo", "media", "mediana",
                      "desvio")) {
        expect_equal(muestra[[campo]], memoria$columnas[[campo]],
                     label = paste(motor, via, campo))
      }
      tipos <- function(p) sort(unique(paste(p$hallazgos$columna, p$hallazgos$tipo_hallazgo)[
        p$hallazgos$columna %in% columnas
      ]))
      expect_identical(tipos(r$perfil_muestra), tipos(memoria), label = paste(motor, via))
      # Y el resumen, lo mismo donde publica.
      propias <- resumen[match(columnas, resumen$columna), ]
      for (campo in c("n_distintos", "moda", "frecuencia_moda", "minimo", "maximo",
                      "media", "mediana", "desvio")) {
        publica <- !is.na(propias[[campo]])
        expect_equal(propias[[campo]][publica], memoria$columnas[[campo]][publica],
                     label = paste(motor, via, campo))
      }
      expect_true(is.na(propias$media[[2L]]), label = paste(motor, via))
      cobertura <- r$resumen_tabla$cobertura
      divergen <- sub("::.*", "", cobertura$elemento[cobertura$estado == "divergencia"])
      expect_identical(intersect(divergen, columnas), character(), label = paste(motor, via))
      # 64 bits no entran en un doble: la regla de un `BIGINT UNSIGNED`.
      todo <- resumen[resumen$columna == "todo", ]
      expect_true(is.na(todo$moda) || identical(todo$moda, "18446744073709551615"),
                  label = paste(motor, via))
      expect_true(is.na(todo$maximo), label = paste(motor, via))
    }
    z <- .mlo_callar(relaciones_coleccion(
      coleccion(con, data.frame(esquema = NA, tabla = c("lupa_bit", "lupa_bit2"),
                                tipo = "tabla")),
      pares = data.frame(tabla_1 = "lupa_bit", tabla_2 = "lupa_bit2"), umbral_cobertura = 0
    ))$relaciones
    comunes <- function(columna) {
      z$n_valores_comunes[z$columna_tabla1 == columna & z$columna_tabla2 == columna]
    }
    for (columna in c("uno", "tres", "ocho", "treinta")) {
      expect_equal(comunes(columna), length(unique(stats::na.omit(datos[[columna]]))),
                   label = paste(motor, columna))
    }
    # `medir_dbi()` da lo de `medir()` o dice que no la mide.
    nucleo <- metricas_nucleo()
    m <- modelo(instanciar(especializar(nucleo$ReglaIntegridadIntraEntidad, "regla",
                                        regla = ~ uno == TRUE), "lupa_bit", c("id", "uno")))
    medido <- .mlo_callar(medir_dbi(m, con))
    esperado <- .mlo_callar(medir(m, list(lupa_bit = datos), detalle = "resumen"))
    if (nrow(medido)) expect_equal(medido$resultado, esperado$resultado, label = motor)
  })
}
