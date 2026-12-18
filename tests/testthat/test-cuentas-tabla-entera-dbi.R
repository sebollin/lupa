# `cuentas_tabla_entera = FALSE` no pide al motor las dos cuentas que recorren la tabla
# entera ademas de los agregados de cada columna: las filas repetidas y los faltantes
# disfrazados. El plan las lista con cero consultas, la corrida manda lo que el plan
# anuncia, y lo demas del perfil no cambia.

.cte_tabla <- function(con) {
  n <- 400L
  i <- seq_len(n)
  DBI::dbWriteTable(con, "lupa_cte", data.frame(
    id = i %% 37L,
    t = ifelse(i %% 9L == 0L, "s/d", paste0("v", i %% 7L)),
    x = ifelse(i %% 11L == 0L, -99, i %% 13L),
    stringsAsFactors = FALSE
  ), overwrite = TRUE)
}

.cte_correr <- function(con, ...) {
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, "lupa_cte", fecha = as.Date("2026-01-01"), analizar_dependencias = FALSE,
    sentinelas_numericos = -99, cadenas_ausencia = "s/d", ...
  )))
}

test_that("sin las cuentas de la tabla entera no se mandan, y el plan lo dice", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  .cte_tabla(con)
  # Una muestra de parte de la tabla: los faltantes disfrazados los cuenta el motor.
  for (via in list(list(), list(muestra = 100L), list(max_celdas_muestra = 300L))) {
    con_cuentas <- do.call(.cte_correr, c(list(con), via))
    sin_cuentas <- do.call(.cte_correr, c(list(con, cuentas_tabla_entera = FALSE), via))
    r1 <- con_cuentas$resumen_tabla
    r0 <- sin_cuentas$resumen_tabla
    info <- paste(names(via), collapse = ",")
    expect_identical(r1$meta$duplicados_exactos$estado, "calculado", info = info)
    expect_identical(r0$meta$duplicados_exactos$estado, "no_solicitado", info = info)
    expect_match(r0$meta$duplicados_exactos$motivo, "cuentas_tabla_entera", fixed = TRUE)
    expect_false("n_faltantes_disfrazados" %in% names(r0$columnas), info = info)
    plan <- r0$meta$plan
    filas <- plan[plan$clase_consulta %in% .CLASES_CUENTAS_TABLA_ENTERA_DBI, ]
    expect_identical(sort(filas$clase_consulta, method = "radix"),
                     sort(.CLASES_CUENTAS_TABLA_ENTERA_DBI, method = "radix"))
    expect_true(all(filas$n_consultas == 0 & filas$n_consultas_max == 0))
    expect_true(all(grepl("cuentas_tabla_entera = FALSE", filas$alcance, fixed = TRUE)))
    # El plan anunciado antes de correr dice lo mismo.
    previo <- do.call(plan_perfilado_dbi, c(list(
      con, "lupa_cte", sentinelas_numericos = -99, cadenas_ausencia = "s/d",
      cuentas_tabla_entera = FALSE
    ), via))
    expect_identical(
      previo$n_consultas[previo$clase_consulta %in% .CLASES_CUENTAS_TABLA_ENTERA_DBI],
      c(0, 0)
    )
    # La corrida manda lo que el plan anuncia, y menos consultas que con las cuentas:
    # la de las filas repetidas por lo menos.
    expect_identical(r0$meta$consultas$conciliacion$estado, "conciliado", info = info)
    expect_identical(r1$meta$consultas$conciliacion$estado, "conciliado", info = info)
    expect_lte(r0$meta$consultas$emitidas, r1$meta$consultas$emitidas - 1, label = info)
    # Lo demas del perfil es igual.
    columnas <- setdiff(names(r1$columnas), "n_faltantes_disfrazados")
    expect_identical(r0$columnas[columnas], r1$columnas[columnas], info = info)
    expect_identical(sin_cuentas$perfil_muestra$columnas,
                     con_cuentas$perfil_muestra$columnas, info = info)
  }
})

test_that("la muestra del motor y los bloques anuncian las dos cuentas, que no hacen", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  .cte_tabla(con)
  vias <- list(
    muestra_motor = list(universo = "muestra_motor", muestra_motor = 100L),
    bloques = list(bloque_filas = 50L)
  )
  motivos <- c(
    muestra_motor = .MOTIVO_SIN_CUENTAS_MUESTRA_MOTOR_DBI,
    bloques = .MOTIVO_SIN_CUENTAS_BLOQUES_DBI
  )
  for (nombre in names(vias)) {
    emitidas <- c()
    for (cte in c(TRUE, FALSE)) {
      r <- do.call(.cte_correr, c(list(con, cuentas_tabla_entera = cte), vias[[nombre]]))
      r <- r$resumen_tabla
      info <- paste(nombre, cte)
      for (plan in list(r$meta$plan, do.call(plan_perfilado_dbi, c(list(
        con, "lupa_cte", sentinelas_numericos = -99, cadenas_ausencia = "s/d",
        cuentas_tabla_entera = cte
      ), vias[[nombre]])))) {
        filas <- plan[plan$clase_consulta %in% .CLASES_CUENTAS_TABLA_ENTERA_DBI, ]
        expect_setequal(filas$clase_consulta, .CLASES_CUENTAS_TABLA_ENTERA_DBI)
        expect_true(all(filas$n_consultas == 0 & filas$n_consultas_max == 0), info = info)
        expect_true(all(filas$alcance == motivos[[nombre]]), info = info)
      }
      expect_identical(r$meta$duplicados_exactos$estado, "no_disponible", info = info)
      expect_identical(r$meta$duplicados_exactos$motivo, motivos[[nombre]], info = info)
      expect_identical(r$meta$consultas$conciliacion$estado, "conciliado", info = info)
      emitidas <- c(emitidas, r$meta$consultas$emitidas)
    }
    # No hacen esas cuentas: el argumento no cambia lo que se manda.
    expect_identical(emitidas[[1L]], emitidas[[2L]], info = nombre)
  }
})

test_that("cuentas_tabla_entera solo acepta TRUE o FALSE", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  .cte_tabla(con)
  for (malo in list(NA, "no", c(TRUE, FALSE), 1)) {
    expect_error(.cte_correr(con, cuentas_tabla_entera = malo),
                 class = "lupa_error_argumento_dbi")
    expect_error(plan_perfilado_dbi(con, "lupa_cte", cuentas_tabla_entera = malo),
                 class = "lupa_error_argumento_dbi")
  }
})
