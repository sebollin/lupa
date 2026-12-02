# `convertir_ausencias_textuales` convierte exactamente los textos que el perfil
# conto en `n_faltantes_disfrazados_textuales`. El plan los volvia a buscar en
# los datos que recibia: sin el universo aplicable, sin las fechas centinela
# -`0000-00-00`, que el perfil si cuenta en una columna de fechas- y sobre otros
# datos si se los daban. Ahora el perfil publica en la traza del hallazgo los
# textos que decidio (`marcadores_contados`, plegados como los compara el
# catalogo, y `centinelas_fecha_contados`, con el texto exacto) y el plan los
# lee de ahi.

testthat::skip_on_cran()

.adp_perfil <- function(datos, ...) {
  suppressWarnings(perfilar(
    datos, fecha = "2026-01-15", analizar_dependencias = FALSE, ...
  ))
}

.adp_traza <- function(perfil, columna = "t") {
  i <- which(
    perfil$hallazgos$tipo_hallazgo == "faltantes_disfrazados" &
      perfil$hallazgos$columna %in% columna
  )
  perfil$hallazgos$trazabilidad[[i[[1L]]]]
}

.adp_fila <- function(plan, columna = "t") {
  which(
    plan$estrategia == "convertir_ausencias_textuales" &
      plan$columna %in% columna
  )
}

# Aplica SOLO la accion de ausencias textuales de `columna`.
.adp_aplicar <- function(plan, datos, columna = "t") {
  k <- .adp_fila(plan, columna)
  plan$aplicar <- seq_len(nrow(plan)) == k
  aplicado <- suppressWarnings(aplicar(plan, datos))
  registro <- aplicado$registro[
    aplicado$registro$estrategia == "convertir_ausencias_textuales", ,
    drop = FALSE
  ]
  list(
    datos = aplicado$datos, estado = as.character(registro$estado),
    convertidas = which(!is.na(datos[[columna]]) &
                          is.na(aplicado$datos[[columna]]))
  )
}

.adp_fechas <- format(as.Date("2024-01-01") + 0:39)

test_that("el plan convierte las fechas centinela que el perfil conto", {
  datos <- data.frame(
    t = c(rep("0000-00-00", 3), "S/D", "S/D", .adp_fechas),
    stringsAsFactors = FALSE
  )
  perfil <- .adp_perfil(datos)
  traza <- .adp_traza(perfil)
  expect_identical(traza$marcadores_contados, "s/d")
  expect_identical(traza$centinelas_fecha_contados, "0000-00-00")
  for (con_datos in c(TRUE, FALSE)) {
    plan <- if (con_datos) planificar_limpieza(perfil, datos) else planificar_limpieza(perfil)
    k <- .adp_fila(plan)
    expect_identical(plan$parametros[[k]]$valores, "s/d")
    expect_identical(plan$parametros[[k]]$fechas_centinela, "0000-00-00")
    expect_true(plan$recomendada[[k]])
    hecho <- .adp_aplicar(plan, datos)
    expect_identical(hecho$estado, "ejecutada")
    expect_identical(hecho$convertidas, 1:5)
  }
  # Las formas compactas son fechas centinela, no marcas ambiguas.
  compacta <- data.frame(
    t = c(rep("00000000", 3), format(as.Date("2024-01-01") + 0:39, "%Y%m%d")),
    stringsAsFactors = FALSE
  )
  plan <- planificar_limpieza(.adp_perfil(compacta), compacta)
  k <- .adp_fila(plan)
  expect_true(plan$recomendada[[k]])
  expect_true(plan$aplicar[[k]])
  expect_identical(.adp_aplicar(plan, compacta)$convertidas, 1:3)
})

test_that("una fecha centinela con T y Z se convierte como se escribio", {
  datos <- data.frame(
    t = c(rep("0000-00-00T00:00:00Z", 2), "0000-00-00t00:00:00z",
          paste0(.adp_fechas, "T12:00:00Z")),
    stringsAsFactors = FALSE
  )
  perfil <- .adp_perfil(datos)
  expect_identical(
    perfil$columnas$n_faltantes_disfrazados_textuales[[1L]], 2L
  )
  for (con_datos in c(TRUE, FALSE)) {
    plan <- if (con_datos) planificar_limpieza(perfil, datos) else planificar_limpieza(perfil)
    k <- .adp_fila(plan)
    expect_identical(
      plan$parametros[[k]]$fechas_centinela, "0000-00-00T00:00:00Z"
    )
    hecho <- .adp_aplicar(plan, datos)
    expect_identical(hecho$convertidas, 1:2)
    expect_identical(hecho$datos$t[[3L]], "0000-00-00t00:00:00z")
  }
})

test_that("con aplicabilidad el plan convierte lo que el perfil conto en el universo", {
  datos <- data.frame(
    g = c(rep(1L, 44L), rep(2L, 4L)),
    t = c("0000-00-00", "0000-00-00", "S/D", "S/D", .adp_fechas,
          "NA", "NULL", "0000-00-00", "S/D"),
    stringsAsFactors = FALSE
  )
  perfil <- .adp_perfil(datos, aplicabilidad = list(t = ~ g == 1))
  expect_identical(
    perfil$columnas$n_faltantes_disfrazados_textuales[
      perfil$columnas$columna == "t"
    ],
    4L
  )
  plan <- planificar_limpieza(perfil, datos)
  k <- .adp_fila(plan)
  # `NA` y `NULL` estan fuera del universo: no son de esta accion ni la vuelven
  # ambigua.
  expect_identical(plan$parametros[[k]]$valores, "s/d")
  expect_identical(plan$parametros[[k]]$fechas_centinela, "0000-00-00")
  expect_true(plan$recomendada[[k]])
  hecho <- .adp_aplicar(plan, datos)
  expect_identical(hecho$convertidas, 1:4)
  expect_identical(hecho$datos$t[45:48], c("NA", "NULL", "0000-00-00", "S/D"))

  # La guarda de `sd` se mide en el universo: con menos de diez valores
  # distintos adentro, `SD` es una marca, y es ambigua.
  pocos <- data.frame(
    g = c(rep(1L, 8L), rep(2L, 10L)),
    t = c("SD", "SD", rep("2024-01-01", 2L), rep("2024-01-02", 2L),
          "2024-01-03", "2024-01-04", format(as.Date("2024-02-01") + 0:9)),
    stringsAsFactors = FALSE
  )
  perfil <- .adp_perfil(pocos, aplicabilidad = list(t = ~ g == 1))
  plan <- planificar_limpieza(perfil, pocos)
  k <- .adp_fila(plan)
  expect_identical(plan$parametros[[k]]$valores, "sd")
  expect_false(plan$recomendada[[k]])
  expect_identical(.adp_aplicar(plan, pocos)$convertidas, 1:2)
})

test_that("el plan convierte lo que decidio el perfil aunque reciba otros datos", {
  datos <- data.frame(
    t = c("S/D", "S/D", "0000-00-00", .adp_fechas, "0000-00-00",
          format(as.Date("2025-01-01") + 0:19)),
    stringsAsFactors = FALSE
  )
  parte <- datos[1:43, , drop = FALSE]
  # Sobre la parte, `0000-00-00` aparece una vez y el perfil no la cuenta: el
  # plan sobre la tabla entera no la convierte.
  plan <- planificar_limpieza(.adp_perfil(parte), datos)
  k <- .adp_fila(plan)
  expect_null(plan$parametros[[k]]$fechas_centinela)
  expect_identical(.adp_aplicar(plan, datos)$convertidas, 1:2)
  # Sobre la tabla entera la cuenta: el plan sobre la parte la convierte.
  plan <- planificar_limpieza(.adp_perfil(datos), parte)
  k <- .adp_fila(plan)
  expect_identical(plan$parametros[[k]]$fechas_centinela, "0000-00-00")
  expect_identical(.adp_aplicar(plan, parte)$convertidas, 1:3)
})

test_that("sin datos el plan tiene la lista entera aunque la evidencia la recorte", {
  datos <- data.frame(
    t = c(rep("S/D", 10), rep("N/A", 9), rep("N/D", 8), rep("S/I", 7),
          rep("N/C", 6), rep(".", 5), rep("0000-00-00", 3),
          format(as.Date("2020-01-01") + 0:399)),
    stringsAsFactors = FALSE
  )
  perfil <- .adp_perfil(datos)
  expect_identical(
    perfil$columnas$n_faltantes_disfrazados_textuales[[1L]], 48L
  )
  plan <- planificar_limpieza(perfil)
  k <- .adp_fila(plan)
  expect_identical(
    plan$parametros[[k]]$valores, c("s/d", "n/a", "n/d", "s/i", "n/c", ".")
  )
  expect_identical(plan$parametros[[k]]$fechas_centinela, "0000-00-00")
  expect_true(plan$recomendada[[k]])
  expect_identical(.adp_aplicar(plan, datos)$convertidas, 1:48)
})

test_that("sobre una columna protegida el plan convierte lo decidido sin publicar sus valores", {
  nacimientos <- format(as.Date("1975-03-01") + (0:39) * 90)
  datos <- data.frame(
    fecha_nacimiento = c(rep("0000-00-00", 3), "s/d", "s/d", nacimientos),
    stringsAsFactors = FALSE
  )
  perfil <- .adp_perfil(datos, proteger_datos_personales = TRUE)
  h <- perfil$hallazgos[
    perfil$hallazgos$tipo_hallazgo == "faltantes_disfrazados", ,
    drop = FALSE
  ]
  expect_identical(h$evidencia[[1L]], "[evidencia protegida]")
  # Con la evidencia tapada, la traza visible tampoco dice que textos se
  # contaron; el plan los lee igual.
  traza <- .adp_traza(perfil, "fecha_nacimiento")
  expect_identical(traza$marcadores_contados, NA_character_)
  expect_identical(traza$centinelas_fecha_contados, NA_character_)
  for (con_datos in c(TRUE, FALSE)) {
    plan <- if (con_datos) planificar_limpieza(perfil, datos) else planificar_limpieza(perfil)
    k <- .adp_fila(plan, "fecha_nacimiento")
    expect_true(plan$recomendada[[k]])
    publicado <- c(
      unlist(plan$parametros, use.names = FALSE),
      plan$justificacion, plan$evidencia
    )
    expect_false(any(nacimientos %in% publicado))
    hecho <- .adp_aplicar(plan, datos, "fecha_nacimiento")
    expect_identical(hecho$estado, "ejecutada")
    expect_identical(hecho$convertidas, 1:5)
  }
})

test_that("si el perfil no publica lo que decidio el plan lo dice y no recomienda", {
  datos <- data.frame(
    t = c(rep("0000-00-00", 3), "S/D", "S/D", .adp_fechas),
    stringsAsFactors = FALSE
  )
  perfil <- .adp_perfil(datos)
  i <- which(perfil$hallazgos$tipo_hallazgo == "faltantes_disfrazados")
  traza <- perfil$hallazgos$trazabilidad[[i]]
  traza$marcadores_contados <- NULL
  traza$centinelas_fecha_contados <- NULL
  perfil$hallazgos$trazabilidad[[i]] <- traza
  for (con_datos in c(TRUE, FALSE)) {
    plan <- if (con_datos) planificar_limpieza(perfil, datos) else planificar_limpieza(perfil)
    k <- .adp_fila(plan)
    expect_false(plan$recomendada[[k]])
    expect_false(plan$aplicar[[k]])
    expect_true(plan$destructiva[[k]])
    expect_match(plan$justificacion[[k]], "no dice qu", fixed = TRUE)
  }
})

test_that("la muestra del motor con orden inestable conserva lo que decidio el perfil", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  tabla <- data.frame(
    t = c(rep("0000-00-00", 30), rep("S/D", 30),
          format(as.Date("2020-01-01") + 0:539)),
    stringsAsFactors = FALSE
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", tabla)
  muestra <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", universo = "muestra_motor", muestra_motor = 300
  )))
  perfil <- muestra$perfil_muestra
  traza <- .adp_traza(perfil)
  # La traza no nombra filas de una muestra de orden inestable, pero sigue
  # diciendo que textos se contaron.
  expect_identical(traza$alcance, "orden_muestra_no_estable")
  expect_identical(traza$marcadores_contados, "s/d")
  expect_identical(traza$centinelas_fecha_contados, "0000-00-00")
  plan <- planificar_limpieza(perfil, tabla)
  k <- .adp_fila(plan)
  expect_identical(plan$parametros[[k]]$fechas_centinela, "0000-00-00")
  expect_true(plan$recomendada[[k]])
  expect_identical(.adp_aplicar(plan, tabla)$convertidas, 1:60)
})

test_that("una declaracion por columna sobre una columna protegida se ejecuta", {
  nombres <- c("Ana Perez", "Beto Diaz", "Carla Sosa", "Dario Ruiz", "Eva Gomez",
               "Fabio Rey", "Gala Paz", "Hugo Lima", "Ines Vera")
  propia <- data.frame(
    nombre = c(rep("SIN REGISTRO", 3), nombres), stringsAsFactors = FALSE
  )
  perfil <- .adp_perfil(
    propia, proteger_datos_personales = TRUE, columnas_personales = "nombre",
    cadenas_ausencia = list(nombre = "SIN REGISTRO")
  )
  for (con_datos in c(TRUE, FALSE)) {
    plan <- if (con_datos) planificar_limpieza(perfil, propia) else planificar_limpieza(perfil)
    k <- .adp_fila(plan, "nombre")
    expect_true(plan$recomendada[[k]])
    expect_true(plan$aplicar[[k]])
    expect_identical(.adp_aplicar(plan, propia, "nombre")$convertidas, 1:3)
  }
  # El marcador declarado para otra columna aparece tambien en la protegida.
  otra <- data.frame(
    nombre = c("Roberto Gomez", nombres, "Luis Mora", "Rita Sol"),
    estado = c("Roberto Gomez", rep("Activo", 6), rep("Baja", 5)),
    stringsAsFactors = FALSE
  )
  perfil <- .adp_perfil(
    otra, proteger_datos_personales = TRUE, columnas_personales = "nombre",
    cadenas_ausencia = list(estado = "Roberto Gomez")
  )
  plan <- planificar_limpieza(perfil, otra)
  k <- .adp_fila(plan, "estado")
  expect_true(plan$recomendada[[k]])
  expect_identical(.adp_aplicar(plan, otra, "estado")$convertidas, 1L)
  analisis <- suppressWarnings(analizar(
    otra, fecha = "2026-01-15", analizar_dependencias = FALSE,
    proteger_datos_personales = TRUE, columnas_personales = "nombre",
    cadenas_ausencia = list(estado = "Roberto Gomez")
  ))
  k <- .adp_fila(analisis$plan_limpieza, "estado")
  expect_true(analisis$plan_limpieza$recomendada[[k]])
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "otra", otra)
  muestra <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "otra", proteger_datos_personales = TRUE,
    columnas_personales = "nombre",
    cadenas_ausencia = list(estado = "Roberto Gomez")
  )))
  plan <- planificar_limpieza(muestra$perfil_muestra, otra)
  k <- .adp_fila(plan, "estado")
  expect_true(plan$recomendada[[k]])
  expect_identical(.adp_aplicar(plan, otra, "estado")$convertidas, 1L)
})

test_that("en una columna protegida el perfil impreso no muestra los textos contados", {
  nombres <- c("Ana Perez", "Beto Diaz", "Carla Sosa", "Dario Ruiz", "Eva Gomez",
               "Fabio Rey", "Gala Paz", "Hugo Lima", "Ines Vera")
  # `null` es un texto del catalogo y aca es el valor real de la columna.
  datos <- data.frame(
    nombre = c(rep("null", 3), nombres), stringsAsFactors = FALSE
  )
  perfil <- .adp_perfil(
    datos, proteger_datos_personales = TRUE, columnas_personales = "nombre"
  )
  impreso <- c(
    utils::capture.output(print(perfil)),
    unlist(format(perfil)),
    utils::capture.output(print(summary(perfil))),
    utils::capture.output(print(perfil$hallazgos)),
    unlist(format(perfil$hallazgos))
  )
  palabras <- unlist(strsplit(impreso, "[,;|[:space:]]+"))
  expect_false("null" %in% palabras)
  # La decision sigue viajando con el hallazgo: al guardar el perfil y al
  # elegir filas de la tabla de hallazgos.
  archivo <- tempfile(fileext = ".rds")
  on.exit(unlink(archivo), add = TRUE)
  saveRDS(perfil, archivo, version = 2L)
  guardado <- readRDS(archivo)
  i <- which(guardado$hallazgos$tipo_hallazgo == "faltantes_disfrazados")
  guardado$hallazgos <- guardado$hallazgos[c(i, setdiff(seq_len(nrow(guardado$hallazgos)), i)), ]
  for (p in list(perfil, guardado)) {
    plan <- planificar_limpieza(p)
    k <- .adp_fila(plan, "nombre")
    # Es ambiguo -puede ser un apellido-: no se recomienda, y activado
    # convierte lo que el perfil conto.
    expect_false(plan$recomendada[[k]])
    expect_identical(.adp_aplicar(plan, datos, "nombre")$convertidas, 1:3)
  }
})

test_that("un perfil sin valores de celda declara la accion y dice por que", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  datos <- data.frame(
    t = c(rep("0000-00-00", 3), "S/D", "S/D", .adp_fechas),
    stringsAsFactors = FALSE
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", datos)
  muestra <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", incluir_valores = FALSE
  )))
  plan <- planificar_limpieza(muestra$perfil_muestra, datos)
  k <- .adp_fila(plan)
  expect_false(plan$recomendada[[k]])
  expect_false(plan$aplicar[[k]])
  expect_match(plan$justificacion[[k]], "incluir_valores = FALSE", fixed = TRUE)
})
