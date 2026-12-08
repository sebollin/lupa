# Pruebas de los tres alcances de la via DBI: los periodos de la muestra, las
# magnitudes de un texto numerico y RatioCobertura con la entidad vacia.

.cifras_periodo_dbi <- c(
  "n", "n_cerrados_validos", "n_fin_antes_inicio", "n_fin_abierto_nulo",
  "n_fin_abierto_centinela", "n_fin_centinela_declarado",
  "n_fin_centinela_sin_declarar", "n_sin_inicio_con_fin",
  "n_ambos_ausentes_o_centinela", "prop_fin_abierto"
)

.cifras_texto_dbi <- c(
  "minimo", "maximo", "media", "mediana", "desvio", "n_ceros",
  "n_negativos", "n_valores_excluidos_resumen"
)

.fila_texto_dbi <- function(perfil, campo = "t") {
  columnas <- if (is.data.frame(perfil$resumen_tabla$columnas)) {
    perfil$resumen_tabla$columnas
  } else {
    perfil$columnas
  }
  fila <- columnas[as.character(columnas$columna) == campo, , drop = FALSE]
  if (!nrow(fila)) return(NULL)
  fila[1L, .cifras_texto_dbi, drop = FALSE]
}

test_that("perfilar_dbi conserva la muestra con una fecha numerica de SQLite", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  datos <- data.frame(
    id = 1:12,
    fecha_inicio = as.Date(rep(c("2020-01-01", "2020-02-01", NA), 4)),
    fecha_fin = as.Date(rep(c("2020-01-10", "2020-02-10", "9999-12-31"), 4))
  )
  DBI::dbWriteTable(con, "t", datos)
  fecha <- as.POSIXct("2026-01-13 12:00:00", tz = "UTC")
  motor <- suppressWarnings(perfilar_dbi(
    con, "t", fecha = fecha,
    periodos = c(inicio = "fecha_inicio", fin = "fecha_fin"),
    resumen_fechas = TRUE, centinelas_fecha = "9999-12-31",
    muestra = 12L, max_consultas = 1000
  ))
  expect_false(is.null(motor$perfil_muestra))
  # La clase de la fecha es la misma decision del resumen: una columna `REAL`
  # sin clase declarada no es fecha para ninguno de los dos, y el periodo se
  # declara en vez de inventar una conversion.
  expect_identical(
    as.character(motor$resumen_tabla$meta$periodos$estado), "no_disponible"
  )
  expect_true(is.null(motor$perfil_muestra$general$periodos))
  cobertura <- motor$resumen_tabla$cobertura
  fila <- cobertura[cobertura$bloque == "perfil_muestra", , drop = FALSE]
  expect_true(nrow(fila) >= 1L)
  expect_identical(as.character(fila$estado[[1L]]), "degradado")
  expect_match(fila$motivo[[1L]], "no se leen como fecha en la muestra",
               fixed = TRUE)
  tipos <- stats::setNames(
    as.character(motor$perfil_muestra$columnas$tipo_inferido),
    as.character(motor$perfil_muestra$columnas$columna)
  )
  expect_identical(unname(tipos[["fecha_inicio"]]), "doble")
})

test_that("perfilar_dbi no inventa fechas con un numero que no es fecha", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  datos <- data.frame(
    id = 1:12,
    numero = rep(c(45000, 2024), 6),
    fecha_fin = as.Date(rep(c("2020-01-10", "2020-02-10"), 6))
  )
  DBI::dbWriteTable(con, "t", datos)
  fecha <- as.POSIXct("2026-01-13 12:00:00", tz = "UTC")
  motor <- suppressWarnings(perfilar_dbi(
    con, "t", fecha = fecha,
    periodos = c(inicio = "numero", fin = "fecha_fin"),
    resumen_fechas = TRUE, muestra = 12L, max_consultas = 1000
  ))
  expect_false(is.null(motor$perfil_muestra))
  expect_true(is.null(motor$perfil_muestra$general$periodos))
  expect_identical(
    as.character(motor$resumen_tabla$meta$periodos$estado), "no_disponible"
  )
  fila <- motor$perfil_muestra$columnas[
    as.character(motor$perfil_muestra$columnas$columna) == "numero", ,
    drop = FALSE
  ]
  expect_identical(as.character(fila$tipo_inferido[[1L]]), "doble")
  expect_true(is.na(fila$minimo_fecha[[1L]]))
})

test_that("perfilar_dbi conserva los periodos con una fecha de texto", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  datos <- data.frame(
    id = 1:12,
    fecha_inicio = rep(c("2020-01-01", "2020-02-01", NA), 4),
    fecha_fin = rep(c("2020-01-10", "2020-02-10", "9999-12-31"), 4),
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "t", datos)
  fecha <- as.POSIXct("2026-01-13 12:00:00", tz = "UTC")
  periodo <- c(inicio = "fecha_inicio", fin = "fecha_fin")
  motor <- suppressWarnings(perfilar_dbi(
    con, "t", fecha = fecha, periodos = periodo, resumen_fechas = TRUE,
    centinelas_fecha = "9999-12-31", muestra = 12L, max_consultas = 1000
  ))
  memoria <- suppressWarnings(perfilar(
    datos, fecha = fecha, periodos = periodo, resumen_fechas = TRUE,
    centinelas_fecha = "9999-12-31", analizar_dependencias = FALSE
  ))
  expect_false(is.null(motor$perfil_muestra))
  expect_identical(
    motor$perfil_muestra$general$periodos[.cifras_periodo_dbi],
    memoria$general$periodos[.cifras_periodo_dbi]
  )
})

test_that("el resumen SQL publica las magnitudes de un texto numerico", {
  skip_on_cran()
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  datos <- data.frame(
    t = c("-1", "-1", "5", "6", "7", "8", "9"), stringsAsFactors = FALSE
  )
  memoria <- suppressWarnings(perfilar(
    datos, fecha = fecha, cadenas_ausencia = "-1",
    analizar_dependencias = FALSE
  ))
  esperado <- .fila_texto_dbi(memoria)
  for (motor in c("sqlite", "duckdb")) {
    if (motor == "sqlite") {
      skip_if_not_installed("RSQLite")
      con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    } else {
      skip_if_not_installed("duckdb")
      con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE),
                            dbdir = ":memory:")
    }
    DBI::dbWriteTable(con, "datos", datos)
    vias <- list(
      solo_agregados = list(
        universo = "muestra_motor", muestra_motor = 7L,
        bloque_muestra = "solo_agregados"
      ),
      tabla_con_muestra = list(universo = "tabla_completa", muestra = 7L)
    )
    for (via in names(vias)) {
      etiqueta <- paste(motor, via)
      argumentos <- c(
        list(con, "datos", cadenas_ausencia = "-1", fecha = fecha),
        vias[[via]], list(max_consultas = 1000)
      )
      plan <- do.call(plan_perfilado_dbi, argumentos)
      perfil <- suppressWarnings(do.call(perfilar_dbi, argumentos))
      obtenido <- .fila_texto_dbi(perfil)
      expect_equal(obtenido$minimo, 5, label = etiqueta)
      expect_equal(obtenido$maximo, 9, label = etiqueta)
      expect_equal(obtenido$media, 7, label = etiqueta)
      expect_equal(obtenido$mediana, 7, label = etiqueta)
      expect_equal(obtenido$desvio, 1.58113883008419, tolerance = 1e-12,
                   label = etiqueta)
      expect_equal(obtenido$n_negativos, 0, label = etiqueta)
      expect_equal(obtenido$n_valores_excluidos_resumen, 2, label = etiqueta)
      expect_equal(obtenido, esperado, ignore_attr = TRUE, label = etiqueta)
      emitidas <- perfil$resumen_tabla$meta$consultas$emitidas
      expect_equal(emitidas, attr(plan, "total"), label = etiqueta)
      expect_identical(
        as.character(perfil$resumen_tabla$meta$consultas$conciliacion$estado),
        "conciliado", label = etiqueta
      )
      expect_false(
        "magnitudes de texto numerico (CAST)" %in% plan$clase_consulta
      )
    }
    DBI::dbDisconnect(con, shutdown = motor == "duckdb")
  }
})

test_that("el texto numerico se lee como en la memoria", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  casos <- list(
    enteros = c("-1", "-1", "5", "6", "7", "8", "9"),
    decimal_punto = c("-1", "1.5", "2.5", "3.0"),
    decimal_coma = c("-1", "1,5", "2,5", "3,0"),
    cientifica = c("-1", "1e3", "2e3", "500"),
    espacios = c("-1", " 5 ", " 6 ", "7"),
    cero_negativo = c("-1", "-0", "0", "5"),
    mixto_bajo = c("-1", "5", "6", "7", "8", "9", "abc")
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  for (nombre in names(casos)) {
    datos <- data.frame(t = casos[[nombre]], stringsAsFactors = FALSE)
    DBI::dbWriteTable(con, "datos", datos, overwrite = TRUE)
    memoria <- suppressWarnings(perfilar(
      datos, fecha = fecha, cadenas_ausencia = "-1",
      analizar_dependencias = FALSE
    ))
    esperado <- .fila_texto_dbi(memoria)
    perfil <- suppressWarnings(perfilar_dbi(
      con, "datos", cadenas_ausencia = "-1", fecha = fecha,
      universo = "muestra_motor", muestra_motor = nrow(datos),
      bloque_muestra = "solo_agregados", max_consultas = 1000
    ))
    obtenido <- .fila_texto_dbi(perfil)
    expect_equal(obtenido, esperado, ignore_attr = TRUE, label = nombre)
  }
})

test_that("una columna categorica con cadenas de ausencia queda no_aplica", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  datos <- data.frame(
    t = c("S/D", "a", "b", "a"), stringsAsFactors = FALSE
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "datos", datos)
  perfil <- suppressWarnings(perfilar_dbi(
    con, "datos", cadenas_ausencia = "S/D", fecha = fecha,
    universo = "muestra_motor", muestra_motor = 4L,
    bloque_muestra = "solo_agregados", max_consultas = 1000
  ))
  fila <- .fila_texto_dbi(perfil)
  expect_true(all(is.na(unlist(fila))))
  sql <- perfil$resumen_tabla$sql
  estados <- as.character(sql$estado[
    as.character(sql$columna) == "t" &
      as.character(sql$metrica) %in% .cifras_texto_dbi
  ])
  expect_identical(unique(estados), "no_aplica")
})

test_that("un entero de texto fuera de precision no publica cifras calculadas", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  datos <- data.frame(
    t = c("-1", "9007199254740993", "9007199254740994", "5"),
    stringsAsFactors = FALSE
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "datos", datos)
  perfil <- suppressWarnings(perfilar_dbi(
    con, "datos", cadenas_ausencia = "-1", fecha = fecha,
    universo = "muestra_motor", muestra_motor = 4L,
    bloque_muestra = "solo_agregados", max_consultas = 1000
  ))
  fila <- .fila_texto_dbi(perfil)
  expect_true(is.na(fila$minimo))
  expect_true(is.na(fila$maximo))
  expect_true(is.na(fila$media))
  expect_true(is.na(fila$mediana))
  expect_true(is.na(fila$desvio))
  expect_equal(fila$n_ceros, 0)
  expect_equal(fila$n_negativos, 0)
  expect_equal(fila$n_valores_excluidos_resumen, 1)
  sql <- perfil$resumen_tabla$sql
  estados <- as.character(sql$estado[
    as.character(sql$columna) == "t" &
      as.character(sql$metrica) == "media"
  ])
  expect_identical(estados, "no_disponible")
})

test_that("medir_dbi sigue con RatioCobertura y la entidad vacia", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-12-03 12:00:00", tz = "UTC")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE d (k TEXT)")
  mr <- metricas_referencial()
  mod <- modelo(instanciar(
    especializar(mr$RatioCobertura, "M"), "d", "k",
    referencial = referencial(
      data.frame(k = c("c1", "c2")), clave = "k", completo = TRUE,
      alcance = "p"
    )
  ))
  medicion <- medir_dbi(mod, con, fecha = fecha, estrategia_no_sql = "bloques")
  expect_equal(nrow(as.data.frame(medicion)), 0L)
  cobertura <- attr(medicion, "cobertura_metricas")
  expect_identical(as.character(cobertura$estado), "sin_valores")
  expect_match(cobertura$motivo[[1L]], "la entidad `d` tiene cero filas",
               fixed = TRUE)
  memoria <- medir(mod, list(d = data.frame(k = character())))
  cobertura_memoria <- attr(memoria, "cobertura_metricas")
  expect_identical(as.character(cobertura$estado),
                   as.character(cobertura_memoria$estado))
  expect_identical(cobertura$motivo, cobertura_memoria$motivo)
})
