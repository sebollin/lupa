# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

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
  expect_match(fila$motivo[[1L]], "no se lee como fecha en la muestra",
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
      con <- DBI::dbConnect(.duckdb_prueba(),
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

# Estados de las magnitudes de `campo`; `n_valores_excluidos_resumen` no es
# una fila de `sql` sino una columna del resumen.
.metricas_texto_dbi <- setdiff(.cifras_texto_dbi,
                               "n_valores_excluidos_resumen")
.estados_texto_dbi <- function(perfil, campo = "t") {
  sql <- perfil$resumen_tabla$sql
  if (!is.data.frame(sql)) return(NULL)
  fila <- sql[as.character(sql$columna) == campo &
                as.character(sql$metrica) %in% .metricas_texto_dbi, ,
              drop = FALSE]
  if (!nrow(fila)) return(NULL)
  valores <- stats::setNames(as.character(fila$estado),
                             as.character(fila$metrica))
  valores[.metricas_texto_dbi]
}

test_that("el texto numerico publica los estados de una columna numerica", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  datos <- data.frame(
    t = rep(c("-1", "5", "6", "7", "8", "9"), length.out = 20L),
    y = rep(c(-1, 5, 6, 7, 8, 9), length.out = 20L),
    stringsAsFactors = FALSE
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "datos", datos)
  argumentos <- list(
    con, "datos", cadenas_ausencia = "-1", fecha = fecha,
    universo = "muestra_motor", muestra_motor = 10L,
    bloque_muestra = "solo_agregados", max_consultas = 1000
  )
  muestra <- suppressWarnings(do.call(perfilar_dbi, argumentos))
  estados_texto <- .estados_texto_dbi(muestra, "t")
  estados_numero <- .estados_texto_dbi(muestra, "y")
  expect_identical(estados_texto, estados_numero)
  expect_identical(unname(estados_texto[["minimo"]]), "estimado")
  expect_identical(unname(estados_texto[["n_ceros"]]), "observado_muestra")
  # La fila que afirma la cifra dice que sentencia la respalda.
  sql <- muestra$resumen_tabla$sql
  fila <- sql[as.character(sql$columna) == "t" &
                as.character(sql$metrica) == "mediana", , drop = FALSE]
  expect_identical(as.character(fila$metodo), "texto_numerico")
  expect_false(is.na(fila$consulta_id[[1L]]))
  expect_false(is.na(fila$sql[[1L]]))

  # Lo no pedido en `metricas` queda como en la columna numerica hermana.
  pedidas <- suppressWarnings(do.call(perfilar_dbi, c(
    argumentos, list(metricas = "basicos")
  )))
  expect_identical(.estados_texto_dbi(pedidas, "t"),
                   .estados_texto_dbi(pedidas, "y"))
  expect_identical(unname(.estados_texto_dbi(pedidas, "t")[["mediana"]]),
                   "no_solicitado")
  expect_identical(unname(.estados_texto_dbi(pedidas, "t")[["desvio"]]),
                   "no_solicitado")

  # El desvio con un solo valor, y la columna sin valores, como la numerica.
  unico <- data.frame(t = c("-1", "5"), y = c(NA_real_, 5),
                      stringsAsFactors = FALSE)
  DBI::dbWriteTable(con, "unico", unico, overwrite = TRUE)
  p_unico <- suppressWarnings(perfilar_dbi(
    con, "unico", cadenas_ausencia = "-1", fecha = fecha,
    universo = "tabla_completa", muestra = 2L, max_consultas = 1000
  ))
  expect_identical(unname(.estados_texto_dbi(p_unico, "t")[["desvio"]]),
                   "no_aplica")
  expect_identical(.estados_texto_dbi(p_unico, "t")[["desvio"]],
                   .estados_texto_dbi(p_unico, "y")[["desvio"]])

  vacios <- data.frame(t = c("-1", "-1"), y = c(NA_real_, NA_real_),
                       stringsAsFactors = FALSE)
  DBI::dbWriteTable(con, "vacios", vacios, overwrite = TRUE)
  p_vacios <- suppressWarnings(perfilar_dbi(
    con, "vacios", cadenas_ausencia = "-1", fecha = fecha,
    universo = "tabla_completa", muestra = 2L, max_consultas = 1000
  ))
  expect_identical(unname(.estados_texto_dbi(p_vacios, "t")[["minimo"]]),
                   "sin_valores")
  expect_identical(unname(.estados_texto_dbi(p_vacios, "t")[["desvio"]]),
                   "sin_valores")
})

test_that("solo cambia el estado de un texto con evidencia de numero", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  n <- 100001L
  grande <- data.frame(
    cat = rep(c("a", "b", "c", "S/D"), length.out = n),
    num = c(rep(as.character(1:9), length.out = n - 15000L),
            rep("S/D", 15000L)),
    stringsAsFactors = FALSE
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "grande", grande)
  perfil <- suppressWarnings(perfilar_dbi(
    con, "grande", cadenas_ausencia = "S/D", fecha = fecha,
    universo = "tabla_completa", muestra = 1000L, max_consultas = 1000
  ))
  # Sin ningun valor numerico, la columna queda como la dejo la base.
  expect_identical(unique(.estados_texto_dbi(perfil, "cat")), "no_aplica")
  # Con un 85 % de numeros la decision no depende de que filas caen en la
  # muestra: se publican las cifras de la memoria.
  expect_identical(unique(.estados_texto_dbi(perfil, "num")), "calculado")
  memoria <- suppressWarnings(perfilar(
    grande, fecha = fecha, cadenas_ausencia = "S/D",
    analizar_dependencias = FALSE
  ))
  expect_equal(.fila_texto_dbi(perfil, "num"), .fila_texto_dbi(memoria, "num"),
               ignore_attr = TRUE)

  # Una columna toda NULL y una tabla vacia conservan `no_aplica`.
  DBI::dbWriteTable(
    con, "nula", data.frame(t = rep(NA_character_, 5L), y = 1:5),
    overwrite = TRUE
  )
  p_nula <- suppressWarnings(perfilar_dbi(
    con, "nula", cadenas_ausencia = "S/D", fecha = fecha,
    universo = "tabla_completa", muestra = 5L, max_consultas = 1000
  ))
  expect_identical(unique(.estados_texto_dbi(p_nula, "t")), "no_aplica")
  DBI::dbExecute(con, "CREATE TABLE vacia (t TEXT)")
  p_vacia <- suppressWarnings(perfilar_dbi(
    con, "vacia", cadenas_ausencia = "S/D", fecha = fecha,
    universo = "tabla_completa", muestra = 10L, max_consultas = 1000
  ))
  expect_identical(unique(.estados_texto_dbi(p_vacia, "t")), "no_aplica")
})

test_that("las magnitudes del texto usan la misma regla de ausencia", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  datos <- data.frame(
    edad = c(20, 30, 40, -999, 50, 60),
    t = c("99999999999999999999", "5", "6", "7", "8", "9"),
    stringsAsFactors = FALSE
  )
  cadena <- "99999999999999999999"
  memoria <- suppressWarnings(perfilar(
    datos, fecha = fecha, cadenas_ausencia = cadena,
    sentinelas_numericos = -999, analizar_dependencias = FALSE
  ))
  esperado <- .fila_texto_dbi(memoria)
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "datos", datos)
  perfil <- suppressWarnings(perfilar_dbi(
    con, "datos", fecha = fecha, cadenas_ausencia = cadena,
    sentinelas_numericos = -999, universo = "tabla_completa",
    muestra = 6L, max_consultas = 1000
  ))
  obtenido <- .fila_texto_dbi(perfil)
  expect_equal(obtenido, esperado, ignore_attr = TRUE)
  expect_equal(obtenido$mediana, 7)
  expect_equal(obtenido$n_negativos, 0)
  expect_equal(obtenido$n_valores_excluidos_resumen, 1)
})

test_that("cada periodo se decide con la lectura de la memoria", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # Un fin abierto con texto de relleno bajo `aplicabilidad`: la memoria lo
  # lee como fecha y el periodo se calcula.
  aplicable <- data.frame(
    cerrado = c(1L, 1L, 1L, 1L, 0L, 0L, 0L, 0L, 0L, 0L),
    fecha_inicio = rep("2020-01-01", 10L),
    fecha_fin = c(rep("2020-01-10", 4L), rep("pendiente", 6L)),
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "aplicable", aplicable)
  periodo <- c(inicio = "fecha_inicio", fin = "fecha_fin")
  regla <- list(fecha_fin = ~ cerrado == 1L)
  motor <- suppressWarnings(perfilar_dbi(
    con, "aplicable", fecha = fecha, periodos = periodo,
    resumen_fechas = TRUE, aplicabilidad = regla, muestra = 10L,
    max_consultas = 1000
  ))
  memoria <- suppressWarnings(perfilar(
    aplicable, fecha = fecha, periodos = periodo, resumen_fechas = TRUE,
    aplicabilidad = regla, analizar_dependencias = FALSE
  ))
  expect_false(is.null(motor$perfil_muestra))
  expect_identical(
    motor$perfil_muestra$general$periodos$n_cerrados_validos,
    memoria$general$periodos$n_cerrados_validos
  )
  expect_identical(
    motor$perfil_muestra$general$periodos$n,
    memoria$general$periodos$n
  )
  cobertura <- motor$resumen_tabla$cobertura
  if (is.data.frame(cobertura) && nrow(cobertura)) {
    expect_false(any(
      grepl("no se lee como fecha en la muestra", cobertura$motivo,
            fixed = TRUE)
    ))
  }

  # Dos periodos, uno ilegible: la muestra conserva el legible y la cobertura
  # nombra justo el que se quita.
  dos <- data.frame(
    ini_ok = rep("2020-01-01", 10L),
    fin_ok = rep("2020-01-10", 10L),
    ini_num = rep(45000, 10L),
    fin_num = rep(45001, 10L),
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "dos", dos)
  periodos <- list(
    p_ok = c(inicio = "ini_ok", fin = "fin_ok"),
    p_bad = c(inicio = "ini_num", fin = "fin_num")
  )
  motor <- suppressWarnings(perfilar_dbi(
    con, "dos", fecha = fecha, periodos = periodos, resumen_fechas = TRUE,
    muestra = 10L, max_consultas = 1000
  ))
  expect_false(is.null(motor$perfil_muestra))
  muestra_periodos <- motor$perfil_muestra$general$periodos
  expect_identical(as.character(muestra_periodos$periodo), "p_ok")
  expect_identical(muestra_periodos$n_cerrados_validos, 10)
  cobertura <- motor$resumen_tabla$cobertura
  fila <- cobertura[cobertura$bloque == "perfil_muestra", , drop = FALSE]
  expect_true(nrow(fila) >= 1L)
  expect_match(fila$motivo[[1L]], "`p_bad`", fixed = TRUE)
  expect_false(grepl("`p_ok`", fila$motivo[[1L]], fixed = TRUE))
})

test_that("medir_dbi sigue la precedencia de medir() sin abortar", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-12-03 12:00:00", tz = "UTC")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  mr <- metricas_referencial()
  modelo_ratio <- function(entidad, referencial) {
    modelo(instanciar(
      especializar(mr$RatioCobertura, "M"), entidad, "k",
      referencial = referencial
    ))
  }
  ref_memoria <- referencial(
    data.frame(k = c("c1", "c2"), stringsAsFactors = FALSE),
    clave = "k", completo = TRUE, alcance = "p"
  )
  cobertura_de <- function(medicion) {
    attr(medicion, "cobertura_metricas")
  }

  # La clave toda NULL en una entidad no vacia.
  allna <- data.frame(k = rep(NA_character_, 5L), stringsAsFactors = FALSE)
  DBI::dbWriteTable(con, "d_allna", allna)
  mod <- modelo_ratio("d_allna", ref_memoria)
  motor <- medir_dbi(mod, con, fecha = fecha, estrategia_no_sql = "bloques")
  memoria <- medir(mod, list(d_allna = allna), fecha = fecha)
  expect_identical(as.character(cobertura_de(motor)$estado),
                   as.character(cobertura_de(memoria)$estado))
  expect_identical(cobertura_de(motor)$motivo, cobertura_de(memoria)$motivo)
  expect_match(cobertura_de(motor)$motivo[[1L]],
               "sin valores no nulos", fixed = TRUE)

  # La aplicabilidad deja cero filas.
  con_apli <- data.frame(
    k = c("c1", "c2", "c1", "c2", "c1"), activo = rep(0L, 5L),
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "d_apli", con_apli)
  mod <- modelo_ratio("d_apli", ref_memoria)
  regla <- list(k = ~ activo == 1L)
  motor <- medir_dbi(mod, con, fecha = fecha, aplicabilidad = regla,
                     estrategia_no_sql = "bloques")
  memoria <- medir(mod, list(d_apli = con_apli), fecha = fecha,
                   aplicabilidad = regla)
  expect_identical(as.character(cobertura_de(motor)$estado),
                   as.character(cobertura_de(memoria)$estado))
  expect_identical(cobertura_de(motor)$motivo, cobertura_de(memoria)$motivo)
  expect_match(cobertura_de(motor)$motivo[[1L]],
               "universo aplicable", fixed = TRUE)

  # La entidad y el referencial del motor vacios: primero el referencial sin
  # claves, como en `medir()`.
  DBI::dbExecute(con, "CREATE TABLE d_vacia (k TEXT)")
  DBI::dbExecute(con, "CREATE TABLE ref_vacia (k TEXT)")
  ref_motor <- referencial(DBI::Id("ref_vacia"), clave = "k",
                           completo = TRUE, alcance = "p")
  mod <- modelo_ratio("d_vacia", ref_motor)
  memoria <- medir(
    modelo_ratio("d_vacia", referencial(
      data.frame(k = character(), stringsAsFactors = FALSE),
      clave = "k", completo = TRUE, alcance = "p"
    )),
    list(d_vacia = data.frame(k = character(), stringsAsFactors = FALSE)),
    fecha = fecha
  )
  motor <- medir_dbi(mod, con, fecha = fecha)
  expect_identical(as.character(cobertura_de(motor)$estado),
                   as.character(cobertura_de(memoria)$estado))
  expect_match(cobertura_de(motor)$motivo[[1L]], "no tiene claves",
               fixed = TRUE)
  expect_match(cobertura_de(memoria)$motivo[[1L]], "no tiene claves",
               fixed = TRUE)
  expect_false(grepl("cero filas", cobertura_de(motor)$motivo[[1L]],
                     fixed = TRUE))
})

test_that("perfilar() omite un periodo ilegible solo con la instruccion interna", {
  skip_on_cran()
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  periodo <- c(inicio = "ini", fin = "fin")
  ilegible <- data.frame(
    ini = rep("2020-01-01", 10L),
    fin = c(rep("2020-01-10", 7L), rep("no_fecha", 3L)),
    stringsAsFactors = FALSE
  )
  # Sin la instruccion, el error publico de siempre.
  expect_error(
    perfilar(ilegible, fecha = fecha, periodos = periodo,
             analizar_dependencias = FALSE),
    "Las columnas de un periodo deben ser fechas", fixed = TRUE
  )
  attr(ilegible, "lupa_omitir_periodos_ilegibles_dbi") <- TRUE
  perfil <- perfilar(ilegible, fecha = fecha, periodos = periodo,
                     analizar_dependencias = FALSE)
  expect_true(is.null(perfil$general$periodos))
  omitidos <- attr(perfil, "lupa_periodos_omitidos_dbi", exact = TRUE)
  expect_true(is.data.frame(omitidos) && nrow(omitidos) == 1L)
  expect_identical(as.character(omitidos$periodo), "periodo")
  expect_match(omitidos$columnas, "fin", fixed = TRUE)

  # La misma instruccion con filas legibles calcula el periodo.
  legible <- data.frame(
    ini = rep("2020-01-01", 10L),
    fin = rep("2020-01-10", 10L),
    stringsAsFactors = FALSE
  )
  attr(legible, "lupa_omitir_periodos_ilegibles_dbi") <- TRUE
  perfil <- perfilar(legible, fecha = fecha, periodos = periodo,
                     analizar_dependencias = FALSE)
  expect_identical(perfil$general$periodos$n_cerrados_validos, 10)
})

test_that("el spool no decide los periodos sobre la muestra del motor", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  n <- 100L
  datos <- data.frame(
    id = seq_len(n),
    ini = rep("2020-01-01", n),
    fin = c(rep("2020-01-10", 81L), rep("no_fecha", 19L)),
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "t_spool", datos)
  periodo <- c(inicio = "ini", fin = "fin")
  # La muestra recortada cambia con el muestreo del motor: en ninguna de las
  # corridas puede perderse `perfil_muestra` por un periodo ilegible.
  for (k in seq_len(30L)) {
    perfil <- suppressWarnings(perfilar_dbi(
      con, "t_spool", fecha = fecha, periodos = periodo, resumen_fechas = TRUE,
      universo = "muestra_motor", muestra_motor = n, muestra = 4L,
      bloque_muestra = "con_muestra", max_consultas = 1000
    ))
    expect_false(is.null(perfil$perfil_muestra), label = paste("corrida", k))
  }
})

test_that("la aplicabilidad resuelta antes de decidir los periodos", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  datos <- data.frame(
    estado = c(rep("cerrado", 3L), rep("abierto", 7L)),
    otro = seq_len(10L),
    ini = sprintf("2024-01-%02d", seq_len(10L)),
    fin = c("2024-02-01", "2024-02-02", "2024-02-03", rep("EN_CURSO", 7L)),
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "t_apl_orden", datos)
  periodo <- list(inicio = "ini", fin = "fin")
  reglas <- list(
    otro = ~ ifelse(estado == "cerrado", 1L, 0L),
    fin = ~ estado == "cerrado"
  )
  vias <- list(
    normal = list(muestra = 50L),
    spool = list(
      universo = "muestra_motor", bloque_muestra = "con_muestra",
      muestra_motor = 10L, muestra = 10L
    )
  )
  for (via in names(vias)) {
    perfil <- suppressWarnings(do.call(perfilar_dbi, c(
      list(con, "t_apl_orden", periodos = periodo,
           aplicabilidad = reglas, fecha = fecha, max_consultas = 1000),
      vias[[via]]
    )))
    expect_false(is.null(perfil$perfil_muestra), label = via)
    periodos <- perfil$perfil_muestra$general$periodos
    expect_identical(as.character(periodos$estado), "calculado", label = via)
    expect_identical(periodos$n_cerrados_validos, 3, label = via)
    cobertura <- perfil$resumen_tabla$cobertura
    if (is.data.frame(cobertura) && nrow(cobertura)) {
      expect_false(any(grepl(
        "no se lee como fecha en la muestra", cobertura$motivo, fixed = TRUE
      )), label = via)
    }
  }
})

test_that("columnas_codigo no pisa un estado que no afirma una cifra", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  datos <- data.frame(
    cod = seq_len(10L),
    txt = as.character(c(rep(5L, 9L), 999L)),
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "t_cod", datos)

  basicos <- suppressWarnings(perfilar_dbi(
    con, "t_cod", fecha = fecha, columnas_codigo = c("cod", "txt"),
    metricas = "basicos", muestra = 10L, max_consultas = 1000
  ))
  estados <- .estados_texto_dbi(basicos, "cod")
  expect_identical(unname(estados[["mediana"]]), "no_solicitado")
  expect_identical(unname(estados[["desvio"]]), "no_solicitado")

  privado <- suppressWarnings(perfilar_dbi(
    con, "t_cod", fecha = fecha, columnas_codigo = c("cod", "txt"),
    incluir_valores = FALSE, muestra = 10L, max_consultas = 1000
  ))
  sql <- privado$resumen_tabla$sql
  fila <- sql[as.character(sql$columna) == "txt" &
                as.character(sql$metrica) == "mediana", , drop = FALSE]
  expect_identical(as.character(fila$estado), "omitido_por_privacidad")
})

test_that("con las magnitudes privadas el texto publica la cuenta de la memoria", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  datos <- data.frame(
    num = c(0, 1, 2, 3, 4, 5, 6),
    txt = c("0", "1", "2", "3", "4", "5", "6"),
    stringsAsFactors = FALSE
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t_priv", datos)
  perfil <- suppressWarnings(perfilar_dbi(
    con, "t_priv", fecha = fecha, incluir_valores = FALSE,
    metricas = "mediana", cadenas_ausencia = "999",
    sentinelas_numericos = 999, muestra = 7L, max_consultas = 1000
  ))
  columnas <- perfil$resumen_tabla$columnas
  fila <- columnas[as.character(columnas$columna) == "txt", , drop = FALSE]
  # Se leyeron todos los valores: ninguno quedo afuera, como en la memoria.
  expect_identical(as.numeric(fila$n_valores_excluidos_resumen[[1L]]), 0)
  sql <- perfil$resumen_tabla$sql
  privadas <- sql[as.character(sql$columna) == "txt" &
                    as.character(sql$estado) == "omitido_por_privacidad", ,
                  drop = FALSE]
  expect_true(nrow(privadas) >= 1L)
  expect_true(all(is.na(privadas$sql)))
  expect_true(all(is.na(privadas$consulta_id)))
})

test_that("un centinela por encima del limite no vuelve categorica la columna", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  n <- 100001L
  datos <- data.frame(
    t_sin_sent = c(rep("10", n %/% 2L), rep("20", n - n %/% 2L - 1L), "SIN"),
    t_con_def = c(rep("10", n %/% 2L), rep("20", n - n %/% 2L - 2L),
                  "-999", "SIN"),
    stringsAsFactors = FALSE
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t_big_sent", datos)
  perfil <- suppressWarnings(perfilar_dbi(
    con, "t_big_sent", fecha = fecha, cadenas_ausencia = "SIN",
    sentinelas_numericos = -999, universo = "tabla_completa",
    muestra = 1000L, max_consultas = 1000
  ))
  # La proporcion de numeros es concluyente: las magnitudes salen exactas de
  # los pares y el centinela declarado solo se excluye.
  expect_identical(unique(.estados_texto_dbi(perfil, "t_sin_sent")),
                   "calculado")
  expect_identical(unique(.estados_texto_dbi(perfil, "t_con_def")),
                   "calculado")
  sin <- .fila_texto_dbi(perfil, "t_sin_sent")
  con_def <- .fila_texto_dbi(perfil, "t_con_def")
  expect_equal(sin$minimo, 10)
  expect_equal(sin$maximo, 20)
  expect_equal(sin$media, 15)
  expect_equal(sin$mediana, 15)
  expect_equal(sin$n_valores_excluidos_resumen, 1)
  expect_equal(con_def$minimo, 10)
  expect_equal(con_def$maximo, 20)
  expect_equal(con_def$n_valores_excluidos_resumen, 2)
})

test_that("por encima del limite no se reconstruye la columna entera", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  n <- 100001L
  datos <- data.frame(
    t = rep(c("5", "6", "7", "8", "9", "S/D"), length.out = n),
    y = rep(c(5, 6, 7, 8, 9), length.out = n),
    stringsAsFactors = FALSE
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t_memoria", datos)
  # La inferencia mira una muestra del tamano de `perfilar()` y nada lee la
  # columna entera.
  largos <- integer()
  original <- .inferir_tipo_interno
  local_mocked_bindings(
    .inferir_tipo_interno = function(x, ...) {
      largos <<- c(largos, length(x))
      original(x, ...)
    },
    .package = "lupa"
  )
  perfil <- suppressWarnings(perfilar_dbi(
    con, "t_memoria", fecha = fecha, cadenas_ausencia = "S/D",
    universo = "tabla_completa", muestra = 1000L, max_consultas = 1000
  ))
  limite <- .filas_regla_columna_ausencia_dbi(2L)
  # Con la decision lejos de todo umbral la muestra no hace falta: puede no
  # haber ninguna inferencia, pero ninguna recibe mas de `limite` valores.
  expect_true(all(largos <= limite))
  expect_identical(unique(.estados_texto_dbi(perfil, "t")), "calculado")
})

test_that("por encima del limite la evidencia numerica usa los pares", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  n <- 100001L
  datos <- data.frame(
    fp = c(rep("ACTIVO", 83000L), as.character(seq_len(17001L))),
    fn = c(rep(c("10", "20"), length.out = 95000L),
           paste0("err_", seq_len(5001L))),
    stringsAsFactors = FALSE
  )
  memoria <- suppressWarnings(perfilar(
    datos, fecha = fecha, cadenas_ausencia = "S/D",
    analizar_dependencias = FALSE
  ))
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", datos)
  perfil <- suppressWarnings(perfilar_dbi(
    con, "t", fecha = fecha, cadenas_ausencia = "S/D",
    universo = "tabla_completa", muestra = 1000L, max_consultas = 1000
  ))
  expect_identical(unique(.estados_texto_dbi(perfil, "fp")), "no_aplica")
  expect_identical(unique(.estados_texto_dbi(perfil, "fn")), "calculado")
  obtenido <- .fila_texto_dbi(perfil, "fn")
  esperado <- .fila_texto_dbi(memoria, "fn")
  expect_equal(obtenido, esperado, ignore_attr = TRUE)
  expect_equal(obtenido$media, 15)
  expect_equal(obtenido$mediana, 15)
  expect_equal(obtenido$n_valores_excluidos_resumen, 5001)
})

test_that("la cota de cardinalidad se declara con evidencia de numero", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  # Dos textos mas que la cota lee: quedan filas sin leer. (Con todas las
  # filas leidas se decide con todas: ver la prueba de los pares completos.)
  datos <- data.frame(
    t = c(as.character(seq_len(100001L)), "S/D", "x_1", "x_2"),
    stringsAsFactors = FALSE
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", datos)
  perfil <- suppressWarnings(perfilar_dbi(
    con, "t", fecha = fecha, cadenas_ausencia = "S/D",
    universo = "tabla_completa", muestra = 1000L, max_consultas = 1000
  ))
  expect_identical(unique(.estados_texto_dbi(perfil, "t")), "no_disponible")
  motivos <- perfil$resumen_tabla$sql$motivo[
    as.character(perfil$resumen_tabla$sql$columna) == "t"
  ]
  expect_true(any(grepl("cota", motivos, fixed = TRUE)))
  fila <- perfil$resumen_tabla$sql[
    as.character(perfil$resumen_tabla$sql$columna) == "t" &
      as.character(perfil$resumen_tabla$sql$metrica) ==
        "n_faltantes_disfrazados", , drop = FALSE
  ]
  expect_identical(as.character(fila$estado), "no_disponible")
})

test_that("columnas_codigo sigue la precedencia de los estados en el spool", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  datos <- data.frame(
    num_ok = c(1:18, NA, NA) * 1.0,
    txt_ok = c(as.character(1:18), "SIN_DATO", NA),
    stringsAsFactors = FALSE
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", datos)
  perfil <- suppressWarnings(perfilar_dbi(
    con, "t", fecha = fecha, columnas_codigo = c("num_ok", "txt_ok"),
    cadenas_ausencia = "SIN_DATO", universo = "muestra_motor",
    bloque_muestra = "con_muestra", muestra_motor = 20L, muestra = 20L,
    max_consultas = 1000
  ))
  # Las dos columnas tienen valores y el spool publica sus extremos como
  # cifras: el texto numerico tambien lleva el motivo del codigo.
  motivos <- c(num_ok = "columnas_codigo", txt_ok = "columnas_codigo")
  for (campo in names(motivos)) {
    estados <- .estados_texto_dbi(perfil, campo)
    expect_identical(unname(estados[c("media", "mediana", "desvio")]),
                     rep("no_aplica", 3L), label = campo)
    filas <- perfil$resumen_tabla$sql[
      as.character(perfil$resumen_tabla$sql$columna) == campo &
        as.character(perfil$resumen_tabla$sql$metrica) == "media", ,
      drop = FALSE
    ]
    expect_match(filas$motivo[[1L]], motivos[[campo]], fixed = TRUE,
                 label = campo)
  }
})

test_that("la cuenta de excluidos sigue a la hermana con todos los centinelas", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  datos <- data.frame(
    num_sent = c(rep(-999, 18), NA, NA),
    txt_sent = c(rep("-999", 16), "SIN_DATO", "SIN_DATO", NA, NA),
    stringsAsFactors = FALSE
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", datos)
  for (codigo in list(character(), c("num_sent", "txt_sent"))) {
    perfil <- suppressWarnings(perfilar_dbi(
      con, "t", fecha = fecha, sentinelas_numericos = -999,
      cadenas_ausencia = "SIN_DATO", columnas_codigo = codigo,
      universo = "tabla_completa", muestra = 50L, max_consultas = 1000
    ))
    columnas <- perfil$resumen_tabla$columnas
    excluidos <- stats::setNames(
      as.numeric(columnas$n_valores_excluidos_resumen),
      as.character(columnas$columna)
    )
    expect_equal(unname(excluidos[c("num_sent", "txt_sent")]),
                 c(18, 18), label = paste(codigo, collapse = ","))
  }
})

test_that("las filas privadas de texto no llevan id_consulta", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  datos <- data.frame(
    num = c(1:18, NA, NA) * 1.0,
    txt = c(as.character(1:18), "SIN_DATO", NA),
    stringsAsFactors = FALSE
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", datos)
  perfil <- suppressWarnings(perfilar_dbi(
    con, "t", fecha = fecha, incluir_valores = FALSE,
    cadenas_ausencia = "SIN_DATO", universo = "tabla_completa",
    muestra = 50L, max_consultas = 1000
  ))
  sql <- perfil$resumen_tabla$sql
  privadas <- sql[as.character(sql$estado) == "omitido_por_privacidad", ,
                  drop = FALSE]
  expect_true(nrow(privadas) >= 1L)
  expect_true(all(is.na(privadas$sql)))
  expect_true(all(is.na(privadas$consulta_id)))
  expect_true(all(is.na(privadas$id_consulta)))
})

test_that("el spool de una tabla vacia conserva la clase de las fechas", {
  skip_on_cran()
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  periodo <- c(inicio = "ini_d", fin = "fin_d")
  probar <- function(con, etiqueta, cerrar) {
    DBI::dbExecute(con, "CREATE TABLE t_vacia (id INTEGER, ini_d DATE, fin_d DATE)")
    memoria <- suppressWarnings(perfilar(
      DBI::dbReadTable(con, "t_vacia"), fecha = fecha, periodos = periodo,
      analizar_dependencias = FALSE
    ))
    perfil <- suppressWarnings(perfilar_dbi(
      con, "t_vacia", fecha = fecha, universo = "muestra_motor",
      bloque_muestra = "con_muestra", muestra_motor = 20L, muestra = 10L,
      periodos = periodo, max_consultas = 1000
    ))
    expect_false(is.null(perfil$perfil_muestra), label = etiqueta)
    expect_identical(
      perfil$perfil_muestra$general$periodos$n,
      memoria$general$periodos$n, label = etiqueta
    )
    expect_identical(
      perfil$perfil_muestra$general$periodos$estado,
      memoria$general$periodos$estado, label = etiqueta
    )
    expect_false(any(perfil$resumen_tabla$cobertura$estado == "degradado"),
                 label = etiqueta)
    cerrar()
  }
  if (requireNamespace("RSQLite", quietly = TRUE)) {
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:", extended_types = TRUE)
    probar(con, "sqlite", function() DBI::dbDisconnect(con))
  }
  if (requireNamespace("duckdb", quietly = TRUE)) {
    con <- DBI::dbConnect(.duckdb_prueba(), dbdir = ":memory:")
    probar(con, "duckdb", function() DBI::dbDisconnect(con, shutdown = TRUE))
  }
})

test_that("la aplicabilidad se resuelve tambien sobre la materializacion completa", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  datos <- data.frame(
    id = 1:100,
    estado = c(rep("ok", 98L), "raro", "raro"),
    otro = 1:100,
    stringsAsFactors = FALSE
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t_raro", datos)
  reglas <- list(otro = ~ ifelse(estado == "raro", 1L, TRUE))
  for (k in seq_len(20L)) {
    perfil <- suppressWarnings(perfilar_dbi(
      con, "t_raro", fecha = fecha, universo = "muestra_motor",
      bloque_muestra = "con_muestra", muestra_motor = 100L, muestra = 10L,
      aplicabilidad = reglas, max_consultas = 1000
    ))
    expect_false(is.null(perfil$perfil_muestra), label = paste("corrida", k))
    expect_true(is.finite(perfil$resumen_tabla$columnas$n[[1L]]),
                label = paste("corrida", k))
    cobertura <- perfil$resumen_tabla$cobertura
    expect_true(any(grepl("no da un valor l\u00f3gico", cobertura$motivo,
                          fixed = TRUE)), label = paste("corrida", k))
  }
})

test_that("el atributo interno no viaja en perfil_muestra", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  datos <- data.frame(
    id = 1:60,
    ini = rep("2024-01-01", 60),
    fin_ok = rep("2024-01-10", 60),
    fin_mal = rep("no_fecha", 60),
    stringsAsFactors = FALSE
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", datos)
  periodos <- list(
    ok = list(inicio = "ini", fin = "fin_ok"),
    mal = list(inicio = "ini", fin = "fin_mal")
  )
  vias <- list(
    normal = list(universo = "tabla_completa", muestra = 30L),
    spool = list(universo = "muestra_motor", bloque_muestra = "con_muestra",
                 muestra_motor = 40L, muestra = 20L)
  )
  for (via in names(vias)) {
    perfil <- suppressWarnings(do.call(perfilar_dbi, c(
      list(con, "t", fecha = fecha, periodos = periodos), vias[[via]]
    )))
    expect_null(attr(perfil$perfil_muestra, "lupa_periodos_omitidos_dbi",
                     exact = TRUE), label = via)
    expect_false(is.null(perfil$perfil_muestra$general$periodos),
                 label = via)
  }
})

# Por encima del limite de filas: la decision de tipo con una muestra uniforme,
# solo lo que no depende de la muestra, las cifras de la memoria bit a bit y
# los estados con una sola precedencia.

.limite_texto_dbi <- function(limite) {
  testthat::local_mocked_bindings(
    .filas_regla_columna_ausencia_dbi = function(n_columnas) limite,
    .package = "lupa", .env = parent.frame()
  )
}

.perfiles_texto_dbi <- function(con, tabla, ...) {
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  list(
    dbi = suppressWarnings(perfilar_dbi(
      con, tabla, fecha = fecha, universo = "tabla_completa",
      muestra = 1000L, max_consultas = 1000, ...
    )),
    memoria = suppressWarnings(perfilar(
      DBI::dbReadTable(con, tabla), fecha = fecha,
      analizar_dependencias = FALSE, ...
    ))
  )
}

# Las cifras de la fila como dobles: la columna de excluidos es `integer` en la
# memoria y `double` en el resumen SQL; los valores se comparan bit a bit.
.cifras_texto_iguales_dbi <- function(dbi, memoria, label = NULL) {
  dobles <- function(perfil) {
    vapply(.fila_texto_dbi(perfil), function(v) as.numeric(v[[1L]]),
           numeric(1L))
  }
  expect_identical(dobles(dbi), dobles(memoria), label = label)
}

test_that("un entero de texto fuera de precision por encima del limite no publica cifras", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  .limite_texto_dbi(1000)
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(t = c(
    rep("9007199254740993", 700L), rep("9007199254740994", 700L),
    rep("9007199254740995", 700L)
  ), stringsAsFactors = FALSE))
  p <- .perfiles_texto_dbi(con, "t", cadenas_ausencia = "S/D")
  estados <- .estados_texto_dbi(p$dbi, "t")
  expect_identical(
    unname(estados[c("minimo", "maximo", "media", "mediana", "desvio")]),
    rep("no_disponible", 5L)
  )
  expect_identical(unname(estados[c("n_ceros", "n_negativos")]),
                   rep("calculado", 2L))
  sql <- p$dbi$resumen_tabla$sql
  expect_match(sql$motivo[sql$columna == "t" & sql$metrica == "minimo"],
               "omitidos_precision", fixed = TRUE)
  expect_identical(
    as.character(p$memoria$columnas$estado_resumen_cuantitativo),
    "omitidos_precision"
  )
  .cifras_texto_iguales_dbi(p$dbi, p$memoria)
})

test_that("un byte UTF-8 invalido no aborta el texto numerico", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(
    t = c(rep(c("1.5", "2.5"), 9L), "S/D", "x"), stringsAsFactors = FALSE
  ))
  DBI::dbExecute(con, "UPDATE t SET t = CAST(X'636166E9' AS TEXT) WHERE t = 'x'")
  p <- .perfiles_texto_dbi(con, "t", cadenas_ausencia = "S/D")
  expect_identical(unique(.estados_texto_dbi(p$dbi, "t")), "calculado")
  .cifras_texto_iguales_dbi(p$dbi, p$memoria)
})

test_that("la fecha de una tabla vacia conserva el largo", {
  expect_identical(.segundos_fecha_dbi(numeric(), "fecha"), numeric())
  expect_identical(.segundos_fecha_dbi(NULL, "fecha"), NA_real_)
  datos <- data.frame(d1 = numeric(), d2 = numeric())
  prototipo <- data.frame(d1 = as.Date(character()), d2 = as.Date(character()))
  convertidos <- .convertir_periodos_muestra_dbi(
    datos, c("d1", "d2"), prototipo, c(d1 = "DATE", d2 = "DATE"),
    list(p = list(inicio = "d1", fin = "d2"))
  )
  expect_identical(nrow(convertidos), 0L)
  expect_s3_class(convertidos$d1, "Date")
})

test_that("columnas_codigo se declara una vez en la cobertura de cada via", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(cod = rep(1:30, 2L), v = 1:60))
  vias <- list(
    directa = list(),
    spool = list(universo = "muestra_motor", bloque_muestra = "con_muestra",
                 muestra_motor = 40L, muestra = 20L),
    bloques = list(bloque_filas = 10L)
  )
  for (via in names(vias)) {
    perfil <- suppressWarnings(do.call(perfilar_dbi, c(
      list(con, "t", fecha = fecha, columnas_codigo = "cod",
           max_consultas = 1000), vias[[via]]
    )))
    cobertura <- perfil$resumen_tabla$cobertura
    filas <- grepl("columnas_codigo", as.character(cobertura$motivo),
                   fixed = TRUE)
    expect_identical(sum(filas), 1L, label = via)
  }
})

test_that("la decision de tipo sigue a perfilar() con codigos y coma decimal", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  .limite_texto_dbi(1000)
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # Codigos con cero inicial, cuatro filas cada uno: la muestra ve el 68 % de
  # valores distintos y no el 100 % de una rejilla, asi que no es un
  # identificador.
  DBI::dbWriteTable(con, "codigos", data.frame(
    t = c(rep(sprintf("%06d", seq_len(1000L)), each = 4L), "S/D"),
    stringsAsFactors = FALSE
  ))
  p <- .perfiles_texto_dbi(con, "codigos", cadenas_ausencia = "S/D")
  expect_identical(as.character(p$memoria$columnas$tipo_inferido), "entero")
  expect_identical(unique(.estados_texto_dbi(p$dbi, "t")), "calculado")
  .cifras_texto_iguales_dbi(p$dbi, p$memoria)
  # Dos `1,5` deciden la convencion de la columna entera aunque la muestra no
  # los vea: `1.500` se lee mil quinientos, como en la memoria.
  DBI::dbWriteTable(con, "coma", data.frame(
    t = c(rep("1.500", 3997L), "1,5", "1,5", "S/D"), stringsAsFactors = FALSE
  ))
  p <- .perfiles_texto_dbi(con, "coma", cadenas_ausencia = "S/D")
  expect_identical(as.character(p$memoria$columnas$tipo_inferido), "doble")
  expect_identical(unique(.estados_texto_dbi(p$dbi, "t")), "calculado")
  .cifras_texto_iguales_dbi(p$dbi, p$memoria)
})

test_that("lo que depende de la muestra se declara con la causa", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  .limite_texto_dbi(1000)
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # Un 80 % justo de numeros, y una bandera 0/1 con dos `si`/`no` que la
  # muestra puede tocar o no: las dos dependen de que filas caen. Una cadena
  # declarada no vota el tipo: con `S/D` en lugar de `nota`, la columna es de
  # numeros con cualquier muestra.
  DBI::dbWriteTable(con, "t", data.frame(
    umbral = c(rep("7", 1600L), rep("nota", 400L)),
    bandera = c(rep(c("0", "1"), 998L), "si", "no", "S/D", "S/D"),
    declarada = c(rep("7", 1600L), rep("S/D", 400L)),
    stringsAsFactors = FALSE
  ))
  p <- .perfiles_texto_dbi(con, "t", cadenas_ausencia = "S/D")
  sql <- p$dbi$resumen_tabla$sql
  expect_identical(unique(.estados_texto_dbi(p$dbi, "declarada")), "calculado")
  for (campo in c("umbral", "bandera")) {
    expect_identical(unique(.estados_texto_dbi(p$dbi, campo)),
                     "no_disponible", label = campo)
    expect_match(sql$motivo[sql$columna == campo & sql$metrica == "media"],
                 "depende de qu\u00e9 filas caen", fixed = TRUE)
  }
  expect_match(sql$motivo[sql$columna == "umbral" & sql$metrica == "media"],
               "umbral del 80 %", fixed = TRUE)
  expect_match(sql$motivo[sql$columna == "bandera" & sql$metrica == "media"],
               "literal l\u00f3gico", fixed = TRUE)
})

test_that("la cota de cardinalidad decide lo mismo en todos los motores", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("duckdb")
  # 100.001 enteros y 50.000 notas, una fila cada uno: la memoria lee texto.
  datos <- data.frame(t = c(
    as.character(seq_len(100001L)), sprintf("nota_%05d", seq_len(50000L))
  ), stringsAsFactors = FALSE)
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  estados <- character()
  for (motor in c("sqlite", "duckdb")) {
    con <- if (motor == "sqlite") {
      DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    } else DBI::dbConnect(duckdb::duckdb(), ":memory:")
    DBI::dbWriteTable(con, "t", datos)
    perfil <- suppressWarnings(perfilar_dbi(
      con, "t", fecha = fecha, cadenas_ausencia = "S/D",
      universo = "tabla_completa", muestra = 1000L, max_consultas = 1000
    ))
    sql <- perfil$resumen_tabla$sql
    estados[[motor]] <- unique(.estados_texto_dbi(perfil, "t"))
    expect_match(sql$motivo[sql$columna == "t" & sql$metrica == "media"],
                 "filas restantes fueran n\u00fameros", fixed = TRUE,
                 label = motor)
    DBI::dbDisconnect(con, shutdown = identical(motor, "duckdb"))
  }
  expect_identical(estados[["sqlite"]], estados[["duckdb"]])
  expect_identical(estados[["sqlite"]], "no_disponible")
})

test_that("una regla de aplicabilidad no logica se declara una vez en el spool", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(
    id = seq_len(100L), estado = rep(c("raro", "ok"), 50L),
    otro = as.numeric(seq_len(100L)), stringsAsFactors = FALSE
  ))
  avisos <- character()
  perfil <- withCallingHandlers(
    perfilar_dbi(
      con, "t", fecha = fecha, universo = "muestra_motor",
      bloque_muestra = "con_muestra", muestra_motor = 100L, muestra = 10L,
      aplicabilidad = list(otro = ~ ifelse(estado == "raro", 1L, TRUE)),
      max_consultas = 1000
    ),
    warning = function(w) {
      avisos <<- c(avisos, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  cobertura <- perfil$resumen_tabla$cobertura
  expect_identical(
    sum(grepl("no da un valor", as.character(cobertura$motivo), fixed = TRUE)),
    1L
  )
  expect_identical(sum(grepl("no da un valor", avisos, fixed = TRUE)), 1L)
})

test_that("los estados siguen una sola precedencia en las tres vias", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(
    num_ok = c(rep(c(10, 20), 14L), -999, NA_real_),
    txt_puro = rep(c("A", "B", "C"), 10L),
    num_null = rep(NA_real_, 30L),
    num_sent = rep(-999, 30L),
    num_uno = c(42, rep(NA_real_, 29L)),
    stringsAsFactors = FALSE
  ))
  columnas <- c("num_ok", "txt_puro", "num_null", "num_sent", "num_uno")
  vias <- list(
    directa = list(),
    spool = list(universo = "muestra_motor", bloque_muestra = "con_muestra",
                 muestra_motor = 30L, muestra = 30L),
    bloques = list(bloque_filas = 10L)
  )
  for (via in names(vias)) {
    perfil <- suppressWarnings(do.call(perfilar_dbi, c(
      list(con, "t", fecha = fecha, sentinelas_numericos = -999,
           columnas_codigo = columnas, max_consultas = 1000), vias[[via]]
    )))
    sql <- perfil$resumen_tabla$sql
    motivo <- function(campo, metrica) {
      as.character(sql$motivo[sql$columna == campo & sql$metrica == metrica])
    }
    # El codigo solo explica una columna con valores: una columna de texto,
    # una sin valores o toda de centinelas conserva su causa.
    for (campo in c("txt_puro", "num_null", "num_sent")) {
      expect_false(grepl("columnas_codigo", motivo(campo, "media"),
                         fixed = TRUE), label = paste(via, campo))
    }
    expect_match(motivo("num_ok", "media"), "columnas_codigo", fixed = TRUE,
                 label = via)
    # El codigo va antes que el desvio con un solo valor.
    expect_match(motivo("num_uno", "desvio"), "columnas_codigo",
                 fixed = TRUE, label = via)
  }
})

test_that("cerca del umbral, lejos de la muestra, el tipo se publica", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  .limite_texto_dbi(20000)
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  for (p in c(0.81, 0.85, 0.89)) {
    k <- round(24000 * p)
    DBI::dbWriteTable(con, "t", data.frame(
      t = c(as.character(rep_len(1:900, k)), rep("S/D", 24000L - k)),
      stringsAsFactors = FALSE
    ), overwrite = TRUE)
    perfiles <- .perfiles_texto_dbi(con, "t", cadenas_ausencia = "S/D")
    expect_identical(as.character(perfiles$memoria$columnas$tipo_inferido),
                     "entero", label = p)
    expect_identical(unique(.estados_texto_dbi(perfiles$dbi, "t")),
                     "calculado", label = p)
    .cifras_texto_iguales_dbi(perfiles$dbi, perfiles$memoria, label = p)
  }
})

test_that("media, desvio y mediana son los de la memoria bit a bit", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  .limite_texto_dbi(1000)
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  casos <- list(
    enormes = rep(c("1e307", "2e307", "3e307"), 700L),
    signos = rep(c("-1e300", "1e300", "-1e300"), 700L),
    dieciseis = as.character(4503599627370496 + rep_len(0:499, 2100L)),
    edades = as.character(rep_len(c(18:90, 33, 47), 2100L)),
    dispares = rep(c("-1000", "0.000111", "0.25", "1000"), 525L)
  )
  for (caso in names(casos)) {
    DBI::dbWriteTable(con, "t", data.frame(
      t = c(casos[[caso]], "S/D"), stringsAsFactors = FALSE
    ), overwrite = TRUE)
    p <- .perfiles_texto_dbi(con, "t", cadenas_ausencia = "S/D")
    expect_identical(unique(.estados_texto_dbi(p$dbi, "t")), "calculado",
                     label = caso)
    .cifras_texto_iguales_dbi(p$dbi, p$memoria, label = caso)
  }
})

test_that("la cuenta de excluidos del texto es la de la memoria con metricas parciales", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(
    n = c(1:17 * 1.0, -999, NA, NA),
    t = c(as.character(1:17), "-999", "SIN_DATO", NA),
    stringsAsFactors = FALSE
  ))
  combinaciones <- list(
    c("validos", "mediana"), c("validos", "basicos"),
    c("validos", "basicos", "mediana", "desvio")
  )
  memoria <- suppressWarnings(perfilar(
    DBI::dbReadTable(con, "t"), fecha = fecha, cadenas_ausencia = "SIN_DATO",
    analizar_dependencias = FALSE
  ))$columnas
  de_memoria <- stats::setNames(
    as.numeric(memoria$n_valores_excluidos_resumen),
    as.character(memoria$columna)
  )
  for (metricas in combinaciones) {
    for (privado in c(TRUE, FALSE)) {
      perfil <- suppressWarnings(perfilar_dbi(
        con, "t", fecha = fecha, cadenas_ausencia = "SIN_DATO",
        metricas = metricas, incluir_valores = privado,
        universo = "tabla_completa", muestra = 5L, max_consultas = 1000
      ))
      columnas <- perfil$resumen_tabla$columnas
      excluidos <- stats::setNames(
        as.numeric(columnas$n_valores_excluidos_resumen),
        as.character(columnas$columna)
      )
      etiqueta <- paste(c(metricas, privado), collapse = ",")
      # El texto leyo todos sus valores; la numerica publica la cifra de la
      # memoria o `NA` donde el motor no la establece.
      expect_identical(excluidos[["t"]], de_memoria[["t"]], label = etiqueta)
      expect_true(is.na(excluidos[["n"]]) ||
                    identical(excluidos[["n"]], de_memoria[["n"]]),
                  label = etiqueta)
    }
  }
})

test_that("una columna dispersa toda numerica se publica y una de fechas no", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  .limite_texto_dbi(1000)
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # 400 valores presentes entre 20.000 filas: la muestra ve unos 20, todos del
  # mismo tipo en cualquier muestra.
  vacia <- rep(NA_character_, 19600L)
  DBI::dbWriteTable(con, "t", data.frame(
    numeros = c(as.character(rep_len(1:9, 400L)), vacia),
    fechas = c(rep("20200101", 400L), vacia),
    stringsAsFactors = FALSE
  ))
  p <- .perfiles_texto_dbi(con, "t", cadenas_ausencia = "S/D")
  expect_identical(unique(.estados_texto_dbi(p$dbi, "numeros")), "calculado")
  dobles <- function(fila) {
    vapply(fila, function(v) as.numeric(v[[1L]]), numeric(1L))
  }
  expect_identical(dobles(.fila_texto_dbi(p$dbi, "numeros")),
                   dobles(.fila_texto_dbi(p$memoria, "numeros")))
  expect_identical(as.character(
    p$memoria$columnas$tipo_inferido[p$memoria$columnas$columna == "fechas"]
  ), "fecha")
  expect_identical(unique(.estados_texto_dbi(p$dbi, "fechas")), "no_aplica")
})

test_that("codigos unicos entre nulos son un identificador en toda muestra", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  .limite_texto_dbi(1000)
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(
    t = c(sprintf("%06d", seq_len(500L)), rep(NA_character_, 19500L)),
    stringsAsFactors = FALSE
  ))
  p <- .perfiles_texto_dbi(con, "t", cadenas_ausencia = "S/D")
  expect_identical(as.character(p$memoria$columnas$tipo_inferido),
                   "identificador")
  expect_identical(unique(.estados_texto_dbi(p$dbi, "t")), "no_aplica")
})

test_that("con pares truncados el resto puede imponer la convencion decimal", {
  # 9.000 `1.500` y mil textos leidos dos veces; queda una fila sin leer, que
  # puede ser `1,5` y volver numero a todos los `1.500`.
  valores <- c("1.500", sprintf("abc_%04d", seq_len(1000L)))
  pares <- .pares_texto_canonicos_dbi(valores, c(9000, rep(2, 1000L)))
  decision <- .decision_truncada_texto_dbi(
    pares, n_columna = 11001, limite = 1e5,
    convencion = .convencion_pares_texto_dbi(pares), cota = 1001L
  )
  expect_identical(decision$accion, "no_disponible")
  expect_match(decision$motivo, "convenci\u00f3n decimal", fixed = TRUE)
  # Si ni todos los numeros con cualquier convencion llegan, se conserva.
  pares <- .pares_texto_canonicos_dbi(valores, c(2000, rep(9, 1000L)))
  decision <- .decision_truncada_texto_dbi(
    pares, n_columna = 11001, limite = 1e5,
    convencion = .convencion_pares_texto_dbi(pares), cota = 1001L
  )
  expect_identical(decision$accion, "base")
})

test_that("las cuentas por encima de 2^31 se cuentan en doble", {
  resumen <- .resumen_ponderado_texto_dbi(
    c("0", "-1", "10"), c(3e9, 3e9, 1e9), "entero", "", numeric(), "S/D"
  )
  expect_identical(resumen$n_ceros, 3e9)
  expect_identical(resumen$n_negativos, 3e9)
  fuera <- .extremos_enteros_texto_fuera_de_precision(
    c("0", "-1", "90071992547409930"), "entero", pesos = c(3e9, 3e9, 1)
  )
  expect_identical(fuera$n_ceros, 3e9)
  expect_identical(fuera$n_negativos, 3e9)
})

test_that("con las magnitudes privadas el texto publica los excluidos de la memoria", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(
    n = c(rep(c(10, 20, 30, 40), 40L), rep(-999, 20L), rep(NA_real_, 20L)),
    t = c(rep(c("10", "20", "30", "40"), 40L), rep("-999", 20L),
          rep("S/D", 20L)),
    stringsAsFactors = FALSE
  ))
  perfil <- suppressWarnings(perfilar_dbi(
    con, "t", fecha = fecha, muestra = 50L, incluir_valores = FALSE,
    metricas = c("validos", "mediana"), sentinelas_numericos = -999,
    cadenas_ausencia = "S/D", max_consultas = 1000
  ))
  columnas <- perfil$resumen_tabla$columnas
  excluidos <- stats::setNames(
    as.numeric(columnas$n_valores_excluidos_resumen),
    as.character(columnas$columna)
  )
  # La columna numerica puede guardar infinitos que el resumen no leyo: no
  # establece la cuenta. El texto leyo todos sus valores: 20 centinelas y 20
  # cadenas de ausencia, como la memoria.
  expect_true(is.na(excluidos[["n"]]))
  expect_identical(excluidos[["t"]], 40)
})

test_that("columnas_codigo decide con los valores de la columna y no con lo publicado", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(
    num_ok = c(rep(c(10, 20, 30, 40), 40L), rep(-999, 20L), rep(NA_real_, 20L)),
    txt_ok = c(rep(c("10", "20", "30", "40"), 40L), rep("-999", 20L),
               rep("S/D", 20L)),
    num_uno = c(10, rep(NA_real_, 199L)),
    stringsAsFactors = FALSE
  ))
  motivo <- function(perfil, campo, metrica) {
    sql <- perfil$resumen_tabla$sql
    as.character(sql$motivo[sql$columna == campo & sql$metrica == metrica])
  }
  # Spool, privado y sin `basicos`: el desvio de una columna numerica comun.
  p <- suppressWarnings(perfilar_dbi(
    con, "t", fecha = fecha, universo = "muestra_motor",
    bloque_muestra = "con_muestra", muestra_motor = 200L, muestra = 50L,
    columnas_codigo = "num_ok", incluir_valores = FALSE,
    metricas = c("validos", "desvio"), cadenas_ausencia = "S/D",
    sentinelas_numericos = -999, max_consultas = 1000
  ))
  expect_match(motivo(p, "num_ok", "desvio"), "columnas_codigo", fixed = TRUE)
  # El codigo va antes que el desvio con un solo valor, tambien sin `basicos`.
  p <- suppressWarnings(perfilar_dbi(
    con, "t", fecha = fecha, muestra = 50L, columnas_codigo = "num_uno",
    metricas = c("validos", "desvio"), cadenas_ausencia = "S/D",
    sentinelas_numericos = -999, max_consultas = 1000
  ))
  expect_match(motivo(p, "num_uno", "desvio"), "columnas_codigo",
               fixed = TRUE)
  # Spool por omision con un texto numerico declarado codigo: su minimo se
  # publica, y la media, la cobertura y el estado dicen lo mismo.
  p <- suppressWarnings(perfilar_dbi(
    con, "t", fecha = fecha, universo = "muestra_motor",
    bloque_muestra = "con_muestra", muestra_motor = 200L, muestra = 50L,
    columnas_codigo = "txt_ok", cadenas_ausencia = "S/D",
    sentinelas_numericos = -999, max_consultas = 1000
  ))
  columnas <- p$resumen_tabla$columnas
  expect_false(is.na(columnas$minimo[columnas$columna == "txt_ok"]))
  expect_match(motivo(p, "txt_ok", "media"), "columnas_codigo", fixed = TRUE)
  cobertura <- p$resumen_tabla$cobertura
  expect_identical(sum(as.character(cobertura$elemento) == "txt_ok" &
    grepl("columnas_codigo", as.character(cobertura$motivo), fixed = TRUE)),
    1L)
})

test_that("una letra suelta cuyo par puede no caer en la muestra se declara", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  .limite_texto_dbi(3000)
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # `S` es un literal logico solo si alguno de los dos `N` cae en la muestra:
  # con ellos la columna es logica, sin ellos entera. Los `true` caen seguro.
  DBI::dbWriteTable(con, "t", data.frame(t = c(
    rep("0", 1550L), rep("1", 1550L), rep("2", 160L), rep("S", 730L),
    rep("true", 15L), "N", "N"
  ), stringsAsFactors = FALSE))
  p <- .perfiles_texto_dbi(con, "t", cadenas_ausencia = "S/D")
  expect_identical(unique(.estados_texto_dbi(p$dbi, "t")), "no_disponible")
  sql <- p$dbi$resumen_tabla$sql
  expect_match(sql$motivo[sql$columna == "t" & sql$metrica == "media"],
               "literal l\u00f3gico", fixed = TRUE)
})

test_that("los motivos con miles no avisan", {
  # `format()` con el punto de miles y el punto decimal por omision avisaba en
  # cada motivo; con `warn = 2` abortaba el perfil.
  valores <- c("1.500", sprintf("abc_%04d", seq_len(1000L)))
  pares <- .pares_texto_canonicos_dbi(valores, c(9000, rep(2, 1000L)))
  expect_no_warning(decision <- .decision_truncada_texto_dbi(
    pares, n_columna = 11001, limite = 1e5,
    convencion = .convencion_pares_texto_dbi(pares), cota = 1001L
  ))
  expect_match(decision$motivo, "11.001 filas", fixed = TRUE)
  pares <- .pares_texto_canonicos_dbi(valores, c(2000, rep(9, 1000L)))
  expect_no_warning(.decision_truncada_texto_dbi(
    pares, n_columna = 11001, limite = 1e5,
    convencion = .convencion_pares_texto_dbi(pares), cota = 1001L
  ))
  decision <- .decision_tipo_pares_dbi(
    c("0", "1", "abc"), c(400000, 400000, 200000), 1e5, ""
  )
  expect_no_warning(motivo <- .motivo_decision_muestra_texto_dbi(decision))
  expect_match(motivo, "1.000.000 filas", fixed = TRUE)
})

test_that("una letra suelta y su par cuentan juntas mayusculas y minusculas", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  .limite_texto_dbi(3000)
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # Quince filas de cada caja: ninguna sola cae segura en la mitad de la
  # columna, las treinta de cada letra si. La memoria lee un logico.
  DBI::dbWriteTable(con, "t", data.frame(t = c(
    rep("0", 2900L), rep("1", 2900L), rep("2", 140L),
    rep("S", 15L), rep("s", 15L), rep("N", 15L), rep("n", 15L)
  ), stringsAsFactors = FALSE))
  p <- .perfiles_texto_dbi(con, "t", cadenas_ausencia = "S/D")
  expect_identical(
    p$memoria$columnas$tipo_inferido[p$memoria$columnas$columna == "t"],
    "logico"
  )
  expect_identical(unique(.estados_texto_dbi(p$dbi, "t")), "no_aplica")
})

test_that("la proporcion de distintos decide con cotas del muestreo exacto", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  .limite_texto_dbi(9900)
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # Una forma repetida 987 veces entre 9.013 codigos unicos, muestra de 9.900
  # filas: aun si caen las 987, los distintos superan el 90 %. Es un
  # identificador con cualquier muestra.
  unicos <- c("00000", sprintf("%05d", seq_len(9013L)))
  DBI::dbWriteTable(con, "t", data.frame(
    t = c(rep(unicos[[1L]], 987L), unicos[-1L]), stringsAsFactors = FALSE
  ))
  p <- .perfiles_texto_dbi(con, "t", cadenas_ausencia = "S/D")
  expect_identical(
    p$memoria$columnas$tipo_inferido[p$memoria$columnas$columna == "t"],
    "identificador"
  )
  expect_identical(unique(.estados_texto_dbi(p$dbi, "t")), "no_aplica")
  # Una forma repetida 80 veces entre 4.244 codigos y 10^7 filas: la
  # probabilidad exacta de que la muestra la toque seis veces o mas, y vea
  # menos del 90 % de distintos, es 2,4e-4. No es despreciable.
  codigos <- sprintf("%06d", seq_len(4245L))
  decision <- .decision_tipo_pares_dbi(
    c(codigos, NA), c(80, rep(1, 4244L), 1e7 - 4324), 1e5, ""
  )
  expect_true("distintos" %in% decision$causas)
})

test_that("las fechas se cuentan con mas filas que un integer", {
  decision <- .decision_tipo_pares_dbi(c("1", "2"), c(1.5e9, 1.5e9), 1e5, "")
  expect_identical(decision$tipos, "entero")
  expect_false("fecha" %in% decision$causas)
  formatos <- .detectar_formatos_fecha_interno(
    c("2020-01-01", "2020-01-02"), muestra = Inf, pesos_formas = c(1.5e9, 1.5e9)
  )
  expect_identical(attr(formatos, "compatibles"), 3e9)
  expect_identical(formatos$n[[1L]], 3e9)
})

test_that("con todas las filas leidas los pares no estan truncados", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # 100.001 enteros distintos: la consulta de la cota los lee todos.
  DBI::dbWriteTable(con, "t", data.frame(
    t = as.character(seq_len(100001L)), stringsAsFactors = FALSE
  ))
  p <- .perfiles_texto_dbi(con, "t", cadenas_ausencia = "S/D")
  expect_true(all(.estados_texto_dbi(p$dbi, "t") == "calculado"))
  .cifras_texto_iguales_dbi(p$dbi, p$memoria)
})

test_that("el estado de cada magnitud sale de lo que la columna es", {
  skip_on_cran()
  skip_if_not_installed("duckdb")
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  n <- 200L
  DBI::dbWriteTable(con, "base", data.frame(
    num_uno = c(10, rep(NA_real_, n - 1L)),
    txt_uno = c("10", rep(NA_character_, n - 1L)),
    txt_prec = rep(c("9007199254740993", "9007199254740995"), length.out = n),
    num_na = rep(NA_real_, n),
    num_sent_all = rep(-999, n), txt_sent_all = rep("-999", n),
    fecha_col = as.Date("2020-01-01") + seq_len(n) - 1L,
    stringsAsFactors = FALSE
  ))
  DBI::dbExecute(con, paste(
    "CREATE TABLE t AS SELECT *, CAST(9007199254740993 AS BIGINT) +",
    "(row_number() OVER () % 2) * 2 AS big_prec FROM base"
  ))
  perfil <- function(...) suppressWarnings(perfilar_dbi(
    con, "t", fecha = fecha, muestra = 50L, cadenas_ausencia = "S/D",
    sentinelas_numericos = -999, max_consultas = 1000, ...
  ))
  spool <- function(...) perfil(
    universo = "muestra_motor", bloque_muestra = "con_muestra",
    muestra_motor = 200L, ...
  )
  motivo <- function(p, campo, metrica) {
    sql <- p$resumen_tabla$sql
    as.character(sql$motivo[sql$columna == campo & sql$metrica == metrica])
  }
  estado <- function(p, campo, metrica) {
    sql <- p$resumen_tabla$sql
    as.character(sql$estado[sql$columna == campo & sql$metrica == metrica])
  }
  codigos <- c("num_uno", "txt_uno", "txt_prec", "big_prec")
  # Sin `validos` pedido el codigo va antes que el desvio con un valor y que
  # la cifra que no llega.
  p <- perfil(metricas = "desvio", columnas_codigo = codigos)
  for (campo in codigos) {
    expect_match(motivo(p, campo, "desvio"), "columnas_codigo", fixed = TRUE,
                 label = campo)
  }
  p <- perfil(metricas = c("basicos", "desvio"), columnas_codigo = "big_prec")
  expect_match(motivo(p, "big_prec", "media"), "columnas_codigo", fixed = TRUE)
  # En el spool, una fecha declarada codigo conserva su desvio.
  p <- spool(columnas_codigo = c("fecha_col", "num_uno"))
  columnas <- p$resumen_tabla$columnas
  expect_false(is.na(columnas$desvio[columnas$columna == "fecha_col"]))
  expect_false(grepl("columnas_codigo", motivo(p, "fecha_col", "desvio"),
                     fixed = TRUE))
  cobertura <- p$resumen_tabla$cobertura
  expect_false(any(as.character(cobertura$elemento) == "fecha_col" &
    grepl("columnas_codigo", as.character(cobertura$motivo), fixed = TRUE)))
  # En el spool sin codigo, un texto numerico no es "no numerico".
  p <- spool()
  expect_identical(motivo(p, "txt_uno", "desvio"),
                   .MOTIVO_DESVIO_MENOS_DE_DOS_DBI)
  expect_match(motivo(p, "txt_prec", "media"), "omitidos_precision",
               fixed = TRUE)
  for (campo in c("txt_sent_all", "num_sent_all")) {
    expect_identical(motivo(p, campo, "media"),
                     .motivo_sin_utilizables_dbi("disfrazados", TRUE),
                     label = campo)
  }
  # Sin valores no hay ceros que contar, como en la memoria.
  p <- perfil()
  columnas <- p$resumen_tabla$columnas
  for (campo in c("num_na", "num_sent_all")) {
    expect_true(is.na(columnas$n_ceros[columnas$columna == campo]),
                label = campo)
    expect_identical(estado(p, campo, "n_ceros"), "sin_valores", label = campo)
  }
})

test_that("una cadena de ausencia no apaga la guarda del maximo exacto", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  datos <- data.frame(
    t = c(rep("10", 190L), rep("9007199254740993", 10L), "S/D"),
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "t", datos)
  p <- .perfiles_texto_dbi(con, "t", cadenas_ausencia = "S/D")
  memoria <- p$memoria$columnas
  expect_identical(as.character(memoria$maximo_exacto), "9007199254740993")
  expect_true(is.na(memoria$maximo))
  columnas <- p$dbi$resumen_tabla$columnas
  expect_true(is.na(columnas$maximo[columnas$columna == "t"]))
  sql <- p$dbi$resumen_tabla$sql
  expect_false(any(sql$estado[sql$columna == "t" & sql$metrica == "maximo"] ==
                     "calculado"))
})

test_that("sin periodos pedidos la muestra no lleva el atributo de los periodos", {
  skip_on_cran()
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(a = 1:20, b = letters[1:20]))
  # El atributo entraba en `object.size()` de la muestra y cambiaba
  # `perfil_muestra$general$memoria_bytes` en el uso por omision.
  caja <- new.env()
  caja$vistos <- list()
  suppressMessages(trace(
    "perfilar", where = asNamespace("lupa"), print = FALSE,
    tracer = bquote(assign(
      "vistos", c(get("vistos", envir = .(caja)),
                  list(names(attributes(datos)))),
      envir = .(caja)
    ))
  ))
  on.exit(suppressMessages(untrace("perfilar", where = asNamespace("lupa"))),
          add = TRUE)
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  suppressWarnings(perfilar_dbi(con, "t", fecha = fecha))
  suppressWarnings(perfilar_dbi(
    con, "t", fecha = fecha, universo = "muestra_motor", muestra_motor = 20L
  ))
  expect_true(length(caja$vistos) >= 2L)
  for (atributos in caja$vistos) {
    expect_false("lupa_omitir_periodos_ilegibles_dbi" %in% atributos)
  }
})

test_that("los pares leen el NULL primero en todos los motores", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("duckdb")
  for (motor in c("sqlite", "duckdb")) {
    con <- if (motor == "sqlite") {
      DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    } else DBI::dbConnect(duckdb::duckdb(), ":memory:")
    DBI::dbWriteTable(con, "t", data.frame(
      valor_texto = c("1", "2", "2", "S/D", NA), stringsAsFactors = FALSE
    ))
    p <- suppressWarnings(perfilar_dbi(
      con, "t", cadenas_ausencia = "S/D", muestra = 2L,
      fecha = as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
    ))
    sentencias <- unique(p$resumen_tabla$sql$sql)
    crudos <- sentencias[grepl("lupa_fd_raw", sentencias, fixed = TRUE)]
    expect_true(length(crudos) >= 1L, label = motor)
    for (crudo in crudos) {
      # Fuera de un agregado, el `ORDER BY` no nombra la columna: MySQL con
      # `only_full_group_by` rechazaba la consulta y se perdian los pares.
      orden <- sub(".*ORDER BY ", "", crudo)
      sin_agregados <- gsub("COUNT(\\((?:[^()]++|(?1))*\\))", "", orden,
                            perl = TRUE)
      expect_false(grepl("valor_texto", sin_agregados, fixed = TRUE),
                   label = motor)
      expect_true(grepl("COUNT(", orden, fixed = TRUE), label = motor)
      # Y el grupo del `NULL` sale primero.
      filas <- DBI::dbGetQuery(con, crudo)
      expect_true(is.na(filas$lupa_fd_raw[[1L]]), label = motor)
    }
    DBI::dbDisconnect(con, shutdown = identical(motor, "duckdb"))
  }
})

test_that("una muestra de centinelas conserva los faltantes disfrazados", {
  skip_on_cran()
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(x = c(-9, -9, NA)))
  p <- suppressWarnings(perfilar_dbi(
    con, "t", universo = "muestra_motor", muestra_motor = 100000L,
    muestra = 1e6, sentinelas_numericos = -9,
    fecha = as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  ))
  columnas <- p$resumen_tabla$columnas
  expect_identical(as.numeric(columnas$n_faltantes_disfrazados), 2)
  sql <- p$resumen_tabla$sql
  expect_identical(
    sql$estado[sql$columna == "x" & sql$metrica == "n_faltantes_disfrazados"],
    "calculado"
  )
  motivos <- sql$motivo[sql$columna == "x" & sql$metrica %in%
                          c("minimo", "media", "desvio")]
  expect_true(all(motivos == .motivo_sin_utilizables_dbi("disfrazados", TRUE)))
})

test_that("la probabilidad del umbral con la muestra de la columna entera", {
  # Con `limite >= filas` la muestra es la columna, y con `ausentes = 0` la
  # hipergeometrica no tiene filas que no sean presentes: la funcion devolvia
  # `NaN` y abortaba.
  expect_identical(.probabilidad_umbral_dbi(10, 10, 10, 1000, 0.8),
                   c(debajo = 0, alcanza = 1))
  expect_identical(.probabilidad_umbral_dbi(10, 10, 10, 10, 0.8),
                   c(debajo = 0, alcanza = 1))
  expect_identical(.probabilidad_umbral_dbi(3, 8, 10, 1000, 0.8),
                   c(debajo = 1, alcanza = 0))
  expect_identical(.probabilidad_umbral_dbi(0, 10, 10, 1000, 0.8),
                   c(debajo = 1, alcanza = 0))
})

test_that("la guarda del maximo exacto mira lo que entra en las magnitudes", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  base <- rep(c("20", "9007199254740993", "-9007199254740995"),
              times = c(1000L, 200L, 200L))
  # Un decimal declarado como ausencia hacia inferir `doble`, y un valor que
  # no es finito quedaba fuera de lo legible: los dos apagaban la guarda.
  casos <- list(
    cadena = list(c(base, rep("10.1", 101L)), cadenas_ausencia = "10.1"),
    centinela = list(c(base, rep("10.1", 101L)), sentinelas_numericos = 10.1,
                     cadenas_ausencia = "S/D"),
    inf = list(c(base, rep("Inf", 101L)), cadenas_ausencia = "S/D"),
    nan = list(c(base, rep("NaN", 101L)), cadenas_ausencia = "S/D"),
    enorme = list(c(base, rep("1e400", 101L)), cadenas_ausencia = "S/D")
  )
  for (nombre in names(casos)) {
    caso <- casos[[nombre]]
    DBI::dbWriteTable(con, "t", data.frame(x = caso[[1L]],
                                           stringsAsFactors = FALSE),
                      overwrite = TRUE)
    p <- do.call(.perfiles_texto_dbi, c(list(con, "t"), caso[-1L]))
    memoria <- p$memoria$columnas
    expect_identical(memoria$estado_resumen_cuantitativo, "omitidos_precision",
                     label = nombre)
    expect_identical(as.character(memoria$maximo_exacto), "9007199254740993",
                     label = nombre)
    expect_identical(as.character(memoria$minimo_exacto), "-9007199254740995",
                     label = nombre)
    expect_identical(memoria$mediana, 20, label = nombre)
    expect_identical(as.numeric(memoria$n_valores_excluidos_resumen), 101,
                     label = nombre)
    columnas <- p$dbi$resumen_tabla$columnas
    expect_true(is.na(columnas$maximo), label = nombre)
    expect_true(is.na(columnas$minimo), label = nombre)
    expect_true(is.na(columnas$media), label = nombre)
    expect_identical(columnas$mediana, 20, label = nombre)
    expect_identical(as.numeric(columnas$n_valores_excluidos_resumen), 101,
                     label = nombre)
  }
  # Con decimales que entran, los extremos no salen del texto y quedan sin
  # cifra; la mediana y los conteos salen de lo leido.
  DBI::dbWriteTable(con, "t", data.frame(x = c(base, rep("0.5", 101L)),
                                         stringsAsFactors = FALSE),
                    overwrite = TRUE)
  p <- .perfiles_texto_dbi(con, "t", cadenas_ausencia = "S/D")
  memoria <- p$memoria$columnas
  expect_identical(memoria$estado_resumen_cuantitativo, "omitidos_precision")
  expect_true(is.na(memoria$maximo))
  expect_identical(memoria$mediana, 20)
  expect_identical(as.numeric(memoria$n_negativos), 200)
  columnas <- p$dbi$resumen_tabla$columnas
  expect_true(is.na(columnas$maximo))
  expect_identical(columnas$mediana, 20)
  expect_identical(as.numeric(columnas$n_negativos), 200)
})

test_that("la guarda del maximo exacto corre en la muestra del motor", {
  skip_on_cran()
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(
    x = c(rep("9007199254740993", 900L), rep("Inf", 100L)),
    stringsAsFactors = FALSE
  ))
  for (bloque in c("con_muestra", "solo_agregados")) {
    p <- suppressWarnings(perfilar_dbi(
      con, "t", universo = "muestra_motor", muestra_motor = 100000L,
      bloque_muestra = bloque, cadenas_ausencia = "S/D",
      fecha = as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
    ))
    columnas <- p$resumen_tabla$columnas
    expect_true(is.na(columnas$maximo), label = bloque)
    expect_true(is.na(columnas$media), label = bloque)
    expect_true(is.na(columnas$mediana), label = bloque)
  }
})

test_that("el conteo de ausencias no hereda el estado de una magnitud", {
  skip_on_cran()
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(
    numero_aus = c(rep(-999, 20L), rep(NA, 10L)),
    texto_aus = c(rep("-999", 20L), rep(NA, 10L)),
    control = c(1:20, rep(NA, 10L)),
    stringsAsFactors = FALSE
  ))
  fecha <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  vias <- list(
    directa = list(muestra = 1000L),
    con_muestra = list(universo = "muestra_motor", muestra_motor = 1000L,
                       bloque_muestra = "con_muestra"),
    solo_agregados = list(universo = "muestra_motor", muestra_motor = 1000L,
                          bloque_muestra = "solo_agregados")
  )
  for (via in names(vias)) {
    p <- suppressWarnings(do.call(perfilar_dbi, c(
      list(con, "t", fecha = fecha, sentinelas_numericos = -999,
           cadenas_ausencia = "S/D"),
      vias[[via]]
    )))
    columnas <- p$resumen_tabla$columnas
    sql <- p$resumen_tabla$sql
    for (col in c("numero_aus", "texto_aus")) {
      etiqueta <- paste(via, col)
      expect_identical(
        as.numeric(columnas$n_faltantes_disfrazados[columnas$columna == col]),
        20, label = etiqueta
      )
      expect_identical(
        sql$estado[sql$columna == col &
                     sql$metrica == "n_faltantes_disfrazados"],
        "calculado", label = etiqueta
      )
      # La columna tiene veinte valores no nulos: el motivo no puede negarlos.
      motivo <- sql$motivo[sql$columna == col & sql$metrica == "media"]
      expect_identical(
        motivo,
        .motivo_sin_utilizables_dbi("disfrazados", via != "directa"),
        label = etiqueta
      )
    }
  }
})

test_that("las dos condiciones de identificador se acotan juntas", {
  # Un identificador exige que `0008` sea el 80 % de los presentes y que los
  # distintos sean el 90 %: juntas solo con un presente, que con 40 de
  # 200.000 filas y 100.000 en la muestra tiene probabilidad 1,8e-11.
  valores <- c("0008", as.character(10:29), NA)
  cuentas <- c(20, rep(1, 20L), 200000 - 40)
  decision <- .decision_tipo_pares_dbi(valores, cuentas, 100000, "")
  expect_identical(decision$tipos, "entero")
  expect_identical(decision$causas, character())
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(
    x = c(rep("0008", 20L), as.character(10:29), rep(NA, 200000L - 40L)),
    stringsAsFactors = FALSE
  ))
  p <- suppressWarnings(perfilar_dbi(
    con, "t", muestra = 100L, cadenas_ausencia = "S/D",
    fecha = as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  ))
  expect_identical(p$resumen_tabla$columnas$media, 13.75)
})

test_that("las posiciones de la muestra pueden caer en el mismo bloque", {
  # Con 2^33 posiciones los 32 bits altos eran un solo hash, una permutacion
  # de los ids: nunca salian dos posiciones del mismo bloque de dos, y una
  # muestra uniforme de 300.000 tiene unas cinco.
  posiciones <- .posiciones_uniformes_dbi(2^33, 300000)
  expect_identical(length(unique(posiciones)), 300000L)
  expect_true(all(posiciones >= 1 & posiciones <= 2^33))
  expect_gt(sum(duplicated(floor((posiciones - 1) / 2))), 0)
})

test_that("los conteos de la guarda de precision tienen la clase de la memoria", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  grande <- c(rep("20", 700L), rep("9007199254740993", 200L),
              rep("-9007199254740995", 200L), "0")
  casos <- list(
    entero = list(c(grande, "S/D"), cadenas_ausencia = "S/D"),
    doble = list(c(grande, rep("10.1", 100L)), cadenas_ausencia = "10.1"),
    mixta = list(c(grande, rep("0.5", 100L)), cadenas_ausencia = "S/D")
  )
  for (nombre in names(casos)) {
    caso <- casos[[nombre]]
    DBI::dbWriteTable(con, "t", data.frame(
      x = caso[[1L]], y = c(rep(1.5, length(caso[[1L]]) - 1L), 0),
      stringsAsFactors = FALSE
    ), overwrite = TRUE)
    p <- do.call(.perfiles_texto_dbi, c(list(con, "t"), caso[-1L]))
    memoria <- p$memoria$columnas
    columnas <- p$dbi$resumen_tabla$columnas
    fila <- match(memoria$columna, columnas$columna)
    expect_identical(columnas$n_ceros[fila], memoria$n_ceros, label = nombre)
    expect_identical(columnas$n_negativos[fila], memoria$n_negativos,
                     label = nombre)
    # Y la columna sola, donde la clase no se mezcla con la de otra.
    DBI::dbWriteTable(con, "s", data.frame(x = caso[[1L]],
                                           stringsAsFactors = FALSE),
                      overwrite = TRUE)
    sola <- do.call(.perfiles_texto_dbi, c(list(con, "s"), caso[-1L]))
    expect_identical(sola$dbi$resumen_tabla$columnas$n_ceros,
                     sola$memoria$columnas$n_ceros, label = nombre)
    expect_identical(sola$dbi$resumen_tabla$columnas$n_negativos,
                     sola$memoria$columnas$n_negativos, label = nombre)
  }
})

test_that("la guarda de precision no cambia el desglose ni los hallazgos", {
  skip_on_cran()
  fecha <- as.POSIXct("2026-06-17 12:00:00", tz = "UTC")
  exceso <- "9007199254740993"
  v <- c(as.character(rep(10:49, 2L)), rep("5000", 3L), exceso, "Inf",
         "-Inf", "NaN", "1e400")
  x <- data.frame(lectura = v, control = replace(v, v == exceso, "99"),
                  stringsAsFactors = FALSE)
  p <- suppressWarnings(perfilar(x, fecha = fecha))
  fila <- function(col) p$columnas[p$columnas$columna == col, , drop = FALSE]
  lectura <- fila("lectura")
  control <- fila("control")
  expect_identical(lectura$estado_resumen_cuantitativo, "omitidos_precision")
  expect_identical(lectura$maximo_exacto, exceso)
  # El desglose de los no finitos es el de los valores, entre o no la guarda.
  for (campo in c("n_nan", "n_infinito_positivo", "n_infinito_negativo",
                  "n_valores_excluidos_resumen")) {
    expect_identical(lectura[[campo]], control[[campo]], label = campo)
  }
  expect_identical(
    c(lectura$n_nan, lectura$n_infinito_positivo,
      lectura$n_infinito_negativo),
    c(1L, 2L, 1L)
  )
  # Los limites de Tukey no dependen del entero grande: se evaluan.
  expect_false(is.na(lectura$n_outliers))
  hallazgos <- function(col) {
    h <- p$hallazgos
    sort(unique(as.character(h$tipo_hallazgo[h$columna == col])))
  }
  expect_true("valores_no_finitos" %in% hallazgos("lectura"))
  expect_true("outliers" %in% hallazgos("lectura"))
  expect_length(setdiff(hallazgos("control"), hallazgos("lectura")), 0L)
  # Con la mitad de los valores grandes, los cuartiles dependen del redondeo y
  # los limites se declaran.
  grandes <- c(as.character(rep(10:49, 2L)), rep(exceso, 90L), "NaN")
  q <- suppressWarnings(perfilar(data.frame(x = grandes), fecha = fecha))
  expect_true(is.na(q$columnas$n_outliers))
  expect_identical(q$columnas$n_nan, 1L)
  # Y lo mismo en el perfil de la muestra de `perfilar_dbi()`.
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", x)
  muestra <- suppressWarnings(perfilar_dbi(con, "t", fecha = fecha))$perfil_muestra
  fila_m <- muestra$columnas[muestra$columnas$columna == "lectura", ]
  expect_identical(
    c(fila_m$n_nan, fila_m$n_infinito_positivo, fila_m$n_infinito_negativo),
    c(1L, 2L, 1L)
  )
  expect_true("valores_no_finitos" %in%
                muestra$hallazgos$tipo_hallazgo[muestra$hallazgos$columna ==
                                                  "lectura"])
})

test_that("el motivo sin valores utilizables dice que hay en la columna", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(
    invalido = c(rep("42", 30L), rep("fuera de rango", 7L), rep(NA, 10L)),
    sentinela = c(rep("42", 37L), rep(NA, 10L)),
    no_finito = c(rep("42", 30L), rep("Inf", 7L), rep(NA, 10L)),
    stringsAsFactors = FALSE
  ))
  esperado <- list(
    invalido = c("disfrazados", "ilegibles"),
    sentinela = "disfrazados",
    no_finito = c("disfrazados", "no_finitos")
  )
  vias <- list(
    directa = list(muestra = 9L),
    con_muestra = list(universo = "muestra_motor", muestra_motor = 1000L,
                       muestra = 9L),
    solo_agregados = list(universo = "muestra_motor", muestra_motor = 1000L,
                          bloque_muestra = "solo_agregados", muestra = 9L)
  )
  for (via in names(vias)) {
    p <- suppressWarnings(do.call(perfilar_dbi, c(
      list(con, "t", sentinelas_numericos = 42, cadenas_ausencia = "S/D",
           fecha = as.POSIXct("2026-06-17 12:00:00", tz = "UTC")),
      vias[[via]]
    )))
    sql <- p$resumen_tabla$sql
    for (col in names(esperado)) {
      expect_identical(
        sql$motivo[sql$columna == col & sql$metrica == "media"],
        .motivo_sin_utilizables_dbi(esperado[[col]], via != "directa"),
        label = paste(via, col)
      )
    }
  }
  # Sin saber que hay, nombra las clases como alternativas.
  expect_false(grepl("son todos", .motivo_sin_utilizables_dbi(NULL)))
})

test_that("la conjuncion de identificador cuenta solo las muestras que lo forman", {
  # Diez `0018`, un `0024` y dieciocho enteros entre 200.000 filas: otro tipo
  # tiene probabilidad 4,1e-8; contar toda muestra de hasta dos presentes
  # daba 8,1e-7, sobre el corte.
  valores <- c("0018", "0024", as.character(30:47), NA)
  cuentas <- c(10, 1, rep(1, 18L), 200000 - 29)
  decision <- .decision_tipo_pares_dbi(valores, cuentas, 100000, "")
  expect_identical(decision$tipos, "entero")
  expect_identical(decision$causas, character())
})

test_that("la clase de los conteos no depende de las columnas vecinas", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  recuento <- rep(c("0", "-5", "18", "9007199254740993"), each = 400L)
  DBI::dbWriteTable(con, "t", data.frame(
    recuento = recuento, etiqueta = rep("pendiente", length(recuento)),
    stringsAsFactors = FALSE
  ))
  p <- .perfiles_texto_dbi(con, "t", cadenas_ausencia = "S/D")
  memoria <- p$memoria$columnas
  columnas <- p$dbi$resumen_tabla$columnas[
    match(memoria$columna, p$dbi$resumen_tabla$columnas$columna), ]
  expect_identical(columnas$n_ceros, memoria$n_ceros)
  expect_identical(columnas$n_negativos, memoria$n_negativos)
})

test_that("un entero que desborda el doble es un valor para la traza y Tukey", {
  skip_on_cran()
  fecha <- as.POSIXct("2026-12-01", tz = "UTC")
  largo <- paste0("1", strrep("0", 309L))
  cuerpo <- as.character(rep(11:40, 2L))
  # La traza de los no finitos no cuenta el entero que la guarda conserva.
  avisos <- character()
  p <- withCallingHandlers(
    perfilar(data.frame(x = c(cuerpo, largo, "Inf", "NaN")), fecha = fecha),
    warning = function(w) {
      avisos <<- c(avisos, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_false(any(grepl("trazabilidad", avisos, fixed = TRUE)))
  h <- p$hallazgos
  nf <- h[h$tipo_hallazgo == "valores_no_finitos", ]
  expect_identical(as.numeric(nf$n_afectados), 2)
  expect_identical(sort(nf$trazabilidad[[1L]]$indices_fila), c(62L, 63L))
  # Los limites de Tukey salen de los valores chicos, y el entero desbordado
  # cae afuera sin convertirlo a doble: siete outliers y el centinela.
  y <- c(cuerpo, rep("5555", 6L), "0.5", largo, "Inf", "NaN", "-Inf")
  q <- suppressWarnings(perfilar(data.frame(x = y), fecha = fecha))
  expect_identical(q$columnas$n_outliers, 7L)
  expect_identical(q$columnas$centinela_valor, 5555)
  tipos <- q$hallazgos$tipo_hallazgo
  expect_true(all(c("outliers", "posible_centinela_numerico") %in% tipos))
  fuera <- q$hallazgos[q$hallazgos$tipo_hallazgo == "outliers", ]
  expect_identical(length(fuera$trazabilidad[[1L]]$indices_fila), 7L)
})

test_that("el motivo sin valores utilizables cuenta cada no nulo una vez", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  relleno <- function(v) c(v, rep(NA, 59L - length(v)))
  base <- c(rep("42", 43L), "Inf", "Inf", "NaN", "NaN", "sin lectura")
  DBI::dbWriteTable(con, "t", data.frame(
    solape = relleno(base), disjuntos = relleno(base),
    stringsAsFactors = FALSE
  ))
  cadenas <- list(solape = c("S/D", "Inf", "NaN"), disjuntos = "S/D")
  esperado <- list(
    solape = c("disfrazados", "ilegibles"),
    disjuntos = c("disfrazados", "no_finitos", "ilegibles")
  )
  vias <- list(
    directa = list(muestra = 7L),
    con_muestra = list(universo = "muestra_motor", muestra_motor = 59L,
                       muestra = 7L),
    solo_agregados = list(universo = "muestra_motor", muestra_motor = 59L,
                          muestra = 7L, bloque_muestra = "solo_agregados")
  )
  for (via in names(vias)) {
    p <- suppressWarnings(do.call(perfilar_dbi, c(
      list(con, "t", cadenas_ausencia = cadenas, sentinelas_numericos = 42,
           fecha = as.POSIXct("2026-12-01", tz = "UTC")),
      vias[[via]]
    )))
    sql <- p$resumen_tabla$sql
    for (col in names(esperado)) {
      expect_identical(
        sql$motivo[sql$columna == col & sql$metrica == "media"],
        .motivo_sin_utilizables_dbi(esperado[[col]], via != "directa"),
        label = paste(via, col)
      )
    }
  }
  desglose <- .desglose_sin_utilizables_texto_dbi(
    base, cadenas = c("S/D", "Inf", "NaN"), sentinelas = 42
  )
  expect_identical(unname(desglose), c(47, 0, 1))
  expect_identical(sum(desglose), 48)
})

test_that("la cota de identificador cuenta solo formas distintas", {
  # `0012` x 20, `0024`, `0036` y diez `45` entre 200.000 filas: un
  # identificador necesita presentes de formas de codigo distintas, con
  # probabilidad 1,95e-8; con formas repetidas la cota daba 4,17e-7.
  valores <- c("0012", "0024", "0036", "45", NA)
  cuentas <- c(20, 1, 1, 10, 200000 - 32)
  decision <- .decision_tipo_pares_dbi(valores, cuentas, 100000, "")
  expect_identical(decision$tipos, "entero")
  expect_identical(.simetricas_elementales_dbi(c(20, 1, 1), 4L),
                   c(1, 22, 41, 20, 0))
})

test_that("sin la guarda los signos del resumen tienen la clase de la memoria", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(
    lectura = rep(c("0", "-5", "18", "99"), each = 400L),
    etiqueta = "pendiente", stringsAsFactors = FALSE
  ))
  fecha <- as.POSIXct("2026-12-01", tz = "UTC")
  memoria <- suppressWarnings(perfilar(
    DBI::dbReadTable(con, "t"), fecha = fecha, analizar_dependencias = FALSE
  ))$columnas
  columnas <- suppressWarnings(perfilar_dbi(con, "t", fecha = fecha))$resumen_tabla$columnas
  expect_identical(typeof(memoria$n_ceros), "double")
  expect_identical(typeof(columnas$n_ceros), typeof(memoria$n_ceros))
  expect_identical(typeof(columnas$n_negativos), typeof(memoria$n_negativos))
})

test_that("leyendo la tabla entera el texto numerico toma las cifras del perfil", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  fecha <- as.POSIXct("2026-12-01", tz = "UTC")
  presentes <- c(rep("0018", 10L), "0024", as.character(30:47))
  DBI::dbWriteTable(con, "t", data.frame(
    x = c(presentes, rep(NA_character_, 200000L - length(presentes))),
    stringsAsFactors = FALSE
  ))
  memoria <- suppressWarnings(perfilar(
    DBI::dbReadTable(con, "t"), fecha = fecha, cadenas_ausencia = "S/D",
    analizar_dependencias = FALSE
  ))$columnas
  # Por omision (`muestra = Inf`) la regla de ausencia sale del perfil de la
  # tabla entera y no se mandaba la consulta de pares: quedaba `no_aplica`.
  p <- suppressWarnings(perfilar_dbi(con, "t", fecha = fecha,
                                     cadenas_ausencia = "S/D"))
  sql <- p$resumen_tabla$sql
  expect_identical(sql$estado[sql$metrica == "media"], "calculado")
  expect_identical(p$resumen_tabla$columnas$media, memoria$media)
  expect_identical(p$resumen_tabla$columnas$mediana, memoria$mediana)
  # Sin una cadena declarada son las mismas: ninguna celda dice `S/D`.
  q <- suppressWarnings(perfilar_dbi(con, "t", fecha = fecha))
  expect_identical(q$resumen_tabla$sql$estado[q$resumen_tabla$sql$metrica ==
                                                "media"], "calculado")
  expect_identical(q$resumen_tabla$columnas$media, memoria$media)
  # Y una columna sin valores utilizables dice que hay en ella.
  DBI::dbWriteTable(con, "u", data.frame(
    x = c(rep("42", 30L), rep("fuera de rango", 7L), rep(NA, 10L)),
    stringsAsFactors = FALSE
  ))
  u <- suppressWarnings(perfilar_dbi(con, "u", fecha = fecha,
                                     sentinelas_numericos = 42,
                                     cadenas_ausencia = "S/D"))
  sql <- u$resumen_tabla$sql
  expect_identical(sql$estado[sql$metrica == "media"], "sin_valores")
  expect_identical(sql$motivo[sql$metrica == "media"],
                   .motivo_sin_utilizables_dbi(c("disfrazados", "ilegibles")))
})

test_that("el motivo de la via ponderada nombra los no finitos", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(
    x = c(rep("888", 100000L), rep("Inf", 10000L), rep("NaN", 5000L),
          rep("S/D", 5000L)),
    stringsAsFactors = FALSE
  ))
  vias <- list(
    directa = list(muestra = 100L),
    solo_agregados = list(universo = "muestra_motor", muestra_motor = 120000L,
                          bloque_muestra = "solo_agregados")
  )
  for (via in names(vias)) {
    p <- suppressWarnings(do.call(perfilar_dbi, c(
      list(con, "t", sentinelas_numericos = 888, cadenas_ausencia = "S/D",
           fecha = as.POSIXct("2026-12-01", tz = "UTC")),
      vias[[via]]
    )))
    sql <- p$resumen_tabla$sql
    expect_identical(
      sql$motivo[sql$metrica == "media"],
      .motivo_sin_utilizables_dbi(c("disfrazados", "no_finitos"),
                                  via != "directa"),
      label = via
    )
  }
})

test_that("leyendo la tabla entera los signos tienen la clase de la memoria", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(
    recuento = rep(c("0", "-5", "18", "9007199254740993"), each = 400L),
    etiqueta = "pendiente", stringsAsFactors = FALSE
  ))
  fecha <- as.POSIXct("2026-12-01", tz = "UTC")
  memoria <- suppressWarnings(perfilar(
    DBI::dbReadTable(con, "t"), fecha = fecha, cadenas_ausencia = "S/D",
    analizar_dependencias = FALSE
  ))$columnas
  # Por omision (`muestra = Inf`) las cifras salen del perfil de la tabla
  # entera, despues de apilar las filas del resumen.
  columnas <- suppressWarnings(perfilar_dbi(
    con, "t", fecha = fecha, cadenas_ausencia = "S/D"
  ))$resumen_tabla$columnas
  columnas <- columnas[match(memoria$columna, columnas$columna), ]
  expect_identical(columnas$n_ceros, memoria$n_ceros)
  expect_identical(columnas$n_negativos, memoria$n_negativos)
})

test_that("con bytes invalidos los hechos de la via deciden que no hay utilizables", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  invalido <- rawToChar(as.raw(c(0xff, 0xfe)))
  x <- c(rep("42", 30L), rep(invalido, 7L), rep(NA_character_, 10L))
  Encoding(x) <- "bytes"
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(x = x, stringsAsFactors = FALSE))
  fecha <- as.POSIXct("2026-12-01", tz = "UTC")
  esperado <- .motivo_sin_utilizables_dbi(c("disfrazados", "ilegibles"))
  # La memoria no cuenta los invalidos como excluidos: el cociente de lo
  # publicado daba siete utilizables y el motivo negaba los 37 no nulos.
  for (extra in list(list(), list(columnas_codigo = "x"))) {
    p <- suppressWarnings(do.call(perfilar_dbi, c(
      list(con, "t", fecha = fecha, sentinelas_numericos = 42,
           cadenas_ausencia = "S/D"),
      extra
    )))
    sql <- p$resumen_tabla$sql
    for (m in c("minimo", "media", "desvio")) {
      expect_identical(sql$estado[sql$metrica == m], "sin_valores", label = m)
      expect_identical(sql$motivo[sql$metrica == m], esperado, label = m)
    }
  }
})

test_that("el desglose pone los bytes invalidos entre los ilegibles", {
  invalido <- rawToChar(as.raw(c(0xff, 0xfe)))
  x <- c(rep("42", 30L), rep(invalido, 7L), rep(NA_character_, 10L))
  Encoding(x) <- "bytes"
  desglose <- .desglose_sin_utilizables_texto_dbi(
    x, cadenas = "S/D", sentinelas = 42
  )
  expect_identical(unname(desglose), c(30, 0, 7))
  expect_identical(sum(desglose), 37)
})

test_that("leyendo la tabla entera el desvio de un solo valor dice por que", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(
    txt_uno = c("7", rep(NA, 20L)), txt_dos = c("7", "8", rep(NA, 19L)),
    stringsAsFactors = FALSE
  ))
  p <- suppressWarnings(perfilar_dbi(
    con, "t", cadenas_ausencia = "S/D",
    fecha = as.POSIXct("2026-12-01", tz = "UTC")
  ))
  sql <- p$resumen_tabla$sql
  fila <- sql[sql$columna == "txt_uno" & sql$metrica == "desvio", ]
  expect_identical(fila$estado, "no_aplica")
  expect_identical(fila$motivo, .MOTIVO_DESVIO_MENOS_DE_DOS_DBI)
  expect_identical(
    sql$estado[sql$columna == "txt_dos" & sql$metrica == "desvio"], "calculado"
  )
})

test_that("los utilizables salen de lo leido tambien con bytes invalidos", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  invalido <- rawToChar(as.raw(c(0xff, 0xfe)))
  x <- c("7", rep(invalido, 7L), rep(NA_character_, 13L))
  Encoding(x) <- "bytes"
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(x = x, stringsAsFactors = FALSE))
  # La memoria no cuenta los invalidos como faltantes ni como excluidos: el
  # cociente daba ocho utilizables donde hay uno.
  vias <- list(
    omision = list(),
    con_muestra = list(universo = "muestra_motor", muestra_motor = 21L)
  )
  for (via in names(vias)) {
    p <- suppressWarnings(do.call(perfilar_dbi, c(
      list(con, "t", cadenas_ausencia = "S/D", sentinelas_numericos = 42,
           fecha = as.POSIXct("2026-12-01", tz = "UTC")),
      vias[[via]]
    )))
    sql <- p$resumen_tabla$sql
    fila <- sql[sql$metrica == "desvio", ]
    expect_identical(fila$estado, "no_aplica", label = via)
    expect_identical(fila$motivo, .MOTIVO_DESVIO_MENOS_DE_DOS_DBI, label = via)
  }
})
