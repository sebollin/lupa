# Las filas duplicadas de una tabla con textos opcionales y cadenas declaradas,
# con una muestra que es una parte: la corrida no lee los valores de una columna
# opcional, y sin ellos no sabe cuales celdas son ausencia. Se leen aparte.

conexion_opcionales <- function(motor = "sqlite") {
  if (identical(motor, "duckdb")) {
    testthat::skip_if_not_installed("duckdb")
    return(DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), ":memory:"))
  }
  testthat::skip_if_not_installed("RSQLite")
  DBI::dbConnect(RSQLite::SQLite(), ":memory:")
}

perfil_opcionales <- function(con, ..., opcionales = "s", muestra = 5) {
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", fecha = "2026-01-15", analizar_dependencias = FALSE,
    cadenas_ausencia = c("N/A", "MISSING"), columnas_opcionales = opcionales,
    muestra = muestra, ...
  )))
}

duplicados_opcionales <- function(p) p$resumen_tabla$meta$duplicados_exactos

pares <- function(s, ...) data.frame(
  n = rep(1:12, 2), x = rep(letters[1:12], 2), s = s, ...
)

test_that("los duplicados con un texto opcional declarado son los de la memoria", {
  casos <- list(
    sin_duplicados = data.frame(id = 1:24, s = rep(c("a", "b", "N/A", NA), 6)),
    # Dos filas iguales solo si la celda declarada es ausencia.
    solo_declarada = pares(rep(c("N/A", NA), each = 12)),
    escrituras = pares(rep(c(" n/a ", "Missing"), each = 12)),
    # Iguales solo si se ignora la columna opcional.
    sin_la_opcional = pares(rep(c("a", "b"), each = 12)),
    toda_ausente = pares(rep(NA_character_, 24)),
    toda_declarada = pares(rep(c("N/A", "n/a"), 12)),
    numerica = pares(rep(c(999, NA), each = 12)),
    fecha = pares(rep(as.Date(c("2024-01-01", NA)), each = 12)),
    dos = pares(rep(c("N/A", NA), each = 12), z = rep(c(NA, "MISSING"), each = 12))
  )
  esperados <- c(0, 12, 12, 0, 12, 12, 12, 0, 12)
  for (motor in c("sqlite", "duckdb")) {
    if (identical(motor, "duckdb") &&
        !requireNamespace("duckdb", quietly = TRUE)) next
    con <- conexion_opcionales(motor)
    for (i in seq_along(casos)) {
      datos <- casos[[i]]
      info <- paste(motor, names(casos)[[i]])
      opcionales <- intersect(c("s", "z"), names(datos))
      centinela <- if (is.numeric(datos$s)) {
        list(sentinelas_numericos = list(s = 999))
      } else list()
      DBI::dbWriteTable(con, "t", datos, overwrite = TRUE)
      memoria <- suppressWarnings(do.call(perfilar, c(list(
        datos, fecha = "2026-01-15", analizar_dependencias = FALSE,
        cadenas_ausencia = c("N/A", "MISSING"), columnas_opcionales = opcionales
      ), centinela)))$general
      expect_equal(as.numeric(memoria$filas_duplicadas), esperados[[i]],
                   info = info)
      p <- do.call(perfil_opcionales, c(
        list(con, opcionales = opcionales), centinela
      ))
      x <- duplicados_opcionales(p)
      expect_identical(x$estado, "calculado", info = info)
      for (campo in c("filas_duplicadas", "filas_en_grupos_duplicados")) {
        expect_equal(as.numeric(x[[campo]]), as.numeric(memoria[[campo]]),
                     info = paste(info, campo))
      }
      expect_identical(p$resumen_tabla$meta$consultas$conciliacion$estado,
                       "conciliado", info = info)
    }
    DBI::dbDisconnect(con)
  }
})

test_that("los textos opcionales se leen aparte solo cuando hacen falta", {
  con <- conexion_opcionales()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", pares(rep(c("N/A", NA), each = 12)))
  lecturas <- 0
  original <- .faltantes_dbi_texto_crudos
  testthat::local_mocked_bindings(.faltantes_dbi_texto_crudos = function(...) {
    if (identical(list(...)$etapa, "duplicados_exactos")) {
      lecturas <<- lecturas + 1
    }
    original(...)
  })
  leidas <- function(expr) {
    lecturas <<- 0
    force(expr)
    lecturas
  }
  plan <- function(...) attr(suppressWarnings(suppressMessages(
    plan_perfilado_dbi(con, "t", ...)
  )), "duplicados_exactos")
  expect_equal(leidas(p <- perfil_opcionales(con)), 1)
  expect_equal(as.numeric(duplicados_opcionales(p)$filas_duplicadas), 12)
  anunciado <- plan(muestra = 5, cadenas_ausencia = "N/A",
                    columnas_opcionales = "s")
  expect_equal(anunciado$n_consultas, 2)
  # La muestra lee la tabla entera, no se pide muestra, no hay opcional, o no hay
  # cadenas declaradas para ella.
  expect_equal(leidas(perfil_opcionales(con, muestra = Inf)), 0)
  expect_equal(leidas(p <- perfil_opcionales(con, muestra = 1000)), 0)
  expect_identical(p$resumen_tabla$meta$consultas$conciliacion$estado,
                   "conciliado")
  expect_equal(
    leidas(perfil_opcionales(con, bloque_muestra = "solo_agregados")), 0
  )
  expect_equal(leidas(perfil_opcionales(con, opcionales = character())), 0)
  expect_equal(leidas(suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", muestra = 5, columnas_opcionales = "s",
    cadenas_ausencia = list(x = "N/A")
  )))), 0)
})

test_that("sin lugar, sin la lista entera o sin leerla no hay cifra ni se pierde otra", {
  con <- conexion_opcionales()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", pares(
    rep(c("N/A", "a", "b", NA), 6), v = as.numeric(1:24)
  ))
  cifras <- function(p) {
    s <- p$resumen_tabla$sql
    s <- s[s$estado %in% c("calculado", "garantizado"), c("columna", "metrica")]
    list(resumen = s, columnas = p$resumen_tabla$columnas,
         estabilidad = p$resumen_tabla$meta$estabilidad$estado,
         muestra = p$perfil_muestra$columnas$media)
  }
  completo <- perfil_opcionales(con)
  expect_identical(duplicados_opcionales(completo)$estado, "calculado")
  emitidas <- as.numeric(completo$resumen_tabla$meta$consultas$emitidas)
  sin_cifra <- function(p, motivo) {
    x <- duplicados_opcionales(p)
    expect_identical(x$estado, "no_disponible", info = motivo)
    expect_true(is.na(x$filas_duplicadas), info = motivo)
    expect_match(x$motivo, motivo)
    expect_equal(cifras(p), cifras(completo), info = motivo)
    expect_identical(p$resumen_tabla$meta$consultas$conciliacion$estado,
                     "conciliado", info = motivo)
  }
  # El tope justo alcanza; con una menos no se manda ninguna de las dos.
  justo <- perfil_opcionales(con, max_consultas = emitidas)
  expect_identical(duplicados_opcionales(justo)$estado, "calculado")
  corto <- perfil_opcionales(con, max_consultas = emitidas - 1)
  sin_cifra(corto, "max_consultas")
  expect_equal(as.numeric(corto$resumen_tabla$meta$consultas$emitidas),
               emitidas - 2)
  # Mas valores distintos que la cota de los textos, o una lectura que falla.
  local({
    testthat::local_mocked_bindings(.COTA_CARDINALIDAD_AUSENCIA_DBI = 12L)
    expect_identical(duplicados_opcionales(perfil_opcionales(con))$estado,
                     "calculado")
    muchos <- pares(c("N/A", paste0("v", 1:22), NA), v = as.numeric(1:24))
    DBI::dbWriteTable(con, "t", muchos, overwrite = TRUE)
    x <- duplicados_opcionales(perfil_opcionales(con))
    expect_identical(x$estado, "no_disponible")
    expect_match(x$motivo, "no se pudieron leer enteros")
  })
  DBI::dbWriteTable(con, "t", pares(
    rep(c("N/A", "a", "b", NA), 6), v = as.numeric(1:24)
  ), overwrite = TRUE)
  original <- .faltantes_dbi_texto_crudos
  local({
    testthat::local_mocked_bindings(.faltantes_dbi_texto_crudos = function(...) {
      r <- original(...)
      if (identical(list(...)$etapa, "duplicados_exactos")) {
        r <- list(ok = FALSE, decision = list(exacta = FALSE), sql = NA)
      }
      r
    })
    sin_cifra(perfil_opcionales(con), "no se pudieron leer enteros")
  })
})
