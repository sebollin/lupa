# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

# Las filas duplicadas de una tabla con textos opcionales y cadenas declaradas,
# con una muestra que es una parte: sin los valores de la columna la corrida no
# sabe cuales celdas son ausencia. Los de una opcional los lee para contar sus
# faltantes disfrazados, como los de cualquier otra; los de una columna con una
# regla de `aplicabilidad`, aparte, porque la cuenta lee solo sus filas.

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

test_that("los valores de un texto opcional se leen una sola vez", {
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
  expect_equal(leidas(p <- perfil_opcionales(con)), 0)
  expect_equal(as.numeric(duplicados_opcionales(p)$filas_duplicadas), 12)
  anunciado <- plan(muestra = 5, cadenas_ausencia = "N/A",
                    columnas_opcionales = "s")
  expect_identical(anunciado$modo, "lista")
  expect_equal(anunciado$n_consultas, 1)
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

test_that("sin lugar, sin la lista entera o sin leerla, una opcional es como otra", {
  con <- conexion_opcionales()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  datos <- pares(rep(c("N/A", "a", "b", NA), 6), v = as.numeric(1:24))
  DBI::dbWriteTable(con, "t", datos)
  hechos <- function(...) {
    p <- perfil_opcionales(con, ...)
    m <- p$resumen_tabla$meta
    list(estado = m$duplicados_exactos$estado,
         filas = as.numeric(m$duplicados_exactos$filas_duplicadas),
         estabilidad = m$estabilidad$estado,
         emitidas = as.numeric(m$consultas$emitidas),
         plan = m$consultas$conciliacion$estado)
  }
  completo <- hechos()
  expect_identical(completo$estado, "calculado")
  # Declararla opcional no cuesta una consulta ni cambia lo que entra en un tope.
  for (menos in 0:4) {
    tope <- completo$emitidas - menos
    expect_equal(hechos(max_consultas = tope),
                 hechos(max_consultas = tope, opcionales = character()),
                 info = as.character(menos))
  }
  # Mas valores distintos que la cota de los textos, o una lectura que falla: los
  # duplicados no se publican y lo dicen.
  sin_cifra <- function() {
    x <- duplicados_opcionales(perfil_opcionales(con))
    expect_identical(x$estado, "no_disponible")
    expect_true(is.na(x$filas_duplicadas))
    expect_match(x$motivo, "no se leyeron enteros sus valores distintos")
  }
  local({
    testthat::local_mocked_bindings(.COTA_CARDINALIDAD_AUSENCIA_DBI = 12L)
    expect_identical(hechos()$estado, "calculado")
    muchos <- pares(c("N/A", paste0("v", 1:22), NA), v = as.numeric(1:24))
    DBI::dbWriteTable(con, "t", muchos, overwrite = TRUE)
    sin_cifra()
  })
  DBI::dbWriteTable(con, "t", datos, overwrite = TRUE)
  original <- .faltantes_dbi_texto_crudos
  local({
    testthat::local_mocked_bindings(.faltantes_dbi_texto_crudos = function(...) {
      r <- original(...)
      r$ok <- FALSE
      r$crudos <- NULL
      r$decision <- list(exacta = FALSE, n = NA_real_, motivo = "falla")
      r
    })
    sin_cifra()
  })
})

test_that("lo que se leyo dentro de una regla no alcanza para los duplicados", {
  # La ausencia esta escrita de una forma en las filas de la regla y de otra en
  # las demas. La cuenta de disfrazados lee las primeras; los duplicados miran
  # la tabla entera, y sin la otra escritura contaban 6 donde `perfilar()`
  # cuenta 12.
  datos <- data.frame(
    g = rep(c("si", "no"), each = 12),
    t = c(rep(c("N/A", NA), each = 6), rep(c(" n/a ", NA), each = 6)),
    n = rep(rep(1:6, 2), 2), stringsAsFactors = FALSE
  )
  argumentos <- list(
    aplicabilidad = list(t = ~ g == "si"), cadenas_ausencia = list(t = "N/A"),
    analizar_dependencias = FALSE
  )
  memoria <- suppressWarnings(do.call(perfilar, c(list(datos), argumentos)))
  expect_equal(as.numeric(memoria$general$filas_duplicadas), 12)
  for (motor in c("sqlite", "duckdb")) {
    con <- conexion_opcionales(motor)
    DBI::dbWriteTable(con, "t", datos)
    p <- suppressWarnings(suppressMessages(do.call(perfilar_dbi, c(
      list(con, "t", muestra = 5), argumentos
    ))))
    DBI::dbDisconnect(con)
    x <- duplicados_opcionales(p)
    expect_identical(x$estado, "calculado", info = motor)
    expect_equal(as.numeric(x$filas_duplicadas), 12, info = motor)
    expect_equal(
      as.numeric(p$resumen_tabla$columnas$n_faltantes_disfrazados[[2L]]),
      as.numeric(memoria$columnas$n_faltantes_disfrazados[[2L]]), info = motor
    )
    expect_identical(p$resumen_tabla$meta$consultas$conciliacion$estado,
                     "conciliado", info = motor)
  }
})
