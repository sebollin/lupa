# El tipo inferido de una columna con cadenas declaradas ausentes es el de los
# valores que quedan: con setenta `s/d` declarados y treinta importes, la columna
# votaba `texto` y perdia el resumen, `outliers`, `negativos_no_permitidos` y los
# formatos de fecha, que publica con esas celdas vacias. Un centinela numerico
# declarado si vota: es un numero. Con menos de cinco valores que voten, decide
# la columna guardada: dos numeros entre noventa y seis `S/D` de un campo libre
# no hacen una columna de numeros.

.tsc_perfil <- function(x, ...) {
  suppressWarnings(suppressMessages(perfilar(
    data.frame(x = x, stringsAsFactors = FALSE),
    fecha = as.POSIXct("2026-01-15", tz = "UTC"),
    analizar_dependencias = FALSE, ...
  )))
}
.tsc_tipos <- function(p) sort(unique(p$hallazgos$tipo_hallazgo[p$hallazgos$columna %in% "x"]))

test_that("las cadenas declaradas no votan el tipo", {
  importes <- c(as.character(100 + (1:28) * 3), "-50", "9000")
  fechas <- c(format(as.Date("2025-01-01") + 0:27), "2025/02/01", "01-03-2025")
  for (valores in list(importes, fechas)) {
    con <- .tsc_perfil(c(rep("s/d", 70L), valores), cadenas_ausencia = "s/d",
                       columnas_no_negativas = "x")
    sin <- .tsc_perfil(c(rep(NA, 70L), valores), columnas_no_negativas = "x")
    expect_identical(con$columnas$tipo_inferido, sin$columnas$tipo_inferido)
    expect_identical(con$columnas$media, sin$columnas$media)
    expect_identical(setdiff(.tsc_tipos(con), "faltantes_disfrazados"), .tsc_tipos(sin))
  }
  expect_true(all(c("outliers", "negativos_no_permitidos") %in%
                    .tsc_tipos(.tsc_perfil(c(rep("s/d", 70L), importes),
                                           cadenas_ausencia = "s/d",
                                           columnas_no_negativas = "x"))))
})

test_that("un centinela numerico declarado si vota el tipo", {
  # Treinta `42` declarados y siete textos: la columna es de numeros, sin
  # ninguno que resumir. Sin el voto del centinela seria `texto`.
  p <- .tsc_perfil(c(rep("42", 30L), rep("fuera de rango", 7L), rep(NA, 10L)),
                   sentinelas_numericos = 42)
  expect_identical(p$columnas$tipo_inferido, "entero")
  expect_identical(p$columnas$estado_resumen_cuantitativo, "sin_valores_utilizables")
  # Todo lo presente declarado: decide la columna guardada.
  p <- .tsc_perfil(c(rep("s/d", 5L), NA), cadenas_ausencia = "s/d")
  expect_identical(p$columnas$tipo_inferido, "texto")
})

test_that("un centinela numerico declarado vota tambien en una columna numerica", {
  # La misma columna guardada como numero y como texto cuenta los mismos valores
  # analizados: el `-9` declarado es un numero en las dos. Guardada como numero
  # contaba cinco.
  x <- c(-9, 1.25, 2.25, 3.25, 4.25, 5.25, NA)
  datos <- data.frame(
    monto = x, monto_texto = as.character(x), entero = c(-9L, 1:5, NA),
    stringsAsFactors = FALSE
  )
  if (requireNamespace("bit64", quietly = TRUE)) {
    datos$grande <- bit64::as.integer64(datos$entero)
  }
  p <- suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.POSIXct("2026-01-15", tz = "UTC"),
    analizar_dependencias = FALSE, sentinelas_numericos = -9
  )))$columnas
  expect_equal(p$n_filas_analizadas_tipo, rep(6L, nrow(p)), info = p$columna)
  expect_identical(p$tipo_inferido[p$columna == "monto"], "doble")
  # El centinela sigue fuera de las magnitudes.
  expect_equal(p$minimo[p$columna %in% c("monto", "monto_texto")], c(1.25, 1.25))
  expect_equal(p$n_valores_excluidos_resumen, rep(1L, nrow(p)), info = p$columna)
})

test_that("con menos de cinco valores fuera de lo declarado decide la columna guardada", {
  pocos <- list(
    numeros = c("17", "21", "23", "30"), fechas = c("2024-03-10", "2024-03-11", "2024-03-12"),
    decimales = c("12,5", "30,25", "28,1"), logicos = c("true", "false"),
    horas = c("13:32", "17:16"), uno = "17"
  )
  for (k in names(pocos)) {
    x <- c(rep("S/D", 96L), pocos[[k]], NA, NA)
    p <- .tsc_perfil(x, cadenas_ausencia = "S/D")
    expect_identical(p$columnas$tipo_inferido, "texto", info = k)
    expect_false("tipo_declarado_distinto" %in% .tsc_tipos(p), info = k)
    # El plan es el de la columna de texto. Los decimales con coma los convierte
    # igual sin declarar nada: es otra regla.
    if (k != "decimales") {
      d <- data.frame(x = x, stringsAsFactors = FALSE)
      r <- suppressWarnings(suppressMessages(aplicar(planificar_limpieza(p, d), d)))
      expect_true(is.character(r$datos$x), info = k)
    }
  }
  # Con cinco, la inferencia pesa evidencia y decide sin las declaradas.
  p <- .tsc_perfil(c(rep("S/D", 96L), "17", "21", "23", "30", "8"),
                   cadenas_ausencia = "S/D")
  expect_identical(p$columnas$tipo_inferido, "entero")
  expect_equal(p$columnas$media, mean(c(17, 21, 23, 30, 8)))
  # Los centinelas numericos declarados cuentan: son numeros.
  p <- .tsc_perfil(c(rep("S/D", 50L), rep("99", 40L), "-5", "35"),
                   cadenas_ausencia = "S/D", sentinelas_numericos = 99)
  expect_identical(p$columnas$tipo_inferido, "entero")
})

test_that("el motor cuenta los mismos cinco valores que la memoria", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(.duckdb_prueba(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  fecha <- as.POSIXct("2026-01-15", tz = "UTC")
  perfiles <- function(n, k) {
    x <- rep("S/D", n)
    x[seq_len(k) * (n %/% (k + 1L))] <- as.character(10L * seq_len(k))
    datos <- data.frame(id = seq_len(n), x = x, y = seq_len(n) %% 13L,
                        stringsAsFactors = FALSE)
    DBI::dbWriteTable(con, "t", datos, overwrite = TRUE)
    b <- suppressWarnings(suppressMessages(perfilar_dbi(
      con, "t", fecha = fecha, cadenas_ausencia = "S/D",
      analizar_dependencias = FALSE, muestra = 20000
    )))
    m <- suppressWarnings(suppressMessages(perfilar(
      datos, fecha = fecha, cadenas_ausencia = "S/D", analizar_dependencias = FALSE
    )))$columnas
    list(motor = b$resumen_tabla, memoria = m[m$columna == "x", ])
  }
  # La memoria lee la columna entera: decide con cuatro o con cinco valores.
  for (k in c(4L, 5L)) {
    p <- perfiles(20000L, k)
    expect_identical(p$memoria$tipo_inferido, if (k < 5L) "texto" else "entero")
    r <- p$motor$columnas
    expect_equal(r$media[r$columna == "x"], p$memoria$media, info = k)
  }
  # Con mas filas que su muestra: tres valores son seguro menos de cinco, y
  # decide la columna guardada; con seis, la muestra puede tocar cinco o no, y
  # el motor lo declara.
  r <- perfiles(120000L, 3L)$motor
  expect_true(is.na(r$columnas$media[r$columnas$columna == "x"]))
  r <- perfiles(120000L, 6L)$motor
  sql <- r$sql[r$sql$columna == "x" & r$sql$metrica == "media", ]
  expect_identical(as.character(sql$estado), "no_disponible")
  expect_match(as.character(sql$motivo), "menos de cinco", fixed = TRUE)
})

test_that("el motor decide el tipo igual que la memoria", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(.duckdb_prueba(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  n <- 120000L
  x <- ifelse(seq_len(n) %% 10L < 7L, "S/D", as.character(100 + seq_len(n) %% 97L))
  x[1:2] <- c("-50", "9000")
  datos <- data.frame(id = seq_len(n), x = x, y = seq_len(n) %% 13L,
                      stringsAsFactors = FALSE)
  DBI::dbWriteTable(con, "t", datos)
  fecha <- as.POSIXct("2026-01-15", tz = "UTC")
  b <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", fecha = fecha, cadenas_ausencia = "S/D", analizar_dependencias = FALSE,
    muestra = 20000
  )))
  m <- suppressWarnings(suppressMessages(perfilar(
    datos, fecha = fecha, cadenas_ausencia = "S/D", analizar_dependencias = FALSE
  )))$columnas
  # La muestra no cubre la tabla: las cifras son las del motor.
  expect_lt(b$perfil_muestra$meta$filas_analizadas, n)
  r <- b$resumen_tabla$columnas
  expect_identical(m$tipo_inferido[m$columna == "x"], "entero")
  for (campo in c("minimo", "maximo", "media")) {
    expect_equal(r[[campo]][r$columna == "x"], m[[campo]][m$columna == "x"],
                 info = campo)
  }
})
