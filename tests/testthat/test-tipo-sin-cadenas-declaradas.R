# El tipo inferido de una columna con cadenas declaradas ausentes es el de los
# valores que quedan: con setenta `s/d` declarados y treinta importes, la columna
# votaba `texto` y perdia el resumen, `outliers`, `negativos_no_permitidos` y los
# formatos de fecha, que publica con esas celdas vacias. Un centinela numerico
# declarado si vota: es un numero.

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
