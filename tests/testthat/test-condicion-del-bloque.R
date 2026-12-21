# La condicion que publica un bloque de `faltantes_conjuntos` es la que decide
# sus ausencias: tiene que explicar el bloque, no solo la tabla; un identificador
# de fila no la decide; dos bloques no reciben reglas que se contradicen; y al
# comparar con un perfil de la 0.1.2, solo las columnas de un bloque dejan de
# afirmar que su regla se resolvio.

.cb_perfil <- function(datos, fecha = "2026-01-01", ...) {
  suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.POSIXct(fecha, tz = "UTC"), nombre = "t",
    proteger_datos_personales = FALSE, ...
  )))
}

.cb_bloques <- function(p) {
  h <- hallazgos(p)
  h[h$tipo_hallazgo == "faltantes_conjuntos", , drop = FALSE]
}

test_that("la condicion explica el 99 % de las filas del bloque, no solo de la tabla", {
  n <- 1000L
  datos <- data.frame(estado = rep("SI", n), otra = rep(c("a", "b"), length.out = n))
  datos$importe <- seq_len(n) + 0.5
  datos$codigo <- rep(c("AB", "CD"), length.out = n)
  datos$importe[1:30] <- NA
  datos$codigo[1:30] <- NA
  # 25 de las 30 filas del bloque tienen "NO": la regla acierta en el 99,5 % de
  # la tabla, pero deja 5 filas del bloque sin explicar.
  datos$estado[1:25] <- "NO"
  b <- .cb_bloques(.cb_perfil(datos))
  expect_identical(nrow(b), 1L)
  expect_false(grepl("corresponden cuando", b$evidencia, fixed = TRUE))
  expect_false(grepl("aplicabilidad = list(", b$sugerencia, fixed = TRUE))
  # Si las 30 filas del bloque tienen "NO", la regla lo decide y se publica.
  datos$estado[1:30] <- "NO"
  b <- .cb_bloques(.cb_perfil(datos))
  expect_match(b$evidencia, "explica 30 de las 30 filas del bloque", fixed = TRUE)
  expect_match(b$evidencia, "corresponden cuando estado", fixed = TRUE)
})

test_that("un identificador de fila no es la condicion del bloque", {
  n <- 200L
  datos <- data.frame(id = seq_len(n), ruido = rep(letters[1:7], length.out = n))
  datos$importe <- ifelse(datos$id <= 30L, NA, 1.5)
  datos$codigo <- ifelse(datos$id <= 30L, NA, "AB")
  b <- .cb_bloques(.cb_perfil(datos))
  expect_identical(nrow(b), 1L)
  expect_false(grepl("`id` predice", b$evidencia, fixed = TRUE))
  expect_false(grepl("id >=", b$sugerencia, fixed = TRUE))
})

test_that("dos bloques que comparten una columna no publican reglas que se contradicen", {
  n <- 400L
  i <- seq_len(n)
  datos <- data.frame(
    D1 = ifelse(i <= 100L, "NO", "SI"),
    D2 = ifelse(i > 100L & i <= 200L, "NO", "SI")
  )
  datos$A <- ifelse(i <= 200L, NA, 1.5)
  datos$B <- ifelse(i <= 100L, NA, "x")
  datos$C <- ifelse(i > 100L & i <= 200L, NA, "y")
  b <- .cb_bloques(.cb_perfil(datos))
  b <- b[grepl("A", b$columna, fixed = TRUE), , drop = FALSE]
  expect_gt(nrow(b), 1L)
  expect_false(any(grepl("corresponden cuando", b$evidencia, fixed = TRUE)))
  expect_true(all(grepl("se contradicen", b$evidencia, fixed = TRUE)))
})

test_that("contra un perfil de la 0.1.2 solo dejan de resolverse las columnas de un bloque", {
  skip_on_cran()
  n <- 400L
  i <- seq_len(n)
  datos <- data.frame(
    D1 = ifelse(i <= 100L, "NO", "SI"),
    D2 = ifelse(i > 100L & i <= 200L, "NO", "SI")
  )
  datos$X <- ifelse(datos$D1 == "NO", NA, i + 0.5)
  datos$Y <- ifelse(datos$D2 == "NO", NA, "y")
  datos$Z <- ifelse(datos$D2 == "NO", NA, "z")
  viejo <- .cb_perfil(datos)
  viejo$meta$hallazgos_buscados <- NULL
  viejo$meta$version <- "0.1.2"
  viejo$hallazgos <- viejo$hallazgos[
    viejo$hallazgos$tipo_hallazgo %in% lupa:::.hallazgos_buscados_por(viejo), , drop = FALSE
  ]
  # La 0.1.2 publicaba la regla de X; en la entrega nueva X esta completa y el
  # bloque Y,Z sigue igual: la regla de X se resolvio, y el bloque no la toca.
  nuevo <- datos
  nuevo$X <- i + 0.5
  r <- as.data.frame(suppressWarnings(suppressMessages(
    comparar_perfiles(viejo, .cb_perfil(nuevo, "2026-02-01"))
  )))
  r <- r[r$aspecto == "hallazgo" & r$valor_anterior %in% "posible_ausencia_estructural" &
           r$columna == "X", , drop = FALSE]
  expect_identical(nrow(r), 1L)
  expect_identical(as.character(r$cambio), "resuelto")
})
