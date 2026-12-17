# Que hace la busqueda de dependencias con un dependiente casi constante cuando lee
# una muestra: la ventaja del determinante se mira en la tabla, no en la muestra.

.dcm_tabla <- function(n = 6000L) {
  # Lotes de dos filas. `marca` sale de cuatro lotes enteros; `suelta`, de ocho filas
  # de lotes distintos: la primera depende del lote y la segunda no.
  lote <- rep(seq_len(n / 2L), each = 2L)
  orden <- order((seq_len(n) * 7919L) %% 6007L)
  d <- data.frame(
    lote = paste0("L", lote),
    marca = ifelse(lote %in% c(40L, 900L, 1700L, 2600L), "S", "N"),
    suelta = ifelse(seq_len(n) %in% c(11L, 501L, 1201L, 2001L, 2701L, 3501L, 4401L, 5301L),
                    "S", "N"),
    stringsAsFactors = FALSE
  )
  d <- d[orden, ]
  rownames(d) <- NULL
  d
}

test_that("la ventaja sobre la tabla es la de la particion entera", {
  directa <- function(x, y) {
    lupa:::.ventaja_en_grupos_repetidos(lupa:::.particion_dependencia(x, y))
  }
  en_la_tabla <- function(x, y) {
    y <- lupa:::.valores_relacion(y)
    lupa:::.ventaja_en_la_tabla(
      lupa:::.valores_relacion(x), match(y, unique(y[!is.na(y)]))
    )
  }
  casos <- list(
    # Un grupo de dos filas fuera de la moda; empatado; de una sola; con ausentes.
    list(x = c("a", "a", "b", "b", "c"), y = c("S", "S", "N", "N", "N"), es = TRUE),
    list(x = c("a", "a", "b", "b", "c"), y = c("S", "N", "N", "N", "N"), es = FALSE),
    list(x = c("a", "d", "b", "b", "c"), y = c("S", "N", "N", "N", "N"), es = FALSE),
    list(x = c("a", "a", "b", "b", NA), y = c("S", NA, "N", "N", "S"), es = FALSE),
    list(x = c("a", "a", "a", "b", "b"), y = c("S", "S", "N", "N", "N"), es = TRUE),
    list(x = c("a", "a", "a", "b", "b", "b"), y = c("S", "T", "N", "N", "N", "N"), es = FALSE),
    list(x = c("a", "b"), y = c("N", "N"), es = FALSE)
  )
  for (caso in casos) {
    expect_identical(directa(caso$x, caso$y), caso$es)
    expect_identical(en_la_tabla(caso$x, caso$y), caso$es)
  }
})

test_that("una dependencia que sostienen pocos lotes no se pierde en la muestra", {
  skip_on_cran()
  d <- .dcm_tabla()
  pares <- function(muestra) {
    r <- detectar_dependencias(d, muestra = muestra, umbral_casi_clave = 0.95)
    paste(r$determinante, r$dependiente)
  }
  expect_true("lote marca" %in% pares(Inf))
  con_muestra <- vapply(c(2000L, 2500L, 3000L), function(muestra) {
    encontrados <- pares(muestra)
    # La que no depende del lote no se informa con ninguna.
    expect_false("lote suelta" %in% encontrados)
    "lote marca" %in% encontrados
  }, logical(1L))
  expect_true(all(con_muestra))
})

test_that("la evidencia nombra los mismos grupos con muchos en conflicto", {
  set.seed(8)
  x <- sample(sprintf("k%03d", 1:300), 5000L, TRUE)
  y <- ifelse(stats::runif(5000L) < 0.1, "otro", paste0("v", substr(x, 2L, 3L)))
  resumen <- lupa:::.resumen_dependencia(x, y)
  expect_gt(length(resumen$grupos_conflicto), 200L)
  primeros <- sort(unique(resumen$x[resumen$grupo %in% resumen$grupos_conflicto]),
                   method = "radix")[1:5]
  evidencia <- lupa:::.evidencia_dependencia(resumen)
  expect_identical(
    regmatches(evidencia, gregexpr("k[0-9]{3}", evidencia))[[1L]], primeros
  )
})
