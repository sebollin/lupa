# El valor que decide una regla de aplicabilidad es el que tenia al perfilar:
# el perfil registra su huella y la comparacion la compara, sin leer entornos
# que pueden haber cambiado despues. Y una reescritura trivial lo es solo para
# los tipos de columna donde lo es.

.huella_perfil <- function(datos, fecha, regla, ...) {
  suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.POSIXct(fecha, tz = "UTC"), nombre = "t",
    analizar_dependencias = FALSE, aplicabilidad = list(v = regla), ...
  )))
}

.huella_comparar <- function(a, b) {
  as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
}

.huella_afirmadas <- function(r) {
  h <- r[r$aspecto %in% c("hallazgo", "severidad_hallazgo", "conteo_hallazgo"), ,
         drop = FALSE]
  h[!as.character(h$cambio) %in% c("no_comparable", "no_evaluado"), , drop = FALSE]
}

# `v` es constante en las filas `a` y tiene, en las `b`, atipicos que el
# perfil nuevo arregla.
.huella_datos <- function(arreglados = FALSE) {
  n <- 200L
  d <- data.frame(x = seq_len(n), g = rep(c("a", "b"), each = n / 2L),
                  stringsAsFactors = FALSE)
  d$v <- ifelse(d$g == "a", 5, round(50 + (seq_len(n) %% 17), 1))
  d$v[c(110L, 120L, 130L, 140L)] <- if (arreglados) 55 else c(900, 950, -800, 1000)
  d$v[c(150L, 160L)] <- NA
  d
}

test_that("una regla de base es la misma, y una que llama otra cosa no se certifica", {
  skip_on_cran()
  # Columnas, constantes y operadores de R base: se certifica y es la misma.
  for (regla in list(~ g %in% "b", ~ match(g, "b", nomatch = 0L) > 0L)) {
    info <- paste(deparse(regla), collapse = " ")
    r <- .huella_comparar(.huella_perfil(.huella_datos(), "2026-01-01", regla),
                          .huella_perfil(.huella_datos(TRUE), "2026-02-01", regla))
    expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 0L, info = info)
    atipicos <- r[r$aspecto == "hallazgo" & r$valor_anterior %in% "outliers", ]
    expect_identical(as.character(atipicos$cambio), "resuelto", info = info)
  }
  # Una funcion de otro paquete: no se certifica, aunque la regla sea la
  # misma. Se declara y no se afirma lo que decide.
  reglas <- list(~ g == utils::head(c("b", "a"), 1L),
                 ~ g == "b" & complete.cases(x, g))
  for (regla in reglas) {
    info <- paste(deparse(regla), collapse = " ")
    r <- .huella_comparar(.huella_perfil(.huella_datos(), "2026-01-01", regla),
                          .huella_perfil(.huella_datos(TRUE), "2026-02-01", regla))
    fila <- r[r$aspecto == "configuracion_aplicabilidad", , drop = FALSE]
    expect_identical(as.character(fila$cambio), "no_comparable", info = info)
    expect_match(fila$descripcion, "no se puede comparar", fixed = TRUE, info = info)
    expect_identical(nrow(.huella_afirmadas(r[r$columna %in% "v", ])), 0L,
                     info = info)
  }
  # Con la misma configuracion y los mismos datos, ninguna fila.
  r <- .huella_comparar(.huella_perfil(.huella_datos(), "2026-01-01", ~ g %in% "a"),
                        .huella_perfil(.huella_datos(), "2026-02-01", ~ g %in% "a"))
  expect_identical(nrow(r), 0L)
  # Un perfil sin huella -de una version anterior- se compara leyendo la regla.
  a <- .huella_perfil(.huella_datos(), "2026-01-01", ~ g == "b")
  b <- .huella_perfil(.huella_datos(TRUE), "2026-02-01", ~ "b" == g)
  a$meta$huellas_aplicabilidad <- NULL
  r <- .huella_comparar(a, b)
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 0L)
  atipicos <- r[r$aspecto == "hallazgo" & r$valor_anterior %in% "outliers", ]
  expect_identical(as.character(atipicos$cambio), "resuelto")
})

test_that("lo que cambia en el entorno despues de perfilar no cambia la regla perfilada", {
  skip_on_cran()
  d <- .huella_datos()
  compartida <- local({ k <- 10; ~ x <= k })
  a <- .huella_perfil(d, "2026-01-01", compartida)
  environment(compartida)$k <- 90
  b <- .huella_perfil(d, "2026-02-01", compartida)
  r <- .huella_comparar(a, b)
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_identical(nrow(.huella_afirmadas(r)), 0L)
  # Un `T` del global que tapaba al de base al perfilar. La formula se escribe
  # en el global, como en una sesion: escrita aca, su entorno llega antes al de
  # base que al global.
  regla <- stats::as.formula("~ x <= 90 & (T | x <= 5)", env = globalenv())
  assign("T", FALSE, envir = globalenv())
  on.exit(if (exists("T", envir = globalenv(), inherits = FALSE)) {
    rm("T", envir = globalenv())
  }, add = TRUE)
  a <- .huella_perfil(d, "2026-01-01", regla)
  rm("T", envir = globalenv())
  b <- .huella_perfil(d, "2026-02-01", regla)
  r <- .huella_comparar(a, b)
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_identical(nrow(.huella_afirmadas(r)), 0L)
})

test_that("una regla que asigna no se certifica", {
  skip_on_cran()
  d <- .huella_datos()
  pares <- list(
    lambda = list(
      local({ k <- 10; ~ x <= k & vapply(x, function(z) { k <- 0; z > k }, logical(1L)) }),
      local({ k <- 190; ~ x <= k & vapply(x, function(z) { k <- 0; z > k }, logical(1L)) })
    ),
    despues = list(local({ k <- 10; ~ (x <= k) & { k <- 5; TRUE } }),
                   local({ k <- 190; ~ (x <= k) & { k <- 5; TRUE } }))
  )
  for (nombre in names(pares)) {
    r <- .huella_comparar(.huella_perfil(d, "2026-01-01", pares[[nombre]][[1L]]),
                          .huella_perfil(d, "2026-02-01", pares[[nombre]][[2L]]))
    expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L, info = nombre)
    expect_identical(nrow(.huella_afirmadas(r)), 0L, info = nombre)
  }
  # Una regla que asigna no se certifica, ni comparada consigo misma.
  regla <- ~ { u <- "b"; g == u }
  r <- .huella_comparar(.huella_perfil(.huella_datos(), "2026-01-01", regla),
                        .huella_perfil(.huella_datos(TRUE), "2026-02-01", regla))
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_identical(nrow(.huella_afirmadas(r[r$columna %in% "v", ])), 0L)
})

test_that("una reescritura trivial no vale donde la clase o el operador son otros", {
  skip_on_cran()
  d <- .huella_datos()
  pares <- list(
    no_propio = list(local({ `!` <- function(x) rep(TRUE, length(x)); ~ !(x <= 50) }),
                     ~ 50 < x),
    llave_propia = list(local({ `{` <- function(...) rep(TRUE, 200L); ~ { x <= 10 } }),
                        ~ x <= 10)
  )
  for (nombre in names(pares)) {
    r <- .huella_comparar(.huella_perfil(d, "2026-01-01", pares[[nombre]][[1L]]),
                          .huella_perfil(d, "2026-02-01", pares[[nombre]][[2L]]))
    expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L, info = nombre)
    expect_identical(nrow(.huella_afirmadas(r)), 0L, info = nombre)
  }
  # Un entero contra un texto se escribe como texto: `100000L` es "100000" y
  # `100000`, "1e+05".
  texto <- data.frame(cod = rep(c("100000", "1e+05", "7"), length.out = 200L),
                      stringsAsFactors = FALSE)
  texto$v <- ifelse(texto$cod == "100000", 5, seq_len(200))
  r <- .huella_comparar(.huella_perfil(texto, "2026-01-01", ~ cod == 100000L),
                        .huella_perfil(texto, "2026-02-01", ~ cod == 100000))
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_identical(nrow(.huella_afirmadas(r)), 0L)
  # Una columna de una clase con su propio `<=`: la regla queda como se escribio.
  clase <- d
  clase$s <- structure(clase$x, class = "umbral_propio")
  registerS3method("Ops", "umbral_propio", function(e1, e2) {
    valor <- get(.Generic)(unclass(e1), unclass(e2))
    if (.Generic %in% c("<=", ">=")) !valor else valor
  }, envir = environment())
  r <- .huella_comparar(.huella_perfil(clase, "2026-01-01", ~ !(s <= 50)),
                        .huella_perfil(clase, "2026-02-01", ~ 50 < s))
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_identical(nrow(.huella_afirmadas(r)), 0L)
})

test_that("las columnas de un hallazgo se leen de su lista y no de su texto", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  for (nombre in c("a ", "a,b")) {
    d <- data.frame(id = seq_len(40L), check.names = FALSE)
    d[[nombre]] <- c("Montevideo", "montevideo", sprintf("otro_%02d", 3:40))
    d[["c"]] <- c("Centro", "centro", sprintf("z_%02d", 3:40))
    duplicados <- list(columnas = c(nombre, "c"), umbral = 0.85)
    a <- suppressWarnings(suppressMessages(perfilar(
      d, fecha = as.POSIXct("2026-01-01", tz = "UTC"), analizar_dependencias = FALSE,
      normalizar = stats::setNames(list(FALSE), nombre),
      duplicados_aproximados = duplicados
    )))
    b <- suppressWarnings(suppressMessages(perfilar(
      d, fecha = as.POSIXct("2026-02-01", tz = "UTC"), analizar_dependencias = FALSE,
      normalizar = TRUE, duplicados_aproximados = duplicados
    )))
    r <- .huella_comparar(a, b)
    expect_identical(nrow(.huella_afirmadas(r)), 0L, info = nombre)
  }
})

test_that("una politica se compara exacta", {
  skip_on_cran()
  d <- data.frame(x = c(rep(50, 40L), rep(100 + 5e-8, 20L)))
  perfil <- function(fecha, maximo) {
    suppressWarnings(suppressMessages(perfilar(
      d, fecha = as.POSIXct(fecha, tz = "UTC"), analizar_dependencias = FALSE,
      dominios = list(x = list(minimo = 0, maximo = maximo))
    )))
  }
  r <- .huella_comparar(perfil("2026-01-01", 100), perfil("2026-02-01", 100 + 1e-7))
  expect_identical(sum(r$aspecto == "configuracion_dominios"), 1L)
  expect_identical(nrow(.huella_afirmadas(r)), 0L)
})

test_that("el tope de largo en Inf no frena textos cortos con la normalizacion de omision", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  n <- 60L
  base <- data.frame(x = sprintf("val%05d", seq_len(n)),
                     y = sprintf("zon%05d", seq_len(n) %% 7), stringsAsFactors = FALSE)
  cambio <- base
  cambio$x[2L] <- "val00001"
  cambio$y[2L] <- base$y[1L]
  perfil <- function(datos, fecha, tope) {
    suppressWarnings(suppressMessages(perfilar(
      datos, fecha = as.POSIXct(fecha, tz = "UTC"), analizar_dependencias = FALSE,
      duplicados_aproximados = list(columnas = c("x", "y"), umbral = 0.9,
                                    max_largo_valor = tope)
    )))
  }
  r <- .huella_comparar(perfil(base, "2026-01-01", 20), perfil(cambio, "2026-02-01", Inf))
  verdad <- .huella_comparar(perfil(base, "2026-01-01", 20), perfil(cambio, "2026-02-01", 20))
  esperado <- verdad[verdad$aspecto == "hallazgo" & !is.na(verdad$valor_actual) &
                       verdad$valor_actual %in% c("duplicados_aproximados",
                                                  "duplicados_exactos_columnas"), ]
  expect_gt(nrow(esperado), 0L)
  obtenido <- r[r$aspecto == "hallazgo" & r$valor_actual %in% esperado$valor_actual, ]
  expect_identical(as.character(obtenido$cambio), as.character(esperado$cambio))
})
