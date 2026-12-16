# Una regla de aplicabilidad usa los valores que resuelve su entorno, se llamen
# como se llamen; lo que no se puede resolver con certeza no se da por igual.
# Y la misma regla escrita de un modo trivialmente distinto es la misma.

.entorno_perfil <- function(datos, fecha, regla) {
  suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.POSIXct(fecha, tz = "UTC"), nombre = "t",
    analizar_dependencias = FALSE, aplicabilidad = list(v = regla)
  )))
}

.entorno_comparar <- function(a, b) {
  as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
}

.entorno_afirmadas <- function(r) {
  h <- r[r$aspecto %in% c("hallazgo", "severidad_hallazgo", "conteo_hallazgo"), ,
         drop = FALSE]
  h[!as.character(h$cambio) %in% c("no_comparable", "no_evaluado"), , drop = FALSE]
}

# `v` es constante en las filas `a` y tiene, en las `b`, atipicos que el
# perfil nuevo arregla; `x` va de 1 a 200, y `g` y `flag` separan las filas.
.entorno_datos <- function(arreglados = FALSE) {
  n <- 200L
  d <- data.frame(
    x = seq_len(n), g = rep(c("a", "b"), each = n / 2L),
    flag = rep(c(TRUE, FALSE), n / 2L), stringsAsFactors = FALSE
  )
  d$v <- ifelse(d$g == "a", 5, round(50 + (seq_len(n) %% 17), 1))
  d$v[c(110L, 120L, 130L, 140L)] <- if (arreglados) 55 else c(900, 950, -800, 1000)
  d$v[c(150L, 160L)] <- NA
  d
}

test_that("un nombre de R base tapado en el entorno de la regla se compara", {
  skip_on_cran()
  d <- .entorno_datos()
  pares <- list(
    t = list(local({ t <- 10; ~ x <= t }), local({ t <- 190; ~ x <= t })),
    c = list(local({ c <- "a"; ~ g == c }), local({ c <- "b"; ~ g == c })),
    levels = list(local({ levels <- "a"; ~ g %in% levels }),
                  local({ levels <- c("a", "b"); ~ g %in% levels })),
    get = list(local({ k <- 1:10; ~ x <= get("k") }),
               local({ k <- 1:190; ~ x <= get("k") }))
  )
  for (nombre in names(pares)) {
    r <- .entorno_comparar(.entorno_perfil(d, "2026-01-01", pares[[nombre]][[1L]]),
                           .entorno_perfil(d, "2026-02-01", pares[[nombre]][[2L]]))
    fila <- r[r$aspecto == "configuracion_aplicabilidad", , drop = FALSE]
    expect_identical(nrow(fila), 1L, info = nombre)
    expect_identical(as.character(fila$cambio), "no_comparable", info = nombre)
    expect_identical(as.character(fila$severidad), "error", info = nombre)
    expect_identical(nrow(.entorno_afirmadas(r)), 0L, info = nombre)
  }
})

test_that("lo que la regla toma del global o de un paquete adjunto no se sabe", {
  skip_on_cran()
  d <- .entorno_datos()
  # El global no viaja con el perfil: lo que la regla leyo ahi al perfilar no
  # es lo que hay al comparar, aunque el nombre ya no este.
  assign("state.abb", "a", envir = globalenv())
  on.exit(if (exists("state.abb", envir = globalenv(), inherits = FALSE)) {
    rm("state.abb", envir = globalenv())
  }, add = TRUE)
  a <- .entorno_perfil(d, "2026-01-01", ~ g %in% state.abb)
  rm("state.abb", envir = globalenv())
  b <- .entorno_perfil(d, "2026-02-01", ~ g %in% state.abb)
  r <- .entorno_comparar(a, b)
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_identical(nrow(.entorno_afirmadas(r)), 0L)
  # Una funcion que lee algo que no es la regla -el reloj- tampoco.
  r <- .entorno_comparar(.entorno_perfil(d, "2026-01-01", ~ x <= nchar(date())),
                         .entorno_perfil(d, "2026-02-01", ~ x <= nchar(date())))
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_identical(nrow(.entorno_afirmadas(r)), 0L)
})

test_that("una reescritura trivial de una regla de base no la hace otra", {
  skip_on_cran()
  antes <- .entorno_datos()
  despues <- .entorno_datos(arreglados = TRUE)
  local_en <- function(valor) local({ k <- valor; ~ x <= k })
  pares <- list(
    entero = list(~ x > 0, ~ x > 0L),
    llaves = list(~ { g == "b" }, ~ g == "b"),
    logico = list(~ g == "b" | flag == TRUE, ~ g == "b" | flag == T),
    entero_local = list(local_en(200L), local_en(200)),
    base = list(~ base::is.element(g, "b"), ~ is.element(g, "b")),
    negacion = list(~ !(g != "b"), ~ g == "b")
  )
  for (nombre in names(pares)) {
    r <- .entorno_comparar(.entorno_perfil(antes, "2026-01-01", pares[[nombre]][[1L]]),
                           .entorno_perfil(despues, "2026-02-01", pares[[nombre]][[2L]]))
    expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 0L, info = nombre)
    atipicos <- r[r$aspecto == "hallazgo" & r$columna %in% "v" &
                    r$valor_anterior %in% "outliers", , drop = FALSE]
    expect_identical(as.character(atipicos$cambio), "resuelto", info = nombre)
  }
  # Lo que liga o cita la regla, o `get()`, no se certifica: se declara, aunque
  # sea la misma regla.
  pares <- list(
    asigna = list(~ { u <- "b"; g == u }, ~ { u <- "b"; g == u }),
    funcion = list(~ vapply(g, function(z) z == "b", logical(1)),
                   ~ vapply(g, function(z) z == "b", logical(1))),
    cita = list(~ g == as.character(quote(b)), ~ g == as.character(quote(b))),
    get_valor = list(local({ k <- 200; ~ x <= get("k") }), ~ x <= 200)
  )
  for (nombre in names(pares)) {
    r <- .entorno_comparar(.entorno_perfil(antes, "2026-01-01", pares[[nombre]][[1L]]),
                           .entorno_perfil(despues, "2026-02-01", pares[[nombre]][[2L]]))
    expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L, info = nombre)
    expect_identical(nrow(.entorno_afirmadas(r[r$columna %in% "v", ])), 0L,
                     info = nombre)
  }
})

test_that("una suma con los lados al reves no se da por la misma regla", {
  skip_on_cran()
  # El NA o el NaN que da una suma no es siempre el mismo con los lados al
  # reves, y una clase con su propia suma puede no conmutar: no se afirma.
  d <- .entorno_datos()
  r <- .entorno_comparar(.entorno_perfil(d, "2026-01-01", ~ (x + v) > 5),
                         .entorno_perfil(d, "2026-02-01", ~ (v + x) > 5))
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_identical(nrow(.entorno_afirmadas(r)), 0L)
})
