# Una politica que decide que es una ausencia cambia tambien los hallazgos que
# relacionan la ausencia de varias columnas, fuera de las que alcanza; y lo que
# no puede cambiarlos no los frena. Mas los casos de lectura de una politica
# que se median mal: el orden de los centinelas de un dominio, lo inferido en
# la fila de dominios, el tope de largo en `Inf`, la caja de una cadena.

.relacional_perfil <- function(datos, fecha, ...) {
  suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.POSIXct(fecha, tz = "UTC"), nombre = "t",
    analizar_dependencias = FALSE, ...
  )))
}

.relacional_comparar <- function(a, b) {
  as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
}

.relacional_afirmadas <- function(r) {
  h <- r[r$aspecto %in% c("hallazgo", "severidad_hallazgo", "conteo_hallazgo"), ,
         drop = FALSE]
  h[!as.character(h$cambio) %in% c("no_comparable", "no_evaluado"), , drop = FALSE]
}

.relacional_tipo <- function(r, tipo) {
  r[r$aspecto == "hallazgo" &
      (r$valor_anterior %in% tipo | r$valor_actual %in% tipo), , drop = FALSE]
}

# `est` vale "baja" en las 40 filas donde faltan `v` y `w`, y `a` falta donde
# `est` es "baja". Con `bloque`, esas filas son las primeras: la ausencia de `a`
# la explica `id`, no `est`.
.relacional_datos <- function(bloque = FALSE) {
  n <- 200L
  baja <- if (bloque) seq_len(40L) else seq(5L, 200L, by = 5L)
  d <- data.frame(id = seq_len(n), est = "activo", stringsAsFactors = FALSE)
  d$est[baja] <- "baja"
  d$v <- round(50 + (seq_len(n) %% 13), 1)
  d$w <- round(20 + (seq_len(n) %% 7), 1)
  d$v[baja] <- NA
  d$w[baja] <- NA
  d$monto <- round(10 + (seq_len(n) %% 31), 1)
  d$monto[baja] <- -9
  d$a <- ifelse(d$est == "baja", NA, round(1 + (seq_len(n) %% 5), 1))
  d
}

test_that("contar un texto o un numero como ausencia frena la ausencia de las otras columnas", {
  skip_on_cran()
  casos <- list(
    cadenas = list(list(), list(cadenas_ausencia = "baja")),
    sentinelas = list(list(sentinelas_numericos = numeric()),
                      list(sentinelas_numericos = -9))
  )
  for (bloque in c(FALSE, TRUE)) for (nombre in names(casos)) {
    d <- .relacional_datos(bloque)
    for (sentido in 1:2) {
      cfg_a <- casos[[nombre]][[sentido]]
      cfg_b <- casos[[nombre]][[3L - sentido]]
      r <- .relacional_comparar(
        do.call(.relacional_perfil, c(list(d, "2026-01-01"), cfg_a)),
        do.call(.relacional_perfil, c(list(d, "2026-02-01"), cfg_b))
      )
      info <- paste(nombre, sentido, bloque)
      # Los mismos datos: nada de lo que relaciona ausencias se afirma.
      relacionales <- .relacional_afirmadas(r)
      relacionales <- relacionales[
        relacionales$valor_anterior %in% c("faltantes_conjuntos",
                                           "posible_ausencia_estructural",
                                           "ausencia_dependiente") |
          relacionales$valor_actual %in% c("faltantes_conjuntos",
                                           "posible_ausencia_estructural",
                                           "ausencia_dependiente"), ,
        drop = FALSE
      ]
      expect_identical(nrow(relacionales), 0L, info = info)
      expect_identical(nrow(.relacional_afirmadas(r)), 0L, info = info)
    }
  }
})

test_that("una columna que entra en un grupo deja de tener su ausencia explicada aparte", {
  skip_on_cran()
  # La ausencia de `a` la explica `id`; contar "baja" o `-9` como ausencia pone
  # a `a` en un grupo con la columna alcanzada, y su explicacion desaparece.
  n <- 200L
  primeras <- seq_len(n) <= 40L
  casos <- list(
    list(data.frame(id = seq_len(n), est = ifelse(primeras, "baja", "activo"),
                    a = ifelse(primeras, NA_real_, seq_len(n)),
                    stringsAsFactors = FALSE),
         list(), list(cadenas_ausencia = "baja")),
    list(data.frame(id = seq_len(n), monto = ifelse(primeras, -9, seq_len(n)),
                    a = ifelse(primeras, NA_real_, seq_len(n))),
         list(sentinelas_numericos = numeric()), list(sentinelas_numericos = -9))
  )
  for (caso in casos) {
    r <- .relacional_comparar(
      do.call(.relacional_perfil, c(list(caso[[1L]], "2026-01-01"), caso[[2L]])),
      do.call(.relacional_perfil, c(list(caso[[1L]], "2026-02-01"), caso[[3L]]))
    )
    expect_identical(nrow(.relacional_afirmadas(r)), 0L)
    explicada <- .relacional_tipo(r, "posible_ausencia_estructural")
    expect_true(all(as.character(explicada$cambio) == "no_comparable"))
  }
})

test_that("una columna opcional que no puede entrar en un grupo no frena los grupos", {
  skip_on_cran()
  n <- 200L
  d <- data.frame(id = seq_len(n), c = rep(c("x", "y"), n / 2L),
                  a = round(1 + (seq_len(n) %% 9), 1),
                  b = round(2 + (seq_len(n) %% 11), 1), stringsAsFactors = FALSE)
  d$c[7L] <- NA
  antes <- d
  antes$a[seq(3L, 200L, by = 6L)] <- NA
  antes$b[seq(3L, 200L, by = 6L)] <- NA
  r <- .relacional_comparar(.relacional_perfil(antes, "2026-01-01"),
                            .relacional_perfil(d, "2026-02-01",
                                               columnas_opcionales = "c"))
  expect_identical(sum(r$aspecto == "configuracion_columnas_opcionales"), 1L)
  # El grupo `a, b` se resolvio de verdad: la opcional tiene una sola ausencia
  # y no podia entrar en ningun grupo.
  grupo <- .relacional_tipo(r, "faltantes_conjuntos")
  expect_identical(as.character(grupo$cambio), "resuelto")
})

test_that("los centinelas de un dominio son un conjunto y lo inferido no es politica", {
  skip_on_cran()
  n <- 120L
  fechas <- as.Date("2020-01-01") + seq_len(n)
  antes <- data.frame(fec = fechas)
  antes$fec[1:3] <- as.Date("2090-01-01")
  despues <- data.frame(fec = fechas)
  regla <- function(centinelas) {
    list(fec = list(no_futuras = TRUE, centinelas = centinelas))
  }
  r <- .relacional_comparar(
    .relacional_perfil(antes, "2026-01-01",
                       dominios = regla(c("1900-01-01", "9999-12-31"))),
    .relacional_perfil(despues, "2026-02-01",
                       dominios = regla(c("9999-12-31", "1900-01-01")))
  )
  expect_identical(sum(r$aspecto == "configuracion_dominios"), 0L)
  expect_identical(as.character(.relacional_tipo(r, "fecha_futura")$cambio),
                   "resuelto")
  # La misma politica e inferencias distintas -los datos cambiaron-: la fila de
  # configuracion no dice que la configuracion cambio.
  con_centinela <- data.frame(fec = fechas)
  con_centinela$fec[1:6] <- as.Date("1900-01-01")
  r <- .relacional_comparar(.relacional_perfil(con_centinela, "2026-01-01"),
                            .relacional_perfil(despues, "2026-02-01"))
  expect_false(any(r$aspecto == "configuracion_dominios" &
                     r$severidad %in% "error"))
})

test_that("el tope de largo en Inf no frena lo que ningun valor alcanza", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  n <- 60L
  base <- data.frame(x = sprintf("val%03d", seq_len(n)),
                     zona = sprintf("z%02d", seq_len(n) %% 7), stringsAsFactors = FALSE)
  cambio <- base
  cambio$x[2L] <- "val001"
  cambio$zona[2L] <- base$zona[1L]
  perfil <- function(datos, fecha, tope) {
    .relacional_perfil(datos, fecha, duplicados_aproximados = list(
      columnas = c("x", "zona"), umbral = 0.9, max_largo_valor = tope
    ))
  }
  r <- .relacional_comparar(perfil(base, "2026-01-01", 100),
                            perfil(cambio, "2026-02-01", Inf))
  verdad <- .relacional_comparar(perfil(base, "2026-01-01", Inf),
                                 perfil(cambio, "2026-02-01", Inf))
  esperado <- .relacional_tipo(verdad, c("duplicados_aproximados",
                                         "duplicados_exactos_columnas"))
  expect_gt(nrow(esperado), 0L)
  obtenido <- .relacional_tipo(r, esperado$valor_actual)
  expect_identical(as.character(obtenido$cambio), as.character(esperado$cambio))
})

test_that("dos cadenas que la deteccion pliega igual son la misma politica", {
  skip_on_cran()
  n <- 100L
  d <- data.frame(est = rep(c("Activo", "Otro"), c(70L, 30L)),
                  stringsAsFactors = FALSE)
  r <- .relacional_comparar(.relacional_perfil(d, "2026-01-01", cadenas_ausencia = "baja"),
                            .relacional_perfil(d, "2026-02-01", cadenas_ausencia = "BAJA "))
  expect_identical(sum(r$aspecto == "configuracion_cadenas_ausencia"), 0L)
  r <- .relacional_comparar(
    .relacional_perfil(d, "2026-01-01", cadenas_ausencia = list(est = "baja")),
    .relacional_perfil(d, "2026-02-01", cadenas_ausencia = list(est = "BAJA"))
  )
  expect_identical(sum(r$aspecto == "configuracion_cadenas_ausencia"), 0L)
})

test_that("una cadena con bytes que no son texto alcanza la columna donde se cuenta", {
  skip_on_cran()
  # La deteccion escribe los bytes que no son texto con escapes, y cuenta las
  # celdas con ese texto: la comparacion los pliega igual.
  cafe <- rawToChar(as.raw(c(0x63, 0x61, 0x66, 0xe9)))
  d <- data.frame(x = c(rep("caf<e9>", 8L), rep("otro", 32L), rep("mas", 10L)),
                  stringsAsFactors = FALSE)
  r <- .relacional_comparar(.relacional_perfil(d, "2026-01-01"),
                            .relacional_perfil(d, "2026-02-01", cadenas_ausencia = cafe))
  expect_identical(sum(r$aspecto == "configuracion_cadenas_ausencia"), 1L)
  expect_identical(nrow(.relacional_afirmadas(r)), 0L)
})

test_that("un centinela de mas de quince cifras se busca como lo cuenta el perfil", {
  skip_on_cran()
  # `9007199254740993` se lee como `2^53` pero no es el centinela: el perfil no
  # lo cuenta, y la politica no cambia la columna.
  antes <- data.frame(m = c(rep("10", 40L), rep("20", 40L),
                            rep("9007199254740993", 20L)), stringsAsFactors = FALSE)
  despues <- antes
  despues$m[81:100] <- "15"
  perfil <- function(datos, fecha, sentinelas) {
    .relacional_perfil(datos, fecha, sentinelas_numericos = sentinelas)
  }
  r <- .relacional_comparar(perfil(antes, "2026-01-01", numeric()),
                            perfil(despues, "2026-02-01", 9007199254740992))
  verdad <- .relacional_comparar(perfil(antes, "2026-01-01", numeric()),
                                 perfil(despues, "2026-02-01", numeric()))
  esperado <- .relacional_afirmadas(verdad)
  expect_gt(nrow(esperado), 0L)
  expect_identical(nrow(.relacional_afirmadas(r)), nrow(esperado))
})

test_that("una regla que el perfil no guarda se publica como no registrada", {
  skip_on_cran()
  d <- data.frame(v = c(1:50, rep(NA, 10)), g = rep(c("a", "b"), 30))
  a <- .relacional_perfil(d, "2026-01-01", aplicabilidad = list(v = ~ g == "a"))
  b <- .relacional_perfil(d, "2026-02-01", aplicabilidad = list(v = ~ g == "a"))
  a$meta$reglas_aplicabilidad <- NULL
  r <- .relacional_comparar(a, b)
  fila <- r[r$aspecto == "configuracion_aplicabilidad", , drop = FALSE]
  expect_identical(nrow(fila), 1L)
  expect_match(fila$valor_anterior, "no_registrado", fixed = TRUE)
  expect_false(grepl("(NA)", fila$valor_anterior, fixed = TRUE))
})

test_that("una ausencia declarada en un determinante puede cambiar la de cualquier otra", {
  skip_on_cran()
  # `a` falta donde `est` dice `baja`, y `b` falta segun `a`. Declarar `baja`
  # saca a `est` de los determinantes: son menos pruebas que corregir, y `b` pasa
  # el corte que no pasaba.
  perfil <- function(d, fecha, ...) suppressWarnings(suppressMessages(perfilar(
    d, fecha = as.POSIXct(fecha, tz = "UTC"), nombre = "t", analizar_dependencias = FALSE, ...
  )))
  set.seed(601)
  n <- 260L
  d <- data.frame(id = sample.int(n), est = rep(c("baja", "activo"), c(15L, 245L)),
                  a = rep(c(NA, "cat1", "cat2"), c(15L, 50L, 195L)),
                  b = round(stats::runif(n, 1, 50), 1))
  d$b[16:55] <- NA
  d <- d[order(d$id), ]
  antes <- perfil(d, "2026-01-01")
  ahora <- perfil(d, "2026-02-01", cadenas_ausencia = "baja")
  tiene <- function(p) "b" %in% p$hallazgos$columna[
    p$hallazgos$tipo_hallazgo == "ausencia_dependiente"]
  expect_false(tiene(antes))
  expect_true(tiene(ahora))
  r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(antes, ahora))))
  r <- r[r$columna %in% "b" & r$aspecto == "hallazgo", ]
  expect_gt(nrow(r), 0L)
  expect_true(all(r$cambio %in% c("no_comparable", "no_evaluado")))
})

test_that("declarar un valor que solo esta donde la regla no aplica no resuelve nada", {
  skip_on_cran()
  perfil <- function(d, fecha, ...) suppressWarnings(suppressMessages(perfilar(
    d, fecha = as.POSIXct(fecha, tz = "UTC"), nombre = "t", analizar_dependencias = FALSE,
    aplicabilidad = list(v = ~ g == "a"), ...
  )))
  d <- data.frame(id = 1:60, g = rep(c("a", "b"), each = 30L),
                  v = c(11:40, rep(c(-7, NA), 15L)))
  antes <- perfil(d, "2026-01-01")
  ahora <- perfil(d, "2026-02-01", sentinelas_numericos = -7)
  fuera <- "valor_fuera_de_aplicabilidad"
  expect_true(fuera %in% antes$hallazgos$tipo_hallazgo)
  expect_false(fuera %in% ahora$hallazgos$tipo_hallazgo)
  r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(antes, ahora))))
  expect_false(any(r$cambio %in% c("resuelto", "aparecido")))
  expect_true(any(r$valor_anterior %in% fuera & r$cambio == "no_comparable"))
})
