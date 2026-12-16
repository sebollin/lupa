# Una politica que cambio frena solo lo que puede tocar: los hallazgos de las
# columnas que alcanza, y no los de la tabla. Lo que se arreglo en otra
# columna, o en una columna donde el valor que una lista declara y la otra no
# no esta, se sigue afirmando. Y una politica que un perfil no registra, o que
# cambia sin cambiar de nombre (otra regla en la misma columna, otra
# normalizacion en una columna), se declara y no se afirma lo que decide.

.alcance_perfil <- function(datos, fecha, ...) {
  suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.POSIXct(fecha, tz = "UTC"),
    analizar_dependencias = FALSE, ...
  )))
}

.alcance_comparar <- function(a, b) {
  as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
}

.alcance_fila <- function(r, tipo, columna = NULL) {
  r <- r[r$aspecto == "hallazgo" &
           (r$valor_anterior %in% tipo | r$valor_actual %in% tipo), , drop = FALSE]
  if (!is.null(columna)) r <- r[r$columna %in% columna, , drop = FALSE]
  r
}

.alcance_afirmadas <- function(r) {
  h <- r[r$aspecto %in% c("hallazgo", "severidad_hallazgo", "conteo_hallazgo"), ,
         drop = FALSE]
  h[!as.character(h$cambio) %in% c("no_comparable", "no_evaluado"), , drop = FALSE]
}

test_that("una politica que no alcanza ninguna columna no frena las filas repetidas", {
  skip_on_cran()
  d <- data.frame(id_txt = c("a1", "a2", "a3", "a4", "a5"),
                  ciudad = c("Montevideo", "Salto", "Rivera", "Rocha", "Artigas"),
                  stringsAsFactors = FALSE)
  d2 <- rbind(d, d[1, , drop = FALSE])
  numeros <- data.frame(x = 1:5)
  numeros2 <- data.frame(x = c(1:5, 5L))
  casos <- list(
    list(d, d2, list(sentinelas_numericos = -9)),
    list(d, d2, list(centinelas_fecha = "1900-01-01")),
    list(numeros, numeros2, list(cadenas_ausencia = "baja"))
  )
  for (caso in casos) {
    info <- names(caso[[3L]])
    a <- .alcance_perfil(caso[[1L]], "2026-01-01")
    b <- do.call(.alcance_perfil, c(list(caso[[2L]], "2026-02-01"), caso[[3L]]))
    r <- .alcance_comparar(a, b)
    expect_true(any(grepl("^configuracion_", r$aspecto)), info = info)
    fila <- .alcance_fila(r, "filas_duplicadas")
    expect_identical(as.character(fila$cambio), "aparecido", info = info)
  }
})

test_that("una politica de otra columna no frena la clave ni los atipicos", {
  skip_on_cran()
  a <- data.frame(id = c("a", "b", "c", "d"), gasto = c(10, 20, NA, NA),
                  stringsAsFactors = FALSE)
  b <- data.frame(id = c("a", "b", "c", "c"), gasto = c(10, 20, NA, NA),
                  stringsAsFactors = FALSE)
  for (movida in list(list(columnas_opcionales = "gasto"),
                      list(aplicabilidad = list(gasto = ~ id != "d")))) {
    info <- names(movida)
    r <- .alcance_comparar(
      .alcance_perfil(a, "2026-01-01", clave = "id"),
      do.call(.alcance_perfil, c(list(b, "2026-02-01", clave = "id"), movida))
    )
    expect_identical(
      as.character(.alcance_fila(r, "clave_no_unica")$cambio), "aparecido",
      info = info
    )
  }
  # Declarar opcional una columna sin faltantes no cambia nada: los atipicos de
  # `v` que se arreglaron salen resueltos.
  set.seed(4)
  v <- data.frame(v = round(runif(80, 10, 20), 1), w = c(NA, round(runif(79), 2)))
  v$v[1:3] <- c(500, 600, 700)
  limpio <- v
  limpio$v[1:3] <- 15
  r <- .alcance_comparar(
    .alcance_perfil(v, "2026-01-01"),
    .alcance_perfil(limpio, "2026-02-01", columnas_opcionales = "v")
  )
  expect_true(any(r$aspecto == "configuracion_columnas_opcionales"))
  expect_identical(as.character(.alcance_fila(r, "outliers", "v")$cambio), "resuelto")
})

test_that("un centinela o una cadena que no estan en la columna no frenan lo que se arreglo en ella", {
  skip_on_cran()
  set.seed(5)
  d <- data.frame(
    v = round(runif(120, 10, 20), 1),
    ciudad = c(rep("Montevideo", 110), rep("montevideo", 10)),
    estado = rep(c("activo", "baja", "activo"), 40),
    stringsAsFactors = FALSE
  )
  d$v[1:3] <- c(500, 600, 700)
  limpio <- d
  limpio$v[1:3] <- 15
  limpio$ciudad[limpio$ciudad == "montevideo"] <- "Montevideo"
  antes <- .alcance_perfil(d, "2026-01-01")
  # -9 no esta en `v`: los atipicos que se arreglaron siguen resueltos.
  r <- .alcance_comparar(antes, .alcance_perfil(limpio, "2026-02-01",
                                                sentinelas_numericos = -9))
  expect_true(any(r$aspecto == "configuracion_sentinelas_numericos"))
  expect_identical(as.character(.alcance_fila(r, "outliers", "v")$cambio), "resuelto")
  # `baja` esta en `estado` y no en `ciudad`: las mayusculas de `ciudad` que se
  # arreglaron siguen resueltas, y lo que la cadena decide en `estado` no se
  # afirma.
  r2 <- .alcance_comparar(antes, .alcance_perfil(limpio, "2026-02-01",
                                                 cadenas_ausencia = "baja"))
  expect_true(any(r2$aspecto == "configuracion_cadenas_ausencia"))
  expect_identical(
    as.character(.alcance_fila(r2, "mayusculas_inconsistentes", "ciudad")$cambio),
    "resuelto"
  )
  estado <- r2[r2$columna %in% "estado" &
                 r2$aspecto %in% c("hallazgo", "severidad_hallazgo", "conteo_hallazgo"), ,
               drop = FALSE]
  expect_gt(nrow(estado), 0L)
  expect_true(all(as.character(estado$cambio) == "no_comparable"))
  # El control: con -9 en `v`, lo que se arreglo en `v` ya no se afirma.
  con_centinela <- limpio
  con_centinela$v[4:6] <- -9
  r3 <- .alcance_comparar(antes, .alcance_perfil(con_centinela, "2026-02-01",
                                                 sentinelas_numericos = -9))
  expect_identical(
    as.character(.alcance_fila(r3, "outliers", "v")$cambio), "no_comparable"
  )
})

test_that("el umbral de los duplicados y la normalizacion no deciden los duplicados exactos", {
  skip_on_cran()
  a <- data.frame(
    x = c("Montevideo", "Montevideo", "Salto", "Rivera", "Rocha", "Artigas",
          "Canelones", "Maldonado", "Colonia", "Soriano"),
    y = c("Centro", "Centro", "Norte", "Sur", "Este", "Oeste", "Centro", "Este",
          "Oeste", "Sur"),
    stringsAsFactors = FALSE
  )
  b <- a
  b$y[2] <- "Pocitos"
  dup <- function(umbral) list(columnas = c("x", "y"), umbral = umbral)
  antes <- .alcance_perfil(a, "2026-01-01", duplicados_aproximados = dup(0.8))
  expect_true("duplicados_exactos_columnas" %in% antes$hallazgos$tipo_hallazgo)
  r <- .alcance_comparar(
    antes, .alcance_perfil(b, "2026-02-01", duplicados_aproximados = dup(0.9))
  )
  expect_true(any(r$aspecto == "configuracion_duplicados_aproximados"))
  expect_identical(
    as.character(.alcance_fila(r, "duplicados_exactos_columnas")$cambio), "resuelto"
  )
  r2 <- .alcance_comparar(
    antes, .alcance_perfil(b, "2026-02-01", duplicados_aproximados = dup(0.8),
                           normalizar = FALSE)
  )
  expect_true(any(r2$aspecto == "configuracion_normalizacion"))
  expect_identical(
    as.character(.alcance_fila(r2, "duplicados_exactos_columnas")$cambio), "resuelto"
  )
})

test_that("la normalizacion de una columna se declara y no resuelve sus casi duplicados", {
  skip_on_cran()
  d <- data.frame(id = 1:100,
                  ciudad = c(rep("Montevideo", 90), rep("MONTEVIDEO", 10)),
                  depto = c(rep("Canelones", 90), rep("CANELONES", 10)),
                  stringsAsFactors = FALSE)
  con <- .alcance_perfil(d, "2026-01-01")
  sin <- .alcance_perfil(d, "2026-02-01", normalizar = list(ciudad = FALSE))
  expect_true("casi_duplicados_vocabulario" %in%
                con$hallazgos$tipo_hallazgo[con$hallazgos$columna == "ciudad"])
  r <- .alcance_comparar(con, sin)
  fila <- r[r$aspecto == "configuracion_normalizacion", , drop = FALSE]
  expect_identical(nrow(fila), 1L)
  expect_match(fila$valor_actual, "ciudad", fixed = TRUE)
  expect_identical(
    as.character(.alcance_fila(r, "casi_duplicados_vocabulario", "ciudad")$cambio),
    "no_comparable"
  )
  # Al reves, tampoco aparece.
  r2 <- .alcance_comparar(
    .alcance_perfil(d, "2026-01-01", normalizar = list(ciudad = FALSE)),
    .alcance_perfil(d, "2026-02-01")
  )
  expect_identical(nrow(.alcance_afirmadas(r2)), 0L)
})

test_that("otra regla de aplicabilidad en la misma columna se declara y no afirma sus hallazgos", {
  skip_on_cran()
  d <- data.frame(tipo = c(rep("A", 10), rep("B", 10)),
                  gasto = c(rep(100, 10), rep(NA, 10)),
                  extra = c(rep(50, 10), rep(NA, 10)),
                  stringsAsFactors = FALSE)
  for (despues in list(list(gasto = ~ tipo == "B"),
                       list(gasto = ~ tipo == "B", extra = ~ tipo == "A"))) {
    r <- .alcance_comparar(
      .alcance_perfil(d, "2026-01-01", aplicabilidad = list(gasto = ~ tipo == "A")),
      .alcance_perfil(d, "2026-02-01", aplicabilidad = despues)
    )
    fila <- r[r$aspecto == "configuracion_aplicabilidad", , drop = FALSE]
    expect_identical(nrow(fila), 1L)
    expect_match(fila$valor_anterior, "tipo == \"A\"", fixed = TRUE)
    expect_identical(nrow(.alcance_afirmadas(r)), 0L)
  }
  # La misma regla escrita de otro modo trivial es la misma: no hay fila.
  r <- .alcance_comparar(
    .alcance_perfil(d, "2026-01-01", aplicabilidad = list(gasto = ~ tipo == "A")),
    .alcance_perfil(d, "2026-02-01", aplicabilidad = list(gasto = ~ "A" == tipo))
  )
  expect_false(any(r$aspecto == "configuracion_aplicabilidad"))
  expect_identical(nrow(.alcance_afirmadas(r)), 0L)
  # Una equivalente que la comparacion no reconoce -`%in%` es `==` solo si la
  # columna no tiene faltantes, y el texto no lo dice-: no se afirma que cambio
  # ni lo que decide.
  r <- .alcance_comparar(
    .alcance_perfil(d, "2026-01-01", aplicabilidad = list(gasto = ~ tipo == "A")),
    .alcance_perfil(d, "2026-02-01", aplicabilidad = list(gasto = ~ tipo %in% "A"))
  )
  fila <- r[r$aspecto == "configuracion_aplicabilidad", , drop = FALSE]
  expect_identical(as.character(fila$cambio), "no_comparable")
  expect_identical(as.character(fila$severidad), "error")
  expect_identical(nrow(.alcance_afirmadas(r)), 0L)
})

test_that("una politica que un perfil no registra se declara y no se afirma lo que decide", {
  skip_on_cran()
  n <- 120L
  d <- data.frame(
    id = seq_len(n),
    ciudad = rep(c("Montevideo", "Salto", "Paysandu", "montevideo",
                   "Montevideo "), c(76, 20, 16, 4, 4)),
    v = c(-9, -9, round(seq(10, 20, length.out = n - 2), 2)),
    estado = rep(c("activo", "baja", "activo", "activo"), n / 4),
    conyuge = ifelse(seq_len(n) %% 2 == 0, "x", NA),
    tipo = rep(c("A", "B"), n / 2),
    stringsAsFactors = FALSE
  )
  casos <- list(
    list(campo = "normalizacion", fila = "configuracion_normalizacion",
         movida = list(normalizar = FALSE)),
    list(campo = "sentinelas_numericos", fila = "configuracion_sentinelas_numericos",
         movida = list(sentinelas_numericos = numeric())),
    list(campo = "cadenas_ausencia", fila = "configuracion_cadenas_ausencia",
         movida = list(cadenas_ausencia = "baja")),
    list(campo = "columnas_opcionales", fila = "configuracion_columnas_opcionales",
         movida = list(columnas_opcionales = "conyuge")),
    list(campo = "declaracion_aplicabilidad", fila = "configuracion_aplicabilidad",
         movida = list(aplicabilidad = list(v = ~ tipo == "A")))
  )
  for (caso in casos) {
    viejo <- .alcance_perfil(d, "2026-01-01")
    viejo$meta[[caso$campo]] <- NULL
    nuevo <- do.call(.alcance_perfil, c(list(d, "2026-02-01"), caso$movida))
    for (r in list(.alcance_comparar(viejo, nuevo))) {
      fila <- r[r$aspecto == caso$fila, , drop = FALSE]
      expect_identical(nrow(fila), 1L, info = caso$campo)
      expect_identical(as.character(fila$cambio), "no_comparable", info = caso$campo)
      expect_identical(as.character(fila$severidad), "sospechoso", info = caso$campo)
      expect_identical(nrow(.alcance_afirmadas(r)), 0L, info = caso$campo)
    }
  }
})

test_that("una lectura que muestreo no frena el patron raro por la configuracion de patrones", {
  skip_on_cran()
  # Que un `patron_raro` de una lectura muestreada no se afirme es una decision
  # de la regla de la lectura, no de la fila de patrones: con la lectura nueva
  # entera, el patron que se arreglo en toda la tabla sale resuelto.
  set.seed(11)
  d <- data.frame(id = 1:400,
                  ciudad = sample(c("Montevideo", "Salto", "Rivera"), 400, TRUE),
                  stringsAsFactors = FALSE)
  d$ciudad[c(3, 18, 45, 77, 120, 250)] <- "MONTEVIDEO"
  limpio <- d
  limpio$ciudad[limpio$ciudad == "MONTEVIDEO"] <- "Montevideo"
  # Con 350 de las 400 filas es raro en la tabla tambien; con 100 no se sabe, y
  # el motivo es la muestra y no la configuracion.
  despues <- .alcance_perfil(limpio, "2026-02-01", muestra = Inf)
  for (muestra in c(350, 100)) {
    antes <- .alcance_perfil(d, "2026-01-01", muestra = muestra)
    expect_true("patron_raro" %in% antes$hallazgos$tipo_hallazgo)
    r <- .alcance_comparar(antes, despues)
    expect_true(any(r$aspecto == "configuracion_patrones"))
    fila <- .alcance_fila(r, "patron_raro")
    if (muestra == 350) {
      expect_identical(as.character(fila$cambio), "resuelto")
    } else {
      expect_identical(as.character(fila$cambio), "no_comparable")
      expect_match(fila$descripcion, "filas le\u00eddas de 400", fixed = TRUE)
    }
  }
})
