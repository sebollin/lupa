# Lo que una politica que cambio puede tocar lo deciden los valores que las dos
# listas tratan distinto, buscados enteros y con el pliegue de la deteccion; las
# reglas por columna se comparan por el nombre de su columna; y una regla de
# aplicabilidad es la misma si da el mismo valor en cada fila por su forma, no
# por como se escribio.

.valores_perfil <- function(datos, fecha, ...) {
  suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.POSIXct(fecha, tz = "UTC"),
    analizar_dependencias = FALSE, ...
  )))
}

.valores_comparar <- function(a, b) {
  as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
}

.valores_fila <- function(r, tipo, columna = NULL) {
  r <- r[r$aspecto == "hallazgo" &
           (r$valor_anterior %in% tipo | r$valor_actual %in% tipo), , drop = FALSE]
  if (!is.null(columna)) r <- r[r$columna %in% columna, , drop = FALSE]
  r
}

.valores_afirmadas <- function(r) {
  h <- r[r$aspecto %in% c("hallazgo", "severidad_hallazgo", "conteo_hallazgo"), ,
         drop = FALSE]
  h[!as.character(h$cambio) %in% c("no_comparable", "no_evaluado"), , drop = FALSE]
}

test_that("las reglas por columna de normalizar y dominios se comparan por su columna", {
  skip_on_cran()
  n <- 300L
  ciudad <- c(rep("Montevideo", n - 20L), rep("MONTEVIDEO", 20L))
  d1 <- data.frame(id = seq_len(n), Ciudad = ciudad, stringsAsFactors = FALSE)
  d2 <- data.frame(id = seq_len(n), ciudad = ciudad, monto_txt = ciudad,
                   stringsAsFactors = FALSE)
  numeros <- c(rep(10, n - 5L), 5000, 6000, 7000, 8000, 9000)
  d3 <- data.frame(a = numeros, b = numeros)
  regla <- list(minimo = 0, maximo = 100)
  casos <- list(
    list(d1, list(normalizar = list(ciudad = FALSE)),
         list(normalizar = list(Ciudad = FALSE)), "configuracion_normalizacion"),
    list(d2, list(normalizar = list(ciudad = FALSE)),
         list(normalizar = list(monto_txt = FALSE)), "configuracion_normalizacion"),
    list(d3, list(dominios = list(a = regla)), list(dominios = list(b = regla)),
         "configuracion_dominios")
  )
  for (caso in casos) {
    info <- paste(names(caso[[2L]]), names(caso[[2L]][[1L]]))
    r <- .valores_comparar(
      do.call(.valores_perfil, c(list(caso[[1L]], "2026-01-01"), caso[[2L]])),
      do.call(.valores_perfil, c(list(caso[[1L]], "2026-02-01"), caso[[3L]]))
    )
    expect_identical(sum(r$aspecto == caso[[4L]]), 1L, info = info)
    expect_identical(nrow(.valores_afirmadas(r)), 0L, info = info)
  }
})

test_that("una columna con nombre en bytes y una regla de aplicabilidad se comparan", {
  skip_on_cran()
  nombre <- rawToChar(as.raw(c(0x63, 0xe1, 0x74)))
  Encoding(nombre) <- "bytes"
  d <- data.frame(x = c(rep(100, 60), rep(NA, 60)),
                  g = c(rep("a", 60), rep("b", 60)), stringsAsFactors = FALSE)
  names(d)[1] <- nombre
  a <- .valores_perfil(d, "2026-01-01",
                       aplicabilidad = stats::setNames(list(~ g == "a"), nombre))
  b <- .valores_perfil(d, "2026-02-01",
                       aplicabilidad = stats::setNames(list(~ g == "b"), nombre))
  r <- .valores_comparar(a, b)
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_identical(nrow(.valores_afirmadas(r)), 0L)
})

test_that("los dominios se registran aunque ninguna columna tenga uno", {
  skip_on_cran()
  sin <- .valores_perfil(data.frame(x = 1:50, fec = rep(as.Date(NA), 50)), "2026-01-01")
  expect_true(is.list(sin$meta$dominios))
  expect_length(sin$meta$dominios$inferidos, 0L)
  # Con la misma configuracion, la fecha centinela que aparecio se afirma: la
  # regla que se infirio es lectura, y los dos perfiles registran la politica.
  con <- .valores_perfil(
    data.frame(x = 1:50, fec = as.Date(c(rep("2024-01-01", 40), rep("1900-01-01", 10)))),
    "2026-02-01"
  )
  r <- .valores_comparar(sin, con)
  fila <- r[r$aspecto == "configuracion_dominios", , drop = FALSE]
  expect_false(any(as.character(fila$cambio) == "no_comparable"))
  expect_identical(
    as.character(.valores_fila(r, "fecha_centinela", "fec")$cambio), "aparecido"
  )
})

test_that("una cadena de ausencia que no esta como valor no frena lo que se arreglo", {
  skip_on_cran()
  # `na` es parte de `banana`, no un valor de la columna.
  a <- data.frame(fruta = c(rep("banana", 50), rep("Banana", 10), rep("manzana", 40)),
                  stringsAsFactors = FALSE)
  b <- data.frame(fruta = c(rep("banana", 60), rep("manzana", 40)),
                  stringsAsFactors = FALSE)
  r <- .valores_comparar(.valores_perfil(a, "2026-01-01"),
                         .valores_perfil(b, "2026-02-01", cadenas_ausencia = "nana"))
  expect_true(any(r$aspecto == "configuracion_cadenas_ausencia"))
  expect_identical(
    as.character(.valores_fila(r, "mayusculas_inconsistentes", "fruta")$cambio),
    "resuelto"
  )
  # Una cadena incorporada que esta (N/D) se cuenta con las dos listas: lo que
  # decide es `baja`, que no esta.
  d <- data.frame(ciudad = c(rep("Montevideo", 80L), rep("MONTEVIDEO", 20L),
                             rep("N/D", 20L)), stringsAsFactors = FALSE)
  limpio <- d
  limpio$ciudad[limpio$ciudad == "MONTEVIDEO"] <- "Montevideo"
  r2 <- .valores_comparar(.valores_perfil(d, "2026-01-01"),
                          .valores_perfil(limpio, "2026-02-01", cadenas_ausencia = "baja"))
  expect_identical(
    as.character(.valores_fila(r2, "mayusculas_inconsistentes", "ciudad")$cambio),
    "resuelto"
  )
  # El control: con `baja` en la columna, lo que decide no se afirma.
  con_baja <- limpio
  con_baja$ciudad[1:5] <- "baja"
  r3 <- .valores_comparar(.valores_perfil(d, "2026-01-01"),
                          .valores_perfil(con_baja, "2026-02-01", cadenas_ausencia = "baja"))
  expect_identical(
    as.character(.valores_fila(r3, "mayusculas_inconsistentes", "ciudad")$cambio),
    "no_comparable"
  )
})

test_that("un centinela fuera del rango o fuera del universo aplicable no frena", {
  skip_on_cran()
  set.seed(31)
  v <- c(999, 999, 500, 600, 700, round(runif(95, 10, 20), 1))
  a <- data.frame(v = v)
  b <- a
  b$v[3:5] <- 15
  # -500 no puede estar en [10, 20]; 999 lo declaran las dos y se conto en las dos.
  r <- .valores_comparar(.valores_perfil(a, "2026-01-01", sentinelas_numericos = 999),
                         .valores_perfil(b, "2026-02-01",
                                         sentinelas_numericos = c(999, -500)))
  expect_true(any(r$aspecto == "configuracion_sentinelas_numericos"))
  expect_identical(as.character(.valores_fila(r, "outliers", "v")$cambio), "resuelto")
  # -9 solo en las filas donde la columna no aplica.
  d <- data.frame(
    tipo = rep(c("A", "B"), each = 100L),
    v = c(c(500, 600, 700, round(seq(10, 20, length.out = 97), 2)),
          c(-9, -9, round(seq(10, 20, length.out = 98), 2))),
    stringsAsFactors = FALSE
  )
  limpio <- d
  limpio$v[1:3] <- 15
  regla <- list(v = ~ tipo == "A")
  r2 <- .valores_comparar(
    .valores_perfil(d, "2026-01-01", aplicabilidad = regla),
    .valores_perfil(limpio, "2026-02-01", aplicabilidad = regla,
                    sentinelas_numericos = -9)
  )
  expect_identical(as.character(.valores_fila(r2, "outliers", "v")$cambio), "resuelto")
})

test_that("una fecha centinela fuera de los extremos de la columna no frena", {
  skip_on_cran()
  a <- data.frame(fec = as.Date(c(rep("2020-01-01", 40), rep("2024-06-01", 40),
                                  rep("9999-12-31", 10), rep("2099-01-01", 10))))
  b <- data.frame(fec = as.Date(c(rep("2020-01-01", 40), rep("2024-06-01", 50),
                                  rep("9999-12-31", 10))))
  r <- .valores_comparar(.valores_perfil(a, "2026-01-01"),
                         .valores_perfil(b, "2026-02-01", centinelas_fecha = "1800-01-01"))
  expect_true(any(r$aspecto == "configuracion_centinelas_fecha"))
  cambios <- r[r$columna %in% "fec" &
                 r$aspecto %in% c("hallazgo", "severidad_hallazgo", "conteo_hallazgo"), ,
               drop = FALSE]
  expect_gt(nrow(cambios), 0L)
  expect_false(any(as.character(cambios$cambio) == "no_comparable"))
})

test_that("un centinela numerico en una columna de texto con numeros frena lo que decide", {
  skip_on_cran()
  d <- data.frame(monto = c(rep("10", 30), rep("20", 20), rep("sin_dato", 30),
                            rep("-9", 20)), stringsAsFactors = FALSE)
  for (listas in list(list(numeric(), -9), list(-9, numeric()))) {
    r <- .valores_comparar(
      .valores_perfil(d, "2026-01-01", sentinelas_numericos = listas[[1L]]),
      .valores_perfil(d, "2026-02-01", sentinelas_numericos = listas[[2L]])
    )
    expect_identical(nrow(.valores_afirmadas(r)), 0L)
  }
})

test_that("una columna opcional no frena lo que se mide sobre sus valores", {
  skip_on_cran()
  set.seed(22)
  a <- data.frame(v = c(round(runif(117, 10, 20), 2), rep(NA, 20)))
  a$v[1:3] <- c(500, 600, 700)
  b <- a
  b$v[1:3] <- 15
  r <- .valores_comparar(.valores_perfil(a, "2026-01-01"),
                         .valores_perfil(b, "2026-02-01", columnas_opcionales = "v"))
  expect_identical(as.character(.valores_fila(r, "outliers", "v")$cambio), "resuelto")
  expect_identical(as.character(.valores_fila(r, "faltantes", "v")$cambio),
                   "no_evaluado")
})

test_that("una columna opcional frena la ausencia conjunta de las otras", {
  skip_on_cran()
  n <- 200L
  vacias <- seq_len(n) %% 4 == 0
  d <- data.frame(id = seq_len(n),
                  a = ifelse(vacias, NA, seq_len(n)),
                  b = ifelse(vacias, NA, "x"),
                  c = ifelse(vacias, NA, seq_len(n) * 2),
                  stringsAsFactors = FALSE)
  antes <- .valores_perfil(d, "2026-01-01")
  despues <- .valores_perfil(d, "2026-02-01", columnas_opcionales = "c")
  expect_true("faltantes_conjuntos" %in% antes$hallazgos$tipo_hallazgo)
  r <- .valores_comparar(antes, despues)
  conjuntos <- .valores_fila(r, "faltantes_conjuntos")
  expect_gt(nrow(conjuntos), 0L)
  expect_false(any(as.character(conjuntos$cambio) %in%
                     c("aparecido", "resuelto", "agravado", "atenuado")))
})

test_that("un tope de largo que ningun valor alcanza no frena los casi duplicados", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  a <- data.frame(
    x = c(rep("Montevideo", 10), rep("Salto", 10)),
    zona = c(rep("Centro", 10), rep("Norte", 10)),
    stringsAsFactors = FALSE
  )
  b <- a
  b$zona[6:10] <- "Centra"
  dup <- function(tope) list(columnas = c("x", "zona"), max_largo_valor = tope)
  con_100 <- .valores_comparar(
    .valores_perfil(a, "2026-01-01", duplicados_aproximados = dup(100)),
    .valores_perfil(b, "2026-02-01", duplicados_aproximados = dup(100))
  )
  r <- .valores_comparar(
    .valores_perfil(a, "2026-01-01", duplicados_aproximados = dup(100)),
    .valores_perfil(b, "2026-02-01", duplicados_aproximados = dup(200))
  )
  expect_true(any(r$aspecto == "configuracion_duplicados_aproximados"))
  verdad <- .valores_fila(con_100, "duplicados_aproximados")
  expect_identical(nrow(verdad), 1L)
  expect_identical(as.character(.valores_fila(r, "duplicados_aproximados")$cambio),
                   as.character(verdad$cambio))
})

test_that("la misma regla de aplicabilidad escrita de otro modo es la misma", {
  skip_on_cran()
  set.seed(21)
  a <- data.frame(tipo = rep(c("A", "B"), 60L),
                  v = c(round(runif(60, 10, 20), 2), round(runif(60, 10, 20), 2)),
                  stringsAsFactors = FALSE)
  a$v[1:3] <- c(500, 600, 700)
  b <- a
  b$v[1:3] <- 15
  for (otra in list(~ "A" == tipo, ~ (tipo == "A"))) {
    r <- .valores_comparar(
      .valores_perfil(a, "2026-01-01", aplicabilidad = list(v = ~ tipo == "A")),
      .valores_perfil(b, "2026-02-01", aplicabilidad = list(v = otra))
    )
    expect_false(any(r$aspecto == "configuracion_aplicabilidad"))
    expect_identical(as.character(.valores_fila(r, "outliers", "v")$cambio), "resuelto")
  }
})

test_that("otra regla de aplicabilidad, o una que lee su entorno, no se afirma", {
  skip_on_cran()
  d <- data.frame(g = 1:100, gasto = c(rep(100, 10), rep(NA, 80), rep(50, 10)))
  diez <- local({ k <- 10; list(gasto = ~ g <= k) })
  noventa <- local({ k <- 90; list(gasto = ~ g <= k) })
  otra <- list(gasto = ~ g <= 90)
  for (despues in list(noventa, otra)) {
    r <- .valores_comparar(.valores_perfil(d, "2026-01-01", aplicabilidad = diez),
                           .valores_perfil(d, "2026-02-01", aplicabilidad = despues))
    fila <- r[r$aspecto == "configuracion_aplicabilidad", , drop = FALSE]
    expect_identical(nrow(fila), 1L)
    expect_identical(as.character(fila$cambio), "no_comparable")
    expect_identical(as.character(fila$severidad), "error")
    expect_identical(nrow(.valores_afirmadas(r)), 0L)
  }
  # El mismo valor en otro entorno es la misma regla.
  otra_vez <- local({ k <- 10; list(gasto = ~ g <= k) })
  r <- .valores_comparar(.valores_perfil(d, "2026-01-01", aplicabilidad = diez),
                         .valores_perfil(d, "2026-02-01", aplicabilidad = otra_vez))
  expect_false(any(r$aspecto == "configuracion_aplicabilidad"))
})
