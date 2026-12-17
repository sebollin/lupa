# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

# Dos perfiles que leyeron la ausencia declarada con reglas distintas: uno de una
# version que no registraba `meta$lectura_ausencia`. Sobre los mismos datos
# cuentan distinto, y eso no es un cambio de los datos.

perfil_lectura <- function(datos, ..., viejo = FALSE) {
  p <- suppressWarnings(perfilar(
    datos, fecha = "2026-01-15", analizar_dependencias = FALSE, ...
  ))
  if (viejo) {
    # Lo que contaba una version anterior: la celda declarada era un valor.
    otro <- suppressWarnings(perfilar(
      datos, fecha = "2026-01-15", analizar_dependencias = FALSE
    ))
    for (parte in c("general", "patrones", "hallazgos")) p[[parte]] <- otro[[parte]]
    p$meta$lectura_ausencia <- NULL
  }
  p
}

comparar_lectura <- function(...) {
  as.data.frame(suppressWarnings(comparar_perfiles(...)))
}

afirmadas <- function(r) r[r$cambio != "no_comparable", , drop = FALSE]

datos_lectura <- function() data.frame(
  n = rep(1:20, 2), sana = rep(c("x", "y"), each = 20),
  est = c(rep("S/D", 15), rep("alta", 5), rep(NA, 15), rep("alta", 5))
)

test_that("una lectura distinta de la ausencia declarada no es un cambio de los datos", {
  datos <- datos_lectura()
  datos$sana <- "x"
  viejo <- perfil_lectura(datos, cadenas_ausencia = "S/D", viejo = TRUE)
  nuevo <- perfil_lectura(datos, cadenas_ausencia = "S/D")
  # El caso tiene que existir: los duplicados son 5 sin leer la celda como `NA`.
  expect_equal(viejo$general$filas_duplicadas, 5)
  expect_equal(nuevo$general$filas_duplicadas, 20)
  r <- comparar_lectura(viejo, nuevo)
  expect_equal(nrow(afirmadas(r)), 0L)
  fila <- r[r$aspecto == "configuracion_lectura_ausencia", ]
  expect_equal(nrow(fila), 1L)
  expect_match(fila$descripcion, "reglas distintas")
  expect_match(fila$evidencia, "Volver a perfilar")
  # Una fila por columna y aspecto, y ninguna como error.
  expect_false(anyDuplicated(paste(r$columna, r$aspecto)) > 0)
  expect_false("error" %in% r$severidad)
  expect_true(any(r$columna %in% "est" & r$aspecto == "patron"))
  # Dos de la misma version no llevan nada de esto.
  expect_equal(nrow(comparar_lectura(nuevo, nuevo)), 0L)
})

test_that("los cambios reales se afirman donde no hay celdas declaradas", {
  datos <- datos_lectura()
  # El 999 declarado cae dentro del rango de `monto`, que no lo guarda.
  datos$monto <- seq(10, 2000, length.out = 40) + 0.5
  cambiados <- datos
  cambiados$sana[1:15] <- NA
  cambiados$monto <- cambiados$monto * 3
  cambiados$est[1:15] <- "baja"
  declaracion <- list(cadenas_ausencia = "S/D", sentinelas_numericos = 999)
  viejo <- do.call(perfil_lectura, c(list(datos, viejo = TRUE), declaracion))
  r <- comparar_lectura(viejo, do.call(
    perfil_lectura, c(list(cambiados), declaracion)
  ))
  firmes <- afirmadas(r)
  expect_true(any(firmes$columna %in% "sana" & firmes$aspecto == "faltantes"))
  expect_true(any(firmes$columna %in% "monto" & firmes$aspecto == "deriva_media"))
  expect_false(any(r$columna %in% c("sana", "monto") &
                     r$cambio == "no_comparable"))
  est <- r[r$columna %in% "est" & r$aspecto == "patron", ]
  expect_equal(nrow(est), 1L)
  expect_identical(as.character(est$cambio), "no_comparable")
})

test_that("sin celdas declaradas la lectura no frena nada", {
  datos <- datos_lectura()
  cambiados <- datos
  cambiados$est[1:15] <- "baja"
  sin_marca <- function(p) {
    p$meta$lectura_ausencia <- NULL
    p
  }
  # Sin declaracion, y con una que no encuentra ninguna celda.
  for (declaracion in list(list(), list(cadenas_ausencia = "no esta"),
                           list(sentinelas_numericos = -5))) {
    a <- do.call(perfil_lectura, c(list(datos), declaracion))
    b <- do.call(perfil_lectura, c(list(cambiados), declaracion))
    expect_equal(nrow(comparar_lectura(sin_marca(a), a)), 0L)
    expect_equal(comparar_lectura(sin_marca(a), b), comparar_lectura(a, b))
  }
})

test_that("la declaracion por columna frena solo sus columnas", {
  datos <- datos_lectura()
  datos$otra <- datos$est
  cambiados <- datos
  cambiados$otra[1:15] <- "baja"
  viejo <- perfil_lectura(datos, cadenas_ausencia = list(est = "S/D"))
  viejo$meta$lectura_ausencia <- NULL
  nuevo <- perfil_lectura(cambiados, cadenas_ausencia = list(est = "S/D"))
  r <- comparar_lectura(viejo, nuevo)
  expect_true(any(afirmadas(r)$columna %in% "otra"))
  expect_true("configuracion_lectura_ausencia" %in% r$aspecto)
  # Sin el conteo no se sabe si hay celdas: se frena lo declarado.
  sin_cuenta <- function(p) {
    p$columnas$n_faltantes_disfrazados <- NULL
    p
  }
  limpio <- datos
  limpio$est <- "alta"
  a <- perfil_lectura(limpio, cadenas_ausencia = list(est = "S/D"))
  b <- a
  b$meta$lectura_ausencia <- NULL
  expect_equal(nrow(comparar_lectura(b, a)), 0L)
  expect_true("configuracion_lectura_ausencia" %in%
                comparar_lectura(sin_cuenta(b), sin_cuenta(a))$aspecto)
})

test_that("perfilar_por() y perfilar_coleccion() cuentan los duplicados sin la ausencia declarada", {
  datos <- data.frame(
    n = c(rep(1:15, 2), 101:130),
    s = c(rep(c("N/A", NA), each = 15), paste0("t", 1:30)),
    g = rep(c("x", "y"), each = 30)
  )
  guardados <- datos
  guardados$s[guardados$s %in% "N/A"] <- NA
  duplicadas <- function(...) {
    r <- as.data.frame(suppressWarnings(perfilar_por(..., por = "g")))
    r[r$tipo_hallazgo == "filas_duplicadas", c("grupo", "n_afectados")]
  }
  x <- duplicadas(datos, cadenas_ausencia = "N/A")
  expect_equal(nrow(x), 1L)
  expect_equal(x, duplicadas(guardados), ignore_attr = TRUE)
  expect_equal(nrow(duplicadas(datos)), 0L)

  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", datos)
  contar <- function(...) {
    coleccion <- suppressWarnings(suppressMessages(perfilar_coleccion(
      coleccion(con, "t"), conservar_perfiles = TRUE, fecha = "2026-01-15", ...
    )))
    as.numeric(coleccion$perfiles[[1L]]$resumen_tabla$meta$
                 duplicados_exactos$filas_duplicadas)
  }
  expect_equal(contar(), 0)
  expect_equal(contar(cadenas_ausencia = "N/A"), 15)
  expect_equal(contar(cadenas_ausencia = "N/A", muestra = 10), 15)
})

test_that("la otra lectura alcanza a la columna cuya regla lee la celda declarada", {
  # `y` no guarda ninguna, pero su regla lee `k`: en esa fila no se puede
  # determinar, y antes se cumplia.
  datos <- data.frame(k = c("a", "s/d", "b", "c", "d", "e", "f", "g"),
                      y = c(10, 10000, 20, 30, 40, 50, 60, 70), z = 1:8)
  regla <- list(aplicabilidad = list(y = ~ !is.na(k)))
  perfil <- function(datos, ...) {
    do.call(perfil_lectura, c(list(datos, ...), regla))
  }
  nuevo <- perfil(datos, cadenas_ausencia = "s/d")
  viejo <- perfil(datos)
  viejo$meta$cadenas_ausencia <- nuevo$meta$cadenas_ausencia
  viejo$meta$lectura_ausencia <- NULL
  r <- comparar_lectura(viejo, nuevo)
  expect_true("rango" %in% r$aspecto[r$columna %in% "y"])
  expect_equal(nrow(afirmadas(r)), 0L)
  # Un cambio en una columna que no la lee se afirma.
  otros <- datos
  otros$z <- otros$z * 1000
  r <- afirmadas(comparar_lectura(viejo, perfil(otros, cadenas_ausencia = "s/d")))
  expect_true("rango" %in% r$aspecto)
  expect_identical(unique(r$columna), "z")
  # Lo mismo si lo que cambio es la declaracion.
  sin_declarar <- perfil(datos)
  r <- comparar_lectura(sin_declarar, nuevo)
  expect_true("rango" %in% r$aspecto[r$columna %in% "y"])
  expect_false("y" %in% afirmadas(r)$columna)
  # Tambien si se declara para la columna que la regla lee.
  r <- comparar_lectura(
    sin_declarar, perfil(datos, cadenas_ausencia = list(k = "s/d"))
  )
  expect_true("rango" %in% r$aspecto[r$columna %in% "y"])
  expect_false("y" %in% afirmadas(r)$columna)
})

test_that("una declaracion que no encontro ninguna celda no frena nada", {
  # El `s/d` lo reconoce el paquete solo, y el perfil viejo dice que es la unica
  # marca que conto.
  datos <- data.frame(k = c("s/d", "a", "b", "c", "d", "e"), y = 1:6)
  leer <- function(datos, ..., viejo = FALSE) {
    p <- perfil_lectura(datos, ...)
    if (viejo) p$meta$lectura_ausencia <- NULL
    p
  }
  viejo <- leer(datos, cadenas_ausencia = "no_existe", viejo = TRUE)
  r <- comparar_lectura(viejo, leer(datos, cadenas_ausencia = "no_existe"))
  expect_equal(nrow(r), 0L)
  otros <- transform(datos, k = c("s/d", rep("zzz", 5)))
  r <- comparar_lectura(viejo, leer(otros, cadenas_ausencia = "no_existe"))
  expect_equal(nrow(afirmadas(r)), nrow(r))
  expect_true("patron" %in% r$aspecto)
  # La que si esta declarada, y la que el perfil no deja saber, siguen frenando.
  con_celda <- leer(datos, cadenas_ausencia = "s/d", viejo = TRUE)
  r <- comparar_lectura(con_celda, leer(otros, cadenas_ausencia = "s/d"))
  expect_true("configuracion_lectura_ausencia" %in% r$aspecto)
  protegido <- function(datos, ...) leer(
    datos, cadenas_ausencia = "no_existe", columnas_personales = "k",
    proteger_datos_personales = TRUE, ...
  )
  # Protegido, el perfil guarda en la traza las marcas que conto, sin mostrarlas.
  tapado <- protegido(datos, viejo = TRUE)
  r <- comparar_lectura(tapado, protegido(otros))
  expect_false("configuracion_lectura_ausencia" %in% r$aspecto)
  # Sin ellas no se sabe si la declarada estaba.
  i <- which(tapado$hallazgos$tipo_hallazgo == "faltantes_disfrazados")
  attr(tapado$hallazgos$trazabilidad[[i]], "ausencias_decididas") <- NULL
  r <- comparar_lectura(tapado, protegido(otros))
  expect_true("configuracion_lectura_ausencia" %in% r$aspecto)
})

test_that("la cardinalidad de una columna gobernada tampoco se afirma", {
  # La regla de `n` lee `t`, que tiene celdas declaradas. Una version anterior la
  # evaluaba sobre la celda guardada: se le aplicaban otras filas, y con eso
  # tenia otros distintos sobre los mismos datos.
  datos <- data.frame(
    t = c(rep("S/D", 10), rep("a", 20), rep(NA, 10)),
    n = c(rep(1:2, 5), rep(3, 20), 11:20),
    libre = rep(1:20, 2)
  )
  regla <- list(n = ~ is.na(t))
  nuevo <- perfil_lectura(datos, cadenas_ausencia = "S/D", aplicabilidad = regla)
  viejo <- perfil_lectura(datos, aplicabilidad = regla)
  viejo$meta$cadenas_ausencia <- nuevo$meta$cadenas_ausencia
  viejo$meta$ausencias_por_columna <- nuevo$meta$ausencias_por_columna
  viejo$meta$lectura_ausencia <- NULL
  de <- function(p) p$columnas[p$columnas$columna == "n", ]
  # El caso tiene que existir.
  expect_false(de(viejo)$tasa_distintos == de(nuevo)$tasa_distintos)
  r <- comparar_lectura(viejo, nuevo)
  expect_identical(r$cambio[r$columna %in% "n"],
                   rep("no_comparable", sum(r$columna %in% "n")))
  expect_true("cardinalidad" %in% r$aspecto[r$columna %in% "n"])
  # En una columna que ninguna regla de esas gobierna, el cambio es de los datos.
  otros <- datos
  otros$libre <- 1
  r <- comparar_lectura(viejo, perfil_lectura(
    otros, cadenas_ausencia = "S/D", aplicabilidad = regla
  ))
  libre <- r[r$columna %in% "libre" & r$aspecto == "cardinalidad", ]
  expect_equal(nrow(libre), 1L)
  expect_false(libre$cambio == "no_comparable")
})
