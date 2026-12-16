# Cada campo de `meta` que un perfil puede no registrar frena lo que decide:
# con el campo quitado de un lado, ningun hallazgo de los que decide se afirma
# (`.campos_meta_deriva()`). La prueba recorre el registro entero: un campo sin
# caso la hace fallar.

.cnr_fecha <- as.POSIXct("2026-01-01", tz = "UTC")

.cnr_datos <- function() {
  n <- 160L
  d <- data.frame(
    id = c(1L, 1L, 3:n),
    g = rep(c("a", "b"), each = n / 2L),
    v = round(10 + (seq_len(n) %% 11), 1),
    monto = c(0, -5, rep(100, n - 2L)),
    txt = rep(c("Montevideo", "MONTEVIDEO", "Salto", "salto"), length.out = n),
    conyuge = rep(c("x", NA, "x", NA), length.out = n),
    pareja = rep(c("y", NA, "y", NA), length.out = n),
    stringsAsFactors = FALSE
  )
  d$v[1:5] <- 15
  d$fe <- as.Date("2020-01-01") + rep(0:3, length.out = n)
  d$fe[1:40] <- as.Date("1950-06-15")
  d$cod <- sprintf("AB-%02d", seq_len(n) %% 100L)
  d$cod[c(7L, 9L)] <- "ab-78"
  d$cod2 <- rep("AB-12", n)
  d$cod2[c(11L, 13L)] <- "AB-1234"
  d$voc <- rep(c("Rivera", "Rivera.", "Salto", "Paysandu"), length.out = n)
  d$quien <- sprintf("Persona %03d", seq_len(n))
  d
}

.cnr_dependencias <- function() {
  codigo <- rep(c("MO", "SA", "PA", "RI", "CA"), each = 200L)
  d <- data.frame(codigo = codigo, departamento = unname(c(
    MO = "Montevideo", SA = "Salto", PA = "Paysandu", RI = "Rivera", CA = "Canelones"
  )[codigo]), stringsAsFactors = FALSE)
  d$departamento[c(3L, 50L, 120L, 180L, 199L)] <- "Salto"
  d
}

.cnr_perfil <- function(datos, argumentos, fecha) {
  suppressWarnings(suppressMessages(do.call(perfilar, c(
    list(datos, fecha = fecha, nombre = "t", proteger_datos_personales = FALSE), argumentos
  ))))
}

# Los hallazgos de `tipos` (`"todos"`: cualquiera) de un perfil.
.cnr_claves <- function(perfil, tipos) {
  h <- perfil$hallazgos
  k <- paste(h$columna, h$tipo_hallazgo)
  if ("todos" %in% tipos) k else k[h$tipo_hallazgo %in% tipos]
}

# Las filas de hallazgo de `tipos` que la comparacion afirma. Una que aparece
# porque el perfil nuevo declaro lo que la habilita lo dice y no afirma que
# cambiaron los datos.
.cnr_afirmadas <- function(r, tipos) {
  r <- as.data.frame(r)
  h <- r[r$aspecto %in% c("hallazgo", "severidad_hallazgo", "conteo_hallazgo") &
           !as.character(r$cambio) %in% c("no_comparable", "no_evaluado"), , drop = FALSE]
  h <- h[!grepl("no declaraba lo que lo habilita", h$descripcion, fixed = TRUE), , drop = FALSE]
  if (!"todos" %in% tipos) {
    h <- h[as.character(h$valor_anterior) %in% tipos |
             as.character(h$valor_actual) %in% tipos, , drop = FALSE]
  }
  paste(h$cambio, h$columna, h$valor_anterior, h$valor_actual, sep = "/")
}

test_that("un campo que un perfil no registra frena todo lo que decide", {
  skip_on_cran()
  # Cada caso declara en un perfil (`a`) o en el otro (`b`) lo que cambia
  # algun hallazgo que el campo decide.
  casos <- list(
    normalizacion = list(a = list(normalizar = FALSE)),
    sentinelas_numericos = list(a = list(sentinelas_numericos = 15)),
    cadenas_ausencia = list(a = list(cadenas_ausencia = "salto")),
    centinelas_fecha = list(a = list(centinelas_fecha = "1950-06-15")),
    # La misma declaracion en los dos: lo que cambia es la columna que guarda
    # las celdas declaradas, y no se sabe con que regla se leyeron.
    lectura_ausencia = list(a = list(cadenas_ausencia = "salto"),
                            b = list(cadenas_ausencia = "salto"),
                            entrega_b = local({
                              d <- .cnr_datos()
                              d$txt[d$txt == "salto"] <- "a&amp;b"
                              d
                            })),
    columnas_opcionales = list(a = list(columnas_opcionales = "conyuge")),
    declaracion_aplicabilidad = list(a = list(aplicabilidad = list(v = ~ g == "a"))),
    # Las dos declaran `v`, con otra regla: sin las reglas no se sabe cual era.
    reglas_aplicabilidad = list(a = list(aplicabilidad = list(v = ~ g == "a")),
                                b = list(aplicabilidad = list(v = ~ g == "b")),
                                datos = local({
                                  d <- .cnr_datos()
                                  d$v[d$g == "b"] <- NA
                                  d
                                })),
    huellas_aplicabilidad = list(a = list(aplicabilidad = list(v = ~ g == "a"))),
    dominios = list(a = list(dominios = list(v = list(minimo = 0, maximo = 15)))),
    ausencias_por_columna = list(a = list(sentinelas_numericos = list(v = 15))),
    distinguir_mayusculas = list(a = list(distinguir_mayusculas = FALSE)),
    expandir = list(a = list(expandir = TRUE)),
    umbral_patron_raro = list(a = list(umbral_patron_raro = 0.5)),
    declaracion_clave = list(a = list(clave = "id")),
    columnas_sin_ceros = list(a = list(columnas_sin_ceros = "monto")),
    columnas_no_negativas = list(a = list(columnas_no_negativas = "monto")),
    ausencia_estructural = list(b = list(ausencia_estructural = FALSE)),
    analizar_dependencias = list(b = list(analizar_dependencias = FALSE),
                                 datos = .cnr_dependencias()),
    casi_duplicados_vocabulario = list(b = list(casi_duplicados_vocabulario = FALSE)),
    variantes_equifrecuentes_vocabulario = list(a = list(
      variantes_equifrecuentes_vocabulario = TRUE
    )),
    columnas_personales_declaradas = list(a = list(columnas_personales = "quien")),
    duplicados_aproximados = list(a = list(duplicados_aproximados = list(
      columnas = "txt", umbral = 0.85
    )))
  )
  registro <- .campos_meta_deriva()
  con_freno <- names(registro)[vapply(registro, function(x) length(x$frena) > 0L, logical(1L))]
  # Una vara decide si un hallazgo se emite y con que severidad en cualquier
  # columna: su caso es una entrega con otros datos, y sin la vara ningun
  # hallazgo se afirma.
  varas <- con_freno[vapply(con_freno, function(campo) {
    isTRUE(registro[[campo]]$solo_hallazgos)
  }, logical(1L))]
  expect_true(length(varas) >= 20L)
  for (campo in varas) casos[[campo]] <- list(otra_entrega = TRUE)
  expect_setequal(names(casos), con_freno)
  quitar <- function(perfil, campo) {
    if (identical(registro[[campo]]$lugar, "perfil")) perfil[[campo]] <- NULL else {
      perfil$meta[[campo]] <- NULL
    }
    perfil
  }
  d <- .cnr_datos()
  otra <- d
  otra$v[20:24] <- 9000
  otra$monto[1L] <- 100
  hechos <- list()
  for (campo in names(casos)) {
    caso <- casos[[campo]]
    tipos <- registro[[campo]]$frena
    datos <- if (is.null(caso$datos)) d else caso$datos
    clave <- paste(deparse(caso), collapse = "")
    if (is.null(hechos[[clave]])) {
      hechos[[clave]] <- list(
        a = .cnr_perfil(datos, caso$a, .cnr_fecha),
        b = .cnr_perfil(if (isTRUE(caso$otra_entrega)) otra else caso$entrega_b %||% datos,
                        caso$b, .cnr_fecha + 60),
        tarde = .cnr_perfil(if (isTRUE(caso$otra_entrega)) otra else datos, caso$a,
                            .cnr_fecha + 120)
      )
    }
    a <- hechos[[clave]]$a
    b <- hechos[[clave]]$b
    # El caso cambia algo que el campo decide.
    distintos <- union(setdiff(.cnr_claves(a, tipos), .cnr_claves(b, tipos)),
                       setdiff(.cnr_claves(b, tipos), .cnr_claves(a, tipos)))
    expect_true(length(distintos) > 0L, label = paste(campo, "cambia lo que decide"))
    sin_a <- quitar(a, campo)
    sin_b <- quitar(b, campo)
    tarde <- quitar(hechos[[clave]]$tarde, campo)
    # Solo donde quitar el campo cambio el perfil: un perfil que no corrio los
    # duplicados aproximados no los guarda.
    comparaciones <- c(
      if (!identical(sin_a, a)) list(comparar_perfiles(sin_a, b)),
      if (!identical(sin_b, b)) list(comparar_perfiles(a, sin_b)),
      if (!identical(tarde, hechos[[clave]]$tarde)) list(comparar_perfiles(b, tarde))
    )
    expect_true(length(comparaciones) >= 2L, label = paste(campo, "se quita"))
    # Un campo que todas las versiones publicadas registran tampoco se sabe si
    # falta en los dos.
    if (isTRUE(registro[[campo]]$siempre)) {
      comparaciones <- c(comparaciones, list(comparar_perfiles(sin_a, sin_b)))
    }
    for (r in comparaciones) {
      r <- suppressWarnings(suppressMessages(r))
      expect_identical(.cnr_afirmadas(r, tipos), character(), label = campo)
      # Y su fila lo declara.
      expect_true(any(as.character(r$aspecto) %in% registro[[campo]]$fila &
                        as.character(r$cambio) %in% c("no_comparable", "modificado")),
                  label = paste(campo, "se declara"))
    }
  }
})

test_that("duplicados aproximados pedidos que no pudieron correr no se afirman", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  set.seed(15)
  base <- vapply(1:60, function(i) paste(sample(letters, 14, TRUE), collapse = ""),
                 character(1L))
  d <- data.frame(nombre = c(base, substr(base[1], 1, 13)), stringsAsFactors = FALSE)
  perfil <- function() suppressWarnings(suppressMessages(perfilar(
    d, fecha = .cnr_fecha, nombre = "t", analizar_dependencias = FALSE,
    proteger_datos_personales = FALSE,
    duplicados_aproximados = list(columnas = "nombre", umbral = 0.1)
  )))
  con <- perfil()
  sin <- local({
    testthat::local_mocked_bindings(.stringdist_disponible = function() FALSE,
                                    .package = "lupa")
    perfil()
  })
  expect_false(sin$duplicados_aproximados$disponible)
  expect_true(any(con$hallazgos$tipo_hallazgo == "duplicados_aproximados"))
  # La misma tabla: lo que encontro el perfil que pudo correr no aparecio ni
  # se resolvio. La fila de la configuracion dice que no corrio.
  for (par in list(list(sin, con), list(con, sin))) {
    r <- as.data.frame(suppressWarnings(suppressMessages(
      comparar_perfiles(par[[1L]], par[[2L]])
    )))
    expect_false(any(r$cambio %in% c("aparecido", "resuelto")))
    fila <- r[r$aspecto == "configuracion_duplicados_aproximados", , drop = FALSE]
    expect_identical(nrow(fila), 1L)
    expect_identical(fila$cambio, "no_comparable")
    expect_true(grepl("no_corrio", paste(fila$valor_anterior, fila$valor_actual)))
  }
  # Control: los dos con `stringdist` y el par solo en la entrega nueva lo
  # afirman.
  otra <- d
  otra$nombre[61L] <- "zzzzzzzzzzzzzz"
  antes <- suppressWarnings(suppressMessages(perfilar(
    otra, fecha = .cnr_fecha, nombre = "t", analizar_dependencias = FALSE,
    proteger_datos_personales = FALSE,
    duplicados_aproximados = list(columnas = "nombre", umbral = 0.1)
  )))
  r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(antes, con))))
  expect_true(any(r$cambio == "aparecido" & r$valor_actual == "duplicados_aproximados"))
})

test_that("duplicados aproximados que un tope de largo corto no afirman lo que aparece", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  set.seed(20)
  otros <- vapply(1:18, function(i) paste(sample(letters, 8, TRUE), collapse = ""),
                  character(1L))
  d1 <- data.frame(txt = c("montevideo", "montevido", paste0("largo", strrep("x", 60L)),
                           otros),
                   stringsAsFactors = FALSE)
  # La entrega nueva solo acorta el valor largo: el par ya estaba.
  d2 <- d1
  d2$txt[3L] <- "cuatro"
  perfil <- function(datos, fecha) suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.POSIXct(fecha, tz = "UTC"), nombre = "t",
    analizar_dependencias = FALSE, proteger_datos_personales = FALSE,
    ausencia_estructural = FALSE, casi_duplicados_vocabulario = FALSE,
    duplicados_aproximados = list(max_largo_valor = 10)
  )))
  a <- perfil(d1, "2026-01-01")
  b <- perfil(d2, "2026-02-01")
  expect_true(any(b$hallazgos$tipo_hallazgo == "duplicados_aproximados"))
  expect_false(any(a$hallazgos$tipo_hallazgo == "duplicados_aproximados"))
  r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
  expect_false(any(r$cambio == "aparecido" & r$valor_actual %in% "duplicados_aproximados"))
  fila <- r[r$aspecto == "configuracion_duplicados_aproximados", , drop = FALSE]
  expect_identical(nrow(fila), 1L)
  expect_true(grepl("no_corrio", fila$valor_anterior))
  # Control: sin el valor largo, un par que aparece de verdad se afirma.
  d0 <- d2
  d0$txt[2L] <- "salto"
  r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(
    perfil(d0, "2026-01-01"), b
  ))))
  expect_true(any(r$cambio == "aparecido" & r$valor_actual %in% "duplicados_aproximados"))
})

test_that("las filas sin texto no hacen que los duplicados aproximados parezcan cortados", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  set.seed(20)
  otros <- vapply(1:18, function(i) paste(sample(letters, 8, TRUE), collapse = ""),
                  character(1L))
  d2 <- data.frame(txt = c("montevideo", "montevido", NA, NA, otros),
                   stringsAsFactors = FALSE)
  d1 <- d2
  d1$txt[[2L]] <- "salto"
  perfil <- function(datos, fecha, ...) suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.POSIXct(fecha, tz = "UTC"), nombre = "t",
    analizar_dependencias = FALSE, proteger_datos_personales = FALSE,
    ausencia_estructural = FALSE, casi_duplicados_vocabulario = FALSE,
    duplicados_aproximados = list(columnas = "txt", ...)
  )))
  comparar <- function(...) as.data.frame(suppressWarnings(suppressMessages(
    comparar_perfiles(perfil(d1, "2026-01-01", ...), perfil(d2, "2026-02-01", ...))
  )))
  # Con faltantes en las dos entregas, un par nuevo de verdad se afirma.
  r <- comparar()
  expect_true(any(r$cambio == "aparecido" & r$valor_actual %in% "duplicados_aproximados"))
  expect_false(any(r$aspecto == "configuracion_duplicados_aproximados"))
  # Control: con una muestra de filas no se sabe que pares quedaron afuera.
  r <- comparar(muestra = 12)
  expect_false(any(r$cambio %in% c("aparecido", "resuelto") &
                     (r$valor_actual %in% "duplicados_aproximados" |
                        r$valor_anterior %in% "duplicados_aproximados")))
})
