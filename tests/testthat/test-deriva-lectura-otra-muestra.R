# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

# Un hallazgo que esta en un perfil en memoria y no en el otro solo se publica
# `resuelto` o `aparecido` si la otra lectura cubrio las filas sobre las que se
# calcula su diagnostico: lo que una muestra no leyo no es algo que se fue ni
# algo que llego, y una muestra nunca prueba una ausencia. Y al reves: lo que
# se calcula sobre la columna entera se compara como siempre.

.lectura_perfil <- function(datos, ...) {
  suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.Date("2026-11-19"), analizar_dependencias = FALSE, ...
  )))
}

.lectura_comparar <- function(a, b) {
  suppressWarnings(suppressMessages(comparar_perfiles(a, b)))
}

# Las filas de hallazgo de un tipo, en una columna.
.lectura_fila <- function(r, tipo, columna) {
  r <- as.data.frame(r)
  r[r$aspecto == "hallazgo" & r$columna %in% columna &
      (r$valor_anterior %in% tipo | r$valor_actual %in% tipo), , drop = FALSE]
}

.lectura_tiene <- function(perfil, tipo, columna) {
  h <- perfil$hallazgos
  any(as.character(h$tipo_hallazgo) == tipo &
        as.character(h$columna) %in% columna)
}

.lectura_indices <- function(datos, k) {
  lupa:::.indices_huella_tabla(datos, k)$indices
}

# Una fila que la muestra de la tabla vieja lee y que la muestra de la tabla
# crecida no lee, tambien despues de plantarle el valor.
.lectura_fila_que_sale <- function(viejo, nuevo, k, plantar) {
  candidatas <- setdiff(.lectura_indices(viejo, k), .lectura_indices(nuevo, k))
  for (i in utils::head(candidatas, 80L)) {
    v <- plantar(viejo, i)
    n <- plantar(nuevo, i)
    if (i %in% .lectura_indices(v, k) && !(i %in% .lectura_indices(n, k))) {
      return(list(fila = i, viejo = v, nuevo = n))
    }
  }
  NULL
}

.lectura_dominio <- list(valor = list(minimo = 0, maximo = 100))

test_that("un valor que sigue en una tabla que crece no sale resuelto", {
  skip_on_cran()
  set.seed(20261119)
  base <- data.frame(id = seq_len(3000L), valor = runif(3000L, 0, 100))
  caso <- .lectura_fila_que_sale(
    base[seq_len(2000L), , drop = FALSE], base, 1000L,
    function(d, i) {
      d$valor[i] <- 500
      d
    }
  )
  expect_false(is.null(caso))
  viejo <- .lectura_perfil(caso$viejo, muestra = 1000L,
                           dominios = .lectura_dominio)
  nuevo <- .lectura_perfil(caso$nuevo, muestra = 1000L,
                           dominios = .lectura_dominio)
  # La premisa: las dos leen mil filas, el valor sigue en la tabla nueva y
  # solo la lectura vieja lo vio.
  expect_identical(as.numeric(viejo$meta$muestra_efectiva), 1000)
  expect_identical(as.numeric(nuevo$meta$muestra_efectiva), 1000)
  expect_identical(caso$nuevo$valor[[caso$fila]], 500)
  expect_true(.lectura_tiene(viejo, "valor_fuera_dominio", "valor"))
  expect_false(.lectura_tiene(nuevo, "valor_fuera_dominio", "valor"))

  r <- .lectura_comparar(viejo, nuevo)
  fila <- .lectura_fila(r, "valor_fuera_dominio", "valor")
  expect_equal(nrow(fila), 1L)
  expect_identical(fila$cambio, "no_comparable")
  expect_identical(as.character(fila$severidad), "sospechoso")
  expect_identical(fila$valor_anterior, "valor_fuera_dominio")
  expect_true(is.na(fila$valor_actual))
  expect_match(fila$descripcion, "1000 de las 3000 filas", fixed = TRUE)
  # La fila conserva sus universos, que son los de cualquier fila de hallazgo:
  # las filas del perfil.
  expect_identical(c(fila$universo_anterior, fila$universo_actual),
                   c("tabla_completa", "tabla_completa"))
  # Con la misma cantidad de filas leidas no hay fila `muestra`.
  expect_false("muestra" %in% r$aspecto)

  # Lo que se imprime, se resume y se junta sale de esa misma fila.
  impreso <- utils::capture.output(print(r))
  expect_true(any(grepl("no_comparable", impreso, fixed = TRUE)))
  resumen <- utils::capture.output(print(summary(r)))
  expect_true(any(grepl(
    paste0("sospechoso: *", sum(r$severidad == "sospechoso")), resumen
  )))
  junto <- rbind(r, r)
  expect_equal(nrow(.lectura_fila(junto, "valor_fuera_dominio", "valor")), 2L)
  expect_true(all(
    .lectura_fila(junto, "valor_fuera_dominio", "valor")$cambio ==
      "no_comparable"
  ))
})

test_that("un valor que la muestra vieja no leyo no sale aparecido", {
  skip_on_cran()
  set.seed(20261124)
  viejo <- data.frame(id = seq_len(2000L), valor = runif(2000L, 0, 100))
  fila <- NA_integer_
  fuera <- setdiff(seq_len(2000L), .lectura_indices(viejo, 1000L))
  for (i in utils::head(fuera, 80L)) {
    prueba <- viejo
    prueba$valor[i] <- 500
    if (!(i %in% .lectura_indices(prueba, 1000L))) {
      viejo <- prueba
      fila <- i
      break
    }
  }
  expect_false(is.na(fila))
  # La tabla nueva son las mil filas que la muestra vieja no leyo: dos lecturas
  # de la misma cantidad de filas sin una sola fila en comun.
  nuevo <- viejo[setdiff(seq_len(2000L), .lectura_indices(viejo, 1000L)), ,
                 drop = FALSE]
  p_viejo <- .lectura_perfil(viejo, muestra = 1000L,
                             dominios = .lectura_dominio)
  p_nuevo <- .lectura_perfil(nuevo, muestra = 1000L,
                             dominios = .lectura_dominio)
  expect_identical(as.numeric(p_viejo$meta$muestra_efectiva), 1000)
  expect_identical(as.numeric(p_nuevo$meta$muestra_efectiva), 1000)
  expect_identical(as.numeric(p_nuevo$meta$filas_totales), 1000)
  expect_true(fila %in% nuevo$id)
  expect_false(.lectura_tiene(p_viejo, "valor_fuera_dominio", "valor"))
  expect_true(.lectura_tiene(p_nuevo, "valor_fuera_dominio", "valor"))

  r <- .lectura_comparar(p_viejo, p_nuevo)
  hallazgo <- .lectura_fila(r, "valor_fuera_dominio", "valor")
  expect_equal(nrow(hallazgo), 1L)
  expect_identical(hallazgo$cambio, "no_comparable")
  # El valor esta en la entrega nueva: la fila conserva la severidad del
  # hallazgo. Lo que no se afirma es que sea nuevo.
  expect_identical(as.character(hallazgo$severidad), "error")
  expect_true(is.na(hallazgo$valor_anterior))
  expect_identical(hallazgo$valor_actual, "valor_fuera_dominio")
  expect_match(hallazgo$descripcion, "1000 de las 2000 filas", fixed = TRUE)
  expect_false("muestra" %in% r$aspecto)
})

test_that("una columna mas que achica la muestra no calla un deterioro real", {
  skip_on_cran()
  set.seed(20261120)
  n <- 1000L
  viejo <- data.frame(id = seq_len(n), valor = runif(n, 0, 100))
  nuevo <- cbind(viejo, extra = runif(n))
  nuevo$valor[seq_len(n) %% 2L == 0L] <- 200
  p_viejo <- .lectura_perfil(viejo, muestra = n, max_celdas_muestra = 2000,
                             dominios = .lectura_dominio)
  p_nuevo <- .lectura_perfil(nuevo, muestra = n, max_celdas_muestra = 2000,
                             dominios = .lectura_dominio)
  # La vieja leyo la tabla entera; la nueva, `floor(2000 / 3)` filas.
  expect_identical(as.numeric(p_viejo$meta$muestra_efectiva), 1000)
  expect_identical(as.numeric(p_nuevo$meta$muestra_efectiva), 666)

  r <- .lectura_comparar(p_viejo, p_nuevo)
  hallazgo <- .lectura_fila(r, "valor_fuera_dominio", "valor")
  expect_equal(nrow(hallazgo), 1L)
  expect_identical(hallazgo$cambio, "aparecido")
  expect_identical(as.character(hallazgo$severidad), "error")
  expect_true(hallazgo$significativo)
  expect_false(any(r$aspecto == "hallazgo" & r$cambio == "no_comparable"))
  # La fila `muestra` dice el total de las dos tablas.
  muestra <- r[r$aspecto == "muestra", , drop = FALSE]
  expect_equal(nrow(muestra), 1L)
  expect_match(
    muestra$evidencia,
    "Filas observadas: 1000 -> 666; total de la fuente: 1000 -> 1000;",
    fixed = TRUE
  )
})

test_that("una tabla que cruza el tope de la muestra no calla un centinela nuevo", {
  skip_on_cran()
  set.seed(20261123)
  viejo <- data.frame(id = seq_len(900L), valor = runif(900L, 0, 100))
  nuevo <- data.frame(id = seq_len(1100L), valor = runif(1100L, 0, 100))
  nuevo$valor[seq_len(330L)] <- -999
  p_viejo <- .lectura_perfil(viejo, muestra = 1000L,
                             sentinelas_numericos = -999)
  p_nuevo <- .lectura_perfil(nuevo, muestra = 1000L,
                             sentinelas_numericos = -999)
  expect_identical(as.numeric(p_viejo$meta$muestra_efectiva), 900)
  expect_identical(as.numeric(p_nuevo$meta$muestra_efectiva), 1000)

  r <- .lectura_comparar(p_viejo, p_nuevo)
  hallazgo <- .lectura_fila(r, "faltantes_disfrazados", "valor")
  expect_equal(nrow(hallazgo), 1L)
  expect_identical(hallazgo$cambio, "aparecido")
  expect_identical(as.character(hallazgo$severidad), "error")
  expect_false(any(r$aspecto == "hallazgo" & r$cambio == "no_comparable"))
  muestra <- r[r$aspecto == "muestra", , drop = FALSE]
  expect_equal(nrow(muestra), 1L)
  expect_match(
    muestra$evidencia,
    "Filas observadas: 900 -> 1000; total de la fuente: 900 -> 1100;",
    fixed = TRUE
  )
})

test_that("una tabla que se achica y se lee entera publica lo que se resolvio", {
  skip_on_cran()
  set.seed(20261121)
  viejo <- data.frame(id = seq_len(2000L), valor = runif(2000L, 0, 100))
  fila <- NA_integer_
  for (i in utils::head(.lectura_indices(viejo, 500L), 40L)) {
    prueba <- viejo
    prueba$valor[i] <- 500
    if (i %in% .lectura_indices(prueba, 500L)) {
      viejo <- prueba
      fila <- i
      break
    }
  }
  expect_false(is.na(fila))
  nuevo <- viejo[-fila, , drop = FALSE][seq_len(1000L), , drop = FALSE]
  p_viejo <- .lectura_perfil(viejo, muestra = 500L,
                             dominios = .lectura_dominio)
  p_nuevo <- .lectura_perfil(nuevo, muestra = 1000L,
                             dominios = .lectura_dominio)
  # La vieja leyo quinientas de dos mil filas; la nueva, su tabla entera, que
  # ya no tiene el valor.
  expect_identical(as.numeric(p_viejo$meta$muestra_efectiva), 500)
  expect_identical(as.numeric(p_nuevo$meta$muestra_efectiva), 1000)
  expect_identical(as.numeric(p_nuevo$meta$filas_totales), 1000)
  expect_true(.lectura_tiene(p_viejo, "valor_fuera_dominio", "valor"))
  expect_false(any(nuevo$valor > 100))

  r <- .lectura_comparar(p_viejo, p_nuevo)
  hallazgo <- .lectura_fila(r, "valor_fuera_dominio", "valor")
  expect_equal(nrow(hallazgo), 1L)
  expect_identical(hallazgo$cambio, "resuelto")
  expect_identical(as.character(hallazgo$severidad), "ok")
  expect_false(any(r$aspecto == "hallazgo" & r$cambio == "no_comparable"))
  muestra <- r[r$aspecto == "muestra", , drop = FALSE]
  expect_equal(nrow(muestra), 1L)
  expect_match(
    muestra$evidencia,
    "Filas observadas: 500 -> 1000; total de la fuente: 2000 -> 1000;",
    fixed = TRUE
  )
})

test_that("la fila muestra y la fila filas dicen el total de los dos lados", {
  skip_on_cran()
  set.seed(20261122)
  n <- 100000L
  viejo <- data.frame(id = seq_len(n), valor = runif(n, 0, 100))
  viejo$valor[seq_len(40000L)] <- 500
  nuevo <- data.frame(id = seq_len(60000L), valor = runif(60000L, 0, 100))
  p_viejo <- .lectura_perfil(viejo, muestra = 50000L,
                             dominios = .lectura_dominio)
  p_nuevo <- .lectura_perfil(nuevo, dominios = .lectura_dominio)
  expect_identical(as.numeric(p_viejo$meta$muestra_efectiva), 50000)
  expect_identical(as.numeric(p_nuevo$meta$muestra_efectiva), 60000)

  r <- .lectura_comparar(p_viejo, p_nuevo)
  muestra <- r[r$aspecto == "muestra", , drop = FALSE]
  expect_equal(nrow(muestra), 1L)
  expect_identical(muestra$cambio, "no_comparable")
  expect_identical(muestra$valor_anterior, "50000")
  expect_identical(muestra$valor_actual, "60000")
  expect_match(
    muestra$evidencia,
    "Filas observadas: 50000 -> 60000; total de la fuente: 100000 -> 60000;",
    fixed = TRUE
  )
  filas <- r[r$aspecto == "filas", , drop = FALSE]
  expect_equal(nrow(filas), 1L)
  expect_identical(filas$valor_anterior, "100000")
  expect_identical(filas$evidencia, "Filas: 100000 -> 60000.")
  # La lectura nueva cubre su tabla: lo que no trae se resolvio.
  hallazgo <- .lectura_fila(r, "valor_fuera_dominio", "valor")
  expect_equal(nrow(hallazgo), 1L)
  expect_identical(hallazgo$cambio, "resuelto")
  # Al reves, la lectura vieja es la que cubre: lo que trae la nueva aparecio,
  # y el total del lado que cubre tambien se dice.
  al_reves <- .lectura_comparar(p_nuevo, p_viejo)
  hallazgo <- .lectura_fila(al_reves, "valor_fuera_dominio", "valor")
  expect_identical(hallazgo$cambio, "aparecido")
  expect_identical(as.character(hallazgo$severidad), "error")
  expect_match(
    al_reves$evidencia[al_reves$aspecto == "muestra"],
    "total de la fuente: 60000 -> 100000;", fixed = TRUE
  )
})

test_that("dos lecturas que cubren su tabla comparan igual que sin la regla", {
  skip_on_cran()
  set.seed(777)
  tabla <- function(n, k) data.frame(
    x = rnorm(n), y = sample(c(letters[1:5], NA), n, TRUE),
    valor = runif(n, 0, 100), id = seq_len(n) + k
  )
  a <- tabla(300L, 0L)
  b <- tabla(350L, 5L)
  a$x[1:3] <- -999
  b$valor[1:5] <- 700
  b$nueva <- 1
  sin_regla <- function(anterior, actual) {
    testthat::with_mocked_bindings(
      .lectura_comparar(anterior, actual),
      .lectura_memoria_deriva = function(lado) NULL
    )
  }
  configuraciones <- list(
    list(list(), list()),
    list(list(muestra = 300L), list(muestra = 1e5)),
    list(list(max_celdas_muestra = 1e6), list(max_celdas_muestra = 1e7))
  )
  for (configuracion in configuraciones) {
    pa <- do.call(.lectura_perfil, c(
      list(a, dominios = .lectura_dominio, sentinelas_numericos = -999),
      configuracion[[1L]]
    ))
    pb <- do.call(.lectura_perfil, c(
      list(b, dominios = .lectura_dominio, sentinelas_numericos = -999),
      configuracion[[2L]]
    ))
    expect_gte(as.numeric(pa$meta$muestra_efectiva), 300)
    expect_gte(as.numeric(pb$meta$muestra_efectiva), 350)
    con <- .lectura_comparar(pa, pb)
    # El control tiene de que hablar: hay hallazgos resueltos y aparecidos.
    expect_true(any(con$aspecto == "hallazgo" & con$cambio == "resuelto"))
    expect_true(any(con$aspecto == "hallazgo" & con$cambio == "aparecido"))
    expect_false("muestra" %in% con$aspecto)
    expect_identical(con, sin_regla(pa, pb))
  }
  # Y el control distingue: con una lectura que muestrea, la regla cambia la
  # salida.
  pa <- .lectura_perfil(a, dominios = .lectura_dominio,
                        sentinelas_numericos = -999)
  corta <- .lectura_perfil(b, muestra = 30L, dominios = .lectura_dominio,
                           sentinelas_numericos = -999)
  expect_false(identical(.lectura_comparar(corta, pa), sin_regla(corta, pa)))
})

test_that("la regla sola: cubre su tabla o el diagnostico lee la columna entera", {
  # Sin tablas: la regla, caso por caso.
  leida <- function(filas, total) {
    list(filas = filas, total = total, cubre = filas >= total)
  }
  regla <- function(tipo, con, sin, evaluados = NA_real_) {
    lupa:::.otra_lectura_lo_habria_visto(
      data.frame(tipo_hallazgo = tipo, evaluados_contables = evaluados),
      con, sin, "nueva"
    )
  }
  muestra <- leida(100, 600)
  # Un diagnostico que lee la muestra: solo si la otra lectura cubre su tabla.
  expect_true(regla("valor_fuera_dominio", leida(200, 200), leida(200, 200))$afirma)
  no <- regla("valor_fuera_dominio", leida(200, 200), muestra)
  expect_false(no$afirma)
  expect_match(no$motivo, "100 de las 600 filas", fixed = TRUE)
  expect_match(no$motivo, "nueva", fixed = TRUE)
  # Ni con todas las filas leidas afectadas: una muestra no prueba una ausencia.
  expect_false(regla("valor_fuera_dominio", leida(200, 200), muestra, 200)$afirma)
  # Un diagnostico de columna entera se afirma contra cualquier lectura.
  expect_true(regla("faltantes_disfrazados", leida(200, 200), muestra)$afirma)
  expect_true(regla("columnas_duplicadas", leida(100, 400), muestra)$afirma)
  # Un tipo que no esta en ninguna lista se trata como de muestra...
  expect_false(regla("tipo_que_no_existe", leida(200, 200), muestra)$afirma)
  # ...salvo que el perfil que lo trae muestree y haya evaluado mas filas que
  # las de su muestra: eso prueba que leyo la columna entera.
  expect_true(regla("tipo_que_no_existe", leida(100, 400), muestra, 400)$afirma)
  expect_false(regla("tipo_que_no_existe", leida(100, 400), muestra, 100)$afirma)
  expect_false(regla("tipo_que_no_existe", leida(200, 200), muestra, 400)$afirma)
  # Con la compuerta distinta, un diagnostico de columna entera solo se afirma
  # si se calcula igual con cualquier compuerta.
  con_compuerta <- function(tipo, evaluados = NA_real_) {
    lupa:::.otra_lectura_lo_habria_visto(
      data.frame(tipo_hallazgo = tipo, evaluados_contables = evaluados),
      leida(100, 400), muestra, "nueva", compuerta_distinta = TRUE
    )
  }
  expect_true(con_compuerta("espacios_sobrantes")$afirma)
  expect_true(con_compuerta("columnas_duplicadas")$afirma)
  expect_false(con_compuerta("outliers")$afirma)
  expect_false(con_compuerta("faltantes_disfrazados")$afirma)
  expect_false(con_compuerta("fecha_invalida", 400)$afirma)
  expect_match(con_compuerta("outliers")$motivo, "tipo inferido", fixed = TRUE)
  # La compuerta se mira primero: si muestreo el lado que trae el hallazgo,
  # que la otra lectura cubra su tabla no alcanza. El hallazgo nace de lo que
  # decidio esa muestra, y el motivo nombra a la lectura que muestreo.
  la_otra_cubre <- function(tipo, con = muestra) {
    lupa:::.otra_lectura_lo_habria_visto(
      data.frame(tipo_hallazgo = tipo, evaluados_contables = NA_real_),
      con, leida(200, 200), "nueva", compuerta_distinta = TRUE
    )
  }
  no <- la_otra_cubre("tipo_declarado_distinto")
  expect_false(no$afirma)
  expect_match(no$motivo, "la lectura anterior ley", fixed = TRUE)
  expect_match(no$motivo, "100 de las 600 filas", fixed = TRUE)
  expect_match(no$motivo, "puede no estar en su tabla entera", fixed = TRUE)
  expect_false(la_otra_cubre("faltantes_disfrazados")$afirma)
  expect_false(la_otra_cubre("valor_fuera_dominio")$afirma)
  # Lo que se mide igual con cualquier compuerta sigue la regla de siempre.
  expect_true(la_otra_cubre("espacios_sobrantes")$afirma)
  # Con la misma compuerta, contra una lectura que cubre se afirma.
  expect_true(regla("tipo_declarado_distinto", muestra, leida(200, 200))$afirma)
  # Si ninguna de las dos lecturas muestreo, la compuerta no sale de una
  # muestra y no frena nada.
  expect_true(la_otra_cubre("tipo_declarado_distinto", leida(300, 300))$afirma)
  # Un lado que no declara su lectura: no hay regla, se afirma como siempre.
  expect_true(regla("valor_fuera_dominio", NULL, muestra)$afirma)
  expect_true(regla("valor_fuera_dominio", leida(200, 200), NULL)$afirma)
})

test_that("cada tipo de hallazgo del paquete esta en exactamente una lista", {
  # Los tipos que emite el paquete, con el mismo calculo que ata el vocabulario
  # publicado: se toma su definicion de esa prueba para no escribirlo dos veces.
  archivo <- testthat::test_path("test-vocabulario-publicado.R")
  expect_true(file.exists(archivo))
  definicion <- Filter(function(e) {
    is.call(e) && identical(e[[1L]], as.name("<-")) &&
      identical(e[[2L]], as.name(".tipos_emitidos_por_el_codigo"))
  }, as.list(parse(archivo, keep.source = FALSE)))
  expect_length(definicion, 1L)
  entorno <- new.env(parent = baseenv())
  eval(definicion[[1L]], entorno)
  emitidos <- entorno$.tipos_emitidos_por_el_codigo()
  expect_gt(length(emitidos), 50L)
  entera <- lupa:::.TIPOS_HALLAZGO_COLUMNA_ENTERA_DERIVA
  muestra <- lupa:::.TIPOS_HALLAZGO_MUESTRA_DERIVA
  expect_identical(anyDuplicated(c(entera, muestra)), 0L)
  # Un diagnostico nuevo obliga a decidir sobre que filas se calcula...
  expect_identical(setdiff(emitidos, c(entera, muestra)), character())
  # ...y las listas no guardan tipos que el paquete ya no emite.
  expect_identical(setdiff(c(entera, muestra), emitidos), character())
  # Lo mismo para las dos listas de la compuerta: cada tipo se calcula igual
  # con cualquier tipo inferido, o lo habilita el tipo.
  sin_compuerta <- lupa:::.TIPOS_HALLAZGO_SIN_COMPUERTA_DERIVA
  con_compuerta <- lupa:::.TIPOS_HALLAZGO_CON_COMPUERTA_DERIVA
  expect_identical(anyDuplicated(c(sin_compuerta, con_compuerta)), 0L)
  expect_identical(setdiff(emitidos, c(sin_compuerta, con_compuerta)),
                   character())
  expect_identical(setdiff(c(sin_compuerta, con_compuerta), emitidos),
                   character())
})

test_that("las listas de la compuerta coinciden con lo que cambia al cambiar la compuerta", {
  skip_on_cran()
  # La misma tabla leida entera y con una muestra de otra compuerta -otro tipo
  # inferido, u otros formatos de fecha- en una columna de texto: lo que no
  # depende de la compuerta sale igual en los dos perfiles.
  armar <- function(semilla, tipo, columna) {
    set.seed(semilla)
    x <- switch(
      columna,
      numero = sprintf("%.1f", runif(1000L, 10, 60)),
      fecha = format(as.Date("2020-01-01") + sample.int(300L, 1000L, TRUE))
    )
    texto <- sort(sample.int(1000L, 195L))
    validos <- setdiff(seq_len(1000L), texto)
    x[texto] <- sample(c("Montevideo", "Salto", "Rivera"), 195L, TRUE)
    if (columna == "fecha") x[validos[seq(7L, 700L, length.out = 5L)]] <- "0000-00-00"
    if (tipo == "espacios_sobrantes") {
      x[texto[1:10]] <- paste0(" ", x[texto[1:10]], " ")
    }
    if (tipo == "entidades_html") x[texto[1:6]] <- "Salto &amp; Rivera"
    if (tipo == "mayusculas_inconsistentes") x[texto[1:3]] <- "SALTO"
    if (tipo == "outliers") x[validos[1:3]] <- "9000.0"
    data.frame(id = seq_len(1000L), x = x, stringsAsFactors = FALSE)
  }
  inferido <- function(p) as.character(p$columnas$tipo_inferido[[2L]])
  cuentas <- function(p, tipo) {
    h <- p$hallazgos
    h <- h[as.character(h$tipo_hallazgo) == tipo &
             as.character(h$columna) %in% "x", , drop = FALSE]
    if (!nrow(h)) return(NULL)
    list(as.character(h$severidad[[1L]]), as.numeric(h$n_evaluados[[1L]]),
         as.numeric(h$n_afectados[[1L]]))
  }
  casos <- list(
    c("espacios_sobrantes", "numero"), c("entidades_html", "numero"),
    c("mayusculas_inconsistentes", "fecha"), c("outliers", "numero"),
    # El centinela de fecha solo se busca si el tipo inferido es fecha.
    c("faltantes_disfrazados", "fecha")
  )
  for (caso in casos) {
    tipo <- caso[[1L]]
    par <- NULL
    for (semilla in 1:8) {
      d <- armar(semilla, tipo, caso[[2L]])
      entera <- .lectura_perfil(d)
      for (k in c(100L, 120L, 160L, 200L, 250L, 300L, 400L, 500L)) {
        muestra <- .lectura_perfil(d, muestra = k)
        if (!identical(inferido(muestra), inferido(entera))) {
          par <- list(muestra = muestra, entera = entera)
          break
        }
      }
      if (!is.null(par)) break
    }
    expect_false(is.null(par), info = tipo)
    if (is.null(par)) next
    en_muestra <- cuentas(par$muestra, tipo)
    en_entera <- cuentas(par$entera, tipo)
    # La premisa: el hallazgo existe con alguna de las dos compuertas.
    expect_false(is.null(en_muestra) && is.null(en_entera), info = tipo)
    igual <- !is.null(en_muestra) && !is.null(en_entera) &&
      identical(en_muestra, en_entera)
    expect_identical(
      igual, tipo %in% lupa:::.TIPOS_HALLAZGO_SIN_COMPUERTA_DERIVA, info = tipo
    )
    expect_identical(
      !igual, tipo %in% lupa:::.TIPOS_HALLAZGO_CON_COMPUERTA_DERIVA, info = tipo
    )
  }
})

test_that("los formatos de fecha que ve la muestra tambien son una compuerta", {
  skip_on_cran()
  # Una columna de fechas en texto con veinte en formato compacto, dos de ellas
  # imposibles: una muestra que no ve ninguna compacta infiere `fecha` igual,
  # pero no detecta ese formato ni encuentra las imposibles.
  armar <- function(semilla) {
    set.seed(semilla)
    x <- format(as.Date("2020-01-01") + sample.int(300L, 1000L, TRUE))
    compactas <- sort(sample.int(1000L, 20L))
    x[compactas] <- format(as.Date(x[compactas]), "%Y%m%d")
    x[compactas[1:2]] <- c("20200230", "20201301")
    data.frame(id = seq_len(1000L), fecha = x, stringsAsFactors = FALSE)
  }
  formatos <- function(p) sort(as.character(p$formatos_fecha[[2L]]$formato))
  par <- NULL
  for (semilla in 1:20) {
    d <- armar(semilla)
    chica <- .lectura_perfil(d, muestra = 60L)
    grande <- .lectura_perfil(d, muestra = 600L)
    if (!("%Y%m%d" %in% formatos(chica)) && "%Y%m%d" %in% formatos(grande) &&
        .lectura_tiene(grande, "fecha_invalida", "fecha") &&
        !.lectura_tiene(chica, "fecha_invalida", "fecha")) {
      par <- list(d = d, chica = chica, grande = grande)
      break
    }
  }
  expect_false(is.null(par))
  # La premisa: el mismo tipo inferido en los dos perfiles, y la tabla entera
  # tiene las fechas imposibles.
  expect_identical(as.character(par$chica$columnas$tipo_inferido[[2L]]), "fecha")
  expect_identical(as.character(par$grande$columnas$tipo_inferido[[2L]]), "fecha")
  expect_true(.lectura_tiene(.lectura_perfil(par$d), "fecha_invalida", "fecha"))
  se_fue <- .lectura_fila(
    .lectura_comparar(par$grande, par$chica), "fecha_invalida", "fecha"
  )
  llego <- .lectura_fila(
    .lectura_comparar(par$chica, par$grande), "fecha_invalida", "fecha"
  )
  expect_equal(nrow(se_fue), 1L)
  expect_identical(se_fue$cambio, "no_comparable")
  expect_identical(as.character(se_fue$severidad), "sospechoso")
  expect_equal(nrow(llego), 1L)
  expect_identical(llego$cambio, "no_comparable")
  expect_match(llego$descripcion, "formatos de fecha", fixed = TRUE)
})

test_that("el centinela de fecha y la proporcion de faltantes dependen del tipo inferido", {
  skip_on_cran()
  # Fechas en texto con el 80,5 % de validas y cinco `0000-00-00`: el centinela
  # de fecha solo se busca si la muestra infiere `fecha`.
  armar <- function(semilla) {
    set.seed(semilla)
    x <- format(as.Date("2020-01-01") + sample.int(300L, 1000L, TRUE))
    relleno <- sort(sample.int(1000L, 195L))
    x[relleno] <- "ZZ"
    x[setdiff(seq_len(1000L), relleno)[seq(7L, 700L, length.out = 5L)]] <-
      "0000-00-00"
    data.frame(id = seq_len(1000L), fecha = x, stringsAsFactors = FALSE)
  }
  inferido <- function(p) as.character(p$columnas$tipo_inferido[[2L]])
  par <- NULL
  for (semilla in 1:20) {
    d <- armar(semilla)
    for (k in list(c(100L, 300L), c(160L, 500L), c(200L, 400L), c(120L, 250L))) {
      a <- .lectura_perfil(d, muestra = k[[1L]])
      b <- .lectura_perfil(d, muestra = k[[2L]])
      de_fecha <- c(inferido(a), inferido(b)) == "fecha"
      if (sum(de_fecha) == 1L) {
        par <- list(d = d, fecha = if (de_fecha[[1L]]) a else b,
                    texto = if (de_fecha[[1L]]) b else a)
        break
      }
    }
    if (!is.null(par)) break
  }
  expect_false(is.null(par))
  # La premisa: la tabla entera tiene los centinelas; solo los ve el perfil que
  # infirio `fecha`.
  expect_true(.lectura_tiene(.lectura_perfil(par$d), "faltantes_disfrazados",
                             "fecha"))
  expect_true(.lectura_tiene(par$fecha, "faltantes_disfrazados", "fecha"))
  expect_false(.lectura_tiene(par$texto, "faltantes_disfrazados", "fecha"))
  se_fue <- as.data.frame(.lectura_comparar(par$fecha, par$texto))
  llego <- as.data.frame(.lectura_comparar(par$texto, par$fecha))
  hallazgo <- .lectura_fila(se_fue, "faltantes_disfrazados", "fecha")
  expect_identical(hallazgo$cambio, "no_comparable")
  hallazgo <- .lectura_fila(llego, "faltantes_disfrazados", "fecha")
  expect_identical(hallazgo$cambio, "no_comparable")
  expect_identical(as.character(hallazgo$severidad), "error")
  for (r in list(se_fue, llego)) {
    faltantes <- r[r$aspecto == "faltantes" & r$columna %in% "fecha", ,
                   drop = FALSE]
    expect_true(all(faltantes$cambio == "no_comparable"))
    expect_false(any(r$columna %in% "fecha" &
                       r$cambio %in% c("resuelto", "aparecido")))
  }
})

test_that("las listas coinciden con lo que el perfil ve fuera de la muestra", {
  skip_on_cran()
  # Se cambia una tabla SOLO en filas de fuera de la muestra, con las filas de
  # la muestra identicas: un diagnostico de columna entera lo ve y uno de
  # muestra no.
  n <- 800L
  k <- 200L
  set.seed(20261201)
  base <- data.frame(
    id = seq_len(n),
    valor = round(runif(n, 0, 100), 2),
    gemela = 0,
    monto = round(runif(n, 1, 1000), 2),
    ciudad = sample(c("Montevideo", "Salto", "Rivera"), n, TRUE),
    fecha_texto = format(as.Date("2020-01-01") + sample.int(300L, n, TRUE)),
    codigo = sprintf("AB-%04d", sample.int(9000L, n, TRUE)),
    stringsAsFactors = FALSE
  )
  base$gemela <- base$valor
  perfila <- function(d, muestra) {
    .lectura_perfil(d, muestra = muestra, dominios = .lectura_dominio,
                    sentinelas_numericos = -999)
  }
  recetas <- list(
    outliers = list("valor", 4L, function(d, i) {
      d$valor[i] <- 5000
      d$gemela[i] <- 5000
      d
    }),
    faltantes_disfrazados = list("monto", 4L, function(d, i) {
      d$monto[i] <- -999
      d
    }),
    mayusculas_inconsistentes = list("ciudad", 4L, function(d, i) {
      d$ciudad[i] <- "SALTO"
      d
    }),
    columnas_duplicadas = list("valor", 4L, function(d, i) {
      d$gemela[i] <- d$gemela[i] + 1
      d
    }),
    posible_identificador = list("id", n, function(d, i) {
      d$id[i] <- 1L
      d
    }),
    valor_fuera_dominio = list("valor", 3L, function(d, i) {
      d$valor[i] <- 150
      d$gemela[i] <- 150
      d
    }),
    formatos_fecha_mixtos = list("fecha_texto", 3L, function(d, i) {
      d$fecha_texto[i] <- "15/03/2020"
      d
    }),
    patron_raro = list("codigo", 3L, function(d, i) {
      d$codigo[i] <- "zz#9"
      d
    })
  )
  antes_muestra <- perfila(base, k)
  antes_entera <- perfila(base, Inf)
  muestra_base <- .lectura_indices(base, k)
  for (tipo in names(recetas)) {
    columna <- recetas[[tipo]][[1L]]
    mutar <- recetas[[tipo]][[3L]]
    elegidas <- utils::head(setdiff(seq_len(n), muestra_base),
                            recetas[[tipo]][[2L]])
    otra <- NULL
    for (paso in seq_len(15L)) {
      if (!length(elegidas)) break
      otra <- mutar(base, elegidas)
      entraron <- intersect(elegidas, .lectura_indices(otra, k))
      if (!length(entraron)) break
      elegidas <- setdiff(elegidas, entraron)
      otra <- NULL
    }
    expect_false(is.null(otra), info = tipo)
    if (is.null(otra)) next
    # La premisa: la muestra es la misma y el cambio existe en la tabla entera.
    expect_true(setequal(muestra_base, .lectura_indices(otra, k)), info = tipo)
    cambia_entera <- .lectura_tiene(antes_entera, tipo, columna) !=
      .lectura_tiene(perfila(otra, Inf), tipo, columna)
    expect_true(cambia_entera, info = tipo)
    lo_ve <- .lectura_tiene(antes_muestra, tipo, columna) !=
      .lectura_tiene(perfila(otra, k), tipo, columna)
    expect_identical(
      lo_ve, tipo %in% lupa:::.TIPOS_HALLAZGO_COLUMNA_ENTERA_DERIVA,
      info = tipo
    )
    expect_identical(
      !lo_ve, tipo %in% lupa:::.TIPOS_HALLAZGO_MUESTRA_DERIVA, info = tipo
    )
  }
})

test_that("una muestra no prueba una ausencia, por grande que sea la proporcion", {
  skip_on_cran()
  set.seed(20261125)
  limpia <- data.frame(id = seq_len(200L), valor = runif(200L, 0, 100))
  sucia <- limpia
  sucia$valor[seq_len(80L)] <- 500
  # La limpia se lee con 20 filas; la sucia, entera, con el 40 % afuera.
  corta <- .lectura_perfil(limpia, muestra = 20L, dominios = .lectura_dominio)
  entera <- .lectura_perfil(sucia, dominios = .lectura_dominio)
  expect_identical(as.numeric(corta$meta$muestra_efectiva), 20)
  expect_false(.lectura_tiene(corta, "valor_fuera_dominio", "valor"))
  expect_true(.lectura_tiene(entera, "valor_fuera_dominio", "valor"))
  se_fue <- .lectura_fila(
    .lectura_comparar(entera, corta), "valor_fuera_dominio", "valor"
  )
  llego <- .lectura_fila(
    .lectura_comparar(corta, entera), "valor_fuera_dominio", "valor"
  )
  expect_identical(se_fue$cambio, "no_comparable")
  expect_identical(as.character(se_fue$severidad), "sospechoso")
  expect_identical(llego$cambio, "no_comparable")
  expect_identical(as.character(llego$severidad), "error")
  # La misma tabla limpia leida entera si lo prueba.
  limpia_entera <- .lectura_perfil(limpia, dominios = .lectura_dominio)
  expect_identical(.lectura_fila(
    .lectura_comparar(entera, limpia_entera), "valor_fuera_dominio", "valor"
  )$cambio, "resuelto")
  expect_identical(.lectura_fila(
    .lectura_comparar(limpia_entera, entera), "valor_fuera_dominio", "valor"
  )$cambio, "aparecido")
})

test_that("con otra cantidad de filas leidas nada se quita: se afirma o queda no_comparable", {
  skip_on_cran()
  set.seed(20261128)
  tabla <- function(n) data.frame(
    id = seq_len(n), valor = runif(n, 0, 100),
    codigo = sprintf("AB-%04d", sample.int(9000L, n, TRUE)),
    stringsAsFactors = FALSE
  )
  viejo <- tabla(900L)
  nuevo <- tabla(1100L)
  # Un hallazgo que sigue y empeora -del 5 % al 40 % de las filas-, la columna
  # cambia de media y la mitad de los codigos cambia de forma.
  viejo$valor[seq_len(45L)] <- 500
  nuevo$valor[seq(1L, 1100L, length.out = 440L)] <- 500
  nuevo$codigo[seq(2L, 1100L, by = 2L)] <- sprintf("%04d/zz", seq_len(550L))
  p_viejo <- .lectura_perfil(viejo, muestra = 1000L, dominios = .lectura_dominio)
  p_nuevo <- .lectura_perfil(nuevo, muestra = 1000L, dominios = .lectura_dominio)
  expect_identical(as.numeric(p_viejo$meta$muestra_efectiva), 900)
  expect_identical(as.numeric(p_nuevo$meta$muestra_efectiva), 1000)
  comparar <- function(a, b) as.data.frame(.lectura_comparar(a, b))
  sin_regla <- function(a, b) as.data.frame(testthat::with_mocked_bindings(
    .lectura_comparar(a, b), .lectura_memoria_deriva = function(lado) NULL
  ))
  sin_muestra <- function(x) {
    x <- x[x$aspecto != "muestra", , drop = FALSE]
    rownames(x) <- NULL
    x
  }
  patrones <- function(x) x[x$aspecto == "patron", , drop = FALSE]

  # La lectura anterior cubre su tabla: el patron nuevo aparecio, y todo sale
  # como sin la regla, mas la fila `muestra`.
  r <- comparar(p_viejo, p_nuevo)
  como_main <- sin_regla(p_viejo, p_nuevo)
  expect_equal(sum(r$aspecto == "muestra"), 1L)
  expect_true(any(patrones(r)$cambio == "aparecido"))
  expect_identical(sin_muestra(r), sin_muestra(como_main))
  conteo <- r[r$aspecto == "conteo_hallazgo" & r$columna %in% "valor", ,
              drop = FALSE]
  expect_identical(conteo$cambio, "agravado")
  expect_identical(as.character(conteo$severidad), "error")
  media <- r[r$aspecto == "deriva_media" & r$columna %in% "valor", , drop = FALSE]
  expect_identical(as.character(media$severidad), "error")

  # Al reves, la lectura anterior es la muestra: el patron que solo trae el
  # perfil nuevo no se afirma -los patrones se buscan en las filas leidas-,
  # pero la fila no se quita y conserva su severidad.
  al_reves <- comparar(p_nuevo, p_viejo)
  main_al_reves <- sin_regla(p_nuevo, p_viejo)
  de_main <- patrones(main_al_reves)
  de_main <- de_main[is.na(de_main$valor_actual) | is.na(de_main$valor_anterior), ,
                     drop = FALSE]
  expect_gt(nrow(de_main), 0L)
  de_regla <- patrones(al_reves)
  expect_equal(nrow(de_regla), nrow(patrones(main_al_reves)))
  solo_viejo <- de_regla[!is.na(de_regla$valor_anterior) &
                           is.na(de_regla$valor_actual), , drop = FALSE]
  # Lo que solo trae la muestra anterior y la lectura nueva, de tabla entera,
  # no trae: desaparecio de verdad.
  expect_true(all(solo_viejo$cambio %in% c("desaparecido", "modificado")))
  solo_nuevo <- de_regla[is.na(de_regla$valor_anterior) &
                           !is.na(de_regla$valor_actual), , drop = FALSE]
  expect_true(all(solo_nuevo$cambio == "no_comparable"))
  # El resto de la comparacion, igual que sin la regla.
  resto <- function(x) sin_muestra(x[x$aspecto != "patron", , drop = FALSE])
  expect_identical(resto(al_reves), resto(main_al_reves))
})

test_that("un patron nuevo no se afirma contra una muestra de otra cantidad de filas", {
  skip_on_cran()
  set.seed(20261129)
  viejo <- data.frame(
    id = seq_len(1100L),
    codigo = sprintf("AB-%04d", sample.int(9000L, 1100L, TRUE)),
    stringsAsFactors = FALSE
  )
  nuevo <- data.frame(
    id = seq_len(900L),
    codigo = sprintf("AB-%04d", sample.int(9000L, 900L, TRUE)),
    stringsAsFactors = FALSE
  )
  nuevo$codigo[seq(2L, 900L, by = 2L)] <- sprintf("%04d/zz", seq_len(450L))
  p_viejo <- .lectura_perfil(viejo, muestra = 1000L)
  p_nuevo <- .lectura_perfil(nuevo, muestra = 1000L)
  expect_identical(as.numeric(p_viejo$meta$muestra_efectiva), 1000)
  expect_identical(as.numeric(p_nuevo$meta$muestra_efectiva), 900)
  como_main <- as.data.frame(testthat::with_mocked_bindings(
    .lectura_comparar(p_viejo, p_nuevo),
    .lectura_memoria_deriva = function(lado) NULL
  ))
  main_patron <- como_main[como_main$aspecto == "patron" &
                             is.na(como_main$valor_anterior), , drop = FALSE]
  # La premisa: sin la regla, el patron nuevo sale `aparecido`.
  expect_equal(nrow(main_patron), 1L)
  expect_identical(main_patron$cambio, "aparecido")
  r <- as.data.frame(.lectura_comparar(p_viejo, p_nuevo))
  fila <- r[r$aspecto == "patron" & is.na(r$valor_anterior), , drop = FALSE]
  expect_equal(nrow(fila), 1L)
  expect_identical(fila$cambio, "no_comparable")
  expect_identical(fila$valor_actual, main_patron$valor_actual)
  expect_identical(as.character(fila$severidad),
                   as.character(main_patron$severidad))
  expect_match(fila$descripcion, "1000 de las 1100 filas", fixed = TRUE)
  # La fila dice de que filas salio cada lado: los patrones de la lectura
  # anterior, de su muestra; los de la nueva, de la tabla entera.
  expect_identical(c(fila$universo_anterior, fila$universo_actual),
                   c("muestra", "tabla_completa"))
  expect_identical(fila$universo_anterior, main_patron$universo_anterior)
  expect_identical(fila$universo_actual, main_patron$universo_actual)
})

test_that("el tipo inferido de una columna de texto es una compuerta que sale de la muestra", {
  skip_on_cran()
  # Una columna de texto con el 81 % de numeros: segun que filas lea la
  # muestra, el tipo inferido es numero o texto, y los diagnosticos numericos
  # corren o no. Se buscan dos tablas con los mismos atipicos cuyas muestras
  # de 200 filas infieren tipos distintos.
  armar <- function(semilla) {
    set.seed(semilla)
    x <- as.character(round(runif(1000L, 10, 60), 1))
    x[sample.int(1000L, 190L)] <- "s/d"
    x[which(x != "s/d")[1:3]] <- "9000.0"
    data.frame(id = seq_len(1000L), monto = x, stringsAsFactors = FALSE)
  }
  inferido <- function(p) as.character(p$columnas$tipo_inferido[[2L]])
  numero <- NULL
  texto <- NULL
  for (semilla in 1:60) {
    d <- armar(semilla)
    p <- .lectura_perfil(d, muestra = 200L)
    if (is.null(numero) && inferido(p) %in% c("doble", "entero")) {
      numero <- list(d = d, p = p)
    }
    if (is.null(texto) && identical(inferido(p), "texto")) {
      texto <- list(d = d, p = p)
    }
    if (!is.null(numero) && !is.null(texto)) break
  }
  expect_false(is.null(numero))
  expect_false(is.null(texto))
  # La premisa: las dos tablas, leidas enteras, son numericas y tienen los
  # atipicos; solo una de las dos muestras lo vio.
  for (lado in list(numero, texto)) {
    entero <- .lectura_perfil(lado$d)
    expect_true(inferido(entero) %in% c("doble", "entero"))
    expect_true(.lectura_tiene(entero, "outliers", "monto"))
  }
  expect_true(.lectura_tiene(numero$p, "outliers", "monto"))
  expect_false(.lectura_tiene(texto$p, "outliers", "monto"))

  se_fue <- as.data.frame(.lectura_comparar(numero$p, texto$p))
  llego <- as.data.frame(.lectura_comparar(texto$p, numero$p))
  for (r in list(se_fue, llego)) {
    de_monto <- r[r$columna %in% "monto", , drop = FALSE]
    # Nada de la columna se afirma: ni el hallazgo, ni el tipo, ni el rango.
    expect_false(any(de_monto$cambio %in% c("resuelto", "aparecido")))
    hallazgo <- .lectura_fila(r, "outliers", "monto")
    expect_equal(nrow(hallazgo), 1L)
    expect_identical(hallazgo$cambio, "no_comparable")
    tipo <- de_monto[de_monto$aspecto == "tipo_inferido", , drop = FALSE]
    expect_equal(nrow(tipo), 1L)
    expect_identical(tipo$cambio, "no_comparable")
    expect_identical(as.character(tipo$severidad), "error")
    expect_true(all(
      de_monto$cambio[de_monto$aspecto %in%
                        c("rango", "alcance_resumen", "deriva_media",
                          "deriva_dispersion")] == "no_comparable"
    ))
  }
  expect_match(.lectura_fila(se_fue, "outliers", "monto")$descripcion,
               "tipo inferido", fixed = TRUE)
  # Contra la misma tabla leida entera si se afirma, y como siempre.
  entero <- .lectura_perfil(texto$d)
  expect_equal(nrow(.lectura_fila(
    .lectura_comparar(numero$p, entero), "outliers", "monto"
  )), 0L)

  # Una entrega anterior toda numerica contra la que trae "s/d" y cuya muestra
  # infiere texto. Los faltantes disfrazados tampoco se afirman -el centinela
  # de fecha y los numericos se buscan segun el tipo inferido-, pero la fila
  # conserva la severidad del hallazgo.
  set.seed(99)
  limpia <- data.frame(
    id = seq_len(1000L), monto = sprintf("%.1f", runif(1000L, 10, 60)),
    stringsAsFactors = FALSE
  )
  limpia$monto[1:3] <- "9000.0"
  p_limpia <- .lectura_perfil(limpia, muestra = 200L)
  expect_true(inferido(p_limpia) %in% c("doble", "entero"))
  expect_true(.lectura_tiene(p_limpia, "outliers", "monto"))
  expect_false(.lectura_tiene(p_limpia, "faltantes_disfrazados", "monto"))
  expect_true(.lectura_tiene(texto$p, "faltantes_disfrazados", "monto"))
  r <- as.data.frame(.lectura_comparar(p_limpia, texto$p))
  llego <- .lectura_fila(r, "faltantes_disfrazados", "monto")
  expect_equal(nrow(llego), 1L)
  expect_identical(llego$cambio, "no_comparable")
  disfrazados <- texto$p$hallazgos[
    texto$p$hallazgos$tipo_hallazgo == "faltantes_disfrazados", , drop = FALSE
  ]
  expect_identical(as.character(llego$severidad),
                   as.character(disfrazados$severidad[[1L]]))
  expect_identical(.lectura_fila(r, "outliers", "monto")$cambio,
                   "no_comparable")
})

test_that("con la misma cantidad de filas leidas un patron que falta no se afirma desaparecido", {
  skip_on_cran()
  set.seed(20261202)
  base <- data.frame(
    id = seq_len(3000L),
    codigo = sprintf("AB-%04d", sample.int(9000L, 3000L, TRUE)),
    stringsAsFactors = FALSE
  )
  # Una fila de otra forma que la muestra de la tabla vieja lee y que, con la
  # tabla crecida, la muestra nueva no lee: sigue en la tabla.
  caso <- .lectura_fila_que_sale(
    base[seq_len(2000L), , drop = FALSE], base, 1000L,
    function(d, i) {
      d$codigo[i] <- "zz#9"
      d
    }
  )
  expect_false(is.null(caso))
  viejo <- .lectura_perfil(caso$viejo, muestra = 1000L)
  nuevo <- .lectura_perfil(caso$nuevo, muestra = 1000L)
  expect_identical(as.numeric(viejo$meta$muestra_efectiva), 1000)
  expect_identical(as.numeric(nuevo$meta$muestra_efectiva), 1000)
  expect_identical(caso$nuevo$codigo[[caso$fila]], "zz#9")
  como_main <- as.data.frame(testthat::with_mocked_bindings(
    .lectura_comparar(viejo, nuevo),
    .lectura_memoria_deriva = function(lado) NULL
  ))
  falta <- function(x) {
    x[x$aspecto == "patron" & !is.na(x$valor_anterior) &
        is.na(x$valor_actual), , drop = FALSE]
  }
  # La premisa: sin la regla, el patron sale `desaparecido`.
  expect_equal(nrow(falta(como_main)), 1L)
  expect_identical(falta(como_main)$cambio, "desaparecido")
  r <- as.data.frame(.lectura_comparar(viejo, nuevo))
  fila <- falta(r)
  expect_equal(nrow(fila), 1L)
  expect_identical(fila$cambio, "no_comparable")
  # La fila conserva la severidad que tendria afirmada.
  expect_identical(as.character(fila$severidad),
                   as.character(falta(como_main)$severidad))
  expect_identical(fila$valor_anterior, falta(como_main)$valor_anterior)
  expect_match(fila$descripcion, "1000 de las 3000 filas", fixed = TRUE)
  expect_false("muestra" %in% r$aspecto)
  # Los dos lados salieron de una muestra, y la fila lo dice.
  expect_identical(c(fila$universo_anterior, fila$universo_actual),
                   c("muestra", "muestra"))
})

test_that("con la misma cantidad de filas leidas un patron que solo trae la muestra nueva no se afirma aparecido", {
  skip_on_cran()
  set.seed(20261202)
  base <- data.frame(
    id = seq_len(3000L),
    codigo = sprintf("AB-%04d", sample.int(9000L, 3000L, TRUE)),
    stringsAsFactors = FALSE
  )
  # Una fila de otra forma que esta en las dos tablas. La muestra de la tabla
  # vieja, de 3.000 filas, no la lee; la tabla nueva perdio mil filas y su
  # muestra, de la misma cantidad, si la lee.
  caso <- .lectura_fila_que_sale(
    base[seq_len(2000L), , drop = FALSE], base, 1000L,
    function(d, i) {
      d$codigo[i] <- "zz#9"
      d
    }
  )
  expect_false(is.null(caso))
  viejo <- .lectura_perfil(caso$nuevo, muestra = 1000L)
  nuevo <- .lectura_perfil(caso$viejo, muestra = 1000L)
  expect_identical(as.numeric(viejo$meta$muestra_efectiva), 1000)
  expect_identical(as.numeric(nuevo$meta$muestra_efectiva), 1000)
  expect_identical(as.numeric(viejo$meta$filas_totales), 3000)
  # La premisa: la fila ya estaba en la tabla vieja.
  expect_identical(caso$nuevo$codigo[[caso$fila]], "zz#9")
  como_main <- as.data.frame(testthat::with_mocked_bindings(
    .lectura_comparar(viejo, nuevo),
    .lectura_memoria_deriva = function(lado) NULL
  ))
  llega <- function(x) {
    x[x$aspecto == "patron" & is.na(x$valor_anterior) &
        !is.na(x$valor_actual), , drop = FALSE]
  }
  # La premisa: sin la regla, el patron sale `aparecido`.
  expect_equal(nrow(llega(como_main)), 1L)
  expect_identical(llega(como_main)$cambio, "aparecido")
  r <- as.data.frame(.lectura_comparar(viejo, nuevo))
  fila <- llega(r)
  expect_equal(nrow(fila), 1L)
  expect_identical(fila$cambio, "no_comparable")
  # Lo que la lectura nueva vio existe en su tabla: la fila conserva sus dos
  # valores y su severidad.
  for (campo in c("severidad", "valor_anterior", "valor_actual", "delta",
                  "universo_anterior", "universo_actual")) {
    expect_identical(fila[[campo]], llega(como_main)[[campo]])
  }
  expect_match(fila$descripcion, "1000 de las 3000 filas", fixed = TRUE)
  expect_false("muestra" %in% r$aspecto)
  # Los dos lados salieron de una muestra, y la fila lo dice.
  expect_identical(c(fila$universo_anterior, fila$universo_actual),
                   c("muestra", "muestra"))
})

test_that("el tipo inferido de una columna que no es de texto se compara como siempre", {
  skip_on_cran()
  viejo <- data.frame(id = seq_len(900L), val = seq_len(900L))
  nuevo <- data.frame(id = seq_len(1200L),
                      val = as.Date("2020-01-01") + seq_len(1200L))
  p_viejo <- .lectura_perfil(viejo, muestra = 1000L)
  p_nuevo <- .lectura_perfil(nuevo, muestra = 1000L)
  expect_identical(as.numeric(p_nuevo$meta$muestra_efectiva), 1000)
  r <- as.data.frame(.lectura_comparar(p_viejo, p_nuevo))
  como_main <- as.data.frame(testthat::with_mocked_bindings(
    .lectura_comparar(p_viejo, p_nuevo),
    .lectura_memoria_deriva = function(lado) NULL
  ))
  tipo <- function(x) {
    x <- x[x$aspecto == "tipo_inferido" & x$columna %in% "val", , drop = FALSE]
    rownames(x) <- NULL
    x
  }
  expect_equal(nrow(tipo(como_main)), 1L)
  expect_identical(tipo(r), tipo(como_main))
})

test_that("un diagnostico que lee la tabla entera se afirma aunque el perfil muestree", {
  skip_on_cran()
  set.seed(20261126)
  base <- data.frame(id = seq_len(3000L), valor = runif(3000L, 0, 100))
  viejo <- base[seq_len(2000L), , drop = FALSE]
  nuevo <- base
  # Dos centinelas en la tabla nueva: el diagnostico de faltantes disfrazados
  # lee la columna entera, asi que la lectura vieja -mil de dos mil filas-
  # habria visto dos centinelas en cualquier fila.
  nuevo$valor[c(2500L, 2900L)] <- -999
  p_viejo <- .lectura_perfil(viejo, muestra = 1000L,
                             sentinelas_numericos = -999)
  p_nuevo <- .lectura_perfil(nuevo, muestra = 1000L,
                             sentinelas_numericos = -999)
  expect_identical(as.numeric(p_viejo$meta$muestra_efectiva), 1000)
  expect_identical(as.numeric(p_nuevo$meta$muestra_efectiva), 1000)
  disfrazados <- p_nuevo$hallazgos[
    p_nuevo$hallazgos$tipo_hallazgo == "faltantes_disfrazados", , drop = FALSE
  ]
  expect_equal(nrow(disfrazados), 1L)
  expect_identical(as.numeric(disfrazados$n_afectados), 2)
  expect_identical(as.numeric(disfrazados$n_evaluados), 3000)

  llego <- .lectura_fila(
    .lectura_comparar(p_viejo, p_nuevo), "faltantes_disfrazados", "valor"
  )
  expect_equal(nrow(llego), 1L)
  expect_identical(llego$cambio, "aparecido")
  expect_identical(as.character(llego$severidad),
                   as.character(disfrazados$severidad))
  se_fue <- .lectura_fila(
    .lectura_comparar(p_nuevo, p_viejo), "faltantes_disfrazados", "valor"
  )
  expect_equal(nrow(se_fue), 1L)
  expect_identical(se_fue$cambio, "resuelto")
  expect_identical(as.character(se_fue$severidad), "ok")
})

test_that("un hallazgo sin cuenta de filas que lee la muestra no se afirma contra una muestra", {
  skip_on_cran()
  set.seed(20261127)
  fechas <- format(as.Date("2020-01-01") + sample.int(300L, 3000L, TRUE))
  base <- data.frame(id = seq_len(3000L), fecha_texto = fechas,
                     stringsAsFactors = FALSE)
  caso <- .lectura_fila_que_sale(
    base[seq_len(2000L), , drop = FALSE], base, 1000L,
    function(d, i) {
      d$fecha_texto[i] <- "15/03/2020"
      d
    }
  )
  expect_false(is.null(caso))
  viejo <- .lectura_perfil(caso$viejo, muestra = 1000L)
  nuevo <- .lectura_perfil(caso$nuevo, muestra = 1000L)
  # La premisa: la fila con el otro formato sigue en la tabla nueva y el
  # hallazgo, que no cuenta filas, solo esta en el perfil viejo.
  expect_identical(caso$nuevo$fecha_texto[[caso$fila]], "15/03/2020")
  expect_true(.lectura_tiene(viejo, "formatos_fecha_mixtos", "fecha_texto"))
  expect_false(.lectura_tiene(nuevo, "formatos_fecha_mixtos", "fecha_texto"))
  unidad <- viejo$hallazgos$unidad_conteo[
    viejo$hallazgos$tipo_hallazgo == "formatos_fecha_mixtos"
  ]
  expect_false(any(as.character(unidad) %in% "fila"))

  se_fue <- .lectura_fila(
    .lectura_comparar(viejo, nuevo), "formatos_fecha_mixtos", "fecha_texto"
  )
  expect_equal(nrow(se_fue), 1L)
  expect_identical(se_fue$cambio, "no_comparable")
  # Las dos muestras no detectaron los mismos formatos: la fila lo dice.
  expect_match(se_fue$descripcion, "formatos de fecha", fixed = TRUE)
  # Contra la tabla nueva leida entera, que trae la fila, el hallazgo
  # persiste. Leida entera sin esa fila, las dos lecturas no detectaron los
  # mismos formatos y la que trae el hallazgo es una muestra: tampoco se
  # afirma que se resolvio, aunque la lectura nueva cubra su tabla.
  entero <- .lectura_perfil(caso$nuevo, muestra = 3000L)
  expect_true(.lectura_tiene(entero, "formatos_fecha_mixtos", "fecha_texto"))
  expect_equal(nrow(.lectura_fila(
    .lectura_comparar(viejo, entero), "formatos_fecha_mixtos", "fecha_texto"
  )), 0L)
  sin_fila <- .lectura_perfil(caso$nuevo[-caso$fila, , drop = FALSE],
                              muestra = 3000L)
  contra_entera <- .lectura_fila(
    .lectura_comparar(viejo, sin_fila), "formatos_fecha_mixtos", "fecha_texto"
  )
  expect_equal(nrow(contra_entera), 1L)
  expect_identical(contra_entera$cambio, "no_comparable")
  expect_match(contra_entera$descripcion, "la lectura anterior ley",
               fixed = TRUE)
  expect_match(contra_entera$descripcion, "1000 de las 2000 filas",
               fixed = TRUE)
})

test_that("un hallazgo sin cuenta de filas que lee la columna entera se afirma", {
  skip_on_cran()
  # Una tabla que crece de 2.000 a 3.000 filas con `muestra = 1000`: las dos
  # lecturas muestrean. `columnas_duplicadas` y `mayusculas_inconsistentes` no
  # cuentan filas y se calculan sobre la columna entera.
  set.seed(20261128)
  base <- data.frame(
    id = seq_len(3000L), monto = round(runif(3000L, 0, 100), 2),
    ciudad = sample(c("Montevideo", "Salto", "Rivera"), 3000L, TRUE),
    stringsAsFactors = FALSE
  )
  viejo <- base[seq_len(2000L), , drop = FALSE]
  viejo$copia <- rev(viejo$monto)
  nuevo <- base
  nuevo$copia <- nuevo$monto
  nuevo$ciudad[2750L] <- "SALTO"
  p_viejo <- .lectura_perfil(viejo, muestra = 1000L)
  p_nuevo <- .lectura_perfil(nuevo, muestra = 1000L)
  expect_identical(as.numeric(p_viejo$meta$muestra_efectiva), 1000)
  expect_identical(as.numeric(p_nuevo$meta$muestra_efectiva), 1000)
  for (caso in list(c("columnas_duplicadas", "monto"),
                    c("mayusculas_inconsistentes", "ciudad"))) {
    expect_false(.lectura_tiene(p_viejo, caso[[1L]], caso[[2L]]))
    expect_true(.lectura_tiene(p_nuevo, caso[[1L]], caso[[2L]]))
    unidad <- p_nuevo$hallazgos$unidad_conteo[
      p_nuevo$hallazgos$tipo_hallazgo == caso[[1L]]
    ]
    expect_false(any(as.character(unidad) %in% "fila"))
    llego <- .lectura_fila(
      .lectura_comparar(p_viejo, p_nuevo), caso[[1L]], caso[[2L]]
    )
    expect_equal(nrow(llego), 1L)
    expect_identical(llego$cambio, "aparecido")
    se_fue <- .lectura_fila(
      .lectura_comparar(p_nuevo, p_viejo), caso[[1L]], caso[[2L]]
    )
    expect_equal(nrow(se_fue), 1L)
    expect_identical(se_fue$cambio, "resuelto")
  }
})

test_that("el estado de cada formato de fecha tambien es compuerta", {
  skip_on_cran()
  # Fechas con barra: el 15 % con anio de dos cifras, el resto con cuatro y
  # ambiguas -dia/mes o mes/dia- y seis inequivocas. La muestra que no ve
  # ninguna inequivoca deja los formatos de cuatro cifras en `candidato`; la
  # que las ve los confirma, y las fechas solo se leen con los confirmados. El
  # tipo inferido, su estado y los formatos detectados son los mismos.
  armar <- function(semilla) {
    set.seed(semilla)
    x <- sample(c("05/06/20", "01/02/2020", "03/04/2020"), 1000L,
                replace = TRUE, prob = c(0.15, 0.45, 0.40))
    inequivocas <- sample.int(1000L, 6L)
    x[inequivocas] <- rep(c("13/01/2020", "01/13/2020"), each = 3L)
    list(
      d = data.frame(id = seq_len(1000L), fecha = x, stringsAsFactors = FALSE),
      inequivocas = inequivocas
    )
  }
  tabla <- NULL
  for (semilla in 1:40) {
    a <- armar(semilla)
    if (!any(a$inequivocas %in% .lectura_indices(a$d, 100L)) &&
        all(a$inequivocas[c(1L, 4L)] %in% .lectura_indices(a$d, 800L))) {
      tabla <- a$d
      break
    }
  }
  expect_false(is.null(tabla))
  chica <- .lectura_perfil(tabla, muestra = 100L)
  grande <- .lectura_perfil(tabla, muestra = 800L)
  estado <- function(p, formato) {
    f <- as.data.frame(p$formatos_fecha[[2L]])
    as.character(f$estado[match(formato, as.character(f$formato))])
  }
  de_la_columna <- function(p, campo) as.character(p$columnas[[campo]][[2L]])
  # La premisa: lo que la compuerta ya miraba no distingue a los dos perfiles.
  expect_setequal(as.character(chica$formatos_fecha[[2L]]$formato),
                  as.character(grande$formatos_fecha[[2L]]$formato))
  for (campo in c("tipo_inferido", "estado_tipo_inferido")) {
    expect_identical(de_la_columna(chica, campo), de_la_columna(grande, campo))
  }
  expect_identical(estado(chica, "%d/%m/%Y"), "candidato")
  expect_identical(estado(grande, "%d/%m/%Y"), "confirmado")
  # La tabla es la misma: leida entera, nada cambio en la columna.
  entera <- as.data.frame(.lectura_comparar(.lectura_perfil(tabla),
                                            .lectura_perfil(tabla)))
  expect_false(any(entera$columna %in% "fecha"))
  for (r in list(.lectura_comparar(chica, grande),
                 .lectura_comparar(grande, chica))) {
    r <- as.data.frame(r)
    cifras <- r[r$columna %in% "fecha" &
                  r$aspecto %in% c("rango", "alcance_resumen"), , drop = FALSE]
    expect_setequal(cifras$aspecto, c("rango", "alcance_resumen"))
    expect_true(all(cifras$cambio == "no_comparable"))
    expect_match(cifras$descripcion, "formatos de fecha y su estado",
                 fixed = TRUE, all = TRUE)
    # Las dos cifras se calculan sobre la columna entera, y la fila lo dice:
    # lo que no es lo mismo es la compuerta.
    expect_true(all(cifras$universo_anterior == "tabla_completa"))
    expect_true(all(cifras$universo_actual == "tabla_completa"))
  }
})

test_that("una columna de texto con otra clase infiere su tipo sobre la muestra", {
  skip_on_cran()
  # `noquote()` es un texto con clase encima, como `glue`: el perfil publica la
  # clase como tipo declarado, y el tipo se infiere igual sobre la muestra.
  armar <- function(semilla) {
    set.seed(semilla)
    x <- format(as.Date("2020-01-01") + sample.int(300L, 1000L, TRUE))
    relleno <- sort(sample.int(1000L, 195L))
    x[relleno] <- "ZZ"
    x[setdiff(seq_len(1000L), relleno)[seq(7L, 700L, length.out = 5L)]] <-
      "0000-00-00"
    d <- data.frame(id = seq_len(1000L), stringsAsFactors = FALSE)
    d$fecha <- noquote(x)
    d
  }
  inferido <- function(p) as.character(p$columnas$tipo_inferido[[2L]])
  par <- NULL
  for (semilla in 1:20) {
    d <- armar(semilla)
    for (k in list(c(100L, 300L), c(160L, 500L), c(200L, 400L), c(120L, 250L))) {
      a <- .lectura_perfil(d, muestra = k[[1L]])
      b <- .lectura_perfil(d, muestra = k[[2L]])
      de_fecha <- c(inferido(a), inferido(b)) == "fecha"
      if (sum(de_fecha) == 1L) {
        par <- list(d = d, fecha = if (de_fecha[[1L]]) a else b,
                    texto = if (de_fecha[[1L]]) b else a)
        break
      }
    }
    if (!is.null(par)) break
  }
  expect_false(is.null(par))
  # La premisa: el tipo declarado es la clase, no `texto`, y la tabla entera
  # tiene los centinelas que solo ve el perfil que infirio `fecha`.
  expect_identical(as.character(par$fecha$columnas$tipo_declarado[[2L]]),
                   "noquote")
  expect_true(.lectura_tiene(.lectura_perfil(par$d), "faltantes_disfrazados",
                             "fecha"))
  expect_true(.lectura_tiene(par$fecha, "faltantes_disfrazados", "fecha"))
  expect_false(.lectura_tiene(par$texto, "faltantes_disfrazados", "fecha"))
  for (r in list(.lectura_comparar(par$fecha, par$texto),
                 .lectura_comparar(par$texto, par$fecha))) {
    r <- as.data.frame(r)
    de_la_columna <- r[r$columna %in% "fecha", , drop = FALSE]
    tipo <- de_la_columna[de_la_columna$aspecto == "tipo_inferido", ,
                          drop = FALSE]
    expect_identical(tipo$cambio, "no_comparable")
    expect_identical(
      .lectura_fila(r, "faltantes_disfrazados", "fecha")$cambio, "no_comparable"
    )
    cifras <- de_la_columna[de_la_columna$aspecto %in%
                              c("faltantes", "rango", "alcance_resumen"), ,
                            drop = FALSE]
    expect_gt(nrow(cifras), 0L)
    expect_true(all(cifras$cambio == "no_comparable"))
    expect_false(any(de_la_columna$cambio %in%
                       c("resuelto", "aparecido", "modificado")))
  }
})

test_that("quien lee un perfil pregunta por el criterio con que perfilar() infiere", {
  skip_on_cran()
  # Una construccion por cada manera de guardar una columna. Para cada una, lo
  # que el comparador lee del perfil tiene que ser lo que `perfilar()` decidio
  # con el vector en la mano.
  n <- 400L
  set.seed(20261201)
  fechas <- format(as.Date("2020-01-01") + sample.int(300L, n, TRUE))
  libre <- paste("nota", sample(letters, n, TRUE), sample(letters, n, TRUE))
  columnas <- list(
    texto_libre = libre,
    texto_numeros = as.character(sample.int(9000L, n, TRUE)),
    texto_fechas = fechas,
    texto_sin_valores = rep(NA_character_, n),
    factor = factor(sample(c("a", "b", "c"), n, TRUE)),
    factor_ordenado = factor(sample(c("a", "b", "c"), n, TRUE), ordered = TRUE),
    texto_con_clase_de_base = noquote(fechas),
    texto_con_clase_propia = structure(libre, class = c("rotulo", "character")),
    factor_con_clase_propia = structure(
      factor(sample(c("a", "b"), n, TRUE)), class = c("rotulo", "factor")
    ),
    entero = sample.int(100L, n, TRUE),
    doble = runif(n),
    logico = sample(c(TRUE, FALSE), n, TRUE),
    logico_sin_valores = rep(NA, n),
    fecha = as.Date("2020-01-01") + sample.int(300L, n, TRUE),
    fecha_hora = as.POSIXct("2020-01-01", tz = "UTC") + sample.int(1e6L, n, TRUE),
    duracion = as.difftime(runif(n, 1, 90), units = "mins"),
    doble_con_clase_propia = structure(runif(n), class = c("medida", "numeric"))
  )
  d <- data.frame(id = seq_len(n))
  for (nombre in names(columnas)) d[[nombre]] <- columnas[[nombre]]
  d$texto_como_esta <- I(libre)
  d$lista <- I(lapply(seq_len(n), function(i) fechas[[i]]))
  p <- .lectura_perfil(d, muestra = 50L)
  expect_identical(as.numeric(p$meta$muestra_efectiva), 50)
  leido <- vapply(seq_len(nrow(p$columnas)), function(i) {
    lupa:::.fila_infirio_tipo_de_los_valores(
      p$columnas$tipo_declarado[[i]], p$columnas$tipo_inferido[[i]]
    )
  }, logical(1L))
  names(leido) <- as.character(p$columnas$columna)
  decidido <- vapply(names(leido), function(nombre) {
    lupa:::.tipo_se_infiere_de_los_valores(d[[nombre]])
  }, logical(1L))
  expect_identical(leido, decidido)
  # Las dos respuestas aparecen, y la clase no engania en ninguno de los dos
  # sentidos.
  expect_true(all(leido[c("texto_libre", "texto_con_clase_de_base",
                          "texto_con_clase_propia", "factor_con_clase_propia",
                          "texto_como_esta")]))
  expect_false(any(leido[c("entero", "fecha", "duracion",
                           "doble_con_clase_propia", "lista")]))
  # Sin alguno de los dos datos no se sabe, y la respuesta es la que frena.
  expect_true(lupa:::.fila_infirio_tipo_de_los_valores(NA, "doble"))
  expect_true(lupa:::.fila_infirio_tipo_de_los_valores("doble", NULL))
})

test_that("la severidad de un hallazgo que esta en los dos perfiles no se afirma con otra compuerta", {
  skip_on_cran()
  # El 31 % de `NA` y el 10 % de `0000-00-00`. Leida como texto, la columna
  # tiene 31 % de faltantes (`sospechoso`); leida como fecha, el centinela suma
  # y son 41 % (`error`). Es la misma tabla.
  armar <- function(semilla, validas) {
    set.seed(semilla)
    x <- rep("ZZ", 1000L)
    con_na <- unique(round(seq(1L, 1000L, length.out = 310L)))
    x[con_na] <- NA_character_
    resto <- setdiff(seq_len(1000L), con_na)
    es_fecha <- runif(length(resto)) < validas
    x[resto[es_fecha]] <- format(
      as.Date("2020-01-01") + sample.int(300L, sum(es_fecha), TRUE)
    )
    relleno <- resto[!es_fecha]
    if (length(relleno) < 100L) return(NULL)
    x[relleno[seq_len(100L)]] <- "0000-00-00"
    data.frame(id = seq_len(1000L), valor = x, stringsAsFactors = FALSE)
  }
  inferido <- function(d, k) {
    as.character(inferir_tipo(d$valor[.lectura_indices(d, k)], muestra = Inf)$tipo)
  }
  tabla <- NULL
  for (validas in c(0.80, 0.805, 0.81, 0.815, 0.82)) {
    for (semilla in 1:30) {
      d <- armar(semilla, validas)
      if (!is.null(d) && inferido(d, 100L) == "texto" &&
          inferido(d, 800L) == "fecha" && inferido(d, 1000L) == "fecha") {
        tabla <- d
        break
      }
    }
    if (!is.null(tabla)) break
  }
  expect_false(is.null(tabla))
  texto <- .lectura_perfil(tabla, muestra = 100L)
  fecha <- .lectura_perfil(tabla, muestra = 800L)
  severidad <- function(p) {
    h <- p$hallazgos
    as.character(h$severidad[as.character(h$tipo_hallazgo) == "faltantes" &
                               as.character(h$columna) %in% "valor"])
  }
  # La premisa: el hallazgo esta en los dos perfiles con otra severidad, y la
  # tabla leida entera no cambio.
  expect_identical(severidad(texto), "sospechoso")
  expect_identical(severidad(fecha), "error")
  entera <- .lectura_perfil(tabla)
  expect_identical(severidad(entera), "error")
  expect_equal(nrow(as.data.frame(.lectura_comparar(entera, entera))), 0L)
  fila <- function(a, b) {
    r <- as.data.frame(.lectura_comparar(a, b))
    expect_false(any(r$columna %in% "valor" &
                       r$cambio %in% c("agravado", "atenuado")))
    r[r$aspecto == "severidad_hallazgo" & r$columna %in% "valor", , drop = FALSE]
  }
  empeora <- fila(texto, fecha)
  expect_equal(nrow(empeora), 1L)
  expect_identical(empeora$cambio, "no_comparable")
  expect_identical(c(empeora$valor_anterior, empeora$valor_actual),
                   c("sospechoso", "error"))
  # La severidad es la del hallazgo en la entrega nueva: lo que no se afirma
  # es que haya cambiado.
  expect_identical(as.character(empeora$severidad), "error")
  expect_identical(empeora$evidencia, "faltantes")
  expect_identical(c(empeora$universo_anterior, empeora$universo_actual),
                   c("tabla_completa", "tabla_completa"))
  expect_match(empeora$descripcion, "no se afirma", fixed = TRUE)
  mejora <- fila(fecha, texto)
  expect_equal(nrow(mejora), 1L)
  expect_identical(mejora$cambio, "no_comparable")
  expect_identical(c(mejora$valor_anterior, mejora$valor_actual),
                   c("error", "sospechoso"))
  expect_identical(as.character(mejora$severidad), "sospechoso")
})

test_that("con otra compuerta la cuenta de un hallazgo que sigue no se afirma, salvo que no dependa de ella", {
  skip_on_cran()
  set.seed(20261128)
  tabla <- function(n) data.frame(
    id = seq_len(n), valor = runif(n, 0, 100),
    nota = sprintf("nota %04d", sample.int(9000L, n, TRUE)),
    stringsAsFactors = FALSE
  )
  viejo <- tabla(900L)
  nuevo <- tabla(1100L)
  # Tres hallazgos que siguen y pasan del 5 % al 40 % de las filas: un valor
  # fuera de dominio y, en el texto, una entidad HTML y un corte.
  viejo$valor[seq_len(45L)] <- 500
  nuevo$valor[seq(1L, 1100L, length.out = 440L)] <- 500
  viejo$nota[seq_len(45L)] <- paste0(viejo$nota[seq_len(45L)], " &amp; cia")
  con_entidad <- round(seq(1L, 1100L, length.out = 440L))
  nuevo$nota[con_entidad] <- paste0(nuevo$nota[con_entidad], " &amp; cia")
  p_viejo <- .lectura_perfil(viejo, muestra = 1000L, dominios = .lectura_dominio)
  p_nuevo <- .lectura_perfil(nuevo, muestra = 1000L, dominios = .lectura_dominio)
  cuentas <- function(r) {
    r <- as.data.frame(r)
    r <- r[r$aspecto == "conteo_hallazgo", , drop = FALSE]
    rownames(r) <- sub(":.*$", "", r$evidencia)
    r
  }
  como_sale <- cuentas(.lectura_comparar(p_viejo, p_nuevo))
  tipos <- c("valor_fuera_dominio", "entidades_html", "texto_truncado")
  expect_setequal(rownames(como_sale), tipos)
  expect_true(all(como_sale$cambio == "agravado"))
  # La misma comparacion si la compuerta de las dos columnas no fuera la misma.
  otra_compuerta <- cuentas(testthat::with_mocked_bindings(
    .lectura_comparar(p_viejo, p_nuevo),
    .compuertas_deriva = function(...) {
      list(de_muestra = c("valor", "nota"), distinta = c("valor", "nota"))
    }
  ))
  expect_setequal(rownames(otra_compuerta), tipos)
  # El diagnostico que se mide igual con cualquier compuerta: la misma fila.
  expect_true("entidades_html" %in% lupa:::.TIPOS_HALLAZGO_SIN_COMPUERTA_DERIVA)
  expect_identical(otra_compuerta["entidades_html", ],
                   como_sale["entidades_html", ])
  # Los que la compuerta condiciona: sin afirmar, con sus dos valores y su
  # severidad.
  for (tipo in c("valor_fuera_dominio", "texto_truncado")) {
    frenada <- otra_compuerta[tipo, ]
    afirmada <- como_sale[tipo, ]
    expect_identical(frenada$cambio, "no_comparable")
    for (campo in c("severidad", "valor_anterior", "valor_actual", "delta",
                    "evidencia", "universo_anterior", "universo_actual")) {
      expect_identical(frenada[[campo]], afirmada[[campo]])
    }
    expect_match(frenada$descripcion, "no se afirma que cambi", fixed = TRUE)
  }
})

test_that("en una marca sin huella la fila sin afirmar dice de donde sale su severidad", {
  skip_on_cran()
  # Una columna que figura como marca de `aplicar()` en un registro sin huella
  # se compara como cualquier columna, y la fila dice de donde sale su
  # severidad. La del hallazgo que solo trae el perfil nuevo y no se afirma es
  # la que le dio `perfilar()`; la del que solo trae el anterior, la pone la
  # comparacion.
  datos <- function(repetidas) {
    set.seed(11)
    n <- 300L
    x <- rnorm(n)
    x[sample(n, 50L)] <- NA
    d <- data.frame(id = c(1:298, 5L, 7L), x = x,
                    g = sample(letters[1:4], n, TRUE),
                    stringsAsFactors = FALSE)
    rbind(d, d[seq_len(repetidas), ])
  }
  limpiar <- function(d0) {
    plan <- suppressWarnings(suppressMessages(
      planificar_limpieza(.lectura_perfil(d0), d0)
    ))
    plan$aplicar <- as.logical(plan$recomendada)
    d <- suppressWarnings(suppressMessages(aplicar(plan, d0)))$datos
    # El registro como lo deja una version que no guardaba la huella.
    attr(d, "marcas_limpieza") <- attr(d, "marcas_limpieza")[
      , c("marca", "columna"), drop = FALSE
    ]
    d
  }
  # Con cuatro filas repetidas hay cuatro grupos; con sesenta, sesenta: solo
  # la segunda tabla se sale del dominio declarado para la marca.
  dominio <- list(.grupo_duplicado = list(minimo = 0, maximo = 10))
  pocos <- .lectura_perfil(limpiar(datos(4L)), muestra = 100L,
                           dominios = dominio)
  muchos <- .lectura_perfil(limpiar(datos(60L)), muestra = 100L,
                            dominios = dominio)
  # La premisa: la marca no trae huella, las dos lecturas son muestras y el
  # hallazgo esta solo en un perfil, con la severidad que le dio `perfilar()`.
  estados <- muchos$general$marcas_limpieza
  expect_identical(
    as.character(estados$estado[estados$marca == ".grupo_duplicado"]),
    "sin_huella"
  )
  expect_lt(as.numeric(pocos$meta$muestra_efectiva),
            as.numeric(pocos$meta$filas_totales))
  expect_false(.lectura_tiene(pocos, "valor_fuera_dominio", ".grupo_duplicado"))
  publicada <- as.character(muchos$hallazgos$severidad[
    as.character(muchos$hallazgos$tipo_hallazgo) == "valor_fuera_dominio" &
      as.character(muchos$hallazgos$columna) %in% ".grupo_duplicado"
  ])
  expect_identical(publicada, "error")
  del_perfil <- "el hallazgo se compara como lo public"
  de_la_comparacion <- "no una que publique"
  llega <- .lectura_fila(.lectura_comparar(pocos, muchos),
                         "valor_fuera_dominio", ".grupo_duplicado")
  expect_identical(llega$cambio, "no_comparable")
  expect_identical(as.character(llega$severidad), publicada)
  expect_match(llega$descripcion, "registro sin huella", fixed = TRUE)
  expect_match(llega$descripcion, del_perfil, fixed = TRUE)
  expect_false(grepl(de_la_comparacion, llega$descripcion, fixed = TRUE))
  se_va <- .lectura_fila(.lectura_comparar(muchos, pocos),
                         "valor_fuera_dominio", ".grupo_duplicado")
  expect_identical(se_va$cambio, "no_comparable")
  expect_identical(as.character(se_va$severidad), "sospechoso")
  expect_match(se_va$descripcion, "registro sin huella", fixed = TRUE)
  expect_match(se_va$descripcion, de_la_comparacion, fixed = TRUE)
  expect_false(grepl(del_perfil, se_va$descripcion, fixed = TRUE))
})

test_that("con otra compuerta, lo que trae una muestra no se afirma aunque la otra lectura cubra su tabla", {
  skip_on_cran()
  # Una columna de texto con el 79 % de numeros: la tabla entera infiere
  # `texto`, y una muestra que trae mas de 80 numeros de cada 100 infiere
  # `doble` y publica `tipo_declarado_distinto`, que la tabla entera no tiene.
  tabla <- function(semilla, con_espacios) {
    set.seed(semilla)
    x <- sample(c("N/D", "s/d", "sin dato"), 1000L, TRUE)
    numeros <- sample.int(1000L, 790L)
    x[numeros] <- sprintf("%.1f", runif(790L, 10, 60))
    if (con_espacios) {
      con <- numeros[seq_len(60L)]
      x[con] <- paste0(x[con], " ")
    }
    data.frame(id = seq_len(1000L), m = x, stringsAsFactors = FALSE)
  }
  inferido <- function(p) as.character(p$columnas$tipo_inferido[[2L]])
  nueva <- NULL
  for (semilla in 1:60) {
    d <- tabla(semilla, TRUE)
    leidas <- d$m[.lectura_indices(d, 100L)]
    if (sum(grepl("^[0-9]+[.][0-9] ?$", leidas)) < 81L) next
    muestra <- .lectura_perfil(d, muestra = 100L)
    if (identical(inferido(muestra), "doble")) {
      nueva <- list(d = d, muestra = muestra)
      break
    }
  }
  expect_false(is.null(nueva))
  vieja <- .lectura_perfil(tabla(1L, FALSE))
  entera <- .lectura_perfil(nueva$d)
  # La premisa: las dos tablas enteras infieren `texto` y ninguna trae el
  # hallazgo; lo trae solo la muestra, y la tabla nueva si trae los espacios.
  expect_identical(c(inferido(vieja), inferido(entera)), c("texto", "texto"))
  expect_true(.lectura_tiene(nueva$muestra, "tipo_declarado_distinto", "m"))
  expect_false(.lectura_tiene(entera, "tipo_declarado_distinto", "m"))
  expect_false(.lectura_tiene(vieja, "tipo_declarado_distinto", "m"))
  expect_true(.lectura_tiene(entera, "espacios_sobrantes", "m"))
  expect_false(.lectura_tiene(vieja, "espacios_sobrantes", "m"))
  verdad <- .lectura_comparar(vieja, entera)
  expect_equal(nrow(.lectura_fila(verdad, "tipo_declarado_distinto", "m")), 0L)

  # La lectura anterior cubre su tabla y la nueva es la muestra.
  llega <- .lectura_comparar(vieja, nueva$muestra)
  fila <- .lectura_fila(llega, "tipo_declarado_distinto", "m")
  expect_equal(nrow(fila), 1L)
  expect_identical(fila$cambio, "no_comparable")
  expect_match(fila$descripcion, "la lectura nueva ley", fixed = TRUE)
  expect_match(fila$descripcion, "100 de las 1000 filas", fixed = TRUE)
  expect_match(fila$descripcion, "puede no estar en su tabla entera",
               fixed = TRUE)
  # Lo que se mide igual con cualquier compuerta se afirma, y es verdad.
  expect_identical(.lectura_fila(llega, "espacios_sobrantes", "m")$cambio,
                   "aparecido")
  # El espejo: la muestra es la lectura anterior.
  se_va <- .lectura_comparar(nueva$muestra, vieja)
  fila <- .lectura_fila(se_va, "tipo_declarado_distinto", "m")
  expect_equal(nrow(fila), 1L)
  expect_identical(fila$cambio, "no_comparable")
  expect_identical(as.character(fila$severidad), "sospechoso")
  expect_match(fila$descripcion, "la lectura anterior ley", fixed = TRUE)
  expect_identical(.lectura_fila(se_va, "espacios_sobrantes", "m")$cambio,
                   "resuelto")
  # Ningun hallazgo de la columna que la compuerta condiciona sale afirmado.
  for (r in list(llega, se_va)) {
    r <- as.data.frame(r)
    afirmados <- r[r$aspecto == "hallazgo" & r$columna %in% "m" &
                     r$cambio %in% c("resuelto", "aparecido"), , drop = FALSE]
    tipos <- c(afirmados$valor_anterior, afirmados$valor_actual)
    expect_true(all(tipos[!is.na(tipos)] %in%
                      lupa:::.TIPOS_HALLAZGO_SIN_COMPUERTA_DERIVA))
  }
})

test_that("un formato que desaparece de toda la columna sigue siendo un error aunque no se afirme", {
  skip_on_cran()
  # La tabla vieja trae un formato en todas sus filas y la nueva, otro. Las
  # dos se leen de a 1.000 de 3.000: no se puede afirmar que el formato viejo
  # desaparecio, pero la fila no baja de `error`.
  set.seed(20261201)
  numeros <- sample.int(9000L, 3000L, TRUE)
  vieja <- data.frame(id = seq_len(3000L), codigo = sprintf("AB-%04d", numeros),
                      stringsAsFactors = FALSE)
  nueva <- data.frame(id = seq_len(3000L), codigo = sprintf("%04d/zz", numeros),
                      stringsAsFactors = FALSE)
  p_vieja <- .lectura_perfil(vieja, muestra = 1000L)
  p_nueva <- .lectura_perfil(nueva, muestra = 1000L)
  expect_identical(as.numeric(p_nueva$meta$muestra_efectiva), 1000)
  expect_identical(as.numeric(p_nueva$meta$filas_totales), 3000)
  patrones <- function(x) {
    x <- as.data.frame(x)
    x[x$aspecto == "patron" & x$columna %in% "codigo", , drop = FALSE]
  }
  como_main <- patrones(testthat::with_mocked_bindings(
    .lectura_comparar(p_vieja, p_nueva),
    .lectura_memoria_deriva = function(lado) NULL
  ))
  # La premisa: sin la regla, el formato viejo sale `desaparecido / error`.
  se_fue <- como_main[is.na(como_main$valor_actual), , drop = FALSE]
  expect_equal(nrow(se_fue), 1L)
  expect_identical(se_fue$cambio, "desaparecido")
  expect_identical(as.character(se_fue$severidad), "error")
  r <- patrones(.lectura_comparar(p_vieja, p_nueva))
  expect_equal(nrow(r), nrow(como_main))
  expect_true(all(r$cambio == "no_comparable"))
  # Cada fila conserva sus dos valores y la severidad de la fila afirmada.
  for (campo in c("valor_anterior", "valor_actual", "severidad", "delta")) {
    expect_identical(as.character(r[[campo]]), as.character(como_main[[campo]]))
  }
  expect_identical(
    as.character(r$severidad[is.na(r$valor_actual)]), "error"
  )
})
