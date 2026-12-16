# Cada chequeo que corta su insumo por un tope lo dice en la cobertura, con el
# tope como `dependencia`: es lo que `comparar_perfiles()` lee para no afirmar
# lo que no se recorrio entero (`.politicas_cortes_deriva()`). Abajo, la tabla
# de chequeos y topes: la prueba corre un caso que corta por cada uno y exige
# la dependencia, y recorre las fuentes: una fila de cobertura que nombra un
# tope y no esta en la tabla, o que esta como corte y no escribe la
# dependencia, la hace fallar. Los topes internos se bajan con
# `local_mocked_bindings()` para que corten en una tabla chica.
#
# Que hallazgos decide cada corte se prueba en `test-deriva-alcance-corte.R`.

.ct_perfil <- function(d, ...) {
  suppressWarnings(suppressMessages(perfilar(
    d, fecha = as.POSIXct("2026-01-01", tz = "UTC"),
    proteger_datos_personales = FALSE, ...
  )))
}

.ct_dependencias <- function(p, diagnostico) {
  co <- p$cobertura_diagnosticos
  unique(as.character(co$dependencia[as.character(co$diagnostico) == diagnostico]))
}

.ct_palabras <- function(n) {
  vapply(seq_len(n), function(i) paste(sample(letters, 10, TRUE), collapse = ""),
         character(1L))
}

.ct_ausencias <- function() {
  set.seed(3)
  n <- 200L
  d <- data.frame(g = sample(c("a", "b"), n, TRUE), h = sample(c("p", "q", "r"), n, TRUE))
  for (k in 1:6) {
    x <- stats::rnorm(n)
    x[sample(n, 40 + 5 * k)] <- NA
    d[[paste0("x", k)]] <- x
  }
  d$x1[d$g == "a"] <- NA
  d$x2[d$g == "a"] <- NA
  d
}

.ct_casos <- function() {
  set.seed(21)
  texto <- data.frame(t = c(.ct_palabras(298), "zzzzzzzzza", "zzzzzzzzzb"))
  largo <- data.frame(t = c("montevideo", "montevido", .ct_palabras(20)))
  base <- "montevideo"
  variantes <- unique(vapply(1:60, function(i) {
    x <- strsplit(base, "")[[1L]]
    x[sample(2:9, 1L)] <- sample(letters, 1L)
    paste(x, collapse = "")
  }, character(1L)))
  grupo <- data.frame(t = c(rep(base, 50L), variantes, .ct_palabras(10)))
  columnas <- data.frame(a = rep(1:10, 10), b = rep(1:10, 10) * 2,
                         c = rep(letters[1:10], 10), e = rep(1:20, 5), f = rep(1:4, 25))
  numeros <- data.frame(w = 1:30, x = 1:30 + 1, y = 1:30 + 2, z = 1:30 + 3)
  fechas <- data.frame(anio_a = rep(2020L, 10), mes_a = rep(1:5, 2), dia_a = 1:10,
                       anio_b = rep(2021L, 10), mes_b = rep(6:10, 2), dia_b = 11:20)
  ausencias <- .ct_ausencias()
  bajar <- function(nombre, valor) {
    function(d, ...) {
      testthat::local_mocked_bindings(!!!stats::setNames(list(valor), nombre),
                                      .package = "lupa")
      .ct_perfil(d, ...)
    }
  }
  fecha_partida <- get(".detectar_fecha_partida", asNamespace("lupa"))
  list(
    list("proximidad_vocabulario", "max_trabajo_vocabulario",
         function() .ct_perfil(texto, analizar_dependencias = FALSE,
                               max_trabajo_vocabulario = 100)),
    list("proximidad_vocabulario", "texto_largo_no_evaluado",
         function() .ct_perfil(largo, analizar_dependencias = FALSE,
                               max_largo_valor_vocabulario = 5)),
    list("texto_largo_no_evaluado", "max_largo_valor_vocabulario",
         function() .ct_perfil(largo, analizar_dependencias = FALSE,
                               max_largo_valor_vocabulario = 5)),
    list("proximidad_vocabulario", "max_proporcion_grupo_vocabulario",
         function() .ct_perfil(grupo, analizar_dependencias = FALSE,
                               max_proporcion_grupo_vocabulario = 0.05)),
    list("dependencias_funcionales", "max_columnas_dependencias",
         function() .ct_perfil(columnas, max_columnas_dependencias = 2)),
    list("dependencias_funcionales", "max_comparaciones_dependencias",
         function() .ct_perfil(columnas, max_comparaciones_dependencias = 1)),
    list("dependencias_funcionales", "max_trabajo_dependencias",
         function() .ct_perfil(columnas, max_trabajo_dependencias = 150)),
    list("relacion_orden_columnas", "max_columnas_orden",
         function() .ct_perfil(numeros, analizar_dependencias = FALSE,
                               max_columnas_orden = 2)),
    list("relacion_aritmetica_columnas", "max_columnas_aritmetica",
         function() .ct_perfil(numeros, analizar_dependencias = FALSE,
                               max_columnas_aritmetica = 2)),
    list("posible_ausencia_estructural", "max_columnas_ausencia_estructural",
         function() bajar(".max_columnas_ausencia_estructural", 1L)(
           ausencias, analizar_dependencias = FALSE)),
    list("posible_ausencia_estructural", "max_determinantes_ausencia",
         function() bajar(".max_determinantes_ausencia", 1L)(
           ausencias, analizar_dependencias = FALSE)),
    list("faltantes_conjuntos", "max_columnas_conjuntos",
         function() bajar(".max_columnas_conjuntos", 2L)(
           ausencias, analizar_dependencias = FALSE)),
    list("ausencia_dependiente", "max_columnas_dependiente",
         function() bajar(".max_columnas_dependiente", 1L)(
           ausencias, analizar_dependencias = FALSE)),
    list("ausencia_dependiente", "max_determinantes_dependiente",
         function() bajar(".max_determinantes_dependiente", 1L)(
           ausencias, analizar_dependencias = FALSE)),
    list("ausencia_dependiente", "max_pares_interaccion_ausencia",
         function() bajar(".max_pares_interaccion_ausencia", 0L)(
           ausencias, analizar_dependencias = FALSE)),
    list("fecha_partida_columnas", "max_candidatos_fecha_partida",
         function() bajar(".detectar_fecha_partida",
                          function(datos, nombres, max_candidatos = 10000L) {
                            fecha_partida(datos, nombres, max_candidatos = 1L)
                          })(fechas, analizar_dependencias = FALSE))
  )
}

test_that("cada chequeo que corta por un tope nombra el tope en la cobertura", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  for (caso in .ct_casos()) {
    p <- caso[[3L]]()
    dependencias <- .ct_dependencias(p, caso[[1L]])
    expect_true(caso[[2L]] %in% dependencias,
                label = paste0(caso[[1L]], " cortado por ", caso[[2L]], " (",
                               paste(dependencias, collapse = ", "), ")"))
    # Contra si mismo, el mismo corte no prueba que lo que falta no este en lo
    # que quedo afuera. No frenan los que lo prueban: la fila del texto largo,
    # que trae los patrones de lo que saco, y los topes de la ausencia que
    # corrieron lo omitido y no encontraron nada.
    frena <- vapply(lupa:::.politicas_cortes_deriva(p, p), function(politica) {
      identical(politica$argumentos, caso[[2L]])
    }, logical(1L))
    sin_freno <- c(
      "max_largo_valor_vocabulario", "max_columnas_ausencia_estructural",
      "max_determinantes_ausencia", "max_columnas_conjuntos",
      "max_determinantes_dependiente", "max_pares_interaccion_ausencia"
    )
    expect_identical(any(frena), !caso[[2L]] %in% sin_freno,
                     label = paste("frena el mismo corte de", caso[[2L]]))
  }
})

test_that("la geometria recortada por su presupuesto nombra el tope", {
  skip_on_cran()
  skip_if_not_installed("sf")
  anterior <- options(lupa.max_geometrias = 1L)
  on.exit(options(anterior), add = TRUE)
  g <- sf::st_sfc(lapply(1:5, function(i) sf::st_point(c(i, i))), crs = 4326)
  p <- .ct_perfil(data.frame(id = 1:5, geom = I(g)), analizar_dependencias = FALSE)
  expect_true("lupa.max_geometrias" %in% .ct_dependencias(p, "perfil_geometria"))
})

test_that("una fila de cobertura que nombra un tope esta en la tabla y, si corta, lo escribe", {
  skip_on_cran()
  skip_on_covr()
  raiz <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
  skip_if(!file.exists(file.path(raiz, "DESCRIPTION")),
          "las fuentes del paquete no estan a la vista")
  # Lo que cada fila nombra y si es un corte del insumo. Un tope que no corta
  # -una vara que decide sobre lo que ya se miro- no escribe dependencia.
  tabla <- data.frame(
    diagnostico = c(
      "\"proximidad_vocabulario\"", "\"proximidad_vocabulario\"",
      "\"proximidad_vocabulario\"", "\"perfil_geometria\"", "\"perfil_geometria\"",
      "\"texto_largo_no_evaluado\"", "diagnostico",
      "\"relacion_orden_columnas\"", "\"relacion_aritmetica_columnas\""
    ),
    tope = c(
      "max_largo_valor_vocabulario", "max_trabajo_vocabulario",
      "max_asimetria_equifrecuente_vocabulario", "lupa.max_geometrias",
      "lupa.max_vertices", "max_largo_valor_vocabulario",
      "max_largo_valor_vocabulario", "max_columnas_orden", "max_columnas_aritmetica"
    ),
    corta = c(TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE),
    stringsAsFactors = FALSE
  )
  # La firma es la del constructor: con una copia a la que le faltara un
  # argumento, las llamadas que lo usan no casaban y nadie las miraba.
  forma <- lupa:::.nuevo_diagnostico_no_evaluado
  literales <- function(e) {
    if (is.character(e)) return(e)
    if (!is.call(e)) return(character())
    unlist(lapply(as.list(e)[-1L], function(p) if (missing(p)) NULL else literales(p)))
  }
  vistos <- list()
  recorrer <- function(e) {
    if (!is.call(e)) return(invisible(NULL))
    cabeza <- e[[1L]]
    if (is.name(cabeza) && as.character(cabeza) %in%
        c(".nuevo_diagnostico_no_evaluado", "agregar_cobertura")) {
      llamada <- match.call(forma, e)
      texto <- c(literales(llamada$motivo), literales(llamada$como_resolverlo))
      topes <- unique(unlist(regmatches(texto, gregexpr("(lupa\\.)?max_[a-z_]+", texto))))
      for (tope in topes) {
        vistos[[length(vistos) + 1L]] <<- list(
          diagnostico = paste(deparse(llamada$diagnostico), collapse = ""),
          tope = tope, dependencia = !is.null(llamada$dependencia) &&
            !identical(llamada$dependencia, NA_character_)
        )
      }
    }
    for (parte in as.list(e)[-1L]) if (!missing(parte)) recorrer(parte)
    invisible(NULL)
  }
  for (f in list.files(file.path(raiz, "R"), pattern = "[.]R$", full.names = TRUE)) {
    for (e in parse(f, keep.source = FALSE, encoding = "UTF-8")) recorrer(e)
  }
  # Control de la busqueda: ve cada fila de la tabla.
  expect_setequal(
    unique(vapply(vistos, function(x) paste(x$diagnostico, x$tope), character(1L))),
    paste(tabla$diagnostico, tabla$tope)
  )
  for (x in vistos) {
    fila <- tabla[tabla$diagnostico == x$diagnostico & tabla$tope == x$tope, , drop = FALSE]
    expect_identical(nrow(fila), 1L, label = paste(x$diagnostico, x$tope, "en la tabla"))
    if (nrow(fila) == 1L && fila$corta) {
      expect_true(x$dependencia, label = paste(x$diagnostico, "escribe", x$tope))
    }
  }
})

test_that("una dependencia funcional que aparece donde el anterior recorto la busqueda no se afirma", {
  skip_on_cran()
  codigo <- rep(c("MO", "SA", "PA", "RI", "CA"), each = 200L)
  departamento <- unname(c(MO = "Montevideo", SA = "Salto", PA = "Paysandu",
                           RI = "Rivera", CA = "Canelones")[codigo])
  departamento[c(3L, 50L)] <- "Salto"
  set.seed(5)
  d <- data.frame(x1 = stats::rnorm(1000), x2 = stats::rnorm(1000),
                  codigo = codigo, departamento = departamento,
                  stringsAsFactors = FALSE)
  # Las mismas filas: el anterior solo miro las dos primeras columnas.
  a <- .ct_perfil(d, max_columnas_dependencias = 2)
  b <- .ct_perfil(d)
  expect_true(any(b$hallazgos$tipo_hallazgo == "relacion_funcional_columnas"))
  r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
  expect_false(any(r$cambio == "aparecido" &
                     r$valor_actual %in% "relacion_funcional_columnas"))
  expect_true(any(r$aspecto == "configuracion_limites"))
})

test_that("el presupuesto de pares de las dependencias nombra lo que dejo afuera y no frena lo demas", {
  skip_on_cran()
  set.seed(7)
  n <- 1000L
  codigo <- rep(c("MO", "SA", "PA", "RI", "CA"), each = 200L)
  casi <- unname(c(MO = "Montevideo", SA = "Salto", PA = "Paysandu",
                   RI = "Rivera", CA = "Canelones")[codigo])
  casi[c(3L, 50L)] <- "Salto"
  letras <- function(k) sample(letters[seq_len(k)], n, TRUE)
  antes <- data.frame(cod = codigo, dep = sample(casi), u = letras(4L), v = letras(6L),
                      cod2 = codigo, dep2 = sample(casi), stringsAsFactors = FALSE)
  perfil <- function(d, fecha, ...) {
    suppressWarnings(suppressMessages(perfilar(
      d, fecha = as.POSIXct(fecha, tz = "UTC"), proteger_datos_personales = FALSE,
      ausencia_estructural = FALSE, ...
    )))
  }
  cambios <- function(a, b) {
    r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
    r[r$aspecto == "hallazgo", , drop = FALSE]
  }
  # Doce comparaciones alcanzan para los determinantes `cod` y `dep`, y para
  # una parte de `u`.
  a <- perfil(antes, "2026-01-01", max_comparaciones_dependencias = 12)
  co <- a$cobertura_diagnosticos
  fila <- which(co$diagnostico == "dependencias_funcionales")
  expect_identical(as.character(co$columnas[[fila]]), c("u", "v", "cod2", "dep2"))
  # El mismo presupuesto en los dos deja afuera los mismos pares: una relacion
  # nueva entre los comparados se afirma, y una que se va, tambien.
  entre_los_comparados <- antes
  entre_los_comparados$dep <- casi
  b <- perfil(entre_los_comparados, "2026-02-01", max_comparaciones_dependencias = 12)
  expect_true("aparecido" %in% cambios(a, b)$cambio[cambios(a, b)$columna == "cod,dep"])
  b <- perfil(entre_los_comparados, "2026-01-01", max_comparaciones_dependencias = 12)
  a <- perfil(antes, "2026-02-01", max_comparaciones_dependencias = 12)
  expect_identical(cambios(b, a)$cambio[cambios(b, a)$columna == "cod,dep"], "resuelto")
  # Contra la busqueda entera, una relacion entre los que quedaron afuera no;
  # la de `cod`, que se comparo con todas, si.
  a <- perfil(antes, "2026-01-01", max_comparaciones_dependencias = 12)
  entre_los_de_afuera <- antes
  entre_los_de_afuera$dep2 <- casi
  r <- cambios(a, perfil(entre_los_de_afuera, "2026-02-01"))
  comparada <- r$columna == "cod,dep2"
  expect_identical(r$cambio[comparada], "aparecido")
  expect_true(sum(!comparada) > 0L)
  expect_identical(unique(r$cambio[!comparada]), "no_comparable")
  # Dos topes que cortan a la vez se nombran los dos.
  p <- perfil(antes, "2026-01-01", max_columnas_dependencias = 4,
              max_comparaciones_dependencias = 5)
  expect_identical(.ct_dependencias(p, "dependencias_funcionales"),
                   "max_columnas_dependencias, max_comparaciones_dependencias")
})
