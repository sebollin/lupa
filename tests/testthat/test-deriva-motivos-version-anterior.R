# Las versiones anteriores escribian en la cobertura, sin nombrar el tope, tanto
# la fila de una busqueda que no llego al final como la que explica por que un
# diagnostico no aplicaba. La primera frena lo que pudo esconder; la segunda, nada.
# Los motivos son los que escribieron la 0.1.0, la 0.1.1, la 0.1.2 y la version de
# desarrollo siguiente al correr cada tope y cada nota: ya no cambian.

.mv_cortan <- list(
  c("ausencia_dependiente", paste0(
    "No se busc\u00f3 dependencia de la ausencia en 1 columna: el ",
    "examen es de a pares y se detiene en 40 para acotar el costo."
  )),
  c("ausencia_dependiente", paste0(
    "Se examinaron 40 columnas como posibles determinantes de la ",
    "ausencia y el resto no se prob\u00f3."
  )),
  c("ausencia_dependiente", paste0(
    "Se examinaron 120 parejas de determinantes y se omitieron 660 de ",
    "las 780 parejas posibles para acotar el costo; el orden prioriza ",
    "las grillas con menos combinaciones."
  )),
  c("dependencias_funcionales", paste0(
    "La b\u00fasqueda de dependencias se limit\u00f3 a las primeras 3 ",
    "columnas analizables por posici\u00f3n: analiz\u00f3 3 y ",
    "dej\u00f3 4 fuera del diagn\u00f3stico."
  )),
  c("dependencias_funcionales", paste0(
    "El presupuesto de trabajo se agot\u00f3: se compararon 5 de 42 ",
    "pares determinante-dependiente y 1500 de 12600 unidades fila-par; ",
    "quedaron 37 pares y 11100 unidades sin comparar."
  )),
  c("dependencias_funcionales", paste0(
    "1 dependencia publicada conserva el cumplimiento de la muestra de ",
    "1000 filas: el presupuesto de trabajo no alcanz\u00f3 para ",
    "recalcularlas sobre las 20000 filas de la tabla."
  )),
  c("dependencias_funcionales", paste0(
    "No se buscaron dependencias en 1 columna cuyo tipo no se puede ",
    "agrupar -lista, matriz o vector de bytes-: l. La b\u00fasqueda de ",
    "dependencias se limit\u00f3 a las primeras 3 columnas analizables ",
    "por posici\u00f3n: analiz\u00f3 3 y dej\u00f3 5 fuera del ",
    "diagn\u00f3stico."
  )),
  c("faltantes_conjuntos", paste0(
    "No se buscaron faltantes conjuntos en 5 columnas: la tabla de ",
    "patrones se detiene en 40 para acotar el costo, y pueden ",
    "compartir el patr\u00f3n de las examinadas."
  )),
  c("fecha_partida_columnas", paste0(
    "La b\u00fasqueda de fechas partidas compar\u00f3 10000 de 12167 ",
    "combinaciones de columnas; quedaron 2167 sin comparar por el ",
    "presupuesto de 10000."
  )),
  c("perfil_geometria", paste0(
    "El presupuesto geometrico recorto el analisis por geometria: se ",
    "evaluaron 5 de 20 geometrias, con 25 vertices."
  )),
  c("perfil_geometria", paste0(
    "El presupuesto geom\u00e9trico recort\u00f3 el an\u00e1lisis por ",
    "geometr\u00eda: se evaluaron 5 de 20 geometr\u00edas, con 25 ",
    "v\u00e9rtices."
  )),
  c("perfil_geometria", paste0(
    "La conversion a geometria se limito a 5 de 20 valores; se sube ",
    "con options(lupa.max_geometrias=)."
  )),
  c("perfil_geometria", paste0(
    "La conversi\u00f3n a geometr\u00eda se limit\u00f3 a 5 de 20 ",
    "valores; se sube con options(lupa.max_geometrias=)."
  )),
  c("posible_ausencia_estructural", paste0(
    "No se busc\u00f3 ausencia estructural en 5 columnas: el examen ",
    "compara columnas de a pares y se detiene en 40 para que el costo ",
    "no crezca al cuadrado."
  )),
  c("posible_ausencia_estructural", paste0(
    "Se examinaron 30 columnas como posibles determinantes de la ",
    "ausencia y el resto no se prob\u00f3: el examen es de a pares y ",
    "el tope acota el costo."
  )),
  c("proximidad_vocabulario", paste0(
    "El vocabulario excede el alcance de comparacion: se evaluaron 400 ",
    "de 400 valores distintos, que son 400 formas normalizadas"
  )),
  c("proximidad_vocabulario", paste0(
    "El vocabulario excede el alcance de comparaci\u00f3n: se ",
    "evaluaron 400 de 400 valores distintos, que son 400 formas ",
    "normalizadas"
  )),
  c("proximidad_vocabulario", paste0(
    "El grupo candidato mayor abarca 0.875 del vocabulario y el ",
    "diagn\u00f3stico no aplica."
  )),
  c("relacion_aritmetica_columnas", paste0(
    "La b\u00fasqueda aritm\u00e9tica se limit\u00f3 a las primeras 3 ",
    "columnas num\u00e9ricas: analiz\u00f3 3 de 105 identidades ",
    "aditivas y 3 de 21 pares proporcionales."
  )),
  c("relacion_orden_columnas", paste0(
    "La busqueda de relaciones de orden se limito a las primeras 3 ",
    "columnas comparables; las columnas restantes no se evaluaron."
  )),
  c("relacion_orden_columnas", paste0(
    "La b\u00fasqueda de relaciones de orden se limit\u00f3 a las ",
    "primeras 3 columnas comparables; las columnas restantes no se ",
    "evaluaron."
  ))
)

.mv_notas <- list(
  c("ausencia_dependiente", paste0(
    "No se busc\u00f3 dependencia de la ausencia: la tabla tiene 29 ",
    "filas y se necesitan al menos 30 para comparar grupos."
  )),
  c("dependencias_funcionales", paste0(
    "No se buscaron dependencias en 1 columna cuyo tipo no se puede ",
    "agrupar -lista, matriz o vector de bytes-: l."
  )),
  c("dependencias_funcionales", paste0(
    "No se buscaron dependencias en las columnas cuyo nombre se ",
    "repite: b. Una dependencia se publica por nombre, y ese nombre no ",
    "dice cu\u00e1l de las columnas es."
  )),
  c("dependencias_funcionales", paste0(
    "La muestra de 1000 filas hicieron parecer clave o constante a ",
    "columnas que en la tabla completa no lo son, y se descartaron: g ",
    "(casi_clave_solo_en_muestra)."
  )),
  c("faltantes_conjuntos", paste0(
    "No se buscaron faltantes conjuntos: la tabla tiene 29 filas y se ",
    "necesitan al menos 30 para que una coincidencia de ausencias ",
    "signifique algo."
  )),
  c("faltantes_conjuntos", paste0(
    "No se buscaron faltantes conjuntos en 1 columna que no es un ",
    "vector at\u00f3mico: la coincidencia se mide celda a celda."
  )),
  c("faltantes_conjuntos", paste0(
    "No se buscaron faltantes conjuntos en 2 columnas que no son ",
    "vectores at\u00f3micos: la coincidencia se mide celda a celda."
  )),
  c("perfil_geometria", paste0(
    "La columna llega como WKT y 2 de 20 no se pudieron convertir a ",
    "geometria: 2 no tienen una forma WKT que el paquete mida"
  )),
  c("perfil_geometria", paste0(
    "La columna llega como WKT y 1 de 20 valores presentes no se pudo ",
    "convertir a geometr\u00eda: 1 no tiene una forma WKT que el ",
    "paquete mida"
  )),
  c("posible_ausencia_estructural", paste0(
    "No se busc\u00f3 ausencia estructural: la tabla tiene 29 filas y ",
    "se necesitan al menos 30 para que un reparto entre columnas ",
    "signifique algo."
  )),
  c("posible_ausencia_estructural", paste0(
    "No se busc\u00f3 ausencia estructural en 1 columna que no es ",
    "vector at\u00f3mico: el patr\u00f3n se mide sobre presencia y ",
    "ausencia celda a celda."
  )),
  c("posible_ausencia_estructural", paste0(
    "No se busc\u00f3 ausencia estructural en 2 columnas que no son ",
    "vectores at\u00f3micos: el patr\u00f3n se mide sobre presencia y ",
    "ausencia celda a celda."
  )),
  c("proximidad_vocabulario", paste0(
    "1 grupo de formas cercanas no se formo porque sus frecuencias ",
    "fueron parecidas: el criterio de variante rara no pudo distinguir ",
    "una forma correcta de otra."
  )),
  c("proximidad_vocabulario", paste0(
    "1 grupo de formas cercanas no se form\u00f3 porque sus ",
    "frecuencias fueron parecidas: el criterio de variante rara no ",
    "pudo distinguir una forma correcta de otra. Se identific\u00f3 1 ",
    "par cercano con asimetr\u00eda <= 2.0."
  )),
  c("proximidad_vocabulario", paste0(
    "2 grupos de valores cercanos no se informaron porque su ",
    "asimetr\u00eda de frecuencias qued\u00f3 por debajo de 2: las ",
    "formas son casi igual de comunes y no se puede distinguir una ",
    "errata sistem\u00e1tica de dos valores leg\u00edtimamente ",
    "parecidos."
  )),
  c("proximidad_vocabulario", paste0(
    "187 pares cercanos, con asimetr\u00eda <= 2.0 entre ellos, forman ",
    "cadenas cuya asimetr\u00eda de punta a punta supera 2.0 y no se ",
    "agrupan."
  )),
  c("proximidad_vocabulario", paste0(
    "La columna es una geometr\u00eda escrita como texto (WKT): sus ",
    "valores no son palabras ni claves, y este diagn\u00f3stico de ",
    "texto no aplica."
  )),
  c("relacion_aritmetica_columnas", paste0(
    "No se buscaron relaciones aritmeticas: la tabla tiene 2 filas y ",
    "se necesitan al menos 3 filas comparables."
  )),
  c("relacion_aritmetica_columnas", paste0(
    "No se buscaron relaciones aritm\u00e9ticas con la columna: se ",
    "declar\u00f3 en `columnas_codigo`, as\u00ed que es un c\u00f3digo ",
    "y no una magnitud por fila."
  )),
  c("relacion_aritmetica_columnas", paste0(
    "La columna declara la clase `difftime` y la b\u00fasqueda de ",
    "relaciones aritm\u00e9ticas s\u00f3lo opera sobre n\u00fameros ",
    "sin clase: sumar o dividir valores de esa clase no es la ",
    "aritm\u00e9tica de un doble."
  )),
  c("relacion_aritmetica_columnas", paste0(
    "La tolerancia relativa reconoc\u00eda 1 identidad aditiva con la ",
    "columna `b` (b + c ~= a), y no se public\u00f3: entre las filas ",
    "comparables la columna var\u00eda 198 sobre valores de hasta ",
    "100000000000"
  )),
  c("relacion_aritmetica_columnas", paste0(
    "La tolerancia relativa reconoc\u00eda la relaci\u00f3n a ~= b y ",
    "la resoluci\u00f3n de sus columnas no: con la mitad del cuanto de ",
    "la columna redondeada no alcanza el criterio, y no se publica."
  ))
)

test_that("el motivo de una version anterior dice si la busqueda se corto", {
  corte <- function(x) lupa:::.corte_del_motivo_deriva(x[[1L]], x[[2L]])
  # El de la ausencia, el de las fechas partidas y el presupuesto de las
  # dependencias esconden cosas en columnas que la fila no nombra.
  en_la_tabla <- function(x) {
    x[[1L]] %in% c("ausencia_dependiente", "faltantes_conjuntos",
                   "posible_ausencia_estructural", "fecha_partida_columnas") ||
      grepl("presupuesto de trabajo", x[[2L]], fixed = TRUE)
  }
  for (x in .mv_cortan) {
    expect_identical(corte(x), if (en_la_tabla(x)) "tabla" else "columnas",
                     label = paste(x, collapse = ": "))
  }
  for (x in .mv_notas) {
    expect_identical(corte(x), NA_character_, label = paste(x, collapse = ": "))
  }
  # Los dos conjuntos hablan de los mismos diagnosticos que la tabla.
  diagnosticos <- unique(vapply(c(.mv_cortan, .mv_notas), `[[`, "", 1L))
  expect_setequal(diagnosticos, names(lupa:::.MOTIVOS_SIN_NOMBRAR_TOPE_DERIVA))
  # Uno que no se conoce, o que falta, no se sabe que escondio. De un
  # diagnostico que ningun tope corta, nada.
  expect_identical(corte(list("proximidad_vocabulario", "otra cosa")), "columnas")
  expect_identical(corte(list("proximidad_vocabulario", NA_character_)), "columnas")
  expect_identical(corte(list("ley_benford", "otra cosa")), NA_character_)
})

.mv_perfil <- function(datos, fecha, ...) {
  suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.POSIXct(fecha, tz = "UTC"), nombre = "t",
    analizar_dependencias = FALSE, proteger_datos_personales = FALSE,
    ausencia_estructural = FALSE, duplicados_aproximados = FALSE, ...
  )))
}

# El perfil como lo guardaba una version que no nombraba sus topes: la
# dependencia en `NA`, o sin el campo, y nada de lo que el corte dejo afuera.
.mv_viejo <- function(p, sin_campo = FALSE) {
  z <- p$cobertura_diagnosticos
  z$dependencia[grepl("^max_", z$dependencia)] <- NA_character_
  z$columnas <- lapply(z$columnas, function(x) {
    attr(x, "corte") <- NULL
    x
  })
  if (sin_campo) z$dependencia <- NULL
  p$cobertura_diagnosticos <- z
  p$meta$huellas_aplicabilidad <- NULL
  p
}

test_that("la fila de una version que no nombraba sus topes frena su diagnostico y sus columnas", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  n <- 60L
  datos <- data.frame(
    txt = c(rep("montevideo", 30L), paste0("montevide", letters[c(1:4, 6:12)]),
            rep(c("rivera", "salto", "artigas", "durazno", "flores", "colonia",
                  "rocha", "minas"), length.out = 19L)),
    otra = c(rep("canelones", 40L), rep("maldonado", 20L))
  )
  nuevos <- datos
  nuevos$otra[[60L]] <- "canelonez"
  antes <- .mv_perfil(datos, "2026-01-01", max_proporcion_grupo_vocabulario = 0.3)
  ahora <- .mv_perfil(nuevos, "2026-02-01", max_proporcion_grupo_vocabulario = 0.9)
  fila <- function(p, columna) {
    r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(p, ahora))))
    r[r$columna %in% columna & r$valor_actual %in% "casi_duplicados_vocabulario", ]
  }
  expect_true("proximidad_vocabulario" %in% antes$cobertura_diagnosticos$diagnostico)
  i <- which(ahora$hallazgos$tipo_hallazgo == "casi_duplicados_vocabulario" &
               ahora$hallazgos$columna == "txt")
  expect_identical(as.character(ahora$hallazgos$severidad[i]), "sospechoso")
  for (viejo in list(.mv_viejo(antes), .mv_viejo(antes, sin_campo = TRUE))) {
    r <- fila(viejo, "txt")
    expect_identical(as.character(r$cambio), "no_comparable")
    expect_match(r$descripcion, "no nombra el tope")
    # Uno que el viejo encontro y ya no esta se resolvio.
    con_grupo <- viejo
    con_grupo$hallazgos <- ahora$hallazgos
    r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(
      con_grupo, .mv_perfil(
        data.frame(txt = rep("montevideo", n), otra = datos$otra), "2026-03-01"
      )
    ))))
    expect_true(any(r$columna %in% "txt" & r$cambio == "resuelto" &
                      r$valor_anterior %in% "casi_duplicados_vocabulario"))
    # La columna sin fila se afirma.
    expect_identical(as.character(fila(viejo, "otra")$cambio), "aparecido")
  }
  # Un perfil que si nombra sus topes no frena por una fila sin dependencia:
  # dice que el diagnostico no aplicaba.
  nombra <- .mv_viejo(antes)
  nombra$meta["huellas_aplicabilidad"] <- list(NULL)
  expect_identical(as.character(fila(nombra, "txt")$cambio), "aparecido")
})

test_that("cada diagnostico que nombra un tope frena tambien sin nombrarlo", {
  skip_on_cran()
  skip_on_covr()
  lista <- names(lupa:::.MOTIVOS_SIN_NOMBRAR_TOPE_DERIVA)
  # Los que escriben un tope en `dependencia`, con cualquiera de los
  # constructores de la cobertura. El texto largo tiene su propia regla.
  raiz <- testthat::test_path("..", "..", "R")
  skip_if_not(dir.exists(raiz), "las fuentes del paquete no estan a la vista")
  forma <- lupa:::.nuevo_diagnostico_no_evaluado
  con_tope <- character()
  recorrer <- function(e) {
    if (!is.call(e)) return(invisible(NULL))
    cabeza <- e[[1L]]
    if (is.name(cabeza) && as.character(cabeza) %in% c(
      ".nuevo_diagnostico_no_evaluado", "agregar_cobertura",
      ".cobertura_patron_ausencia", ".cobertura_ausencia_estructural"
    )) {
      llamada <- as.list(e)[-1L]
      estructural <- identical(as.character(cabeza), ".cobertura_ausencia_estructural")
      nombrada <- llamada[["dependencia"]]
      tope <- "^(lupa[.])?max_[a-z_]+$"
      if (!is.null(nombrada) && any(grepl("^max_|topes", all.names(nombrada))) ||
          any(vapply(llamada, function(x) {
            is.character(x) && length(x) == 1L && grepl(tope, x)
          }, logical(1L)))) {
        con_tope <<- c(con_tope, if (estructural) {
          "posible_ausencia_estructural"
        } else if (is.character(llamada[[1L]])) llamada[[1L]])
      }
    }
    for (parte in as.list(e)[-1L]) if (!missing(parte)) recorrer(parte)
    invisible(NULL)
  }
  for (f in list.files(raiz, pattern = "[.]R$", full.names = TRUE)) {
    for (e in parse(f, keep.source = FALSE, encoding = "UTF-8")) recorrer(e)
  }
  con_tope <- setdiff(unique(con_tope), "texto_largo_no_evaluado")
  expect_setequal(con_tope, lista)
})

# Lo que se afirma de un hallazgo contra el perfil viejo y contra el mismo
# perfil hecho con esta version.
.mv_de_hallazgo <- function(antes, ahora, tipo) {
  filas <- function(a) {
    r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, ahora))))
    r <- r[r$aspecto %in% c("hallazgo", "severidad_hallazgo", "conteo_hallazgo") &
             (r$valor_anterior %in% tipo | r$valor_actual %in% tipo |
                grepl(tipo, r$evidencia, fixed = TRUE)), , drop = FALSE]
    r <- r[!r$cambio %in% c("no_comparable", "no_evaluado"), , drop = FALSE]
    paste(r$columna, r$aspecto, r$cambio)
  }
  list(viejo = filas(.mv_viejo(antes)), nuevo = filas(antes))
}

test_that("una nota de la version anterior no frena un cambio real", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  # Dos formas de frecuencia pareja: el perfil explica que no las agrupa, y las
  # comparo todas.
  zona <- data.frame(zona = rep(c("este", "oeste", "montevideo", "salto"),
                                c(40L, 40L, 60L, 60L)))
  errata <- zona
  errata$zona[81:83] <- "montevido"
  antes <- .mv_perfil(zona, "2026-01-01")
  expect_true("proximidad_vocabulario" %in% antes$cobertura_diagnosticos$diagnostico)
  r <- .mv_de_hallazgo(antes, .mv_perfil(errata, "2026-02-01"),
                       "casi_duplicados_vocabulario")
  expect_gt(length(r$nuevo), 0L)
  expect_identical(r$viejo, r$nuevo)
  # La tolerancia relativa que no separa una identidad.
  n <- 100L
  antes <- .mv_perfil(data.frame(a = 1e11 + 1:n, b = 1e11 + 2 * (1:n), c = 5 + sin(1:n)),
                      "2026-01-01")
  expect_true(any(grepl("tolerancia relativa", antes$cobertura_diagnosticos$motivo)))
  r <- .mv_de_hallazgo(
    antes, .mv_perfil(data.frame(a = 1:n + 0, b = 2 * (1:n), c = 3 * (1:n)), "2026-02-01"),
    "relacion_aritmetica_columnas"
  )
  expect_gt(length(r$nuevo), 0L)
  expect_identical(r$viejo, r$nuevo)
})

test_that("una matriz no congela la ausencia estructural de la tabla", {
  skip_on_cran()
  perfil <- function(datos, fecha) suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.POSIXct(fecha, tz = "UTC"), nombre = "t",
    analizar_dependencias = FALSE, proteger_datos_personales = FALSE
  )))
  n <- 120L
  datos <- function(falta) {
    d <- data.frame(id = seq_len(n), grupo = rep(c("A", "B"), each = 60L),
                    x = as.numeric(seq_len(n)), y = as.numeric(seq_len(n)))
    d[[falta]][d$grupo == "B"] <- NA
    d$mat <- I(matrix(seq_len(2L * n), nrow = n))
    d
  }
  antes <- perfil(datos("x"), "2026-01-01")
  expect_true(any(antes$cobertura_diagnosticos$columna %in% "mat" &
                    antes$cobertura_diagnosticos$diagnostico == "posible_ausencia_estructural"))
  r <- .mv_de_hallazgo(antes, perfil(datos("y"), "2026-02-01"), "posible_ausencia_estructural")
  expect_setequal(r$nuevo, c("x hallazgo resuelto", "y hallazgo aparecido"))
  expect_setequal(r$viejo, r$nuevo)
})

test_that("el tope de la ausencia estructural de una version anterior frena la dependencia", {
  skip_on_cran()
  perfil <- function(datos, fecha) suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.POSIXct(fecha, tz = "UTC"), nombre = "t",
    analizar_dependencias = FALSE, proteger_datos_personales = FALSE
  )))
  # 31 determinantes: el que explica `y` es el ultimo, y queda afuera de los
  # treinta de la ausencia estructural. `y` pasa al diagnostico que sigue.
  set.seed(301)
  n <- 360L
  muchos <- lapply(1:20, function(k) sample(sprintf("N%02d", 1:15), n, TRUE))
  dos <- lapply(1:11, function(k) sample(c("A", "B"), n, TRUE))
  d <- stats::setNames(data.frame(c(muchos, dos)),
                       c(sprintf("m%02d", 1:20), sprintf("b%02d", 1:11)))
  d$y <- ifelse(d$b11 == "B", NA, seq_len(n))
  otra <- d
  otra$m01 <- "N01"
  antes <- perfil(d, "2026-01-01")
  ahora <- perfil(otra, "2026-02-01")
  expect_true("ausencia_dependiente" %in% antes$hallazgos$tipo_hallazgo)
  expect_false("ausencia_dependiente" %in% ahora$hallazgos$tipo_hallazgo)
  expect_identical(.mv_de_hallazgo(antes, ahora, "ausencia_dependiente")$viejo, character())
})

test_that("el presupuesto de geometrias de una version anterior frena sus hallazgos", {
  skip_on_cran()
  skip_if_not_installed("sf")
  cuadrado <- sf::st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0))))
  cruzado <- sf::st_polygon(list(rbind(c(0, 0), c(1, 1), c(1, 0), c(0, 1), c(0, 0))))
  formas <- rep(list(cuadrado), 20L)
  formas[[2L]] <- cruzado
  datos <- data.frame(id = 1:20)
  datos$geom <- sf::st_sfc(formas, crs = 4326)
  previas <- options(lupa.max_geometrias = 5L)
  on.exit(options(previas), add = TRUE)
  antes <- .mv_perfil(datos, "2026-01-01")
  options(previas)
  antes$cobertura_diagnosticos$dependencia[
    antes$cobertura_diagnosticos$dependencia %in% "lupa.max_geometrias"
  ] <- NA_character_
  ahora <- .mv_perfil(datos, "2026-02-01")
  expect_false("geometria_invalida" %in% antes$hallazgos$tipo_hallazgo)
  expect_true("geometria_invalida" %in% ahora$hallazgos$tipo_hallazgo)
  expect_identical(.mv_de_hallazgo(antes, ahora, "geometria_invalida")$viejo, character())
})

test_that("el presupuesto de las dependencias alcanza a las columnas que la fila vieja no nombra", {
  skip_on_cran()
  set.seed(1)
  d <- data.frame(a = sample(1:50, 300L, TRUE), b = sample(1:40, 300L, TRUE),
                  c = sample(1:60, 300L, TRUE), d = sample(1:30, 300L, TRUE))
  d$e <- 3 * d$b
  d$e[[7L]] <- 1
  d$lista <- I(as.list(1:300))
  perfil <- function(fecha, ...) suppressWarnings(suppressMessages(perfilar(
    d, fecha = as.POSIXct(fecha, tz = "UTC"), nombre = "t", ausencia_estructural = FALSE, ...
  )))
  antes <- perfil("2026-01-01", max_comparaciones_dependencias = 6L)
  # La version anterior nombraba solo la que no se puede agrupar.
  i <- which(antes$cobertura_diagnosticos$diagnostico == "dependencias_funcionales")
  antes$cobertura_diagnosticos$columna[i] <- "lista"
  antes$cobertura_diagnosticos$columnas[[i]] <- "lista"
  ahora <- perfil("2026-02-01")
  expect_false("relacion_funcional_columnas" %in% antes$hallazgos$tipo_hallazgo)
  expect_true("relacion_funcional_columnas" %in% ahora$hallazgos$tipo_hallazgo)
  expect_identical(
    .mv_de_hallazgo(antes, ahora, "relacion_funcional_columnas")$viejo, character()
  )
})
