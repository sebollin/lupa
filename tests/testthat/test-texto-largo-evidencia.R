# Lo que el perfil sabe de los textos que el tope de largo deja afuera
# (`.mirar_textos_largos()`): por diagnostico, si pueden tenerlo, y sus
# patrones. `comparar_perfiles()` afirma que un hallazgo aparecio solo si el
# perfil que no lo trae prueba que tampoco estaba ahi, asi que la marca puede
# equivocarse solo para el lado de frenar.

.tl_perfil <- function(x, tope, ...) {
  suppressWarnings(suppressMessages(perfilar(
    data.frame(t = x, stringsAsFactors = FALSE), max_largo_valor_vocabulario = tope,
    fecha = as.POSIXct("2026-01-01", tz = "UTC"), analizar_dependencias = FALSE,
    proteger_datos_personales = FALSE, casi_duplicados_vocabulario = FALSE, ...
  )))
}

.tl_cortes <- function(p) {
  lapply(p$cobertura_diagnosticos$columnas, attr, which = "corte", exact = TRUE)
}

.tl_decide <- function(p) {
  as.character(unique(unlist(lapply(.tl_cortes(p), function(corte) {
    lapply(corte$decide, `[[`, "hallazgos")
  }))))
}

.tl_tipos <- c(
  "controles_invisibles", "entidades_html", "separadores_en_campo",
  "mayusculas_inconsistentes", "codificacion_rota", "codificacion_invalida",
  "normalizacion_unicode", "patron_raro", "texto_truncado", "espacios_sobrantes",
  "dato_personal_posible"
)

# Los hallazgos que cambian, o cambian de cuenta, al mirar los largos.
.tl_cambia <- function(cortado, entero) {
  cuentas <- function(p) {
    h <- p$hallazgos[p$hallazgos$tipo_hallazgo %in% .tl_tipos, , drop = FALSE]
    stats::setNames(as.numeric(h$n_afectados), as.character(h$tipo_hallazgo))
  }
  a <- cuentas(cortado)
  b <- cuentas(entero)
  todos <- union(names(a), names(b))
  todos[!vapply(todos, function(tipo) {
    tipo %in% names(a) && tipo %in% names(b) && identical(a[[tipo]], b[[tipo]])
  }, logical(1L))]
}

test_that("cada defecto que solo esta en un texto largo queda marcado", {
  skip_on_cran()
  cortos <- vapply(1:26, function(i) strrep(letters[[i]], 3L), character(1L))
  latin1 <- iconv("ni\u00f1o grande", "UTF-8", "latin1")
  casos <- list(
    list("controles_invisibles", paste0("abcdef", intToUtf8(7L))),
    list("controles_invisibles", paste0(intToUtf8(0xFEFFL), "abcdef")),
    list("controles_invisibles", paste0("abc", intToUtf8(0x200BL), "def")),
    list("separadores_en_campo", "abc\ndef"),
    list("separadores_en_campo", "abc\tdef"),
    list("entidades_html", "abc &amp; def"),
    list("entidades_html", "caf&#233; abc"),
    list("entidades_html", "&#x41;bcdef"),
    list("codificacion_rota", "ni\u00c3\u00b1o grande"),
    list("codificacion_rota", "ni\ufffdo grande"),
    list("normalizacion_unicode", c("caf\u00e9 negro", "cafe\u0301 negro")),
    list("mayusculas_inconsistentes", c("\u00c1rbol alto", "\u00e1rbol alto")),
    list("mayusculas_inconsistentes", c("abcdefg", "ABCDEFG"))
  )
  for (caso in casos) {
    cortado <- .tl_perfil(c(cortos, caso[[2L]]), 5)
    entero <- .tl_perfil(c(cortos, caso[[2L]]), Inf)
    info <- paste(caso[[1L]], paste(charToRaw(caso[[2L]][[1L]]), collapse = ""))
    expect_true(caso[[1L]] %in% entero$hallazgos$tipo_hallazgo, info = info)
    expect_false(caso[[1L]] %in% cortado$hallazgos$tipo_hallazgo, info = info)
    expect_true(caso[[1L]] %in% .tl_decide(cortado), info = info)
  }
  # Uno que no es texto valido no tiene largo que pase el tope: se acusa igual.
  invalido <- rawToChar(as.raw(c(0x61, 0x62, 0x63, 0xff, 0xfe, 0x64, 0x65)))
  expect_true("codificacion_invalida" %in%
                .tl_perfil(c(cortos, invalido), 5)$hallazgos$tipo_hallazgo)
  # Un texto limpio, tambien en latin1 y con la prosa de un documento, no marca
  # nada de eso: es lo que deja comparar.
  prosa <- paste(rep("La informaci\u00f3n del a\u00f1o 2024, seg\u00fan el se\u00f1or Nu\u00f1ez.", 5L),
                 collapse = " ")
  for (limpio in list("abcdefgh", latin1, prosa)) {
    expect_identical(intersect(
      .tl_decide(.tl_perfil(c(cortos, limpio), 5)),
      c("controles_invisibles", "separadores_en_campo", "entidades_html",
        "codificacion_rota", "codificacion_invalida", "normalizacion_unicode",
        "mayusculas_inconsistentes")
    ), character())
  }
})

test_that("todo lo que cambia al mirar los textos largos esta entre lo que decide el corte", {
  skip_on_cran()
  set.seed(2028)
  piezas <- c(
    intToUtf8(7L), intToUtf8(0xFEFFL), intToUtf8(0xA0L), intToUtf8(0x2028L), "\t", "\n",
    "&amp;", "&#233;", "&#x41;", "& ", "\u00c3\u00b1", "\u00e2\u20ac\u2122", "\ufffd",
    "\u00f1", "\u00d1", "\u00e9", "e\u0301", "\u00c5", "\u212b", "\u0130", "9", " ",
    "-", ".", letters[1:8], LETTERS[1:8]
  )
  valor <- function() {
    x <- paste(sample(piezas, sample(6:12, 1L), TRUE), collapse = "")
    if (stats::runif(1) < 0.15) {
      y <- iconv(x, "UTF-8", "latin1")
      if (!is.na(y)) x <- y
    } else if (stats::runif(1) < 0.1) {
      x <- rawToChar(as.raw(sample(c(0x61:0x68, 0xe9, 0xc3, 0xff), 8L, TRUE)))
    }
    x
  }
  cambios <- 0L
  for (i in 1:40) {
    largos <- vapply(seq_len(sample(1:3, 1L)), function(k) valor(), character(1L))
    cortos <- c(
      vapply(seq_len(sample(c(4L, 30L), 1L)), function(k) {
        paste(sample(letters, 3L, TRUE), collapse = "")
      }, character(1L)),
      rep("123", sample(0:30, 1L)), if (i %% 4L == 0L) "a-1"
    )
    x <- c(cortos, rep(largos, sample(1:2, 1L)))
    distinguir <- i %% 3L > 0L
    cortado <- .tl_perfil(x, 5, distinguir_mayusculas = distinguir)
    entero <- .tl_perfil(x, Inf, distinguir_mayusculas = distinguir)
    cambia <- .tl_cambia(cortado, entero)
    cambios <- cambios + length(cambia)
    expect_identical(
      setdiff(cambia, .tl_decide(cortado)), character(),
      info = paste(vapply(largos, function(v) paste(charToRaw(v), collapse = ""), ""),
                   collapse = " ")
    )
    # Los patrones de lo cortado, sumados a los que entraron, son los del entero.
    cortados <- Filter(Negate(is.null), lapply(.tl_cortes(cortado), `[[`, "patrones"))
    if (length(cortados) && nrow(entero$patrones$t) < 20L) {
      suma <- tapply(c(cortado$patrones$t$n, cortados[[1L]]$n),
                     c(cortado$patrones$t$patron, cortados[[1L]]$patron), sum)
      expect_identical(as.numeric(suma[entero$patrones$t$patron]),
                       as.numeric(entero$patrones$t$n))
    }
  }
  expect_gt(cambios, 40L)
})

test_that("un hallazgo se afirma si el perfil que no lo trae prueba que no estaba en un texto largo", {
  skip_on_cran()
  limpio <- strrep("a", 10001L)
  sucio <- paste0(intToUtf8(7L), "&amp;\n", strrep("a", 10000L))
  tabla <- function(...) c(rep("hola", 50L), ...)
  nuevo <- paste0("hola", intToUtf8(7L))
  cambios <- function(a, b) {
    p <- lapply(list(a, b), .tl_perfil, tope = 10000)
    p[[2L]]$meta$fecha <- as.POSIXct("2026-02-01", tz = "UTC")
    r <- as.data.frame(suppressWarnings(suppressMessages(
      comparar_perfiles(p[[1L]], p[[2L]])
    )))
    r <- r[r$aspecto == "hallazgo" &
             (r$valor_actual %in% "controles_invisibles" |
                r$valor_anterior %in% "controles_invisibles"), , drop = FALSE]
    as.character(r$cambio)
  }
  # El largo del anterior lo tenia: no es nuevo, aunque el corte tenga las
  # mismas cuentas, o sea el mismo valor en los dos.
  expect_identical(cambios(tabla(sucio), tabla(nuevo, limpio)), "no_comparable")
  expect_identical(cambios(tabla(sucio), tabla(nuevo, sucio)), "no_comparable")
  expect_identical(cambios(tabla(nuevo, limpio), tabla(sucio)), "no_evaluado")
  # El del anterior estaba limpio: aparecio, con cualquier otro largo al lado.
  expect_identical(cambios(tabla(limpio), tabla(nuevo, limpio)), "aparecido")
  expect_identical(cambios(tabla(limpio), tabla(nuevo, sucio)), "aparecido")
  expect_identical(cambios(tabla(nuevo, sucio), tabla(limpio)), "resuelto")
})

test_that("la cuenta de un hallazgo que un texto largo puede cambiar no se afirma", {
  skip_on_cran()
  # El mismo corte en las dos entregas: 38 textos, con los mismos caracteres.
  largos <- function(salto) {
    rep(paste0(strrep("a", 10000L), if (salto) "\n" else "a", "b"), 38L)
  }
  cambios <- function(a, b, tope = 10000) {
    p <- list(.tl_perfil(c(rep("hola", 98L), a), tope),
              .tl_perfil(c(rep("hola", 98L), b), tope))
    p[[2L]]$meta$fecha <- as.POSIXct("2026-02-01", tz = "UTC")
    r <- as.data.frame(suppressWarnings(suppressMessages(
      comparar_perfiles(p[[1L]], p[[2L]])
    )))
    as.character(r$cambio[r$aspecto %in% c("conteo_hallazgo", "severidad_hallazgo")])
  }
  # Cuarenta saltos de linea en cada entrega; en la nueva, 38 en lo cortado.
  antes <- c(rep("a\nb", 40L), largos(FALSE))
  despues <- c(rep("a\nb", 2L), rep("hola", 38L), largos(TRUE))
  expect_identical(cambios(antes, despues), "no_comparable")
  expect_identical(cambios(despues, antes), "no_comparable")
  expect_length(cambios(antes, despues, tope = Inf), 0L)
  # Sin ninguno en los cortados, el cambio de cuenta es real.
  despues <- c(rep("a\nb", 2L), rep("hola", 38L), largos(FALSE))
  expect_identical(cambios(antes, despues), "atenuado")
})

test_that("los textos largos que le sacan el dominio a un patron frenan `patron_raro`", {
  skip_on_cran()
  # Sin los largos domina `9+`, con 24 de 45; con ellos tiene 24 de 59, menos
  # que `umbral_patron_dominante`, y no hay patron raro.
  x <- c(rep("123", 24L), rep("abc", 20L), "a-1", rep("abcdef;12", 14L))
  perfil <- function(x, tope, ...) .tl_perfil(x, tope, ...)
  expect_true("patron_raro" %in% perfil(x, 5)$hallazgos$tipo_hallazgo)
  expect_false("patron_raro" %in% perfil(x, Inf)$hallazgos$tipo_hallazgo)
  expect_true("patron_raro" %in% .tl_decide(perfil(x, 5)))
  expect_false("patron_raro" %in% .tl_decide(perfil(x, 5, umbral_patron_dominante = 0.3)))
  # Tampoco prueba que no esta si sin los largos se evalua y no da nada, y con
  # ellos se declina: 39 de 78 alcanza, 39 de 80 no.
  x <- c(rep("123", 39L), rep("abc", 39L), "abcdef;12", "ab;cdef;12")
  entero <- perfil(x, Inf)
  expect_true("patron_raro" %in% entero$cobertura_diagnosticos$diagnostico)
  expect_true("patron_raro" %in% .tl_decide(perfil(x, 5)))
})

test_that("en el borde de cada umbral, la marca de `patron_raro` ve lo que cambia", {
  skip_on_cran()
  # Lo que el perfil dice de `patron_raro`: lo publica, no encuentra nada o se
  # declina por algo que no es el texto largo.
  dice <- function(p) {
    co <- p$cobertura_diagnosticos
    c(
      "patron_raro" %in% p$hallazgos$tipo_hallazgo,
      any(co$diagnostico == "patron_raro" &
            !co$dependencia %in% "texto_largo_no_evaluado")
    )
  }
  largos <- list("12345678901", "aaaaaaaa-11111", "abcdef;12")
  distintos <- 0L
  # 40 filas: el dominante en la mitad y el raro en el 5 %, uno mas y uno menos,
  # contados sin los largos o con ellos.
  for (largo in largos) for (m in c(1L, 4L)) for (con in c(FALSE, TRUE)) {
    for (dominante in 19:21) for (raro in 1:3) {
      n <- if (con) 40L - m else 40L
      x <- c(rep("123", dominante), rep("aa-11", raro),
             rep("abc", n - dominante - raro), rep(largo, m))
      cortado <- .tl_perfil(x, 8)
      entero <- .tl_perfil(x, Inf)
      if (identical(dice(cortado), dice(entero))) next
      distintos <- distintos + 1L
      expect_true("patron_raro" %in% .tl_decide(cortado),
                  info = paste(largo, m, con, dominante, raro))
    }
  }
  expect_gt(distintos, 20L)
})

test_that("un patron que solo esta en los textos largos decide `texto_truncado`", {
  skip_on_cran()
  # Los 21 del largo maximo tienen el mismo patron. Con ellos adentro es la mitad
  # de la columna, y un formato dominante no es un texto cortado; sin ellos no
  # esta en la tabla de patrones, que tiene una fila sola.
  set.seed(31)
  palabra <- function(largo) paste(sample(letters, largo, TRUE), collapse = "")
  x <- c(vapply(1:21, function(i) paste(palabra(4L), palabra(8L)), character(1L)),
         vapply(1:21, function(i) palabra(3L + i %% 5L), character(1L)))
  cortado <- .tl_perfil(x, 12)
  expect_true("texto_truncado" %in% cortado$hallazgos$tipo_hallazgo)
  expect_false("texto_truncado" %in% .tl_perfil(x, Inf)$hallazgos$tipo_hallazgo)
  expect_true("texto_truncado" %in% .tl_decide(cortado))
})

test_that("un patron de los textos largos se compara aunque el resumen este lleno", {
  skip_on_cran()
  filas <- function(a, b, tope = 60) {
    p <- list(.tl_perfil(a, tope), .tl_perfil(b, tope))
    p[[2L]]$meta$fecha <- as.POSIXct("2026-02-01", tz = "UTC")
    r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(p[[1L]], p[[2L]]))))
    r[r$aspecto == "patron", , drop = FALSE]
  }
  signos <- intToUtf8(c(33, 35:47), multiple = TRUE)
  formas <- as.vector(outer(signos, signos, paste0))
  # 25 formas cortas: el resumen guarda 20. La de los largos pasa de `9+` a `a+`.
  cortos <- rep(paste0("a1", formas[1:25]), each = 4L)
  r <- filas(c(cortos, rep(strrep("1", 70L), 500L)), c(cortos, rep(strrep("a", 70L), 500L)))
  expect_setequal(paste(r$valor_anterior, r$valor_actual, r$cambio, r$severidad),
                  c("NA a+ modificado error", "9+ NA modificado error"))
  # Lo menos que pudo cambiar: 500 de 600, menos lo que cabe bajo el resumen.
  expect_equal(sort(r$delta), c(-1, 1) * 496 / 600)
  # Mas formas en los largos que las que se registran. Las cortas que no pueden
  # ser de un texto largo tienen su cuenta exacta.
  largos <- paste0(strrep("a", 70L), formas[1:55])
  antes <- rep(c("A-1", "B/2", "C.3", "ccc"), c(50L, 30L, 20L, 4L))
  despues <- rep(c("A-1", "B/2", "C.3", "D:4", "ccc"), c(10L, 30L, 20L, 40L, 4L))
  r <- filas(c(antes, largos), c(despues, largos))
  expect_setequal(paste(r$valor_anterior, r$valor_actual, r$cambio, r$severidad),
                  c("NA A:9 aparecido error", "A-9 A-9 modificado error"))
  expect_equal(sort(r$delta), c(-40, 40) / 159)
  # De los cinco que no se escriben queda la huella: `a+` no es ninguno.
  con <- c(antes[antes != "ccc"], rep("ccc", 6L), largos)
  sin <- c(antes[antes != "ccc"], largos)
  expect_identical(filas(sin, con)$cambio, "aparecido")
  expect_identical(filas(con, sin)$cambio, "desaparecido")
  # Con ciento cinco formas ya no entra la de todos, y `a+` si puede ser la de
  # uno de ellos: no se afirma que aparecio, ni que se fue.
  largos <- paste0(strrep("a", 70L), formas[1:105])
  con <- c(antes[antes != "ccc"], rep("ccc", 6L), largos)
  sin <- c(antes[antes != "ccc"], largos)
  expect_identical(unique(filas(sin, con)$cambio), "no_comparable")
  expect_identical(unique(filas(con, sin)$cambio), "no_comparable")
  # Y un cambio que esos pocos no pueden explicar, si: por lo menos.
  r <- filas(sin, c(antes[antes != "ccc"], rep("ccc", 200L), largos))
  r <- r[r$valor_actual %in% "a+", ]
  expect_identical(paste(r$cambio, r$severidad), "modificado error")
  expect_equal(r$delta, 200 / 405 - 1 / 205)
})

# Lo que sale de los patrones entre dos perfiles con el tope, y lo mismo sin el.
.tl_patrones <- function(a, b, tope = 60, ...) {
  a <- .tl_perfil(a, tope, ...)
  b <- .tl_perfil(b, tope, ...)
  b$meta$fecha <- as.POSIXct("2026-02-01", tz = "UTC")
  r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
  r[r$aspecto == "patron", , drop = FALSE]
}

test_that("ningun cambio de los patrones que no se escriben queda sin fila", {
  skip_on_cran()
  # Dos moldes cuyo patron pasa de cien simbolos.
  p <- strrep("ab-12 x.y/zz ", 12L)
  q <- strrep("12-ab 9.9/zz;", 12L)
  cortos <- rep("abc-123", 20L)
  r <- .tl_patrones(c(cortos, rep(p, 100L)), c(cortos, rep(q, 100L)))
  expect_setequal(paste(r$cambio, r$severidad), c("aparecido error", "desaparecido error"))
  expect_equal(sort(r$delta), c(-100, 100) / 120)
  # El patron no se muestra: la fila dice que el perfil no lo escribe.
  expect_match(stats::na.omit(c(r$valor_anterior, r$valor_actual)), "no escribe")
  # Los mismos textos en otro orden no son un cambio, ni algo que no se sepa.
  expect_identical(nrow(.tl_patrones(c(cortos, rep(p, 100L)), c(rep(p, 100L), cortos))), 0L)
  # Menos de cinco puntos, tampoco.
  expect_identical(
    nrow(.tl_patrones(c(cortos, rep(p, 100L)), c(cortos, rep(p, 97L), rep(q, 3L)))), 0L
  )
  # Uno que sigue con otra proporcion.
  r <- .tl_patrones(c(cortos, rep(p, 100L)), c(rep("abc-123", 60L), rep(p, 60L)))
  expect_equal(r$delta[grepl("no escribe", r$valor_actual)], 60 / 120 - 100 / 120)
  # Un texto que paso a entrar en el tope: el resumen lo escribe, y es el mismo.
  a <- .tl_perfil(c(cortos, rep(p, 100L)), 60)
  b <- .tl_perfil(c(cortos, rep(p, 100L)), Inf)
  b$meta$fecha <- as.POSIXct("2026-02-01", tz = "UTC")
  r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
  expect_false(any(r$aspecto == "patron"))
})

test_that("el patron que no se lee entero cuenta como que puede haber cambiado", {
  skip_on_cran()
  p <- strrep("ab-12 x.y/zz ", 12L)
  cortos <- rep("abc-123", 20L)
  # El trabajo no alcanza para leer ninguno, y todos empiezan igual.
  testthat::local_mocked_bindings(
    .BYTES_MIRAR_TEXTO_LARGO = c(codificacion = 4e6, mayusculas = 2e7, patrones = 100),
    .package = "lupa"
  )
  r <- .tl_patrones(c(cortos, rep(p, 100L)), c(cortos, rep(paste0(p, "99"), 100L)))
  expect_identical(as.character(r$cambio), "no_comparable")
  expect_match(r$evidencia, "0.8333", fixed = TRUE)
  # Con comienzos que comparten menos del cinco por ciento no puede haber ninguno
  # que alcance el umbral, y no hay nada que decir.
  moldes <- vapply(1:40, function(i) {
    paste(strrep("ab-12 x.y/zz ", i %/% 8L), strrep("9/", i %% 8L), strrep(p, 2L))
  }, character(1L))
  expect_identical(
    nrow(.tl_patrones(c(cortos, moldes), c(cortos, rev(moldes)))), 0L
  )
})

test_that("un texto largo con arroba deja cuantos son y no su huella", {
  skip_on_cran()
  perfil <- function(x, fecha, proteger) suppressWarnings(suppressMessages(perfilar(
    data.frame(t = x), fecha = as.POSIXct(fecha, tz = "UTC"), nombre = "t",
    analizar_dependencias = FALSE, casi_duplicados_vocabulario = FALSE,
    proteger_datos_personales = proteger, max_largo_valor_vocabulario = 60
  )))
  largo <- function(x) c(rep("nota simple", 20L), rep(x, 100L))
  a <- largo(paste0(strrep("ab-12 ", 20L), "@dom1"))
  b <- largo(paste0(strrep("12-ab ", 20L), "@dom2.org"))
  cambios <- function(proteger) {
    r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(
      perfil(a, "2026-01-01", proteger), perfil(b, "2026-02-01", proteger)
    ))))
    as.character(r$cambio[r$aspecto == "patron"])
  }
  expect_setequal(cambios(FALSE), c("aparecido", "desaparecido"))
  expect_identical(unique(cambios(TRUE)), "no_comparable")
  cortes <- lapply(perfil(a, "2026-01-01", TRUE)$cobertura_diagnosticos$columnas,
                   attr, "corte")
  ocultos <- do.call(rbind, lapply(cortes, function(x) x$patrones$ocultos))
  expect_identical(sum(ocultos$n), 100L)
  expect_true(all(is.na(ocultos$entero) & is.na(ocultos$comienzo)))
  expect_false("arroba" %in% names(ocultos))
})

test_that("el perfil que no guarda los patrones largos dice cuanto no se sabe", {
  skip_on_cran()
  p <- strrep("ab-12 x.y/zz ", 12L)
  cortos <- rep("abc-123", 20L)
  # El de una version que escribia la fila del tope y nada mas.
  sin_registro <- function(x) {
    x$cobertura_diagnosticos$columnas <- lapply(
      x$cobertura_diagnosticos$columnas, as.character
    )
    x$meta$huellas_aplicabilidad <- NULL
    x
  }
  comparar <- function(a, b) {
    b$meta$fecha <- as.POSIXct("2026-02-01", tz = "UTC")
    r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
    r[r$aspecto == "patron" & is.na(r$valor_anterior) & is.na(r$valor_actual), ]
  }
  a <- .tl_perfil(c(cortos, rep(p, 100L)), 60)
  r <- comparar(sin_registro(a), .tl_perfil(cortos, 60))
  expect_identical(as.character(r$cambio), "no_comparable")
  expect_match(r$evidencia, "0.8333", fixed = TRUE)
  # Uno solo de ciento veinte no llega a los cinco puntos.
  a <- .tl_perfil(c(rep("abc-123", 119L), p), 60)
  expect_identical(nrow(comparar(sin_registro(a), .tl_perfil(cortos, 60))), 0L)
})

.tl_cobertura <- function(datos, ...) {
  p <- suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.POSIXct("2026-01-01", tz = "UTC"), nombre = "t",
    analizar_dependencias = FALSE, proteger_datos_personales = TRUE, ...
  )))
  list(cobertura = p$cobertura_diagnosticos, columnas = p$columnas, perfil = p)
}

test_that("en una columna protegida el corte no distingue que hay en el texto largo", {
  skip_on_cran()
  relleno <- strrep("k", 10000L)
  largos <- list(
    limpio = paste0(relleno, "kkkkk"), entidad = paste0(relleno, "&amp;"),
    salto = paste0(relleno, "kk\nkk"), control = paste0(relleno, "kkk", intToUtf8(7L), "k"),
    mayusculas = paste0(strrep("K", 10004L), "k"),
    patron = paste0(relleno, "12345")
  )
  coberturas <- lapply(largos, function(largo) {
    d <- data.frame(nota = c(rep(c("ana", "beto", "caro", "dora"), 25L), largo),
                    stringsAsFactors = FALSE)
    .tl_cobertura(d, columnas_personales = c(nota = "dato_sensible"))
  })
  expect_true(all(vapply(coberturas, function(x) {
    x$columnas$dato_personal_protegido
  }, logical(1L))))
  # Todo menos el motivo, que dice el largo del valor.
  sin_motivo <- function(x) x$cobertura[setdiff(names(x$cobertura), "motivo")]
  for (nombre in names(largos)[-1L]) {
    expect_identical(sin_motivo(coberturas[[nombre]]), sin_motivo(coberturas$limpio),
                     info = nombre)
  }
  # Y dice que pudo esconder todo lo suyo.
  expect_true(all(c(
    "patron", "patron_raro", "controles_invisibles", "entidades_html",
    "separadores_en_campo", "mayusculas_inconsistentes", "codificacion_rota"
  ) %in% .tl_decide(coberturas$limpio$perfil)))
  cortes <- .tl_cortes(coberturas$limpio$perfil)
  expect_length(Filter(Negate(is.null), lapply(cortes, `[[`, "patrones")), 0L)
})

test_that("de un texto largo que no llego, cada fila dice que puede estar", {
  # El motor manda el largo y un resumen: no hay con que contestar nada.
  espacio <- asNamespace("lupa")
  afectados <- get(".diagnosticos_afectados_texto_largo", espacio)(
    "x", duplicados = TRUE, sin_contenido = TRUE
  )
  corte <- get(".corte_texto_largo", espacio)
  decide <- function(diagnostico) {
    unlist(lapply(corte(diagnostico, "x", dependientes = afectados)$decide,
                  `[[`, "hallazgos"))
  }
  for (diagnostico in afectados) {
    expect_true(diagnostico %in% decide(diagnostico), info = diagnostico)
  }
  expect_true(all(c("patron", "texto_truncado") %in% decide("texto_largo_no_evaluado")))
})

test_that("la clasificacion de datos personales mira los textos largos", {
  skip_on_cran()
  largo <- function(x) paste0(x, strrep(" ", 10005L))
  correos <- sprintf("persona%d@correo.org", 1:30)
  # Los correos estan solo en los valores que pasan el tope.
  d <- data.frame(campo = c(rep("sin dato", 10L), largo(correos)), stringsAsFactors = FALSE)
  p <- .tl_cobertura(d)
  expect_true(p$columnas$dato_personal_protegido)
  expect_false("dato_personal_posible" %in% p$cobertura$diagnostico)
  expect_false(any(grepl("@", unlist(.tl_cortes(p$perfil)), fixed = TRUE)))
  # Un texto que menciona un correo no es un correo: la columna no se protege, y
  # la forma del correo no se guarda.
  d$campo[11:40] <- paste(correos, strrep("a", 10005L))
  p <- .tl_cobertura(d)
  expect_false(p$columnas$dato_personal_protegido)
  expect_false(any(grepl("@", unlist(.tl_cortes(p$perfil)), fixed = TRUE)))
  patrones <- Filter(Negate(is.null), lapply(.tl_cortes(p$perfil), `[[`, "patrones"))
  expect_identical(patrones[[1L]]$otros, 30L)
  # Cuanto pese la columna no cambia lo que se sabe: 4,5 MB de notas.
  d <- data.frame(campo = c(rep("sin dato", 10L), rep(strrep("a b", 5000L), 300L)),
                  stringsAsFactors = FALSE)
  p <- .tl_cobertura(d)
  expect_false(p$columnas$dato_personal_protegido)
  expect_false("dato_personal_posible" %in% p$cobertura$diagnostico)
})

test_that("los espacios que pasan el tope no cambian documentos ni fechas", {
  skip_on_cran()
  # La misma tabla, con y sin espacios delante de los valores que deciden.
  digito <- function(cuerpo) {
    suma <- sum(as.integer(strsplit(cuerpo, "")[[1L]]) * c(2, 9, 8, 7, 6, 3, 4))
    (10 - suma %% 10) %% 10
  }
  cuerpos <- sprintf("%07d", 1234567L + 0:99 * 131L)
  cedulas <- paste0(cuerpos, vapply(cuerpos, digito, numeric(1L)))
  cedulas[1:3] <- paste0(cuerpos[1:3], (vapply(cuerpos[1:3], digito, numeric(1L)) + 1) %% 10)
  fechas <- c(rep(format(as.Date("2025-01-01") + 0:9), each = 10L), "2099-12-31", "1900-01-01")
  espacios <- strrep(" ", 10005L)
  casos <- list(
    list(documento = cedulas, cuales = 1:3, tipo = "digito_verificador_invalido"),
    list(fecha = fechas, cuales = 101:102, tipo = "outliers")
  )
  for (caso in casos) {
    d <- as.data.frame(caso[1L], stringsAsFactors = FALSE)
    largo <- d
    largo[[1L]][caso$cuales] <- paste0(espacios, d[[1L]][caso$cuales])
    p <- lapply(list(largo, d), function(x) {
      suppressWarnings(suppressMessages(perfilar(
        x, fecha = as.POSIXct("2026-01-01", tz = "UTC"), nombre = "t"
      )))
    })
    tipos <- lapply(p, function(x) x$hallazgos$tipo_hallazgo)
    expect_true(all(vapply(tipos, function(x) caso$tipo %in% x, logical(1L))),
                info = caso$tipo)
    r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(p[[1L]], p[[2L]]))))
    expect_false(any(r$aspecto %in% c("rango", "alcance_resumen")), info = caso$tipo)
    expect_false(caso$tipo %in% c(r$valor_anterior, r$valor_actual), info = caso$tipo)
  }
})

test_that("la proporcion de un patron y la cuenta de un hallazgo son las de la columna entera", {
  skip_on_cran()
  largo <- function(x) strrep(x, 10005L)
  entero <- list(max_largo_valor_vocabulario = Inf)
  filas <- function(a, b, args = list()) {
    p <- lapply(list(a, b), function(x) {
      suppressWarnings(suppressMessages(do.call(perfilar, c(
        list(data.frame(t = x, stringsAsFactors = FALSE), nombre = "t",
             fecha = as.POSIXct("2026-01-01", tz = "UTC"), analizar_dependencias = FALSE,
             casi_duplicados_vocabulario = FALSE), args
      ))))
    })
    r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(p[[1L]], p[[2L]]))))
    r <- r[r$aspecto %in% c("patron", "conteo_hallazgo"),
           c("aspecto", "cambio", "severidad", "valor_anterior", "valor_actual", "delta",
             "evidencia")]
    r <- r[order(r$aspecto, r$valor_actual, r$valor_anterior), ]
    rownames(r) <- NULL
    r
  }
  casos <- list(
    # Un patron nuevo: el 25 % de los cortos, el 5 % de la columna.
    list(rep("1111", 500L), c(rep("1111", 75L), rep("aaaa", 25L), rep(largo("1"), 400L))),
    # Uno que baja del 82 % al 30 % y entre los cortos sube del 10 % al 30 %.
    list(c(rep("aaaa", 10L), rep("1111", 90L), rep(largo("a"), 400L)),
         c(rep("aaaa", 150L), rep("1111", 350L))),
    # Uno que esta solo entre los largos.
    list(rep("1111", 100L), c(rep("1111", 100L), rep(largo("b"), 20L))),
    # Los mismos raros sobre las mismas filas, con el dominante entre los largos.
    {
      raros <- rep(c("a1", "1a", "a.1", "1.a", "a/1", "1/a"), each = 25L)
      list(c(rep("AA-11", 350L), raros, rep(paste0("AA-", largo("1")), 500L)),
           c(rep("AA-11", 850L), raros))
    }
  )
  for (i in seq_along(casos)) {
    cortado <- filas(casos[[i]][[1L]], casos[[i]][[2L]])
    expect_identical(cortado, filas(casos[[i]][[1L]], casos[[i]][[2L]], entero), info = i)
    expect_identical(nrow(cortado) > 0L, i < 4L, info = i)
  }
})

test_that("los patrones de los textos cortados de una columna protegida no se guardan", {
  skip_on_cran()
  largo <- strrep("a", 10001L)
  d <- data.frame(correo = c(sprintf("p%d@ejemplo.org", 1:60), largo),
                  t = c(rep("casa", 60L), largo), stringsAsFactors = FALSE)
  guardados <- function(proteger) {
    p <- suppressWarnings(suppressMessages(perfilar(
      d, analizar_dependencias = FALSE, proteger_datos_personales = proteger
    )))
    co <- p$cobertura_diagnosticos
    filas <- which(co$diagnostico == "texto_largo_no_evaluado")
    stats::setNames(vapply(.tl_cortes(p)[filas], function(corte) {
      !is.null(corte$patrones)
    }, logical(1L)), co$columna[filas])
  }
  expect_identical(guardados(TRUE), c(correo = FALSE, t = TRUE))
  expect_identical(guardados(FALSE), c(correo = TRUE, t = TRUE))
})
