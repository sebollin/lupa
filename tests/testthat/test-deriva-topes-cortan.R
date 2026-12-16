# Un tope que corta el insumo de un diagnostico en alguno de los dos perfiles
# -lo dice su cobertura- no deja afirmar lo que ese diagnostico decide en la
# columna, y el cambio del tope es una fila de configuracion.

.tc_perfil <- function(datos, fecha, ...) {
  suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.POSIXct(fecha, tz = "UTC"), nombre = "t",
    analizar_dependencias = FALSE, proteger_datos_personales = FALSE,
    ausencia_estructural = FALSE, duplicados_aproximados = FALSE, ...
  )))
}

.tc_afirmadas <- function(r, columna) {
  r <- as.data.frame(r)
  r <- r[as.character(r$columna) %in% columna &
           as.character(r$aspecto) %in% c("hallazgo", "patron") &
           !as.character(r$cambio) %in% c("no_comparable", "no_evaluado"), , drop = FALSE]
  paste(r$aspecto, r$cambio, r$valor_anterior, r$valor_actual)
}

test_that("otro tope de largo del vocabulario no afirma patrones ni vocabulario", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  n <- 21L
  d <- data.frame(id = seq_len(n),
                  txt = c("montevideo", "montevido", paste0("v", seq_len(n - 2L))),
                  stringsAsFactors = FALSE)
  # Los mismos datos: con 5 el texto largo queda afuera, con 200 no.
  a <- .tc_perfil(d, "2026-01-01", max_largo_valor_vocabulario = 5)
  b <- .tc_perfil(d, "2026-02-01", max_largo_valor_vocabulario = 200)
  expect_true(any(b$hallazgos$tipo_hallazgo == "casi_duplicados_vocabulario"))
  for (topes in list(c(5, 200), c(200, 5))) {
    r <- suppressWarnings(suppressMessages(comparar_perfiles(
      .tc_perfil(d, "2026-01-01", max_largo_valor_vocabulario = topes[[1L]]),
      .tc_perfil(d, "2026-02-01", max_largo_valor_vocabulario = topes[[2L]])
    )))
    expect_identical(.tc_afirmadas(r, "txt"), character())
    expect_true(any(r$aspecto == "configuracion_limites"))
  }
  # Con el tope por omision, un valor que lo supera en una sola entrega.
  d1 <- d
  d1$txt[3L] <- strrep("x", 10001L)
  r <- suppressWarnings(suppressMessages(comparar_perfiles(
    .tc_perfil(d1, "2026-01-01"), .tc_perfil(d, "2026-02-01")
  )))
  expect_false(any(as.character(r$valor_actual) %in% "casi_duplicados_vocabulario" &
                     as.character(r$cambio) == "aparecido"))
})

test_that("el vocabulario que el tope de trabajo dejo sin comparar no afirma lo que aparece", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  set.seed(13)
  valores <- c(vapply(1:298, function(i) paste(sample(letters[1:20], 10, TRUE), collapse = ""),
                      character(1L)), "zzzzzzzzza", "zzzzzzzzzb")
  d <- data.frame(txt = valores, stringsAsFactors = FALSE)
  a <- .tc_perfil(d, "2026-01-01", max_trabajo_vocabulario = 100)
  b <- .tc_perfil(d, "2026-02-01", max_trabajo_vocabulario = 1e9)
  expect_true(any(b$hallazgos$tipo_hallazgo == "casi_duplicados_vocabulario"))
  r <- suppressWarnings(suppressMessages(comparar_perfiles(a, b)))
  expect_false(any(as.character(r$valor_actual) %in% "casi_duplicados_vocabulario" &
                     as.character(r$cambio) == "aparecido"))
  expect_true(any(r$aspecto == "configuracion_limites"))
  # Control: con el tope alto en los dos, el par que aparece se afirma.
  d0 <- d
  d0$txt[300L] <- "qqqqqqqqqq"
  r <- suppressWarnings(suppressMessages(comparar_perfiles(
    .tc_perfil(d0, "2026-01-01", max_trabajo_vocabulario = 1e9), b
  )))
  expect_true(any(as.character(r$valor_actual) %in% "casi_duplicados_vocabulario" &
                    as.character(r$cambio) == "aparecido"))
  expect_false(any(r$aspecto == "configuracion_limites"))
})

test_that("un texto largo afuera no frena un cambio real de los patrones", {
  skip_on_cran()
  largo <- strrep("x", 10001L)
  tabla <- function(n, cortado = largo) {
    data.frame(txt = c(rep("ABC-001", n), rep("XX", 100L - n), cortado),
               stringsAsFactors = FALSE)
  }
  # El reparto de los patrones pasa de 50/50 a 90/10, con el mismo valor sobre
  # el tope por omision en las dos entregas.
  a <- .tc_perfil(tabla(50L), "2026-01-01")
  b <- .tc_perfil(tabla(90L), "2026-02-01")
  r <- suppressWarnings(suppressMessages(comparar_perfiles(a, b)))
  expect_identical(sum(r$aspecto == "patron" & r$cambio == "modificado"), 2L)
  expect_false(any(r$cambio %in% c("no_comparable", "no_evaluado")))
  # Pero un hallazgo que ya no esta entre los que entraron puede seguir en el
  # que quedo afuera de los dos: no se afirma que se resolvio.
  con_entidad <- tabla(50L, paste0("&amp;", strrep("x", 10000L)))
  con_entidad$txt[[1L]] <- "ABC&amp;001"
  sin_entidad <- tabla(50L, paste0("&amp;", strrep("x", 10000L)))
  a_html <- .tc_perfil(con_entidad, "2026-01-01")
  b_html <- .tc_perfil(sin_entidad, "2026-02-01")
  expect_true("entidades_html" %in% a_html$hallazgos$tipo_hallazgo)
  expect_false("entidades_html" %in% b_html$hallazgos$tipo_hallazgo)
  r <- suppressWarnings(suppressMessages(comparar_perfiles(a_html, b_html)))
  expect_identical(r$cambio[r$valor_anterior %in% "entidades_html"], "no_evaluado")
  # Con un valor mas, uno de otro largo u otro tope, el cambio es el mismo: la
  # fila dice que patrones tienen los que quedaron afuera.
  otros <- list(
    uno_mas = .tc_perfil(tabla(90L, c(largo, largo)), "2026-02-01"),
    otro_largo = .tc_perfil(tabla(90L, strrep("x", 10002L)), "2026-02-01"),
    otro_tope = .tc_perfil(tabla(90L), "2026-02-01", max_largo_valor_vocabulario = 9000)
  )
  for (nombre in names(otros)) {
    r <- suppressWarnings(suppressMessages(comparar_perfiles(a, otros[[nombre]])))
    expect_identical(.tc_afirmadas(r, "txt"), c(
      "patron modificado A+ A+", "patron modificado A+-9+ A+-9+"
    ), label = nombre)
  }
})

test_that("el reparto de patrones que explican los textos cortados no se afirma", {
  skip_on_cran()
  largo <- function(letra) strrep(letra, 10001L)
  tabla <- function(a, cortados) {
    data.frame(txt = c(rep("aaaa", a), rep("1111", 100L - a), cortados),
               stringsAsFactors = FALSE)
  }
  # Con las filas de los dos, mitad y mitad en las dos entregas.
  a <- .tc_perfil(tabla(40L, rep(largo("a"), 20L)), "2026-01-01")
  b <- .tc_perfil(tabla(60L, rep(largo("1"), 20L)), "2026-02-01")
  r <- suppressWarnings(suppressMessages(comparar_perfiles(a, b)))
  expect_identical(.tc_afirmadas(r, "txt"), character())
  expect_false("patron" %in% r$aspecto)
  # Un patron que estaba solo en un valor cortado no aparece.
  a <- .tc_perfil(tabla(50L, paste0(largo("a"), "...")), "2026-01-01")
  b <- .tc_perfil(tabla(50L, "articulo..."), "2026-02-01")
  r <- suppressWarnings(suppressMessages(comparar_perfiles(a, b)))
  expect_false("patron aparecido NA a+..." %in% .tc_afirmadas(r, "txt"))
  # Y uno que no estaba en ninguno, si.
  b <- .tc_perfil(tabla(50L, "articulo;;"), "2026-02-01")
  r <- suppressWarnings(suppressMessages(comparar_perfiles(a, b)))
  expect_true("patron aparecido NA a+;;" %in% .tc_afirmadas(r, "txt"))
  # El patron de un documento pasa el tope que se registra: no se guarda, y no
  # puede ser ninguno corto.
  documento <- paste(rep("La nota 45, del 3/2.", 600L), collapse = " ")
  a <- .tc_perfil(tabla(50L, documento), "2026-01-01")
  corte <- lapply(a$cobertura_diagnosticos$columnas, attr, which = "corte")
  patrones <- Filter(Negate(is.null), lapply(corte, `[[`, "patrones"))[[1L]]
  expect_identical(patrones$patron, character())
  expect_identical(patrones$largos, 1L)
  r <- suppressWarnings(suppressMessages(comparar_perfiles(
    a, .tc_perfil(tabla(90L, documento), "2026-02-01")
  )))
  expect_length(grep("^patron modificado", .tc_afirmadas(r, "txt")), 2L)
})

test_that("lo que un tope dejo afuera se registra sin decir los valores", {
  skip_on_cran()
  # Un documento y otro del mismo largo, con un tope que los corta: el registro
  # es el mismo, asi que no dice cual era ninguno.
  perfil <- function(documento) {
    .tc_perfil(data.frame(txt = c("ab", "cd", "ab", documento)), "2026-01-01",
               max_largo_valor_vocabulario = 5)
  }
  registro <- function(p) {
    lapply(p$cobertura_diagnosticos$columnas, attr, which = "corte", exact = TRUE)
  }
  uno <- registro(perfil("12345672"))
  expect_true(any(!vapply(uno, is.null, logical(1L))))
  expect_identical(uno, registro(perfil("87654321")))
  expect_false(any(grepl("12345672", unlist(uno), fixed = TRUE)))
})

test_that("un tope que suspende o recorta una busqueda no afirma lo que aparece", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  # El grupo de variantes abarca 12 de las 20 formas del vocabulario.
  vocabulario <- data.frame(txt = c(
    rep("montevideo", 100L), paste0("montevide", letters[c(1:4, 6:12)]),
    "rivera", "salto", "artigas", "durazno", "flores", "colonia", "rocha", "minas"
  ))
  n <- 40L
  numeros <- data.frame(r1 = seq_len(n) * 7 + 3, r2 = rev(seq_len(n)) * 13 + 1,
                        a = seq_len(n) * 2, b = seq_len(n) * 3 + 1)
  numeros$total <- numeros$a + numeros$b
  orden <- data.frame(r1 = seq_len(n) * 7 + 3, r2 = rev(seq_len(n)) * 13 + 1,
                      monto_bruto = 100 + seq_len(n), monto_neto = 90 + seq_len(n))
  orden$monto_neto[[5L]] <- 500
  casos <- list(
    list(vocabulario, "max_proporcion_grupo_vocabulario", 0.5, 0.9,
         "casi_duplicados_vocabulario"),
    list(numeros, "max_columnas_aritmetica", 2, 6, "relacion_aritmetica_columnas"),
    list(orden, "max_columnas_orden", 2, 6, "relacion_orden_columnas")
  )
  for (caso in casos) {
    perfil <- function(fecha, valor) {
      do.call(.tc_perfil, c(list(caso[[1L]], fecha), stats::setNames(list(valor), caso[[2L]])))
    }
    a <- perfil("2026-01-01", caso[[3L]])
    b <- perfil("2026-02-01", caso[[4L]])
    expect_false(caso[[5L]] %in% a$hallazgos$tipo_hallazgo, label = caso[[2L]])
    expect_true(caso[[5L]] %in% b$hallazgos$tipo_hallazgo, label = caso[[2L]])
    # Las mismas filas: lo unico que cambio es el tope.
    r <- suppressWarnings(suppressMessages(comparar_perfiles(a, b)))
    expect_false(any(r$cambio == "aparecido"), label = caso[[2L]])
    expect_true(any(r$cambio == "no_comparable" & r$valor_actual %in% caso[[5L]]),
                label = caso[[2L]])
  }
  # Control: con el mismo tope, que deja afuera la misma columna en las dos
  # entregas, una relacion nueva entre las que entraron se afirma.
  antes <- orden[c("monto_bruto", "monto_neto", "r1")]
  antes$monto_neto <- rev(orden$r2)
  r <- suppressWarnings(suppressMessages(comparar_perfiles(
    .tc_perfil(antes, "2026-01-01", max_columnas_orden = 2),
    .tc_perfil(orden[c("monto_bruto", "monto_neto", "r1")], "2026-02-01",
               max_columnas_orden = 2)
  )))
  expect_true(any(r$cambio == "aparecido" & r$valor_actual %in% "relacion_orden_columnas"))
})

test_that("un tope que cambio sin cortar en ninguno de los dos no publica su fila", {
  skip_on_cran()
  d <- data.frame(txt = rep(c("rivera", "salto", "artigas"), 10L))
  perfil <- function(fecha, ...) .tc_perfil(d, fecha, ...)
  for (topes in list(list(max_trabajo_vocabulario = 1e9),
                     list(max_proporcion_grupo_vocabulario = 0.9),
                     list(max_largo_valor_vocabulario = 50),
                     list(max_columnas_dependencias = 7))) {
    r <- suppressWarnings(suppressMessages(comparar_perfiles(
      perfil("2026-01-01"), do.call(perfil, c(list("2026-02-01"), topes))
    )))
    expect_identical(nrow(r), 0L, label = names(topes))
  }
})
