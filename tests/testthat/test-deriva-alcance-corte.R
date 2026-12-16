# Un corte frena solo los hallazgos que pudo cambiar. La fila de la cobertura
# lo registra (`.alcance_corte()`): que hallazgos, en que columnas o pares, y si
# los pudo esconder, crear o contar mal. Lo que el perfil prueba que no estaba en
# lo que no miro se compara, y lo que el corte decide en otro diagnostico se
# frena.

.ac_perfil <- function(d, fecha = "2026-01-01", ...) {
  argumentos <- utils::modifyList(
    list(analizar_dependencias = FALSE, proteger_datos_personales = FALSE),
    list(...)
  )
  suppressWarnings(suppressMessages(do.call(perfilar, c(
    list(d, fecha = as.POSIXct(fecha, tz = "UTC"), nombre = "t"), argumentos
  ))))
}

# `tipo: cambio` de cada hallazgo de esos tipos, con sus columnas.
.ac_cambios <- function(a, b, tipos = NULL, aspecto = "hallazgo") {
  r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
  tipo <- ifelse(is.na(r$valor_anterior), r$valor_actual, r$valor_anterior)
  r <- r[r$aspecto == aspecto & (aspecto != "hallazgo" | tipo %in% tipos), , drop = FALSE]
  stats::setNames(as.character(r$cambio), as.character(r$columna))
}

.ac_con_tope <- function(nombre, valor, expr) {
  testthat::local_mocked_bindings(!!!stats::setNames(list(valor), nombre),
                                  .package = "lupa")
  force(expr)
}

.ac_geometrias <- function(crs = 4326, invalida = integer(), vacia = integer(),
                           punto = integer()) {
  cuadrado <- function(i, cruzado) {
    orden <- if (cruzado) c(1L, 3L, 2L, 4L, 1L) else c(1L, 2L, 3L, 4L, 1L)
    esquinas <- rbind(c(i, 0), c(i + 1, 0), c(i + 1, 1), c(i, 1))
    sf::st_polygon(list(esquinas[orden, ]))
  }
  g <- lapply(1:20, function(i) {
    if (i %in% vacia) return(sf::st_polygon())
    if (i %in% punto) return(sf::st_point(c(i, 0)))
    cuadrado(i, i %in% invalida)
  })
  d <- data.frame(id = 1:20)
  d$g <- sf::st_sfc(g, crs = crs)
  d
}

test_that("el presupuesto de geometrias frena solo lo que sale de las analizadas", {
  skip_on_cran()
  skip_if_not_installed("sf")
  previas <- options(lupa.max_geometrias = 5L)
  on.exit(options(previas), add = TRUE)
  sana <- .ac_geometrias()
  # El CRS, las vacias y los tipos se leen de la columna entera: la mitad de
  # ellas quedo fuera del presupuesto y aparecen y se resuelven igual.
  otras <- list(
    crs_no_declarado = .ac_geometrias(crs = sf::NA_crs_),
    geometria_vacia = .ac_geometrias(vacia = 3L),
    tipos_geometria_mixtos = .ac_geometrias(punto = 4L)
  )
  for (tipo in names(otras)) {
    con <- otras[[tipo]]
    expect_identical(unname(.ac_cambios(
      .ac_perfil(sana), .ac_perfil(con, "2026-02-01"), tipo
    )), "aparecido", label = paste(tipo, "aparece"))
    expect_identical(unname(.ac_cambios(
      .ac_perfil(con), .ac_perfil(sana, "2026-02-01"), tipo
    )), "resuelto", label = paste(tipo, "se resuelve"))
  }
  # La invalida que la rejilla salteo, no: son las mismas filas.
  mala <- .ac_geometrias(invalida = 2:4)
  cortado <- .ac_perfil(mala)
  expect_false(any(cortado$hallazgos$tipo_hallazgo == "geometria_invalida"))
  options(lupa.max_geometrias = NULL)
  entero <- .ac_perfil(mala, "2026-02-01")
  expect_true(any(entero$hallazgos$tipo_hallazgo == "geometria_invalida"))
  expect_identical(unname(.ac_cambios(cortado, entero, "geometria_invalida")),
                   "no_comparable")
  co <- cortado$cobertura_diagnosticos
  motivo <- co$motivo[co$dependencia %in% "lupa.max_geometrias"]
  expect_match(motivo, "`geometria_invalida`, `coordenada_fuera_dominio`", fixed = TRUE)
  # Lo que encontro entre las que miro es real: contra una entrega entera que
  # no la tenia, aparece.
  entero <- .ac_perfil(sana)
  options(lupa.max_geometrias = 5L)
  expect_identical(unname(.ac_cambios(
    entero, .ac_perfil(.ac_geometrias(invalida = 1:20), "2026-02-01"),
    "geometria_invalida"
  )), "aparecido")
})

test_that("un presupuesto que cae fuera del universo aplicable no frena sus geometrias", {
  skip_on_cran()
  skip_if_not_installed("sf")
  previas <- options(lupa.max_geometrias = 5L)
  on.exit(options(previas), add = TRUE)
  perfil <- function(invalida, fecha) {
    d <- .ac_geometrias(invalida = invalida)
    d$uso <- rep(c("a", "b"), c(5L, 15L))
    .ac_perfil(d, fecha, aplicabilidad = list(g = ~ uso == "a"))
  }
  # Las cinco aplicables se analizaron todas: la invalida aparece y se resuelve.
  tipo <- "geometria_invalida"
  expect_identical(unname(.ac_cambios(
    perfil(integer(), "2026-01-01"), perfil(3L, "2026-02-01"), tipo
  )), "aparecido")
  expect_identical(unname(.ac_cambios(
    perfil(3L, "2026-01-01"), perfil(integer(), "2026-02-01"), tipo
  )), "resuelto")
})

test_that("con geometrias en texto, el presupuesto deja valores sin leer y decide tambien el CRS", {
  skip_on_cran()
  skip_if_not_installed("sf")
  texto <- sf::st_as_text(sf::st_sfc(lapply(1:20, function(i) sf::st_point(c(i, i)))))
  # Solo la fila 2 y la 3 declaran su SRID, y la rejilla de cinco no las toma.
  texto[2:3] <- paste0("SRID=4326;", texto[2:3])
  d <- data.frame(id = 1:20, g = texto, stringsAsFactors = FALSE)
  previas <- options(lupa.max_geometrias = 5L)
  on.exit(options(previas), add = TRUE)
  cortado <- .ac_perfil(d)
  expect_true(any(cortado$hallazgos$tipo_hallazgo == "crs_no_declarado"))
  options(lupa.max_geometrias = NULL)
  entero <- .ac_perfil(d, "2026-02-01")
  expect_false(any(entero$hallazgos$tipo_hallazgo == "crs_no_declarado"))
  expect_identical(unname(.ac_cambios(cortado, entero, "crs_no_declarado")),
                   "no_comparable")
})

test_that("el presupuesto de pares de las dependencias frena los pares que no comparo", {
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
  despues <- antes
  despues$dep2 <- casi
  perfil <- function(d, fecha, ...) {
    .ac_perfil(d, fecha, analizar_dependencias = TRUE, ausencia_estructural = FALSE, ...)
  }
  # Doce comparaciones alcanzan para `cod` contra todas: `cod,dep2` se comparo,
  # aunque `dep2` no se haya probado como determinante.
  r <- .ac_cambios(perfil(antes, "2026-01-01", max_comparaciones_dependencias = 12),
                   perfil(despues, "2026-02-01"), "relacion_funcional_columnas")
  expect_identical(r[["cod,dep2"]], "aparecido")
  expect_identical(unique(unname(r[names(r) != "cod,dep2"])), "no_comparable")
  expect_setequal(names(r), c("cod,dep2", "cod2,dep2", "dep2,cod", "dep2,cod2"))
  r <- .ac_cambios(perfil(despues, "2026-01-01"),
                   perfil(antes, "2026-02-01", max_comparaciones_dependencias = 12),
                   "relacion_funcional_columnas")
  expect_identical(r[["cod,dep2"]], "resuelto")
  expect_identical(unique(unname(r[names(r) != "cod,dep2"])), "no_evaluado")
})

test_that("un tope de la ausencia frena lo que decide en los diagnosticos que siguen", {
  skip_on_cran()
  set.seed(11)
  n <- 600L
  h <- sample(c("p", "q", "r"), n, TRUE)
  falta <- function(donde) {
    x <- stats::rnorm(n)
    x[donde] <- NA
    x
  }
  tipos <- c("faltantes_conjuntos", "posible_ausencia_estructural", "ausencia_dependiente")
  # Las mismas filas, con el tope y sin el: nada aparece ni se resuelve.
  sin_cambios <- function(d, tope, valor) {
    cortado <- function(fecha) .ac_con_tope(tope, valor, .ac_perfil(d, fecha))
    entero <- function(fecha) .ac_perfil(d, fecha)
    publica <- function(p) {
      x <- p$hallazgos[p$hallazgos$tipo_hallazgo %in% tipos, ]
      sort(paste(x$tipo_hallazgo, x$columna), method = "radix")
    }
    # Control: el tope cambia lo que se publica.
    expect_false(identical(publica(cortado("2026-01-01")), publica(entero("2026-01-01"))))
    r <- c(.ac_cambios(cortado("2026-01-01"), entero("2026-02-01"), tipos),
           .ac_cambios(entero("2026-01-01"), cortado("2026-02-01"), tipos))
    expect_true(length(r) > 0L)
    expect_true(all(r %in% c("no_comparable", "no_evaluado")), label = tope)
  }
  # Faltan juntas: con la tercera afuera, el bloque publicado es otro y ella
  # sola se publica como ausencia estructural.
  juntas <- data.frame(h = h, x1 = falta(h == "p"), x2 = falta(h == "p"),
                       x3 = falta(h == "p"))
  sin_cambios(juntas, ".max_columnas_conjuntos", 2L)
  # Se reparten las filas: sin la segunda, la primera tampoco se publica.
  mitad <- sample(n, n / 2L)
  sin_cambios(data.frame(a = falta(mitad), r = falta(-mitad)),
              ".max_columnas_ausencia_estructural", 1L)
  # La que no se examino como estructural se publica como dependiente.
  g <- sample(c("a", "b"), n, TRUE)
  sin_cambios(data.frame(g = g, h = h, x1 = falta(g == "a"), x2 = falta(h == "p")),
              ".max_columnas_ausencia_estructural", 1L)
  sin_cambios(data.frame(g = g, h = h, x1 = falta(g == "a"), x2 = falta(h == "p")),
              ".max_determinantes_ausencia", 1L)
})

test_that("un bloque de faltantes entre columnas que los dos miraron se afirma", {
  skip_on_cran()
  set.seed(12)
  n <- 600L
  base <- data.frame(k = seq_len(n), x1 = stats::rnorm(n), x2 = stats::rnorm(n),
                     x3 = stats::rnorm(n))
  base$x1[1:40] <- NA
  base$x2[101:140] <- NA
  base$x3[201:240] <- NA
  con <- base
  con$x2[1:40] <- NA
  con$x1[101:140] <- NA
  tipo <- "faltantes_conjuntos"
  cortado <- function(d, fecha) .ac_con_tope(".max_columnas_conjuntos", 2L, .ac_perfil(d, fecha))
  # El cortado no miro `x3`. Que no haya visto el bloque `x1,x2` alcanza: un
  # bloque exacto que no sale sin `x3` tampoco sale con ella.
  expect_identical(.ac_cambios(cortado(base, "2026-01-01"), .ac_perfil(con, "2026-02-01"), tipo),
                   c("x1,x2" = "aparecido"))
  expect_identical(.ac_cambios(.ac_perfil(con, "2026-01-01"), cortado(base, "2026-02-01"), tipo),
                   c("x1,x2" = "resuelto"))
  # El bloque que publica el cortado es el que hay si `x3` no falta en sus filas,
  # y un pedazo de otro si falta.
  expect_identical(.ac_cambios(.ac_perfil(base, "2026-01-01"), cortado(con, "2026-02-01"), tipo),
                   c("x1,x2" = "aparecido"))
  con$x3[c(1:40, 101:140)] <- NA
  expect_identical(.ac_cambios(.ac_perfil(base, "2026-01-01"), cortado(con, "2026-02-01"), tipo),
                   c("x1,x2" = "no_comparable"))
})

test_that("un texto largo nuevo no frena lo que se encontro entre los cortos", {
  skip_on_cran()
  set.seed(4)
  palabras <- vapply(1:60, function(i) paste(sample(letters, 8, TRUE), collapse = ""),
                     character(1L))
  largo <- substr(strrep("ab cd ", 1700L), 1L, 10051L)
  malos <- list(
    controles_invisibles = paste0("x", intToUtf8(8203L), "yz"),
    entidades_html = "a &amp; b &lt;", separadores_en_campo = "uno\ndos",
    mayusculas_inconsistentes = toupper(palabras[[1L]]),
    codificacion_rota = paste0("ni", intToUtf8(c(195L, 177L)), "o"),
    espacios_sobrantes = " abc "
  )
  columna <- function(...) data.frame(t = c(palabras, ...), stringsAsFactors = FALSE)
  for (tipo in names(malos)) {
    malo <- malos[[tipo]]
    # El perfil anterior miro todo y no lo tenia; el nuevo lo tiene en un valor
    # corto, al lado de uno largo que no miro.
    expect_identical(unname(.ac_cambios(
      .ac_perfil(columna("otracosa", "corto")),
      .ac_perfil(columna(malo, largo), "2026-02-01"), tipo
    )), "aparecido", label = paste(tipo, "aparece"))
    expect_identical(unname(.ac_cambios(
      .ac_perfil(columna(malo, largo)),
      .ac_perfil(columna("otracosa", "corto"), "2026-02-01"), tipo
    )), "resuelto", label = paste(tipo, "se resuelve"))
  }
  # Los espacios del borde se cuentan en toda la columna, con los largos: no hay
  # corte que declarar. Por el motor, que manda un resumen del valor largo, si.
  p <- .ac_perfil(columna(largo, paste0("  ", largo)))
  expect_true(any(p$hallazgos$tipo_hallazgo == "espacios_sobrantes"))
  expect_false("espacios_sobrantes" %in% p$cobertura_diagnosticos$diagnostico)
  expect_true("espacios_sobrantes" %in%
                lupa:::.diagnosticos_afectados_texto_largo("t", sin_contenido = TRUE))
  # La cuenta de un hallazgo que esta en los dos si depende: el nuevo no conto
  # las de los largos.
  html <- paste0("a &amp; ", 1:60)
  cuentas <- function(otros) {
    .ac_cambios(.ac_perfil(columna(html)),
                .ac_perfil(columna(html[1:30], otros), "2026-02-01"),
                aspecto = "conteo_hallazgo")
  }
  expect_identical(unname(cuentas(paste0(html[31:60], largo))), "no_comparable")
  expect_identical(unname(cuentas(palabras[1:30])), "atenuado")
  # El defecto que solo esta en el largo, en cambio, son las mismas filas con
  # el tope y sin el.
  d <- columna(paste0(largo, " &amp; "))
  expect_identical(unname(.ac_cambios(
    .ac_perfil(d), .ac_perfil(d, "2026-02-01", max_largo_valor_vocabulario = Inf),
    "entidades_html"
  )), "no_comparable")
})

test_that("el texto truncado sale de los patrones: lo decide el corte de los largos", {
  skip_on_cran()
  set.seed(4)
  palabras <- vapply(1:60, function(i) paste(sample(letters, 8, TRUE), collapse = ""),
                     character(1L))
  d <- data.frame(
    t = c(palabras, paste0("persona", 1:90, "@ejemplo.org", strrep(" ", 10050L))),
    stringsAsFactors = FALSE
  )
  cortado <- .ac_perfil(d)
  entero <- .ac_perfil(d, "2026-02-01", max_largo_valor_vocabulario = Inf)
  expect_true(any(cortado$hallazgos$tipo_hallazgo == "texto_truncado"))
  expect_false(any(entero$hallazgos$tipo_hallazgo == "texto_truncado"))
  expect_identical(unname(.ac_cambios(cortado, entero, "texto_truncado")), "no_comparable")
})

test_that("lo que registra un corte son hallazgos del paquete", {
  skip_on_cran()
  skip_if_not_installed("sf")
  previas <- options(lupa.max_geometrias = 5L)
  on.exit(options(previas), add = TRUE)
  d <- .ac_geometrias()
  d$t <- c("a", strrep("ab &amp; ", 1700L), rep("b", 18L))
  set.seed(3)
  ausencias <- as.data.frame(matrix(stats::rnorm(900L), ncol = 3L))
  ausencias[1:90, ] <- NA
  ausencias$k <- seq_len(300L)
  # `y` falta mas con `g2`, que queda afuera de los determinantes.
  depende <- data.frame(g1 = sample(c("a", "b"), 300L, TRUE),
                        g2 = rep(c("a", "b"), each = 150L), y = seq_len(300L))
  depende$y[stats::runif(300L) < ifelse(depende$g2 == "a", 0.7, 0.1)] <- NA
  perfiles <- list(
    .ac_perfil(d),
    .ac_con_tope(".max_columnas_conjuntos", 2L, .ac_perfil(ausencias)),
    .ac_con_tope(".max_determinantes_dependiente", 1L, .ac_perfil(depende))
  )
  decide <- unlist(lapply(perfiles, function(p) {
    lapply(p$cobertura_diagnosticos$columnas, function(x) {
      lapply(attr(x, "corte")$decide, `[[`, "hallazgos")
    })
  }))
  expect_true(all(c("geometria_invalida", "faltantes_conjuntos", "ausencia_dependiente",
                    "entidades_html") %in% decide))
  expect_identical(setdiff(decide, c(lupa:::.TIPOS_HALLAZGO_COLUMNA_ENTERA_DERIVA,
                                     lupa:::.TIPOS_HALLAZGO_MUESTRA_DERIVA)),
                   character())
})

test_that("el mismo presupuesto con las columnas en otro orden deja afuera otros pares", {
  skip_on_cran()
  set.seed(9)
  n <- 300L
  base <- data.frame(a = sample(1:30, n, TRUE), b = sample(1:25, n, TRUE),
                     c = sample(1:40, n, TRUE), d = sample(1:20, n, TRUE))
  # `b -> e` se cumple en todas las filas menos una.
  base$e <- base$b * 3L
  base$e[[7L]] <- 1000L
  perfil <- function(d, fecha, ...) {
    .ac_perfil(d, fecha, analizar_dependencias = TRUE, ausencia_estructural = FALSE, ...)
  }
  otra <- base[c("a", "b", "e", "d", "c")]
  a <- perfil(base, "2026-01-01", max_comparaciones_dependencias = 6)
  b <- perfil(otra, "2026-02-01", max_comparaciones_dependencias = 6)
  tipo <- "relacion_funcional_columnas"
  publica <- function(p) as.character(p$hallazgos$columna[p$hallazgos$tipo_hallazgo == tipo])
  expect_false("b,e" %in% publica(a))
  expect_true("b,e" %in% publica(b))
  expect_identical(.ac_cambios(a, b, tipo)[["b,e"]], "no_comparable")
  expect_identical(.ac_cambios(
    perfil(otra, "2026-01-01", max_comparaciones_dependencias = 6),
    perfil(base, "2026-02-01", max_comparaciones_dependencias = 6), tipo
  )[["b,e"]], "no_evaluado")
})

test_that("el grupo que descarto el limite del vocabulario puede tener el hallazgo", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  zonas <- function(numerado, sin_numero) {
    data.frame(zona = c(
      rep(sprintf("sector %03d", 1:60), 3L), rep("sector 001", 77L),
      if (numerado) "sectorr 001" else "sector 001",
      rep(c("salto", "rivera", "artigas", "florida", "tacuarembo"), 8L),
      rep("buenos aires", 79L), if (sin_numero) "buenos aire" else "buenos aires"
    ), stringsAsFactors = FALSE)
  }
  tipo <- "casi_duplicados_vocabulario"
  a <- .ac_perfil(zonas(TRUE, FALSE))
  b <- .ac_perfil(zonas(FALSE, TRUE), "2026-02-01")
  expect_false(tipo %in% a$hallazgos$tipo_hallazgo)
  expect_true(tipo %in% b$hallazgos$tipo_hallazgo)
  expect_identical(.ac_cambios(a, b, tipo), c(zona = "no_comparable"))
  # Mirando el grupo entero, el hallazgo estaba en los dos.
  entero <- function(d, fecha) .ac_perfil(d, fecha, max_proporcion_grupo_vocabulario = 1)
  expect_length(.ac_cambios(entero(zonas(TRUE, FALSE), "2026-01-01"),
                            entero(zonas(FALSE, TRUE), "2026-02-01"), tipo), 0L)
})

test_that("una fecha partida entre las combinaciones que no se probaron no aparece", {
  skip_on_cran()
  detectar <- get(".detectar_fecha_partida", asNamespace("lupa"))
  tabla <- function(primera) {
    fecha <- list(anio = 2001:2020, mes = rep(1:10, 2L), dia = 1:20)
    nada <- list(anio = rep(9999L, 20L), mes = rep(99L, 20L), dia = rep(99L, 20L))
    d <- c(if (primera) fecha else nada, if (primera) nada else fecha)
    names(d) <- c("anio_a", "mes_a", "dia_a", "anio_b", "mes_b", "dia_b")
    as.data.frame(d)
  }
  perfil <- function(d, fecha) {
    .ac_con_tope(".detectar_fecha_partida", function(datos, nombres, max_candidatos = 1L) {
      detectar(datos, nombres, max_candidatos = 1L)
    }, .ac_perfil(d, fecha))
  }
  tipo <- "fecha_partida_columnas"
  a <- perfil(tabla(FALSE), "2026-01-01")
  b <- perfil(tabla(TRUE), "2026-02-01")
  expect_false(tipo %in% a$hallazgos$tipo_hallazgo)
  expect_true(tipo %in% b$hallazgos$tipo_hallazgo)
  expect_identical(unname(.ac_cambios(a, b, tipo)), "no_comparable")
})

test_that("un tope de columnas que no corto no es una alarma", {
  skip_on_cran()
  d <- data.frame(a = 1:40, b = 1:40 + 1, c = 1:40 + 2)
  r <- suppressWarnings(suppressMessages(comparar_perfiles(
    .ac_perfil(d, max_columnas_orden = 20L, max_columnas_aritmetica = 20L),
    .ac_perfil(d, "2026-02-01", max_columnas_orden = 30L, max_columnas_aritmetica = 30L)
  )))
  expect_identical(nrow(r), 0L)
  # Y si corto, la fila es la de los topes.
  r <- suppressWarnings(suppressMessages(comparar_perfiles(
    .ac_perfil(d, max_columnas_orden = 2L),
    .ac_perfil(d, "2026-02-01", max_columnas_orden = 30L)
  )))
  expect_true("configuracion_limites" %in% r$aspecto)
  expect_false("configuracion_umbrales" %in% r$aspecto)
})

test_that("el rango que el resumen del motor no calcula no es un cambio", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  set.seed(10)
  d <- data.frame(id = 1:200, monto = as.character(sample(10:2000, 200L, TRUE)),
                  grande = c("9007199254740993", "9007199254740995",
                             as.character(sample(1:900, 198L, TRUE))),
                  stringsAsFactors = FALSE)
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", d)
  otra <- d
  otra$monto <- as.character(as.integer(d$monto) * 10L)
  DBI::dbWriteTable(con, "t2", otra)
  base <- function(tabla, fecha) {
    suppressWarnings(suppressMessages(perfilar_dbi(
      con, tabla, muestra = 50L, fecha = as.POSIXct(fecha, tz = "UTC"),
      analizar_dependencias = FALSE, proteger_datos_personales = FALSE
    )))
  }
  rangos <- function(a, b) {
    r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
    r[r$aspecto == "rango", , drop = FALSE]
  }
  # `grande` no tiene un rango en el resumen. El de `monto` si, y solo cambia donde
  # cambiaron los datos.
  for (r in list(rangos(base("t", "2026-01-01"), .ac_perfil(d, "2026-02-01")),
                 rangos(.ac_perfil(d), base("t", "2026-02-01")))) {
    expect_identical(as.character(r$cambio), "no_comparable")
    expect_match(paste(r$descripcion, r$evidencia), "grande: sin_cifra_sql")
    expect_no_match(paste(r$descripcion, r$evidencia), "monto")
  }
  r <- rangos(base("t", "2026-01-01"), base("t2", "2026-02-01"))
  expect_identical(as.character(r$cambio[r$columna %in% "monto"]), "modificado")
  r <- r[!r$columna %in% "monto", ]
  expect_identical(as.character(r$cambio), "no_comparable")
  expect_match(paste(r$descripcion, r$evidencia), "grande: ")
  # Un perfil que no trae la cifra, como los guardados por una version anterior, no
  # afirma un cambio contra uno que la trae.
  viejo <- base("t", "2026-01-01")
  de_monto <- viejo$resumen_tabla$columnas$columna == "monto"
  viejo$resumen_tabla$columnas$minimo[de_monto] <- NA
  viejo$resumen_tabla$columnas$maximo[de_monto] <- NA
  filas <- viejo$resumen_tabla$sql$columna == "monto" &
    viejo$resumen_tabla$sql$metrica %in% c("minimo", "maximo")
  viejo$resumen_tabla$sql$estado[filas] <- "no_aplica"
  for (r in list(rangos(viejo, base("t2", "2026-02-01")),
                 rangos(base("t2", "2026-01-01"), viejo))) {
    expect_identical(as.character(r$cambio), "no_comparable")
    expect_match(paste(r$descripcion, r$evidencia), "monto")
  }
  # Los de memoria, que lo calculan los dos, se afirman.
  r <- rangos(.ac_perfil(d), .ac_perfil(otra, "2026-02-01"))
  expect_identical(as.character(r$cambio[r$columna == "monto"]), "modificado")
})

test_that("un perfil que no registra las fechas centinela compara las medidas de una fecha", {
  skip_on_cran()
  a <- .ac_perfil(data.frame(f = as.Date("2025-01-01") + 0:59))
  b <- .ac_perfil(data.frame(f = c(as.Date("2025-01-06") + 0:54, rep(as.Date("2099-01-01"), 5L))),
                  "2026-02-01")
  # Como lo guardaba una version anterior, en los dos sentidos.
  a$meta$centinelas_fecha <- NULL
  a$meta$ausencias_por_columna <- NULL
  for (aspecto in c("rango", "cardinalidad")) {
    expect_identical(.ac_cambios(a, b, aspecto = aspecto), c(f = "modificado"))
  }
  r <- suppressWarnings(suppressMessages(comparar_perfiles(a, b)))
  expect_true(any(r$aspecto == "configuracion_centinelas_fecha" & r$cambio == "no_comparable"))
})
