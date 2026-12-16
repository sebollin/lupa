# Los topes internos de la ausencia. Que los dos perfiles hayan dejado afuera las
# mismas columnas no prueba que el hallazgo no estuviera en ellas: se afirma si
# lo que no se examino no puede darlo -la columna no tiene ausencias suficientes,
# o ninguna prueba omitida alcanza el efecto minimo-.

.ta_perfil <- function(datos, topes = list()) {
  if (length(topes)) {
    testthat::local_mocked_bindings(!!!topes, .package = "lupa")
  }
  suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.POSIXct("2026-01-01", tz = "UTC"), nombre = "t",
    analizar_dependencias = FALSE, casi_duplicados_vocabulario = FALSE
  )))
}

.ta_tipos <- c("posible_ausencia_estructural", "ausencia_dependiente", "faltantes_conjuntos")

.ta_cambios <- function(a, b) {
  a$meta$fecha <- as.POSIXct("2026-01-01", tz = "UTC")
  b$meta$fecha <- as.POSIXct("2026-02-01", tz = "UTC")
  r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
  tipo <- ifelse(is.na(r$valor_anterior), r$valor_actual, r$valor_anterior)
  r <- r[r$aspecto == "hallazgo" & tipo %in% .ta_tipos, , drop = FALSE]
  tipo <- ifelse(is.na(r$valor_anterior), r$valor_actual, r$valor_anterior)
  stats::setNames(as.character(r$cambio), paste(r$columna, tipo))
}

.ta_base <- function(p, n = 900L, semilla = 1L) {
  set.seed(semilla)
  d <- as.data.frame(lapply(seq_len(p), function(i) sample(c("a", "b", "c"), n, TRUE)),
                     stringsAsFactors = FALSE)
  names(d) <- sprintf("g%02d", seq_len(p))
  d
}

.ta_con_ausencias <- function(d, falta, columna = "y") {
  v <- sample(1:9, nrow(d), TRUE)
  v[falta] <- NA
  d[[columna]] <- v
  d
}

test_that("un par que los dos perfiles dejaron afuera puede explicar la ausencia", {
  skip_on_cran()
  # 18 columnas, sin cambiar ningun tope: 153 parejas y se miran 120.
  set.seed(3)
  n <- 900L
  d <- as.data.frame(lapply(1:15, function(i) sample(c("A", "B"), n, TRUE)),
                     stringsAsFactors = FALSE)
  names(d) <- sprintf("g%02d", 1:15)
  d$g16 <- rep(c("x", "y", "z"), n / 3)
  d$g17 <- rep(c("x", "y", "z"), each = 3L, length.out = n)
  azar <- stats::runif(n)
  antes <- .ta_con_ausencias(d, azar < ifelse(d$g16 == d$g17, 0.8, 0.1))
  despues <- .ta_con_ausencias(d, azar < ifelse(d$g01 == d$g02, 0.6, 0.05))
  a <- .ta_perfil(antes)
  b <- .ta_perfil(despues)
  expect_false("ausencia_dependiente" %in% a$hallazgos$tipo_hallazgo)
  expect_true("ausencia_dependiente" %in% b$hallazgos$tipo_hallazgo)
  # Mirando todas las parejas, estaba.
  todas <- list(.max_pares_interaccion_ausencia = 1000L)
  expect_true("ausencia_dependiente" %in%
                .ta_perfil(antes, topes = todas)$hallazgos$tipo_hallazgo)
  expect_identical(.ta_cambios(a, b), c("y ausencia_dependiente" = "no_comparable"))
  expect_identical(.ta_cambios(b, a), c("y ausencia_dependiente" = "no_evaluado"))
  # Si ninguna de las omitidas puede explicarla, aparecio; y si la columna no
  # tenia ausencias, tambien.
  for (falta in list(azar < 0.3, rep(FALSE, n))) {
    limpio <- .ta_perfil(.ta_con_ausencias(d, falta))
    expect_identical(.ta_cambios(limpio, b), c("y ausencia_dependiente" = "aparecido"))
    expect_identical(.ta_cambios(b, limpio), c("y ausencia_dependiente" = "resuelto"))
  }
})

test_that("cada tope de la ausencia frena lo que pudo esconder, aunque sea el mismo en los dos", {
  skip_on_cran()
  d <- .ta_base(6L)
  azar <- stats::runif(nrow(d))
  simple <- function(g) .ta_con_ausencias(d, azar < ifelse(g == "a", 0.6, 0.1))
  regla <- function(g) .ta_con_ausencias(d, g == "a")
  casos <- list(
    list(".max_determinantes_dependiente", simple, "ausencia_dependiente"),
    list(".max_determinantes_ausencia", regla, "posible_ausencia_estructural")
  )
  for (caso in casos) {
    topes <- stats::setNames(list(2L), caso[[1L]])
    antes <- .ta_perfil(caso[[2L]](d$g06), topes = topes)
    despues <- .ta_perfil(caso[[2L]](d$g01), topes = topes)
    expect_false(caso[[3L]] %in% antes$hallazgos$tipo_hallazgo, info = caso[[1L]])
    expect_true(caso[[3L]] %in% despues$hallazgos$tipo_hallazgo, info = caso[[1L]])
    clave <- paste("y", caso[[3L]])
    expect_identical(.ta_cambios(antes, despues)[[clave]], "no_comparable",
                     info = caso[[1L]])
    expect_identical(.ta_cambios(despues, antes)[[clave]], "no_evaluado",
                     info = caso[[1L]])
    limpio <- .ta_perfil(.ta_con_ausencias(d, azar < 0.3), topes = topes)
    expect_identical(.ta_cambios(limpio, despues)[[clave]], "aparecido",
                     info = caso[[1L]])
  }
  # El tope de columnas que se examinan como objetivo.
  dos <- function(g) .ta_con_ausencias(.ta_con_ausencias(d, azar < 0.3, "x"),
                                       azar < ifelse(g == "a", 0.6, 0.1))
  antes <- .ta_perfil(dos(d$g01), topes = list(.max_columnas_dependiente = 1L))
  expect_false("ausencia_dependiente" %in% antes$hallazgos$tipo_hallazgo)
  expect_identical(
    .ta_cambios(antes, .ta_perfil(dos(d$g01))),
    c("y ausencia_dependiente" = "no_comparable")
  )
})

test_that("el tope de los faltantes conjuntos frena solo lo que una omitida puede cambiar", {
  skip_on_cran()
  d <- .ta_base(5L)
  n <- nrow(d)
  azar <- stats::runif(n)
  bloque <- seq_len(n) <= 120L
  suelta <- function(k) seq_len(n) %in% sample(n, k)
  # `c1` a `c3` son candidatas, y `z` la omitida.
  tabla <- function(uno, dos, tres, omitida) {
    for (x in list(list(uno, "c1"), list(dos, "c2"), list(tres, "c3"), list(omitida, "z"))) {
      d <- .ta_con_ausencias(d, x[[1L]], x[[2L]])
    }
    d
  }
  topes <- list(.max_columnas_conjuntos = 3L)
  perfil <- function(...) .ta_perfil(tabla(...), topes)
  depende <- azar < ifelse(d$g01 == "a", 0.6, 0.1)
  z <- suelta(90L)
  # La omitida no tiene que ver: se afirma lo que pasa en las otras.
  antes <- perfil(suelta(200L), suelta(150L), suelta(150L), z)
  expect_true("max_columnas_conjuntos" %in% antes$cobertura_diagnosticos$dependencia)
  despues <- perfil(depende, suelta(150L), suelta(150L), z)
  expect_identical(.ta_cambios(antes, despues), c("c1 ausencia_dependiente" = "aparecido"))
  expect_identical(.ta_cambios(despues, antes), c("c1 ausencia_dependiente" = "resuelto"))
  juntas <- perfil(bloque, bloque, suelta(150L), suelta(5L))
  expect_identical(.ta_cambios(antes, juntas)[["c1,c2 faltantes_conjuntos"]], "aparecido")
  # Falta en las mismas filas que un grupo: el que se publica esta incompleto.
  incompleto <- perfil(bloque, bloque, suelta(150L), bloque)
  expect_true("c1,c2" %in% incompleto$hallazgos$columna)
  expect_identical(.ta_cambios(incompleto, antes)[["c1,c2 faltantes_conjuntos"]],
                   "no_comparable")
  expect_identical(.ta_cambios(antes, incompleto)[["c1,c2 faltantes_conjuntos"]],
                   "no_comparable")
})

test_that("las combinaciones de ausencias no se confunden con mas de 53 columnas", {
  set.seed(5)
  mascaras <- lapply(1:70, function(i) stats::runif(400L) < 0.02)
  mascaras[[70L]] <- mascaras[[1L]]
  p <- lupa:::.patrones_ausencia(mascaras)
  filas <- do.call(paste0, lapply(mascaras, as.integer))
  expect_identical(p$codigos, match(filas, unique(filas)))
  expect_identical(p$cuentas, as.integer(table(factor(filas, unique(filas)))))
})

test_that("la misma tabla con los topes de la ausencia y sin ellos no tiene diferencias", {
  skip_on_cran()
  topes <- c(
    ".max_columnas_ausencia_estructural", ".max_determinantes_ausencia",
    ".max_columnas_conjuntos", ".max_columnas_dependiente",
    ".max_determinantes_dependiente", ".max_pares_interaccion_ausencia"
  )
  con <- function(valor) stats::setNames(as.list(rep(valor, length(topes))), topes)
  distintos <- 0L
  for (semilla in 1:8) {
    d <- .ta_base(6L, 600L, semilla)
    azar <- stats::runif(nrow(d))
    reparto <- seq_len(nrow(d)) %% 2L == 0L
    faltas <- list(
      azar < 0.3, azar < ifelse(d$g01 == "a", 0.6, 0.1), d$g06 == "b",
      azar < ifelse(d$g05 == d$g06, 0.7, 0.1), reparto, !reparto,
      seq_len(nrow(d)) <= 100L
    )
    for (j in sample(length(faltas), 5L)) {
      d <- .ta_con_ausencias(d, faltas[[j]], paste0("y", j))
    }
    pocos <- .ta_perfil(d, topes = con(3L))
    todos <- .ta_perfil(d, topes = con(1000L))
    tienen <- function(p) {
      h <- p$hallazgos[p$hallazgos$tipo_hallazgo %in% .ta_tipos, , drop = FALSE]
      sort(paste(h$columna, h$tipo_hallazgo))
    }
    distintos <- distintos + !identical(tienen(pocos), tienen(todos))
    for (cambios in list(.ta_cambios(pocos, todos), .ta_cambios(todos, pocos))) {
      expect_identical(setdiff(cambios, c("no_comparable", "no_evaluado")), character(),
                       info = paste("semilla", semilla))
    }
  }
  expect_gt(distintos, 4L)
})

test_that("el determinante que pierde con todas las pruebas puede dejarle el hallazgo a otro", {
  skip_on_cran()
  # `d01` separa mas que `d02` sobre menos filas: con las pruebas que entran en
  # el tope de parejas pasa la correccion y gana; con todas no pasa, y queda
  # `d02`, que cuenta 125 de 500 y no 69 de 128.
  set.seed(511)
  n <- 500L
  d <- data.frame(
    d01 = c(rep("P", 49L), rep("Q", 20L), rep(NA, 31L), rep("P", 15L), rep("Q", 44L),
            rep(NA, n - 159L)),
    d02 = rep(c("A", "B"), each = 250L)
  )
  for (k in 3:30) d[[sprintf("d%02d", k)]] <- sample(c("X", "Y"), n, TRUE)
  d$y <- 1
  d$y[c(1:100, 251:275)] <- NA
  # Otra entrega con cuatro columnas mas: son mas pruebas, y `y` es la misma.
  otra <- d
  for (k in 1:4) {
    otra[[paste0("extra", k)]] <- as.numeric(seq_len(n))
    otra[[paste0("extra", k)]][sample(n, 40L)] <- NA
  }
  cuenta <- function(p) {
    h <- p$hallazgos[p$hallazgos$columna %in% "y" &
                       p$hallazgos$tipo_hallazgo == "ausencia_dependiente", ]
    c(h$n_afectados, h$n_evaluados)
  }
  antes <- .ta_perfil(d)
  entera <- .ta_perfil(d, list(.max_pares_interaccion_ausencia = 100000L))
  despues <- .ta_perfil(otra)
  expect_equal(cuenta(antes), c(69, 128))
  expect_equal(cuenta(entera), c(125, 500))
  expect_equal(cuenta(despues), c(125, 500))
  for (p in list(entera, despues)) {
    p$meta$fecha_hora <- as.POSIXct("2026-02-01", tz = "UTC")
    r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(antes, p))))
    r <- r[r$columna %in% "y" &
             r$aspecto %in% c("hallazgo", "conteo_hallazgo", "severidad_hallazgo"), ]
    expect_identical(unique(as.character(r$cambio)), "no_comparable")
  }
})

test_that("un tope de cero deja todo afuera y no nada", {
  skip_on_cran()
  n <- 400L
  set.seed(9)
  d <- data.frame(d1 = sample(c("A", "B"), n, TRUE), d2 = sample(c("A", "B"), n, TRUE),
                  z = sample(1:9, n, TRUE), w = sample(1:9, n, TRUE))
  # `y` falta segun las dos juntas y ninguna sola; `e`, siempre con `d1`; `z` y
  # `w`, en las mismas filas.
  d$y <- ifelse(d$d1 == d$d2 & stats::runif(n) < 0.95, NA, seq_len(n))
  d$e <- ifelse(d$d1 == "A", NA, seq_len(n))
  d[sample(n, 60L), c("z", "w")] <- NA
  entero <- .ta_perfil(d)
  expect_true(all(.ta_tipos %in% entero$hallazgos$tipo_hallazgo))
  topes <- c(".max_columnas_ausencia_estructural", ".max_determinantes_ausencia",
             ".max_columnas_conjuntos", ".max_columnas_dependiente",
             ".max_determinantes_dependiente", ".max_pares_interaccion_ausencia")
  for (tope in topes) {
    cortado <- .ta_perfil(d, stats::setNames(list(0L), tope))
    expect_true(sub(".", "", tope, fixed = TRUE) %in%
                  cortado$cobertura_diagnosticos$dependencia, label = tope)
    for (par in list(list(cortado, entero), list(entero, cortado))) {
      cambios <- .ta_cambios(par[[1L]], par[[2L]])
      expect_false(any(cambios %in% c("aparecido", "resuelto")), label = tope)
    }
  }
})

test_that("una columna omitida que cambia de estado frena solo lo que depende de ella", {
  skip_on_cran()
  # 42 columnas con faltantes, sin cambiar ningun tope: `c41` y `c42` faltan en
  # las mismas filas y quedan afuera de los faltantes conjuntos. El bloque que
  # forman no se ve, y con eso se frenaba la ausencia de toda la tabla.
  n <- 700L
  set.seed(11)
  g <- sample(c("a", "b", "c"), n, TRUE)
  azar <- stats::runif(n)
  d <- data.frame(g = g, stringsAsFactors = FALSE)
  for (k in 1:40) {
    d[[sprintf("c%02d", k)]] <- ifelse(stats::runif(n) < 0.1, NA, 1)
  }
  bloque <- seq_len(n) %in% sample(n, 100L)
  d$c41 <- ifelse(bloque, NA, 1)
  d$c42 <- d$c41
  depende <- d
  depende$c03 <- ifelse(azar < ifelse(g == "a", 0.7, 0.1), NA, 1)
  estructural <- d
  estructural$c05 <- ifelse(g == "a", NA, 1)
  antes <- .ta_perfil(d)
  expect_true("max_columnas_conjuntos" %in% antes$cobertura_diagnosticos$dependencia)
  expect_false("c41,c42" %in% antes$hallazgos$columna)
  con_dependencia <- .ta_perfil(depende)
  con_regla <- .ta_perfil(estructural)
  expect_identical(.ta_cambios(antes, con_dependencia)[["c03 ausencia_dependiente"]],
                   "aparecido")
  expect_identical(.ta_cambios(con_dependencia, antes)[["c03 ausencia_dependiente"]],
                   "resuelto")
  expect_identical(
    .ta_cambios(antes, con_regla)[["c05 posible_ausencia_estructural"]], "aparecido"
  )
  # Lo de la columna omitida no se afirma: sin el tope un bloque la cubre, y su
  # ausencia no se busca en otra.
  la_omitida <- d
  la_omitida$c41 <- la_omitida$c42 <-
    ifelse(seq_len(n) %in% which(g == "a")[1:150], NA, 1)
  con_omitida <- .ta_perfil(la_omitida)
  for (par in list(list(antes, con_omitida), list(con_omitida, antes))) {
    cambios <- .ta_cambios(par[[1L]], par[[2L]])
    de_ella <- cambios[grepl("c41|c42", names(cambios))]
    expect_false(any(de_ella %in% c("aparecido", "resuelto")))
  }
  # Y la misma tabla con los topes y sin ellos no tiene diferencias.
  libre <- stats::setNames(as.list(rep(1000L, 6L)), c(
    ".max_columnas_ausencia_estructural", ".max_determinantes_ausencia",
    ".max_columnas_conjuntos", ".max_columnas_dependiente",
    ".max_determinantes_dependiente", ".max_pares_interaccion_ausencia"
  ))
  for (x in list(la_omitida, depende)) {
    entera <- .ta_perfil(x, libre)
    cortada <- .ta_perfil(x)
    for (cambios in list(.ta_cambios(cortada, entera), .ta_cambios(entera, cortada))) {
      expect_false(any(cambios %in% c("aparecido", "resuelto")))
    }
  }
})
