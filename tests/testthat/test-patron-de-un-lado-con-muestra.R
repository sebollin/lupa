# Un patron que esta en una sola lectura, con muestra: si las dos lecturas prueban el
# cambio de las tablas sale `modificado` -`aparecido` o `desaparecido` solo si el lado
# que no lo tiene leyo su tabla entera-, y si no, `no_comparable` sin ser un `error`.
testthat::skip_on_cran()

.pul_perfil <- function(d, muestra, fecha) {
  suppressMessages(suppressWarnings(perfilar(d, muestra = muestra, fecha = fecha)))
}

.pul_patrones <- function(a, b) {
  x <- as.data.frame(suppressMessages(comparar_perfiles(a, b)))
  x[x$aspecto == "patron", c("cambio", "severidad", "valor_anterior", "valor_actual")]
}

test_that("un codigo que cambia de forma en todas sus filas se afirma con muestra", {
  n <- 2200L
  antes <- data.frame(id = seq_len(n), cod = sprintf("AB-%04d", seq_len(n)))
  despues <- data.frame(id = seq_len(n), cod = sprintf("%04d/AB", seq_len(n)))
  for (muestra in c(100L, 500L, 2000L)) {
    x <- .pul_patrones(
      .pul_perfil(antes, muestra, "2026-01-15"),
      .pul_perfil(despues, muestra, "2026-02-15")
    )
    # Las dos lecturas dejaron filas sin leer: se prueba que el formato cambio, no
    # que el viejo falte de la tabla nueva.
    expect_identical(x$cambio, c("modificado", "modificado"))
    expect_true(all(x$severidad == "error"), info = as.character(muestra))
  }
})

test_that("la misma tabla en otro orden no afirma ningun patron", {
  set.seed(7)
  n <- 2200L
  forma <- sample(c("AB-%04d", "%04d/AB", "X%05d"), n, TRUE, c(0.9, 0.08, 0.02))
  d <- data.frame(id = seq_len(n), cod = vapply(seq_len(n), function(i) {
    sprintf(forma[[i]], i)
  }, character(1L)))
  otra <- d[sample(n), ]
  otra$id <- seq_len(n)
  x <- .pul_patrones(.pul_perfil(d, 100L, "2026-01-15"), .pul_perfil(otra, 100L, "2026-02-15"))
  expect_false(any(x$cambio %in% c("aparecido", "desaparecido", "modificado")))
})

test_that("un patron que una muestra chica no prueba no es un error", {
  # La anterior se lee entera: la mitad de sus 60 filas tiene el patron. La nueva se
  # lee de a 10 filas, y que no lo vea no prueba que su tabla tenga menos.
  antes <- data.frame(id = 1:60, cod = sprintf("AB-%04d", 1:60))
  antes$cod[1:30] <- sprintf("Z%05d", 1:30)
  despues <- data.frame(id = 1:2200, cod = sprintf("AB-%04d", 1:2200))
  x <- .pul_patrones(.pul_perfil(antes, 10L, "2026-01-15"), .pul_perfil(despues, 10L, "2026-02-15"))
  expect_identical(nrow(x), 2L)
  expect_identical(x$cambio, c("no_comparable", "no_comparable"))
  expect_identical(as.character(x$severidad), c("sospechoso", "sospechoso"))
})

test_that("un formato que queda en filas sin leer cambia, no desaparece", {
  n <- 100000L
  forma <- function(con) {
    d <- data.frame(id = seq_len(n), cod = sprintf("AB-%04d", seq_len(n) %% 9999L))
    d$cod[con] <- sprintf("%04d/ZZ", con %% 9999L)
    d
  }
  vieja <- forma(seq(1L, n, by = 3L))
  # Dos filas sin migrar, que la muestra de la nueva no trae.
  nueva <- forma(c(50000L, 70001L))
  a <- .pul_perfil(vieja, 1000L, "2026-01-15")
  b <- .pul_perfil(nueva, 1000L, "2026-02-15")
  x <- .pul_patrones(a, b)
  x <- x[x$valor_anterior %in% "9+/A+", ]
  expect_identical(x$cambio, "modificado")
  expect_identical(x$valor_actual, "9+/A+")
  expect_identical(as.character(x$severidad), "error")
  # Al reves: el formato que estaba en dos filas de la vieja aparece en la nueva.
  x <- .pul_patrones(.pul_perfil(nueva, 1000L, "2026-01-15"), .pul_perfil(vieja, 1000L, "2026-02-15"))
  x <- x[x$valor_actual %in% "9+/A+", ]
  expect_identical(x$cambio, "modificado")
  expect_identical(x$valor_anterior, "9+/A+")
})

test_that("con la misma proporcion, un cambio se afirma en falso a lo sumo al nivel", {
  # La vieja tiene 4 de 10.500 filas con un formato y la nueva 8 de 20.000; las dos se
  # leen de a 10.000. La vieja es casi su tabla entera: su cota es casi un hecho.
  cambio <- lupa:::.cambio_de_la_tabla_deriva
  m <- 10000L
  lectura_a <- list(leidos = m, sin_leer = 500L)
  lectura_b <- list(leidos = m, sin_leer = 10000L)
  falsa <- 0
  for (ka in 0:4) for (kb in 0:8) {
    p <- stats::dhyper(ka, 4L, 10500L - 4L, m) * stats::dhyper(kb, 8L, 20000L - 8L, m)
    if (ka / m <= kb / m) next
    baja <- cambio(
      list(minimo = ka / m, maximo = ka / m), list(minimo = kb / m, maximo = kb / m),
      (kb - ka) / m, lectura_a, lectura_b
    )
    if (isTRUE(baja$probado)) falsa <- falsa + p
  }
  expect_lte(falsa, stats::pnorm(-lupa:::.Z_RUIDO_DERIVA))
})

test_that("la muestra de una base no se toma por su tabla entera", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  n <- 20000L
  d <- data.frame(id = seq_len(n), cod = sprintf("AB-%04d", seq_len(n) %% 9999L))
  DBI::dbWriteTable(con, "t", d)
  p <- suppressMessages(suppressWarnings(perfilar_dbi(
    con, "t", muestra = 1000L, clave = "id", fecha = "2026-01-15"
  )))
  m <- p$perfil_muestra
  expect_lt(as.numeric(m$meta$muestra_efectiva), n)
  i <- match("cod", m$columnas$columna)
  lectura <- lupa:::.patrones_columna_deriva(m, i, "cod")$lectura
  expect_identical(as.numeric(lectura$sin_leer), n - as.numeric(m$meta$muestra_efectiva))
  # Si la muestra no sabe cuantas filas tiene su tabla, no se prueba nada de ella.
  m$meta$filas_totales_fuente <- NA_real_
  if (is.list(m$meta$origen_dbi$muestreo)) {
    m$meta$origen_dbi$muestreo$filas_totales_fuente <- NA_real_
  }
  if (is.list(m$meta$muestreo)) m$meta$muestreo$filas_totales_fuente <- NA_real_
  lectura <- lupa:::.patrones_columna_deriva(m, i, "cod")$lectura
  expect_identical(lectura$sin_leer, Inf)
  prueba <- lupa:::.cambio_de_la_tabla_deriva(
    list(minimo = 0.5, maximo = 0.5), list(minimo = 0, maximo = 0), -0.5,
    list(leidos = 1000, sin_leer = 0), lectura
  )
  expect_false(prueba$probado)
})

test_that("un cambio de un lado que no llega al umbral no se afirma", {
  # La vieja tiene el formato en 3 de 20.000 filas, fuera de su muestra, y la nueva
  # en el 3 %: la tabla entera no da fila, porque el cambio no llega a
  # `umbral_cambio`. Con muestra tampoco se afirma, ni como `aparecido` ni como
  # `modificado`.
  n <- 20000L
  forma <- function(con) {
    con <- as.integer(con)
    d <- data.frame(id = seq_len(n), cod = sprintf("AB-%04d", seq_len(n) %% 9999L))
    d$cod[con] <- sprintf("%04d/ZZ", con %% 9999L)
    d
  }
  vieja <- forma(seq(7L, n, length.out = 3L))
  nueva <- forma(seq(1L, n, length.out = 600L))
  entera <- .pul_patrones(
    .pul_perfil(vieja, Inf, "2026-01-15"), .pul_perfil(nueva, Inf, "2026-02-15")
  )
  expect_equal(nrow(entera), 0L)
  x <- .pul_patrones(
    .pul_perfil(vieja, 1000L, "2026-01-15"), .pul_perfil(nueva, 1000L, "2026-02-15")
  )
  expect_false(any(x$cambio %in% c("aparecido", "desaparecido", "modificado")))
  expect_false(any(as.character(x$severidad) == "error"))
})
