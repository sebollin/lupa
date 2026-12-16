test_that("los topes que cambian la muestra explican la deriva de patrones", {
  testthat::skip_on_cran()
  n <- 62L
  datos <- data.frame(
    ciudad = rep("Montevideo", n),
    a = rep(1, n), b = rep(2, n), c = rep(3, n), d = rep(4, n),
    e = rep(5, n), f = rep(6, n), stringsAsFactors = FALSE
  )
  datos$ciudad[1:4] <- sprintf("%04d", 1:4)
  fecha <- as.POSIXct("2026-01-01", tz = "UTC")
  base <- suppressWarnings(perfilar(
    datos, fecha = fecha, analizar_dependencias = FALSE
  ))
  movido <- suppressWarnings(perfilar(
    datos, fecha = fecha + 60, max_celdas_muestra = 200,
    analizar_dependencias = FALSE
  ))

  expect_identical(as.integer(movido$meta$muestra_efectiva), 28L)
  hallazgo <- movido$hallazgos[
    movido$hallazgos$tipo_hallazgo == "patron_raro" &
      movido$hallazgos$columna == "ciudad", , drop = FALSE
  ]
  expect_equal(nrow(hallazgo), 1L)
  deriva <- suppressWarnings(comparar_perfiles(base, movido))
  expect_true(any(deriva$aspecto == "configuracion_patrones"))
  expect_true(any(
    deriva$aspecto == "hallazgo" & deriva$valor_actual == "patron_raro"
  ))
})

test_that("una tabla que pasa de `muestra` filas a una mas sigue comparando patrones", {
  testthat::skip_on_cran()
  fecha <- as.POSIXct("2026-01-01", tz = "UTC")
  base <- data.frame(codigo = sprintf("AB-%03d", seq_len(200L)),
                     stringsAsFactors = FALSE)
  # La fila nueva tiene otra forma y tiene que entrar en la muestra de 200: se
  # busca entre valores de la misma forma uno que la huella elija.
  actual <- NULL
  for (i in seq_len(500L)) {
    nuevo <- paste(letters[c(i %% 26L + 1L, (i %/% 26L) %% 26L + 1L, 3L)],
                   collapse = "")
    prueba <- rbind(base, data.frame(codigo = nuevo, stringsAsFactors = FALSE))
    if (201L %in% lupa:::.indices_huella_tabla(prueba, 200L)$indices) {
      actual <- prueba
      break
    }
  }
  expect_false(is.null(actual))
  anterior <- suppressWarnings(perfilar(
    base, muestra = 200L, fecha = fecha, analizar_dependencias = FALSE
  ))
  posterior <- suppressWarnings(perfilar(
    actual, muestra = 200L, fecha = fecha + 60, analizar_dependencias = FALSE
  ))
  # La premisa: un lado se lee entero y el otro es una muestra.
  expect_gte(as.numeric(anterior$meta$muestra_efectiva), 200)
  expect_lt(as.numeric(posterior$meta$muestra_efectiva), 201)
  deriva <- suppressWarnings(comparar_perfiles(anterior, posterior))
  expect_false(any(deriva$aspecto == "configuracion_patrones"))
  expect_true(any(deriva$aspecto == "patron" & deriva$cambio == "aparecido"))
})

test_that("el mismo tope de bytes que recorta distinto en cada entrega no corta los patrones", {
  testthat::skip_on_cran()
  fecha <- as.POSIXct("2026-01-01", tz = "UTC")
  n <- 400L
  corta <- data.frame(codigo = sprintf("AB-%03d", seq_len(n)),
                      nota = sprintf("n%03d", seq_len(n)),
                      stringsAsFactors = FALSE)
  larga <- corta
  larga$nota <- paste0(larga$nota, strrep("x", 40L))
  tope <- as.numeric(utils::object.size(corta)) / 2
  anterior <- suppressWarnings(perfilar(
    corta, fecha = fecha, max_bytes_muestra = tope,
    analizar_dependencias = FALSE
  ))
  posterior <- suppressWarnings(perfilar(
    larga, fecha = fecha + 60, max_bytes_muestra = tope,
    analizar_dependencias = FALSE
  ))
  # La premisa: el tope recorta las dos, a tamanos distintos.
  efectiva_a <- as.numeric(anterior$meta$muestra_efectiva)
  efectiva_b <- as.numeric(posterior$meta$muestra_efectiva)
  expect_lt(efectiva_a, n)
  expect_lt(efectiva_b, n)
  expect_false(identical(efectiva_a, efectiva_b))
  deriva <- suppressWarnings(comparar_perfiles(anterior, posterior))
  expect_false(any(deriva$aspecto == "configuracion_patrones"))
})

.dtm_tabla <- function(n = 3000L) {
  data.frame(id = seq_len(n), codigo = sprintf("AB-%04d", seq_len(n)),
             bloque = rep(seq_len(n / 10L), each = 10L),
             stringsAsFactors = FALSE)
}

.dtm_perfil <- function(datos, minuto = 0, ...) {
  suppressWarnings(perfilar(
    datos, muestra = 1000L, analizar_dependencias = FALSE,
    fecha = as.POSIXct("2026-01-01", tz = "UTC") + minuto * 60, ...
  ))
}

test_that("un tope declarado distinto que no recorta no corta los patrones", {
  testthat::skip_on_cran()
  base <- .dtm_tabla()
  # Una fila de otra forma que la muestra de 1.000 ve: se busca entre filas.
  actual <- NULL
  for (fila in seq(7L, 3000L, by = 37L)) {
    prueba <- base
    prueba$codigo[fila] <- "zz99"
    if (fila %in% lupa:::.indices_huella_tabla(prueba, 1000L)$indices) {
      actual <- prueba
      break
    }
  }
  expect_false(is.null(actual))
  anterior <- .dtm_perfil(base, max_celdas_muestra = 1e6)
  posterior <- .dtm_perfil(actual, 1, max_celdas_muestra = 2e6)
  # La premisa: los dos muestrean 1.000 filas y ningun tope recorta.
  expect_equal(as.numeric(anterior$meta$muestra_efectiva), 1000)
  expect_equal(as.numeric(posterior$meta$muestra_efectiva), 1000)
  deriva <- suppressWarnings(comparar_perfiles(anterior, posterior))
  expect_false(any(deriva$aspecto == "configuracion_patrones"))
  expect_true(any(deriva$aspecto == "patron" &
                    deriva$cambio %in% c("aparecido", "no_comparable")))
  # El control: el mismo cambio de tope cuando si recorta sigue declarando.
  recortado <- .dtm_perfil(actual, 1, max_celdas_muestra = 1500)
  expect_lt(as.numeric(recortado$meta$muestra_efectiva), 1000)
  deriva_recorte <- suppressWarnings(comparar_perfiles(anterior, recortado))
  expect_true(any(deriva_recorte$aspecto == "configuracion_patrones"))
})

test_that("dos muestras elegidas con otra regla no comparan sus patrones", {
  testthat::skip_on_cran()
  base <- .dtm_tabla()
  anterior <- .dtm_perfil(base)
  sin_regla <- function(deriva) !any(deriva$aspecto == "configuracion_patrones")
  # Una columna agregada cambia la huella de cada fila.
  con_columna <- base
  con_columna$extra <- seq_len(nrow(base)) %% 7L
  deriva <- suppressWarnings(comparar_perfiles(anterior, .dtm_perfil(con_columna, 1)))
  fila <- deriva[deriva$aspecto == "configuracion_patrones", , drop = FALSE]
  expect_equal(nrow(fila), 1L)
  expect_match(fila$evidencia, "huella_v2 sobre bloque, codigo, id;", fixed = TRUE)
  expect_false(any(deriva$aspecto == "patron"))
  # Otra `clave`, tambien.
  por_id <- .dtm_perfil(base, clave = "id")
  por_bloque <- .dtm_perfil(base, 1, clave = "bloque")
  expect_false(sin_regla(suppressWarnings(comparar_perfiles(por_id, por_bloque))))
  # Un perfil sin `muestra_huella` -como los de la 0.1.2, que muestreaban por
  # posicion- contra uno nuevo.
  viejo <- anterior
  viejo$meta$muestra_huella <- NULL
  deriva_viejo <- suppressWarnings(comparar_perfiles(viejo, .dtm_perfil(base, 1)))
  fila_viejo <- deriva_viejo[deriva_viejo$aspecto == "configuracion_patrones", ,
                             drop = FALSE]
  expect_equal(nrow(fila_viejo), 1L)
  expect_match(fila_viejo$evidencia, "por posici", fixed = TRUE)
  # El control: la misma regla compara, y si un lado se lee entero la regla del
  # otro no cuenta.
  expect_true(sin_regla(suppressWarnings(comparar_perfiles(anterior, .dtm_perfil(base, 1)))))
  entera <- suppressWarnings(perfilar(
    base[seq_len(1000L), ], muestra = 1000L, analizar_dependencias = FALSE,
    fecha = as.POSIXct("2026-01-01", tz = "UTC")
  ))
  expect_true(sin_regla(suppressWarnings(comparar_perfiles(entera, .dtm_perfil(con_columna, 1)))))
})

test_that("dos muestras de SQLite con otra regla de huella no comparan sus patrones", {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  tabla <- data.frame(id = 1:3000, codigo = sprintf("A-%03d", 1:3000 %% 1000))
  DBI::dbWriteTable(con, "antes", tabla)
  tabla$codigo[tabla$id %% 3 == 0] <- "zz99"
  DBI::dbWriteTable(con, "ahora", tabla)
  perfil <- function(cual, fecha) {
    DBI::dbExecute(con, "DROP VIEW IF EXISTS t")
    DBI::dbExecute(con, paste("CREATE VIEW t AS SELECT * FROM", cual))
    suppressWarnings(suppressMessages(perfilar_dbi(
      con, "t", muestra = 200, clave = "id", fecha = as.POSIXct(fecha, tz = "UTC")
    )))
  }
  antes <- perfil("antes", "2026-01-01")
  ahora <- perfil("ahora", "2026-02-01")
  expect_identical(ahora$perfil_muestra$meta$muestra_huella$regla, "sqlite_v2")
  fila <- function(a, b) {
    r <- suppressWarnings(suppressMessages(comparar_perfiles(a, b)))
    # Ninguna de las dos muestras describe la tabla: los patrones no se afirman.
    expect_false(any(r$aspecto == "patron" &
                       !r$cambio %in% c("no_comparable", "no_evaluado")))
    r[r$aspecto == "configuracion_patrones", , drop = FALSE]
  }
  # El control: con la misma regla y la misma clave son las mismas filas.
  expect_identical(nrow(fila(antes, ahora)), 0L)
  # Una version que no registraba la regla elegia otras filas con la misma clave.
  antes$perfil_muestra$meta$muestra_huella$regla <- NULL
  otra <- fila(antes, ahora)
  expect_identical(nrow(otra), 1L)
  expect_identical(as.character(otra$cambio), "no_comparable")
  expect_match(otra$evidencia, "sin registrar", fixed = TRUE)
  expect_match(otra$evidencia, "sqlite_v2", fixed = TRUE)
})

test_that("lo que no decidio cuantas filas entraron no corta los patrones", {
  testthat::skip_on_cran()
  base <- .dtm_tabla()
  # Una fila de otra forma entre las 500 primeras de la huella: la ve cualquier
  # muestra de 500 filas o mas.
  actual <- NULL
  for (fila in seq(11L, 3000L, by = 41L)) {
    prueba <- base
    prueba$codigo[fila] <- "zz99"
    if (fila %in% lupa:::.indices_huella_tabla(prueba, 500L)$indices) {
      actual <- prueba
      break
    }
  }
  expect_false(is.null(actual))
  sin_fila <- function(anterior, posterior) {
    deriva <- suppressWarnings(comparar_perfiles(anterior, posterior))
    !any(deriva$aspecto == "configuracion_patrones") &&
      any(deriva$aspecto == "patron" &
            deriva$cambio %in% c("aparecido", "no_comparable"))
  }
  # Recortan los bytes: un tope de celdas distinto, que permitiria 999 filas,
  # no decide.
  bytes <- as.numeric(utils::object.size(base[seq_len(800L), ]))
  a <- .dtm_perfil(base, max_bytes_muestra = bytes)
  b <- .dtm_perfil(actual, 1, max_bytes_muestra = bytes, max_celdas_muestra = 2997)
  expect_lt(as.numeric(a$meta$muestra_efectiva), 999)
  expect_lt(as.numeric(b$meta$muestra_efectiva), 999)
  expect_true(sin_fila(a, b))
  # Dos topes de celdas que dejan las mismas filas.
  c1 <- .dtm_perfil(base, max_celdas_muestra = 2100)
  c2 <- .dtm_perfil(actual, 1, max_celdas_muestra = 2102)
  expect_equal(as.numeric(c1$meta$muestra_efectiva), 700)
  expect_equal(as.numeric(c2$meta$muestra_efectiva), 700)
  expect_true(sin_fila(c1, c2))
  # `muestra` 1000 contra `Inf`, con un tope de celdas que deja 1.000 filas.
  m1 <- .dtm_perfil(base, max_celdas_muestra = 3000)
  m2 <- suppressWarnings(perfilar(
    actual, muestra = Inf, max_celdas_muestra = 3000,
    analizar_dependencias = FALSE,
    fecha = as.POSIXct("2026-01-01", tz = "UTC") + 60
  ))
  expect_equal(as.numeric(m2$meta$muestra_efectiva), 1000)
  expect_true(sin_fila(m1, m2))
  # El control: un tope de celdas que deja otras filas sigue declarando.
  c3 <- .dtm_perfil(actual, 1, max_celdas_muestra = 1800)
  deriva <- suppressWarnings(comparar_perfiles(c1, c3))
  expect_true(any(deriva$aspecto == "configuracion_patrones"))
})
