# Una politica de `perfilar()` con fila propia decide que hallazgos se emiten.
# Si los dos perfiles no se calcularon con la misma, la fila de configuracion
# lo dice, y lo que esa politica decide no se afirma: un hallazgo que esta en
# un solo perfil, o cuya severidad o cuenta cambio, sale `no_comparable` con
# sus dos valores. Con los mismos datos, nada se resolvio ni aparecio.

.politica_perfil <- function(datos, fecha, ...) {
  suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.POSIXct(fecha, tz = "UTC"),
    analizar_dependencias = FALSE, ...
  )))
}

.politica_comparar <- function(a, b) {
  as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
}

.politica_filas <- function(r, tipo) {
  r[r$aspecto == "hallazgo" &
      (r$valor_anterior %in% tipo | r$valor_actual %in% tipo), , drop = FALSE]
}

.politica_ciudades <- function() {
  data.frame(
    id = seq_len(400L),
    ciudad = c(rep("Montevideo", 380L), rep("MONTEVIDEO", 20L)),
    stringsAsFactors = FALSE
  )
}

test_that("apagar la normalizacion no resuelve los casi duplicados que siguen", {
  skip_on_cran()
  d <- .politica_ciudades()
  con <- .politica_perfil(d, "2026-01-01", normalizar = TRUE)
  sin <- .politica_perfil(d, "2026-02-01", normalizar = FALSE)
  # El dato: la normalizacion es la que encuentra la variante.
  expect_true("casi_duplicados_vocabulario" %in% con$hallazgos$tipo_hallazgo)
  expect_false("casi_duplicados_vocabulario" %in% sin$hallazgos$tipo_hallazgo)
  r <- .politica_comparar(con, sin)
  expect_true(any(r$aspecto == "configuracion_normalizacion"))
  fila <- .politica_filas(r, "casi_duplicados_vocabulario")
  expect_identical(nrow(fila), 1L)
  expect_identical(as.character(fila$cambio), "no_comparable")
  expect_identical(as.character(fila$severidad), "sospechoso")
  expect_identical(fila$valor_anterior, "casi_duplicados_vocabulario")
  expect_match(fila$descripcion, "configuracion_normalizacion", fixed = TRUE)
  # Al reves, encenderla no hace aparecer la variante: sale con su severidad.
  r2 <- .politica_comparar(
    .politica_perfil(d, "2026-01-01", normalizar = FALSE),
    .politica_perfil(d, "2026-02-01", normalizar = TRUE)
  )
  fila2 <- .politica_filas(r2, "casi_duplicados_vocabulario")
  expect_identical(as.character(fila2$cambio), "no_comparable")
  sev <- as.character(con$hallazgos$severidad[
    con$hallazgos$tipo_hallazgo == "casi_duplicados_vocabulario"
  ])
  expect_identical(as.character(fila2$severidad), sev)
  expect_identical(fila2$valor_actual, "casi_duplicados_vocabulario")
})

test_that("distinguir mayusculas o no no resuelve un patron raro", {
  skip_on_cran()
  set.seed(11)
  d <- data.frame(
    id = seq_len(400L),
    ciudad = sample(c("Montevideo", "Salto", "Rivera"), 400L, TRUE),
    stringsAsFactors = FALSE
  )
  d$ciudad[1:20] <- "MONTEVIDEO"
  si <- .politica_perfil(d, "2026-01-01", distinguir_mayusculas = TRUE)
  no <- .politica_perfil(d, "2026-02-01", distinguir_mayusculas = FALSE)
  expect_true("patron_raro" %in% si$hallazgos$tipo_hallazgo)
  expect_false("patron_raro" %in% no$hallazgos$tipo_hallazgo)
  r <- .politica_comparar(si, no)
  expect_true(any(r$aspecto == "configuracion_patrones"))
  fila <- .politica_filas(r, "patron_raro")
  expect_identical(as.character(fila$cambio), "no_comparable")
  expect_identical(as.character(fila$severidad), "sospechoso")
  r2 <- .politica_comparar(
    .politica_perfil(d, "2026-01-01", distinguir_mayusculas = FALSE),
    .politica_perfil(d, "2026-02-01", distinguir_mayusculas = TRUE)
  )
  expect_identical(
    as.character(.politica_filas(r2, "patron_raro")$cambio), "no_comparable"
  )
})

test_that("una politica de ausencia que cambia no agrava ni resuelve sobre los mismos datos", {
  skip_on_cran()
  d <- data.frame(valor = c(-9, 1:19))
  r <- .politica_comparar(
    .politica_perfil(d, "2026-01-01"),
    .politica_perfil(d, "2026-02-01", sentinelas_numericos = -9)
  )
  expect_true(any(r$aspecto == "configuracion_sentinelas_numericos"))
  h <- r[r$aspecto %in% c("hallazgo", "severidad_hallazgo", "conteo_hallazgo"), ,
         drop = FALSE]
  expect_gt(nrow(h), 0L)
  expect_true(all(as.character(h$cambio) == "no_comparable"))
  # Un centinela de fecha declarado en una sola corrida.
  f <- data.frame(fecha = c("2020-01-01", "0001-01-01"), stringsAsFactors = FALSE)
  r2 <- .politica_comparar(
    .politica_perfil(f, "2026-01-01", centinelas_fecha = "0001-01-01"),
    .politica_perfil(f, "2026-02-01", centinelas_fecha = "1970-01-01")
  )
  fila <- .politica_filas(r2, "fecha_centinela")
  expect_identical(nrow(fila), 1L)
  expect_identical(as.character(fila$cambio), "no_comparable")
  expect_identical(as.character(fila$severidad), "sospechoso")
})

test_that("ninguna politica con fila propia afirma un hallazgo sobre los mismos datos", {
  skip_on_cran()
  # La guarda de la lista: cada politica movida sobre datos fijos, en los dos
  # sentidos. Si una politica cambia un hallazgo que su `condiciona` no
  # nombra, la comparacion lo afirma y esta prueba lo ve. Lo que se encendio
  # o se declaro sigue su regla (sale `aparecido` y lo dice), y lo que se dejo
  # de evaluar sale `no_evaluado`.
  n <- 120L
  d <- data.frame(
    id = seq_len(n),
    ciudad = rep(c("Montevideo", "Salto", "Paysandu", "montevideo",
                   "Montevideo ", "MONTEVIDEO"), c(70, 20, 16, 4, 4, 6)),
    depto = rep(c("Canelones", "Canelons"), n / 2),
    monto = round(100 + (seq_len(n) * 37) %% 101, 2),
    estado = rep(c("activo", "baja", "activo", "N/D"), n / 4),
    stringsAsFactors = FALSE
  )
  d$monto[1:4] <- c(0, -5, -1, 5000)
  d$conyuge <- ifelse(seq_len(n) %% 2 == 0, "x", NA)
  d$fecha <- format(as.Date("2020-01-01") + seq_len(n))
  d$fecha[1:3] <- "1900-01-01"
  movidas <- list(
    list(normalizar = FALSE), list(normalizar = "amplio"),
    list(normalizar = list(ciudad = FALSE)),
    list(distinguir_mayusculas = FALSE), list(expandir = TRUE),
    list(max_patrones = 1L),
    list(dominios = list(monto = list(minimo = 0, maximo = 200))),
    list(dominios = FALSE),
    list(columnas_opcionales = "conyuge"),
    list(aplicabilidad = list(depto = ~ ciudad != "Salto")),
    list(sentinelas_numericos = c(-1, 0)), list(sentinelas_numericos = numeric()),
    list(cadenas_ausencia = "baja"),
    list(centinelas_fecha = "1900-01-01"),
    list(proteger_datos_personales = TRUE)
  )
  registro <- lupa:::.ARGUMENTOS_PERFIL_DERIVA
  politicas <- names(registro)[vapply(
    registro, function(x) "politica" %in% x$clase, logical(1L)
  )]
  # Toda politica declara lo que decide.
  for (argumento in politicas) {
    expect_false(is.null(registro[[argumento]]$condiciona), info = argumento)
  }
  base <- function(fecha) .politica_perfil(d, fecha)
  for (movida in movidas) {
    info <- paste(deparse(movida), collapse = "")
    movido <- function(fecha) do.call(.politica_perfil, c(list(d, fecha), movida))
    for (r in list(.politica_comparar(base("2026-01-01"), movido("2026-02-01")),
                   .politica_comparar(movido("2026-01-01"), base("2026-02-01")))) {
      h <- r[r$aspecto %in% c("hallazgo", "severidad_hallazgo", "conteo_hallazgo"), ,
             drop = FALSE]
      encendido <- h$cambio == "aparecido" &
        grepl("no evaluaba", h$descripcion, fixed = TRUE)
      afirmado <- !as.character(h$cambio) %in% c("no_comparable", "no_evaluado") &
        !encendido
      expect_identical(
        paste(h$columna[afirmado], h$aspecto[afirmado], h$cambio[afirmado]),
        character(), info = info
      )
    }
  }
})

test_that("con la misma configuracion, o fuera de lo que la politica decide, se afirma como siempre", {
  skip_on_cran()
  set.seed(5)
  d <- data.frame(
    id = seq_len(200L),
    valor = round(rnorm(200L, 50, 5), 1),
    opcional = ifelse(seq_len(200L) %% 3 == 0, NA, "x"),
    ciudad = c(rep("Montevideo", 190L), rep("MONTEVIDEO", 10L)),
    stringsAsFactors = FALSE
  )
  d$valor[1:3] <- c(500, 600, 700)
  limpio <- d
  limpio$valor[1:3] <- 50
  # La misma configuracion: el atipico que se arreglo sale resuelto.
  r <- .politica_comparar(
    .politica_perfil(d, "2026-01-01", normalizar = FALSE),
    .politica_perfil(limpio, "2026-02-01", normalizar = FALSE)
  )
  expect_identical(
    as.character(.politica_filas(r, "outliers")$cambio), "resuelto"
  )
  # Una politica por columnas que cambia en otra columna no toca este
  # hallazgo: declarar `opcional` no dice nada de los atipicos de `valor`.
  r2 <- .politica_comparar(
    .politica_perfil(d, "2026-01-01"),
    .politica_perfil(limpio, "2026-02-01", columnas_opcionales = "opcional")
  )
  expect_true(any(r2$aspecto == "configuracion_columnas_opcionales"))
  expect_identical(
    as.character(.politica_filas(r2, "outliers")$cambio), "resuelto"
  )
  # Un dominio que se infiere de los datos es lectura, no politica: arreglar
  # las fechas centinela cambia la regla inferida y el hallazgo se resuelve.
  f <- data.frame(
    desde = as.Date("2020-01-01") + 0:59,
    hasta = as.Date("2020-02-01") + 0:59
  )
  f$hasta[1:3] <- as.Date("9999-12-31")
  arreglada <- f
  arreglada$hasta[1:3] <- f$desde[1:3] + 30
  antes <- .politica_perfil(f, "2026-01-01")
  expect_true("fecha_centinela" %in% antes$hallazgos$tipo_hallazgo)
  r_f <- .politica_comparar(antes, .politica_perfil(arreglada, "2026-02-01"))
  expect_identical(
    as.character(.politica_filas(r_f, "fecha_centinela")$cambio), "resuelto"
  )
  # Y la de patrones no decide los atipicos.
  r3 <- .politica_comparar(
    .politica_perfil(d, "2026-01-01"),
    .politica_perfil(limpio, "2026-02-01", distinguir_mayusculas = FALSE)
  )
  expect_true(any(r3$aspecto == "configuracion_patrones"))
  expect_identical(
    as.character(.politica_filas(r3, "outliers")$cambio), "resuelto"
  )
})

test_that("lo que decide una regla de dominio son los hallazgos de dominio", {
  # La misma lista en dos lugares: la comparacion y el diagnostico.
  expect_setequal(
    lupa:::.ARGUMENTOS_PERFIL_DERIVA$dominios$condiciona,
    lupa:::.TIPOS_HALLAZGO_DOMINIO
  )
})
