# Un hallazgo que la version del otro perfil no sabia buscar no se afirma:
# comparar un perfil guardado por la 0.1.2 con uno nuevo de la misma tabla daba
# una fila `aparecido` por cada diagnostico agregado despues.

.hb_perfil <- function(datos, fecha, ...) {
  suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.POSIXct(fecha, tz = "UTC"), nombre = "t",
    proteger_datos_personales = FALSE, ...
  )))
}

# El perfil como lo guardaba una version que no registraba que buscaba: sin el
# campo, con su version y sin los hallazgos que no conocia.
.hb_de_version <- function(p, version) {
  p$meta$hallazgos_buscados <- NULL
  p$meta$version <- version
  p$hallazgos <- p$hallazgos[
    p$hallazgos$tipo_hallazgo %in% lupa:::.hallazgos_buscados_por(p), , drop = FALSE
  ]
  p
}

.hb_filas <- function(a, b) {
  r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
  r[r$aspecto == "hallazgo", , drop = FALSE]
}

.hb_datos <- function() {
  datos <- data.frame(
    f = c(format(as.Date("2024-01-01") + 0:57), "2090-01-01", "2024-02-31"),
    x = c(sprintf("p%02d", 1:40), rep(NA, 20L)),
    y = c(sprintf("q%02d", 1:40), rep(NA, 20L)),
    z = c(rep("si", 59L), NA),
    stringsAsFactors = FALSE
  )
  datos[60L, ] <- NA
  datos
}

test_that("el perfil registra todos los hallazgos que el paquete emite", {
  p <- .hb_perfil(data.frame(x = 1:3), "2026-01-01")
  buscados <- p$meta$hallazgos_buscados
  expect_type(buscados, "character")
  expect_identical(anyDuplicated(buscados), 0L)
  # Las dos listas se atan a lo que emite el codigo en
  # `test-deriva-lectura-otra-muestra.R`.
  expect_setequal(buscados, c(lupa:::.TIPOS_HALLAZGO_COLUMNA_ENTERA_DERIVA,
                              lupa:::.TIPOS_HALLAZGO_MUESTRA_DERIVA))
  # La tabla de las versiones viejas no nombra dos veces el mismo.
  expect_identical(anyDuplicated(unlist(lupa:::.HALLAZGOS_POR_VERSION)), 0L)
})

test_that("lo que buscaba un perfil sale de lo que registra o de su version", {
  por <- function(version, ...) {
    lupa:::.hallazgos_buscados_por(list(meta = list(version = version, ...)))
  }
  expect_length(por("0.1.2"), 60L)
  expect_length(por("0.1.2.9000"), 76L)
  expect_identical(setdiff(por("0.1.2"), por("0.1.1")), "relacion_funcional_columnas")
  expect_identical(por("0.1.0"), por("0.1.1"))
  expect_false(any(c("fecha_futura", "filas_vacias") %in% por("0.1.2")))
  # Una version que registra el campo no se lee de la tabla.
  expect_identical(por("0.1.2", hallazgos_buscados = "faltantes"), "faltantes")
  # Sin version, o con una que no se lee, los de la ultima que no registraba.
  expect_length(lupa:::.hallazgos_buscados_por(list(meta = list())), 76L)
  expect_length(por("local"), 76L)
})

test_that("un hallazgo que la otra version no buscaba no aparece ni se resuelve", {
  skip_on_cran()
  datos <- .hb_datos()
  nuevo <- .hb_perfil(datos, "2026-02-01")
  viejo <- .hb_de_version(.hb_perfil(datos, "2026-01-01"), "0.1.2")
  agregados <- unique(setdiff(nuevo$hallazgos$tipo_hallazgo,
                              lupa:::.hallazgos_buscados_por(viejo)))
  expect_true(all(c("fecha_futura", "faltantes_conjuntos", "filas_vacias") %in% agregados))
  r <- .hb_filas(viejo, nuevo)
  # Los mismos datos: ninguno se afirma, y todos siguen saliendo.
  expect_setequal(r$valor_actual, agregados)
  expect_identical(unique(as.character(r$cambio)), "no_comparable")
  expect_match(r$descripcion, "versi\u00f3n del paquete que no buscaba este hallazgo \\(0\\.1\\.2\\)")
  # Ni es un `error`, aunque el hallazgo lo sea en el perfil: `filas_vacias`.
  expect_true("error" %in% nuevo$hallazgos$severidad[
    nuevo$hallazgos$tipo_hallazgo == "filas_vacias"
  ])
  expect_false(any(r$severidad == "error"))
  # Al reves -el segundo perfil hecho con la version vieja- no se resolvieron.
  despues <- .hb_de_version(.hb_perfil(datos, "2026-03-01"), "0.1.2")
  r <- .hb_filas(nuevo, despues)
  expect_setequal(r$valor_anterior, agregados)
  expect_false(any(r$cambio %in% c("resuelto", "aparecido")))
  # Entre dos de la misma version, nada.
  expect_identical(nrow(.hb_filas(.hb_perfil(datos, "2026-01-01"), nuevo)), 0L)
})

test_that("un hallazgo que la 0.1.2 buscaba y es nuevo de verdad sigue apareciendo", {
  skip_on_cran()
  datos <- .hb_datos()
  otros <- datos
  otros$z[1:5] <- "a&amp;b"
  otros$z[6:30] <- NA
  viejo <- .hb_de_version(.hb_perfil(datos, "2026-01-01"), "0.1.2")
  nuevo <- .hb_perfil(otros, "2026-02-01")
  r <- .hb_filas(viejo, nuevo)
  nuevas <- r[r$cambio == "aparecido", ]
  expect_true(all(c("entidades_html", "faltantes") %in% nuevas$valor_actual[nuevas$columna == "z"]))
  # Lo mismo que entre dos perfiles nuevos, salvo lo que no buscaba.
  entre_nuevos <- .hb_filas(.hb_perfil(datos, "2026-01-01"), nuevo)
  clave <- function(x) paste(x$columna, x$valor_anterior, x$valor_actual)[
    x$cambio %in% c("aparecido", "resuelto")]
  conocidos <- entre_nuevos$valor_actual %in% lupa:::.hallazgos_buscados_por(viejo) |
    entre_nuevos$valor_anterior %in% lupa:::.hallazgos_buscados_por(viejo)
  expect_setequal(clave(r), clave(entre_nuevos[conocidos, ]))
})

test_that("la regla de una columna de la 0.1.2 no se resuelve porque hoy la cubre un bloque", {
  skip_on_cran()
  n <- 160L
  datos <- data.frame(
    habilitada = rep(c("SI", "NO"), each = n / 2L),
    importe = c(seq_len(n / 2L) + 0.25, rep(NA_real_, n / 2L)),
    codigo = c(rep(c("AB", "CD", "EF", "GH"), length.out = n / 2L),
               rep(NA_character_, n / 2L)),
    stringsAsFactors = FALSE
  )
  nuevo <- .hb_perfil(datos, "2026-02-01")
  expect_true("faltantes_conjuntos" %in% nuevo$hallazgos$tipo_hallazgo)
  # La 0.1.2 publicaba la regla de cada columna: la que da cada una sola.
  viejo <- .hb_de_version(.hb_perfil(datos, "2026-01-01"), "0.1.2")
  reglas <- lapply(c("importe", "codigo"), function(columna) {
    p <- .hb_perfil(datos[c("habilitada", columna)], "2026-01-01")
    p$hallazgos[p$hallazgos$tipo_hallazgo == "posible_ausencia_estructural", , drop = FALSE]
  })
  viejo$hallazgos <- do.call(rbind, c(list(viejo$hallazgos), reglas))
  expect_equal(sum(viejo$hallazgos$tipo_hallazgo == "posible_ausencia_estructural"), 2L)
  r <- .hb_filas(viejo, nuevo)
  r <- r[r$valor_anterior %in% "posible_ausencia_estructural", , drop = FALSE]
  expect_setequal(r$columna, c("importe", "codigo"))
  expect_identical(unique(as.character(r$cambio)), "no_comparable")
  expect_match(r$descripcion, "no buscaba faltantes conjuntos (0.1.2)", fixed = TRUE)
  # Sin bloque en el perfil nuevo, la regla que dejo de valer se resuelve.
  sin <- datos
  sin$importe <- seq_len(n) + 0.25
  sin$codigo <- "AB"
  r <- .hb_filas(viejo, .hb_perfil(sin, "2026-02-01"))
  r <- r[r$valor_anterior %in% "posible_ausencia_estructural", , drop = FALSE]
  expect_setequal(r$columna, c("importe", "codigo"))
  expect_identical(unique(as.character(r$cambio)), "resuelto")
})

test_that("una version que solo guardaba lo declarado dice que no se declaro nada", {
  skip_on_cran()
  datos <- .hb_datos()
  datos$fe <- as.Date("2024-01-01") + 0:59
  antes <- .hb_de_version(.hb_perfil(datos, "2026-01-01"), "0.1.2")
  antes$meta$centinelas_fecha <- NULL
  antes$meta$ausencias_por_columna <- NULL
  otros <- datos
  otros$x[1:40] <- NA
  ahora <- .hb_perfil(otros, "2026-02-01")
  filas <- function(a) {
    r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, ahora))))
    r[startsWith(r$aspecto, "configuracion_") & r$valor_anterior %in% "no_registrado", ]
  }
  expect_identical(nrow(filas(antes)), 0L)
  # Las que se declararon siguen siendo otra politica.
  con <- antes
  con$meta$centinelas_fecha <- "2024-01-05"
  r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(con, ahora))))
  expect_true("configuracion_centinelas_fecha" %in% r$aspecto)
  # Sin una version que lo explique, no se sabe.
  sin <- antes
  sin$meta$version <- NULL
  expect_gt(nrow(filas(sin)), 0L)
  # Y en un perfil que registra lo que busca, tampoco.
  sin <- .hb_perfil(datos, "2026-01-01")
  sin$meta$centinelas_fecha <- NULL
  expect_true("configuracion_centinelas_fecha" %in% filas(sin)$aspecto)
})
