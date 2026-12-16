# Lo que `duplicados_aproximados` no miro aunque haya corrido entero: LSH puede
# no ver un par cercano, `bloquear_por` no compara entre bloques, y el orden de
# las columnas es otro texto. Que un perfil no traiga el hallazgo no prueba que
# no estaba.

.de_perfil <- function(d, fecha, ...) {
  suppressWarnings(suppressMessages(perfilar(
    d, fecha = as.POSIXct(fecha, tz = "UTC"), nombre = "t",
    analizar_dependencias = FALSE, ausencia_estructural = FALSE,
    proteger_datos_personales = FALSE, casi_duplicados_vocabulario = FALSE,
    duplicados_aproximados = list(...)
  )))
}

.de_cambios <- function(a, b) {
  r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
  tipo <- ifelse(is.na(r$valor_anterior), r$valor_actual, r$valor_anterior)
  tipos <- c("duplicados_aproximados", "duplicados_exactos_columnas",
             "duplicados_exactos_normalizados", "bloqueo_por_con_perdida")
  r <- r[r$aspecto == "hallazgo" & tipo %in% tipos, , drop = FALSE]
  stats::setNames(
    as.character(r$cambio),
    ifelse(is.na(r$valor_anterior), r$valor_actual, r$valor_anterior)
  )
}

.de_nombres <- function(n) {
  do.call(paste0, as.data.frame(matrix(sample(letters, 12L * n, TRUE), nrow = n)))
}

test_that("que LSH no traiga un par cercano no prueba que no este", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  set.seed(3)
  otros <- .de_nombres(10000L)
  # `casa` y `causa` no tienen ningun trozo de tres letras en comun.
  chica <- data.frame(n = c("casa", "causa", otros[1:40]))
  grande <- data.frame(n = c("casa", "causa", otros))
  a <- .de_perfil(chica, "2026-01-01", columnas = "n")
  # Con mas de 10.000 filas la estrategia es LSH sin pedirla.
  b <- .de_perfil(grande, "2026-02-01", columnas = "n")
  expect_identical(b$duplicados_aproximados$alcance$estrategia, "lsh_min_hash")
  expect_true("duplicados_aproximados" %in% a$hallazgos$tipo_hallazgo)
  expect_false("duplicados_aproximados" %in% b$hallazgos$tipo_hallazgo)
  expect_identical(.de_cambios(a, b), c(duplicados_aproximados = "no_comparable"))
  # Contra otra corrida igual de LSH, si: que vea un par depende solo de sus dos
  # textos.
  con <- data.frame(n = c("montevideo capital", "montevideo capitol", otros[1:40]))
  sin <- data.frame(n = otros[1:42])
  lsh <- function(d, fecha) .de_perfil(d, fecha, columnas = "n", estrategia = "lsh")
  expect_identical(.de_cambios(lsh(sin, "2026-01-01"), lsh(con, "2026-02-01")),
                   c(duplicados_aproximados = "aparecido"))
  expect_identical(.de_cambios(lsh(con, "2026-01-01"), lsh(sin, "2026-02-01")),
                   c(duplicados_aproximados = "resuelto"))
  # Con otros parametros, o contra un perfil que no dice con que version busco
  # -el de la 0.1.2 numeraba los trozos por orden de aparicion-, no.
  otra <- .de_perfil(con, "2026-02-01", columnas = "n", estrategia = "lsh", lsh_bandas = 10L)
  expect_identical(.de_cambios(lsh(sin, "2026-01-01"), otra),
                   c(duplicados_aproximados = "no_comparable"))
  viejo <- lsh(con, "2026-01-01")
  viejo$duplicados_aproximados$alcance$lsh_version_busqueda <- NULL
  expect_identical(.de_cambios(viejo, lsh(sin, "2026-02-01")),
                   c(duplicados_aproximados = "no_comparable"))
  # Lo que LSH encuentra es real: contra la comparacion de todos, aparece.
  expect_identical(.de_cambios(.de_perfil(sin, "2026-01-01", columnas = "n"),
                               lsh(con, "2026-02-01")),
                   c(duplicados_aproximados = "aparecido"))
  # Y dos textos iguales colisionan siempre.
  iguales <- data.frame(n = c("rosa", "rosa", otros[1:40]))
  expect_identical(.de_cambios(lsh(iguales, "2026-01-01"), lsh(sin, "2026-02-01")),
                   c(duplicados_exactos_columnas = "resuelto"))
})

test_that("otro `bloquear_por` no resuelve ni crea duplicados", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  set.seed(4)
  d <- data.frame(
    n = c("juan perez", "juan perez", "ANA LOPEZ", "ana lopez", "maria gomez",
          "maria gomezz", .de_nombres(30L)),
    region = c("norte", "sur", "norte", "sur", "este", "oeste", rep("norte", 30L)),
    stringsAsFactors = FALSE
  )
  libre <- function(x, fecha) .de_perfil(x, fecha, columnas = "n")
  bloques <- function(x, fecha) .de_perfil(x, fecha, columnas = "n", bloquear_por = "region")
  for (par in list(list(libre, bloques), list(bloques, libre))) {
    a <- par[[1L]](d, "2026-01-01")
    b <- par[[2L]](d, "2026-02-01")
    cambios <- .de_cambios(a, b)
    expect_length(cambios, 4L)
    expect_identical(unique(unname(cambios)), "no_comparable")
    r <- suppressWarnings(suppressMessages(comparar_perfiles(a, b)))
    expect_true(any(r$aspecto == "configuracion_duplicados_aproximados" &
                      grepl("bloquear_por=region", paste(r$valor_anterior, r$valor_actual))))
  }
  # Con el mismo bloqueo en los dos se compara lo que se pidio.
  limpia <- d
  limpia$region[1:6] <- rep(c("norte", "sur", "este"), each = 2L)
  expect_true("aparecido" %in% .de_cambios(bloques(d, "2026-01-01"),
                                           bloques(limpia, "2026-02-01")))
})

test_that("las mismas columnas en otro orden son otra comparacion", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  set.seed(5)
  d <- data.frame(a = c("aa", "xx", .de_nombres(30L)),
                  b = c("bbbbbb", "bbbbbb", .de_nombres(30L)), stringsAsFactors = FALSE)
  p <- list(.de_perfil(d, "2026-01-01", columnas = c("a", "b")),
            .de_perfil(d, "2026-02-01", columnas = c("b", "a")))
  expect_false(identical(p[[1L]]$hallazgos$tipo_hallazgo, p[[2L]]$hallazgos$tipo_hallazgo))
  expect_identical(.de_cambios(p[[1L]], p[[2L]]), c(duplicados_aproximados = "no_comparable"))
  r <- suppressWarnings(suppressMessages(comparar_perfiles(p[[1L]], p[[2L]])))
  expect_identical(r$valor_actual[r$aspecto == "configuracion_duplicados_aproximados"],
                   "columnas=b/a")
})

test_that("con su propio tope de largo, los duplicados reciben los textos que saca el vocabulario", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  set.seed(6)
  otros <- .de_nombres(30L)
  largo <- paste(rep("palabra", 1300L), collapse = " ")
  con <- data.frame(n = c("maria gomez", "maria gomezz", otros))
  sin <- data.frame(n = c("maria gomez", largo, otros))
  resuelve <- function(...) {
    b <- .de_perfil(sin, "2026-02-01", columnas = "n", ...)
    co <- b$cobertura_diagnosticos
    list(cambio = .de_cambios(.de_perfil(con, "2026-01-01", columnas = "n", ...), b),
         fila = "duplicados_aproximados" %in% co$diagnostico)
  }
  # El largo entro a la comparacion: el par se resolvio, y ninguna fila dice que
  # no se evaluo.
  r <- resuelve(max_largo_valor = 20000L)
  expect_identical(r$cambio, c(duplicados_aproximados = "resuelto"))
  expect_false(r$fila)
  # Con el tope por omision quedo afuera.
  r <- resuelve()
  expect_identical(r$cambio, c(duplicados_aproximados = "no_evaluado"))
  expect_true(r$fila)
})
