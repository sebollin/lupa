# Cada par de filas parecidas es un hallazgo, y ninguna cuenta cambiaba: de 10
# pares a 70 la comparacion no decia nada.

.perfil_pares <- function(x, ...) {
  suppressWarnings(suppressMessages(perfilar(
    data.frame(nombre = x, stringsAsFactors = FALSE), fecha = as.Date("2026-01-15"),
    analizar_dependencias = FALSE, duplicados_aproximados = list(columnas = "nombre", ...)
  )))
}

.filas_pares <- function(a, b) {
  r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
  r[r$aspecto %in% c("hallazgo", "conteo_hallazgo") &
      (grepl("^duplicados_", r$evidencia) | grepl("^duplicados_", r$valor_anterior) |
         grepl("^duplicados_", r$valor_actual)), , drop = FALSE]
}

.nombres_sueltos <- function(n, semilla = 4L) {
  set.seed(semilla)
  vapply(seq_len(n), function(i) paste(sample(letters, 14L, TRUE), collapse = ""), "")
}
.casi <- function(x) paste0(substr(x, 1L, 13L), "#")

test_that("mas pares aproximados que antes tienen su fila", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  base <- .nombres_sueltos(300L)
  pocos <- .perfil_pares(c(base, .casi(base[1:10])))
  muchos <- .perfil_pares(c(base, .casi(base[1:70])))
  sube <- .filas_pares(pocos, muchos)
  expect_identical(nrow(sube), 1L)
  expect_identical(sube$aspecto, "conteo_hallazgo")
  expect_identical(sube$cambio, "agravado")
  expect_identical(sube$valor_anterior, "10 pares en 310 filas")
  expect_identical(sube$valor_actual, "70 pares en 370 filas")
  expect_equal(sube$delta, 70 / 370 - 10 / 310)
  baja <- .filas_pares(muchos, pocos)
  expect_identical(baja$cambio, "atenuado")
  expect_identical(as.character(baja$severidad), "ok")
  # Un par mas no es un cambio material, y los mismos pares tampoco.
  once <- .perfil_pares(c(base, .casi(base[1:11])))
  expect_identical(nrow(.filas_pares(pocos, once)), 0L)
  expect_identical(nrow(.filas_pares(muchos, muchos)), 0L)
})

test_that("una tabla que crece con la misma distribucion no tiene mas pares", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  # Nombres de un vocabulario chico: con el doble de filas, los pares por fila
  # son el doble.
  vocabulario <- c(.nombres_sueltos(400L), .casi(.nombres_sueltos(400L)))
  set.seed(9L)
  chica <- .perfil_pares(sample(vocabulario, 150L, TRUE))
  grande <- .perfil_pares(sample(vocabulario, 450L, TRUE))
  cuentas <- vapply(list(chica, grande), function(p) {
    a <- p$duplicados_aproximados$alcance
    a$n_pares_aproximados / a$n_filas_validas
  }, numeric(1L))
  expect_gt(cuentas[[2L]] - cuentas[[1L]], 0.05)
  expect_identical(nrow(.filas_pares(chica, grande)), 0L)
  expect_identical(nrow(.filas_pares(grande, chica)), 0L)
})

test_that("los pares que el perfil no muestra siguen estando", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  base <- .nombres_sueltos(400L)
  a <- .perfil_pares(c(base, base[1:50], .casi(base[51:60])))
  b <- .perfil_pares(c(base, base[1:150], .casi(base[151:160])))
  expect_false("duplicados_aproximados" %in% b$hallazgos$tipo_hallazgo)
  expect_equal(b$duplicados_aproximados$alcance$n_pares_aproximados, 10)
  for (par in list(list(a, b), list(b, a))) {
    r <- .filas_pares(par[[1L]], par[[2L]])
    expect_false(any(r$aspecto == "hallazgo"))
    expect_identical(sub(":.*$", "", r$evidencia), "duplicados_exactos_columnas")
  }
  # Prender la busqueda no los hace aparecer: el perfil no los muestra.
  apagada <- suppressWarnings(suppressMessages(perfilar(
    data.frame(nombre = c(base, base[1:150], .casi(base[151:160])),
               stringsAsFactors = FALSE),
    fecha = as.Date("2026-01-15"), analizar_dependencias = FALSE
  )))
  r <- .filas_pares(apagada, b)
  expect_identical(r$valor_actual, "duplicados_exactos_columnas")
  # Los que se fueron de verdad, si.
  limpia <- .perfil_pares(c(base, base[1:150]))
  r <- .filas_pares(b, limpia)
  expect_identical(r$cambio[r$aspecto == "hallazgo"], "resuelto")
})

test_that("con LSH el cambio se afirma si los dos buscaron igual", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  base <- .nombres_sueltos(300L)
  pocos <- c(base, .casi(base[1:10]))
  muchos <- c(base, .casi(base[1:70]))
  lsh <- function(x) .perfil_pares(x, estrategia = "lsh", metodo = "osa", umbral = 1)
  a <- lsh(pocos)
  b <- lsh(muchos)
  skip_if_not(isTRUE(b$duplicados_aproximados$alcance$n_pares_aproximados > 60))
  cuenta <- function(a, b) {
    r <- .filas_pares(a, b)
    r[r$aspecto == "conteo_hallazgo", , drop = FALSE]
  }
  expect_identical(cuenta(a, b)$cambio, "agravado")
  # Un perfil que no dice con que version busco pudo no ver los que faltan.
  a$duplicados_aproximados$alcance$lsh_version_busqueda <- NULL
  r <- cuenta(a, b)
  expect_identical(r$cambio, "no_comparable")
  expect_match(r$descripcion, "LSH", fixed = TRUE)
})

test_that("la cuenta de pares dice cuando no alcanza", {
  lado <- function(pares, filas, lsh = FALSE) {
    list(pares = pares, filas = filas, posibles = filas * (filas - 1) / 2, lsh = lsh)
  }
  cambio <- function(a, b) .cambio_pares_deriva(a, b, 0.05, 0.2)
  expect_null(cambio(NULL, lado(3, 10)))
  expect_null(cambio(lado(1, 3), lado(2, 3)))
  expect_null(cambio(lado(10, 1000), lado(40, 1000)))
  expect_identical(cambio(lado(10, 1000), lado(300, 1000))$severidad, "error")
  expect_identical(cambio(lado(10, 1000, TRUE), lado(300, 1000))$cambio, "no_comparable")
  expect_identical(cambio(lado(10, 1000), lado(300, 1000, TRUE))$cambio, "agravado")
  expect_identical(cambio(lado(300, 1000), lado(10, 1000))$severidad, "ok")
  # El doble de filas con la misma proporcion de pares posibles: es el tamanio.
  expect_null(cambio(lado(200, 1000), lado(800, 2000)))
})
