# Un patron que ninguno de los dos resumenes guarda no tiene fila propia: si
# puede tener lo que pide el umbral, una fila de la columna lo dice.

.perfil_lleno <- function(x, ...) {
  suppressWarnings(suppressMessages(perfilar(
    data.frame(x = x, stringsAsFactors = FALSE), fecha = as.Date("2026-01-15"),
    analizar_dependencias = FALSE, ...
  )))
}

.fila_lleno <- function(a, b) {
  r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
  r[r$aspecto == "patron" & is.na(r$valor_anterior) & is.na(r$valor_actual), , drop = FALSE]
}

test_that("un formato que ningun resumen guarda queda dicho", {
  skip_on_cran()
  perfil <- function(x) .perfil_lleno(x, max_patrones = 1, distinguir_mayusculas = FALSE)
  fila <- .fila_lleno(perfil(c("a", "1")), perfil(c("a", "a-1")))
  expect_identical(nrow(fila), 1L)
  expect_identical(fila$cambio, "no_comparable")
  expect_identical(as.character(fila$severidad), "ok")
  expect_match(fila$descripcion, "los dos estaban llenos", fixed = TRUE)
  expect_match(fila$evidencia, "0.5000 de los valores en el perfil anterior")
})

test_that("la fila dice cuanto puede tener uno que no esta, y solo si alcanza", {
  skip_on_cran()
  x <- rep(c("ab", "1", "a-1", "b/1", "1.1", "a:b"), c(500, 200, 150, 100, 40, 10))
  lleno <- function(n, y = x, ...) {
    .fila_lleno(.perfil_lleno(x, max_patrones = n, ...), .perfil_lleno(y, max_patrones = n, ...))
  }
  # Del tercero en adelante, el mayor es el 15 %.
  expect_match(lleno(3)$evidencia, "0.1000 de los valores en el perfil anterior")
  # De ahi en mas los que no entran suman menos que el umbral.
  expect_identical(nrow(lleno(4)), 0L)
  expect_identical(nrow(lleno(6)), 0L)
  # Solo el nuevo quedo lleno.
  corto <- rep(c("ab", "1"), c(500, 500))
  fila <- .fila_lleno(.perfil_lleno(corto, max_patrones = 2), .perfil_lleno(x, max_patrones = 2))
  expect_match(fila$descripcion, "el actual estaba lleno", fixed = TRUE)
  expect_match(fila$evidencia, "0 de los valores en el perfil anterior")
})

test_that("con los patrones por omision no hay fila, por muchas formas que haya", {
  skip_on_cran()
  formas <- vapply(1:60, function(i) paste(rep(c("a", "-"), i), collapse = ""), "")
  for (cuantas in c(21L, 25L, 60L)) {
    x <- rep(formas[seq_len(cuantas)], 5L)
    expect_identical(nrow(.fila_lleno(.perfil_lleno(x), .perfil_lleno(x))), 0L)
  }
})

test_that("un resumen lleno no calla la deriva de las categorias", {
  skip_on_cran()
  x <- rep(c("rojo", "a-b", "a/b", "1"), c(120, 40, 30, 10))
  y <- rep(c("rojo", "a-b", "a/b", "1"), c(40, 40, 100, 20))
  comparar <- function(n) {
    r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(
      .perfil_lleno(x, max_patrones = n), .perfil_lleno(y, max_patrones = n)
    ))))
    r$cambio[r$aspecto == "deriva_categorias"]
  }
  expect_identical(comparar(20), "modificado")
  expect_identical(comparar(3), "modificado")
})
