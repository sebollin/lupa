# Un patron que esta en una sola lectura, con muestra: se afirma si las dos lecturas
# prueban el cambio de las tablas, y si no, sale `no_comparable` sin ser un `error`.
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
    expect_setequal(x$cambio, c("aparecido", "desaparecido"))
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
