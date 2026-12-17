# `order(method = "radix")` de R agota la pila de C, y cierra la sesion, con tres
# o mas textos que comparten cientos de miles de bytes iniciales.

test_that("ordenar textos enormes que empiezan igual no cierra la sesion", {
  prefijo <- strrep("ab1 ", 100000L)
  x <- paste0(prefijo, c("z", "c", "m", "a", "k"))
  expect_identical(.orden_por_bytes(x), c(4L, 2L, 5L, 3L, 1L))
  expect_identical(.orden_por_bytes(x, decreasing = TRUE), c(1L, 3L, 5L, 2L, 4L))
  expect_identical(.orden_por_bytes(c(2, 1, 1, 1, 1), x), c(4L, 2L, 5L, 3L, 1L))
  expect_identical(.ordenar_por_bytes(x), x[c(4L, 2L, 5L, 3L, 1L)])
  # Uno es el comienzo del otro.
  y <- c(paste0(prefijo, "a"), prefijo, paste0(prefijo, "ab"), NA)
  expect_identical(.orden_por_bytes(y), c(2L, 1L, 3L, 4L))
})

test_that("el lugar por tramos da el mismo orden que radix sobre textos cortos", {
  set.seed(6)
  piezas <- c("a", "b", "ab", "", " ", "\\", intToUtf8(0xf1), intToUtf8(0xe1),
              intToUtf8(0x20ac), "A")
  for (i in seq_len(200L)) {
    n <- sample(1:30, 1L)
    x <- vapply(seq_len(n), function(k) {
      paste(c(strrep("ab", sample(0:6, 1L)),
              sample(piezas, sample(0:8, 1L), TRUE)), collapse = "")
    }, character(1L))
    x <- .clave_bytes(c(x, NA, sample(x, sample(0:5, 1L), TRUE)))
    tramo <- sample(c(1, 2, 3, 5), 1L)
    expect_identical(
      order(.lugar_por_bytes(x, tramo), method = "radix"),
      order(x, method = "radix")
    )
  }
  expect_identical(.lugar_por_bytes(c("b", NA, "a", "b")), c(2L, NA, 1L, 2L))
  expect_identical(.lugar_por_bytes(character()), integer())
})

test_that("una columna de geometrias escritas como texto se perfila", {
  skip_on_cran()
  trazo <- paste0("MULTIPOLYGON (((", strrep("-76.069003 1.767776, ", 20000L))
  datos <- data.frame(
    # Finales de formas distintas: son cuatro patrones con el mismo comienzo.
    geo = paste0(trazo, rep(c("1 1)))", "x)))", "1.5 - 2)))", "#"), 5L)),
    id = seq_len(20L), stringsAsFactors = FALSE
  )
  perfil <- suppressMessages(suppressWarnings(perfilar(datos)))
  expect_identical(perfil$columnas$n_distintos, c(4L, 20L))
  comparacion <- suppressMessages(suppressWarnings(
    comparar_perfiles(perfil, perfil)
  ))
  expect_s3_class(comparacion, "data.frame")
})
