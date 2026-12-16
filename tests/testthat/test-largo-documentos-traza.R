# Un documento valido escrito sin su cero inicial se retira del hallazgo de
# largo. Las filas que el hallazgo senala tienen que ser las que quedan.
# Los documentos son inventados: un numero al azar y su digito verificador.
skip_on_cran()

.ldt_cedula <- function(n) {
  cifras <- as.integer(strsplit(sprintf("%07d", n), "")[[1L]])
  paste0(sprintf("%07d", n), (10L - sum(cifras * c(2L, 9L, 8L, 7L, 6L, 3L, 4L)) %% 10L) %% 10L)
}

.ldt_datos <- function(validos, truncados) {
  set.seed(4)
  base <- vapply(sample(100000:4999999, 600L), .ldt_cedula, "")
  con_cero <- base[startsWith(base, "0")]
  cortos <- substring(con_cero[seq_len(validos)], 2L)
  # Sin el verificador correcto: no son el mismo documento.
  ultima <- as.integer(substring(cortos, 7L, 7L))
  malos <- paste0(substring(cortos, 1L, 6L), (ultima + 1L) %% 10L)[seq_len(truncados)]
  data.frame(cedula = c(base, cortos, malos))
}

test_that("las filas del hallazgo de largo son las que quedan en el", {
  datos <- .ldt_datos(validos = 30L, truncados = 12L)
  expect_no_warning(
    p <- suppressMessages(perfilar(datos, fecha = "2026-01-15"))
  )
  h <- p$hallazgos[p$hallazgos$tipo_hallazgo == "largo_codigo_inconsistente", ]
  expect_identical(nrow(h), 1L)
  expect_equal(h$n_afectados, 12)
  traza <- h$trazabilidad[[1L]]
  expect_identical(traza$indices_fila, 631:642)
  expect_equal(traza$total, 12)
  expect_equal(traza$mostrados, 12)
  # `$` acepta el nombre a medias: un campo `indices` al lado del verdadero lo tapa.
  expect_false("indices" %in% names(traza))
})

test_that("si todos los cortos son documentos validos no hay hallazgo", {
  datos <- .ldt_datos(validos = 30L, truncados = 0L)
  p <- suppressWarnings(suppressMessages(perfilar(datos, fecha = "2026-01-15")))
  expect_false(any(p$hallazgos$tipo_hallazgo == "largo_codigo_inconsistente"))
})
