# Que LSH vea un par depende solo de sus dos textos: no de las demas filas, ni de
# su orden, ni de como esta codificado el texto, ni de la sesion.

.candidatos_de <- function(x, ...) {
  r <- suppressWarnings(suppressMessages(detectar_duplicados_aproximados(
    data.frame(v = x, stringsAsFactors = FALSE), metodo = "osa", umbral = 2,
    estrategia = "lsh", max_resultados = Inf, lsh_muestra_estimacion = 10L,
    nucleos = 1L, proteger_datos_personales = FALSE, ...
  )))
  i <- r$pares$fila_1
  j <- r$pares$fila_2
  sort(unique(paste(pmin(x[i], x[j]), pmax(x[i], x[j]), sep = " = ")), method = "radix")
}

.textos_al_azar <- function(n, semilla) {
  set.seed(semilla)
  vapply(seq_len(n), function(i) {
    paste(sample(letters, sample(5:14, 1L), TRUE), collapse = "")
  }, "")
}

test_that("un par se ve en todas las tablas o en ninguna", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  pares <- list(
    c("perez", "peres"), c("gomez", "gomes"), c("lopez", "lopes"),
    c("sosa", "sossa"), c("martinez", "martines"), c("silva", "silba"),
    c("calle 18 de julio 1234", "calle 18 de julio 1243"), c("diaz", "dias")
  )
  vistos <- vapply(1:12, function(semilla) {
    otros <- .textos_al_azar(150L + 40L * semilla, semilla)
    todos <- sample(c(unlist(pares), otros))
    hallados <- .candidatos_de(todos)
    vapply(pares, function(p) paste(min(p), max(p), sep = " = ") %in% hallados, NA)
  }, logical(length(pares)))
  # La misma respuesta en las doce tablas, y alguno se ve.
  expect_true(all(rowSums(vistos) %in% c(0L, 12L)))
  expect_gt(sum(vistos[, 1L]), 4L)
})

test_that("el orden de las filas no cambia los pares", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  x <- .textos_al_azar(400L, 5L)
  x <- c(x, sub("a", "e", x[1:150]), sub(".$", "", x[151:250]))
  esperados <- .candidatos_de(x)
  expect_gt(length(esperados), 50L)
  set.seed(8L)
  for (i in 1:3) expect_identical(.candidatos_de(sample(x)), esperados)
  expect_identical(.candidatos_de(rev(x)), esperados)
})

test_that("el numero de un q-grama es el de su texto", {
  # Los valores, escritos: si cambian, cambia que pares se ven y hay que cambiar
  # `.VERSION_BUSQUEDA_LSH`, que la comparacion de dos perfiles exige igual.
  expect_identical(.VERSION_BUSQUEDA_LSH, "qgramas_por_contenido_1")
  con_tilde <- paste0("a", intToUtf8(c(0xf1, 0xe9)))
  griego <- intToUtf8(c(0x3b1, 0x3b2, 0x3b3))
  qgramas <- c("per", "ere", "rez", "a b", con_tilde, griego)
  expect_identical(.numero_qgramas_lsh(qgramas), c(
    535173135, 576167307, 3925943784, 3215420589, 3640599496, 2795657768
  ))
  latin1 <- iconv(con_tilde, "UTF-8", "latin1")
  expect_identical(Encoding(latin1), "latin1")
  expect_identical(.numero_qgramas_lsh(latin1), .numero_qgramas_lsh(con_tilde))
  bytes <- con_tilde
  Encoding(bytes) <- "bytes"
  expect_identical(.numero_qgramas_lsh(bytes), .numero_qgramas_lsh(con_tilde))
  expect_identical(.numero_qgramas_lsh(character()), numeric())
  # Uno por q-grama, sin depender de los demas.
  expect_identical(.numero_qgramas_lsh(rev(qgramas)), rev(.numero_qgramas_lsh(qgramas)))
  todos <- as.vector(outer(outer(letters, letters, paste0), letters, paste0))
  expect_identical(anyDuplicated(.numero_qgramas_lsh(todos)), 0L)
})

test_that("el camino por bloques ve los mismos pares que el de memoria", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  x <- .textos_al_azar(14L, 6L)
  x <- c(x, sub("a", "e", x), paste0(x[1:6], "s"))
  memoria <- .comparar_lsh_duplicados(
    x, seq_along(x), "osa", 2, 6L, 2L, 3L, 1000L, Inf, muestra_estimacion = 10L,
    nucleos = 1L
  )
  bloques <- .ejecutar_lsh_bloques(
    .bloques_de_vector(x, tamano = 17L), metodo = "osa", umbral = 2, bandas = 6L,
    filas_banda = 2L, q = 3L,
    max_cubeta = 1000L, max_resultados = Inf, muestra_estimacion = 10L, nucleos = 1L
  )
  clave <- function(p) sort(paste(p$fila_1, p$fila_2), method = "radix")
  expect_gt(nrow(memoria$pares), 10L)
  expect_identical(clave(bloques$resultado$resultado$pares), clave(memoria$pares))
  expect_identical(memoria$alcance$lsh_version_busqueda, .VERSION_BUSQUEDA_LSH)
})
