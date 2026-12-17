# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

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
  lado <- function(pares, filas, lsh = FALSE, comunes = 0) {
    list(pares = pares, filas = filas, posibles = filas * (filas - 1) / 2, lsh = lsh,
         comunes = comunes)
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
  # La proporcion de pares posibles sube 1,12 veces, y no alcanza.
  expect_null(cambio(lado(972, 1050), lado(25096, 5050)))
  # Los mismos pares sueltos o en un solo grupo: de 45 a 105 en un grupo son
  # cinco filas mas, de diez a quince.
  expect_identical(cambio(lado(45, 1000), lado(105, 1000))$cambio, "agravado")
  expect_null(cambio(lado(45, 1000, comunes = 360), lado(105, 1000, comunes = 1365)))
  # Sin saber como se agrupan no se afirma.
  sin_grupos <- cambio(lado(10, 1000), lado(300, 1000, comunes = NA))
  expect_identical(sin_grupos$cambio, "no_comparable")
  expect_match(sin_grupos$descripcion, "pares_con_fila_comun", fixed = TRUE)
  # Lo que crece con la tabla no hace el cambio mas grave: de 1 a 2,55 pares por
  # fila, 2 se esperaban por tener el doble de filas.
  expect_identical(cambio(lado(1000, 1000), lado(5100, 2000))$severidad, "error")
  expect_identical(.cambio_pares_deriva(
    lado(1000, 1000), lado(5100, 2000), 0.05, 0.8
  )$severidad, "sospechoso")
})

test_that("una fila mas en un grupo grande no es un cambio de los datos", {
  # Los pares de dos entregas de la misma distribucion, por el tamanio de cada
  # grupo. Con los pares como independientes se afirmaba en tres de cada cuatro.
  lado <- function(valores) {
    grupos <- as.numeric(tabulate(valores))
    n <- length(valores)
    list(pares = sum(grupos * (grupos - 1) / 2), filas = n, posibles = n * (n - 1) / 2,
         lsh = FALSE, comunes = sum(grupos * (grupos - 1) * (grupos - 2) / 2))
  }
  afirma <- function(a, b) !is.null(.cambio_pares_deriva(lado(a), lado(b), 0.05, 0.2))
  set.seed(20261216L)
  nombres <- function(n) sample.int(5000L, n, TRUE, 1 / seq_len(5000L))
  uno <- function(n, p) ifelse(stats::runif(n) < p, 1L, 1L + seq_len(n))
  falsas <- c(
    nombres = sum(replicate(100L, afirma(nombres(1000L), nombres(1000L)))),
    crece = sum(replicate(50L, afirma(nombres(1000L), nombres(5000L)))),
    achica = sum(replicate(50L, afirma(nombres(5000L), nombres(1000L)))),
    uno = sum(replicate(100L, afirma(uno(1000L, 0.1), uno(1000L, 0.1))))
  )
  expect_lte(sum(falsas), 2L)
  # Y lo que cambia se ve: un nombre de 5 a 40 filas, y un vocabulario que se
  # reduce a la mitad.
  expect_true(afirma(c(rep(1L, 5L), 2:996), c(rep(1L, 40L), 2:961)))
  vistas <- replicate(20L, afirma(sample.int(500L, 2000L, TRUE),
                                  sample.int(250L, 2000L, TRUE)))
  expect_true(all(vistas))
})

test_that("un vocabulario repetido que crece o achica no tiene mas pares", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  # 1.000 y 5.000 nombres del mismo vocabulario y cincuenta con un signo de mas:
  # 972 pares y 25.096 se publicaban como `agravado`, con severidad `error`.
  perfiles <- function(semilla) {
    set.seed(semilla)
    vocabulario <- vapply(1:500, function(i) {
      paste(sample(letters, 12L, TRUE), collapse = "")
    }, "")
    lapply(c(1000L, 5000L), function(n) {
      x <- sample(vocabulario, n, TRUE)
      .perfil_pares(c(x, paste0(substr(x[1:50], 1L, 11L), "#")))
    })
  }
  for (semilla in 4:5) {
    p <- perfiles(semilla)
    for (par in list(p, rev(p))) {
      r <- .filas_pares(par[[1L]], par[[2L]])
      expect_false(any(r$aspecto == "conteo_hallazgo"))
    }
  }
})

test_that("cada camino cuenta igual los pares que comparten una fila", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  base <- .nombres_sueltos(60L)
  # Un grupo de cinco, uno de tres, pares sueltos, y parecidos a un mismo texto.
  x <- c(base, rep(base[1L], 4L), rep(base[2L], 2L), base[3:6], .casi(base[c(7L, 7L, 8L)]),
         toupper(base[9L]), toupper(base[9L]))
  d <- data.frame(t = x, g = rep(c("a", "b"), length.out = length(x)),
                  stringsAsFactors = FALSE)
  buscar <- function(...) {
    suppressWarnings(suppressMessages(detectar_duplicados_aproximados(
      d, "t", metodo = "osa", umbral = 1, ...
    )))
  }
  a_mano <- function(r) {
    vapply(c(exactos = "exacto", exactos_normalizados = "exacto_normalizado",
             aproximados = "aproximado"), function(clase) {
      p <- r$pares[r$pares$tipo_par == clase, ]
      veces <- as.numeric(table(c(p$fila_1, p$fila_2)))
      sum(veces * (veces - 1) / 2)
    }, numeric(1L))
  }
  todos <- buscar(max_resultados = Inf)
  esperado <- a_mano(todos)
  # Cinco iguales son diez pares, y cada fila esta en cuatro.
  expect_gte(esperado[["exactos"]], 5 * 6 + 3)
  expect_gt(esperado[["exactos_normalizados"]], 0)
  expect_gt(esperado[["aproximados"]], 0)
  for (r in list(todos, buscar(max_resultados = 3), buscar(bloque = 7L),
                 buscar(lotes = TRUE, tamano_lote = 20L, max_resultados = 3))) {
    expect_identical(r$pares_con_fila_comun, esperado)
  }
  por_bloque <- buscar(bloquear_por = "g", max_resultados = Inf)
  expect_identical(por_bloque$pares_con_fila_comun, a_mano(por_bloque))
  lsh <- buscar(estrategia = "lsh", max_resultados = Inf)
  expect_identical(lsh$pares_con_fila_comun, a_mano(lsh))
})

test_that("un perfil que no dice como se agrupan los pares se lee si los muestra", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  base <- .nombres_sueltos(300L)
  viejo <- function(p) {
    p$duplicados_aproximados$pares_con_fila_comun <- NULL
    p
  }
  pocos <- .perfil_pares(c(base, .casi(base[1:10])))
  muchos <- .perfil_pares(c(base, .casi(base[1:70])))
  esperado <- .filas_pares(pocos, muchos)
  expect_identical(.filas_pares(viejo(pocos), viejo(muchos)), esperado)
  # Con mas pares de los que muestra no se sabe, y no se afirma.
  mas <- .perfil_pares(c(base, .casi(base[1:150])))
  expect_identical(.filas_pares(pocos, mas)$cambio, "agravado")
  r <- .filas_pares(pocos, viejo(mas))
  expect_identical(r$cambio, "no_comparable")
  expect_match(r$descripcion, "el perfil nuevo no dice", fixed = TRUE)
})
