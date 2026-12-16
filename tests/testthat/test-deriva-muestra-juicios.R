# El tipo que una muestra infiere de una columna de texto es el de la tabla solo
# si la muestra, o las cuentas de la columna entera, lo prueban.

.perfil_juicios <- function(datos, ...) {
  if (!is.data.frame(datos)) datos <- data.frame(x = datos, stringsAsFactors = FALSE)
  suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.Date("2026-06-01"), analizar_dependencias = FALSE, ...
  )))
}

.comparar_juicios <- function(a, b) {
  as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
}

.con_malos <- function(semilla, n, malos, generar) {
  set.seed(semilla)
  x <- generar(n)
  x[sample.int(n, round(n * malos))] <- "sin dato"
  x
}

test_that("el tipo que infieren dos muestras no es el de una columna que no lo cumple", {
  skip_on_cran()
  # La columna entera tiene un 33 % de textos: no es de fechas y no tiene rango.
  antes <- c("2024-01-13", "2027-07-24", "ZZ5")
  despues <- c("2024-01-13", "2028-05-11", "2024-01-13")
  r <- .comparar_juicios(.perfil_juicios(antes, muestra = 2),
                         .perfil_juicios(despues, muestra = 2))
  for (aspecto in c("rango", "alcance_resumen")) {
    fila <- r[r$aspecto == aspecto, , drop = FALSE]
    expect_identical(fila$cambio, "no_comparable")
    expect_identical(as.character(fila$severidad), "sospechoso")
    expect_match(fila$descripcion, "en el perfil anterior, la muestra infiri", fixed = TRUE)
    expect_match(fila$descripcion, "0,6667|0.6667")
  }
  # Lo mismo con numeros y con muestras que no son de dos filas.
  numeros <- function(n) as.character(round(stats::rnorm(n, 100, 15), 1))
  frenados <- 0L
  for (semilla in 1:12) {
    a <- .perfil_juicios(.con_malos(semilla, 200L, 0.215, numeros), muestra = 40)
    b <- .perfil_juicios(.con_malos(semilla + 50L, 200L, 0.215, numeros), muestra = 40)
    if (!all(c(a$columnas$tipo_inferido, b$columnas$tipo_inferido) == "doble")) next
    r <- .comparar_juicios(a, b)
    r <- r[r$aspecto %in% c("rango", "alcance_resumen"), , drop = FALSE]
    expect_true(all(r$cambio == "no_comparable"))
    frenados <- frenados + nrow(r)
  }
  expect_gt(frenados, 0L)
})

test_that("si la columna entera cumple el tipo, lo que condiciona se afirma con cualquier muestra", {
  skip_on_cran()
  numeros <- function(n) as.character(round(stats::rnorm(n, 100, 15), 1))
  antes <- .con_malos(1L, 200L, 0.1, numeros)
  despues <- antes
  despues[[which(antes != "sin dato")[[1L]]]] <- "400.5"
  r <- .comparar_juicios(.perfil_juicios(antes, muestra = 20),
                         .perfil_juicios(despues, muestra = 20))
  expect_identical(r$cambio[r$aspecto == "rango"], "modificado")
  fechas <- format(as.Date("2024-01-01") + 0:199)
  otras <- fechas
  otras[[7L]] <- "2031-05-01"
  r <- .comparar_juicios(.perfil_juicios(fechas, muestra = 20),
                         .perfil_juicios(otras, muestra = 20))
  expect_identical(r$cambio[r$aspecto == "rango"], "modificado")
})

test_that("de una columna de horas cuentan las invalidas de la columna entera", {
  skip_on_cran()
  horas <- rep(c("08:30", "14:45"), 10L)
  entera <- .perfil_juicios(horas)
  # Con el 25 % de horas invalidas la columna entera no es de horas.
  con_malas <- horas
  con_malas[1:5] <- "25:99"
  con_malas[6L] <- "sin dato"
  corta <- .perfil_juicios(con_malas, muestra = 1)
  expect_identical(corta$columnas$tipo_inferido, "hora")
  expect_identical(.perfil_juicios(con_malas)$columnas$tipo_inferido, "texto")
  r <- .comparar_juicios(entera, corta)
  fila <- r[r$aspecto == "hallazgo" & r$valor_actual %in% "hora_invalida", ]
  expect_identical(fila$cambio, "no_comparable")
  expect_match(fila$descripcion, "a lo sumo la proporci", fixed = TRUE)
  # Con el 10 %, si.
  pocas <- horas
  pocas[1:2] <- "25:99"
  r <- .comparar_juicios(entera, .perfil_juicios(pocas, muestra = 4))
  expect_identical(
    r$cambio[r$aspecto == "hallazgo" & r$valor_actual %in% "hora_invalida"], "aparecido"
  )
})

test_that("un tipo ajeno no frena lo que no depende del tipo", {
  skip_on_cran()
  # El 22 % no cumple el tipo; se busca una muestra que igual lo infiera en las
  # dos entregas.
  comparar <- function(tipo, generar, malos, nuevos) {
    for (semilla in 1:60) {
      set.seed(semilla)
      antes <- sample(c(generar(156L), rep("x y z", 44L)))
      despues <- antes
      despues[malos(antes)] <- nuevos
      a <- .perfil_juicios(antes, muestra = 20)
      b <- .perfil_juicios(despues, muestra = 20)
      if (all(c(a$columnas$tipo_inferido, b$columnas$tipo_inferido) == tipo)) {
        return(.comparar_juicios(a, b))
      }
    }
  }
  r <- comparar(
    "doble", function(n) as.character(round(stats::rnorm(n, 100, 15), 1)),
    function(x) which(x == "x y z"), "s/d"
  )
  expect_identical(r$cambio[r$aspecto == "faltantes"], "modificado")
  # Con fechas, los faltantes suman los centinelas que se buscan solo con ese
  # tipo.
  r <- comparar(
    "fecha", function(n) format(as.Date("2024-01-01") + sample.int(300L, n, TRUE)),
    function(x) which(x != "x y z")[1:30], "0000-00-00"
  )
  expect_identical(r$cambio[r$aspecto == "faltantes"], "no_comparable")
})

test_that("el contraste con la columna entera usa las cuentas del perfil", {
  perfil <- .perfil_juicios(c("10", "20", "30", "40", "nada", "x1"), muestra = 2)
  muestra <- list(filas = 2, total = 6, cubre = FALSE)
  perfil$columnas$tipo_inferido <- "entero"
  perfil$columnas$estado_resumen_cuantitativo <- "calculados_sobre_valores"
  perfil$columnas$n_faltantes_disfrazados <- 0L
  perfil$columnas$n_valores_excluidos_resumen <- 2L
  expect_match(.tipo_ajeno_a_la_columna_deriva(perfil, 1L, muestra), "0.6667")
  # Leida entera, el tipo es el de la columna.
  expect_identical(
    .tipo_ajeno_a_la_columna_deriva(perfil, 1L, list(filas = 6, total = 6, cubre = TRUE)),
    NA_character_
  )
  # Con el 80 % que se exige, tambien.
  perfil$columnas$n_valores_excluidos_resumen <- 1L
  expect_identical(.tipo_ajeno_a_la_columna_deriva(perfil, 1L, muestra), NA_character_)
  # Si los excluidos pueden ser ausencias declaradas, decide la muestra.
  perfil$columnas$n_valores_excluidos_resumen <- 2L
  perfil$columnas$n_faltantes_disfrazados <- 1L
  perfil$columnas$n_filas_analizadas_tipo <- 2L
  perfil$columnas$proporcion_tipo_inferido <- 1
  expect_match(.tipo_ajeno_a_la_columna_deriva(perfil, 1L, muestra), "no alcanzan para saber")
})
