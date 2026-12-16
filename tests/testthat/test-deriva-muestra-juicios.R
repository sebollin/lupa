# Lo que el perfil decide con la proporcion de lo que leyo -el tipo de una
# columna de texto, la severidad de un hallazgo, que un patron sea raro- es de la
# tabla solo si la muestra, o las cuentas de la columna entera, lo prueban.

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

test_that("la severidad que cambia solo porque se leyeron otras filas no se afirma", {
  skip_on_cran()
  futuras <- c("2030-01-13", "2030-02-24", "2030-05-18", "2030-06-21",
               "2030-09-17", "2030-10-28")
  r <- .comparar_juicios(.perfil_juicios(futuras, muestra = 5),
                         .perfil_juicios(futuras, muestra = 4))
  fila <- r[r$aspecto == "severidad_hallazgo", , drop = FALSE]
  expect_identical(c(fila$valor_anterior, fila$valor_actual), c("ok", "sospechoso"))
  expect_identical(fila$cambio, "no_comparable")
  expect_match(fila$descripcion, "con menos de 5 no se distingue", fixed = TRUE)
  # Con cinco o mas, lo decide la proporcion.
  mezcla <- function(semilla) {
    set.seed(semilla)
    x <- as.Date("2024-01-01") + sample.int(400L, 80L, TRUE)
    x[1:7] <- as.Date("2031-01-01") + 1:7
    data.frame(x = sample(x), orden = 1:80)
  }
  frenadas <- 0L
  for (semilla in 1:10) {
    d <- mezcla(semilla)
    r <- .comparar_juicios(.perfil_juicios(d, muestra = 20), .perfil_juicios(d, muestra = 50))
    fila <- r[r$aspecto == "severidad_hallazgo", , drop = FALSE]
    expect_true(all(fila$cambio == "no_comparable"))
    expect_true(all(grepl("cabe en lo que cambia una muestra", fila$descripcion)))
    frenadas <- frenadas + nrow(fila)
  }
  expect_gt(frenadas, 0L)
  # Un cambio que la muestra prueba, si: de pocas futuras a la mitad.
  tabla <- function(futuras) {
    set.seed(3L)
    x <- format(as.Date("2024-01-01") + sample.int(400L, 2000L, TRUE))
    x[seq_len(futuras)] <- format(as.Date("2031-01-01") + sample.int(90L, futuras, TRUE))
    x
  }
  r <- .comparar_juicios(.perfil_juicios(tabla(60L), muestra = 400),
                         .perfil_juicios(tabla(1000L), muestra = 400))
  fila <- r[r$aspecto == "severidad_hallazgo" & r$cambio == "modificado", ]
  expect_identical(c(fila$valor_anterior, fila$valor_actual), c("sospechoso", "ok"))
})

test_that("un patron raro de una muestra chica puede no serlo en la tabla", {
  skip_on_cran()
  # El 6 % de la tabla no es raro (`umbral_patron_raro = 0.05`); en muchas
  # muestras de 100 lo es.
  set.seed(5L)
  tabla <- data.frame(
    x = sample(rep(c("AB12", "a-1"), c(940L, 60L))), orden = seq_len(1000L),
    stringsAsFactors = FALSE
  )
  entera <- .perfil_juicios(tabla)
  raro <- function(p) "patron_raro" %in% p$hallazgos$tipo_hallazgo
  expect_false(raro(entera))
  frenados <- 0L
  for (muestra in seq(60, 200, by = 20)) {
    corta <- .perfil_juicios(tabla, muestra = muestra)
    if (!raro(corta)) next
    for (par in list(list(entera, corta), list(corta, entera))) {
      r <- .comparar_juicios(par[[1L]], par[[2L]])
      fila <- r[r$aspecto == "hallazgo" &
                  (r$valor_actual %in% "patron_raro" | r$valor_anterior %in% "patron_raro"), ]
      expect_identical(fila$cambio, "no_comparable")
      expect_match(fila$descripcion, "en la tabla puede no serlo", fixed = TRUE)
      frenados <- frenados + 1L
    }
  }
  expect_gt(frenados, 0L)
  # Uno que es raro con cualquiera de las tablas posibles se afirma.
  sucia <- tabla
  sucia$x[] <- "AB12"
  limpia <- .perfil_juicios(sucia)
  sucia$x[sample.int(1000L, 12L)] <- "a-1"
  r <- .comparar_juicios(limpia, .perfil_juicios(sucia, muestra = 700))
  expect_identical(
    r$cambio[r$aspecto == "hallazgo" & r$valor_actual %in% "patron_raro"], "aparecido"
  )
})

test_that("la cuenta de los patrones raros no cambia porque uno cruce el corte en la muestra", {
  skip_on_cran()
  set.seed(8L)
  tabla <- data.frame(
    x = sample(rep(c("norte", "s/d", "Sur"), c(3730L, 190L, 80L))),
    orden = seq_len(4000L), stringsAsFactors = FALSE
  )
  cuentas <- character()
  for (muestra in c(400, 600, 800, 1000, 1200)) {
    for (otra in c(2500, 3000, 3400, 3800)) {
      r <- .comparar_juicios(.perfil_juicios(tabla, muestra = muestra),
                             .perfil_juicios(tabla, muestra = otra))
      cuentas <- c(cuentas, r$cambio[r$aspecto == "conteo_hallazgo"])
    }
  }
  expect_gt(length(cuentas), 0L)
  expect_true(all(cuentas == "no_comparable"))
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
