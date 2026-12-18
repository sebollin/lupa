# Una proporcion leida en una muestra no es la de la tabla: el cambio se afirma
# si no cabe en lo que cambia una muestra de las mismas filas a otra.

.perfil_proporciones <- function(datos, ...) {
  suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.Date("2026-11-19"), analizar_dependencias = FALSE, ...
  )))
}

.patrones_comparados <- function(a, b) {
  r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
  r[r$aspecto == "patron", , drop = FALSE]
}

.tabla_proporciones <- function(semilla, n = 40L, p = 0.5) {
  set.seed(semilla)
  data.frame(
    codigo = sample(c("uno", "1"), n, TRUE, c(p, 1 - p)),
    medida = round(rnorm(n, 100, 15), 1), stringsAsFactors = FALSE
  )
}

test_that("el formato de una columna intacta no cambia porque la muestra traiga otras filas", {
  skip_on_cran()
  con_fila <- 0L
  for (semilla in 1:12) {
    antes <- .tabla_proporciones(semilla)
    despues <- antes
    despues$medida[[1L]] <- despues$medida[[1L]] + 1
    filas <- .patrones_comparados(.perfil_proporciones(antes, muestra = 13),
                                  .perfil_proporciones(despues, muestra = 13))
    expect_false(any(filas$cambio %in% c("modificado", "aparecido", "desaparecido")))
    con_fila <- con_fila + nrow(filas)
    # La fila queda, con los dos valores y la severidad que tendria.
    expect_true(all(filas$cambio == "no_comparable"))
    expect_true(all(abs(filas$delta) >= 0.05))
    expect_true(all(filas$severidad %in% c("sospechoso", "error")))
    expect_true(all(grepl("cabe en lo que cambia una muestra", filas$descripcion)))
  }
  expect_gt(con_fila, 0L)
})

test_that("un cambio de formato que la muestra prueba se sigue afirmando", {
  skip_on_cran()
  antes <- .tabla_proporciones(1L, 4000L, 0.9)
  despues <- .tabla_proporciones(2L, 4000L, 0.6)
  for (par in list(c(400, 400), c(400, Inf), c(Inf, 400))) {
    filas <- .patrones_comparados(
      .perfil_proporciones(antes, muestra = par[[1L]], max_celdas_muestra = Inf),
      .perfil_proporciones(despues, muestra = par[[2L]], max_celdas_muestra = Inf)
    )
    if (!nrow(filas)) next
    expect_identical(filas$cambio, rep("modificado", 2L))
    expect_lt(filas$delta[filas$valor_actual == "a+"], -0.2)
  }
  # Con las tablas enteras no hay muestra que probar, por pocas filas que sean.
  chica <- data.frame(codigo = c("uno", "dos", "1"), stringsAsFactors = FALSE)
  otra <- data.frame(codigo = c("uno", "2", "1"), stringsAsFactors = FALSE)
  filas <- .patrones_comparados(.perfil_proporciones(chica), .perfil_proporciones(otra))
  expect_identical(filas$cambio, rep("modificado", 2L))
})

test_that("el signo de la muestra no se afirma contra el de la tabla", {
  skip_on_cran()
  perfil <- function(x) {
    .perfil_proporciones(data.frame(x = x, stringsAsFactors = FALSE), muestra = 2,
                         distinguir_mayusculas = FALSE)
  }
  casos <- list(
    list(c("a", "a", "1"), c("b", "a", "1")),
    list(c("a", "a", "1"), c("j", "1", "1")),
    list(c("l", "e", "z", "2"), c("5", "m", "w", "1"))
  )
  for (caso in casos) {
    filas <- .patrones_comparados(perfil(caso[[1L]]), perfil(caso[[2L]]))
    expect_gt(nrow(filas), 0L)
    expect_true(all(filas$cambio == "no_comparable"))
  }
})

test_that("las cotas de la tabla contienen lo que la muestra no leyo", {
  cotas <- function(p, leidos, sin_leer, cola = 0.01) {
    .proporcion_en_la_tabla_deriva(p, p, list(leidos = leidos, sin_leer = sin_leer), cola)
  }
  # Leida entera, la proporcion es la de la tabla.
  expect_identical(cotas(0.3, 10, 0), c(0.3, 0.3))
  # Con una fila sin leer, la tabla tiene la cuenta leida o una mas.
  expect_equal(cotas(1, 2, 1), c(2, 3) / 3)
  # Contra la cuenta directa: las tablas que hacen lo leido menos raro que `cola`.
  for (caso in list(c(3, 10, 25), c(0, 8, 40), c(8, 8, 40), c(17, 30, 12))) {
    total <- caso[[2L]] + caso[[3L]]
    posibles <- seq(0, total)
    arriba <- stats::phyper(caso[[1L]], posibles, total - posibles, caso[[2L]])
    abajo <- stats::phyper(caso[[1L]] - 1, posibles, total - posibles, caso[[2L]],
                           lower.tail = FALSE)
    sirven <- posibles[arriba > 0.01 & abajo > 0.01]
    expect_equal(cotas(caso[[1L]] / caso[[2L]], caso[[2L]], caso[[3L]]),
                 range(sirven) / total)
  }
  # Con una sola lectura que muestreo, el nivel es el del resto de la deriva.
  expect_equal(
    .cola_de_las_lecturas_deriva(list(leidos = 50, sin_leer = 100),
                                 list(leidos = 90, sin_leer = 0)),
    stats::pnorm(-.Z_RUIDO_DERIVA)
  )
})

test_that("un resumen lleno no prueba un cambio que la muestra no prueba", {
  skip_on_cran()
  afirmadas <- 0L
  frenadas <- 0L
  for (semilla in 1:20) {
    set.seed(semilla)
    antes <- data.frame(
      codigo = sample(c("ab 1", "1/2", "X", "a@b"), 60L, TRUE, c(.4, .2, .2, .2)),
      medida = round(rnorm(60L, 100, 15), 1), stringsAsFactors = FALSE
    )
    despues <- antes
    despues$medida <- despues$medida + 1
    filas <- .patrones_comparados(
      .perfil_proporciones(antes, muestra = 15, max_patrones = 2),
      .perfil_proporciones(despues, muestra = 15, max_patrones = 2)
    )
    afirmadas <- afirmadas + sum(filas$cambio != "no_comparable")
    frenadas <- frenadas + sum(grepl("estaba lleno, y la diferencia cabe", filas$descripcion))
  }
  expect_identical(afirmadas, 0L)
  expect_gt(frenadas, 0L)
})

test_that("un formato sin probar no calla lo que sale de la columna entera", {
  skip_on_cran()
  tabla <- function(semilla, p) {
    set.seed(semilla)
    data.frame(
      color = sample(c("rojo", "verde", "azul", "a/b"), 150L, TRUE, p),
      orden = seq_len(150L), stringsAsFactors = FALSE
    )
  }
  antes <- tabla(1L, c(.6, .2, .1, .1))
  despues <- tabla(2L, c(.2, .2, .2, .4))
  r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(
    .perfil_proporciones(antes, muestra = 15),
    .perfil_proporciones(despues, muestra = 15)
  ))))
  del_color <- r[r$columna %in% "color", , drop = FALSE]
  expect_true(any(del_color$aspecto == "patron" & del_color$cambio == "no_comparable"))
  expect_identical(del_color$cambio[del_color$aspecto == "deriva_categorias"], "modificado")
  expect_null(attr(r, "sin_probar"))
})

test_that("la severidad sale de lo que la muestra prueba de la tabla", {
  # 20.000 filas leidas de a 5.000 y un patron que baja 19,08 puntos: las
  # muestras ven 20,22 y salia `error` donde las tablas enteras dicen
  # `sospechoso`.
  lectura <- list(leidos = 5000, sin_leer = 15000)
  grado <- function(antes, ahora, lectura) {
    uno <- function(x) list(minimo = x, maximo = x)
    prueba <- .cambio_de_la_tabla_deriva(uno(antes), uno(ahora), ahora - antes,
                                         lectura, lectura)
    expect_true(prueba$probado)
    .grado_probado_deriva(ahora - antes, prueba$minimo, 0.2)
  }
  cerca <- grado(0.5, 0.2978, lectura)
  expect_identical(cerca$severidad, "sospechoso")
  # Lo que prueban con el nivel repartido entre las dos muestras.
  expect_match(cerca$aviso, "prueban: al menos 0.16", fixed = TRUE)
  expect_identical(grado(0.5, 0.25, lectura), list(severidad = "error", aviso = ""))
  expect_identical(grado(0.5, 0.35, lectura),
                   list(severidad = "sospechoso", aviso = ""))
  # Con la tabla entera, la del cambio medido.
  expect_identical(grado(0.5, 0.2978, list(leidos = 20000, sin_leer = 0))$severidad,
                   "error")
})

test_that("cerca del umbral la muestra no da una severidad mayor que la tabla", {
  skip_on_cran()
  grave <- function(a, b) {
    filas <- .patrones_comparados(a, b)
    filas <- filas[filas$cambio == "modificado", , drop = FALSE]
    if (nrow(filas)) max(match(filas$severidad, c("ok", "sospechoso", "error"))) else 0
  }
  muestra <- function(x) .perfil_proporciones(x, muestra = 400, max_celdas_muestra = Inf)
  vio_mas <- 0L
  for (semilla in c(1L, 2L, 6L, 10L)) {
    antes <- .tabla_proporciones(semilla, 4000L, 0.5)
    despues <- .tabla_proporciones(100L + semilla, 4000L, 0.32)
    de_la_tabla <- grave(.perfil_proporciones(antes), .perfil_proporciones(despues))
    filas <- .patrones_comparados(muestra(antes), muestra(despues))
    vio_mas <- vio_mas + any(abs(filas$delta) >= 0.2)
    expect_lte(grave(muestra(antes), muestra(despues)), de_la_tabla)
  }
  # En dos la muestra ve veinte puntos o mas, y la tabla cambia menos.
  expect_identical(vio_mas, 2L)
  # Uno lejos del umbral sigue siendo `error`.
  despues <- .tabla_proporciones(200L, 4000L, 0.1)
  expect_identical(grave(muestra(.tabla_proporciones(1L, 4000L, 0.5)), muestra(despues)), 3L)
})

test_that("la cuenta de un hallazgo tambien se gradua por lo probado, y el dominio por cruzar el tope", {
  fila <- function(tipo, severidad, n) {
    data.frame(tipo_hallazgo = tipo, severidad = severidad, n_afectados = n,
               unidad_conteo = "fila", evaluados_contables = 1000,
               stringsAsFactors = FALSE)
  }
  lecturas <- list(a = list(cubre = FALSE, filas = 1000, total = 10000),
                   b = list(cubre = FALSE, filas = 1000, total = 10000))
  probar <- function(tipo, antes, ahora, severidades) {
    .hallazgo_cambio_en_la_tabla_deriva(
      fila(tipo, severidades[[1L]], antes), fila(tipo, severidades[[2L]], ahora),
      c(1000, 1000), list(), lecturas, c(1L, 1L)
    )
  }
  conteo <- probar("numero_como_texto", 100, 310, c("sospechoso", "sospechoso"))
  expect_true(conteo$probado)
  expect_lt(conteo$minimo, 0.2)
  # Futuras: mas del 10 % es la columna entera. De 2 % a 11 % el cambio esta
  # probado y haber cruzado el 10 % no; hasta el 20 %, si.
  cerca <- probar("fecha_futura", 20, 110, c("sospechoso", "ok"))
  expect_false(cerca$probado)
  expect_match(cerca$motivo, "puede quedar del otro lado", fixed = TRUE)
  expect_true(probar("fecha_futura", 20, 200, c("sospechoso", "ok"))$probado)
  # Sin cambio de lectura no hay tope que cruzar.
  expect_true(probar("fecha_futura", 20, 110, c("sospechoso", "sospechoso"))$probado)
})
