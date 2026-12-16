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
