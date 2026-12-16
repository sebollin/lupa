# Una politica distinta que decide todo en una columna -su universo, lo que
# cuenta como ausencia- decide tambien sus medidas: sobre la misma tabla, otra
# regla de aplicabilidad u otra lista de centinelas mueven la media, el rango y
# las categorias sin que cambien los datos. Esas filas no se afirman; las que la
# politica no puede mover, si.

.pm_perfil <- function(datos, fecha, ...) {
  suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.POSIXct(fecha, tz = "UTC"), nombre = "t",
    analizar_dependencias = FALSE, proteger_datos_personales = FALSE, ...
  )))
}

.pm_medidas_afirmadas <- function(r, columnas) {
  r <- as.data.frame(r)
  r <- r[as.character(r$columna) %in% columnas &
           as.character(r$aspecto) %in% c(
             "tipo_inferido", "faltantes", "cardinalidad", "alcance_resumen", "rango",
             "patron", "vocabulario", "deriva_media", "deriva_dispersion", "deriva_categorias"
           ) &
           !as.character(r$cambio) %in% c("no_comparable", "no_evaluado"), , drop = FALSE]
  paste(r$columna, r$aspecto, r$cambio)
}

.pm_datos <- function() {
  set.seed(18)
  n <- 240L
  d <- data.frame(g = rep(c("a", "b"), each = n / 2L), stringsAsFactors = FALSE)
  d$y <- ifelse(d$g == "a", round(rnorm(n, 10, 1), 2), round(rnorm(n, 500, 30), 2))
  d$cat <- ifelse(d$g == "a", sample(c("A", "B"), n, TRUE, c(0.85, 0.15)),
                  sample(c("A", "B"), n, TRUE, c(0.15, 0.85)))
  d$x <- round(rnorm(n, 10, 1), 2)
  d$x[seq(1L, n, by = 8L)] <- -888
  d
}

test_that("lo que decide una politica distinta no se afirma en las medidas de la columna", {
  skip_on_cran()
  d <- .pm_datos()
  # Otra regla de aplicabilidad en las mismas columnas.
  a <- .pm_perfil(d, "2026-01-01", aplicabilidad = list(y = ~ g == "a", cat = ~ g == "a"))
  b <- .pm_perfil(d, "2026-02-01", aplicabilidad = list(y = ~ g == "b", cat = ~ g == "b"))
  r <- suppressWarnings(suppressMessages(comparar_perfiles(a, b)))
  expect_true(any(r$aspecto == "configuracion_aplicabilidad"))
  expect_identical(.pm_medidas_afirmadas(r, c("y", "cat")), character())
  expect_false(any(r$aspecto %in% c("deriva_media", "deriva_dispersion", "deriva_categorias") &
                     r$columna %in% c("y", "cat")))
  # Otra lista de centinelas declarada para una columna.
  a <- .pm_perfil(d, "2026-01-01", sentinelas_numericos = list(x = -888))
  b <- .pm_perfil(d, "2026-02-01")
  r <- suppressWarnings(suppressMessages(comparar_perfiles(a, b)))
  expect_true(any(r$aspecto == "configuracion_sentinelas_numericos"))
  expect_identical(.pm_medidas_afirmadas(r, "x"), character())
  # Control: con la misma configuracion y otros datos, las medidas se afirman.
  otra <- d
  otra$y[otra$g == "a"] <- otra$y[otra$g == "a"] + 40
  a <- .pm_perfil(d, "2026-01-01", aplicabilidad = list(y = ~ g == "a"))
  b <- .pm_perfil(otra, "2026-02-01", aplicabilidad = list(y = ~ g == "a"))
  r <- suppressWarnings(suppressMessages(comparar_perfiles(a, b)))
  expect_true(length(.pm_medidas_afirmadas(r, "y")) > 0L)
})

test_that("otra regla que elige la tabla entera en los dos perfiles no decide las medidas", {
  skip_on_cran()
  set.seed(11)
  n <- 240L
  d1 <- data.frame(monto = round(runif(n, 100, 200), 2),
                   gasto = round(rnorm(n, 50, 5), 2))
  d2 <- d1
  d2$gasto <- d2$gasto + 40
  d2$gasto[1:20] <- d2$gasto[1:20] + 500
  # Las dos reglas se escriben distinto y eligen todas las filas: ningun
  # perfil tiene filas `no_aplica` ni indeterminadas en `gasto`.
  a <- .pm_perfil(d1, "2026-01-01", aplicabilidad = list(gasto = ~ monto > 0))
  b <- .pm_perfil(d2, "2026-02-01", aplicabilidad = list(gasto = ~ monto >= 1e-9))
  for (p in list(a, b)) {
    fila <- p$columnas[p$columnas$columna == "gasto", ]
    expect_equal(c(fila$n_no_aplica, fila$n_aplicabilidad_indeterminada), c(0, 0))
  }
  r <- suppressWarnings(suppressMessages(comparar_perfiles(a, b)))
  expect_true(any(r$aspecto == "configuracion_aplicabilidad"))
  afirmadas <- .pm_medidas_afirmadas(r, "gasto")
  expect_true(all(c("gasto cardinalidad modificado", "gasto rango modificado",
                    "gasto deriva_media modificado") %in% afirmadas))
  # Control: si una de las reglas deja filas afuera, no se prueba que las
  # medidas leyeron lo mismo.
  b <- .pm_perfil(d2, "2026-02-01", aplicabilidad = list(gasto = ~ monto >= 150))
  r <- suppressWarnings(suppressMessages(comparar_perfiles(a, b)))
  expect_identical(.pm_medidas_afirmadas(r, "gasto"), character())
  # Control: la misma cuenta de filas afuera no es el mismo universo.
  a <- .pm_perfil(d1, "2026-01-01", aplicabilidad = list(gasto = ~ seq_along(monto) > 20))
  b <- .pm_perfil(d2, "2026-02-01", aplicabilidad = list(gasto = ~ seq_along(monto) <= 220))
  expect_equal(a$columnas$n_no_aplica[a$columnas$columna == "gasto"],
                   b$columnas$n_no_aplica[b$columnas$columna == "gasto"])
  r <- suppressWarnings(suppressMessages(comparar_perfiles(a, b)))
  expect_identical(.pm_medidas_afirmadas(r, "gasto"), character())
})

test_that("sin regla el universo es la tabla entera: una regla de un solo lado que elige todo no calla la distribucion", {
  skip_on_cran()
  set.seed(16)
  n <- 240L
  d1 <- data.frame(x = round(runif(n, 1, 10), 2), y = seq(0, 100, length.out = n),
                   cat = rep(c("A", "B", "C"), length.out = n))
  # El minimo, el maximo y la cardinalidad no cambian: solo la distribucion.
  d2 <- d1
  d2$y <- 100 * (d1$y / 100)^2
  d2$cat <- rep(c("A", "A", "A", "A", "B", "C"), length.out = n)
  distribucion <- function(r) {
    r <- as.data.frame(r)
    sort(paste(r$columna, r$aspecto, r$cambio)[
      as.character(r$aspecto) %in% c("deriva_media", "deriva_categorias")
    ])
  }
  verdad <- distribucion(suppressWarnings(suppressMessages(comparar_perfiles(
    .pm_perfil(d1, "2026-01-01"), .pm_perfil(d2, "2026-02-01")
  ))))
  expect_identical(verdad, c("cat deriva_categorias modificado", "y deriva_media modificado"))
  todo <- list(y = ~ x > 0, cat = ~ x > 0)
  pares <- list(
    regla_en_el_actual = list(list(), list(aplicabilidad = todo)),
    regla_en_el_anterior = list(list(aplicabilidad = todo), list()),
    opcional_sin_faltantes = list(list(columnas_opcionales = c("y", "cat")), list())
  )
  for (nombre in names(pares)) {
    a <- do.call(.pm_perfil, c(list(d1, "2026-01-01"), pares[[nombre]][[1L]]))
    b <- do.call(.pm_perfil, c(list(d2, "2026-02-01"), pares[[nombre]][[2L]]))
    r <- suppressWarnings(suppressMessages(comparar_perfiles(a, b)))
    expect_true(any(grepl("^configuracion_", as.character(r$aspecto))), label = nombre)
    expect_identical(distribucion(r), verdad, label = nombre)
  }
  # Control: una regla de un solo lado que deja filas afuera sigue callando.
  a <- .pm_perfil(d1, "2026-01-01")
  b <- .pm_perfil(d2, "2026-02-01", aplicabilidad = list(y = ~ x > 5))
  expect_identical(.pm_medidas_afirmadas(suppressWarnings(suppressMessages(
    comparar_perfiles(a, b)
  )), "y"), character())
})

test_that("una columna opcional en un solo perfil con celdas vacias en el otro no es universo entero", {
  skip_on_cran()
  # El anterior declara `y` opcional y no tiene vacias; el actual no la declara
  # y tiene 20, que sin la declaracion se cuentan como faltantes.
  d1 <- data.frame(x = as.numeric(1:100), y = as.numeric(1:100))
  d2 <- d1
  d2$y[81:100] <- NA
  a <- .pm_perfil(d1, "2026-01-01", columnas_opcionales = "y")
  b <- .pm_perfil(d2, "2026-02-01")
  expect_equal(c(a$columnas$n_no_aplica, b$columnas$n_no_aplica), rep(0, 4L))
  r <- suppressWarnings(suppressMessages(comparar_perfiles(a, b)))
  # Los faltantes no se afirman; el rango, que sale de los valores presentes, si.
  expect_identical(.pm_medidas_afirmadas(r, "y"), "y rango modificado")
  expect_identical(r$cambio[r$columna %in% "y" & r$aspecto == "faltantes"], "no_comparable")
  # Las dos columnas eran iguales y dejaron de serlo: eso no lo decide la
  # declaracion, que no cambia los valores guardados.
  expect_identical(
    r$cambio[r$valor_anterior %in% "columnas_duplicadas"], "resuelto"
  )
  # Y al reves, con las vacias en el perfil anterior.
  r <- suppressWarnings(suppressMessages(comparar_perfiles(
    .pm_perfil(d2, "2026-01-01"),
    .pm_perfil(d1, "2026-02-01", columnas_opcionales = "y")
  )))
  expect_identical(.pm_medidas_afirmadas(r, "y"), "y rango modificado")
  expect_identical(
    r$cambio[r$valor_actual %in% "columnas_duplicadas"], "aparecido"
  )
})

test_that("solo una ausencia declarada en una de las dos cambia que dos columnas sean iguales", {
  skip_on_cran()
  n <- 60L
  valores <- c(-999, -999, NA, NA, 0, seq_len(n - 5L))
  d <- data.frame(g = rep(c("a", "b"), each = n / 2L), p = valores, q = valores)
  grupo <- function(...) {
    h <- .pm_perfil(d, "2026-01-01", ...)$hallazgos
    h <- h[h$tipo_hallazgo == "columnas_duplicadas", , drop = FALSE]
    paste(h$columna, h$severidad, h$evidencia)
  }
  sin_politica <- grupo()
  expect_identical(length(sin_politica), 1L)
  politicas <- list(
    list(aplicabilidad = list(p = ~ g == "a")), list(columnas_opcionales = "q"),
    list(sentinelas_numericos = -999), list(cadenas_ausencia = "a"),
    list(normalizar = FALSE),
    list(dominios = list(p = list(minimo = 0)))
  )
  for (politica in politicas) {
    expect_identical(do.call(grupo, politica), sin_politica, label = names(politica))
  }
  # Declarado en una sola, sus celdas se leen como `NA` y las de la otra no.
  en_una <- list(sentinelas_numericos = list(p = -999))
  expect_length(do.call(grupo, en_una), 0L)
  r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(
    .pm_perfil(d, "2026-01-01"), do.call(.pm_perfil, c(list(d, "2026-02-01"), en_una))
  ))))
  r <- r[r$aspecto == "hallazgo" & r$valor_anterior %in% "columnas_duplicadas", ]
  expect_identical(as.character(r$cambio), "no_comparable")
})

# Las filas de una medida, como se afirman: el cambio y sus dos valores.
.pm_fila <- function(a, b, aspecto, columna = "v") {
  r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
  r <- r[r$columna %in% columna & r$aspecto == aspecto, , drop = FALSE]
  paste(r$cambio, r$valor_anterior, r$valor_actual)
}

test_that("un centinela declarado adentro del rango no calla el rango ni la cardinalidad", {
  skip_on_cran()
  set.seed(5)
  a <- data.frame(v = c(round(stats::runif(117, 10, 20), 2), 500, 600, 700))
  b <- a
  b$v[118:120] <- 12
  lista <- c(-9, -99, -999, -9999, 999, 15)
  expect_false(15 %in% c(a$v, b$v))
  verdad <- list(.pm_perfil(a, "2026-01-01"), .pm_perfil(b, "2026-02-01"))
  for (aspecto in c("rango", "cardinalidad")) {
    esperado <- .pm_fila(verdad[[1L]], verdad[[2L]], aspecto)
    expect_match(esperado, "^modificado")
    expect_identical(.pm_fila(
      .pm_perfil(a, "2026-01-01"), .pm_perfil(b, "2026-02-01", sentinelas_numericos = lista),
      aspecto
    ), esperado)
    expect_identical(.pm_fila(
      .pm_perfil(a, "2026-01-01", sentinelas_numericos = list(v = lista)),
      .pm_perfil(b, "2026-02-01"), aspecto
    ), esperado)
  }
  # Con una fecha declarada, ninguna medida: se acusa y sigue en la columna.
  set.seed(14)
  fechas <- as.Date("2022-01-01") + sample(0:700, 200L, TRUE)
  a <- data.frame(v = c(fechas, rep(as.Date("1900-01-01"), 20L)))
  b <- a
  b$v[201:220] <- as.Date("2022-07-01")
  for (declarada in c("2022-06-02", "1900-01-01", "2022-07-01")) {
    r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(
      .pm_perfil(a, "2026-01-01"), .pm_perfil(b, "2026-02-01", centinelas_fecha = declarada)
    ))))
    expect_true(all(r$cambio[r$aspecto %in% c("rango", "cardinalidad")] == "modificado"))
    expect_identical(sum(r$aspecto %in% c("rango", "cardinalidad")), 2L)
  }
})

test_that("una lista de valores calla el rango solo si mueve un extremo", {
  skip_on_cran()
  set.seed(8)
  base <- round(stats::runif(60L, 20, 80), 1)
  # Cada entrega, con sus extremos y con seis apariciones del valor o ninguna.
  entrega <- function(extremos, valor, veces, texto) {
    x <- c(base, extremos, rep(valor, veces))
    data.frame(v = if (texto) as.character(x) else x, stringsAsFactors = FALSE)
  }
  casos <- expand.grid(
    valor = c(50.5, 10, 90, 95, 2000), antes = c(0L, 6L), ahora = c(0L, 6L),
    politica = c("sentinelas_numericos", "texto", "cadenas_ausencia"),
    stringsAsFactors = FALSE
  )
  afirmadas <- 0L
  for (i in seq_len(nrow(casos))) {
    caso <- casos[i, ]
    texto <- caso$politica != "sentinelas_numericos"
    a <- entrega(c(10, 90), caso$valor, caso$antes, texto)
    b <- entrega(c(15, 95), caso$valor, caso$ahora, texto)
    politica <- if (identical(caso$politica, "cadenas_ausencia")) {
      list(cadenas_ausencia = as.character(caso$valor))
    } else list(sentinelas_numericos = caso$valor)
    perfil <- function(d, fecha, declara) {
      do.call(.pm_perfil, c(list(d, fecha), if (declara) politica))
    }
    p <- list(perfil(a, "2026-01-01", FALSE), perfil(a, "2026-01-01", TRUE),
              perfil(b, "2026-02-01", FALSE), perfil(b, "2026-02-01", TRUE))
    sin_lista <- .pm_fila(p[[1L]], p[[3L]], "rango")
    con_lista <- .pm_fila(p[[2L]], p[[4L]], "rango")
    for (mixta in list(.pm_fila(p[[1L]], p[[4L]], "rango"),
                       .pm_fila(p[[2L]], p[[3L]], "rango"))) {
      info <- paste(unlist(caso), collapse = " ")
      if (length(mixta) && startsWith(mixta, "modificado")) {
        afirmadas <- afirmadas + 1L
        # Lo afirmado es lo mismo sin la lista en ninguno y con ella en los dos.
        expect_identical(mixta, sin_lista, info = info)
        expect_identical(mixta, con_lista, info = info)
      }
      # Y si la lista no cambia la respuesta, no la calla.
      if (identical(sin_lista, con_lista)) expect_identical(mixta, sin_lista, info = info)
    }
  }
  # El valor de adentro, en sus 24 combinaciones, y el de afuera que no esta.
  expect_identical(afirmadas, 30L)
})

test_that("ninguna medida afirmada difiere de la misma lista en los dos lados", {
  skip_on_cran()
  set.seed(2027)
  columnas <- list(
    numero = function(n, k) sample(0:k, n, TRUE),
    texto = function(n, k) as.character(sample(0:k, n, TRUE)),
    coma = function(n, k) sub(".", ",", sprintf("%.1f", stats::runif(n, 0, k)), fixed = TRUE),
    fecha = function(n, k) as.Date("2020-01-01") + sample(0:k, n, TRUE),
    texto_fecha = function(n, k) as.character(as.Date("2020-01-01") + sample(0:k, n, TRUE))
  )
  medidas <- c("tipo_inferido", "cardinalidad", "rango", "patron")
  afirmadas <- 0L
  for (i in 1:24) {
    clase <- sample(names(columnas), 1L)
    k <- sample(c(5L, 60L, 900L), 1L)
    a <- columnas[[clase]](50L, k)
    b <- columnas[[clase]](50L, 2L * k)
    politica <- switch(
      clase, numero = "sentinelas_numericos", fecha = "centinelas_fecha",
      texto_fecha = sample(c("centinelas_fecha", "cadenas_ausencia"), 1L),
      sample(c("sentinelas_numericos", "cadenas_ausencia"), 1L)
    )
    # Presentes, los extremos de cada entrega y ausentes de adentro y de afuera.
    orden <- function(x) {
      x[order(if (clase %in% c("texto", "coma")) {
        as.numeric(sub(",", ".", x, fixed = TRUE))
      } else x)]
    }
    candidatos <- c(
      as.character(c(a[1:2], orden(a)[c(1L, 50L)], orden(b)[c(1L, 50L)])),
      if (grepl("fecha", clase)) c("1900-01-01", "2020-01-03", "2040-01-01") else {
        c("-5", "3.5", "7", "5000")
      }
    )
    lista <- function() {
      x <- unique(sample(candidatos, sample(1:3, 1L)))
      if (identical(politica, "sentinelas_numericos")) {
        x <- as.numeric(sub(",", ".", x, fixed = TRUE))
      }
      stats::setNames(list(x), politica)
    }
    listas <- list(if (i %% 3L) lista() else list(), lista())
    perfil <- function(x, fecha, l) {
      do.call(.pm_perfil, c(list(data.frame(v = x, stringsAsFactors = FALSE), fecha), l))
    }
    pa <- lapply(listas, perfil, x = a, fecha = "2026-01-01")
    pb <- lapply(listas, perfil, x = b, fecha = "2026-02-01")
    for (medida in medidas) {
      mixta <- .pm_fila(pa[[1L]], pb[[2L]], medida)
      if (!length(mixta) || any(startsWith(mixta, "no_comparable"))) next
      afirmadas <- afirmadas + 1L
      info <- paste(i, clase, politica, medida, paste(unlist(listas), collapse = " "))
      expect_identical(mixta, .pm_fila(pa[[1L]], pb[[1L]], medida), info = info)
      expect_identical(mixta, .pm_fila(pa[[2L]], pb[[2L]], medida), info = info)
    }
  }
  expect_gt(afirmadas, 25L)
})
