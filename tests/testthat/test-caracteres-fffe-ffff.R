# U+FFFE y U+FFFF son UTF-8 valido, pero `chartr()` y `stringdist` no los leen:
# con una celda que los trajera `perfilar()` abortaba entero ("invalid input ...
# in 'utf8towcs'"), y el error de `stringdist` sale de sus hilos y puede voltear
# la sesion. La referencia es la misma tabla con U+1FFFE, que tampoco es una letra
# y las dos si leen: lo medido tiene que ser lo mismo.
testthat::skip_on_cran()

.ffx_signos <- intToUtf8(c(0xFFFE, 0xFFFF), multiple = TRUE)
.ffx_testigo <- intToUtf8(0x1FFFE)
.ffx_callar <- function(expr) suppressWarnings(suppressMessages(expr))
.ffx_tabla <- function(s) data.frame(
  id = 1:8, stringsAsFactors = FALSE,
  t = c(paste0("AB", s), "abc", "abd", "abe", paste0(" \u00c1b", s, " "), NA,
        s, "abc")
)
.ffx_como_testigo <- function(x, s) {
  if (is.character(x)) gsub(s, .ffx_testigo, x, fixed = TRUE) else x
}

test_that("`.chartr_texto()` traduce como `chartr()` y conserva U+FFFE y U+FFFF", {
  # Con el mapa largo, con un rango y con celdas NA, vacias y `latin1`.
  latin <- "\u00d1and\u00fa"
  latin <- iconv(latin, "UTF-8", "latin1")
  for (s in .ffx_signos) {
    x <- c(paste0("\u00c1B", s, "C", s), s, "\u00c1BC", NA, "", "abc", latin)
    esperado <- c(paste0("\u00e1b", s, "c", s), s, "\u00e1bc", NA, "", "abc",
                  "\u00f1and\u00fa")
    expect_identical(enc2utf8(.normalizacion_minusculas_vector(x)), esperado)
    expect_identical(enc2utf8(.chartr_texto("A-C", "a-c", x[c(1, 3, 6)])),
                     c(paste0("\u00c1b", s, "c", s), "\u00c1bc", "abc"))
    expect_identical(.minusculas_ascii(c(a = paste0("AB", s))),
                     c(a = paste0("ab", s)))
  }
  # Cualquier otro error sigue siendo el de `chartr()`.
  expect_error(.chartr_texto("abc", "a", "abc"), "old")
})

test_that("solo `.chartr_texto()` y las dos envolturas llaman a las primitivas", {
  ns <- asNamespace("lupa")
  nombres <- ls(ns, all.names = TRUE)
  usan <- function(primitivas) {
    usa <- vapply(nombres, function(nombre) {
      f <- get(nombre, envir = ns)
      is.function(f) && !is.primitive(f) &&
        any(primitivas %in% all.names(body(f)))
    }, logical(1L))
    sort(names(usa)[usa], method = "radix")
  }
  expect_identical(usan("chartr"), ".chartr_texto")
  expect_identical(
    usan(c("stringdist", "stringdistmatrix", "amatch", "afind", "qgrams")),
    c(".distancias_pares_duplicados", ".matriz_distancias_duplicados")
  )
})

test_that("`perfilar()` sale completo y mide lo mismo que con otro caracter", {
  referencia <- .ffx_callar(perfilar(.ffx_tabla(.ffx_testigo), fecha = "2026-01-15"))
  for (s in .ffx_signos) {
    datos <- .ffx_tabla(s)
    for (forma in c("texto", "factor", "nombre")) {
      d <- datos
      if (forma == "factor") d$t <- factor(d$t)
      if (forma == "nombre") names(d)[[2L]] <- paste0("T", s)
      p <- .ffx_callar(perfilar(d, fecha = "2026-01-15"))
      expect_identical(p$columnas$n_distintos[[2L]], 6L, info = forma)
      expect_identical(p$columnas$n_faltantes[[2L]], 1L, info = forma)
    }
    p <- .ffx_callar(perfilar(datos, fecha = "2026-01-15"))
    for (campo in names(p$columnas)) {
      expect_identical(.ffx_como_testigo(p$columnas[[campo]], s),
                       referencia$columnas[[campo]], info = campo)
    }
    expect_identical(p$hallazgos$tipo_hallazgo, referencia$hallazgos$tipo_hallazgo)
    otra <- datos
    otra$t[[2L]] <- paste0("z", s)
    expect_s3_class(
      .ffx_callar(comparar_perfiles(p, perfilar(otra, fecha = "2026-01-16"))),
      "deriva_perfil"
    )
  }
})

test_that("el plan de limpieza se aplica y no toca esos caracteres", {
  for (s in .ffx_signos) {
    datos <- .ffx_tabla(s)
    p <- .ffx_callar(perfilar(datos, fecha = "2026-01-15"))
    plan <- .ffx_callar(planificar_limpieza(p, datos))
    plan$aplicar <- plan$estrategia == "recortar_espacios"
    r <- .ffx_callar(aplicar(plan, datos))
    esperado <- datos$t
    if (any(plan$aplicar)) esperado[[5L]] <- paste0("\u00c1b", s)
    expect_identical(r$datos$t, esperado)
    expect_identical(.a_mayusculas_vector(datos$t[c(2, 5)]),
                     c("ABC", paste0(" \u00c1B", s, " ")))
  }
})

test_that("las distancias son las exactas en todos los caminos", {
  testthat::skip_if_not_installed("stringdist")
  base <- function(s) c(
    paste0("montevideo", s), "montevideo", paste0("monte", s, "video"),
    paste0(s, s, "salto"), "salto", "saltto", paste0("artigas ", s), "artigas"
  )
  tabla <- function(s) data.frame(id = 1:40, t = paste0(
    rep(base(s), 5L), rep(c("", " norte", " sur", " este", " oeste"), each = 8L)
  ), stringsAsFactors = FALSE)
  for (s in .ffx_signos) {
    expect_identical(
      .distancias_pares_duplicados(paste0("ab", s), c("ab", "abc", paste0("ab", s)),
                                   "osa", 1L),
      c(1, 1, 0)
    )
    # Los dos juntos, y con el primer reemplazo ocupado por el propio texto.
    ocupado <- intToUtf8(0x10FFFF)
    expect_identical(
      .distancias_pares_duplicados(paste0("a", .ffx_signos, ocupado),
                                   paste0("a", ocupado, ocupado), "osa", 1L),
      c(1, 1)
    )
    expect_identical(.distancias_pares_duplicados(
      .ffx_signos[[1L]], .ffx_signos[[2L]], "osa", 1L
    ), 1)
    # LSH elige los pares por el contenido de los textos, y con otro signo puede
    # ver otros: los que ve tienen la distancia de la comparacion de todos.
    buscar <- function(...) {
      pares <- .ffx_callar(detectar_duplicados_aproximados(
        tabla(s), "t", max_resultados = 1e4L, nucleos = 1L, ...
      ))$pares
      stats::setNames(pares$distancia, paste(pares$fila_1, pares$fila_2))
    }
    todos <- buscar()
    vistos <- buscar(estrategia = "lsh")
    expect_gt(length(vistos), 0)
    expect_true(all(names(vistos) %in% names(todos)))
    expect_identical(vistos, todos[names(vistos)])
    for (modo in list(list(), list(lotes = TRUE), list(metodo = "osa", umbral = 1))) {
      pares <- lapply(list(s, .ffx_testigo), function(x) {
        .ffx_callar(do.call(detectar_duplicados_aproximados, c(
          list(tabla(x), "t", max_resultados = 1e4L, nucleos = 1L), modo
        )))$pares[, c("fila_1", "fila_2", "distancia")]
      })
      expect_gt(nrow(pares[[1L]]), 0)
      expect_identical(pares[[1L]], pares[[2L]], info = deparse(modo)[[1L]])
    }
  }
})

test_that("`medir()`, `medir_dbi()` y `perfilar_dbi()` tambien", {
  testthat::skip_if_not_installed("RSQLite")
  testthat::skip_if_not_installed("stringdist")
  for (s in .ffx_signos) {
    datos <- .ffx_tabla(s)
    datos$t[c(3L, 4L)] <- paste0("montevide", c(s, "o"))
    m <- modelo(instanciar(
      especializar(metricas_referencial()$CorrectitudSemFuerte, "enlista"),
      "d", "t", referencial = referencial(
        data.frame(k = c(paste0("AB", s), "abc", paste0("montevideo", s))),
        clave = "k", nombre = "lista"
      )
    ))
    memoria <- .ffx_callar(medir(m, datos))
    # A mano: la 1 y la 5 -por la caja, la tilde y los espacios-, y los "abc".
    expect_identical(memoria$fila[memoria$resultado == 1], c(1L, 2L, 5L, 8L))
    cerca <- grepl("distancia=", memoria$objeto_medible, fixed = TRUE)
    expect_identical(memoria$fila[cerca], c(3L, 4L))
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    DBI::dbWriteTable(con, "d", datos)
    expect_no_error(.ffx_callar(medir_dbi(m, con, estrategia_no_sql = "bloques")))
    for (bloque in list(NULL, 3L)) {
      fila <- .ffx_callar(perfilar_dbi(
        con, "d", bloque_filas = bloque, fecha = "2026-01-15"
      ))$resumen_tabla$columnas[2L, ]
      expect_equal(as.numeric(fila$n_validos), 7)
      expect_equal(as.numeric(fila$n_distintos), 6)
    }
    DBI::dbDisconnect(con)
  }
})
