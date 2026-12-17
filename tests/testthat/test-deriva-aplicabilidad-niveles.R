# Una regla de aplicabilidad solo se da por la misma que otra si se puede
# certificar: columnas de un tipo de base, constantes atomicas, operadores y
# funciones de R base sin estado, y valores atomicos tomados de afuera. Lo que
# no se certifica se declara, aunque se escriba igual.

.niveles_perfil <- function(datos, fecha, regla) {
  suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.POSIXct(fecha, tz = "UTC"), nombre = "t",
    analizar_dependencias = FALSE, aplicabilidad = list(v = regla)
  )))
}

.niveles_comparar <- function(a, b) {
  as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
}

.niveles_afirmadas <- function(r) {
  h <- r[r$aspecto %in% c("hallazgo", "severidad_hallazgo", "conteo_hallazgo") &
           r$columna %in% "v", , drop = FALSE]
  h[!as.character(h$cambio) %in% c("no_comparable", "no_evaluado"), , drop = FALSE]
}

# `v` es constante donde `g` es "a" y tiene, donde es el otro valor, atipicos
# que el perfil nuevo arregla.
.niveles_datos <- function(arreglados = FALSE, otro = "b") {
  n <- 200L
  d <- data.frame(x = seq_len(n), g = rep(c("a", otro), each = n / 2L),
                  stringsAsFactors = FALSE)
  d$v <- ifelse(d$g == "a", 5, round(50 + (seq_len(n) %% 17), 1))
  d$v[c(110L, 120L, 130L, 140L)] <- if (arreglados) 55 else c(900, 950, -800, 1000)
  d$v[c(150L, 160L)] <- NA
  d
}

test_that("una formula anidada o una funcion propia no se certifican", {
  skip_on_cran()
  d <- .niveles_datos()
  # Lo que leen se cambia entre los dos perfiles, sobre los mismos datos: la
  # verdad es que nada cambio en los datos.
  pares <- list(
    formula = list(
      local({ k <- 10; ~ as.vector(stats::model.frame(~ I(x <= k), data.frame(x = x))[[1L]]) }),
      local({ k <- 190; ~ as.vector(stats::model.frame(~ I(x <= k), data.frame(x = x))[[1L]]) })
    ),
    get = list(
      local({ f <- local({ k <- 10; function(z) z <= get("k") }); ~ f(x) }),
      local({ f <- local({ k <- 190; function(z) z <= get("k") }); ~ f(x) })
    ),
    funcion = list(local({ f <- function(z) z <= 10; ~ f(x) }),
                   local({ f <- function(z) z <= 10; ~ f(x) }))
  )
  for (nombre in names(pares)) {
    r <- .niveles_comparar(.niveles_perfil(d, "2026-01-01", pares[[nombre]][[1L]]),
                           .niveles_perfil(d, "2026-02-01", pares[[nombre]][[2L]]))
    fila <- r[r$aspecto == "configuracion_aplicabilidad", , drop = FALSE]
    expect_identical(as.character(fila$cambio), "no_comparable", info = nombre)
    expect_identical(as.character(fila$severidad), "error", info = nombre)
    expect_match(fila$descripcion, "no se puede comparar", fixed = TRUE, info = nombre)
    expect_identical(nrow(.niveles_afirmadas(r)), 0L, info = nombre)
  }
})

test_that("una constante se compara por todo lo que la regla puede distinguir", {
  skip_on_cran()
  # El signo del cero: `0 == -0`, pero `1/0` es `Inf` y `1/-0` es `-Inf`. Sobre
  # los mismos datos, la regla es otra y no se afirma nada.
  d <- .niveles_datos()
  r <- .niveles_comparar(
    .niveles_perfil(d, "2026-01-01", local({ k <- 0; ~ 1 / k > 0 })),
    .niveles_perfil(d, "2026-02-01", local({ k <- -0; ~ 1 / k > 0 }))
  )
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_identical(nrow(.niveles_afirmadas(r)), 0L)
  # El mismo texto en latin1 y en UTF-8, tambien en los nombres.
  texto <- intToUtf8(c(98L, 233L))
  latin <- iconv(texto, "UTF-8", "latin1")
  expect_identical(Encoding(latin), "latin1")
  r <- .niveles_comparar(
    .niveles_perfil(.niveles_datos(otro = texto), "2026-01-01",
                    local({ k <- stats::setNames(latin, latin); ~ g %in% k })),
    .niveles_perfil(.niveles_datos(TRUE, otro = texto), "2026-02-01",
                    local({ k <- stats::setNames(texto, texto); ~ g %in% k }))
  )
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 0L)
  atipicos <- r[r$aspecto == "hallazgo" & r$valor_anterior %in% "outliers", ]
  expect_identical(as.character(atipicos$cambio), "resuelto")
  r <- .niveles_comparar(
    .niveles_perfil(.niveles_datos(otro = texto), "2026-01-01",
                    local({ k <- stats::setNames(1:2, c(latin, "x")); ~ g == names(k)[[1L]] })),
    .niveles_perfil(.niveles_datos(TRUE, otro = texto), "2026-02-01",
                    local({ k <- stats::setNames(1:2, c(texto, "x")); ~ g == names(k)[[1L]] }))
  )
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 0L)
  atipicos <- r[r$aspecto == "hallazgo" & r$valor_anterior %in% "outliers", ]
  expect_identical(as.character(atipicos$cambio), "resuelto")
  # `NA` y `NaN` no son el mismo valor para `%in%`.
  r <- .niveles_comparar(
    .niveles_perfil(.niveles_datos(), "2026-01-01", local({ k <- c(NA_real_, 5); ~ v %in% k })),
    .niveles_perfil(.niveles_datos(), "2026-02-01", local({ k <- c(NaN, 5); ~ v %in% k }))
  )
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_identical(nrow(.niveles_afirmadas(r)), 0L)
})

test_that("lo que depende de la sesion no se certifica", {
  skip_on_cran()
  # Ordenar textos depende del locale, y una fecha-hora contra un texto o en
  # `%in%`, de la zona horaria.
  con_hora <- function(arreglados = FALSE) {
    d <- .niveles_datos(arreglados)
    d$h <- as.POSIXct("2026-01-01", tz = "UTC") + seq_len(200L) * 3600
    d$t <- format(d$h, "%Y-%m-%d %H:%M:%S", tz = "UTC")
    d$f <- factor(d$t)
    d
  }
  pares <- list(orden = ~ g > "a", hora = ~ h > "2026-01-03",
                hora_en = ~ is.na(h) | !(h %in% 0),
                hora_columna = ~ h == t | x > 100, columna_hora = ~ t != h | x > 100,
                hora_factor = ~ h == f | x > 100)
  for (nombre in names(pares)) {
    r <- .niveles_comparar(.niveles_perfil(con_hora(), "2026-01-01", pares[[nombre]]),
                           .niveles_perfil(con_hora(TRUE), "2026-02-01", pares[[nombre]]))
    expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L, info = nombre)
    expect_identical(nrow(.niveles_afirmadas(r)), 0L, info = nombre)
  }
  # Un factor ordenado contra un texto se ordena por sus niveles.
  ordenado <- function(arreglados = FALSE) {
    d <- .niveles_datos(arreglados)
    d$o <- factor(rep(c("bajo", "alto"), each = 100L), levels = c("bajo", "alto"),
                  ordered = TRUE)
    d
  }
  r <- .niveles_comparar(.niveles_perfil(ordenado(), "2026-01-01", ~ o > "bajo"),
                         .niveles_perfil(ordenado(TRUE), "2026-02-01", ~ "bajo" < o))
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 0L)
  atipicos <- r[r$aspecto == "hallazgo" & r$valor_anterior %in% "outliers", ]
  expect_identical(as.character(atipicos$cambio), "resuelto")
})

test_that("una funcion pura de base se certifica, y lo que no lo es no", {
  skip_on_cran()
  # `:`, `seq_len()` e `is.finite()` son de base, sin metodos para un vector
  # sin clase y sin estado: la misma regla es la misma. Un entero contra un
  # texto se escribe igual con cualquier `scipen`.
  reglas <- list(~ x %in% 101:200, ~ is.finite(x) & x > 100,
                 ~ x %in% (100 + seq_len(100)), ~ g != 10L & x != "5")
  for (regla in reglas) {
    info <- paste(deparse(regla), collapse = " ")
    r <- .niveles_comparar(.niveles_perfil(.niveles_datos(), "2026-01-01", regla),
                           .niveles_perfil(.niveles_datos(TRUE), "2026-02-01", regla))
    expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 0L, info = info)
    atipicos <- r[r$aspecto == "hallazgo" & r$valor_anterior %in% "outliers", ]
    expect_identical(as.character(atipicos$cambio), "resuelto", info = info)
    r <- .niveles_comparar(.niveles_perfil(.niveles_datos(), "2026-01-01", regla),
                           .niveles_perfil(.niveles_datos(), "2026-02-01", regla))
    expect_identical(nrow(r), 0L, info = info)
  }
  # Un texto contra un numero: el numero se escribe como texto con `scipen`.
  # `nchar()` depende de la codificacion, de la sesion o del texto. Un metodo
  # propio de `[[` para la clase de la columna cambia la regla.
  con_factor <- function(arreglados = FALSE) {
    d <- .niveles_datos(arreglados)
    d$f <- factor(d$g)
    d
  }
  pares <- list(
    texto_numero = list(~ g != 100000, ~ g != 100000),
    factor_numero = list(~ f != 1, ~ f != 1),
    caracteres = list(~ nchar(g) == 1, ~ nchar(g) == 1),
    bytes = list(~ nchar(g, type = "bytes") == 1, ~ nchar(g, type = "bytes") == 1),
    metodo = list(local({
      `[[.factor` <- function(x, ...) "b"
      ~ f[[1L]] == "a" | x > 0
    }), ~ f[[1L]] == "a" | x > 0)
  )
  for (nombre in names(pares)) {
    r <- .niveles_comparar(.niveles_perfil(con_factor(), "2026-01-01", pares[[nombre]][[1L]]),
                           .niveles_perfil(con_factor(TRUE), "2026-02-01", pares[[nombre]][[2L]]))
    expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L, info = nombre)
    expect_identical(nrow(.niveles_afirmadas(r)), 0L, info = nombre)
  }
})

test_that("un metodo registrado para la clase de la columna no se certifica", {
  skip_on_cran()
  # Registrado, el metodo va a la tabla de base: R lo encuentra antes que el
  # de base aunque este se vea desde la regla.
  original <- get("[[.factor", envir = baseenv())
  on.exit(registerS3method("[[", "factor", original, envir = baseenv()), add = TRUE)
  datos <- function(arreglados = FALSE) {
    d <- .niveles_datos(arreglados)
    d$f <- factor(d$g)
    d
  }
  regla <- ~ f[[1L]] == "a" | x > 100
  registerS3method("[[", "factor", function(x, ...) "b", envir = globalenv())
  a <- .niveles_perfil(datos(), "2026-01-01", regla)
  registerS3method("[[", "factor", original, envir = baseenv())
  b <- .niveles_perfil(datos(TRUE), "2026-02-01", regla)
  expect_identical(a$meta$huellas_aplicabilidad$reglas$v$nivel, "c")
  expect_identical(b$meta$huellas_aplicabilidad$reglas$v$nivel, "a")
  r <- .niveles_comparar(a, b)
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_identical(nrow(.niveles_afirmadas(r)), 0L)
})

test_that("la lista de funciones certificadas cumple su criterio", {
  skip_on_cran()
  # Cada una es de base y primitiva, o no despacha con `UseMethod()`: una que
  # despacha busca un metodo tambien para un vector sin clase.
  for (nombre in setdiff(.FUNCIONES_REGLA_CERTIFICADAS_DERIVA, c("(", "{"))) {
    f <- get(nombre, envir = baseenv())
    expect_true(is.primitive(f) || !"UseMethod" %in% all.names(body(f)), info = nombre)
  }
  # Las que dependen del locale, de las opciones o del azar no estan.
  fuera <- c("tolower", "toupper", "format", "as.character", "Sys.time", "runif",
             "sample", "rev", "grepl", "sort", "order", "nchar")
  expect_false(any(fuera %in% .FUNCIONES_REGLA_CERTIFICADAS_DERIVA))
})

test_that("las genericas de cada funcion certificada se enumeran por construccion", {
  skip_on_cran()
  # Una clase de prueba define un metodo para cada generica S3 de R -las
  # internas, las de grupo y las de base que llaman a `UseMethod()`- que anota
  # su nombre, sigue y devuelve el resultado con la clase de su argumento, para
  # ver tambien lo que se despacha despues (segunda etapa). Va sola y sobre las
  # clases de base que la conservan, con uno y dos argumentos con clase; lo que
  # despacha cada funcion de la lista tiene que estar en sus genericas.
  anotadas <- new.env()
  internas <- get(".get_internal_S3_generics", envir = asNamespace("tools"))()
  de_base <- Filter(function(n) {
    f <- get(n, envir = baseenv())
    is.function(f) && !is.primitive(f) && "UseMethod" %in% all.names(body(f))
  }, ls(baseenv()))
  genericas <- setdiff(unique(c(.S3PrimitiveGenerics, internas, de_base)),
                       c("print", "format", "summary", "str", "toString"))
  sin_clase <- c("length", "dim", "names", "dimnames", "is.na", "anyNA", "levels",
                 "as.character", "as.vector", "as.double", "as.numeric", "as.integer",
                 "as.logical", "as.complex", "as.raw", "mtfrm", "xtfrm", "is.numeric",
                 "is.finite", "is.infinite", "is.nan", "is.array", "is.matrix",
                 "length<-", "dim<-", "dimnames<-", "names<-", "levels<-",
                 "as.environment", "as.call", "all", "any", "range", "max", "min", "sum",
                 "prod", "unique", "duplicated", "rev", "sort", "order")
  metodos <- list()
  for (g in c(genericas, "Ops", "Math", "Summary", "Complex")) {
    metodos[[paste0(g, ".lupasonda")]] <- local({
      nombre <- g
      if (identical(nombre, "Ops")) {
        function(e1, e2) {
          assign(nombre, TRUE, envir = anotadas)
          r <- NextMethod()
          if (is.atomic(r) && !is.null(r) && !inherits(r, "lupasonda")) {
            r <- tryCatch({
              class(r) <- "lupasonda"
              r
            }, error = function(e) r)
          }
          r
        }
      } else if (nombre %in% sin_clase) {
        function(x, ...) {
          assign(nombre, TRUE, envir = anotadas)
          NextMethod()
        }
      } else {
        function(x, ...) {
          assign(nombre, TRUE, envir = anotadas)
          r <- NextMethod()
          if (is.atomic(r) && !is.null(r) && !inherits(r, "lupasonda") &&
              length(r) == length(unclass(x))) {
            r <- tryCatch({
              class(r) <- c("lupasonda", setdiff(oldClass(x), "lupasonda"))
              r
            }, error = function(e) r)
          }
          r
        }
      }
    })
  }
  tabla <- get(".__S3MethodsTable__.", envir = .BaseNamespaceEnv)
  previos <- mget(names(metodos), envir = tabla, ifnotfound = list(NULL))
  for (n in names(metodos)) assign(n, metodos[[n]], envir = tabla)
  on.exit(for (n in names(metodos)) {
    if (is.null(previos[[n]])) rm(list = n, envir = tabla) else assign(n, previos[[n]], envir = tabla)
  }, add = TRUE)
  bases <- list(
    numero = function(v) structure(v, class = "lupasonda"),
    fecha = function(v) structure(as.Date("2026-01-01") + v, class = c("lupasonda", "Date")),
    fechahora = function(v) {
      structure(as.POSIXct("2026-01-01", tz = "UTC") + v * 3600,
                class = c("lupasonda", "POSIXct", "POSIXt"))
    },
    duracion = function(v) structure(v, units = "secs", class = c("lupasonda", "difftime")),
    factor = function(v) {
      structure(as.integer(ifelse(is.na(v), NA, (v %% 3) + 1)), levels = c("a", "b", "c"),
                class = c("lupasonda", "factor"))
    }
  )
  llamadas <- list(
    "!" = "!x", "&" = c("x & y", "y & x", "y & y2"), "|" = c("x | y", "y | x", "y | y2"),
    xor = c("xor(x, y)", "xor(y, y2)"),
    "==" = c("x == 1", "1 == x", "x == x2"), "!=" = "x != x2", "<" = "x < x2",
    "<=" = "x <= x2", ">" = "x > x2", ">=" = "x >= x2", "+" = c("x + 1", "1 + x"),
    "-" = "x - 1", "*" = "x * 2", "/" = "x / 2", "^" = "x ^ 2", "%%" = "x %% 2",
    "%/%" = "x %/% 2", "%in%" = c("x %in% c(1, 2)", "1 %in% x", "x %in% x2"),
    match = c("match(x, c(1, 2))", "match(1, x)", "match(x, x2)"),
    is.element = c("is.element(x, c(1, 2))", "is.element(1, x)", "is.element(x, x2)"),
    is.na = "is.na(x)", c = c("c(x, 1)", "c(1, x)", "c(x, x2)"), abs = "abs(x)",
    round = "round(x, 1)",
    ifelse = c("ifelse(y, 1, 2)", "ifelse(c(TRUE, FALSE, NA, TRUE), x, 2)",
               "ifelse(c(TRUE, FALSE, NA, TRUE), 1, x)", "ifelse(y1, 1, 2)",
               "ifelse(c(TRUE, FALSE, NA, TRUE), x, x2)", "ifelse(y, x, x2)"),
    isTRUE = c("isTRUE(x1)", "isTRUE(y1)"), isFALSE = c("isFALSE(x1)", "isFALSE(y0)"),
    as.numeric = "as.numeric(x)", as.integer = "as.integer(x)", "[" = "x[2]",
    "[[" = "x[[2]]", names = "names(x)", ":" = c("x1:3", "1:x1"), seq_len = "seq_len(x1)",
    seq_along = "seq_along(x)", is.finite = "is.finite(x)", is.infinite = "is.infinite(x)",
    is.nan = "is.nan(x)", length = "length(x)", sign = "sign(x)", sqrt = "sqrt(x)",
    floor = "floor(x)", ceiling = "ceiling(x)", trunc = "trunc(x)", exp = "exp(x)",
    log = "log(x)"
  )
  expect_setequal(names(llamadas), setdiff(.FUNCIONES_REGLA_CERTIFICADAS_DERIVA, c("(", "{")))
  # Si un paquete cargado registra un metodo propio de la funcion para la clase
  # de base (`lubridate` y `c.POSIXct`), ese metodo entra en la huella por su
  # identidad y lo que despacha por dentro es su codigo: la tabla enumera lo que
  # despachan las funciones de base con los metodos de base.
  # Se mira la tabla de metodos de base, que es la que usa el despacho: ahi un
  # paquete registra su `c.Date` sobre el de base.
  de_paquete <- function(nombre, clases) {
    any(vapply(clases, function(cl) {
      m <- get0(paste0(nombre, ".", cl), envir = tabla, inherits = FALSE)
      !is.null(m) && !identical(environmentName(environment(m)), "base")
    }, logical(1L)))
  }
  vistas_todas <- character()
  for (nombre in names(llamadas)) {
    vistas <- character()
    for (hacer in bases) {
      if (de_paquete(nombre, setdiff(class(hacer(1)), "lupasonda"))) next
      for (texto in llamadas[[nombre]]) {
        rm(list = ls(anotadas), envir = anotadas)
        entorno <- list2env(list(
          x = hacer(c(1, 2, NA, 4)), x2 = hacer(c(2, 3, 4, NA)),
          y = structure(c(TRUE, FALSE, NA, TRUE), class = "lupasonda"),
          y2 = structure(c(FALSE, FALSE, TRUE, TRUE), class = "lupasonda"),
          x1 = hacer(3), y1 = structure(TRUE, class = "lupasonda"),
          y0 = structure(FALSE, class = "lupasonda")
        ), parent = globalenv())
        tryCatch(suppressWarnings(eval(str2lang(texto), entorno)), error = function(e) NULL)
        vistas <- union(vistas, ls(anotadas))
      }
    }
    vistas_todas <- c(vistas_todas, vistas)
    expect_identical(setdiff(vistas, .genericas_de_funcion_deriva(nombre)), character(),
                     label = nombre)
  }
  # La sonda despacha, tambien en segunda etapa: si no anotara nada, la prueba
  # no probaria nada.
  expect_true(all(c("!", "[<-", "rep", "mtfrm", "as.vector", "is.na", "[", "as.Date") %in%
                    vistas_todas))
})

test_that("una fecha-hora contra una columna de texto depende de la zona de la sesion", {
  skip_on_cran()
  # La columna de texto escribe la misma hora que `h`; `Ops.POSIXt` la lee en
  # la zona de la sesion. La misma tabla y la misma regla, perfiladas en dos
  # zonas, eligen filas distintas: no se afirma nada.
  zona <- Sys.getenv("TZ", unset = NA)
  on.exit(if (is.na(zona)) Sys.unsetenv("TZ") else Sys.setenv(TZ = zona), add = TRUE)
  d <- .niveles_datos()
  d$h <- as.POSIXct("2026-01-01 03:00:00", tz = "UTC") + (seq_len(200L) - 1L) * 86400
  d$g <- format(d$h, "%Y-%m-%d %H:%M:%S", tz = "UTC")
  Sys.setenv(TZ = "UTC")
  a <- .niveles_perfil(d, "2026-01-01", ~ h == g)
  Sys.setenv(TZ = "America/New_York")
  b <- .niveles_perfil(d, "2026-02-01", ~ h == g)
  expect_identical(a$meta$huellas_aplicabilidad$reglas$v$nivel, "c")
  r <- .niveles_comparar(a, b)
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_identical(nrow(.niveles_afirmadas(r)), 0L)
})

test_that("sin huella, una regla sobre una columna con clase no se certifica", {
  skip_on_cran()
  # Los metodos que se ven al comparar no son los de cuando se perfilo. Una
  # columna sin clase no despacha metodos: su regla se sigue comparando.
  con_factor <- function(arreglados = FALSE) {
    d <- .niveles_datos(arreglados)
    d$f <- factor(d$g)
    d
  }
  sin_huella <- function(p) {
    p$meta$huellas_aplicabilidad <- NULL
    p
  }
  r <- .niveles_comparar(
    sin_huella(.niveles_perfil(con_factor(), "2026-01-01", ~ f == "b")),
    sin_huella(.niveles_perfil(con_factor(TRUE), "2026-02-01", ~ f == "b"))
  )
  fila <- r[r$aspecto == "configuracion_aplicabilidad", , drop = FALSE]
  expect_identical(as.character(fila$cambio), "no_comparable")
  expect_identical(nrow(.niveles_afirmadas(r)), 0L)
  # Con la huella en uno solo, tampoco.
  r <- .niveles_comparar(
    .niveles_perfil(con_factor(), "2026-01-01", ~ f == "b"),
    sin_huella(.niveles_perfil(con_factor(TRUE), "2026-02-01", ~ f == "b"))
  )
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_identical(nrow(.niveles_afirmadas(r)), 0L)
  # La misma regla sobre una columna de texto, sin huella, se compara.
  r <- .niveles_comparar(
    sin_huella(.niveles_perfil(con_factor(), "2026-01-01", ~ g == "b")),
    sin_huella(.niveles_perfil(con_factor(TRUE), "2026-02-01", ~ g == "b"))
  )
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 0L)
  atipicos <- r[r$aspecto == "hallazgo" & r$valor_anterior %in% "outliers", ]
  expect_identical(as.character(atipicos$cambio), "resuelto")
})

test_that("nchar() no se certifica: la huella no distingue la codificacion", {
  skip_on_cran()
  # La misma tabla con la columna en UTF-8 o en latin1: `nchar(type = "bytes")`
  # cuenta 3 bytes o 2, y la huella del texto es la misma.
  texto <- intToUtf8(c(98L, 233L))
  latin <- iconv(texto, "UTF-8", "latin1")
  d_utf <- .niveles_datos(otro = texto)
  d_lat <- d_utf
  d_lat$g[d_lat$g == texto] <- latin
  regla <- ~ nchar(g, type = "bytes") == 3L | x <= 100
  r <- .niveles_comparar(.niveles_perfil(d_utf, "2026-01-01", regla),
                         .niveles_perfil(d_lat, "2026-02-01", regla))
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_identical(nrow(.niveles_afirmadas(r)), 0L)
  # La constante en las dos codificaciones.
  d <- .niveles_datos(otro = texto)
  r <- .niveles_comparar(
    .niveles_perfil(d, "2026-01-01", local({ k <- latin; ~ nchar(g, type = "bytes") == nchar(k, type = "bytes") })),
    .niveles_perfil(d, "2026-02-01", local({ k <- texto; ~ nchar(g, type = "bytes") == nchar(k, type = "bytes") }))
  )
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_identical(nrow(.niveles_afirmadas(r)), 0L)
})

test_that("la huella de un texto distingue la marca bytes y no certifica uno sin marca", {
  skip_on_cran()
  texto <- intToUtf8(c(98L, 233L))
  d <- .niveles_datos(otro = texto)
  en_bytes <- texto
  Encoding(en_bytes) <- "bytes"
  # `bytes` no se traduce: no es el mismo texto que el UTF-8.
  r <- .niveles_comparar(
    .niveles_perfil(d, "2026-01-01", local({ k <- en_bytes; ~ g == k })),
    .niveles_perfil(d, "2026-02-01", local({ k <- texto; ~ g == k }))
  )
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_identical(nrow(.niveles_afirmadas(r)), 0L)
  # Un texto no ASCII sin marca se lee segun la sesion: no se certifica.
  sin_marca <- rawToChar(charToRaw(texto))
  expect_identical(Encoding(sin_marca), "unknown")
  p <- .niveles_perfil(d, "2026-01-01", local({ k <- sin_marca; ~ g == k }))
  expect_identical(p$meta$huellas_aplicabilidad$reglas$v$nivel, "c")
  r <- .niveles_comparar(p, .niveles_perfil(d, "2026-02-01", local({ k <- sin_marca; ~ g == k })))
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_identical(nrow(.niveles_afirmadas(r)), 0L)
})

test_that("una fecha contra una columna de texto no se certifica, contra un texto escrito si", {
  skip_on_cran()
  con_fecha <- function(arreglados = FALSE) {
    d <- .niveles_datos(arreglados)
    d$fe <- as.Date("2026-01-01") + seq_len(200L)
    d$te <- format(d$fe)
    d
  }
  # Contra una columna, `as.Date()` elige el formato con su primer valor.
  regla <- ~ fe == te | x > 100
  r <- .niveles_comparar(.niveles_perfil(con_fecha(), "2026-01-01", regla),
                         .niveles_perfil(con_fecha(TRUE), "2026-02-01", regla))
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_identical(nrow(.niveles_afirmadas(r)), 0L)
  # Contra un texto escrito en la regla, un solo valor: se certifica.
  regla <- ~ fe != "2026-01-05" & x > 100
  r <- .niveles_comparar(.niveles_perfil(con_fecha(), "2026-01-01", regla),
                         .niveles_perfil(con_fecha(TRUE), "2026-02-01", regla))
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 0L)
  atipicos <- r[r$aspecto == "hallazgo" & r$valor_anterior %in% "outliers", ]
  expect_identical(as.character(atipicos$cambio), "resuelto")
  # Con un `as.Date.character` registrado, la misma regla no se certifica. Se
  # registra para la generica de base, la que `Ops.Date` llama: con `zoo`
  # adjunto, `envir = globalenv()` lo registraria para el `as.Date` de `zoo`,
  # que la comparacion no usa, y la regla seguiria siendo la misma.
  original <- get("as.Date.character", envir = baseenv())
  on.exit(registerS3method("as.Date", "character", original, envir = baseenv()), add = TRUE)
  registerS3method("as.Date", "character",
                   function(x, ...) structure(rep(10957, length(x)), class = "Date"),
                   envir = baseenv())
  a <- .niveles_perfil(con_fecha(), "2026-01-01", regla)
  registerS3method("as.Date", "character", original, envir = baseenv())
  b <- .niveles_perfil(con_fecha(TRUE), "2026-02-01", regla)
  expect_identical(a$meta$huellas_aplicabilidad$reglas$v$nivel, "c")
  expect_identical(b$meta$huellas_aplicabilidad$reglas$v$nivel, "a")
  r <- .niveles_comparar(a, b)
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_identical(nrow(.niveles_afirmadas(r)), 0L)
})

test_that("un metodo de otro paquete entra en la huella por su identidad", {
  skip_on_cran()
  # Un paquete puede registrar `!=.Date` en la tabla de metodos de base -lo hace
  # `lubridate`-. Se imita con un metodo cuyo entorno es el espacio de nombres
  # de un paquete de `Suggests`: `lubridate` no esta declarado, y usarlo pasaria
  # la suite y romperia el check.
  tabla <- get(".__S3MethodsTable__.", envir = .BaseNamespaceEnv)
  previo <- get0("!=.Date", envir = tabla, inherits = FALSE)
  on.exit(if (is.null(previo)) {
    if (exists("!=.Date", envir = tabla, inherits = FALSE)) rm("!=.Date", envir = tabla)
  } else assign("!=.Date", previo, envir = tabla), add = TRUE)
  metodo <- function(e1, e2) unclass(e1) != unclass(as.Date(e2))
  environment(metodo) <- asNamespace("testthat")
  registerS3method("!=", "Date", metodo, envir = baseenv())
  con_fecha <- function(arreglados = FALSE) {
    d <- .niveles_datos(arreglados)
    d$fe <- as.Date("2026-01-01") + seq_len(200L)
    d
  }
  regla <- ~ fe != "2026-01-05" & x > 100
  a <- .niveles_perfil(con_fecha(), "2026-01-01", regla)
  b <- .niveles_perfil(con_fecha(TRUE), "2026-02-01", regla)
  # Con los dos perfiles en la misma sesion, la regla es la misma.
  expect_identical(a$meta$huellas_aplicabilidad$reglas$v$nivel, "a")
  expect_match(a$meta$huellas_aplicabilidad$reglas$v$texto, "!=.Date=testthat@",
               fixed = TRUE)
  r <- .niveles_comparar(a, b)
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 0L)
  atipicos <- r[r$aspecto == "hallazgo" & r$valor_anterior %in% "outliers", ]
  expect_identical(as.character(atipicos$cambio), "resuelto")
  # Sin ese metodo en el segundo perfil, la regla es otra.
  rm("!=.Date", envir = tabla)
  if (!is.null(previo)) assign("!=.Date", previo, envir = tabla)
  b <- .niveles_perfil(con_fecha(TRUE), "2026-02-01", regla)
  r <- .niveles_comparar(a, b)
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_identical(nrow(.niveles_afirmadas(r)), 0L)
})

test_that("con un metodo de paquete la regla no se reescribe", {
  skip_on_cran()
  # Un paquete puede registrar `==.Date` sin su `!=`: `!(x == y)` y `x != y`
  # dejan de ser la misma regla. Se imita con un metodo cuyo entorno es el
  # espacio de nombres de `testthat`.
  tabla <- get(".__S3MethodsTable__.", envir = .BaseNamespaceEnv)
  previo <- get0("==.Date", envir = tabla, inherits = FALSE)
  on.exit(if (is.null(previo)) {
    if (exists("==.Date", envir = tabla, inherits = FALSE)) rm("==.Date", envir = tabla)
  } else assign("==.Date", previo, envir = tabla), add = TRUE)
  metodo <- function(e1, e2) rep(FALSE, length(e1))
  environment(metodo) <- asNamespace("testthat")
  registerS3method("==", "Date", metodo, envir = baseenv())
  con_fecha <- function() {
    d <- .niveles_datos()
    d$fe <- as.Date("2026-01-01") + seq_len(200L)
    d
  }
  a <- .niveles_perfil(con_fecha(), "2026-01-01", ~ !(fe == "2026-01-05") & x > 100)
  b <- .niveles_perfil(con_fecha(), "2026-02-01", ~ fe != "2026-01-05" & x > 100)
  r <- .niveles_comparar(a, b)
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_identical(nrow(.niveles_afirmadas(r)), 0L)
})

test_that("una fecha-hora leida aparte de un texto no deja la regla sin certificar", {
  skip_on_cran()
  # El texto se compara con la fecha, no con la fecha-hora: dos perfiles con la
  # misma configuracion no dan filas.
  d <- .niveles_datos()
  d$fe <- as.Date("2020-01-01") + seq_len(200L)
  d$h <- as.POSIXct("2020-01-01", tz = "UTC") + seq_len(200L)
  regla <- ~ fe != "2020-01-05" & as.numeric(h) > 0
  a <- .niveles_perfil(d, "2026-01-01", regla)
  b <- .niveles_perfil(d, "2026-02-01", regla)
  expect_identical(a$meta$huellas_aplicabilidad$reglas$v$nivel, "a")
  expect_identical(nrow(.niveles_comparar(a, b)), 0L)
})

# La comparacion de una regla con su forma de base: las mismas filas, salvo la
# huella.
.niveles_filas <- function(r) {
  r <- r[order(r$aspecto, r$columna, as.character(r$valor_anterior)), , drop = FALSE]
  paste(r$columna, r$aspecto, r$cambio)
}

test_that("una funcion de base tapada por un paquete se certifica por su identidad", {
  skip_on_cran()
  skip_if_not_installed("bit64")
  # `bit64` adjunto tapa `%in%`, `match()`, `is.element()` y `:`, y una regla
  # escrita en el global los ve en lugar de los de base. Para un vector sin
  # clase despachan a los de base: la regla es la misma, con su identidad.
  if (!"package:bit64" %in% search()) {
    suppressPackageStartupMessages(attachNamespace("bit64"))
    on.exit(detach("package:bit64", character.only = TRUE), add = TRUE)
  }
  en_global <- new.env(parent = globalenv())
  equivalente <- .niveles_comparar(
    .niveles_perfil(.niveles_datos(), "2026-01-01", ~ g == "b"),
    .niveles_perfil(.niveles_datos(TRUE), "2026-02-01", ~ g == "b")
  )
  reglas <- list(
    "%in%" = local(~ g %in% "b", envir = en_global),
    match = local(~ match(g, "b", 0L) > 0L, envir = en_global),
    is.element = local(~ is.element(g, "b"), envir = en_global),
    ":" = local(~ x %in% 101:200, envir = en_global)
  )
  for (nombre in names(reglas)) {
    regla <- reglas[[nombre]]
    a <- .niveles_perfil(.niveles_datos(), "2026-01-01", regla)
    b <- .niveles_perfil(.niveles_datos(TRUE), "2026-02-01", regla)
    expect_identical(a$meta$huellas_aplicabilidad$reglas$v$nivel, "a")
    # La de `bit64`, si es la que ve la regla (con `load_all()` el paquete ve
    # antes sus propios `match()` y `%in%`).
    visible <- get(nombre, envir = en_global, mode = "function")
    if (identical(environmentName(environment(visible)), "bit64")) {
      expect_match(a$meta$huellas_aplicabilidad$reglas$v$texto,
                   paste0(nombre, "=bit64@"), fixed = TRUE)
    }
    r <- .niveles_comparar(a, b)
    expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 0L)
    expect_identical(.niveles_filas(r), .niveles_filas(equivalente))
    expect_identical(nrow(.niveles_comparar(
      a, .niveles_perfil(.niveles_datos(), "2026-02-01", regla)
    )), 0L)
  }
  # Sin huella -un perfil de una version que no la guardaba- se certifica al
  # comparar, con lo que se ve entonces: tambien por su identidad.
  sin_huella <- function(p) { p$meta$huellas_aplicabilidad <- NULL; p }
  regla <- reglas[[1L]]
  r <- .niveles_comparar(
    sin_huella(.niveles_perfil(.niveles_datos(), "2026-01-01", regla)),
    sin_huella(.niveles_perfil(.niveles_datos(TRUE), "2026-02-01", regla))
  )
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 0L)
  expect_identical(.niveles_filas(r), .niveles_filas(equivalente))
})

# Registra, para `Date` y `POSIXt`, las seis comparaciones con la misma funcion
# de un paquete (como `lubridate`), o solo las de `cuales`; devuelve con que
# restaurar la tabla.
.niveles_registrar_comparaciones <- function(cuales = c("==", "!=", "<", "<=", ">", ">=")) {
  tabla <- get(".__S3MethodsTable__.", envir = .BaseNamespaceEnv)
  metodo <- function(e1, e2) NextMethod(.Generic)
  environment(metodo) <- asNamespace("testthat")
  nombres <- as.vector(outer(cuales, c("Date", "POSIXt"), paste, sep = "."))
  previos <- lapply(nombres, function(n) get0(n, envir = tabla, inherits = FALSE))
  for (n in nombres) assign(n, metodo, envir = tabla)
  function() {
    for (i in seq_along(nombres)) {
      if (is.null(previos[[i]])) {
        if (exists(nombres[[i]], envir = tabla, inherits = FALSE)) rm(list = nombres[[i]], envir = tabla)
      } else assign(nombres[[i]], previos[[i]], envir = tabla)
    }
  }
}

test_that("con un metodo de paquete sus comparaciones no se reescriben, y lo demas si", {
  skip_on_cran()
  # Que un paquete despache la misma funcion para las seis comparaciones no
  # prueba que `!=` sea la contraria de `==`: un `Ops` puede decidir por
  # `.Generic`. Esas comparaciones se escriben como estan; las que despachan
  # las de R base y el orden de `&` se siguen reescribiendo.
  restaurar <- .niveles_registrar_comparaciones()
  on.exit(restaurar(), add = TRUE)
  con_fecha <- function(arreglados = FALSE) {
    d <- .niveles_datos(arreglados)
    d$fe <- as.Date("2026-01-01") + seq_len(200L)
    d
  }
  iguales <- list(
    list(~ fe > 20458 & x > 100, ~ x > 100 & fe > 20458),
    list(~ fe > 20458 & x > 100, ~ fe > 20458 & 100 < x),
    list(~ (fe > 20458) & x > 100, ~ fe > 20458 & x > 100)
  )
  for (par in iguales) {
    a <- .niveles_perfil(con_fecha(), "2026-01-01", par[[1L]])
    b <- .niveles_perfil(con_fecha(TRUE), "2026-02-01", par[[2L]])
    expect_match(a$meta$huellas_aplicabilidad$reglas$v$texto, "=testthat@", fixed = TRUE)
    r <- .niveles_comparar(a, b)
    expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 0L)
    atipicos <- r[r$aspecto == "hallazgo" & r$valor_anterior %in% "outliers", ]
    expect_identical(as.character(atipicos$cambio), "resuelto")
  }
  distintas <- list(
    list(~ fe > 20458 & x > 100, ~ x > 100 & 20458 < fe),
    list(~ !(fe == "2026-01-05") & x > 100, ~ fe != "2026-01-05" & x > 100),
    list(~ fe > 20458L & x > 100, ~ fe > 20458 & x > 100)
  )
  for (par in distintas) {
    a <- .niveles_perfil(con_fecha(), "2026-01-01", par[[1L]])
    b <- .niveles_perfil(con_fecha(TRUE), "2026-02-01", par[[2L]])
    r <- .niveles_comparar(a, b)
    expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
    expect_identical(nrow(.niveles_afirmadas(r)), 0L)
  }
})

test_that("una fecha contra una fecha-hora bajo un metodo de paquete no se certifica", {
  skip_on_cran()
  # El metodo de `lubridate` lleva la fecha a la zona de la fecha-hora, que sin
  # zona es la de la sesion.
  con_hora <- function(arreglados = FALSE) {
    d <- .niveles_datos(arreglados)
    d$fe <- as.Date("2026-01-01") + seq_len(200L)
    d$h <- as.POSIXct("2026-01-01 01:00:00", tz = "UTC") + 86400 * seq_len(200L)
    d
  }
  regla <- ~ h >= fe & x > 100
  # Tambien con una cuenta en un lado: la clase es la que conserva cada lado.
  con_cuenta <- list(~ h >= fe + 0 & x > 100, ~ trunc(fe) <= h & x > 100,
                     ~ (fe + 1) > h & x > 100, ~ h - 0 >= fe & x > 100)
  # Sin ningun metodo de paquete registrado (sin `lubridate` cargado), se
  # certifica.
  tabla <- get(".__S3MethodsTable__.", envir = .BaseNamespaceEnv)
  if (!any(c(">=.POSIXt", "<=.Date") %in% ls(tabla, all.names = TRUE))) {
    sin_metodo <- .niveles_perfil(con_hora(), "2026-01-01", regla)
    expect_identical(sin_metodo$meta$huellas_aplicabilidad$reglas$v$nivel, "a")
  }
  restaurar <- .niveles_registrar_comparaciones()
  on.exit(restaurar(), add = TRUE)
  a <- .niveles_perfil(con_hora(), "2026-01-01", regla)
  b <- .niveles_perfil(con_hora(TRUE), "2026-02-01", regla)
  expect_identical(a$meta$huellas_aplicabilidad$reglas$v$nivel, "c")
  r <- .niveles_comparar(a, b)
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_identical(nrow(.niveles_afirmadas(r)), 0L)
  for (otra in con_cuenta) {
    p <- .niveles_perfil(con_hora(), "2026-01-01", otra)
    expect_identical(p$meta$huellas_aplicabilidad$reglas$v$nivel, "c")
  }
  # Sin la fecha-hora, una cuenta sobre la fecha sigue certificada.
  p <- .niveles_perfil(con_hora(), "2026-01-01", ~ fe + 1 > 20458 & x > 100)
  expect_identical(p$meta$huellas_aplicabilidad$reglas$v$nivel, "a")
})

test_that("una columna con una clase de paquete sobre un vector de base se certifica", {
  skip_on_cran()
  # Como `IDate` de `data.table`: `c("IDate", "Date")` sobre enteros, sin
  # metodos propios de comparacion. Se lee como una fecha.
  con_clase <- function(arreglados = FALSE) {
    d <- .niveles_datos(arreglados)
    d$fe <- structure(as.integer(as.Date("2026-01-01") + seq_len(200L)),
                      class = c("FechaDePaquete", "Date"))
    d
  }
  regla <- ~ fe > 20458 & x > 100
  a <- .niveles_perfil(con_clase(), "2026-01-01", regla)
  b <- .niveles_perfil(con_clase(TRUE), "2026-02-01", regla)
  expect_identical(a$meta$huellas_aplicabilidad$reglas$v$nivel, "a")
  r <- .niveles_comparar(a, b)
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 0L)
  atipicos <- r[r$aspecto == "hallazgo" & r$valor_anterior %in% "outliers", ]
  expect_identical(as.character(atipicos$cambio), "resuelto")
  # Un metodo de la clase escrito fuera de un paquete la deja sin certificar.
  tabla <- get(".__S3MethodsTable__.", envir = .BaseNamespaceEnv)
  on.exit(if (exists("Ops.FechaDePaquete", envir = tabla, inherits = FALSE)) {
    rm(list = "Ops.FechaDePaquete", envir = tabla)
  }, add = TRUE)
  assign("Ops.FechaDePaquete", function(e1, e2) {
    get(.Generic, envir = baseenv())(unclass(e1), unclass(e2))
  }, envir = tabla)
  propio <- .niveles_perfil(con_clase(), "2026-01-01", regla)
  expect_identical(propio$meta$huellas_aplicabilidad$reglas$v$nivel, "c")
  # Un objeto S4 no: sus metodos S4 se despachan sin la tabla S3.
  d <- .niveles_datos()
  d$f <- asS4(factor(d$g))
  s4 <- .niveles_perfil(d, "2026-01-01", ~ f == "a")
  expect_identical(s4$meta$huellas_aplicabilidad$reglas$v$nivel, "c")
})

test_that("una fecha ordenada contra un texto escrito se certifica", {
  skip_on_cran()
  # `Ops.Date` lee el texto como fecha y compara numeros: no depende del locale.
  con_fecha <- function(arreglados = FALSE) {
    d <- .niveles_datos(arreglados)
    d$fe <- as.Date("2026-01-01") + seq_len(200L)
    d
  }
  regla <- ~ fe > "2026-01-05" & x > 100
  a <- .niveles_perfil(con_fecha(), "2026-01-01", regla)
  expect_identical(a$meta$huellas_aplicabilidad$reglas$v$nivel, "a")
  r <- .niveles_comparar(a, .niveles_perfil(con_fecha(TRUE), "2026-02-01", regla))
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 0L)
  atipicos <- r[r$aspecto == "hallazgo" & r$valor_anterior %in% "outliers", ]
  expect_identical(as.character(atipicos$cambio), "resuelto")
  # Con los lados al reves, la misma regla si despacha las comparaciones de base
  # (con `lubridate` cargado, no se reescribe).
  tabla <- get(".__S3MethodsTable__.", envir = .BaseNamespaceEnv)
  if (!any(c(">.Date", "<.Date") %in% ls(tabla, all.names = TRUE))) {
    b <- .niveles_perfil(con_fecha(TRUE), "2026-02-01", ~ x > 100 & "2026-01-05" < fe)
    expect_identical(sum(.niveles_comparar(a, b)$aspecto == "configuracion_aplicabilidad"), 0L)
  }
  # Un texto contra una columna de texto sigue sin certificarse.
  con_texto <- .niveles_perfil(.niveles_datos(), "2026-01-01", ~ g > "a")
  expect_identical(con_texto$meta$huellas_aplicabilidad$reglas$v$nivel, "c")
})

# Un entorno que se presenta como el espacio de nombres de un paquete.
.niveles_espacio_falso <- function(nombre) {
  falso <- new.env(parent = globalenv())
  falso$.__NAMESPACE__. <- new.env(parent = baseenv())
  falso$.__NAMESPACE__.$spec <- c(name = nombre, version = "1.0.0")
  falso$.packageName <- nombre
  falso
}

test_that("una generica S4 que tapa a una funcion de base se certifica por su identidad", {
  skip_on_cran()
  # Como `terra`, que tapa `%in%` y `match()` con genericas S4 derivadas de las
  # de base: entra por su identidad y por el metodo que elige para las clases
  # de sus argumentos; para un texto, el de base. La generica se deriva de la de
  # base aunque otro paquete adjunto la tape (con `bit64`, `is.element()`).
  falso <- .niveles_espacio_falso("genericafalsa")
  suppressMessages(setGeneric("is.element", function(el, set) standardGeneric("is.element"),
                              useAsDefault = base::is.element, package = "base",
                              where = falso))
  on.exit(suppressWarnings(suppressMessages(removeGeneric("is.element", where = falso))),
          add = TRUE)
  en_paquete <- new.env(parent = falso)
  regla <- local(~ is.element(g, "b"), envir = en_paquete)
  equivalente <- .niveles_comparar(
    .niveles_perfil(.niveles_datos(), "2026-01-01", ~ g == "b"),
    .niveles_perfil(.niveles_datos(TRUE), "2026-02-01", ~ g == "b")
  )
  a <- .niveles_perfil(.niveles_datos(), "2026-01-01", regla)
  b <- .niveles_perfil(.niveles_datos(TRUE), "2026-02-01", regla)
  expect_identical(a$meta$huellas_aplicabilidad$reglas$v$nivel, "a")
  expect_match(a$meta$huellas_aplicabilidad$reglas$v$texto,
               "is.element=genericafalsa@1.0.0", fixed = TRUE)
  r <- .niveles_comparar(a, b)
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 0L)
  expect_identical(.niveles_filas(r), .niveles_filas(equivalente))
  # Un metodo para texto escrito fuera de un paquete la deja sin certificar.
  suppressMessages(setMethod("is.element", signature("character", "ANY"),
                             function(el, set) base::is.element(el, set), where = falso))
  propio <- .niveles_perfil(.niveles_datos(), "2026-01-01", regla)
  expect_identical(propio$meta$huellas_aplicabilidad$reglas$v$nivel, "c")
})

test_that("la identidad de un metodo cubre el codigo de su paquete", {
  skip_on_cran()
  # El mismo metodo con la misma version y otro auxiliar interno -una
  # reinstalacion- es otro; con el mismo codigo, el mismo.
  armar <- function(ayuda) {
    falso <- .niveles_espacio_falso("auxiliarfalso")
    falso$.ayuda <- ayuda
    metodo <- function(e1, e2) .ayuda(.Generic, e1, e2)
    environment(metodo) <- falso
    falso$Ops.medida <- metodo
    metodo
  }
  uno <- armar(function(g, a, b) get(g)(unclass(a), unclass(b)))
  otro <- armar(function(g, a, b) rep(TRUE, length(a)))
  igual <- armar(function(g, a, b) get(g)(unclass(a), unclass(b)))
  .olvidar_codigo_paquetes_deriva()
  id_uno <- .identidad_funcion_deriva("Ops.medida", uno)
  .olvidar_codigo_paquetes_deriva()
  id_otro <- .identidad_funcion_deriva("Ops.medida", otro)
  .olvidar_codigo_paquetes_deriva()
  id_igual <- .identidad_funcion_deriva("Ops.medida", igual)
  expect_false(identical(id_uno, id_otro))
  expect_identical(id_uno, id_igual)
})

test_that("la regla se evalua con las opciones de la sesion, que se registran y no salen de los datos", {
  .saltar_con_r_viejo()
  skip_on_cran()
  # Sin un `mtfrm()` propio, `match()` compara los textos que escribe
  # `as.character()`, que siguen `scipen` y `OutDec`: `100000` es `"1e+05"` o
  # `"100000"`. La regla elige lo que elegiria en la sesion del usuario; el
  # perfil registra las opciones y si con ellas eligio otras filas que con las
  # neutras. La misma regla en una sesion neutra se declara.
  d <- .niveles_datos()
  d$du <- as.difftime(rep(c(100000, 3600), each = 100L), units = "secs")
  d$co <- structure(rep(c(100000L, 3600L), each = 100L), class = "codigopropio")
  d$fe <- as.Date("2026-01-01") + seq_len(200L)
  huella <- function(regla) .niveles_perfil(d, "2026-01-01", regla)$meta$huellas_aplicabilidad$reglas$v
  en <- huella(~ du %in% c(100000L, 200000L))
  expect_identical(en$nivel, "a")
  expect_false(grepl("opciones", en$texto, fixed = TRUE))
  expect_identical(huella(~ match(du, 100000L, 0L) > 0L)$nivel, "a")
  neutra <- .niveles_perfil(d, "2026-01-01", ~ co %in% 100000)
  previas <- options(scipen = 999, OutDec = ",")
  en_sesion <- .evaluar_predicado_aplicabilidad(d, "v", ~ co %in% 100000)
  directa <- with(d, co %in% 100000)
  otra <- huella(~ du %in% c(100000L, 200000L))
  igual <- huella(~ x > 100L)
  fecha <- huella(~ fe %in% c(20458, 20459))
  con_opciones <- .niveles_perfil(d, "2026-01-01", ~ co %in% 100000)
  # Una regla que cambia las opciones las ve como estaban y no las deja
  # cambiadas.
  vistas <- character()
  cambia <- function(x) {
    vistas <<- c(vistas, getOption("OutDec"))
    options(OutDec = ";", scipen = 7, digits = 3)
    x > 0
  }
  digitos <- getOption("digits")
  invisible(.niveles_perfil(d, "2026-01-01", ~ cambia(x)))
  despues <- options("scipen", "OutDec")
  digitos_despues <- getOption("digits")
  options(previas)
  expect_equal(despues, list(scipen = 999, OutDec = ","))
  # Tampoco otra opcion: todas vuelven a como estaban.
  expect_identical(digitos_despues, digitos)
  expect_true(length(vistas) > 0L && all(vistas == ","))
  # Lo que elige R con esas opciones.
  expect_identical(en_sesion, directa)
  expect_identical(sum(en_sesion), 100L)
  # Las opciones se registran aparte de la regla, que es la misma.
  expect_identical(otra$texto, en$texto)
  expect_identical(otra$opciones, "OutDec=,; scipen=999")
  expect_true(otra$opciones_cambian)
  expect_identical(en$opciones, "OutDec=.; scipen=0")
  expect_false(en$opciones_cambian)
  # Una regla que elige lo mismo con cualquier opcion no las lee.
  expect_identical(igual$texto, huella(~ x > 100L)$texto)
  expect_false(igual$opciones_cambian)
  expect_false(fecha$opciones_cambian)
  # Contra la misma regla en una sesion neutra: la misma regla, que lee otra
  # opcion; lo que decide no se afirma.
  r <- .niveles_comparar(neutra, con_opciones)
  fila <- r[r$aspecto == "configuracion_aplicabilidad", , drop = FALSE]
  expect_identical(nrow(fila), 1L)
  expect_identical(as.character(fila$severidad), "sospechoso")
  expect_match(fila$valor_actual, "cambia: OutDec=,, scipen=999", fixed = TRUE)
  expect_match(fila$valor_anterior, "cambia: OutDec=., scipen=0", fixed = TRUE)
  expect_identical(nrow(.niveles_afirmadas(r)), 0L)
})

test_that("dos perfiles con las mismas opciones tienen la misma regla, elijan lo que elijan sus datos", {
  .saltar_con_r_viejo()
  skip_on_cran()
  # Con `scipen = 999` en las dos entregas: en la primera no hay `100000` y las
  # opciones no cambian lo que elige la regla; en la segunda si. La identidad no
  # sale de los datos: la regla es la misma y lo que cambio en los datos se
  # afirma.
  con_duracion <- function(arreglados, codigos) {
    d <- .niveles_datos(arreglados)
    d$co <- as.difftime(rep(codigos, length.out = nrow(d)), units = "secs")
    d
  }
  regla <- ~ co %in% c(100L, 100000L)
  previas <- options(scipen = 999)
  a <- .niveles_perfil(con_duracion(FALSE, c(100, 200)), "2026-01-01", regla)
  b <- .niveles_perfil(con_duracion(TRUE, c(100, 100000)), "2026-02-01", regla)
  options(previas)
  expect_false(a$meta$huellas_aplicabilidad$reglas$v$opciones_cambian)
  expect_true(b$meta$huellas_aplicabilidad$reglas$v$opciones_cambian)
  r <- .niveles_comparar(a, b)
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 0L)
  # Con otras opciones y sin que cambien lo que elige ningun perfil, tambien la
  # misma: cada uno eligio lo que habria elegido con las neutras.
  c_neutra <- .niveles_perfil(con_duracion(TRUE, c(100, 200)), "2026-03-01", regla)
  expect_identical(sum(.niveles_comparar(a, c_neutra)$aspecto == "configuracion_aplicabilidad"),
                   0L)
})

# Registra en la tabla de metodos de base funciones con el entorno de un
# paquete; devuelve con que restaurarla.
.niveles_registrar_metodos <- function(metodos) {
  tabla <- get(".__S3MethodsTable__.", envir = .BaseNamespaceEnv)
  previos <- lapply(names(metodos), function(n) get0(n, envir = tabla, inherits = FALSE))
  for (n in names(metodos)) {
    f <- metodos[[n]]
    environment(f) <- asNamespace("testthat")
    assign(n, f, envir = tabla)
  }
  function() {
    for (i in seq_along(metodos)) {
      n <- names(metodos)[[i]]
      if (is.null(previos[[i]])) {
        if (exists(n, envir = tabla, inherits = FALSE)) rm(list = n, envir = tabla)
      } else assign(n, previos[[i]], envir = tabla)
    }
  }
}

test_that("lo que elige una regla son sus valores, no la clase de su resultado", {
  skip_on_cran()
  # `ifelse()` devuelve su condicion con la clase de la condicion: un metodo
  # `is.na()` de esa clase -que `ifelse()` no despacha- cambiaba lo que se leia
  # despues de la regla.
  restaurar <- .niveles_registrar_metodos(list(
    "is.na.claseresultado" = function(x) seq_along(unclass(x)) <= 50L
  ))
  on.exit(restaurar(), add = TRUE)
  d <- .niveles_datos()
  d$f <- structure(d$g == "b", class = "claseresultado")
  elegidas <- .evaluar_predicado_aplicabilidad(d, "v", ~ ifelse(f, TRUE, FALSE))
  expect_null(attributes(elegidas))
  expect_identical(elegidas, d$g == "b")
  con_clase <- .niveles_perfil(d, "2026-01-01", ~ ifelse(f, TRUE, FALSE))
  sin_clase <- .niveles_perfil(transform(d, f = unclass(f)), "2026-01-01", ~ ifelse(f, TRUE, FALSE))
  v <- function(p) p$columnas[p$columnas$columna == "v", c("n_aplicables", "n_faltantes")]
  expect_identical(v(con_clase), v(sin_clase))
})

test_that("la clase de cada parte de la regla se mide, no se deduce de la sintaxis", {
  skip_on_cran()
  # `[` de una clase que devuelve otra, e `ifelse()`, que conserva la clase de
  # su condicion: la comparacion despacha el `Ops` de la clase que sale, que
  # entra en la huella, y no se reescribe.
  restaurar <- .niveles_registrar_metodos(list(
    "[.claseuno" = function(x, i) structure(unclass(x)[i], class = "clasedos"),
    "Ops.clasedos" = function(e1, e2) {
      if (missing(e2)) return(get(.Generic, envir = baseenv())(unclass(e1)))
      get(.Generic, envir = baseenv())(unclass(e1), unclass(e2))
    },
    "Ops.clasetres" = function(e1, e2) {
      if (missing(e2)) return(get(.Generic, envir = baseenv())(unclass(e1)))
      get(.Generic, envir = baseenv())(unclass(e1), unclass(e2))
    }
  ))
  on.exit(restaurar(), add = TRUE)
  d <- .niveles_datos()
  d$u <- structure(seq_len(200L), class = "claseuno")
  d$f <- structure(rep(c(TRUE, FALSE), 100L), class = "clasetres")
  huella <- function(regla) .niveles_perfil(d, "2026-01-01", regla)$meta$huellas_aplicabilidad$reglas$v
  con_corchete <- huella(~ u[seq_len(200L)] > 100L & x > 0)
  expect_identical(con_corchete$nivel, "a")
  expect_match(con_corchete$texto, "Ops.clasedos=testthat@", fixed = TRUE)
  expect_false(identical(huella(~ !(u[seq_len(200L)] <= 100L))$texto,
                         huella(~ u[seq_len(200L)] > 100L)$texto))
  con_ifelse <- huella(~ ifelse(f, 1, 2) == 1 & x > 0)
  expect_match(con_ifelse$texto, "Ops.clasetres=testthat@", fixed = TRUE)
  expect_false(identical(con_ifelse$texto, huella(~ 1 == ifelse(f, 1, 2) & x > 0)$texto))
})

test_that("algo con clase sin mtfrm() propio en %in% se compara en cualquier sesion", {
  skip_on_cran()
  # `match()` escribe como texto lo que tiene clase sin un `mtfrm()` propio: una
  # clase sobre enteros contra una tabla de dobles, o una duracion dentro de
  # `abs()` o de una division, depende de `scipen`. Una regla que con las
  # opciones de la sesion elige lo mismo que con las neutras no las lleva en la
  # huella: con otras en la sesion, la misma regla se compara.
  con_codigo <- function(arreglados = FALSE) {
    d <- .niveles_datos(arreglados)
    d$co <- structure(rep(c(100000L, 3600L), each = 100L), class = "codigopropio")
    d$du <- as.difftime(rep(c(100000, 3600), each = 100L), units = "secs")
    d$fa <- factor(d$g)
    d
  }
  huella <- function(regla) {
    .niveles_perfil(con_codigo(), "2026-01-01", regla)$meta$huellas_aplicabilidad$reglas$v
  }
  expect_identical(huella(~ co %in% c(100000, 200000))$nivel, "a")
  expect_identical(huella(~ abs(du) %in% c(100000L, 200000L))$nivel, "a")
  expect_identical(huella(~ (du / 1) %in% 100000L)$nivel, "a")
  # El entero no se reescribe: `100000L` y `1e+05` son otros textos.
  expect_false(identical(huella(~ co %in% 100000L)$texto, huella(~ co %in% 100000)$texto))
  # Un factor es su texto: no lee las opciones.
  fa <- huella(~ fa %in% "a")
  expect_identical(fa$nivel, "a")
  expect_false(grepl("opciones", fa$texto, fixed = TRUE))
  regla <- ~ co %in% 3600L
  a <- .niveles_perfil(con_codigo(), "2026-01-01", regla)
  b <- .niveles_perfil(con_codigo(TRUE), "2026-02-01", regla)
  r <- .niveles_comparar(a, b)
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 0L)
  atipicos <- r[r$aspecto == "hallazgo" & r$valor_anterior %in% "outliers", ]
  expect_identical(as.character(atipicos$cambio), "resuelto")
  previas <- options(scipen = 999, OutDec = ",")
  b <- .niveles_perfil(con_codigo(TRUE), "2026-02-01", regla)
  options(previas)
  r <- .niveles_comparar(a, b)
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 0L)
  atipicos <- r[r$aspecto == "hallazgo" & r$valor_anterior %in% "outliers", ]
  expect_identical(as.character(atipicos$cambio), "resuelto")
})

test_that("la identidad de un paquete sin carpeta cubre sus constantes y no lo que otros registran", {
  skip_on_cran()
  # Un objeto que no es una funcion cambia lo que el metodo hace sin cambiar el
  # texto de sus funciones. Un metodo que otro paquete registra para una
  # generica del paquete es de la sesion: no cambia la identidad.
  armar <- function(factor, registrar = FALSE) {
    falso <- .niveles_espacio_falso("constantefalsa")
    falso$FACTOR_MEDIDA <- factor
    falso$.__S3MethodsTable__. <- new.env(parent = baseenv())
    if (registrar) {
      assign("escalar.medida", function(x) x * 2, envir = falso$.__S3MethodsTable__.)
    }
    metodo <- function(e1, e2) get(.Generic, envir = baseenv())(unclass(e1) * FACTOR_MEDIDA, e2)
    environment(metodo) <- falso
    falso$Ops.medida <- metodo
    metodo
  }
  identidad <- function(metodo) {
    .olvidar_codigo_paquetes_deriva()
    .identidad_funcion_deriva("Ops.medida", metodo)
  }
  base_id <- identidad(armar(1))
  expect_false(identical(base_id, identidad(armar(10))))
  expect_identical(base_id, identidad(armar(1, registrar = TRUE)))
  expect_identical(base_id, identidad(armar(1)))
})

# Carpetas que se presentan como paquetes instalados (con `Meta/package.rds`)
# en `raiz/<carpeta>/<paquete>`, con sus archivos fechados una hora atras y
# `Meta/` despues: lo que se escriba ahora es posterior a la instalacion.
.niveles_instalar_falso <- function(raiz, carpeta, paquete, imports, archivos) {
  lugar <- file.path(raiz, carpeta, paquete)
  dir.create(file.path(lugar, "Meta"), recursive = TRUE)
  writeLines(c(paste0("Package: ", paquete), "Version: 1.0.0",
               if (length(imports)) paste0("Imports: ", imports),
               "Built: R 4.6.2; ; 2026-12-01 10:00:00 UTC; unix"),
             file.path(lugar, "DESCRIPTION"))
  for (n in names(archivos)) {
    dir.create(dirname(file.path(lugar, n)), recursive = TRUE, showWarnings = FALSE)
    writeLines(archivos[[n]], file.path(lugar, n))
  }
  saveRDS(list(DESCRIPTION = c(Package = paquete, Version = "1.0.0")),
          file.path(lugar, "Meta", "package.rds"), version = 2)
  todos <- list.files(lugar, recursive = TRUE, all.files = TRUE, full.names = TRUE)
  Sys.setFileTime(todos, Sys.time() - 3600)
  Sys.setFileTime(file.path(lugar, "Meta", "package.rds"), Sys.time() - 1800)
  lugar
}

# Reescribe un archivo de un paquete instalado falso con la fecha de la
# instalacion, como si se hubiera instalado asi.
.niveles_reinstalar_archivo <- function(archivo, contenido) {
  writeLines(contenido, archivo)
  Sys.setFileTime(archivo, Sys.time() - 3600)
}

test_that("la identidad de un paquete sale de lo que su codigo puede leer, no de la sesion", {
  skip_on_cran()
  # Los archivos de la carpeta instalada -tambien lo que vino de `inst/`,
  # ocultos incluidos, las noticias, `doc/` y lo que el paquete escribe adentro
  # al usarse- y los de cada paquete de `Depends` e `Imports`, hasta el final de
  # la cadena. No lo que cambia cada vez que se instala el mismo fuente -la
  # ayuda, la fecha de construccion, `Meta/package.rds`-, ni un metodo que otro
  # paquete registra en sus tablas.
  raiz <- tempfile("identidad-")
  on.exit(unlink(raiz, recursive = TRUE), add = TRUE)
  propia <- .niveles_instalar_falso(raiz, "pkg", "instaladofalso", "depfalsouno, methods",
                                    list("extdata/umbral.txt" = "5", "R/instaladofalso" = "codigo",
                                         ".escala" = "1", "NEWS.md" = "uno",
                                         "help/AnIndex" = "ayuda", "doc/guia.html" = "guia"))
  .niveles_instalar_falso(raiz, "lib", "depfalsouno", "depfalsodos (>= 1.0.0)",
                          list("R/depfalsouno" = "uno"))
  segunda <- .niveles_instalar_falso(raiz, "lib", "depfalsodos", NULL, list("R/depfalsodos" = "dos"))
  rutas <- .libPaths()
  on.exit(.libPaths(rutas), add = TRUE)
  .libPaths(c(file.path(raiz, "lib"), rutas))
  falso <- .niveles_espacio_falso("instaladofalso")
  falso$.__NAMESPACE__.$path <- propia
  falso$.__S3MethodsTable__. <- new.env(parent = baseenv())
  identidad <- function() {
    .olvidar_codigo_paquetes_deriva()
    .codigo_paquete_deriva(falso)
  }
  uno <- identidad()
  expect_true(is.character(uno) && !is.na(uno))
  expect_identical(identidad(), uno)
  # De la sesion o de lo que cambia al reinstalar el mismo fuente: no.
  assign("escalar.otraclase", function(x) x * 2, envir = falso$.__S3MethodsTable__.)
  falso$CACHE <- 1:3
  .niveles_reinstalar_archivo(file.path(propia, "help", "AnIndex"), "otra ayuda")
  descripcion <- readLines(file.path(propia, "DESCRIPTION"))
  .niveles_reinstalar_archivo(file.path(propia, "DESCRIPTION"),
                              sub("2026-12-01 10:00:00", "2026-12-07 18:30:00", descripcion))
  saveRDS(list(DESCRIPTION = c(Package = "instaladofalso", Version = "1.0.0"),
               Built = list(Date = "2026-12-07 18:30:00 UTC")),
          file.path(propia, "Meta", "package.rds"), version = 2)
  expect_identical(identidad(), uno)
  # Las noticias, `doc/` y lo escrito adentro despues de instalar, si: el
  # codigo puede leerlos.
  .niveles_reinstalar_archivo(file.path(propia, "NEWS.md"), "dos")
  expect_false(identical(identidad(), uno))
  .niveles_reinstalar_archivo(file.path(propia, "NEWS.md"), "uno")
  expect_identical(identidad(), uno)
  .niveles_reinstalar_archivo(file.path(propia, "doc", "guia.html"), "otra guia")
  expect_false(identical(identidad(), uno))
  .niveles_reinstalar_archivo(file.path(propia, "doc", "guia.html"), "guia")
  expect_identical(identidad(), uno)
  dir.create(file.path(propia, "cache"))
  writeLines("visto", file.path(propia, "cache", "uso.txt"))
  expect_false(identical(identidad(), uno))
  unlink(file.path(propia, "cache"), recursive = TRUE)
  expect_identical(identidad(), uno)
  # La fecha de construccion reescrita despues -una copia de la instalacion con
  # otra fecha- tampoco.
  writeLines(sub("2026-12-01 10:00:00", "2026-12-08 03:00:00", descripcion),
             file.path(propia, "DESCRIPTION"))
  expect_identical(identidad(), uno)
  # Lo que el codigo lee, aunque sea oculto, si.
  .niveles_reinstalar_archivo(file.path(propia, "extdata", "umbral.txt"), "15")
  expect_false(identical(identidad(), uno))
  .niveles_reinstalar_archivo(file.path(propia, "extdata", "umbral.txt"), "5")
  expect_identical(identidad(), uno)
  .niveles_reinstalar_archivo(file.path(propia, ".escala"), "9")
  expect_false(identical(identidad(), uno))
  .niveles_reinstalar_archivo(file.path(propia, ".escala"), "1")
  expect_identical(identidad(), uno)
  # Un archivo cambiado con el mismo tamano y la misma fecha: la fecha de
  # cambio lo delata, tambien en la misma sesion. Windows no la guarda: ahi
  # `ctime` es la de creacion.
  oculto <- file.path(propia, ".escala")
  fecha <- file.info(oculto)$mtime
  writeLines("7", oculto)
  Sys.setFileTime(oculto, fecha)
  # Windows la escribe con milisegundos y puede quedar uno de menos.
  expect_lt(abs(as.numeric(file.info(oculto)$mtime) - as.numeric(fecha)), 0.01)
  if (.Platform$OS.type != "windows") expect_false(identical(identidad(), uno))
  .niveles_reinstalar_archivo(file.path(propia, ".escala"), "1")
  .niveles_reinstalar_archivo(file.path(segunda, "R", "depfalsodos"), "dos, otro")
  expect_false(identical(identidad(), uno))
})

test_that("la fila nombra el paquete de la cadena que cambio", {
  skip_on_cran()
  # El metodo es el mismo; cambio un archivo de una dependencia de su paquete:
  # la fila dice que paquete, con su version, y no culpa al metodo.
  raiz <- tempfile("cadena-")
  on.exit(unlink(raiz, recursive = TRUE), add = TRUE)
  propia <- .niveles_instalar_falso(raiz, "pkg", "metodocadena", "depcadena",
                                    list("R/metodocadena" = "codigo"))
  dependencia <- .niveles_instalar_falso(raiz, "lib", "depcadena", NULL,
                                         list("R/depcadena" = "uno"))
  rutas <- .libPaths()
  on.exit(.libPaths(rutas), add = TRUE)
  .libPaths(c(file.path(raiz, "lib"), rutas))
  falso <- .niveles_espacio_falso("metodocadena")
  falso$.__NAMESPACE__.$path <- propia
  metodo <- function(e1, e2) get(.Generic)(unclass(e1), unclass(e2))
  environment(metodo) <- falso
  tabla <- get(".__S3MethodsTable__.", envir = .BaseNamespaceEnv)
  previo <- get0("Ops.medcadena", envir = tabla, inherits = FALSE)
  on.exit(if (is.null(previo)) {
    if (exists("Ops.medcadena", envir = tabla, inherits = FALSE)) rm("Ops.medcadena", envir = tabla)
  } else assign("Ops.medcadena", previo, envir = tabla), add = TRUE)
  assign("Ops.medcadena", metodo, envir = tabla)
  con_medida <- function(arreglados = FALSE) {
    d <- .niveles_datos(arreglados)
    d$m <- structure(d$x, class = "medcadena")
    d
  }
  regla <- ~ m > 100 & x > 0
  a <- .niveles_perfil(con_medida(), "2026-01-01", regla)
  expect_match(a$meta$huellas_aplicabilidad$paquetes[["depcadena"]], "^1.0.0:")
  .niveles_reinstalar_archivo(file.path(dependencia, "R", "depcadena"), "dos")
  b <- .niveles_perfil(con_medida(TRUE), "2026-02-01", regla)
  r <- .niveles_comparar(a, b)
  fila <- r[r$aspecto == "configuracion_aplicabilidad", , drop = FALSE]
  expect_identical(nrow(fila), 1L)
  expect_identical(as.character(fila$severidad), "sospechoso")
  expect_match(fila$valor_anterior, "cambia: paquete de la cadena depcadena@1.0.0:", fixed = TRUE)
  expect_false(grepl("Ops.medcadena=", fila$valor_anterior, fixed = TRUE))
  expect_false(identical(fila$valor_anterior, fila$valor_actual))
  expect_identical(nrow(.niveles_afirmadas(r)), 0L)
})

test_that("la misma regla con otra identidad lo dice, sin decir que es otra regla", {
  skip_on_cran()
  # Escrita igual y con la misma forma, con el metodo de otro paquete -otra
  # version, otra instalacion-: la fila es `sospechoso` y dice lo que cambio.
  # Una constante de afuera con otro valor si es otra regla.
  registrar <- function(ayuda) {
    falso <- .niveles_espacio_falso("metodofalso")
    falso$.ayuda <- ayuda
    metodo <- function(e1, e2) .ayuda(.Generic, e1, e2)
    environment(metodo) <- falso
    tabla <- get(".__S3MethodsTable__.", envir = .BaseNamespaceEnv)
    assign("Ops.medida", metodo, envir = tabla)
  }
  tabla <- get(".__S3MethodsTable__.", envir = .BaseNamespaceEnv)
  previo <- get0("Ops.medida", envir = tabla, inherits = FALSE)
  on.exit(if (is.null(previo)) {
    if (exists("Ops.medida", envir = tabla, inherits = FALSE)) rm("Ops.medida", envir = tabla)
  } else assign("Ops.medida", previo, envir = tabla), add = TRUE)
  con_medida <- function(arreglados = FALSE) {
    d <- .niveles_datos(arreglados)
    d$m <- structure(d$x, class = "medida")
    d
  }
  regla <- ~ m > 100 & x > 0
  registrar(function(g, a, b) get(g)(unclass(a), unclass(b)))
  a <- .niveles_perfil(con_medida(), "2026-01-01", regla)
  registrar(function(g, a, b) get(g)(unclass(a) + 0, unclass(b)))
  b <- .niveles_perfil(con_medida(TRUE), "2026-02-01", regla)
  r <- .niveles_comparar(a, b)
  fila <- r[r$aspecto == "configuracion_aplicabilidad", , drop = FALSE]
  expect_identical(nrow(fila), 1L)
  expect_identical(as.character(fila$cambio), "no_comparable")
  expect_identical(as.character(fila$severidad), "sospechoso")
  expect_match(fila$valor_anterior, "cambia: paquete de la cadena metodofalso@1.0.0:", fixed = TRUE)
  expect_false(identical(fila$valor_anterior, fila$valor_actual))
  expect_match(fila$descripcion, "es la misma", fixed = TRUE)
  expect_identical(nrow(.niveles_afirmadas(r)), 0L)
  k <- 100
  constante <- local(~ x > k)
  a <- .niveles_perfil(.niveles_datos(), "2026-01-01", constante)
  k <- 150
  b <- .niveles_perfil(.niveles_datos(TRUE), "2026-02-01", constante)
  r <- .niveles_comparar(a, b)
  fila <- r[r$aspecto == "configuracion_aplicabilidad", , drop = FALSE]
  expect_identical(as.character(fila$severidad), "error")
  expect_false(grepl(" $", fila$evidencia))
})

test_that("una parte que no se evalua sobre el prototipo se mide sobre los datos", {
  skip_on_cran()
  # `v[[1200]]` no existe en las primeras mil filas: se mide sobre los datos
  # enteros, que la regla ya lee al perfilar, y no deja la regla en nivel c.
  largos <- function(arreglados = FALSE) {
    d <- .niveles_datos(arreglados)
    d <- d[rep(seq_len(200L), 8L), ]
    d$x <- seq_len(nrow(d))
    rownames(d) <- NULL
    d
  }
  regla <- ~ g == "b" & x > x[[1200]]
  a <- .niveles_perfil(largos(), "2026-01-01", regla)
  b <- .niveles_perfil(largos(TRUE), "2026-02-01", regla)
  expect_identical(a$meta$huellas_aplicabilidad$reglas$v$nivel, "a")
  r <- .niveles_comparar(a, b)
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 0L)
  atipicos <- r[r$aspecto == "hallazgo" & r$valor_anterior %in% "outliers", ]
  expect_identical(as.character(atipicos$cambio), "resuelto")
})

test_that("un perfil sin la huella y la misma regla escrita lo dicen, sin decir que cambio", {
  skip_on_cran()
  # Sin la huella -una version anterior no la guardaba- una regla sobre una
  # fecha no se certifica al comparar; con el texto igual, la fila dice que la
  # huella no esta registrada, no que la regla cambio.
  con_fecha <- function(arreglados = FALSE) {
    d <- .niveles_datos(arreglados)
    d$fe <- as.Date("2026-01-01") + seq_len(200L)
    d
  }
  sin_huella <- function(p) { p$meta$huellas_aplicabilidad <- NULL; p }
  regla <- ~ fe > 20458 & x > 100
  a <- sin_huella(.niveles_perfil(con_fecha(), "2026-01-01", regla))
  b <- .niveles_perfil(con_fecha(TRUE), "2026-02-01", regla)
  for (par in list(list(a, b), list(a, sin_huella(b)))) {
    r <- .niveles_comparar(par[[1L]], par[[2L]])
    fila <- r[r$aspecto == "configuracion_aplicabilidad", , drop = FALSE]
    expect_identical(nrow(fila), 1L)
    expect_identical(as.character(fila$cambio), "no_comparable")
    expect_identical(as.character(fila$severidad), "sospechoso")
    expect_match(fila$valor_anterior, "huella: no_registrado", fixed = TRUE)
    expect_identical(nrow(.niveles_afirmadas(r)), 0L)
  }
})

test_that("una regla no deja agregada una opcion ni cambiadas la zona horaria y el locale", {
  skip_on_cran()
  d <- data.frame(id = 1:60, x = 1:60)
  perfil <- function(regla) suppressWarnings(suppressMessages(perfilar(
    d, fecha = as.POSIXct("2026-01-01", tz = "UTC"), nombre = "t",
    analizar_dependencias = FALSE, proteger_datos_personales = FALSE,
    aplicabilidad = list(x = regla)
  )))
  # La sesion queda como estaba al empezar la prueba.
  tz_previa <- Sys.getenv("TZ", unset = NA)
  hora_previa <- Sys.getlocale("LC_TIME")
  on.exit({
    if (is.na(tz_previa)) Sys.unsetenv("TZ") else Sys.setenv(TZ = tz_previa)
    Sys.setlocale("LC_TIME", hora_previa)
    options(lupa_prueba_regla = NULL)
  }, add = TRUE)
  # Una opcion que no existia.
  options(lupa_prueba_regla = NULL)
  invisible(perfil(~ { options(lupa_prueba_regla = 1L); x > 5 }))
  expect_null(getOption("lupa_prueba_regla"))
  # `TZ`, definida y sin definir.
  Sys.setenv(TZ = "UTC")
  invisible(perfil(~ { Sys.setenv(TZ = "Pacific/Kiritimati"); x > 5 }))
  expect_identical(Sys.getenv("TZ", unset = NA), "UTC")
  Sys.unsetenv("TZ")
  invisible(perfil(~ { Sys.setenv(TZ = "Pacific/Kiritimati"); x > 5 }))
  expect_identical(Sys.getenv("TZ", unset = NA), NA_character_)
  # El locale: la regla lo pasa a `C` desde otro que la sesion pueda usar.
  otro <- NULL
  for (candidato in c(hora_previa, "C.UTF-8", "en_US.UTF-8", "es_UY.UTF-8")) {
    if (identical(candidato, "C")) next
    if (nzchar(suppressWarnings(Sys.setlocale("LC_TIME", candidato))) &&
        !identical(Sys.getlocale("LC_TIME"), "C")) {
      otro <- Sys.getlocale("LC_TIME")
      break
    }
  }
  skip_if(is.null(otro), "la sesion no tiene otro locale que C")
  invisible(perfil(~ { Sys.setlocale("LC_TIME", "C"); x > 5 }))
  expect_identical(Sys.getlocale("LC_TIME"), otro)
})
