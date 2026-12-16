# En una coleccion lo normal es que las tablas tengan columnas distintas, y los
# argumentos que nombran columnas llegaban iguales a todas: la tabla sin la columna
# perdia la muestra (`dominios`, `columnas_personales`) o no se perfilaba (`clave`,
# `periodos`, `orden_muestra`, `columnas_codigo`). Cada una recibe lo que nombra
# columnas suyas, como `columnas_opcionales` y `aplicabilidad`.
testthat::skip_on_cran()

.crt_con <- function(archivo = ":memory:") {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), archivo)
  set.seed(3)
  a <- data.frame(id = 1:30, v = c(NA, 2:30) %% 7, s = 30:1,
                  ini = format(as.Date("2024-01-01") + 1:30),
                  otro = format(as.Date("2024-01-15") + 1:30),
                  fin = format(as.Date("2024-01-20") + 30:1))
  DBI::dbWriteTable(con, "a", a)
  DBI::dbWriteTable(con, "b", a[1:20, c("id", "v", "ini", "otro")])
  con
}
.crt_callar <- function(expr) suppressWarnings(suppressMessages(expr))
.crt_coleccion <- function(con, ...) .crt_callar(perfilar_coleccion(
  coleccion(con, c("a", "b")), fecha = "2026-01-15", muestra = 12,
  conservar_perfiles = TRUE, ...
))
.crt_sola <- function(con, tabla, ...) .crt_callar(perfilar_dbi(
  con, tabla, fecha = "2026-01-15", muestra = 12, ...
))
.crt_publicado <- function(p) {
  h <- p$perfil_muestra$hallazgos
  list(p$resumen_tabla$columnas, p$perfil_muestra$columnas,
       h[c("columna", "tipo_hallazgo", "evidencia")])
}

test_that("cada tabla recibe lo que nombra columnas suyas, y lo demas se declara", {
  con <- .crt_con()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  limites <- list(minimo = 2, maximo = 5)
  casos <- list(
    clave = list(todo = "s", b = NULL, faltan = "s"),
    clave = list(todo = c("id", "s"), b = NULL, faltan = "s"),
    dominios = list(todo = list(s = limites), b = NULL, faltan = "s"),
    dominios = list(todo = list(v = limites, s = limites), b = list(v = limites),
                    faltan = "s"),
    periodos = list(todo = c(inicio = "ini", fin = "fin"), b = NULL, faltan = "fin"),
    periodos = list(todo = list(uno = c(inicio = "ini", fin = "fin"),
                                dos = c(inicio = "ini", fin = "otro")),
                    b = list(dos = c(inicio = "ini", fin = "otro")), faltan = "fin"),
    orden_muestra = list(todo = c("s", "id"), b = NULL, faltan = "s"),
    columnas_codigo = list(todo = c("v", "s"), b = "v", faltan = "s"),
    columnas_personales = list(todo = c("v", "s"), b = "v", faltan = "s"),
    columnas_personales = list(todo = c(v = "documento_identidad", s = "telefono"),
                               b = c(v = "documento_identidad"), faltan = "s")
  )
  for (i in seq_along(casos)) {
    argumento <- names(casos)[[i]]
    caso <- casos[[i]]
    info <- paste(argumento, i)
    con_valor <- function(f, valor, ...) {
      do.call(f, c(list(con, ...), stats::setNames(list(valor), argumento)))
    }
    r <- con_valor(.crt_coleccion, caso$todo)
    expect_setequal(names(r$perfiles), c("a", "b"))
    expect_identical(.crt_publicado(r$perfiles$a),
                     .crt_publicado(con_valor(.crt_sola, caso$todo, "a")), info = info)
    sola <- if (is.null(caso$b)) .crt_sola(con, "b") else
      con_valor(.crt_sola, caso$b, "b")
    expect_false(is.null(r$perfiles$b$perfil_muestra), info = info)
    expect_identical(.crt_publicado(r$perfiles$b), .crt_publicado(sola), info = info)
    cobertura <- r$cobertura_coleccion
    cobertura <- cobertura[cobertura$alcance == "declaracion_no_aplicada", ]
    expect_identical(cobertura$tabla, "b", info = info)
    expect_match(cobertura$motivo, paste0("`", argumento, "` para `", caso$faltan, "`"),
                 fixed = TRUE, info = info)
  }
})

test_that("con todas las columnas en todas las tablas no hay nada que declarar", {
  con <- .crt_con()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  avisos <- character()
  r <- withCallingHandlers(
    perfilar_coleccion(coleccion(con, c("a", "b")), clave = "id",
                       dominios = list(v = list(minimo = 0)), fecha = "2026-01-15"),
    warning = function(w) {
      avisos <<- c(avisos, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_false(any(grepl("no se aplic", avisos, fixed = TRUE)))
  expect_false("declaracion_no_aplicada" %in% r$cobertura_coleccion$alcance)
})

test_that("un nombre que no esta en ninguna tabla se rechaza antes de leer", {
  con <- .crt_con()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  for (argumentos in list(
    list(clave = "nada"), list(clave = c("id", "nada")),
    list(dominios = list(v = list(minimo = 0), nada = list(minimo = 0))),
    list(periodos = c(inicio = "ini", fin = "nada")), list(orden_muestra = "nada"),
    list(columnas_codigo = c("id", "nada")), list(columnas_personales = "nada"),
    list(columnas_personales = c(id = "telefono", nada = "telefono"))
  )) {
    expect_error(do.call(.crt_coleccion, c(list(con), argumentos)),
                 "en ninguna tabla de la colecci.n: nada",
                 class = "lupa_error_argumento_dbi", info = names(argumentos))
  }
  # Cada columna esta en alguna, y ninguna tabla las tiene juntas.
  DBI::dbWriteTable(con, "c", data.frame(id = 1:3, z = 1:3))
  expect_error(.crt_callar(perfilar_coleccion(
    coleccion(con, c("a", "c")), clave = c("s", "z")
  )), "tiene juntas", class = "lupa_error_argumento_dbi")
})

test_that("una columna personal declarada no queda sin proteger en otra tabla", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  alias <- c("zorzal", "hornero", "benteveo", "chingolo")
  datos <- function(nombre) stats::setNames(
    data.frame(id = 1:40, x = rep(alias, 10L)), c("id", nombre)
  )
  DBI::dbWriteTable(con, "a", datos("apodo"))
  # El mismo dato con otra caja, y otra columna con valores propios.
  DBI::dbWriteTable(con, "b", datos("APODO"))
  DBI::dbWriteTable(con, "c", data.frame(id = 1:40, pais = rep(c("uy", "ar"), 20L)))
  correr <- function(...) .crt_callar(perfilar_coleccion(
    coleccion(con, c("a", "b", "c")), fecha = "2026-01-15",
    conservar_perfiles = TRUE, proteger_datos_personales = TRUE, ...
  ))
  publica <- function(p, valores) any(vapply(valores, function(v) {
    any(grepl(v, utils::capture.output(utils::str(p, vec.len = 1e3, nchar.max = 1e4)),
              fixed = TRUE))
  }, logical(1L)))
  # Sin declararla, el lexico no la reconoce: la prueba mira algo que se publica.
  expect_true(publica(correr()$perfiles$a, alias))
  for (declarada in list("apodo", c(apodo = "nombre_persona"))) {
    r <- correr(columnas_personales = declarada)
    for (tabla in c("a", "b")) {
      p <- r$perfiles[[tabla]]
      expect_false(is.null(p$perfil_muestra), info = tabla)
      expect_false(publica(p, alias), info = tabla)
    }
    expect_true(publica(r$perfiles$c, "uy"))
    cobertura <- r$cobertura_coleccion
    expect_identical(
      cobertura$tabla[cobertura$alcance == "declaracion_no_aplicada"], "c"
    )
  }
  # Tambien si ninguna tabla la tiene con la grafia declarada: en otra caja, o sin la
  # tilde.
  DBI::dbWriteTable(con, "d", datos("Ap\u00f3do_M\u00f3vil"))
  for (caso in list(list("b", "apodo"), list("b", c(apodo = "nombre_persona")),
                    list("d", "apodo_movil"), list("d", "AP\u00d3DO_MOVIL"))) {
    r <- .crt_callar(perfilar_coleccion(
      coleccion(con, c(caso[[1L]], "c")), fecha = "2026-01-15",
      conservar_perfiles = TRUE, proteger_datos_personales = TRUE,
      columnas_personales = caso[[2L]]
    ))
    info <- paste(caso[[1L]], caso[[2L]])
    expect_false(is.null(r$perfiles[[1L]]$perfil_muestra), info = info)
    expect_false(publica(r$perfiles[[1L]], alias), info = info)
    expect_identical(
      r$cobertura_coleccion$tabla[
        r$cobertura_coleccion$alcance == "declaracion_no_aplicada"
      ], "c", info = info
    )
  }
  # Los demas argumentos nombran la columna como es.
  expect_error(correr(columnas_codigo = "ApOdO"), "en ninguna tabla",
               class = "lupa_error_argumento_dbi")
  # Ni un nombre que solo se parece al de la tabla pasa por el de la columna.
  expect_error(correr(columnas_personales = "apodos"), "en ninguna tabla",
               class = "lupa_error_argumento_dbi")
  expect_identical(.personales_de_tabla(c(apodo = "x"), c("id", "APODO", "Apodo")),
                   c(APODO = "x", Apodo = "x"))
  expect_identical(.personales_de_tabla(c("apodo", "id"), c("id", "apodo", "APODO")),
                   c("apodo", "id"))
  expect_null(.personales_de_tabla("apodo", c("id", "apodos")))
})

test_that("una corrida que se puede reanudar reparte igual", {
  carpeta <- tempfile("crt-")
  dir.create(carpeta)
  con <- .crt_con(file.path(carpeta, "base.sqlite"))
  on.exit({
    DBI::dbDisconnect(con)
    unlink(carpeta, recursive = TRUE)
  }, add = TRUE)
  directa <- .crt_coleccion(con, clave = "s", dominios = list(s = list(minimo = 3)))
  guardada <- .crt_coleccion(con, clave = "s", dominios = list(s = list(minimo = 3)),
                             directorio_reanudacion = file.path(carpeta, "corridas"))
  for (tabla in c("a", "b")) {
    expect_identical(.crt_publicado(guardada$perfiles[[tabla]]),
                     .crt_publicado(directa$perfiles[[tabla]]), info = tabla)
  }
})
