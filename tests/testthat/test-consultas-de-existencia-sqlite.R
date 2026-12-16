# `dbExistsTable()` de RSQLite manda tres consultas si la tabla se da con su esquema, y
# el presupuesto contaba una: con `max_consultas = 17` salian 19.
testthat::skip_on_cran()
skip_if_not_installed("RSQLite")

# Las sentencias que pasan por `DBI::dbSendQuery()` mientras corre `expr`.
.ces_observadas <- function(expr) {
  vistas <- new.env()
  vistas$sql <- character()
  anotar <- function(x) vistas$sql <- c(vistas$sql, as.character(x))
  assign(".ces_anotar", anotar, envir = globalenv())
  suppressMessages(trace(
    "dbSendQuery", tracer = quote(get(".ces_anotar", envir = globalenv())(statement)),
    where = asNamespace("DBI"), print = FALSE
  ))
  on.exit({
    suppressMessages(untrace("dbSendQuery", where = asNamespace("DBI")))
    rm(".ces_anotar", envir = globalenv())
  })
  force(expr)
  vistas$sql
}

test_that("con `DBI::Id()` salen las consultas que se publican, y no mas que el tope", {
  archivo <- tempfile(fileext = ".db")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit({
    DBI::dbDisconnect(con)
    unlink(archivo)
  }, add = TRUE)
  DBI::dbExecute(con, paste("ATTACH", DBI::dbQuoteString(con, archivo), "AS otra"))
  for (tabla in c("main.t", "temp.u", "otra.v")) {
    tipo <- if (tabla == "temp.u") "CREATE TABLE temp.u" else paste("CREATE TABLE", tabla)
    DBI::dbExecute(con, paste(tipo, "(x REAL)"))
    DBI::dbExecute(con, paste("INSERT INTO", tabla, "VALUES (1.5), (3.5)"))
  }
  tablas <- list(
    "t", DBI::Id(table = "t"), DBI::Id(schema = "main", table = "t"),
    DBI::Id(schema = "temp", table = "u"), DBI::Id(schema = "otra", table = "v"),
    # SQLite no tiene catalogos: RSQLite cita el de `DBI::Id()` como el esquema.
    DBI::Id(catalog = "main", table = "t"), DBI::Id(catalog = "otra", table = "v")
  )
  for (tabla in tablas) for (tope in c(4, 17, Inf)) {
    perfil <- NULL
    observadas <- .ces_observadas(
      perfil <- suppressWarnings(perfilar_dbi(con, tabla, max_consultas = tope))
    )
    info <- paste(paste(as.character(DBI::dbQuoteIdentifier(con, tabla))), tope)
    expect_identical(length(observadas),
                     as.integer(perfil$resumen_tabla$meta$consultas$emitidas), info = info)
    expect_lte(length(observadas), tope)
    if (is.infinite(tope)) expect_equal(perfil$resumen_tabla$columnas$mediana, 2.5)
  }
})

test_that("la pregunta por una tabla con esquema contesta lo mismo", {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE \"Con 'comilla\" (x REAL)")
  DBI::dbExecute(con, "CREATE VIEW vista AS SELECT 1 AS x")
  DBI::dbExecute(con, "CREATE TEMP TABLE solo_temp (x REAL)")
  esta <- function(esquema, tabla) {
    .existe_tabla_dbi(con, DBI::Id(schema = esquema, table = tabla))
  }
  casos <- list(
    c("main", "Con 'comilla"), c("main", "con 'COMILLA"), c("main", "vista"),
    c("temp", "solo_temp"), c("main", "solo_temp"), c("temp", "vista"),
    c("main", "no_esta"), c("no_esta", "vista")
  )
  for (caso in casos) {
    expect_identical(
      esta(caso[[1L]], caso[[2L]]),
      DBI::dbExistsTable(con, DBI::Id(schema = caso[[1L]], table = caso[[2L]])),
      info = paste(caso, collapse = ".")
    )
  }
  # Un error que no es de esos no se lee como que la tabla no esta.
  testthat::local_mocked_bindings(
    .traer_con_presupuesto_dbi = function(...) stop("database is locked"),
    .package = "lupa"
  )
  expect_error(esta("main", "vista"), "locked")
})

test_that("`catalog` nombra la misma tabla que `schema`, tambien al medir", {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "ATTACH ':memory:' AS otra")
  # Dos tablas con el mismo nombre: la de `otra` no es la que se ve sin esquema.
  DBI::dbExecute(con, "CREATE TABLE t (x REAL)")
  DBI::dbExecute(con, "INSERT INTO t VALUES (1), (2)")
  DBI::dbExecute(con, "CREATE TABLE otra.t (x NUMERIC)")
  DBI::dbExecute(con, "INSERT INTO otra.t VALUES (10), (NULL), ('S/D'), (30)")
  reglas <- modelo(instanciar(
    especializar(metricas_nucleo()$NoNulo, "SinNulos"), "E", "x"
  ))
  for (esquema in c("main", "otra")) {
    ids <- list(DBI::Id(schema = esquema, table = "t"),
                DBI::Id(catalog = esquema, table = "t"))
    perfiles <- lapply(ids, function(id) {
      suppressWarnings(perfilar_dbi(con, id, fecha = "2026-01-15"))
    })
    cifras <- lapply(perfiles, function(p) p$resumen_tabla$columnas)
    expect_identical(cifras[[1L]], cifras[[2L]], info = esquema)
    expect_identical(perfiles[[1L]]$perfil_muestra$columnas,
                     perfiles[[2L]]$perfil_muestra$columnas, info = esquema)
    medidas <- vapply(ids, function(id) {
      m <- suppressWarnings(medir_dbi(reglas, con, tablas = list(E = id)))
      paste(m$numerador, m$denominador)
    }, character(1L))
    expect_identical(unique(medidas), if (esquema == "main") "2 2" else "3 4")
  }
})
