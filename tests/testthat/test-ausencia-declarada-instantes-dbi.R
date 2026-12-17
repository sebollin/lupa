# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

# La ausencia declarada y lo que un motor guarda y R no lee igual: instantes que
# el doble no distingue, fechas infinitas. Una cifra que el SQL no puede decidir
# sale de la muestra, y tiene que ser la que contaria el motor.

conexion_instantes <- function() {
  testthat::skip_if_not_installed("duckdb")
  DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), ":memory:")
}

perfil_instantes <- function(con, tabla, ...) {
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, tabla, fecha = "2026-01-15", analizar_dependencias = FALSE, ...
  )))
}

test_that("la moda de la muestra lee la regla sin la ausencia declarada", {
  con <- conexion_instantes()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # La regla lee `e`, donde el 5 es ausencia: las tres filas mas repetidas de `n`
  # y de `f` no entran.
  datos <- data.frame(
    e = c(5, 5, 5, 1, 1, 2), n = c(999, 999, 999, 1.5, 1.5, 7),
    f = as.Date(c(rep("2020-01-01", 3), "2021-01-01", "2021-01-01", "2022-01-01"))
  )
  DBI::dbExecute(con, "CREATE TABLE t (e INTEGER, n DECIMAL(10,2), f DATE)")
  DBI::dbExecute(con, paste(
    "INSERT INTO t VALUES (5, 999, 'infinity'), (5, 999, 'infinity'),",
    "(5, 999, 'infinity'), (1, 1.5, '2021-01-01'), (1, 1.5, '2021-01-01'),",
    "(2, 7, '2022-01-01')"
  ))
  declaracion <- list(
    sentinelas_numericos = list(e = 5),
    aplicabilidad = list(n = ~ !is.na(e), f = ~ !is.na(e))
  )
  memoria <- suppressWarnings(do.call(perfilar, c(
    list(datos, fecha = "2026-01-15", analizar_dependencias = FALSE), declaracion
  )))$columnas
  for (modo in list(list(), list(
    universo = "muestra_motor", muestra_motor = 100, bloque_muestra = "con_muestra"
  ))) {
    x <- do.call(perfil_instantes, c(
      list(con, "t"), declaracion, modo
    ))$resumen_tabla$columnas
    for (campo in c("moda", "frecuencia_moda")) {
      expect_equal(as.character(x[[campo]][2:3]),
                   as.character(memoria[[campo]][2:3]),
                   info = paste(campo, names(modo)[1]))
    }
  }
  expect_identical(as.character(memoria$moda[2:3]), c("1.5", "2021-01-01"))
})

test_that("dos instantes que R lee iguales no son una fila duplicada", {
  con <- conexion_instantes()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  crear <- function(tabla, instantes) {
    DBI::dbExecute(con, paste("CREATE TABLE", tabla, "(k VARCHAR, f TIMESTAMP)"))
    DBI::dbExecute(con, paste0(
      "INSERT INTO ", tabla, " VALUES ", paste0(
        "('s/d', '", instantes, "')", collapse = ", "
      ), ", (NULL, '", instantes[[1]], "')"
    ))
  }
  duplicados <- function(tabla, ...) {
    p <- perfil_instantes(con, tabla, cadenas_ausencia = "s/d", ...)
    c(p$resumen_tabla$meta$duplicados_exactos,
      list(conciliacion = p$resumen_tabla$meta$consultas$conciliacion$estado,
           muestra = p$perfil_muestra$general$filas_duplicadas))
  }
  # A un microsegundo, en el 9999: el motor los separa y el doble no.
  crear("lejos", c("9999-12-31 23:59:59.999998", "9999-12-31 23:59:59.999999"))
  x <- duplicados("lejos")
  expect_identical(x$estado, "calculado")
  expect_identical(x$fuente, "sql_groupby_canonico")
  expect_equal(as.numeric(x$filas_duplicadas), 1)
  expect_equal(as.numeric(x$muestra), 1)
  expect_identical(x$conciliacion, "conciliado")
  # Cerca de 1970 la muestra alcanzaria, y tambien los cuenta el motor.
  crear("cerca", c("2024-01-01 10:00:00.000001", "2024-01-01 10:00:00.000002"))
  x <- duplicados("cerca")
  expect_identical(x$fuente, "sql_groupby_canonico")
  expect_equal(as.numeric(x$filas_duplicadas), 1)
  expect_identical(x$conciliacion, "conciliado")
  # Si la consulta no se puede mandar, no hay cifra: la de la muestra es otra.
  x <- .duplicados_desde_perfil_dbi(
    list(pendiente = TRUE, motivo_motor = "No.", estado = "no_disponible"),
    list(general = list(filas_duplicadas = 2, filas_en_grupos_duplicados = 3)),
    cubre = TRUE, exactas = FALSE
  )
  expect_identical(x$estado, "no_disponible")
  expect_match(x$motivo, "no distingue")
})

test_that("una columna completada desde la muestra publica las celdas del motor", {
  con <- conexion_instantes()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, paste(
    "CREATE TABLE t (k VARCHAR, f TIMESTAMP, g DATE, h TIMESTAMP, m TIMESTAMP,",
    "s TIMESTAMP_NS)"
  ))
  fila <- function(...) paste0("('", paste(c(...), collapse = "', '"), "')")
  # Escrita asi, el SQL no reconoce la ausencia: las cifras salen de la muestra.
  DBI::dbExecute(con, paste("INSERT INTO t VALUES", paste(c(
    rep(fila("s/D", "2020-01-01", "2020-01-01", "infinity", "2020-01-01",
             "2020-01-01"), 3),
    rep(fila("a", "2024-02-29 10:13:00.123456", "infinity",
             "2500-01-01 00:00:03.000001", "9999-12-31 23:59:59.999999",
             "2024-01-01 00:00:00.123456789"), 2),
    fila("b", "2021-01-01", "2021-01-01", "2021-01-01",
         "9999-12-31 23:59:59.999998", "2024-01-01 00:00:00.123456788")
  ), collapse = ", ")))
  regla <- stats::setNames(
    rep(list(~ !is.na(k)), 5), c("f", "g", "h", "m", "s")
  )
  p <- perfil_instantes(con, "t", cadenas_ausencia = "s/d", aplicabilidad = regla)
  x <- p$resumen_tabla$columnas
  expect_identical(x$moda[2:5], c(
    "2024-02-29 10:13:00.123456 UTC", "infinity",
    "2500-01-01 00:00:03.000001 UTC", "9999-12-31 23:59:59.999999 UTC"
  ))
  expect_equal(as.numeric(x$frecuencia_moda[2:5]), rep(2, 4))
  expect_equal(as.numeric(x$n_distintos[2:5]), rep(2, 4))
  expect_equal(as.numeric(x$tasa_distintos[2:5]), rep(2 / 3, 4))
  # La verdad, del motor: la misma tabla sin las filas que no aplican.
  DBI::dbExecute(con, "CREATE TABLE sin AS SELECT * FROM t WHERE k <> 's/D'")
  motor <- perfil_instantes(con, "sin")$resumen_tabla$columnas
  for (campo in c("moda", "frecuencia_moda", "n_distintos", "tasa_distintos")) {
    expect_equal(x[[campo]][2:6], motor[[campo]][2:6], info = campo)
  }
  # Con nanosegundos tambien se cuentan las celdas que escribio el motor, y la moda
  # no se publica: se dice.
  expect_equal(as.numeric(c(x$frecuencia_moda[6], x$n_distintos[6])), c(2, 2))
  expect_true(is.na(x$moda[6]))
  sql <- p$resumen_tabla$sql
  sql <- sql[sql$columna == "s" & sql$metrica == "moda", ]
  expect_identical(sql$estado, "no_disponible")
  expect_match(sql$motivo, "nanosegundos", fixed = TRUE)
  # Las columnas auxiliares no son de la tabla.
  expect_identical(p$perfil_muestra$columnas$columna, x$columna)
})
