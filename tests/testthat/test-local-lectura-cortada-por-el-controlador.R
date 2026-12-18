# Lo que el controlador entrega ya juntado. RMySQL escribe un `FLOAT` con seis cifras,
# RPostgres entrega un `numeric` como doble, y odbc corta la fraccion de segundo de un
# `time` de SQL Server. Con `bloque_filas`, o con la muestra del motor, se cuenta en R
# sobre eso: dos valores distintos contaban como uno, con calculado. Lo que se puede
# leer entero se lee entero; lo que no, no se publica como calculado. Lo que el
# controlador entrega bien sigue igual.
#
# Usan motores que solo existen en la maquina de desarrollo, asi que no viajan en el
# paquete: `.Rbuildignore` excluye `tests/testthat/test-local-*.R`.

testthat::skip_on_cran()

.lcc_fila <- function(perfil, columna) {
  f <- perfil$resumen_tabla$columnas
  s <- perfil$resumen_tabla$sql
  estado <- function(metrica) {
    z <- s$estado[s$columna == columna & s$metrica == metrica]
    if (length(z)) z[[length(z)]] else NA_character_
  }
  motivo <- function(metrica) {
    z <- s$motivo[s$columna == columna & s$metrica == metrica]
    if (length(z)) z[[length(z)]] else NA_character_
  }
  i <- which(f$columna == columna)
  list(
    n_distintos = as.numeric(f$n_distintos[[i]]),
    frecuencia_moda = as.numeric(f$frecuencia_moda[[i]]),
    maximo = suppressWarnings(as.numeric(f$maximo[[i]])),
    desvio = suppressWarnings(as.numeric(f$desvio[[i]])),
    estado = estado, motivo = motivo
  )
}

.lcc_perfil <- function(con, tabla, ...) {
  .mlo_callar(perfilar_dbi(
    con, tabla, fecha = as.Date("2026-01-01"), analizar_dependencias = FALSE, ...
  ))
}

test_that("las horas que llegan sin la fraccion que declara su tipo se reconocen", {
  testthat::local_mocked_bindings(
    .senas_conexion_dbi = function(conexion) "microsoft sql server", .package = "lupa"
  )
  horas <- function(s) structure(s, class = c("hms", "difftime"), units = "secs")
  expect_true(.hora_sin_fraccion_dbi(horas(c(43200, 3600)), "time(3)", NULL))
  expect_true(.hora_sin_fraccion_dbi(horas(c(43200, 3600)), "time(7)", NULL))
  expect_false(.hora_sin_fraccion_dbi(horas(c(43200.5, 3600)), "time(3)", NULL))
  expect_false(.hora_sin_fraccion_dbi(horas(c(43200, 3600)), "time(0)", NULL))
  expect_false(.hora_sin_fraccion_dbi(horas(c(43200, 3600)), "time", NULL))
  expect_false(.hora_sin_fraccion_dbi(c(43200, 3600), "time(3)", NULL))
  expect_false(.hora_sin_fraccion_dbi(horas(numeric()), "time(3)", NULL))
  testthat::local_mocked_bindings(
    .senas_conexion_dbi = function(conexion) "pqconnection postgresql", .package = "lupa"
  )
  expect_false(.hora_sin_fraccion_dbi(horas(c(43200, 3600)), "time(3)", NULL))
})

test_that("un decimal sin escala desde 1e15 no se puede contar sobre sus dobles", {
  expect_true(.decimal_sin_escala_junto_dbi(c(1, 5e15), "numeric"))
  expect_true(.decimal_sin_escala_junto_dbi(c(-1e15, 1), "numeric"))
  expect_false(.decimal_sin_escala_junto_dbi(c(1, 9.99e14), "numeric"))
  expect_false(.decimal_sin_escala_junto_dbi(c(1, 5e15), "numeric(20,2)"))
  expect_false(.decimal_sin_escala_junto_dbi(c(1, 5e15), "double precision"))
  expect_false(.decimal_sin_escala_junto_dbi(c(1, Inf), "numeric"))
})

test_that("RMySQL lee un FLOAT con todas sus cifras, como RMariaDB", {
  testthat::local_mocked_bindings(
    .controlador_dbi = function(conexion) "RMySQL", .package = "lupa"
  )
  l <- .lectura_convertida_dbi(
    NULL, c("a", "b", "c", "d", "e"), c("`a`", "`b`", "`c`", "`d`", "`e`"),
    c("float", "float unsigned", "double", "decimal(12,2)", "float zerofill")
  )
  expect_identical(
    l$campos_sql, c("(`a` + 0e0)", "(`b` + 0e0)", "`c`", "`d`", "(`e` + 0e0)")
  )
  expect_identical(l$convertidas$columna, c("a", "b", "e"))
  testthat::local_mocked_bindings(
    .controlador_dbi = function(conexion) "RMariaDB", .package = "lupa"
  )
  l <- .lectura_convertida_dbi(NULL, "a", "`a`", "float")
  expect_identical(l$campos_sql, "`a`")
})

test_that("MySQL por RMySQL: un FLOAT da las cifras del valor guardado en toda via", {
  .mlo_con_tablas("mysql", "lupa_lcc", function(con) {
    DBI::dbExecute(con, "CREATE TABLE lupa_lcc (k VARCHAR(5), x FLOAT, y DOUBLE)")
    DBI::dbExecute(con, paste(
      "INSERT INTO lupa_lcc VALUES ('ok', 1000000.1, 0.1), ('ok', 1000000.1, 0.2),",
      "('ok', 1000000.2, 0.3), ('no', 1.0, 0.3)"
    ))
    vias <- list(
      list(), list(bloque_filas = 2L),
      list(universo = "muestra_motor", muestra_motor = 10)
    )
    for (via in vias) {
      x <- .lcc_fila(do.call(.lcc_perfil, c(list(con, "lupa_lcc"), via)), "x")
      expect_equal(x$n_distintos, 3, info = names(via)[1])
      expect_equal(x$frecuencia_moda, 2, info = names(via)[1])
      expect_equal(x$maximo, 1000000.1875, info = names(via)[1])
      expect_equal(x$desvio, 499999.572916668, tolerance = 1e-12, info = names(via)[1])
      y <- .lcc_fila(do.call(.lcc_perfil, c(list(con, "lupa_lcc"), via)), "y")
      expect_equal(y$n_distintos, 3, info = names(via)[1])
    }
    # La fila que la regla deja afuera no cuenta, y los otros dos valores siguen siendo
    # dos.
    x <- .lcc_fila(.lcc_perfil(
      con, "lupa_lcc", bloque_filas = 2L, aplicabilidad = list(x = ~ k == "ok")
    ), "x")
    expect_equal(x$n_distintos, 2)
    expect_identical(x$estado("n_distintos"), "calculado")
    expect_equal(x$desvio, 0.0360843918243516, tolerance = 1e-9)
  })
})

.lcc_postgresql <- function(motor) {
  .mlo_con_tablas(motor, "lupa_lcc", function(con) {
    DBI::dbExecute(con, paste(
      "CREATE TABLE lupa_lcc (k VARCHAR(5), a NUMERIC, b NUMERIC(12,2), c NUMERIC,",
      "d TIME(3))"
    ))
    DBI::dbExecute(con, paste(
      "INSERT INTO lupa_lcc VALUES",
      "('ok', 5000000000000000.25, 10.25, 1.5, '12:00:00.100'),",
      "('ok', 5000000000000000.25, 10.25, 2.25, '12:00:00.900'),",
      "('ok', 5000000000000000.50, 11.5, 2.25, '12:00:00.900'),",
      "('no', 1, 12, 3, '01:00:00')"
    ))
    for (via in list(
      list(bloque_filas = 2L),
      list(bloque_filas = 2L, aplicabilidad = list(a = ~ k == "ok"))
    )) {
      p <- do.call(.lcc_perfil, c(list(con, "lupa_lcc"), via))
      a <- .lcc_fila(p, "a")
      expect_true(is.na(a$n_distintos), info = motor)
      expect_identical(a$estado("n_distintos"), "no_disponible", info = motor)
      expect_identical(a$estado("frecuencia_moda"), "no_disponible", info = motor)
      expect_match(a$motivo("n_distintos"), "1e15", fixed = TRUE, info = motor)
      # Un decimal con escala, uno sin escala con pocas cifras y una hora cuya
      # fraccion llega siguen contados.
      for (columna in c("b", "c", "d")) {
        z <- .lcc_fila(p, columna)
        expect_equal(z$n_distintos, 3, info = paste(motor, columna))
        expect_identical(z$estado("n_distintos"), "calculado", info = paste(motor, columna))
        expect_equal(z$frecuencia_moda, 2, info = paste(motor, columna))
      }
    }
  })
}

test_that("PostgreSQL: un decimal sin escala que el doble junta no se cuenta por bloques", {
  .lcc_postgresql("pg")
})

test_that("PostgreSQL 9.3: un decimal sin escala que el doble junta no se cuenta por bloques", {
  .lcc_postgresql("pg93")
})

test_that("SQL Server: una hora sin su fraccion no se cuenta, y una sin decimales si", {
  .mlo_con_tablas("mssql", "lupa_lcc", function(con) {
    DBI::dbExecute(con, paste(
      "CREATE TABLE lupa_lcc (a TIME(3), b TIME, c TIME(0), d DECIMAL(18,2))"
    ))
    DBI::dbExecute(con, paste(
      "INSERT INTO lupa_lcc VALUES",
      "('12:00:00.100', '12:00:00.1234567', '12:00:01', 10.25),",
      "('12:00:00.900', '12:00:00.9', '12:00:01', 10.25),",
      "('12:00:00.500', '12:00:00.9', '12:00:02', 11.5),",
      "('01:00:00', '01:00:00', '01:00:00', 12)"
    ))
    for (via in list(
      list(bloque_filas = 2L), list(universo = "muestra_motor", muestra_motor = 10)
    )) {
      p <- do.call(.lcc_perfil, c(list(con, "lupa_lcc"), via))
      for (columna in c("a", "b")) {
        z <- .lcc_fila(p, columna)
        expect_true(is.na(z$n_distintos), info = paste(names(via)[1], columna))
        expect_true(is.na(z$frecuencia_moda), info = paste(names(via)[1], columna))
        expect_identical(z$estado("n_distintos"), "no_disponible",
                         info = paste(names(via)[1], columna))
        expect_match(z$motivo("n_distintos"), "fracci\u00f3n de segundo", fixed = TRUE,
                     info = paste(names(via)[1], columna))
      }
      for (columna in c("c", "d")) {
        z <- .lcc_fila(p, columna)
        expect_equal(z$n_distintos, 3, info = paste(names(via)[1], columna))
        expect_equal(z$frecuencia_moda, 2, info = paste(names(via)[1], columna))
      }
    }
    # Sin bloques los cuenta el motor, sobre el valor exacto.
    a <- .lcc_fila(.lcc_perfil(con, "lupa_lcc"), "a")
    expect_equal(a$n_distintos, 4)
  })
})
