testthat::skip_on_cran()
skip_if_not_installed("DBI")

.de_conectar_pg <- function(puerto) {
  skip_if_not_installed("RPostgres")
  con <- tryCatch(DBI::dbConnect(
    RPostgres::Postgres(),
    host = Sys.getenv("LUPA_PG_HOST", "127.0.0.1"),
    port = as.integer(puerto),
    user = Sys.getenv("LUPA_PG_USER", "postgres"),
    password = Sys.getenv("LUPA_PG_PASSWORD", "lupa"),
    dbname = Sys.getenv("LUPA_PG_DBNAME", "lupa")
  ), error = function(e) NULL)
  skip_if(is.null(con), paste0("PostgreSQL no disponible en puerto ", puerto, "."))
  con
}

.de_conectar_mssql <- function() {
  skip_if_not_installed("odbc")
  clave <- Sys.getenv("LUPA_MSSQL_PWD", unset = "")
  skip_if(!nzchar(clave), "Sin LUPA_MSSQL_PWD.")
  con <- tryCatch(DBI::dbConnect(
    odbc::odbc(),
    Driver = "FreeTDS",
    Server = Sys.getenv("LUPA_MSSQL_HOST", "127.0.0.1"),
    Port = as.integer(Sys.getenv("LUPA_MSSQL_PORT", "1433")),
    UID = Sys.getenv("LUPA_MSSQL_USER", "sa"),
    PWD = clave,
    Database = Sys.getenv("LUPA_MSSQL_NAME", "lupa_pruebas"),
    TDS_Version = "8.0",
    TrustServerCertificate = "yes",
    timeout = 5
  ), error = function(e) NULL)
  skip_if(is.null(con), "SQL Server no disponible.")
  con
}

test_that("SQLite aplica la regla canonica de duplicados exactos y coincide con R", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  DBI::dbExecute(con, "CREATE TABLE lupa_garantias_de_sq (c CHAR(5), v VARCHAR(10) COLLATE NOCASE, f REAL)")
  DBI::dbExecute(con, paste0(
    "INSERT INTO lupa_garantias_de_sq VALUES ",
    "('a', 'A', -0.0), ('a  ', 'A', 0.0), ('a', 'a', 0.0), ",
    "('p', 'x', 1.0), ('p', 'x  ', 1.0), ",
    "('z', NULL, NULL), ('z', NULL, NULL)"
  ))

  plan <- plan_perfilado_dbi(con, "lupa_garantias_de_sq", muestra = 100L)
  perf <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "lupa_garantias_de_sq", muestra = 100L, proteger_datos_personales = FALSE
  )))

  dup <- perf$resumen_tabla$meta$duplicados_exactos
  expect_identical(dup$estado, "calculado")
  expect_equal(dup$filas_duplicadas, 2)
  expect_equal(perf$perfil_muestra$general$filas_duplicadas, 2)
  expect_true(nzchar(dup$criterio))
  expect_identical(
    dup$regla_columnas$regla[dup$regla_columnas$columna == "c"],
    "char_sin_espacios_finales_binario"
  )
  expect_identical(
    dup$regla_columnas$regla[dup$regla_columnas$columna == "v"],
    "texto_binario"
  )
  expect_equal(perf$resumen_tabla$meta$consultas$emitidas, attr(plan, "total"))
})

test_that("el motor cuenta duplicados con acentos, emoji y barras como la memoria", {
  # DuckDB leia el texto como un literal de BLOB: un acento o una barra
  # invertida hacian fallar la consulta, y `\x41` contaba como `A`.
  jose <- "Jos\u00e9 N\u00fa\u00f1ez"
  emoji <- "ok \U0001F600"
  textos <- c(
    jose, jose, "Jose Nunez", "\u00f1", "\u00d1", "n\u0303", emoji, emoji,
    "C:\\dir\\x", "C:\\dir\\x", "\\x41", "A", "a'b", "a'b", "", "", " ", NA, NA
  )
  relleno <- rep(c("\u00f1  ", "\u00f1"), length.out = length(textos))
  d <- data.frame(v = textos, c = relleno, stringsAsFactors = FALSE)
  d <- rbind(d, d[1:8, ])
  memoria_de <- function(datos) suppressWarnings(perfilar(
    datos, analizar_dependencias = FALSE, fecha = "2026-01-15"
  ))$general
  for (motor in c("RSQLite", "duckdb")) {
    if (!requireNamespace(motor, quietly = TRUE)) next
    con <- if (identical(motor, "duckdb")) {
      DBI::dbConnect(.duckdb_prueba(), ":memory:")
    } else DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    DBI::dbExecute(con, "CREATE TABLE t (v VARCHAR(40), c CHAR(8))")
    DBI::dbAppendTable(con, "t", d)
    # En SQLite los espacios finales de un `CHAR` son relleno y no distinguen;
    # en DuckDB `CHAR` es `VARCHAR`, y si distinguen.
    memoria <- memoria_de(if (identical(motor, "duckdb")) d else {
      transform(d, c = trimws(c, "right"))
    })
    expect_equal(as.numeric(memoria$filas_duplicadas),
                 if (identical(motor, "duckdb")) 8 else 14)
    for (modo in list(list(), list(muestra = 3L),
                      list(bloque_muestra = "solo_agregados"))) {
      p <- suppressWarnings(suppressMessages(do.call(perfilar_dbi, c(
        list(con, "t", analizar_dependencias = FALSE, fecha = "2026-01-15"), modo
      ))))
      x <- p$resumen_tabla$meta$duplicados_exactos
      info <- paste(motor, names(modo))
      expect_identical(x$estado, "calculado", info = info)
      expect_identical(x$fuente, "sql_groupby_canonico", info = info)
      for (campo in c("filas_duplicadas", "filas_en_grupos_duplicados")) {
        expect_equal(as.numeric(x[[campo]]), as.numeric(memoria[[campo]]),
                     info = paste(info, campo))
      }
    }
    DBI::dbDisconnect(con)
  }
})

test_that("DuckDB reconcilia decimales anchos, NOCASE, float y TIMESTAMP_NS", {
  .saltar_con_duckdb_viejo()
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  DBI::dbExecute(con, paste0(
    "CREATE TABLE lupa_garantias_de_dk (",
    "v VARCHAR COLLATE NOCASE, d DECIMAL(25,20), f DOUBLE)"
  ))
  DBI::dbExecute(con, paste0(
    "INSERT INTO lupa_garantias_de_dk VALUES ",
    "('A', 1.0, -0.0), ('A', 1.00, 0.0), ('a', 1.0, 0.0), ",
    "('x', 2.0, 1.0), ('x  ', 2.0, 1.0), ",
    "('D', 1.00000000000000000001, 2.0), ('D', 1.00000000000000000002, 2.0), ",
    "(NULL, NULL, 'NaN'::DOUBLE), (NULL, NULL, 'NaN'::DOUBLE)"
  ))

  perf <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "lupa_garantias_de_dk", muestra = 100L, proteger_datos_personales = FALSE
  )))
  expect_equal(perf$resumen_tabla$meta$duplicados_exactos$filas_duplicadas, 2)
  expect_equal(perf$perfil_muestra$general$filas_duplicadas, 2)

  # Sub-microsegundo TIMESTAMP_NS: SQL exacto = 1; muestra completa reconcilia a 1;
  # una submuestra cuenta las celdas que escribio el motor, sin redondearlas
  DBI::dbExecute(con, "CREATE TABLE lupa_garantias_de_ns (ts TIMESTAMP_NS)")
  DBI::dbExecute(con, paste0(
    "INSERT INTO lupa_garantias_de_ns VALUES ",
    "('2026-01-01 12:00:00.000000001'), ",
    "('2026-01-01 12:00:00.000000002'), ",
    "('2026-01-01 12:00:00.000000001')"
  ))
  perf_full <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "lupa_garantias_de_ns", muestra = 100L, proteger_datos_personales = FALSE
  )))
  expect_equal(perf_full$resumen_tabla$meta$duplicados_exactos$filas_duplicadas, 1)
  expect_equal(perf_full$perfil_muestra$general$filas_duplicadas, 1)

  perf_sub <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "lupa_garantias_de_ns", muestra = 2L, proteger_datos_personales = FALSE
  )))
  expect_equal(perf_sub$resumen_tabla$meta$duplicados_exactos$filas_duplicadas, 1)
  # Dos filas de una sola columna: se repite una si hay un solo valor.
  expect_equal(perf_sub$perfil_muestra$general$filas_duplicadas,
               2 - perf_sub$perfil_muestra$columnas$n_distintos)
})

.de_probar_pg <- function(puerto) {
  con <- .de_conectar_pg(puerto)
  limpiar <- function() {
    try(DBI::dbExecute(con, "DROP TABLE IF EXISTS lupa_garantias_de_pg"), silent = TRUE)
    try(DBI::dbExecute(con, "DROP TABLE IF EXISTS lupa_garantias_de_xml"), silent = TRUE)
  }
  on.exit({ limpiar(); try(DBI::dbDisconnect(con), silent = TRUE) }, add = TRUE)
  limpiar()

  DBI::dbExecute(con, paste0(
    "CREATE TABLE lupa_garantias_de_pg (",
    "c CHAR(5), v VARCHAR(10), d NUMERIC(25,20), f DOUBLE PRECISION, ",
    "ts TIMESTAMP(6), tz TIMESTAMPTZ)"
  ))
  DBI::dbExecute(con, paste0(
    "INSERT INTO lupa_garantias_de_pg VALUES ",
    "('a', 'A', 1.0, -0.0, '2026-01-01 12:00:00.000001', '2026-01-01 12:00:00+00'), ",
    "('a  ', 'A', 1.00, 0.0, '2026-01-01 12:00:00.000001', '2026-01-01 09:00:00-03'), ",
    "('a', 'a', 1.0, 0.0, '2026-01-01 12:00:00.000001', '2026-01-01 12:00:00+00'), ",
    "('p', 'x', 2.0, 1.0, '2026-01-01 12:00:00.000001', '2026-01-01 12:00:00+00'), ",
    "('p', 'x  ', 2.0, 1.0, '2026-01-01 12:00:00.000001', '2026-01-01 12:00:00+00'), ",
    "('d', 'D', 1.00000000000000000001, 2.0, '2026-01-01 12:00:00.000001', '2026-01-01 12:00:00+00'), ",
    "('d', 'D', 1.00000000000000000002, 2.0, '2026-01-01 12:00:00.000001', '2026-01-01 12:00:00+00'), ",
    "('h', 'H', 3.0, 3.0, '2026-01-01 12:00:00.000001', '2026-01-01 12:00:00+00'), ",
    "('h', 'H', 3.0, 3.0, '2026-01-01 12:00:00.000002', '2026-01-01 12:00:00+00'), ",
    "(NULL, NULL, NULL, 'NaN'::double precision, NULL, NULL), ",
    "(NULL, NULL, NULL, 'NaN'::double precision, NULL, NULL)"
  ))

  plan <- plan_perfilado_dbi(con, "lupa_garantias_de_pg", muestra = 100L)
  perf <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "lupa_garantias_de_pg", muestra = 100L, proteger_datos_personales = FALSE
  )))
  expect_equal(perf$resumen_tabla$meta$duplicados_exactos$filas_duplicadas, 2)
  expect_equal(perf$perfil_muestra$general$filas_duplicadas, 2)
  expect_gte(perf$resumen_tabla$meta$consultas$emitidas, attr(plan, "total"))
  expect_lte(perf$resumen_tabla$meta$consultas$emitidas, attr(plan, "total_maximo"))

  # Tipo no comparable (xml) -> NA con motivo explicito
  DBI::dbExecute(con, "CREATE TABLE lupa_garantias_de_xml (id INTEGER, doc XML)")
  DBI::dbExecute(con, "INSERT INTO lupa_garantias_de_xml VALUES (1, '<a/>'), (1, '<a/>')")
  perf_xml <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "lupa_garantias_de_xml", bloque_muestra = "solo_agregados",
    proteger_datos_personales = FALSE
  )))
  expect_true(is.na(perf_xml$resumen_tabla$meta$duplicados_exactos$filas_duplicadas))
  expect_identical(perf_xml$resumen_tabla$meta$duplicados_exactos$estado, "no_disponible")
  expect_match(perf_xml$resumen_tabla$meta$duplicados_exactos$motivo, "xml", fixed = TRUE)
}

test_that("PostgreSQL actual cuenta duplicados exactos igual que R y declara XML como NA", {
  .de_probar_pg(Sys.getenv("LUPA_PG_PORT", "55432"))
})

test_that("PostgreSQL 9.3 cuenta duplicados exactos igual que R y declara XML como NA", {
  .de_probar_pg(Sys.getenv("LUPA_PG93_PORT", "55493"))
})

test_that("SQL Server vence _CI_ y PAD SPACE, reconcilia DATETIME2(7) y declara XML NA", {
  con <- .de_conectar_mssql()
  limpiar <- function() {
    try(DBI::dbExecute(con, "IF OBJECT_ID(N'lupa_garantias_de_ms', N'U') IS NOT NULL DROP TABLE lupa_garantias_de_ms"), silent = TRUE)
    try(DBI::dbExecute(con, "IF OBJECT_ID(N'lupa_garantias_de_dt2', N'U') IS NOT NULL DROP TABLE lupa_garantias_de_dt2"), silent = TRUE)
    try(DBI::dbExecute(con, "IF OBJECT_ID(N'lupa_garantias_de_xml', N'U') IS NOT NULL DROP TABLE lupa_garantias_de_xml"), silent = TRUE)
  }
  on.exit({ limpiar(); try(DBI::dbDisconnect(con), silent = TRUE) }, add = TRUE)
  limpiar()

  DBI::dbExecute(con, paste0(
    "CREATE TABLE lupa_garantias_de_ms (",
    "c CHAR(5), v VARCHAR(10), d DECIMAL(25,20), tz DATETIMEOFFSET(3))"
  ))
  DBI::dbExecute(con, paste0(
    "INSERT INTO lupa_garantias_de_ms VALUES ",
    "('a', 'A', 1.0, '2026-01-01 12:00:00.123+00:00'), ",
    "('a  ', 'A', 1.00, '2026-01-01 09:00:00.123-03:00'), ",
    "('a', 'a', 1.0, '2026-01-01 12:00:00.123+00:00'), ",
    "('p', 'x', 2.0, '2026-01-01 12:00:00.123+00:00'), ",
    "('p', 'x  ', 2.0, '2026-01-01 12:00:00.123+00:00'), ",
    "('d', 'D', 1.00000000000000000001, '2026-01-01 12:00:00.123+00:00'), ",
    "('d', 'D', 1.00000000000000000002, '2026-01-01 12:00:00.123+00:00'), ",
    "(NULL, NULL, NULL, NULL), ",
    "(NULL, NULL, NULL, NULL)"
  ))

  plan <- plan_perfilado_dbi(con, "lupa_garantias_de_ms", muestra = 100L)
  perf <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "lupa_garantias_de_ms", muestra = 100L, proteger_datos_personales = FALSE
  )))
  expect_equal(perf$resumen_tabla$meta$duplicados_exactos$filas_duplicadas, 2)
  expect_equal(perf$perfil_muestra$general$filas_duplicadas, 2)
  expect_equal(perf$resumen_tabla$meta$consultas$emitidas, attr(plan, "total"))

  DBI::dbExecute(con, "CREATE TABLE lupa_garantias_de_dt2 (ts DATETIME2(7))")
  DBI::dbExecute(con, paste0(
    "INSERT INTO lupa_garantias_de_dt2 VALUES ",
    "('2026-01-01 12:00:00.0000001'), ",
    "('2026-01-01 12:00:00.0000002'), ",
    "('2026-01-01 12:00:00.0000001')"
  ))
  perf_full <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "lupa_garantias_de_dt2", muestra = 100L, proteger_datos_personales = FALSE
  )))
  expect_equal(perf_full$resumen_tabla$meta$duplicados_exactos$filas_duplicadas, 1)
  expect_equal(perf_full$perfil_muestra$general$filas_duplicadas, 1)

  perf_sub <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "lupa_garantias_de_dt2", muestra = 2L, proteger_datos_personales = FALSE
  )))
  expect_equal(perf_sub$resumen_tabla$meta$duplicados_exactos$filas_duplicadas, 1)
  # Como con `TIMESTAMP_NS`: cuenta las celdas que escribio el motor.
  expect_equal(perf_sub$perfil_muestra$general$filas_duplicadas,
               2 - perf_sub$perfil_muestra$columnas$n_distintos)

  DBI::dbExecute(con, "CREATE TABLE lupa_garantias_de_xml (id INT, doc XML)")
  DBI::dbExecute(con, "INSERT INTO lupa_garantias_de_xml VALUES (1, '<a/>'), (1, '<a/>')")
  perf_xml <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "lupa_garantias_de_xml", bloque_muestra = "solo_agregados",
    proteger_datos_personales = FALSE
  )))
  expect_true(is.na(perf_xml$resumen_tabla$meta$duplicados_exactos$filas_duplicadas))
  expect_identical(perf_xml$resumen_tabla$meta$duplicados_exactos$estado, "no_disponible")
})

# Un instante de mas precision que el microsegundo llega a R como un doble, que
# no distingue dos vecinos: los duplicados de la tabla los cuenta el motor aunque
# un texto tenga ausencia declarada, con las escrituras que leyo la muestra.
.de_ausencia_submicro <- function(con, tabla, tipo_texto, tipo_instante, prefijo) {
  on.exit(try(DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", tabla)),
              silent = TRUE))
  DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", tabla))
  DBI::dbExecute(con, paste0(
    "CREATE TABLE ", tabla, " (k ", tipo_texto, ", f ", tipo_instante, ")"
  ))
  instantes <- c("2024-01-01 10:00:00.1234567", "2024-01-01 10:00:00.1234568")
  textos <- c("S/D", NA, " s/d ", NA, "999.0", "a", "a", "a", "N/D", "N/D")
  cuales <- c(1L, 1L, 1L, 2L, 1L, 1L, 1L, 2L, 1L, 2L)
  for (i in seq_along(textos)) DBI::dbExecute(con, paste0(
    "INSERT INTO ", tabla, " (k, f) VALUES (",
    if (is.na(textos[[i]])) "NULL" else paste0(prefijo, "'", textos[[i]], "'"),
    ", '", instantes[[cuales[[i]]]], "')"
  ))
  perfil <- function(...) suppressWarnings(suppressMessages(perfilar_dbi(
    con, tabla, cadenas_ausencia = list(k = "s/d"),
    sentinelas_numericos = list(k = 999), analizar_dependencias = FALSE,
    fecha = "2026-01-15", ...
  )))
  # Los declarados se igualan al `NULL` del mismo instante: cuatro filas mas una
  # de `a`. Con un doble, los dos instantes serian uno.
  for (modo in list(list(incluir_valores = FALSE), list())) {
    p <- do.call(perfil, modo)
    x <- p$resumen_tabla$meta$duplicados_exactos
    testthat::expect_identical(x$estado, "calculado")
    testthat::expect_identical(x$fuente, "sql_groupby_canonico")
    testthat::expect_equal(
      as.numeric(c(x$filas_duplicadas, x$filas_en_grupos_duplicados)), c(4, 6)
    )
    testthat::expect_equal(as.numeric(p$perfil_muestra$general$filas_duplicadas), 4)
    testthat::expect_false(
      "filas_duplicadas" %in% p$perfil_muestra$cobertura_diagnosticos$diagnostico
    )
    testthat::expect_identical(
      p$resumen_tabla$meta$consultas$conciliacion$estado, "conciliado"
    )
    testthat::expect_identical(
      grepl("999.0", x$sql, fixed = TRUE), !length(modo)
    )
  }
  plan <- suppressWarnings(suppressMessages(plan_perfilado_dbi(
    con, tabla, cadenas_ausencia = list(k = "s/d"),
    sentinelas_numericos = list(k = 999)
  )))
  emitidas <- as.numeric(p$resumen_tabla$meta$consultas$emitidas)
  testthat::expect_gte(emitidas, as.numeric(attr(plan, "total_minimo")))
  testthat::expect_lte(emitidas, as.numeric(attr(plan, "total_maximo")))
  testthat::expect_identical(attr(plan, "duplicados_exactos")$modo, "lista_muestra")
  # Si un tope corta la muestra, los valores del texto se leen aparte.
  p <- perfil(max_celdas_muestra = 6)
  x <- p$resumen_tabla$meta$duplicados_exactos
  testthat::expect_identical(x$estado, "calculado")
  testthat::expect_identical(x$fuente, "sql_groupby_canonico")
  testthat::expect_equal(
    as.numeric(c(x$filas_duplicadas, x$filas_en_grupos_duplicados)), c(4, 6)
  )
  testthat::expect_false("pendiente" %in% names(x))
  testthat::expect_identical(
    p$resumen_tabla$meta$consultas$conciliacion$estado, "conciliado"
  )
}

test_that("el criterio nombra los centinelas numericos solo si el motor agrupa", {
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(.duckdb_prueba(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE micro (k VARCHAR, n DOUBLE, f TIMESTAMP_MS)")
  DBI::dbExecute(con, "CREATE TABLE nano (k VARCHAR, n DOUBLE, f TIMESTAMP_NS)")
  criterio <- function(tabla, ...) {
    plan <- attr(suppressWarnings(suppressMessages(plan_perfilado_dbi(
      con, tabla, sentinelas_numericos = list(n = 999), ...
    ))), "duplicados_exactos")
    c(plan$modo, grepl("sentinelas_numericos", plan$criterio, fixed = TRUE))
  }
  expect_identical(criterio("micro"), c("consulta", "TRUE"))
  texto <- list(k = "s/d")
  expect_identical(criterio("micro", cadenas_ausencia = texto),
                   c("lista_muestra", "TRUE"))
  expect_identical(criterio("nano", cadenas_ausencia = texto),
                   c("lista_muestra", "TRUE"))
})

test_that("DuckDB cuenta los duplicados con TIMESTAMP_NS y ausencia declarada en un texto", {
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(.duckdb_prueba(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  .de_ausencia_submicro(con, "lupa_de_submicro", "VARCHAR", "TIMESTAMP_NS", "")
})

test_that("SQL Server cuenta los duplicados con DATETIME2 y ausencia declarada en un texto", {
  con <- .de_conectar_mssql()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  .de_ausencia_submicro(con, "lupa_de_submicro", "NVARCHAR(20)", "DATETIME2", "N")
})

# El `=` de un tipo no siempre es identidad: un mes es igual a treinta dias, y un tipo
# propio puede comparar una parte. Agrupar por el campo crudo contaba como repetidas filas
# que no lo son, `calculado`.
.de_cuenta <- function(con, tabla, ...) {
  x <- suppressWarnings(suppressMessages(perfilar_dbi(con, tabla, ...)))
  x$resumen_tabla$meta$duplicados_exactos
}

.de_regla <- function(x, columna = "v") {
  as.character(x$regla_columnas$regla[x$regla_columnas$columna == columna])
}

test_that("un tipo que no se midio no se agrupa con su propio `=`", {
  citado <- c(postgresql = "\"v\"", mysql = "`v`", mariadb = "`v`", sqlserver = "\"v\"",
              duckdb = "v")
  for (motor in names(citado)) {
    x <- .expresion_duplicados_columna_dbi(motor, "v", citado[[motor]], "geometria", NA)
    info <- motor
    if (motor == "sqlserver") {
      expect_false(x$ok, info = info)
      expect_match(x$motivo, "geometria", info = info)
    } else {
      expect_identical(x$regla, "texto_del_motor", info = info)
      expect_match(x$expr, "TEXT|CHAR", info = info)
    }
    # Y uno medido, si.
    expect_identical(
      .expresion_duplicados_columna_dbi(motor, "v", citado[[motor]], "bigint", NA)$expr,
      citado[[motor]], info = info
    )
  }
  # Sin el tipo del motor, por la clase con que llega la columna.
  expect_true(.igualdad_identidad_dbi("mysql", NA, 1L))
  expect_true(.igualdad_identidad_dbi("sqlserver", "-5", 1))
  expect_false(.igualdad_identidad_dbi("postgresql", NA, structure("a", class = "pq_x")))
  expect_false(.igualdad_identidad_dbi("postgresql", "lupa_forma", 1L))
})

test_that("DuckDB y SQLite no juntan valores que guardan distintos", {
  .saltar_con_duckdb_viejo()
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(.duckdb_prueba(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t (k INTEGER, v INTERVAL)")
  DBI::dbExecute(con, paste(
    "INSERT INTO t VALUES (1, INTERVAL '1 month'), (1, INTERVAL '30 days'),",
    "(1, INTERVAL '720 hours'), (1, INTERVAL '30 days')"
  ))
  x <- .de_cuenta(con, "t")
  expect_equal(x$filas_duplicadas, 1)
  expect_identical(.de_regla(x), "texto_del_motor")
  expect_match(x$criterio, "por el texto con que el motor escribe el valor", fixed = TRUE)
  # Ni `medir_dbi()` los da por repetidos.
  m <- modelo(instanciar(especializar(
    metricas_nucleo()$AtributoDuplicado, "unico"
  ), "t", "v"))
  medido <- suppressWarnings(medir_dbi(m, con))
  expect_identical(nrow(medido), 0L)
  expect_match(attr(medido, "cobertura_metricas")$motivo, "INTERVAL", fixed = TRUE)
  skip_if_not_installed("RSQLite")
  lite <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(lite), add = TRUE)
  DBI::dbExecute(lite, "CREATE TABLE t (k INTEGER, v BLOB COLLATE NOCASE)")
  DBI::dbExecute(lite, "INSERT INTO t VALUES (1, 'a'), (1, 'A'), (1, x'61'), (1, 'a')")
  expect_equal(.de_cuenta(lite, "t")$filas_duplicadas, 1)
})

.de_probar_igualdad_pg <- function(puerto) {
  con <- .de_conectar_pg(puerto)
  e <- function(s) suppressMessages(DBI::dbExecute(con, s))
  limpiar <- function() {
    for (s in c(
      "DROP TABLE IF EXISTS lupa_de_ig", "DROP TYPE IF EXISTS lupa_de_forma CASCADE",
      "DROP TYPE IF EXISTS lupa_de_par CASCADE"
    )) try(e(s), silent = TRUE)
  }
  on.exit({ limpiar(); try(DBI::dbDisconnect(con), silent = TRUE) }, add = TRUE)
  limpiar()
  # Un tipo cuyo `=` compara una parte, como la geometria de PostGIS anterior a la 2.4.
  e("CREATE TYPE lupa_de_par AS (a numeric, b text)")
  e("CREATE TYPE lupa_de_forma AS (caja int, detalle text)")
  operadores <- c(eq = "=", lt = "<", le = "<=", gt = ">", ge = ">=")
  for (f in names(operadores)) {
    e(sprintf(paste(
      "CREATE FUNCTION lupa_de_%s(lupa_de_forma, lupa_de_forma) RETURNS boolean",
      "LANGUAGE sql IMMUTABLE AS 'SELECT ($1).caja %s ($2).caja'"
    ), f, operadores[[f]]))
    e(sprintf(paste(
      "CREATE OPERATOR %s (LEFTARG = lupa_de_forma, RIGHTARG = lupa_de_forma,",
      "PROCEDURE = lupa_de_%s)"
    ), operadores[[f]], f))
  }
  e(paste(
    "CREATE FUNCTION lupa_de_cmp(lupa_de_forma, lupa_de_forma) RETURNS integer LANGUAGE",
    "sql IMMUTABLE AS 'SELECT sign(($1).caja - ($2).caja)::int'"
  ))
  e(paste(
    "CREATE OPERATOR CLASS lupa_de_ops DEFAULT FOR TYPE lupa_de_forma USING btree AS",
    "OPERATOR 1 <, OPERATOR 2 <=, OPERATOR 3 =, OPERATOR 4 >=, OPERATOR 5 >,",
    "FUNCTION 1 lupa_de_cmp(lupa_de_forma, lupa_de_forma)"
  ))
  # Dos valores que el `=` junta y se escriben distinto, y el primero repetido.
  casos <- list(
    lupa_de_forma = c("ROW(1, 'x')::lupa_de_forma", "ROW(1, 'y')::lupa_de_forma"),
    interval = c("'1 month'", "'30 days'"), "numeric[]" = c("'{1.0}'", "'{1.00}'"),
    numrange = c("'[1.0,2]'", "'[1.00,2]'"),
    lupa_de_par = c("ROW(1.0, 'a')::lupa_de_par", "ROW(1.00, 'a')::lupa_de_par")
  )
  for (tipo in names(casos)) {
    e("DROP TABLE IF EXISTS lupa_de_ig")
    e(paste0("CREATE TABLE lupa_de_ig (k integer, v ", tipo, ")"))
    for (v in casos[[tipo]][c(1L, 2L, 1L)]) {
      e(paste0("INSERT INTO lupa_de_ig VALUES (1, ", v, ")"))
    }
    expect_equal(as.numeric(DBI::dbGetQuery(
      con, "SELECT COUNT(*) AS n FROM (SELECT v FROM lupa_de_ig GROUP BY v) z"
    )$n), 1, info = tipo)
    # El controlador nombra los tipos que existian al abrir la conexion.
    DBI::dbDisconnect(con)
    con <- .de_conectar_pg(puerto)
    for (muestra in c(100L, 2L)) {
      x <- .de_cuenta(con, "lupa_de_ig", muestra = muestra)
      expect_equal(x$filas_duplicadas, 1, info = paste(puerto, tipo, muestra))
      expect_equal(x$filas_en_grupos_duplicados, 2, info = paste(puerto, tipo))
      expect_identical(x$estado, "calculado", info = tipo)
      expect_identical(.de_regla(x), "texto_del_motor", info = tipo)
    }
  }
}

test_that("PostgreSQL no cuenta repetidas las filas que solo el `=` del tipo junta", {
  .de_probar_igualdad_pg(Sys.getenv("LUPA_PG_PORT", "55432"))
})

test_that("PostgreSQL 9.3 tampoco", {
  .de_probar_igualdad_pg(Sys.getenv("LUPA_PG93_PORT", "55493"))
})

test_that("SQL Server distingue los ceros finales de un binario y declara un sql_variant", {
  con <- .de_conectar_mssql()
  limpiar <- function() try(DBI::dbExecute(con, "DROP TABLE IF EXISTS lupa_de_ig"), silent = TRUE)
  on.exit({ limpiar(); try(DBI::dbDisconnect(con), silent = TRUE) }, add = TRUE)
  limpiar()
  DBI::dbExecute(con, "CREATE TABLE lupa_de_ig (k INT, v VARBINARY(5), t VARCHAR(5))")
  DBI::dbExecute(con, paste(
    "INSERT INTO lupa_de_ig VALUES (1, 0x01, 'a'), (1, 0x0100, 'a'), (1, 0x01, 'a'),",
    "(2, 0x01, 'a'), (2, 0x01, 'a ')"
  ))
  expect_equal(.de_cuenta(con, "lupa_de_ig")$filas_duplicadas, 1)
  limpiar()
  DBI::dbExecute(con, "CREATE TABLE lupa_de_ig (k INT, v SQL_VARIANT)")
  DBI::dbExecute(con, paste(
    "INSERT INTO lupa_de_ig VALUES (1, CAST(1 AS INT)), (1, CAST(1 AS DECIMAL(5, 2)))"
  ))
  x <- .de_cuenta(con, "lupa_de_ig")
  expect_true(is.na(x$filas_duplicadas))
  expect_identical(x$estado, "no_disponible")
  expect_match(x$motivo, "sql_variant", fixed = TRUE)
})

test_that("SQL Server agrupa por el ancho de la columna sin cortar ningun valor", {
  con <- .de_conectar_mssql()
  e <- function(s) DBI::dbExecute(con, s)
  limpiar <- function() for (s in c(
    "DROP VIEW IF EXISTS lupa_de_an_v", "DROP TABLE IF EXISTS lupa_de_an",
    "DROP TYPE IF EXISTS lupa_de_alias"
  )) try(e(s), silent = TRUE)
  on.exit({ limpiar(); try(DBI::dbDisconnect(con), silent = TRUE) }, add = TRUE)
  limpiar()
  e("CREATE TYPE lupa_de_alias FROM nvarchar(6)")
  # Dos valores del largo maximo que difieren en el ultimo byte, y el primero repetido.
  lleno <- function(n, fin, N = "N") paste0("REPLICATE(", N, "'x', ", n - 1, ") + ", fin)
  casos <- list(
    "varchar(10)" = lleno(10, c("'a'", "'b'"), ""),
    "char(10)" = lleno(10, c("'a'", "'b'"), ""),
    "nvarchar(10)" = lleno(10, c("NCHAR(26085)", "NCHAR(26341)")),
    "nchar(10)" = lleno(10, c("NCHAR(241)", "NCHAR(497)")),
    "varchar(8000)" = lleno(8000, c("'a'", "'b'"), ""),
    "varchar(7999)" = lleno(7999, c("'a'", "'b'"), ""),
    "nvarchar(4000)" = lleno(4000, c("NCHAR(26085)", "NCHAR(26341)")),
    "varchar(max)" = paste0("REPLICATE(CAST('x' AS varchar(max)), 9000) + ", c("'a'", "'b'")),
    "varchar(6) COLLATE Latin1_General_100_CI_AS_SC_UTF8" = lleno(
      4, c("NCHAR(26085)", "NCHAR(26086)")
    ),
    lupa_de_alias = lleno(6, c("NCHAR(26085)", "NCHAR(26341)")),
    sysname = lleno(128, c("NCHAR(26085)", "NCHAR(26341)")),
    "varbinary(6)" = c("0x010203040506", "0x010203040507"),
    "binary(6)" = c("0x010203040506", "0x010203040507")
  )
  for (tipo in names(casos)) {
    e("DROP TABLE IF EXISTS lupa_de_an")
    e(paste0("CREATE TABLE lupa_de_an (k INT, v ", tipo, ")"))
    for (v in casos[[tipo]][c(1L, 2L, 1L)]) {
      e(paste0("INSERT INTO lupa_de_an VALUES (1, ", v, ")"))
    }
    largo <- as.numeric(DBI::dbGetQuery(
      con, "SELECT MIN(DATALENGTH(v)) AS n, COUNT(DISTINCT HASHBYTES('MD5', CAST(v AS varbinary(max)))) AS d FROM lupa_de_an"
    ))
    expect_equal(largo[[2L]], 2, info = tipo)
    x <- .de_cuenta(con, "lupa_de_an", bloque_muestra = "solo_agregados")
    expect_equal(x$filas_duplicadas, 1, info = tipo)
    sin_tope <- grepl("max|8000|4000", tipo)
    if (!grepl("^binary", tipo)) {
      expect_identical(grepl("varbinary(max)", x$sql, fixed = TRUE), sin_tope, info = tipo)
    }
  }
  # El catalogo de una vista guarda el ancho de cuando se creo.
  e("DROP TABLE IF EXISTS lupa_de_an")
  e("CREATE TABLE lupa_de_an (k INT, v VARCHAR(3))")
  e("CREATE VIEW lupa_de_an_v AS SELECT k, v FROM lupa_de_an")
  e("ALTER TABLE lupa_de_an ALTER COLUMN v VARCHAR(10)")
  e("INSERT INTO lupa_de_an VALUES (1, 'abcdef'), (1, 'abcxyz'), (1, 'abcdef')")
  x <- .de_cuenta(con, "lupa_de_an_v", bloque_muestra = "solo_agregados")
  expect_equal(x$filas_duplicadas, 1)
})

test_that("una columna sin repetidos prueba que no hay filas repetidas", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  e <- function(s) DBI::dbExecute(con, s)
  n <- 30L
  # `c` repite al comparar sin el relleno; `x`, al contar como ausente lo declarado.
  DBI::dbWriteTable(con, "base", data.frame(id = 1:n, k = 1L))
  e("CREATE TABLE una (id INTEGER, k INTEGER)")
  e("INSERT INTO una SELECT id, k FROM base")
  e("CREATE TABLE nula (id INTEGER, k INTEGER)")
  e("INSERT INTO nula SELECT CASE WHEN id <= 2 THEN NULL ELSE id END, k FROM base")
  e("CREATE TABLE relleno (c CHAR(8), k INTEGER)")
  e("INSERT INTO relleno SELECT CASE id WHEN 2 THEN '1 ' ELSE CAST(id AS TEXT) END, k FROM base")
  cuenta <- function(tabla, ...) suppressWarnings(suppressMessages(
    perfilar_dbi(con, tabla, fecha = "2026-01-15", ...)
  ))$resumen_tabla$meta
  # En una tabla chica se manda la consulta.
  expect_identical(cuenta("una")$duplicados_exactos$fuente, "sql_groupby_canonico")
  testthat::local_mocked_bindings(
    .FILAS_DUPLICADOS_POR_COLUMNA_DBI = 1, .package = "lupa"
  )
  plan <- suppressMessages(plan_perfilado_dbi(con, "una"))
  m <- cuenta("una")
  x <- m$duplicados_exactos
  expect_identical(x$fuente, "columna_sin_repetidos")
  expect_equal(c(x$filas_duplicadas, x$filas_en_grupos_duplicados), c(0, 0))
  expect_identical(x$estado, "calculado")
  expect_match(x$motivo, "`id`", fixed = TRUE)
  # El plan la anuncia y la corrida explica por que falta.
  expect_equal(m$consultas$emitidas, attr(plan, "total") - 1)
  expect_gte(m$consultas$emitidas, attr(plan, "total_minimo"))
  expect_identical(m$consultas$conciliacion$estado, "conciliado")
  previo <- m$consultas$conciliacion$plan_previo
  expect_equal(previo$diferencia, -1)
  expect_true(any(grepl(
    "tantos valores distintos como filas", previo$detalle$motivo, fixed = TRUE
  )))
  # Donde no lo prueba, se consulta.
  expect_equal(cuenta("nula")$duplicados_exactos$filas_duplicadas, 1)
  expect_equal(cuenta("relleno")$duplicados_exactos$filas_duplicadas, 1)
  x <- cuenta("una", sentinelas_numericos = list(id = c(1, 2)))$duplicados_exactos
  expect_equal(x$filas_duplicadas, 1)
  expect_identical(x$fuente, "sql_groupby_canonico")
})

test_that("la columna sin repetidos exige dos cuentas exactas que coincidan", {
  plan <- list(modo = "consulta", expresiones = "id", crudas = "id",
               regla_columnas = data.frame(columna = "id", regla = "valor_nativo"))
  conteos <- function(validos = 1e6, total = 1e6, distintos = 1e6, guarda = 1e6,
                      comprobable = TRUE, misma = 2L) {
    list(id = list(
      validos = list(ok = TRUE, valor = validos, metadatos = list(n_total_consulta = total)),
      distintos = list(ok = TRUE, valor = distintos, sql = "x", consulta_id = 2L, metadatos = list(
        n_validos_guard = guarda, cota_comprobable = comprobable, consulta_id_guard = misma
      ))
    ))
  }
  campo <- function(..., n = 1e6, universo = "tabla_completa", estrategia = "COUNT(DISTINCT)",
                    p = plan) {
    .columna_sin_repetidos_dbi(p, "id", conteos(...), n, universo, estrategia)$campo
  }
  expect_identical(campo(), "id")
  # Un ausente, un repetido, o la tabla que cambio entre las dos cuentas.
  expect_null(campo(validos = 1e6 - 1))
  expect_null(campo(distintos = 1e6 - 1))
  expect_null(campo(guarda = 1e6 + 1, distintos = 1e6 + 1))
  expect_null(campo(total = 1e6 + 1))
  expect_null(campo(comprobable = FALSE))
  expect_null(campo(misma = 3L))
  expect_null(campo(estrategia = "APPROX_COUNT_DISTINCT"))
  expect_null(campo(universo = "muestra_motor"))
  expect_null(campo(n = 99999, validos = 99999, total = 99999, distintos = 99999, guarda = 99999))
  # Una comparacion mas gruesa en los duplicados que en los distintos.
  for (regla in c("char_sin_espacios_finales_binario", "texto_del_motor")) {
    otro <- plan
    otro$regla_columnas$regla <- regla
    expect_null(campo(p = otro), info = regla)
  }
  otro <- plan
  otro$expresiones <- "CASE WHEN id = 9 THEN NULL ELSE id END"
  expect_null(campo(p = otro))
})
