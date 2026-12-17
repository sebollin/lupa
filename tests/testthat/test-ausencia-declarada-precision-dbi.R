# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

# Una cifra de `perfil_muestra` puede ir en el resumen solo si R representa cada
# celda que cuenta (`.celdas_exactas_dbi()`), y un tope de precision decide sobre
# los valores que la columna mide: no los de filas donde su regla no se cumple,
# ni los declarados ausentes.

conexion_precision <- function(motor = "duckdb") {
  testthat::skip_if_not_installed(if (motor == "duckdb") "duckdb" else "RSQLite")
  if (motor == "duckdb") {
    DBI::dbConnect(.duckdb_prueba(), ":memory:")
  } else DBI::dbConnect(RSQLite::SQLite(), ":memory:")
}

perfil_precision <- function(con, tabla, ...) {
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, tabla, fecha = "2026-01-15", analizar_dependencias = FALSE, ...
  )))
}

cargar_precision <- function(con, tipos, filas) {
  DBI::dbExecute(con, "DROP TABLE IF EXISTS t")
  DBI::dbExecute(con, paste0("CREATE TABLE t (k VARCHAR, ", paste(
    names(tipos), tipos, collapse = ", "
  ), ")"))
  DBI::dbExecute(con, paste("INSERT INTO t VALUES", paste0(
    "(", vapply(filas, paste, "", collapse = ", "), ")", collapse = ", "
  )))
}

test_that("R representa una celda segun su valor y el tipo del motor", {
  con <- conexion_precision()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  exactas <- function(x, tipo) .celdas_exactas_dbi(x, tipo, con)
  expect_identical(
    exactas(c(9999999999999.99, 99999999999999.99, NA), "DECIMAL(38,2)"),
    c(TRUE, FALSE, TRUE)
  )
  # Sin la escala, o sin el tipo, el doble no dice de que valor viene.
  expect_identical(exactas(c(1.5, 2^53, NA), "NUMERIC"), c(NA, FALSE, TRUE))
  expect_identical(exactas(1.5, NA_character_), NA)
  expect_identical(exactas(c(2^53 - 1, 2^53), "BIGINT"), c(TRUE, FALSE))
  expect_true(all(exactas(c(0.1, 1e300, Inf), "DOUBLE")))
  expect_identical(exactas(c(9e10, 1e11), "MONEY"), c(TRUE, FALSE))
  expect_true(exactas("99999999999999998.25", "DECIMAL(38,2)"))
  instantes <- as.POSIXct(c("1697-02-20", "1970-01-02", "2262-04-11",
                            "9999-12-31"), tz = "UTC")
  expect_identical(exactas(instantes, "TIMESTAMP"), c(FALSE, TRUE, FALSE, FALSE))
  expect_false(any(exactas(instantes, "TIMESTAMP_NS")))
  expect_true(all(exactas(instantes, "TIMESTAMP_S")))
})

test_that("el resumen con ausencia declarada es el del motor en todos los tipos", {
  .saltar_con_duckdb_viejo()
  skip_on_cran()
  con <- conexion_precision()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  instante <- function(dia) paste0("'", dia, " 10:00:00.00000", 1:3, "'")
  columnas <- list(
    d15 = list("DECIMAL(15,2)", c("1.25", "1.50", "1.75")),
    d16 = list("DECIMAL(16,2)",
               c("99999999999999.97", "99999999999999.98", "99999999999999.99")),
    d17 = list("DECIMAL(17,2)",
               c("500000000000000.60", "500000000000000.62", "500000000000000.64")),
    d38 = list("DECIMAL(38,2)", c("99999999999999998.25", "99999999999999998.50",
                                  "99999999999999998.75")),
    e38 = list("DECIMAL(38,0)", paste0("1234567890123456789012", 1:3)),
    b53 = list("BIGINT", c("9007199254740990", "9007199254740991",
                           "9007199254740992")),
    b54 = list("BIGINT", c("9007199254740992", "9007199254740993",
                           "9007199254740994")),
    i1697 = list("TIMESTAMP", instante("1697-02-20")),
    i1970 = list("TIMESTAMP", instante("1970-01-02")),
    i2262 = list("TIMESTAMP", instante("2262-04-11")),
    i9999 = list("TIMESTAMP", instante("9999-12-31")),
    ns = list("TIMESTAMP_NS", paste0("'2024-01-01 10:00:00.00000000", 1:3, "'")),
    doble = list("DOUBLE", c("0.1", "0.3", "0.30000000000000004")),
    texto = list("VARCHAR", c("'a'", "'b'", "'9007199254740993'"))
  )
  nombres <- names(columnas)
  fila <- function(k, i) c(paste0("'", k, "'"), vapply(
    columnas, function(x) x[[2]][[i]], ""
  ))
  regla <- stats::setNames(rep(list(~ k == "ok"), length(nombres)), nombres)
  cuentas <- c("n_validos", "n_distintos", "frecuencia_moda")
  todas <- c(cuentas, "tasa_distintos", "moda", "minimo", "maximo", "media",
             "mediana", "desvio", "n_ceros", "n_negativos", "n_aplicables",
             "n_faltantes")
  leer <- function(...) {
    p <- perfil_precision(con, "t", aplicabilidad = regla, ...)$resumen_tabla
    i <- match(nombres, p$columnas$columna)
    sql <- p$sql[p$sql$columna %in% nombres, ]
    rownames(sql) <- NULL
    list(columnas = p$columnas[i, todas], sql = sql,
         estados = sql[c("columna", "metrica", "estado", "motivo", "metodo")],
         duplicados = p$meta$duplicados_exactos)
  }
  # ` s/D ` es una forma que el SQL no reconoce: la muestra no confirma la regla.
  for (escrita in c("S/D", " s/D ")) {
    cargar_precision(con, vapply(columnas, `[[`, "", 1L), list(
      fila("ok", 1), fila("ok", 2), fila("ok", 3), fila("ok", 2),
      fila("s/d", 1), fila(escrita, 1), fila("no", 3)
    ))
    motor <- vapply(nombres, function(x) as.numeric(DBI::dbGetQuery(con, paste0(
      "SELECT SUM(n), COUNT(*), MAX(n) FROM (SELECT COUNT(*) AS n FROM t ",
      "WHERE k = 'ok' GROUP BY ", x, ")"
    ))), numeric(3))
    vias <- list(list(), list(metricas = c("distintos", "moda", "desvio")))
    for (via in vias[seq_len(if (escrita == "S/D") 2 else 1)]) {
      directo <- do.call(leer, via)
      declarado <- do.call(leer, c(list(cadenas_ausencia = list(k = "s/d")), via))
      # Con `metricas` no se piden los validos.
      for (j in if (length(via)) 2:3 else 1:3) {
        info <- paste(escrita, length(via), cuentas[[j]])
        x <- as.numeric(directo$columnas[[cuentas[[j]]]])
        expect_equal(x, unname(motor[j, ]), info = info)
        x <- as.numeric(declarado$columnas[[cuentas[[j]]]])
        expect_true(all(is.na(x) | x == motor[j, ]), info = info)
      }
      # Las filas `s/d` y la de la otra forma son la misma.
      expect_equal(as.numeric(declarado$duplicados$filas_duplicadas), 2)
      if (escrita == "S/D") {
        expect_identical(declarado$columnas, directo$columnas)
        expect_identical(declarado$estados, directo$estados)
        next
      }
      x <- declarado$columnas
      # Donde R no representa las celdas no hay cifra, y se dice. Las de un instante
      # las escribe el motor, tambien con nanosegundos.
      sin_cifra <- nombres[is.na(x$n_distintos)]
      expect_setequal(sin_cifra, c("d16", "d17", "d38"))
      motivos <- declarado$sql[declarado$sql$columna %in% sin_cifra &
                                 declarado$sql$metrica == "n_distintos", ]
      expect_identical(unique(motivos$estado), "no_disponible")
      expect_true(all(grepl("no distingue", motivos$motivo)))
      for (campo in todas) {
        a <- x[[campo]]
        b <- directo$columnas[[campo]]
        if (is.character(a)) expect_identical(a[!is.na(a)], b[!is.na(a)]) else
          expect_equal(a[!is.na(a) & !is.na(b)], b[!is.na(a) & !is.na(b)],
                       info = campo)
      }
    }
  }
})

test_that("un tope de precision no mira valores que la columna no mide", {
  con <- conexion_precision()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  magnitudes <- c("minimo", "maximo", "media", "mediana", "desvio")
  tipos <- c(x = "DECIMAL(38,2)", y = "DECIMAL(18,2)", z = "BIGINT",
             w = "VARCHAR")
  chicos <- list(c("1", "1", "1", "'1'"), c("2", "2", "2", "'2'"),
                 c("3", "3", "3", "'3'"))
  grandes <- c("123456789012345678901.25", "20000000", "9007199254740993",
               "'9007199254740993'")
  leer <- function(...) {
    p <- perfil_precision(con, "t", aplicabilidad = stats::setNames(
      rep(list(~ k == "ok"), 4), names(tipos)
    ), ...)
    lapply(list(p$resumen_tabla$columnas, p$perfil_muestra$columnas), function(x) {
      x <- x[match(names(tipos), x$columna), magnitudes]
      rownames(x) <- names(tipos)
      x
    })
  }
  vias <- list(list(), list(universo = "muestra_motor", muestra_motor = 1000,
                            bloque_muestra = "con_muestra"))
  for (donde in c("s/d", "S/D", "no", "ok")) {
    cargar_precision(con, tipos, c(
      lapply(chicos, function(v) c("'ok'", v)),
      list(c(paste0("'", donde, "'"), grandes))
    ))
    for (via in vias) for (declaracion in list(
      list(), list(cadenas_ausencia = list(k = "s/d"))
    )) {
      partes <- do.call(leer, c(via, declaracion))
      for (parte in seq_along(partes)) {
        info <- paste(donde, length(via), length(declaracion), parte)
        x <- partes[[parte]]
        if (donde != "ok") {
          # La via por omision no da magnitudes del texto en el resumen.
          filas <- if (length(via) || parte == 2) 1:4 else 1:3
          for (i in filas) {
            expect_equal(as.numeric(x[i, ]), c(1, 3, 2, 2, 1),
                         info = paste(info, names(tipos)[i]))
          }
        } else {
          expect_true(all(is.na(x[c("x", "z", "w"), c("minimo", "maximo")])),
                      info = info)
          # El doble alcanza para el desvio de `y`: ya no es chico.
          expect_equal(x["y", "maximo"], 2e7, info = info)
        }
      }
    }
  }
  # Un desvio chico frente a la magnitud, con el valor grande adentro, sigue
  # retenido en la muestra, y el resumen publica el del motor.
  cargar_precision(con, c(x = "DECIMAL(18,2)"), list(
    c("'ok'", "500000000000000.25"), c("'ok'", "500000000000003.50"),
    c("'ok'", "500000000000006.75"), c("'s/d'", "1.25")
  ))
  p <- perfil_precision(con, "t", aplicabilidad = list(x = ~ k == "ok"),
                        cadenas_ausencia = list(k = "s/d"))
  expect_true(is.na(p$perfil_muestra$columnas$desvio[2]))
  expect_equal(p$resumen_tabla$columnas$desvio[2], 3.25)
})

test_that("el desvio de valores que el doble junta no es cero", {
  con <- conexion_precision()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  cargar_precision(con, c(x = "DECIMAL(38,2)"), list(
    c("'a'", "500000000000000.60"), c("'b'", "500000000000000.62"),
    c("'c'", "500000000000000.64")
  ))
  p <- perfil_precision(con, "t")
  expect_equal(p$resumen_tabla$columnas$desvio[2], 0.02)
  expect_true(is.na(p$perfil_muestra$columnas$desvio[2]))
  # Con valores iguales es cero, y sin la escala no hay de que dudar.
  tapadas <- function(x, tipo) {
    .columnas_desvio_decimal_doble_dbi(
      data.frame(x = x), "x", tipo, data.frame(columna = "x", desvio = 0), con
    )
  }
  expect_identical(tapadas(c(7, 7, 7), "NUMERIC"), character())
  expect_identical(tapadas(c(7, 7, 7), "DECIMAL(38,2)"), character())
  expect_identical(tapadas(rep(500000000000000.6, 3), "DECIMAL(38,2)"), "x")
})

test_that("un entero ancho de una columna mezclada de SQLite tapa solo lo que entra", {
  con <- conexion_precision("sqlite")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  leer <- function(k, ...) {
    DBI::dbExecute(con, "DROP TABLE IF EXISTS t")
    DBI::dbExecute(con, "CREATE TABLE t (k TEXT, x)")
    DBI::dbExecute(con, paste0(
      "INSERT INTO t VALUES ('ok', 1), ('ok', 2.5), ('ok', 4), ('", k,
      "', 9007199254740993)"
    ))
    p <- perfil_precision(con, "t", aplicabilidad = list(x = ~ k == "ok"), ...)
    cobertura <- p$resumen_tabla$cobertura
    list(x = as.numeric(p$perfil_muestra$columnas[2, c(
      "minimo", "maximo", "mediana"
    )]), motivo = paste(cobertura$motivo[grepl("2^53", cobertura$motivo,
                                              fixed = TRUE)], collapse = " "))
  }
  for (k in c("no", "s/d")) {
    p <- leer(k, cadenas_ausencia = list(k = "s/d"))
    expect_equal(p$x, c(1, 4, 2.5), info = k)
    expect_match(p$motivo, "ninguno est", fixed = TRUE)
  }
  p <- leer("ok")
  expect_true(all(is.na(p$x)))
  expect_match(p$motivo, "no se publican como", fixed = TRUE)
  # La lectura en doble lo iguala al centinela, que es otro numero.
  expect_true(all(is.na(leer(
    "ok", sentinelas_numericos = list(x = 9007199254740992)
  )$x)))
})

test_that("las filas con decimales que el doble junta las cuenta el motor", {
  con <- conexion_precision()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  filas <- function(valores) lapply(valores, function(v) c("'s/d'", v))
  leer <- function(...) {
    p <- perfil_precision(con, "t", cadenas_ausencia = "s/d", ...)
    c(p$resumen_tabla$meta$duplicados_exactos, list(
      conciliacion = p$resumen_tabla$meta$consultas$conciliacion$estado
    ))
  }
  cargar_precision(con, c(x = "DECIMAL(38,2)"), filas(c(
    "99999999999999998.25", "99999999999999998.50", "99999999999999998.75",
    "99999999999999998.75"
  )))
  x <- leer()
  expect_equal(as.numeric(x$filas_duplicadas), 1)
  expect_identical(x$fuente, "sql_groupby_canonico")
  expect_identical(x$conciliacion, "conciliado")
  # Con valores que el doble representa, tambien.
  cargar_precision(con, c(x = "DECIMAL(38,2)"), filas(c("1.25", "1.50", "1.50")))
  x <- leer()
  expect_equal(as.numeric(x$filas_duplicadas), 1)
  expect_identical(x$fuente, "sql_groupby_canonico")
  expect_identical(x$conciliacion, "conciliado")
})

test_that("un decimal ancho que la muestra no mide no tapa sus cifras", {
  con <- conexion_precision()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # El resumen no traduce esta regla: toma las cifras de la muestra, que la aplica.
  leer <- function(k, ...) {
    cargar_precision(con, c(x = "DECIMAL(38,2)"), list(
      c("'ok'", "1.25"), c("'ok'", "2.50"), c("'ok'", "3.75"),
      c(paste0("'", k, "'"), "123456789012345678901.25")
    ))
    p <- perfil_precision(con, "t", aplicabilidad = list(
      x = ~ nchar(k) == 2 & substr(k, 1, 1) == "o"
    ), ...)
    lapply(list(p$resumen_tabla$columnas, p$perfil_muestra$columnas), function(x) {
      as.numeric(x[2, c("minimo", "maximo", "media", "mediana", "desvio")])
    })
  }
  x <- leer("no")
  # El ancho esta en una fila donde la regla no se cumple.
  expect_equal(x[[1]], c(1.25, 3.75, 2.5, 2.5, 1.25))
  expect_equal(x[[2]], c(1.25, 3.75, 2.5, 2.5, 1.25))
  x <- leer("ok")
  expect_true(all(is.na(x[[1]])))
  expect_true(all(is.na(x[[2]])))
})

test_that("un centinela ancho declarado para la columna retiene como el de la tabla", {
  con <- conexion_precision()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # El doble lee 9007199254740993 igual que el centinela, que es otro numero.
  cargar_precision(con, c(x = "DECIMAL(38,2)"), list(
    c("'ok'", "1"), c("'ok'", "2"), c("'ok'", "9007199254740993.00"),
    c("'no'", "99999999999999999.00")
  ))
  for (centinela in list(9007199254740992, list(x = 9007199254740992))) {
    p <- perfil_precision(
      con, "t", sentinelas_numericos = centinela,
      aplicabilidad = list(x = ~ substr(k, 1, 2) == "ok")
    )
    x <- p$perfil_muestra$columnas[2, c("minimo", "maximo", "media", "mediana")]
    expect_true(all(is.na(x)), info = class(centinela))
  }
})

test_that("la muestra del motor cuenta aparte las celdas que el doble junta", {
  .saltar_con_duckdb_viejo()
  con <- conexion_precision()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  leer <- function(tipo, valores, ...) {
    cargar_precision(con, c(x = tipo), lapply(
      c(valores, valores[1]), function(v) c("'ok'", v)
    ))
    p <- perfil_precision(
      con, "t", universo = "muestra_motor", muestra_motor = 1000,
      bloque_muestra = "con_muestra", ...
    )$resumen_tabla
    s <- p$sql[p$sql$columna == "x", ]
    list(x = as.numeric(p$columnas[2, c(
      "n_distintos", "tasa_distintos", "frecuencia_moda", "desvio"
    )]), motivo = s$motivo[s$metrica == "n_distintos"])
  }
  for (argumentos in list(list(), list(
    cadenas_ausencia = list(k = "s/d"), aplicabilidad = list(x = ~ k == "ok")
  ))) {
    contar <- function(...) do.call(leer, c(list(...), argumentos))
    # Los decimales y los instantes lejanos traen la escritura del motor.
    x <- contar("DECIMAL(38,2)", c("99999999999999998.25", "99999999999999998.50",
                                   "99999999999999998.75"))$x
    expect_equal(x[1:3], c(3, 0.75, 2))
    x <- contar("DECIMAL(18,2)", c("5000000000000000.25", "5000000000000000.50",
                                   "5000000000000000.75"))$x
    expect_equal(x[1:3], c(3, 0.75, 2))
    x <- contar("TIMESTAMP", paste0("'9999-12-30 10:00:00.00000", 1:3, "'"))$x
    expect_equal(x[1:3], c(3, 0.75, 2))
    expect_true(is.na(x[4]))
    # Los nanosegundos no llegan a R en el instante, y si en lo que escribe el motor.
    x <- contar("TIMESTAMP_NS", paste0("'2024-01-01 10:00:00.00000000", 1:3, "'"))$x
    expect_equal(x[1:3], c(3, 0.75, 2))
    expect_true(is.na(x[4]))
    # Lo que el doble representa sigue igual.
    expect_equal(contar("DECIMAL(10,2)", c("1.25", "1.50", "1.75"))$x,
                 c(3, 0.75, 2, stats::sd(c(1.25, 1.5, 1.75, 1.25))))
  }
})

test_that("los duplicados con ausencia declarada los cuenta el motor en todos los tipos", {
  con <- conexion_precision()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  casos <- list(
    REAL = c("1000000.1", "1000000.2", "1"),
    DOUBLE = c("0.1", "0.10000000000000002", "1"),
    "DECIMAL(38,2)" = c("99999999999999998.25", "99999999999999998.50", "1"),
    BIGINT = c("9007199254740992", "9007199254740993", "1"),
    HUGEINT = c("170141183460469231731687303715884105726",
                "170141183460469231731687303715884105727", "1"),
    TIME = c("'12:00:00.000001'", "'12:00:00.000002'", "'13:00:00'"),
    TIMESTAMP = c("'9999-12-31 10:00:00.000001'", "'9999-12-31 10:00:00.000002'",
                  "'2024-01-02'"),
    TIMESTAMP_NS = c("'2024-01-01 10:00:00.000000001'",
                     "'2024-01-01 10:00:00.000000002'", "'2024-01-02'"),
    "TIMESTAMP WITH TIME ZONE" = c(
      "'9999-12-30 10:00:00.000001+00'", "'9999-12-30 10:00:00.000002+00'",
      "'2024-01-02 00:00:00+00'"
    ),
    BOOLEAN = c("true", "false", "true"),
    UUID = c("'a0eebc99-9c0b-4ef8-bb6d-6bb9bd380a11'",
             "'a0eebc99-9c0b-4ef8-bb6d-6bb9bd380a12'",
             "'b0eebc99-9c0b-4ef8-bb6d-6bb9bd380a11'"),
    BLOB = c("'\\x00\\x01'::BLOB", "'\\x00\\x02'::BLOB", "'\\x01'::BLOB"),
    VARCHAR = c("'a'", "'a '", "'b'")
  )
  .esperar_duplicados_de_vecinos(con, "vecinos", casos)
  sqlite <- conexion_precision("sqlite")
  on.exit(DBI::dbDisconnect(sqlite), add = TRUE)
  .esperar_duplicados_de_vecinos(sqlite, "vecinos", list(
    REAL = casos$DOUBLE, INTEGER = casos$BIGINT, TEXT = casos$VARCHAR
  ))
  # Una columna sin afinidad no se agrupa como la lee `perfilar()`: ultimo
  # recurso, y RSQLite entrega lo que guarda la celda.
  .esperar_duplicados_de_vecinos(sqlite, "vecinos", list(
    BLOB = c("X'0001'", "X'0002'", "X'01'")
  ), fuente = "perfil_muestra")
})

test_that("la muestra cuenta duplicados solo con un controlador comprobado", {
  .saltar_con_duckdb_viejo()
  con <- conexion_precision()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  otra <- structure(list(), class = "MariaDBConnection")
  expect_true(.controlador_fiel_dbi(con, "DECIMAL(38,2)"))
  expect_false(.controlador_fiel_dbi(con, "INTERVAL"))
  expect_false(.controlador_fiel_dbi(con, "STRUCT(a INTEGER)"))
  expect_false(.controlador_fiel_dbi(con, NA_character_))
  expect_false(.controlador_fiel_dbi(otra, "INTEGER"))
  sqlite <- conexion_precision("sqlite")
  on.exit(DBI::dbDisconnect(sqlite), add = TRUE)
  expect_true(.controlador_fiel_dbi(sqlite, NA_character_, 1.5))
  expect_false(.controlador_fiel_dbi(sqlite, "DATETIME", Sys.time()))
  # Los tipos de DuckDB de la lista llegan distintos a R, con los vecinos que el
  # predicado de las celdas deja pasar.
  vecinos <- list(
    REAL = c("1000000.1", "1000000.2"), DOUBLE = c("0.1", "0.10000000000000002"),
    "DECIMAL(15,2)" = c("9999999999999.98", "9999999999999.99"),
    BIGINT = c("9007199254740990", "9007199254740991"),
    TIME = c("'12:00:00.000001'", "'12:00:00.000002'"),
    TIMESTAMP = c("'2024-01-01 10:00:00.000001'", "'2024-01-01 10:00:00.000002'"),
    DATE = c("'9999-12-30'", "'9999-12-31'"), BOOLEAN = c("true", "false"),
    UUID = c("'a0eebc99-9c0b-4ef8-bb6d-6bb9bd380a11'",
             "'a0eebc99-9c0b-4ef8-bb6d-6bb9bd380a12'"),
    VARCHAR = c("'a'", "'a '")
  )
  for (tipo in names(vecinos)) {
    x <- DBI::dbGetQuery(con, paste0(
      "SELECT CAST(v AS ", tipo, ") AS x FROM (VALUES (", paste(
        vecinos[[tipo]], collapse = "), ("
      ), ")) AS t(v)"
    ))$x
    expect_true(.controlador_fiel_dbi(con, tipo), info = tipo)
    expect_equal(length(unique(x)), 2L, info = tipo)
  }
})

test_that("un intervalo largo no pierde sus distintos en la muestra del motor", {
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(.duckdb_prueba(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  distintos <- function(dias) {
    DBI::dbWriteTable(con, "t", data.frame(
      v = as.difftime(dias, units = "days")
    ), overwrite = TRUE)
    p <- suppressWarnings(suppressMessages(perfilar_dbi(
      con, "t", universo = "muestra_motor", muestra_motor = 5000L
    )))
    sql <- p$resumen_tabla$sql
    list(
      n = as.numeric(p$resumen_tabla$columnas$n_distintos),
      estado = sql$estado[sql$metrica == "n_distintos"],
      motor = as.numeric(DBI::dbGetQuery(
        con, "SELECT count(DISTINCT v) AS n FROM t"
      )$n)
    )
  }
  # Treinta y ocho anos caben en un doble al microsegundo.
  r <- distintos(c(-9999, 1:100, 13999.5))
  expect_equal(r$n, r$motor)
  expect_equal(r$n, 102)
  # Mas de quinientos, ya no.
  expect_identical(distintos(c(200000, 1:100))$estado, "no_disponible")
})
