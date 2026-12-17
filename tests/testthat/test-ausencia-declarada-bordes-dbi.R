# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

# La ausencia declarada sobre celdas que el motor guarda y R o SQL leen de otro
# modo: bytes invalidos, texto dentro de una columna numerica de SQLite, enteros
# que no entran en un doble, datos personales.

perfil_bordes <- function(con, tabla, ...) {
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, tabla, fecha = "2026-01-15", analizar_dependencias = FALSE, ...
  )))
}

vias_bordes <- list(
  omision = list(), parte = list(muestra = 4),
  agregados = list(bloque_muestra = "solo_agregados"),
  bloques = list(bloque_filas = 5),
  muestra_motor = list(
    universo = "muestra_motor", muestra_motor = 1000, bloque_muestra = "con_muestra"
  )
)

test_that("ningun byte de la tabla aborta la corrida con ausencia declarada", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  raros <- paste0("CAST(X'", c("FFFE", "393939FF", "20FF20", "F1"), "' AS TEXT)")
  celdas <- c("'a'", raros, "'999'", "'S/D'", "0", "NULL", "'a'")
  for (tipo in c("TEXT", "INTEGER", "REAL")) {
    DBI::dbExecute(con, "DROP TABLE IF EXISTS t")
    DBI::dbExecute(con, paste0("CREATE TABLE t (v ", tipo, ", y REAL)"))
    for (i in seq_along(celdas)) DBI::dbExecute(con, paste0(
      "INSERT INTO t VALUES (", celdas[[i]], ", ", i, ")"
    ))
    for (declaracion in list(
      list(sentinelas_numericos = 999), list(sentinelas_numericos = 0),
      list(cadenas_ausencia = "s/d", sentinelas_numericos = 999)
    )) {
      for (via in names(vias_bordes)) for (regla in list(
        list(), list(aplicabilidad = list(y = ~ !is.na(v)))
      )) {
        info <- paste(tipo, names(declaracion)[1], declaracion[[1]], via, length(regla))
        p <- tryCatch(do.call(perfil_bordes, c(
          list(con, "t"), declaracion, vias_bordes[[via]], regla
        )), error = function(e) conditionMessage(e))
        expect_s3_class(p, "perfil_dbi")
        if (is.character(p)) fail(paste(info, p))
      }
    }
  }
})

test_that("un texto de una columna numerica de SQLite no es un centinela por su comienzo", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # SQLite lee 'hola' como 0 y '999 kg' como 999.
  celdas <- c("1", "2", "'hola'", "'999 kg'", "'999-A'", "0", "999", "999.0", "NULL")
  guardado <- c("1", "2", "hola", "999 kg", "999-A", "0", "999", "999", NA)
  y <- c(10, 20, 30, 40, 50, 9999, 60, 70, 80)
  for (tipo in c("INTEGER", "REAL", "NUMERIC")) {
    DBI::dbExecute(con, "DROP TABLE IF EXISTS t")
    DBI::dbExecute(con, paste0("CREATE TABLE t (v ", tipo, ", y REAL)"))
    for (i in seq_along(celdas)) DBI::dbExecute(con, paste0(
      "INSERT INTO t VALUES (", celdas[[i]], ", ", y[[i]], ")"
    ))
    for (centinela in c(0, 999)) {
      declaracion <- list(
        sentinelas_numericos = list(v = centinela),
        aplicabilidad = list(y = ~ !is.na(v))
      )
      memoria <- suppressWarnings(do.call(perfilar, c(
        list(data.frame(v = guardado, y = y), fecha = "2026-01-15",
             analizar_dependencias = FALSE), declaracion
      )))$columnas
      for (via in names(vias_bordes)) {
        x <- do.call(perfil_bordes, c(
          list(con, "t"), declaracion, vias_bordes[[via]]
        ))$resumen_tabla$columnas
        # Sin muestra no hay con que comprobar la regla: no se publica.
        if (identical(via, "agregados") && is.na(x$media[2])) next
        for (campo in c("n_aplicables", "media", "maximo")) {
          expect_equal(as.numeric(x[[campo]][2]), as.numeric(memoria[[campo]][2]),
                       info = paste(tipo, centinela, via, campo))
        }
      }
    }
  }
})

test_that("lo que el motor no midio por filas que no aplican sale de la muestra", {
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t (k VARCHAR, n BIGINT, dni VARCHAR)")
  DBI::dbExecute(con, paste(
    "INSERT INTO t VALUES ('ok', 100, '45678901'), ('ok', 150, '45678902'),",
    "('ok', 200, '45678903'), ('s/d', 9007199254740993, '45678904'),",
    "('no', 9007199254740995, '45678905')"
  ))
  perfil <- function(...) perfil_bordes(
    con, "t", cadenas_ausencia = "s/d",
    aplicabilidad = list(n = ~ k == "ok", dni = ~ k == "ok"), ...
  )
  estado <- function(p, columna, metrica) {
    s <- p$resumen_tabla$sql
    unique(s$estado[s$columna == columna & s$metrica == metrica])
  }
  p <- perfil()
  x <- p$resumen_tabla$columnas[2, ]
  expect_equal(as.numeric(x[c("minimo", "maximo", "media", "mediana", "desvio")]),
               c(100, 200, 150, 150, 50))
  expect_identical(estado(p, "n", "media"), "calculado")
  # Sin valores pedidos, los extremos siguen omitidos.
  p <- perfil(incluir_valores = FALSE)
  expect_true(is.na(p$resumen_tabla$columnas$minimo[2]))
  expect_identical(estado(p, "n", "minimo"), "omitido_por_privacidad")
  # El resumen no publica el desvio de una fecha, aunque la muestra lo tenga.
  fechas <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(fechas), add = TRUE)
  DBI::dbExecute(fechas, "CREATE TABLE t (k TEXT, d DATE)")
  DBI::dbExecute(fechas, paste(
    "INSERT INTO t VALUES ('s/d', '2020-01-01'), ('a', '2024-01-01'),",
    "('a', '2024-02-01'), ('b', '2024-03-01')"
  ))
  x <- perfil_bordes(fechas, "t", cadenas_ausencia = list(k = "s/d"),
                     aplicabilidad = list(d = ~ !is.na(k)))
  expect_equal(as.numeric(x$resumen_tabla$columnas$n_aplicables[2]), 3)
  expect_true(is.na(x$resumen_tabla$columnas$desvio[2]))
  # Una columna protegida no dice que ningun valor se repite; sin proteccion, si.
  expect_identical(estado(perfil(proteger_datos_personales = TRUE), "dni", "moda"),
                   "omitido_por_privacidad")
  expect_identical(estado(perfil(), "dni", "moda"), "no_aplica")
})

test_that("una fecha que MariaDB puede entregar como texto no se decide en el SQL", {
  # Con una fecha cero o incompleta la muestra lee la columna como texto, y una
  # cadena declarada con forma de fecha saca celdas que el SQL veria como valor.
  campos <- c("f", "h", "k")
  prototipo <- data.frame(
    f = as.Date(character()), h = as.POSIXct(character(), tz = "UTC"),
    k = character()
  )
  decidir <- function(clase, cadenas) {
    .envolturas_ausencia_declarada_columnas_dbi(
      structure(list(), class = clase), campos, campos,
      .lectura_ausencia_dbi(prototipo, campos, NULL, NULL),
      c("DATE", "DATETIME", "VARCHAR(20)"), NULL, NULL, cadenas
    )
  }
  for (cadenas in list(c("s/d", "2024-05-00"), "0000-00-00 00:00:00")) {
    x <- decidir("MariaDBConnection", cadenas)
    expect_identical(names(x$motivos), c("f", "h", "k"))
    expect_match(x$motivos$f, "fechas cero o incompletas")
    expect_identical(x$texto, "k")
  }
  # Sin forma de fecha, o donde una fecha nunca llega como texto, no hay nada que
  # decidir.
  expect_identical(names(decidir("MariaDBConnection", "s/d")$motivos), "k")
  expect_identical(names(decidir("duckdb_connection", "2024-05-00")$motivos), "k")
  expect_identical(
    names(decidir("MariaDBConnection", list(k = "2024-05-00"))$motivos), "k"
  )
})

test_that("una regla que lee un texto con cadenas declaradas se comprueba al leerlo", {
  # Con la muestra parcial la regla entra en el SQL por las escrituras corrientes
  # de cada cadena, y los valores distintos dicen si alcanzaban.
  set.seed(3)
  n <- 60
  motores <- c(sqlite = "RSQLite", duckdb = "duckdb")
  for (motor in names(motores)) {
    if (!requireNamespace(motores[[motor]], quietly = TRUE)) next
    con <- if (identical(motor, "duckdb")) {
      DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), ":memory:")
    } else DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    for (caso in list(
      list(textos = c("S", "N"), publica = TRUE),
      list(textos = c("S", "N", "N/A", "n/a", " Missing ", "missing", NA),
           publica = TRUE),
      # Ninguna escritura corriente es `mIsSinG`: no se publica nada.
      list(textos = c("S", "N", "mIsSinG"), publica = FALSE)
    )) {
      datos <- data.frame(
        s = rep(caso$textos, length.out = n), v = sample(1:50, n, TRUE) + 0.5
      )
      DBI::dbWriteTable(con, "t", datos, overwrite = TRUE)
      for (regla in list(list(v = ~ s == "S"), list(v = ~ !is.na(s)))) {
        argumentos <- list(
          aplicabilidad = regla, cadenas_ausencia = c("N/A", "MISSING"),
          fecha = "2026-01-15", analizar_dependencias = FALSE
        )
        memoria <- suppressWarnings(
          do.call(perfilar, c(list(datos), argumentos))
        )$columnas
        p <- suppressWarnings(suppressMessages(
          do.call(perfilar_dbi, c(list(con, "t", muestra = 10), argumentos))
        ))
        x <- p$resumen_tabla$columnas
        campos <- c("n_aplicables", "n_no_aplica", "n_aplicabilidad_indeterminada",
                    "media", "mediana", "maximo", "n_distintos")
        esperado <- as.numeric(memoria[2, campos])
        if (!caso$publica) esperado[] <- NA
        expect_equal(as.numeric(x[2, campos]), esperado,
                     info = paste(motor, length(caso$textos), deparse(regla$v)))
        expect_identical(
          p$resumen_tabla$meta$consultas$conciliacion$estado, "conciliado"
        )
      }
    }
    DBI::dbDisconnect(con)
  }
})

test_that("una regla que la lectura no confirma no deja conclusiones", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # El SQL no reconoce `999.0` ni `nA`: con su lectura ninguna fila cumple la
  # regla, y decia que las columnas no tienen valores. Cumplen tres.
  datos <- data.frame(
    n = c("999.0", "999.0", "1", "2", "999.0"), g = c("nA", "nA", "b", "c", "nA"),
    v = c(5, 5, 7, 8, 6), w = c("x", "x", "y", "z", "x")
  )
  vacias <- transform(datos, n = replace(n, n == "999.0", NA),
                      g = replace(g, g == "nA", NA))
  DBI::dbWriteTable(con, "t", datos)
  DBI::dbWriteTable(con, "vacias", vacias)
  declaracion <- list(cadenas_ausencia = list(g = "na"),
                      sentinelas_numericos = list(n = 999))
  leer <- function(p) {
    s <- p$resumen_tabla$sql
    s <- s[s$columna %in% c("v", "w"), ]
    list(estados = stats::setNames(s$estado, paste(s$columna, s$metrica)),
         columnas = p$resumen_tabla$columnas[3:4, c(
           "n_validos", "moda", "frecuencia_moda", "minimo", "media", "mediana"
         )])
  }
  for (regla in list(~ is.na(n), ~ is.na(g), ~ !is.na(n), ~ g == "b")) {
    reglas <- list(aplicabilidad = list(v = regla, w = regla))
    info <- deparse(regla)
    x <- leer(do.call(perfil_bordes, c(list(con, "t"), declaracion, reglas)))
    verdad <- leer(do.call(perfil_bordes, c(list(con, "vacias"), reglas)))
    expect_identical(x$estados, verdad$estados[names(x$estados)], info = info)
    expect_equal(x$columnas, verdad$columnas, ignore_attr = TRUE, info = info)
    # Con una parte de la tabla no hay de donde tomarlas, y no se concluye nada.
    parte <- leer(do.call(perfil_bordes, c(
      list(con, "t", muestra = 2), declaracion, reglas
    )))
    expect_false("sin_valores" %in% parte$estados, info = info)
  }
})

test_that("la moda de numeros escritos recorta el borde del paquete y no lee bytes invalidos", {
  # El espacio duro es borde, los ceros a la derecha no cuentan y el empate lo
  # gana el menor.
  escritos <- c("10.50", "10.5\u00a0", " 9.0", "9", "11")
  expect_equal(.moda_numero_escrito_dbi(escritos),
               list(moda = "9", frecuencia = 2L))
  # Un texto de bytes invalidos no compite, y la lectura no aborta.
  raro <- rawToChar(as.raw(c(0x39, 0xff)))
  expect_equal(.moda_numero_escrito_dbi(c(escritos, raro, raro, raro)),
               list(moda = "9", frecuencia = 2L))
  expect_true(is.na(.numero_dbi(raro)))
  expect_true(is.na(.escalar_finito_dbi(raro)))
})

test_that("los instantes escritos no entran en una lista que pasa el tope del motor", {
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  campos <- c("k", "f")
  prototipo <- data.frame(k = character(), f = as.POSIXct(character(), tz = "UTC"))
  pedir <- function() .con_instantes_escritos_dbi(
    con, campos, campos, prototipo, c("VARCHAR", "TIMESTAMP"), NULL, "f",
    marcadas = data.frame(columna = "f")
  )
  expect_identical(unname(pedir()$alias), "lupa_instante_2")
  testthat::local_mocked_bindings(.tope_lista_select_dbi = function(conexion) 4)
  expect_identical(unname(pedir()$alias), "lupa_instante_2")
  testthat::local_mocked_bindings(.tope_lista_select_dbi = function(conexion) 3)
  expect_length(pedir()$alias, 0L)
  expect_identical(pedir()$expresiones, campos)
})

test_that("se retira todo lo que el SQL concluyo con una regla sin confirmar", {
  skip_if_not_installed("duckdb")
  skip_if_not_installed("RSQLite")
  # ` s/D ` es ausencia declarada y el SQL no la reconoce: con `~ is.na(k)` ve
  # solo las filas con `NULL`, que son 0, 1 o 2, y la regla se cumple en dos mas.
  metricas <- c("n_validos", "n_faltantes", "prop_faltantes", "n_distintos",
                "tasa_distintos", "moda", "frecuencia_moda", "minimo", "maximo",
                "media", "mediana", "desvio", "n_ceros", "n_negativos")
  for (motor in c("duckdb", "sqlite")) for (nulas in 0:2) {
    datos <- data.frame(
      k = c(rep(NA_character_, nulas), " s/D ", " s/D ", "ok", "ok"),
      x = c(c(5, 8)[seq_len(nulas)], 10, 20, 999, 1000)
    )
    con <- if (motor == "duckdb") {
      DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), ":memory:")
    } else DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    DBI::dbWriteTable(con, "t", datos)
    argumentos <- list(cadenas_ausencia = "s/d",
                       aplicabilidad = list(x = ~ is.na(k)))
    info <- paste(motor, nulas)
    memoria <- suppressWarnings(do.call(perfilar, c(
      list(datos, fecha = "2026-01-15", analizar_dependencias = FALSE), argumentos
    )))$columnas[2, ]
    leer <- function(...) {
      p <- do.call(perfil_bordes, c(list(con, "t"), argumentos, list(...)))
      s <- p$resumen_tabla$sql
      s <- s[s$columna == "x" & s$metrica %in% metricas, ]
      list(fila = p$resumen_tabla$columnas[2, ],
           estado = stats::setNames(s$estado, s$metrica))
    }
    x <- leer()
    expect_identical(x$estado[["desvio"]], "calculado", info = info)
    for (campo in c("media", "maximo", "desvio", "n_distintos", "n_aplicables")) {
      expect_equal(as.numeric(x$fila[[campo]]), as.numeric(memoria[[campo]]),
                   info = paste(info, campo))
    }
    # Con una parte de la tabla no se sabe nada de esa columna.
    x <- leer(muestra = 2)
    expect_setequal(names(x$estado), metricas)
    expect_identical(unique(unname(x$estado)), "no_disponible", info = info)
    DBI::dbDisconnect(con)
  }
})

test_that("una tabla que cambio entre las lecturas no se completa con la muestra", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  original <- .capturar_antes_estabilidad_dbi
  leer <- function(escrita, cambia) {
    DBI::dbExecute(con, "DROP TABLE IF EXISTS t")
    DBI::dbExecute(con, "CREATE TABLE t (id INTEGER PRIMARY KEY, k TEXT, x REAL)")
    DBI::dbExecute(con, paste0(
      "INSERT INTO t VALUES (1, 'ok', 10), (2, 'ok', 20), (3, '", escrita,
      "', 30), (4, 'ok', 40)"
    ))
    # Despues del resumen y antes de la muestra, una fila por otra.
    local_mocked_bindings(.capturar_antes_estabilidad_dbi = function(conexion, ...) {
      salida <- original(conexion, ...)
      if (cambia) {
        DBI::dbExecute(conexion, "DELETE FROM t WHERE id = 4")
        DBI::dbExecute(conexion, "INSERT INTO t VALUES (5, 'ok', 1000)")
      }
      salida
    })
    p <- perfil_bordes(con, "t", cadenas_ausencia = "s/d",
                       aplicabilidad = list(x = ~ k == "ok"))
    s <- p$resumen_tabla$sql
    list(estabilidad = p$resumen_tabla$meta$estabilidad$estado,
         media = p$resumen_tabla$columnas$media[3],
         estado = s$estado[s$columna == "x" & s$metrica == "media"],
         duplicados = p$resumen_tabla$meta$duplicados_exactos)
  }
  # Escrita de una forma corriente la muestra confirma la regla; de otra, da la
  # cifra. Con la tabla cambiada no hace ninguna de las dos cosas.
  for (escrita in c("s/d", " s/D ")) {
    x <- leer(escrita, cambia = FALSE)
    expect_false(identical(x$estabilidad, "cambio_detectado"))
    expect_equal(x$media, 70 / 3, info = escrita)
    expect_equal(as.numeric(x$duplicados$filas_duplicadas), 0)
    x <- leer(escrita, cambia = TRUE)
    expect_identical(x$estabilidad, "cambio_detectado")
    expect_true(is.na(x$media), info = escrita)
    expect_identical(x$estado, "no_disponible", info = escrita)
    expect_identical(x$duplicados$estado, "no_disponible")
    expect_match(x$duplicados$motivo, "entre las lecturas", fixed = TRUE)
  }
})
