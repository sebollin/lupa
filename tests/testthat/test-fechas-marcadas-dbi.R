# La columna auxiliar con que el motor dice que guarda una celda de fecha que su
# controlador no sabe leer. Sin servidor: la expresion, y lo que se hace con lo
# que entregan RPostgres y RMariaDB (medido sobre los servidores).
testthat::skip_on_cran()

.fma_conexion <- function(motor) {
  structure(list(), class = switch(
    motor, postgresql = "PqConnection", mariadb = "MariaDBConnection",
    duckdb = "duckdb_connection", "SQLiteConnection"
  ))
}

.fma_marcadas <- function(motor, columnas, sin_zona = TRUE) {
  data.frame(
    columna = columnas, motor = motor, clase = "fecha", solo_dia = FALSE,
    sin_zona = sin_zona, comparar = FALSE,
    auxiliar = paste0("__lupa_fecha_marcada_", seq_along(columnas)),
    stringsAsFactors = FALSE
  )
}

.fma_armar <- function(datos, marcadas) {
  previas <- .fijar_fechas_marcadas_dbi(marcadas)
  on.exit(.restaurar_fechas_marcadas_dbi(previas))
  .armar_fechas_marcadas_dbi(datos)
}

test_that("solo llevan auxiliar las columnas de fecha de los motores que hacen falta", {
  prototipo <- data.frame(id = integer(), f = as.Date(character()), n = numeric(),
                          t = as.POSIXct(character(), tz = "UTC"), x = character())
  marcadas <- function(motor, ...) .fechas_marcadas_dbi(
    .fma_conexion(motor), names(prototipo), prototipo, ...
  )
  for (motor in c("postgresql", "duckdb", "mariadb")) {
    m <- marcadas(motor)
    expect_identical(m$columna, c("f", "t"), info = motor)
    expect_identical(m$motor, rep(motor, 2L), info = motor)
    expect_identical(m$solo_dia, c(TRUE, FALSE), info = motor)
  }
  expect_null(marcadas("sqlite"))
  # Una tabla sin fechas no lleva la de las fechas; la de los enteros va aparte.
  sin_fechas <- .fechas_marcadas_dbi(.fma_conexion("postgresql"), "id", prototipo["id"])
  expect_identical(NROW(sin_fechas), 0L)
  expect_false(is.null(attr(sin_fechas, "minimos")))
  # Un instante con huso ya es absoluto; el nombre no choca con ninguna columna.
  tipos <- c("int4", "date", "float8", "timestamptz", "text")
  expect_identical(marcadas("postgresql", tipos_motor = tipos)$sin_zona, c(TRUE, FALSE))
  expect_identical(
    marcadas("postgresql", nombres_tabla = "__LUPA_FECHA_MARCADA_1")$auxiliar,
    c("__lupa_fecha_marcada_1_", "__lupa_fecha_marcada_2")
  )
})

test_that("Redshift por RPostgres no recibe un `infinity`, y PostgreSQL si", {
  con <- .fma_conexion("postgresql")
  prototipo <- data.frame(f = as.Date(character()), t = as.POSIXct(character()))
  informa <- NULL
  testthat::local_mocked_bindings(
    .info_dbi_corrida = function(conexion) informa, .package = "lupa"
  )
  marcadas <- function(...) {
    informa <<- list(dbname = "dw", ...)
    .fechas_marcadas_dbi(con, names(prototipo), prototipo, c("date", "timestamp"))
  }
  # Lo que informa libpq ante un Redshift, entero o escrito: ninguna columna de
  # fecha lleva auxiliar, y nada de lo que se manda escribe el literal.
  for (informado in list(
    list(db.version = 80002L),
    list(server.version = 80002L, db.version = 80002L),
    list(db.version = "8.0.2"),
    list(db.version = 80323L),
    list(server.version = "", db.version = "8.0.2"),
    list(server.version = "   ", db.version = "8.0.2"),
    list(server.version = "Amazon Redshift 8.0.2"),
    list(db.version = "PostgreSQL 8.0.2 on i686-pc-linux-gnu, Redshift 1.0")
  )) {
    m <- do.call(marcadas, informado)
    expect_identical(NROW(m), 0L)
    proyeccion <- .proyeccion_fechas_marcadas_dbi(con, names(prototipo), c("f", "t"), m)
    expect_false(any(grepl("infinity", proyeccion, ignore.case = TRUE)))
  }
  # Sin auxiliar, la proyeccion es la de siempre.
  expect_identical(
    .proyeccion_fechas_marcadas_dbi(con, names(prototipo), c("f", "t"), NULL),
    c("f", "t")
  )
  # PostgreSQL, desde la version que admite `infinity` en una `DATE`, y uno que
  # no dice cual es.
  for (version in list(80400L, 90325L, "9.3.25", 160015L, "16.0",
                       "PostgreSQL 16.2 (Debian 16.2-1) on x86_64", "16beta1")) {
    expect_identical(marcadas(db.version = version)$motor, rep("postgresql", 2L),
                     info = version)
  }
  expect_identical(marcadas()$motor, rep("postgresql", 2L))
})

test_that("ninguna via escribe `infinity` para un servidor que no lo admite", {
  expect_false(.admite_infinity_postgresql_dbi(80002L))
  expect_false(.admite_infinity_postgresql_dbi(80323))
  for (version in list(80400L, 160015, NA_integer_, NULL, character())) {
    expect_true(.admite_infinity_postgresql_dbi(version))
  }
  # La de `medir_dbi()`, que escribe la epoca de una fecha.
  epoca <- function(version) .epoca_con_infinitos_dbi("epoca", "x", "postgresql", version)
  expect_identical(epoca(80002L), "epoca")
  expect_identical(epoca(80323L), "epoca")
  expect_match(epoca(90325L), "x = 'infinity'", fixed = TRUE)
  expect_match(epoca(NA), "x = 'infinity'", fixed = TRUE)
  # Desde la 9.6 el motor da la epoca de un infinito.
  expect_identical(epoca(160015L), "epoca")
  # Y quien escriba el literal en otro lado tiene que preguntar: los unicos dos
  # sitios son los que lo hacen.
  ns <- asNamespace("lupa")
  escriben <- Filter(function(nombre) {
    f <- get(nombre, envir = ns)
    is.function(f) && any(grepl("= 'infinity'", deparse(body(f)), fixed = TRUE))
  }, ls(ns, all.names = TRUE))
  expect_setequal(escriben, c(".expresion_fecha_marcada_dbi", ".epoca_con_infinitos_dbi"))
})

test_that("cada motor dice lo que su controlador no lee", {
  pg <- .expresion_fecha_marcada_dbi("postgresql", "x")
  expect_match(pg, "x = 'infinity'", fixed = TRUE)
  expect_match(pg, "x = '-infinity'", fixed = TRUE)
  expect_match(pg, "x < '0001-01-01' OR x >= '10000-01-01'", fixed = TRUE)
  # Antes de la 9.6 la epoca de un infinito era 0: no se la pide.
  expect_lt(regexpr("infinity", pg), regexpr("EPOCH", pg))
  # Ni la de una `DATE`, que ahi se convierte a un instante y no llega tan lejos.
  dia <- .expresion_fecha_marcada_dbi("postgresql", "x", solo_dia = TRUE)
  expect_false(grepl("EPOCH", dia, fixed = TRUE))
  expect_match(dia, "x - CAST('1970-01-01' AS DATE)", fixed = TRUE)
  expect_false(grepl("EPOCH", .expresion_fecha_marcada_dbi("duckdb", "x"), fixed = TRUE))
  expect_match(.expresion_fecha_marcada_dbi("mariadb", "x"), "MONTH(x) = 0", fixed = TRUE)
})

test_that("la celda marcada toma lo que guarda el motor, y la auxiliar no sale", {
  # Lo que RPostgres entrega para `infinity`, `-infinity`, `12000-05-06` y
  # `0045-03-15 BC`.
  datos <- data.frame(id = 1:6)
  datos$f <- as.Date(c(22600810, 534165, -282332, -702907, 19723, NA), origin = "1970-01-01")
  datos$`__lupa_fecha_marcada_1` <- c(Inf, -Inf, 316527091200, -63549360000, NA, NA)
  salida <- .fma_armar(datos, .fma_marcadas("postgresql", "f"))
  expect_identical(names(salida), c("id", "f"))
  expect_s3_class(salida$f, "Date")
  expect_identical(as.numeric(salida$f), c(Inf, -Inf, 3663508, -735525, 19723, NA))
  # Sin ninguna marcada, la columna es la que llego.
  normal <- datos[5:6, ]
  expect_identical(.fma_armar(normal, .fma_marcadas("postgresql", "f"))$f, normal$f)
  # Fuera de una lectura con auxiliares, o con otro nombre, no se toca nada.
  expect_identical(.fma_armar(datos, NULL), datos)
  otras <- .fma_marcadas("postgresql", "f")
  otras$auxiliar <- "__lupa_fecha_marcada_1_"
  expect_identical(.fma_armar(datos, otras), datos)
})

test_that("los tipos que informa odbc siguen a sus columnas", {
  datos <- data.frame(f = as.Date(c("2024-01-01", "2024-01-02")),
                      m = c(NA, Inf), n = 1:2)
  names(datos)[[2L]] <- "__lupa_fecha_marcada_1"
  attr(datos, "lupa_tipos_odbc") <- c("9", "8", "4")
  salida <- .fma_armar(datos, .fma_marcadas("postgresql", "f"))
  expect_identical(attr(salida, "lupa_tipos_odbc"), c("9", "4"))
})

test_that("un instante sin zona queda en el huso con que lo lee el controlador", {
  huso <- "America/Montevideo"
  skip_if_not(huso %in% OlsonNames())
  leer <- function(segundos, sin_zona, tz) {
    datos <- data.frame(t = as.POSIXct(0, origin = "1970-01-01", tz = tz))
    datos$`__lupa_fecha_marcada_1` <- segundos
    .fma_armar(datos, .fma_marcadas("postgresql", "t", sin_zona))$t
  }
  # `12000-05-06 07:08:09` escrito en la tabla se lee a esa hora local.
  segundos <- 316527116889
  local <- leer(segundos, TRUE, huso)
  expect_identical(attr(local, "tzone"), huso)
  expect_identical(format(local, "%H:%M:%S"), "07:08:09")
  expect_equal(as.numeric(leer(segundos, FALSE, huso)), segundos)
  expect_equal(as.numeric(leer(segundos, TRUE, "UTC")), segundos)
  expect_identical(as.numeric(leer(-Inf, TRUE, huso)), -Inf)
})

test_that("una fecha incompleta de MariaDB llega con el texto que guarda", {
  con <- .fma_conexion("mariadb")
  datos <- data.frame(id = 1:4)
  # Lo que RMariaDB entrega para `2024-05-00`, `0000-00-00` y dos fechas.
  datos$f <- as.Date(c("2024-04-30", NA, "2024-01-01", "2024-04-30"))
  datos$f[[2L]] <- structure(-719530, class = "Date")
  datos$`__lupa_fecha_marcada_1` <- c("2024-05-00", "0000-00-00", NA, NA)
  marcadas <- .fma_marcadas("mariadb", "f")
  armados <- .fma_armar(datos, marcadas)
  # La lectura por tandas la reconoce como la fecha cero, y la declara.
  expect_identical(.columnas_fecha_cero_dbi(con, armados), "f")
  salida <- .fecha_cero_del_controlador_dbi(con, armados)
  expect_identical(salida$f, c("2024-05-00", "0000-00-00", "2024-01-01", "2024-04-30"))
  expect_null(attr(salida, "lupa_fechas_escritas"))
  previas <- .fijar_fechas_marcadas_dbi(marcadas)
  on.exit(.restaurar_fechas_marcadas_dbi(previas))
  expect_identical(.columnas_fecha_incompleta_texto_dbi(salida), "f")
  expect_identical(.columnas_fecha_incompleta_texto_dbi(salida[2:4, ]), character())
})

test_that("la epoca de un infinito tiene su signo donde el motor no se lo da", {
  duckdb <- .epoca_con_infinitos_dbi("epoch(x)", "x", "duckdb")
  expect_match(duckdb, "ELSE epoch(x) END", fixed = TRUE)
  vieja <- .epoca_con_infinitos_dbi("E", "x", "postgresql", version = 90325)
  expect_match(vieja, "CAST('-Infinity' AS DOUBLE PRECISION)", fixed = TRUE)
  expect_identical(.epoca_con_infinitos_dbi("E", "x", "postgresql", version = 160004), "E")
  expect_identical(.epoca_con_infinitos_dbi("E", "x", "mysql"), "E")
})

test_that("un entero sin signo de MariaDB que da la vuelta llega con su valor", {
  con <- .fma_conexion("mariadb")
  prototipo <- data.frame(id = integer(), u = numeric(), s = numeric(),
                          f = as.Date(character()))
  tipos <- c("int", "bigint unsigned", "bigint", "date")
  marcadas <- function(...) .fechas_marcadas_dbi(con, names(prototipo), prototipo, tipos, ...)
  m <- marcadas()
  expect_identical(m$columna, c("u", "f"))
  expect_identical(m$clase, c("sin_signo", "fecha"))
  expect_identical(.solo_fechas_marcadas_dbi(m)$columna, "f")
  expect_null(.fechas_marcadas_dbi(.fma_conexion("postgresql"), "u", prototipo["u"],
                                   "bigint unsigned"))
  for (tipo in c("BIGINT(20) UNSIGNED", "bigint unsigned")) {
    expect_identical(.fechas_marcadas_dbi(con, "u", prototipo["u"], tipo)$clase, "sin_signo")
  }
  testthat::local_mocked_bindings(
    .citar_identificador_dbi = function(conexion, nombre, ...) paste0("`", nombre, "`"),
    .package = "lupa"
  )
  # Un `BIT` ya viene con su expresion y su alias.
  expresion <- "CAST(`u` AS UNSIGNED) AS `u`"
  leida <- .proyeccion_fechas_marcadas_dbi(con, "u", expresion, m[1L, ])
  expect_match(leida, paste0(expresion, ", CASE WHEN CAST(`u` AS UNSIGNED) >= 9223372036854775808"),
               fixed = TRUE)
  # Lo que RMariaDB entrega para 2^64 - 1, 2^63, 5 y un nulo.
  datos <- data.frame(id = 1:4)
  datos$u <- bit64::as.integer64(c("-1", NA, "5", NA))
  datos[[m$auxiliar[[1L]]]] <- c("18446744073709551615", "9223372036854775808", NA, NA)
  # Sin `long double` -macOS en ARM-, `as.numeric("9223372036854775808")` queda a un
  # ulp de 2^63.
  expect_equal(.fma_armar(datos, m)$u, c(2^64, 2^63, 5, NA), tolerance = 1e-15)
  expect_identical(.fma_armar(datos, marcadas(comparar = TRUE))$u,
                   c("18446744073709551615", "9223372036854775808", "5", NA))
  # Sin ninguno, la columna es la que llego.
  normal <- datos[3:4, ]
  expect_identical(.fma_armar(normal, m)$u, normal$u)
})

test_that("un extremo negativo de un entero sin signo obliga a pedir la moda exacta", {
  expect_true(.entero_doble_ancho_moda_dbi(numeric(), "bigint unsigned", c(5, -1)))
  expect_true(.entero_doble_ancho_moda_dbi(numeric(), "BIGINT UNSIGNED", c(-3, -1)))
  expect_false(.entero_doble_ancho_moda_dbi(numeric(), "bigint unsigned", c(5, 8)))
  expect_false(.entero_doble_ancho_moda_dbi(numeric(), "bigint", c(-3, -1)))
})
