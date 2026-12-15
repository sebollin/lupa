# Si la muestra cubre la tabla, la moda de la muestra leida en R
# (`bloque_muestra = "con_muestra"`) es la de la via SQL, con su frecuencia, y
# es una celda que el motor encuentra; o queda `no_disponible` con su motivo.
# Para cada tipo y cada magnitud, y no para los casos en que se noto:
# - un instante fuera de 1833-2106 salia `no_disponible`: entre 1697 y 2242 el
#   doble alcanza para saber la celda, y mas alla la escribe el motor. El
#   `9999-12-31 23:59:59` -el "sin fecha de fin"- es un valor comun;
# - `DECIMAL(38,4)` con 700000000000000000000000000 salia
#   `699999999999999981813497856`: una sola cifra significativa, y el doble no
#   es ese numero;
# - entre dos empatados, la via SQL elige por el texto del motor y la muestra
#   elegia por el numero.
testthat::skip_on_cran()

.mms_duckdb <- function() {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  DBI::dbConnect(duckdb::duckdb(), ":memory:")
}

# Una tabla con una columna por caso: `casos` es una lista de vectores de
# expresiones SQL del mismo largo, con el nombre de la columna.
.mms_tabla <- function(con, nombre, tipos, casos) {
  DBI::dbExecute(con, paste0(
    "CREATE TABLE ", nombre, " (",
    paste(names(casos), tipos, collapse = ", "), ")"
  ))
  filas <- do.call(paste, c(unname(casos), sep = ", "))
  DBI::dbExecute(con, paste0(
    "INSERT INTO ", nombre, " VALUES ", paste0("(", filas, ")", collapse = ", ")
  ))
}

.mms_resumen <- function(con, tabla, ...) {
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, tabla, fecha = "2026-01-15", avisar_costo_distintos = FALSE,
    avisar_costo_moda = FALSE, avisar_costo_mediana = FALSE,
    analizar_dependencias = FALSE, ...
  )))$resumen_tabla
}

.mms_muestra <- list(universo = "muestra_motor", muestra_motor = 1000L,
                     bloque_muestra = "con_muestra")

# La propiedad, columna por columna. Devuelve las modas de la muestra.
.mms_esperar_iguales <- function(con, tabla, tipos, ...) {
  sql <- .mms_resumen(con, tabla, ...)$columnas
  muestra <- do.call(.mms_resumen, c(list(con, tabla), .mms_muestra, list(...)))
  registros <- muestra$sql[muestra$sql$metrica == "moda", ]
  muestra <- muestra$columnas
  tipos <- rep_len(tipos, nrow(sql))
  for (i in seq_len(nrow(sql))) {
    columna <- sql$columna[[i]]
    info <- paste(tabla, columna, tipos[[i]], sql$moda[[i]])
    j <- match(columna, muestra$columna)
    registro <- registros[registros$columna == columna, ]
    expect_identical(muestra$moda[[j]], sql$moda[[i]], info = info)
    expect_equal(as.numeric(muestra$frecuencia_moda[[j]]),
                 as.numeric(sql$frecuencia_moda[[i]]), info = info)
    if (is.na(muestra$moda[[j]])) {
      expect_identical(registro$estado, "no_disponible", info = info)
      expect_true(nzchar(registro$motivo), info = info)
      next
    }
    expect_true(registro$estado %in% c("observado_muestra", "estimado"),
                info = info)
    n <- DBI::dbGetQuery(con, sprintf(
      "SELECT COUNT(*) AS n FROM %s WHERE %s = CAST(%s AS %s)", tabla, columna,
      DBI::dbQuoteString(con, sub(" UTC$", "", muestra$moda[[j]])), tipos[[i]]
    ))$n
    expect_equal(as.numeric(n), as.numeric(muestra$frecuencia_moda[[j]]),
                 info = info)
  }
  stats::setNames(muestra$moda, muestra$columna)
}

test_that("la moda de un instante de la muestra es la de la via SQL en todo el rango", {
  con <- .mms_duckdb()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  anios <- c("0001", "1697", "1699", "1833", "2024", "2107", "2241", "2243",
             "9999")
  fracciones <- c("", ".999998")
  grilla <- expand.grid(anio = anios, fraccion = fracciones,
                        stringsAsFactors = FALSE)
  base <- paste0("TIMESTAMP '", grilla$anio, "-06-15 08:30:07",
                 grilla$fraccion, "'")
  # La celda de al lado: un microsegundo despues.
  vecina <- paste(base, "+ INTERVAL 1 MICROSECOND")
  columnas <- paste0("c", seq_along(base))
  solas <- stats::setNames(Map(function(a, b) c(b, a, b, "NULL"), base, vecina),
                           columnas)
  empates <- stats::setNames(Map(function(a, b) c(b, a, b, a), base, vecina),
                             columnas)
  .mms_tabla(con, "solas", "TIMESTAMP", solas)
  .mms_tabla(con, "empates", "TIMESTAMP", empates)
  publicadas <- c(.mms_esperar_iguales(con, "solas", "TIMESTAMP"),
                  .mms_esperar_iguales(con, "empates", "TIMESTAMP"))
  # Ninguna queda sin publicar: el motor las escribe.
  expect_false(anyNA(publicadas))
})

test_that("el fin abierto de una vigencia se publica por la muestra", {
  con <- .mms_duckdb()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  .mms_tabla(
    con, "t", c("TIMESTAMP", "TIMESTAMPTZ", "TIMESTAMP_MS", "TIMESTAMP_S",
                "TIMESTAMP", "TIMESTAMP"),
    list(
      fin = c("'9999-12-31 23:59:59'", "'9999-12-31 23:59:59'",
              "'2024-01-01 00:00:00'", "NULL"),
      fin_tz = c("'9999-12-31 23:59:59+00'", "'9999-12-31 23:59:59+00'",
                 "'2024-01-01 00:00:00+00'", "NULL"),
      fin_ms = c("'9999-12-31 23:59:59.999'", "'9999-12-31 23:59:59.999'",
                 "'2024-01-01 00:00:00'", "NULL"),
      fin_s = c("'9999-12-31 23:59:59'", "'9999-12-31 23:59:59'",
                "'2024-01-01 00:00:00'", "NULL"),
      # El mismo nombre que la muestra le pondria a la escritura del motor.
      lupa_instante_1 = c("'9999-12-31 23:59:59'", "'9999-12-31 23:59:59'",
                          "'1750-01-01 00:00:00'", "NULL"),
      # `infinity` no es una fecha y hora: no se publica, con su motivo.
      infinito = c("'infinity'", "'infinity'", "'2024-01-01 00:00:00'", "NULL")
    )
  )
  modas <- .mms_esperar_iguales(con, "t", c(
    "TIMESTAMP", "TIMESTAMPTZ", "TIMESTAMP_MS", "TIMESTAMP_S", "TIMESTAMP",
    "TIMESTAMP"
  ))
  expect_identical(unname(modas[c("fin", "fin_tz", "fin_s", "lupa_instante_1")]),
                   rep("9999-12-31 23:59:59 UTC", 4L))
  # La escritura del motor no es una columna de la tabla.
  r <- suppressWarnings(suppressMessages(do.call(
    perfilar_dbi, c(list(con, "t", fecha = "2026-01-15"), .mms_muestra)
  )))
  expect_identical(r$perfil_muestra$columnas$columna,
                   DBI::dbListFields(con, "t"))
})

test_that("el doble distingue la celda mientras su paso sea menor que la rejilla", {
  # Las tres formas con que un controlador arma el doble: la cuenta entera de
  # pasos dividida, el segundo del minuto leido como texto y sumado, y la
  # fraccion sumada; y la segunda con un desfase horario sumado y restado.
  set.seed(1)
  n <- 20000L
  recupera <- function(x, por) {
    segundos <- floor(x)
    pasos <- round((x - segundos) * por)
    segundos <- segundos + (pasos >= por)
    pasos[pasos >= por] <- 0
    cbind(segundos, pasos)
  }
  aciertos <- function(bits, rejilla) {
    por <- round(1 / rejilla)
    segundos <- floor(runif(n, 2^(bits - 1), 2^bits - 1)) *
      sample(c(-1, 1), n, TRUE)
    pasos <- floor(runif(n, 0, por))
    minuto <- floor(segundos / 60) * 60
    texto <- minuto + ((segundos - minuto) + pasos / por)
    formas <- list(
      cuenta = (segundos * por + pasos) / por, texto = texto,
      suma = segundos + pasos * rejilla, desfase = (texto + 50400) - 50400
    )
    distingue <- lupa:::.doble_distingue_instante_dbi(segundos, rejilla)
    bien <- vapply(formas, function(x) {
      leido <- recupera(x, por)
      all(leido[distingue, 1L] == segundos[distingue] &
            leido[distingue, 2L] == pasos[distingue])
    }, logical(1L))
    c(distingue = mean(distingue), bien = all(bien))
  }
  for (caso in list(c(33, 1e-6), c(29, 1e-7), c(38, 1e-3))) {
    dentro <- aciertos(caso[[1L]], caso[[2L]])
    expect_gt(dentro[["distingue"]], 0.99)
    expect_identical(dentro[["bien"]], 1, info = paste(caso, collapse = " "))
  }
  # Del otro lado no lo distingue.
  expect_false(any(lupa:::.doble_distingue_instante_dbi(
    c(2^33, -2^33, 2^40), 1e-6
  )))
  expect_false(any(lupa:::.doble_distingue_instante_dbi(c(2^29, -2^29), 1e-7)))
})

test_that("sin la escritura del motor, un instante lejano no se publica y dice por que", {
  testthat::local_mocked_bindings(
    .senas_conexion_dbi = function(conexion) conexion, .package = "lupa"
  )
  moda <- function(x, escrito) {
    lupa:::.moda_instante_muestra_dbi(
      as.POSIXct(x, origin = "1970-01-01", tz = "UTC"), escrito, "timestamp",
      "duckdb_connection duckdb"
    )
  }
  lejos <- as.numeric(as.POSIXct("9999-12-31 23:59:59", tz = "UTC"))
  callada <- moda(c(lejos, lejos, 0), NULL)
  expect_true(is.na(callada$moda) && is.na(callada$frecuencia))
  expect_identical(callada$motivo, lupa:::.MOTIVO_MODA_INSTANTE_INEXACTO)
  escrita <- moda(c(lejos, lejos, lejos, 0), c(
    "9999-12-31 23:59:59.000002", "9999-12-31 23:59:59.000001",
    "9999-12-31 23:59:59.000001", NA
  ))
  expect_identical(escrita$moda, "9999-12-31 23:59:59.000001 UTC")
  expect_identical(escrita$frecuencia, 2L)
  # Celdas distintas que el doble lee iguales: ninguna se repite.
  ninguna <- moda(c(lejos, lejos), c(
    "9999-12-31 23:59:59.000002", "9999-12-31 23:59:59.000001"
  ))
  expect_true(is.na(ninguna$moda))
  expect_identical(ninguna$frecuencia, 1L)
})

test_that("un desfase con segundos no corre la moda de un timestamptz", {
  # RPostgres lee `1900-06-15 04:45:09-03:44:51` sin los 51 segundos del desfase:
  # el doble distingue la fraccion y no es la celda. Decide el texto del motor.
  testthat::local_mocked_bindings(
    .senas_conexion_dbi = function(conexion) conexion, .package = "lupa"
  )
  leido <- as.POSIXct(c("1900-06-15 08:29:09", "1900-06-15 08:29:09",
                        "2020-01-01 00:00:00"), tz = "UTC")
  moda <- lupa:::.moda_instante_muestra_dbi(
    leido, c(rep("1900-06-15 04:45:09-03:44:51", 2L), NA), "timestamptz",
    "pqconnection postgres"
  )
  expect_identical(moda$moda, "1900-06-15 08:30:00 UTC")
  expect_identical(moda$frecuencia, 2L)
  # La muestra lo pide solo donde hace falta: PostgreSQL y tipos con zona.
  escrito <- function(tipo, motor) {
    lupa:::.instante_escrito_muestra_dbi(motor, "x", leido, tipo)
  }
  pg <- "pqconnection postgres"
  for (tipo in c("timestamptz", "timestamp with time zone")) {
    expect_match(escrito(tipo, pg), "EXTRACT(TIMEZONE FROM x)", fixed = TRUE,
                 info = tipo)
  }
  expect_no_match(escrito("timestamp", pg), "TIMEZONE", fixed = TRUE)
  expect_no_match(escrito("timestamp without time zone", pg), "TIMEZONE",
                  fixed = TRUE)
  expect_no_match(escrito("datetimeoffset", "microsoft sql server"), "TIMEZONE",
                  fixed = TRUE)
  expect_no_match(escrito("TIMESTAMP WITH TIME ZONE", "duckdb_connection duckdb"),
                  "TIMEZONE", fixed = TRUE)
})

test_that("la moda de un decimal de la muestra es la celda en toda magnitud", {
  con <- .mms_duckdb()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  # De una cifra significativa y de muchas, chicos y grandes: lo que cuenta no
  # es cuantas cifras tiene sino que el doble no es ese numero.
  valores <- c("700000000000000000000000000", "300000000000000000000000.5",
               "9007199254740993", "1234567890123456.78", "100000", "0.1",
               "0.0001", "123456789012345678901234567890.1234", "0", "12.5")
  valores <- c(valores, paste0("-", setdiff(valores, "0")))
  casos <- stats::setNames(
    lapply(valores, function(v) c(v, v, "3", "NULL")),
    paste0("c", seq_along(valores))
  )
  .mms_tabla(con, "t", "DECIMAL(38,4)", casos)
  modas <- .mms_esperar_iguales(con, "t", "DECIMAL(38,4)")
  expect_identical(unname(modas), valores)
})

test_that("dos modas empatadas se desempatan igual en la muestra y en la via SQL", {
  con <- .mms_duckdb()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  # De distinto largo y signo: el orden del texto y el del numero difieren.
  pares <- list(
    c("-555555555555555555.11", "-444444444444444444.22"),
    c("555555555555555555.11", "1444444444444444.22"),
    c("9.5", "10.5"), c("-9.5", "-10.5"), c("99999", "100000"),
    c("0.5", "0.05"), c("-2", "1.5"), c("2", "2.5"), c("7", "70"),
    c("99999999999999999.99", "100000000000000000.01")
  )
  enteros <- list(
    c("9", "10"), c("-9", "-10"), c("-9", "10"), c("99999", "100000"),
    c("99999999999999999999", "100000000000000000001"),
    c("-99999999999999999999", "-100000000000000000001"),
    c("-99999999999999999999", "100000000000000000001")
  )
  for (tipo in c("DECIMAL(20,2)", "DECIMAL(38,0)", "HUGEINT")) {
    usar <- if (identical(tipo, "DECIMAL(20,2)")) pares else enteros
    tabla <- paste0("t_", gsub("[^a-z0-9]", "", tolower(tipo)))
    .mms_tabla(con, tabla, tipo, stats::setNames(
      lapply(usar, function(p) c(p[[1L]], p[[2L]], p[[1L]], p[[2L]], "1", "NULL")),
      paste0("c", seq_along(usar))
    ))
    expect_false(anyNA(.mms_esperar_iguales(con, tabla, tipo)))
  }
})

test_that("el desempate por texto sigue la intercalacion del motor", {
  numeros <- c("-5", "-4", "4", "5", "-45", "45", "4.5", "45.1", "-4.5", "1.5",
               "15", "1.25", "12.5", "125")
  ordenar <- function(sonda) {
    numeros[lupa:::.orden_numeros_escritos(numeros, sonda)]
  }
  por_bytes <- c("-4", "-4.5", "-45", "-5", "1.25", "1.5", "12.5", "125", "15",
                 "4", "4.5", "45", "45.1", "5")
  expect_identical(ordenar(NULL), por_bytes)
  expect_identical(ordenar(7), por_bytes)
  # El de `sort` con `LC_ALL=es_UY.UTF-8` (glibc 2.35): primero las cifras.
  expect_identical(ordenar("1"), c(
    "1.25", "12.5", "125", "1.5", "15", "-4", "4", "-4.5", "-45", "4.5", "45",
    "45.1", "-5", "5"
  ))
  # El de SQL Server con `Modern_Spanish_CI_AS` y las demas de Windows: el punto
  # pesa y el guion solo desempata.
  expect_identical(ordenar(2), c(
    "1.25", "1.5", "12.5", "125", "15", "4", "-4", "4.5", "-4.5", "45", "-45",
    "45.1", "5", "-5"
  ))
  # El de PostgreSQL sobre una glibc anterior a la 2.28.
  expect_identical(ordenar(0), c(
    "125", "1.25", "12.5", "15", "1.5", "4", "-4", "45", "-45", "-4.5", "4.5",
    "45.1", "5", "-5"
  ))
  # Una respuesta que no es la de un orden verificado: la clave fija.
  for (sonda in c(3, 4, 5, 6)) {
    expect_identical(ordenar(sonda), por_bytes, info = sonda)
  }
  # La moda empatada, con cada una.
  moda <- function(sonda) {
    lupa:::.moda_numero_escrito_dbi(rep(c("1.50", "12.50"), 2L), "texto", sonda)$moda
  }
  expect_identical(moda(NULL), "1.5")
  expect_identical(moda(1), "12.5")
  # La pregunta viaja en la sentencia de la muestra donde la base tiene una
  # intercalacion; en DuckDB el texto se compara por sus bytes.
  testthat::local_mocked_bindings(
    .senas_conexion_dbi = function(conexion) conexion, .package = "lupa"
  )
  for (motor in c("pqconnection postgres", "microsoft sql server",
                  "mariadbconnection rmariadb")) {
    expect_match(lupa:::.sonda_orden_numeros_dbi(motor), "'1.5'", fixed = TRUE,
                 info = motor)
  }
  expect_null(lupa:::.sonda_orden_numeros_dbi("duckdb_connection duckdb"))
})

test_that("la moda de la muestra cuenta las filas a las que la columna aplica", {
  con <- .mms_duckdb()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  .mms_tabla(
    con, "t", c("DECIMAL(20,2)", "TIMESTAMP", "BOOLEAN"),
    list(
      d = c(rep("1234567890123456.78", 3L), rep("2234567890123456.11", 2L), "3"),
      f = c(rep("'9999-12-31 23:59:59'", 3L),
            rep("'2500-01-01 00:00:00.000001'", 2L), "'2000-01-01'"),
      vale = c("false", "false", "false", "true", "true", "true")
    )
  )
  modas <- .mms_resumen(con, "t", aplicabilidad = list(d = ~ vale, f = ~ vale))
  muestra <- do.call(.mms_resumen, c(
    list(con, "t"), .mms_muestra,
    list(aplicabilidad = list(d = ~ vale, f = ~ vale))
  ))
  expect_identical(muestra$columnas$moda, modas$columnas$moda)
  expect_identical(muestra$columnas$moda[1:2], c(
    "2234567890123456.11", "2500-01-01 00:00:00.000001 UTC"
  ))
  expect_equal(as.numeric(muestra$columnas$frecuencia_moda[1:2]), c(2, 2))
})
