# La muestra por clave de SQLite la elige una cuenta, porque SQLite no trae MD5. La
# anterior no leia todo el valor: diez mil `id` seguidos guardados como `REAL`
# daban 101 huellas y un codigo con el final fijo, una sola, y la muestra eran filas
# seguidas. Aca se pide lo que da un sorteo parejo.
testthat::skip_on_cran()

.hsq_con <- function() {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  DBI::dbConnect(RSQLite::SQLite(), ":memory:")
}

.hsq_huellas <- function(con, datos) {
  DBI::dbWriteTable(con, "h", datos, overwrite = TRUE)
  expresion <- .expresion_huella_motor_dbi(paste0("h.", names(datos)), "sqlite")$expr
  DBI::dbGetQuery(con, paste(
    "SELECT", expresion, "AS huella, typeof(", expresion, ") AS tipo FROM h ORDER BY rowid"
  ))
}

# Las huellas de unos valores escritos en SQL, cada uno con su tipo.
.hsq_literales <- function(con, valores) {
  expresion <- .expresion_huella_motor_dbi("h.v", "sqlite")$expr
  vapply(valores, function(v) {
    DBI::dbGetQuery(con, paste0("SELECT ", expresion, " AS x FROM (SELECT ", v, " AS v) AS h"))$x
  }, numeric(1L), USE.NAMES = FALSE)
}

.hsq_n <- 5000L

.hsq_claves <- function() {
  i <- seq_len(.hsq_n)
  list(
    entero = i, entero_lejos = 20240100L + i, doble = 16000000 + i,
    doble_fecha = 20240100 + i, negativo = -(1e6 + i), grande = 1e14 + i,
    decimal = (1e5 + i) / 100, texto = as.character(16000000L + i),
    codigo = sprintf("CLIENTE-URUGUAY-%08d-MVD", i),
    fecha = format(as.Date("2001-01-01") + i),
    instante = format(as.POSIXct("2024-01-01", tz = "UTC") + 60 * i),
    uuid_final = sprintf("00000000-0000-4000-8000-%012x", i),
    uuid_inicio = sprintf("%08x-1111-4222-8333-444455556666", i),
    largo_medio = sprintf("https://ejemplo.uy/expediente/%08d/%s", i, strrep("detalle/", 12L)),
    largo_final = sprintf("%s%08d", strrep("detalle/", 20L), i),
    acentos = paste0("\u00f1and\u00fa ", i)
  )
}

test_that("cada clave tiene su huella y las elegidas se reparten como en un sorteo", {
  con <- .hsq_con()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  claves <- .hsq_claves()
  i <- seq_len(.hsq_n)
  claves <- c(lapply(claves, function(x) data.frame(id = x)), list(
    compuesta = data.frame(a = i %/% 100L, b = i %% 100L),
    compensada = data.frame(a = i, b = .hsq_n - i),
    blob_texto = data.frame(id = I(lapply(sprintf("%010d", i), charToRaw))),
    # Un entero de cuatro bytes, con letras en el hexadecimal.
    blob_bytes = data.frame(id = I(lapply(i, function(k) {
      as.raw(c(0xAB, 0xFF, k %/% 256L, k %% 256L))
    })))
  ))
  for (forma in names(claves)) {
    z <- .hsq_huellas(con, claves[[forma]])
    # Un entero siempre: en coma flotante la cuenta no seria exacta.
    expect_identical(unique(z$tipo), "integer", info = forma)
    expect_true(all(z$huella >= 0 & z$huella < 2147483647), info = forma)
    expect_gte(length(unique(z$huella)), .hsq_n - 3L)
    orden <- order(z$huella)
    for (n in c(40L, 200L, 1000L)) {
      elegidas <- sort(orden[seq_len(n)])
      info <- paste(forma, n)
      # El tramo seguido mas largo sin ninguna fila, con la probabilidad de que
      # un sorteo deje uno asi.
      hueco <- max(diff(c(0L, elegidas, .hsq_n + 1L))) - 1L
      expect_gt((n + 1) * stats::phyper(0, hueco, .hsq_n - hueco, n), 1e-6)
      # Y los restos: dias de la semana, meses, cifra final.
      for (m in c(2L, 5L, 7L, 10L, 12L)) {
        cuentas <- tabulate(elegidas %% m + 1L, m)
        x <- sum((cuentas - n / m)^2 / (n / m)) / (1 - n / .hsq_n)
        expect_gt(stats::pchisq(x, m - 1L, lower.tail = FALSE), 1e-6)
      }
    }
  }
})

test_that("entra todo el valor, a cualquier altura y con cualquier largo", {
  con <- .hsq_con()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # Los cortes de la cuenta estan en 36, 108 y 216 cifras de hexadecimal.
  for (largo in c(1L, 9L, 18L, 19L, 54L, 55L, 108L, 109L, 163L, 400L)) {
    # Una sola letra distinta, en cada posicion. `o` es 6F: el hexadecimal trae
    # una letra.
    x <- vapply(seq_len(largo), function(i) {
      letras <- rep("a", largo)
      letras[[i]] <- "o"
      paste(letras, collapse = "")
    }, "")
    z <- .hsq_huellas(con, data.frame(id = c(x, strrep("a", largo))))
    expect_length(unique(z$huella), largo + 1L)
  }
  expect_length(unique(.hsq_huellas(
    con, data.frame(id = vapply(0:300, function(k) strrep("0", k), ""))
  )$huella), 301L)
})

test_that("un mismo numero da la misma huella guardado como INTEGER o como REAL", {
  con <- .hsq_con()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  enteros <- c("5", "0", "-5", "20240101", "9007199254740992", "-123456789012")
  expect_identical(
    .hsq_literales(con, enteros),
    .hsq_literales(con, paste0(enteros, ".0"))
  )
  # Los extremos no salen de la cuenta entera.
  extremos <- .hsq_literales(con, c(
    "9223372036854775807", "-9223372036854775807 - 1", "1e300", "-1e300", "9e999",
    "0.1", "NULL", "''", "x''", "x'00FF'"
  ))
  expect_true(all(extremos >= 0 & extremos < 2147483647))
  expect_true(all(extremos == floor(extremos)))
  # Ni el cero ni el texto vacio estan siempre entre las primeras.
  expect_true(all(.hsq_literales(con, c("0", "''", "1")) > 2^20))
})

test_that("la muestra de cuarenta filas esta dentro de la de doscientas", {
  con <- .hsq_con()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(id = 16000000 + 1:5000, x = 1:5000))
  elegidas <- function(n) {
    r <- suppressWarnings(suppressMessages(perfilar_dbi(
      con, "t", fecha = "2026-01-15", muestra = n, clave = "id"
    )))
    huella <- r$perfil_muestra$meta$muestra_huella
    # Con que regla se eligieron: si cambia la cuenta, cambia el nombre.
    expect_identical(huella$regla, "sqlite_v2")
    expect_identical(huella$columnas, "id")
    DBI::dbGetQuery(con, r$perfil_muestra$meta$origen_dbi$muestreo$sql_muestra)$id
  }
  chica <- elegidas(40L)
  expect_length(chica, 40L)
  expect_true(all(chica %in% elegidas(200L)))
})

test_that("la sentencia no depende de las opciones de la sesion", {
  antes <- .huella_sqlite_dbi(c("t.a", "t.b"))
  # R avisa que -20 queda en -9, que alcanza.
  viejas <- suppressWarnings(options(scipen = -20L, OutDec = ",", digits = 3L))
  on.exit(options(viejas), add = TRUE)
  expect_identical(.huella_sqlite_dbi(c("t.a", "t.b")), antes)
  expect_false(grepl("e+", antes, fixed = TRUE))
})

test_that("la regla de los motores con MD5 es la codificacion de la clave", {
  expect_identical(.regla_huella_dbi("utf8_canonica_md5"), "utf8_canonica_md5")
  expect_identical(.regla_huella_dbi("huella_sql_sqlite"), "sqlite_v2")
  expect_identical(.regla_huella_dbi(NA_character_), NA_character_)
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(.duckdb_prueba(), dbdir = ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(id = 1:500, x = 1:500))
  r <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", fecha = "2026-01-15", muestra = 40L, clave = "id"
  )))
  expect_identical(r$perfil_muestra$meta$muestra_huella$regla, "utf8_canonica_md5")
})

test_that("dos valores distintos no tienen la misma escritura", {
  con <- .hsq_con()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # Con las letras del hexadecimal escritas 10 a 15, estos pares eran iguales.
  for (par in list(c("X'AB'", "X'1011'"), c("X'0A'", "X'0010'"), c("X'9F'", "X'0915'"))) {
    expect_false(identical(.hsq_literales(con, par[[1L]]), .hsq_literales(con, par[[2L]])))
  }
  todos <- c(lapply(0:255, as.raw), lapply(0:65535, function(k) {
    as.raw(c(k %/% 256L, k %% 256L))
  }))
  z <- .hsq_huellas(con, data.frame(id = I(todos)))
  # De 65.792, el azar junta uno; con la escritura ambigua eran miles.
  expect_gt(length(unique(z$huella)), length(todos) - 10L)
})

test_that("las partes de una clave compuesta no se compensan", {
  con <- .hsq_con()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # La segunda columna elegida para anular a la primera en una suma lineal.
  p <- 2147483647
  a <- as.numeric(1:2000)
  for (factor in c(.MULTIPLICADORES_HUELLA_SQLITE_DBI$columna, 1L)) {
    b <- (p - (a * factor) %% p) %% p
    z <- .hsq_huellas(con, data.frame(a = a, b = b))
    expect_gte(length(unique(z$huella)), 1998L)
  }
  # Y el orden de las columnas cuenta.
  expect_false(identical(
    .hsq_huellas(con, data.frame(a = 1:20, b = 21:40))$huella,
    .hsq_huellas(con, data.frame(a = 21:40, b = 1:20))$huella
  ))
})

test_that("una clave BLOB elige la muestra por su huella", {
  con <- .hsq_con()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # RSQLite entrega un `BLOB` como lista, y se lo tomaba por un tipo compuesto:
  # la muestra eran las primeras filas de la tabla.
  DBI::dbExecute(con, "CREATE TABLE t (k BLOB PRIMARY KEY NOT NULL, pos INTEGER)")
  DBI::dbExecute(con, paste(
    "WITH RECURSIVE s(i) AS (SELECT 1 UNION ALL SELECT i + 1 FROM s WHERE i < 2000)",
    "INSERT INTO t SELECT CAST(printf('%08d', i) AS BLOB), i FROM s"
  ))
  for (clave in list("k", NULL)) {
    r <- suppressWarnings(suppressMessages(perfilar_dbi(
      con, "t", fecha = "2026-01-15", muestra = 40L, clave = clave
    )))
    expect_identical(r$perfil_muestra$meta$muestra_huella$regla, "sqlite_v2")
    elegidas <- DBI::dbGetQuery(
      con, r$perfil_muestra$meta$origen_dbi$muestreo$sql_muestra
    )$pos
    expect_length(elegidas, 40L)
    expect_gt(diff(range(elegidas)), 1500)
  }
  # Los tipos compuestos de DuckDB siguen afuera.
  expect_false(.tipo_admite_huella_motor_dbi("STRUCT(a INTEGER)", NA, "duckdb"))
  expect_false(.tipo_admite_huella_motor_dbi(NA, "list", "duckdb"))
  expect_true(.tipo_admite_huella_motor_dbi(NA, "list", "sqlite"))
})
