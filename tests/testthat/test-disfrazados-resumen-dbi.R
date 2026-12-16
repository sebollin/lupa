# `n_faltantes_disfrazados` del resumen: la cifra de `perfilar()` en toda columna,
# la cuente el motor o salga de una muestra que lee la tabla entera.
skip_on_cran()
skip_if_not_installed("DBI")

.dsr_conectar <- function(motor) {
  if (identical(motor, "sqlite")) {
    skip_if_not_installed("RSQLite")
    return(DBI::dbConnect(RSQLite::SQLite(), ":memory:"))
  }
  skip_if_not_installed("duckdb")
  DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), ":memory:")
}

.dsr_cerrar <- function(con) {
  if (inherits(con, "duckdb_connection")) {
    DBI::dbDisconnect(con, shutdown = TRUE)
  } else DBI::dbDisconnect(con)
}

.dsr_callar <- function(expr) suppressWarnings(suppressMessages(expr))

.dsr_resumen <- function(con, tabla = "t", ...) {
  .dsr_callar(perfilar_dbi(con, tabla, analizar_dependencias = FALSE,
                           proteger_datos_personales = FALSE, ...))$resumen_tabla
}

.dsr_memoria <- function(datos, ...) {
  x <- .dsr_callar(perfilar(datos, analizar_dependencias = FALSE,
                            proteger_datos_personales = FALSE, ...))$columnas
  stats::setNames(as.numeric(x$n_faltantes_disfrazados), x$columna)
}

.dsr_cuenta <- function(r) {
  stats::setNames(as.numeric(r$columnas$n_faltantes_disfrazados),
                  r$columnas$columna)
}

.dsr_filas <- function(r) {
  r$sql[r$sql$metrica == "n_faltantes_disfrazados", , drop = FALSE]
}

.dsr_datos <- function() {
  data.frame(
    g = c("a", "b", "a", NA, "a", "b", "a", "a"),
    x = c(-9, 999, 1, 2, NA, 4, 5, 6),
    n = c(1L, -999L, -999L, 4L, 5L, 6L, 7L, 8L),
    t = c("NA", "s/d", "uno", "dos", NA, "", "tres", "NA"),
    stringsAsFactors = FALSE
  )
}

test_that("la muestra que lee la tabla entera cuenta lo que el motor no", {
  datos <- .dsr_datos()
  datos$f <- as.Date("2024-01-01") + 0:7
  datos$b <- rep(c(TRUE, FALSE), 4L)
  politicas <- list(
    omision = list(), apagada = list(sentinelas_numericos = numeric()),
    declarada = list(sentinelas_numericos = -9, cadenas_ausencia = "uno"),
    opcionales = list(columnas_opcionales = c("x", "t")),
    traducida = list(aplicabilidad = list(x = ~ g == "a", t = ~ n > 0)),
    funcion = list(aplicabilidad = list(x = ~ nchar(g) == 1, t = ~ n + 1 > 0))
  )
  for (motor in c("sqlite", "duckdb")) local({
    con <- .dsr_conectar(motor)
    on.exit(.dsr_cerrar(con), add = TRUE)
    leidos <- datos
    # SQLite no tiene tipo logico ni fecha: esas dos se miran en DuckDB.
    if (identical(motor, "sqlite")) leidos[c("f", "b")] <- NULL
    DBI::dbWriteTable(con, "t", leidos)
    for (politica in names(politicas)) {
      info <- paste(motor, politica)
      r <- do.call(.dsr_resumen, c(list(con, muestra = 1e6),
                                   politicas[[politica]]))
      expect_equal(.dsr_cuenta(r), do.call(.dsr_memoria, c(
        list(leidos), politicas[[politica]]
      )), info = info)
      expect_identical(unique(.dsr_filas(r)$estado), "calculado", info = info)
      expect_identical(r$meta$consultas$conciliacion$estado, "conciliado",
                       info = info)
    }
  })
})

test_that("con una parte de la tabla, el motor cuenta dentro de la regla", {
  datos <- .dsr_datos()
  datos$raro <- c("a", "NaDa", "a", "a", "b", "b", "a", NA)
  reglas <- list(
    opcionales = list(columnas_opcionales = c("x", "t", "n")),
    texto = list(aplicabilidad = list(x = ~ g == "a", t = ~ g != "b", n = ~ g == "a")),
    numero = list(aplicabilidad = list(x = ~ n > 0, t = ~ n == -999)),
    nadie = list(aplicabilidad = list(x = ~ n > 100, t = ~ n > 100)),
    # La regla lee columnas con ausencia declarada, y la gobernada tambien tiene.
    cadena = list(aplicabilidad = list(x = ~ g == "a", t = ~ g == "a"),
                  cadenas_ausencia = c("b", "uno")),
    centinela = list(aplicabilidad = list(x = ~ n > 0, t = ~ n > 0),
                     sentinelas_numericos = -999),
    ambas = list(aplicabilidad = list(x = ~ g == "a" | n > 5, t = ~ g != "b"),
                 cadenas_ausencia = "b", sentinelas_numericos = c(-9, -999))
  )
  for (motor in c("sqlite", "duckdb")) local({
    con <- .dsr_conectar(motor)
    on.exit(.dsr_cerrar(con), add = TRUE)
    DBI::dbWriteTable(con, "t", datos)
    for (regla in names(reglas)) {
      info <- paste(motor, regla)
      r <- do.call(.dsr_resumen, c(list(con, muestra = 2), reglas[[regla]]))
      expect_equal(.dsr_cuenta(r),
                   do.call(.dsr_memoria, c(list(datos), reglas[[regla]])),
                   info = info)
      expect_identical(r$meta$consultas$conciliacion$estado, "conciliado",
                       info = info)
    }
    # Lo que el motor no cuenta queda declarado, sin una cifra de todas las filas:
    # una regla que no se traduce y una que lee un texto que escribe la ausencia
    # declarada de una forma que el SQL no reconoce.
    for (argumentos in list(
      list(aplicabilidad = list(x = ~ nchar(g) == 1)),
      list(aplicabilidad = list(x = ~ raro == "a"), cadenas_ausencia = "nada")
    )) {
      r <- do.call(.dsr_resumen, c(list(con, muestra = 2), argumentos))
      expect_true(is.na(.dsr_cuenta(r)[["x"]]))
      filas <- .dsr_filas(r)
      expect_identical(filas$estado[filas$columna == "x"], "no_disponible")
    }
  })
})

test_that("sin ningun centinela aplicable la cuenta es 0 y no falta", {
  con <- .dsr_conectar("duckdb")
  on.exit(.dsr_cerrar(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t (x DOUBLE, l BIGINT, b BOOLEAN)")
  leer <- function() .dsr_cuenta(.dsr_resumen(
    con, sentinelas_numericos = numeric(), muestra = 1
  ))
  # Sin filas no se afirma ninguna cuenta.
  expect_true(all(is.na(leer())))
  DBI::dbExecute(con, paste(
    "INSERT INTO t VALUES (-9, 999, TRUE), (1, 2, FALSE), (3, 4, NULL)"
  ))
  expect_equal(leer(), c(x = 0, l = 0, b = 0))
})

test_that("una columna que llega como doble no presta la cuenta de un centinela ancho", {
  con <- .dsr_conectar("duckdb")
  on.exit(.dsr_cerrar(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t (g VARCHAR, x DECIMAL(38,2), h HUGEINT)")
  DBI::dbExecute(con, paste(
    "INSERT INTO t SELECT g, v, v FROM (VALUES ('a', 9007199254740992),",
    "('a', 9007199254740993), ('a', 9007199254740993), ('a', 5), ('bb', 7))",
    "AS f(g, v)"
  ))
  # El motor no traduce la regla, y el doble del vecino es el del centinela: en
  # el decimal la muestra contaria tres. El entero llega como `integer64`.
  regla <- ~ nchar(g) == 1
  contar <- function(centinela) .dsr_cuenta(.dsr_resumen(
    con, sentinelas_numericos = centinela, muestra = 1e6,
    aplicabilidad = list(x = regla, h = regla)
  ))[c("x", "h")]
  expect_identical(contar(2^53), c(x = NA, h = 1))
  expect_equal(contar(5), c(x = 1, h = 1))
})

test_that("un entero ancho se compara con su centinela sin pasar por el doble", {
  con <- .dsr_conectar("duckdb")
  on.exit(.dsr_cerrar(con), add = TRUE)
  for (tipo in c("BIGINT", "HUGEINT", "UBIGINT", "DECIMAL(38,2)")) {
    .rgs_comprobar_ancho(con, "t", tipo)
  }
  # En un decimal, un centinela con fraccion junto a uno ancho sigue siendo el
  # numero que se escribio.
  DBI::dbExecute(con, "DROP TABLE IF EXISTS t")
  DBI::dbExecute(con, "CREATE TABLE t (x DECIMAL(38,2))")
  DBI::dbExecute(con, paste(
    "INSERT INTO t VALUES (-9.10), (-9.11), (9007199254740992),",
    "(9007199254740993), (5)"
  ))
  r <- .dsr_resumen(con, sentinelas_numericos = c(2^53, -9.1), muestra = 1)
  expect_equal(.dsr_cuenta(r), c(x = 2))
  expect_equal(r$columnas$n_valores_excluidos_resumen, 2)
})

test_that("una fecha cuenta 0, y un centinela mas ancho que 64 bits es sus cifras", {
  skip_on_cran()
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, paste(
    "CREATE TABLE t AS SELECT i AS id, DATE '2024-01-01' + CAST(i AS INTEGER) AS f,",
    "TIMESTAMP '2024-01-01 10:00:00' + i * INTERVAL 1 HOUR AS h,",
    "CASE WHEN i < 2 THEN 9223372036854775808::HUGEINT",
    "WHEN i < 5 THEN 9223372036854775809::HUGEINT ELSE i::HUGEINT END AS w",
    "FROM range(20) r(i)"
  ))
  r <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", muestra = 4L, sentinelas_numericos = 2^63
  )))$resumen_tabla
  expect_equal(r$columnas$n_faltantes_disfrazados, c(0, 0, 0, 2))
  cuenta <- r$sql[r$sql$metrica == "n_faltantes_disfrazados", ]
  expect_true(all(cuenta$estado == "calculado"))
})

test_that("una regla sin aplicar no le quita el 0 a una columna sin valores", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t (id INTEGER, x REAL)")
  for (filas in 1:2) {
    r <- suppressWarnings(suppressMessages(perfilar_dbi(
      con, "t", muestra = 100L, aplicabilidad = list(x = ~ nchar(id) == 1)
    )))$resumen_tabla$columnas
    expect_equal(r$frecuencia_moda[r$columna == "x"], 0)
    DBI::dbExecute(con, "INSERT INTO t VALUES (1, NULL), (2, NULL)")
  }
})
