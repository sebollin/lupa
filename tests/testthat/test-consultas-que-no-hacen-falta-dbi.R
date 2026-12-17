# Consultas que se mandaban para traer lo que la corrida ya sabia. Sin ellas lo publicado
# es lo mismo: mismas cifras, mismos estados y mismos motivos.
testthat::skip_on_cran()

.cnf_publicado <- function(r) {
  sql <- r$resumen_tabla$sql
  list(
    columnas = as.data.frame(r$resumen_tabla$columnas),
    estados = sql[c("columna", "metrica", "estado", "motivo")],
    cobertura = r$resumen_tabla$cobertura,
    duplicados = r$resumen_tabla$meta$duplicados_exactos[
      c("filas_duplicadas", "estado", "motivo")
    ],
    muestra = as.data.frame(r$perfil_muestra$columnas),
    hallazgos = r$perfil_muestra$hallazgos
  )
}

# Las sentencias que recibe el motor mientras corre `expr`.
.cnf_mandadas <- function(expr) {
  registro <- new.env()
  registro$sql <- character()
  original <- .consultar_dbi
  testthat::local_mocked_bindings(
    .consultar_dbi = function(conexion, sql, ...) {
      registro$sql <- c(registro$sql, sql)
      original(conexion, sql, ...)
    }, .package = "lupa"
  )
  list(valor = suppressWarnings(suppressMessages(expr)), sql = registro$sql)
}

test_that("no se pide la lista de un texto que ya se sabe que pasa la cota", {
  skip_if_not_installed("RSQLite")
  testthat::local_mocked_bindings(.COTA_CARDINALIDAD_AUSENCIA_DBI = 40L, .package = "lupa")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  n <- 400L
  DBI::dbWriteTable(con, "base", data.frame(
    muchos = sprintf("v%03d", seq_len(n) %% 90L), pocos = rep(c("a", "s/d", "c", NA), n / 4L),
    numero = as.character(seq_len(n) %% 70L)
  ))
  DBI::dbExecute(con, "CREATE TABLE t (id INTEGER PRIMARY KEY, muchos TEXT, pocos TEXT, numero TEXT)")
  DBI::dbExecute(con, "INSERT INTO t (muchos, pocos, numero) SELECT muchos, pocos, numero FROM base")
  correr <- function(...) .cnf_mandadas(perfilar_dbi(
    con, "t", fecha = "2026-01-15", max_celdas_muestra = 400L, ...
  ))
  listas <- function(x, campo) sum(grepl("lupa_fd_raw", x$sql, fixed = TRUE) &
                                     grepl(campo, x$sql, fixed = TRUE))
  for (argumentos in list(list(), list(cadenas_ausencia = list(pocos = "c")))) {
    ahora <- do.call(correr, argumentos)
    antes <- local({
      testthat::local_mocked_bindings(
        .lista_sobre_la_cota_dbi = function(...) NULL, .package = "lupa"
      )
      do.call(correr, argumentos)
    })
    expect_identical(.cnf_publicado(ahora$valor), .cnf_publicado(antes$valor))
    for (campo in c("muchos", "numero")) {
      expect_identical(listas(antes, campo), 1L, info = campo)
      expect_identical(listas(ahora, campo), 0L, info = campo)
    }
    expect_gte(listas(ahora, "pocos"), 1L)
    for (x in list(antes, ahora)) expect_identical(
      x$valor$resumen_tabla$meta$consultas$conciliacion$estado, "conciliado"
    )
  }
  # Con una cadena declarada en esa columna la lista dice cuales son sus valores mas
  # frecuentes: se pide, y una sola vez aunque tambien la necesiten los duplicados.
  x <- correr(cadenas_ausencia = list(muchos = "v001"))
  expect_identical(listas(x, "muchos"), 1L)
})

test_that("la cota conocida no reemplaza la lista donde podria no pasarla", {
  politica <- list(cadenas = NULL)
  sabidos <- list(n = .COTA_CARDINALIDAD_AUSENCIA_DBI + 1, sql = "x")
  pide <- function(s = sabidos, p = politica, motor = "postgresql", u = "tabla_completa") {
    is.null(.lista_sobre_la_cota_dbi(s, p, motor, u))
  }
  expect_false(pide())
  expect_true(pide(s = NULL))
  expect_true(pide(s = list(n = .COTA_CARDINALIDAD_AUSENCIA_DBI, sql = "x")))
  expect_true(pide(p = list(cadenas = "s/d")))
  expect_true(pide(p = list(texto_guardado = TRUE)))
  expect_true(pide(p = list(parte_de_la_columna = TRUE)))
  expect_true(pide(motor = "mysql"))
  expect_true(pide(u = "muestra_motor"))
})

test_that("un decimal corto de PostgreSQL se compara igual sin pasar por el doble", {
  corto <- function(tipo, x = c(-9, 999, 9.99), senas = "pqconnection postgresql") {
    .decimal_sin_doble_dbi(senas, tipo, x)
  }
  expect_true(corto("numeric(12,2)"))
  expect_true(corto("numeric(15, 0)"))
  expect_false(corto("numeric(16,2)"))
  expect_false(corto("numeric"))
  expect_false(corto("double precision"))
  expect_false(corto(NA_character_))
  # `0.1 + 0.2` no es el decimal 0.3: con quince cifras lo seria.
  expect_false(corto("numeric(12,2)", 0.1 + 0.2))
  expect_false(corto("numeric(12,2)", Inf))
  expect_false(corto("decimal(12,2)", senas = "duckdb"))
  .mlo_con_tablas("pg", "lupa_cnf", function(con) {
    DBI::dbExecute(con, paste(
      "CREATE TABLE lupa_cnf (id integer PRIMARY KEY, d numeric(12,2), e numeric(8,0),",
      "f numeric(15,3))"
    ))
    DBI::dbExecute(con, paste(
      "INSERT INTO lupa_cnf SELECT g, CASE g % 7 WHEN 0 THEN 9.99 WHEN 1 THEN -50 WHEN 2",
      "THEN 0.3 ELSE g / 3.0 END, CASE g % 5 WHEN 0 THEN 999 WHEN 1 THEN NULL ELSE g END,",
      "CASE g % 11 WHEN 0 THEN 'NaN' WHEN 1 THEN 9.990 ELSE g * 1.001 END",
      "FROM generate_series(1, 600) g"
    ))
    for (declarado in list(NULL, c(9.99, -50), c(999, 0.1 + 0.2), 0.3)) {
      correr <- function() .mlo_callar(perfilar_dbi(
        con, "lupa_cnf", fecha = "2026-01-15", max_celdas_muestra = 400L,
        sentinelas_numericos = declarado %||% c(-9, -99, -999, -9999, 999)
      ))
      ahora <- .cnf_publicado(correr())
      antes <- local({
        testthat::local_mocked_bindings(
          .decimal_sin_doble_dbi = function(...) FALSE, .package = "lupa"
        )
        .cnf_publicado(correr())
      })
      expect_identical(ahora, antes, info = paste(declarado, collapse = " "))
    }
  })
})

test_that("SQL Server no recorre la tabla dos veces por el mismo desvio", {
  .mlo_con_tablas("mssql", "lupa_cnf", function(con) {
    DBI::dbExecute(con, paste(
      "SELECT TOP (500) ROW_NUMBER() OVER (ORDER BY (SELECT NULL)) + CAST(40000000000 AS",
      "bigint) AS v INTO lupa_cnf FROM sys.all_columns"
    ))
    x <- .cnf_mandadas(perfilar_dbi(con, "lupa_cnf", fecha = "2026-01-15"))
    expect_identical(sum(grepl("STDEV(", x$sql, fixed = TRUE) &
                           grepl("lupa_cnf", x$sql, fixed = TRUE)), 1L)
    z <- x$valor$resumen_tabla
    expect_equal(z$columnas$desvio, stats::sd(1:500))
    fila <- z$sql[z$sql$metrica == "desvio", ]
    expect_identical(fila$estado, "calculado")
    expect_match(fila$motivo, "centrados en la media", fixed = TRUE)
  })
})
