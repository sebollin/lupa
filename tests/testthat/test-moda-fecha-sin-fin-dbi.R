# `infinity` es el "sin fecha de fin" de PostgreSQL y de DuckDB, y ninguno de los
# dos controladores lo entrega: DuckDB da el ultimo instante que cabe en el tipo
# (la moda salia `294247-01-10 04:00:54 UTC` o `5881580-07-11`) y RPostgres lee
# las letras como cifras (`63849-01-20`, y `3432-06-30` para `-infinity`). La moda
# es la celda que escribe el motor, por las dos vias. Tampoco se calla la de un
# ano de mas de cuatro cifras ni la de antes de Cristo, que `strptime()` no lee.
testthat::skip_on_cran()

.mff_resumen <- function(con, ...) {
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", fecha = "2026-01-15", avisar_costo_distintos = FALSE,
    avisar_costo_moda = FALSE, avisar_costo_mediana = FALSE, ...
  )))$resumen_tabla
}

.mff_vias <- list(
  sql = list(),
  agregados = list(universo = "muestra_motor", muestra_motor = 100L,
                   bloque_muestra = "solo_agregados"),
  leida = list(universo = "muestra_motor", muestra_motor = 100L,
               bloque_muestra = "con_muestra")
)

test_that("la moda de una fecha infinita, lejana o de antes de Cristo es la celda", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  valores <- c("infinity", "-infinity", "12000-05-06", "294246-12-31",
               "0045-03-15 (BC)", "0001-01-01", "9999-12-31")
  tipos <- c("DATE", "TIMESTAMP", "TIMESTAMPTZ")
  casos <- expand.grid(valor = valores, tipo = tipos, stringsAsFactors = FALSE)
  columnas <- paste0("c", seq_len(nrow(casos)))
  celda <- function(v, tipo) paste0("CAST('", v, "' AS ", tipo, ")")
  DBI::dbExecute(con, paste0("CREATE TABLE t (", paste(
    columnas, casos$tipo, collapse = ", "
  ), ")"))
  for (fila in 1:4) {
    v <- if (fila <= 2L) casos$valor else rep(c("2024-01-01", "2024-02-01")[fila - 2L],
                                              nrow(casos))
    DBI::dbExecute(con, paste0("INSERT INTO t VALUES (",
                               paste(celda(v, casos$tipo), collapse = ", "), ")"))
  }
  # Lo que R escribe de un ano que `strptime()` no lee.
  dia <- function(dias) format(as.Date(dias, origin = "1970-01-01"), "%Y-%m-%d")
  esperada <- c(
    infinity = "infinity", `-infinity` = "-infinity",
    `12000-05-06` = "12000-05-06", `294246-12-31` = "294246-12-31",
    `0045-03-15 (BC)` = dia(-735525), `0001-01-01` = dia(-719162),
    `9999-12-31` = "9999-12-31"
  )[casos$valor]
  con_hora <- casos$tipo != "DATE" & !grepl("infinity", casos$valor)
  esperada[con_hora] <- paste(esperada[con_hora], "00:00:00 UTC")
  for (via in names(.mff_vias)) {
    r <- do.call(.mff_resumen, c(list(con), .mff_vias[[via]]))
    expect_identical(r$columnas$moda, unname(esperada), info = via)
    expect_equal(as.numeric(r$columnas$frecuencia_moda), rep(2, nrow(casos)),
                 info = via)
    estados <- r$sql$estado[r$sql$metrica == "moda"]
    expect_true(all(estados %in% c("calculado", "estimado", "observado_muestra")),
                info = via)
  }
})

test_that("una fecha infinita empatada se ordena por el tiempo en las dos vias", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t (a DATE, b DATE, c TIMESTAMP)")
  DBI::dbExecute(con, paste(
    "INSERT INTO t VALUES",
    "('-infinity', 'infinity', 'infinity'), ('2024-01-01', '2024-01-01', '9999-12-31'),",
    "('-infinity', 'infinity', 'infinity'), ('2024-01-01', '2024-01-01', '9999-12-31')"
  ))
  for (via in names(.mff_vias)) {
    r <- do.call(.mff_resumen, c(list(con), .mff_vias[[via]]))
    expect_identical(r$columnas$moda, c(
      "-infinity", "2024-01-01", "9999-12-31 00:00:00 UTC"
    ), info = via)
  }
})

test_that("lo que RPostgres lee en lugar de un infinito no decide la moda", {
  testthat::local_mocked_bindings(
    .senas_conexion_dbi = function(conexion) conexion, .package = "lupa"
  )
  pg <- "pqconnection postgres"
  moda <- function(dias, escrito) {
    lupa:::.moda_instante_muestra_dbi(
      as.Date(dias, origin = "1970-01-01"), escrito, "date", pg
    )
  }
  # Dos `infinity` llegan con fechas distintas, y `-infinity` como el ano 3432.
  repetida <- moda(c(22600810, 22600853, 19723), c("infinity", "infinity", NA))
  expect_identical(repetida$moda, "infinity")
  expect_identical(repetida$frecuencia, 2L)
  empatada <- moda(c(534165, 19723, 534165, 19723),
                   c("-infinity", NA, "-infinity", NA))
  expect_identical(empatada$moda, "-infinity")
  # La muestra los pide escritos solo en los motores que los guardan.
  escrito <- function(motor) {
    lupa:::.instante_escrito_muestra_dbi(motor, "x", as.Date(character()), "date")
  }
  for (motor in c(pg, "duckdb_connection duckdb")) {
    expect_match(escrito(motor), "x > '9999-12-31'", fixed = TRUE, info = motor)
  }
  for (motor in c("mariadbconnection rmariadb", "microsoft sql server",
                  "sqliteconnection rsqlite")) {
    expect_null(escrito(motor), info = motor)
  }
})

test_that("el lector de la escritura del motor acepta cualquier ano", {
  leer <- lupa:::.leer_instante_motor_dbi
  dias <- c(-5000000, -735525, -719529, -719528, -719163, -719162, -1, 0, 19782,
            2932896, 2932897, 3663613, 5800000)
  partes <- as.POSIXlt(as.Date(dias, origin = "1970-01-01"), tz = "UTC")
  anio <- partes$year + 1900
  fecha <- sprintf("%04d-%02d-%02d", as.integer(ifelse(anio <= 0, 1 - anio, anio)),
                   partes$mon + 1L, partes$mday)
  antes <- anio <= 0
  duckdb <- leer(paste0(fecha, ifelse(antes, " (BC)", ""), " 12:30:45.250"))
  expect_equal(duckdb$segundos, dias * 86400 + 45045)
  expect_identical(unique(duckdb$fraccion), "25")
  postgres <- leer(paste0(fecha, " 09:30:45-03", ifelse(antes, " BC", "")))
  expect_equal(postgres$segundos, dias * 86400 + 45045)
  solo_dia <- leer(paste0(fecha, ifelse(antes, " BC", "")))
  expect_equal(solo_dia$segundos, dias * 86400)
  expect_false(any(solo_dia$con_hora))
  expect_identical(leer(c("infinity", "-infinity", "0000-00-00", "ayer", NA))$segundos,
                   c(Inf, -Inf, NA, NA, NA))
})
