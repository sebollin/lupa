# Dos cosas que la columna no tiene y no hay que confundir:
# - `c(-Inf, Inf, NA)` tiene dos valores y ninguno finito. Que los extremos
#   queden `sin_valores` por falta de valores FINITOS no dice que la columna este
#   vacia: con `metricas = c("moda", "basicos")` la moda de los polos salia
#   `sin_valores`, y con `"validos"` al lado `no_aplica`. La mediana queda
#   `sin_valores` con el motivo de los finitos, como `perfilar()`
#   (`sin_valores_utilizables`).
# - Con `max_consultas` agotado mientras `medir_dbi()` lee columna por columna
#   una tabla con un tipo que R no lee, el motivo es el presupuesto, no que la
#   tabla no esta disponible.
testthat::skip_on_cran()

test_that("la moda de los polos es la misma pida lo que se pida", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("duckdb")
  d <- data.frame(polos = c(-Inf, Inf, NA, NA), uno = c(1, 2, 2, 3))
  for (motor in c("sqlite", "duckdb")) {
    con <- if (motor == "sqlite") {
      DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    } else {
      DBI::dbConnect(duckdb::duckdb(), ":memory:")
    }
    DBI::dbWriteTable(con, "t", d)
    for (pedido in list(
      c("validos", "distintos", "moda", "basicos", "mediana", "desvio"),
      c("moda", "basicos"), "moda", c("distintos", "moda", "basicos")
    )) {
      sql <- suppressWarnings(suppressMessages(perfilar_dbi(
        con, "t", metricas = pedido, fecha = "2026-01-15",
        avisar_costo_distintos = FALSE, avisar_costo_moda = FALSE,
        avisar_costo_mediana = FALSE
      )))$resumen_tabla$sql
      info <- paste(motor, paste(pedido, collapse = "+"))
      expect_identical(
        sql$estado[sql$columna == "polos" & sql$metrica == "moda"],
        "no_aplica", info = info
      )
      if ("mediana" %in% pedido) {
        fila <- sql$columna == "polos" & sql$metrica == "mediana"
        expect_identical(sql$estado[fila], "sin_valores", info = info)
        expect_true(startsWith(
          sql$motivo[fila], "La columna no contiene valores finitos"
        ), info = info)
      }
    }
    if (motor == "duckdb") DBI::dbDisconnect(con, shutdown = TRUE) else
      DBI::dbDisconnect(con)
  }
})

test_that("con el presupuesto agotado medir_dbi() dice que se agoto, no que falta la tabla", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t (id INTEGER, x BIT, y VARINT)")
  DBI::dbExecute(con, "INSERT INTO t VALUES (1, '01', 12345), (2, NULL, NULL), (NULL, '11', 9)")
  modelo_id <- modelo(instanciar(
    especializar(metricas_nucleo()$NoNulo, "nn_id"), "t", "id"
  ))
  for (tope in c(4L, 6L, 8L)) {
    medida <- suppressWarnings(medir_dbi(
      modelo_id, con, fecha = "2026-01-15", max_consultas = tope,
      id_medicion = "m"
    ))
    cobertura <- attr(medida, "cobertura_metricas")
    expect_true(NROW(cobertura) >= 1L, info = tope)
    expect_false(any(grepl("no est\u00e1 disponible", cobertura$motivo,
                           fixed = TRUE)), info = tope)
    expect_true(any(grepl("max_consultas", cobertura$motivo, fixed = TRUE)),
                info = tope)
  }
  # Sin tope se mide.
  medida <- suppressWarnings(medir_dbi(modelo_id, con, fecha = "2026-01-15",
                                       id_medicion = "m"))
  expect_identical(as.numeric(medida$numerador), 2)
})
