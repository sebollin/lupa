# La mediana de una columna sin valores no nulos es `sin_valores` por cualquier
# camino. Por la via de dos consultas -la que usan PostgreSQL, MySQL y MariaDB
# con columnas de coma flotante-, con `metricas = "mediana"` el conteo llegaba
# de la prueba de magnitud y la mediana salia `no_disponible` "sin un valor";
# con `"validos"` al lado, `sin_valores`. El estado de una metrica no depende
# de los otros grupos que se piden.
testthat::skip_on_cran()

.mvd_perfil <- function(con, metricas) {
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", metricas = metricas, fecha = "2026-01-15",
    avisar_costo_distintos = FALSE, avisar_costo_moda = FALSE,
    avisar_costo_mediana = FALSE
  )))$resumen_tabla
}

.mvd_fila <- function(resumen, columna) {
  sql <- resumen$sql
  sql[sql$columna == columna & sql$metrica == "mediana", , drop = FALSE]
}

test_that("la mediana de una columna vacia por dos consultas no depende de validos", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(
    vacia = rep(NA_real_, 6), vacia_int = rep(NA_integer_, 6),
    x = c(1, 2, 3, NA, 5, 6)
  ))
  # SQLite resuelve la mediana con una forma escalar; sin ella ni la
  # consolidada, la tabla completa va por dos consultas, como en los servidores.
  sin_forma <- function(...) {
    list(disponible = FALSE, candidato = NULL, sondas = list(),
         motivo = "forma no disponible en esta prueba")
  }
  testthat::local_mocked_bindings(
    .sondar_mediana_consolidada_dbi = sin_forma,
    .sondar_mediana_escalar_dbi = sin_forma,
    .package = "lupa"
  )
  for (metricas in list("mediana", c("validos", "mediana"),
                        c("mediana", "desvio"), c("moda", "mediana"),
                        c("basicos", "mediana"))) {
    info <- paste(metricas, collapse = ",")
    r <- .mvd_perfil(con, metricas)
    fila_x <- .mvd_fila(r, "x")
    expect_identical(fila_x$estado, "calculado", info = info)
    expect_identical(fila_x$metodo, "dos_consultas", info = info)
    expect_equal(r$columnas$mediana[r$columnas$columna == "x"], 3, info = info)
    for (columna in c("vacia", "vacia_int")) {
      fila <- .mvd_fila(r, columna)
      expect_identical(fila$estado, "sin_valores", info = paste(info, columna))
      expect_identical(fila$motivo, "La columna no contiene valores no nulos.",
                       info = paste(info, columna))
      expect_true(is.na(r$columnas$mediana[r$columnas$columna == columna]),
                  info = paste(info, columna))
    }
  }
})
