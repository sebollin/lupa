# Un `AVG` que desborda el doble no dice que la columna guarde infinitos: con
# `1.6e308`, `1.65e308` y `1.7e308` el motor devuelve `Inf` de promedio y
# minimo y maximo finitos. Leido como columna con infinitos, pedir `basicos`
# dejaba `no_disponible` el minimo, el maximo, los conteos, la mediana y el
# desvio, que pedidos sin `basicos` salian calculados. El desborde de la media
# solo afecta a la media, que se pide escalada. Una columna que de verdad
# guarda un infinito sigue sin publicar sus magnitudes.
testthat::skip_on_cran()

.mdd_perfil <- function(con, metricas) {
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", metricas = metricas, fecha = "2026-01-15",
    avisar_costo_distintos = FALSE, avisar_costo_moda = FALSE,
    avisar_costo_mediana = FALSE
  )))$resumen_tabla
}

.mdd_celda <- function(resumen, columna, metrica) {
  sql <- resumen$sql
  estado <- sql$estado[sql$columna == columna & sql$metrica == metrica]
  columnas <- resumen$columnas
  list(valor = columnas[[metrica]][columnas$columna == columna],
       estado = paste(sort(estado), collapse = "+"))
}

test_that("el promedio que desborda no arrastra a las demas metricas", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("duckdb")
  d <- data.frame(
    extremos = c(1.6e308, 1.65e308, 1.7e308, NA),
    con_infinito = c(1, 2, Inf, NA)
  )
  metricas_grupo <- list(
    basicos = c("minimo", "maximo", "media", "n_ceros", "n_negativos"),
    mediana = "mediana", desvio = "desvio"
  )
  pedidos <- list("basicos", "mediana", "desvio", c("basicos", "mediana"),
                  c("basicos", "desvio"), c("mediana", "desvio"),
                  c("basicos", "mediana", "desvio"))
  for (motor in c("sqlite", "duckdb")) {
    con <- if (motor == "sqlite") {
      DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    } else {
      DBI::dbConnect(duckdb::duckdb(), ":memory:")
    }
    DBI::dbWriteTable(con, "t", d)
    completo <- .mdd_perfil(con, names(metricas_grupo))
    for (metrica in unlist(metricas_grupo)) {
      expect_identical(.mdd_celda(completo, "extremos", metrica)$estado,
                       "calculado", info = paste(motor, metrica))
    }
    expect_equal(.mdd_celda(completo, "extremos", "media")$valor, 1.65e308,
                 tolerance = 1e-12, info = motor)
    expect_equal(.mdd_celda(completo, "extremos", "mediana")$valor, 1.65e308,
                 tolerance = 1e-12, info = motor)
    expect_equal(.mdd_celda(completo, "extremos", "desvio")$valor, 5e306,
                 tolerance = 1e-9, info = motor)
    expect_identical(.mdd_celda(completo, "extremos", "minimo")$valor, 1.6e308,
                     info = motor)
    expect_identical(.mdd_celda(completo, "extremos", "maximo")$valor, 1.7e308,
                     info = motor)
    for (pedido in pedidos) {
      parcial <- .mdd_perfil(con, pedido)
      for (metrica in unlist(metricas_grupo[pedido])) {
        expect_identical(.mdd_celda(parcial, "extremos", metrica),
                         .mdd_celda(completo, "extremos", metrica),
                         info = paste(motor, paste(pedido, collapse = ","), metrica))
      }
    }
    # La columna que guarda un infinito no se confunde con un desborde.
    for (metrica in c("minimo", "maximo", "media")) {
      expect_false(identical(.mdd_celda(completo, "con_infinito", metrica)$estado,
                             "calculado") &&
                     !is.finite(.mdd_celda(completo, "con_infinito", metrica)$valor),
                   info = paste(motor, metrica))
    }
    if (motor == "duckdb") {
      DBI::dbDisconnect(con, shutdown = TRUE)
    } else {
      DBI::dbDisconnect(con)
    }
  }
})
