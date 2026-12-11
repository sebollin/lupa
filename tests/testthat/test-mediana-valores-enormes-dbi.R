# La mediana de valores enormes es la misma pida lo que se pida, y nunca `Inf`.
# Con `x = 1.7e308, 1.7e308, 1.7e308, 1.6e308`, `metricas = c("basicos",
# "mediana")` promediaba las dos centrales con `AVG(v * 1.0)`: SQLite sumaba
# `1.7e308 + 1.7e308` y la mediana salia `Inf` calculada, mientras que pedida
# sola salia `1.7e308`. La forma es una, la que no desborda.
testthat::skip_on_cran()

test_that("la mediana de valores enormes no depende de los grupos pedidos", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("duckdb")
  grupos <- c("validos", "distintos", "moda", "basicos", "mediana", "desvio")
  pedidos <- unlist(lapply(1:5, function(k) {
    utils::combn(grupos, k, simplify = FALSE)
  }), recursive = FALSE)
  pedidos <- Filter(function(p) "mediana" %in% p, pedidos)
  leer <- function(con, metricas) {
    r <- suppressWarnings(suppressMessages(perfilar_dbi(
      con, "t", metricas = metricas, fecha = "2026-01-15",
      avisar_costo_distintos = FALSE, avisar_costo_moda = FALSE,
      avisar_costo_mediana = FALSE
    )))$resumen_tabla
    estado <- r$sql$estado[r$sql$columna == "x" & r$sql$metrica == "mediana"]
    list(valor = r$columnas$mediana[r$columnas$columna == "x"],
         estado = paste(sort(estado), collapse = "+"))
  }
  for (motor in c("sqlite", "duckdb")) {
    con <- if (motor == "sqlite") {
      DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    } else {
      DBI::dbConnect(duckdb::duckdb(), ":memory:")
    }
    DBI::dbWriteTable(con, "t", data.frame(
      x = c(1.7e308, 1.7e308, 1.7e308, 1.6e308, NA)
    ))
    completo <- leer(con, grupos)
    expect_identical(completo$estado, "calculado", info = motor)
    expect_equal(completo$valor, 1.7e308, info = motor)
    for (pedido in pedidos) {
      expect_identical(leer(con, pedido), completo,
                       info = paste(motor, paste(pedido, collapse = ",")))
    }
    if (motor == "duckdb") {
      DBI::dbDisconnect(con, shutdown = TRUE)
    } else {
      DBI::dbDisconnect(con)
    }
  }
})
