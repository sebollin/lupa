# El valor y el estado de una metrica de `perfilar_dbi()` no dependen de que
# otros grupos de `metricas` se pidan al lado. Cada grupo pedido solo tiene que
# decir lo mismo que en el pedido completo. Antes no:
#
# - `"basicos"` sin `"validos"` publicaba `n_ceros = 0` y `n_negativos = 0`
#   `calculado` en una columna sin valores (`SUM(CASE ...)` da 0, no NULL);
# - `"distintos"` sin `"validos"` dejaba la tasa de una columna vacia
#   `no_disponible` en vez de `sin_valores`;
# - en DuckDB, `"mediana"` sola dejaba la de una columna vacia `no_disponible`;
# - `"moda"` sin `"validos"` ni `"distintos"` publicaba como moda el primero del
#   desempate de una columna donde ningun valor se repite.
testthat::skip_on_cran()

.msd_datos <- function() {
  data.frame(
    vacia = rep(NA_real_, 6L),
    vacia_entera = rep(NA_integer_, 6L),
    todos_distintos = c(-1, 3, -4, NA, 5, -10),
    texto_vacio = rep(NA_character_, 6L),
    texto_distinto = c("a", "b", "c", "d", NA, "e"),
    con_ceros = c(0, 0, 1, -2, NA, 0),
    stringsAsFactors = FALSE
  )
}

.msd_correr <- function(con, metricas) {
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", metricas = metricas, bloque_muestra = "solo_agregados",
    avisar_costo_distintos = FALSE, avisar_costo_moda = FALSE,
    avisar_costo_mediana = FALSE, proteger_datos_personales = FALSE
  )))
}

.msd_lectura <- function(resultado, columna, campo) {
  columnas <- resultado$resumen_tabla$columnas
  sql <- resultado$resumen_tabla$sql
  valor <- columnas[[campo]][columnas$columna == columna]
  estado <- sql$estado[sql$columna == columna & sql$metrica == campo]
  list(valor = as.character(valor), estado = sort(as.character(estado)))
}

test_that("cada grupo pedido solo dice lo mismo que en el pedido completo", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("duckdb")
  grupos <- c("validos", "distintos", "moda", "basicos", "mediana", "desvio")
  campos <- list(
    validos = c("n_validos", "n_faltantes", "prop_faltantes"),
    distintos = c("n_distintos", "tasa_distintos"),
    moda = c("moda", "frecuencia_moda"),
    basicos = c("minimo", "maximo", "media", "n_ceros", "n_negativos"),
    mediana = "mediana",
    desvio = "desvio"
  )
  pedidos <- c(as.list(grupos), list(
    c("distintos", "moda"), c("validos", "moda"), c("moda", "basicos"),
    c("basicos", "mediana"), c("distintos", "desvio")
  ))
  for (motor in c("sqlite", "duckdb")) {
    con <- if (motor == "sqlite") {
      DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    } else {
      DBI::dbConnect(duckdb::duckdb(), ":memory:")
    }
    DBI::dbWriteTable(con, "t", .msd_datos())
    completo <- .msd_correr(con, grupos)
    for (pedido in pedidos) {
      parcial <- .msd_correr(con, pedido)
      for (grupo in pedido) for (campo in campos[[grupo]]) {
        for (columna in names(.msd_datos())) {
          expect_identical(
            .msd_lectura(parcial, columna, campo),
            .msd_lectura(completo, columna, campo),
            info = paste(motor, paste(pedido, collapse = "+"), columna, campo)
          )
        }
      }
    }
    if (motor == "duckdb") DBI::dbDisconnect(con, shutdown = TRUE) else
      DBI::dbDisconnect(con)
  }
})

test_that("sin valores no hay ceros ni negativos contados, ni moda sin repetidos", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", .msd_datos())
  basicos <- .msd_correr(con, "basicos")
  for (campo in c("n_ceros", "n_negativos")) {
    lectura <- .msd_lectura(basicos, "vacia", campo)
    expect_identical(lectura$valor, NA_character_)
    expect_identical(lectura$estado, "sin_valores")
  }
  # La columna con valores sigue contando sus ceros.
  expect_identical(.msd_lectura(basicos, "con_ceros", "n_ceros")$valor, "3")
  moda <- .msd_correr(con, "moda")
  lectura <- .msd_lectura(moda, "todos_distintos", "moda")
  expect_identical(lectura$valor, NA_character_)
  expect_identical(lectura$estado, "no_aplica")
  # Una moda que se repite se sigue publicando.
  expect_identical(.msd_lectura(moda, "con_ceros", "moda")$valor, "0")
  distintos <- .msd_correr(con, "distintos")
  expect_identical(
    .msd_lectura(distintos, "texto_vacio", "tasa_distintos")$estado,
    "sin_valores"
  )
})
