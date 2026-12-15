# Dos reglas que miran los mismos valores grandes y no se pisan:
# - el `AVG` infinito con los extremos finitos es la suma que desbordo, no una
#   columna que guarda infinitos, y la mediana promedia sus centrales con una
#   forma que no desborda (`.promedio_mediana_sql_dbi()`);
# - la guarda de 2^53 deja sin cifra lo que el doble no sostiene, y los hechos
#   de la columna (cuantos valores entran en las magnitudes) deciden el estado.
# Cada magnitud del motor es la de la memoria, o no se publica y dice por que.
testthat::skip_on_cran()

.pdp_magnitudes <- c("minimo", "maximo", "media", "mediana", "desvio",
                     "n_ceros", "n_negativos")

.pdp_dbi <- function(con, tabla, ...) {
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, tabla, fecha = "2026-01-15", cadenas_ausencia = "S/D",
    sentinelas_numericos = -999, avisar_costo_distintos = FALSE,
    avisar_costo_moda = FALSE, avisar_costo_mediana = FALSE, ...
  )))$resumen_tabla
}

.pdp_numeros <- data.frame(
  # La suma desborda y los extremos no.
  enorme = c(1.6e308, 1.65e308, 1.7e308, NA, NA, NA),
  # Desborda con los dos signos y con un cero.
  mixto = c(-1.7e308, 1.7e308, 1.6e308, 1.65e308, 0, NA),
  # El centinela declarado no entra, y lo que queda desborda.
  con_centinela = c(1.6e308, 1.65e308, 1.7e308, -999, -999, NA),
  # Solo centinelas: no hay valores que resumir.
  solo_centinela = c(-999, -999, -999, NA, NA, NA),
  # Desde 2^53 sin desbordar, en una columna de dobles.
  grande = c(2^53, 2^53 + 2, 2^60, 3, NA, NA),
  # Infinitos de verdad, con lo demas al borde del desborde.
  con_infinito = c(1.6e308, 1.7e308, Inf, NA, NA, NA)
)

.pdp_textos <- data.frame(
  enorme = rep(c("1.6e308", "1.65e308", "1.7e308"), 7L),
  entero_enorme = c(rep(paste0("17", strrep("0", 307L)), 4L),
                    as.character(1:17)),
  ancho = c("9007199254740993", "9007199254740995", as.character(1:19)),
  ancho_decimal = c("9007199254740993", "2.5", as.character(1:19)),
  ancho_no_finito = c("9007199254740993", "1e400", "Inf", as.character(1:18)),
  desborda_al_leer = c(paste0("1", strrep("0", 400L)), as.character(1:20)),
  stringsAsFactors = FALSE
)

.pdp_comparar <- function(con, tabla, memoria, info) {
  metricas <- list(
    todo = NULL, basicos = "basicos", mediana = "mediana", desvio = "desvio",
    sin_validos = c("basicos", "mediana", "desvio")
  )
  for (pedido in names(metricas)) {
    r <- do.call(.pdp_dbi, c(
      list(con, tabla),
      if (!is.null(metricas[[pedido]])) list(metricas = metricas[[pedido]])
    ))
    for (columna in memoria$columna) {
      for (campo in .pdp_magnitudes) {
        registro <- r$sql[r$sql$columna == columna & r$sql$metrica == campo, ]
        estado <- as.character(registro$estado)
        if (identical(estado, "no_solicitado")) next
        donde <- paste(info, pedido, columna, campo)
        valor <- as.numeric(r$columnas[[campo]][r$columnas$columna == columna])
        esperado <- as.numeric(memoria[[campo]][memoria$columna == columna])
        if (is.na(esperado)) {
          # Lo que la memoria no sostiene, el motor tampoco lo afirma.
          expect_true(is.na(valor), info = donde)
          expect_false(estado %in% c("calculado", "estimado"), info = donde)
          expect_true(nzchar(registro$motivo), info = donde)
        } else {
          expect_equal(valor, esperado, info = donde)
          expect_identical(estado, "calculado", info = donde)
        }
      }
    }
  }
}

test_that("el promedio que desborda y la guarda de 2^53 no se contradicen", {
  skip_if_not_installed("DBI")
  memoria <- function(d) suppressWarnings(suppressMessages(perfilar(
    d, fecha = "2026-01-15", cadenas_ausencia = "S/D",
    sentinelas_numericos = -999
  )))$columnas
  for (paquete in c("duckdb", "RSQLite")) {
    if (!requireNamespace(paquete, quietly = TRUE)) next
    con <- if (paquete == "duckdb") {
      DBI::dbConnect(duckdb::duckdb(), ":memory:")
    } else DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    DBI::dbWriteTable(con, "numeros", .pdp_numeros)
    DBI::dbWriteTable(con, "textos", .pdp_textos)
    .pdp_comparar(con, "numeros", memoria(.pdp_numeros),
                  paste(paquete, "numeros"))
    .pdp_comparar(con, "textos", memoria(.pdp_textos), paste(paquete, "textos"))
    if (paquete == "duckdb") DBI::dbDisconnect(con, shutdown = TRUE) else
      DBI::dbDisconnect(con)
  }
})
