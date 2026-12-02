# Un objeto de `perfilar_dbi()` contra un perfil en memoria que muestreo: lo que
# la muestra en memoria no puede probar sigue la misma regla que entre dos
# perfiles en memoria. El objeto de la base entra con su perfil de muestra, que
# leyo `muestra_efectiva` de las `filas_totales_fuente` de su tabla.

# Con esta semilla, la muestra de 100 filas en memoria infiere `doble` para `m`
# y la tabla entera, `texto` (el 79 % de sus valores son numeros).
.mixta_tabla <- function(semilla = 2L, n = 1000L) {
  set.seed(semilla)
  m <- sample(c("N/D", "s/d", "sin dato"), n, TRUE)
  i <- sample.int(n, round(n * 0.79))
  m[i] <- sprintf("%.1f", runif(length(i), 10, 60))
  v <- round(runif(n, 90, 110), 1)
  v[1:3] <- c(900, 950, 1000)
  data.frame(id = seq_len(n), m = m, v = v, stringsAsFactors = FALSE)
}

.mixta_perfil <- function(datos, fecha, muestra) {
  suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.POSIXct(fecha, tz = "UTC"), muestra = muestra,
    analizar_dependencias = FALSE, nombre = "t"
  )))
}

.mixta_dbi <- function(con, tabla, fecha) {
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, tabla, fecha = as.POSIXct(fecha, tz = "UTC"),
    analizar_dependencias = FALSE
  )))
}

.mixta_comparar <- function(a, b) {
  as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
}

.mixta_conexiones <- function() {
  conexiones <- list()
  if (requireNamespace("duckdb", quietly = TRUE)) {
    conexiones$duckdb <- function() {
      DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), dbdir = ":memory:")
    }
  }
  if (requireNamespace("RSQLite", quietly = TRUE)) {
    conexiones$sqlite <- function() DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  }
  conexiones
}

.mixta_cerrar <- function(con) {
  if (inherits(con, "duckdb_connection")) {
    DBI::dbDisconnect(con, shutdown = TRUE)
  } else {
    DBI::dbDisconnect(con)
  }
}

test_that("una tabla de la base leida entera contra su muestra en memoria no publica lo que la muestra decidio", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  conexiones <- .mixta_conexiones()
  skip_if(!length(conexiones), "sin duckdb ni RSQLite")
  datos <- .mixta_tabla()
  for (motor in names(conexiones)) {
    con <- conexiones[[motor]]()
    DBI::dbWriteTable(con, "t", datos)
    base <- .mixta_dbi(con, "t", "2026-01-01")
    muestra <- .mixta_perfil(datos, "2026-02-01", 100L)
    entera <- .mixta_perfil(datos, "2026-02-01", Inf)
    # El dato: la base leyo la tabla entera, la muestra infiere otro tipo.
    expect_identical(base$perfil_muestra$meta$muestra_efectiva, 1000)
    tipo <- function(p) {
      as.character(p$columnas$tipo_inferido[p$columnas$columna == "m"])
    }
    expect_false(identical(tipo(base$perfil_muestra), tipo(muestra)), info = motor)
    # La verdad, las dos lecturas enteras: nada cambio en `m`.
    verdad <- .mixta_comparar(base, entera)
    expect_false(any(verdad$columna %in% "m"), info = motor)
    r <- .mixta_comparar(base, muestra)
    en_m <- r[r$columna %in% "m", , drop = FALSE]
    expect_gt(nrow(en_m), 0L)
    expect_true(all(as.character(en_m$cambio) == "no_comparable"), info = motor)
    # La fila `muestra` declara las dos lecturas.
    fila <- r[r$aspecto == "muestra", , drop = FALSE]
    expect_identical(nrow(fila), 1L)
    expect_identical(c(fila$valor_anterior, fila$valor_actual), c("1000", "100"))
    # Al reves: la muestra en memoria es la anterior.
    previa <- .mixta_perfil(datos, "2025-12-01", 100L)
    r2 <- .mixta_comparar(previa, base)
    en_m2 <- r2[r2$columna %in% "m", , drop = FALSE]
    expect_gt(nrow(en_m2), 0L)
    expect_false(any(as.character(en_m2$cambio) %in% c("resuelto", "modificado")),
                 info = motor)
    .mixta_cerrar(con)
  }
})

test_that("lo que se calcula sobre la columna entera se sigue afirmando en la comparacion mixta", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  conexiones <- .mixta_conexiones()
  skip_if(!length(conexiones), "sin duckdb ni RSQLite")
  datos <- .mixta_tabla()
  limpio <- datos
  limpio$v[1:3] <- 100
  for (motor in names(conexiones)) {
    con <- conexiones[[motor]]()
    DBI::dbWriteTable(con, "t", datos)
    base <- .mixta_dbi(con, "t", "2026-01-01")
    # Los atipicos de `v` se calculan sobre la columna entera y su tipo no sale
    # de la muestra: que se arreglaran se afirma aunque la memoria muestree.
    r <- .mixta_comparar(base, .mixta_perfil(limpio, "2026-02-01", 100L))
    fila <- r[r$aspecto == "hallazgo" & r$columna %in% "v" &
                r$valor_anterior %in% "outliers", , drop = FALSE]
    expect_identical(as.character(fila$cambio), "resuelto", info = motor)
    # Y con la memoria entera, la comparacion es la de siempre: sin fila
    # `muestra`.
    r2 <- .mixta_comparar(base, .mixta_perfil(datos, "2026-02-01", Inf))
    expect_false(any(r2$aspecto == "muestra"), info = motor)
    .mixta_cerrar(con)
  }
})
