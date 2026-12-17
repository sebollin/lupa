# Dos cosas que la corroboracion entre `resumen_tabla` y `perfil_muestra` decia mal:
# - un decimal que el doble no distingue junta celdas en la muestra, y salian tres
#   divergencias sin decir por que;
# - con una muestra parcial, un conteo imposible -una moda mas frecuente en la muestra
#   que en la tabla, o mas valores distintos- se daba por esperable del muestreo.
testthat::skip_on_cran()
skip_if_not_installed("duckdb")

.cpc_corroborar <- function(columna, valores, muestra = Inf, retocar = identity) {
  con <- .mlo_conectar("duckdb")
  on.exit(.mlo_desconectar(con), add = TRUE)
  DBI::dbExecute(con, paste("CREATE TABLE t (id INTEGER,", columna, ")"))
  DBI::dbExecute(con, paste0("INSERT INTO t SELECT i, ", valores, " FROM range(40) r(i)"))
  r <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", muestra = muestra, fecha = "2026-01-15"
  )))
  cobertura <- r$resumen_tabla$cobertura
  cobertura <- cobertura[cobertura$bloque == "corroboracion", ]
  nombre <- sub(" .*", "", columna)
  list(
    divergencias = cobertura$elemento[cobertura$estado == "divergencia"],
    # El motivo con que se declara cada metrica de la columna.
    anunciadas = r$resumen_tabla$meta$corroboracion_bloques$no_corroboradas,
    declaradas = length(unlist(strsplit(
      cobertura$elemento[cobertura$estado == "no_corroborada"], ", ", fixed = TRUE
    ))),
    motivo = function(metrica) {
      cobertura$motivo[grepl(paste0(nombre, "::", metrica), cobertura$elemento,
                             fixed = TRUE)]
    },
    tabla = r$resumen_tabla$columnas[2L, ], muestra = r$perfil_muestra$columnas[2L, ]
  )
}

test_that("juntar celdas al leer no es una divergencia, y se dice que fue eso", {
  ancho <- "99999999999999998.00 + i * 0.25"
  for (muestra in c(Inf, 20)) {
    r <- .cpc_corroborar("d DECIMAL(20,2)", ancho, muestra)
    expect_identical(as.numeric(r$tabla$frecuencia_moda), 1)
    expect_gt(as.numeric(r$muestra$frecuencia_moda), 1)
    expect_length(r$divergencias, 0L)
    expect_identical(r$anunciadas, r$declaradas)
    expect_match(r$motivo("frecuencia_moda"), "menos cifras de las que guarda",
                 fixed = TRUE)
  }
  # Con las cifras que el doble distingue no hay nada que declarar.
  r <- .cpc_corroborar("d DECIMAL(20,2)", "i * 0.25")
  expect_length(r$divergencias, 0L)
  expect_length(r$motivo("n_distintos"), 0L)
})

test_that("un conteo imposible en una muestra parcial no se atribuye al muestreo", {
  .saltar_con_duckdb_viejo()
  # `abc0` y `ABC0` son el mismo valor para el motor y dos para R.
  valores <- "CASE WHEN i % 2 = 0 THEN 'abc' ELSE 'ABC' END || CAST(i % 10 // 2 AS VARCHAR)"
  r <- .cpc_corroborar("s VARCHAR COLLATE NOCASE", valores, 20)
  expect_gt(as.numeric(r$muestra$n_distintos), as.numeric(r$tabla$n_distintos))
  expect_match(r$motivo("n_distintos"), "cotejamiento", fixed = TRUE)
  expect_false(any(grepl("esperable en una submuestra", r$motivo("n_distintos"))))
  # Sin nada que lo explique es una divergencia.
  comparar <- .cobertura_corroboracion_bloques_dbi
  testthat::local_mocked_bindings(
    .cobertura_corroboracion_bloques_dbi = function(resumen, perfil, ...) {
      if (is.list(perfil)) {
        perfil$columnas$n_distintos[[2L]] <- 41L
        perfil$columnas$n_faltantes[[2L]] <- 1L
      }
      comparar(resumen, perfil, ...)
    }, .package = "lupa"
  )
  r <- .cpc_corroborar("n INTEGER", "i % 7", 20)
  expect_setequal(r$divergencias, c("n::n_distintos", "n::n_faltantes"))
  expect_match(r$motivo("n_distintos"), "es imposible", fixed = TRUE)
})

test_that("lo que el motor desmiente en un decimal ancho no se afirma en la muestra", {
  con <- .mlo_conectar("duckdb")
  on.exit(.mlo_desconectar(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t (a INTEGER, d DECIMAL(20,2))")
  DBI::dbExecute(con, paste(
    "INSERT INTO t VALUES (1, 99999999999999998.25), (1, 99999999999999998.50)"
  ))
  perfil <- function(...) suppressWarnings(suppressMessages(
    perfilar_dbi(con, "t", fecha = "2026-01-15", ...)
  ))$perfil_muestra
  for (via in list(list(), list(universo = "muestra_motor", muestra_motor = 100))) {
    info <- paste(names(via), collapse = " ")
    r <- do.call(perfil, via)
    expect_equal(r$general$filas_duplicadas, 0, info = info)
    de_d <- r$hallazgos$tipo_hallazgo[r$hallazgos$columna %in% c("d", NA)]
    expect_false(any(c("constante", "filas_duplicadas") %in% de_d), info = info)
    expect_true("constante" %in% r$cobertura_diagnosticos$diagnostico, info = info)
  }
  # Si el motor cuenta lo mismo, se afirma.
  DBI::dbExecute(con, "UPDATE t SET d = 99999999999999998.25")
  r <- perfil()
  expect_equal(r$general$filas_duplicadas, 1)
  expect_true(all(c("constante", "filas_duplicadas") %in% r$hallazgos$tipo_hallazgo))
})
