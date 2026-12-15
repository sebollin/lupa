# Con `muestra = k`, una columna rala puede llegar sin ningun valor, con uno solo
# o sin ninguno repetido: la muestra no tiene media, desvio ni moda que publicar.
# La corroboracion lo declaraba `divergencia` -"uno de los caminos no produjo un
# valor utilizable"-: nueve falsas sobre 5.000 filas con dos columnas ralas. Es
# muestreo. Lo que las cuentas de la muestra no explican sigue siendo divergencia.
testthat::skip_on_cran()

.cmr_perfil <- function(con, ...) {
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", fecha = "2026-01-15", clave = "id", ...
  )))
}

.cmr_divergen <- function(r) {
  cobertura <- r$resumen_tabla$cobertura
  cobertura$elemento[cobertura$bloque == "corroboracion" &
                       cobertura$estado == "divergencia"]
}

.cmr_con <- function(motor) {
  if (motor == "sqlite") {
    skip_if_not_installed("RSQLite")
    DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  } else {
    skip_if_not_installed("duckdb")
    DBI::dbConnect(.duckdb_prueba(), dbdir = ":memory:")
  }
}

.cmr_datos <- function(semilla, n = 400L) {
  set.seed(semilla)
  ralo <- function(k, valores) {
    x <- valores[rep(NA_integer_, n)]
    x[sample.int(n, k)] <- sample(valores, k, TRUE)
    x
  }
  data.frame(
    id = seq_len(n), comun = sample(1:9, n, TRUE),
    cinco = ralo(5L, c(10, 20, 30, 40)), dos = ralo(2L, c(-1.5, 0)),
    veinte = ralo(20L, 1:3), nota = ralo(6L, c("x", "y")),
    unico = sample.int(10L * n, n), texto = sprintf("c%04d", sample.int(n)),
    repetido = sample(c("a", "b", NA), n, TRUE),
    dia = ralo(8L, as.Date("2024-01-01") + 0:3), stringsAsFactors = FALSE
  )
}

test_that("lo que la muestra no trajo con que calcular no es una divergencia, y se cuenta", {
  skip_if_not_installed("DBI")
  for (motor in c("sqlite", "duckdb")) {
    con <- .cmr_con(motor)
    contadas <- 0
    for (semilla in 1:4) {
      DBI::dbWriteTable(con, "t", .cmr_datos(semilla), overwrite = TRUE)
      for (muestra in c(5L, 40L, 150L)) {
        r <- .cmr_perfil(con, muestra = muestra)
        meta <- r$resumen_tabla$meta$corroboracion_bloques
        etiqueta <- paste(motor, semilla, muestra)
        expect_identical(.cmr_divergen(r), character(), label = etiqueta)
        expect_identical(meta$divergencias, 0L, label = etiqueta)
        # Cada `NA` de la muestra que el resumen si tiene esta en las no
        # corroboradas, con su nombre.
        muestra_col <- r$perfil_muestra$columnas
        resumen <- r$resumen_tabla$columnas
        faltan <- unlist(lapply(c("media", "minimo", "desvio", "n_ceros", "moda"), function(m) {
          k <- match(resumen$columna, muestra_col$columna)
          paste0(resumen$columna, "::", m)[!is.na(resumen[[m]]) & is.na(muestra_col[[m]][k])]
        }))
        cobertura <- r$resumen_tabla$cobertura
        dichas <- unlist(strsplit(
          cobertura$elemento[cobertura$estado == "no_corroborada"], ", ", fixed = TRUE
        ))
        comparadas <- setdiff(faltan, paste(
          meta$no_comparadas$columna, meta$no_comparadas$metrica, sep = "::"
        ))
        expect_identical(setdiff(comparadas, dichas), character(), label = etiqueta)
        expect_equal(meta$no_corroboradas, length(dichas), label = etiqueta)
        contadas <- contadas + length(comparadas)
        if (length(comparadas)) {
          expect_true(any(grepl("no trajo con qu", cobertura$motivo, fixed = TRUE)),
                      label = etiqueta)
        }
      }
    }
    expect_gt(contadas, 50)
    if (motor == "duckdb") DBI::dbDisconnect(con, shutdown = TRUE) else DBI::dbDisconnect(con)
  }
})

test_that("un NA que la muestra no explica sigue siendo una divergencia, y al reves tambien", {
  skip_if_not_installed("DBI")
  con <- .cmr_con("sqlite")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", .cmr_datos(1L))
  r <- .cmr_perfil(con, muestra = 40L)
  corroborar <- function(cambiar) {
    z <- cambiar(r)
    salida <- .cobertura_corroboracion_bloques_dbi(z$resumen_tabla, z$perfil_muestra)
    salida$cobertura$elemento[salida$cobertura$estado == "divergencia"]
  }
  expect_identical(corroborar(identity), character())
  fila <- function(z, columna) match(columna, z$columna)
  # La muestra trajo cuarenta valores de `comun`: nada explica que falte.
  for (metrica in c("media", "mediana", "minimo", "maximo", "desvio", "n_ceros",
                    "n_negativos", "moda")) {
    sin_muestra <- corroborar(function(z) {
      z$perfil_muestra$columnas[[metrica]][fila(z$perfil_muestra$columnas, "comun")] <- NA
      z
    })
    expect_identical(sin_muestra, paste0("comun::", metrica), label = metrica)
    sin_resumen <- corroborar(function(z) {
      z$resumen_tabla$columnas[[metrica]][fila(z$resumen_tabla$columnas, "comun")] <- NA
      z
    })
    expect_identical(sin_resumen, paste0("comun::", metrica), label = metrica)
  }
  # Un conteo que siempre existe no se explica por una muestra vacia.
  for (metrica in c("n_distintos", "n_faltantes", "frecuencia_moda")) {
    expect_true(paste0("dos::", metrica) %in% corroborar(function(z) {
      z$perfil_muestra$columnas[[metrica]][fila(z$perfil_muestra$columnas, "dos")] <- NA
      z
    }), label = metrica)
  }
  # Un controlador que entrega nula una columna llena: la muestra "no trajo
  # valores", pero la tabla no tiene tantos faltantes. No es una submuestra suya.
  perdida <- corroborar(function(z) {
    k <- fila(z$perfil_muestra$columnas, "comun")
    p <- z$perfil_muestra$columnas
    p$n_faltantes[k] <- p$n[k]
    p$n_distintos[k] <- 0L
    for (m in c("media", "mediana", "minimo", "maximo", "desvio", "moda")) p[[m]][k] <- NA
    z$perfil_muestra$columnas <- p
    z
  })
  expect_setequal(perdida, paste0("comun::", c(
    "media", "mediana", "minimo", "maximo", "desvio", "moda"
  )))
})

test_that("un presente que el resumen excluye no es un valor con que calcular", {
  skip_if_not_installed("DBI")
  # 380 filas sin dato y 20 con valor: un centinela declarado, un infinito, un
  # `NaN` y los dos juntos. Las primeras cuarenta no traen ninguno.
  con <- .cmr_con("duckdb")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, paste(
    "CREATE TABLE t AS SELECT i AS id, CASE WHEN i < 381 THEN -999 ELSE i END AS centinela,",
    "CASE WHEN i < 381 THEN 'Infinity'::DOUBLE ELSE i END AS infinito,",
    "CASE WHEN i < 381 THEN 'NaN'::DOUBLE ELSE i END AS nan,",
    "CASE WHEN i < 200 THEN -999 WHEN i < 381 THEN 'NaN'::DOUBLE ELSE i END AS junto",
    "FROM range(1, 401) r(i)"
  ))
  divergen <- function(...) .cmr_divergen(suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", fecha = "2026-01-15", muestra = 40L, sentinelas_numericos = -999, ...
  ))))
  expect_identical(divergen(orden_muestra = "id"), character())
  expect_identical(divergen(clave = "id"), character())
  # Si la muestra si trajo un valor, un `NA` no se explica.
  columnas <- data.frame(
    columna = c("todos", "uno"), n = 40, n_aplicables = 40, n_faltantes = 0,
    n_distintos = c(1, 2), n_valores_excluidos_resumen = c(40, 39), n_nan = 0
  )
  explicado <- function(metrica, columna) {
    .na_explicado_por_muestra_dbi(metrica, columnas, columna)
  }
  expect_true(explicado("media", "todos"))
  expect_false(explicado("media", "uno"))
  expect_true(explicado("desvio", "uno"))
})

test_that("que un NA se explique lo deciden las cuentas de la muestra", {
  columnas <- data.frame(
    columna = c("vacia", "uno", "distintos", "repetidos", "infinita"), n = 6, n_aplicables = 6,
    n_faltantes = c(6, 5, 3, 2, 5), n_distintos = c(0, 1, 3, 2, 1),
    n_infinito_positivo = c(0, 0, 0, 0, 1), n_infinito_negativo = 0
  )
  explica <- function(metrica) {
    columnas$columna[vapply(columnas$columna, function(columna) {
      .na_explicado_por_muestra_dbi(metrica, columnas, columna)
    }, logical(1L))]
  }
  for (metrica in c("media", "mediana", "minimo", "maximo", "n_ceros", "n_negativos")) {
    expect_identical(explica(metrica), c("vacia", "infinita"), info = metrica)
  }
  expect_identical(explica("desvio"), c("vacia", "uno", "infinita"))
  expect_identical(explica("moda"), c("vacia", "uno", "distintos", "infinita"))
  for (metrica in c("n_distintos", "n_faltantes", "frecuencia_moda")) {
    expect_identical(explica(metrica), character(), info = metrica)
  }
})
