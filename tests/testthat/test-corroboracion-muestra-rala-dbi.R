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

test_that("una muestra al azar que llega sin los valores de la tabla diverge", {
  skip_if_not_installed("DBI")
  con <- .cmr_con("duckdb")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # Cien faltantes en mil filas: la muestra perdida no tiene mas que la tabla.
  DBI::dbWriteTable(con, "t", data.frame(
    id = 1:1000, x = c(rep(NA, 100L), rep(c(5, 6, 6), 300L)),
    rala = c(5, 5, rep(NA, 998L))
  ))
  original <- .traer_consulta_dbi
  perder <- function(deja) function(...) {
    z <- original(...)
    if (is.data.frame(z) && nrow(z) > 1L && "x" %in% names(z)) {
      con_valor <- which(!is.na(z$x))
      z$x[con_valor[-seq_len(deja)]] <- NA
      if (!deja) z$x <- NA_real_
    }
    z
  }
  correr <- function(deja, ...) {
    if (!is.null(deja)) testthat::local_mocked_bindings(
      .traer_consulta_dbi = perder(deja), .package = "lupa"
    )
    suppressWarnings(suppressMessages(
      perfilar_dbi(con, "t", fecha = "2026-01-15", muestra = 40L, ...)
    ))
  }
  magnitudes <- paste0("x::", c(
    "media", "mediana", "minimo", "maximo", "desvio", "n_ceros", "n_negativos", "moda"
  ))
  sana <- correr(NULL, clave = "id")
  expect_gt(sum(!is.na(sana$perfil_muestra$columnas$media)), 1L)
  expect_identical(.cmr_divergen(sana), character())
  # Las filas las elige la huella de la clave: que no llegue ningun valor es
  # imposible por azar.
  expect_setequal(.cmr_divergen(correr(0L, clave = "id")), magnitudes)
  # Con uno solo, lo que falta es el desvio: la moda es ese valor.
  expect_identical(.cmr_divergen(correr(1L, clave = "id")), "x::desvio")
  # Las primeras cuarenta de un orden son todas nulas en la tabla misma.
  expect_identical(.cmr_divergen(correr(NULL, orden_muestra = "id")), character())
})

test_that("en SQLite la muestra por clave no es un sorteo y no acusa", {
  skip_if_not_installed("DBI")
  con <- .cmr_con("sqlite")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  n <- 20000L
  datos <- data.frame(id = 16000000 + seq_len(n), x = 5, y = 5)
  correr <- function() suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", fecha = "2026-01-15", muestra = 200L, clave = "id"
  )))
  # La seleccion no mira los valores: las filas que trae, y el tramo mas largo
  # sin ninguna, que es media tabla.
  DBI::dbWriteTable(con, "t", datos)
  r <- correr()
  sql <- r$perfil_muestra$meta$origen_dbi$muestreo$sql_muestra
  traidas <- sort(DBI::dbGetQuery(con, sql)$id) - 16000000
  expect_length(traidas, 200L)
  bordes <- c(0, traidas, n + 1)
  k <- which.max(diff(bordes))
  expect_gt(max(diff(bordes)), n * 0.4)
  # Una columna llena solo en ese tramo, y otra solo fuera de el.
  tramo <- seq(bordes[[k]] + 1, bordes[[k + 1L]] - 1)
  datos$x[-tramo] <- NA
  datos$y[tramo] <- NA
  DBI::dbWriteTable(con, "t", datos, overwrite = TRUE)
  r <- correr()
  columnas <- r$perfil_muestra$columnas
  expect_equal(columnas$n_faltantes[columnas$columna == "x"], 200)
  expect_equal(columnas$n_faltantes[columnas$columna == "y"], 0)
  expect_identical(.cmr_divergen(r), character())
})

test_that("una clave que se repite no es un sorteo y no acusa", {
  skip_if_not_installed("DBI")
  con <- .cmr_con("duckdb")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # Cincuenta filas por clave, y la columna con valores en una clave de cada
  # cinco: cien filas son dos claves, y suelen no traer ninguno.
  DBI::dbExecute(con, paste(
    "CREATE TABLE t AS SELECT (i // 50)::INTEGER AS id,",
    "CASE WHEN (i // 50) % 5 = 0 THEN i % 2 END AS x FROM range(0, 20000) r(i)"
  ))
  r <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", fecha = "2026-01-15", muestra = 100L, clave = "id"
  )))
  expect_null(r$perfil_muestra$meta$muestra_huella)
  expect_identical(.cmr_divergen(r), character())
})

test_that("solo el MD5 de una clave unica cuenta como sorteo", {
  con_huella <- function(funcion) {
    .muestra_por_md5_dbi(list(meta = list(muestra_huella = list(funcion_hash = funcion))))
  }
  # Las de `.funcion_hash_motor_dbi()`.
  motores <- c("postgresql", "duckdb", "mysql", "sqlserver", "sqlite")
  expect_identical(
    vapply(motores, function(m) con_huella(.funcion_hash_motor_dbi(m)), TRUE,
           USE.NAMES = FALSE),
    c(TRUE, TRUE, TRUE, TRUE, FALSE)
  )
  expect_false(.muestra_por_md5_dbi(list(meta = list())))
})

test_that("el azar decide con cuantos valores tiene la tabla", {
  perdida <- .muestra_sin_azar_que_explique_dbi
  # Cuarenta filas de mil, sin ningun valor: segun cuantos tiene la tabla.
  expect_true(perdida(0, 40, 900, 1000))
  expect_true(perdida(0, 40, 300, 1000))
  expect_false(perdida(0, 40, 100, 1000))
  expect_false(perdida(0, 40, 10, 1000))
  # Con cinco filas no alcanza, aunque la tabla tenga nueve de cada diez.
  expect_false(perdida(0, 5, 900, 1000))
  # La misma columna con la cantidad esperada de valores.
  expect_false(perdida(35, 40, 900, 1000))
  # Lo que no se sabe no acusa.
  expect_false(perdida(0, 40, NA, 1000))
  expect_false(perdida(0, 40, 0, 1000))
  expect_false(perdida(0, 40, 1200, 1000))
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
