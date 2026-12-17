# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

# Los duplicados y las cifras de una regla que lee un texto con ausencia declarada
# no dependen de que argumento dejo la muestra en una parte de la tabla.

tabla_topes <- function() {
  i <- 0:239
  data.frame(
    k = c("s/d", "S/D", "ok", "no", "\u00a0s/d")[i %% 5 + 1],
    g = c("s/d", "a", "b")[(i %/% 5) %% 3 + 1], x = (i %/% 3) %% 5 + 1
  )
}

test_that("ningun tope de la muestra cambia los duplicados ni las cifras de una regla", {
  skip_if_not_installed("DBI")
  d <- tabla_topes()
  args <- function(lee) {
    list(cadenas_ausencia = "s/d",
         aplicabilidad = if (lee == "g") list(x = ~ !is.na(g)) else
           list(x = ~ !is.na(k)))
  }
  recortes <- list(
    list(), list(max_celdas_muestra = 60), list(max_bytes_muestra = 4000),
    list(muestra = 30), list(muestra = 30, max_celdas_muestra = 60),
    list(muestra = 1000, max_celdas_muestra = 60),
    list(max_celdas_muestra = 60, columnas_opcionales = "k")
  )
  for (motor in c("RSQLite", "duckdb")) {
    if (!requireNamespace(motor, quietly = TRUE)) next
    con <- if (motor == "RSQLite") {
      DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    } else DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
    DBI::dbWriteTable(con, "t", d)
    for (lee in c("g", "k")) {
      memoria <- suppressWarnings(do.call(perfilar, c(list(d), args(lee))))
      for (recorte in recortes) {
        caso <- paste(motor, lee, paste(names(recorte), unlist(recorte),
                                        collapse = " "))
        a <- c(list(con, "t"), args(lee), recorte)
        plan <- suppressWarnings(suppressMessages(
          do.call(plan_perfilado_dbi, a)
        ))
        p <- suppressWarnings(suppressMessages(do.call(perfilar_dbi, a)))
        meta <- p$resumen_tabla$meta
        expect_equal(
          as.numeric(meta$duplicados_exactos$filas_duplicadas),
          as.numeric(memoria$general$filas_duplicadas), info = caso
        )
        expect_identical(meta$duplicados_exactos$fuente,
                         "sql_groupby_canonico", info = caso)
        # `g` escribe su ausencia de la forma corriente; `k`, tambien de otras.
        sql <- p$resumen_tabla$sql
        media <- sql[sql$columna == "x" & sql$metrica == "media", ]
        if (lee == "g" || !length(recorte)) {
          expect_identical(media$estado, "calculado", info = caso)
          expect_equal(
            p$resumen_tabla$columnas$media[3], memoria$columnas$media[3],
            info = caso
          )
        } else if (!"columnas_opcionales" %in% names(recorte)) {
          expect_identical(media$estado, "no_disponible", info = caso)
          expect_match(media$motivo, "de una forma que el SQL no reconoce",
                       fixed = TRUE, info = caso)
          expect_false(any(grepl("no ley\u00f3 enteros sus",
                                 p$cobertura$motivo, fixed = TRUE)), info = caso)
        }
        # Lo que se lee de mas esta en el plan y la corrida lo dice.
        consultas <- meta$consultas
        expect_identical(consultas$conciliacion$estado, "conciliado", info = caso)
        emitidas <- as.numeric(consultas$emitidas)
        expect_gte(emitidas, as.numeric(attr(plan, "total_minimo")))
        expect_lte(emitidas, as.numeric(attr(plan, "total_maximo")))
      }
    }
    if (motor == "RSQLite") DBI::dbDisconnect(con) else
      DBI::dbDisconnect(con, shutdown = TRUE)
  }
})

conexion_topes <- function(motor) {
  testthat::skip_if_not_installed("DBI")
  testthat::skip_if_not_installed(if (motor == "sqlite") "RSQLite" else motor)
  if (motor == "sqlite") DBI::dbConnect(RSQLite::SQLite(), ":memory:") else
    DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), ":memory:")
}

cerrar_topes <- function(con, motor) {
  if (motor == "sqlite") DBI::dbDisconnect(con) else
    DBI::dbDisconnect(con, shutdown = TRUE)
}

perfil_topes <- function(con, ...) {
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", fecha = "2026-01-15", analizar_dependencias = FALSE, ...
  )))$resumen_tabla
}

media_topes <- function(r, columna = "x") {
  list(
    valor = r$columnas$media[r$columnas$columna == columna],
    estado = r$sql$estado[r$sql$columna == columna & r$sql$metrica == "media"],
    conciliacion = r$meta$consultas$conciliacion$estado
  )
}

test_that("que textos estan confirmados no depende de que haya duplicados por contar", {
  for (motor in c("sqlite", "duckdb")) {
    con <- conexion_topes(motor)
    d <- tabla_topes()
    # `a` lo lee el resumen; `b`, opcional, la lectura aparte.
    d$a <- d$g
    d$b <- rep(c("x", "y", "s/d", "z"), 60)
    if (motor == "sqlite") {
      # Con una columna binaria las filas duplicadas no se cuentan en el motor.
      d$bin <- I(lapply(seq_len(nrow(d)), function(i) as.raw(i %% 3)))
    }
    DBI::dbWriteTable(con, "t", d)
    sin_binaria <- d[setdiff(names(d), "bin")]
    casos <- list(
      sin_duplicados = list(metricas = c("validos", "basicos"),
                            aplicabilidad = list(x = ~ !is.na(g))),
      por_omision = list(aplicabilidad = list(x = ~ !is.na(g))),
      dos_textos = list(aplicabilidad = list(x = ~ !is.na(a) & !is.na(b)),
                        columnas_opcionales = "b")
    )
    for (caso in names(casos)) {
      memoria <- suppressWarnings(perfilar(
        sin_binaria, cadenas_ausencia = "s/d", analizar_dependencias = FALSE,
        aplicabilidad = casos[[caso]]$aplicabilidad
      ))$columnas
      for (recorte in list(
        list(), list(muestra = 30), list(max_celdas_muestra = 70),
        list(max_bytes_muestra = 6000), list(muestra = 1000)
      )) {
        info <- paste(motor, caso, paste(names(recorte), unlist(recorte)))
        m <- media_topes(do.call(perfil_topes, c(
          list(con, cadenas_ausencia = "s/d"), casos[[caso]], recorte
        )))
        expect_identical(m$estado, "calculado", info = info)
        expect_equal(m$valor, memoria$media[memoria$columna == "x"], info = info)
        expect_identical(m$conciliacion, "conciliado", info = info)
      }
    }
    cerrar_topes(con, motor)
  }
})

test_that("el plan cierra cuando una muestra finita lee la tabla entera", {
  for (motor in c("sqlite", "duckdb")) {
    con <- conexion_topes(motor)
    DBI::dbWriteTable(con, "t", data.frame(
      t = c("s/d", "a", NA, "b", "c"), g = c("u", "u", "u", "v", "v"),
      y = c(1, 2, 1, 4, 5)
    ))
    # Ningun lector temprano: el texto tiene su regla, o es opcional.
    for (args in list(
      list(cadenas_ausencia = "s/d", aplicabilidad = list(t = ~ !is.na(g))),
      list(cadenas_ausencia = "s/d", columnas_opcionales = "t"),
      list(sentinelas_numericos = -999, columnas_opcionales = "t")
    )) {
      r <- do.call(perfil_topes, c(list(con, muestra = 10), args))
      expect_identical(r$meta$consultas$conciliacion$estado, "conciliado",
                       info = motor)
      expect_identical(r$meta$duplicados_exactos$estado, "calculado")
    }
    cerrar_topes(con, motor)
  }
})

test_that("si la tabla cambia, lo que se leyo despues no confirma ni cuenta nada", {
  testthat::skip_if_not_installed("RSQLite")
  # El ultimo: de un texto con su propia regla, la cuenta de disfrazados lee solo
  # esas filas, y sus escrituras se leen despues de la muestra.
  for (recorte in list(list(), list(max_celdas_muestra = 12), list(
    muestra = 4, aplicabilidad = list(y = ~ !is.na(t), t = ~ y > 0)
  ))) {
    con <- conexion_topes("sqlite")
    DBI::dbWriteTable(con, "t", data.frame(
      t = c("s/d", NA, letters[1:10]), y = c(1, 1, 3:12)
    ))
    # Tres filas nuevas cuando la corrida ya empezo a leer la muestra.
    cambio <- FALSE
    original <- .leer_muestra_perfilar_dbi
    r <- testthat::with_mocked_bindings(
      do.call(perfil_topes, utils::modifyList(list(
        con, cadenas_ausencia = "s/d", aplicabilidad = list(y = ~ !is.na(t))
      ), recorte)),
      .leer_muestra_perfilar_dbi = function(...) {
        salida <- original(...)
        DBI::dbExecute(con, "INSERT INTO t VALUES (' s/d ', 1), (NULL, 1), ('s/d', 1)")
        cambio <<- TRUE
        salida
      }, .package = "lupa"
    )
    expect_true(cambio)
    expect_identical(r$meta$estabilidad$estado, "cambio_detectado")
    expect_identical(r$meta$duplicados_exactos$estado, "no_disponible",
                     info = paste(names(recorte)))
    expect_identical(media_topes(r, "y")$estado, "no_disponible")
    cerrar_topes(con, "sqlite")
  }
})
