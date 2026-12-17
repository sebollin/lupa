# Hasta PostgreSQL 12, agrupar por hash no baja a disco: en una tabla grande sin
# estadisticas ocupa memoria del servidor sin tope. Ahi las consultas que agrupan la tabla
# entera obligan a ordenar, y tienen que dar las mismas cifras.

.asd_resumen <- function(con, tabla, en_memoria, ...) {
  if (!is.null(en_memoria)) testthat::local_mocked_bindings(
    .agrupa_en_memoria_dbi = function(...) en_memoria, .package = "lupa"
  )
  r <- suppressWarnings(suppressMessages(
    perfilar_dbi(con, tabla, fecha = "2026-01-15", ...)
  ))$resumen_tabla
  d <- r$meta$duplicados_exactos
  sql <- as.character(r$sql$sql)
  list(
    cifras = list(
      as.data.frame(r$columnas), r$sql[c("columna", "metrica", "estado", "motivo")],
      r$meta$consultas$emitidas, d[setdiff(names(d), "sql")]
    ),
    duplicados = d$sql,
    listas = unique(sql[!is.na(sql) & grepl("lupa_fd_raw", sql, fixed = TRUE)])
  )
}

test_that("la version y el servidor deciden si agrupar puede ocupar memoria sin tope", {
  puede <- function(version, senas = "pqconnection postgresql") {
    testthat::local_mocked_bindings(
      .version_servidor_postgresql_dbi = function(conexion) version,
      .senas_conexion_dbi = function(conexion) senas, .package = "lupa"
    )
    .agrupa_en_memoria_dbi(structure(list(), class = "PqConnection"))
  }
  expect_true(puede(90325L))
  expect_true(puede(120019L))
  expect_true(puede(NA_integer_))
  expect_false(puede(130000L))
  expect_false(puede(170002L))
  for (otro in c("sqlite", "duckdb", "mysql", "mariadb", "microsoft sql server")) {
    expect_false(puede(NA_integer_, otro), info = otro)
  }
})

test_that("obligar a ordenar da las mismas repetidas y la misma lista de textos", {
  testthat::skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  testthat::skip_if(
    utils::compareVersion(DBI::dbGetQuery(con, "SELECT sqlite_version() AS v")$v, "3.25") < 0,
    "SQLite sin funciones de ventana"
  )
  a <- c(NA, "x", "X", "x ", "s/d", "S/D ", "-", "y")
  casos <- list(
    grupos = data.frame(
      a = a[c(1, 1, 2, 2, 2, 3, 4, 5, 6, 7, 8, 8, 8, 8, 8)],
      n = c(NA, NA, 1, 1, 1, 1, 1, 1, 1, 1, 2, 2, 2, 2, 3)
    ),
    unicas = data.frame(a = letters, n = 1:26),
    iguales = data.frame(a = rep("x", 9), n = rep(1, 9)),
    una = data.frame(a = "x", n = 1),
    vacia = data.frame(a = character(), n = numeric())
  )
  for (caso in names(casos)) {
    DBI::dbWriteTable(con, "lupa_asd", casos[[caso]], overwrite = TRUE)
    for (aus in list(NULL, "s/d")) {
      antes <- .asd_resumen(con, "lupa_asd", FALSE, cadenas_ausencia = aus)
      ahora <- .asd_resumen(con, "lupa_asd", TRUE, cadenas_ausencia = aus)
      expect_identical(ahora$cifras, antes$cifras, info = caso)
      if (nrow(casos[[caso]]) > 1L) {
        expect_true(grepl("GROUP BY", antes$duplicados, fixed = TRUE), info = caso)
        expect_true(grepl("PARTITION BY", ahora$duplicados, fixed = TRUE), info = caso)
      }
      if (caso == "grupos") {
        d <- casos[[caso]]
        if (is.null(aus)) {
          expect_equal(as.numeric(ahora$cifras[[4L]]$filas_duplicadas), sum(duplicated(d)))
          expect_equal(as.numeric(ahora$cifras[[4L]]$filas_en_grupos_duplicados),
                       sum(duplicated(d) | duplicated(d, fromLast = TRUE)))
        }
      }
    }
  }
})

test_that("obligar a ordenar da las mismas metricas de duplicados", {
  testthat::skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  testthat::skip_if(
    utils::compareVersion(DBI::dbGetQuery(con, "SELECT sqlite_version() AS v")$v, "3.25") < 0,
    "SQLite sin funciones de ventana"
  )
  nuc <- metricas_nucleo()
  mod <- modelo(
    instanciar(especializar(nuc$AtributoDuplicado, "D"), "lupa_asd", "n"),
    instanciar(especializar(nuc$AtributoDuplicado, "T"), "lupa_asd", "a"),
    instanciar(especializar(nuc$ConjuntoAtributosDuplicado, "C"), "lupa_asd", c("a", "n"))
  )
  medir <- function(en_memoria) {
    testthat::local_mocked_bindings(
      .agrupa_en_memoria_dbi = function(...) en_memoria, .package = "lupa"
    )
    m <- suppressWarnings(medir_dbi(mod, con, id_medicion = "m", fecha = as.Date("2026-01-01")))
    sql <- attr(m, "ejecucion_dbi")$sql
    expect_identical(any(grepl("PARTITION BY", sql, fixed = TRUE)), en_memoria)
    attr(m, "ejecucion_dbi") <- NULL
    m
  }
  tablas <- list(
    data.frame(a = c(NA, NA, "x", "x", "x", "X", "y"), n = c(NA, 1, 2, 2, 2, 3, 3)),
    data.frame(a = c("x", "y"), n = c(1, 2)),
    data.frame(a = c(NA_character_, NA), n = c(NA_real_, NA))
  )
  for (d in tablas) {
    DBI::dbWriteTable(con, "lupa_asd", d, overwrite = TRUE)
    expect_identical(medir(TRUE), medir(FALSE))
  }
})

test_that("en PostgreSQL 9.3, sobre una tabla sin estadisticas, no se arma el resumen por hash", {
  testthat::skip_on_cran()
  .mlo_con_tablas("pg93", "lupa_asd", function(con) {
    e <- function(s) suppressMessages(DBI::dbExecute(con, s))
    .mlo_borrar(con, "lupa_asd")
    e("CREATE TABLE lupa_asd (a varchar, n integer) WITH (autovacuum_enabled = false)")
    e(paste("INSERT INTO lupa_asd SELECT CASE WHEN g % 7 = 0 THEN NULL ELSE 'v' || g / 2 END,",
            "g / 2 FROM generate_series(1, 20000) g"))
    e("SET work_mem = '64MB'")
    por_hash <- function(sql) any(grepl(
      "HashAggregate", DBI::dbGetQuery(con, paste("EXPLAIN", sql))[[1L]], fixed = TRUE
    ))
    lista <- function(pocos) {
      enviada <- NULL
      testthat::local_mocked_bindings(
        .consultar_dbi = function(conexion, sql, ...) {
          enviada <<- sql
          list(ok = FALSE, motivo = "x")
        }, .package = "lupa"
      )
      .faltantes_dbi_texto_crudos(
        con, "lupa_asd", "a", list(tipo_motor = "varchar"), NULL, "conteos",
        "tabla_completa", function(x) paste0("\"", x, "\""), pocos = pocos
      )
      enviada
    }
    expect_true(por_hash(lista(TRUE)))
    expect_false(por_hash(lista(FALSE)))
    datos <- function(sql) {
      x <- DBI::dbGetQuery(con, sql)
      stats::setNames(as.numeric(x[[2L]]), paste(x[[1L]]))[order(paste(x[[1L]]), method = "radix")]
    }
    expect_identical(datos(lista(FALSE)), datos(lista(TRUE)))
    antes <- .asd_resumen(con, "lupa_asd", FALSE)
    ahora <- .asd_resumen(con, "lupa_asd", NULL)
    expect_true(por_hash(antes$duplicados))
    expect_false(por_hash(ahora$duplicados))
    expect_identical(ahora$cifras, antes$cifras)
  })
})
