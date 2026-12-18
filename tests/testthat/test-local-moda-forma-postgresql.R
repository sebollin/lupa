# Hasta PostgreSQL 12 la moda se agrupa, como en la 0.1.2, solo si se sabe que el
# resumen por hash entra: los distintos exactos de la misma expresion, por el ancho de
# sus valores, en la mitad de `work_mem`. Si no, se ordena. `meta$forma_moda` dice cual
# y por que, y la moda es la misma de las dos formas.

testthat::skip_on_cran()

test_that("work_mem de pg_settings esta en kB", {
  testthat::local_mocked_bindings(
    .consultar_dbi = function(conexion, sql, ...) list(
      ok = TRUE, datos = data.frame(
        name = c("work_mem", "hash_mem_multiplier"), setting = c("4096", "2"),
        stringsAsFactors = FALSE
      )
    ), .package = "lupa"
  )
  memoria <- .leer_memoria_postgresql_dbi(NULL, NULL)
  expect_equal(memoria$work_mem_bytes, 4 * 1024^2)
})

test_that("la forma de la moda sale de lo que se sabe de la columna", {
  memoria <- list(ok = TRUE, work_mem_bytes = 4 * 1024^2)
  presupuesto <- new.env()
  presupuesto$memoria_derrame <- memoria
  distintos <- function(n, sql = "SELECT COUNT(DISTINCT \"x\") FROM \"t\"") {
    list(ok = TRUE, valor = n, sql = sql)
  }
  forma <- function(d, tipo = "int4", version = 90325L, aproximado = FALSE, p = presupuesto,
                    senas = "pqconnection postgresql") {
    testthat::local_mocked_bindings(
      .version_servidor_postgresql_dbi = function(conexion) version,
      .senas_conexion_dbi = function(conexion) senas, .package = "lupa"
    )
    .forma_moda_dbi(NULL, "x", d, "\"x\"", "\"t\"", tipo, p, aproximado = aproximado)
  }
  # 4 MB: la mitad entran 2 MB, unos 14.000 enteros.
  expect_false(forma(distintos(10))$ordenar)
  expect_false(forma(distintos(14000))$ordenar)
  expect_true(forma(distintos(15000))$ordenar)
  expect_true(forma(distintos(10), aproximado = TRUE)$ordenar)
  expect_true(forma(list(ok = FALSE, valor = NA))$ordenar)
  expect_true(forma(distintos(10, "SELECT COUNT(DISTINCT \"y\") FROM \"t\""))$ordenar)
  expect_true(forma(distintos(10, "SELECT COUNT(DISTINCT \"x\") FROM \"otra\""))$ordenar)
  vacio <- new.env()
  expect_true(forma(distintos(10), p = vacio)$ordenar)
  # Un texto sin largo conocido se ordena; con el promedio de `pg_stats`, se mide.
  expect_true(forma(distintos(10), tipo = "text")$ordenar)
  testthat::local_mocked_bindings(
    .estadisticas_familia_derrame_dbi = function(datos, columna) {
      list(ok = TRUE, avg_width = 1000)
    }, .package = "lupa"
  )
  presupuesto$estadisticas_derrame <- list(ok = TRUE, datos = data.frame())
  expect_false(forma(distintos(10), tipo = "text")$ordenar)
  expect_true(forma(distintos(2000), tipo = "text")$ordenar)
  # Desde la 13 se agrupa y se dice por que; fuera de PostgreSQL no hay que elegir.
  desde_13 <- forma(distintos(1e7), version = 130000L)
  expect_false(desde_13$ordenar)
  expect_match(desde_13$motivo, "PostgreSQL 13", fixed = TRUE)
  expect_true(is.na(forma(distintos(1e7), senas = "duckdb")$motivo))
})

.mfp_perfil <- function(con, ...) {
  .mlo_callar(perfilar_dbi(
    con, "lupa_mfp", fecha = as.Date("2026-01-15"), analizar_dependencias = FALSE,
    bloque_muestra = "solo_agregados", ...
  ))$resumen_tabla
}

.mfp_probar <- function(motor, esperado) {
  .mlo_con_tablas(motor, "lupa_mfp", function(con) {
    e <- function(s) suppressMessages(DBI::dbExecute(con, s))
    e(paste(
      "CREATE TABLE lupa_mfp AS SELECT 'valor ' || (g % 10) AS pocos, g % 10 AS pocos_n,",
      "'texto ' || g AS unica,",
      "CASE WHEN g % 2 = 0 THEN 'frecuente ' || (g % 10) ELSE 'rara ' || g END AS mezcla,",
      "repeat('x', 300) || (g % 10) AS largo FROM generate_series(1, 30000) g"
    ))
    e("ANALYZE lupa_mfp")
    r <- .mfp_perfil(con)
    f <- r$meta$forma_moda
    expect_identical(
      stats::setNames(f$forma, f$columna)[names(esperado)], esperado, info = motor
    )
    expect_true(all(!is.na(f$motivo) & nzchar(f$motivo)), info = motor)
    expect_identical(r$meta$consultas$conciliacion$estado, "conciliado", info = motor)
    # La moda es la misma si todas se ordenan.
    ordenadas <- local({
      testthat::local_mocked_bindings(
        .forma_moda_dbi = function(...) list(ordenar = TRUE, motivo = "prueba"),
        .package = "lupa"
      )
      .mfp_perfil(con)
    })
    campos <- c("moda", "frecuencia_moda", "n_distintos")
    expect_identical(ordenadas$columnas[campos], r$columnas[campos], info = motor)
  })
}

test_that("PostgreSQL 9.3: agrupa lo que entra y ordena lo demas", {
  .mfp_probar("pg93", c(
    pocos = "agrupada", pocos_n = "agrupada", unica = "ordenada", mezcla = "ordenada",
    largo = "agrupada"
  ))
})

test_that("PostgreSQL 16: agrupa todo, y lo dice", {
  .mfp_probar("pg", c(
    pocos = "agrupada", pocos_n = "agrupada", unica = "agrupada", mezcla = "agrupada",
    largo = "agrupada"
  ))
})
