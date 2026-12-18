# Hasta PostgreSQL 12 la moda no se agrupa: en una tabla sin estadisticas el resumen por
# hash ocupa memoria del servidor sin tope. Cada fila lleva la cuenta de su valor, que
# sale de ordenar, y tiene que ganar el mismo valor que con `GROUP BY`.

testthat::skip_on_cran()

.mop_perfil <- function(con, en_memoria, ...) {
  testthat::local_mocked_bindings(
    .agrupa_en_memoria_dbi = function(...) en_memoria,
    .forma_moda_dbi = function(...) list(ordenar = en_memoria, motivo = "prueba"),
    .package = "lupa"
  )
  r <- .mlo_callar(perfilar_dbi(
    con, "lupa_mop", fecha = as.Date("2026-01-15"), analizar_dependencias = FALSE, ...
  ))$resumen_tabla
  sql <- r$sql
  moda <- as.character(sql$sql[sql$metrica %in% "moda" & !is.na(sql$sql)])
  list(
    cifras = list(
      as.data.frame(r$columnas), sql[c("columna", "metrica", "estado", "motivo")]
    ),
    moda = moda
  )
}

.mop_probar <- function(motor) {
  .mlo_con_tablas(motor, "lupa_mop", function(con) {
    e <- function(s) suppressMessages(DBI::dbExecute(con, s))
    tablas <- c(
      # Empates entre valores, NULL, decimales que se escriben distinto, instantes y una
      # columna que se llama como un alias de la consulta.
      paste(
        "SELECT g AS id, CASE WHEN g % 7 = 0 THEN NULL ELSE 'v' || (g % 4) END AS t,",
        "CASE g % 5 WHEN 0 THEN 1.50 WHEN 1 THEN 1.5 WHEN 2 THEN 2.25 ELSE NULL END::numeric AS n,",
        "TIMESTAMP '2024-01-01 10:00:00' + (g % 3) * INTERVAL '1 second' AS i,",
        "(g % 2 = 0) AS b, g % 3 AS valor, g % 6 AS frecuencia, DATE '2024-01-01' + g % 4 AS f,",
        # Mayusculas, un acento y el relleno de un char(n): la particion por bytes de un
        # texto tiene que juntar lo mismo que la columna.
        "CASE g % 5 WHEN 0 THEN 'a' WHEN 1 THEN 'A' WHEN 2 THEN chr(225) ELSE 'b' END AS u,",
        "CAST(CASE g % 3 WHEN 0 THEN 'x' WHEN 1 THEN 'x  ' ELSE 'y' END AS char(4)) AS c4,",
        "CAST('v' || (g % 4) AS varchar(10)) AS w",
        "FROM generate_series(1, 300) g"
      ),
      # Todos distintos: no hay moda.
      "SELECT g AS id, 'x' || g AS t, g * 1.5 AS n FROM generate_series(1, 50) g",
      # Una sola fila, y ninguna.
      "SELECT 1 AS id, 'x'::text AS t, 2.5::numeric AS n",
      "SELECT 1 AS id, 'x'::text AS t, 2.5::numeric AS n WHERE FALSE"
    )
    for (tabla in tablas) {
      .mlo_borrar(con, "lupa_mop")
      e(paste("CREATE TABLE lupa_mop AS", tabla))
      for (via in list(list(), list(bloque_muestra = "solo_agregados"))) {
        antes <- do.call(.mop_perfil, c(list(con, FALSE), via))
        ahora <- do.call(.mop_perfil, c(list(con, TRUE), via))
        expect_identical(ahora$cifras, antes$cifras, info = paste(motor, tabla))
        expect_false(any(grepl("OVER (PARTITION BY", antes$moda, fixed = TRUE)))
        if (grepl("300", tabla, fixed = TRUE)) expect_gt(length(ahora$moda), 0L)
        if (length(ahora$moda)) {
          expect_true(all(grepl("OVER (PARTITION BY", ahora$moda, fixed = TRUE)),
                      info = paste(motor, tabla))
          # Antes de la 12 el texto se parte por sus bytes.
          expect_identical(
            any(grepl('COLLATE "C")) AS', ahora$moda, fixed = TRUE)), motor == "pg93",
            info = paste(motor, tabla)
          )
        }
      }
    }
  })
}

test_that("la moda ordenada elige el mismo valor que la agrupada, en PostgreSQL", {
  .mop_probar("pg")
})

test_that("la moda ordenada elige el mismo valor que la agrupada, en PostgreSQL 9.3", {
  .mop_probar("pg93")
})

test_that("en PostgreSQL 9.3, sobre una tabla sin estadisticas, la moda no arma un hash", {
  .mlo_con_tablas("pg93", "lupa_mop", function(con) {
    e <- function(s) suppressMessages(DBI::dbExecute(con, s))
    e("CREATE TABLE lupa_mop (a varchar) WITH (autovacuum_enabled = false)")
    e("INSERT INTO lupa_mop SELECT 'v' || g / 2 FROM generate_series(1, 20000) g")
    e("SET work_mem = '64MB'")
    por_hash <- function(sql) any(grepl(
      "HashAggregate", DBI::dbGetQuery(con, paste("EXPLAIN", sql))[[1L]], fixed = TRUE
    ))
    dialecto <- .dialectos_dbi()$limit
    columna <- .citar_identificador_dbi(con, "a")
    sql <- .sql_moda_columna_dbi(con, "lupa_mop", columna, dialecto)$sql
    expect_false(por_hash(sql))
    guardian <- .candidatos_moda_guardian_dbi(con, dialecto)[[1L]]
    expect_false(por_hash(guardian$construir(columna, "lupa_mop")))
    testthat::local_mocked_bindings(
      .agrupa_en_memoria_dbi = function(...) FALSE, .package = "lupa"
    )
    expect_true(por_hash(.sql_moda_columna_dbi(con, "lupa_mop", columna, dialecto)$sql))
    # La estimacion del derrame lee el plan de la moda: ordenar es `sort`.
    testthat::local_mocked_bindings(
      .agrupa_en_memoria_dbi = function(...) TRUE, .package = "lupa"
    )
    expect_identical(.plan_moda_derrame_dbi(con, sql, NULL)$metodo, "sort")
  })
})
