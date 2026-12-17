# Desde PostgreSQL 13 los distintos se cuentan agrupando la columna y no con
# `COUNT(DISTINCT)`, que la ordena entera en un proceso. Son los mismos distintos, los
# mismos presentes y los mismos `NaN`, en una sola sentencia. Hasta la 12 el resumen por
# hash no baja a disco: ahi sale la consulta de siempre.
testthat::skip_on_cran()

.lda_probar <- function(motor, agrupa) {
  .mlo_con_tablas(motor, "lupa_lda", function(con) {
    e <- function(s) suppressMessages(DBI::dbExecute(con, s))
    crear <- function(filas) {
      .mlo_borrar(con, "lupa_lda")
      e(paste(
        "CREATE TABLE lupa_lda AS SELECT g AS id, CASE g % 5 WHEN 0 THEN NULL WHEN 1 THEN 'a'",
        "WHEN 2 THEN 'A' WHEN 3 THEN 'a ' ELSE g::text END AS t, CAST(CASE g % 5 WHEN 0 THEN",
        "NULL WHEN 1 THEN 'a' ELSE 'a ' END AS char(4)) AS c, CASE g % 6 WHEN 0 THEN 'NaN'",
        "WHEN 1 THEN 1.0 WHEN 2 THEN 1.00 WHEN 3 THEN NULL ELSE g / 3.0 END::numeric AS n,",
        "CASE g % 6 WHEN 0 THEN 'NaN' WHEN 1 THEN '-0' WHEN 2 THEN '0' WHEN 3 THEN 'Infinity'",
        "ELSE (g % 40)::text END::float8 AS d, CASE g % 4 WHEN 0 THEN 1.1 ELSE g END::real AS r,",
        "NULL::integer AS vacia, DATE '2024-01-01' + g % 9 AS f, (g % 2 = 0) AS b,",
        "('{\"a\": ' || g % 3 || '}')::json AS j FROM", filas, "g"
      ))
    }
    contar <- function() {
      r <- .mlo_callar(perfilar_dbi(con, "lupa_lda", fecha = "2026-01-15",
                                    bloque_muestra = "solo_agregados"))$resumen_tabla
      sql <- r$sql[r$sql$metrica %in% c("n_distintos", "tasa_distintos"), ]
      structure(
        list(as.data.frame(r$columnas), sql[c("columna", "metrica", "estado", "motivo")],
             r$meta$consultas$emitidas),
        sql = sql$sql[sql$metrica == "n_distintos" & sql$estado == "calculado"]
      )
    }
    for (filas in c("generate_series(1, 500)", "generate_series(1, 0)", "generate_series(3, 3)")) {
      crear(filas)
      ahora <- contar()
      sql <- as.character(attr(ahora, "sql"))
      expect_identical(any(grepl("COUNT(DISTINCT", sql, fixed = TRUE)), !agrupa, info = motor)
      expect_identical(any(grepl("lupa_distintos", sql, fixed = TRUE)), agrupa, info = motor)
      attr(ahora, "sql") <- NULL
      motor_dice <- vapply(c("id", "t", "c", "n", "d", "f", "b"), function(campo) {
        x <- if (campo %in% c("n", "d")) paste0("NULLIF(", campo, ", 'NaN')") else campo
        as.numeric(DBI::dbGetQuery(
          con, paste0("SELECT COUNT(DISTINCT ", x, ") AS k FROM lupa_lda")
        )$k)
      }, numeric(1L))
      k <- match(names(motor_dice), ahora[[1L]]$columna)
      expect_equal(ahora[[1L]]$n_distintos[k], unname(motor_dice), info = paste(motor, filas))
      antes <- local({
        testthat::local_mocked_bindings(
          .es_postgresql_desde_dbi = function(...) FALSE, .package = "lupa"
        )
        x <- contar()
        expect_true(any(grepl("COUNT(DISTINCT", attr(x, "sql"), fixed = TRUE)))
        attr(x, "sql") <- NULL
        x
      })
      expect_identical(ahora, antes, info = paste(motor, filas))
    }
  })
}

test_that("agrupar la columna da los mismos distintos, en PostgreSQL", {
  .lda_probar("pg", agrupa = TRUE)
})

test_that("en PostgreSQL 9.3 sale COUNT(DISTINCT)", {
  .lda_probar("pg93", agrupa = FALSE)
})

test_that("la version y el servidor deciden si se agrupa", {
  desde <- function(version, senas = "pqconnection rpostgres", clase = "PqConnection") {
    testthat::local_mocked_bindings(
      .version_servidor_postgresql_dbi = function(conexion) version,
      .senas_conexion_dbi = function(conexion) senas, .package = "lupa"
    )
    .es_postgresql_desde_dbi(structure(list(), class = clase), 130000L)
  }
  expect_true(desde(130000L))
  expect_true(desde(170002L))
  expect_false(desde(120019L))
  expect_false(desde(90325L))
  expect_false(desde(NA_integer_))
  for (otro in c("redshift", "cockroachdb", "yugabyte")) {
    expect_false(desde(160000L, paste("pqconnection", otro)), info = otro)
  }
  expect_false(desde(160000L, clase = "duckdb_connection"))
})
