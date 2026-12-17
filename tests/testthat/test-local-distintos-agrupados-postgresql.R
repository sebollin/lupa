# PostgreSQL cuenta los distintos agrupando la columna y no con `COUNT(DISTINCT)`, que
# ordena la columna entera en un proceso. Son los mismos distintos, los mismos presentes y
# los mismos `NaN`, en una sola sentencia.
testthat::skip_on_cran()

.lda_probar <- function(motor) {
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
      list(as.data.frame(r$columnas),
           sql[c("columna", "metrica", "estado", "motivo")], r$meta$consultas$emitidas)
    }
    for (filas in c("generate_series(1, 500)", "generate_series(1, 0)", "generate_series(3, 3)")) {
      crear(filas)
      ahora <- contar()
      motor_dice <- vapply(c("id", "t", "c", "n", "d", "f", "b"), function(campo) {
        x <- if (campo %in% c("n", "d")) paste0("NULLIF(", campo, ", 'NaN')") else campo
        as.numeric(DBI::dbGetQuery(
          con, paste0("SELECT COUNT(DISTINCT ", x, ") AS k FROM lupa_lda")
        )$k)
      }, numeric(1L))
      k <- match(names(motor_dice), ahora[[1L]]$columna)
      expect_equal(ahora[[1L]]$n_distintos[k], unname(motor_dice), info = paste(motor, filas))
      antes <- local({
        # La forma de los demas motores.
        original <- .conteos_distintos_lote_dbi
        cuerpo <- deparse(body(original))
        viejo <- sub('inherits(conexion, "PqConnection")', "FALSE", cuerpo, fixed = TRUE)
        expect_false(identical(viejo, cuerpo))
        body(original) <- parse(text = viejo)[[1L]]
        testthat::local_mocked_bindings(.conteos_distintos_lote_dbi = original, .package = "lupa")
        contar()
      })
      expect_identical(ahora, antes, info = paste(motor, filas))
    }
  })
}

test_that("agrupar la columna da los mismos distintos, en PostgreSQL", {
  .lda_probar("pg")
})

test_that("agrupar la columna da los mismos distintos, en PostgreSQL 9.3", {
  .lda_probar("pg93")
})
