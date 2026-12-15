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
