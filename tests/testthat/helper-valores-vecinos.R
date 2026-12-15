# Filas que solo se distinguen en un valor y su vecino, con el texto declarado
# ausente en una y nulo en la otra: leidas en `NULL` son la misma salvo por ese
# valor. Una sola fila se repite de verdad. Los duplicados del resumen, con la
# ausencia declarada y sin declararla, al lado de los que cuenta el motor.
.duplicados_de_vecinos <- function(con, tabla, tipo, valores,
                                   texto = "VARCHAR(20)") {
  borrar <- function() try(DBI::dbExecute(con, paste("DROP TABLE", tabla)),
                           silent = TRUE)
  borrar()
  on.exit(borrar(), add = TRUE)
  DBI::dbExecute(con, paste0("CREATE TABLE ", tabla, " (k ", texto, ", x ", tipo,
                             ")"))
  filas <- cbind(c("'s/d'", "NULL", "'S/D'", "'ok'"),
                 valores[c(1L, 2L, 1L, 3L)])
  for (i in 1:4) DBI::dbExecute(con, paste0(
    "INSERT INTO ", tabla, " VALUES (", filas[i, 1L], ", ", filas[i, 2L], ")"
  ))
  leer <- function(...) {
    r <- suppressWarnings(suppressMessages(perfilar_dbi(
      con, tabla, fecha = "2026-01-15", analizar_dependencias = FALSE, ...
    )))$resumen_tabla$meta
    list(filas = as.numeric(r$duplicados_exactos$filas_duplicadas),
         fuente = r$duplicados_exactos$fuente,
         conciliacion = r$consultas$conciliacion$estado,
         emitidas = r$consultas$emitidas)
  }
  declarada <- leer(cadenas_ausencia = "s/d")
  directa <- leer()
  # La columna agrupada por el motor, sin pasar por el paquete.
  grupos <- DBI::dbGetQuery(con, paste(
    "SELECT COUNT(*) AS n FROM", tabla,
    "GROUP BY CASE WHEN UPPER(k) = 'S/D' THEN NULL ELSE k END, x"
  ))
  list(declarada = declarada, directa = directa,
       verdad = sum(as.numeric(grupos[[1L]]) - 1))
}

.esperar_duplicados_de_vecinos <- function(con, tabla, casos, ...,
                                           fuente = "sql_groupby_canonico") {
  for (tipo in names(casos)) {
    r <- .duplicados_de_vecinos(con, tabla, sub("#.*", "", tipo), casos[[tipo]],
                                ...)
    testthat::expect_equal(r$verdad, 1, info = tipo)
    testthat::expect_equal(r$declarada$filas, r$verdad, info = tipo)
    testthat::expect_identical(r$declarada$fuente, fuente, info = tipo)
    testthat::expect_identical(r$declarada$conciliacion, r$directa$conciliacion,
                               info = tipo)
    # Contarlos no cuesta una consulta mas que sin declarar nada.
    testthat::expect_lte(r$declarada$emitidas, r$directa$emitidas)
    testthat::expect_equal(r$directa$filas, 0, info = tipo)
  }
}
