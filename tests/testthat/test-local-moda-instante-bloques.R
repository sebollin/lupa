# Con `bloque_filas`, la moda de un instante salia con las cifras de su doble
# (`10:00:00.12299990653991699` por `.123`), y dos celdas que el doble no distingue se
# contaban como una. El motor dice si hay alguna asi: sin ninguna, la moda es la celda;
# con alguna, los distintos y la moda no se afirman.
testthat::skip_on_cran()

.lmi_probar <- function(motor, tipos, fino = NULL) {
  casos <- list(
    milesimas = c("2024-05-01 10:00:00.123", "2024-05-01 10:00:00.127", "1999-01-01"),
    lejos = c("9999-12-31 23:59:59", "9999-12-31 23:59:58", "1753-01-01"),
    juntas = if (!is.null(fino)) fino else
      c("2500-01-01 00:00:00.000001", "2500-01-01 00:00:00.000002", "1999-01-01")
  )
  .mlo_con_tablas(motor, "lupa_lmi", function(con) {
    for (tipo in tipos) for (caso in names(casos)) {
      .mlo_borrar(con, "lupa_lmi")
      x <- casos[[caso]]
      DBI::dbExecute(con, paste0("CREATE TABLE lupa_lmi (id INT PRIMARY KEY, v ", tipo, ")"))
      DBI::dbExecute(con, paste0("INSERT INTO lupa_lmi VALUES ", paste0(
        "(", 1:5, ", ", c(paste0("'", x[c(1, 1, 2, 3)], "'"), "NULL"), ")", collapse = ", "
      )))
      r <- .mlo_callar(perfilar_dbi(con, "lupa_lmi", bloque_filas = 2L))$resumen_tabla
      f <- r$columnas[r$columnas$columna == "v", , drop = FALSE]
      estados <- r$sql$estado[r$sql$columna %in% "v" &
                                r$sql$metrica %in% c("moda", "frecuencia_moda", "n_distintos")]
      info <- paste(motor, tipo, caso)
      if (caso == "juntas") {
        expect_true(all(is.na(c(f$n_distintos, f$frecuencia_moda))), label = info)
        expect_identical(f$moda, NA_character_, info = info)
        expect_identical(unique(estados), "no_disponible", info = info)
      } else {
        expect_equal(c(f$n_distintos, f$frecuencia_moda), c(3, 2), info = info)
        expect_identical(f$moda, paste(x[[1L]], "UTC"), info = info)
        expect_identical(unique(estados), "calculado", info = info)
      }
      expect_equal(f$n_faltantes, 1, info = info)
    }
  })
}

test_that("por bloques la moda de un instante es una celda, o no se afirma", {
  .lmi_probar("pg", c("timestamp", "timestamptz"))
  .lmi_probar("mariadb", "DATETIME(6)")
  .lmi_probar("mssql", "datetime2", fino = c(
    "2024-05-01 10:00:00.1234567", "2024-05-01 10:00:00.1234568", "1999-01-01"
  ))
})
