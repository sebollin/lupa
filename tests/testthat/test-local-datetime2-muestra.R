# SQL Server guarda un `datetime2` con cien nanosegundos, y el doble de R no los
# distingue hoy: el perfil de la muestra juntaba celdas distintas. Las cuenta por lo que
# escribe el motor, como las de un `TIMESTAMP_NS` de DuckDB.
testthat::skip_on_cran()

test_that("el perfil de la muestra cuenta un datetime2 por la celda del motor", {
  .mlo_con_tablas("mssql", "lupa_ld2", function(con) {
    for (tipo in c("datetime2", "datetimeoffset")) {
      .mlo_borrar(con, "lupa_ld2")
      DBI::dbExecute(con, paste0("CREATE TABLE lupa_ld2 (v ", tipo, ", k INT)"))
      DBI::dbExecute(con, paste(
        "INSERT INTO lupa_ld2 VALUES ('2024-05-01 10:00:00.1234567', 1),",
        "('2024-05-01 10:00:00.1234567', 1), ('2024-05-01 10:00:00.1234568', 1),",
        "('0001-01-01', 1), (NULL, 1)"
      ))
      vias <- list(list(), list(universo = "muestra_motor", muestra_motor = 100))
      for (via in vias) {
        r <- .mlo_callar(do.call(perfilar_dbi, c(list(con, "lupa_ld2"), via)))
        f <- r$perfil_muestra$columnas
        f <- f[f$columna == "v", , drop = FALSE]
        info <- paste(tipo, length(via))
        expect_equal(c(f$n_distintos, f$frecuencia_moda, f$n_faltantes), c(3, 2, 1),
                     info = info)
        expect_identical(f$moda, "2024-05-01 10:00:00.1234567 UTC", info = info)
        expect_equal(r$perfil_muestra$general$filas_duplicadas, 1, info = info)
      }
      r <- .mlo_callar(perfilar_dbi(con, "lupa_ld2", muestra = 3))$perfil_muestra
      f <- r$columnas[r$columnas$columna == "v", , drop = FALSE]
      expect_equal(r$general$filas_duplicadas, 3 - f$n_distintos - (f$n_faltantes > 0))
    }
  })
})
