# Con `bloque_filas` los distintos de un decimal se cuentan en R. Un centinela
# declarado sale de los extremos y sigue entre los distintos: con
# 9999999999999999.99 declarado, el doble lo junta con 9999999999999999.98 y se
# publicaban 3 distintos de 4 y una moda de frecuencia 3 que ninguna celda tiene.
testthat::skip_on_cran()

.cab_probar <- function(motor) {
  .mlo_con_tablas(motor, "lupa_cab", function(con) {
    correr <- function(celdas, centinela) {
      .mlo_borrar(con, "lupa_cab")
      DBI::dbExecute(con, paste(
        "CREATE TABLE lupa_cab (id INTEGER NOT NULL PRIMARY KEY, v DECIMAL(18,2))"
      ))
      DBI::dbExecute(con, paste0("INSERT INTO lupa_cab VALUES ", paste0(
        "(", seq_along(celdas), ", ", celdas, ")", collapse = ", "
      )))
      r <- .mlo_callar(perfilar_dbi(
        con, "lupa_cab", fecha = "2026-01-15", bloque_filas = 3L,
        sentinelas_numericos = list(v = centinela)
      ))$resumen_tabla
      sql <- r$sql[r$sql$columna == "v", ]
      list(v = r$columnas[r$columnas$columna == "v", ],
           estado = stats::setNames(sql$estado, sql$metrica),
           motivo = stats::setNames(sql$motivo, sql$metrica))
    }
    r <- correr(c("1.00", "2.00", "9999999999999999.99", "9999999999999999.98",
                  "9999999999999999.98"), 9999999999999999.99)
    for (metrica in c("n_distintos", "moda")) {
      if (is.na(r$v[[metrica]])) {
        expect_identical(r$estado[[metrica]], "no_disponible", info = metrica)
        expect_true(nzchar(r$motivo[[metrica]]), info = metrica)
      }
    }
    expect_true(is.na(r$v$n_distintos) || as.numeric(r$v$n_distintos) == 4)
    expect_true(is.na(r$v$moda) || r$v$moda == "9999999999999999.98")
    expect_true(is.na(r$v$frecuencia_moda) ||
                  as.numeric(r$v$frecuencia_moda) == 2)
    # Un centinela que el doble distingue no tapa nada.
    r <- correr(c("1.00", "2.00", "2.00", "-999", "-999", "-999"), -999)
    expect_equal(as.numeric(r$v$n_distintos), 3)
    expect_equal(as.numeric(r$v$moda), -999)
    expect_equal(as.numeric(r$v$frecuencia_moda), 3)
  })
}

test_that("por bloques, un centinela ancho no se junta con su vecino: PostgreSQL", {
  .cab_probar("pg")
})

test_that("por bloques, un centinela ancho no se junta con su vecino: MySQL", {
  .cab_probar("mysql")
})

test_that("por bloques, un centinela ancho no se junta con su vecino: MariaDB", {
  .cab_probar("mariadb")
})

test_that("por bloques, un centinela ancho no se junta con su vecino: SQL Server", {
  .cab_probar("mssql")
})
