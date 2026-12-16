# El servidor MySQL leido con RMariaDB. Aparte, porque no convive con RMySQL en la
# misma sesion (ver `.mlo_conectar()`): se corre solo.
testthat::skip_on_cran()

test_that("un BIT se publica por lo que guarda, con RMariaDB sobre MySQL", {
  .bit_probar("mysql_rmariadb")
})

test_that("un entero sin signo desde 2^63 no da la vuelta, con RMariaDB sobre MySQL", {
  .bss_probar("mysql_rmariadb")
})

test_that("una fecha de MySQL leida con RMariaDB no se resume como un numero", {
  .mlo_con_tablas("mysql_rmariadb", "lupa_bit", function(con) {
    DBI::dbExecute(con, "SET SESSION sql_mode = ''")
    DBI::dbExecute(con, "CREATE TABLE lupa_bit (id INT PRIMARY KEY, t DATETIME, h TIME, f DATE)")
    fechas <- c("2024-05-00", rep("2020-02-03", 2L), format(as.Date("2021-01-01") + 1:30))
    DBI::dbExecute(con, paste0(
      "INSERT INTO lupa_bit VALUES ",
      paste0("(", seq_along(fechas), ", '2021-02-03 10:20:", sprintf("%02d", seq_along(fechas)),
             "', '10:20:30', '", fechas, "')", collapse = ", ")
    ))
    r <- .mlo_callar(perfilar_dbi(con, "lupa_bit", fecha = "2026-01-15"))
    resumen <- r$resumen_tabla$columnas
    expect_true(all(is.na(unlist(resumen[resumen$columna %in% c("t", "h", "f"),
                                         c("minimo", "maximo", "media", "mediana", "desvio")]))))
    expect_equal(r$resumen_tabla$meta$corroboracion_bloques$divergencias, 0)
    f <- r$perfil_muestra$columnas
    f <- f[f$columna == "f", ]
    expect_identical(f$maximo_fecha, "2021-01-31")
    expect_equal(f$n_fechas_resumidas, 32)
  })
})

test_that("un BIT se mide por su numero, con RMariaDB sobre MySQL", {
  .mbm_probar("mysql_rmariadb")
})

test_that("una columna que la credencial no ve se declara, con RMariaDB sobre MySQL", {
  .coc_probar("mysql_rmariadb")
})

test_that("un entero de 32 bits sin signo se lee por lo que guarda", {
  .iss_probar("mysql_rmariadb", c("INT UNSIGNED", "INT UNSIGNED ZEROFILL"))
})
