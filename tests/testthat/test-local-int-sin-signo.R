# RMariaDB guarda un `INT UNSIGNED` en un entero con signo: desde 2^31 llega
# negativo, y 2^31 mismo como faltante. Es como se guarda una direccion IP, y con
# todas las celdas altas el minimo, el maximo y la moda salian falsos y calculados.
# RPostgres hace lo mismo con un `oid`. La verdad es lo que guarda la tabla.
testthat::skip_on_cran()

test_that("un entero de 32 bits sin signo se lee por lo que guarda", {
  .iss_probar("mariadb", c("INT UNSIGNED", "INT UNSIGNED ZEROFILL"))
})

test_that("un oid de PostgreSQL, tambien", {
  .iss_probar("pg", "oid")
})

test_that("una vista y una temporal, igual", {
  .mlo_con_tablas("mariadb", c("lupa_iss", "lupa_iss_t"), function(con) {
    .iss_crear(con, "lupa_iss", "INT UNSIGNED")
    DBI::dbExecute(con, "CREATE OR REPLACE VIEW lupa_iss_v AS SELECT * FROM lupa_iss")
    on.exit(DBI::dbExecute(con, "DROP VIEW IF EXISTS lupa_iss_v"), add = TRUE)
    .iss_crear(con, "lupa_iss_t", "INT UNSIGNED", temporal = TRUE)
    for (tabla in c("lupa_iss_v", "lupa_iss_t")) {
      .iss_comprobar(con, tabla, "INT UNSIGNED", list(tabla = list()), "mariadb")
    }
  })
})
