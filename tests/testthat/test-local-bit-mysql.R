# RMySQL lee los bytes de un `BIT` como cifras: un `BIT(1)` llega siempre como 0.
# Una columna de si o no con 15 unos y 5 ceros se publicaba constante, con moda 0,
# en lo leido en R, y con moda 0 repetida 15 veces en el resumen del motor.
# RMariaDB lee `BIT(1)` como logico y los demas como un BLOB.
testthat::skip_on_cran()

test_that("un BIT se publica por lo que guarda, con RMariaDB sobre MariaDB", {
  .bit_probar("mariadb")
})

test_that("un BIT se publica por lo que guarda, con RMySQL", {
  .bit_probar("mysql")
})
