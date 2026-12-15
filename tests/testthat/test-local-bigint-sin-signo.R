# Un `BIGINT UNSIGNED` desde 2^63 (una huella de 64 bits) se publicaba por el
# negativo con que RMariaDB lo da vuelta: la moda `-1`, cinco faltantes que no
# existen por bloques, una relacion con una columna que guarda `-1`.
testthat::skip_on_cran()

test_that("un entero sin signo desde 2^63 no da la vuelta, con RMariaDB", {
  .bss_probar("mariadb")
})

test_that("un entero sin signo desde 2^63 no da la vuelta, con RMySQL", {
  .bss_probar("mysql")
})
