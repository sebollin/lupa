# Un `BIT` de MySQL o MariaDB, medido en la base. Con RMariaDB sobre un servidor
# MySQL la conexion se tomaba por la de RMySQL -las dos clases se llaman
# `MySQLConnection`- y nada se media; y un `BIT(8)` por bloques comparaba sus
# bytes con el numero: de 5, 0 y 5 daba ninguno igual a 5.
testthat::skip_on_cran()

test_that("el controlador se reconoce por su paquete y no por la clase", {
  de <- function(paquete) structure(
    list(), class = structure("MySQLConnection", package = paquete)
  )
  expect_identical(.controlador_dbi(de("RMySQL")), "RMySQL")
  expect_identical(.controlador_dbi(de("RMariaDB")), "RMariaDB")
})

test_that("un BIT se mide con la clase en que entra, y solo si llega como bytes", {
  expect_type(.prototipo_bit_dbi("bit(8)"), "integer")
  expect_type(.prototipo_bit_dbi("BIT(31)"), "integer")
  expect_identical(class(.prototipo_bit_dbi("bit(32)")), "numeric")
  expect_identical(class(.prototipo_bit_dbi("bit(53)")), "numeric")
  skip_if_not_installed("bit64")
  expect_s3_class(.prototipo_bit_dbi("bit(54)"), "integer64")
  expect_s3_class(.prototipo_bit_dbi("bit(64)"), "integer64")
  leer <- function(clase, base = "bit", rmysql = FALSE, motor = "mariadb") {
    .lectura_convertida_medicion_dbi("`x`", list(
      tipos_base = c(x = base), clases = c(x = clase), sesion = list(es_rmysql = rmysql)
    ), "x", motor)
  }
  expect_identical(leer("entero"), "CAST(`x` AS UNSIGNED)")
  expect_identical(leer("entero", motor = "mysql"), "CAST(`x` AS UNSIGNED)")
  # Un `BIT(1)` llega como logico, y RMySQL no los lee.
  expect_identical(leer("logico"), "`x`")
  expect_identical(leer("entero", rmysql = TRUE), "`x`")
  expect_identical(leer("entero", base = "int"), "`x`")
  expect_identical(leer("doble", base = "money", motor = "postgresql"),
                   "CAST(`x` AS NUMERIC)")
})

test_that("un BIT se mide por su numero en MariaDB", {
  .mbm_probar("mariadb")
})

test_that("con RMySQL un BIT queda sin medir", {
  # Los avisos son del controlador, que no sabe leer un BIT ancho.
  suppressWarnings(.mbm_probar("mysql"))
})
