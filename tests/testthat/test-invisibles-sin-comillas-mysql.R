# Las columnas `INVISIBLE` de una temporal de MySQL salen de `SHOW CREATE TABLE`. Con
# `sql_quote_show_create = 0` los nombres se escriben sin comillas, y una columna
# `period` o `vector` empieza su definicion como las clausulas `PERIOD FOR` y
# `VECTOR INDEX`, que no son columnas: lo dice la palabra que sigue.

test_that("una columna period o vector sin comillas es una columna", {
  f <- .columnas_invisibles_crear_mysql_dbi
  expect_identical(f(paste(
    "CREATE TEMPORARY TABLE t (\n  a int DEFAULT NULL,",
    "\n  period int DEFAULT NULL /*!80023 INVISIBLE */,\n  extra int DEFAULT NULL\n)",
    "ENGINE=InnoDB"
  )), "period")
  expect_identical(f("CREATE TABLE t (a int, vector int INVISIBLE, b int)"), "vector")
  expect_identical(f("CREATE TABLE t (`period` int INVISIBLE, a int)"), "period")
  expect_identical(f(paste(
    "CREATE TABLE t (a int, s timestamp(6) GENERATED ALWAYS AS ROW START INVISIBLE,",
    "e timestamp(6) GENERATED ALWAYS AS ROW END INVISIBLE, PERIOD FOR SYSTEM_TIME (s, e))"
  )), c("s", "e"))
  expect_identical(
    f("CREATE TABLE t (a int, v vector(3) NOT NULL, VECTOR INDEX (v))"), character()
  )
  expect_identical(
    f("CREATE TABLE t (a int, v vector(3) NOT NULL INVISIBLE, VECTOR KEY k (v))"), "v"
  )
})
