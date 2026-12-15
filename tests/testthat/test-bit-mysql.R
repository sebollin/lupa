# Un `BIT` de MySQL y MariaDB: RMySQL no nombra el tipo y lee sus bytes como
# cifras; RMariaDB entrega `BIT(1)` como logico y los demas como un BLOB. Sin
# servidor: lo que se decide con lo que informan los controladores (medido sobre
# los servidores).
testthat::skip_on_cran()

test_that("el tipo BIT que RMySQL no nombra sale de su ancho y de su clase", {
  informacion <- data.frame(
    name = letters[1:6],
    Sclass = c("integer", "integer", "character", "numeric", "character", "character"),
    type = c("INTEGER", "<unknown>", "<unknown>", "<unknown>", "<unknown>", "VARCHAR"),
    length = c(11, 1, 64, 12, 4294967295, 20), stringsAsFactors = FALSE
  )
  testthat::local_mocked_bindings(
    .controlador_dbi = function(conexion) conexion, .package = "lupa"
  )
  expect_identical(
    .tipos_bit_rmysql_dbi("RMySQL", informacion, informacion$type),
    c("INTEGER", "BIT(1)", "BIT(64)", "<unknown>", "<unknown>", "VARCHAR")
  )
  expect_identical(
    .tipos_bit_rmysql_dbi("RMariaDB", informacion, informacion$type), informacion$type
  )
  expect_null(.tipos_bit_rmysql_dbi("RMySQL", informacion, NULL))
})

test_that("BIT(1) se lee como logico y uno de mas bits como el numero que guarda", {
  testthat::local_mocked_bindings(
    .controlador_dbi = function(conexion) conexion,
    .senas_conexion_dbi = function(conexion) "mysqlconnection mysql 8.4",
    .package = "lupa"
  )
  campos <- c("id", "uno", "ocho")
  campos_sql <- paste0("`", campos, "`")
  casos <- list(
    RMySQL = list(prototipo = data.frame(id = integer(), uno = integer(), ocho = character()),
                  tipos = c("INTEGER", "BIT(1)", "BIT(8)"), motor = NULL),
    RMariaDB = list(prototipo = data.frame(id = integer(), uno = logical(), ocho = raw()),
                    tipos = c("integer", "logical", "raw"), motor = c("int", "bit", "bit"))
  )
  for (controlador in names(casos)) {
    caso <- casos[[controlador]]
    bits <- .columnas_bit_dbi(controlador, campos, caso$prototipo, caso$tipos, caso$motor)
    expect_identical(unname(bits), c(NA, "uno", "varios"), info = controlador)
    esquema <- .esquema_bit_dbi(bits, caso$prototipo, caso$tipos, caso$motor)
    expect_identical(unname(vapply(esquema$prototipo, class, "")),
                     c("integer", "logical", "numeric"), info = controlador)
    expect_identical(esquema$tipos[[3L]], "BIGINT UNSIGNED", info = controlador)
    lectura <- .lectura_convertida_dbi(controlador, campos, campos_sql, esquema$tipos_motor,
                                       tipos = esquema$tipos, bits = bits)
    expect_identical(lectura$campos_sql, c(
      "`id`", if (controlador == "RMySQL") "CAST(`uno` AS UNSIGNED)" else "`uno`",
      "CAST(`ocho` AS UNSIGNED)"
    ), info = controlador)
    expect_match(lectura$proyeccion_sql[[3L]], "AS UNSIGNED) AS .ocho", info = controlador)
  }
})

test_that("solo las columnas BIT(1) de la lectura salen como logicas", {
  testthat::local_mocked_bindings(
    .controlador_dbi = function(conexion) conexion, .package = "lupa"
  )
  datos <- data.frame(id = c(1, 0, NA), uno = c(1, 0, NA), texto = c("1", "0", NA))
  bits <- c(id = NA, uno = "uno", texto = NA)
  previos <- .fijar_bits_logicos_dbi("RMySQL", bits)
  on.exit(.restaurar_bits_logicos_dbi(previos), add = TRUE)
  salida <- .armar_bits_logicos_dbi(datos)
  expect_identical(salida$uno, c(TRUE, FALSE, NA))
  expect_identical(salida[c("id", "texto")], datos[c("id", "texto")])
  # RMariaDB ya los entrega como logicos.
  .fijar_bits_logicos_dbi("RMariaDB", bits)
  expect_identical(.armar_bits_logicos_dbi(datos), datos)
})

test_that("la moda 1 de una columna que no es BIT se escribe 1", {
  # En SQLite una columna sin tipo tambien llega logica en la lectura sin filas.
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t (id INTEGER, x)")
  DBI::dbExecute(con, "INSERT INTO t VALUES (1, 1), (2, 1), (3, 0)")
  r <- suppressWarnings(suppressMessages(perfilar_dbi(con, "t", fecha = "2026-01-15")))
  expect_identical(r$resumen_tabla$columnas$moda[[2L]], "1")
})
