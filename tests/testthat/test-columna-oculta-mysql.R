# En MySQL y MariaDB el catalogo no lista una columna sobre la que la credencial no
# tiene ningun permiso. `perfilar_dbi()` media las demas sin decirlo, y dos filas
# que solo difieren en la que falta salian duplicadas, `calculado`. Que falta una
# se sabe por el rechazo de la consulta de cero filas sobre la tabla entera.
testthat::skip_on_cran()

test_that("una columna que la credencial no ve se declara: MariaDB", {
  .coc_probar("mariadb")
})

# RMySQL lista con `DESCRIBE`, que la calla: en su lugar va la consulta de cero filas.
test_that("una columna que la credencial no ve se declara: MySQL por RMySQL", {
  .coc_probar("mysql")
})

test_that("el rechazo sobre la tabla entera dice que falta una columna", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  negado <- "SELECT command denied to user 'lector'@'%' for table `t`"
  leer <- function(listado, legible = c(1L, 1L), motor = "mysql", temporal = FALSE) {
    testthat::local_mocked_bindings(
      .motor_permisos_columnas_dbi = function(conexion) motor,
      .listar_campos_dbi = function(conexion, nombre) {
        if (is.character(listado) && length(listado) == 1L) stop(listado) else listado
      },
      .permisos_columnas_dbi = function(...) structure(
        data.frame(columna = c("id", "visible"), legible = legible == 1L,
                   enmascarada = FALSE, mascara = NA_character_),
        es_temporal = temporal
      ),
      .package = "lupa"
    )
    .columnas_tabla_dbi(con, "t")$permisos_sin_consultar
  }
  expect_identical(leer(negado), "ocultas")
  # Sin rechazo, con otro error, o si lo explica una de las listadas, no se afirma.
  expect_identical(leer(list("id", "visible")), NA_character_)
  expect_identical(leer("server has gone away"), NA_character_)
  expect_identical(leer(negado, legible = c(1L, 0L)), NA_character_)
  expect_identical(leer(negado, temporal = TRUE), NA_character_)
  expect_identical(leer(negado, motor = "postgresql"), NA_character_)
})
