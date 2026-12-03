test_that("una forma aceptada no publica un aviso por la otra", {
  skip_on_cran()
  presupuesto <- lupa:::.presupuesto_dbi()
  presupuesto$forma_desvio <- 1L
  presupuesto[[paste0("fallas_", "son", "das")]] <- list(list(
    etapa = lupa:::.capacidad_etapa_dbi("desvio"), consulta_id = 1L,
    motivo = "execute command denied", sqlstate = NA_character_,
    tipo = "rechazada", reconocido = "permiso"
  ))
  expect_null(lupa:::.fallas_capacidad_ajenas_dbi(presupuesto))
})

test_that("si ninguna forma funciona se publica el motivo verdadero", {
  skip_on_cran()
  presupuesto <- lupa:::.presupuesto_dbi()
  presupuesto$forma_desvio <- 3L
  presupuesto[[paste0("fallas_", "son", "das")]] <- list(list(
    etapa = lupa:::.capacidad_etapa_dbi("desvio"), consulta_id = 1L,
    motivo = "execute command denied", sqlstate = NA_character_,
    tipo = "rechazada", reconocido = "permiso"
  ))
  detalle <- lupa:::.fallas_capacidad_ajenas_dbi(presupuesto)
  expect_identical(nrow(detalle), 1L)
  cobertura <- lupa:::.cobertura_fallas_capacidad_dbi(detalle)
  expect_identical(cobertura$estado, "advertido")
  expect_true(grepl(
    "la credencial no tiene permiso", cobertura$motivo,
    fixed = TRUE, useBytes = TRUE
  ))
  expect_true(grepl("execute command denied", cobertura$motivo,
                    fixed = TRUE, useBytes = TRUE))
})

test_that("el catalogo de una temporal usa sus propias columnas", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  pedir <- function(catalogo, crear, columnas) {
    enviadas <- character()
    resultado <- testthat::with_mocked_bindings(
      lupa:::.permisos_columnas_mysql_dbi(con, "`dbi_tmp_table`", NULL),
      .traer_consulta_dbi = function(conexion, sql, ...) {
        enviadas <<- c(enviadas, sql)
        if (grepl("information_schema.columns", sql, fixed = TRUE,
                  useBytes = TRUE)) return(catalogo)
        if (grepl("SHOW CREATE TABLE", sql, fixed = TRUE, useBytes = TRUE)) {
          return(crear)
        }
        if (grepl("SHOW COLUMNS", sql, fixed = TRUE, useBytes = TRUE)) {
          return(columnas)
        }
        data.frame()
      },
      .package = "lupa"
    )
    list(resultado = resultado, enviadas = enviadas)
  }
  catalogo <- data.frame(
    posicion = c(1L, 2L), columna = c("x", "y"), legible = c(1L, 1L),
    tipo_motor = c("int", "int"), tipo_objeto = NA_character_,
    not_null = c(0L, 0L), stringsAsFactors = FALSE
  )
  columnas <- data.frame(
    Field = c("x", "z"), Type = c("int", "int"),
    Null = c("YES", "YES"), stringsAsFactors = FALSE
  )
  permanente <- pedir(
    catalogo,
    data.frame(nombre = "dbi_tmp_table",
               crear = "CREATE TABLE `dbi_tmp_table` (x INT, y INT)"),
    columnas
  )
  expect_identical(as.character(permanente$resultado$columna), c("x", "y"))
  expect_identical(sum(grepl("SHOW CREATE TABLE", permanente$enviadas,
                             fixed = TRUE, useBytes = TRUE)), 1L)
  temporal <- pedir(
    catalogo,
    data.frame(nombre = "dbi_tmp_table",
               crear = "CREATE TEMPORARY TABLE `dbi_tmp_table` (x INT, z INT)"),
    columnas
  )
  expect_identical(as.character(temporal$resultado$columna), c("x", "z"))
  expect_true(any(grepl("SHOW CREATE TABLE", temporal$enviadas,
                        fixed = TRUE, useBytes = TRUE)))
  expect_true(any(grepl("SHOW COLUMNS", temporal$enviadas,
                        fixed = TRUE, useBytes = TRUE)))
  sola <- pedir(
    catalogo[0, , drop = FALSE],
    data.frame(nombre = "dbi_tmp_table",
               crear = "CREATE TEMPORARY TABLE `dbi_tmp_table` (x INT, z INT)"),
    columnas
  )
  expect_identical(as.character(sola$resultado$columna), c("x", "z"))
  expect_false(any(grepl("SHOW CREATE TABLE", sola$enviadas,
                         fixed = TRUE, useBytes = TRUE)))
  expect_true(any(grepl("SHOW COLUMNS", sola$enviadas,
                        fixed = TRUE, useBytes = TRUE)))
})

test_that("la marca temporal del catalogo evita una consulta adicional", {
  skip_on_cran()
  consultas <- character()
  consultar <- function(sql) {
    consultas <<- c(consultas, sql)
    stop("no debe consultar el motor")
  }
  conexion <- structure(list(), class = "conexion_falsa")
  expect_true(lupa:::.detectar_temporal_mysql_dbi(
    conexion, "`dbi_tmp_table`", consultar,
    catalogo = data.frame(lupa_temporal = "si", stringsAsFactors = FALSE)
  ))
  expect_false(lupa:::.detectar_temporal_mysql_dbi(
    conexion, "`dbi_tmp_table`", consultar,
    catalogo = data.frame(lupa_temporal = "no", stringsAsFactors = FALSE)
  ))
  expect_length(consultas, 0L)
})
