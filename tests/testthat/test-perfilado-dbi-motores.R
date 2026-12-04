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

test_that("el catalogo no hereda garantias de una temporal", {
  skip_on_cran()
  conexion <- structure(list(), class = "conexion_falsa")
  resultado <- testthat::with_mocked_bindings(
    lupa:::.catalogo_garantias_dbi(
      conexion, "tabla", temporal = TRUE
    ),
    .motor_clave_primaria = function(conexion) "mysql",
    .via_catalogo_garantias = function(conexion) "information_schema_mysql",
    .package = "lupa"
  )
  expect_length(resultado$clave$columnas, 0L)
  expect_false(identical(resultado$clave$garantia, "garantizada"))
  expect_length(resultado$catalogo$claves_unicas$nombre, 0L)
})

test_that("un no concluyente del catalogo usa SHOW CREATE TABLE", {
  skip_on_cran()
  conexion <- structure(list(), class = "conexion_falsa")
  catalogo <- data.frame(
    lupa_temporal = "no", stringsAsFactors = FALSE
  )
  attr(catalogo, "lupa_temporal_no_concluyente") <- TRUE
  enviadas <- character()
  temporal <- lupa:::.detectar_temporal_mysql_dbi(
    conexion, "`tabla`", function(sql) {
      enviadas <<- c(enviadas, sql)
      data.frame(
        Table = "tabla",
        `Create Table` = "CREATE TEMPORARY TABLE `tabla` (x INT)",
        stringsAsFactors = FALSE
      )
    }, catalogo = catalogo
  )
  expect_true(temporal)
  expect_identical(length(enviadas), 1L)
})

test_that("los nombres citados conservan puntos y comillas", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  conexion <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(conexion), add = TRUE)
  pedir <- function(nombre) {
    enviadas <- character()
    resultado <- testthat::with_mocked_bindings(
      lupa:::.permisos_columnas_mysql_dbi(conexion, nombre, NULL),
      .traer_consulta_dbi = function(conexion, sql, ...) {
        enviadas <<- c(enviadas, sql)
        data.frame()
      },
      .package = "lupa"
    )
    list(resultado = resultado, enviadas = enviadas)
  }
  punto <- pedir("`mi.tabla`")
  invertida <- pedir("`mi``tabla`")
  expect_null(punto$resultado)
  expect_null(invertida$resultado)
  expect_true(any(grepl(
    "table_name = 'mi.tabla'", punto$enviadas,
    fixed = TRUE, useBytes = TRUE
  )))
  expect_true(any(grepl(
    "table_name = 'mi`tabla'", invertida$enviadas,
    fixed = TRUE, useBytes = TRUE
  )))
})

test_that("el presupuesto de medicion se propaga desde SHOW CREATE TABLE", {
  skip_on_cran()
  conexion <- structure(list(), class = "conexion_falsa")
  error <- structure(
    list(message = "se agoto el presupuesto"),
    class = c("lupa_presupuesto_medicion_dbi", "error", "condition")
  )
  resultado <- tryCatch(
    lupa:::.detectar_temporal_mysql_dbi(
      conexion, "`tabla`", function(sql) stop(error)
    ),
    error = identity
  )
  expect_s3_class(resultado, "lupa_presupuesto_medicion_dbi")
})

test_that("una rutina STDEV no tapa una falla ajena en MySQL", {
  skip_on_cran()
  presupuesto <- lupa:::.presupuesto_dbi()
  presupuesto$forma_desvio <- 2L
  presupuesto$fallas_sondas <- list(list(
    etapa = paste0("son", "da_desvio"), consulta_id = 1L,
    motivo = "Query execution was interrupted", sqlstate = NA_character_,
    tipo = "cancelada", reconocido = "cancelada"
  ))
  resultado <- lupa:::.fallas_capacidad_ajenas_dbi(
    presupuesto, preparacion = list(motor = "mysql")
  )
  expect_identical(nrow(resultado), 1L)
  expect_null(lupa:::.fallas_capacidad_ajenas_dbi(
    presupuesto, preparacion = list(motor = "sqlserver")
  ))
})

test_that("la identificacion conserva catalogo y punto literal", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  literal <- lupa:::.normalizar_identificacion_tabla_dbi("a.b", TRUE)
  expect_true(lupa:::.es_id_dbi(literal))
  expect_identical(lupa:::.partes_id_dbi(literal)[["tabla"]], "a.b")
  partes <- lupa:::.piezas_tabla_cardinalidad_dbi(
    DBI::Id(catalog = "otra_base", table = "t")
  )
  expect_identical(partes$catalogo, "otra_base")
  expect_true(is.na(partes$esquema))
  expect_identical(partes$tabla, "t")
})

test_that("MariaDB conoce una vez si el catalogo lista temporales", {
  skip_on_cran()
  conexion <- structure(list(), class = "conexion_falsa")
  expect_true(testthat::with_mocked_bindings(
    lupa:::.temporales_catalogo_mariadb_dbi(conexion),
    .info_senas_conexion_dbi = function(conexion) {
      list(server_version = "11.8.2-MariaDB")
    },
    .senas_conexion_dbi = function(conexion) "mariadb 11.8.2",
    .package = "lupa"
  ))
  expect_false(testthat::with_mocked_bindings(
    lupa:::.temporales_catalogo_mariadb_dbi(conexion),
    .info_senas_conexion_dbi = function(conexion) {
      list(server_version = "11.1.2-MariaDB")
    },
    .senas_conexion_dbi = function(conexion) "mariadb 11.1.2",
    .package = "lupa"
  ))
  expect_true(testthat::with_mocked_bindings(
    lupa:::.temporales_catalogo_mariadb_dbi(conexion),
    .info_senas_conexion_dbi = function(conexion) {
      list(client_version = "8.0.46",
           server_version = "11.8.8-MariaDB-ubu2404")
    },
    .senas_conexion_dbi = function(conexion) "mariadb 11.8.8",
    .package = "lupa"
  ))
})

test_that("SHOW COLUMNS conserva decimal unsigned y no confunde enum", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  conexion <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(conexion), add = TRUE)
  respuesta <- testthat::with_mocked_bindings(
    lupa:::.permisos_columnas_mysql_dbi(conexion, "tabla", NULL),
    .traer_consulta_dbi = function(conexion, sql, ...) {
      if (grepl("SHOW COLUMNS", sql, fixed = TRUE, useBytes = TRUE)) {
        return(data.frame(
          Field = c("monto", "estado"),
          Type = c("decimal(65,30) unsigned", "enum('unsigned','ok')"),
          Null = c("YES", "YES"), stringsAsFactors = FALSE
        ))
      }
      data.frame()
    },
    .package = "lupa"
  )
  expect_identical(as.character(respuesta$tipo_motor),
                   c("decimal(65,30) unsigned", "enum"))
})

test_that("RMySQL prueba primero el nombre literal con punto", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  conexion <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(conexion), add = TRUE)
  respuesta <- testthat::with_mocked_bindings(
    lupa:::.probar_tabla_literal_mysql_dbi(conexion, "lupa.punto", NULL),
    .motor_permisos_columnas_dbi = function(conexion) "mysql",
    .consultar_dbi = function(conexion, sql, presupuesto, etapa) {
      list(ok = TRUE, datos = data.frame())
    },
    .package = "lupa"
  )
  expect_true(lupa:::.es_id_dbi(respuesta$tabla))
  expect_identical(lupa:::.partes_id_dbi(respuesta$tabla)[["tabla"]], "lupa.punto")
})

test_that("RMySQL conserva la via MySQL y separa la capacidad MariaDB", {
  skip_on_cran()
  conexion <- structure(list(), class = "MySQLConnection")
  expect_identical(testthat::with_mocked_bindings(
    lupa:::.motor_clave_primaria(conexion),
    .senas_conexion_dbi = function(conexion) "rmysql mariadb 11.8.2",
    .package = "lupa"
  ), "mysql")
  expect_true(testthat::with_mocked_bindings(
    lupa:::.temporales_catalogo_mariadb_dbi(conexion),
    .info_senas_conexion_dbi = function(conexion) {
      list(server_version = "11.8.2-MariaDB")
    },
    .senas_conexion_dbi = function(conexion) "rmysql mariadb 11.8.2",
    .package = "lupa"
  ))
})

test_that("la estabilidad temporal no arma el contador de la permanente", {
  skip_on_cran()
  conexion <- structure(list(), class = "conexion_falsa")
  expect_null(testthat::with_mocked_bindings(
    lupa:::.especificacion_contador_estabilidad_dbi(
      conexion, "tabla", "`tabla`", temporal = TRUE
    ),
    .motor_contador_estabilidad_dbi = function(conexion) "mariadb",
    .package = "lupa"
  ))
})

test_that("la prueba de capacidad MariaDB se cachea por conexion", {
  skip_on_cran()
  conexion <- structure(
    list(id = 1L), class = c("conexion_falsa", "DBIConnection")
  )
  llamadas <- 0L
  resultado <- testthat::with_mocked_bindings({
    primero <- lupa:::.temporales_catalogo_mariadb_dbi(conexion)
    segundo <- lupa:::.temporales_catalogo_mariadb_dbi(conexion)
    c(primero, segundo, llamadas)
  },
    .sondar_temporales_catalogo_mariadb_dbi = function(conexion) {
      llamadas <<- llamadas + 1L
      TRUE
    },
    .package = "lupa"
  )
  expect_identical(as.logical(resultado[1:2]), c(TRUE, TRUE))
  expect_identical(as.integer(resultado[[3L]]), 1L)
})

test_that("el prefijo de proxy no declara capacidad MariaDB", {
  skip_on_cran()
  conexion <- structure(list(id = "proxy"), class = "conexion_falsa")
  expect_false(testthat::with_mocked_bindings(
    lupa:::.temporales_catalogo_mariadb_dbi(conexion),
    .info_senas_conexion_dbi = function(conexion) {
      list(server_version = "5.5.5-11.8.8-MariaDB-ubu2404")
    },
    .senas_conexion_dbi = function(conexion) "mariadb 11.8.8",
    .package = "lupa"
  ))
})

test_that("medir conserva el punto literal con RMySQL", {
  skip_on_cran()
  modelo <- structure(list(
    metricas = list(list(entidad = "P"))
  ), class = "modelo_falso")
  conexion <- structure(list(), class = "conexion_falsa")
  resultado <- testthat::with_mocked_bindings(
    lupa:::.resolver_tablas_medir_dbi(modelo, conexion, "lupa.punto"),
    .existe_tabla_dbi = function(conexion, tabla) FALSE,
    .probar_tabla_literal_mysql_dbi = function(conexion, tabla, presupuesto) {
      list(tabla = DBI::Id(table = tabla), existe = TRUE)
    },
    .package = "lupa"
  )
  expect_true(lupa:::.es_id_dbi(resultado$fisicas$P))
  expect_identical(
    lupa:::.partes_id_dbi(resultado$fisicas$P)[["tabla"]], "lupa.punto"
  )
})

test_that("las consultas directas respetan el saldo de max_consultas", {
  skip_on_cran()
  presupuesto <- lupa:::.presupuesto_dbi(1L)
  expect_true(lupa:::.reservar_dbi(presupuesto, etapa = "metadatos"))
  expect_false(lupa:::.reservar_dbi(presupuesto, etapa = "metadatos"))
  expect_identical(as.numeric(presupuesto$usadas), 1)
  expect_true(isTRUE(presupuesto$agotado))
  expect_identical(length(presupuesto$consultas_emitidas), 1L)
  expect_identical(length(presupuesto$consultas_bloqueadas), 1L)
})
