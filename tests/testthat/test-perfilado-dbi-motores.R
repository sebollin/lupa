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

test_that("solo la marca temporal positiva del catalogo es concluyente", {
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
  expect_length(consultas, 1L)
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
          Field = c("monto", "entero", "estado"),
          Type = c("decimal(65,30) unsigned", "int(10) unsigned zerofill",
                   "enum('unsigned','ok')"),
          Null = c("YES", "YES", "YES"), stringsAsFactors = FALSE
        ))
      }
      data.frame()
    },
    .package = "lupa"
  )
  expect_identical(as.character(respuesta$tipo_motor),
                   c("decimal(65,30) unsigned", "int unsigned", "enum"))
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

test_that("RMySQL conserva la via MySQL", {
  skip_on_cran()
  conexion <- structure(list(), class = "MySQLConnection")
  expect_identical(testthat::with_mocked_bindings(
    lupa:::.motor_clave_primaria(conexion),
    .senas_conexion_dbi = function(conexion) "rmysql mariadb 11.8.2",
    .package = "lupa"
  ), "mysql")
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

test_that("la sonda de desvio no toca Random.seed y respeta el motor", {
  skip_on_cran()
  conexion <- structure(list(), class = "conexion_falsa")
  presupuesto <- lupa:::.presupuesto_dbi()
  semilla <- c(10403L, 1L, 2L, 3L)
  .Random.seed <- semilla
  sql <- character()
  testthat::with_mocked_bindings(
    lupa:::.sondar_forma_desvio(conexion, presupuesto, function(x) x),
    .senas_conexion_dbi = function(conexion) "mariadb 11.8",
    .sondear_candidata_dbi = function(conexion, sentencia, etapa, correr) {
      sql <<- c(sql, sentencia)
      list(ok = TRUE)
    },
    .package = "lupa"
  )
  expect_identical(.Random.seed, semilla)
  expect_identical(as.integer(presupuesto$forma_desvio), 1L)
  expect_length(sql, 1L)
  expect_false(any(grepl("STDEV", sql, fixed = TRUE, useBytes = TRUE)))
})

test_that("SQLite sondea STDDEV_SAMP y STDEV", {
  skip_on_cran()
  conexion <- structure(list(), class = "conexion_falsa")
  presupuesto <- lupa:::.presupuesto_dbi()
  sql <- character()
  testthat::with_mocked_bindings(
    lupa:::.sondar_forma_desvio(conexion, presupuesto, function(x) x),
    .senas_conexion_dbi = function(conexion) "sqlite 3.45",
    .sondear_candidata_dbi = function(conexion, sentencia, etapa, correr) {
      sql <<- c(sql, sentencia)
      list(ok = grepl("STDEV", sentencia, fixed = TRUE, useBytes = TRUE) &&
             !grepl("STDDEV_SAMP", sentencia, fixed = TRUE, useBytes = TRUE))
    },
    .package = "lupa"
  )
  expect_identical(as.integer(presupuesto$forma_desvio), 2L)
  expect_length(sql, 2L)
  expect_true(grepl("STDDEV_SAMP", sql[[1L]], fixed = TRUE, useBytes = TRUE))
  expect_true(grepl("STDEV", sql[[2L]], fixed = TRUE, useBytes = TRUE))
})

test_that("la forma alternativa no usa STDEV fuera de SQL Server", {
  skip_on_cran()
  formas <- lupa:::.formas_desvio_dbi(
    "`t`", "`x`", function(x) x, senas = "duckdb",
    centro = 0, tipo = "DOUBLE"
  )
  expect_false(any(grepl("STDEV", formas, fixed = TRUE, useBytes = TRUE)))
  formas_sqlite <- lupa:::.formas_desvio_dbi(
    "`t`", "`x`", function(x) x, senas = "sqlite",
    centro = 0, tipo = "REAL"
  )
  expect_true(grepl("STDEV", formas_sqlite[[2L]], fixed = TRUE, useBytes = TRUE))
  detalle <- lupa:::.fallas_capacidad_ajenas_dbi(
    structure({
      p <- lupa:::.presupuesto_dbi()
      p$forma_desvio <- 2L
      p$fallas_sondas <- list(list(
        etapa = "sonda_desvio", consulta_id = 1L,
        motivo = "cancelada", sqlstate = NA_character_,
        tipo = "cancelada", reconocido = "cancelada"
      ))
      p
    }),
    preparacion = list(motor = "duckdb")
  )
  expect_identical(nrow(detalle), 1L)
})

test_that("la falta de saldo deja desconocida la identidad temporal", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  conexion <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(conexion), add = TRUE)
  presupuesto <- lupa:::.presupuesto_dbi(1L)
  catalogo <- data.frame(
    posicion = 1L, columna = "permanente", legible = 1L,
    tipo_motor = "int", tipo_objeto = NA_character_, not_null = 0L,
    stringsAsFactors = FALSE
  )
  resultado <- testthat::with_mocked_bindings(
    lupa:::.permisos_columnas_mysql_dbi(
      conexion, "`lupa_p5675_temporal`", presupuesto
    ),
    .traer_consulta_dbi = function(conexion, sql, ...) {
      if (grepl("information_schema.columns", sql, fixed = TRUE,
                useBytes = TRUE)) return(catalogo)
      data.frame()
    },
    .package = "lupa"
  )
  expect_true(isTRUE(resultado$temporal_desconocida))
  expect_length(resultado$tipos_motor, 0L)
  expect_match(resultado$motivo_temporal, "no se sabe qu\u00e9 tabla se lee",
               fixed = TRUE)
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

test_that("la capacidad no deja conexiones ni usa azar global", {
  skip_on_cran()
  ns <- asNamespace("lupa")
  expect_false(exists(".CAPACIDADES_DBI", envir = ns, inherits = FALSE))
  expect_false(exists(".sondar_temporales_catalogo_mariadb_dbi",
                      envir = ns, inherits = FALSE))
  semilla <- c(2207L, 1L, 2L, 3L)
  .Random.seed <- semilla
  presupuesto <- lupa:::.presupuesto_dbi(4L)
  for (i in seq_len(4L)) {
    expect_true(lupa:::.reservar_dbi(presupuesto, etapa = "capacidad"))
  }
  expect_identical(.Random.seed, semilla)
  expect_identical(as.numeric(presupuesto$usadas), 4)
  expect_false(isTRUE(presupuesto$agotado))
  expect_false(lupa:::.reservar_dbi(presupuesto, etapa = "capacidad"))
  expect_true(isTRUE(presupuesto$agotado))
})

test_that("la resolucion de nombres reserva cada puerta", {
  skip_on_cran()
  modelo <- structure(list(
    metricas = list(list(entidad = "P"))
  ), class = "modelo_falso")
  conexion <- structure(list(), class = "conexion_falsa")
  for (motor in c("sqlite", "duckdb", "postgresql", "sqlserver",
                  "mysql", "mariadb")) {
    n_existe <- 0L
    n_literal <- 0L
    contador <- new.env(parent = emptyenv())
    contador$n <- 0L
    contador$tope <- 2L
    contador$sql <- character()
    testthat::with_mocked_bindings(
      lupa:::.resolver_tablas_medir_dbi(
        modelo, conexion, "lupa.punto", contador = contador
      ),
      .existe_tabla_dbi = function(conexion, tabla) {
        n_existe <<- n_existe + 1L
        FALSE
      },
      .probar_tabla_literal_mysql_dbi = function(conexion, tabla, presupuesto,
                                                 contador = NULL) {
        n_literal <<- n_literal + 1L
        list(tabla = DBI::Id(table = tabla), existe = TRUE)
      },
      .package = "lupa"
    )
    expect_identical(n_existe, 1L)
    expect_identical(n_literal, 1L)
    expect_identical(as.numeric(contador$n), 2)
  }
})

test_that("los nombres visibles llegan al esquema si la temporal es incierta", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  conexion <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(conexion), add = TRUE)
  campos <- testthat::with_mocked_bindings(
    lupa:::.campos_dbi(conexion, "t", "t", NULL),
    .motor_permisos_columnas_dbi = function(conexion) "mysql",
    .listar_campos_dbi = function(conexion, tabla) c("x", "z"),
    .permisos_columnas_dbi = function(conexion, tabla_sql, presupuesto, ...) {
      list(
        temporal_desconocida = TRUE,
        motivo_temporal = "identidad incierta",
        sql_catalogo = "catalogo",
        columna = character(), tipos_motor = character()
      )
    },
    .package = "lupa"
  )
  expect_identical(campos$campos, c("x", "z"))
  expect_true(isTRUE(campos$temporal_desconocida))
  esquema <- lupa:::.esquema_minimo_por_presupuesto_dbi(
    conexion, "t", campos$campos, campos, campos$motivo
  )
  expect_match(esquema$sql, "SELECT `x`, `z` FROM", fixed = TRUE)
  expect_false(grepl("SELECT  FROM", esquema$sql, fixed = TRUE))
  expect_true(all(is.na(esquema$tipos)))
})

test_that("lo que dbListFields ve se publica sin catalogo", {
  skip_on_cran()
  conexion <- structure(list(), class = "conexion_falsa")
  salida <- testthat::with_mocked_bindings(
    lupa:::.campos_dbi(conexion, "t", "t", NULL),
    .columnas_tabla_dbi = function(conexion, tabla, tabla_sql, presupuesto) {
      list(
        campos = c("x", "z"), temporal_desconocida = TRUE,
        origen = "dbListFields", motivo = "identidad incierta",
        tipos_motor = c(x = NA_character_, z = NA_character_),
        motor = "mysql"
      )
    },
    .package = "lupa"
  )
  expect_identical(salida$campos, c("x", "z"))
  expect_identical(salida$origen, "dbListFields")
})

test_that("la contradiccion sin las dos cuentas queda no verificada", {
  skip_on_cran()
  resultado <- lupa:::.evaluar_estabilidad_dbi(
    "t", antes = list(n_filas = NA_real_),
    despues = list(ok = TRUE, n_filas = 10),
    cobertura_cambio = data.frame(columna = "x", stringsAsFactors = FALSE)
  )
  expect_identical(resultado$estado, "no_verificada")
  expect_false(any(grepl("contradiccion", resultado$motivo, fixed = TRUE,
                         useBytes = TRUE)))
})

test_that("una tabla inexistente conserva el error de tabla con tope bajo", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  conexion <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(conexion), add = TRUE)
  expect_error(
    lupa::perfilar_dbi(conexion, "lupa_no_existe_5675", max_consultas = 1),
    class = "lupa_error_tabla_dbi"
  )
})

test_that("el motor de SQLite se reconoce al publicar el aviso de desvio", {
  skip_on_cran()
  presupuesto <- lupa:::.presupuesto_dbi()
  presupuesto$forma_desvio <- 2L
  presupuesto[[paste0("fallas_", "son", "das")]] <- list(list(
    etapa = lupa:::.capacidad_etapa_dbi("desvio"), consulta_id = 1L,
    motivo = "execute command denied", sqlstate = NA_character_,
    tipo = "rechazada", reconocido = "permiso"
  ))
  expect_null(lupa:::.fallas_capacidad_ajenas_dbi(
    presupuesto, preparacion = list(motor = "sqlite")
  ))
})

test_that("SQLite saca la raiz de dos pasadas en el motor y una conexion heredada es SQLite", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  formas <- lupa:::.formas_desvio_dbi(
    "t", "x", identity, senas = "sqlite"
  )
  expect_true(grepl("SQRT(", formas[[3]], fixed = TRUE, useBytes = TRUE))
  # La conexion cruda carga RSQLite, que define la clase de la que se hereda.
  cruda <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(cruda), add = TRUE)
  if (!methods::isClass("ConexionHeredadaSQLiteLupa")) {
    methods::setClass("ConexionHeredadaSQLiteLupa",
                      contains = "SQLiteConnection")
  }
  heredada <- methods::new("ConexionHeredadaSQLiteLupa")
  for (ranura in methods::slotNames(cruda)) {
    methods::slot(heredada, ranura) <- methods::slot(cruda, ranura)
  }
  DBI::dbWriteTable(cruda, "t", data.frame(x = c(1, 7, 3, 9)))
  perfil <- suppressWarnings(lupa::perfilar_dbi(
    heredada, "t", metricas = c("basicos", "desvio"),
    proteger_datos_personales = FALSE
  ))
  expect_equal(perfil$resumen_tabla$columnas$desvio, stats::sd(c(1, 7, 3, 9)))
})

test_that("las clases dinamicas de bloques concilian sus consultas", {
  skip_on_cran()
  clases <- c(
    "portones (esquema y sondas)",
    "pruebas de capacidad de la fuente por bloques",
    "fuente por bloques (dbSendQuery + dbFetch)",
    "media, mediana y desvio de los decimales en el decimal",
    "muestra", "verificacion de estabilidad (conteo y agregado final)"
  )
  expect_identical(
    lupa:::.clase_consulta_por_etapa_dbi("sonda_collation_dbi", clases),
    "pruebas de capacidad de la fuente por bloques"
  )
  expect_identical(
    lupa:::.clase_consulta_por_etapa_dbi("fuente_bloques", clases),
    "fuente por bloques (dbSendQuery + dbFetch)"
  )
  expect_identical(
    lupa:::.clase_consulta_por_etapa_dbi("basicos", clases),
    "media, mediana y desvio de los decimales en el decimal"
  )
  expect_identical(
    lupa:::.clase_consulta_por_etapa_dbi("verificacion_estabilidad", clases),
    "verificacion de estabilidad (conteo y agregado final)"
  )
})

test_that("con el presupuesto agotado la salida conserva sus columnas y declaraciones", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("duckdb")
  datos <- data.frame(
    id = 1:60, x = ((1:60) %% 17) / 4, g = rep(letters[1:4], 15L),
    stringsAsFactors = FALSE
  )
  sqlite <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(sqlite), add = TRUE)
  DBI::dbWriteTable(sqlite, "t", datos)
  perfil <- suppressWarnings(lupa::perfilar_dbi(
    sqlite, "t", bloque_filas = 20L, max_consultas = 1L
  ))
  columnas <- perfil$resumen_tabla$columnas
  bloques <- c("n_nan", "n_infinito_positivo", "n_infinito_negativo",
               "longitud_minima", "longitud_maxima", "longitud_media")
  expect_true(all(bloques %in% names(columnas)))
  expect_true(all(is.na(unlist(columnas[bloques]))))
  familias <- perfil$resumen_tabla$meta$familias
  expect_setequal(names(familias), c("id", "x", "g"))
  expect_identical(familias$x$conteos$estado, "no_disponible")
  expect_true(is.na(familias$x$conteos$resultado$n_validos))
  expect_match(familias$x$conteos$motivo, "max_consultas", fixed = TRUE)
  expect_false(is.null(perfil$resumen_tabla$meta$clave))
  expect_identical(perfil$resumen_tabla$meta$clave$garantia, "desconocida")
  expect_true("antes" %in% names(perfil$resumen_tabla$meta$estabilidad))

  duck <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(duck, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(duck, "t", datos)
  perfil <- suppressWarnings(lupa::perfilar_dbi(
    duck, "t", bloque_filas = 20L, max_consultas = 1L
  ))
  clave <- perfil$resumen_tabla$meta$fuente_bloques$clave
  expect_false(is.null(clave))
  expect_identical(clave$garantia, "desconocida")
  expect_match(clave$motivo, "max_consultas", fixed = TRUE)
  expect_lte(perfil$resumen_tabla$meta$consultas$emitidas, 1)
})

test_that("la muestra del motor no pasa el tope de consultas", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("duckdb")
  datos <- data.frame(
    id = 1:40, x = (1:40) / 3, s = rep(c("a", "b"), 20L),
    stringsAsFactors = FALSE
  )
  sqlite <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(sqlite), add = TRUE)
  DBI::dbWriteTable(sqlite, "t", datos)
  duck <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(duck, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(duck, "t", datos)
  for (conexion in list(sqlite, duck)) {
    for (tope in c(1, 2, 5, 10)) {
      perfil <- suppressWarnings(suppressMessages(lupa::perfilar_dbi(
        conexion, "t", universo = "muestra_motor", muestra_motor = 2L,
        max_consultas = tope, proteger_datos_personales = FALSE
      )))
      expect_lte(perfil$resumen_tabla$meta$consultas$emitidas, tope)
    }
  }
})

test_that("con un tope bajo un DBI::Id y un nombre calificado no abortan ni pierden columnas", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("duckdb")
  datos <- data.frame(id = 1:30, x = (1:30) / 3, g = rep(c("a", "b"), 15L),
                      stringsAsFactors = FALSE)
  sqlite <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(sqlite), add = TRUE)
  DBI::dbWriteTable(sqlite, "t", datos)
  duck <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(duck, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(duck, "t", datos)
  perfil <- function(conexion, tabla, tope) {
    suppressWarnings(suppressMessages(lupa::perfilar_dbi(
      conexion, tabla, max_consultas = tope, proteger_datos_personales = FALSE
    )))
  }
  # Un `Id` va por el esquema de un viaje, como el nombre de texto.
  p <- perfil(sqlite, DBI::Id(table = "t"), 1L)
  expect_setequal(p$resumen_tabla$columnas$columna, c("id", "x", "g"))
  p <- perfil(duck, DBI::Id(table = "t"), 3L)
  expect_setequal(p$resumen_tabla$columnas$columna, c("id", "x", "g"))
  # Un nombre con punto cuya forma calificada no se llego a probar no se declara
  # inexistente.
  expect_no_error(perfil(sqlite, "main.t", 1L))
  # Sin ningun nombre leido (la guarda de DuckDB gasta los dos viajes), la tabla
  # de columnas conserva sus columnas.
  p <- perfil(duck, "t", 2L)
  expect_identical(nrow(p$resumen_tabla$columnas), 0L)
  expect_true("n_valores_excluidos_resumen" %in% names(p$resumen_tabla$columnas))
})

test_that("sin nombres leidos el perfil lo declara y no da por inexistente una columna", {
  skip_on_cran()
  skip_if_not_installed("duckdb")
  duck <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(duck, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(duck, "t", data.frame(
    id = 1:6, x = c(1, 2, 3, 4, 5, -99), g = c("a", "b", "NS/NC", "c", "d", "e"),
    stringsAsFactors = FALSE
  ))
  # La guarda de transaccion de DuckDB gasta los dos viajes: ningun nombre se
  # lee. Cada argumento que nombra columnas queda declarado sin aplicar, y la
  # columna `g`, que existe, no se declara inexistente.
  argumentos <- list(
    columnas_opcionales = list(columnas_opcionales = "g"),
    aplicabilidad = list(aplicabilidad = list(x = ~ id > 0)),
    columnas_codigo = list(columnas_codigo = "g"),
    cadenas_ausencia = list(cadenas_ausencia = list(g = "NS/NC")),
    sentinelas_numericos = list(sentinelas_numericos = list(x = -99)),
    periodos = list(periodos = c(inicio = "id", fin = "x")),
    orden_muestra = list(orden_muestra = "id")
  )
  for (argumento in names(argumentos)) {
    avisos <- list()
    perfil <- withCallingHandlers(
      suppressMessages(do.call(lupa::perfilar_dbi, c(
        list(duck, "t", max_consultas = 2L, proteger_datos_personales = FALSE),
        argumentos[[argumento]]
      ))),
      warning = function(w) {
        avisos[[length(avisos) + 1L]] <<- w
        invokeRestart("muffleWarning")
      }
    )
    rt <- perfil$resumen_tabla
    expect_identical(nrow(rt$columnas), 0L, info = argumento)
    expect_identical(rt$meta$nombres_columnas$leidos, FALSE, info = argumento)
    expect_identical(rt$meta$nombres_columnas$argumentos_sin_aplicar, argumento,
                     info = argumento)
    expect_true(argumento %in% rt$cobertura$elemento, info = argumento)
    expect_true(any(grepl("No se leyeron los nombres de las columnas",
                          rt$cobertura$motivo, fixed = TRUE)), info = argumento)
    # Ni "la tabla no tiene columnas" ni "no hace falta hacer nada".
    expect_false(any(grepl("no tiene columnas comparables", rt$cobertura$motivo,
                           fixed = TRUE)), info = argumento)
    expect_false(any(grepl("No hace falta hacer nada", rt$cobertura$como_resolverlo,
                           fixed = TRUE)), info = argumento)
    expect_true(any(vapply(avisos, inherits, logical(1L),
                           what = "lupa_aviso_esquema_dbi")), info = argumento)
    expect_lte(rt$meta$consultas$emitidas, 2)
  }
  # Con los nombres leidos, la misma columna inexistente sigue siendo un error.
  expect_error(
    suppressWarnings(lupa::perfilar_dbi(duck, "t", columnas_codigo = "nada")),
    "inexistentes"
  )
})

test_that("la corroboracion declarada tiene los campos de una hecha y el motivo de la tabla", {
  skip_on_cran()
  skip_if_not_installed("duckdb")
  skip_if_not_installed("RSQLite")
  duck <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(duck, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(duck, "t", data.frame(id = 1:30, x = (1:30) / 4))
  sqlite <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(sqlite), add = TRUE)
  DBI::dbWriteTable(sqlite, "t", data.frame(id = 1:30, x = (1:30) / 4))
  hecha <- suppressWarnings(suppressMessages(lupa::perfilar_dbi(
    sqlite, "t", proteger_datos_personales = FALSE
  )))$resumen_tabla$meta$corroboracion_bloques
  # DuckDB no lee por bloques: la fila de la tabla dice por que, y no la de
  # una parte del bloque (los patrones).
  declarada <- suppressWarnings(suppressMessages(lupa::perfilar_dbi(
    duck, "t", bloque_filas = 9L, proteger_datos_personales = FALSE
  )))$resumen_tabla$meta$corroboracion_bloques
  expect_true(all(names(hecha) %in% names(declarada)))
  expect_true(is.na(declarada$no_corroboradas))
  expect_match(declarada$motivo, "fuente_bloques_no_disponible", fixed = TRUE)
  expect_false(grepl("se_resuelve_en_perfil_muestra", declarada$motivo,
                     fixed = TRUE))
})

test_that("un permiso negado que no dice si la tabla existe no se lee como que existe", {
  skip_on_cran()
  # MySQL y MariaDB contestan `command denied ... for table` tambien para una
  # tabla que no existe; PostgreSQL contesta `permission denied for schema`
  # antes de buscarla. `permission denied for table` si dice que existe.
  for (motivo in c(
    "SELECT command denied to user 'ro'@'localhost' for table `lupa`.`nada`",
    "Access denied for user 'ro'@'%' to database 'otra'",
    "ERROR:  permission denied for schema privado"
  )) {
    mensaje <- .mensaje_tabla_inaccesible_dbi(motivo)
    expect_match(mensaje, "no tiene permiso para verla: el", fixed = TRUE,
                 info = motivo)
    expect_false(grepl("La tabla existe", mensaje, fixed = TRUE), info = motivo)
    expect_match(mensaje, "no dice si la tabla existe", fixed = TRUE,
                 info = motivo)
  }
  expect_match(
    .mensaje_tabla_inaccesible_dbi("ERROR:  permission denied for table t"),
    "La tabla existe pero", fixed = TRUE
  )
  # Rechazada la consulta de cero filas por otra causa, el mensaje no nombra
  # una comprobacion que no se hizo.
  mensaje <- .mensaje_tabla_inaccesible_dbi(
    "Table 'lupa.nada' doesn't exist", via = "cero_filas"
  )
  expect_match(mensaje, "consulta de cero filas", fixed = TRUE)
  expect_false(grepl("dbExistsTable", mensaje, fixed = TRUE))
})

test_that("PostgreSQL: sin permiso sobre la tabla o el esquema un tope bajo no calla el error", {
  skip_on_cran()
  skip_if_not_installed("RPostgres")
  duenio <- tryCatch(DBI::dbConnect(
    RPostgres::Postgres(), host = Sys.getenv("LUPA_PG_HOST", "127.0.0.1"),
    port = as.integer(Sys.getenv("LUPA_PG_PORT", "55432")),
    user = Sys.getenv("LUPA_PG_USER", "postgres"),
    password = Sys.getenv("LUPA_PG_PASSWORD", "lupa"),
    dbname = Sys.getenv("LUPA_PG_DBNAME", "lupa")
  ), error = function(e) NULL)
  skip_if(is.null(duenio), "PostgreSQL no disponible.")
  on.exit(DBI::dbDisconnect(duenio), add = TRUE)
  rol <- "lupa_pdm_sin_select"
  esquema <- "lupa_pdm_privado"
  clave <- paste0(sample(c(letters, LETTERS, 0:9), 20L, TRUE), collapse = "")
  limpiar <- function() {
    try(DBI::dbExecute(duenio, "DROP TABLE IF EXISTS lupa_pdm_oculta"), silent = TRUE)
    try(DBI::dbExecute(duenio, paste0("DROP SCHEMA IF EXISTS ", esquema, " CASCADE")),
        silent = TRUE)
    try(DBI::dbExecute(duenio, paste0("DROP ROLE IF EXISTS ", rol)), silent = TRUE)
  }
  limpiar()
  on.exit(limpiar(), add = TRUE, after = FALSE)
  DBI::dbExecute(duenio, "CREATE TABLE lupa_pdm_oculta (a INT, b INT)")
  DBI::dbExecute(duenio, paste0("CREATE SCHEMA ", esquema))
  DBI::dbExecute(duenio, paste0("CREATE TABLE ", esquema, ".t (a INT)"))
  creado <- tryCatch({
    DBI::dbExecute(duenio, paste0("CREATE ROLE ", rol, " LOGIN PASSWORD '", clave, "'"))
    TRUE
  }, error = function(e) FALSE)
  skip_if(!creado, "La credencial no puede crear un rol.")
  lector <- DBI::dbConnect(
    RPostgres::Postgres(), host = Sys.getenv("LUPA_PG_HOST", "127.0.0.1"),
    port = as.integer(Sys.getenv("LUPA_PG_PORT", "55432")), user = rol,
    password = clave, dbname = Sys.getenv("LUPA_PG_DBNAME", "lupa")
  )
  on.exit(DBI::dbDisconnect(lector), add = TRUE, after = FALSE)
  for (objetivo in list("lupa_pdm_oculta", DBI::Id(schema = esquema, table = "t"))) {
    for (tope in 1:4) {
      perfil <- tryCatch(suppressWarnings(suppressMessages(lupa::perfilar_dbi(
        lector, objetivo, max_consultas = tope, proteger_datos_personales = FALSE
      ))), error = function(e) e)
      info <- paste(format(objetivo), "tope", tope)
      if (!inherits(perfil, "error")) {
        # Solo si el saldo no dejo consultar el catalogo, y declarado.
        rt <- perfil$resumen_tabla
        expect_identical(nrow(rt$columnas), 0L)
        expect_identical(rt$meta$nombres_columnas$leidos, FALSE, info = info)
        expect_false(is.na(rt$meta$nombres_columnas$rechazo_permiso), info = info)
        expect_identical(tope, 1L, info = info)
      } else if (identical(objetivo, DBI::Id(schema = esquema, table = "t"))) {
        expect_false(grepl("La tabla existe", conditionMessage(perfil),
                           fixed = TRUE), info = info)
      }
    }
  }
})

test_that("la forma de lo que nombra columnas se valida siempre, en el plan y en la corrida", {
  skip_on_cran()
  skip_if_not_installed("duckdb")
  duck <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(duck, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(duck, "t", data.frame(
    id = 1:4, x = c(1, 2, 3, 4), f = as.Date("2020-01-01") + 0:3,
    h = as.Date("2021-01-01") + 0:3
  ))
  malas <- list(
    list(periodos = list(p = list(inicio = "f"))),
    list(periodos = list(p = list(inicio = "f", fin = "h", otro = 1))),
    list(periodos = list(p = list(inicio = "f", fin = "f"))),
    list(aplicabilidad = list(x = "no es una formula")),
    list(columnas_opcionales = 5),
    list(clave = 5)
  )
  # Con tope 2 no se leen los nombres (la guarda de DuckDB gasta el saldo), y
  # con `Inf` si: la forma se rechaza igual en los dos, y en el plan.
  for (tope in c(2, Inf)) {
    for (argumentos in malas) {
      info <- paste(names(argumentos), "tope", tope)
      expect_error(suppressWarnings(do.call(lupa::perfilar_dbi, c(
        list(duck, "t", max_consultas = tope), argumentos
      ))), class = "lupa_error_argumento_dbi", info = info)
      expect_error(suppressWarnings(do.call(lupa::plan_perfilado_dbi, c(
        list(duck, "t", max_consultas = tope), argumentos
      ))), class = "lupa_error_argumento_dbi", info = info)
    }
  }
})

test_that("sin nombres leidos, `clave` y los demas argumentos no se declaran inexistentes", {
  skip_on_cran()
  skip_if_not_installed("duckdb")
  duck <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(duck, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(duck, "t", data.frame(id = 1:4, x = c(1, 2, 3, 4)))
  for (argumentos in list(
    list(clave = "id"), list(columnas_sin_ceros = "x"),
    list(dominios = list(x = list(tipo = "rango", minimo = 0, maximo = 9)))
  )) {
    nombre <- names(argumentos)
    perfil <- suppressWarnings(suppressMessages(do.call(lupa::perfilar_dbi, c(
      list(duck, "t", max_consultas = 2L, proteger_datos_personales = FALSE),
      argumentos
    ))))
    expect_identical(perfil$resumen_tabla$meta$nombres_columnas$leidos, FALSE,
                     info = nombre)
    expect_true(nombre %in%
                  perfil$resumen_tabla$meta$nombres_columnas$argumentos_sin_aplicar,
                info = nombre)
  }
  expect_no_error(suppressWarnings(lupa::plan_perfilado_dbi(
    duck, "t", max_consultas = 2L, clave = "id"
  )))
  # Con los nombres leidos, la misma `clave` inexistente es un error.
  expect_error(
    suppressWarnings(lupa::perfilar_dbi(duck, "t", clave = "nada")),
    "no est"
  )
})

test_that("sin recorrido por bloques las filas no se publican como 0", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  sqlite <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(sqlite), add = TRUE)
  DBI::dbWriteTable(sqlite, "t", data.frame(id = 1:5, x = (1:5) / 2))
  for (tope in 1:3) {
    perfil <- suppressWarnings(suppressMessages(lupa::perfilar_dbi(
      sqlite, "t", bloque_filas = 10L, max_consultas = tope,
      proteger_datos_personales = FALSE
    )))
    expect_true(is.na(perfil$resumen_tabla$meta$filas), info = tope)
  }
  perfil <- suppressWarnings(suppressMessages(lupa::perfilar_dbi(
    sqlite, "t", bloque_filas = 10L, proteger_datos_personales = FALSE
  )))
  expect_identical(as.numeric(perfil$resumen_tabla$meta$filas), 5)
})

test_that("PostgreSQL: lo que el catalogo dice que no se lee no se pierde con tope 2", {
  skip_on_cran()
  skip_if_not_installed("RPostgres")
  duenio <- tryCatch(DBI::dbConnect(
    RPostgres::Postgres(), host = Sys.getenv("LUPA_PG_HOST", "127.0.0.1"),
    port = as.integer(Sys.getenv("LUPA_PG_PORT", "55432")),
    user = Sys.getenv("LUPA_PG_USER", "postgres"),
    password = Sys.getenv("LUPA_PG_PASSWORD", "lupa"),
    dbname = Sys.getenv("LUPA_PG_DBNAME", "lupa")
  ), error = function(e) NULL)
  skip_if(is.null(duenio), "PostgreSQL no disponible.")
  on.exit(DBI::dbDisconnect(duenio), add = TRUE)
  rol <- "lupa_pdm_insert"
  clave <- paste0(sample(c(letters, LETTERS, 0:9), 20L, TRUE), collapse = "")
  limpiar <- function() {
    try(DBI::dbExecute(duenio, "DROP TABLE IF EXISTS lupa_pdm_ci"), silent = TRUE)
    try(DBI::dbExecute(duenio, "DROP TABLE IF EXISTS lupa_pdm_sn"), silent = TRUE)
    try(DBI::dbExecute(duenio, paste0("DROP ROLE IF EXISTS ", rol)), silent = TRUE)
  }
  limpiar()
  on.exit(limpiar(), add = TRUE, after = FALSE)
  DBI::dbExecute(duenio, "CREATE TABLE lupa_pdm_ci (id INT, a INT, g TEXT, secreto TEXT)")
  DBI::dbExecute(duenio, "INSERT INTO lupa_pdm_ci VALUES (1, 2, 'x', 's'), (3, 4, 'y', 't')")
  DBI::dbExecute(duenio, "CREATE TABLE lupa_pdm_sn (id INT, a INT)")
  creado <- tryCatch({
    DBI::dbExecute(duenio, paste0("CREATE ROLE ", rol, " LOGIN PASSWORD '", clave, "'"))
    DBI::dbExecute(duenio, paste0("GRANT SELECT (id, a), INSERT (secreto) ON lupa_pdm_ci TO ", rol))
    DBI::dbExecute(duenio, paste0("GRANT INSERT ON lupa_pdm_sn TO ", rol))
    TRUE
  }, error = function(e) FALSE)
  skip_if(!creado, "La credencial no puede crear un rol.")
  lector <- DBI::dbConnect(
    RPostgres::Postgres(), host = Sys.getenv("LUPA_PG_HOST", "127.0.0.1"),
    port = as.integer(Sys.getenv("LUPA_PG_PORT", "55432")), user = rol,
    password = clave, dbname = Sys.getenv("LUPA_PG_DBNAME", "lupa")
  )
  on.exit(DBI::dbDisconnect(lector), add = TRUE, after = FALSE)
  for (tope in 2:4) {
    rt <- suppressWarnings(suppressMessages(lupa::perfilar_dbi(
      lector, "lupa_pdm_ci", max_consultas = tope, proteger_datos_personales = FALSE
    )))$resumen_tabla
    for (columna in c("g", "secreto")) {
      expect_true(any(rt$cobertura$elemento == columna &
                        grepl("permiso SELECT", rt$cobertura$motivo)),
                  info = paste(columna, "tope", tope))
    }
    expect_error(suppressWarnings(lupa::perfilar_dbi(
      lector, "lupa_pdm_sn", max_consultas = tope, proteger_datos_personales = FALSE
    )), info = paste("solo INSERT, tope", tope))
  }
})
