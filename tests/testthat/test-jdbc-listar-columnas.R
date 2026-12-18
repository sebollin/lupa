# RJDBC hereda el `dbListFields()` generico de DBI, que manda
# `SELECT * FROM t LIMIT 0`, y SQL Server no conoce `LIMIT`: `perfilar_dbi()`
# no llegaba a leer el esquema de ninguna tabla. Se imita esa conexion con una
# de SQLite cuyo `dbListFields()` falla como el de RJDBC.

test_that("una conexion JDBC lista las columnas con la consulta de cero filas", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  # Con RJDBC cargado la clase ya existe, y la prueba contra el servidor
  # (`test-local-jdbc-mssql.R`) cubre esta via.
  skip_if("RJDBC" %in% loadedNamespaces(), "RJDBC ya define JDBCConnection")
  entorno <- new.env(parent = asNamespace("RSQLite"))
  methods::setClass("JDBCConnection", contains = "SQLiteConnection",
                    where = entorno)
  on.exit(methods::removeClass("JDBCConnection", where = entorno), add = TRUE)
  methods::setMethod("dbListFields", c("JDBCConnection", "character"),
    function(conn, name, ...) {
      stop("Incorrect syntax near '0'. Statement: SELECT * FROM ", name, " LIMIT 0")
    }, where = entorno)
  base <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(base), add = TRUE)
  datos <- data.frame(id = 1:6, nombre = c("ana", "luis", NA, "ana", "eva", "luis"),
                      monto = c(10.5, NA, 7.25, 999, 3, 3), stringsAsFactors = FALSE)
  DBI::dbWriteTable(base, "t", datos)
  jdbc <- methods::new("JDBCConnection", base)
  expect_true(inherits(jdbc, "JDBCConnection"))
  expect_error(DBI::dbListFields(jdbc, "t"), "LIMIT 0")
  # Con SQLite debajo el catalogo salva el esquema aunque el listado falle: lo
  # que se comprueba es que una conexion JDBC no pasa por `dbListFields()`.
  llamadas <- 0L
  local_mocked_bindings(.listar_campos_dbi = function(...) {
    llamadas <<- llamadas + 1L
    stop("Incorrect syntax near '0'")
  })
  columnas_jdbc <- .columnas_tabla_dbi(jdbc, "t")
  expect_identical(llamadas, 0L)
  expect_identical(columnas_jdbc$campos, names(datos))
  esperado <- suppressMessages(suppressWarnings(perfilar_dbi(base, "t")))
  obtenido <- suppressMessages(suppressWarnings(perfilar_dbi(jdbc, "t")))
  columnas <- c("columna", "n", "n_faltantes", "n_distintos", "minimo", "maximo", "media")
  expect_equal(
    as.data.frame(obtenido$resumen_tabla$columnas)[, columnas],
    as.data.frame(esperado$resumen_tabla$columnas)[, columnas]
  )
})
