# SQL Server por RJDBC, contra un servidor de prueba. Corre solo si estan RJDBC
# y el controlador de Microsoft (`LUPA_MSSQL_JDBC_JAR`), y el servidor de las
# pruebas locales. Compara con la misma tabla leida por ODBC.

test_that("perfilar_dbi() por JDBC en SQL Server da lo mismo que por ODBC", {
  skip_on_cran()
  skip_if_not_installed("RJDBC")
  jar <- Sys.getenv("LUPA_MSSQL_JDBC_JAR")
  skip_if(!nzchar(jar) || !file.exists(jar), "sin el controlador JDBC de SQL Server")
  odbc_con <- .mlo_conectar("mssql")
  on.exit(.mlo_desconectar(odbc_con), add = TRUE)
  drv <- RJDBC::JDBC("com.microsoft.sqlserver.jdbc.SQLServerDriver", jar)
  jdbc <- tryCatch(DBI::dbConnect(drv, sprintf(
    "jdbc:sqlserver://%s:%s;databaseName=%s;encrypt=false",
    Sys.getenv("LUPA_MSSQL_HOST", "127.0.0.1"), Sys.getenv("LUPA_MSSQL_PORT", "1433"),
    Sys.getenv("LUPA_MSSQL_NAME", "lupa_pruebas")
  ), Sys.getenv("LUPA_MSSQL_USER", "sa"), Sys.getenv("LUPA_MSSQL_PWD")),
  error = function(e) NULL)
  skip_if(is.null(jdbc), "SQL Server no responde por JDBC")
  on.exit(try(DBI::dbDisconnect(jdbc), silent = TRUE), add = TRUE)
  tabla <- "lupa_jdbc_prueba"
  .mlo_borrar(odbc_con, tabla)
  on.exit(.mlo_borrar(odbc_con, tabla), add = TRUE, after = FALSE)
  DBI::dbExecute(odbc_con, paste0(
    "CREATE TABLE ", tabla, " (id int PRIMARY KEY, nombre nvarchar(50), ",
    "monto decimal(10,2), fecha date, activo bit)"
  ))
  DBI::dbExecute(odbc_con, paste0(
    "INSERT INTO ", tabla, " VALUES (1, N'ana', 10.5, '2020-01-01', 1), ",
    "(2, N'luis', NULL, '2021-02-03', 0), (3, N'ana', 7.25, NULL, 1), ",
    "(4, NULL, 999, '2022-05-06', NULL)"
  ))
  por_odbc <- suppressMessages(suppressWarnings(perfilar_dbi(odbc_con, tabla)))
  por_jdbc <- suppressMessages(suppressWarnings(perfilar_dbi(jdbc, tabla)))
  columnas <- c(
    "columna", "n", "n_faltantes", "n_distintos", "minimo", "maximo", "media", "moda",
    "frecuencia_moda", "n_ceros"
  )
  columnas <- intersect(columnas, names(por_odbc$resumen_tabla$columnas))
  expect_equal(
    as.data.frame(por_jdbc$resumen_tabla$columnas)[, columnas],
    as.data.frame(por_odbc$resumen_tabla$columnas)[, columnas]
  )
  # Un `bit` llega de RJDBC como el texto `0` o `1`, y se perfila como el logico que es.
  m <- por_jdbc$perfil_muestra$columnas
  expect_identical(as.character(m$tipo[m$columna == "activo"]),
                   as.character(por_odbc$perfil_muestra$columnas$tipo[
                     por_odbc$perfil_muestra$columnas$columna == "activo"]))
  r <- por_jdbc$resumen_tabla$columnas
  expect_identical(as.character(r$moda[r$columna == "activo"]), "TRUE")
})
