# En SQL Server `timestamp` no es una fecha y hora: es el nombre viejo de
# `rowversion`, ocho bytes que cuentan las escrituras de la base. Reconocido como
# instante por el comienzo de su nombre, su moda se pedia escrita como fecha. No
# es un instante para ninguna via, y su moda sigue la regla del binario.
testthat::skip_on_cran()

test_that("timestamp es un instante en todos los motores menos SQL Server", {
  testthat::local_mocked_bindings(
    .senas_conexion_dbi = function(conexion) conexion, .package = "lupa"
  )
  sqlserver <- "microsoft sql server freetds"
  expect_false(lupa:::.es_instante_dbi(list(), "timestamp", sqlserver))
  expect_null(lupa:::.valor_instante_moda_dbi(
    sqlserver, lupa:::.es_instante_dbi(list(), "timestamp", sqlserver)
  ))
  for (tipo in c("datetime", "datetime2", "datetimeoffset", "smalldatetime")) {
    expect_true(lupa:::.es_instante_dbi(character(), tipo, sqlserver), info = tipo)
  }
  expect_true(lupa:::.es_instante_dbi(
    character(), "timestamp", "pqconnection postgres"
  ))
})

.mrv_conexion <- function() {
  skip_if_not_installed("DBI")
  skip_if_not_installed("odbc")
  clave <- Sys.getenv("LUPA_MSSQL_PWD", unset = "")
  skip_if(!nzchar(clave), "Sin LUPA_MSSQL_PWD.")
  con <- tryCatch(DBI::dbConnect(
    odbc::odbc(), Driver = "FreeTDS",
    Server = Sys.getenv("LUPA_MSSQL_HOST", "127.0.0.1"),
    Port = as.integer(Sys.getenv("LUPA_MSSQL_PORT", "1433")),
    UID = Sys.getenv("LUPA_MSSQL_USER", "sa"), PWD = clave,
    Database = Sys.getenv("LUPA_MSSQL_NAME", "lupa_pruebas"),
    TDS_Version = "8.0", TrustServerCertificate = "yes", timeout = 5
  ), error = function(e) NULL)
  skip_if(is.null(con), "SQL Server no disponible.")
  con
}

.mrv_vias <- list(
  tabla = list(),
  con_muestra = list(universo = "muestra_motor", muestra_motor = 4L,
                     bloque_muestra = "con_muestra"),
  solo_agregados = list(universo = "muestra_motor", muestra_motor = 4L,
                        bloque_muestra = "solo_agregados")
)

.mrv_resumen <- function(con, tabla, via) {
  suppressWarnings(suppressMessages(do.call(perfilar_dbi, c(
    list(con, tabla, fecha = "2026-01-15", muestra = 4L,
         avisar_costo_distintos = FALSE, avisar_costo_moda = FALSE,
         avisar_costo_mediana = FALSE),
    via
  ))))$resumen_tabla
}

test_that("una columna rowversion no aborta y su moda sigue la regla del binario", {
  con <- .mrv_conexion()
  tabla <- "lupa_prueba_moda_rowversion"
  on.exit({
    try(DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", tabla)), silent = TRUE)
    DBI::dbDisconnect(con)
  }, add = TRUE)
  try(DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", tabla)), silent = TRUE)
  DBI::dbExecute(con, paste0(
    "CREATE TABLE ", tabla, " (id int, cuando datetime2(6), version rowversion)"
  ))
  for (id in c(1L, 1L, 2L)) {
    DBI::dbExecute(con, paste0(
      "INSERT INTO ", tabla, " (id, cuando) VALUES (", id,
      ", '2024-02-29 10:13:0", id, "')"
    ))
  }
  for (nombre in names(.mrv_vias)) {
    r <- .mrv_resumen(con, tabla, .mrv_vias[[nombre]])
    columnas <- r$columnas
    expect_identical(columnas$moda[match(c("id", "cuando"), columnas$columna)],
                     c("1", "2024-02-29 10:13:01 UTC"), info = nombre)
    version <- match("version", columnas$columna)
    expect_true(is.na(columnas$moda[[version]]), info = nombre)
    expect_equal(as.numeric(columnas$n_validos[[version]]), 3, info = nombre)
    moda <- r$sql[r$sql$columna == "version" & r$sql$metrica == "moda", ]
    expect_identical(moda$estado, "no_disponible", info = nombre)
    expect_identical(moda$motivo, lupa:::.MOTIVO_MODA_BLOB, info = nombre)
  }
})
