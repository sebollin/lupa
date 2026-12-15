# En SQL Server, `datetime2` y `datetimeoffset` guardan hasta 100 ns y el
# controlador informa el tipo sin su precision. Por la muestra leida en R, la
# moda de `.1234567` x2 y `.1234568` salia `...00.123457` con frecuencia 3: R lee
# microsegundos y junta las celdas. La celda la escribe el motor, por las tres
# vias; donde el doble distingue 100 ns (entre 1953 y 1987) alcanza con el.
testthat::skip_on_cran()

.mds_conexion <- function() {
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

.mds_vias <- list(
  tabla = list(),
  con_muestra = list(universo = "muestra_motor", muestra_motor = 4L,
                     bloque_muestra = "con_muestra"),
  solo_agregados = list(universo = "muestra_motor", muestra_motor = 4L,
                        bloque_muestra = "solo_agregados")
)

.mds_resumen <- function(con, tabla, via) {
  suppressWarnings(suppressMessages(do.call(perfilar_dbi, c(
    list(con, tabla, fecha = "2026-01-15", muestra = 4L,
         avisar_costo_distintos = FALSE, avisar_costo_moda = FALSE,
         avisar_costo_mediana = FALSE),
    via
  ))))$resumen_tabla
}

test_that("la moda de un datetime2 de 100 ns es la celda por las tres vias", {
  con <- .mds_conexion()
  tabla <- "lupa_prueba_moda_datetime2"
  on.exit({
    try(DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", tabla)), silent = TRUE)
    DBI::dbDisconnect(con)
  }, add = TRUE)
  try(DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", tabla)), silent = TRUE)
  DBI::dbExecute(con, paste0("CREATE TABLE ", tabla, " (x datetime2(7), y datetime2(7), ",
                             "z datetimeoffset(7), v datetime2(0))"))
  DBI::dbExecute(con, paste0(
    "INSERT INTO ", tabla, " VALUES ",
    "('2024-02-29 10:13:00.1234567', '1975-06-15 10:13:00.5',",
    " '2024-02-29 07:13:00.1234567 -03:00', '9999-12-31 23:59:59'),",
    "('2024-02-29 10:13:00.1234567', '1975-06-15 10:13:00.5',",
    " '2024-02-29 10:13:00.1234567 +00:00', '9999-12-31 23:59:59'),",
    "('2024-02-29 10:13:00.1234568', '2000-01-01 00:00:00',",
    " '2024-02-29 10:13:00.1234568 +00:00', '2024-01-01'),",
    "(NULL, NULL, NULL, NULL)"
  ))
  for (nombre in names(.mds_vias)) {
    columnas <- .mds_resumen(con, tabla, .mds_vias[[nombre]])$columnas
    esperadas <- c(x = "2024-02-29 10:13:00.1234567 UTC",
                   y = "1975-06-15 10:13:00.5 UTC",
                   z = "2024-02-29 10:13:00.1234567 UTC",
                   v = "9999-12-31 23:59:59 UTC")
    expect_identical(columnas$moda[match(names(esperadas), columnas$columna)],
                     unname(esperadas), info = nombre)
    expect_equal(as.numeric(columnas$frecuencia_moda), rep(2, 4L), info = nombre)
  }
})
