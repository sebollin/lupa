# En SQL Server, `datetime2` y `datetimeoffset` guardan hasta 100 ns y el
# controlador informa el tipo sin su precision. Por la muestra leida en R, la
# moda de `.1234567` x2 y `.1234568` salia `...00.123457` con frecuencia 3:
# R lee microsegundos y junta las celdas. Ahi la moda y su frecuencia quedan
# `no_disponible` con motivo; por la via SQL las escribe el motor. Un instante
# que el doble distingue a 100 ns (antes de 1978: |x| < 2^28 segundos) se
# publica por las tres vias.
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

test_that("la moda de un datetime2 de 100 ns no se publica por la muestra leida en R", {
  con <- .mds_conexion()
  tabla <- "lupa_prueba_moda_datetime2"
  on.exit({
    try(DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", tabla)), silent = TRUE)
    DBI::dbDisconnect(con)
  }, add = TRUE)
  try(DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", tabla)), silent = TRUE)
  DBI::dbExecute(con, paste0("CREATE TABLE ", tabla, " (x datetime2(7), y datetime2(7))"))
  DBI::dbExecute(con, paste0(
    "INSERT INTO ", tabla, " VALUES ",
    "('2024-02-29 10:13:00.1234567', '1975-06-15 10:13:00.5'),",
    "('2024-02-29 10:13:00.1234567', '1975-06-15 10:13:00.5'),",
    "('2024-02-29 10:13:00.1234568', '2000-01-01 00:00:00'),",
    "(NULL, NULL)"
  ))
  vias <- list(
    tabla = list(),
    con_muestra = list(universo = "muestra_motor", muestra_motor = 4L,
                       bloque_muestra = "con_muestra"),
    solo_agregados = list(universo = "muestra_motor", muestra_motor = 4L,
                          bloque_muestra = "solo_agregados")
  )
  for (nombre in names(vias)) {
    r <- suppressWarnings(suppressMessages(do.call(perfilar_dbi, c(
      list(con, tabla, fecha = "2026-01-15", muestra = 4L,
           avisar_costo_distintos = FALSE, avisar_costo_moda = FALSE,
           avisar_costo_mediana = FALSE),
      vias[[nombre]]
    ))))$resumen_tabla
    columnas <- r$columnas
    estado <- function(columna, metrica) {
      r$sql$estado[r$sql$columna == columna & r$sql$metrica == metrica]
    }
    # El control: en 1975 el doble distingue 100 ns, y es la celda por las
    # tres vias.
    expect_identical(columnas$moda[columnas$columna == "y"],
                     "1975-06-15 10:13:00.5 UTC", info = nombre)
    if (identical(nombre, "con_muestra")) {
      expect_true(is.na(columnas$moda[columnas$columna == "x"]))
      expect_identical(estado("x", "moda"), "no_disponible")
      expect_identical(
        r$sql$motivo[r$sql$columna == "x" & r$sql$metrica == "moda"],
        lupa:::.MOTIVO_MODA_INSTANTE_FRACCION_FINA
      )
      expect_true(is.na(columnas$frecuencia_moda[columnas$columna == "x"]))
      expect_identical(estado("x", "frecuencia_moda"), "no_disponible")
    } else {
      expect_identical(columnas$moda[columnas$columna == "x"],
                       "2024-02-29 10:13:00.1234567 UTC", info = nombre)
      expect_equal(as.numeric(columnas$frecuencia_moda[columnas$columna == "x"]),
                   2, info = nombre)
    }
  }
})
