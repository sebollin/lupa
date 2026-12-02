testthat::skip_on_cran()
testthat::skip_if_not_installed("DBI")

.ctt_pg <- function() {
  testthat::skip_if_not_installed("RPostgres")
  con <- tryCatch(DBI::dbConnect(
    RPostgres::Postgres(),
    host = Sys.getenv("LUPA_PG_HOST", "127.0.0.1"),
    port = as.integer(Sys.getenv("LUPA_PG_PORT", "55432")),
    user = Sys.getenv("LUPA_PG_USER", "postgres"),
    password = Sys.getenv("LUPA_PG_PASSWORD", "lupa"),
    dbname = Sys.getenv("LUPA_PG_DBNAME", "lupa")
  ), error = function(e) NULL)
  testthat::skip_if(is.null(con), "PostgreSQL no disponible.")
  con
}

.ctt_mssql <- function() {
  testthat::skip_if_not_installed("odbc")
  clave <- Sys.getenv("LUPA_MSSQL_PWD", unset = "")
  testthat::skip_if(!nzchar(clave), "SQL Server no disponible.")
  con <- tryCatch(DBI::dbConnect(
    odbc::odbc(), Driver = "FreeTDS",
    Server = Sys.getenv("LUPA_MSSQL_HOST", "127.0.0.1"),
    Port = as.integer(Sys.getenv("LUPA_MSSQL_PORT", "1433")),
    UID = Sys.getenv("LUPA_MSSQL_USER", "sa"), PWD = clave,
    Database = Sys.getenv("LUPA_MSSQL_NAME", "lupa_pruebas"),
    TDS_Version = "8.0", TrustServerCertificate = "yes", timeout = 5
  ), error = function(e) NULL)
  testthat::skip_if(is.null(con), "SQL Server no disponible.")
  con
}

.ctt_faltantes_memoria <- function(datos) {
  perfil <- perfilar(
    datos, proteger_datos_personales = FALSE,
    analizar_dependencias = FALSE
  )
  as.numeric(perfil$columnas$n_faltantes_disfrazados[[1L]])
}

.ctt_faltantes_motor <- function(conexion, tabla) {
  perfil <- suppressWarnings(suppressMessages(perfilar_dbi(
    conexion, tabla, muestra = 1000000L,
    bloque_muestra = "solo_agregados",
    proteger_datos_personales = FALSE,
    analizar_dependencias = FALSE
  )))
  fila <- perfil$resumen_tabla$columnas
  as.numeric(fila$n_faltantes_disfrazados[[1L]])
}

.ctt_blancos_motor <- function(perfil) {
  tabla <- perfil$resumen_tabla$meta$catalogo$not_null
  as.numeric(tabla$n_blancos[tabla$columna == "x"][[1L]])
}

testthat::test_that("PostgreSQL conserva la cuenta textual y los blancos", {
  con <- .ctt_pg()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  acento <- intToUtf8(0x00E1L)
  valores <- c("n/a", paste0("n/", acento), "otro", NA_character_)
  literales <- vapply(valores, function(x) {
    if (is.na(x)) "NULL" else as.character(DBI::dbQuoteString(con, x))
  }, character(1L))
  tablas <- c("lupa_coltipo_pg_enum", "lupa_coltipo_pg_name")
  tipos <- c("lupa_coltipo_pg_enum_type", "name")
  # Las tablas van antes que el tipo y la colacion de las que dependen; se
  # limpia tambien al empezar, por si una corrida cortada dejo restos.
  limpiar <- function() {
    try(DBI::dbRollback(con), silent = TRUE)
    try(DBI::dbExecute(con, "DROP TABLE IF EXISTS lupa_coltipo_pg_enum"), silent = TRUE)
    try(DBI::dbExecute(con, "DROP TABLE IF EXISTS lupa_coltipo_pg_name"), silent = TRUE)
    try(DBI::dbExecute(con, "DROP TABLE IF EXISTS lupa_coltipo_pg_medicion"), silent = TRUE)
    try(DBI::dbExecute(con, "DROP TABLE IF EXISTS lupa_coltipo_pg_enum_nn"), silent = TRUE)
    try(DBI::dbExecute(con, "DROP TABLE IF EXISTS lupa_coltipo_pg_icu_nn"), silent = TRUE)
    try(DBI::dbExecute(con, "DROP TYPE IF EXISTS lupa_coltipo_pg_enum_type"), silent = TRUE)
    try(DBI::dbExecute(con, "DROP COLLATION IF EXISTS lupa_coltipo_pg_icu"), silent = TRUE)
  }
  limpiar()
  # Antes que la desconexion: con la conexion cerrada no se borra nada.
  on.exit(limpiar(), add = TRUE, after = FALSE)
  DBI::dbExecute(con, paste0(
    "CREATE TYPE lupa_coltipo_pg_enum_type AS ENUM (",
    paste(vapply(c("n/a", paste0("n/", acento), "otro", "a"), function(x) {
      as.character(DBI::dbQuoteString(con, x))
    }, character(1L)), collapse = ", "), ")"
  ))
  DBI::dbExecute(con, "CREATE TABLE lupa_coltipo_pg_enum (x lupa_coltipo_pg_enum_type)")
  DBI::dbExecute(con, "CREATE TABLE lupa_coltipo_pg_name (x name)")
  for (tabla in tablas) {
    tipo <- if (identical(tabla, "lupa_coltipo_pg_enum")) {
      "lupa_coltipo_pg_enum_type"
    } else "name"
    DBI::dbExecute(con, paste0(
      "INSERT INTO ", tabla, " (x) VALUES ",
      paste0("(", literales, ")", collapse = ", ")
    ))
    datos <- DBI::dbReadTable(con, tabla, check.names = FALSE)
    testthat::expect_equal(
      .ctt_faltantes_motor(con, tabla), .ctt_faltantes_memoria(datos),
      info = tipo
    )
    instancia <- instanciar(
      especializar(metricas_nucleo()$NoNulo, "NN", valores_nulos = "n/a"),
      "d", "x"
    )
    modelo_nn <- modelo(instancia)
    memoria <- medir(
      modelo_nn, list(d = datos), id_medicion = "memoria",
      fecha = as.POSIXct("2026-01-01", tz = "UTC"), detalle = "resumen"
    )
    DBI::dbWriteTable(con, "lupa_coltipo_pg_medicion", datos, overwrite = TRUE)
    motor <- medir_dbi(
      modelo_nn, con, tablas = "lupa_coltipo_pg_medicion", id_medicion = "motor",
      fecha = as.POSIXct("2026-01-01", tz = "UTC")
    )
    testthat::expect_equal(motor$resultado, memoria$resultado, info = tipo)
    DBI::dbRemoveTable(con, "lupa_coltipo_pg_medicion")
  }

  blancos <- c("", "  ", intToUtf8(9L), "a")
  DBI::dbExecute(con, paste0(
    "CREATE TABLE lupa_coltipo_pg_enum_nn (x lupa_coltipo_pg_enum_type NOT NULL)"
  ))
  DBI::dbExecute(con, paste0(
    "ALTER TYPE lupa_coltipo_pg_enum_type ADD VALUE IF NOT EXISTS ",
    as.character(DBI::dbQuoteString(con, ""))
  ))
  DBI::dbExecute(con, paste0(
    "ALTER TYPE lupa_coltipo_pg_enum_type ADD VALUE IF NOT EXISTS ",
    as.character(DBI::dbQuoteString(con, "  "))
  ))
  DBI::dbExecute(con, paste0(
    "ALTER TYPE lupa_coltipo_pg_enum_type ADD VALUE IF NOT EXISTS ",
    as.character(DBI::dbQuoteString(con, intToUtf8(9L)))
  ))
  DBI::dbExecute(con, paste0(
    "INSERT INTO lupa_coltipo_pg_enum_nn VALUES ",
    paste0("(", vapply(blancos, function(x) {
      as.character(DBI::dbQuoteString(con, x))
    }, character(1L)), ")", collapse = ", ")
  ))
  perfil_nn <- perfilar_dbi(
    con, "lupa_coltipo_pg_enum_nn", muestra = 1000000L,
    proteger_datos_personales = FALSE, analizar_dependencias = FALSE
  )
  datos_nn <- DBI::dbReadTable(con, "lupa_coltipo_pg_enum_nn", check.names = FALSE)
  esperado_nn <- perfilar(
    datos_nn, proteger_datos_personales = FALSE,
    analizar_dependencias = FALSE
  )$columnas$n_blancos[[1L]]
  testthat::expect_equal(.ctt_blancos_motor(perfil_nn), as.numeric(esperado_nn))

  creado <- tryCatch({
    DBI::dbExecute(con, paste0(
      "CREATE COLLATION lupa_coltipo_pg_icu (provider = icu, ",
      "locale = 'und-u-ks-level1', deterministic = false)"
    ))
    DBI::dbExecute(con, "CREATE TABLE lupa_coltipo_pg_icu_nn (x text COLLATE lupa_coltipo_pg_icu NOT NULL)")
    DBI::dbExecute(con, paste0(
      "INSERT INTO lupa_coltipo_pg_icu_nn VALUES ",
      paste0("(", vapply(blancos, function(x) {
        as.character(DBI::dbQuoteString(con, x))
      }, character(1L)), ")", collapse = ", ")
    ))
    TRUE
  }, error = function(e) FALSE)
  if (creado) {
    perfil_icu <- perfilar_dbi(
      con, "lupa_coltipo_pg_icu_nn", muestra = 1000000L,
      proteger_datos_personales = FALSE, analizar_dependencias = FALSE
    )
    datos_icu <- DBI::dbReadTable(con, "lupa_coltipo_pg_icu_nn", check.names = FALSE)
    esperado_icu <- perfilar(
      datos_icu, proteger_datos_personales = FALSE,
      analizar_dependencias = FALSE
    )$columnas$n_blancos[[1L]]
    testthat::expect_equal(.ctt_blancos_motor(perfil_icu), as.numeric(esperado_icu))
  }
})

testthat::test_that("SQL Server convierte tipos textuales no catalogados", {
  con <- .ctt_mssql()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  acento <- intToUtf8(0x00E1L)
  try(DBI::dbExecute(con, "IF OBJECT_ID(N'lupa_coltipo_ms_syn', N'SN') IS NOT NULL DROP SYNONYM lupa_coltipo_ms_syn"), silent = TRUE)
  try(DBI::dbExecute(con, "DROP TABLE IF EXISTS lupa_coltipo_ms_base"), silent = TRUE)
  try(DBI::dbExecute(con, "DROP TABLE IF EXISTS lupa_coltipo_ms_variant"), silent = TRUE)
  on.exit({
    try(DBI::dbExecute(con, "IF OBJECT_ID(N'lupa_coltipo_ms_syn', N'SN') IS NOT NULL DROP SYNONYM lupa_coltipo_ms_syn"), silent = TRUE)
    try(DBI::dbExecute(con, "DROP TABLE IF EXISTS lupa_coltipo_ms_base"), silent = TRUE)
    try(DBI::dbExecute(con, "DROP TABLE IF EXISTS lupa_coltipo_ms_variant"), silent = TRUE)
  }, add = TRUE, after = FALSE)
  DBI::dbExecute(con, paste0(
    "CREATE TABLE lupa_coltipo_ms_base (x nvarchar(50) COLLATE Latin1_General_100_CI_AI)"
  ))
  DBI::dbExecute(con, paste0(
    "INSERT INTO lupa_coltipo_ms_base VALUES (N'n/", acento,
    "'), (N'n/a'), (N'a'), (NULL)"
  ))
  DBI::dbExecute(con, "CREATE SYNONYM lupa_coltipo_ms_syn FOR lupa_coltipo_ms_base")
  datos_syn <- DBI::dbReadTable(con, "lupa_coltipo_ms_syn", check.names = FALSE)
  testthat::expect_equal(
    .ctt_faltantes_motor(con, "lupa_coltipo_ms_syn"),
    .ctt_faltantes_memoria(datos_syn)
  )

  DBI::dbExecute(con, "CREATE TABLE lupa_coltipo_ms_variant (x sql_variant)")
  DBI::dbExecute(con, paste0(
    "INSERT INTO lupa_coltipo_ms_variant VALUES ",
    "(CAST(N'n/", acento, "' COLLATE Latin1_General_100_CI_AI AS sql_variant)), ",
    "(CAST(N'n/a' COLLATE Latin1_General_100_CI_AI AS sql_variant)), ",
    "(CAST(N'a' AS sql_variant)), (NULL)"
  ))
  datos_variant <- DBI::dbReadTable(con, "lupa_coltipo_ms_variant", check.names = FALSE)
  testthat::expect_equal(
    .ctt_faltantes_motor(con, "lupa_coltipo_ms_variant"),
    .ctt_faltantes_memoria(datos_variant)
  )
})
