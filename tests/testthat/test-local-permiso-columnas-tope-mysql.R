# MySQL y MariaDB con una credencial que solo puede leer algunas columnas
# (`GRANT SELECT (a, b)`) y un tope bajo. La consulta de cero filas del esquema
# nombra todas las columnas y el motor la rechaza: eso no es un error de la
# tabla, y el perfil no aborta. Con saldo para el catalogo publica las columnas
# legibles. Los controladores no son dependencias declaradas: archivo local.
testthat::skip_on_cran()
skip_if_not_installed("DBI")

# RMySQL para MySQL y RMariaDB para MariaDB, como las demas pruebas locales: los
# dos controladores en un mismo proceso chocan por la clase de la conexion.
.pct_conectar <- function(maria, usuario = NULL, clave = NULL) {
  skip_if_not_installed(if (maria) "RMariaDB" else "RMySQL")
  clave_duenio <- Sys.getenv(if (maria) "LUPA_MARIADB_PWD" else "LUPA_MYSQL_PWD")
  skip_if(!nzchar(clave_duenio), "falta la clave del motor")
  tryCatch(DBI::dbConnect(
    if (maria) RMariaDB::MariaDB() else RMySQL::MySQL(), host = "127.0.0.1",
    port = as.integer(Sys.getenv(
      if (maria) "LUPA_MARIADB_PORT" else "LUPA_MYSQL_PORT",
      if (maria) "33306" else "33307"
    )),
    dbname = Sys.getenv(if (maria) "LUPA_MARIADB_DB" else "LUPA_MYSQL_DB", "lupa"),
    username = usuario %||% Sys.getenv(
      if (maria) "LUPA_MARIADB_USER" else "LUPA_MYSQL_USER", "root"
    ),
    password = clave %||% clave_duenio
  ), error = function(e) NULL)
}

test_that("MySQL y MariaDB: el permiso por columnas no aborta con un tope bajo", {
  for (maria in c(FALSE, TRUE)) {
    duenio <- .pct_conectar(maria)
    skip_if(is.null(duenio), "motor local no disponible")
    usuario <- "lupa_pct_columnas"
    tabla <- "lupa_pct_tabla"
    clave <- paste0(sample(c(letters, LETTERS, 0:9), 20L, TRUE), collapse = "")
    base <- as.character(DBI::dbGetQuery(duenio, "SELECT DATABASE() AS b")$b)
    limpiar <- function() {
      try(DBI::dbExecute(duenio, paste0("DROP USER IF EXISTS '", usuario, "'@'%'")),
          silent = TRUE)
      try(DBI::dbExecute(duenio, paste0("DROP TABLE IF EXISTS ", tabla)),
          silent = TRUE)
    }
    limpiar()
    DBI::dbExecute(duenio, paste0(
      "CREATE TABLE ", tabla, " (a INT PRIMARY KEY, b INT, secreto VARCHAR(10))"
    ))
    DBI::dbExecute(duenio, paste0(
      "INSERT INTO ", tabla, " VALUES (1, 1, 's'), (2, 2, 't')"
    ))
    creado <- tryCatch({
      DBI::dbExecute(duenio, paste0(
        "CREATE USER '", usuario, "'@'%' IDENTIFIED BY '", clave, "'"
      ))
      TRUE
    }, error = function(e) FALSE)
    if (!creado) {
      limpiar()
      DBI::dbDisconnect(duenio)
      skip("La credencial no puede crear un usuario.")
    }
    DBI::dbExecute(duenio, paste0(
      "GRANT SELECT (a, b) ON `", base, "`.`", tabla, "` TO '", usuario, "'@'%'"
    ))
    lector <- .pct_conectar(maria, usuario, clave)
    for (tope in 1:4) {
      perfil <- tryCatch(suppressWarnings(suppressMessages(perfilar_dbi(
        lector, tabla, max_consultas = tope, proteger_datos_personales = FALSE
      ))), error = function(e) e)
      info <- paste(if (maria) "MariaDB" else "MySQL", "tope", tope)
      expect_false(inherits(perfil, "error"), info = info)
      if (!inherits(perfil, "error")) {
        expect_lte(perfil$resumen_tabla$meta$consultas$emitidas, tope)
        expect_false("secreto" %in% perfil$resumen_tabla$columnas$columna,
                     info = info)
      }
    }
    perfil <- suppressWarnings(suppressMessages(perfilar_dbi(
      lector, tabla, max_consultas = 4L, proteger_datos_personales = FALSE
    )))
    expect_setequal(as.character(perfil$resumen_tabla$columnas$columna),
                    c("a", "b"))
    DBI::dbDisconnect(lector)
    limpiar()
    DBI::dbDisconnect(duenio)
  }
})
