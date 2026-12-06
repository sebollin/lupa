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

# Crea un usuario y sus objetos con la conexion del duenio, corre `cuerpo` con
# la conexion del usuario y borra todo al salir, tambien si una expectativa
# corta la prueba con un error. `crear` y `borrar` reciben la conexion del
# duenio y el nombre de la base; `permisos` es SQL con `%u` por el usuario y
# `%b` por la base.
.pct_con_usuario <- function(maria, usuario, crear, borrar, permisos, cuerpo) {
  duenio <- .pct_conectar(maria)
  skip_if(is.null(duenio), "motor local no disponible")
  on.exit(DBI::dbDisconnect(duenio), add = TRUE)
  base <- as.character(DBI::dbGetQuery(duenio, "SELECT DATABASE() AS b")$b)
  clave <- paste0(sample(c(letters, LETTERS, 0:9), 20L, TRUE), collapse = "")
  limpiar <- function() {
    try(DBI::dbExecute(duenio, paste0("DROP USER IF EXISTS '", usuario, "'@'%'")),
        silent = TRUE)
    try(borrar(duenio, base), silent = TRUE)
  }
  limpiar()
  on.exit(limpiar(), add = TRUE, after = FALSE)
  creado <- tryCatch({
    crear(duenio, base)
    DBI::dbExecute(duenio, paste0(
      "CREATE USER '", usuario, "'@'%' IDENTIFIED BY '", clave, "'"
    ))
    for (sql in permisos) {
      DBI::dbExecute(duenio, gsub("%b", base, gsub("%u", usuario, sql, fixed = TRUE),
                                  fixed = TRUE))
    }
    TRUE
  }, error = function(e) FALSE)
  skip_if(!creado, "La credencial no puede crear los objetos o el usuario.")
  lector <- .pct_conectar(maria, usuario, clave)
  if (is.null(lector)) stop("No se pudo conectar con el usuario de la prueba.")
  on.exit(DBI::dbDisconnect(lector), add = TRUE, after = FALSE)
  cuerpo(lector, if (maria) "MariaDB" else "MySQL")
}

# Sin permiso sobre la tabla, o con una tabla que no existe, el motor rechaza la
# consulta de cero filas con el mismo texto que a un permiso por columnas. Si el
# catalogo contesto que la credencial no ve ninguna columna, es el error del
# motor, sin afirmar que la tabla exista; si el saldo no dejo consultarlo, el
# perfil lo declara. Nunca un perfil sin columnas y sin decir por que.
test_that("MySQL y MariaDB: sin permiso sobre la tabla un tope bajo no calla el error", {
  tabla <- "lupa_pct_oculta"
  otra <- "lupa_pct_visible"
  for (maria in c(FALSE, TRUE)) .pct_con_usuario(
    maria, "lupa_pct_sin_select",
    crear = function(duenio, base) {
      for (t in c(tabla, otra)) {
        DBI::dbExecute(duenio, paste0("CREATE TABLE ", t, " (a INT, b INT)"))
        DBI::dbExecute(duenio, paste0("INSERT INTO ", t, " VALUES (1, 2)"))
      }
    },
    borrar = function(duenio, base) {
      for (t in c(tabla, otra)) DBI::dbExecute(duenio, paste0("DROP TABLE IF EXISTS ", t))
    },
    permisos = paste0("GRANT SELECT ON `%b`.`", otra, "` TO '%u'@'%'"),
    cuerpo = function(lector, motor) {
      for (objetivo in list(tabla, DBI::Id(table = tabla), "lupa_pct_no_existe")) {
        for (tope in 1:4) {
          avisos <- list()
          perfil <- tryCatch(withCallingHandlers(
            suppressMessages(perfilar_dbi(
              lector, objetivo, max_consultas = tope,
              proteger_datos_personales = FALSE
            )),
            warning = function(w) {
              avisos[[length(avisos) + 1L]] <<- w
              invokeRestart("muffleWarning")
            }
          ), error = function(e) e)
          info <- paste(motor, format(objetivo), "tope", tope)
          if (tope >= 2L) {
            # Con un viaje para el catalogo, se comprobo: es el error.
            expect_s3_class(perfil, "lupa_error_tabla_dbi")
            expect_false(grepl("La tabla existe", conditionMessage(perfil),
                               fixed = TRUE), info = info)
          } else if (!inherits(perfil, "error")) {
            rt <- perfil$resumen_tabla
            expect_identical(nrow(rt$columnas), 0L)
            expect_identical(rt$meta$nombres_columnas$leidos, FALSE, info = info)
            expect_false(is.na(rt$meta$nombres_columnas$rechazo_permiso),
                         info = info)
            expect_true(any(vapply(avisos, inherits, logical(1L),
                                   what = "lupa_aviso_esquema_dbi")), info = info)
            expect_lte(rt$meta$consultas$emitidas, tope)
          }
        }
      }
    }
  )
})

# En MySQL, `SHOW COLUMNS` de una temporal que tapa a una permanente con permiso
# por columnas lista solo las que ese permiso nombra. La consulta de cero filas
# sobre la temporal ve todas, y manda.
test_that("MySQL: la temporal que tapa a una permanente con permiso por columnas no pierde columnas", {
  tabla <- "lupa_pct_tapada"
  for (maria in c(FALSE, TRUE)) .pct_con_usuario(
    maria, "lupa_pct_tapada",
    crear = function(duenio, base) DBI::dbExecute(duenio, paste0(
      "CREATE TABLE ", tabla, " (id INT, a INT, b INT, secreto VARCHAR(5))"
    )),
    borrar = function(duenio, base) {
      DBI::dbExecute(duenio, paste0("DROP TABLE IF EXISTS ", tabla))
    },
    permisos = c(
      paste0("GRANT SELECT (id, a, b) ON `%b`.`", tabla, "` TO '%u'@'%'"),
      "GRANT CREATE TEMPORARY TABLES ON `%b`.* TO '%u'@'%'"
    ),
    cuerpo = function(lector, motor) {
      DBI::dbExecute(lector, paste0(
        "CREATE TEMPORARY TABLE ", tabla,
        " (id INT, a DOUBLE, secreto VARCHAR(9), extra INT)"
      ))
      DBI::dbExecute(lector, paste0(
        "INSERT INTO ", tabla, " VALUES (1, 1.5, 'x', 0), (2, 3, 'y', 1)"
      ))
      verdad <- names(DBI::dbGetQuery(lector, paste0("SELECT * FROM ", tabla)))
      for (objetivo in list(tabla, DBI::Id(table = tabla))) {
        for (tope in c(5:8, Inf)) {
          perfil <- suppressWarnings(suppressMessages(perfilar_dbi(
            lector, objetivo, max_consultas = tope,
            proteger_datos_personales = FALSE
          )))
          rt <- perfil$resumen_tabla
          info <- paste(motor, format(objetivo), "tope", tope)
          publicadas <- as.character(rt$columnas$columna)
          # Nunca una columna de la permanente.
          expect_true(all(publicadas %in% verdad), info = info)
          # Todas las de la temporal, o el perfil dice que pueden faltar.
          if (!isFALSE(rt$meta$nombres_columnas$confirmados)) {
            expect_setequal(publicadas, verdad)
          }
        }
      }
      expect_setequal(
        suppressWarnings(suppressMessages(perfilar_dbi(
          lector, tabla, orden_muestra = "extra",
          proteger_datos_personales = FALSE
        )))$resumen_tabla$columnas$columna,
        verdad
      )
    }
  )
})

# Un nombre con punto de otra base, con permiso por columnas: con un tope que
# corta la identidad de la temporal antes de leer los nombres, el perfil salia
# sin columnas y sin decirlo.
test_that("MySQL y MariaDB: un nombre de otra base con permiso por columnas no sale vacio callado", {
  otra <- "lupa_pct_otra"
  for (maria in c(FALSE, TRUE)) .pct_con_usuario(
    maria, "lupa_pct_otra_base",
    crear = function(duenio, base) {
      # Una tabla de la base de la conexion, para que el usuario pueda entrar.
      DBI::dbExecute(duenio, "CREATE TABLE lupa_pct_ancla (a INT)")
      DBI::dbExecute(duenio, paste0("CREATE DATABASE ", otra))
      DBI::dbExecute(duenio, paste0(
        "CREATE TABLE ", otra, ".t (k INT, v INT, oculto INT)"
      ))
      DBI::dbExecute(duenio, paste0("INSERT INTO ", otra, ".t VALUES (1, 2, 3)"))
    },
    borrar = function(duenio, base) {
      try(DBI::dbExecute(duenio, "DROP TABLE IF EXISTS lupa_pct_ancla"),
          silent = TRUE)
      DBI::dbExecute(duenio, paste0("DROP DATABASE IF EXISTS ", otra))
    },
    permisos = c(
      paste0("GRANT SELECT (k, v) ON ", otra, ".t TO '%u'@'%'"),
      "GRANT SELECT ON `%b`.lupa_pct_ancla TO '%u'@'%'"
    ),
    cuerpo = function(lector, motor) {
      for (tope in 1:8) {
        perfil <- tryCatch(suppressWarnings(suppressMessages(perfilar_dbi(
          lector, paste0(otra, ".t"), max_consultas = tope,
          proteger_datos_personales = FALSE
        ))), error = function(e) e)
        info <- paste(motor, "tope", tope)
        expect_false(inherits(perfil, "error"), info = info)
        if (!inherits(perfil, "error")) {
          rt <- perfil$resumen_tabla
          publicadas <- as.character(rt$columnas$columna)
          expect_false("oculto" %in% publicadas, info = info)
          if (!length(publicadas)) {
            expect_identical(rt$meta$nombres_columnas$leidos, FALSE, info = info)
          }
          expect_lte(rt$meta$consultas$emitidas, tope)
        }
      }
    }
  )
})
