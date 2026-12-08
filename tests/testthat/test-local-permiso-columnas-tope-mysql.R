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

# Legible es tener SELECT, no aparecer en el catalogo: MySQL y MariaDB listan
# en `information_schema.columns` toda columna con algun privilegio. Una con
# solo `INSERT` no se nombra en la lectura (que el motor rechazaria) y se
# declara; sin ninguna con `SELECT`, es el error, nunca un perfil.
test_that("MySQL y MariaDB: una columna con privilegio que no es SELECT no se lee ni aborta", {
  tabla <- "lupa_pct_insert"
  sola <- "lupa_pct_solo_insert"
  for (maria in c(FALSE, TRUE)) .pct_con_usuario(
    maria, "lupa_pct_insert",
    crear = function(duenio, base) {
      for (t in c(tabla, sola)) {
        DBI::dbExecute(duenio, paste0(
          "CREATE TABLE ", t, " (id INT, a INT, b INT, secreto INT)"
        ))
        DBI::dbExecute(duenio, paste0(
          "INSERT INTO ", t, " VALUES (1, 2, 3, 4), (5, 6, 7, 8)"
        ))
      }
    },
    borrar = function(duenio, base) {
      for (t in c(tabla, sola)) DBI::dbExecute(duenio, paste0("DROP TABLE IF EXISTS ", t))
    },
    permisos = c(
      paste0("GRANT SELECT (id, a), INSERT (secreto) ON `%b`.`", tabla, "` TO '%u'@'%'"),
      paste0("GRANT INSERT ON `%b`.`", sola, "` TO '%u'@'%'")
    ),
    cuerpo = function(lector, motor) {
      for (tope in c(1:8, Inf)) {
        info <- paste(motor, "tope", tope)
        perfil <- tryCatch(suppressWarnings(suppressMessages(perfilar_dbi(
          lector, tabla, max_consultas = tope, proteger_datos_personales = FALSE
        ))), error = function(e) e)
        expect_false(inherits(perfil, "error"), info = info)
        if (!inherits(perfil, "error")) {
          rt <- perfil$resumen_tabla
          publicadas <- as.character(rt$columnas$columna)
          expect_false("b" %in% publicadas, info = info)
          # `secreto` se publica solo declarada: no se lee.
          if ("secreto" %in% publicadas) {
            expect_true(any(rt$cobertura$elemento == "secreto" &
                              grepl("permiso SELECT", rt$cobertura$motivo)),
                        info = info)
          }
          expect_false(isTRUE(rt$meta$filas == 0), info = info)
          expect_lte(rt$meta$consultas$emitidas, tope)
        }
        solo <- tryCatch(suppressWarnings(suppressMessages(perfilar_dbi(
          lector, sola, max_consultas = tope, proteger_datos_personales = FALSE
        ))), error = function(e) e)
        if (!inherits(solo, "error")) {
          # Solo si el saldo no dejo consultar el catalogo, y declarado.
          expect_identical(nrow(solo$resumen_tabla$columnas), 0L)
          expect_identical(solo$resumen_tabla$meta$nombres_columnas$leidos, FALSE,
                           info = info)
        }
        if (tope >= 2) expect_true(inherits(solo, "error"), info = info)
      }
    }
  )
})

# `SELECT *` no trae una columna `INVISIBLE`; `SHOW COLUMNS` la lista. La
# temporal se publica con ella, con el tope por omision.
test_that("MySQL y MariaDB: la columna INVISIBLE de una temporal no desaparece", {
  for (maria in c(FALSE, TRUE)) {
    duenio <- .pct_conectar(maria)
    skip_if(is.null(duenio), "motor local no disponible")
    tabla <- "lupa_pct_invisible"
    creada <- tryCatch({
      DBI::dbExecute(duenio, paste0(
        "CREATE TEMPORARY TABLE ", tabla,
        " (id INT, a INT, inv INT INVISIBLE, b VARCHAR(5))"
      ))
      TRUE
    }, error = function(e) FALSE)
    if (!creada) {
      DBI::dbDisconnect(duenio)
      skip("El motor no admite columnas INVISIBLE.")
    }
    DBI::dbExecute(duenio, paste0(
      "INSERT INTO ", tabla, " (id, a, inv, b) VALUES (1, 2, 3, 'x'), (4, 5, 6, 'y')"
    ))
    perfil <- suppressWarnings(suppressMessages(perfilar_dbi(
      duenio, tabla, proteger_datos_personales = FALSE
    )))
    expect_setequal(as.character(perfil$resumen_tabla$columnas$columna),
                    c("id", "a", "inv", "b"))
    # Con un tope que no deja leer el catalogo, los nombres salen de
    # `SELECT *`: el perfil dice que puede faltar una invisible, y una columna
    # que la nombra no se declara inexistente.
    for (tope in 1:4) {
      perfil <- tryCatch(suppressWarnings(suppressMessages(perfilar_dbi(
        duenio, tabla, max_consultas = tope, columnas_codigo = "inv",
        proteger_datos_personales = FALSE
      ))), error = function(e) e)
      info <- paste(if (maria) "MariaDB" else "MySQL", "tope", tope)
      expect_false(inherits(perfil, "error"), info = info)
      if (!inherits(perfil, "error")) {
        nc <- perfil$resumen_tabla$meta$nombres_columnas
        if (!"inv" %in% perfil$resumen_tabla$columnas$columna) {
          expect_identical(nc$confirmados, FALSE, info = info)
          expect_true("columnas_codigo" %in% nc$argumentos_sin_aplicar,
                      info = info)
        }
      }
    }
    DBI::dbDisconnect(duenio)
  }
})

# Con los nombres de la temporal sin confirmar (RMySQL, tope 5: `SHOW COLUMNS`
# filtra por el permiso de la permanente), los argumentos que nombran una
# columna de la temporal no se declaran inexistentes.
test_that("MySQL: con los nombres sin confirmar ningun argumento declara inexistente una columna", {
  tabla <- "lupa_pct_tapada_args"
  .pct_con_usuario(
    FALSE, "lupa_pct_tapada_args",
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
        "INSERT INTO ", tabla, " VALUES (1, 1.5, 'x1', 0), (2, 3, 'y', 1)"
      ))
      for (argumentos in list(
        list(clave = "extra"), list(columnas_codigo = "extra"),
        list(cadenas_ausencia = list(secreto = "x1")),
        list(sentinelas_numericos = list(extra = -9)),
        list(columnas_opcionales = "extra"),
        list(aplicabilidad = list(extra = ~ id > 3))
      )) {
        for (tope in c(5, Inf)) {
          info <- paste(names(argumentos), "tope", tope)
          perfil <- tryCatch(suppressWarnings(suppressMessages(do.call(
            perfilar_dbi, c(list(lector, tabla, max_consultas = tope,
                                 proteger_datos_personales = FALSE), argumentos)
          ))), error = function(e) e)
          expect_false(inherits(perfil, "error"), info = info)
          if (!inherits(perfil, "error") &&
              isFALSE(perfil$resumen_tabla$meta$nombres_columnas$confirmados)) {
            expect_true(names(argumentos) %in%
                          perfil$resumen_tabla$meta$nombres_columnas$argumentos_sin_aplicar,
                        info = info)
          }
        }
      }
    }
  )
})

# La temporal que tapa a una permanente con permiso por columnas: `SHOW
# COLUMNS` calla su columna `INVISIBLE` y `SELECT *` no la trae; la consulta
# de creacion si la dice.
test_that("MySQL: la temporal tapada con permiso por columnas conserva su INVISIBLE", {
  tabla <- "lupa_pct_tapada_inv"
  for (maria in c(FALSE, TRUE)) .pct_con_usuario(
    maria, "lupa_pct_tapada_inv",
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
        " (id INT, a DOUBLE, inv INT INVISIBLE, extra INT)"
      ))
      DBI::dbExecute(lector, paste0(
        "INSERT INTO ", tabla, " (id, a, inv, extra) VALUES (1, 1.5, 7, 0), (2, 3, 8, 1)"
      ))
      for (tope in c(6:8, Inf)) {
        rt <- suppressWarnings(suppressMessages(perfilar_dbi(
          lector, tabla, max_consultas = tope, proteger_datos_personales = FALSE
        )))$resumen_tabla
        info <- paste(motor, "tope", tope)
        publicadas <- as.character(rt$columnas$columna)
        expect_false("b" %in% publicadas, info = info)
        if (!isFALSE(rt$meta$nombres_columnas$confirmados)) {
          expect_setequal(publicadas, c("id", "a", "inv", "extra"))
        }
      }
    }
  )
})

# `medir_dbi()` mide una columna `INVISIBLE` que existe: su esquema era
# `SELECT *`, que no la trae, y la regla avisaba como si no existiera.
test_that("MySQL y MariaDB: medir_dbi() mide una columna INVISIBLE", {
  for (maria in c(FALSE, TRUE)) {
    duenio <- .pct_conectar(maria)
    skip_if(is.null(duenio), "motor local no disponible")
    tabla <- "lupa_pct_medir_inv"
    limpiar <- function() {
      try(DBI::dbExecute(duenio, paste0("DROP TABLE IF EXISTS ", tabla)), silent = TRUE)
    }
    limpiar()
    DBI::dbExecute(duenio, paste0(
      "CREATE TABLE ", tabla, " (id INT, a INT, inv INT INVISIBLE)"
    ))
    DBI::dbExecute(duenio, paste0(
      "INSERT INTO ", tabla, " (id, a, inv) VALUES (1, 2, 3), (2, NULL, NULL), (3, 4, 5), (4, 6, NULL)"
    ))
    nuc <- metricas_nucleo()
    m <- modelo(instanciar(especializar(nuc$NoNulo, "N_inv"), "E", "inv"))
    for (temporal in c(FALSE, TRUE)) {
      objetivo <- tabla
      if (temporal) {
        objetivo <- paste0(tabla, "_tmp")
        DBI::dbExecute(duenio, paste0(
          "CREATE TEMPORARY TABLE ", objetivo, " (id INT, inv INT INVISIBLE)"
        ))
        DBI::dbExecute(duenio, paste0(
          "INSERT INTO ", objetivo, " (id, inv) VALUES (1, 3), (2, NULL)"
        ))
      }
      avisos <- character()
      r <- withCallingHandlers(
        medir_dbi(m, duenio, tablas = list(E = objetivo), id_medicion = "inv",
                  fecha = as.POSIXct("2026-12-07", tz = "UTC")),
        warning = function(w) {
          avisos <<- c(avisos, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      )
      info <- paste(if (maria) "MariaDB" else "MySQL", "temporal", temporal)
      v <- as.data.frame(r)
      expect_false(any(grepl("atributo ligado", avisos)), info = info)
      expect_equal(as.numeric(v$resultado[[1L]]), if (temporal) 0.5 else 0.5,
                   info = info)
    }
    limpiar()
    DBI::dbDisconnect(duenio)
  }
})

# En MariaDB desde la 11.2 el catalogo lista la temporal de la sesion: su marca
# decide si el nombre es de una temporal, sin `SHOW CREATE TABLE`.
test_that("MariaDB: la marca del catalogo decide la temporal sin la consulta de creacion", {
  duenio <- .pct_conectar(TRUE)
  skip_if(is.null(duenio), "motor local no disponible")
  on.exit(DBI::dbDisconnect(duenio), add = TRUE)
  version <- as.character(DBI::dbGetQuery(duenio, "SELECT VERSION() AS v")$v)
  partes <- as.integer(strsplit(sub("-.*$", "", version), ".", fixed = TRUE)[[1L]][1:2])
  skip_if(partes[[1L]] * 1000 + partes[[2L]] < 11002,
          "MariaDB anterior a 11.2: el catalogo no lista las temporales")
  tabla <- "lupa_pct_marca"
  try(DBI::dbExecute(duenio, paste0("DROP TABLE IF EXISTS ", tabla)), silent = TRUE)
  on.exit(try(DBI::dbExecute(duenio, paste0("DROP TABLE IF EXISTS ", tabla)),
              silent = TRUE), add = TRUE, after = FALSE)
  DBI::dbExecute(duenio, paste0("CREATE TABLE ", tabla, " (a INT, b INT)"))
  etapas <- function() {
    presupuesto <- .presupuesto_dbi(Inf)
    salida <- .permisos_columnas_mysql_dbi(
      duenio, paste0("`", tabla, "`"), presupuesto, tabla = tabla
    )
    list(salida = salida, etapas = presupuesto$consultas_emitidas)
  }
  permanente <- etapas()
  expect_false(isTRUE(attr(permanente$salida, "es_temporal")))
  expect_false("deteccion_temporal" %in% permanente$etapas)
  DBI::dbExecute(duenio, paste0("CREATE TEMPORARY TABLE ", tabla, " (x INT)"))
  on.exit(try(DBI::dbExecute(duenio, paste0("DROP TEMPORARY TABLE IF EXISTS ", tabla)),
              silent = TRUE), add = TRUE, after = FALSE)
  temporal <- etapas()
  expect_true(isTRUE(attr(temporal$salida, "es_temporal")))
  expect_false("deteccion_temporal" %in% temporal$etapas)
})

# La consulta que nombra las `INVISIBLE` solo nombra las que la credencial
# lee: con `INSERT` sobre una y sin `SELECT`, la regla sobre una columna
# visible se mide, y la de la invisible dice por que no, sin afirmar que no
# existe.
test_that("MySQL: medir_dbi() mide aunque una INVISIBLE no tenga SELECT", {
  tabla <- "lupa_pct_inv_sin_select"
  .pct_con_usuario(
    FALSE, "lupa_pct_inv_sin_select",
    crear = function(duenio, base) {
      DBI::dbExecute(duenio, paste0(
        "CREATE TABLE ", tabla, " (id INT, a INT, inv INT INVISIBLE)"
      ))
      DBI::dbExecute(duenio, paste0(
        "INSERT INTO ", tabla, " (id, a, inv) VALUES (1, 1, 1), (2, NULL, 2), (3, 3, NULL)"
      ))
    },
    borrar = function(duenio, base) {
      DBI::dbExecute(duenio, paste0("DROP TABLE IF EXISTS ", tabla))
    },
    permisos = paste0(
      "GRANT SELECT (id, a), INSERT (inv) ON `%b`.`", tabla, "` TO '%u'@'%'"
    ),
    cuerpo = function(lector, motor) {
      nuc <- metricas_nucleo()
      m <- modelo(
        instanciar(especializar(nuc$NoNulo, "N_a"), "E", "a"),
        instanciar(especializar(nuc$NoNulo, "N_inv"), "E", "inv")
      )
      for (tope in c(Inf, 6)) {
        avisos <- character()
        r <- withCallingHandlers(
          medir_dbi(m, lector, tablas = list(E = tabla), id_medicion = "s",
                    max_consultas = tope,
                    fecha = as.POSIXct("2026-12-08", tz = "UTC")),
          warning = function(w) {
            avisos <<- c(avisos, conditionMessage(w))
            invokeRestart("muffleWarning")
          }
        )
        v <- as.data.frame(r)
        info <- paste(motor, "tope", tope)
        expect_equal(as.numeric(v$resultado[v$metrica_especifica == "N_a"]),
                     2 / 3, info = info)
        expect_false(any(grepl("atributo ligado", avisos)), info = info)
        expect_true(any(grepl("SELECT", avisos)), info = info)
      }
    }
  )
})

# Con `ANSI_QUOTES` (o `sql_quote_show_create = OFF`) la consulta de creacion
# cita distinto: la temporal tapada conserva su `INVISIBLE`. Y en ningun tope
# se publica menos sin decirlo: si falta la invisible, los nombres quedan sin
# confirmar.
test_that("MySQL y MariaDB: la INVISIBLE de la temporal tapada no depende del citado ni del tope", {
  tabla <- "lupa_pct_tapada_ansi"
  for (maria in c(FALSE, TRUE)) .pct_con_usuario(
    maria, "lupa_pct_tapada_ansi",
    crear = function(duenio, base) DBI::dbExecute(duenio, paste0(
      "CREATE TABLE ", tabla, " (id INT, a INT, b INT)"
    )),
    borrar = function(duenio, base) {
      DBI::dbExecute(duenio, paste0("DROP TABLE IF EXISTS ", tabla))
    },
    permisos = c(
      paste0("GRANT SELECT (id, a) ON `%b`.`", tabla, "` TO '%u'@'%'"),
      "GRANT CREATE TEMPORARY TABLES ON `%b`.* TO '%u'@'%'"
    ),
    cuerpo = function(lector, motor) {
      base <- as.character(DBI::dbGetQuery(lector, "SELECT DATABASE() AS b")$b)
      DBI::dbExecute(lector, paste0(
        "CREATE TEMPORARY TABLE ", tabla,
        " (id INT, a INT, inv INT INVISIBLE, extra INT)"
      ))
      DBI::dbExecute(lector, paste0(
        "INSERT INTO ", tabla, " (id, a, inv, extra) VALUES (1, 1, 7, 0), (2, 2, NULL, 1), (3, 3, 9, 1)"
      ))
      modos <- c(
        ansi = "SET SESSION sql_mode = CONCAT(@@sql_mode, ',ANSI_QUOTES')",
        sin_citar = "SET SESSION sql_quote_show_create = 0"
      )
      nuc <- metricas_nucleo()
      m <- modelo(instanciar(especializar(nuc$NoNulo, "N_inv"), "E", "inv"))
      for (modo in names(modos)) {
        DBI::dbExecute(lector, modos[[modo]])
        nombres <- list(tabla, paste0(base, ".", tabla))
        for (nombre in nombres) for (tope in c(1:8, Inf)) {
          rt <- suppressWarnings(suppressMessages(perfilar_dbi(
            lector, nombre, max_consultas = tope,
            proteger_datos_personales = FALSE
          )))$resumen_tabla
          info <- paste(motor, modo, nombre, "tope", tope)
          publicadas <- as.character(rt$columnas$columna)
          expect_true(all(publicadas %in% c("id", "a", "inv", "extra")),
                      info = info)
          if (!"inv" %in% publicadas && length(publicadas)) {
            expect_identical(rt$meta$nombres_columnas$confirmados, FALSE,
                             info = info)
          }
          if (is.infinite(tope)) {
            expect_setequal(publicadas, c("id", "a", "inv", "extra"))
          }
        }
        r <- suppressWarnings(medir_dbi(
          m, lector, tablas = list(E = tabla), id_medicion = "s",
          fecha = as.POSIXct("2026-12-08", tz = "UTC")
        ))
        expect_equal(as.numeric(as.data.frame(r)$resultado[[1L]]), 2 / 3,
                     info = paste(motor, modo, "medir_dbi"))
        DBI::dbExecute(lector, "SET SESSION sql_mode = DEFAULT")
        DBI::dbExecute(lector, "SET SESSION sql_quote_show_create = 1")
      }
    }
  )
})

# Ningun rechazo del motor se pierde por otra salida: con RMySQL y tope 2, la
# identidad de la temporal queda sin decidir, y el rechazo de la consulta de
# cero filas (una vista cuyo definidor no existe) se declara.
test_that("MySQL: el rechazo de una vista no se pierde con la identidad sin decidir", {
  vista <- "lupa_pct_vista_huerfana"
  base_t <- "lupa_pct_vista_base"
  .pct_con_usuario(
    FALSE, "lupa_pct_vista_lector",
    crear = function(duenio, base) {
      DBI::dbExecute(duenio, paste0("CREATE TABLE ", base_t, " (a INT, b INT)"))
      DBI::dbExecute(duenio, paste0("INSERT INTO ", base_t, " VALUES (1, 2)"))
      DBI::dbExecute(duenio, paste0(
        "CREATE DEFINER = 'lupa_pct_no_existe'@'%' SQL SECURITY DEFINER VIEW ",
        vista, " AS SELECT a, b FROM ", base_t
      ))
    },
    borrar = function(duenio, base) {
      DBI::dbExecute(duenio, paste0("DROP VIEW IF EXISTS ", vista))
      DBI::dbExecute(duenio, paste0("DROP TABLE IF EXISTS ", base_t))
    },
    permisos = paste0("GRANT SELECT ON `%b`.`", vista, "` TO '%u'@'%'"),
    cuerpo = function(lector, motor) {
      for (tope in c(1:4, Inf)) {
        perfil <- tryCatch(suppressWarnings(suppressMessages(perfilar_dbi(
          lector, vista, max_consultas = tope, proteger_datos_personales = FALSE
        ))), error = function(e) e)
        info <- paste(motor, "tope", tope)
        if (inherits(perfil, "error")) {
          expect_s3_class(perfil, "lupa_error_dbi")
          next
        }
        rt <- perfil$resumen_tabla
        # Lo publicado no se leyo: el perfil dice el rechazo del motor.
        expect_true(any(grepl("1045|1356|denied|definer", rt$cobertura$motivo,
                              ignore.case = TRUE)), info = info)
        expect_true(is.na(rt$meta$filas), info = info)
      }
    }
  )
})

# Un nombre de una base que no existe es un error con tope bajo: el motor lo
# dijo sin ambiguedad.
test_that("MySQL: una base inexistente es el error tambien con tope bajo", {
  duenio <- .pct_conectar(FALSE)
  skip_if(is.null(duenio), "motor local no disponible")
  on.exit(DBI::dbDisconnect(duenio), add = TRUE)
  for (tope in c(1, 2, 4, Inf)) {
    perfil <- tryCatch(suppressWarnings(suppressMessages(perfilar_dbi(
      duenio, DBI::Id(schema = "lupa_pct_no_existe_base", table = "t"),
      max_consultas = tope, proteger_datos_personales = FALSE
    ))), error = function(e) e)
    expect_s3_class(perfil, "lupa_error_dbi")
  }
})
