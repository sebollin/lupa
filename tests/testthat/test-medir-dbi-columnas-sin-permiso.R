# Una credencial que no lee todas las columnas. El motor rechaza `SELECT *` y
# `medir_dbi()` declaraba que la tabla no estaba disponible para toda metrica, aunque
# las demas columnas se leen y `perfilar_dbi()` las publica. En MariaDB pasaba tambien
# con una `INVISIBLE` sin permiso, que `SELECT *` no trae.
testthat::skip_on_cran()

.msp_probar <- function(motor, probar, definicion = "secreto INT") {
  duenio <- .mlo_conectar(motor)
  es_mysql <- motor %in% c("mysql", "mariadb")
  usuario <- "lupa_msp_lector"
  clave <- paste0("Aa1", paste0(sample(c(letters, LETTERS, 0:9), 22L, TRUE), collapse = ""))
  para <- if (es_mysql) paste0("'", usuario, "'@'%'") else usuario
  ejecutar <- function(sql) .mlo_callar(if (motor == "mssql") {
    DBI::dbExecute(duenio, sql, immediate = TRUE)
  } else DBI::dbExecute(duenio, sql))
  borrar <- function() {
    .mlo_borrar(duenio, c("lupa_msp", "lupa_msp_r"))
    try(ejecutar(paste(
      if (motor %in% c("pg", "pg93")) "DROP ROLE IF EXISTS" else "DROP USER IF EXISTS", para
    )), silent = TRUE)
  }
  borrar()
  on.exit({
    borrar()
    .mlo_desconectar(duenio)
  })
  creado <- tryCatch({
    ejecutar(paste0(if (motor %in% c("pg", "pg93")) "CREATE ROLE " else "CREATE USER ", para,
                    if (es_mysql) paste0(" IDENTIFIED BY '", clave, "'"),
                    if (motor == "mssql") " WITHOUT LOGIN"))
    TRUE
  }, error = function(e) FALSE)
  skip_if(!creado, "la credencial no puede crear un usuario")
  ejecutar(paste0("CREATE TABLE lupa_msp (id INT PRIMARY KEY, a VARCHAR(10), b INT, ",
                  definicion, ")"))
  ejecutar(paste("INSERT INTO lupa_msp (id, a, b, secreto) VALUES (1, 'x', 10, 1),",
                 "(2, 'y', NULL, 2), (3, 'x', 12, 3), (4, NULL, 99, 4)"))
  ejecutar("CREATE TABLE lupa_msp_r (b INT PRIMARY KEY, oculto INT)")
  ejecutar("INSERT INTO lupa_msp_r VALUES (10, 1), (12, 2)")
  ejecutar(paste("GRANT SELECT (id, a, b) ON lupa_msp TO", para))
  ejecutar(paste("GRANT SELECT (b) ON lupa_msp_r TO", para))
  if (es_mysql) ejecutar(paste("GRANT INSERT (secreto) ON lupa_msp TO", para))
  lector <- if (es_mysql) .mlo_callar(DBI::dbConnect(
    .mlo_controlador(if (motor == "mysql") "RMySQL" else "RMariaDB"),
    host = DBI::dbGetInfo(duenio)$host %||% "127.0.0.1",
    port = as.integer(if (motor == "mysql") {
      Sys.getenv("LUPA_MYSQL_PORT", "33307")
    } else Sys.getenv("LUPA_MARIA_PORT", "33306")),
    dbname = as.character(DBI::dbGetQuery(duenio, "SELECT DATABASE() AS b")$b),
    username = usuario, password = clave
  )) else {
    ejecutar(if (motor == "mssql") {
      paste0("EXECUTE AS USER = '", usuario, "'")
    } else paste("SET ROLE", usuario))
    duenio
  }
  tryCatch(probar(lector), finally = if (es_mysql) .mlo_desconectar(lector) else {
    ejecutar(if (motor == "mssql") "REVERT" else "RESET ROLE")
  })
}

.msp_medir <- function(con, ..., tablas = list(E = "lupa_msp"), opciones = list()) {
  .mlo_callar(do.call(medir_dbi, c(
    list(modelo(...), con, tablas = tablas, fecha = "2026-01-15"), opciones
  )))
}

.msp_reglas <- function() {
  nucleo <- metricas_nucleo()
  no_nulo <- function(columna) {
    instanciar(especializar(nucleo$NoNulo, paste0("N_", columna)), "E", columna)
  }
  list(
    id = no_nulo("id"), b = no_nulo("b"), secreto = no_nulo("secreto"),
    no_existe = no_nulo("no_existe"),
    formato = instanciar(especializar(nucleo$Formato, "F", expresion_regular = "^x"),
                         "E", "a"),
    entre = instanciar(especializar(nucleo$ReglaIntegridadInterEntidad, "R"),
                       c("T", "E"), c("b", "b"))
  )
}

test_that("una columna sin permiso no impide medir las demas", {
  reglas <- .msp_reglas()
  for (motor in c("pg", "pg93", "mysql", "mariadb", "mssql")) {
    for (via in c("no_medible", "bloques")) .msp_probar(motor, function(con) {
      info <- paste(motor, via)
      r <- .msp_medir(
        con, reglas$id, reglas$b, reglas$formato, reglas$secreto, reglas$no_existe,
        opciones = list(estrategia_no_sql = via)
      )
      cifras <- stats::setNames(paste(r$numerador, r$denominador), r$metrica_especifica)
      expect_identical(unname(cifras[c("N_id", "N_b")]), c("4 4", "3 4"), info = info)
      if (via == "bloques") expect_identical(cifras[["F"]], "2 3", info = info)
      expect_false(any(c("N_secreto", "N_no_existe") %in% names(cifras)), info = info)
      cobertura <- attr(r, "cobertura_metricas")
      expect_match(grep("secreto", cobertura$motivo, value = TRUE),
                   "no tiene permiso SELECT", fixed = TRUE, info = info)
      expect_false(any(grepl("no est. disponible", cobertura$motivo)), info = info)
    })
    .msp_probar(motor, function(con) {
      r <- .msp_medir(con, reglas$entre, tablas = list(E = "lupa_msp", T = "lupa_msp_r"))
      expect_identical(c(r$numerador, r$denominador), c(2, 3), info = motor)
    })
  }
})

test_that("MySQL y MariaDB: una `INVISIBLE` sin permiso tampoco", {
  reglas <- .msp_reglas()
  for (motor in c("mysql", "mariadb")) .msp_probar(motor, function(con) {
    r <- .msp_medir(con, reglas$id, reglas$b, reglas$secreto)
    expect_setequal(r$metrica_especifica, c("N_id", "N_b"))
    expect_match(attr(r, "cobertura_metricas")$motivo, "no tiene permiso SELECT",
                 fixed = TRUE, info = motor)
  }, definicion = "secreto INT INVISIBLE")
})

test_that("solo un rechazo por permiso busca las columnas legibles", {
  pedidas <- character()
  consultar <- function(sql) {
    pedidas <<- c(pedidas, sql)
    if (grepl("columna", sql, fixed = TRUE)) {
      data.frame(columna = c("a", "b"), legible = c(1L, 0L))
    } else data.frame(a = integer())
  }
  con <- DBI::ANSI()
  leer <- function(mensaje, motor = "postgresql", clase = NULL, consulta = consultar) {
    pedidas <<- character()
    .prototipo_legible_medicion_dbi(
      con, "\"t\"", motor, consulta,
      structure(class = c(clase, "error", "condition"), list(message = mensaje, call = NULL)),
      "t", NA_character_, NA_character_
    )
  }
  for (motor in c("postgresql", "mysql", "mariadb", "sqlserver")) {
    r <- leer("permission denied for table t", motor)
    expect_identical(names(r$proto), "a", info = motor)
    expect_identical(names(r$no_leidas), "b", info = motor)
    expect_identical(r$ocultas, motor %in% c("mysql", "mariadb"), info = motor)
    expect_length(pedidas, 2L)
  }
  # Una conexion caida, un nombre mal escrito, una condicion propia u otro motor.
  for (mensaje in c("server closed the connection unexpectedly", "Lost connection to server",
                    "relation \"t\" does not exist", "Table 'x.t' doesn't exist",
                    "Invalid object name 't'.", "syntax error at or near")) {
    expect_null(leer(mensaje))
    expect_length(pedidas, 0L)
  }
  expect_null(leer("permission denied", clase = "lupa_error_conexion_dbi"))
  expect_null(leer("not authorized", motor = "sqlite"))
  expect_length(pedidas, 0L)
  # Sin ninguna legible, o si el catalogo no contesta, queda el error de siempre.
  expect_null(leer("permission denied", consulta = function(sql) {
    data.frame(columna = "a", legible = 0L)
  }))
  expect_null(leer("permission denied", consulta = function(sql) stop("otro")))
  # Pero el saldo agotado y la conexion perdida en el medio se dicen.
  expect_error(leer("permission denied", consulta = function(sql) stop(structure(
    class = c("lupa_presupuesto_medicion_dbi", "error", "condition"),
    list(message = "sin saldo", call = NULL)
  ))), "sin saldo")
})

test_that("con todas las columnas legibles no hay consultas nuevas", {
  reglas <- .msp_reglas()
  for (motor in c("sqlite", "pg", "mysql", "mariadb", "mssql")) {
    .mlo_con_tablas(motor, "lupa_msp", function(con) {
      .mlo_callar(DBI::dbExecute(con, "CREATE TABLE lupa_msp (id INT PRIMARY KEY, b INT)"))
      .mlo_callar(DBI::dbExecute(con, "INSERT INTO lupa_msp VALUES (1, 2)"))
      testthat::local_mocked_bindings(
        .prototipo_legible_medicion_dbi = function(...) stop("no corresponde"),
        .package = "lupa"
      )
      r <- .msp_medir(con, reglas$id, reglas$b)
      expect_length(r$metrica_especifica, 2L)
    })
  }
})

test_that("la regla que lee una columna sin permiso lo dice, la nombre como la nombre", {
  nucleo <- metricas_nucleo()
  b <- instanciar(especializar(nucleo$NoNulo, "N_b"), "E", "b")
  clave <- instanciar(especializar(nucleo$ReglaIntegridadInterEntidad, "R_clave"),
                      c("T", "E"), c("oculto", "b"))
  for (motor in c("pg", "mariadb", "mysql", "mssql")) .msp_probar(motor, function(con) {
    dicho <- if (motor %in% c("mariadb", "mysql")) {
      "no tiene permiso"
    } else "no tiene permiso SELECT"
    de <- function(...) attr(.msp_medir(con, ...), "cobertura_metricas")$motivo
    motivo <- de(b, opciones = list(aplicabilidad = list(b = ~ !is.na(secreto))))
    expect_match(motivo, "`aplicabilidad` de `b` lee E$secreto", fixed = TRUE, info = motor)
    expect_match(motivo, dicho, fixed = TRUE, info = motor)
    motivo <- de(clave, tablas = list(E = "lupa_msp", T = "lupa_msp_r"))
    expect_match(motivo, "T$oculto", fixed = TRUE, info = motor)
    expect_match(motivo, dicho, fixed = TRUE, info = motor)
    # Un objeto del entorno de la formula no es una columna, y tiene su motivo.
    limite <- 0
    motivo <- de(b, opciones = list(aplicabilidad = list(b = ~ id > limite)))
    expect_match(motivo, "`limite` no es un atributo ligado", fixed = TRUE, info = motor)
  })
})

test_that("sin permiso sobre ninguna columna se dice eso, y no que la tabla no esta", {
  .mlo_con_tablas("pg", "lupa_msp_nada", function(con) {
    rol <- "lupa_msp_nadie"
    sacar <- function() try(.mlo_callar(
      DBI::dbExecute(con, paste("DROP ROLE IF EXISTS", rol))
    ), silent = TRUE)
    sacar()
    creado <- tryCatch({
      DBI::dbExecute(con, paste("CREATE ROLE", rol))
      TRUE
    }, error = function(e) FALSE)
    skip_if(!creado, "la credencial no puede crear un rol")
    on.exit({
      DBI::dbExecute(con, "RESET ROLE")
      sacar()
    })
    DBI::dbExecute(con, "CREATE TABLE lupa_msp_nada (id INT, b INT)")
    DBI::dbExecute(con, paste("SET ROLE", rol))
    motivo <- function(tabla) attr(.msp_medir(
      con, .msp_reglas()$b, tablas = list(E = tabla)
    ), "cobertura_metricas")$motivo
    expect_match(motivo("lupa_msp_nada"), "no tiene permiso para leer ninguna columna",
                 fixed = TRUE)
    expect_match(motivo("lupa_msp_no_esta"), "no est. disponible")
  })
})
