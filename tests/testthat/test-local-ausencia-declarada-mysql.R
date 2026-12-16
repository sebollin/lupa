# La politica de ausencia declarada en MySQL y MariaDB. Necesitan RMySQL y
# RMariaDB, que el paquete no declara: viven en un archivo local
# (`test-local-*`, fuera del tarball), como las demas pruebas de esos motores, y
# se saltean solas sin el motor.
testthat::skip_on_cran()
skip_if_not_installed("DBI")

.adl_conectar <- function(maria = FALSE) {
  paquete <- if (maria) "RMariaDB" else "RMySQL"
  skip_if_not_installed(paquete)
  variable <- if (maria) "LUPA_MARIADB_PWD" else "LUPA_MYSQL_PWD"
  clave <- Sys.getenv(variable, unset = "")
  skip_if(!nzchar(clave), paste0("Sin ", variable, "."))
  puerto_def <- if (maria) "33306" else "33307"
  puerto_var <- if (maria) "LUPA_MARIADB_PORT" else "LUPA_MYSQL_PORT"
  puerto <- as.integer(Sys.getenv(puerto_var, Sys.getenv("LUPA_DB_PORT", puerto_def)))
  con <- tryCatch({
    if (maria) {
      DBI::dbConnect(
        RMariaDB::MariaDB(),
        host = Sys.getenv("LUPA_MARIADB_HOST", Sys.getenv("LUPA_DB_HOST", "127.0.0.1")),
        port = puerto,
        dbname = Sys.getenv("LUPA_MARIADB_DB", Sys.getenv("LUPA_DB_NAME", "lupa")),
        username = Sys.getenv("LUPA_MARIADB_USER", Sys.getenv("LUPA_DB_USER", "root")),
        password = clave
      )
    } else {
      DBI::dbConnect(
        RMySQL::MySQL(),
        host = Sys.getenv("LUPA_MYSQL_HOST", Sys.getenv("LUPA_DB_HOST", "127.0.0.1")),
        port = puerto,
        dbname = Sys.getenv("LUPA_MYSQL_DB", Sys.getenv("LUPA_DB_NAME", "lupa")),
        username = Sys.getenv("LUPA_MYSQL_USER", Sys.getenv("LUPA_DB_USER", "root")),
        password = clave
      )
    }
  }, error = function(e) NULL)
  skip_if(is.null(con), paste0(if (maria) "MariaDB" else "MySQL", " no disponible."))
  con
}

.adl_dbi <- function(con, tabla, ...) {
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, tabla, proteger_datos_personales = FALSE,
    analizar_dependencias = FALSE, ...
  )))
}

.adl_fila <- function(columnas, columna) {
  columnas[columnas$columna == columna, , drop = FALSE]
}

.adl_borrar <- function(con, tabla) {
  try(DBI::dbExecute(con, paste0("DROP TABLE ", tabla)), silent = TRUE)
}

.adl_motores <- c(mysql = FALSE, mariadb = TRUE)

test_that("un centinela con fraccion sobre una columna FLOAT sale del resumen y de la muestra", {
  expect_identical(length(.adl_motores), 2L)
  for (motor in names(.adl_motores)) {
    con <- .adl_conectar(.adl_motores[[motor]])
    .adl_borrar(con, "lupa_aus_real")
    DBI::dbExecute(con, "CREATE TABLE lupa_aus_real (id INT PRIMARY KEY, x FLOAT)")
    DBI::dbExecute(con, paste(
      "INSERT INTO lupa_aus_real VALUES (1, -9.9), (2, -9.9), (3, -9.9),",
      "(4, 1.5), (5, 2.5), (6, NULL)"
    ))
    caminos <- list(
      consultas = list(), bloques = list(bloque_filas = 2L),
      muestra_motor = list(universo = "muestra_motor", muestra_motor = 6L)
    )
    expect_identical(length(caminos), 3L)
    for (camino in names(caminos)) {
      info <- paste(motor, camino)
      r <- do.call(.adl_dbi, c(
        list(con, "lupa_aus_real", sentinelas_numericos = -9.9),
        caminos[[camino]]
      ))
      fila <- .adl_fila(r$resumen_tabla$columnas, "x")
      # A mano: sin los tres -9.9 quedan 1,5 y 2,5.
      expect_equal(fila$minimo, 1.5, info = info)
      expect_equal(fila$media, 2, info = info)
      expect_equal(fila$mediana, 2, info = info)
      expect_equal(fila$n_negativos, 0, info = info)
      expect_equal(fila$n_valores_excluidos_resumen, 3, info = info)
      muestra <- .adl_fila(r$perfil_muestra$columnas, "x")
      expect_equal(muestra$minimo, 1.5, info = info)
      expect_equal(muestra$n_faltantes_disfrazados, 3, info = info)
    }
    .adl_borrar(con, "lupa_aus_real")
    DBI::dbDisconnect(con)
  }
})

test_that("en un BIGINT el centinela 2^53 no saca a su vecino del resumen", {
  skip_if_not_installed("bit64")
  expect_identical(length(.adl_motores), 2L)
  for (motor in names(.adl_motores)) {
    con <- .adl_conectar(.adl_motores[[motor]])
    .adl_borrar(con, "lupa_aus_ancho")
    DBI::dbExecute(con, "CREATE TABLE lupa_aus_ancho (id INT PRIMARY KEY, x BIGINT)")
    DBI::dbExecute(con, paste(
      "INSERT INTO lupa_aus_ancho VALUES (1, 9007199254740992),",
      "(2, 9007199254740993), (3, 9007199254740993), (4, 1), (5, 2), (6, 3)"
    ))
    r <- .adl_dbi(con, "lupa_aus_ancho", sentinelas_numericos = 2^53)
    fila <- .adl_fila(r$resumen_tabla$columnas, "x")
    # 2^53 esta una vez; pasada a doble, la columna le suma sus dos vecinos.
    expect_equal(fila$n_valores_excluidos_resumen, 1, info = motor)
    expect_equal(fila$n_validos, 6, info = motor)
    muestra <- .adl_fila(r$perfil_muestra$columnas, "x")
    expect_equal(muestra$n_valores_excluidos_resumen, 1, info = motor)
    .adl_borrar(con, "lupa_aus_ancho")
    DBI::dbDisconnect(con)
  }
})

# RMySQL entrega un `FLOAT` con seis cifras: contados en R, dos valores vecinos
# eran una fila duplicada. Los cuenta el motor (`helper-valores-vecinos.R`).
test_that("MySQL y MariaDB: los duplicados con ausencia declarada los cuenta el motor", {
  for (maria in c(FALSE, TRUE)) {
    con <- .adl_conectar(maria)
    .esperar_duplicados_de_vecinos(con, "lupa_adl_vecinos", list(
      FLOAT = c("1.234567", "1.234568", "2"),
      DOUBLE = c("0.1", "0.10000000000000002", "1"),
      "DECIMAL(38,2)" = c("99999999999999998.25", "99999999999999998.50", "1"),
      "BIGINT UNSIGNED" = c("18446744073709551614", "18446744073709551615", "1"),
      "TIME(6)" = c("'12:00:00.000001'", "'12:00:00.000002'", "'13:00:00'"),
      "DATETIME(6)" = c("'9999-12-31 10:00:00.000001'",
                        "'9999-12-31 10:00:00.000002'", "'2024-01-02'"),
      "BIT(8)" = c("b'00000001'", "b'00000010'", "b'00000011'"),
      "VARBINARY(8)" = c("0x0001", "0x0002", "0x01")
    ))
    .esperar_duplicados_de_vecinos(con, "lupa_adl_vecinos", list(
      INTEGER = c("1", "2", "3")
    ), texto = "CHAR(10)")
    DBI::dbDisconnect(con)
  }
})

test_that("sin leer celdas, duda de lo que lee R y no de lo corriente", {
  for (maria in c(FALSE, TRUE)) {
    con <- .adl_conectar(maria)
    probar_candidatas_ausencia(con, "lupa_aus_solo", c(
      "VARCHAR(30) CHARACTER SET utf8mb4 COLLATE utf8mb4_general_ci",
      "VARCHAR(30) CHARACTER SET utf8mb4 COLLATE utf8mb4_bin",
      "CHAR(20) CHARACTER SET utf8mb4", "TEXT CHARACTER SET utf8mb4"
    ), if (maria) "mariadb" else "mysql")
    DBI::dbDisconnect(con)
  }
})

test_that("MySQL y MariaDB: el resumen aplica la regla de `aplicabilidad` como `perfilar()`", {
  expect_identical(length(.adl_motores), 2L)
  for (motor in names(.adl_motores)) local({
    con <- .adl_conectar(.adl_motores[[motor]])
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    .adl_borrar(con, "lupa_aus_regla")
    on.exit(.adl_borrar(con, "lupa_aus_regla"), add = TRUE, after = FALSE)
    datos <- .rgs_crear(
      con, "lupa_aus_regla",
      "VARCHAR(10) CHARACTER SET utf8mb4 COLLATE utf8mb4_general_ci", "DOUBLE",
      function(v) if (!nzchar(v)) "''" else paste0(
        "CONVERT(0x", paste(format(charToRaw(enc2utf8(v))), collapse = ""),
        " USING utf8mb4)"
      ), "TINYINT(1)"
    )
    # La premisa: un cotejamiento que iguala la caja, el acento y los blancos.
    comun <- DBI::dbGetQuery(
      con, "SELECT COUNT(*) AS n FROM lupa_aus_regla WHERE g = 'a'"
    )$n
    expect_gt(as.numeric(comun), sum(datos$g %in% "a"))
    .rgs_comprobar(con, "lupa_aus_regla")
    .rgs_comprobar_sin_traducir(con, "lupa_aus_regla")
    vecinos <- list(
      smallint = c("32766", "32767"), int = c("2147483646", "2147483647"),
      bigint = c("9007199254740993", "9007199254740992"),
      `decimal(15,2)` = c("1234567890123.91", "1234567890123.92"),
      date = c("'2024-01-01'", "'2024-01-02'"),
      `varchar(5)` = c("'a'", "'b'"), `char(5)` = c("'a'", "'b'"),
      tinyint = c("1", "2"), mediumint = c("8388606", "8388607"),
      text = c("'a'", "'b'"), longtext = c("'a'", "'b'"),
      double = c("0.30000000000000004", "0.3")
    )
    # RMySQL entrega un `FLOAT` con seis cifras: no esta en la lista.
    expect_identical(.controlador_fiel_dbi(con, "float"), motor == "mariadb")
    expect_false(.controlador_fiel_dbi(con, "datetime"))
    if (motor == "mariadb") vecinos$float <- c("0.1", "0.10000001")
    .rgs_comprobar_tipos(con, "lupa_aus_regla", vecinos)
    for (tipo in c("BIGINT", "DECIMAL(38,2)")) {
      .rgs_comprobar_ancho(con, "lupa_aus_regla", tipo)
    }
  })
})

test_that("MySQL y MariaDB: la regla lee una columna sin signo", {
  for (motor in names(.adl_motores)) local({
    con <- .adl_conectar(.adl_motores[[motor]])
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    .adl_borrar(con, "lupa_aus_signo")
    on.exit(.adl_borrar(con, "lupa_aus_signo"), add = TRUE, after = FALSE)
    DBI::dbExecute(con, paste(
      "CREATE TABLE lupa_aus_signo (t TINYINT UNSIGNED, i INT UNSIGNED,",
      "b BIGINT UNSIGNED, x INT)"
    ))
    DBI::dbExecute(con, paste(
      "INSERT INTO lupa_aus_signo VALUES (0, 0, 0, 1), (200, 4294967295,",
      "9007199254740993, 2), (5, 5, 9007199254740992, 4), (7, 3000000000,",
      "18446744073709551615, 8), (NULL, NULL, NULL, 16)"
    ))
    # `x` son potencias de dos: la suma dice que filas cuenta cada regla. A mano,
    # con lo que guarda la tabla: R no lee un entero desde 2^63.
    casos <- list(
      list(~ t > 100, 2), list(~ t >= -1, 15), list(~ t == 5, 4),
      list(~ i == 4294967295, 2), list(~ i > 2147483647, 10), list(~ i != 5, 11),
      list(~ i %in% c(0, 3000000000), 9), list(~ i < 5.5, 5),
      list(~ b > -1, 15), list(~ b == 9007199254740992, 4),
      list(~ b > 9007199254740992, 10), list(~ b == -1, 0), list(~ is.na(b), 16)
    )
    for (caso in casos) {
      info <- paste(motor, deparse(caso[[1L]][[2L]]))
      r <- .adl_dbi(con, "lupa_aus_signo", muestra = 1,
                    aplicabilidad = list(x = caso[[1L]]))$resumen_tabla
      fila <- .adl_fila(r$columnas, "x")
      suma <- if (fila$n_aplicables > 0) fila$media * fila$n_aplicables else 0
      expect_equal(suma, caso[[2L]], info = info)
      expect_identical(nrow(r$meta$politica_ausencia$sin_aplicar), 0L, info = info)
    }
  })
})
