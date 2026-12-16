# La politica de ausencia declarada en los motores de servidor: lo que el
# resumen de tabla completa no puede excluir igual que `perfilar()` lo declara,
# y lo que puede lo excluye. Cada prueba se saltea sola sin su motor.
testthat::skip_on_cran()

.adm_dbi <- function(con, tabla, ...) {
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, tabla, proteger_datos_personales = FALSE,
    analizar_dependencias = FALSE, ...
  )))
}

.adm_fila <- function(columnas, columna) {
  columnas[columnas$columna == columna, , drop = FALSE]
}

.adm_borrar <- function(con, tabla) {
  try(DBI::dbExecute(con, paste0("DROP TABLE ", tabla)), silent = TRUE)
}

.adm_divergencias <- function(r, columna) {
  cobertura <- r$resumen_tabla$cobertura
  cobertura$elemento[
    cobertura$bloque == "corroboracion" & cobertura$estado == "divergencia" &
      grepl(paste0("^", columna, "::"), cobertura$elemento, useBytes = TRUE)
  ]
}

test_that("SQL Server: un centinela con fraccion sobre una columna real sale del resumen", {
  con <- .dlot_mssql()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  .adm_borrar(con, "lupa_aus_real")
  on.exit(.adm_borrar(con, "lupa_aus_real"), add = TRUE, after = FALSE)
  DBI::dbExecute(con, "CREATE TABLE lupa_aus_real (id INT PRIMARY KEY, x REAL)")
  DBI::dbExecute(con, paste(
    "INSERT INTO lupa_aus_real VALUES (1, -9.9), (2, -9.9), (3, -9.9),",
    "(4, 1.5), (5, 2.5), (6, NULL)"
  ))
  # La premisa: la columna guarda el numero de 4 bytes, que no es -9.9.
  guardado <- DBI::dbGetQuery(con, "SELECT x FROM lupa_aus_real WHERE id = 1")$x
  expect_false(isTRUE(guardado == -9.9))
  caminos <- list(consultas = list(), bloques = list(bloque_filas = 2L))
  expect_identical(length(caminos), 2L)
  for (camino in names(caminos)) {
    r <- do.call(.adm_dbi, c(
      list(con, "lupa_aus_real", sentinelas_numericos = -9.9), caminos[[camino]]
    ))
    fila <- .adm_fila(r$resumen_tabla$columnas, "x")
    # A mano: sin los tres -9.9 quedan 1,5 y 2,5.
    expect_equal(fila$minimo, 1.5, info = camino)
    expect_equal(fila$media, 2, info = camino)
    expect_equal(fila$mediana, 2, info = camino)
    expect_equal(fila$n_negativos, 0, info = camino)
    expect_equal(fila$n_valores_excluidos_resumen, 3, info = camino)
    # El resumen y la muestra miden lo mismo: nada que declarar.
    expect_identical(.adm_divergencias(r, "x"), character(), info = camino)
  }
})

test_that("PostgreSQL: una columna money dice cuantos centinelas saco de sus magnitudes", {
  con <- .dlot_pg()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  .adm_borrar(con, "lupa_aus_moneda")
  on.exit(.adm_borrar(con, "lupa_aus_moneda"), add = TRUE, after = FALSE)
  DBI::dbExecute(con, "CREATE TABLE lupa_aus_moneda (id INTEGER PRIMARY KEY, x MONEY)")
  DBI::dbExecute(con, paste(
    "INSERT INTO lupa_aus_moneda VALUES (1, -9), (2, 1.25), (3, 2.5), (4, -9),",
    "(5, NULL)"
  ))
  r <- .adm_dbi(con, "lupa_aus_moneda", sentinelas_numericos = -9)
  fila <- .adm_fila(r$resumen_tabla$columnas, "x")
  # A mano: sin los dos -9 quedan 1,25 y 2,5.
  expect_equal(fila$minimo, 1.25)
  expect_equal(fila$maximo, 2.5)
  expect_equal(fila$n_validos, 4)
  expect_equal(fila$n_valores_excluidos_resumen, 2)
  muestra <- .adm_fila(r$perfil_muestra$columnas, "x")
  expect_equal(muestra$n_valores_excluidos_resumen, 2)
})

test_that("PostgreSQL anterior a la 12: con politica, la lectura exacta de un doble se calcula una vez por fila", {
  con <- .nf_pg(55493L)
  skip_if(is.null(con), "PostgreSQL 9.3 no disponible.")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  .adm_borrar(con, "lupa_aus_doble")
  on.exit(.adm_borrar(con, "lupa_aus_doble"), add = TRUE, after = FALSE)
  DBI::dbExecute(con, paste(
    "CREATE TABLE lupa_aus_doble (id INTEGER PRIMARY KEY, v DOUBLE PRECISION)"
  ))
  DBI::dbExecute(con, paste(
    "INSERT INTO lupa_aus_doble VALUES (1, -999), (2, 1.5), (3, 2.5), (4, 4),",
    "(5, -999)"
  ))
  consulta_de_la_media <- function(...) {
    r <- .adm_dbi(con, "lupa_aus_doble", bloque_muestra = "solo_agregados", ...)
    sql <- r$resumen_tabla$sql
    list(
      media = .adm_fila(r$resumen_tabla$columnas, "v")$media,
      sql = unique(sql$sql[sql$columna == "v" & sql$metrica == "media"])
    )
  }
  # El costo que el planificador le estima a la consulta entera: la primera
  # linea de su plan, `(cost=inicio..total ...)`.
  costo_de <- function(consulta) {
    plan <- DBI::dbGetQuery(con, paste("EXPLAIN", consulta))[[1L]]
    as.numeric(sub("^.*cost=[0-9.]+\\.\\.([0-9.]+) .*$", "\\1", plan[[1L]]))
  }
  con_politica <- consulta_de_la_media(sentinelas_numericos = -999)
  expect_identical(length(con_politica$sql), 1L)
  # La premisa: en este servidor el doble se lee por una subconsulta que lo
  # reconstruye de sus bytes, que es lo caro.
  expect_true(grepl("float8send", con_politica$sql, fixed = TRUE,
                    useBytes = TRUE))
  # A mano: sin los dos -999 quedan 1,5, 2,5 y 4.
  expect_equal(con_politica$media, (1.5 + 2.5 + 4) / 3)
  sin_politica <- consulta_de_la_media()
  expect_identical(length(sin_politica$sql), 1L)
  expect_equal(sin_politica$media, (-999 * 2 + 1.5 + 2.5 + 4) / 5)
  # La barrera deja la subconsulta sin fundir: la reconstruccion se calcula una
  # vez por fila y no en cada mencion, y la consulta cuesta menos que sin ella.
  sin_barrera_de <- function(sql) {
    sin <- gsub(" OFFSET 0", "", sql, fixed = TRUE)
    expect_true(grepl(" OFFSET 0", sql, fixed = TRUE))
    expect_false(identical(sin, sql))
    sin
  }
  costos <- c(
    costo_de(con_politica$sql), costo_de(sin_barrera_de(con_politica$sql)),
    costo_de(sin_politica$sql), costo_de(sin_barrera_de(sin_politica$sql))
  )
  expect_true(all(is.finite(costos)))
  expect_lt(costos[[1L]], costos[[2L]])
  expect_lt(costos[[3L]], costos[[4L]])
})

# El controlador puede entregar un valor recortado -`odbc` corta un `TIME(3)` al
# segundo- y contados en R dos valores vecinos eran una fila duplicada: los
# cuenta el motor (`helper-valores-vecinos.R`).
test_that("SQL Server: los duplicados con ausencia declarada los cuenta el motor", {
  con <- .dlot_mssql()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  .esperar_duplicados_de_vecinos(con, "lupa_aus_vecinos", list(
    "TIME(3)" = c("'12:00:00.100'", "'12:00:00.900'", "'12:00:00.500'"),
    "TIME(7)" = c("'12:00:00.0000001'", "'12:00:00.0000002'", "'12:00:00'"),
    REAL = c("1000000.1", "1000000.2", "1"),
    MONEY = c("922337203685477.5801", "922337203685477.5802", "1"),
    "DATETIME2(7)" = c("'2024-01-01 10:00:00.0000001'",
                       "'2024-01-01 10:00:00.0000002'", "'2024-01-02'"),
    "DATETIMEOFFSET(7)" = c("'2024-01-01 10:00:00.0000001 +00:00'",
                            "'2024-01-01 10:00:00.0000002 +00:00'",
                            "'2024-01-02 10:00:00 +00:00'"),
    BIT = c("1", "0", "1"),
    UNIQUEIDENTIFIER = c("'a0eebc99-9c0b-4ef8-bb6d-6bb9bd380a11'",
                         "'a0eebc99-9c0b-4ef8-bb6d-6bb9bd380a12'",
                         "'b0eebc99-9c0b-4ef8-bb6d-6bb9bd380a11'"),
    "VARBINARY(8)" = c("0x0001", "0x0002", "0x01")
  ))
  for (texto in c("CHAR(10)", "NVARCHAR(20)")) {
    .esperar_duplicados_de_vecinos(con, "lupa_aus_vecinos", list(
      INT = c("1", "2", "3")
    ), texto = texto)
  }
})

test_that("PostgreSQL: los duplicados con ausencia declarada los cuenta el motor", {
  con <- .dlot_pg()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  .esperar_duplicados_de_vecinos(con, "lupa_aus_vecinos", list(
    REAL = c("1000000.1", "1000000.2", "1"),
    NUMERIC = c("1.00000000000000000001", "1.00000000000000000002", "1"),
    MONEY = c("'92233720368547758.06'", "'92233720368547758.07'", "'1'"),
    "TIME(6)" = c("'12:00:00.000001'", "'12:00:00.000002'", "'13:00:00'"),
    "TIMESTAMP(6)" = c("'9999-12-31 10:00:00.000001'",
                       "'9999-12-31 10:00:00.000002'", "'2024-01-02'"),
    BOOLEAN = c("true", "false", "true"),
    UUID = c("'a0eebc99-9c0b-4ef8-bb6d-6bb9bd380a11'",
             "'a0eebc99-9c0b-4ef8-bb6d-6bb9bd380a12'",
             "'b0eebc99-9c0b-4ef8-bb6d-6bb9bd380a11'"),
    BYTEA = c("'\\x0001'", "'\\x0002'", "'\\x01'"),
    "BIT(8)" = c("B'00000001'", "B'00000010'", "B'00000011'")
  ))
  .esperar_duplicados_de_vecinos(con, "lupa_aus_vecinos", list(
    INTEGER = c("1", "2", "3")
  ), texto = "CHAR(10)")
})

test_that("PostgreSQL: sin leer celdas, duda de lo que lee R y no de lo corriente", {
  for (puerto in c("16", "9.3")) {
    con <- if (puerto == "16") .dlot_pg() else .nf_pg(55493L)
    if (is.null(con)) next
    probar_candidatas_ausencia(
      con, "lupa_aus_solo", c("TEXT", "CHAR(20)", "VARCHAR(30)"), puerto
    )
    DBI::dbDisconnect(con)
  }
})

test_that("SQL Server: sin leer celdas, duda de lo que lee R y no de lo corriente", {
  con <- .dlot_mssql()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # La intercalacion de la columna iguala mayusculas y acentos: la cuenta no.
  probar_candidatas_ausencia(con, "lupa_aus_solo", c(
    "NVARCHAR(30)", "VARCHAR(30)", "CHAR(20)",
    "NVARCHAR(30) COLLATE Latin1_General_CI_AI",
    "VARCHAR(30) COLLATE Modern_Spanish_CI_AI"
  ), "mssql", nacional = TRUE)
})

test_that("PostgreSQL: el resumen aplica la regla de `aplicabilidad` como `perfilar()`", {
  con <- .dlot_pg()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  .adm_borrar(con, "lupa_aus_regla")
  on.exit(.adm_borrar(con, "lupa_aus_regla"), add = TRUE, after = FALSE)
  .rgs_crear(con, "lupa_aus_regla", "VARCHAR(10)", "DOUBLE PRECISION",
             function(v) as.character(DBI::dbQuoteString(con, v)), "BOOLEAN")
  .rgs_comprobar(con, "lupa_aus_regla")
  .rgs_comprobar_sin_traducir(con, "lupa_aus_regla")
  .rgs_comprobar_tipos(con, "lupa_aus_regla", list(
    smallint = c("32766", "32767"), int = c("2147483646", "2147483647"),
    bigint = c("9007199254740993", "9007199254740992"),
    `decimal(15,2)` = c("1234567890123.91", "1234567890123.92"),
    date = c("'2024-01-01'", "'2024-01-02'"),
    `varchar(5)` = c("'a'", "'b'"), `char(5)` = c("'a'", "'b'"),
    text = c("'a'", "'b'"), boolean = c("true", "false"),
    `double precision` = c("0.30000000000000004", "0.3"),
    real = c("0.1", "0.10000001")
  ))
  for (tipo in c("BIGINT", "NUMERIC(38,2)")) {
    .rgs_comprobar_ancho(con, "lupa_aus_regla", tipo)
  }
})

test_that("SQL Server: el resumen aplica la regla de `aplicabilidad` como `perfilar()`", {
  con <- .dlot_mssql()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  .adm_borrar(con, "lupa_aus_regla")
  on.exit(.adm_borrar(con, "lupa_aus_regla"), add = TRUE, after = FALSE)
  # La premisa: un cotejamiento que iguala la caja, el acento y los blancos.
  datos <- .rgs_crear(
    con, "lupa_aus_regla", "NVARCHAR(10) COLLATE Latin1_General_CI_AI", "FLOAT",
    function(v) paste0("N", as.character(DBI::dbQuoteString(con, v))), "BIT"
  )
  comun <- DBI::dbGetQuery(
    con, "SELECT COUNT(*) AS n FROM lupa_aus_regla WHERE g = 'a'"
  )$n
  expect_gt(as.numeric(comun), sum(datos$g %in% "a"))
  .rgs_comprobar(con, "lupa_aus_regla")
  .rgs_comprobar_sin_traducir(con, "lupa_aus_regla")
  .rgs_comprobar_tipos(con, "lupa_aus_regla", list(
    smallint = c("32766", "32767"), int = c("2147483646", "2147483647"),
    bigint = c("9007199254740993", "9007199254740992"),
    `decimal(15,2)` = c("1234567890123.91", "1234567890123.92"),
    date = c("'2024-01-01'", "'2024-01-02'"),
    `varchar(5)` = c("'a'", "'b'"), `char(5)` = c("'a'", "'b'"),
    tinyint = c("1", "2"), bit = c("1", "0"), `nvarchar(5)` = c("'a'", "'b'"),
    `nchar(5)` = c("'a'", "'b'"), float = c("0.30000000000000004", "0.3"),
    real = c("0.1", "0.10000001")
  ))
  for (tipo in c("BIGINT", "DECIMAL(38,2)")) {
    .rgs_comprobar_ancho(con, "lupa_aus_regla", tipo)
  }
})

test_that("el texto de una regla viaja a cada servidor sin depender de su sesion", {
  literal <- function(x, motor) {
    lupa:::.literal_texto_exacto_dbi(DBI::ANSI(), x, motor)
  }
  for (motor in c("mysql", "mariadb")) {
    expect_identical(literal("a", motor), "'a'", info = motor)
    # Fuera del ASCII llano, en hexadecimal: ni el juego de caracteres de la
    # sesion ni su barra invertida lo cambian.
    expect_identical(literal("\u00e1", motor), "0xc3a1", info = motor)
    expect_identical(literal("c\\d", motor), "0x635c64", info = motor)
    expect_identical(literal("x'y", motor), "0x782779", info = motor)
  }
  expect_identical(literal("x'y", "postgresql"), "'x''y'")
  expect_identical(
    literal("a", "sqlserver"),
    "CONVERT(VARBINARY(MAX), CAST(N'a' AS NVARCHAR(MAX)))"
  )
  # SQL Server entrega un `char(n)` con su relleno, que `perfilar_dbi()` saca.
  expect_match(lupa:::.sql_texto_exacto_dbi("c", "sqlserver", "nchar"),
               "RTRIM(c)", fixed = TRUE)
  expect_no_match(lupa:::.sql_texto_exacto_dbi("c", "sqlserver", "nvarchar"),
                  "RTRIM", fixed = TRUE)
})
