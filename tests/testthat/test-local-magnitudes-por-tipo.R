# Para cada tipo estandar de cada motor: la lectura sin filas dice la misma clase
# que la lectura con filas, y el resumen no publica una magnitud que `perfilar()`
# no publicaria sobre la columna leida. En MariaDB, un `DATETIME`, un `TIMESTAMP`
# y un `TIME` se resumian como numeros: media `20240301030303`, `calculado`.
testthat::skip_on_cran()

.mpt_horas <- function(cita = "", sep = " ") {
  paste0(cita, "'", c("2024-01-01", "2024-03-01", "2024-05-09"), sep,
         c("10:20:30", "00:00:00", "01:02:03"), "'")
}
.mpt_fechas <- c("'2024-01-01'", "'2024-03-01'", "'2024-05-09'")
.mpt_hora <- c("'10:20:30'", "'01:00:00'", "'23:59:59'")
.mpt_enteros <- c("1", "2", "5")
.mpt_reales <- c("1.5", "2.5", "9")
.mpt_texto <- c("'a'", "'b'", "'c'")
.mpt_mezcla <- c("'12'", "'13'", "'x'")
.mpt_uuid <- paste0("'123e4567-e89b-12d3-a456-42661417400", c(0, 1, 0), "'")

.mpt_mysql <- list(
  INT = .mpt_enteros, BIGINT = .mpt_enteros, `BIGINT UNSIGNED` = .mpt_enteros,
  `TINYINT(1)` = c("1", "0", "1"), SMALLINT = .mpt_enteros,
  `DECIMAL(10,2)` = .mpt_reales, `DECIMAL(30,0)` = .mpt_enteros,
  FLOAT = .mpt_reales, DOUBLE = .mpt_reales, `BIT(1)` = c("b'1'", "b'0'", "b'1'"),
  `BIT(8)` = c("b'101'", "b'111'", "b'101'"),
  DATE = .mpt_fechas, DATETIME = .mpt_horas(), `DATETIME(6)` = .mpt_horas(),
  `TIMESTAMP NULL` = .mpt_horas(), TIME = .mpt_hora, `TIME(3)` = .mpt_hora,
  YEAR = c("2001", "2004", "2020"), `CHAR(5)` = .mpt_texto,
  `VARCHAR(20)` = .mpt_mezcla, TEXT = .mpt_texto, `ENUM('a','b','c')` = .mpt_texto,
  `SET('a','b','c')` = .mpt_texto, JSON = c("'{\"a\": 1}'", "'[1]'", "'2'"),
  BLOB = c("x'00FF'", "x'01'", "x'00FF'")
)

.mpt_pg <- list(
  int4 = .mpt_enteros, int8 = .mpt_enteros, `numeric(10,2)` = .mpt_reales,
  float4 = .mpt_reales, float8 = .mpt_reales, money = c("'1.50'", "'2'", "'9'"),
  bool = c("true", "false", "true"), date = .mpt_fechas, timestamp = .mpt_horas(),
  timestamptz = .mpt_horas(), time = .mpt_hora, timetz = .mpt_hora,
  interval = c("'1 day'", "'2 hours'", "'1 mon'"), `char(5)` = .mpt_texto,
  varchar = .mpt_mezcla, json = c("'{\"a\": 1}'", "'[1]'", "'2'"),
  uuid = .mpt_uuid, bytea = c("'\\x00ff'", "'\\x01'", "'\\x00ff'"),
  `int4[]` = c("'{1,2}'", "'{3}'", "'{1,2}'")
)

.mpt_tipos <- list(
  sqlite = list(INTEGER = .mpt_enteros, REAL = .mpt_reales, TEXT = .mpt_texto,
                DATETIME = .mpt_horas()),
  duckdb = list(
    INTEGER = .mpt_enteros, BIGINT = .mpt_enteros, `DECIMAL(10,2)` = .mpt_reales,
    DOUBLE = .mpt_reales, BOOLEAN = c("true", "false", "true"), DATE = .mpt_fechas,
    TIMESTAMP = .mpt_horas(), TIMESTAMPTZ = .mpt_horas(), TIME = .mpt_hora,
    INTERVAL = c("'1 day'", "'2 hours'", "'1 month'"), VARCHAR = .mpt_mezcla,
    UUID = .mpt_uuid, `INTEGER[]` = c("[1,2]", "[3]", "[1,2]")
  ),
  pg = .mpt_pg, pg93 = .mpt_pg, mysql = .mpt_mysql, mariadb = .mpt_mysql,
  mssql = list(
    int = .mpt_enteros, bigint = .mpt_enteros, bit = c("1", "0", "1"),
    `decimal(10,2)` = .mpt_reales, money = .mpt_reales, real = .mpt_reales,
    float = .mpt_reales, date = .mpt_fechas, datetime = .mpt_horas(sep = "T"),
    smalldatetime = .mpt_horas(sep = "T"), datetime2 = .mpt_horas(sep = "T"),
    datetimeoffset = .mpt_horas(sep = "T"), time = .mpt_hora,
    `char(5)` = .mpt_texto, `varchar(20)` = .mpt_mezcla,
    uniqueidentifier = .mpt_uuid, `varbinary(8)` = c("0x00FF", "0x01", "0x00FF")
  )
)

.mpt_magnitudes <- c("minimo", "maximo", "media", "mediana", "desvio", "n_ceros",
                     "n_negativos")

# Las columnas del resumen que publican una magnitud que la muestra -la misma
# tabla entera, leida por `perfilar()`- no publica o publica distinta.
.mpt_inventadas <- function(con, tabla, ...) {
  r <- .mlo_callar(perfilar_dbi(con, tabla, fecha = "2026-01-15", ...))
  resumen <- r$resumen_tabla$columnas
  muestra <- r$perfil_muestra$columnas
  fila <- function(d) d[d$columna == "x", , drop = FALSE]
  malas <- vapply(.mpt_magnitudes, function(m) {
    a <- suppressWarnings(as.numeric(fila(resumen)[[m]]))
    b <- suppressWarnings(as.numeric(fila(muestra)[[m]]))
    length(a) == 1L && !is.na(a) &&
      !isTRUE(all.equal(a, b, tolerance = 1e-6))
  }, logical(1L))
  .mpt_magnitudes[malas]
}

for (motor in names(.mpt_tipos)) local({
  motor <- motor
  test_that(paste("el resumen no publica magnitudes que la memoria no da, en", motor), {
    .mlo_con_tablas(motor, "lupa_mpt", function(con) {
      for (tipo in names(.mpt_tipos[[motor]])) {
        valores <- .mpt_tipos[[motor]][[tipo]]
        valores <- c(valores, valores[[1L]], valores[2:3])
        .mlo_borrar(con, "lupa_mpt")
        creada <- tryCatch({
          DBI::dbExecute(con, paste0(
            "CREATE TABLE lupa_mpt (id INTEGER NOT NULL PRIMARY KEY, x ", tipo, ")"
          ))
          DBI::dbExecute(con, paste0(
            "INSERT INTO lupa_mpt VALUES ",
            paste0("(", seq_along(valores), ", ", valores, ")", collapse = ", ")
          ))
          TRUE
        }, error = function(e) conditionMessage(e))
        expect_true(creada, label = paste(motor, tipo))
        if (!isTRUE(creada)) next
        for (via in list(list(), list(bloque_filas = 4L),
                         list(universo = "muestra_motor", muestra_motor = 100))) {
          expect_identical(
            do.call(.mpt_inventadas, c(list(con, "lupa_mpt"), via)), character(),
            label = paste(motor, tipo, names(via)[1L])
          )
        }
        # SQLite guarda una fecha como el numero o el texto que se le dio: su
        # lectura sin filas no puede decirlo. Un `BIGINT` de MariaDB queda como
        # doble a proposito (`.prototipo_temporal_dbi()`).
        if (motor == "sqlite" || (motor == "mariadb" && grepl("BIGINT", tipo))) next
        sin_filas <- .mlo_callar(.leer_esquema_dbi(
          con, "SELECT x FROM lupa_mpt WHERE 1 = 0", NULL
        ))
        con_filas <- .mlo_callar(.traer_consulta_dbi(con, "SELECT x FROM lupa_mpt"))
        expect_identical(class(sin_filas$datos[[1L]]), class(con_filas[[1L]]),
                         label = paste(motor, tipo, "sin filas"))
      }
    })
  })
})

test_that("medir_dbi() y las relaciones sobre un DATETIME de MariaDB dan lo de la memoria", {
  .mlo_con_tablas("mariadb", c("lupa_mpt", "lupa_mpt2"), function(con) {
    DBI::dbExecute(con, "CREATE TABLE lupa_mpt (id INT PRIMARY KEY, x DATETIME)")
    DBI::dbExecute(con, paste0(
      "INSERT INTO lupa_mpt VALUES ",
      paste0("(", 1:40, ", '", as.Date("2023-01-01") + 11 * (1:40) %% 300,
             " 10:20:30')", collapse = ", ")
    ))
    DBI::dbExecute(con, "CREATE TABLE lupa_mpt2 AS SELECT * FROM lupa_mpt WHERE id <= 30")
    leido <- DBI::dbGetQuery(con, "SELECT * FROM lupa_mpt ORDER BY id")
    nucleo <- metricas_nucleo()
    m <- modelo(
      instanciar(especializar(nucleo$OportunidadAtributoPorFecha, "oportunidad",
                              fecha_limite = as.Date("2023-06-01")), "lupa_mpt", "x"),
      instanciar(especializar(nucleo$GradoOportunidadAtributoPorFecha, "grado",
                              fecha_solicitud = as.Date("2022-01-01"),
                              fecha_fin_utilidad = as.Date("2026-01-01")),
                 "lupa_mpt", "x")
    )
    fecha <- as.POSIXct("2026-01-15", tz = "UTC")
    memoria <- .mlo_callar(medir(m, list(lupa_mpt = leido), fecha = fecha,
                                 detalle = "resumen"))
    motor <- .mlo_callar(medir_dbi(m, con, fecha = fecha, estrategia_no_sql = "bloques"))
    expect_equal(motor$resultado, memoria$resultado)
    z <- .mlo_callar(relaciones_coleccion(
      coleccion(con, data.frame(esquema = NA, tabla = c("lupa_mpt2", "lupa_mpt"),
                                tipo = "tabla")),
      pares = data.frame(tabla_1 = "lupa_mpt2", tabla_2 = "lupa_mpt"),
      umbral_cobertura = 0
    ))$relaciones
    z <- z[z$columna_tabla1 == "x" & z$columna_tabla2 == "x", ]
    expect_identical(z$n_valores_comunes, length(unique(leido$x[1:30])))
  })
})
