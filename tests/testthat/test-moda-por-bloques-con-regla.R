# Con `bloque_filas`, la moda de un decimal ancho, de un entero desde 2^53 y de un
# binario la cuenta el motor, sobre la columna entera. Con una regla de
# `aplicabilidad` contaba tambien las filas que la regla deja afuera: de 9, 9, 9, 60
# y 60, con `~ u > 50`, publicaba 9 al lado de las filas aplicables bien contadas.
testthat::skip_on_cran()

.mbr_probar <- function(motor, tipos, binario) {
  .mlo_con_tablas(motor, "lupa_mbr", function(con) {
    correr <- function(tipo, celdas, regla) {
      .mlo_borrar(con, "lupa_mbr")
      DBI::dbExecute(con, paste0(
        "CREATE TABLE lupa_mbr (id INTEGER NOT NULL PRIMARY KEY, u ", tipo, ")"
      ))
      DBI::dbExecute(con, paste0("INSERT INTO lupa_mbr VALUES ", paste0(
        "(", seq_along(celdas), ", ", celdas, ")", collapse = ", "
      )))
      r <- .mlo_callar(perfilar_dbi(
        con, "lupa_mbr", fecha = "2026-01-15", bloque_filas = 3L,
        aplicabilidad = list(u = regla)
      ))$resumen_tabla
      sql <- r$sql[r$sql$columna == "u" & r$sql$metrica == "moda", ]
      list(u = r$columnas[r$columnas$columna == "u", ], sql = sql,
           conciliacion = r$meta$consultas$conciliacion$estado)
    }
    for (tipo in tipos) for (grande in c("70", "9007199254740993")) {
      r <- correr(tipo, c("9", "9", "9", "60", "60", "100", grande), ~ u > 50)
      info <- paste(motor, tipo, grande)
      expect_equal(as.numeric(r$u$n_aplicables), 4, info = info)
      # La buena, o ninguna y con su motivo.
      if (is.na(r$u$moda)) {
        expect_identical(r$sql$estado, "no_disponible", info = info)
        expect_true(nzchar(r$sql$motivo), info = info)
      } else {
        expect_identical(r$u$moda, "60", info = info)
        expect_equal(as.numeric(r$u$frecuencia_moda), 2, info = info)
      }
      if (grande == "70") expect_identical(r$u$moda, "60", info = info)
      expect_identical(r$conciliacion, "conciliado", info = info)
    }
    # Un binario no se puede contar en lo leido: no se publica, y se dice.
    celda <- binario[[2L]]
    r <- correr(binario[[1L]], c(rep(celda[[1L]], 3L), rep(celda[[2L]], 2L)), ~ id > 3)
    expect_identical(r$u$moda, NA_character_)
    expect_false(isTRUE(as.numeric(r$u$frecuencia_moda) == 3))
    expect_identical(r$conciliacion, "conciliado")
  })
}

test_that("por bloques, la moda de una columna con regla no cuenta lo de afuera: PostgreSQL", {
  .mbr_probar("pg", c("bigint", "numeric(20,0)"),
              list("bytea", c("'\\x01'", "'\\x02'")))
})

test_that("por bloques, la moda de una columna con regla no cuenta lo de afuera: MySQL", {
  .mbr_probar("mysql", c("BIGINT", "DECIMAL(20,0)"), list("VARBINARY(4)", c("X'01'", "X'02'")))
})

test_that("por bloques, la moda de una columna con regla no cuenta lo de afuera: MariaDB", {
  .mbr_probar("mariadb", c("BIGINT", "DECIMAL(20,0)"), list("VARBINARY(4)", c("X'01'", "X'02'")))
})

test_that("por bloques, la moda de una columna con regla no cuenta lo de afuera: SQL Server", {
  .mbr_probar("mssql", c("bigint", "decimal(20,0)"), list("varbinary(4)", c("0x01", "0x02")))
})

test_that("por bloques, una columna sin valores tiene frecuencia de la moda cero", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(
    id = 1:8, texto = NA_character_, doble = NA_real_, entero = NA_integer_
  ))
  DBI::dbExecute(con, "CREATE TABLE vacia (id INTEGER, texto TEXT, doble REAL)")
  for (tabla in c("t", "vacia")) for (metricas in list(c("validos", "moda"), "moda")) {
    r <- suppressWarnings(perfilar_dbi(
      con, tabla, bloque_filas = 3L, metricas = metricas
    ))$resumen_tabla
    sql <- r$sql[r$sql$columna != "id" & r$sql$metrica %in% c("moda", "frecuencia_moda"), ]
    expect_identical(unique(sql$estado), "sin_valores", info = tabla)
    expect_true(all(r$columnas$frecuencia_moda[-1L] == 0), info = tabla)
    expect_true(all(is.na(r$columnas$moda[-1L])), info = tabla)
  }
})
