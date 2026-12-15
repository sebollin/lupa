# Un numero que en R queda como texto -un entero que no entra en `integer64`, una
# columna numerica de SQLite que guarda algun texto- se comparaba letra por letra
# en una regla de `aplicabilidad`: con `~ u > 50`, el 9 entraba. Sin el valor enorme
# la misma regla daba bien, y con la muestra del motor no habia ningun aviso.
testthat::skip_on_cran()

# Seis valores de los que tres pasan de 50, y uno mas.
.rnt_valores <- c("9", "9", "9", "60", "60", "100")

.rnt_probar <- function(motor, tipos, extra, aplicables = 4) {
  .mlo_con_tablas(motor, "lupa_rnt", function(con) {
    vias <- list(omision = list(),
                 motor = list(universo = "muestra_motor", muestra_motor = 1000))
    if (motor != "duckdb") vias$bloques <- list(bloque_filas = 3L)
    for (tipo in tipos) {
      .mlo_borrar(con, "lupa_rnt")
      DBI::dbExecute(con, paste0(
        "CREATE TABLE lupa_rnt (id INTEGER NOT NULL PRIMARY KEY, u ", tipo, ", w INTEGER)"
      ))
      valores <- c(.rnt_valores, extra)
      DBI::dbExecute(con, paste0("INSERT INTO lupa_rnt VALUES ", paste0(
        "(", seq_along(valores), ", ", valores, ", ", seq_along(valores), ")",
        collapse = ", "
      )))
      for (via in names(vias)) {
        r <- .mlo_callar(do.call(perfilar_dbi, c(
          list(con, "lupa_rnt", fecha = "2026-01-15",
               aplicabilidad = list(u = ~ u > 50, w = ~ u > 50)), vias[[via]]
        )))
        z <- r$perfil_muestra$columnas
        info <- paste(motor, tipo, via)
        expect_equal(as.numeric(z$n_aplicables[z$columna %in% c("u", "w")]),
                     rep(aplicables, 2L), info = info)
        expect_identical(z$moda[z$columna == "u"], "60", info = info)
        expect_equal(as.numeric(z$frecuencia_moda[z$columna == "u"]), 2, info = info)
        if (via == "motor") {
          z <- r$resumen_tabla$columnas
          expect_identical(z$moda[z$columna == "u"], "60", info = info)
          expect_equal(as.numeric(z$n_aplicables[z$columna == "u"]), aplicables,
                       info = info)
        }
      }
    }
  })
}

test_that("una regla ve numeros en los enteros anchos de DuckDB", {
  .rnt_probar("duckdb", c("UBIGINT", "HUGEINT", "DECIMAL(20,0)"), "18446744073709551615")
})

test_that("una regla ve numeros en una columna de SQLite con un texto suelto", {
  for (suelta in c("'N/A'", "CAST(X'FF' AS TEXT)")) {
    .rnt_probar("sqlite", c("INTEGER", "DECIMAL(10,0)", "REAL"), suelta, 3)
  }
})

test_that("una regla ve numeros en los enteros anchos de MySQL", {
  .rnt_probar("mysql", c("BIGINT UNSIGNED", "DECIMAL(20,0)"), "18446744073709551615")
})

test_that("una regla ve numeros en los enteros anchos de MariaDB", {
  .rnt_probar("mariadb", c("BIGINT UNSIGNED", "DECIMAL(20,0)", "BIT(64)"),
              "18446744073709551615")
})

test_that("una regla ve numeros en los enteros anchos de PostgreSQL", {
  .rnt_probar("pg", c("numeric", "numeric(20,0)"), "18446744073709551615")
})

test_that("comparada con un texto, la columna se lee por su escritura", {
  .mlo_con_tablas("sqlite", "lupa_rnt", function(con) {
    DBI::dbExecute(con, "CREATE TABLE lupa_rnt (id INTEGER PRIMARY KEY, u INTEGER)")
    DBI::dbExecute(con, paste(
      "INSERT INTO lupa_rnt VALUES (1, 9), (2, 9), (3, 60), (4, 'N/A'), (5, 'N/A')"
    ))
    aplicables <- function(regla) {
      r <- .mlo_callar(perfilar_dbi(con, "lupa_rnt", fecha = "2026-01-15",
                                    aplicabilidad = list(u = regla)))
      z <- r$perfil_muestra$columnas
      as.numeric(z$n_aplicables[z$columna == "u"])
    }
    expect_equal(aplicables(~ u != "N/A"), 3)
    expect_equal(aplicables(~ u == "N/A"), 2)
    expect_equal(aplicables(~ u %in% c("N/A", "60")), 3)
    expect_equal(aplicables(~ u > 50), 1)
    # Una celda con texto esta: no es un faltante.
    expect_equal(aplicables(~ !is.na(u)), 5)
    expect_equal(aplicables(~ u != "N/A" & u > 50), 1)
  })
})

test_that("cada parte de la regla decide como lee la columna", {
  sobre_texto <- function(regla) .llamada_sobre_texto(regla[[2L]])
  expect_true(sobre_texto(~ u == "N/A"))
  expect_true(sobre_texto(~ "N/A" != u))
  expect_true(sobre_texto(~ u %in% c("a", "b")))
  expect_true(sobre_texto(~ is.na(u)))
  expect_true(sobre_texto(~ grepl("^9", u)))
  expect_false(sobre_texto(~ u > 50))
  expect_false(sobre_texto(~ u >= w))
  expect_false(sobre_texto(~ u > 50 & s == "a"))
  # Fuera de una corrida contra una base no hay nada que convertir.
  datos <- data.frame(u = c("9", "60", "N/A"), s = c("a", "a", "b"))
  valor <- function(regla) .valor_predicado_aplicabilidad(datos, "u", regla)
  expect_identical(valor(~ u > 50), datos$u > 50)
  previas <- .CONTEXTO_MOTOR$numeros_como_texto
  on.exit(.restaurar_numeros_como_texto_dbi(previas), add = TRUE)
  .CONTEXTO_MOTOR$numeros_como_texto <- "u"
  expect_identical(valor(~ u > 50), c(FALSE, TRUE, NA))
  expect_identical(valor(~ !is.na(u)), c(TRUE, TRUE, TRUE))
  expect_identical(valor(~ u != "N/A" & s == "a"), c(TRUE, TRUE, FALSE))
  # Las dos preguntas en la misma regla.
  expect_identical(valor(~ u != "N/A" & u > 50), c(FALSE, TRUE, FALSE))
  expect_identical(valor(~ is.na(u) | u + 1 > 60), c(FALSE, TRUE, NA))
})

test_that("fuera de la base un texto del usuario se compara como texto", {
  datos <- data.frame(id = 1:7, u = c(.rnt_valores, "18446744073709551615"))
  z <- suppressMessages(perfilar(
    datos, fecha = "2026-01-15", aplicabilidad = list(u = ~ u > 50)
  ))$columnas
  expect_equal(as.numeric(z$n_aplicables[z$columna == "u"]), sum(datos$u > 50))
  expect_null(.CONTEXTO_MOTOR$numeros_como_texto)
})
