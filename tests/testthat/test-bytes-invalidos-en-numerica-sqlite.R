# SQLite guarda un texto en una columna numerica, y ese texto puede traer bytes
# invalidos. `as.numeric()` y `trimws()` no dan `NA` con ellos: abortan, y
# `perfilar_dbi()` se quedaba sin la tabla entera.
testthat::skip_on_cran()

.bin_probar <- function(tipo, celda, orden = 1:4) {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, paste0("CREATE TABLE t (id INTEGER, x ", tipo, ")"))
  filas <- c("(1, 10)", "(2, 20)", "(3, 30)", paste0("(4, ", celda, ")"))
  DBI::dbExecute(con, paste(
    "INSERT INTO t VALUES", paste(filas[orden], collapse = ", ")
  ))
  vias <- list(
    omision = list(), bloques = list(bloque_filas = 2L),
    muestra = list(universo = "muestra_motor", muestra_motor = 100),
    agregados = list(bloque_muestra = "solo_agregados")
  )
  lapply(vias, function(via) suppressWarnings(suppressMessages(do.call(
    perfilar_dbi, c(list(con, "t", fecha = "2026-01-15"), via)
  ))))
}

test_that("un texto con bytes invalidos en una columna numerica no aborta", {
  for (tipo in c("NUMERIC", "INTEGER", "REAL")) {
    for (celda in c("CAST(X'31FF' AS TEXT)", "CAST(X'FF' AS TEXT)")) {
      for (orden in list(1:4, 4:1)) {
        r <- .bin_probar(tipo, celda, orden)
        for (via in names(r)) {
          z <- r[[via]]$resumen_tabla$columnas
          info <- paste(tipo, celda, via)
          expect_equal(as.numeric(z$n_validos), c(4, 4), info = info)
          expect_equal(as.numeric(z$media[[1L]]), 2.5, info = info)
          if (via != "agregados") {
            expect_true(is.data.frame(r[[via]]$perfil_muestra$columnas), info = info)
          }
        }
        # La celda no se lee como texto ni como numero, y las otras tres son
        # numeros: las cifras son las de `perfilar()`.
        z <- r$omision
        expect_identical(
          as.numeric(z$resumen_tabla$columnas$maximo[[2L]]),
          as.numeric(z$perfil_muestra$columnas$maximo[[2L]])
        )
        expect_equal(as.numeric(z$resumen_tabla$columnas$maximo[[2L]]), 30)
        # Sin leer valores el motor la cuenta en los extremos: no son de numeros.
        z <- r$agregados$resumen_tabla
        expect_identical(as.numeric(z$columnas$maximo[[2L]]), NA_real_)
        motivos <- z$sql$motivo[z$sql$columna == "x"]
        # El motivo lo cita por sus bytes y se puede imprimir.
        expect_true(all(validUTF8(motivos)))
        expect_true(any(grepl("\\xff", motivos, fixed = TRUE)))
      }
    }
  }
})

test_that("un motivo cita igual que antes un texto valido", {
  r <- .bin_probar("NUMERIC", "'diez'")$omision$resumen_tabla$sql
  expect_true(any(grepl("(\"diez\")", r$motivo, fixed = TRUE)))
})

test_that("leer un numero de un texto con bytes invalidos da NA", {
  malo <- rawToChar(as.raw(c(0x31, 0xFF)))
  expect_identical(.escalar_finito_dbi(malo), NA_real_)
  expect_identical(.escalar_finito_dbi("12.5"), 12.5)
  expect_identical(.escalar_finito_dbi("diez"), NA_real_)
  expect_identical(.numero_dbi(malo), NA_real_)
  expect_identical(.numero_dbi("12"), 12)
  expect_identical(.moda_numero_escrito_dbi(c("10", "10", malo))$moda, "10")
  expect_identical(.moda_numero_escrito_dbi(c("10", "10", NA))$moda, "10")
})
