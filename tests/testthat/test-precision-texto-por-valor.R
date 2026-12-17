# La guarda de precision de un numero guardado como texto mira el numero y no como
# esta escrito. `9007199254740993.0` es el mismo entero que `9007199254740993`: con
# el `.0` se publicaba `9007199254740992`, que no es ninguna celda, como
# `calculados`; sin el, quedaba `omitidos_precision`.
testthat::skip_on_cran()

.ptv_resumen <- function(x, ...) {
  suppressWarnings(suppressMessages(
    perfilar(data.frame(x = x), fecha = "2026-01-15", ...)
  ))$columnas
}

.ptv_magnitudes <- c("minimo", "maximo", "media", "mediana", "desvio")

.ptv_enteros <- c("1", "2", "9007199254740993", "-3", "12345678901234567", "0")

test_that("un entero ancho da lo mismo con cualquier escritura", {
  campos <- c("minimo_exacto", "maximo_exacto", "n_ceros", "n_negativos",
              "estado_resumen_cuantitativo", "mediana", .ptv_magnitudes)
  directo <- .ptv_resumen(.ptv_enteros)
  expect_identical(directo$estado_resumen_cuantitativo, "omitidos_precision")
  expect_identical(directo$maximo_exacto, "12345678901234567")
  miles <- c("1.000", "2.000", "9.007.199.254.740.993", "-3.000",
             "12.345.678.901.234.567", "0")
  for (x in list(paste0(.ptv_enteros, ".0"), paste0(.ptv_enteros, ".000"),
                 paste0(.ptv_enteros, ",00"),
                 ifelse(.ptv_enteros == "2", "2.0", .ptv_enteros))) {
    expect_identical(.ptv_resumen(x)[campos], directo[campos], info = x[[3L]])
  }
  con_miles <- .ptv_resumen(paste0(miles, ",00"))
  expect_identical(con_miles$estado_resumen_cuantitativo, "omitidos_precision")
  expect_identical(con_miles$maximo_exacto, "12345678901234567")
  expect_identical(con_miles$minimo_exacto, "-3000")
})

test_that("un decimal que pasa de 2^53 tampoco se publica redondeado", {
  z <- .ptv_resumen(c("1.5", "2.5", "9007199254740993.5", "-3.5", "0.0"))
  expect_identical(z$estado_resumen_cuantitativo, "omitidos_precision")
  expect_true(all(is.na(unlist(z[c("minimo", "maximo", "media", "desvio")]))))
  expect_identical(z$maximo_exacto, NA_character_)
  expect_equal(z$n_ceros, 1)
  expect_equal(z$n_negativos, 1)
  # La central cabe en un doble, y se publica.
  expect_equal(z$mediana, 1.5)
})

test_that("el limite es el numero y no su parte entera", {
  # `...991.5` se lee 2^53: se publicaba 9007199254740992, que no es ninguna celda.
  for (celda in c("9007199254740991.5", "9007199254740991,9", "-9007199254740991.5")) {
    z <- .ptv_resumen(if (grepl(",", celda, fixed = TRUE)) c("1,5", "2,5", celda, "4,5") else
      c("1.5", "2.5", celda, "4.5"))
    expect_identical(z$estado_resumen_cuantitativo, "omitidos_precision", info = celda)
    expect_true(all(is.na(unlist(z[c("minimo", "maximo", "media", "desvio")]))),
                info = celda)
  }
  # La que se lee por debajo de 2^53 es un decimal como los demas.
  # Sin `long double` -macOS en ARM- R la lee 2^53, y no se publica.
  z <- .ptv_resumen(c("1.5", "2.5", "9007199254740991.25", "4.5"))
  if (as.numeric("9007199254740991.25") < 2^53) {
    expect_identical(z$estado_resumen_cuantitativo, "calculados")
    expect_equal(z$maximo, 9007199254740991)
  } else {
    expect_identical(z$estado_resumen_cuantitativo, "omitidos_precision")
  }
  # El limite justo, con la parte decimal en cero, se sigue leyendo exacto.
  z <- .ptv_resumen(c("1.5", "2.5", "9007199254740991.00", "-9007199254740991.0"))
  expect_identical(z$estado_resumen_cuantitativo, "calculados")
  expect_equal(z$maximo, 9007199254740991)
  expect_equal(z$minimo, -9007199254740991)
})

test_that("lo que un doble representa se sigue calculando", {
  z <- .ptv_resumen(c("1.0", "2.0", "9007199254740991.0", "-3.0"))
  expect_identical(z$estado_resumen_cuantitativo, "calculados")
  expect_equal(z$maximo, 9007199254740991)
  z <- .ptv_resumen(c("1.25", "2.5", "123456789012.75"))
  expect_identical(z$estado_resumen_cuantitativo, "calculados")
  expect_equal(z$maximo, 123456789012.75)
  # La notacion cientifica no dice todas sus cifras.
  z <- .ptv_resumen(c("1", "2", "9.007199254740993e15", "-3"))
  expect_identical(z$estado_resumen_cuantitativo, "calculados")
})

test_that("un centinela declarado sale antes, se escriba como se escriba", {
  # Declarado el ancho, lo que queda entra en un doble.
  z <- .ptv_resumen(c("1.0", "2.0", "3.0", "9007199254740992.0"),
                    sentinelas_numericos = list(x = 9007199254740992))
  expect_equal(z$maximo, 3)
  expect_equal(z$n_valores_excluidos_resumen, 1)
  # Declarado otro, el ancho sigue en la columna.
  z <- .ptv_resumen(c("1.0", "9007199254740993.0", "-999.0"),
                    sentinelas_numericos = list(x = -999))
  expect_identical(z$estado_resumen_cuantitativo, "omitidos_precision")
  expect_identical(z$minimo_exacto, "1")
  expect_equal(z$n_valores_excluidos_resumen, 1)
})

test_that("la base da el mismo estado que la memoria", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(.duckdb_prueba(), dbdir = ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  x <- c("1.0", "2.0", "9007199254740993.0", "12345678901234567.0", "s/d")
  DBI::dbWriteTable(con, "t", data.frame(id = 1:5, x = x))
  for (via in list(list(), list(universo = "muestra_motor", muestra_motor = 100))) {
    r <- suppressWarnings(suppressMessages(do.call(perfilar_dbi, c(
      list(con, "t", fecha = "2026-01-15", cadenas_ausencia = "s/d"), via
    ))))
    z <- r$resumen_tabla$columnas
    expect_true(all(is.na(unlist(z[z$columna == "x", .ptv_magnitudes]))),
                info = names(via)[1L])
    sql <- r$resumen_tabla$sql
    expect_false(any(sql$estado[sql$columna == "x" & sql$metrica %in% .ptv_magnitudes] %in%
                       c("calculado", "estimado")), info = names(via)[1L])
  }
})
