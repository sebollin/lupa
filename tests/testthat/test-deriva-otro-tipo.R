# Una columna que cambia de familia de tipo tiene su fila de tipo. Su rango y los
# hallazgos que solo encuentra uno de los dos tipos no cambiaron en los datos.

.perfil_otro_tipo <- function(datos, ...) {
  suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.Date("2026-01-15"), analizar_dependencias = FALSE, ...
  )))
}

.comparar_otro_tipo <- function(a, b) {
  as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
}

.tabla_otro_tipo <- function() {
  set.seed(3L)
  x <- as.Date("2025-06-01") + sample.int(200L, 120L, TRUE)
  x[1:4] <- as.Date("2031-05-01")
  data.frame(
    id = seq_len(120L), dia = x, activo = sample(c(TRUE, FALSE), 120L, TRUE),
    creado = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * seq_len(120L)
  )
}

.guardada_como_numeros <- function(datos) {
  for (nombre in c("dia", "activo", "creado")) datos[[nombre]] <- as.numeric(datos[[nombre]])
  datos
}

test_that("dias y fechas no son otro rango ni otros hallazgos", {
  skip_on_cran()
  datos <- .tabla_otro_tipo()
  a <- .perfil_otro_tipo(datos)
  b <- .perfil_otro_tipo(.guardada_como_numeros(datos))
  expect_true("fecha_futura" %in% a$hallazgos$tipo_hallazgo)
  for (par in list(list(a, b), list(b, a))) {
    r <- .comparar_otro_tipo(par[[1L]], par[[2L]])
    tipo <- r[r$aspecto == "tipo_declarado", , drop = FALSE]
    expect_setequal(tipo$columna, c("dia", "activo", "creado"))
    expect_true(all(tipo$cambio == "modificado" & tipo$severidad == "error"))
    rango <- r[r$aspecto == "rango", , drop = FALSE]
    expect_setequal(rango$columna, c("dia", "activo", "creado"))
    expect_true(all(rango$cambio == "no_comparable"))
    expect_true(all(!rango$significativo))
    hallazgos <- r[r$aspecto == "hallazgo", , drop = FALSE]
    expect_true("fecha_futura" %in% c(hallazgos$valor_anterior, hallazgos$valor_actual))
    expect_true(all(hallazgos$cambio == "no_comparable"))
    expect_true(all(grepl("tipo declarado de la columna (de `", hallazgos$descripcion,
                          fixed = TRUE)))
  }
})

test_that("lo que cambio en los datos se afirma aunque cambie el tipo", {
  skip_on_cran()
  datos <- .tabla_otro_tipo()
  otra <- .guardada_como_numeros(datos)
  otra$dia[sample.int(120L, 40L)] <- NA
  r <- .comparar_otro_tipo(.perfil_otro_tipo(datos), .perfil_otro_tipo(otra))
  expect_identical(
    r$cambio[r$aspecto == "hallazgo" & r$valor_actual %in% "faltantes"], "aparecido"
  )
  expect_identical(r$cambio[r$aspecto == "faltantes" & r$columna == "dia"], "modificado")
  # Entre numeros, o con las fechas como texto, el rango es del mismo tipo.
  entero <- data.frame(x = 1:50)
  doble <- data.frame(x = c(1:49, 900) + 0.5)
  r <- .comparar_otro_tipo(.perfil_otro_tipo(entero), .perfil_otro_tipo(doble))
  expect_identical(r$cambio[r$aspecto == "rango"], "modificado")
  fechas <- data.frame(x = as.Date("2024-01-01") + 0:49)
  texto <- data.frame(x = format(as.Date("2024-01-01") + c(0:48, 900)),
                      stringsAsFactors = FALSE)
  r <- .comparar_otro_tipo(.perfil_otro_tipo(fechas), .perfil_otro_tipo(texto))
  expect_identical(r$cambio[r$aspecto == "rango"], "modificado")
})

test_that("una columna que llego vacia no cambia de tipo al traer datos", {
  skip_on_cran()
  vacia <- data.frame(id = 1:60, x = NA)
  set.seed(2L)
  dias <- as.Date("2025-06-01") + sample.int(100L, 60L, TRUE)
  dias[1:3] <- as.Date("2031-05-01")
  llena <- data.frame(id = 1:60, x = dias)
  r <- .comparar_otro_tipo(.perfil_otro_tipo(vacia), .perfil_otro_tipo(llena))
  expect_identical(r$cambio[r$aspecto == "rango" & r$columna == "x"], "modificado")
  expect_identical(
    r$cambio[r$aspecto == "hallazgo" & r$valor_actual %in% "fecha_futura"], "aparecido"
  )
})

test_that("la misma tabla en SQLite y en memoria no afirma nada de los datos", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  datos <- .tabla_otro_tipo()
  DBI::dbWriteTable(con, "t", datos)
  base <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", fecha = as.Date("2026-01-15"), analizar_dependencias = FALSE
  )))
  memoria <- .perfil_otro_tipo(datos)
  for (par in list(list(base, memoria), list(memoria, base))) {
    r <- .comparar_otro_tipo(par[[1L]], par[[2L]])
    r <- r[!grepl("^configuracion", r$aspecto), , drop = FALSE]
    afirmadas <- r$aspecto[!r$cambio %in% "no_comparable"]
    expect_true(all(afirmadas %in% c("tipo_declarado", "tipo_inferido", "unidad")))
  }
})
