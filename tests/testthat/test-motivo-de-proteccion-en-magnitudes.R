# Una magnitud que falta porque la columna se protegio como dato personal tiene que
# decir eso. En una muestra del motor decia que la consulta no habia traido un valor, y
# un texto con numeros, que el controlador lo entrego como texto.
testthat::skip_on_cran()
skip_if_not_installed("RSQLite")

.mpm_media <- function(columna, ...) {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(
    id = 1:40, numero = (1:40) / 3, texto = c(sprintf("%.1f", (1:38) / 4), "", "x")
  ))
  r <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", fecha = "2026-01-15", proteger_datos_personales = TRUE,
    columnas_personales = columna, cadenas_ausencia = "x", ...
  )))$resumen_tabla
  list(
    cifras = unlist(r$columnas[r$columnas$columna == columna,
                               c("minimo", "maximo", "media", "mediana", "desvio")]),
    sql = r$sql[r$sql$columna == columna & r$sql$metrica %in%
                  c("minimo", "maximo", "media", "mediana", "desvio"), ],
    ceros = r$columnas$n_ceros[r$columnas$columna == columna],
    otra = r$columnas$media[r$columnas$columna == setdiff(c("numero", "texto"), columna)]
  )
}

test_that("lo que tapa la proteccion lo dice, en cada via y en cada tipo", {
  vias <- list(
    tabla = list(), bloques = list(bloque_filas = 9L),
    motor = list(universo = "muestra_motor", muestra_motor = 100)
  )
  for (columna in c("numero", "texto")) for (via in names(vias)) {
    r <- do.call(.mpm_media, c(list(columna), vias[[via]]))
    etiqueta <- paste(columna, via)
    expect_true(all(is.na(r$cifras)), label = etiqueta)
    expect_length(unique(r$sql$metrica), 5L)
    expect_identical(unique(r$sql$estado), "omitido_por_privacidad", label = etiqueta)
    expect_match(r$sql$motivo, "dato personal", fixed = TRUE, label = etiqueta)
    # Cuantos ceros hay no dice ningun valor, y la otra columna no se toca.
    expect_identical(as.numeric(r$ceros), 0, label = etiqueta)
    expect_false(is.na(r$otra), label = etiqueta)
  }
})

test_that("una numerica protegida que guarda textos no habla de lo que guarda", {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t (id INTEGER PRIMARY KEY, v NUMERIC)")
  DBI::dbExecute(con, paste("INSERT INTO t VALUES", paste0(
    "(", 1:60, ", '", c("1,5", "2,5", "S/D"), "')", collapse = ", "
  )))
  for (via in list(
    list(), list(bloque_muestra = "solo_agregados"), list(bloque_filas = 9), list(muestra = 20),
    list(universo = "muestra_motor", muestra_motor = 100),
    list(universo = "muestra_motor", muestra_motor = 100, bloque_muestra = "solo_agregados")
  )) {
    sql <- suppressWarnings(suppressMessages(do.call(perfilar_dbi, c(list(
      con, "t", cadenas_ausencia = "S/D", proteger_datos_personales = TRUE,
      columnas_personales = "v"
    ), via))))$resumen_tabla$sql
    sql <- sql[sql$columna == "v" & sql$metrica %in%
                 c("minimo", "maximo", "media", "mediana", "desvio"), ]
    info <- paste(names(via), collapse = " ")
    expect_identical(unique(sql$estado), "omitido_por_privacidad", info = info)
    expect_match(sql$motivo, "dato personal", fixed = TRUE, info = info)
  }
})
