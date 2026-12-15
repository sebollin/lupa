# Una columna de numeros escritos como texto se resume igual en la memoria y en
# el motor, tambien con celdas de solo espacios que no son de ASCII. El motor
# decide el tipo y las magnitudes con los valores distintos y sus filas, por
# funciones propias: si alguna cuenta como presente una celda de solo un espacio
# duro y la inferencia de la memoria no, la proporcion de numeros baja del 80 % y
# las cifras que publica una no las publica la otra.
testthat::skip_on_cran()

.tnb_blancos <- list(
  comun = " ", duro = intToUtf8(0xA0L), ideografico = intToUtf8(0x3000L),
  pagina = intToUtf8(0x0CL), mezcla = intToUtf8(c(0x20L, 0xA0L, 0x0BL))
)

.tnb_magnitudes <- c("minimo", "maximo", "media", "mediana", "desvio",
                     "n_ceros", "n_negativos")

.tnb_motores <- list(
  duckdb = function() DBI::dbConnect(duckdb::duckdb(), ":memory:"),
  RSQLite = function() DBI::dbConnect(RSQLite::SQLite(), ":memory:")
)

.tnb_dbi <- function(con, ...) {
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", fecha = "2026-01-15", cadenas_ausencia = "S/D",
    sentinelas_numericos = -999, avisar_costo_distintos = FALSE,
    avisar_costo_moda = FALSE, avisar_costo_mediana = FALSE, ...
  )))$resumen_tabla
}

test_that("la memoria y el motor resumen igual un texto numerico con blancos", {
  skip_if_not_installed("DBI")
  # Un 29 % de blancos: contados como presentes, la columna deja de ser numerica.
  columnas <- unlist(lapply(names(.tnb_blancos), function(nombre) {
    b <- .tnb_blancos[[nombre]]
    stats::setNames(list(
      c(as.character(1:20), rep(b, 8L)),
      c(rep("1.234,50", 10L), rep("2,25", 10L), rep(b, 8L)),
      c(rep("-999", 10L), rep(b, 18L)),
      c("9007199254740993", "1e400", "NaN", as.character(1:18), rep(b, 7L))
    ), paste(c("enteros", "regional", "ausentes", "anchos"), nombre, sep = "_"))
  }), recursive = FALSE)
  d <- as.data.frame(columnas, stringsAsFactors = FALSE)
  memoria <- suppressWarnings(suppressMessages(perfilar(
    d, fecha = "2026-01-15", cadenas_ausencia = "S/D",
    sentinelas_numericos = -999
  )))$columnas
  # La columna sirve de caso: con cualquier blanco se lee como numero.
  expect_true(all(is.finite(memoria$media[grepl("^enteros", memoria$columna)])))
  for (paquete in names(.tnb_motores)) {
    if (!requireNamespace(paquete, quietly = TRUE)) next
    con <- .tnb_motores[[paquete]]()
    DBI::dbWriteTable(con, "t", d)
    for (via in list(
      list(), list(universo = "muestra_motor", muestra_motor = 100L,
                   bloque_muestra = "solo_agregados")
    )) {
      r <- do.call(.tnb_dbi, c(list(con), via))
      motor <- r$columnas[match(memoria$columna, r$columnas$columna), ]
      for (campo in .tnb_magnitudes) {
        expect_equal(as.numeric(motor[[campo]]), as.numeric(memoria[[campo]]),
                     info = paste(paquete, campo, via$universo))
      }
      # Sin valores que resumir, el motivo nombra lo que hay: con cualquier
      # blanco son faltantes disfrazados y no textos ilegibles.
      motivos <- r$sql$motivo[grepl("^ausentes", r$sql$columna) &
                                r$sql$metrica == "media"]
      expect_identical(length(unique(motivos)), 1L, info = paquete)
      expect_match(motivos[[1L]], "blancos", fixed = TRUE, info = paquete)
      expect_no_match(motivos[[1L]], "no se leen", fixed = TRUE, info = paquete)
    }
    if (paquete == "duckdb") DBI::dbDisconnect(con, shutdown = TRUE) else
      DBI::dbDisconnect(con)
  }
})

test_that("la decision de tipo por valores y filas no depende del blanco", {
  # Con mas filas de las que la inferencia lee enteras el tipo sale de los pares.
  for (numeros in c(9000, 7000)) {
    decision <- lapply(.tnb_blancos, function(b) {
      lupa:::.decision_tipo_pares_dbi(
        c(as.character(1:20), "uno", "dos", b, NA),
        c(rep(numeros, 20L), 10000, 10000, 60000, 5000), 1e5, ""
      )
    })
    esperado <- decision$comun
    for (nombre in names(decision)) {
      expect_identical(decision[[nombre]]$tipos, esperado$tipos, info = nombre)
      expect_identical(decision[[nombre]]$detalle$presentes,
                       numeros * 20 + 20000, info = nombre)
    }
  }
  for (nombre in names(.tnb_blancos)) {
    desglose <- lupa:::.desglose_sin_utilizables_texto_dbi(
      c(.tnb_blancos[[nombre]], "S/D", "Inf", "hola", NA),
      cuentas = c(5, 3, 2, 4, 7), cadenas = "S/D"
    )
    expect_equal(desglose, c(n_excl_disfrazados = 8, n_excl_no_finitos = 2,
                             n_excl_ilegibles = 4), info = nombre)
  }
})
