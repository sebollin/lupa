# SQLite deja guardar un BLOB en una columna numerica. El resumen que calcula el
# motor lo tomaba por un numero: de 1 a 5 y tres BLOB publicaba un maximo de 255 -el
# primer byte-, una media de 1,875 y una mediana de 4,5, `calculado`. Con
# `bloque_muestra = "solo_agregados"` nada lo contradecia. La memoria, que lee la
# columna como BLOB, no da ninguna magnitud.
testthat::skip_on_cran()

.bcn_magnitudes <- c("minimo", "maximo", "media", "mediana", "desvio", "n_ceros",
                     "n_negativos")

.bcn_con <- function(tipo, celdas) {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  DBI::dbExecute(con, paste0("CREATE TABLE t (id INTEGER PRIMARY KEY, y ", tipo, ")"))
  DBI::dbExecute(con, paste0("INSERT INTO t VALUES ", paste0(
    "(", seq_along(celdas), ", ", celdas, ")", collapse = ", "
  )))
  con
}
.bcn_callar <- function(expr) suppressWarnings(suppressMessages(expr))

.bcn_vias <- list(
  list(), list(bloque_muestra = "solo_agregados"), list(bloque_filas = 3L),
  list(universo = "muestra_motor", muestra_motor = 100),
  list(sentinelas_numericos = list(y = 5)), list(politica_costo = "por_cardinalidad")
)

test_that("una columna numerica con algun BLOB no publica magnitudes, y dice por que", {
  casos <- list(
    c(1:5, "x'FFFF'", "x'FFFE'", "x'FFFD'"), c(1:5, "x'3939'"), c("x'01'", "x'02'"),
    c(1:4, "'abc'", "x'FF'"), c("NULL", 1:3, "x''")
  )
  for (tipo in c("NUMERIC", "INTEGER", "REAL", "DECIMAL(10,2)")) for (celdas in casos) {
    con <- .bcn_con(tipo, celdas)
    for (via in .bcn_vias) {
      r <- .bcn_callar(do.call(perfilar_dbi, c(list(con, "t", fecha = "2026-01-15"), via)))
      info <- paste(tipo, paste(celdas, collapse = " "), paste(names(via), collapse = " "))
      fila <- r$resumen_tabla$columnas
      fila <- fila[fila$columna == "y", ]
      expect_true(all(is.na(unlist(fila[.bcn_magnitudes]))), info = info)
      expect_equal(as.numeric(fila$n_validos), sum(celdas != "NULL"), info = info)
      sql <- r$resumen_tabla$sql
      sql <- sql[sql$columna %in% "y" & sql$metrica %in% .bcn_magnitudes, ]
      expect_false(any(sql$estado %in% c("calculado", "estimado", "observado_muestra")),
                   info = info)
      expect_true(all(nzchar(sql$motivo[sql$estado == "no_disponible"])), info = info)
      if (!length(via)) expect_match(sql$motivo[sql$metrica == "maximo"], "BLOB", info = info)
      # La otra columna no se toca.
      id <- r$resumen_tabla$columnas
      expect_equal(id$maximo[id$columna == "id"], length(celdas), info = info)
      expect_false("divergencia" %in% r$resumen_tabla$cobertura$estado, info = info)
    }
    DBI::dbDisconnect(con)
  }
})

test_that("sin BLOB, o en una columna sin tipo numerico, no cambia nada", {
  con <- .bcn_con("NUMERIC", c(1:5, "NULL"))
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  fila <- .bcn_callar(perfilar_dbi(con, "t", fecha = "2026-01-15"))$resumen_tabla$columnas
  expect_equal(unlist(fila[fila$columna == "y", c("minimo", "maximo", "media", "mediana")],
                      use.names = FALSE), c(1, 5, 3, 3))
  almacen <- data.frame(columna = c("a", "b", "c", "d"),
                        afinidad = c("numerica", "texto", "real", "entera"),
                        mascara = c(9L, 8L, NA, 3L))
  expect_identical(.numericas_con_blob_sqlite_dbi(almacen), "a")
  expect_identical(.numericas_con_blob_sqlite_dbi(NULL), character())
})

test_that("`medir_dbi()` no compara un BLOB con un numero", {
  nucleo <- metricas_nucleo()
  reglas <- modelo(
    instanciar(especializar(nucleo$NoNulo, "NN"), "t", "y"),
    instanciar(especializar(nucleo$ValoresPosiblesPorComprension, "Rango",
                            minimo = 0, maximo = 10), "t", "y")
  )
  for (celdas in list(c("x'01'", "x'02'"), c(1:3, "x'02'"))) {
    con <- .bcn_con("NUMERIC", celdas)
    for (via in c("no_medible", "bloques")) {
      r <- .bcn_callar(medir_dbi(reglas, con, fecha = "2026-01-15", estrategia_no_sql = via))
      expect_identical(r$metrica_especifica, "NN", info = via)
      expect_equal(r$numerador, length(celdas), info = via)
      cobertura <- attr(r, "cobertura_metricas")
      expect_match(cobertura$motivo, "pero guarda BLOB", fixed = TRUE, info = via)
      expect_false(any(grepl("guarda texto", cobertura$motivo, fixed = TRUE)), info = via)
    }
    DBI::dbDisconnect(con)
  }
})
