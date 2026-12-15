# La ausencia declarada sobre celdas que el motor guarda y R o SQL leen de otro
# modo: bytes invalidos, texto dentro de una columna numerica de SQLite, enteros
# que no entran en un doble, datos personales.

perfil_bordes <- function(con, tabla, ...) {
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, tabla, fecha = "2026-01-15", analizar_dependencias = FALSE, ...
  )))
}

vias_bordes <- list(
  omision = list(), parte = list(muestra = 4),
  agregados = list(bloque_muestra = "solo_agregados"),
  bloques = list(bloque_filas = 5),
  muestra_motor = list(
    universo = "muestra_motor", muestra_motor = 1000, bloque_muestra = "con_muestra"
  )
)

test_that("ningun byte de la tabla aborta la corrida con ausencia declarada", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  raros <- paste0("CAST(X'", c("FFFE", "393939FF", "20FF20", "F1"), "' AS TEXT)")
  celdas <- c("'a'", raros, "'999'", "'S/D'", "0", "NULL", "'a'")
  for (tipo in c("TEXT", "INTEGER", "REAL")) {
    DBI::dbExecute(con, "DROP TABLE IF EXISTS t")
    DBI::dbExecute(con, paste0("CREATE TABLE t (v ", tipo, ", y REAL)"))
    for (i in seq_along(celdas)) DBI::dbExecute(con, paste0(
      "INSERT INTO t VALUES (", celdas[[i]], ", ", i, ")"
    ))
    for (declaracion in list(
      list(sentinelas_numericos = 999), list(sentinelas_numericos = 0),
      list(cadenas_ausencia = "s/d", sentinelas_numericos = 999)
    )) {
      for (via in names(vias_bordes)) for (regla in list(
        list(), list(aplicabilidad = list(y = ~ !is.na(v)))
      )) {
        info <- paste(tipo, names(declaracion)[1], declaracion[[1]], via, length(regla))
        p <- tryCatch(do.call(perfil_bordes, c(
          list(con, "t"), declaracion, vias_bordes[[via]], regla
        )), error = function(e) conditionMessage(e))
        expect_s3_class(p, "perfil_dbi")
        if (is.character(p)) fail(paste(info, p))
      }
    }
  }
})

test_that("un texto de una columna numerica de SQLite no es un centinela por su comienzo", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # SQLite lee 'hola' como 0 y '999 kg' como 999.
  celdas <- c("1", "2", "'hola'", "'999 kg'", "'999-A'", "0", "999", "999.0", "NULL")
  guardado <- c("1", "2", "hola", "999 kg", "999-A", "0", "999", "999", NA)
  y <- c(10, 20, 30, 40, 50, 9999, 60, 70, 80)
  for (tipo in c("INTEGER", "REAL", "NUMERIC")) {
    DBI::dbExecute(con, "DROP TABLE IF EXISTS t")
    DBI::dbExecute(con, paste0("CREATE TABLE t (v ", tipo, ", y REAL)"))
    for (i in seq_along(celdas)) DBI::dbExecute(con, paste0(
      "INSERT INTO t VALUES (", celdas[[i]], ", ", y[[i]], ")"
    ))
    for (centinela in c(0, 999)) {
      declaracion <- list(
        sentinelas_numericos = list(v = centinela),
        aplicabilidad = list(y = ~ !is.na(v))
      )
      memoria <- suppressWarnings(do.call(perfilar, c(
        list(data.frame(v = guardado, y = y), fecha = "2026-01-15",
             analizar_dependencias = FALSE), declaracion
      )))$columnas
      for (via in names(vias_bordes)) {
        x <- do.call(perfil_bordes, c(
          list(con, "t"), declaracion, vias_bordes[[via]]
        ))$resumen_tabla$columnas
        # Sin muestra no hay con que comprobar la regla: no se publica.
        if (identical(via, "agregados") && is.na(x$media[2])) next
        for (campo in c("n_aplicables", "media", "maximo")) {
          expect_equal(as.numeric(x[[campo]][2]), as.numeric(memoria[[campo]][2]),
                       info = paste(tipo, centinela, via, campo))
        }
      }
    }
  }
})
