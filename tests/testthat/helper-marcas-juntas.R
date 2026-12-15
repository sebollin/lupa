# La tabla y las vias con que se compara la lectura de las marcas juntas, en una
# sola columna, contra la de una auxiliar por columna.
.mju_crear <- function(con, tabla) {
  DBI::dbExecute(con, paste0(
    "CREATE TABLE ", tabla, " (id integer NOT NULL PRIMARY KEY, f date, g date, ",
    "t timestamp, z timestamptz, solo_normal timestamp, vacia date, ",
    "nombre varchar(20), monto numeric(10,2))"
  ))
  fechas <- c("'infinity'", "'infinity'", "'-infinity'", "'2024-02-29'", "NULL",
              "'0044-03-15 BC'", "'12024-05-06'", "'2024-02-29'")
  instantes <- c("'2024-01-02 10:20:30.123456'", "'infinity'", "'infinity'",
                 "'-infinity'", "NULL", "'0044-03-15 10:00:00 BC'",
                 "'12024-05-06 07:08:09.123457'", "'1500-01-01 00:00:00.5'")
  zonas <- c("'2024-01-02 10:20:30-03'", "'infinity'", "'-infinity'",
             "'-infinity'", "NULL", "'2024-01-02 10:20:30-03'",
             "'12024-05-06 07:08:09+05:30'", "'1800-01-01 00:00:00+00'")
  i <- rep_len(1:8, 24L)
  # Cada columna con su propio desfase: las filas marcadas no coinciden.
  DBI::dbExecute(con, paste0("INSERT INTO ", tabla, " VALUES ", paste0(
    "(", seq_along(i), ", ", fechas[i], ", ", fechas[rep_len(c(3:8, 1:2), 24L)],
    ", ", instantes[rep_len(c(2:8, 1L), 24L)], ", ", zonas[rep_len(c(5:8, 1:4), 24L)],
    ", '2024-0", rep_len(1:6, 24L), "-01 12:00:00', NULL, '",
    rep_len(c("ana", "beto", "S/D"), 24L), "', ", rep_len(c("9", "10", "9.5"), 24L), ")",
    collapse = ", "
  )))
}

.mju_vias <- function() {
  muestra <- list(universo = "muestra_motor", muestra_motor = 1000)
  list(
    omision = list(),
    muestra_con_clave = list(muestra = 10L, clave = "id"),
    sin_valores = list(incluir_valores = FALSE),
    solo_moda = list(metricas = "moda"),
    fechas = list(resumen_fechas = TRUE, periodos = c(inicio = "f", fin = "g")),
    fechas_bloques = list(resumen_fechas = TRUE, estrategia_no_sql = "bloques",
                          centinelas_fecha = "2024-02-29"),
    bloques = list(bloque_filas = 5L),
    spool = muestra,
    spool_con_muestra = c(muestra, list(bloque_muestra = "con_muestra")),
    spool_agregados = c(muestra, list(bloque_muestra = "solo_agregados")),
    tope_celdas = list(max_celdas_muestra = 90),
    tope_bytes = list(max_bytes_muestra = 8000),
    spool_sin_valores = c(muestra, list(incluir_valores = FALSE))
  )
}

# Lo publicado, sin tiempos, identificadores de la corrida ni el texto de las
# sentencias, que es lo unico que tiene que cambiar. Los bytes de la muestra
# guardada en disco cuentan ese texto, que va en su encabezado: se comparan
# aparte (`.mju_bytes()`).
.mju_podar <- function(x) {
  fuera <- paste0(
    "sql|duracion|cpu|_ms$|segundos$|momento|tiempo|fecha_hora|consulta_id|",
    "id_consulta|rss|^consulta$|proyeccion|consultas_texto|checksum|ruta|path|",
    "muestra_id|snapshot|instrument|fuente_id|corrida_id|evento_id|ms_por_fila|",
    "^fuente$|bytes|id_medi|^derrame$|lectura_proceso"
  )
  if (is.environment(x) || is.function(x)) return(NULL)
  atributos <- attributes(x)
  atributos <- atributos[!grepl(fuera, names(atributos) %||% character())]
  atributos <- atributos[setdiff(names(atributos), c("names", "row.names", "class"))]
  if (is.list(x)) {
    nombres <- names(x)
    x <- unclass(x)
    if (!is.null(nombres)) x <- x[!grepl(fuera, nombres)]
    return(list(valor = lapply(x, .mju_podar), atributos = lapply(atributos, .mju_podar)))
  }
  list(valor = as.character(x), clase = class(x))
}

# Una corrida con el tope de la lista en `tope`, o con el del motor. La muestra
# del motor se sortea: la semilla de la sesion la repite.
.mju_con_tope <- function(con, tope, corrida) {
  if (!is.null(tope)) testthat::local_mocked_bindings(
    .tope_lista_select_dbi = function(conexion) tope, .package = "lupa"
  )
  DBI::dbGetQuery(con, "SELECT setseed(0.42)")
  .mlo_callar(corrida())
}

# Los textos de una salida que leen con las marcas en una sola columna.
.mju_juntas <- function(x) {
  sum(grepl("__lupa_marcas_", unlist(x), fixed = TRUE, useBytes = TRUE))
}
