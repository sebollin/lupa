# PostgreSQL acepta 1664 expresiones en una lista SELECT. Una tabla tiene como
# maximo 1600 columnas y entra siempre; con una auxiliar por columna de fecha, 833
# `date` pedian 1666 y la lectura entera se perdia, y con la escritura de los
# instantes para la moda alcanzaban 555 `timestamp`. Si la lista no entra, las
# auxiliares van juntas en una sola columna y se separan al leer.
testthat::skip_on_cran()

.mju_lista <- function(expresiones, marcadas, escritas = character(), tope = 5) {
  corrida <- new.env()
  testthat::local_mocked_bindings(
    .tope_lista_select_dbi = function(conexion) tope,
    .citar_identificador_dbi = function(conexion, nombre, ...) paste0("\"", nombre, "\""),
    .corrida_dbi = function(conexion) corrida, .package = "lupa"
  )
  lista <- .lista_select_dbi("con", expresiones, marcadas, escritas)
  list(lista = lista, separar = function(datos) {
    testthat::local_mocked_bindings(
      .corrida_dbi = function(conexion) corrida, .package = "lupa"
    )
    .separar_marcas_juntas_dbi("con", datos)
  }, corrida = corrida)
}

.mju_marcadas <- data.frame(
  columna = c("f", "t"), motor = "postgresql", clase = "fecha",
  solo_dia = c(TRUE, FALSE), sin_zona = TRUE, comparar = FALSE,
  auxiliar = c("aux_1", "aux_2"), stringsAsFactors = FALSE
)

.mju_expresiones <- function() {
  x <- c("\"id\"", "\"f\"", "\"t\"")
  for (k in 1:2) {
    x[[k + 1L]] <- paste0(x[[k + 1L]], ", ", .expresion_fecha_marcada_dbi(
      "postgresql", x[[k + 1L]], k == 1L
    ), " AS \"aux_", k, "\"")
  }
  c(x, "CASE WHEN \"t\" < '1698-01-01' THEN CAST(\"t\" AS text) END AS \"escrito\"")
}

test_that("una lista que entra en el tope se escribe como vino", {
  x <- .mju_expresiones()
  # Seis: tres columnas, dos marcas y un instante escrito.
  for (tope in c(6, 1664, Inf)) {
    r <- .mju_lista(x, .mju_marcadas, "escrito", tope = tope)
    expect_identical(r$lista, x, info = tope)
    expect_null(r$corrida$marcas_juntas, info = tope)
  }
  expect_length(.mju_lista(x, .mju_marcadas, "escrito", tope = 5)$lista, 4L)
})

test_that("las auxiliares que no entran van en una sola columna y vuelven a su lugar", {
  r <- .mju_lista(.mju_expresiones(), .mju_marcadas, "escrito")
  expect_identical(r$lista[1:3], c("\"id\"", "\"f\"", "\"t\""))
  junta <- r$lista[[4L]]
  expect_match(junta, "^NULLIF\\(array_to_string\\(ARRAY\\['2m' \\|\\| encode")
  expect_match(junta, "'3m' || encode", fixed = TRUE)
  expect_match(junta, "'1t' || encode", fixed = TRUE)
  # Ni el nombre de la columna viaja en el valor, ni se anida un `||` por columna.
  expect_no_match(junta, "|| '", fixed = TRUE)
  nombre <- sub("^.* AS \"(__lupa_marcas_[0-9a-f]{8})\"$", "\\1", junta)
  hexa <- function(x) paste(format(writeBin(x, raw(), endian = "big")), collapse = "")
  escrito <- "1500-01-01 00:00:00.5"
  datos <- data.frame(id = 1:3, f = as.Date(c("2024-01-01", NA, NA)),
                      t = .POSIXct(c(0, 1, 2), tz = "UTC"))
  datos[[nombre]] <- c(NA, paste0("2m", hexa(Inf)), paste(
    paste0("2m", hexa(-Inf)), paste0("3m", hexa(1.25)),
    paste0("1t", paste(format(charToRaw(escrito)), collapse = "")), sep = ","
  ))
  s <- r$separar(datos)
  expect_identical(names(s), c("id", "f", "aux_1", "t", "aux_2", "escrito"))
  expect_identical(s$aux_1, c(NA, Inf, -Inf))
  expect_identical(s$aux_2, c(NA, NA, 1.25))
  expect_identical(s$escrito, c(NA, NA, escrito))
  expect_identical(s$t, datos$t)
  # Sin ninguna marca, y sin filas: las de texto estan igual.
  datos[[nombre]] <- NA_character_
  expect_identical(r$separar(datos)$escrito, rep(NA_character_, 3L))
  vacia <- r$separar(datos[0L, ])
  expect_identical(names(vacia), c("id", "f", "t", "escrito"))
  expect_identical(nrow(vacia), 0L)
  # Una columna de la tabla que se llame parecido no es una marca.
  ajena <- data.frame(id = 1L, `__lupa_marcas_00000000` = "2m", check.names = FALSE)
  expect_identical(r$separar(ajena), ajena)
})

.mju_probar <- function(motor) {
  .mlo_con_tablas(motor, c("lupa_mju", "lupa_mju2"), function(con) {
    .mju_crear(con, "lupa_mju")
    .mju_crear(con, "lupa_mju2")
    vias <- .mju_vias()
    for (via in names(vias)) {
      corrida <- function() do.call(perfilar_dbi, c(
        list(con, "lupa_mju", fecha = as.POSIXct("2026-01-15", tz = "UTC")), vias[[via]]
      ))
      ancha <- .mju_con_tope(con, NULL, corrida)
      junta <- .mju_con_tope(con, 3L, corrida)
      info <- paste(motor, via)
      expect_identical(.mju_juntas(ancha), 0L, info = info)
      # `solo_agregados` no lee filas.
      if (via != "spool_agregados") expect_gt(.mju_juntas(junta), 0)
      expect_identical(.mju_podar(junta), .mju_podar(ancha), info = info)
    }
    # El encabezado de la muestra guardada lleva la sentencia, y sus bytes cuentan
    # para el tope: con el mismo lugar para las filas, entran las mismas.
    guardada <- function(tope, bytes) {
      meta <- .mju_con_tope(con, tope, function() perfilar_dbi(
        con, "lupa_mju", fecha = "2026-01-15", universo = "muestra_motor",
        muestra_motor = 1000, max_bytes_muestra = bytes
      ))$resumen_tabla$meta
      sentencias <- grep("^SELECT .*lupa_mju", unlist(meta$muestreo), value = TRUE)
      list(filas = meta$materializacion$n_filas,
           sentencia = max(nchar(sentencias, type = "bytes")))
    }
    sobra <- guardada(3L, 1e6)$sentencia - guardada(NULL, 1e6)$sentencia
    for (bytes in c(10300, 11700)) {
      filas <- guardada(NULL, bytes)$filas
      expect_true(filas > 0 && filas < 24, label = paste(motor, bytes))
      expect_equal(guardada(3L, bytes + sobra)$filas, filas, info = paste(motor, bytes))
    }
    relaciones <- function() relaciones_coleccion(
      coleccion(con, data.frame(esquema = NA, tabla = c("lupa_mju", "lupa_mju2"),
                                tipo = "tabla")),
      pares = data.frame(tabla_1 = "lupa_mju", tabla_2 = "lupa_mju2"),
      umbral_cobertura = 0, podar = TRUE
    )
    ancha <- .mju_con_tope(con, NULL, relaciones)
    expect_gt(nrow(ancha$relaciones), 0)
    expect_identical(.mju_podar(.mju_con_tope(con, 3L, relaciones)), .mju_podar(ancha))
    nucleo <- metricas_nucleo()
    m <- modelo(
      instanciar(especializar(nucleo$NoNulo, "presente"), "lupa_mju", "f"),
      instanciar(especializar(nucleo$ReglaIntegridadIntraEntidad, "orden",
                              regla = ~ t <= z), "lupa_mju", c("t", "z"))
    )
    for (estrategia in c("no_medible", "bloques")) {
      medir_con <- function() medir_dbi(
        m, con, estrategia_no_sql = estrategia, fecha = as.Date("2026-01-15")
      )
      ancha <- .mju_con_tope(con, NULL, medir_con)
      expect_identical(.mju_podar(.mju_con_tope(con, 2L, medir_con)),
                       .mju_podar(ancha), info = paste(motor, estrategia))
    }
  })
}

test_that("con las marcas juntas se publica lo mismo, en PostgreSQL", {
  .mju_probar("pg")
})

test_that("con las marcas juntas se publica lo mismo, en PostgreSQL 9.3", {
  .mju_probar("pg93")
})

# Una tabla de `columnas` columnas de `tipo`, con un infinito en dos de sus tres
# filas en la primera y en la ultima, perfilada por cada via.
.mju_anchas <- function(motor, columnas, tipo, vias, mirar) {
  .mlo_con_tablas(motor, "lupa_mju", function(con) {
    nombres <- paste0("c", seq_len(columnas))
    DBI::dbExecute(con, paste0(
      "CREATE TABLE lupa_mju (", paste(nombres, tipo, collapse = ", "), ")"
    ))
    for (valor in c("infinity", "infinity", "2024-01-01")) {
      DBI::dbExecute(con, paste0(
        "INSERT INTO lupa_mju (c1, c2, c", columnas, ") VALUES ('", valor,
        "', '2024-01-01', '", valor, "')"
      ))
    }
    for (via in vias) {
      perfil <- .mlo_callar(do.call(perfilar_dbi, c(
        list(con, "lupa_mju", fecha = "2026-01-15"), via
      )))
      mirar(perfil, paste(motor, columnas, tipo, paste(names(via), collapse = " ")))
    }
  })
}

.mju_muestra_entera <- function(perfil, info) {
  cobertura <- perfil$resumen_tabla$cobertura
  expect_false(any(cobertura$bloque == "perfil_muestra" &
                     cobertura$estado == "no_disponible"), info = info)
  muestra <- perfil$perfil_muestra$columnas
  expect_identical(nrow(muestra), 833L, info = info)
  expect_identical(muestra$moda[c(1L, 833L)], c("Inf", "Inf"), info = info)
}

test_that("una tabla de 833 fechas no pierde la muestra, en PostgreSQL", {
  .mju_anchas("pg", 833L, "date", list(
    list(metricas = "validos"), list(metricas = "validos", bloque_filas = 2L)
  ), .mju_muestra_entera)
})

test_that("una tabla de 833 fechas no pierde la muestra, en PostgreSQL 9.3", {
  .mju_anchas("pg93", 833L, "date", list(list(metricas = "validos")),
              .mju_muestra_entera)
})

test_that("una tabla de 600 instantes no pierde el resumen de la muestra del motor", {
  # Tres expresiones por columna, tambien sin pedir la moda: se perdian las
  # cifras del resumen, no solo la muestra.
  .mju_anchas("pg", 600L, "timestamp", list(
    list(metricas = "validos", universo = "muestra_motor", muestra_motor = 1000),
    list(metricas = "moda", universo = "muestra_motor", muestra_motor = 1000)
  ), function(perfil, info) {
    z <- perfil$resumen_tabla$columnas
    expect_identical(nrow(z), 600L, info = info)
    expect_equal(as.numeric(z$n_validos), rep(3, 600L) - 3 * (seq_len(600L) %in% 3:599),
                 info = info)
    expect_identical(z$moda[c(1L, 600L)], c("infinity", "infinity"), info = info)
    expect_equal(as.numeric(z$frecuencia_moda[c(1L, 600L)]), c(2, 2), info = info)
    # Las columnas del medio estan vacias: no tienen moda, y lo dicen.
    sql <- perfil$resumen_tabla$sql
    con_datos <- sql$columna %in% c("c1", "c2", "c600")
    expect_false(any(sql$estado[con_datos] == "no_disponible"), info = info)
  })
})
