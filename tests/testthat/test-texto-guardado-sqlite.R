# Una columna de SQLite con un tipo de afinidad numerica (INTEGER, NUMERIC,
# REAL, BOOLEAN, DATE, JSON...) guarda como texto lo que no puede convertir. Su
# verdad es su lectura como texto con la conversion de SQLite (`CAST(x AS
# TEXT)`), que no depende del orden de las filas: `perfilar()` y `medir()` sobre
# esa lectura dan la referencia. Una regla se mide sobre esa columna solo si su
# resultado puede ser el de la referencia; lo que necesita numeros se declara.
# Donde la columna no guarda texto, la medicion es la de siempre.
testthat::skip_on_cran()
testthat::skip_if_not_installed("DBI")
testthat::skip_if_not_installed("RSQLite")

.tg_fecha <- as.POSIXct("2026-12-03 12:00:00", tz = "UTC")

.tg_con <- function(ddl, valores, tabla = "q", columna = "x") {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  DBI::dbExecute(con, ddl)
  for (v in valores) {
    DBI::dbExecute(con, paste0(
      "INSERT INTO ", tabla, " (", columna, ") VALUES (", v, ")"
    ))
  }
  con
}

# La lectura de referencia: el texto de SQLite en la columna que guarda texto.
.tg_referencia <- function(con, tabla = "q", columna = "x") {
  otras <- setdiff(DBI::dbListFields(con, tabla), columna)
  DBI::dbGetQuery(con, paste0(
    "SELECT ", paste(c(paste0("CAST(", columna, " AS TEXT) AS ", columna),
                       otras), collapse = ", "),
    " FROM ", tabla
  ))
}

.tg_medir <- function(mod, con, ...) {
  suppressWarnings(medir_dbi(mod, con, id_medicion = "m", fecha = .tg_fecha,
                             instrumentar = TRUE, ...))
}

.tg_valor <- function(m, nombre) {
  f <- m[m$metrica_instanciada == nombre, , drop = FALSE]
  if (!nrow(f)) return(NA_character_)
  paste0(f$numerador, "/", f$denominador)
}

.tg_inst <- function(metrica, nombre, tabla, columnas, ...) {
  instanciar(especializar(metrica, nombre, ...), tabla, columnas)
}

# Valores: el primero numero o texto, reales que SQLite escribe distinto de R
# (`1.0e+20`, `-9.0`, `1.0`, `0.0001`).
.tg_ordenes <- list(
  numero_primero = c("1", "-9.0", "1e20", "0.0001", "'NA'", "'na'", "'alfa'",
                     "'alfa'", "1.0", "NULL"),
  texto_primero = c("'NA'", "'na'", "'alfa'", "1", "-9.0", "1e20", "0.0001",
                    "'alfa'", "1.0", "NULL")
)

test_that("las reglas de texto sobre la columna que guarda texto dan lo de la lectura de SQLite, en cualquier orden", {
  nuc <- metricas_nucleo()
  mod <- modelo(
    .tg_inst(nuc$NoNulo, "NN", "q", "x", valores_nulos = c("NA", "na")),
    .tg_inst(nuc$NoNulo, "NR", "q", "x", valores_nulos = c("1.0e+20", "-9.0")),
    .tg_inst(nuc$AtributoDuplicado, "D", "q", "x"),
    .tg_inst(nuc$ValoresPosiblesPorExtension, "E", "q", "x",
             valores = c("alfa", "1.0e+20", "0.0001"))
  )
  for (tipo in c("NUMERIC", "REAL", "INTEGER", "BOOLEAN", "JSON", "DATE")) {
    resultados <- lapply(.tg_ordenes, function(valores) {
      con <- .tg_con(paste0("CREATE TABLE q (x ", tipo, ")"), valores)
      on.exit(DBI::dbDisconnect(con))
      m <- .tg_medir(mod, con)
      ref <- suppressWarnings(medir(
        mod, list(q = .tg_referencia(con)), id_medicion = "m",
        detalle = "resumen", fecha = .tg_fecha
      ))
      for (nombre in m$metrica_instanciada) {
        expect_identical(.tg_valor(m, nombre), .tg_valor(ref, nombre),
                         info = paste(tipo, nombre))
      }
      expect_setequal(m$metrica_instanciada, ref$metrica_instanciada)
      vapply(m$metrica_instanciada, function(n) .tg_valor(m, n), "")
    })
    expect_identical(resultados[[1L]], resultados[[2L]], info = tipo)
  }
})

test_that("la cuenta de faltantes disfrazados del perfil es la de la lectura de SQLite", {
  cadenas <- c("NA", "na", "1.0e+20")
  for (tipo in c("NUMERIC", "INTEGER", "JSON", "BOOLEAN")) {
    for (valores in .tg_ordenes) {
      con <- .tg_con(paste0("CREATE TABLE q (id INTEGER, x ", tipo, ")"),
                     valores)
      p <- suppressWarnings(perfilar_dbi(
        con, "q", muestra = 3, metricas = "basicos", fecha = .tg_fecha,
        cadenas_ausencia = cadenas
      ))
      ref <- suppressWarnings(perfilar(
        .tg_referencia(con), cadenas_ausencia = cadenas, fecha = .tg_fecha
      ))
      rc <- p$resumen_tabla$columnas
      expect_equal(
        rc$n_faltantes_disfrazados[rc$columna == "x"],
        ref$columnas$n_faltantes_disfrazados[ref$columnas$columna == "x"],
        info = tipo
      )
      # El plan anuncia esa consulta en su techo y la corrida concilia.
      expect_identical(
        p$resumen_tabla$meta$consultas$conciliacion$estado, "conciliado",
        info = tipo
      )
      DBI::dbDisconnect(con)
    }
  }
})

test_that("lo que necesita numeros sobre la columna que guarda texto se declara, tambien por bloques", {
  nuc <- metricas_nucleo()
  mod <- modelo(
    .tg_inst(nuc$NoNulo, "N0", "q", "x", valores_nulos = 0),
    .tg_inst(nuc$ValoresPosiblesPorComprension, "R", "q", "x",
             minimo = -1, maximo = 1),
    .tg_inst(nuc$ValoresPosiblesPorExtension, "E", "q", "x", valores = c(0, 1)),
    .tg_inst(nuc$ReglaIntegridadIntraEntidad, "I", "q", "x", regla = ~ x == 0)
  )
  con <- .tg_con("CREATE TABLE q (x NUMERIC)", c("'NA'", "'alfa'", "0", "1"))
  on.exit(DBI::dbDisconnect(con))
  for (estrategia in c("no_medible", "bloques")) {
    m <- .tg_medir(mod, con, estrategia_no_sql = estrategia)
    expect_identical(nrow(m), 0L, info = estrategia)
    cob <- attr(m, "cobertura_metricas")
    expect_true(all(cob$estado == "no_medible"))
    # El motivo es el de la columna, salvo el predicado, que lo da su
    # traduccion sobre texto.
    expect_true(all(grepl("guarda texto", cob$motivo[cob$metrica_instanciada != "I@q.x"],
                          fixed = TRUE)), info = estrategia)
  }
})

test_that("donde la columna no guarda texto la medicion es la de siempre y la deteccion se paga una vez por tabla", {
  nuc <- metricas_nucleo()
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, paste0(
    "CREATE TABLE q (i INTEGER, n NUMERIC, s TEXT, ",
    "g NUMERIC GENERATED ALWAYS AS (n) VIRTUAL)"
  ))
  DBI::dbExecute(con, paste0(
    "INSERT INTO q (i, n, s) VALUES (1, 1.5, 'NA'), (0, 2, 'a'), (2, 3, 'b')"
  ))
  deteccion <- function(m) {
    sum(grepl("SUM(DISTINCT CASE typeof(", attr(m, "ejecucion_dbi")$sql,
              fixed = TRUE))
  }
  # Ninguna regla mira el valor de una columna de afinidad numerica: nada que
  # detectar.
  sin <- .tg_medir(modelo(
    .tg_inst(nuc$NoNulo, "NI", "q", "i"),
    .tg_inst(nuc$NoNulo, "NS", "q", "s", valores_nulos = "NA")
  ), con)
  expect_identical(deteccion(sin), 0L)
  expect_null(attr(sin, "ejecucion_dbi")$texto_guardado)
  # Reglas que miran el valor: una deteccion para la tabla, y las cifras de
  # siempre, tambien en la generada.
  mod <- modelo(
    .tg_inst(nuc$NoNulo, "N0", "q", "i", valores_nulos = 0),
    .tg_inst(nuc$ValoresPosiblesPorComprension, "R", "q", "n",
             minimo = 0, maximo = 2),
    .tg_inst(nuc$ValoresPosiblesPorComprension, "RG", "q", "g",
             minimo = 0, maximo = 2),
    .tg_inst(nuc$AtributoDuplicado, "D", "q", "n")
  )
  con_det <- .tg_medir(mod, con)
  expect_identical(deteccion(con_det), 1L)
  expect_identical(.tg_valor(con_det, "N0@q.i"), "2/3")
  expect_identical(.tg_valor(con_det, "R@q.n"), "2/3")
  expect_identical(.tg_valor(con_det, "RG@q.g"), "2/3")
  expect_identical(.tg_valor(con_det, "D@q.n"), "0/3")
  tg <- attr(con_det, "ejecucion_dbi")$texto_guardado
  expect_true(all(tg$estado == "sin_texto"))
  # Ninguna sentencia que mide lee la columna como texto.
  expect_false(any(grepl("CAST(`n` AS TEXT)", attr(con_det, "ejecucion_dbi")$sql,
                         fixed = TRUE)))
  # El plan anuncia la deteccion y conserva la via de siempre.
  plan <- plan_medicion_dbi(mod, con)
  expect_identical(attr(plan, "consultas")[["tipos_mezclados"]], 1L)
  expect_true(all(plan$via == "sql_consolidado" | plan$via == "sql_dedicado"))
  expect_identical(as.numeric(sum(attr(plan, "consultas"))),
                   as.numeric(attr(con_det, "ejecucion_dbi")$consultas))
})

test_that("el plan anuncia las dos ramas sin leer la tabla y la corrida emite una", {
  nuc <- metricas_nucleo()
  mod <- modelo(
    .tg_inst(nuc$NoNulo, "NT", "q", "x", valores_nulos = c("NA", "na")),
    .tg_inst(nuc$ValoresPosiblesPorComprension, "R", "q", "x",
             minimo = 0, maximo = 10)
  )
  enviadas <- character()
  original <- .traer_consulta_dbi
  local_mocked_bindings(.traer_consulta_dbi = function(conexion, sql) {
    enviadas <<- c(enviadas, sql)
    original(conexion, sql)
  })
  for (caso in list(c("1", "2", "3"), c("1", "'NA'", "'alfa'"))) {
    con <- .tg_con("CREATE TABLE q (x NUMERIC)", caso)
    enviadas <- character()
    plan <- plan_medicion_dbi(mod, con, compilar = TRUE)
    expect_false(any(grepl("typeof(", enviadas, fixed = TRUE)))
    expect_false(any(grepl("lupa_m_raw", enviadas, fixed = TRUE)))
    cond <- attr(plan, "condicional")
    expect_setequal(cond$metrica_instanciada, c("NT@q.x", "R@q.x"))
    expect_true("tipos_mezclados" %in% attr(plan, "compilacion")$etapa)
    m <- .tg_medir(mod, con)
    e <- attr(m, "ejecucion_dbi")
    guarda <- any(e$texto_guardado$estado == "texto")
    esperadas <- if (guarda) {
      stats::setNames(cond$via_si_texto, cond$metrica_instanciada)
    } else stats::setNames(plan$via, plan$metrica_instanciada)
    expect_identical(e$vias[names(esperadas)], esperadas)
    consultas <- if (guarda) attr(plan, "consultas_si_texto") else attr(plan, "consultas")
    expect_identical(as.numeric(sum(consultas)), as.numeric(e$consultas))
    DBI::dbDisconnect(con)
  }
})

test_that("si max_consultas corta la deteccion, la regla se declara con ese motivo", {
  nuc <- metricas_nucleo()
  mod <- modelo(.tg_inst(nuc$NoNulo, "NT", "q", "x", valores_nulos = "NA"))
  con <- .tg_con("CREATE TABLE q (x NUMERIC)", c("1", "'NA'"))
  on.exit(DBI::dbDisconnect(con))
  m <- .tg_medir(mod, con, max_consultas = 3)
  cob <- attr(m, "cobertura_metricas")
  expect_identical(cob$estado, "no_medible")
  expect_true(grepl("max_consultas", cob$motivo, fixed = TRUE))
  expect_identical(attr(m, "ejecucion_dbi")$texto_guardado$estado, "desconocido")
})

test_that("la columna NOCASE que guarda texto se compara por bytes", {
  nuc <- metricas_nucleo()
  con <- .tg_con("CREATE TABLE q (x NUMERIC COLLATE NOCASE)",
                 c("'na'", "'NA'", "'alfa'", "1"))
  on.exit(DBI::dbDisconnect(con))
  m <- .tg_medir(modelo(
    .tg_inst(nuc$NoNulo, "N", "q", "x", valores_nulos = "NA"),
    .tg_inst(nuc$AtributoDuplicado, "D", "q", "x")
  ), con)
  # `valores_nulos` se compara sin mayusculas, como en `medir()`; los
  # duplicados, por bytes.
  expect_identical(.tg_valor(m, "N@q.x"), "2/4")
  expect_identical(.tg_valor(m, "D@q.x"), "0/4")
})

test_that("la clave foranea se mide si los dos lados se comparan como texto, y se declara contra un doble o si solo un lado guarda texto", {
  nuc <- metricas_nucleo()
  fk <- function(con) {
    .tg_medir(modelo(instanciar(
      especializar(nuc$ReglaIntegridadInterEntidad, "FK"), c("r", "d"),
      c("k", "k")
    )), con)
  }
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "CREATE TABLE r (k STRING)")
  DBI::dbExecute(con, "CREATE TABLE d (k NUMERIC)")
  DBI::dbExecute(con, "INSERT INTO r VALUES ('c1'), ('c2'), ('1.0e+20')")
  DBI::dbExecute(con, "INSERT INTO d VALUES ('c1'), ('c2'), (1e20), ('c9')")
  expect_identical(.tg_valor(fk(con), "FK@r.d.k.k"), "3/4")
  # Texto contra un doble: R escribe el doble distinto que SQLite.
  DBI::dbExecute(con, "DROP TABLE r")
  DBI::dbExecute(con, "CREATE TABLE r (k REAL)")
  DBI::dbExecute(con, "INSERT INTO r VALUES (1e20), (2.5)")
  m <- fk(con)
  expect_identical(nrow(m), 0L)
  expect_identical(attr(m, "cobertura_metricas")$estado, "no_medible")
})

test_that("un orden entre fechas ISO guardadas como texto se mide por bytes y otro texto lo declara", {
  nuc <- metricas_nucleo()
  mod <- modelo(.tg_inst(nuc$ReglaIntegridadIntraEntidad, "P", "q", c("f", "g"),
                         regla = ~ !is.na(f) & !is.na(g) & f < g))
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "CREATE TABLE q (f DATE, g DATE)")
  DBI::dbExecute(con, paste(
    "INSERT INTO q VALUES ('2026-01-01', '2026-02-01'),",
    "('2026-03-01 10:00:00', '2026-02-01'), (NULL, NULL)"
  ))
  ref <- suppressWarnings(medir(mod, list(q = DBI::dbReadTable(con, "q")),
                                id_medicion = "m", detalle = "resumen",
                                fecha = .tg_fecha))
  m <- .tg_medir(mod, con)
  expect_identical(.tg_valor(m, "P@q.f.g"), .tg_valor(ref, "P@q.f.g"))
  DBI::dbExecute(con, "INSERT INTO q VALUES ('a', 'B')")
  m <- .tg_medir(mod, con)
  expect_identical(nrow(m), 0L)
  expect_true(grepl("ISO 8601", attr(m, "cobertura_metricas")$motivo, fixed = TRUE))
})

test_that("la coleccion lee como texto la columna que guarda solo texto y no la declara como mezcla", {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "CREATE TABLE a (id INTEGER, x NUMERIC)")
  DBI::dbExecute(con, "CREATE TABLE b (id INTEGER, x NUMERIC)")
  DBI::dbExecute(con, "INSERT INTO a VALUES (1, NULL), (2, 'texto'), (3, 'NA')")
  DBI::dbExecute(con, "INSERT INTO b VALUES (1, 'texto'), (2, 'NA'), (3, 'otro')")
  r <- suppressWarnings(relaciones_coleccion(
    coleccion(con, c("a", "b")), data.frame(tabla_1 = "a", tabla_2 = "b"),
    muestra = 100, umbral_cobertura = 0
  ))
  rel <- r$relaciones
  xx <- rel[rel$columna_tabla1 == "x" & rel$columna_tabla2 == "x", , drop = FALSE]
  expect_equal(xx$n_valores_comunes, 2)
  expect_identical(nrow(r$cobertura_pares), 0L)
})

test_that("el perfil no declara mezcla en la columna que guarda solo texto, y la declara con la lectura de SQLite si mezcla", {
  con <- .tg_con("CREATE TABLE q (x NUMERIC, y JSON)", character())
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "INSERT INTO q VALUES ('NA', 'alfa'), (1e20, 'beta'), ('b', 'gamma')")
  p <- suppressWarnings(perfilar_dbi(con, "q", fecha = .tg_fecha))
  cob <- p$resumen_tabla$cobertura
  expect_false(any(cob$elemento == "y" & grepl("texto a la vez", cob$motivo)))
  expect_true(any(cob$elemento == "x" &
                    grepl("CAST(`x` AS TEXT)", cob$motivo, fixed = TRUE)))
  pm <- p$perfil_muestra$columnas
  expect_identical(pm$tipo_declarado[pm$columna == "y"], "texto")
})

test_that("la columna que el controlador entrega como fecha sigue con su lectura, en el perfil y por bloques", {
  nuc <- metricas_nucleo()
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:", extended_types = TRUE)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "CREATE TABLE q (fecha DATE)")
  for (v in c("'2020-01-01'", "'2020-01-02'", "'NA'", "'texto'", "NULL")) {
    DBI::dbExecute(con, paste0("INSERT INTO q (fecha) VALUES (", v, ")"))
  }
  leida <- suppressWarnings(DBI::dbReadTable(con, "q"))
  expect_s3_class(leida$fecha, "Date")
  p <- suppressWarnings(perfilar_dbi(con, "q", fecha = .tg_fecha,
                                     cadenas_ausencia = "NA"))
  ref <- suppressWarnings(perfilar(leida, fecha = .tg_fecha,
                                   cadenas_ausencia = "NA"))
  pm <- p$perfil_muestra$columnas
  expect_equal(pm$n_faltantes_disfrazados, ref$columnas$n_faltantes_disfrazados)
  expect_equal(pm$n_faltantes, ref$columnas$n_faltantes)
  expect_false(NROW(p$resumen_tabla$meta$lectura_tipo_mixto) > 0L)
  mod <- modelo(
    .tg_inst(nuc$NoNulo, "N", "q", "fecha", valores_nulos = "NA"),
    .tg_inst(nuc$Formato, "F", "q", "fecha",
             expresion_regular = "^[0-9]{4}-[0-9]{2}-[0-9]{2}$")
  )
  m <- .tg_medir(mod, con, estrategia_no_sql = "bloques")
  mm <- suppressWarnings(medir(mod, list(q = leida), id_medicion = "m",
                               detalle = "resumen", fecha = .tg_fecha))
  for (nombre in c("N@q.fecha", "F@q.fecha")) {
    expect_identical(.tg_valor(m, nombre), .tg_valor(mm, nombre), info = nombre)
  }
  expect_null(attr(m, "ejecucion_dbi")$texto_guardado)
})

test_that("la deteccion de la lectura por bloques se anuncia y se cuenta", {
  nuc <- metricas_nucleo()
  mod <- modelo(.tg_inst(nuc$Formato, "F", "q", "x",
                         expresion_regular = "^[A-Za-z]+$"))
  con <- .tg_con("CREATE TABLE q (x NUMERIC)",
                 c("1", "2", "'NA'", "'texto'", "'alfa'"))
  on.exit(DBI::dbDisconnect(con))
  plan <- plan_medicion_dbi(mod, con, estrategia_no_sql = "bloques",
                            compilar = TRUE)
  m <- .tg_medir(mod, con, estrategia_no_sql = "bloques")
  expect_identical(attr(plan, "consultas")[["tipos_mezclados"]], 1L)
  expect_identical(as.numeric(sum(attr(plan, "consultas"))),
                   as.numeric(attr(m, "ejecucion_dbi")$consultas))
  expect_true(any(grepl("typeof(", attr(plan, "compilacion")$sql, fixed = TRUE)))
  expect_identical(attr(m, "ejecucion_dbi")$texto_guardado$estado, "texto")
  ref <- suppressWarnings(medir(mod, list(q = .tg_referencia(con)),
                                id_medicion = "m", detalle = "resumen",
                                fecha = .tg_fecha))
  expect_identical(.tg_valor(m, "F@q.x"), .tg_valor(ref, "F@q.x"))
})

test_that("la columna generada que guarda texto toma la via que el plan anuncia para ese caso", {
  nuc <- metricas_nucleo()
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, paste0(
    "CREATE TABLE q (src NUMERIC, ",
    "gs NUMERIC GENERATED ALWAYS AS (src) STORED, ",
    "gv NUMERIC GENERATED ALWAYS AS (src) VIRTUAL)"
  ))
  for (v in c("'NA'", "1", "2.5", "'alfa'")) {
    DBI::dbExecute(con, paste0("INSERT INTO q (src) VALUES (", v, ")"))
  }
  mod <- modelo(
    .tg_inst(nuc$NoNulo, "NS", "q", "gs", valores_nulos = "NA"),
    .tg_inst(nuc$NoNulo, "NV", "q", "gv", valores_nulos = "NA")
  )
  for (estrategia in c("no_medible", "bloques")) {
    plan <- plan_medicion_dbi(mod, con, estrategia_no_sql = estrategia)
    cond <- attr(plan, "condicional")
    m <- .tg_medir(mod, con, estrategia_no_sql = estrategia)
    e <- attr(m, "ejecucion_dbi")
    expect_true(all(e$texto_guardado$estado == "texto"))
    expect_identical(
      unname(e$vias[cond$metrica_instanciada]), cond$via_si_texto,
      info = estrategia
    )
    expect_identical(as.numeric(sum(attr(plan, "consultas_si_texto"))),
                     as.numeric(e$consultas), info = estrategia)
    expect_identical(.tg_valor(m, "NS@q.gs"), "3/4")
    expect_identical(.tg_valor(m, "NV@q.gv"), "3/4")
  }
})

test_that("la clave contra otra tabla se decide por la clase de cada lado, tambien con el mismo nombre", {
  mr <- metricas_referencial()
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "CREATE TABLE r (k INTEGER)")
  DBI::dbExecute(con, "CREATE TABLE d (k NUMERIC)")
  DBI::dbExecute(con, "INSERT INTO r VALUES (1), (2)")
  DBI::dbExecute(con, "INSERT INTO d VALUES (1), ('2'), ('alfa')")
  armar <- function(ref) {
    modelo(instanciar(especializar(mr$CorrectitudSemFuerte, "C"), "d", "k",
                      referencial = ref))
  }
  mod <- armar(referencial(DBI::Id(table = "r"), "k", completo = TRUE,
                           alcance = "prueba", nombre = "r"))
  ref <- suppressWarnings(medir(
    armar(referencial(DBI::dbReadTable(con, "r"), "k", completo = TRUE,
                      alcance = "prueba", nombre = "r")),
    list(d = .tg_referencia(con, "d", "k")), id_medicion = "m",
    detalle = "resumen", fecha = .tg_fecha
  ))
  # Texto contra entero: los dos lados se escriben igual.
  m <- .tg_medir(mod, con)
  expect_identical(.tg_valor(m, "C@d.k"), .tg_valor(ref, "C@d.k"))
  plan <- plan_medicion_dbi(mod, con)
  cond <- attr(plan, "condicional")
  expect_true(attr(m, "ejecucion_dbi")$vias[["C@d.k"]] %in%
                strsplit(cond$via_si_parte, " | ", fixed = TRUE)[[1L]])
  # Texto contra un doble que se escribe distinto: se declara.
  DBI::dbExecute(con, "DROP TABLE r")
  DBI::dbExecute(con, "CREATE TABLE r (k STRING)")
  DBI::dbExecute(con, "INSERT INTO r VALUES ('1.0e+20')")
  DBI::dbExecute(con, "DELETE FROM d")
  DBI::dbExecute(con, "INSERT INTO d VALUES (1e20), ('x')")
  m <- .tg_medir(mod, con)
  cob <- attr(m, "cobertura_metricas")
  expect_identical(cob$estado, "no_medible")
  expect_true(grepl("`doble` contra `texto`", cob$motivo, fixed = TRUE))
})

test_that("cada rama parcial se anuncia con su via y sus consultas, por columna", {
  mr <- metricas_referencial()
  nuc <- metricas_nucleo()
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "CREATE TABLE r (k INTEGER, v NUMERIC)")
  DBI::dbExecute(con, "CREATE TABLE d (k NUMERIC, v NUMERIC)")
  DBI::dbExecute(con, "INSERT INTO r VALUES (1, 1), (2, 2)")
  DBI::dbExecute(con, "INSERT INTO d VALUES ('1', 1), ('2', 2), ('x', 3)")
  DBI::dbExecute(con, "CREATE TABLE q (x NUMERIC, y NUMERIC)")
  DBI::dbExecute(con, "INSERT INTO q VALUES ('NA', 1), ('alfa', 2), (1, 3), (2, 4)")
  modelos <- list(
    modelo(instanciar(especializar(mr$CorrectitudSemDebil, "M"), "d",
                      c("k", "v"), referencial = referencial(
                        "r", clave = "k", valor = "v", completo = TRUE,
                        alcance = "prueba"))),
    modelo(.tg_inst(nuc$ConjuntoAtributosDuplicado, "M", "q", c("x", "y")))
  )
  for (mod in modelos) {
    plan <- plan_medicion_dbi(mod, con)
    ramas <- attr(plan, "ramas_parciales")
    m <- .tg_medir(mod, con)
    e <- attr(m, "ejecucion_dbi")
    tg <- e$texto_guardado
    con_texto <- sort(paste0(gsub("`", "", tg$tabla), ".", tg$columna)[
      tg$estado == "texto"
    ])
    fila <- ramas[vapply(strsplit(ramas$columnas_con_texto, ", ", fixed = TRUE),
                         function(x) identical(sort(x), con_texto),
                         logical(1L)), , drop = FALSE]
    expect_identical(nrow(fila), 1L)
    nombre <- plan$metrica_instanciada[[1L]]
    expect_identical(e$vias[[nombre]], fila$via)
    expect_identical(as.numeric(fila$consultas), as.numeric(e$consultas))
  }
})

test_that("la corrida no empieza la lectura de texto si max_consultas no alcanza, y el plan lo anuncia", {
  nuc <- metricas_nucleo()
  mod <- modelo(.tg_inst(nuc$NoNulo, "N", "q", "x", valores_nulos = "NA"))
  con <- .tg_con("CREATE TABLE q (x NUMERIC)", c("1", "'NA'", "'texto'", "2"))
  on.exit(DBI::dbDisconnect(con))
  plan <- plan_medicion_dbi(mod, con, max_consultas = 5)
  m <- .tg_medir(mod, con, max_consultas = 5)
  e <- attr(m, "ejecucion_dbi")
  expect_identical(attr(plan, "condicional")$via_si_texto, "no_medible")
  expect_identical(e$vias[["N@q.x"]], "no_medible")
  expect_identical(as.numeric(e$consultas), 4)
  expect_false(any(grepl("lupa_m_raw", e$sql, fixed = TRUE)))
  expect_true(grepl("max_consultas", attr(m, "cobertura_metricas")$motivo,
                    fixed = TRUE))
  m6 <- .tg_medir(mod, con, max_consultas = 6)
  expect_identical(.tg_valor(m6, "N@q.x"), "3/4")
})

test_that("la clave entera que R no lee como la escribe el motor no se publica contra una de texto", {
  nuc <- metricas_nucleo()
  fk <- modelo(instanciar(especializar(nuc$ReglaIntegridadInterEntidad, "M"),
                          c("r", "d"), c("k", "k")))
  for (valores in list(c("-2147483648", "1"), c("1", "2", "1e20"))) {
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    DBI::dbExecute(con, "CREATE TABLE r (k INTEGER)")
    DBI::dbExecute(con, "CREATE TABLE d (k NUMERIC)")
    for (v in valores) {
      DBI::dbExecute(con, paste0("INSERT INTO r VALUES (", v, ")"))
      DBI::dbExecute(con, paste0("INSERT INTO d VALUES (", v, ")"))
    }
    DBI::dbExecute(con, "INSERT INTO d VALUES ('x')")
    m <- .tg_medir(fk, con)
    expect_identical(nrow(m), 0L, info = valores[[1L]])
    expect_true(grepl("-2^31", attr(m, "cobertura_metricas")$motivo,
                      fixed = TRUE))
    DBI::dbDisconnect(con)
  }
  # Sin esos valores, la cifra es la de R.
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "CREATE TABLE r (k INTEGER)")
  DBI::dbExecute(con, "CREATE TABLE d (k NUMERIC)")
  DBI::dbExecute(con, "INSERT INTO r VALUES (1), (2)")
  DBI::dbExecute(con, "INSERT INTO d VALUES (1), ('2'), ('x')")
  ref <- suppressWarnings(medir(
    fk, list(r = DBI::dbReadTable(con, "r"), d = .tg_referencia(con, "d", "k")),
    id_medicion = "m", detalle = "resumen", fecha = .tg_fecha
  ))
  expect_identical(.tg_valor(.tg_medir(fk, con), "M@r.d.k.k"),
                   .tg_valor(ref, "M@r.d.k.k"))
})

# Lo que imprime el plan es lo que el plan guarda: la sentencia de deteccion y
# las ramas de las reglas que cambian si la columna guarda texto.
test_that("la impresion del plan dice las ramas condicionales que guarda", {
  nuc <- metricas_nucleo()
  mod <- modelo(
    .tg_inst(nuc$NoNulo, "NT", "q", "x", valores_nulos = c("NA", "na")),
    .tg_inst(nuc$ValoresPosiblesPorComprension, "R", "q", "x",
             minimo = 0, maximo = 10)
  )
  con <- .tg_con("CREATE TABLE q (x NUMERIC)", c("1", "'NA'", "'alfa'"))
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  plan <- plan_medicion_dbi(mod, con)
  cond <- attr(plan, "condicional")
  consultas <- attr(plan, "consultas")
  expect_true(nrow(cond) > 0L)
  # cli escribe en los mensajes y la tabla en la salida.
  mensajes <- utils::capture.output(
    tabla <- utils::capture.output(print(plan)), type = "message"
  )
  salida <- paste(c(mensajes, tabla), collapse = "\n")
  expect_match(salida, paste0("detecci\u00f3n de texto: ",
                              consultas[["tipos_mezclados"]]), fixed = TRUE)
  expect_match(salida, "guarda texto", fixed = TRUE)
  for (k in seq_len(nrow(cond))) {
    expect_match(salida, cond$metrica_instanciada[[k]], fixed = TRUE)
    expect_match(salida, cond$via_si_texto[[k]], fixed = TRUE)
  }
})
