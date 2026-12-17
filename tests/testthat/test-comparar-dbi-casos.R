# comparar_perfiles() con perfiles de una base: ninguna fila rotulada
# `tabla_completa` sale de una cifra de muestra, y lo que no se compara dice el
# motivo verdadero. Cada caso fue una deriva falsa o un silencio medido sobre
# la primera version de la comparacion de perfiles de una base.

# Prueba de regresion: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true; en CRAN se saltea para que el check entre en sus tiempos.
testthat::skip_on_cran()

.cdc_enero <- as.POSIXct("2026-01-01", tz = "UTC")
.cdc_febrero <- as.POSIXct("2026-02-01", tz = "UTC")
.cdc_metricas <- c("validos", "distintos", "basicos")

.cdc_sqlite <- function() {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  DBI::dbConnect(RSQLite::SQLite(), ":memory:")
}

.cdc_duckdb <- function() {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  DBI::dbConnect(.duckdb_prueba(), ":memory:")
}

.cdc_dbi <- function(con, tabla, fecha, ...) {
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, tabla, fecha = fecha, instrumentar = FALSE,
    proteger_datos_personales = FALSE, analizar_dependencias = FALSE, ...
  )))
}

.cdc_comparar <- function(...) {
  as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(...))))
}

.cdc_insertar <- function(con, tabla, filas) {
  DBI::dbExecute(con, paste0("INSERT INTO ", tabla, " VALUES ",
                             paste(filas, collapse = ",")))
}

test_that("sin el total de la fuente, las filas de la muestra no son las de la tabla", {
  con <- .cdc_sqlite()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  columnas <- sprintf("c%d", 1:8)
  DBI::dbExecute(con, paste0("CREATE TABLE t (id INTEGER, ",
                             paste(sprintf("%s INTEGER", columnas), collapse = ", "), ")"))
  filas <- vapply(1:2000, function(i) {
    paste0("(", i, ", ", paste((i * 1:8) %% 100L, collapse = ", "), ")")
  }, character(1L))
  .cdc_insertar(con, "t", filas)
  metricas <- c("validos", "distintos", "moda", "basicos", "mediana", "desvio")
  completa <- .cdc_dbi(con, "t", .cdc_enero, muestra = 100L, orden_muestra = "id",
                       metricas = metricas)
  corta <- .cdc_dbi(con, "t", .cdc_febrero, muestra = 100L, orden_muestra = "id",
                    metricas = metricas, max_consultas = 12)
  # La premisa: el presupuesto alcanza para la muestra y no para el conteo.
  expect_false(is.null(corta$perfil_muestra))
  expect_true(is.na(corta$perfil_muestra$meta$filas_totales_fuente))
  deriva <- .cdc_comparar(completa, corta)
  fila <- deriva[deriva$aspecto == "filas", , drop = FALSE]
  expect_equal(nrow(fila), 1L)
  expect_identical(fila$cambio, "no_comparable")
  expect_true(is.na(fila$universo_actual))
  expect_false(any(deriva$cambio == "modificado" &
                     deriva$universo_actual %in% "tabla_completa" &
                     deriva$universo_anterior %in% "tabla_completa"))
})

test_that("el tipo de una columna NUMERIC no cambia porque cambia la muestra", {
  con <- .cdc_sqlite()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t (id INTEGER, x NUMERIC)")
  .cdc_insertar(con, "t", sprintf("(%d,%s)", 1:3000,
                                  c(as.character(1:1000), rep("1.5", 2000))))
  cien <- .cdc_dbi(con, "t", .cdc_enero, muestra = 100L, orden_muestra = "id",
                   metricas = .cdc_metricas)
  todas <- .cdc_dbi(con, "t", .cdc_febrero, muestra = Inf, orden_muestra = "id",
                    metricas = .cdc_metricas)
  # La premisa: el controlador lee `entero` con cien filas y `doble` con todas.
  expect_false(identical(cien$perfil_muestra$columnas$tipo_declarado[[2L]],
                         todas$perfil_muestra$columnas$tipo_declarado[[2L]]))
  expect_identical(cien$resumen_tabla$meta$tipos_motor$tipo,
                   todas$resumen_tabla$meta$tipos_motor$tipo)
  deriva <- .cdc_comparar(cien, todas)
  expect_false(any(deriva$aspecto %in% c("tipo_declarado", "tipo_inferido")))
})

test_that("un tipo inferido que sale de una muestra de la base se declara y no se calla", {
  con <- .cdc_sqlite()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  n <- 3000L
  datos <- data.frame(
    id = seq_len(n), x = as.character(1000L + seq_len(n)),
    # Todas las filas de la muestra son texto en las dos entregas.
    igual = rep(c("norte", "sur"), n / 2), stringsAsFactors = FALSE
  )
  despues <- datos
  despues$x <- ifelse(seq_len(n) %% 3L == 0L, datos$x, paste("calle", datos$x))
  perfil <- function(d, fecha, ...) {
    DBI::dbWriteTable(con, "t", d, overwrite = TRUE)
    .cdc_dbi(con, "t", fecha, orden_muestra = "id", metricas = .cdc_metricas, ...)
  }
  enero <- perfil(datos, .cdc_enero, muestra = 300L)
  febrero <- perfil(despues, .cdc_febrero, muestra = 300L)
  en_memoria <- suppressWarnings(suppressMessages(perfilar(
    despues, fecha = .cdc_febrero, proteger_datos_personales = FALSE
  )))
  entera <- perfil(despues, .cdc_febrero, muestra = Inf)
  for (actual in list(febrero, en_memoria, entera)) {
    deriva <- .cdc_comparar(enero, actual)
    tipo <- deriva[deriva$aspecto == "tipo_inferido", , drop = FALSE]
    expect_identical(tipo$columna, "x")
    expect_identical(tipo$cambio, "no_comparable")
    # La severidad que tendria si se afirmara, como entre dos perfiles en memoria.
    expect_identical(as.character(tipo$severidad), "error")
    expect_identical(c(tipo$valor_anterior, tipo$valor_actual), c("entero", "texto"))
    expect_match(tipo$descripcion, "anterior ley\u00f3 300 de las 3000 filas", fixed = TRUE)
  }
  # Con la tabla entera leida en los dos lados, el cambio se afirma.
  deriva <- .cdc_comparar(perfil(datos, .cdc_enero, muestra = Inf), entera)
  expect_identical(deriva$cambio[deriva$aspecto == "tipo_inferido"], "modificado")
})

test_that("con aplicabilidad, los NULL del motor no se suman a la muestra", {
  con <- .cdc_sqlite()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE ap (id INTEGER, grupo TEXT, v INTEGER, orden INTEGER)")
  orden <- integer(3000)
  orden[1:100] <- c(1:50, 101:150)
  orden[101:3000] <- c(51:100, 151:3000)
  .cdc_insertar(con, "ap", sprintf(
    "(%d,'%s',%s,%d)", 1:3000, ifelse(1:3000 <= 100, "A", "B"),
    ifelse(1:3000 <= 100, as.character(1:100), "NULL"), orden
  ))
  # Dos reglas que dicen lo mismo. La primera el resumen la aplica en el motor
  # y ya no cuenta los `NULL` de las filas donde no vale: su premisa paso de
  # 2900/3000 a 0. La segunda lleva una funcion: el resumen no la aplica, y con
  # una muestra de una parte no publica una cuenta de todas las filas.
  casos <- list(
    list(regla = ~ grupo == "A", prop = 0),
    list(regla = ~ toupper(grupo) == "A", prop = NA_real_)
  )
  expect_identical(length(casos), 2L)
  for (caso in casos) {
    regla <- list(v = caso$regla)
    por_orden <- .cdc_dbi(con, "ap", .cdc_enero, muestra = 100L, orden_muestra = "orden",
                          metricas = .cdc_metricas, aplicabilidad = regla)
    por_id <- .cdc_dbi(con, "ap", .cdc_febrero, muestra = 100L, orden_muestra = "id",
                       metricas = .cdc_metricas, aplicabilidad = regla)
    # La premisa: que cuenta el motor como faltante de `v`.
    expect_equal(por_id$resumen_tabla$columnas$prop_faltantes[[3L]], caso$prop)
    deriva <- .cdc_comparar(por_orden, por_id)
    expect_false(any(deriva$aspecto == "faltantes"))
    expect_false(any(c(deriva$universo_anterior, deriva$universo_actual) %in% "mixto"))
  }
})

test_that("con aplicabilidad u opcionales, los faltantes son los que cuenta el motor", {
  con <- .cdc_sqlite()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # 2.000 filas, la mitad del grupo `s`. La segunda entrega suma 200 `N/D` sobre
  # las 1.000 donde la columna se aplica: son 0,2, y en las 60 primeras, dos de
  # cada tres.
  n <- 2000L
  fuera <- seq_len(n) %% 2L == 0L
  valor <- rep(c("uno", "dos", "tres", "cuatro"), length.out = n)
  insertar <- function(tabla, t) {
    DBI::dbExecute(con, paste0("CREATE TABLE ", tabla, " (id INTEGER, g TEXT, t TEXT)"))
    .cdc_insertar(con, tabla, sprintf(
      "(%d,'%s',%s)", seq_len(n), ifelse(fuera, "n", "s"),
      ifelse(is.na(t), "NULL", paste0("'", t, "'"))
    ))
  }
  antes <- ifelse(fuera, NA, valor)
  despues <- antes
  despues[which(!fuera)[c(1:20, 401:580)]] <- "N/D"
  insertar("a1", antes)
  insertar("a2", despues)
  faltantes <- function(muestra, viejo = FALSE, ...) {
    p <- list(
      .cdc_dbi(con, "a1", .cdc_enero, muestra = muestra, orden_muestra = "id", ...),
      .cdc_dbi(con, "a2", .cdc_febrero, muestra = muestra, orden_muestra = "id", ...)
    )
    if (viejo) for (i in 1:2) p[[i]]$resumen_tabla$meta$politica_ausencia <- NULL
    r <- .cdc_comparar(p[[1L]], p[[2L]])
    r[r$aspecto == "faltantes" & r$columna %in% "t", , drop = FALSE]
  }
  regla <- list(t = ~ g == "s")
  for (declarado in list(list(aplicabilidad = regla), list(columnas_opcionales = "t"))) {
    parcial <- do.call(faltantes, c(list(60L), declarado))
    entera <- do.call(faltantes, c(list(Inf), declarado))
    expect_identical(nrow(parcial), 1L)
    expect_equal(as.numeric(parcial$valor_actual), 0.2)
    expect_identical(as.character(parcial$severidad), "error")
    expect_identical(parcial$universo_actual, "tabla_completa")
    expect_equal(as.numeric(parcial$valor_actual), as.numeric(entera$valor_actual))
  }
  # Un objeto que no dice que aplico la politica sigue con su muestra: sus `NULL`
  # pueden contar filas donde la columna no se aplica.
  viejo <- faltantes(60L, viejo = TRUE, aplicabilidad = regla)
  expect_identical(viejo$universo_actual, "muestra")
  expect_equal(as.numeric(viejo$valor_actual), 2 / 3)
  expect_identical(viejo$cambio, "no_comparable")
  # Una regla que el motor no traduce, tambien.
  sin_traducir <- faltantes(60L, aplicabilidad = list(t = ~ toupper(g) == "S"))
  expect_identical(sin_traducir$universo_actual, "muestra")
})

# Un objeto como los de la 0.1.2: su resumen no cuenta los faltantes disfrazados.
.cdc_sin_disfrazados <- function(x) {
  x$resumen_tabla$columnas$n_faltantes_disfrazados <- NULL
  sql <- x$resumen_tabla$sql
  x$resumen_tabla$sql <- sql[sql$metrica != "n_faltantes_disfrazados", , drop = FALSE]
  x
}

test_that("un lado que estima los disfrazados y otro que los cuenta no es un cambio", {
  con <- .cdc_sqlite()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  n <- 600L
  set.seed(303)
  tabla <- function(nombre, d) {
    DBI::dbWriteTable(con, nombre, d, overwrite = TRUE)
    function(fecha) .cdc_dbi(con, nombre, fecha, muestra = 100L, orden_muestra = "id")
  }
  al_final <- seq_len(n) > 300L
  base <- data.frame(
    id = seq_len(n),
    # Los `S/D` son la moda, y la muestra ve todos los valores distintos.
    depto = ifelse(stats::runif(n) < 0.3, "S/D", sample(c("a", "b", "c"), n, TRUE)),
    # Los `S/D` estan en la segunda mitad, que la muestra no lee.
    tarde = ifelse(al_final & stats::runif(n) < 0.4, "S/D",
                   sample(c("a", "b", "c"), n, TRUE)),
    limpia = sample(c("si", "no"), n, TRUE),
    k = sample(1:90, n, TRUE), stringsAsFactors = FALSE
  )
  viejo <- .cdc_sin_disfrazados(tabla("t", base)(.cdc_enero))
  faltantes <- function(actual) {
    r <- .cdc_comparar(viejo, actual)
    r <- r[r$aspecto == "faltantes", , drop = FALSE]
    split(r, r$columna)
  }
  igual <- faltantes(tabla("t", base)(.cdc_febrero))
  # Con todos los distintos vistos, los de `depto` son los de su moda: es exacto.
  expect_null(igual$depto)
  expect_null(igual$limpia)
  expect_identical(igual$tarde$cambio, "no_comparable")
  expect_match(igual$tarde$descripcion, "no se contaron enteros", fixed = TRUE)
  # Los `NULL` si se contaron enteros en los dos, y la fila dice que son los mismos.
  expect_match(igual$tarde$descripcion, "son la misma proporci\u00f3n (0.0000)", fixed = TRUE)
  expect_false(igual$tarde$significativo)
  # Lo que cambia se dice: `N/D` nuevos donde no habia lugar para ninguno, y los
  # `NULL`, que se cuentan enteros en los dos. De estos, 60 eran `S/D`: los
  # faltantes suben menos que los `NULL`, y no es un `error`.
  peor <- base
  peor$limpia[sample(n, 150L)] <- "N/D"
  peor$tarde[c(which(base$tarde == "S/D")[1:60], which(base$tarde != "S/D")[1:30])] <- NA
  cambios <- faltantes(tabla("u", peor)(.cdc_febrero))
  expect_identical(cambios$limpia$cambio, "modificado")
  expect_identical(as.character(cambios$limpia$severidad), "error")
  expect_equal(as.numeric(cambios$limpia$valor_anterior), 0)
  expect_equal(as.numeric(cambios$limpia$valor_actual), 0.25)
  expect_identical(cambios$tarde$cambio, "modificado")
  expect_identical(as.character(cambios$tarde$severidad), "sospechoso")
  expect_equal(as.numeric(cambios$tarde$valor_actual), 0.15)
  expect_match(cambios$tarde$descripcion, "los `NULL`", fixed = TRUE)
})

test_that("lo que no se afirma de los faltantes dice cuanto cambiaron los NULL", {
  texto <- lupa:::.texto_nulos_exactos_deriva
  expect_match(texto(0.02, 0.0704), "pasaron de 0.0200 a 0.0704.", fixed = TRUE)
  expect_match(texto(0.5, 0.5), "son la misma proporci\u00f3n (0.5000).", fixed = TRUE)
  # Dos proporciones distintas no salen iguales por el redondeo.
  expect_match(texto(0.1, 0.1000004), "pasaron de 0.10000000 a 0.10000040.", fixed = TRUE)
  # Si el motor no los conto en los dos, no se dice nada.
  expect_identical(texto(NA_real_, 0.5), "")
  expect_identical(texto(0.5, NA_real_), "")
  expect_identical(texto(NULL, 0.5), "")

  con <- .cdc_sqlite()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  n <- 600L
  base <- data.frame(
    id = seq_len(n),
    # Los `S/D` estan en la segunda mitad, que la muestra no lee.
    x = ifelse(seq_len(n) > 300L & seq_len(n) %% 3L == 0L, "S/D",
               rep(c("a", "b", "c"), n / 3L)), stringsAsFactors = FALSE
  )
  perfil <- function(d, fecha) {
    DBI::dbWriteTable(con, "t", d, overwrite = TRUE)
    .cdc_dbi(con, "t", fecha, muestra = 100L, orden_muestra = "id")
  }
  viejo <- .cdc_sin_disfrazados(perfil(base, .cdc_enero))
  nueva <- base
  nueva$x[which(base$x != "S/D")[1:12]] <- NA
  fila <- .cdc_comparar(viejo, perfil(nueva, .cdc_febrero))
  fila <- fila[fila$aspecto == "faltantes", , drop = FALSE]
  expect_identical(fila$cambio, "no_comparable")
  expect_match(fila$descripcion, "pasaron de 0.0000 a 0.0200.", fixed = TRUE)
})

test_that("una tabla sin filas se compara sin una proporcion que acotar", {
  con <- .cdc_sqlite()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  d <- data.frame(id = 1:300, t = rep(c("a", "S/D", NA), 100L))
  DBI::dbWriteTable(con, "llena", d)
  DBI::dbWriteTable(con, "vacia", d[0L, ])
  llena <- .cdc_dbi(con, "llena", .cdc_enero, muestra = 50L)
  vacia <- .cdc_dbi(con, "vacia", .cdc_febrero, muestra = 50L)
  for (x in list(llena, .cdc_sin_disfrazados(llena))) {
    expect_s3_class(.cdc_comparar(x, vacia), "data.frame")
  }
})

test_that("cuantos disfrazados caben en una tabla que no los conto", {
  lado <- function(..., tipo = "texto", vistos = 0, evidencia = NULL, n = 1000,
                   distintos_muestra = 3) {
    cifras <- utils::modifyList(
      list(n = n, n_faltantes = 0, n_distintos = 3, moda = "a", frecuencia_moda = 400,
           minimo = NA, maximo = NA), list(...)
    )
    columnas <- cbind(data.frame(columna = "x", stringsAsFactors = FALSE),
                      as.data.frame(cifras, stringsAsFactors = FALSE))
    hallazgos <- data.frame(
      columna = rep("x", length(evidencia)),
      tipo_hallazgo = rep("faltantes_disfrazados", length(evidencia)),
      evidencia = as.character(evidencia), stringsAsFactors = FALSE
    )
    .faltantes_de_la_tabla_deriva(
      list(resumen = list(columnas = columnas),
           perfil = list(meta = list(), hallazgos = hallazgos)),
      data.frame(tipo_declarado = tipo, n_aplicables = 100, n_faltantes = 0,
                 n_faltantes_disfrazados = vistos, n_distintos = distintos_muestra,
                 stringsAsFactors = FALSE),
      "x", "n"
    )
  }
  # Todos los distintos vistos, y ninguno es un marcador.
  expect_equal(lado(), c(0, 0))
  # Falta ver uno: puede ser un `S/D` tan repetido como la moda.
  expect_equal(lado(n_distintos = 4), c(0, 0.4))
  # Visto el unico marcador, y es la moda: es esa cuenta.
  expect_equal(lado(vistos = 40, moda = "S/D", evidencia = "S/D (40)"), c(0.4, 0.4))
  expect_equal(lado(vistos = 10, evidencia = "S/D (10)"), c(0.01, 0.4))
  # Casi todos distintos: no queda lugar.
  expect_lt(lado(n_distintos = 990, frecuencia_moda = 5, distintos_muestra = 99)[[2L]], 0.1)
  # Un numero: el 999 no cabe si el maximo es 90.
  expect_equal(lado(tipo = "doble", minimo = 1, maximo = 90, n_distintos = 80), c(0, 0))
  expect_equal(lado(tipo = "doble", minimo = 1, maximo = 999, n_distintos = 80,
                    frecuencia_moda = 20), c(0, 0.02))
  # Un logico y una fecha no tienen disfrazados.
  for (tipo in c("logico", "fecha", "fecha-hora")) {
    expect_equal(lado(tipo = tipo, n_faltantes = 100, n_distintos = 50), c(0.1, 0.1))
  }
  # Sin la cuenta de distintos no se sabe nada de las filas sin leer.
  expect_equal(lado(n_distintos = NA), c(0, 0.9))
})

test_that("el rango no se compara entre tipos distintos, y la fila de tipo lo dice", {
  sqlite <- .cdc_sqlite()
  duck <- .cdc_duckdb()
  on.exit({
    DBI::dbDisconnect(sqlite)
    DBI::dbDisconnect(duck, shutdown = TRUE)
  }, add = TRUE)
  DBI::dbExecute(sqlite, "CREATE TABLE u (id INTEGER, flag INTEGER)")
  DBI::dbExecute(duck, "CREATE TABLE u (id INTEGER, flag BOOLEAN)")
  .cdc_insertar(sqlite, "u", sprintf("(%d,%d)", 1:3, c(0L, 1L, 1L)))
  .cdc_insertar(duck, "u", sprintf("(%d,%s)", 1:3, c("false", "true", "true")))
  deriva <- .cdc_comparar(
    .cdc_dbi(sqlite, "u", .cdc_enero, muestra = 2L, orden_muestra = "id",
             metricas = .cdc_metricas),
    .cdc_dbi(duck, "u", .cdc_febrero, muestra = 2L, orden_muestra = "id",
             metricas = .cdc_metricas)
  )
  expect_false(any(deriva$aspecto == "rango" & deriva$cambio == "modificado"))
  rango <- deriva$evidencia[deriva$aspecto == "rango" & deriva$cambio == "no_comparable"]
  expect_true(grepl("flag: tipo_distinto:numero_vs_logico", rango, fixed = TRUE,
                    useBytes = TRUE))
  tipo <- deriva[deriva$aspecto == "tipo_declarado" & deriva$columna %in% "flag", ,
                 drop = FALSE]
  expect_equal(nrow(tipo), 1L)
  expect_identical(c(tipo$universo_anterior, tipo$universo_actual),
                   c("muestra", "muestra"))
  # Un entero que pasa a texto con las mismas cifras, en el mismo motor.
  DBI::dbExecute(sqlite, "CREATE TABLE a (id INTEGER, x INTEGER)")
  DBI::dbExecute(sqlite, "CREATE TABLE b (id INTEGER, x TEXT)")
  cifras <- c(rep("NULL", 2900), as.character(1:100))
  .cdc_insertar(sqlite, "a", sprintf("(%d,%s)", 1:3000, cifras))
  .cdc_insertar(sqlite, "b", sprintf("(%d,%s)", 1:3000,
                                     ifelse(cifras == "NULL", "NULL", paste0("'", cifras, "'"))))
  texto <- .cdc_comparar(
    .cdc_dbi(sqlite, "a", .cdc_enero, muestra = 100L, orden_muestra = "id",
             metricas = .cdc_metricas),
    .cdc_dbi(sqlite, "b", .cdc_febrero, muestra = 100L, orden_muestra = "id",
             metricas = .cdc_metricas)
  )
  expect_false(any(texto$aspecto == "rango" & texto$cambio == "modificado"))
  expect_true(any(grepl("x: tipo_distinto:numero_vs_texto", texto$evidencia,
                        fixed = TRUE, useBytes = TRUE)))
  expect_true(any(texto$aspecto == "tipo_declarado" & texto$columna %in% "x"))
})

test_that("la cardinalidad de un texto se compara solo con el mismo cotejamiento", {
  con <- .cdc_sqlite()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE a (id INTEGER, correo TEXT COLLATE NOCASE)")
  DBI::dbExecute(con, "CREATE TABLE b (id INTEGER, correo TEXT)")
  correos <- c("a@x", "A@x", "b@x", "B@x", "c@x", "C@x")
  .cdc_insertar(con, "a", sprintf("(%d,'%s')", 1:6, correos))
  .cdc_insertar(con, "b", sprintf("(%d,'%s')", 1:6, correos))
  nocase <- .cdc_dbi(con, "a", .cdc_enero, muestra = 3L, orden_muestra = "id",
                     metricas = .cdc_metricas)
  binario <- .cdc_dbi(con, "b", .cdc_febrero, muestra = 3L, orden_muestra = "id",
                      metricas = .cdc_metricas)
  expect_identical(nocase$resumen_tabla$meta$cotejamientos$cotejamiento[[2L]], "nocase")
  deriva <- .cdc_comparar(nocase, binario)
  expect_false(any(deriva$aspecto == "cardinalidad" & deriva$cambio == "modificado"))
  expect_true(any(grepl("correo: cotejamiento_distinto:nocase_vs_binary",
                        deriva$evidencia, fixed = TRUE, useBytes = TRUE)))
  # Con el mismo cotejamiento, un cambio real se publica.
  DBI::dbExecute(con, "CREATE TABLE c (id INTEGER, correo TEXT)")
  .cdc_insertar(con, "c", sprintf("(%d,'%s')", 1:6, rep(c("a@x", "b@x"), 3L)))
  real <- .cdc_comparar(binario, .cdc_dbi(con, "c", as.POSIXct("2026-03-01", tz = "UTC"),
                                          muestra = 3L, orden_muestra = "id",
                                          metricas = .cdc_metricas))
  fila <- real[real$aspecto == "cardinalidad" & real$columna %in% "correo", , drop = FALSE]
  expect_identical(fila$cambio, "modificado")
  expect_identical(fila$universo_actual, "tabla_completa")
})

test_that("un texto contra una fecha dice que el tipo es distinto, no el cotejamiento", {
  sqlite <- .cdc_sqlite()
  duck <- .cdc_duckdb()
  on.exit({
    DBI::dbDisconnect(sqlite)
    DBI::dbDisconnect(duck, shutdown = TRUE)
  }, add = TRUE)
  fechas <- as.character(as.Date("2020-01-01") + 0:99)
  DBI::dbExecute(sqlite, "CREATE TABLE t (id INTEGER, f TEXT)")
  DBI::dbExecute(duck, "CREATE TABLE t (id INTEGER, f DATE)")
  .cdc_insertar(sqlite, "t", sprintf("(%d,'%s')", 1:100, fechas))
  .cdc_insertar(duck, "t", sprintf("(%d, DATE '%s')", 1:100, fechas))
  deriva <- .cdc_comparar(
    .cdc_dbi(sqlite, "t", .cdc_enero, muestra = 10L, orden_muestra = "id",
             metricas = .cdc_metricas),
    .cdc_dbi(duck, "t", .cdc_febrero, muestra = 10L, orden_muestra = "id",
             metricas = .cdc_metricas)
  )
  cardinalidad <- deriva$evidencia[deriva$aspecto == "cardinalidad" &
                                     deriva$cambio == "no_comparable"]
  expect_identical(cardinalidad, "f: tipo_distinto:texto_vs_fecha")
  expect_true(all(deriva$universo_anterior[deriva$aspecto %in% c("tipo_declarado", "unidad")] ==
                    "muestra"))
})

test_that("dos muestras de la misma tabla no afirman que cambio su tipo inferido", {
  con <- .cdc_sqlite()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t (id INTEGER, orden INTEGER, x TEXT)")
  .cdc_insertar(con, "t", sprintf("(%d,%d,'%s')", 1:3000, 3001L - (1:3000),
                                  ifelse(1:3000 <= 1000, as.character(1:3000), "N/D")))
  deriva <- .cdc_comparar(
    .cdc_dbi(con, "t", .cdc_enero, muestra = 100L, orden_muestra = "id",
             metricas = .cdc_metricas),
    .cdc_dbi(con, "t", .cdc_febrero, muestra = 100L, orden_muestra = "orden",
             metricas = .cdc_metricas)
  )
  # La tabla es la misma: no es un cambio. Pero los dos tipos se dicen, que es lo
  # que hacen dos perfiles en memoria.
  tipo <- deriva[deriva$aspecto == "tipo_inferido", , drop = FALSE]
  expect_identical(tipo$columna, "x")
  expect_identical(tipo$cambio, "no_comparable")
  expect_identical(c(tipo$valor_anterior, tipo$valor_actual), c("entero", "texto"))
  # Los faltantes disfrazados se estiman en la muestra, y la fila lo dice.
  faltantes <- deriva[deriva$aspecto == "faltantes", , drop = FALSE]
  expect_true(all(faltantes$universo_actual == "mixto"))
})

test_that("comparar_equivalencia no compara dos muestras del motor independientes", {
  con <- .cdc_sqlite()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE m (id INTEGER, v INTEGER)")
  set.seed(7)
  valores <- c(rep(1L, 2700), sample(1000:1100, 300, replace = TRUE))
  .cdc_insertar(con, "m", sprintf("(%d,%d)", 1:3000, valores))
  motor <- function(fecha) {
    .cdc_dbi(con, "m", fecha, universo = "muestra_motor", muestra_motor = 300,
             muestra = 100L, orden_muestra = "id", metricas = .cdc_metricas)
  }
  uno <- motor(.cdc_enero)
  otro <- motor(.cdc_febrero)
  e <- as.data.frame(comparar_equivalencia(uno, otro, tolerancia = 0.01))
  expect_false(any(e$veredicto == "materialmente_distinto"))
  expect_true(any(e$motivo == "universo_distinto:muestras_independientes"))
  # La misma muestra contra si misma si se compara.
  mismo <- as.data.frame(comparar_equivalencia(uno, uno, tolerancia = 0))
  expect_false(any(mismo$motivo == "universo_distinto:muestras_independientes"))
})

test_that("lo que un lado no pidio o el motor no calcula se declara con su metrica", {
  con <- .cdc_sqlite()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE o1 (id INTEGER, v INTEGER)")
  DBI::dbExecute(con, "CREATE TABLE o2 (id INTEGER, v INTEGER)")
  .cdc_insertar(con, "o1", sprintf("(%d,%d)", 1:1000, 1:1000))
  .cdc_insertar(con, "o2", sprintf("(%d,%d)", 1:1000, 901:1900))
  deriva <- .cdc_comparar(
    .cdc_dbi(con, "o1", .cdc_enero, muestra = 100L, orden_muestra = "id",
             metricas = c("validos", "distintos")),
    .cdc_dbi(con, "o2", .cdc_febrero, muestra = 100L, orden_muestra = "id",
             metricas = .cdc_metricas)
  )
  rango <- deriva$evidencia[deriva$aspecto == "rango" & deriva$cambio == "no_comparable"]
  expect_true(grepl("v: estado_sql:no_solicitado_vs_calculado", rango, fixed = TRUE,
                    useBytes = TRUE))
  expect_true(grepl("`basicos`", rango, fixed = TRUE, useBytes = TRUE))
  # Una fecha guardada como texto: el motor no calcula sus extremos, y se dice.
  DBI::dbExecute(con, "CREATE TABLE f1 (id INTEGER, f TEXT)")
  DBI::dbExecute(con, "CREATE TABLE f2 (id INTEGER, f TEXT)")
  dias <- as.Date("2020-01-01") + 0:2999
  .cdc_insertar(con, "f1", sprintf("(%d,'%s')", 1:3000, as.character(dias)))
  .cdc_insertar(con, "f2", sprintf("(%d,'%s')", 1:3000,
                                   as.character(c(dias[-3000], as.Date("2044-08-22")))))
  fechas <- .cdc_comparar(
    .cdc_dbi(con, "f1", .cdc_enero, muestra = 100L, orden_muestra = "id",
             metricas = .cdc_metricas),
    .cdc_dbi(con, "f2", .cdc_febrero, muestra = 100L, orden_muestra = "id",
             metricas = .cdc_metricas)
  )
  rango <- fechas$evidencia[fechas$aspecto == "rango" & fechas$cambio == "no_comparable"]
  expect_true(grepl("f: sin_cifra_sql:el_resumen_sql_no_calcula_minimo_fecha",
                    rango, fixed = TRUE, useBytes = TRUE))
})
