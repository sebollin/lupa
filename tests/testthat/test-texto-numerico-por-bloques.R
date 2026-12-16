# Las magnitudes de una columna de texto con numeros y `cadenas_ausencia`, por
# `bloque_filas`: salian `no_aplica` con "La columna no es numerica" donde `perfilar()`
# y el resumen sin bloques las publican. Los bloques ya reunen los valores distintos
# con sus filas, y con eso alcanza.
testthat::skip_on_cran()

.tnb_magnitudes <- c("minimo", "maximo", "media", "mediana", "desvio", "n_ceros",
                     "n_negativos")
.tnb_callar <- function(expr) suppressWarnings(suppressMessages(expr))

.tnb_datos <- function(n = 60L) {
  de <- function(x) rep_len(x, n)
  data.frame(
    id = seq_len(n),
    punto = de(c(sprintf("%.2f", seq(-5, 90, length.out = 58)), "S/D", "0.00")),
    coma = de(c("1,5", "2,25", "-3,75", "S/D", "10,00")),
    miles = de(c("1.234,56", "2.345,67", "S/D", "12,5")),
    entero = de(c(as.character(-3:20), "S/D", NA)),
    ancho = de(c("9007199254740993", "9007199254740995", "S/D", "12")),
    nombre = de(c("Ana", "Luis", "S/D", "Eva", "7")),
    casi = c(as.character(1:47), rep("x", n - 47L)),
    justo = c(as.character(1:48), rep("x", n - 48L)),
    ausente = de("S/D"), centinela = de(c("1", "2", "999", "S/D", "3")),
    stringsAsFactors = FALSE
  )
}

.tnb_cifras <- function(columnas, campo) {
  x <- columnas[columnas$columna == campo, .tnb_magnitudes]
  vapply(x, function(v) as.numeric(v[[1L]]), numeric(1L))
}

# Las cifras de cada columna, las de `perfilar()` sobre la misma tabla.
.tnb_memoria <- function(datos, declaradas) .tnb_callar(do.call(
  perfilar, c(list(datos, fecha = "2026-01-15"), declaradas)
))$columnas

.tnb_comparar <- function(con, tabla, datos, declaradas, info, ...,
                          memoria = .tnb_memoria(datos, declaradas)) {
  r <- .tnb_callar(do.call(perfilar_dbi, c(
    list(con, tabla, fecha = "2026-01-15", bloque_filas = 7L), declaradas, list(...)
  )))$resumen_tabla
  for (campo in names(datos)[-1L]) {
    expect_equal(.tnb_cifras(r$columnas, campo), .tnb_cifras(memoria, campo),
                 tolerance = 1e-14, info = paste(info, campo))
  }
  # Los excluidos, con centinelas declarados -sin ellos esta via no los publica-:
  # los del resumen sin bloques, que no los cuenta donde no hay magnitudes.
  if (!is.null(declaradas$sentinelas_numericos)) {
    sin <- .tnb_callar(do.call(
      perfilar_dbi, c(list(con, tabla, fecha = "2026-01-15"), declaradas)
    ))$resumen_tabla$columnas
    expect_equal(r$columnas$n_valores_excluidos_resumen,
                 sin$n_valores_excluidos_resumen, info = info)
  }
  expect_false("divergencia" %in% r$cobertura$estado, info = info)
  r
}

test_that("por bloques, las magnitudes de un texto con numeros son las de `perfilar()`", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  datos <- .tnb_datos()
  DBI::dbWriteTable(con, "t", datos)
  declaradas <- list(
    todas = list(cadenas_ausencia = "S/D"),
    centinela = list(cadenas_ausencia = "S/D", sentinelas_numericos = c(999, 5)),
    regla = list(cadenas_ausencia = "S/D", aplicabilidad = list(punto = ~ id > 10)),
    opcional = list(cadenas_ausencia = "S/D", columnas_opcionales = "coma")
  )
  memoria <- .tnb_memoria(datos, declaradas$todas)
  r <- .tnb_comparar(con, "t", datos, declaradas$todas, "entera", memoria = memoria)
  # Los valores distintos alcanzan aunque la muestra sea una parte, o no haya.
  .tnb_comparar(con, "t", datos, declaradas$todas, "parte", muestra = 20,
                memoria = memoria)
  for (caso in names(declaradas)) .tnb_comparar(
    con, "t", datos, declaradas[[caso]], caso, bloque_muestra = "solo_agregados"
  )
  sql <- r$sql[r$sql$columna == "coma" & r$sql$metrica %in% .tnb_magnitudes, ]
  expect_identical(unique(sql$estado), "calculado")
  expect_identical(unique(sql$metodo), "texto_numerico")
  sql <- r$sql[r$sql$columna == "nombre" & r$sql$metrica == "media", ]
  expect_identical(sql$estado, "no_aplica")
})

test_that("no hay mas consultas, y lo privado y lo no pedido siguen igual", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  datos <- .tnb_datos()[c("id", "coma", "nombre")]
  DBI::dbWriteTable(con, "t", datos)
  perfil <- function(...) .tnb_callar(perfilar_dbi(
    con, "t", fecha = "2026-01-15", bloque_filas = 7L, ...
  ))$resumen_tabla
  con_cadenas <- perfil(cadenas_ausencia = "S/D")$meta$consultas
  expect_identical(con_cadenas$emitidas, perfil()$meta$consultas$emitidas)
  expect_identical(con_cadenas$conciliacion$estado, "conciliado")
  estado <- function(r, metrica) {
    r$sql$estado[r$sql$columna == "coma" & r$sql$metrica == metrica]
  }
  privado <- perfil(cadenas_ausencia = "S/D", incluir_valores = FALSE)
  expect_identical(estado(privado, "maximo"), "omitido_por_privacidad")
  expect_identical(estado(privado, "media"), "calculado")
  expect_true(is.na(privado$columnas$maximo[privado$columnas$columna == "coma"]))
  # Sin una cadena declarada la columna tambien las da, si se lee como numero.
  expect_identical(estado(perfil(), "media"), "calculado")
})

test_that("sin todos los valores distintos, la muestra entera o el motivo", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  datos <- .tnb_datos()[c("id", "punto", "coma", "nombre")]
  DBI::dbWriteTable(con, "t", datos)
  # Un tope que no deja completar el mapa, y sin pedir nada que lo arme.
  for (via in list(list(max_bytes_procesamiento = 3000), list(metricas = "basicos"))) {
    pedir <- function(...) .tnb_callar(do.call(perfilar_dbi, c(list(
      con, "t", fecha = "2026-01-15", bloque_filas = 7L, cadenas_ausencia = "S/D"
    ), via, list(...))))$resumen_tabla
    entera <- pedir()
    memoria <- .tnb_callar(perfilar(datos, cadenas_ausencia = "S/D"))$columnas
    for (campo in c("punto", "coma")) expect_equal(
      .tnb_cifras(entera$columnas, campo)[c("minimo", "maximo", "media")],
      .tnb_cifras(memoria, campo)[c("minimo", "maximo", "media")], info = names(via)
    )
    estado <- function(r, campo) {
      r$sql[r$sql$columna == campo & r$sql$metrica == "media", c("estado", "motivo")]
    }
    expect_identical(estado(entera, "nombre")$estado, "no_aplica", info = names(via))
    parte <- pedir(muestra = 20)
    expect_identical(estado(parte, "punto")$estado, "no_disponible", info = names(via))
    expect_match(estado(parte, "punto")$motivo, "no guard", info = names(via))
    expect_false(any(grepl("no es num", estado(parte, "punto")$motivo)), info = names(via))
    expect_true(is.na(parte$columnas$media[parte$columnas$columna == "punto"]))
    # Un texto comun no: la muestra alcanza para no anunciarlo como pendiente.
    expect_identical(estado(parte, "nombre")$estado, "no_aplica", info = names(via))
    expect_match(estado(parte, "nombre")$motivo, "la muestra no la lee", info = names(via))
    cobertura <- parte$cobertura[parte$cobertura$elemento %in% "punto", ]
    expect_true("no_disponible" %in% cobertura$estado, info = names(via))
  }
})

test_that("en los servidores, las magnitudes por bloques son las de `perfilar()`", {
  datos <- .tnb_datos()
  memoria <- NULL
  for (motor in c("pg", "pg93", "mysql", "mariadb", "mssql")) {
    .mlo_con_tablas(motor, "lupa_tnb", function(con) {
      if (is.null(memoria)) {
        memoria <<- .tnb_memoria(datos, list(cadenas_ausencia = "S/D"))
      }
      textos <- names(datos)[-1L]
      .mlo_callar(DBI::dbExecute(con, paste0(
        "CREATE TABLE lupa_tnb (id INT NOT NULL PRIMARY KEY, ",
        paste(textos, "VARCHAR(40)", collapse = ", "), ")"
      )))
      celdas <- vapply(datos[textos], function(x) {
        ifelse(is.na(x), "NULL", paste0("'", x, "'"))
      }, character(nrow(datos)))
      .mlo_callar(DBI::dbExecute(con, paste0("INSERT INTO lupa_tnb VALUES ", paste0(
        "(", datos$id, ", ", apply(celdas, 1L, paste, collapse = ", "), ")",
        collapse = ", "
      ))))
      .tnb_comparar(con, "lupa_tnb", datos, list(cadenas_ausencia = "S/D"), motor,
                    muestra = 20, memoria = memoria)
    })
  }
})

test_that("por bloques, la proteccion tapa tambien las magnitudes de un texto", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # Cedulas con su digito verificador, y un importe declarado personal.
  base <- 1234567 + 31337 * (1:29)
  digito <- vapply(base, function(x) {
    (10 - sum(as.integer(strsplit(as.character(x), "")[[1L]]) * c(2, 9, 8, 7, 6, 3, 4)) %% 10) %% 10
  }, numeric(1L))
  cedula <- paste0(base, digito)
  DBI::dbWriteTable(con, "t", data.frame(
    id = 1:30, cedula = c(cedula, "S/D"), importe = c(sprintf("%d.5", 70001:70029), "S/D")
  ))
  for (via in list(list(), list(muestra = 10), list(bloque_muestra = "solo_agregados"))) {
    r <- .tnb_callar(do.call(perfilar_dbi, c(list(
      con, "t", bloque_filas = 7L, cadenas_ausencia = "S/D",
      proteger_datos_personales = TRUE, columnas_personales = "importe"
    ), via)))
    columnas <- r$resumen_tabla$columnas
    expect_true(all(is.na(unlist(columnas[-1L, c("minimo", "maximo", "mediana")]))),
                info = names(via))
    texto <- paste(utils::capture.output(utils::str(
      unclass(r), vec.len = 1e5, nchar.max = 1e5, list.len = 1e5
    )), collapse = "\n")
    visibles <- vapply(c(cedula, "70001.5", "70029.5"), grepl, logical(1L), x = texto,
                       fixed = TRUE, useBytes = TRUE)
    expect_false(any(visibles), info = names(via))
  }
})
