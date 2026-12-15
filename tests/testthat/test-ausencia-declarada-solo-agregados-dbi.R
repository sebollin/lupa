# Con `bloque_muestra = "solo_agregados"` no se leen celdas: que un texto no
# escribe su ausencia declarada de una forma que el SQL no reconoce lo dice una
# cuenta del motor (`.dudosas_ausencia_dbi()`).

conexion_solo <- function(motor) {
  if (motor == "duckdb") {
    testthat::skip_if_not_installed("duckdb")
    DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), ":memory:")
  } else {
    testthat::skip_if_not_installed("RSQLite")
    DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  }
}

perfil_solo <- function(con, tabla, ...) {
  suppressWarnings(suppressMessages(perfilar_dbi(
    con, tabla, fecha = "2026-01-15", analizar_dependencias = FALSE, ...
  )))
}

u <- function(...) intToUtf8(c(...))

# Las celdas que podrian ser una de las declaradas, segun el motor.
candidatas_solo <- function(con, celdas, cadenas = NULL, declarados = NULL) {
  DBI::dbWriteTable(con, "celdas", data.frame(i = seq_along(celdas), x = celdas),
                    overwrite = TRUE)
  r <- DBI::dbGetQuery(con, paste(
    "SELECT i, CASE WHEN", .candidata_ausencia_dbi(con, "x", cadenas, declarados),
    "THEN 1 ELSE 0 END AS c FROM celdas ORDER BY i"
  ))
  r$c == 1
}

test_that("el predicado ancho contiene todo lo que pliega R", {
  # El borde que recorta R, los caracteres que se pliegan y los que confunden a
  # un patron.
  bordes <- c("", " ", "\t", "\n", "\v", "\f", "\r", u(0xa0), u(0x202f),
              u(0x3000), u(0x2003), u(0x2028))
  piezas <- c(letters, LETTERS, 0:9, "/", "-", ".", "%", "_", "!", "\\", "'", "*",
              "[", "]", "?", "^", " ", "\t", u(0xed), u(0xcd), u(0xf1), u(0xd1),
              u(0xdf), u(0x130), u(0x131), u(0x212a), u(0x3b1), u(0x391),
              u(0x301), u(0x1f600))
  set.seed(20260115)
  al_azar <- function(n) paste(sample(piezas, n, TRUE), collapse = "")
  fijas <- c("s/d", "S/D", u(0x76, 0x61, 0x63, 0xed, 0x6f),
             u(0x76, 0x61, 0x63, 0x69, 0x301, 0x6f), "100%", "a_b", "!", "n/a",
             "kiwi", u(0xed), u(0x301), "-", "sin dato", "d'arc", "a\\b")
  declaradas <- c(fijas, vapply(sample(1:8, 120, TRUE), al_azar, ""))
  # De cada una, celdas que se pliegan a ella y otras parecidas.
  variar <- function(cadena) {
    letras <- strsplit(cadena, "", fixed = TRUE)[[1L]]
    caja <- vapply(letras, function(l) {
      opciones <- unique(c(l, toupper(l), tolower(l), if (l %in% c("i", "I")) {
        u(0x130)
      }, if (l %in% c("k", "K")) u(0x212a)))
      opciones[[sample.int(length(opciones), 1L)]]
    }, "")
    paste0(paste(sample(bordes, 2L, TRUE), collapse = ""),
           paste(caja, collapse = ""), sample(bordes, 1L),
           if (sample(6L, 1L) == 1L) sample(piezas, 1L))
  }
  for (motor in c("duckdb", "sqlite")) {
    con <- conexion_solo(motor)
    plegadas <- 0
    for (cadena in declaradas) {
      celdas <- unique(c(cadena, replicate(25L, variar(cadena)), "otra", ""))
      en_r <- .mascara_ausencia_declarada_entrada(celdas, NULL, cadena)
      en_el_motor <- candidatas_solo(con, celdas, cadena)
      plegadas <- plegadas + sum(en_r)
      expect_true(all(en_el_motor[en_r]), info = paste(
        motor, paste(utf8ToInt(cadena), collapse = " ")
      ))
    }
    # Con una conexion de SQLite donde `LIKE` distingue mayusculas, tambien.
    if (motor == "sqlite") {
      DBI::dbExecute(con, "PRAGMA case_sensitive_like = ON")
      expect_true(all(candidatas_solo(con, c("S/D", "s/D", "S/d "), "s/d")))
    }
    # El caso tiene que existir: la mayoria de las variantes se pliega.
    expect_gt(plegadas, 2000)
    DBI::dbDisconnect(con)
  }
})

test_that("ninguna letra que se pliega a otra queda fija en el patron", {
  # Los caracteres que no son ASCII y cuya minuscula si lo es.
  codigos <- setdiff(0x80:0x2fff, 0xd800:0xdfff)
  medio <- .minusculas_para_comparar(
    paste0("a", intToUtf8(codigos, multiple = TRUE), "b")
  )
  medio <- substr(medio, 2L, nchar(medio) - 1L)
  ascii <- unique(medio[grepl("[ -~]", medio, perl = TRUE)])
  expect_true(length(ascii) > 0L)
  for (letra in unique(unlist(strsplit(ascii, "")))) {
    if (grepl("[ -~]", letra, perl = TRUE)) {
      expect_identical(.patron_ancho_cadena_dbi(letra), "%", info = letra)
    }
  }
  expect_identical(.patron_ancho_cadena_dbi("S/D"), "%s/d%")
  expect_identical(.patron_ancho_cadena_dbi(" 5%_! "), "%5!%!_!!%")
  expect_identical(
    .patron_ancho_cadena_dbi(u(0x76, 0x61, 0x63, 0xed, 0x6f)), "%vac%o%"
  )
  # Sin nada fijo no se confirma nada.
  expect_identical(.patron_ancho_cadena_dbi(u(0xed, 0xf1)), "%")
})

test_that("un centinela numerico escrito de cualquier forma es candidato", {
  formas <- c("999", " 999 ", "999.0", "9.99e2", "9.99E+2", "+999", "0999",
              "999,0", "0x3E7", "0x3e7", "\v999", u(0xa0, 0x39, 0x39, 0x39),
              "1.000,5", "1,000.5", ".5", "5.", "1e-3")
  otras <- c("calle 18 de julio 999", "hola", "", "cod-ws-12", "Montevideo")
  for (motor in c("duckdb", "sqlite")) {
    con <- conexion_solo(motor)
    candidatas <- candidatas_solo(con, c(formas, otras), declarados = 999)
    expect_true(all(candidatas[seq_along(formas)]), info = motor)
    expect_false(any(candidatas[-seq_along(formas)]), info = motor)
    for (convencion in list(NULL, "decimal_coma", "decimal_punto")) {
      en_r <- .mascara_ausencia_declarada_entrada(
        c(formas, otras), 999, NULL, convencion = convencion
      )
      expect_true(any(en_r))
      expect_true(all(candidatas[en_r]), info = motor)
    }
    # Uno que no es finito no se puede buscar por sus cifras.
    expect_true(all(candidatas_solo(con, otras, declarados = Inf)))
    DBI::dbDisconnect(con)
  }
})

test_that("solo_agregados publica la cifra de la memoria o ninguna", {
  celdas <- list(
    corriente = c("ok", "ok", "ok", "s/d", "S/D", NA),
    otra_caja = c("ok", "ok", "ok", "s/D ", "S/D", NA),
    parecida = c("ok", "ok", "ok", "s/d", "bs/da", NA),
    sin_ninguna = c("ok", "ok", "ok", "x", "y", NA)
  )
  for (motor in c("duckdb", "sqlite")) for (caso in names(celdas)) {
    con <- conexion_solo(motor)
    d <- data.frame(k = celdas[[caso]], x = c(1, 2, 4, 9, 11, 13))
    DBI::dbWriteTable(con, "t", d)
    for (regla in list(~ k == "ok", ~ is.na(k))) {
      info <- paste(motor, caso, deparse(regla))
      argumentos <- list(cadenas_ausencia = list(k = "s/d"),
                         aplicabilidad = list(x = regla))
      memoria <- suppressWarnings(do.call(perfilar, c(
        list(d, fecha = "2026-01-15", analizar_dependencias = FALSE), argumentos
      )))
      leer <- function(...) do.call(perfil_solo, c(
        list(con, "t", bloque_muestra = "solo_agregados"), list(...)
      ))$resumen_tabla
      r <- do.call(leer, argumentos)
      fila <- r$columnas[2, ]
      duplicadas <- r$meta$duplicados_exactos
      confirma <- caso %in% c("corriente", "sin_ninguna")
      estado <- r$sql$estado[r$sql$columna == "x" & r$sql$metrica == "media"]
      if (confirma) {
        for (campo in c("n_aplicables", "n_faltantes", "media", "maximo",
                        "n_distintos")) {
          expect_equal(as.numeric(fila[[campo]]),
                       as.numeric(memoria$columnas[[campo]][2]),
                       info = paste(info, campo))
        }
        expect_equal(as.numeric(duplicadas$filas_duplicadas),
                     as.numeric(memoria$general$filas_duplicadas), info = info)
      } else {
        expect_true(is.na(fila$media) && is.na(fila$n_aplicables), info = info)
        expect_identical(estado, "no_disponible", info = info)
        expect_identical(duplicadas$estado, "no_disponible", info = info)
        expect_match(duplicadas$motivo, "escrita de otra forma", fixed = TRUE)
      }
      # La cuenta va en un lote que ya se manda, y no se lee ninguna celda.
      directo <- leer(aplicabilidad = argumentos$aplicabilidad)
      expect_identical(r$meta$consultas$conciliacion$estado, "conciliado")
      expect_identical(
        as.numeric(r$meta$consultas$emitidas),
        as.numeric(directo$meta$consultas$emitidas) - !confirma, info = info
      )
    }
    DBI::dbDisconnect(con)
  }
})
