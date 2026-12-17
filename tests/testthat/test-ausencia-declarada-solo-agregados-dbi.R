# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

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
      # Un texto con un byte nulo se entrega cortado: lo que sigue no se lee.
      DBI::dbExecute(con, paste(
        "CREATE TABLE cortadas AS SELECT 's/d' || char(0) || 'z' AS c,",
        "'-999' || char(0) || 'z' AS n"
      ))
      cortadas <- DBI::dbGetQuery(con, paste(
        "SELECT c, n,", .candidata_ausencia_dbi(con, "c", "s/d", NULL), "AS uno,",
        .candidata_ausencia_dbi(con, "n", NULL, -999), "AS otro FROM cortadas"
      ))
      expect_identical(unlist(cortadas, use.names = FALSE),
                       c("s/d", "-999", "1", "1"))
    }
    # El caso tiene que existir: la mayoria de las variantes se pliega.
    expect_gt(plegadas, 2000)
    DBI::dbDisconnect(con)
  }
})

test_that("el pliegue no quita ni cambia ningun caracter ASCII visible", {
  # Es en lo que se apoya el predicado: cada caracter de Unicode, en el medio de
  # un texto. U+FFFE y U+FFFF no son caracteres.
  codigos <- setdiff(seq_len(0x10ffff), c(0xd800:0xdfff, 0xfffe, 0xffff))
  if (!identical(Sys.getenv("NOT_CRAN"), "true")) {
    codigos <- codigos[codigos < 0x3000]
  }
  centro <- u(0x4e2d)
  medio <- .minusculas_para_comparar(
    paste0(centro, intToUtf8(codigos, multiple = TRUE), centro)
  )
  medio <- substr(medio, 2L, nchar(medio) - 1L)
  visible <- codigos > 0x20 & codigos < 0x7f
  expect_identical(
    medio[visible],
    chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz",
           intToUtf8(codigos[visible], multiple = TRUE))
  )
  # Uno que no es ASCII solo puede dar una letra de las que el predicado no
  # exige.
  otras <- gsub("[^!-~]", "", medio[codigos > 0x7f], perl = TRUE)
  expect_setequal(setdiff(unique(otras), ""), "i")
  partes <- .partes_cadena_ausencia_dbi("Kiwi 5%")
  expect_identical(partes$patron, "%k%w% %5%!%%")
  expect_identical(partes$visibles, c("k", "i", "w", "5", "%"))
  expect_identical(partes$veces, c(1L, 2L, 1L, 1L, 1L))
  expect_identical(partes$opcional, c(FALSE, TRUE, FALSE, FALSE, FALSE))
})

test_that("un centinela numerico escrito de cualquier forma es candidato", {
  # Todas las escrituras de cada numero: ceros, separadores, miles, exponente,
  # signo y blancos. Las que lee `perfilar()` con alguna convencion tienen que
  # estar entre las candidatas.
  escrituras <- function(valor) {
    base <- format(abs(valor), scientific = FALSE, digits = 15L, trim = TRUE)
    if (!grepl(".", base, fixed = TRUE)) base <- paste0(base, ".")
    entera <- sub("[.].*$", "", base)
    fraccion <- sub("^.*[.]", "", base)
    cifras <- paste0(entera, fraccion)
    miles <- function(x, marca) {
      gsub("(?<=[0-9])(?=(?:[0-9]{3})+$)", marca, x, perl = TRUE)
    }
    enteras <- unique(c(entera, paste0("0", entera), paste0("00", entera),
                        miles(entera, "."), miles(entera, ","),
                        if (entera == "0") ""))
    fracciones <- unique(paste0(fraccion, c("", "0", "00", "000")))
    cuerpos <- as.vector(outer(enteras, fracciones, function(a, b) {
      ifelse(nzchar(b), paste0(a, ".", b), a)
    }))
    cuerpos <- c(cuerpos, as.vector(outer(enteras, fracciones, function(a, b) {
      ifelse(nzchar(b), paste0(a, ",", b), a)
    })))
    # El punto corrido, con su exponente.
    largo <- nchar(entera)
    corridos <- unlist(lapply(0:nchar(cifras), function(p) {
      cuerpo <- paste0(substr(cifras, 1L, p), ".", substring(cifras, p + 1L))
      exponente <- largo - p
      c(paste0(cuerpo, "e", exponente), paste0(cuerpo, "E+0", exponente),
        paste0(sub(".", ",", cuerpo, fixed = TRUE), "e", exponente))
    }))
    cuerpos <- unique(c(cuerpos, corridos, paste0(cifras, "e0")))
    signos <- if (valor < 0) "-" else c("", "+")
    textos <- as.vector(outer(signos, cuerpos, paste0))
    unique(c(textos, paste0(" ", textos, " "), paste0("\t", textos),
             paste0(u(0xa0), textos), paste0(textos, u(0x202f))))
  }
  valores <- c(999, -999, 99, -9, 0, 990, 1000, 1e6, -1234567, 99.5, -0.5, 0.1,
               100200, 1e-3, 99.99, 123456789012345, 2^53, 1e20)
  for (motor in c("duckdb", "sqlite")) {
    con <- conexion_solo(motor)
    for (valor in valores) {
      textos <- escrituras(valor)
      candidatas <- candidatas_solo(con, textos, declarados = valor)
      for (convencion in list(NULL, "decimal_coma", "decimal_punto", "ambigua")) {
        en_r <- .mascara_ausencia_declarada_entrada(
          textos, valor, NULL, convencion = convencion
        )
        expect_true(any(en_r))
        expect_identical(textos[en_r & !candidatas], character(),
                         info = paste(motor, valor, convencion))
      }
    }
    # Uno que no es finito no se puede buscar por sus cifras.
    expect_true(all(candidatas_solo(con, "hola", declarados = Inf)))
    DBI::dbDisconnect(con)
  }
})

test_that("las columnas corrientes no tienen candidatas", {
  nombres <- c("Ana", "Mariana", "Fernando", "Juana N.", "Andrea Nadal",
               "Nandu", "Anna", "ana mar\u00eda")
  codigos <- c("A-10", "A-999", "cod-ws-12", "999-A", "B999", "10/999", "#999",
               "2026-01-15", "15/01/2026", "10:30", "2901 1234", "2901-1236",
               "+598 2 901 12 34", "099 123 456", "1.234.567-8", "calle 999")
  numeros <- c("10", "20", "1999", "9990", "99", "1.5", "-10", "3,75", "0.999",
               "1.234,50", "29011234", "0", "9.99", "99.9")
  for (motor in c("duckdb", "sqlite")) {
    con <- conexion_solo(motor)
    ninguna <- function(celdas, ...) {
      expect_identical(celdas[candidatas_solo(con, celdas, ...)], character(),
                       info = motor)
    }
    for (cadena in c("NA", "ND", "n/a", "N", "S/D", "no", "sin dato")) {
      ninguna(c(nombres, codigos, numeros, "dptos/dir", "s/d.", "s//d", "norte",
                "no se", "sin datos"), cadena)
    }
    ninguna(c(nombres, codigos, "lun-vie", "--", "---", "a-b"), "-")
    for (valor in c(-999, 999, -99, 9999)) {
      celdas <- c(nombres, codigos, numeros, "999 999", "9 99", "0x3E7")
      ninguna(setdiff(celdas, if (valor == 999) "9990" else
        if (valor == 99) c("99") else character()), declarados = valor)
    }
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
      # `bs/da` no puede ser `s/d`: tiene letras de mas.
      confirma <- caso != "otra_caja"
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
