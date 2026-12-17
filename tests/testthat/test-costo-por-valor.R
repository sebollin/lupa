# Trabajo que se hacia una vez por valor y se hace una vez por columna. Cada
# prueba fija que el resultado es el mismo y que el trabajo no vuelve.

test_that("el texto de un integer64 para clasificar es el de cada valor por separado", {
  skip_if_not_installed("bit64")
  valores <- bit64::as.integer64(c(
    "0", "1", "-1", "999", "100000", "1000000", "10000000000",
    "123456789012345678", "9007199254740993", "-9007199254740993",
    "9223372036854775807", "-9223372036854775807", NA
  ))
  uno_a_uno <- trimws(vapply(
    seq_along(valores), function(i) .formatear_numero_publicado(valores[[i]]),
    character(1L)
  ))
  for (opciones in list(list(), list(scipen = 99, digits = 3),
                        list(OutDec = ","))) {
    anteriores <- options(opciones)
    textos <- .textos_para_clasificacion_personal(valores)
    options(anteriores)
    expect_identical(textos, uno_a_uno)
  }
  expect_identical(textos[[9L]], "9007199254740993")
  expect_identical(
    .textos_para_clasificacion_personal(valores[0L]), character()
  )
})

test_that("ninguna forma de fecha con separadores queda afuera del filtro previo", {
  formas <- .especificaciones_fecha()
  formas <- formas[!startsWith(formas$formato, "%Y%m%d"), , drop = FALSE]
  expect_gt(nrow(formas), 100L)
  instantes <- as.POSIXct(
    c("1999-12-31 23:59:07", "2003-01-02 04:05:06", "2024-10-11 12:13:14"),
    tz = "UTC"
  )
  for (i in seq_len(nrow(formas))) {
    formato <- gsub("%OS", "%OS2", formas$formato[[i]], fixed = TRUE)
    formato <- gsub("%z", "+03:00", formato, fixed = TRUE)
    textos <- format(instantes, formato, tz = "UTC")
    textos <- unique(c(textos, gsub("(^|[-/.])0([0-9])", "\\1\\2", textos)))
    textos <- textos[grepl(
      formas$expresion[[i]], textos, perl = TRUE, useBytes = TRUE
    )]
    expect_gt(length(textos), 0L)
    expect_true(
      all(grepl(.EXPRESION_POSIBLE_FECHA, textos, perl = TRUE,
                useBytes = TRUE)),
      info = formas$formato[[i]]
    )
  }
  # Y los numeros escritos como texto no pasan.
  expect_false(any(grepl(
    .EXPRESION_POSIBLE_FECHA,
    c("12345678", "1234.56", "0.25", "12,5", "-3", "1.234,56", "45-6-"),
    perl = TRUE, useBytes = TRUE
  )))
})

test_that("una fecha imposible escrita en otro formato que la columna se sigue viendo", {
  fechas <- format(as.Date("2020-01-01") + 0:199)
  x <- c(fechas, "31/02/2020", "2021-13-01", "1234.56", "20220230")
  r <- .temporales_imposibles(x, "fecha", detectar_formatos_fecha(x), "alta")
  expect_identical(r$indices, c(201L, 202L))
})

test_that("los verificadores del paquete se abrevian y los de quien lo usa ven la columna", {
  digito <- function(base) {
    cifras <- matrix(
      as.integer(strsplit(paste(base, collapse = ""), "")[[1L]]), nrow = 7L
    )
    (10L - colSums(cifras * c(2L, 9L, 8L, 7L, 6L, 3L, 4L)) %% 10L) %% 10L
  }
  base <- sprintf("%07d", 1234567L + 37L * (0:399))
  documentos <- paste0(base, digito(base))
  malos <- c(5L, 90L, 211L)
  documentos[malos] <- paste0(
    base[malos], (digito(base[malos]) + 1L) %% 10L
  )
  clasificacion <- data.frame(
    columna = "documento", tipo = "documento_identidad",
    stringsAsFactors = FALSE
  )
  attr(clasificacion, "validador_por_columna") <- c(documento = "ci_uy")
  invalidos <- function(otro) {
    h <- .hallazgos_verificador_personal(
      clasificacion, data.frame(documento = documentos, stringsAsFactors = FALSE),
      "documento", list(ci_uy = validar_ci_uy, otro = otro)
    )
    if (length(h)) h[[1L]]$n_afectados else 0
  }
  expect_true(.verificador_por_valor(validar_ci_uy))
  expect_true(all(vapply(validadores_uruguay(), .verificador_por_valor, NA)))
  expect_false(.verificador_por_valor(function(x) rep(TRUE, length(x))))
  expect_false(.verificador_por_valor(is.na))

  largos <- integer()
  expect_identical(invalidos(function(x) {
    largos <<- c(largos, length(x))
    rep(FALSE, length(x))
  }), 3)
  expect_identical(unique(largos), 400L)
  # Uno que cumple otro verificador no se acusa, tampoco si ese mira la posicion
  # o los demas valores.
  expect_identical(invalidos(function(x) x %in% documentos[[malos[[1L]]]]), 2)
  expect_identical(invalidos(function(x) seq_along(x) == 90L), 2)
  expect_identical(invalidos(function(x) seq_along(x) <= length(x) / 2), 1)
})

test_that("el atajo de una columna ASCII no confunde lo que no lo es", {
  con_marca <- function(bytes, marca) {
    x <- rawToChar(as.raw(bytes))
    Encoding(x) <- marca
    x
  }
  no_ascii <- list(
    utf8 = con_marca(c(0x61, 0xc3, 0xb1), "UTF-8"),
    sin_marca = con_marca(c(0x61, 0xc3, 0xb1), "unknown"),
    latin1 = con_marca(c(0x61, 0xf1), "latin1"),
    # Windows-1252 no define este byte y la conversion da el texto `<81>`.
    latin1_sin_caracter = con_marca(0x81, "latin1"),
    bytes = con_marca(c(0x61, 0xc3, 0xb1), "bytes"),
    invalido = con_marca(c(0x61, 0xff), "unknown"),
    cuatro_bytes = con_marca(c(0xf0, 0x9f, 0x98, 0x80), "UTF-8")
  )
  for (caso in names(no_ascii)) {
    x <- c("abc", "", NA, no_ascii[[caso]], "z")
    expect_false(.todo_ascii(x), info = caso)
    expect_identical(.no_ascii(x), c(FALSE, FALSE, FALSE, TRUE, FALSE),
                     info = caso)
    expect_false(.es_ascii(x), info = caso)
  }
  ascii <- c("abc", "", NA, "a\tb", "z")
  expect_identical(.todo_ascii(ascii), isTRUE(l10n_info()[["UTF-8"]]))
  expect_identical(.no_ascii(ascii), rep(FALSE, 5L))
  expect_identical(.texto_para_operar(ascii), ascii)
  expect_identical(.texto_analizable(ascii)$valores, ascii)
  expect_identical(.texto_analizable(ascii)$invalidos, rep(FALSE, 5L))
  expect_false(.todo_ascii(1:3))
})
