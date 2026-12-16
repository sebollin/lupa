# Una regla de `aplicabilidad` en el resumen SQL de un servidor: la tabla y la
# comprobacion contra `perfilar()`, comunes a todos los motores.

# Textos que solo se separan por lo que un cotejamiento comun no mira: la caja,
# el acento y los blancos del final.
# `w` trae dos vecinos de 2^53, que un doble junta; `ac` es un logico, que MySQL y
# MariaDB guardan como entero.
.rgs_datos <- function() {
  datos <- data.frame(
    g = c("a", "A", "\u00e1", "a ", "", NA, "S/D", "a", "b", " s/d\t", "\u00e1",
          "a", "x'y", "c\\d", "S/\tD", "a", "a ", ""),
    ac = rep(c(TRUE, FALSE, TRUE, NA, FALSE, TRUE), 3),
    n = c(1, 2, -9, NA, 5, 1, 2, 3, -9, 4, 6, 7, 1, 2, 3, 8, 2, 9),
    x = c(10, 20, 20, 40, 5, 60, 0, -9, 90, 100, 20, 10, 10, NA, 7, 33, 45, 6),
    stringsAsFactors = FALSE
  )
  datos$w <- bit64::as.integer64(c(
    "3", "4", NA, "3", "5", "9007199254740992", "9007199254740993", "5", "6",
    "3", "4", "9007199254740993", "6", "3", NA, "9007199254740992", "3", "5"
  ))
  datos
}

.rgs_reglas <- function() {
  valor <- "\u00e1"
  list(
    minuscula = ~ g == "a", distinta = ~ g != "a", acento = ~ g == valor,
    blanco_final = ~ g == "a ", vacio = ~ g == "",
    lista = ~ g %in% c("A", "x'y", "c\\d"), con_na = ~ g %in% c("b", NA),
    combinada = ~ (g == "a" | n > 4) & !is.na(n), numero = ~ n >= 2,
    entero_ancho = ~ w == 3, rango_ancho = ~ !(w > 4),
    vecino = ~ w == 9007199254740992, desde_vecino = ~ w > 9007199254740992,
    logico = ~ ac == TRUE, logico_numero = ~ ac == 1, logico_no = ~ !ac,
    logico_lista = ~ ac %in% c(0, 2), logico_orden = ~ ac >= 1,
    logico_y = ~ ac & n > 1, constante = ~ NA, constante_o = ~ NA | n > 2
  )
}

.RGS_CAMPOS <- c(
  "n_aplicables", "n_no_aplica", "n_aplicabilidad_indeterminada",
  "n_faltantes", "n_distintos", "frecuencia_moda", "minimo", "maximo", "media",
  "mediana", "desvio", "n_ceros", "n_negativos", "n_valores_excluidos_resumen"
)

# `literal` escribe un texto en el SQL del motor; `tipo_texto`, el de la columna.
.rgs_crear <- function(con, tabla, tipo_texto, tipo_doble, literal,
                       tipo_logico) {
  testthat::skip_if_not_installed("bit64")
  datos <- .rgs_datos()
  numero <- function(v) ifelse(is.na(v), "NULL", format(v, trim = TRUE))
  ancho <- as.character(datos$w)
  ancho[is.na(ancho)] <- "NULL"
  logico <- if (identical(tipo_logico, "BOOLEAN")) as.character(datos$ac) else
    as.character(as.integer(datos$ac))
  logico[is.na(logico)] <- "NULL"
  DBI::dbExecute(con, paste0(
    "CREATE TABLE ", tabla, " (g ", tipo_texto, ", w BIGINT, ac ", tipo_logico,
    ", n INTEGER, x ", tipo_doble, ")"
  ))
  textos <- vapply(datos$g, function(v) if (is.na(v)) "NULL" else literal(v),
                   character(1L), USE.NAMES = FALSE)
  DBI::dbExecute(con, paste0(
    "INSERT INTO ", tabla, " VALUES ",
    paste0("(", textos, ", ", ancho, ", ", logico, ", ", numero(datos$n), ", ", numero(datos$x), ")",
           collapse = ", ")
  ))
  invisible(datos)
}

# La muestra es de tres filas: ninguna cifra puede salir de ella.
.rgs_comprobar <- function(con, tabla) {
  datos <- .rgs_datos()
  reglas <- .rgs_reglas()
  politicas <- list(
    sin_declarar = list(),
    declarada = list(sentinelas_numericos = -9, cadenas_ausencia = "S/D")
  )
  callar <- function(expr) suppressWarnings(suppressMessages(expr))
  for (politica in names(politicas)) for (nombre in names(reglas)) {
    caso <- paste(politica, nombre)
    argumentos <- c(
      list(aplicabilidad = list(x = reglas[[nombre]]),
           analizar_dependencias = FALSE),
      politicas[[politica]]
    )
    memoria <- callar(do.call(perfilar, c(list(datos), argumentos)))$columnas
    r <- callar(do.call(
      perfilar_dbi, c(list(con, tabla, muestra = 3), argumentos)
    ))$resumen_tabla
    testthat::expect_identical(
      r$meta$politica_ausencia$aplicabilidad, "x", info = caso
    )
    testthat::expect_identical(
      nrow(r$meta$politica_ausencia$sin_aplicar), 0L, info = caso
    )
    testthat::expect_identical(
      r$meta$consultas$conciliacion$estado, "conciliado", info = caso
    )
    fila <- r$columnas[r$columnas$columna == "x", , drop = FALSE]
    espera <- memoria[memoria$columna == "x", , drop = FALSE]
    for (campo in .RGS_CAMPOS) {
      testthat::expect_equal(
        as.numeric(fila[[campo]]), as.numeric(espera[[campo]]),
        info = paste(caso, campo)
      )
    }
    # Los disfrazados los cuenta el motor dentro de la regla, tambien si lee un
    # texto con ausencia declarada.
    testthat::expect_equal(
      as.numeric(fila$n_faltantes_disfrazados),
      as.numeric(espera$n_faltantes_disfrazados),
      info = paste(caso, "disfrazados")
    )
  }
}

# La regla que ningun motor traduce: con la muestra entera, las cifras de
# `perfilar()`; con una parte, ninguna. Y los tipos cuyas cifras pueden salir de
# la muestra: sobre valores vecinos, las mismas que da el motor.
.rgs_comprobar_sin_traducir <- function(con, tabla) {
  datos <- .rgs_datos()
  argumentos <- list(aplicabilidad = list(x = ~ nchar(g) == 1),
                     analizar_dependencias = FALSE)
  callar <- function(expr) suppressWarnings(suppressMessages(expr))
  espera <- callar(do.call(perfilar, c(list(datos), argumentos)))$columnas
  espera <- espera[espera$columna == "x", , drop = FALSE]
  for (muestra in c(Inf, 3)) {
    r <- callar(do.call(
      perfilar_dbi, c(list(con, tabla, muestra = muestra), argumentos)
    ))$resumen_tabla
    fila <- r$columnas[r$columnas$columna == "x", , drop = FALSE]
    for (campo in .RGS_CAMPOS) {
      testthat::expect_equal(
        as.numeric(fila[[campo]]),
        if (is.finite(muestra)) NA_real_ else as.numeric(espera[[campo]]),
        info = paste(muestra, campo)
      )
    }
    testthat::expect_identical(
      "x::aplicabilidad" %in% r$cobertura$elemento, is.finite(muestra)
    )
  }
}

.rgs_comprobar_tipos <- function(con, tabla, vecinos) {
  callar <- function(expr) suppressWarnings(suppressMessages(expr))
  numero <- function(x) suppressWarnings(as.numeric(x))
  for (tipo in names(vecinos)) {
    valores <- vecinos[[tipo]]
    try(DBI::dbExecute(con, paste("DROP TABLE", tabla)), silent = TRUE)
    DBI::dbExecute(con, paste0("CREATE TABLE ", tabla, " (x ", tipo, ")"))
    DBI::dbExecute(con, paste0(
      "INSERT INTO ", tabla, " VALUES ",
      paste0("(", c(valores, valores[[1L]], "NULL"), ")", collapse = ", ")
    ))
    r <- callar(perfilar_dbi(con, tabla, analizar_dependencias = FALSE))
    motor <- r$resumen_tabla$columnas
    muestra <- r$perfil_muestra$columnas
    testthat::expect_equal(motor$n_distintos, length(valores), info = tipo)
    for (campo in c("n_distintos", "frecuencia_moda", "minimo", "maximo",
                    "media", "mediana", "desvio")) {
      # El desvio de una fecha no lo publica el resumen.
      if (is.null(muestra[[campo]]) || is.na(muestra[[campo]]) ||
          is.na(motor[[campo]])) next
      testthat::expect_equal(numero(muestra[[campo]]), numero(motor[[campo]]),
                             tolerance = 1e-12, info = paste(tipo, campo))
    }
  }
}

# Un centinela y su vecino mas alla de 2^53, donde el doble los junta; la lista
# por omision, y una numeracion densa que la apaga. La muestra es de una fila:
# cuenta el motor.
.rgs_comprobar_ancho <- function(con, tabla, tipo) {
  leer <- function(valores, ...) {
    try(DBI::dbExecute(con, paste("DROP TABLE", tabla)), silent = TRUE)
    DBI::dbExecute(con, paste0("CREATE TABLE ", tabla, " (x ", tipo, ")"))
    DBI::dbExecute(con, paste0("INSERT INTO ", tabla, " VALUES ",
                               paste0("(", valores, ")", collapse = ", ")))
    r <- suppressWarnings(suppressMessages(perfilar_dbi(
      con, tabla, analizar_dependencias = FALSE, muestra = 1, ...
    )))$resumen_tabla$columnas
    as.numeric(c(r$n_faltantes_disfrazados, r$n_valores_excluidos_resumen))
  }
  vecinos <- c("9007199254740992", "9007199254740993", "9007199254740993", "5", "7")
  testthat::expect_equal(leer(vecinos, sentinelas_numericos = 2^53), c(1, 1),
                         info = tipo)
  testthat::expect_equal(leer(c(1:60, rep(999, 6))), c(6, 0), info = tipo)
  testthat::expect_equal(leer(990:1040), c(0, 0), info = tipo)
}
