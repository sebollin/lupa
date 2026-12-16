# Una regla de `aplicabilidad` en el resumen SQL de un servidor: la tabla y la
# comprobacion contra `perfilar()`, comunes a todos los motores.

# Textos que solo se separan por lo que un cotejamiento comun no mira: la caja,
# el acento y los blancos del final.
.rgs_datos <- function() {
  data.frame(
    g = c("a", "A", "\u00e1", "a ", "", NA, "S/D", "a", "b", " s/d\t", "\u00e1",
          "a", "x'y", "c\\d", "S/\tD", "a", "a ", ""),
    w = c(3, 4, NA, 3, 5, 3, 4, 5, 6, 3, 4, 5, 6, 3, NA, 4, 3, 5),
    n = c(1, 2, -9, NA, 5, 1, 2, 3, -9, 4, 6, 7, 1, 2, 3, 8, 2, 9),
    x = c(10, 20, 20, 40, 5, 60, 0, -9, 90, 100, 20, 10, 10, NA, 7, 33, 45, 6),
    stringsAsFactors = FALSE
  )
}

.rgs_reglas <- function() {
  valor <- "\u00e1"
  list(
    minuscula = ~ g == "a", distinta = ~ g != "a", acento = ~ g == valor,
    blanco_final = ~ g == "a ", vacio = ~ g == "",
    lista = ~ g %in% c("A", "x'y", "c\\d"), con_na = ~ g %in% c("b", NA),
    combinada = ~ (g == "a" | n > 4) & !is.na(n), numero = ~ n >= 2,
    entero_ancho = ~ w == 3, rango_ancho = ~ !(w > 4)
  )
}

.RGS_CAMPOS <- c(
  "n_aplicables", "n_no_aplica", "n_aplicabilidad_indeterminada",
  "n_faltantes", "n_distintos", "frecuencia_moda", "minimo", "maximo", "media",
  "mediana", "desvio", "n_ceros", "n_negativos", "n_valores_excluidos_resumen"
)

# `literal` escribe un texto en el SQL del motor; `tipo_texto`, el de la columna.
.rgs_crear <- function(con, tabla, tipo_texto, tipo_doble, literal) {
  datos <- .rgs_datos()
  numero <- function(v) ifelse(is.na(v), "NULL", format(v, trim = TRUE))
  DBI::dbExecute(con, paste0(
    "CREATE TABLE ", tabla, " (g ", tipo_texto, ", w BIGINT, n INTEGER, x ", tipo_doble, ")"
  ))
  textos <- vapply(datos$g, function(v) if (is.na(v)) "NULL" else literal(v),
                   character(1L), USE.NAMES = FALSE)
  DBI::dbExecute(con, paste0(
    "INSERT INTO ", tabla, " VALUES ",
    paste0("(", textos, ", ", numero(datos$w), ", ", numero(datos$n), ", ", numero(datos$x), ")",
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
  }
}
