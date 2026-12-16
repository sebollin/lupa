# Las celdas que podrian ser una ausencia declarada, segun el motor
# (`.candidata_ausencia_dbi()`), contra lo que lee `perfilar()` de las mismas
# celdas tal como las entrega el controlador. `tipos`: la columna, con su
# intercalacion; `nacional`: los literales con `N`.
probar_candidatas_ausencia <- function(con, tabla, tipos, info,
                                       nacional = FALSE) {
  borrar <- function() {
    try(DBI::dbExecute(con, paste("DROP TABLE", tabla)), silent = TRUE)
  }
  on.exit(borrar(), add = TRUE)
  literal <- function(x) {
    if (nacional) paste0("N'", gsub("'", "''", x, fixed = TRUE), "'") else
      as.character(DBI::dbQuoteString(con, x))
  }
  escribir <- function(celdas, tipo, n = seq_along(celdas)) {
    borrar()
    DBI::dbExecute(con, paste0("CREATE TABLE ", tabla, " (i INTEGER, x ", tipo,
                               ")"))
    DBI::dbExecute(con, paste0(
      "INSERT INTO ", tabla, " VALUES ",
      paste0("(", n, ", ", literal(celdas), ")", collapse = ", ")
    ))
  }
  # Lo que entrega el controlador y lo que dice el motor, celda por celda.
  leer <- function(cadena, declarado) {
    r <- DBI::dbGetQuery(con, paste(
      "SELECT i, x, CASE WHEN", .candidata_ausencia_dbi(con, "x", cadena, declarado),
      "THEN 1 ELSE 0 END AS c FROM", tabla, "ORDER BY i"
    ))
    list(x = enc2utf8(as.character(r$x)), c = as.numeric(r$c) == 1)
  }
  u <- function(...) intToUtf8(c(...))
  borde <- c("", " ", "\t", "\n", u(0xa0), u(0x202f))
  comunes <- c("Ana", "Mariana", "Fernando", "A-999", "2901 1234", "10", "1999",
               "lun-vie", "2026-01-15", "s/d.", "dptos/dir", "0.999", "3,75",
               "99", "9990", u(0x4e, 0xe1), u(0x15a, 0x2f, 0x64))
  leidas <- 0
  for (tipo in tipos) {
    for (valor in c(-999, 1000, 0.1, 0, 99.5)) {
      cuerpo <- format(abs(valor), scientific = FALSE)
      formas <- unique(c(
        cuerpo, paste0("0", cuerpo), paste0(cuerpo, "e0"), paste0(cuerpo, "0"),
        if (!grepl(".", cuerpo, fixed = TRUE)) paste0(cuerpo, c(".0", ",00")),
        sub(".", ",", cuerpo, fixed = TRUE), "1.000", "1,000.0", "1.0e3", "1E3",
        ".1", "1e-1", "9.95e1", "0.0"
      ))
      celdas <- as.vector(outer(c("", "-", "+"), formas, paste0))
      escribir(as.vector(outer(celdas, borde, paste0)), tipo)
      r <- leer(NULL, valor)
      for (convencion in list(NULL, "decimal_coma", "decimal_punto")) {
        en_r <- .mascara_ausencia_declarada_entrada(
          r$x, valor, NULL, convencion = convencion
        )
        leidas <- leidas + sum(en_r)
        testthat::expect_identical(r$x[en_r & !r$c], character(),
                                   info = paste(info, tipo, valor))
      }
    }
    for (cadena in c("s/d", "NA", "Sin dato", "100%", "a_b", "[x]",
                     u(0x6e, 0xe3, 0x6f), "kiwi", "-")) {
      celdas <- c(cadena, toupper(cadena), tolower(cadena),
                  chartr("iI", strrep(u(0x130), 2L), cadena),
                  chartr("kK", strrep(u(0x212a), 2L), cadena))
      escribir(as.vector(outer(celdas, borde, paste0)), tipo)
      r <- leer(cadena, NULL)
      en_r <- .mascara_ausencia_declarada_entrada(r$x, NULL, cadena)
      leidas <- leidas + sum(en_r)
      testthat::expect_identical(r$x[en_r & !r$c], character(),
                                 info = paste(info, tipo, cadena))
    }
    # Lo corriente queda afuera.
    escribir(comunes, tipo)
    for (cadena in c("NA", "ND", "-", "s/d", "x")) {
      r <- leer(cadena, NULL)
      # Una intercalacion sin ese caracter guarda la `S/d` de verdad.
      en_r <- .mascara_ausencia_declarada_entrada(r$x, NULL, cadena)
      testthat::expect_identical(r$x[r$c & !en_r], character(),
                                 info = paste(info, tipo, cadena))
    }
    r <- leer(NULL, -999)
    testthat::expect_identical(r$x[r$c], character(), info = paste(info, tipo))
    # Y la corrida sin celdas cuenta los duplicados de `perfilar()`.
    escribir(c("Ana", "Mariana", "NA", "Juan", "Juan", "na"), tipo,
             c(1, 2, 7, 3, 3, 7))
    r <- suppressWarnings(suppressMessages(perfilar_dbi(
      con, tabla, bloque_muestra = "solo_agregados", cadenas_ausencia = "NA"
    )))$resumen_tabla$meta$duplicados_exactos
    testthat::expect_identical(r$estado, "calculado", info = paste(info, tipo))
    testthat::expect_equal(as.numeric(r$filas_duplicadas), 2,
                           info = paste(info, tipo))
    # Escrita de otra forma, no.
    escribir(c("Ana", "NA", "nA", "Juan"), tipo, c(1, 7, 7, 3))
    r <- suppressWarnings(suppressMessages(perfilar_dbi(
      con, tabla, bloque_muestra = "solo_agregados", cadenas_ausencia = "NA"
    )))$resumen_tabla$meta$duplicados_exactos
    testthat::expect_identical(r$estado, "no_disponible", info = paste(info, tipo))
  }
  # El caso tiene que existir.
  testthat::expect_gt(leidas, 100 * length(tipos))
}
