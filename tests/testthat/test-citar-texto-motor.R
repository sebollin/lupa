# Los literales de texto que viajan al motor. Con `NO_BACKSLASH_ESCAPES` en la sesion
# de MySQL o MariaDB, RMySQL cita cualquier texto como `''`, sin avisar, y RMariaDB con
# una comilla suelta: `NoNulo` con `valores_nulos = "S/D"` contaba 7 de 8 donde son 6, y
# en MariaDB no se media nada.
testthat::skip_on_cran()

.ctm_textos <- c(
  "abc", "a", "", " ", "a'b", "''", "a\"b", "a\\", "\\", "\\'", "'\\", "a\\'b\\\\",
  "dos\nlineas\r\n\tsangria", "\u00f1and\u00fa \u00e7", "\U0001F600 fin",
  "x' OR '1'='1", "'; DROP TABLE t; -- ", "\\n \\0 \\%", "/* no */ # ni esto", "%_?$1 :a",
  "NULL"
)

test_that("solo una funcion cita textos", {
  llaman <- character()
  espacio <- asNamespace("lupa")
  for (nombre in ls(espacio, all.names = TRUE)) {
    objeto <- get(nombre, envir = espacio, inherits = FALSE)
    if (is.function(objeto) && !is.primitive(objeto) &&
        "dbQuoteString" %in% all.names(body(objeto))) llaman <- c(llaman, nombre)
  }
  expect_identical(llaman, ".citar_texto_dbi")
})

test_that("cada texto vuelve igual del motor, en cualquier modo de la sesion", {
  for (motor in c("sqlite", "duckdb", "pg", "pg93", "mysql", "mariadb", "mssql")) {
    con <- tryCatch(.mlo_conectar(motor), skip = function(e) NULL)
    if (is.null(con)) next
    textos <- .ctm_textos
    # La base de pruebas de SQL Server no guarda un emoji en un literal sin `N`.
    if (motor == "mssql") textos <- textos[!grepl("\U0001F600", textos, fixed = TRUE)]
    modos <- if (motor %in% c("mysql", "mariadb")) {
      actual <- as.character(.mlo_callar(DBI::dbGetQuery(con, "SELECT @@sql_mode AS m"))$m)
      # Y de vuelta: no queda citando con el modo anterior.
      c(actual, paste0(actual, ",NO_BACKSLASH_ESCAPES"), actual,
        paste0(actual, ",ANSI_QUOTES"), paste0(actual, ",ANSI_QUOTES,NO_BACKSLASH_ESCAPES"))
    } else ""
    for (modo in modos) {
      if (nzchar(modo)) {
        .mlo_callar(DBI::dbExecute(con, paste0("SET SESSION sql_mode = '", modo, "'")))
      }
      sin_barra <- grepl("NO_BACKSLASH", modo, fixed = TRUE)
      citados <- .citar_texto_dbi(con, textos)
      expect_s4_class(citados, "SQL")
      # Fuera de ese modo, lo que cita el controlador.
      if (!sin_barra) {
        expect_identical(citados, DBI::dbQuoteString(con, textos), info = motor)
      }
      prefijo <- if (motor == "mssql") "N" else ""
      for (i in seq_along(textos)) {
        vuelve <- as.character(.mlo_callar(DBI::dbGetQuery(
          con, paste0("SELECT ", prefijo, as.character(citados[[i]]), " AS v")
        ))$v)
        expect_identical(enc2utf8(vuelve), enc2utf8(textos[[i]]),
                         info = paste(motor, sin_barra, encodeString(textos[[i]])))
      }
      # `NA`, un vector vacio y un SQL ya armado, como los trata el controlador.
      expect_identical(as.character(.citar_texto_dbi(con, c("a", NA, "b"))),
                       c("'a'", "NULL", "'b'"), info = motor)
      if (sin_barra) {
        expect_length(.citar_texto_dbi(con, character()), 0L)
      } else expect_identical(.citar_texto_dbi(con, character()),
                              DBI::dbQuoteString(con, character()), info = motor)
      expect_identical(as.character(.citar_texto_dbi(con, DBI::SQL("x"))), "x")
      # Los identificadores no dependen del modo.
      if (nzchar(modo)) {
        nombre <- "a\\b'c"
        salida <- .mlo_callar(DBI::dbGetQuery(
          con, paste0("SELECT 1 AS ", .citar_identificador_dbi(con, nombre))
        ))
        expect_identical(names(salida), nombre, info = motor)
      }
    }
    .mlo_desconectar(con)
  }
})

test_that("medir y perfilar no dependen de `NO_BACKSLASH_ESCAPES`", {
  for (motor in c("mysql", "mariadb")) {
    .mlo_con_tablas(motor, "lupa_ctm", function(con) {
      .mlo_callar(DBI::dbExecute(con, paste(
        "CREATE TABLE lupa_ctm (id INT PRIMARY KEY, k VARCHAR(10)",
        "CHARACTER SET utf8mb4 COLLATE utf8mb4_bin, oculta INT INVISIBLE)"
      )))
      .mlo_callar(DBI::dbExecute(con, paste(
        "INSERT INTO lupa_ctm (id, k, oculta) VALUES (1, 'a', 1), (2, 'S/D', NULL),",
        "(3, 'b', 3), (4, NULL, 4), (5, 'a', 5), (6, 'o''h', 6)"
      )))
      nucleo <- metricas_nucleo()
      reglas <- modelo(
        instanciar(especializar(nucleo$NoNulo, "NN", valores_nulos = "S/D"), "E", "k"),
        instanciar(especializar(nucleo$ValoresPosiblesPorExtension, "Lista",
                                valores = c("a", "o'h")), "E", "k"),
        instanciar(especializar(nucleo$NoNulo, "Oculta"), "E", "oculta")
      )
      mirar <- function() {
        r <- .mlo_callar(medir_dbi(reglas, con, tablas = list(E = "lupa_ctm"),
                                   fecha = "2026-01-15"))
        p <- .mlo_callar(perfilar_dbi(con, "lupa_ctm", cadenas_ausencia = "S/D",
                                      muestra = 3, fecha = "2026-01-15"))$resumen_tabla
        list(r$metrica_especifica, r$numerador, r$denominador,
             p$columnas[c("columna", "n_validos", "n_distintos",
                          "n_faltantes_disfrazados")],
             p$meta$estabilidad$contador_motor, p$meta$consultas$emitidas)
      }
      normal <- mirar()
      expect_identical(as.numeric(normal[[2L]])[[1L]], 4, info = motor)
      expect_length(normal[[1L]], 3L)
      .mlo_callar(DBI::dbExecute(
        con, "SET SESSION sql_mode = CONCAT(@@sql_mode, ',NO_BACKSLASH_ESCAPES')"
      ))
      expect_identical(mirar(), normal, info = motor)
    })
  }
})
