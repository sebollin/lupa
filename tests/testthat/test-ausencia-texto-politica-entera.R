testthat::skip_on_cran()

# La cuenta de faltantes disfrazados de `perfilar_dbi()` sobre una columna de
# texto agrupa en el motor y decide en R cada valor distinto. Esa decision
# tiene que ser la de `perfilar()` con la politica entera de la columna: lo
# declarado en `cadenas_ausencia` (con caja, blancos, letras fuera de ASCII o
# forma de numero) y la convencion decimal que lee los centinelas escritos como
# texto, que se decide contando filas y no valores distintos.
.politica_entera_casos <- function() {
  u <- function(...) intToUtf8(c(...))
  estados <- c("AL", "AK", "AZ", "AR", "CA", "CO", "CT", "DE", "FL", "GA",
               "HI", "ID", "IL", "IN", "IA", "KS", "KY", "LA", "ME", "MD")
  s_final <- u(0x03BF, 0x03B4, 0x03BF, 0x03C2)
  s_comun <- u(0x03BF, 0x03B4, 0x03BF, 0x03C3)
  s_may <- u(0x039F, 0x0394, 0x039F, 0x03A3)
  list(
    caja_y_blancos = list(
      t = c("XX", "xx ", " Xx", "zz", "ZZ", "a", "b", "xx"),
      cadenas_ausencia = c("xx", "ZZ")
    ),
    forma_de_numero = list(
      t = c("-1", "-1", "5", "6", "7", "8", "9"),
      cadenas_ausencia = "-1"
    ),
    ambigua_declarada = list(
      t = c(estados, "SD", "SD", "NC"),
      cadenas_ausencia = "sd"
    ),
    fuera_de_ascii = list(
      t = c(s_final, s_comun, s_may, s_final, "a", "b"),
      cadenas_ausencia = s_may
    ),
    latina_acentuada = list(
      t = c(u(78, 0xC1), u(110, 0xE1), u(78, 0xC1), "a", "b", "c"),
      cadenas_ausencia = u(110, 0xE1)
    ),
    # Cuatro de cinco valores distintos empiezan como numero y pasarian el
    # umbral de 0,8; contadas por fila son cuatro de catorce, y la columna no
    # tiene convencion: `-999,00` no se lee como -999.
    convencion_filas_bajo = list(
      t = c("-999,00", "1,5", "2,5", "3,5", rep("x", 10))
    ),
    # Dos de cuatro valores distintos, pero 21 de 23 filas: la columna es de
    # coma decimal y `-999,00` es el centinela -999.
    convencion_filas_sobre = list(
      t = c("-999,00", rep("1,5", 20), "x", "y")
    )
  )
}

.politica_entera_conexiones <- function() {
  salida <- list()
  if (requireNamespace("RSQLite", quietly = TRUE)) {
    salida$sqlite <- function() DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  }
  if (requireNamespace("duckdb", quietly = TRUE)) {
    salida$duckdb <- function() DBI::dbConnect(
      duckdb::duckdb(shared_home = FALSE), ":memory:"
    )
  }
  salida
}

testthat::test_that(
  "la cuenta de texto en el motor usa la politica entera de perfilar()", {
    testthat::skip_if_not_installed("DBI")
    conexiones <- .politica_entera_conexiones()
    testthat::skip_if(!length(conexiones), "no hay un controlador local")
    casos <- .politica_entera_casos()
    for (motor in names(conexiones)) {
      con <- conexiones[[motor]]()
      for (nombre in names(casos)) {
        caso <- casos[[nombre]]
        datos <- data.frame(t = caso$t, stringsAsFactors = FALSE)
        DBI::dbWriteTable(con, "lupa_politica_entera", datos, overwrite = TRUE)
        leida <- DBI::dbReadTable(con, "lupa_politica_entera")
        memoria <- perfilar(
          leida, cadenas_ausencia = caso$cadenas_ausencia,
          proteger_datos_personales = FALSE, analizar_dependencias = FALSE
        )$columnas
        esperado <- memoria$n_faltantes_disfrazados[memoria$columna == "t"]
        for (via in c("sql", "solo")) {
          argumentos <- list(muestra = 1000000L)
          if (identical(via, "solo")) {
            argumentos$bloque_muestra <- "solo_agregados"
          }
          perfil <- suppressWarnings(suppressMessages(do.call(
            perfilar_dbi,
            c(list(
              con, "lupa_politica_entera",
              cadenas_ausencia = caso$cadenas_ausencia,
              proteger_datos_personales = FALSE,
              analizar_dependencias = FALSE
            ), argumentos)
          )))
          columnas <- perfil$resumen_tabla$columnas
          obtenido <- columnas$n_faltantes_disfrazados[columnas$columna == "t"]
          testthat::expect_identical(
            as.numeric(obtenido), as.numeric(esperado),
            info = paste(motor, nombre, via)
          )
          registro <- perfil$resumen_tabla$sql
          registro <- registro[
            registro$columna == "t" &
              registro$metrica == "n_faltantes_disfrazados", , drop = FALSE
          ]
          testthat::expect_identical(
            unique(registro$estado), "calculado",
            info = paste(motor, nombre, via)
          )
        }
        DBI::dbRemoveTable(con, "lupa_politica_entera")
      }
      if (identical(motor, "duckdb")) {
        DBI::dbDisconnect(con, shutdown = TRUE)
      } else {
        DBI::dbDisconnect(con)
      }
    }
  }
)

testthat::test_that(
  "la convencion ponderada coincide con la de la columna expandida", {
    grupos <- list(
      list(c("-999,00", "1,5", "2,5", "3,5", "x"), c(1, 1, 1, 1, 10)),
      list(c("-999,00", "1,5", "2,5", "3,5", "x"), rep(1, 5)),
      list(c("-999,00", "1,5", "x", "y"), c(1, 20, 1, 1)),
      list(c("-999,00", "1,5", "x", "y"), rep(1, 4)),
      list(c("1.500", "2.250", "  ", "z"), c(30, 2, 5, 1))
    )
    for (grupo in grupos) {
      textos <- grupo[[1L]]
      pesos <- grupo[[2L]]
      testthat::expect_identical(
        .analizar_numeros_texto_directo(textos, pesos = pesos)$convencion,
        .analizar_numeros_texto(rep(textos, pesos))$convencion,
        info = paste(textos, pesos, collapse = ",")
      )
    }
  }
)
