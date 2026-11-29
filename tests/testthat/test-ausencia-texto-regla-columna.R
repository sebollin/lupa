testthat::skip_on_cran()

# Dos partes de la regla de ausencia las decide `perfilar()` con el tipo
# inferido de la columna: las marcas de fecha en texto valen solo en una
# columna que se lee como fecha, y la guarda de la numeracion descarta
# centinelas de la lista por omision solo en una columna que se lee como
# numero. `perfilar_dbi()` decide cada valor distinto en R; donde esas partes
# pueden cambiar la cuenta, tiene que dar la de `perfilar()` o declararla.
.regla_columna_conexiones <- function() {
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

.regla_columna_cerrar <- function(con, motor) {
  if (identical(motor, "duckdb")) {
    DBI::dbDisconnect(con, shutdown = TRUE)
  } else {
    DBI::dbDisconnect(con)
  }
}

.regla_columna_perfil <- function(con, tabla, via) {
  argumentos <- list(muestra = 1000000L)
  if (identical(via, "solo")) argumentos$bloque_muestra <- "solo_agregados"
  suppressWarnings(suppressMessages(do.call(perfilar_dbi, c(list(
    con, tabla, proteger_datos_personales = FALSE,
    analizar_dependencias = FALSE
  ), argumentos))))
}

testthat::test_that(
  "las marcas de fecha y la guarda de la numeracion dan la cuenta de perfilar()", {
    testthat::skip_if_not_installed("DBI")
    conexiones <- .regla_columna_conexiones()
    testthat::skip_if(!length(conexiones), "no hay un controlador local")
    dias <- format(as.Date("2024-01-01") + 0:39)
    casos <- list(
      # Se lee como fecha: las tres marcas cuentan.
      fecha_con_marcas = c(rep("0000-00-00", 3), dias),
      # Tres marcas entre diez: no se lee como fecha y no cuentan.
      pocas_fechas = c(rep("0000-00-00", 3), dias[1:7]),
      # Numeracion densa como texto con 999 cuatro veces dentro del rango: la
      # guarda lo descarta.
      numeracion_densa = as.character(c(1:1000, rep(999, 3))),
      # Texto que no se lee como numero: el -9 cuenta aunque aparezca una vez.
      texto_con_centinela = c("a", "b", "-9", "c"),
      # Dos escrituras de -9 fuera de una numeracion como texto.
      numeracion_con_centinelas = c(as.character(1:1000), "-9", "-9.0")
    )
    for (motor in names(conexiones)) {
      con <- conexiones[[motor]]()
      for (nombre in names(casos)) {
        datos <- data.frame(t = casos[[nombre]], stringsAsFactors = FALSE)
        DBI::dbWriteTable(con, "lupa_regla_columna", datos, overwrite = TRUE)
        memoria <- perfilar(
          DBI::dbReadTable(con, "lupa_regla_columna"),
          proteger_datos_personales = FALSE, analizar_dependencias = FALSE
        )$columnas$n_faltantes_disfrazados
        for (via in c("sql", "solo")) {
          columnas <- .regla_columna_perfil(
            con, "lupa_regla_columna", via
          )$resumen_tabla$columnas
          testthat::expect_identical(
            as.numeric(columnas$n_faltantes_disfrazados[columnas$columna == "t"]),
            as.numeric(memoria), info = paste(motor, nombre, via)
          )
        }
      }
      .regla_columna_cerrar(con, motor)
    }
  }
)

testthat::test_that(
  "sobre las filas que la inferencia lee enteras la cuenta se declara", {
    testthat::skip_if_not_installed("DBI")
    testthat::skip_if_not_installed("RSQLite")
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    filas <- .MAX_FILAS_REGLA_COLUMNA_AUSENCIA_DBI + 1
    dias <- format(as.Date("2024-01-01") + seq_len(filas - 3) %% 365)
    datos <- data.frame(t = c(rep("0000-00-00", 3), dias),
                        stringsAsFactors = FALSE)
    DBI::dbWriteTable(con, "lupa_regla_columna_grande", datos)
    perfil <- .regla_columna_perfil(con, "lupa_regla_columna_grande", "solo")
    columnas <- perfil$resumen_tabla$columnas
    testthat::expect_true(is.na(
      columnas$n_faltantes_disfrazados[columnas$columna == "t"]
    ))
    registro <- perfil$resumen_tabla$sql
    registro <- registro[registro$columna == "t" &
                           registro$metrica == "n_faltantes_disfrazados", ,
                         drop = FALSE]
    testthat::expect_identical(unique(registro$estado), "no_disponible")
    testthat::expect_match(registro$motivo, "inferencia de tipo", fixed = TRUE)
  }
)
