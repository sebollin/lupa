testthat::skip_on_cran()

# `perfilar()` infiere el tipo sobre la tabla entera solo hasta `muestra`
# filas y hasta su tope de celdas repartido entre las columnas: con 100.000
# filas y 11 columnas lee 90.909. Una columna de texto con el 80 % de fechas
# validas cae de un lado del umbral en esa muestra y del otro en la columna
# entera, y las marcas `0000-00-00` cuentan o no segun el lado. `perfilar_dbi()`
# no reproduce esa muestra: con mas filas de las que la memoria lee enteras,
# la cuenta se declara en vez de publicar la de la columna entera.
.regla_muestra_tabla <- function(n_validas, fechas) {
  n <- 100000L
  set.seed(20261129)
  x <- sample(c(rep("fecha", n_validas), rep("0000-00-00", 3L),
                rep("abc", n - n_validas - 3L)))
  x[x == "fecha"] <- sample(fechas, n_validas, replace = TRUE)
  as.data.frame(
    c(list(x = x), stats::setNames(as.list(rep(1L, 10L)), paste0("c", 1:10))),
    stringsAsFactors = FALSE
  )
}

testthat::test_that(
  "con mas filas de las que perfilar() infiere enteras la cuenta se declara", {
    testthat::skip_if_not_installed("DBI")
    testthat::skip_if_not_installed("RSQLite")
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    casos <- list(
      # 79,995 % de fechas en la columna, mas del 80 % en la muestra de la
      # memoria: la memoria cuenta las tres marcas y la columna entera no.
      muestra_fecha = .regla_muestra_tabla(
        79995L, format(as.Date("2024-01-01") + 0:364)
      ),
      # 80,005 % en la columna y menos del 80 % en la muestra: al reves.
      muestra_texto = .regla_muestra_tabla(80005L, "1914-03-03")
    )
    for (nombre in names(casos)) {
      datos <- casos[[nombre]]
      tabla <- paste0("lupa_regla_muestra_", nombre)
      DBI::dbWriteTable(con, tabla, datos)
      memoria <- perfilar(
        datos, proteger_datos_personales = FALSE, analizar_dependencias = FALSE
      )$columnas
      perfil <- suppressWarnings(suppressMessages(perfilar_dbi(
        con, tabla, muestra = 1000000L, bloque_muestra = "solo_agregados",
        proteger_datos_personales = FALSE, analizar_dependencias = FALSE
      )))
      columnas <- perfil$resumen_tabla$columnas
      obtenido <- columnas$n_faltantes_disfrazados[columnas$columna == "x"]
      esperado <- memoria$n_faltantes_disfrazados[memoria$columna == "x"]
      testthat::expect_true(
        is.na(obtenido) || identical(as.numeric(obtenido), as.numeric(esperado)),
        info = paste(nombre, "motor", obtenido, "memoria", esperado)
      )
      registro <- perfil$resumen_tabla$sql
      registro <- registro[registro$columna == "x" &
                             registro$metrica == "n_faltantes_disfrazados", ,
                           drop = FALSE]
      testthat::expect_identical(unique(registro$estado), "no_disponible",
                                 info = nombre)
      testthat::expect_match(registro$motivo, "max_celdas_muestra",
                             fixed = TRUE, info = nombre)
    }
  }
)

testthat::test_that(
  "con una sola columna las mismas filas se infieren enteras y la cuenta se publica", {
    testthat::skip_if_not_installed("DBI")
    testthat::skip_if_not_installed("RSQLite")
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    datos <- .regla_muestra_tabla(
      79995L, format(as.Date("2024-01-01") + 0:364)
    )[, "x", drop = FALSE]
    DBI::dbWriteTable(con, "lupa_regla_muestra_una", datos)
    memoria <- perfilar(
      datos, proteger_datos_personales = FALSE, analizar_dependencias = FALSE
    )$columnas$n_faltantes_disfrazados
    columnas <- suppressWarnings(suppressMessages(perfilar_dbi(
      con, "lupa_regla_muestra_una", muestra = 1000000L,
      bloque_muestra = "solo_agregados",
      proteger_datos_personales = FALSE, analizar_dependencias = FALSE
    )))$resumen_tabla$columnas
    testthat::expect_identical(
      as.numeric(columnas$n_faltantes_disfrazados[columnas$columna == "x"]),
      as.numeric(memoria)
    )
  }
)
