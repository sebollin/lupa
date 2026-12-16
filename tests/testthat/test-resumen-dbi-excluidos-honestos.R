# El resumen SQL no publica un cero cuando no pudo medir los valores excluidos.
testthat::skip_on_cran()

.reh_dbi <- function(motor) {
  testthat::skip_if_not_installed("DBI")
  if (identical(motor, "sqlite")) {
    testthat::skip_if_not_installed("RSQLite")
    return(DBI::dbConnect(RSQLite::SQLite(), ":memory:"))
  }
  testthat::skip_if_not_installed("duckdb")
  DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), ":memory:")
}

.reh_cerrar <- function(con, motor) {
  if (identical(motor, "duckdb")) {
    DBI::dbDisconnect(con, shutdown = TRUE)
  } else DBI::dbDisconnect(con)
}

.reh_fila <- function(x, columna) {
  x[x$columna == columna, , drop = FALSE]
}

testthat::test_that(
  "el conteo de excluidos es medido o NA en todas las columnas", {
    for (motor in c("sqlite", "duckdb")) {
      con <- .reh_dbi(motor)
      tryCatch({
        DBI::dbExecute(con, "CREATE TABLE t_texto (tx TEXT)")
        DBI::dbExecute(con, paste(
          "INSERT INTO t_texto VALUES ('1.5'), ('-9'), ('2.5'),",
          "('-9'), ('xx'), (NULL)"
        ))
        resultado <- suppressWarnings(suppressMessages(perfilar_dbi(
          con, "t_texto", proteger_datos_personales = FALSE,
          analizar_dependencias = FALSE
        )))
        columnas <- resultado$resumen_tabla$columnas
        testthat::expect_true(
          "n_valores_excluidos_resumen" %in% names(columnas), info = motor
        )
        # Cuatro de los cinco presentes son numeros: la cuenta es la de
        # `perfilar()`, que deja afuera `xx`.
        testthat::expect_equal(
          .reh_fila(columnas, "tx")$n_valores_excluidos_resumen, 1,
          info = motor
        )
        testthat::expect_equal(.reh_fila(columnas, "tx")$media, -3.5, info = motor)

        DBI::dbWriteTable(con, "t_metricas", data.frame(
          x = c(1.5, 2.5, Inf, -Inf, NaN, NA_real_, 3, 3, Inf),
          y = seq_len(9L)
        ))
        sin_magnitudes <- suppressWarnings(suppressMessages(perfilar_dbi(
          con, "t_metricas", metricas = c("validos", "distintos", "moda"),
          proteger_datos_personales = FALSE, analizar_dependencias = FALSE
        )))
        testthat::expect_true(
          is.na(.reh_fila(sin_magnitudes$resumen_tabla$columnas, "x")$
            n_valores_excluidos_resumen), info = paste(motor, "metricas")
        )

        DBI::dbExecute(con, "CREATE TABLE t_aplica (g TEXT, x DOUBLE)")
        DBI::dbExecute(con, paste(
          "INSERT INTO t_aplica VALUES ('a', 1.5), ('b', 2.5),",
          "(NULL, 'Infinity'), ('a', 3.5)"
        ))
        # El motor no traduce la regla. Con la tabla entera en la muestra, la
        # cuenta es la suya: el infinito esta en una fila donde no se cumple.
        # Con una parte no se sabe.
        for (muestra in c(Inf, 2)) {
          sin_aplicar <- suppressWarnings(suppressMessages(perfilar_dbi(
            con, "t_aplica", aplicabilidad = list(x = ~ grepl("a", g)),
            muestra = muestra,
            proteger_datos_personales = FALSE, analizar_dependencias = FALSE
          )))
          fila <- .reh_fila(sin_aplicar$resumen_tabla$columnas, "x")
          testthat::expect_equal(
            as.numeric(fila$n_valores_excluidos_resumen),
            if (is.finite(muestra)) NA_real_ else 0,
            info = paste(motor, "regla", muestra)
          )
        }
      }, finally = .reh_cerrar(con, motor))
    }
  }
)

testthat::test_that(
  "la moda de FLOAT usa el centinela declarado con muestra finita", {
    testthat::skip_if_not_installed("DBI")
    testthat::skip_if_not_installed("duckdb")
    con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), ":memory:")
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    DBI::dbExecute(con, "CREATE TABLE t_real (id INTEGER, f FLOAT)")
    DBI::dbExecute(con, paste(
      "INSERT INTO t_real VALUES (1, -9.9), (2, -9.9), (3, -9.9),",
      "(4, -9.9), (5, 0.1), (6, 1.5), (7, NULL)"
    ))
    resultado <- suppressWarnings(suppressMessages(perfilar_dbi(
      con, "t_real", sentinelas_numericos = -9.9, muestra = 4L,
      proteger_datos_personales = FALSE, analizar_dependencias = FALSE
    )))
    fila <- .reh_fila(resultado$resumen_tabla$columnas, "f")
    testthat::expect_equal(as.numeric(fila$moda), -9.9, tolerance = 1e-12)
  }
)

testthat::test_that(
  "con centinelas declarados, un infinito que el resumen no vio da NA", {
    for (motor in c("sqlite", "duckdb")) {
      con <- .reh_dbi(motor)
      tryCatch({
        # Dos centinelas y un infinito: la memoria excluye 3. Sin `basicos` y
        # con `incluir_valores = FALSE` el resumen no lee ningun extremo y no
        # puede saber si la columna guarda infinitos; antes publicaba 2.
        DBI::dbWriteTable(con, "t_inf", data.frame(
          x = c(1, -9, -9, 5, Inf), y = seq_len(5L)
        ))
        perfil <- function(...) {
          suppressWarnings(suppressMessages(perfilar_dbi(
            con, "t_inf", sentinelas_numericos = -9,
            proteger_datos_personales = FALSE, analizar_dependencias = FALSE,
            ...
          )))$resumen_tabla$columnas
        }
        sin_extremos <- perfil(
          metricas = c("validos", "mediana", "distintos", "moda"),
          incluir_valores = FALSE
        )
        testthat::expect_true(
          is.na(.reh_fila(sin_extremos, "x")$n_valores_excluidos_resumen),
          info = motor
        )
        # El control: con los extremos a la vista la cifra es la de la memoria.
        con_extremos <- perfil(
          metricas = c("validos", "basicos", "mediana", "distintos", "moda")
        )
        testthat::expect_equal(
          .reh_fila(con_extremos, "x")$n_valores_excluidos_resumen, 3,
          info = motor
        )
        # Un entero de duckdb no puede guardar un infinito: su cuenta se conoce
        # sin leer extremos. En SQLite cualquier columna puede guardarlo.
        if (identical(motor, "duckdb")) {
          testthat::expect_equal(
            .reh_fila(sin_extremos, "y")$n_valores_excluidos_resumen, 0
          )
        }
      }, finally = .reh_cerrar(con, motor))
    }
  }
)
