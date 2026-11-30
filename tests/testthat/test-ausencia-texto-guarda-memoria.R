testthat::skip_on_cran()

.atgm_datos <- function() {
  u <- function(...) intToUtf8(c(...))
  list(
    C07 = data.frame(
      t = c(" NA ", "Na", "n/a ", "\tNA", "NA\n", "NA\r", "a", "b"),
      stringsAsFactors = FALSE
    ),
    C08 = data.frame(
      t = c("N\tA", "n\na", "N\rA", "N A", "n/\ta", "a", "b", "c"),
      stringsAsFactors = FALSE
    ),
    C13 = data.frame(
      t = c(
        u(78, 79, 32, 83, 65, 66, 201),
        u(110, 111, 32, 115, 97, 98, 233),
        u(78, 111, 32, 115, 97, 98, 233), "a", "b", "c"
      ),
      stringsAsFactors = FALSE
    ),
    C14 = data.frame(
      t = c(u(83, 73, 78, 32, 73, 78, 70, 79, 82, 77, 65, 67, 73, 211, 78),
            "a", "b", "a"),
      stringsAsFactors = FALSE
    ),
    C50 = data.frame(
      t = c("AL", "AK", "AZ", "AR", "CA", "CO", "CT", "x\ty", "x y", "SD", "SD"),
      stringsAsFactors = FALSE
    ),
    C54 = data.frame(
      t = c("\txx", "xx\t", "xx\r\n", "\r\nxx", " xx ", "\tNA", "NA\r", "a", "b", "c"),
      stringsAsFactors = FALSE
    ),
    C55 = data.frame(
      t = c(u(110, 105, 241, 111), "nino", u(112, 97, 112, 225), "papa", "a", "b", "c", "d"),
      stringsAsFactors = FALSE
    ),
    C56 = data.frame(
      t = c("nino", u(110, 105, 241, 111), "a", "b", "c"),
      stringsAsFactors = FALSE
    ),
    C57 = data.frame(
      t = c(u(241, 47, 97), u(110, 243, 110, 101),
            u(115, 237, 110, 32, 100, 97, 116, 111), "a", "b", "c", "d"),
      stringsAsFactors = FALSE
    ),
    C61 = data.frame(
      t = c(u(110, 105, 241, 111), "nino", u(112, 97, 112, 225), "papa", "a", "b", "c", "d"),
      stringsAsFactors = FALSE
    )
  )
}

.atgm_conexiones <- function() {
  out <- list()
  if (requireNamespace("RSQLite", quietly = TRUE)) {
    out$sqlite <- function() DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  }
  if (requireNamespace("duckdb", quietly = TRUE)) {
    out$duckdb <- function() DBI::dbConnect(
      duckdb::duckdb(shared_home = FALSE), ":memory:"
    )
  }
  out
}

.atgm_declarada <- function(perfil, columna) {
  sql <- perfil$resumen_tabla$sql
  fila <- sql[sql$columna == columna &
              sql$metrica == "n_faltantes_disfrazados", , drop = FALSE]
  if (nrow(fila) && any(fila$estado != "calculado")) return(TRUE)
  cob <- perfil$resumen_tabla$cobertura
  if (is.data.frame(cob) && nrow(cob)) {
    cc <- cob[cob$elemento %in% c(columna, "") & cob$estado != "calculado", ,
              drop = FALSE]
    if (nrow(cc)) return(TRUE)
  }
  sin <- perfil$resumen_tabla$meta$politica_ausencia$sin_aplicar
  is.data.frame(sin) && nrow(sin) && any(sin$columna == columna)
}

.atgm_veredicto <- function(esperado, obtenido, declarada) {
  if (length(esperado) == 1L && length(obtenido) == 1L &&
      is.na(esperado) && is.na(obtenido)) return("igual")
  if (length(esperado) == 1L && length(obtenido) == 1L &&
      isTRUE(all.equal(esperado, obtenido, tolerance = 0))) return("igual")
  if (!isTRUE(declarada)) return("diferente_no_declarado")
  "declarado"
}

testthat::test_that(
  "la guarda de faltantes coincide o declara en sql y solo", {
    testthat::skip_if_not_installed("DBI")
    conexiones <- .atgm_conexiones()
    testthat::skip_if(!length(conexiones), "no hay un controlador local")
    diferencias <- list()
    datos_casos <- .atgm_datos()
    for (motor in names(conexiones)) {
      con <- conexiones[[motor]]()
      for (caso in names(datos_casos)) {
        datos <- datos_casos[[caso]]
        DBI::dbWriteTable(con, "lupa_ausencia_texto_guarda", datos, overwrite = TRUE)
        leida <- DBI::dbReadTable(con, "lupa_ausencia_texto_guarda")
        memoria <- perfilar(
          leida, proteger_datos_personales = FALSE,
          analizar_dependencias = FALSE
        )$columnas
        esperado <- memoria$n_faltantes_disfrazados[memoria$columna == "t"]
        if (!length(esperado)) esperado <- NA_real_
        esperado <- esperado[[1L]]
        for (via in c("sql", "solo")) {
          args <- if (identical(via, "sql")) {
            list(muestra = 1000000L)
          } else {
            list(bloque_muestra = "solo_agregados", muestra = 1000000L)
          }
          perfil <- suppressWarnings(suppressMessages(do.call(
            perfilar_dbi,
            c(list(
              con, "lupa_ausencia_texto_guarda",
              proteger_datos_personales = FALSE,
              analizar_dependencias = FALSE
            ), args)
          )))
          fila <- perfil$resumen_tabla$columnas[
            perfil$resumen_tabla$columnas$columna == "t", , drop = FALSE
          ]
          obtenido <- if (nrow(fila)) {
            fila$n_faltantes_disfrazados
          } else {
            NA_real_
          }
          if (!length(obtenido)) obtenido <- NA_real_
          obtenido <- obtenido[[1L]]
          declarada <- .atgm_declarada(perfil, "t")
          veredicto <- .atgm_veredicto(esperado, obtenido, declarada)
          if (!identical(veredicto, "igual")) {
            diferencias[[length(diferencias) + 1L]] <- data.frame(
              motor = motor, caso = caso, via = via,
              esperado = as.character(esperado), obtenido = as.character(obtenido),
              veredicto = veredicto, stringsAsFactors = FALSE
            )
          }
          evidencia <- perfil$resumen_tabla$sql[
            perfil$resumen_tabla$sql$columna == "t" &
              perfil$resumen_tabla$sql$metrica == "n_faltantes_disfrazados", ,
            drop = FALSE
          ]
          colacion <- switch(
            motor,
            sqlite = "COLLATE BINARY",
            duckdb = 'COLLATE "binary"'
          )
          testthat::expect_true(
            any(grepl(colacion, evidencia$sql, fixed = TRUE)),
            info = paste(motor, caso, via)
          )
        }
        DBI::dbRemoveTable(con, "lupa_ausencia_texto_guarda")
      }
      DBI::dbDisconnect(con)
    }
    diferencias <- if (length(diferencias)) {
      do.call(rbind, diferencias)
    } else {
      data.frame()
    }
    testthat::expect_equal(nrow(diferencias), 0L, info = paste(capture.output(print(diferencias)), collapse = " "))
  }
)
