# En SQLite el tipo declarado no dice que guarda la columna: una numerica, una `DATE`,
# una sin tipo y una `BLOB` pueden guardar texto. Con `cadenas_ausencia`, `perfilar()`
# lee esos textos como numeros y da sus magnitudes; `perfilar_dbi()` las dejaba
# `no_disponible` o `no_aplica` con la tabla entera, aunque con una muestra mas chica la
# numerica si las daba.
testthat::skip_on_cran()
skip_if_not_installed("RSQLite")

.tos_magnitudes <- c("minimo", "maximo", "media", "mediana", "desvio", "n_ceros",
                     "n_negativos")
.tos_callar <- function(expr) suppressWarnings(suppressMessages(expr))

.tos_cifras <- function(columnas) {
  vapply(columnas[columnas$columna == "v", .tos_magnitudes],
         function(x) as.numeric(x[[1L]]), numeric(1L))
}

test_that("el texto con numeros da sus magnitudes, cualquiera sea el tipo declarado", {
  casos <- list(
    numeros = c("1,5", "2,25", "S/D", NA, "-3,75", "0,0"),
    nombres = c("Ana", "Luis", "S/D", "Eva", NA, "Juan")
  )
  for (caso in names(casos)) {
    textos <- casos[[caso]]
    declaradas <- list(cadenas_ausencia = "S/D", fecha = "2026-01-15")
    memoria <- .tos_cifras(.tos_callar(do.call(
      perfilar, c(list(data.frame(id = seq_along(textos), v = textos)), declaradas)
    ))$columnas)
    for (tipo in c("", "BLOB", "NUMERIC", "INTEGER", "DATE", "TEXT")) {
      con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
      DBI::dbExecute(con, paste0("CREATE TABLE t (id INTEGER PRIMARY KEY, v ", tipo, ")"))
      DBI::dbExecute(con, paste0("INSERT INTO t VALUES ", paste0(
        "(", seq_along(textos), ", ", ifelse(is.na(textos), "NULL", paste0("'", textos, "'")),
        ")", collapse = ", "
      )))
      for (via in list(list(), list(bloque_filas = 4L))) {
        r <- .tos_callar(do.call(perfilar_dbi, c(list(con, "t"), declaradas, via)))
        info <- paste(caso, if (nzchar(tipo)) tipo else "sin tipo", names(via))
        expect_equal(.tos_cifras(r$resumen_tabla$columnas), memoria, info = info)
        expect_false("divergencia" %in% r$resumen_tabla$cobertura$estado, info = info)
      }
      # Sin una cadena declarada, la via directa conserva su alcance.
      if (caso == "numeros" && tipo == "NUMERIC") {
        r <- .tos_callar(perfilar_dbi(con, "t"))$resumen_tabla$columnas
        expect_true(all(is.na(.tos_cifras(r))))
      }
      DBI::dbDisconnect(con)
    }
  }
})
