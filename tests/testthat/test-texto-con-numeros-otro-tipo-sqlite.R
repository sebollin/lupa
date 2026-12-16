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
      # Sin una cadena declarada son las de `perfilar()` sin ella.
      if (tipo == "NUMERIC") {
        r <- .tos_callar(perfilar_dbi(con, "t"))$resumen_tabla$columnas
        sin_cadena <- .tos_callar(perfilar(data.frame(v = textos)))$columnas
        expect_equal(.tos_cifras(r), .tos_cifras(sin_cadena), info = caso)
      }
      DBI::dbDisconnect(con)
    }
  }
})

test_that("lo privado y lo no pedido no se completan con el perfil de la muestra", {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t (id INTEGER PRIMARY KEY, v NUMERIC)")
  DBI::dbExecute(con, paste(
    "INSERT INTO t VALUES (1, '1,5'), (2, '2,5'), (3, 'S/D'), (4, '3,5'), (5, '4,5'),",
    "(6, '5,5')"
  ))
  perfil <- function(...) .tos_callar(perfilar_dbi(
    con, "t", cadenas_ausencia = "S/D", ...
  ))$resumen_tabla
  r <- perfil(incluir_valores = FALSE)
  expect_true(all(is.na(.tos_cifras(r$columnas)[c("minimo", "maximo", "mediana")])))
  expect_equal(.tos_cifras(r$columnas)[["media"]], 3.5)
  r <- perfil(metricas = "validos")
  expect_true(all(is.na(.tos_cifras(r$columnas))))
})

test_that("el motor no suma los textos de una columna numerica", {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # SQLite los suma como 10, 20, 30, 0 y 1: la media salia 12,2, `calculado`.
  # En `p` son menos los numeros que los textos, y no es una columna numerica.
  DBI::dbExecute(con, paste(
    "CREATE TABLE t (id INTEGER PRIMARY KEY, v NUMERIC, p NUMERIC, d DATE, n NUMERIC)"
  ))
  DBI::dbExecute(con, paste(
    "INSERT INTO t VALUES (1, 10, 10, '2024-01-01', 1), (2, 20, 'a', '2024-01-02', 2),",
    "(3, 'S/D', 'b', '2024-01-03', 3), (4, 30, 'c', NULL, 4), (5, '1,5', 5, '2024-01-05', 5)"
  ))
  for (via in list(list(), list(bloque_muestra = "solo_agregados"), list(bloque_filas = 2L),
                   list(universo = "muestra_motor", muestra_motor = 100,
                        bloque_muestra = "solo_agregados"))) {
    r <- .tos_callar(do.call(perfilar_dbi, c(
      list(con, "t", incluir_valores = FALSE), via
    )))$resumen_tabla
    info <- paste(names(via), collapse = " ")
    for (campo in c("p", "d")) {
      fila <- r$columnas[r$columnas$columna == campo, .tos_magnitudes]
      expect_true(all(is.na(unlist(fila))), info = paste(info, campo))
    }
    estado <- r$sql[r$sql$columna == "p" & r$sql$metrica == "media", ]
    expect_identical(estado$estado, "no_disponible", info = info)
    if (!length(via)) expect_match(estado$motivo, "guarda textos", fixed = TRUE)
    # La que se lee como numero da la media de sus cuatro numeros, si la corrida leyo
    # los valores.
    solo_agregados <- identical(names(via), "bloque_muestra")
    expect_equal(r$columnas$media[r$columnas$columna == "v"],
                 if (solo_agregados) NA_real_ else 15.375, info = info)
    # La que guarda solo numeros sigue igual.
    expect_equal(r$columnas$media[r$columnas$columna == "n"], 3, info = info)
  }
})

test_that("lo que guarda la columna decide, y no una lista de tipos", {
  # `ANY` no tiene una afinidad conocida, y SQLite promediaba sus textos: 2,4.
  for (tabla in c("(id INTEGER PRIMARY KEY, v ANY)", "(id INTEGER PRIMARY KEY, v ANY) STRICT",
                  "(id INTEGER PRIMARY KEY, v RARO)", "(id INTEGER PRIMARY KEY, v)")) {
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    creada <- tryCatch(DBI::dbExecute(con, paste("CREATE TABLE t", tabla)),
                       error = function(e) NULL)
    if (is.null(creada)) {
      DBI::dbDisconnect(con)
      next
    }
    DBI::dbExecute(con, paste("INSERT INTO t VALUES", paste0(
      "(", 1:100, ", '", rep(c("3,5", "S/D"), c(80, 20)), "')", collapse = ", "
    )))
    for (valores in c(FALSE, TRUE)) {
      r <- .tos_callar(perfilar_dbi(
        con, "t", cadenas_ausencia = "S/D", incluir_valores = valores
      ))$resumen_tabla$columnas
      expect_equal(unlist(r[r$columna == "v", c("media", "desvio")]), c(3.5, 0),
                   ignore_attr = TRUE, info = paste(tabla, valores))
    }
    DBI::dbDisconnect(con)
  }
})
