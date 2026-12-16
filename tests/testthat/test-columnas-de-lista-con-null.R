# En una columna de lista -la que arma el usuario, o una `LIST` o un `MAP` de DuckDB- el
# `NULL` es un faltante: el motor lo contaba y la memoria no, y `perfilar_dbi()` daba dos
# divergencias entre sus propios bloques. Y toda `NULL`, es BLOB solo si el motor la
# declara binaria.
testthat::skip_on_cran()

.cln_cuentas <- function(columnas) {
  columnas <- columnas[columnas$columna != "id", ]
  stats::setNames(
    paste(columnas$n_faltantes, columnas$n_distintos), columnas$columna
  )
}

test_that("en memoria el NULL de una lista es un faltante", {
  d <- data.frame(id = 1:3)
  d$con_valores <- list(1:2, NULL, 1:2)
  d$toda <- I(list(NULL, NULL, NULL))
  d$marcada <- list("a", NA, NULL)
  r <- suppressWarnings(perfilar(d, fecha = "2026-01-15"))$columnas
  expect_identical(.cln_cuentas(r), c(con_valores = "1 1", toda = "3 0", marcada = "2 1"))
  expect_identical(r$tipo_declarado[-1L], rep("lista", 3L))
})

test_that("una LIST y un MAP dicen lo mismo en el resumen, la muestra y la memoria", {
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(.duckdb_prueba(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, paste(
    "CREATE TABLE t (id INTEGER, lista INTEGER[], mapa MAP(VARCHAR, INTEGER),",
    "lista_vacia INTEGER[], mapa_vacio MAP(VARCHAR, INTEGER), bytes BLOB)"
  ))
  DBI::dbExecute(con, paste(
    "INSERT INTO t VALUES (1, [1, 2], MAP {'k': 1}, NULL, NULL, NULL),",
    "(2, NULL, NULL, NULL, NULL, NULL), (3, [1, 2], MAP {'k': 2}, NULL, NULL, NULL)"
  ))
  cuentas <- c(lista = "1 1", mapa = "1 2", lista_vacia = "3 0", mapa_vacio = "3 0",
               bytes = "3 0")
  for (via in list(list(), list(universo = "muestra_motor", muestra_motor = 100))) {
    r <- suppressWarnings(suppressMessages(do.call(perfilar_dbi, c(
      list(con, "t", fecha = "2026-01-15"), via
    ))))
    info <- paste(names(via), collapse = " ")
    expect_identical(.cln_cuentas(r$resumen_tabla$columnas)[names(cuentas)], cuentas,
                     info = info)
    muestra <- r$perfil_muestra$columnas
    expect_identical(.cln_cuentas(muestra), cuentas, info = info)
    expect_identical(muestra$tipo_declarado[-1L], c(rep("lista", 4L), "blob"), info = info)
    expect_false("divergencia" %in% r$resumen_tabla$cobertura$estado, info = info)
  }
  memoria <- suppressWarnings(perfilar(DBI::dbReadTable(con, "t"), fecha = "2026-01-15"))
  expect_identical(.cln_cuentas(memoria$columnas), cuentas)
})

test_that("una parte toda NULL de un BLOB no decide por la columna", {
  parte <- function(x) {
    d <- data.frame(id = seq_along(x))
    d$k <- x
    d
  }
  leidas <- lapply(list(list(NULL, NULL), list(as.raw(1), NULL)), function(x) {
    .normalizar_blob_ausentes(parte(x), por_partes = TRUE)
  })
  junta <- do.call(rbind, leidas)
  expect_true(.es_columna_blob(junta$k))
  r <- suppressWarnings(perfilar(junta, fecha = "2026-01-15"))$columnas
  expect_identical(r$tipo_declarado[[2L]], "blob")
  expect_identical(r$n_faltantes[[2L]], 3L)
})

test_that("otra lectura de las listas no es un cambio de los datos", {
  d <- data.frame(id = 1:40, n = (1:40) %% 7)
  d$lista <- rep(list(1:2, NULL, 3L, "a"), 10)
  d$bytes <- rep(list(as.raw(1), NULL), 20)
  perfilar_asi <- function(x) suppressWarnings(perfilar(x, fecha = "2026-01-15"))
  nuevo <- perfilar_asi(d)
  # Como lo dejaba la 0.1.2: el `NULL` era un valor, y un BLOB sin clase una lista.
  viejo <- nuevo
  viejo$meta$lectura_listas <- NULL
  cuales <- viejo$columnas$columna %in% c("lista", "bytes")
  viejo$columnas$tipo_declarado[cuales] <- "lista"
  viejo$columnas$n_faltantes[cuales] <- 0L
  viejo$columnas$prop_faltantes[cuales] <- 0
  viejo$columnas$n_distintos[cuales] <- c(4L, 2L)
  viejo$hallazgos <- viejo$hallazgos[!viejo$hallazgos$columna %in% c("lista", "bytes"), ]
  comparar <- function(a, b) as.data.frame(suppressWarnings(comparar_perfiles(a, b)))
  for (par in list(list(viejo, nuevo), list(nuevo, viejo))) {
    r <- comparar(par[[1L]], par[[2L]])
    de_listas <- r[r$columna %in% c("lista", "bytes"), ]
    expect_gt(nrow(de_listas), 0L)
    expect_identical(unique(de_listas$cambio), "no_comparable")
    expect_false(anyDuplicated(de_listas[c("columna", "aspecto")]) > 0L)
    expect_match(de_listas$descripcion, "`NULL` de una columna de lista", fixed = TRUE)
  }
  # Un cambio de otra columna se sigue viendo, y entre dos de ahora, tambien el de una lista.
  otro <- d
  otro$n[1:20] <- NA
  otro$lista <- rep(list(1:2, NULL), 20)
  r <- comparar(viejo, perfilar_asi(otro))
  expect_true("modificado" %in% r$cambio[r$columna %in% "n" & r$aspecto == "faltantes"])
  r <- comparar(nuevo, perfilar_asi(otro))
  expect_true("modificado" %in% r$cambio[r$columna %in% "lista" & r$aspecto == "faltantes"])
})

test_that("dos filas que difieren en un NULL y un NA no son un hallazgo nuevo", {
  d <- data.frame(id = c(1, 1))
  d$k <- I(list(NULL, NA))
  nuevo <- suppressWarnings(perfilar(d, fecha = "2026-01-15"))
  expect_true("filas_duplicadas" %in% nuevo$hallazgos$tipo_hallazgo)
  viejo <- nuevo
  viejo$meta$lectura_listas <- NULL
  viejo$general$filas_duplicadas <- 0L
  viejo$hallazgos <- viejo$hallazgos[viejo$hallazgos$tipo_hallazgo != "filas_duplicadas", ]
  for (par in list(list(viejo, nuevo), list(nuevo, viejo))) {
    r <- as.data.frame(suppressWarnings(comparar_perfiles(par[[1L]], par[[2L]])))
    de_filas <- r[r$valor_anterior %in% "filas_duplicadas" |
                    r$valor_actual %in% "filas_duplicadas", ]
    expect_identical(de_filas$cambio, "no_comparable")
  }
})

test_that("una lista de DuckDB con un nulo adentro no es una celda vacia", {
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(.duckdb_prueba(), dbdir = ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t (id INTEGER, v INTEGER[], w VARCHAR[])")
  DBI::dbExecute(con, paste(
    "INSERT INTO t VALUES (1, [NULL], [NULL]), (1, [NULL], [NULL]), (2, NULL, NULL),",
    "(3, [1, NULL], ['a']), (4, [1], ['NULL'])"
  ))
  for (via in list(list(), list(universo = "muestra_motor", muestra_motor = 100))) {
    r <- suppressWarnings(suppressMessages(do.call(perfilar_dbi, c(list(con, "t"), via))))
    for (parte in c("resumen_tabla", "perfil_muestra")) {
      z <- r[[parte]]$columnas
      z <- z[z$columna %in% c("v", "w"), , drop = FALSE]
      info <- paste(parte, length(via))
      expect_equal(as.numeric(z$n_faltantes), c(1, 1), info = info)
      expect_equal(as.numeric(z$n_distintos), c(3, 3), info = info)
    }
    expect_equal(r$perfil_muestra$general$filas_duplicadas, 1)
    expect_false("divergencia" %in% r$resumen_tabla$cobertura$estado)
  }
})
