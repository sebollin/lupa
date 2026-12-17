# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

# Un centinela por omision que se repite como sus vecinos es un valor mas: el
# cliente 999 de una tabla de pedidos (`.es_un_valor_mas_conteos()`).

.cv_perfil <- function(x, fecha = "2026-01-15", ...) {
  suppressMessages(perfilar(
    if (is.data.frame(x)) x else data.frame(v = x), fecha = fecha, ...
  ))
}

.cv_disfrazados <- function(x, ...) {
  .cv_perfil(x, ...)$columnas$n_faltantes_disfrazados
}

# Una clave foranea: cada numero de 1 a 1500 entre una y tres veces, el 999 dos.
.cv_clave <- function() {
  veces <- rep(1:3, 500L)
  veces[999L] <- 2L
  rep(1:1500, veces)
}

# Como la calcularia una version que no mira los vecinos.
.cv_de_la_0_1_2 <- function(x, ...) {
  testthat::local_mocked_bindings(
    .es_un_valor_mas_conteos = function(frecuencias_candidatos, vecinos) {
      rep(FALSE, length(frecuencias_candidatos))
    },
    .package = "lupa"
  )
  p <- .cv_perfil(x, ...)
  p$meta$centinelas_con_vecinos <- NULL
  p$meta$version <- "0.1.2"
  p
}

test_that("un 999 entre vecinos que se repiten como el no es un faltante", {
  clave <- .cv_clave()
  expect_identical(sum(clave == 999), 2L)
  expect_equal(.cv_disfrazados(clave), 0)
  # Con cualquier forma de guardar el mismo numero.
  expect_equal(.cv_disfrazados(as.numeric(clave)), 0)
  expect_equal(.cv_disfrazados(as.character(clave)), 0)
  expect_equal(.cv_disfrazados(rev(clave)), 0)
  expect_equal(.cv_disfrazados(-rep(1:40, each = 3)), 0)
  expect_identical(
    .cv_perfil(clave)$meta$centinelas_con_vecinos,
    data.frame(columna = "v", valor = 999, n = 2)
  )
})

test_that("un 999 que no se parece a sus vecinos se sigue acusando", {
  clave <- .cv_clave()
  expect_equal(.cv_disfrazados(c(clave, rep(999, 60))), 62)
  expect_equal(.cv_disfrazados(c(rep(18:90, 12), rep(999, 20))), 20)
  # Fuera del rango, aunque tenga vecinos de un lado.
  expect_equal(.cv_disfrazados(c(rep(1:998, 2), 999, 999)), 2)
  expect_equal(.cv_disfrazados(c(clave, rep(-9, 3))), 3)
  # Sueldos en decenas: los redondos no hacen de vecinos.
  expect_equal(.cv_disfrazados(c(rep(seq(500, 2000, 10), 10), rep(999, 12))), 12)
  # Con decimales no hay vecinos que contar.
  expect_equal(.cv_disfrazados(c(clave, 10.5)), 2)
  expect_identical(nrow(.cv_perfil(c(clave, 10.5))$meta$centinelas_con_vecinos), 0L)
})

test_that("los dos bordes de la regla", {
  # Diez vecinos que suman veinte filas: hasta 4 * 20 / 10 = 8 apariciones.
  vecinos <- c(901:904, 906:909, 1001, 1002)
  con <- function(veces, vecinos) c(rep(vecinos, 2), 1, 5000, rep(999, veces))
  expect_equal(.cv_disfrazados(con(8, vecinos)), 0)
  expect_equal(.cv_disfrazados(con(9, vecinos)), 9)
  expect_equal(.cv_disfrazados(con(8, vecinos[-1])), 8)
  # A 200 cuenta, a 201 no.
  expect_equal(.cv_disfrazados(con(8, c(vecinos[-1], 799))), 0)
  expect_equal(.cv_disfrazados(con(8, c(vecinos[-1], 798))), 8)
  expect_equal(.cv_disfrazados(con(8, c(vecinos[-1], 1199))), 0)
  expect_equal(.cv_disfrazados(con(8, c(vecinos[-1], 1201))), 8)
  # Del otro lado del cero no es un vecino.
  expect_identical(lupa:::.ventana_vecinos_centinela(-9), c(-209, -1))
  expect_identical(lupa:::.ventana_vecinos_centinela(999), c(799, 1199))
})

test_that("lo declarado y la lista mas ancha no miran los vecinos", {
  clave <- .cv_clave()
  expect_equal(.cv_disfrazados(clave, sentinelas_numericos = 999), 2)
  expect_gte(.cv_disfrazados(clave, sentinelas_numericos = sentinelas_naniar), 2)
  expect_identical(
    nrow(.cv_perfil(clave, sentinelas_numericos = 999)$meta$centinelas_con_vecinos), 0L
  )
})

test_that("un grupo no acusa lo que la tabla entera no acusa", {
  clave <- .cv_clave()
  grupo <- rep("resto", length(clave))
  grupo[clave == 999 | seq_along(clave) %in% c(1, 600, 1200, 1800, 2900)] <- "chico"
  h <- suppressMessages(perfilar_por(
    data.frame(v = clave, g = grupo), por = "g", fecha = "2026-01-15", min_filas = 1
  ))
  expect_false("faltantes_disfrazados" %in% h$tipo_hallazgo)
  # Solo, el grupo no tiene con que verlo.
  expect_equal(.cv_disfrazados(clave[grupo == "chico"]), 2)
  cobertura <- attr(h, "cobertura_diagnosticos")
  motivo <- cobertura$motivo[cobertura$diagnostico %in% "centinelas_numericos"]
  expect_match(motivo, "se repiten como sus vecinos.*2 valores del grupo \\(999\\)")
})

test_that("contra un perfil de la 0.1.2 los faltantes no bajaron por la regla", {
  skip_on_cran()
  clave <- .cv_clave()
  n <- length(clave)
  ausentes <- function(k) replace(clave, setdiff(seq_len(n), which(clave == 999))[
    seq(1, n - 2, length.out = k)], NA)
  comparar <- function(a, b) {
    r <- as.data.frame(suppressMessages(comparar_perfiles(a, b)))
    r[r$aspecto == "faltantes" | r$aspecto == "hallazgo" &
        grepl("faltantes|casi_clave", paste(r$valor_anterior, r$valor_actual)), ]
  }
  viejo <- .cv_de_la_0_1_2(clave)
  expect_equal(viejo$columnas$n_faltantes_disfrazados, 2)
  r <- comparar(viejo, .cv_perfil(clave, "2026-02-15"))
  expect_identical(as.character(r$aspecto), "hallazgo")
  expect_identical(as.character(r$cambio), "no_comparable")
  expect_match(r$descripcion, "999 como faltante en esta columna")
  # Lo que cambio de verdad se dice, con las dos cuentas leidas igual.
  r <- comparar(viejo, .cv_perfil(ausentes(400L), "2026-02-15"))
  faltantes <- r[r$aspecto == "faltantes", ]
  expect_identical(as.character(faltantes$cambio), "modificado")
  expect_equal(faltantes$delta, 400 / n)
  expect_match(faltantes$evidencia, "999 (2) en el nuevo", fixed = TRUE)
  # Y un 999 que llega en masa, tambien contra un perfil de hoy.
  for (anterior in list(viejo, .cv_perfil(clave))) {
    r <- comparar(anterior, .cv_perfil(c(clave, rep(999, 500)), "2026-02-15"))
    faltantes <- r[r$aspecto == "faltantes", ]
    expect_identical(as.character(faltantes$cambio), "modificado")
    expect_equal(faltantes$delta, 502 / (n + 500) - 2 / n)
  }
  # El perfil que no conto ninguno no los gana porque lleguen como un valor mas.
  sin <- .cv_de_la_0_1_2(clave[clave != 999])
  expect_identical(nrow(comparar(sin, .cv_perfil(clave, "2026-02-15"))), 0L)
})

test_that("`faltantes` no se resuelve porque esos centinelas cruzaban su umbral", {
  skip_on_cran()
  clave <- .cv_clave()
  otros <- which(clave != 999)
  clave[otros[seq_len(299L)]] <- NA
  expect_lt(mean(is.na(clave)), 0.1)
  viejo <- .cv_de_la_0_1_2(clave)
  expect_true("faltantes" %in% viejo$hallazgos$tipo_hallazgo)
  nuevo <- .cv_perfil(clave, "2026-02-15")
  expect_false("faltantes" %in% nuevo$hallazgos$tipo_hallazgo)
  r <- as.data.frame(suppressMessages(comparar_perfiles(viejo, nuevo)))
  expect_false(any(r$cambio %in% c("resuelto", "modificado") & r$columna %in% "v"))
})

# Las columnas de la regla, con sus dos bordes y los tipos que las guardan.
.cv_tabla <- function() {
  clave <- .cv_clave()
  n <- length(clave)
  de <- function(...) rep(c(...), length.out = n)
  borde <- function(veces, vecinos = c(901:904, 906:909, 1001, 1002)) {
    x <- c(rep(vecinos, 2), 1, 5000, rep(999, veces))
    c(x, rep(3000, n - length(x)))
  }
  data.frame(
    grupo = de(1, 2), clave, edad = replace(de(18:90), 1:20, 999),
    ocho = borde(8), nueve = borde(9),
    pocos = borde(8, c(902:904, 906:909, 1001, 1002)),
    sueldo = replace(de(seq(500, 3000, 10)), 1:12, 999), temp = de(-30:40)
  )
}

.cv_en_motor <- function(con, tipo, datos, ...) {
  DBI::dbWriteTable(con, "t", datos, overwrite = TRUE, field.types = stats::setNames(
    c("INTEGER", rep(tipo, ncol(datos) - 1L)), names(datos)
  ))
  p <- suppressMessages(suppressWarnings(
    perfilar_dbi(con, "t", fecha = "2026-01-15", ...)
  ))
  r <- p$resumen_tabla
  list(
    n = stats::setNames(r$columnas$n_faltantes_disfrazados, r$columnas$columna),
    con_vecinos = r$meta$centinelas_con_vecinos
  )
}

.cv_contra_la_memoria <- function(con, tipos) {
  datos <- .cv_tabla()
  for (tipo in tipos) {
    guardados <- datos
    if (grepl("CHAR", tipo)) guardados[-1L] <- lapply(datos[-1L], as.character)
    for (regla in list(NULL, list(clave = ~ grupo == 1, ocho = ~ grupo == 2))) {
      memoria <- .cv_perfil(guardados, aplicabilidad = regla)
      motor <- .cv_en_motor(con, tipo, guardados, muestra = 100L, aplicabilidad = regla)
      esperado <- stats::setNames(
        memoria$columnas$n_faltantes_disfrazados, memoria$columnas$columna
      )
      expect_equal(motor$n[names(esperado)], esperado, info = tipo)
      ordenar <- function(x) x[match(names(datos), x$columna, nomatch = 0L), ]
      expect_equal(
        ordenar(motor$con_vecinos), ordenar(memoria$meta$centinelas_con_vecinos),
        ignore_attr = "row.names", info = tipo
      )
    }
  }
}

test_that("SQLite cuenta lo mismo que la memoria", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  .cv_contra_la_memoria(con, c("INTEGER", "REAL", "VARCHAR(20)"))
})

test_that("DuckDB cuenta lo mismo que la memoria", {
  skip_on_cran()
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  .cv_contra_la_memoria(con, c("BIGINT", "DECIMAL(38,0)", "DOUBLE"))
})

test_that("entre dos perfiles de hoy, que crezcan los vecinos no es un cambio", {
  skip_on_cran()
  # Con nueve vecinos los ocho 999 se cuentan; con diez, no.
  x <- function(vecinos) {
    v <- c(rep(vecinos, 2), 1, 5000, rep(999, 8))
    c(v, rep(3000, 400 - length(v)))
  }
  nueve <- .cv_perfil(x(c(902:904, 906:909, 1001, 1002)))
  diez <- .cv_perfil(x(c(901:904, 906:909, 1001, 1002)), "2026-02-15")
  expect_equal(c(nueve$columnas$n_faltantes_disfrazados,
                 diez$columnas$n_faltantes_disfrazados), c(8, 0))
  afirma <- function(a, b) {
    r <- as.data.frame(suppressMessages(comparar_perfiles(a, b)))
    r[r$cambio %in% c("modificado", "aparecido", "resuelto") &
        (r$aspecto == "faltantes" |
           grepl("faltantes", paste(r$valor_anterior, r$valor_actual))), ]
  }
  expect_identical(nrow(afirma(nueve, diez)), 0L)
  diez <- .cv_perfil(x(c(901:904, 906:909, 1001, 1002)))
  expect_identical(nrow(afirma(diez, .cv_perfil(
    x(c(902:904, 906:909, 1001, 1002)), "2026-02-15"
  ))), 0L)
})
