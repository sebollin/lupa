# Un `numeric` de PostgreSQL guarda numeros que no entran en un doble. Con
# `bloque_filas` R los lee como infinitos, y de 1e400, 2e400, 2e400, 5 y 7 se
# publicaba un maximo de 7, tres distintos y una moda `Inf`, `calculado`. En la
# muestra pasaba lo mismo con un decimal comun al lado.
testthat::skip_on_cran()

.ded_magnitudes <- c("minimo", "maximo", "media", "mediana", "desvio", "n_ceros",
                     "n_negativos")
.ded_contadas <- c("n_distintos", "moda", "frecuencia_moda")

.ded_probar <- function(motor, casos, comprobar) {
  .mlo_con_tablas(motor, "lupa_ded", function(con) {
    for (nombre in names(casos)) {
      celdas <- casos[[nombre]]
      .mlo_borrar(con, "lupa_ded")
      DBI::dbExecute(con, "CREATE TABLE lupa_ded (id INTEGER NOT NULL PRIMARY KEY, v numeric)")
      DBI::dbExecute(con, paste0("INSERT INTO lupa_ded VALUES ", paste0(
        "(", seq_along(celdas), ", ", celdas, ")", collapse = ", "
      )))
      for (via in list(list(), list(bloque_filas = 3L),
                       list(bloque_filas = 3L, metricas = c("validos", "distintos", "moda")),
                       list(universo = "muestra_motor", muestra_motor = 100))) {
        r <- .mlo_callar(do.call(perfilar_dbi, c(
          list(con, "lupa_ded", fecha = "2026-01-15"), via
        )))
        fila <- function(bloque) {
          z <- r[[bloque]]$columnas
          z[z$columna == "v", ]
        }
        sql <- r$resumen_tabla$sql
        sql <- sql[sql$columna %in% "v", ]
        comprobar(nombre, via, fila("resumen_tabla"), fila("perfil_muestra"),
                  stats::setNames(sql$estado, sql$metrica),
                  stats::setNames(sql$motivo, sql$metrica),
                  r$resumen_tabla$cobertura)
      }
    }
  })
}

test_that("lo que no entra en un doble no se publica con otro valor", {
  casos <- list(
    arriba = c("1e400", "2e400", "2e400", "5", "7"), abajo = c("-1e400", "5", "5", "7"),
    con_decimal = c("1e400", "1.5", "2.5", "2.5"), solos = c("1e400", "2e400"),
    con_nan = c("1e400", "'NaN'", "5", "7")
  )
  distintos <- c(arriba = 4, abajo = 3, con_decimal = 3, solos = 2, con_nan = 3)
  comprobar <- function(nombre, via, tabla, muestra, estado, motivo, cobertura) {
    info <- paste(nombre, paste(names(via), collapse = " "))
    celdas <- casos[[nombre]]
    ausentes <- sum(celdas == "'NaN'")
    expect_equal(as.numeric(tabla$n_validos), length(celdas) - ausentes, info = info)
    expect_equal(as.numeric(tabla$n_faltantes), ausentes, info = info)
    for (z in list(tabla, muestra)) {
      expect_true(all(is.na(unlist(z[c("minimo", "maximo", "media", "desvio")]))),
                  info = info)
      expect_true(is.na(z$n_distintos) || z$n_distintos == distintos[[nombre]], info = info)
      expect_false(z$moda %in% "Inf", info = info)
      if (!is.na(z$n_negativos)) {
        expect_equal(as.numeric(z$n_negativos), sum(startsWith(celdas, "-")), info = info)
      }
      # La mediana de los valores, no la de los que entraron.
      if (!is.na(z$mediana)) {
        expect_equal(z$mediana, c(abajo = 5, con_nan = 7)[[nombre]], info = info)
      }
    }
    if ("bloque_filas" %in% names(via)) {
      pedidas <- intersect(c(.ded_magnitudes, .ded_contadas), names(estado)[
        !estado %in% "no_solicitado"
      ])
      expect_identical(unique(unname(estado[pedidas])), "no_disponible", info = info)
      expect_match(motivo[["n_distintos"]], "doble", fixed = TRUE, info = info)
    }
    expect_false("divergencia" %in% cobertura$estado, info = info)
  }
  .ded_probar("pg", casos, comprobar)
  .ded_probar("pg93", casos, comprobar)
})

test_that("un infinito guardado se sigue publicando, y el que tiene al lado uno que no entra, no", {
  comprobar <- function(nombre, via, tabla, muestra, estado, motivo, cobertura) {
    info <- paste(nombre, paste(names(via), collapse = " "))
    if (nombre == "mezcla") {
      expect_true(is.na(tabla$n_distintos) || tabla$n_distintos == 3, info = info)
      expect_equal(as.numeric(muestra$n_distintos), 3, info = info)
      expect_true(is.na(tabla$maximo) && is.na(muestra$maximo), info = info)
      return(invisible())
    }
    # Sin la suma exacta no se sabe de donde sale el infinito.
    if ("metricas" %in% names(via)) {
      expect_identical(estado[["n_distintos"]], "no_disponible", info = info)
      expect_match(motivo[["n_distintos"]], "no se sabe", fixed = TRUE, info = info)
      return(invisible())
    }
    expect_equal(as.numeric(tabla$n_distintos), 4, info = info)
    expect_identical(tabla$moda, "Inf", info = info)
    expect_equal(c(tabla$minimo, tabla$maximo, tabla$media), c(7, 10, 8.5), info = info)
  }
  .ded_probar("pg", list(
    guardado = c("'Infinity'", "'Infinity'", "'-Infinity'", "10", "7"),
    mezcla = c("1e400", "'Infinity'", "'Infinity'", "5")
  ), comprobar)
})

test_that("la muestra no convierte a doble una columna con un numero que no entra", {
  skip_if_not_installed("bit64")
  leer <- function(x) .convertir_enteros_ancho_muestra_dbi(
    data.frame(x = x), "x", c(x = "numeric")
  )$datos$x
  enorme <- paste0("1", strrep("0", 400L))
  expect_identical(leer(c(enorme, "1.5")), c(enorme, "1.5"))
  expect_identical(leer(c("Infinity", "-Infinity", "1.5")), c(Inf, -Inf, 1.5))
  expect_identical(leer(c("1.5", NA, "2")), c(1.5, NA, 2))
})
