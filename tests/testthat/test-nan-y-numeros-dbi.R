# Una columna con `NaN` da las cifras de la memoria en toda via, sea `numeric` o
# de coma flotante. El `numeric` de PostgreSQL quedaba en la muestra como texto,
# con la moda "NaN" y sin media -y sin aviso con la muestra del motor-; y con
# tantos `NaN` como numeros, los ceros y los negativos quedaban sin cifra, porque
# los `NaN` se restaban dos veces de los valores utilizables.
testthat::skip_on_cran()

.nyn_campos <- c(
  "n_faltantes", "n_distintos", "moda", "frecuencia_moda", "minimo", "maximo",
  "media", "mediana", "desvio", "n_ceros", "n_negativos"
)

.nyn_casos <- list(
  iguales = c(rep("NaN", 4L), "10", "10", "10", "7"),
  mas_nan = c(rep("NaN", 6L), "0", "0", "-3", "7.5"),
  con_nulo = c("NaN", "NaN", NA, "5", "5", "6"),
  un_numero = c("NaN", "NaN", "NaN", "5")
)

.nyn_infinitos <- list(
  infinito = c("Infinity", "Infinity", "Infinity", "-Infinity", "10", "10", "7", "NaN"),
  menos = c("-Infinity", "-Infinity", "Infinity", "Infinity", "3")
)

.nyn_probar <- function(motor, tipos, casos, bloques = TRUE) {
  .mlo_con_tablas(motor, "lupa_nyn", function(con) {
    vias <- list(
      omision = list(),
      muestra = list(universo = "muestra_motor", muestra_motor = 1000)
    )
    if (bloques) vias$bloques <- list(bloque_filas = 3L)
    for (tipo in tipos) for (caso in names(casos)) {
      x <- casos[[caso]]
      .mlo_borrar(con, "lupa_nyn")
      DBI::dbExecute(con, paste0(
        "CREATE TABLE lupa_nyn (id INTEGER NOT NULL PRIMARY KEY, x ", tipo, ")"
      ))
      DBI::dbExecute(con, paste0(
        "INSERT INTO lupa_nyn VALUES ", paste0(
          "(", seq_along(x), ", ", ifelse(is.na(x), "NULL", paste0("'", x, "'")),
          ")", collapse = ", "
        )
      ))
      memoria <- .mlo_callar(perfilar(
        data.frame(x = as.numeric(x)), fecha = "2026-01-15"
      ))$columnas
      for (via in names(vias)) {
        r <- .mlo_callar(do.call(perfilar_dbi, c(
          list(con, "lupa_nyn", fecha = "2026-01-15"), vias[[via]]
        )))
        for (bloque in c("resumen_tabla", "perfil_muestra")) {
          z <- r[[bloque]]$columnas
          z <- z[z$columna == "x", ]
          for (campo in .nyn_campos) {
            de <- memoria[[campo]]
            a <- z[[campo]]
            if (is.numeric(de)) {
              de <- as.numeric(de)
              a <- as.numeric(a)
            }
            expect_equal(a, de, info = paste(motor, tipo, caso, via, bloque, campo))
          }
        }
        cb <- r$resumen_tabla$cobertura
        expect_identical(cb$elemento[cb$estado == "divergencia"], character(),
                         info = paste(motor, tipo, caso, via))
      }
    }
  })
}

test_that("con NaN las cifras son las de la memoria en DuckDB", {
  .nyn_probar("duckdb", c("DOUBLE", "REAL"), c(.nyn_casos, .nyn_infinitos),
              bloques = FALSE)
})

test_that("con NaN las cifras son las de la memoria en PostgreSQL", {
  .nyn_probar("pg", c("numeric", "double precision"),
              c(.nyn_casos, .nyn_infinitos))
  .nyn_probar("pg", "numeric(18,4)", .nyn_casos)
})

test_that("con NaN las cifras son las de la memoria en PostgreSQL 9.3", {
  .nyn_probar("pg93", c("numeric", "numeric(18,4)"), .nyn_casos)
  .nyn_probar("pg93", "double precision", c(.nyn_casos, .nyn_infinitos))
})

test_that("el NaN de un decimal traido como texto se lee como NaN", {
  skip_if_not_installed("bit64")
  leer <- function(x, tipo = "numeric") {
    .convertir_enteros_ancho_muestra_dbi(
      data.frame(x = x, stringsAsFactors = FALSE), "x", c(x = tipo)
    )
  }
  r <- leer(c("NaN", "10", NA, "7.5"))
  expect_identical(r$datos$x, c(NaN, 10, NA, 7.5))
  expect_identical(is.nan(r$datos$x), c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(nrow(r$cobertura), 0L)
  # Lo que no es un numero sigue dejando la columna como texto, y se declara.
  r <- leer(c("NaN", "10", "diez"))
  expect_identical(r$datos$x, c(NA, "10", "diez"))
  expect_equal(nrow(r$cobertura), 1L)
  # Sin `NaN`, los enteros siguen siendo enteros.
  expect_identical(leer(c("10", NA, "7"))$datos$x, c(10L, NA, 7L))
})

test_that("los utilizables descuentan el NaN una sola vez", {
  # Cuatro numeros y cuatro NaN; tres numeros, un infinito y dos NaN.
  expect_identical(.utilizables_dbi(4, 4, 4), 4)
  expect_identical(.utilizables_dbi(4, 3, 2), 3)
  # Sin la cuenta de NaN, la resta de siempre; nunca mas que los validos.
  expect_identical(.utilizables_dbi(4, 1, NA), 3)
  expect_identical(.utilizables_dbi(4, 1, NULL), 3)
  expect_identical(.utilizables_dbi(4, 0, 4), 4)
  expect_identical(.utilizables_dbi(4, NA, 4), NA_real_)
})

test_that("con NaN en la tabla, una muestra que perdio los numeros se declara", {
  fila <- function(n, faltantes, excluidos, nan, ...) {
    data.frame(columna = "x", n = n, n_faltantes = faltantes,
               n_validos = n - faltantes,
               n_valores_excluidos_resumen = excluidos, n_nan = nan,
               n_distintos = 0, ...)
  }
  # Mil filas, 500 numeros y 500 NaN: cien filas sin ningun numero no son azar.
  muestra <- fila(100, 100, 50, 50)
  tabla <- fila(1000, 500, 500, NA, n_utilizables_dbi = 500)
  expect_false(.na_explicado_por_muestra_dbi("media", muestra, "x", tabla, TRUE))
  # Con un solo numero en la tabla, si.
  tabla <- fila(1000, 999, 999, NA, n_utilizables_dbi = 1)
  expect_true(.na_explicado_por_muestra_dbi("media", muestra, "x", tabla, TRUE))
})

test_that("el infinito de un decimal se escribe como el de un doble", {
  expect_identical(.texto_moda_decimal_dbi("Infinity", "numeric"), "Inf")
  expect_identical(.texto_moda_decimal_dbi("-Infinity", "numeric(10,2)"), "-Inf")
  expect_identical(.texto_moda_decimal_dbi("10.5", "numeric"), "10.5")
  # En una columna de texto es una palabra.
  expect_identical(.texto_moda_decimal_dbi("Infinity", "text"), "Infinity")
  expect_identical(.texto_moda_decimal_dbi(NA_character_, "numeric"), NA_character_)
})

test_that("un NaN no cambia como se leen los enteros de al lado", {
  skip_if_not_installed("bit64")
  # El aviso es de bit64: un entero de estos no entra en un doble.
  leer <- function(x) suppressWarnings(
    .convertir_enteros_ancho_muestra_dbi(
      data.frame(x = x, stringsAsFactors = FALSE), "x", c(x = "numeric")
    ), classes = "warning"
  )
  # Lo que no entra en un doble queda en la clase de siempre, sin el `NaN`, y la
  # cuenta de los `NaN` va aparte.
  anchos <- c("10", "9223372036854775808", "9223372036854775809")
  r <- leer(c(anchos, "NaN"))
  expect_identical(r$datos$x, c(leer(anchos)$datos$x, NA))
  expect_identical(r$nan$x, c(FALSE, FALSE, FALSE, TRUE))
  de_64 <- c("10", "9007199254740993")
  r <- leer(c("NaN", de_64, NA))
  expect_s3_class(r$datos$x, "integer64")
  expect_identical(as.character(r$datos$x), c(NA, de_64, NA))
  expect_identical(r$nan$x, c(TRUE, FALSE, FALSE, FALSE))
  # Lo que entra en un doble lo recibe en su celda.
  r <- leer(c("10", "NaN", "3000000000"))
  expect_identical(r$datos$x, c(10, NaN, 3e9))
  expect_length(r$nan, 0L)
})

test_that("los NaN apartados se cuentan y se publican como en la memoria", {
  # La columna quedo como texto y sus dos `NaN`, como ausencias.
  datos <- data.frame(id = 1:7, stringsAsFactors = FALSE, x = c(
    NA, NA, "9007199254740993", "9007199254740993", "7", NA, "8"
  ))
  # La octava fila se leyo y no entro en la muestra recortada.
  apartados <- list(x = c(TRUE, TRUE, rep(FALSE, 5L), TRUE))
  con_nan <- .con_nan_apartados_dbi(datos, apartados)
  memoria <- data.frame(id = 1:7, x = c(NaN, NaN, 5, 5, 7, NA, 8))
  hallazgo <- function(p) {
    h <- p$hallazgos[p$hallazgos$tipo_hallazgo == "valores_no_finitos", ]
    rownames(h) <- NULL
    h
  }
  for (regla in list(NULL, list(x = ~ id != 2))) {
    a <- .mlo_callar(perfilar(con_nan, aplicabilidad = regla, fecha = "2026-01-15"))
    b <- .mlo_callar(perfilar(memoria, aplicabilidad = regla, fecha = "2026-01-15"))
    for (campo in c("n_nan", "n_valores_excluidos_resumen", "n_faltantes")) {
      expect_identical(a$columnas[[campo]], b$columnas[[campo]], info = campo)
    }
    expect_identical(nrow(hallazgo(a)), 1L)
    for (campo in setdiff(names(hallazgo(b)), "trazabilidad")) {
      expect_identical(hallazgo(a)[[campo]], hallazgo(b)[[campo]], info = campo)
    }
    expect_identical(hallazgo(a)$trazabilidad[[1L]]$indices_fila,
                     if (is.null(regla)) 1:2 else 1L)
  }
  # Sin ninguno no queda marca, y con ella el tamano publicado es el mismo.
  expect_identical(.con_nan_apartados_dbi(datos, list(x = rep(FALSE, 8L))), datos)
  expect_identical(.mlo_callar(perfilar(con_nan))$meta$bytes_sonda,
                   .mlo_callar(perfilar(datos))$meta$bytes_sonda)
})

test_that("con enteros enormes y un NaN, los distintos y la moda no se funden", {
  for (motor in c("pg", "pg93")) .mlo_con_tablas(motor, "lupa_nyn", function(con) {
    valores <- c(rep("10", 3L), rep("9223372036854775808", 2L),
                 rep("9223372036854775809", 2L), "'NaN'")
    DBI::dbExecute(con, "CREATE TABLE lupa_nyn (id integer PRIMARY KEY, x numeric)")
    DBI::dbExecute(con, paste0(
      "INSERT INTO lupa_nyn VALUES ",
      paste0("(", seq_along(valores), ", ", valores, ")", collapse = ", ")
    ))
    for (via in list(list(), list(universo = "muestra_motor", muestra_motor = 1000),
                     list(metricas = "moda"), list(bloque_filas = 3L))) {
      r <- .mlo_callar(do.call(perfilar_dbi, c(
        list(con, "lupa_nyn", fecha = "2026-01-15"), via
      )))
      info <- paste(motor, paste(names(via), collapse = " "))
      z <- r$perfil_muestra$columnas
      z <- z[z$columna == "x", ]
      expect_identical(z$moda, "10", info = info)
      expect_equal(as.numeric(z$frecuencia_moda), 3, info = info)
      expect_equal(as.numeric(z$n_distintos), 3, info = info)
      expect_equal(as.numeric(z$n_faltantes), 1, info = info)
      expect_equal(as.numeric(z$n_nan), 1, info = info)
      h <- r$perfil_muestra$hallazgos
      expect_identical(h$evidencia[h$tipo_hallazgo == "valores_no_finitos"],
                       "NaN: 1; +Inf: 0; -Inf: 0", info = info)
      z <- r$resumen_tabla$columnas
      z <- z[z$columna == "x", ]
      # Una cifra del resumen es la buena o no esta.
      if (!is.na(z$n_distintos)) expect_equal(as.numeric(z$n_distintos), 3, info = info)
      if (!is.na(z$moda)) expect_identical(z$moda, "10", info = info)
      cb <- r$resumen_tabla$cobertura
      expect_false(any(c("x::moda", "x::n_distintos", "x::n_faltantes") %in%
                         cb$elemento[cb$estado == "divergencia"]), info = info)
    }
  })
})
