# Un marcador de ausencia con un espacio de Unicode al borde -el duro U+00A0, el
# fino U+202F, el ideografico U+3000, el de cifra U+2007- es el mismo marcador.
# "Al borde" es una sola definicion en el paquete, la de `n_espacios_borde`:
# los blancos ASCII y los separadores de Unicode. La comparacion de marcadores
# recortaba con `trimws()` -solo `[ \t\r\n]`-: el perfil contaba el espacio al
# borde y no el faltante disfrazado, y despues del plan recomendado la celda
# quedaba como texto. Lo mismo un centinela escrito y una fecha centinela. Lo
# que cuenta la memoria lo cuentan igual `perfilar_dbi()` y `medir_dbi()`, y el
# plan convierte exactamente lo contado.
testthat::skip_on_cran()

.meu_u <- function(...) intToUtf8(c(...))
.meu_fecha <- "2026-01-15"
.meu_sin_info <- function() {
  .meu_u(0x73, 0x69, 0x6e, 0x20, 0x69, 0x6e, 0x66, 0x6f, 0x72, 0x6d, 0x61,
         0x63, 0x69, 0xf3, 0x6e)
}
.meu_perfil <- function(datos, ...) {
  suppressWarnings(perfilar(
    datos, fecha = .meu_fecha, analizar_dependencias = FALSE, ...
  ))
}
.meu_disfrazados <- function(perfil) {
  perfil$columnas$n_faltantes_disfrazados[perfil$columnas$columna == "x"]
}

test_that("el marcador declarado con un espacio de Unicode al borde se cuenta", {
  marcador <- .meu_sin_info()
  for (borde in c(0xa0, 0x202f, 0x3000, 0x2007, 0x09)) {
    valor <- paste0(.meu_u(borde), marcador, .meu_u(borde))
    datos <- data.frame(x = c(valor, "Ana", "Beto", "Cata", "Dora"),
                        stringsAsFactors = FALSE)
    perfil <- .meu_perfil(datos, cadenas_ausencia = marcador)
    info <- sprintf("U+%04X", borde)
    expect_identical(as.integer(.meu_disfrazados(perfil)), 1L, info = info)
    # El plan recomendado convierte esa celda, y lo aplicado ya no la cuenta.
    plan <- planificar_limpieza(perfil, datos)
    salida <- suppressWarnings(aplicar(plan, datos))$datos
    expect_true(is.na(salida$x[[1L]]), info = info)
    expect_identical(salida$x[-1L], datos$x[-1L], info = info)
    expect_identical(
      as.integer(.meu_disfrazados(.meu_perfil(salida, cadenas_ausencia = marcador))),
      0L, info = info
    )
  }
  # Un espacio duro en el medio no es borde: no es el marcador.
  datos <- data.frame(
    x = c(paste0("sin", .meu_u(0xa0), "dato"), "Ana", "Beto", "Cata", "Dora"),
    stringsAsFactors = FALSE
  )
  expect_identical(as.integer(.meu_disfrazados(.meu_perfil(datos))), 0L)
})

test_that("los marcadores del catalogo, el centinela escrito y la fecha centinela tambien", {
  duro <- .meu_u(0xa0)
  catalogo <- data.frame(
    x = c(paste0(duro, "S/D", duro), paste0("N/A", .meu_u(0x202f)), "Ana",
          "Beto", "Cata", "Dora"),
    stringsAsFactors = FALSE
  )
  expect_identical(as.integer(.meu_disfrazados(.meu_perfil(catalogo))), 2L)
  numeros <- data.frame(
    x = c(paste0(duro, "-999"), "-999", "10", "20", "30", "40", "50", "60"),
    stringsAsFactors = FALSE
  )
  perfil <- .meu_perfil(numeros)
  expect_identical(as.integer(.meu_disfrazados(perfil)), 2L)
  # La accion de los centinelas, activada, marca las mismas dos celdas.
  plan <- planificar_limpieza(perfil, numeros)
  plan$aplicar[plan$estrategia == "convertir_sentinelas_numericos"] <- TRUE
  hecho <- suppressWarnings(aplicar(plan, numeros))
  registro <- hecho$registro
  expect_identical(
    as.integer(registro$n_cambiadas[
      registro$estrategia == "convertir_sentinelas_numericos"
    ]),
    2L
  )
  fechas <- data.frame(
    x = c(paste0(duro, "00-00-00"), "00-00-00", paste0("00-00-00", duro),
          format(as.Date("2020-01-01") + 0:11)),
    stringsAsFactors = FALSE
  )
  expect_identical(as.integer(.meu_disfrazados(.meu_perfil(fechas))), 3L)
})

test_that("perfilar_dbi() y medir_dbi() cuentan lo mismo que la memoria", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("duckdb")
  marcador <- .meu_sin_info()
  duro <- .meu_u(0xa0)
  datos <- data.frame(
    x = c(paste0(duro, marcador, duro), paste0("S/D", .meu_u(0x3000)), marcador,
          "Ana", "Beto", "Cata", NA),
    stringsAsFactors = FALSE
  )
  memoria <- .meu_disfrazados(.meu_perfil(datos, cadenas_ausencia = marcador))
  expect_identical(as.integer(memoria), 3L)
  nucleo <- metricas_nucleo()
  modelo_nulos <- modelo(instanciar(
    especializar(nucleo$NoNulo, valores_nulos = c(marcador, "S/D")), "t", "x"
  ))
  esperado <- suppressWarnings(medir(
    modelo_nulos, list(t = datos), id_medicion = "m", fecha = .meu_fecha,
    detalle = "resumen"
  ))
  for (motor in c("sqlite", "duckdb")) {
    con <- if (motor == "sqlite") {
      DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    } else {
      DBI::dbConnect(duckdb::duckdb(), ":memory:")
    }
    DBI::dbWriteTable(con, "t", datos)
    # Con `muestra` finita el resumen publica su propia cuenta de la tabla.
    r <- suppressWarnings(suppressMessages(perfilar_dbi(
      con, "t", fecha = .meu_fecha, cadenas_ausencia = marcador, muestra = 1000,
      avisar_costo_distintos = FALSE, avisar_costo_moda = FALSE,
      avisar_costo_mediana = FALSE
    )))
    columnas <- r$resumen_tabla$columnas
    expect_equal(
      as.numeric(columnas$n_faltantes_disfrazados[columnas$columna == "x"]),
      as.numeric(memoria), info = motor
    )
    obtenido <- suppressWarnings(medir_dbi(
      modelo_nulos, con, id_medicion = "m", fecha = .meu_fecha
    ))
    expect_identical(obtenido$numerador, esperado$numerador, info = motor)
    expect_identical(obtenido$resultado, esperado$resultado, info = motor)
    if (motor == "duckdb") DBI::dbDisconnect(con, shutdown = TRUE) else
      DBI::dbDisconnect(con)
  }
})
