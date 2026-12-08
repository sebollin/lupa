# Una celda declarada ausencia -`cadenas_ausencia`, `sentinelas_numericos`- no
# es un valor en ninguna familia de `perfilar()`: la verdad de cada caso es el
# perfil de la misma tabla con esas celdas en `NA`. Lo que no esta declarado no
# se excluye.

fecha_fija_familias <- as.POSIXct("2026-12-03 12:00:00", tz = "UTC")

perfil_familias <- function(datos, ...) {
  suppressWarnings(perfilar(datos, fecha = fecha_fija_familias, ...))
}

tipos_de <- function(perfil, columna = NULL) {
  h <- perfil$hallazgos
  if (!is.null(columna)) h <- h[h$columna %in% columna, , drop = FALSE]
  as.character(h$tipo_hallazgo)
}

hallazgo_de <- function(perfil, tipo) {
  perfil$hallazgos[perfil$hallazgos$tipo_hallazgo == tipo, , drop = FALSE]
}

test_that("una cadena declarada no rompe ni calla una relacion de orden", {
  skip_on_cran()
  # Sin violaciones reales: el `-1` declarado de la fila 30 no es un fin
  # anterior a su inicio.
  sin_real <- data.frame(
    ini = as.character(1:30), fin = c(as.character(10:38), "-1"),
    stringsAsFactors = FALSE
  )
  perfil <- perfil_familias(
    sin_real, cadenas_ausencia = "-1", analizar_dependencias = FALSE
  )
  expect_false("relacion_orden_columnas" %in% tipos_de(perfil))

  # Con una violacion real en la fila 29: sobre las 29 filas validas se cumple
  # en 28, y el hallazgo tiene que salir nombrando solo esa fila.
  con_real <- data.frame(
    ini = as.character(1:30), fin = c(as.character(10:37), "5", "-1"),
    stringsAsFactors = FALSE
  )
  perfil <- perfil_familias(
    con_real, cadenas_ausencia = "-1", analizar_dependencias = FALSE
  )
  orden <- hallazgo_de(perfil, "relacion_orden_columnas")
  expect_equal(nrow(orden), 1L)
  expect_equal(orden$n_afectados, 1)
  expect_equal(orden$n_evaluados, 29)
  expect_equal(orden$trazabilidad[[1L]]$indices_fila, 29L)

  # Un centinela numerico declarado, en un numero sin clase, tampoco.
  numerico <- data.frame(ini = as.numeric(1:30), fin = c(as.numeric(10:38), -999))
  perfil <- perfil_familias(
    numerico, sentinelas_numericos = -999, analizar_dependencias = FALSE
  )
  expect_false("relacion_orden_columnas" %in% tipos_de(perfil))
})

test_that("las dependencias leen las cadenas declaradas como ausencia", {
  skip_on_cran()
  grupo <- rep(sprintf("G%02d", 1:20), each = 10)
  monto <- rep(as.character((1:20) * 100L), each = 10)
  monto[seq(10, 200, by = 10)] <- "-1"
  datos <- data.frame(grupo = grupo, monto = monto, stringsAsFactors = FALSE)
  verdad <- datos
  verdad$monto[verdad$monto == "-1"] <- NA

  perfil <- perfil_familias(datos, cadenas_ausencia = "-1")
  esperado <- perfil_familias(verdad, cadenas_ausencia = "-1")
  dep <- perfil$dependencias
  expect_true(any(dep$determinante == "grupo" & dep$dependiente == "monto"))
  expect_equal(
    as.data.frame(perfil$dependencias)[, c("determinante", "dependiente",
                                           "cumplimiento", "n_evaluados")],
    as.data.frame(esperado$dependencias)[, c("determinante", "dependiente",
                                             "cumplimiento", "n_evaluados")]
  )

  # La forma por columna da lo mismo.
  por_columna <- perfil_familias(datos, cadenas_ausencia = list(monto = "-1"))
  expect_equal(
    as.data.frame(por_columna$dependencias)$n_evaluados,
    as.data.frame(esperado$dependencias)$n_evaluados
  )

  # Una contradiccion real en una dependencia casi exacta sale aunque haya
  # una celda declarada por grupo.
  casi <- datos
  casi$monto[[1L]] <- "999"
  perfil <- perfil_familias(
    casi, cadenas_ausencia = "-1", umbral_dependencia = 0.95
  )
  funcional <- hallazgo_de(perfil, "relacion_funcional_columnas")
  expect_equal(nrow(funcional), 1L)
  expect_equal(funcional$n_afectados, 1)
})

test_that("un centinela declarado no es un valor concentrado en integer64 ni en units", {
  skip_on_cran()
  valores <- c(rep(-999, 10), 1:20)
  datos <- list(
    entero = data.frame(x = as.integer(valores)),
    entero64 = if (requireNamespace("bit64", quietly = TRUE)) {
      data.frame(x = bit64::as.integer64(valores))
    },
    unidades = if (requireNamespace("units", quietly = TRUE)) {
      data.frame(x = units::set_units(valores, "m"))
    }
  )
  datos <- Filter(Negate(is.null), datos)
  skip_if(length(datos) < 2L, "faltan bit64 y units")
  for (nombre in names(datos)) {
    perfil <- perfil_familias(
      datos[[nombre]], sentinelas_numericos = -999,
      analizar_dependencias = FALSE
    )
    expect_false("valor_concentrado" %in% tipos_de(perfil), label = nombre)
  }
})

test_that("una fecha escrita y declarada no entra en las reglas ni en el resumen de fechas", {
  skip_on_cran()
  fechas <- format(as.Date("2008-01-01") + (1:40) * 50)
  nacimiento <- fechas
  nacimiento[c(6L, 18L)] <- "1850-01-01"
  datos <- data.frame(fecha_nacimiento = nacimiento, stringsAsFactors = FALSE)
  verdad <- datos
  verdad$fecha_nacimiento[c(6L, 18L)] <- NA
  perfil <- perfil_familias(datos, cadenas_ausencia = "1850-01-01")
  esperado <- perfil_familias(verdad, cadenas_ausencia = "1850-01-01")
  fila <- perfil$columnas
  expect_identical(fila$minimo_fecha, esperado$columnas$minimo_fecha)
  expect_identical(fila$n_fechas_resumidas, esperado$columnas$n_fechas_resumidas)
  expect_identical(fila$n_outliers, esperado$columnas$n_outliers)
  expect_equal(fila$n_valores_excluidos_resumen, 2L)
  expect_equal(fila$n_faltantes_disfrazados, 2L)
  expect_identical(fila$estado_resumen_cuantitativo, "calculados_sobre_valores")
  expect_false("fecha_nacimiento_fuera_rango" %in% tipos_de(perfil))

  alta <- format(as.Date("2013-01-01") + (1:40) * 60)
  alta[c(9L, 22L, 31L, 35L)] <- "9999-12-31"
  perfil <- perfil_familias(
    data.frame(fecha_alta = alta, stringsAsFactors = FALSE),
    cadenas_ausencia = "9999-12-31"
  )
  expect_false(any(c("fecha_futura", "fecha_centinela") %in% tipos_de(perfil)))
  expect_equal(perfil$columnas$n_faltantes_disfrazados, 4L)
})

test_that("Inf, NaN y un entero enorme declarados no llegan a las cifras", {
  skip_on_cran()
  for (marca in c("Inf", "-Inf", "NaN")) {
    x <- as.character(1:30)
    x[c(4L, 9L)] <- marca
    perfil <- perfil_familias(
      data.frame(x = x, stringsAsFactors = FALSE), cadenas_ausencia = marca,
      analizar_dependencias = FALSE
    )
    fila <- perfil$columnas
    expect_false("valores_no_finitos" %in% tipos_de(perfil), label = marca)
    expect_equal(
      fila$n_nan + fila$n_infinito_positivo + fila$n_infinito_negativo, 0L,
      label = marca
    )
    expect_equal(fila$n_valores_excluidos_resumen, 2L, label = marca)
    expect_equal(fila$n_faltantes_disfrazados, 2L, label = marca)
  }

  enorme <- paste0("9", strrep("0", 309))
  x <- c(enorme, as.character(1:29))
  perfil <- perfil_familias(
    data.frame(x = x, stringsAsFactors = FALSE), cadenas_ausencia = enorme,
    analizar_dependencias = FALSE
  )
  fila <- perfil$columnas
  expect_false("integer64_fuera_precision_double" %in% tipos_de(perfil))
  expect_equal(fila$maximo, 29)
  expect_equal(fila$mediana, 15)
  expect_equal(fila$n_valores_excluidos_resumen, 1L)
})

test_that("la secuencia entera no cuenta las posiciones de un centinela declarado", {
  skip_on_cran()
  x <- 1:40
  x[c(5L, 12L, 19L)] <- -5555L
  verdad <- x
  verdad[c(5L, 12L, 19L)] <- NA
  perfil <- perfil_familias(
    data.frame(x = x), sentinelas_numericos = -5555,
    analizar_dependencias = FALSE
  )
  esperado <- perfil_familias(
    data.frame(x = verdad), sentinelas_numericos = -5555,
    analizar_dependencias = FALSE
  )
  campos <- c("secuencia_entera_densa", "n_posiciones_secuencia_entera",
              "hueco_maximo_secuencia_entera", "salto_de_escala_secuencia_entera")
  expect_identical(perfil$columnas[campos], esperado$columnas[campos])
  expect_equal(perfil$columnas$n_posiciones_secuencia_entera, 40)
})

test_that("lo que no se declara no se excluye", {
  skip_on_cran()
  # Una cadena no toca una columna numerica: el -5555 sigue siendo el minimo.
  datos <- data.frame(x = c(-5555L, 1:29), fin = c(-5555L, 10:38))
  perfil <- perfil_familias(datos, cadenas_ausencia = "-5555")
  sin_declarar <- perfil_familias(datos)
  expect_identical(perfil$columnas$minimo, sin_declarar$columnas$minimo)
  expect_identical(
    as.character(perfil$hallazgos$tipo_hallazgo),
    as.character(sin_declarar$hallazgos$tipo_hallazgo)
  )

  # La forma por columna no alcanza a la columna que no nombra.
  texto <- data.frame(
    a = c(as.character(1:29), "-1"), b = c(as.character(1:29), "-1"),
    stringsAsFactors = FALSE
  )
  perfil <- perfil_familias(
    texto, cadenas_ausencia = list(a = "-1"), analizar_dependencias = FALSE
  )
  expect_equal(perfil$columnas$minimo, c(1, -1))
})

test_that("perfilar_por() lee la misma ausencia declarada en cada grupo", {
  skip_on_cran()
  datos <- data.frame(
    g = rep(c("A", "B"), 30), ini = as.character(1:60),
    fin = as.character(10:69), stringsAsFactors = FALSE
  )
  # Una sola celda declarada en el grupo B: con ella el grupo cumple el orden
  # en 29 de 30 filas y se acusaba la fila 40.
  datos$fin[[40L]] <- "-1"
  por <- suppressWarnings(perfilar_por(
    datos, por = "g", min_filas = 10L, cadenas_ausencia = "-1",
    fecha = fecha_fija_familias
  ))
  expect_false("relacion_orden_columnas" %in% as.character(por$tipo_hallazgo))
})
