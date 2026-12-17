# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

.valores_fecha_muestra <- function(dos_columnas = FALSE) {
  meses <- c("ene", "feb", "mar", "abr", "may", "jun",
             "jul", "ago", "sep", "oct", "nov", "dic")
  for (i in 0:10000) {
    candidatos <- c(
      sprintf("%02d/%02d/%04d", (i %% 28L) + 1L, (i %% 12L) + 1L,
              2023L + (i %% 3L)),
      sprintf("%04d/%02d/%02d", 2023L + (i %% 3L), (i %% 12L) + 1L,
              (i %% 28L) + 1L),
      paste0((i %% 28L) + 1L, "-", meses[(i %% 12L) + 1L], "-",
             2020L + (i %% 4L)),
      sprintf("%04d-%02d-%02d", 2022L + (i %% 3L), 13L + (i %% 3L),
              (i %% 28L) + 1L),
      c("hola", "sin fecha", "desconocido", "xx", "n/a")[(i %% 5L) + 1L]
    )
    valores <- c(rep("2024-01-01", 95L), candidatos)
    prueba <- if (dos_columnas) {
      data.frame(
        inicio = valores, fin = rep("2025-01-01", 100L),
        stringsAsFactors = FALSE
      )
    } else {
      data.frame(fecha = valores, stringsAsFactors = FALSE)
    }
    indices <- lupa:::.indices_huella_tabla(prueba, 20L)$indices
    if (!any(indices > 95L)) return(valores)
  }
  NULL
}

test_that("el resumen de fechas declara lo que descarta la muestra", {
  valores <- .valores_fecha_muestra()
  expect_false(is.null(valores))
  perfil <- perfilar(
    data.frame(fecha = valores, stringsAsFactors = FALSE),
    muestra = 20L, analizar_dependencias = FALSE,
    ausencia_estructural = FALSE, proteger_datos_personales = FALSE
  )
  fila <- perfil$columnas[perfil$columnas$columna == "fecha", , drop = FALSE]
  cobertura <- perfil$cobertura_diagnosticos[
    perfil$cobertura_diagnosticos$diagnostico == "resumen_cuantitativo" &
      perfil$cobertura_diagnosticos$columna == "fecha", , drop = FALSE
  ]

  expect_equal(fila$n_fechas_resumidas, 95L)
  # El total que no entro al resumen. Los cinco quedaron afuera por PARSEO, no
  # por granularidad: esta columna no tiene ninguna fecha de solo mes.
  expect_equal(fila$n_valores_excluidos_resumen, 5L)
  # Y la atribucion por causa no se publica cuando hay muestra: el conteo de
  # granularidad sale de los formatos detectados SOBRE LA MUESTRA, mientras el
  # resumen corre sobre la columna entera, asi que el numero seria de otra
  # escala. `NA` y nunca cero, como el resto del paquete.
  expect_true(is.na(fila$n_fechas_excluidas_granularidad))
  # El estado nombra la RAZON. Estos cinco quedaron afuera por parseo -lo dice
  # el comentario de arriba, y esta columna no tiene ninguna fecha de solo mes-,
  # asi que la razon no es la granularidad. Hasta el 2026-09-05 este campo decia
  # `calculados_sobre_dias` en los dos casos, y quien lo leyera buscaba una
  # granularidad que no existia: el propio comentario de este test lo explicaba
  # y la asercion decia otra cosa.
  expect_equal(fila$estado_resumen_cuantitativo, "calculados_sobre_valores")
  expect_equal(nrow(cobertura), 1L)
  expect_match(cobertura$motivo, "5")
  expect_false("formatos_fecha_mixtos" %in%
                 as.character(perfil$hallazgos$tipo_hallazgo))
})

test_that("sin muestra el rango es completo y el descarte igual se declara", {
  valores <- c(
    rep("2024-01-01", 95L),
    "01/01/2023", "2023/12/31", "1-ene-2022", "2022-13-99", "hola"
  )
  perfil <- perfilar(
    data.frame(fecha = valores, stringsAsFactors = FALSE),
    muestra = Inf, analizar_dependencias = FALSE,
    ausencia_estructural = FALSE, proteger_datos_personales = FALSE
  )
  fila <- perfil$columnas[perfil$columnas$columna == "fecha", , drop = FALSE]

  expect_equal(fila$minimo_fecha, "2022-01-01")
  expect_equal(fila$maximo_fecha, "2024-01-01")
  expect_equal(fila$n_fechas_resumidas, 97L)
  # Cero por granularidad, y bien: ninguna de estas fechas es de solo mes.
  expect_equal(fila$n_fechas_excluidas_granularidad, 0L)
  # Pero tres de los cien valores presentes -`2022-13-99`, `hola` y el que no
  # convierte- tampoco entraron, y eso SE DECLARA aunque no haya muestreo. Antes
  # este caso decia `calculados` con cero cobertura: el mismo descarte ocurria y
  # solo cambiaba si se contaba, segun estuviera encendido el muestreo.
  expect_equal(fila$n_valores_excluidos_resumen, 3L)
  # Misma razon que arriba: `n_fechas_excluidas_granularidad` es CERO en este
  # caso, asi que el estado no puede nombrar la granularidad.
  expect_equal(fila$estado_resumen_cuantitativo, "calculados_sobre_valores")
  expect_equal(nrow(perfil$cobertura_diagnosticos[
    perfil$cobertura_diagnosticos$diagnostico == "resumen_cuantitativo" &
      perfil$cobertura_diagnosticos$columna == "fecha", , drop = FALSE
  ]), 1L)
})

test_that("el resumen numerico declara conversiones descartadas de la muestra", {
  valores <- c(rep("10", 99L), "no es numero")
  perfil <- perfilar(
    data.frame(valor = valores, stringsAsFactors = FALSE),
    muestra = 20L, analizar_dependencias = FALSE,
    ausencia_estructural = FALSE, proteger_datos_personales = FALSE
  )
  fila <- perfil$columnas[perfil$columnas$columna == "valor", , drop = FALSE]
  cobertura <- perfil$cobertura_diagnosticos[
    perfil$cobertura_diagnosticos$diagnostico == "resumen_cuantitativo" &
      perfil$cobertura_diagnosticos$columna == "valor", , drop = FALSE
  ]

  expect_equal(fila$minimo, 10)
  expect_equal(fila$maximo, 10)
  expect_equal(fila$n_valores_excluidos_resumen, 1L)
  expect_equal(fila$estado_resumen_cuantitativo, "calculados_sobre_valores")
  expect_equal(nrow(cobertura), 1L)
  expect_match(cobertura$motivo, "1")
})

test_that("el analisis temporal declara fechas que el formato muestreado no parsea", {
  valores <- .valores_fecha_muestra()
  expect_false(is.null(valores))
  datos <- data.frame(fecha = valores, stringsAsFactors = FALSE)
  perfil <- perfilar(
    datos, muestra = 20L, analizar_dependencias = FALSE,
    ausencia_estructural = FALSE, proteger_datos_personales = FALSE
  )
  resultado <- analizar_tiempo(
    datos, perfil = perfil, columnas = "fecha", frecuencia_dias = 1
  )

  expect_equal(resultado$resumen$n_fechas_excluidas_parseo, 5L)
  expect_equal(
    resultado$resumen$estado_resumen,
    "calculados_sobre_fechas_parseadas"
  )
  expect_equal(resultado$resumen$fecha_minima, as.Date("2024-01-01"))
})

test_that("la relacion de orden no compara columnas con conversion parcial", {
  valores <- .valores_fecha_muestra(dos_columnas = TRUE)
  expect_false(is.null(valores))
  perfil <- perfilar(
    data.frame(inicio = valores, fin = rep("2025-01-01", 100L)),
    muestra = 20L, analizar_dependencias = FALSE,
    ausencia_estructural = FALSE, proteger_datos_personales = FALSE
  )
  alcance <- perfil$meta$orden_columnas

  expect_equal(alcance$columnas_conversion_parcial, "inicio")
  expect_equal(alcance$n_valores_excluidos_conversion, 5)
  expect_equal(alcance$pares_descartados_conversion_parcial, 1)
  expect_false(any(perfil$hallazgos$tipo_hallazgo ==
                     "relacion_orden_columnas"))
})
