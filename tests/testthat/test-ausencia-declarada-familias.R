# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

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

# Toda familia lee la tabla con la ausencia declarada en `NA`, tambien las que
# no se pensaron para ella: la verdad de cada caso es el perfil de la tabla con
# esas celdas en `NA`.
verdad_familias <- function(datos, columna, filas, ...) {
  datos[[columna]][filas] <- NA
  perfil_familias(datos, ...)
}

test_that("una fecha declarada no abre formatos de fecha mixtos ni ambiguos", {
  skip_on_cran()
  fechas <- c(format(as.Date("2020-01-01") + seq(0, 280, by = 10)), "01/01/1900")
  datos <- data.frame(fecha_evento = fechas, stringsAsFactors = FALSE)
  perfil <- perfil_familias(datos, cadenas_ausencia = "01/01/1900")
  expect_false(any(c("formatos_fecha_mixtos", "formato_fecha_ambiguo",
                     "anio_de_dos_digitos") %in% tipos_de(perfil)))
  expect_identical(perfil$columnas$estado_tipo_inferido, "confirmado")
  plan <- planificar_limpieza(perfil, datos)
  expect_false(any(c("desambiguar_fecha_en_origen", "convertir_fecha_confirmada") %in%
                     plan$estrategia))
  # La conversion a fecha no queda bloqueada por la celda declarada: el plan la
  # convierte a `NA` antes.
  aplicado <- aplicar(plan, datos)
  expect_s3_class(aplicado$datos$fecha_evento, "Date")
})

test_that("el predicado de aplicabilidad lee la celda declarada como indeterminada", {
  skip_on_cran()
  datos <- data.frame(
    edad = c(rep(30L, 15), rep(10L, 10), rep(-999L, 5)),
    licencia = c(paste0("L", 1:15), rep(NA, 10), paste0("L", 26:30)),
    stringsAsFactors = FALSE
  )
  perfil <- perfil_familias(
    datos, aplicabilidad = list(licencia = ~ edad >= 18),
    sentinelas_numericos = -999
  )
  fila <- perfil$columnas[perfil$columnas$columna == "licencia", ]
  expect_equal(fila$n_aplicabilidad_indeterminada, 5)
  expect_equal(fila$n_presentes_fuera_de_aplicabilidad, 0)
  expect_false("valor_fuera_de_aplicabilidad" %in% tipos_de(perfil))
})

test_that("una clave declarada con celdas declaradas tiene ausentes, no duplicados", {
  skip_on_cran()
  datos <- data.frame(id = c(1:28, -999L, -999L), v = 1:30)
  perfil <- perfil_familias(datos, clave = "id", sentinelas_numericos = -999)
  expect_true("clave_con_ausentes" %in% tipos_de(perfil))
  expect_false("clave_no_unica" %in% tipos_de(perfil))
})

test_that("las familias de texto, codigo y datos personales no leen la marca declarada", {
  skip_on_cran()
  correos <- paste0("persona", 1:15, "@ejemplo.org")
  datos <- data.frame(contacto = c(correos, rep("sin_correo", 15)),
                      stringsAsFactors = FALSE)
  perfil <- perfil_familias(datos, cadenas_ausencia = "sin_correo")
  esperado <- verdad_familias(datos, "contacto", 16:30,
                              cadenas_ausencia = "sin_correo")
  expect_identical(perfil$columnas$tipo_dato_personal,
                   esperado$columnas$tipo_dato_personal)
  expect_identical(perfil$columnas$poder_discriminante_dato_personal,
                   esperado$columnas$poder_discriminante_dato_personal)

  set.seed(7)
  codigos <- sprintf("%05d", sample(10000:99999, 300, TRUE))
  codigos[c(10L, 50L, 120L)] <- "999"
  perfil <- perfil_familias(
    data.frame(cod = codigos, stringsAsFactors = FALSE),
    cadenas_ausencia = "999", analizar_dependencias = FALSE
  )
  expect_false("largo_codigo_inconsistente" %in% tipos_de(perfil))

  peso <- c(paste0(seq(10, 290, by = 10), " kg"), "0 cm", "0 cm")
  perfil <- perfil_familias(
    data.frame(peso = peso, stringsAsFactors = FALSE),
    cadenas_ausencia = "0 cm", analizar_dependencias = FALSE
  )
  expect_false("unidades_mixtas" %in% tipos_de(perfil))
  expect_identical(perfil$columnas$numero_texto_unidad, "kg")
})

test_that("un centinela integer64 por encima de 2^53 se reconoce con sus cifras", {
  skip_on_cran()
  skip_if_not_installed("bit64")
  enorme <- bit64::as.integer64("99999999999999999")
  x <- bit64::as.integer64(100:129)
  x[29:30] <- enorme
  perfil <- perfil_familias(
    data.frame(id_big = x), sentinelas_numericos = enorme,
    analizar_dependencias = FALSE
  )
  fila <- perfil$columnas
  expect_equal(fila$n_faltantes_disfrazados, 2L)
  expect_equal(fila$maximo, 127)
  expect_false("integer64_fuera_precision_double" %in% tipos_de(perfil))
  # El doble que lo redondea (`1e17`) no se confunde con el declarado.
  vecino <- bit64::as.integer64(100:129)
  vecino[30] <- bit64::as.integer64("100000000000000000")
  perfil <- perfil_familias(
    data.frame(id_big = vecino), sentinelas_numericos = enorme,
    analizar_dependencias = FALSE
  )
  expect_equal(perfil$columnas$n_faltantes_disfrazados, 0L)
})

test_that("una columna casi toda declarada no pasa por identificador", {
  skip_on_cran()
  datos <- data.frame(nro_sanciones = c(1L, 2L, 3L, 4L, rep(-9L, 500)))
  perfil <- perfil_familias(datos, sentinelas_numericos = -9,
                            analizar_dependencias = FALSE)
  esperado <- verdad_familias(datos, "nro_sanciones", 5:504,
                              sentinelas_numericos = -9,
                              analizar_dependencias = FALSE)
  expect_identical("posible_identificador" %in% tipos_de(perfil),
                   "posible_identificador" %in% tipos_de(esperado))
  expect_false("posible_identificador" %in% tipos_de(perfil))
})

test_that("una fecha de mes declarada no cuenta como excluida por granularidad", {
  skip_on_cran()
  meses <- c(format(seq(as.Date("2015-01-01"), by = "month", length.out = 24),
                    "%Y-%m"), "1850-01")
  datos <- data.frame(x = meses, stringsAsFactors = FALSE)
  perfil <- perfil_familias(datos, cadenas_ausencia = "1850-01",
                            analizar_dependencias = FALSE)
  esperado <- verdad_familias(datos, "x", 25L, cadenas_ausencia = "1850-01",
                              analizar_dependencias = FALSE)
  expect_identical(perfil$columnas$n_fechas_excluidas_granularidad,
                   esperado$columnas$n_fechas_excluidas_granularidad)
})

test_that("perfilar_por() no arma un grupo con la marca declarada", {
  skip_on_cran()
  datos <- data.frame(
    grp = c(rep("G1", 20), rep("G2", 20), rep("zz_sin", 15)),
    v = seq_len(55), stringsAsFactors = FALSE
  )
  por <- suppressWarnings(perfilar_por(
    datos, por = "grp", min_filas = 10L, cadenas_ausencia = "zz_sin",
    fecha = fecha_fija_familias
  ))
  grupos <- unique(c(as.character(por$grupo),
                     as.character(attr(por, "cobertura_grupos")$grupo)))
  expect_false("zz_sin" %in% grupos)
})

test_that("perfilar_dbi() lee la ausencia declarada igual en los bloques y en la muestra", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  fechas <- format(as.Date("2015-01-01") + (1:36) * 30)
  datos <- data.frame(
    fec_ini = c(fechas, fechas[1:4]),
    fec_fin = c(format(as.Date(fechas) + 10), "1850-01-01", "1850-01-01",
                "9999-12-31", "9999-12-31"),
    stringsAsFactors = FALSE
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", datos)
  r <- suppressWarnings(perfilar_dbi(
    con, "t", estrategia_no_sql = "bloques", resumen_fechas = TRUE,
    cadenas_ausencia = c("1850-01-01", "9999-12-31"),
    periodos = c(inicio = "fec_ini", fin = "fec_fin"),
    analizar_dependencias = FALSE, fecha = fecha_fija_familias
  ))
  bloques <- r$resumen_tabla$columnas
  muestra <- r$perfil_muestra$columnas
  fila_b <- bloques[bloques$columna == "fec_fin", ]
  fila_m <- muestra[muestra$columna == "fec_fin", ]
  expect_equal(fila_b$n_fechas_centinela, fila_m$n_fechas_centinela)
  expect_equal(fila_b$n_fechas_futuras, fila_m$n_fechas_futuras)
  expect_equal(fila_b$n_fechas_futuras, 0)
  per_b <- r$resumen_tabla$meta$periodos
  per_m <- r$perfil_muestra$general$periodos
  expect_equal(per_b$n_fin_antes_inicio, per_m$n_fin_antes_inicio)
  expect_equal(per_b$n_fin_antes_inicio, 0)
})

test_that("el resumen SQL lee el predicado de aplicabilidad sin la celda declarada", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  datos <- data.frame(
    edad = c(rep(30L, 15), rep(10L, 10), rep(-999L, 5)),
    monto = c(seq(100, 1500, by = 100), rep(NA, 10), seq(2600, 3000, by = 100))
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", datos)
  argumentos <- list(
    aplicabilidad = list(monto = ~ edad >= 18), sentinelas_numericos = -999,
    analizar_dependencias = FALSE, fecha = fecha_fija_familias
  )
  r <- suppressWarnings(do.call(perfilar_dbi, c(list(con, "t"), argumentos)))
  memoria <- suppressWarnings(do.call(perfilar, c(list(datos), argumentos)))
  sql <- r$resumen_tabla$columnas
  fila_sql <- sql[sql$columna == "monto", ]
  fila_mem <- memoria$columnas[memoria$columnas$columna == "monto", ]
  expect_equal(fila_mem$n_aplicabilidad_indeterminada, 5)
  expect_equal(fila_sql$n_aplicables, fila_mem$n_aplicables)
  expect_equal(fila_sql$n_aplicabilidad_indeterminada,
               fila_mem$n_aplicabilidad_indeterminada)
})

test_that("una columna opcional cuenta su celda declarada como faltante disfrazado", {
  datos <- data.frame(x = c(1, NaN, -9, NA, 3, -9, 4))
  fila <- perfilar(
    datos, columnas_opcionales = "x", sentinelas_numericos = -9,
    analizar_dependencias = FALSE, fecha = fecha_fija_familias
  )$columnas
  expect_equal(fila$n_aplicables, 5)
  expect_equal(fila$n_no_aplica, 2)
  expect_equal(fila$n_faltantes_disfrazados, 2)
  expect_equal(fila$n_valores_excluidos_resumen, 2)
})

test_that("analizar(), perfilar_por() y los bloques arman el universo de perfilar()", {
  datos <- data.frame(
    edad = c(30, -999, 15, 40, NA, 22, -999, 50, 33),
    ingreso = c(100, 200, NA, 300, 400, 999999, 50, 60, 70)
  )
  argumentos <- list(
    aplicabilidad = list(ingreso = ~ edad >= 18),
    sentinelas_numericos = list(edad = -999)
  )
  fila <- suppressWarnings(do.call(perfilar, c(
    list(datos, analizar_dependencias = FALSE, fecha = fecha_fija_familias),
    argumentos
  )))$columnas
  fila <- fila[fila$columna == "ingreso", ]
  expect_equal(fila$n_aplicabilidad_indeterminada, 3)
  # El universo de las distribuciones de analizar() y el de perfilar_por().
  universo <- .universo_declarado_analisis(datos, argumentos)$mascaras[[2]]
  expect_equal(sum(attr(universo, "indeterminados_por_fila")), 3)
  por <- .resolver_aplicabilidad(
    datos, names(datos), character(), argumentos$aplicabilidad,
    sentinelas_numericos = argumentos$sentinelas_numericos
  )$mascaras[[2]]
  expect_equal(sum(attr(por, "indeterminados_por_fila")), 3)
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", datos)
  r <- suppressWarnings(do.call(perfilar_dbi, c(
    list(con, "t", bloque_filas = 3L, analizar_dependencias = FALSE,
         fecha = fecha_fija_familias),
    argumentos
  )))
  bloques <- r$resumen_tabla$columnas
  bloques <- bloques[bloques$columna == "ingreso", ]
  expect_equal(bloques$n_aplicables, fila$n_aplicables)
  expect_equal(bloques$n_no_aplica, fila$n_no_aplica)
  expect_equal(bloques$n_aplicabilidad_indeterminada, 3)
})

test_that("el resumen SQL cuenta con el mismo predicado el universo y las cifras", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  # El centinela 9999 cumple `edad >= 18`: con el predicado sin leerlo como NA
  # en la expresion de la columna, el minimo y los faltantes salian de otras
  # filas que las del universo.
  datos <- data.frame(
    edad = c(30, 9999, 15, 40, NA, 22, 9999, 50, 33),
    ingreso = c(100, NA, NA, 300, 400, 999999, 50, NA, 70)
  )
  argumentos <- list(
    aplicabilidad = list(ingreso = ~ edad >= 18),
    sentinelas_numericos = list(edad = 9999),
    analizar_dependencias = FALSE, fecha = fecha_fija_familias
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", datos)
  memoria <- suppressWarnings(do.call(perfilar, c(list(datos), argumentos)))
  r <- suppressWarnings(do.call(
    perfilar_dbi, c(list(con, "t", muestra = 1e6), argumentos)
  ))
  fila_mem <- memoria$columnas[memoria$columnas$columna == "ingreso", ]
  fila_sql <- r$resumen_tabla$columnas
  fila_sql <- fila_sql[fila_sql$columna == "ingreso", ]
  for (campo in c("n_aplicables", "n_no_aplica", "n_aplicabilidad_indeterminada",
                  "n_faltantes", "minimo", "maximo", "n_distintos")) {
    expect_equal(fila_sql[[campo]], fila_mem[[campo]], info = campo)
  }
  expect_equal(fila_mem$minimo, 70)
  # Una regla que lee cadenas declaradas entra en el SQL por sus escrituras
  # corrientes: con una muestra que es una parte sus cifras son las de la
  # memoria. Si hay otra escritura se declara, y la columna no publica cifras,
  # que contarian todas las filas y no las de la regla sin la ausencia.
  texto <- data.frame(
    g = c("a", "NS", "b", "a", NA, "NS", "a", "b", "a"),
    x = c(1, 2, NA, 4, 5, 6, NA, 8, 9)
  )
  DBI::dbWriteTable(con, "u", texto)
  argumentos <- list(
    aplicabilidad = list(x = ~ g == "a"), cadenas_ausencia = "NS",
    analizar_dependencias = FALSE, fecha = fecha_fija_familias
  )
  memoria <- suppressWarnings(do.call(perfilar, c(list(texto), argumentos)))
  fila_mem <- memoria$columnas[memoria$columnas$columna == "x", ]
  for (m in c(4, 1e6, Inf)) {
    r <- suppressWarnings(do.call(
      perfilar_dbi, c(list(con, "u", muestra = m), argumentos)
    ))
    fila_sql <- r$resumen_tabla$columnas
    fila_sql <- fila_sql[fila_sql$columna == "x", ]
    for (campo in c("n_aplicables", "n_faltantes", "minimo", "n_distintos")) {
      expect_equal(fila_sql[[campo]], fila_mem[[campo]], info = paste(m, campo))
    }
    expect_equal(nrow(r$resumen_tabla$meta$politica_ausencia$sin_aplicar), 0L)
  }
  texto$g[2] <- "nS"
  DBI::dbWriteTable(con, "u", texto, overwrite = TRUE)
  r <- suppressWarnings(do.call(
    perfilar_dbi, c(list(con, "u", muestra = 4L), argumentos)
  ))
  sin_aplicar <- r$resumen_tabla$meta$politica_ausencia$sin_aplicar
  expect_true("x" %in% sin_aplicar$columna[sin_aplicar$politica == "aplicabilidad"])
  fila_x <- r$resumen_tabla$columnas
  fila_x <- fila_x[fila_x$columna == "x", ]
  expect_true(is.na(fila_x$n_aplicables))
  expect_true(is.na(fila_x$n_faltantes))
})

test_that("una columna sin resumen cuantitativo no publica excluidos por la ausencia declarada", {
  datos <- data.frame(
    num = c(1:30, rep(-999, 10)),
    txt = c(rep(c("A", "B", "C"), 10), rep("SIN_DATO", 10)),
    fac = factor(c(rep(c("A", "B", "C"), 10), rep("SIN_DATO", 10))),
    stringsAsFactors = FALSE
  )
  p <- suppressWarnings(perfilar(
    datos, sentinelas_numericos = -999, cadenas_ausencia = "SIN_DATO",
    analizar_dependencias = FALSE, fecha = fecha_fija_familias
  ))
  col <- p$columnas
  expect_equal(col$n_valores_excluidos_resumen[col$columna == "num"], 10)
  expect_equal(col$n_valores_excluidos_resumen[col$columna == "txt"], 0)
  expect_equal(col$n_valores_excluidos_resumen[col$columna == "fac"], 0)
  expect_equal(col$n_faltantes_disfrazados[col$columna == "txt"], 10)
  cob <- p$cobertura_diagnosticos
  expect_false(any(cob$diagnostico == "resumen_cuantitativo" &
                     cob$columna %in% c("txt", "fac")))
})

test_that("comparar_perfiles() no afirma lo que decide solo un cambio de la ausencia declarada", {
  datos <- data.frame(
    id1 = c(1:20, -999, -999, -999),
    id2 = c(rep("K", 20), "SIN_DATO", "SIN_DATO", "SIN_DATO"),
    nom = c(paste0("Persona ", 1:20), "Persona 1", "Persona 2", "SIN_DATO"),
    a = c(seq(10, 29) * 1.0, -999, -999, -999),
    dup1 = c(as.character(1:20), "SIN_DATO", "SIN_DATO", "SIN_DATO"),
    stringsAsFactors = FALSE
  )
  sin <- suppressWarnings(perfilar(
    datos, clave = c("id1", "id2"), analizar_dependencias = FALSE,
    fecha = fecha_fija_familias
  ))
  con <- suppressWarnings(perfilar(
    datos, clave = c("id1", "id2"), analizar_dependencias = FALSE,
    fecha = fecha_fija_familias + 86400, sentinelas_numericos = -999,
    cadenas_ausencia = "SIN_DATO"
  ))
  deriva <- as.data.frame(comparar_perfiles(sin, con))
  datos_filas <- deriva[!startsWith(deriva$aspecto, "configuracion_"), ]
  expect_gt(nrow(datos_filas), 0)
  expect_true(all(datos_filas$cambio == "no_comparable"))
  expect_true(any(datos_filas$aspecto == "hallazgo" & is.na(datos_filas$columna)))
  # Con la misma declaracion, un cambio de los datos se sigue afirmando.
  otros <- datos
  otros$a[1:5] <- otros$a[1:5] * 10
  despues <- suppressWarnings(perfilar(
    otros, clave = c("id1", "id2"), analizar_dependencias = FALSE,
    fecha = fecha_fija_familias + 2 * 86400, sentinelas_numericos = -999,
    cadenas_ausencia = "SIN_DATO"
  ))
  deriva2 <- as.data.frame(comparar_perfiles(con, despues))
  rango <- deriva2[deriva2$columna %in% "a" & deriva2$aspecto == "rango", ]
  expect_equal(nrow(rango), 1)
  expect_equal(rango$cambio, "modificado")
})

test_that("analizar() y los consumidores con perfil leen la tabla sin la ausencia declarada", {
  datos <- data.frame(
    cat = c(rep(c("A", "B"), 25), rep("SIN_DATO", 10)),
    x = c(seq(1, 50), rep(-999, 10)),
    fec = c(format(as.Date("2022-01-01") + 0:49), rep("1900-01-01", 10)),
    stringsAsFactors = FALSE
  )
  declaracion <- list(
    sentinelas_numericos = -999, cadenas_ausencia = c("SIN_DATO", "1900-01-01")
  )
  a <- suppressWarnings(analizar(
    datos, fecha = fecha_fija_familias, argumentos_perfil = declaracion,
    medir_propuesta = TRUE
  ))
  v <- a$variables
  fila <- v[v[[intersect(c("columna", "variable"), names(v))[[1L]]]] == "cat", ]
  expect_equal(fila$n_niveles_observados, 2)
  expect_equal(fila$escala_propuesta, "binaria")
  pr <- a$propuesta
  dominio <- pr$configuracion[pr$metrica == "ValoresPosiblesPorExtension" &
                                vapply(pr$atributos, function(z) "cat" %in% z, TRUE)]
  expect_setequal(dominio[[1L]]$valores, c("A", "B"))
  nonulo <- pr$configuracion[pr$metrica == "NoNulo" &
                               vapply(pr$atributos, function(z) "cat" %in% z, TRUE)]
  expect_equal(nonulo[[1L]]$valores_nulos, "SIN_DATO")
  p <- suppressWarnings(do.call(perfilar, c(
    list(datos, analizar_dependencias = FALSE, fecha = fecha_fija_familias),
    declaracion
  )))
  dv <- distribucion_valores(datos, perfil = p)
  expect_true(all(dv$cuantiles$valor[dv$cuantiles$columna == "x"] >= 1))
  claves <- data.frame(ini = 1:30, fin = c(10:38, -5555))
  pk <- perfilar(claves, sentinelas_numericos = -5555,
                 analizar_dependencias = FALSE, fecha = fecha_fija_familias)
  k <- detectar_claves(claves, perfil = pk)
  expect_false("fin" %in% k$columnas[k$unicidad_exacta])
})

test_that("todo consumidor exportado con datos y perfil entra por la tabla del perfil", {
  ns <- asNamespace("lupa")
  exportadas <- getNamespaceExports("lupa")
  con_ambos <- Filter(function(f) {
    g <- get(f, envir = ns)
    is.function(g) && all(c("datos", "perfil") %in% names(formals(g)))
  }, exportadas)
  # El plan de limpieza propone sobre la tabla guardada, que es la que limpia.
  excepciones <- "planificar_limpieza"
  for (f in setdiff(con_ambos, excepciones)) {
    cuerpo <- paste(deparse(body(get(f, envir = ns))), collapse = "\n")
    expect_true(
      grepl(".tabla_del_perfil(", cuerpo, fixed = TRUE) ||
        grepl(".datos_sin_ausencia_del_perfil(", cuerpo, fixed = TRUE),
      info = f
    )
  }
})

test_that("los bloques no cuentan la ausencia declarada en las longitudes", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(
    cat = c(rep(c("norte", "sur"), 15), rep("  SIN_DATO_MUY_LARGO_12345  ", 10)),
    num_txt = c(as.character(101:130), rep("-999", 10)),
    stringsAsFactors = FALSE
  ))
  r <- suppressWarnings(perfilar_dbi(
    con, "t", cadenas_ausencia = "SIN_DATO_MUY_LARGO_12345",
    sentinelas_numericos = -999, bloque_filas = 10L, muestra = 100L,
    analizar_dependencias = FALSE, fecha = fecha_fija_familias
  ))
  b <- r$resumen_tabla$columnas
  m <- r$perfil_muestra$columnas
  for (col in c("cat", "num_txt")) {
    expect_equal(b$longitud_maxima[b$columna == col],
                 m$longitud_maxima[m$columna == col], info = col)
    expect_equal(b$longitud_media[b$columna == col],
                 m$longitud_media[m$columna == col], info = col)
  }
  expect_equal(b$longitud_maxima[b$columna == "cat"], 5)
})

test_that("un centinela integer64 se compara por sus cifras exactas", {
  skip_if_not_installed("bit64")
  i64 <- bit64::as.integer64
  # Dos centinelas que redondean al mismo doble siguen siendo dos.
  x <- c(i64(1:30), i64(rep("99999999999999998", 4)),
         i64(rep("99999999999999999", 4)))
  p <- suppressWarnings(perfilar(
    data.frame(x = x), analizar_dependencias = FALSE,
    fecha = fecha_fija_familias,
    sentinelas_numericos = i64(c("99999999999999998", "99999999999999999"))
  ))
  expect_equal(p$columnas$n_faltantes_disfrazados, 8)
  expect_equal(p$columnas$maximo, 30)
  # El vecino que el doble confunde no es el centinela, ni en dobles ni en
  # texto.
  d <- data.frame(
    dbl = c(1:25, rep(9007199254740992, 5)),
    txt = c(as.character(1:25), rep("9007199254740993", 3),
            rep("9007199254740992", 2)),
    stringsAsFactors = FALSE
  )
  q <- suppressWarnings(perfilar(
    d, analizar_dependencias = FALSE, fecha = fecha_fija_familias,
    sentinelas_numericos = i64("9007199254740993")
  ))
  col <- q$columnas
  expect_equal(col$n_faltantes_disfrazados[col$columna == "dbl"], 0)
  expect_equal(col$maximo[col$columna == "dbl"], 9007199254740992)
  expect_equal(col$n_faltantes_disfrazados[col$columna == "txt"], 3)
  expect_equal(col$maximo_exacto[col$columna == "txt"], "9007199254740992")
})

test_that("el SQL lee un centinela integer64 exacto, una regla con literales y blancos como la memoria", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("bit64")
  i64 <- bit64::as.integer64
  casos <- list(
    list(datos = data.frame(
      id_big = i64(c(10, 25, "99999999999999999", 30, "99999999999999999",
                     5, 40, "99999999999999999", 22, "99999999999999999")),
      ing = c(100, 200, 1000, 300, 1000, 50, 600, 1000, 400, 1000)),
      args = list(aplicabilidad = list(ing = ~ id_big >= 20),
                  sentinelas_numericos = i64("99999999999999999"))),
    list(datos = data.frame(
      edad = c(30, -999, 15, 40, NA, 22, -999, 50, 33, 20),
      nota = c("\"edad\"", "a", "b", "\"edad\"", "c", "d", "e", "f", "g", "h"),
      ing = c(100, 200, NA, 300, 400, 600, 50, 60, 70, 80)),
      args = list(aplicabilidad = list(ing = ~ edad >= 18 & nota != "\"edad\""),
                  sentinelas_numericos = list(edad = -999))),
    list(datos = data.frame(
      g = c("a", "\t-9\t", " -9 ", "-9", "b", "a", "a", NA, "b", "a"),
      ing = c(1, 2, 3, 4, 5, 6, NA, 8, 9, 10)),
      args = list(aplicabilidad = list(ing = ~ g == "a"),
                  sentinelas_numericos = -9))
  )
  for (k in casos) {
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    DBI::dbWriteTable(con, "t", k$datos)
    memoria <- suppressWarnings(do.call(perfilar, c(
      list(k$datos, analizar_dependencias = FALSE, fecha = fecha_fija_familias),
      k$args
    )))$columnas
    sql <- suppressWarnings(do.call(perfilar_dbi, c(
      list(con, "t", muestra = 1e6, analizar_dependencias = FALSE,
           fecha = fecha_fija_familias), k$args
    )))$resumen_tabla$columnas
    DBI::dbDisconnect(con)
    fm <- memoria[memoria$columna == "ing", ]
    fs <- sql[sql$columna == "ing", ]
    for (campo in c("n_aplicables", "n_no_aplica",
                    "n_aplicabilidad_indeterminada", "maximo")) {
      expect_equal(fs[[campo]], fm[[campo]], info = campo)
    }
  }
  # El resumen de una columna entera con el centinela exacto.
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "b", data.frame(
    x = i64(c(1:30, rep("99999999999999999", 10)))
  ))
  r <- suppressWarnings(perfilar_dbi(
    con, "b", muestra = 1e6, analizar_dependencias = FALSE,
    fecha = fecha_fija_familias,
    sentinelas_numericos = i64("99999999999999999")
  ))$resumen_tabla$columnas
  expect_equal(r$minimo, 1)
  expect_equal(r$maximo, 30)
  expect_equal(r$n_valores_excluidos_resumen, 10)
})

test_that("las filas duplicadas del motor y de la muestra leen la ausencia declarada", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE tch (cod CHAR(10), val INTEGER)")
  DBI::dbExecute(con, paste(
    "INSERT INTO tch VALUES ('A   ', 1), ('A', 1), ('B   ', -999),",
    "('B', NULL), ('C   ', 2), ('D   ', 3)"
  ))
  r <- suppressWarnings(perfilar_dbi(
    con, "tch", sentinelas_numericos = -999, analizar_dependencias = FALSE,
    fecha = fecha_fija_familias
  ))
  expect_equal(r$resumen_tabla$meta$duplicados_exactos$filas_duplicadas, 2)
  expect_equal(r$perfil_muestra$general$filas_duplicadas, 2)
  datos <- data.frame(a = c(1, 2, -999, NA, 3), b = c("x", "y", "z", "z", "w"))
  DBI::dbWriteTable(con, "t2", datos)
  r2 <- suppressWarnings(perfilar_dbi(
    con, "t2", sentinelas_numericos = -999, analizar_dependencias = FALSE,
    fecha = fecha_fija_familias
  ))
  memoria <- suppressWarnings(perfilar(
    datos, sentinelas_numericos = -999, analizar_dependencias = FALSE,
    fecha = fecha_fija_familias
  ))
  expect_equal(r2$resumen_tabla$meta$duplicados_exactos$filas_duplicadas,
               memoria$general$filas_duplicadas)
  expect_equal(memoria$general$filas_duplicadas, 1)
})

test_that("perfilar_por() descarta en un grupo la columna toda declarada", {
  datos <- data.frame(
    g = rep(c("A", "B"), each = 10), x = c(rep(-999, 10), 1:10), y = 1:20
  )
  verdad <- datos
  verdad$x[1:10] <- NA
  p <- suppressWarnings(perfilar_por(
    datos, "g", sentinelas_numericos = -999, min_filas = 5,
    fecha = fecha_fija_familias
  ))
  v <- suppressWarnings(perfilar_por(
    verdad, "g", sentinelas_numericos = -999, min_filas = 5,
    fecha = fecha_fija_familias
  ))
  cp <- attr(p, "cobertura_grupos")
  cv <- attr(v, "cobertura_grupos")
  expect_identical(cp$columnas_descartadas, cv$columnas_descartadas)
  expect_true(any(grepl("x", cp$columnas_descartadas)))
  expect_false(any(p$grupo == "A" & p$columna %in% "x"))
})

test_that("comparar_perfiles() frena una cadena declarada que el paquete ya reconocia", {
  datos <- data.frame(
    id = 1:40,
    t = c(rep("AB", 30), rep("A+", 8), "sin dato", "sin dato"),
    stringsAsFactors = FALSE
  )
  sin <- suppressWarnings(perfilar(
    datos, analizar_dependencias = FALSE, fecha = fecha_fija_familias
  ))
  for (cadena in c("sin dato", "ZZZ")) {
    d <- datos
    d$t[39:40] <- cadena
    antes <- if (identical(cadena, "sin dato")) sin else suppressWarnings(perfilar(
      d, analizar_dependencias = FALSE, fecha = fecha_fija_familias
    ))
    con <- suppressWarnings(perfilar(
      d, cadenas_ausencia = cadena, analizar_dependencias = FALSE,
      fecha = fecha_fija_familias + 86400
    ))
    deriva <- as.data.frame(comparar_perfiles(antes, con))
    filas <- deriva[!startsWith(deriva$aspecto, "configuracion_"), ]
    expect_true(all(filas$cambio == "no_comparable"), info = cadena)
  }
})

test_that("comparar_perfiles() afirma lo que la declaracion no toca y frena lo que hace iguales dos columnas", {
  datos <- data.frame(x = c(-781L, NA_integer_, seq_len(38)), y = seq_len(40))
  otros <- datos
  otros$y[2L] <- NA_integer_
  names(otros)[2L] <- " y "
  antes <- suppressWarnings(perfilar(
    datos, analizar_dependencias = FALSE, fecha = fecha_fija_familias
  ))
  despues <- suppressWarnings(perfilar(
    otros, sentinelas_numericos = list(x = -781),
    analizar_dependencias = FALSE, fecha = fecha_fija_familias + 86400
  ))
  deriva <- as.data.frame(comparar_perfiles(antes, despues))
  tabla <- deriva[deriva$aspecto == "hallazgo" & is.na(deriva$columna), ]
  vacias <- tabla[tabla$valor_actual %in% "filas_vacias", ]
  nombres <- tabla[tabla$valor_actual %in% "nombres_columnas_problematicos", ]
  expect_equal(vacias$cambio, "aparecido")
  expect_equal(nombres$cambio, "aparecido")
  # La celda declarada hace iguales dos columnas: no se afirma.
  iguales <- data.frame(
    id = 1:40, a = c(NA, "x", rep(c("m", "n"), 19)),
    b = c("ZZZ", "x", rep(c("m", "n"), 19)), stringsAsFactors = FALSE
  )
  p0 <- suppressWarnings(perfilar(
    iguales, analizar_dependencias = FALSE, fecha = fecha_fija_familias
  ))
  p1 <- suppressWarnings(perfilar(
    iguales, cadenas_ausencia = "ZZZ", analizar_dependencias = FALSE,
    fecha = fecha_fija_familias + 86400
  ))
  expect_equal(nrow(p1$general$columnas_duplicadas), 1L)
  d2 <- as.data.frame(comparar_perfiles(p0, p1))
  dup <- d2[d2$aspecto == "hallazgo" & d2$valor_actual %in% "columnas_duplicadas", ]
  expect_true(all(dup$cambio == "no_comparable"))
  afirmadas <- d2[!startsWith(d2$aspecto, "configuracion_") &
                    d2$cambio != "no_comparable", ]
  expect_equal(nrow(afirmadas), 0L)
})

test_that("las filas completas y la muestra leen la tabla sin la ausencia declarada", {
  datos <- data.frame(a = c(1, -999, 3, 4), b = c("x", "y", "ND", "z"))
  p <- perfilar(
    datos, sentinelas_numericos = -999, cadenas_ausencia = "ND",
    analizar_dependencias = FALSE, fecha = fecha_fija_familias
  )
  expect_equal(p$general$filas_completas, 2)
  set.seed(636897)
  n <- 120L
  d <- data.frame(
    grupo = sample(c("marca", "A", "B", "C"), n, TRUE, prob = c(.5, .15, .2, .15)),
    importe = round(runif(n, 3, 10000), 2),
    stringsAsFactors = FALSE
  )
  v <- d
  v$grupo[v$grupo == "marca"] <- NA_character_
  corre <- function(x) suppressWarnings(suppressMessages(analizar(
    x, fecha = fecha_fija_familias, muestra = 27L, muestra_asociacion = 27L,
    medir_propuesta = FALSE,
    argumentos_perfil = list(cadenas_ausencia = "marca",
                             analizar_dependencias = FALSE)
  )))
  mediana <- function(a) {
    q <- a$distribuciones$cuantiles
    q$valor[q$columna == "importe" & q$probabilidad == 0.5]
  }
  expect_equal(mediana(corre(d)), mediana(corre(v)))
})

test_that("la comprobacion del tipo de una regla de aplicabilidad lee la tabla sin la ausencia", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  datos <- data.frame(
    id = seq_len(24), ctrl = rep(c(-781L, 2L, 0L, NA_integer_), 6),
    x = seq_len(24)
  )
  argumentos <- list(
    sentinelas_numericos = list(ctrl = -781),
    aplicabilidad = list(x = ~ sapply(ctrl, function(z) {
      if (is.na(z)) NA else if (z == -781L) 1L else z > 0L
    })),
    analizar_dependencias = FALSE, fecha = fecha_fija_familias
  )
  memoria <- suppressWarnings(do.call(perfilar, c(list(datos), argumentos)))
  fm <- memoria$columnas[memoria$columnas$columna == "x", ]
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", datos)
  bloques <- suppressWarnings(do.call(perfilar_dbi, c(
    list(con, "t", bloque_filas = 7L), argumentos
  )))
  fb <- bloques$resumen_tabla$columnas
  fb <- fb[fb$columna == "x", ]
  expect_equal(fm$n_aplicabilidad_indeterminada, 12)
  expect_equal(fb$n_aplicables, fm$n_aplicables)
  expect_equal(fb$n_aplicabilidad_indeterminada, fm$n_aplicabilidad_indeterminada)
})

test_that("comparar_perfiles() decide grupo por grupo las columnas iguales", {
  # `b = -707` declarado hace iguales `a` y `b`; un cambio de dato, `c` y `d`.
  i <- seq_len(40L)
  antes <- data.frame(a = i, b = i, c = i + 100L, d = i + 100L)
  antes$a[1L] <- NA_integer_
  antes$b[1L] <- -707L
  antes$d[2L] <- 432L
  despues <- antes
  despues$d[2L] <- despues$c[2L]
  p <- function(x, dias, ...) suppressMessages(suppressWarnings(perfilar(
    x, nombre = "t", fecha = fecha_fija_familias + dias * 86400, ...
  )))
  deriva <- comparar_perfiles(
    p(antes, 0), p(despues, 1, sentinelas_numericos = list(b = -707L))
  )
  grupo <- function(columna) {
    as.character(deriva$cambio[
      deriva$aspecto == "hallazgo" & deriva$columna == columna &
        deriva$valor_actual %in% "columnas_duplicadas"
    ])
  }
  expect_identical(grupo("c"), "aparecido")
  expect_identical(grupo("a"), "no_comparable")
})

test_that("perfilar_por() no recorta la regla que lee una columna que el grupo retira", {
  i <- seq_len(48L)
  d <- data.frame(
    grupo = rep(c("A", "B"), each = 24L),
    control = c(rep(-707L, 24L), rep(c(-707L, 15L, 21L, NA_integer_), 6L)),
    importe = ifelse(i %% 4L == 1L, NA_integer_, i)
  )
  declaracion <- list(sentinelas_numericos = list(control = -707L))
  tipos_importe <- function(h, grupo = NULL) {
    h <- as.data.frame(h)
    if (!is.null(grupo)) h <- h[h$grupo == grupo, , drop = FALSE]
    sort(unique(as.character(h$tipo_hallazgo[h$columna %in% "importe"])))
  }
  # El control queda todo ausente en A y el grupo lo retira; la regla lo lee
  # igual, como `perfilar()` sobre esas filas: 24 indeterminadas, sin faltantes.
  for (reglas in list(
    list(importe = ~ control >= 18L),
    list(importe = ~ grupo == "B")
  )) {
    por <- suppressMessages(suppressWarnings(do.call(perfilar_por, c(
      list(d, por = "grupo", min_filas = 5L, fecha = fecha_fija_familias,
           aplicabilidad = reglas), declaracion
    ))))
    directo <- suppressMessages(suppressWarnings(do.call(perfilar, c(
      list(d[d$grupo == "A", , drop = FALSE], fecha = fecha_fija_familias,
           aplicabilidad = reglas), declaracion
    ))))
    expect_identical(tipos_importe(por, "A"), tipos_importe(directo$hallazgos))
    cobertura <- attr(por, "cobertura_grupos")
    expect_false(any(grepl(
      "aplicabilidad", cobertura$columnas_descartadas[cobertura$grupo == "A"],
      fixed = TRUE
    )))
  }
  expect_false("faltantes" %in% tipos_importe(suppressMessages(suppressWarnings(
    do.call(perfilar_por, c(
      list(d, por = "grupo", min_filas = 5L, fecha = fecha_fija_familias,
           aplicabilidad = list(importe = ~ control >= 18L)), declaracion
    ))
  )), "A"))
})

test_that("la huella de la muestra del motor lee la clave sin la ausencia declarada", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  set.seed(72510L)
  i <- seq_len(48L)
  d <- data.frame(id = i, prioridad = sample(1:48), importe = (i * 7L)^2)
  d$prioridad[c(2L, 3L, 30L, 31L)] <- c(-707L, 707L, -707L, 707L)
  verdad <- d
  verdad$prioridad[verdad$prioridad %in% c(-707L, 707L)] <- NA_integer_
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))
  DBI::dbWriteTable(con, "dato", d)
  DBI::dbWriteTable(con, "verdad", verdad)
  mediana <- function(tabla) {
    p <- suppressMessages(suppressWarnings(perfilar_dbi(
      con, tabla, fecha = fecha_fija_familias, muestra = 6L,
      clave = c("prioridad", "id"),
      sentinelas_numericos = list(prioridad = c(-707L, 707L))
    )))
    expect_identical(
      p$perfil_muestra$meta$origen_dbi$muestreo$metodo, "muestra_huella_motor"
    )
    m <- as.data.frame(p$perfil_muestra$columnas)
    m$mediana[m$columna == "importe"]
  }
  expect_equal(mediana("dato"), mediana("verdad"))
})

test_that("DuckDB compara exacto el centinela integer64 de una regla", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  skip_if_not_installed("bit64")
  # 2^53 + 1 declarado; su vecino 2^53 es un valor valido.
  grandes <- c("9007199254740993", "9007199254740992", "17", NA_character_)
  d <- data.frame(id = seq_len(24L), importe = seq_len(24L) * 2L + 1L)
  d$control <- bit64::as.integer64(rep(grandes, 6L))
  con <- DBI::dbConnect(duckdb::duckdb(dbdir = ":memory:"))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "t", d)
  p <- suppressMessages(suppressWarnings(perfilar_dbi(
    con, "t", fecha = fecha_fija_familias,
    sentinelas_numericos = list(control = bit64::as.integer64(grandes[[1L]])),
    aplicabilidad = list(importe = ~ is.na(control))
  )))
  fila <- as.data.frame(p$resumen_tabla$columnas)
  fila <- fila[fila$columna == "importe", , drop = FALSE]
  expect_identical(as.integer(fila$n_aplicables), 12L)
  expect_identical(as.integer(fila$n_no_aplica), 12L)
})

test_that("el motivo de los duplicados del motor dice que se declaro", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  # Un motor que no recorta los blancos como R (MySQL, MariaDB, SQL Server)
  # no lee como NULL un centinela numerico escrito como texto.
  local_mocked_bindings(
    .recorte_blancos_r_dbi = function(ref, senas) NULL, .package = "lupa"
  )
  d <- data.frame(k = c(1L, 1L, 2L, 3L), x = c("-707", "-707", "5", "6"))
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", d)
  p <- suppressMessages(suppressWarnings(perfilar_dbi(
    con, "t", fecha = fecha_fija_familias, bloque_muestra = "solo_agregados",
    sentinelas_numericos = list(x = -707)
  )))
  cobertura <- as.data.frame(p$resumen_tabla$cobertura)
  motivo <- cobertura$motivo[grepl(
    "filas duplicadas exactas en el motor", cobertura$motivo, fixed = TRUE
  )]
  expect_length(motivo, 1L)
  expect_match(motivo, "centinelas num\u00e9ricos declarados escritos como texto",
               fixed = TRUE)
  expect_false(grepl("cadenas de ausencia", motivo, fixed = TRUE))
})

# Esta prueba cuida que NO se publique. Si el calculo deja de reconocer las
# cadenas declaradas, la comprobacion lo ve, retiene la cifra, y la prueba sigue
# verde: ese defecto lo muestran la anterior y la siguiente, que esperan la cifra.
# La pone roja una comprobacion que aprueba siempre.
test_that("el resumen SQL no publica sobre todas las filas una regla que no lee la ausencia declarada", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  # La regla lee `st`, con una cadena declarada escrita de una forma que el motor
  # no lee como NULL: el resumen no la aplica, y sus cifras contarian las 100
  # filas, de las que aplican 47.
  st <- rep(c("activo", "inactivo"), 50L)
  st[c(7L, 23L, 41L)] <- "sIn_EsTaDo"
  d <- data.frame(st = st, val = seq_len(100L) * 3L)
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))
  DBI::dbWriteTable(con, "u", d)
  argumentos <- list(
    fecha = fecha_fija_familias, cadenas_ausencia = "SIN_ESTADO",
    aplicabilidad = list(val = ~ st == "activo")
  )
  p <- suppressMessages(suppressWarnings(do.call(
    perfilar_dbi, c(list(con, "u", muestra = 60L), argumentos)
  )))
  fila <- as.data.frame(p$resumen_tabla$columnas)
  fila <- fila[fila$columna == "val", , drop = FALSE]
  cifras <- c("n_aplicables", "n_no_aplica", "n_aplicabilidad_indeterminada",
              "n_validos", "minimo", "maximo", "media")
  expect_true(all(is.na(unlist(fila[cifras]))))
  expect_identical(as.numeric(fila$n), 100)
  sql <- p$resumen_tabla$sql
  estados <- sql$estado[sql$columna == "val" &
                          sql$metrica %in% c("n_validos", "minimo", "media")]
  expect_true(length(estados) > 0L && all(estados == "no_disponible"))
  memoria <- as.data.frame(suppressWarnings(do.call(
    perfilar, c(list(d), argumentos)
  ))$columnas)
  memoria <- memoria[memoria$columna == "val", , drop = FALSE]
  universo <- c("n_aplicables", "n_no_aplica", "n_aplicabilidad_indeterminada")
  # Con la tabla entera leida, las cifras son las de `perfil_muestra`.
  p <- suppressMessages(suppressWarnings(do.call(
    perfilar_dbi, c(list(con, "u"), argumentos)
  )))
  fila <- as.data.frame(p$resumen_tabla$columnas)
  fila <- fila[fila$columna == "val", , drop = FALSE]
  expect_equal(unlist(fila[universo]), c(47, 50, 3), ignore_attr = TRUE)
  for (campo in c("minimo", "maximo", "media", "mediana", "n_distintos")) {
    expect_equal(fila[[campo]], memoria[[campo]], info = campo)
  }
  sql <- p$resumen_tabla$sql
  sql <- sql[sql$columna == "val" & sql$metrica %in% c("n_validos", "minimo", "media"), ]
  expect_true(all(sql$estado == "calculado" & sql$metodo == "perfil_muestra"))
  expect_equal(unlist(memoria[universo]), c(47, 50, 3), ignore_attr = TRUE)
})

test_that("comparar_perfiles() congela un grupo de columnas iguales solo si la declaracion pudo cambiarlo", {
  p <- function(x, dias, ...) suppressMessages(suppressWarnings(perfilar(
    x, nombre = "t", fecha = fecha_fija_familias + dias * 86400, ...
  )))
  grupo <- function(deriva, columna) {
    as.character(deriva$cambio[
      deriva$aspecto == "hallazgo" & deriva$columna == columna &
        (deriva$valor_actual %in% "columnas_duplicadas" |
           deriva$valor_anterior %in% "columnas_duplicadas")
    ])
  }
  # `a = b` en la primera entrega; en la segunda `c` copia a `b` y se declara
  # -707 solo en `a`. El grupo nuevo `b = c` no lee ninguna celda declarada.
  i <- seq_len(42L)
  antes <- data.frame(a = 2L * i, b = 2L * i, c = 7L * i + 3L)
  antes$a[4L] <- antes$b[4L] <- -707L
  despues <- antes
  despues$c <- despues$b
  deriva <- comparar_perfiles(
    p(antes, 0), p(despues, 1, sentinelas_numericos = list(a = -707L))
  )
  expect_identical(grupo(deriva, "b"), "aparecido")
  expect_identical(grupo(deriva, "a"), "no_comparable")
  # La declaracion suma `b` al grupo `c = d` y cambia la columna que lo nombra:
  # es el mismo grupo, y no se afirma que `c = d` se resolvio ni que `b = c = d`
  # aparecio.
  antes <- data.frame(b = i, c = i, d = i)
  antes$b[3L] <- -707L
  antes$c[3L] <- antes$d[3L] <- NA_integer_
  deriva <- comparar_perfiles(
    p(antes, 0), p(antes, 1, sentinelas_numericos = list(b = -707L))
  )
  expect_false(any(grupo(deriva, "c") %in% c("aparecido", "resuelto")))
  expect_identical(grupo(deriva, "b"), "no_comparable")
})

test_that("la huella no hereda la garantia del catalogo cuando la ausencia declarada toca la clave", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  d <- data.frame(prioridad = 701:730, importe = (1:30)^2L)
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(
    con, "CREATE TABLE t (prioridad INT PRIMARY KEY NOT NULL, importe INTEGER)"
  )
  DBI::dbAppendTable(con, "t", d)
  p <- suppressMessages(suppressWarnings(perfilar_dbi(
    con, "t", fecha = fecha_fija_familias, muestra = 1L, clave = "prioridad",
    sentinelas_numericos = list(prioridad = d$prioridad)
  )))
  muestreo <- p$perfil_muestra$meta$origen_dbi$muestreo
  expect_false(isTRUE(muestreo$reproducible))
  expect_false(is.na(muestreo$sql_verificacion_orden))
  expect_match(muestreo$sql_verificacion_orden, "THEN NULL", fixed = TRUE)
})

test_that("orden_muestra ordena la muestra del motor sin la ausencia declarada", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  set.seed(95112L)
  id <- seq_len(36L)
  d <- data.frame(id = id, prioridad = sample(id), importe = id^2)
  d$prioridad[c(31L, 32L)] <- c(-707L, -808L)
  verdad <- d
  verdad$prioridad[c(31L, 32L)] <- NA_integer_
  con <- DBI::dbConnect(duckdb::duckdb(dbdir = ":memory:"))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "dato", d)
  DBI::dbWriteTable(con, "verdad", verdad)
  media <- function(tabla) {
    p <- suppressMessages(suppressWarnings(perfilar_dbi(
      con, tabla, fecha = fecha_fija_familias, muestra = 5L,
      orden_muestra = c("prioridad", "id"),
      sentinelas_numericos = list(prioridad = c(-707L, -808L))
    )))
    m <- as.data.frame(p$perfil_muestra$columnas)
    m$media[m$columna == "importe"]
  }
  expect_equal(media("dato"), media("verdad"))
})

# La muestra del motor con una columna de su orden o de su clave con cadenas
# declaradas en un texto: el motor no las lee como NULL, la muestra se elige por
# el valor guardado, y eso se dice columna por columna sin afirmar
# reproducibilidad.
.muestreo_cadenas_familias <- function(con, tabla, ...) {
  p <- suppressMessages(suppressWarnings(perfilar_dbi(
    con, tabla, fecha = fecha_fija_familias, analizar_dependencias = FALSE, ...
  )))
  p$perfil_muestra$meta$origen_dbi$muestreo
}

test_that("orden_muestra sobre una celda de texto declarada no afirma reproducibilidad", {
  # Sin los valores distintos de la columna (la cota, o una corrida que no los
  # lee) el motor no sabe que escrituras son ausencia declarada.
  local_mocked_bindings(
    .COTA_CARDINALIDAD_AUSENCIA_DBI = 1L, .package = "lupa"
  )
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  d <- data.frame(clave = sprintf("m%02d", 1:30), importe = (1:30) * 10L)
  d$clave[1L] <- "zz_sin"
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", d)
  m <- .muestreo_cadenas_familias(
    con, "t", muestra = 3L, orden_muestra = "clave", cadenas_ausencia = "zz_sin"
  )
  expect_false(isTRUE(m$reproducible))
  expect_match(m$motivo_orden_muestra,
               "`clave` se ordena por el valor guardado", fixed = TRUE)
})

test_that("orden_muestra con varias celdas de texto declaradas lo dice", {
  # Sin los valores distintos de la columna (la cota, o una corrida que no los
  # lee) el motor no sabe que escrituras son ausencia declarada.
  local_mocked_bindings(
    .COTA_CARDINALIDAD_AUSENCIA_DBI = 1L, .package = "lupa"
  )
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  id <- seq_len(30L)
  d <- data.frame(id = id, estado = rep(c("A", "B"), 15L), importe = id * 10)
  d$estado[1:5] <- "SIN_DATO"
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", d)
  m <- .muestreo_cadenas_familias(
    con, "t", muestra = 5L, orden_muestra = c("estado", "id"),
    cadenas_ausencia = "SIN_DATO"
  )
  expect_false(isTRUE(m$reproducible))
  expect_match(m$motivo_reproducibilidad, "valor guardado de `estado`",
               fixed = TRUE)
})

test_that("orden_muestra sobre un texto unico enteramente declarado no afirma reproducibilidad", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  d <- data.frame(estado = sprintf("SIN_DATO_%02d", 1:30), importe = (1:30)^2)
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "CREATE TABLE t (estado TEXT UNIQUE, importe INTEGER)")
  DBI::dbAppendTable(con, "t", d)
  m <- .muestreo_cadenas_familias(
    con, "t", muestra = 1L, orden_muestra = "estado",
    cadenas_ausencia = d$estado
  )
  expect_false(isTRUE(m$reproducible))
})

test_that("orden_muestra con una cadena declarada no afirma reproducibilidad en DuckDB", {
  # Sin los valores distintos de la columna (la cota, o una corrida que no los
  # lee) el motor no sabe que escrituras son ausencia declarada.
  local_mocked_bindings(
    .COTA_CARDINALIDAD_AUSENCIA_DBI = 1L, .package = "lupa"
  )
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  d <- data.frame(clave = sprintf("m%02d", 1:30), importe = (1:30) * 10L)
  d$clave[1L] <- "0_sin"
  con <- DBI::dbConnect(duckdb::duckdb(dbdir = ":memory:"))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(con, "t", d)
  m <- .muestreo_cadenas_familias(
    con, "t", muestra = 3L, orden_muestra = "clave", cadenas_ausencia = "0_sin"
  )
  expect_false(isTRUE(m$reproducible))
  expect_match(m$motivo_orden_muestra,
               "`clave` se ordena por el valor guardado", fixed = TRUE)
})

test_that("el motivo del orden dice columna por columna que se envolvio", {
  # Sin los valores distintos de la columna (la cota, o una corrida que no los
  # lee) el motor no sabe que escrituras son ausencia declarada.
  local_mocked_bindings(
    .COTA_CARDINALIDAD_AUSENCIA_DBI = 1L, .package = "lupa"
  )
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  id <- 1:30
  d <- data.frame(id = id, estado = rep(c("A", "B", "C"), 10),
                  prioridad = rep(c(5L, 6L, 7L), 10), importe = id * 10)
  d$estado[c(1L, 4L)] <- "SIN_DATO"
  d$prioridad[c(2L, 7L)] <- -707L
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", d)
  m <- .muestreo_cadenas_familias(
    con, "t", muestra = 6L, orden_muestra = c("estado", "prioridad", "id"),
    cadenas_ausencia = "SIN_DATO",
    sentinelas_numericos = list(prioridad = -707L)
  )
  expect_match(m$motivo_orden_muestra,
               "`prioridad` ordena lo declarado ausente como NULL", fixed = TRUE)
  expect_match(m$motivo_orden_muestra,
               "`estado` se ordena por el valor guardado", fixed = TRUE)
  expect_false(grepl("Las celdas declaradas ausentes se ordenan",
                     m$motivo_orden_muestra, fixed = TRUE))
})

test_that("la huella con una clave de texto declarada no afirma reproducibilidad", {
  # Sin los valores distintos de la columna (la cota, o una corrida que no los
  # lee) el motor no sabe que escrituras son ausencia declarada.
  local_mocked_bindings(
    .COTA_CARDINALIDAD_AUSENCIA_DBI = 1L, .package = "lupa"
  )
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  d <- data.frame(prioridad = sprintf("SIN_DATO_%02d", 1:30),
                  importe = (1:30)^2)
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", d)
  m <- .muestreo_cadenas_familias(
    con, "t", muestra = 1L, clave = "prioridad", cadenas_ausencia = d$prioridad
  )
  expect_false(isTRUE(m$reproducible))
  expect_match(m$motivo_reproducibilidad, "valor guardado de `prioridad`",
               fixed = TRUE)
})

test_that("la muestra del motor decide por la lectura efectiva de una columna mixta de SQLite", {
  # Sin los valores distintos de la columna (la cota, o una corrida que no los
  # lee) el motor no sabe que escrituras son ausencia declarada.
  local_mocked_bindings(
    .COTA_CARDINALIDAD_AUSENCIA_DBI = 1L, .package = "lupa"
  )
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  # Una columna con tipo declarado numerico (o sin tipo) que guarda un texto
  # se lee como texto; la cadena declarada en ella no se lee como NULL.
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  for (tipo in c("INTEGER", "NUMERIC", "REAL", "BOOLEAN", "DATE", "")) {
    DBI::dbExecute(con, "DROP TABLE IF EXISTS t")
    DBI::dbExecute(con, paste0("CREATE TABLE t (clave ", tipo, ", importe INTEGER)"))
    DBI::dbExecute(con, paste(
      "INSERT INTO t VALUES (1, 10), (2, 20), ('SIN_DATO', 30), (4, 40),",
      "(5, 50)"
    ))
    m <- .muestreo_cadenas_familias(
      con, "t", muestra = 2L, orden_muestra = "clave",
      cadenas_ausencia = "SIN_DATO"
    )
    expect_false(isTRUE(m$reproducible), info = tipo)
    expect_match(m$motivo_orden_muestra,
                 "`clave` se ordena por el valor guardado", fixed = TRUE,
                 info = tipo)
    DBI::dbExecute(con, "DROP TABLE t")
    DBI::dbExecute(con, paste0("CREATE TABLE t (clave ", tipo, ", importe INTEGER)"))
    DBI::dbExecute(con, "INSERT INTO t VALUES (1, 10), ('SIN_DATO', 20)")
    m <- .muestreo_cadenas_familias(
      con, "t", muestra = 1L, clave = "clave", cadenas_ausencia = "SIN_DATO"
    )
    expect_false(isTRUE(m$reproducible), info = tipo)
    expect_match(m$motivo_reproducibilidad, "valor guardado de `clave`",
                 fixed = TRUE, info = tipo)
  }
})

test_that("la muestra por bloques lee la ausencia declarada del orden de su fuente", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  # La fuente por bloques ordena por la clave primaria, una columna de texto
  # con una cadena declarada: la muestra la lee guardada y no lo afirma
  # reproducible.
  d <- data.frame(clave = sprintf("m%02d", 1:30), importe = (1:30) * 10L)
  d$clave[1L] <- "zz_sin"
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "CREATE TABLE t (clave TEXT PRIMARY KEY, importe INTEGER)")
  DBI::dbAppendTable(con, "t", d)
  m <- .muestreo_cadenas_familias(
    con, "t", muestra = 3L, clave = "clave", cadenas_ausencia = "zz_sin",
    bloque_filas = 7L
  )
  expect_false(isTRUE(m$reproducible))
  expect_match(m$motivo_orden_muestra,
               "`clave` se ordena por el valor guardado", fixed = TRUE)
})

test_that("la matriz de afinidades de SQLite no afirma lo que la verdad desmiente", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  # Por afinidad declarada, contenido y via. La muestra que se afirma
  # reproducible es la de la tabla con la celda declarada en NULL. El resumen y
  # la coleccion publican lo que `perfilar()` en memoria publica con las mismas
  # declaraciones (lo declarado es disfrazado, no faltante), o no lo publican;
  # nunca una magnitud con el centinela adentro.
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))
  contenidos <- list(
    texto = list(valores = c("'m01'", "'m02'", "'zz_sin'", "'m04'", "'m05'"),
                 declaracion = list(cadenas_ausencia = "zz_sin")),
    mezcla = list(valores = c("1", "2", "'zz_sin'", "4", "5"),
                  declaracion = list(cadenas_ausencia = "zz_sin")),
    numeros = list(valores = c("1", "2", "999", "4", "5"),
                   declaracion = list(sentinelas_numericos = 999))
  )
  importes <- c(10L, 20L, 30L, 40L, 50L)
  crear <- function(tabla, tipo, valores, pk = FALSE) {
    DBI::dbExecute(con, paste0("DROP TABLE IF EXISTS ", tabla))
    if (pk && identical(tipo, "INTEGER")) tipo <- "INT"
    DBI::dbExecute(con, paste0(
      "CREATE TABLE ", tabla, " (clave ", tipo,
      if (pk) " PRIMARY KEY" else "", ", importe INTEGER)"
    ))
    DBI::dbExecute(con, paste0(
      "INSERT INTO ", tabla, " VALUES ",
      paste0("(", valores, ", ", importes, ")", collapse = ", ")
    ))
  }
  perfil <- function(tabla, ...) suppressMessages(suppressWarnings(
    perfilar_dbi(con, tabla, fecha = fecha_fija_familias,
                 analizar_dependencias = FALSE, ...)
  ))
  media <- function(p) {
    x <- as.data.frame(p$perfil_muestra$columnas)
    x$media[x$columna == "importe"]
  }
  fila_clave <- function(columnas) {
    x <- as.data.frame(columnas)
    x[x$columna == "clave", , drop = FALSE]
  }
  igual_o_sin_publicar <- function(dbi, memoria, campo, caso) {
    v <- dbi[[campo]]
    m <- memoria[[campo]]
    if (!length(v) || is.na(v[[1L]])) return(invisible())
    expect_equal(as.numeric(v[[1L]]), as.numeric(m[[1L]]),
                 info = paste(caso, campo))
  }
  for (tipo in c("", "BLOB", "TEXT", "INTEGER", "NUMERIC", "REAL")) {
    for (nombre in names(contenidos)) {
      contenido <- contenidos[[nombre]]
      verdad_valores <- contenido$valores
      verdad_valores[[3L]] <- "NULL"
      caso <- paste0("[", tipo, "] ", nombre)
      crear("dato", tipo, contenido$valores)
      crear("verdad", tipo, verdad_valores)
      vias <- list(
        orden = list(muestra = 2L, orden_muestra = "clave"),
        clave = list(muestra = 1L, clave = "clave")
      )
      for (via in names(vias)) {
        pd <- do.call(perfil, c(list("dato"), vias[[via]], contenido$declaracion))
        pv <- do.call(perfil, c(list("verdad"), vias[[via]]))
        if (isTRUE(pd$perfil_muestra$meta$origen_dbi$muestreo$reproducible)) {
          expect_equal(media(pd), media(pv), info = paste(caso, via))
        }
      }
      # El resumen y la coleccion, contra `perfilar()` en memoria sobre lo
      # que la tabla guarda, con las mismas declaraciones: texto lo que se
      # guarda como texto (la columna de texto, o la que mezcla un texto),
      # numeros lo demas.
      valores <- gsub("'", "", contenido$valores, fixed = TRUE)
      clave_memoria <- if (identical(nombre, "numeros") &&
                           !identical(tipo, "TEXT")) {
        as.numeric(valores)
      } else valores
      memoria <- fila_clave(suppressWarnings(do.call(perfilar, c(
        list(data.frame(clave = clave_memoria, importe = importes),
             fecha = fecha_fija_familias, analizar_dependencias = FALSE),
        contenido$declaracion
      )))$columnas)
      pd <- do.call(perfil, c(list("dato", muestra = 100L), contenido$declaracion))
      resumen <- fila_clave(pd$resumen_tabla$columnas)
      for (campo in c("n_faltantes", "prop_faltantes", "n_faltantes_disfrazados",
                      "minimo", "maximo", "media")) {
        igual_o_sin_publicar(resumen, memoria, campo, paste(caso, "resumen"))
      }
      expect_false(is.na(resumen$n_faltantes), info = paste(caso, "n_faltantes"))
      cd <- suppressMessages(suppressWarnings(do.call(perfilar_coleccion, c(
        list(coleccion(con, "dato"), fecha = fecha_fija_familias,
             analizar_dependencias = FALSE, conservar_perfiles = TRUE),
        lapply(contenido$declaracion, function(d) list(dato = d))
      ))))
      coleccion_fila <- fila_clave(cd$perfiles$dato$resumen_tabla$columnas)
      for (campo in c("n_faltantes", "prop_faltantes", "minimo", "maximo",
                      "media")) {
        igual_o_sin_publicar(coleccion_fila, memoria, campo,
                             paste(caso, "coleccion"))
      }
      # Por bloques, con la clave primaria en la columna declarada.
      crear("dato", tipo, contenido$valores, pk = TRUE)
      crear("verdad", tipo, verdad_valores, pk = TRUE)
      pd <- do.call(perfil, c(list("dato", muestra = 2L, bloque_filas = 2L),
                              contenido$declaracion))
      pv <- perfil("verdad", muestra = 2L, bloque_filas = 2L)
      if (isTRUE(pd$perfil_muestra$meta$origen_dbi$muestreo$reproducible)) {
        expect_equal(media(pd), media(pv), info = paste(caso, "bloques"))
      }
    }
  }
})

test_that("el resumen no publica magnitudes con un centinela declarado que no pudo excluir", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  # Ningun motor medido llega a esta rama: con la declaracion, la politica de
  # exclusion es exacta en toda columna numerica (la unica salida no exacta es
  # un tipo de nombre temporal con prototipo numerico). La guarda se prueba con
  # esa politica fabricada para una columna con agregados cuantitativos.
  original <- lupa:::.politicas_faltantes_dbi
  local_mocked_bindings(
    .politicas_faltantes_dbi = function(...) {
      salida <- original(...)
      if (isTRUE(list(...)$para_exclusion) && is.list(salida$x)) {
        salida$x$exacta <- FALSE
        salida$x$motivo <- "politica fabricada para la prueba"
      }
      salida
    },
    .package = "lupa"
  )
  d <- data.frame(id = 1:5,
                  x = c(1700000000L, 1700000100L, -999L, 1700000300L, 1700000400L))
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", d)
  p <- suppressMessages(suppressWarnings(perfilar_dbi(
    con, "t", fecha = fecha_fija_familias, sentinelas_numericos = list(x = -999)
  )))
  fila <- as.data.frame(p$resumen_tabla$columnas)
  fila <- fila[fila$columna == "x", , drop = FALSE]
  expect_true(all(is.na(unlist(fila[c("minimo", "maximo", "media")]))))
  expect_identical(as.numeric(fila$n_validos), 5)
  sql <- p$resumen_tabla$sql
  magnitudes <- sql[sql$columna == "x" & sql$metrica %in% c("minimo", "maximo", "media"), ]
  expect_true(nrow(magnitudes) > 0L && all(magnitudes$estado == "no_disponible"))
  expect_true(all(grepl("no pudo excluir los centinelas declarados",
                        magnitudes$motivo, fixed = TRUE)))
  muestra <- as.data.frame(p$perfil_muestra$columnas)
  expect_equal(muestra$minimo[muestra$columna == "x"], 1700000000)
})

sqlite_familias <- function(tabla, tipo, datos) {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  DBI::dbExecute(con, paste0(
    "CREATE TABLE ", tabla, " (id INTEGER PRIMARY KEY NOT NULL, k ", tipo,
    ", v INTEGER)"
  ))
  DBI::dbWriteTable(con, tabla, datos, append = TRUE)
  con
}

perfil_dbi_familias <- function(con, tabla, ...) {
  suppressMessages(suppressWarnings(perfilar_dbi(
    con, tabla, fecha = fecha_fija_familias, analizar_dependencias = FALSE, ...
  )))
}

disfrazados_resumen <- function(p, columna = "k") {
  sql <- p$resumen_tabla$sql
  sql <- sql[sql$columna == columna & sql$metrica == "n_faltantes_disfrazados", ]
  columnas <- as.data.frame(p$resumen_tabla$columnas)
  list(
    n = as.numeric(columnas$n_faltantes_disfrazados[columnas$columna == columna]),
    validos = as.numeric(columnas$n_validos[columnas$columna == columna]),
    estado = as.character(sql$estado), motivo = as.character(sql$motivo)
  )
}

test_that("los duplicados del resumen no cuentan la celda declarada segun el tipo declarado", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  # Las celdas declaradas se igualan a los `NULL` de la tabla. Las cuenta el
  # motor, con las escrituras que trae la muestra si lee la tabla entera, o las
  # que la corrida leyo si es una parte. Una columna sin afinidad no la agrupa
  # como la lee `perfilar()`: ahi la cuenta es la de `perfil_muestra`, si lee la
  # tabla entera.
  contar <- function(tipo, marca, ...) {
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(con))
    DBI::dbExecute(con, paste0("CREATE TABLE t (k ", tipo, ", v INTEGER)"))
    DBI::dbExecute(con, paste0(
      "INSERT INTO t VALUES (", marca, ", 7), (NULL, 7), (", marca,
      ", 7), (NULL, 7), ('u1', 1), ('u2', 2), ('u2', 2), ('u3', 3)"
    ))
    p <- perfil_dbi_familias(con, "t", ...)
    plan <- suppressMessages(suppressWarnings(plan_perfilado_dbi(con, "t", ...)))
    list(
      resumen = p$resumen_tabla$meta$duplicados_exactos,
      muestra = p$perfil_muestra$general, cobertura = p$resumen_tabla$cobertura,
      plan = attr(plan, "duplicados_exactos"),
      emitidas = as.numeric(p$resumen_tabla$meta$consultas$emitidas),
      minimo = as.numeric(attr(plan, "total_minimo")),
      maximo = as.numeric(attr(plan, "total_maximo"))
    )
  }
  casos <- unlist(lapply(c("", "BLOB", "INTEGER", "REAL", "TEXT"), function(tipo) {
    list(
      list(tipo = tipo, marca = "'qq'", args = list(cadenas_ausencia = "qq")),
      list(tipo = tipo, marca = "999",
           args = list(sentinelas_numericos = list(k = 999)))
    )
  }), recursive = FALSE)
  for (caso in casos) for (muestra in c(Inf, 8, 3)) {
    info <- paste0("[", caso$tipo, "] ", caso$marca, " muestra ", muestra)
    x <- do.call(contar, c(
      list(caso$tipo, caso$marca, muestra = muestra), caso$args
    ))
    sin_medir <- grepl("Duplicados exactos no medidos", x$cobertura$motivo,
                       fixed = TRUE)
    if (muestra >= 8) {
      expect_identical(as.numeric(x$muestra$filas_duplicadas), 4, info = info)
    }
    con_lista <- nzchar(caso$tipo) && caso$tipo != "BLOB"
    if (muestra >= 8 || con_lista) {
      expect_identical(x$resumen$estado, "calculado", info = info)
      expect_identical(as.numeric(x$resumen$filas_duplicadas), 4, info = info)
      expect_identical(as.numeric(x$resumen$filas_en_grupos_duplicados), 6,
                       info = info)
      expect_false(any(sin_medir), info = info)
      expect_identical(x$resumen$fuente, if (con_lista) {
        "sql_groupby_canonico"
      } else "perfil_muestra", info = info)
    } else {
      expect_identical(x$resumen$estado, "no_disponible", info = info)
      expect_true(is.na(x$resumen$filas_duplicadas), info = info)
      expect_match(x$resumen$motivo, "la columna `k`", fixed = TRUE, info = info)
      expect_identical(sum(sin_medir), 1L, info = info)
    }
    expect_false("pendiente" %in% names(x$resumen), info = info)
    # El plan no sabe que guarda la columna: su rango cubre las dos salidas.
    # La consulta que seguro no se manda no se promete.
    expect_gte(x$emitidas, x$minimo, label = paste(info, "emitidas"))
    expect_lte(x$emitidas, x$maximo, label = paste(info, "emitidas"))
    if (identical(caso$tipo, "TEXT")) {
      expect_identical(x$plan$modo, if (is.infinite(muestra)) {
        "lista_muestra"
      } else "lista", info = info)
      expect_identical(as.numeric(x$plan$n_consultas), 1, info = info)
      expect_match(x$plan$motivo, if (is.infinite(muestra)) {
        "despu\u00e9s de leer la muestra"
      } else "sale de `perfil_muestra`", fixed = TRUE)
    }
  }
})

test_that("una regla lee la columna sin tipo o de numeros con su ausencia declarada", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  # La regla deja a `v` sin la fila de la celda declarada: el resumen publica
  # esa media, la de `perfil_muestra` si el SQL no la puede dar y la muestra lee
  # la tabla entera, o no publica ninguna.
  valores <- list(cadena = c("'a'", "'b'", "'qq'", "'c'", "NULL"),
                  rara = c("'a'", "'b'", "'qQ'", "'c'", "NULL"),
                  centinela = c("1", "'x'", "999", "4", "NULL"))
  declaracion <- list(cadena = list(cadenas_ausencia = "qq"),
                      rara = list(cadenas_ausencia = "qq"),
                      centinela = list(sentinelas_numericos = list(k = 999)))
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))
  for (tipo in c("", "BLOB", "INTEGER", "REAL", "TEXT")) {
    for (nombre in names(valores)) {
      info <- paste0("[", tipo, "] ", nombre)
      DBI::dbExecute(con, "DROP TABLE IF EXISTS t")
      DBI::dbExecute(con, paste0("CREATE TABLE t (k ", tipo, ", v INTEGER)"))
      DBI::dbExecute(con, paste0("INSERT INTO t VALUES ", paste0(
        "(", valores[[nombre]], ", ", 1:5 * 10, ")", collapse = ", "
      )))
      for (muestra in c(Inf, 2)) {
        p <- do.call(perfil_dbi_familias, c(
          list(con, "t", aplicabilidad = list(v = ~ !is.na(k)),
               muestra = muestra),
          declaracion[[nombre]]
        ))
        resumen <- as.data.frame(p$resumen_tabla$columnas)
        media <- resumen$media[resumen$columna == "v"]
        politica <- p$resumen_tabla$meta$politica_ausencia
        # `qQ` no es una escritura corriente de `qq`.
        en_sql <- !identical(nombre, "rara") &&
          tipo %in% c("INTEGER", "REAL", "TEXT")
        if (en_sql || is.infinite(muestra)) {
          expect_equal(media, 70 / 3, info = paste(info, muestra))
          expect_false("v" %in% politica$sin_universo, info = info)
        } else {
          expect_true(is.na(media), info = paste(info, muestra))
          expect_true("v" %in% politica$sin_universo, info = info)
        }
      }
    }
  }
})

test_that("los faltantes disfrazados de la muestra se llevan a la tabla sobre el universo de la columna", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  # Con mas valores distintos que la cota el motor no los cuenta, aunque la regla
  # haya entrado en el SQL: los cuenta la muestra.
  testthat::local_mocked_bindings(
    .COTA_CARDINALIDAD_AUSENCIA_DBI = 3L, .package = "lupa"
  )
  # `k` se aplica en 12 de las 60 filas y 2 de esas 12 son declaradas.
  d <- data.frame(
    id = 1:60, k = c("qq", "qq", paste0("a", 3:60)), v = rep(1:0, c(12, 48))
  )
  for (tipo in c("", "TEXT")) {
    con <- sqlite_familias("t", tipo, d)
    perfil <- function(...) disfrazados_resumen(perfil_dbi_familias(
      con, "t", cadenas_ausencia = "qq", aplicabilidad = list(k = ~ v == 1), ...
    ))
    # Las primeras filas no son una muestra al azar.
    x <- perfil(orden_muestra = "id", muestra = 6L)
    expect_identical(x$estado, "no_disponible", info = tipo)
    expect_true(is.na(x$n), info = tipo)
    expect_match(x$motivo, "2 en 6 filas donde la columna se aplica", fixed = TRUE)
    expect_match(x$motivo, "`orden_muestra`", fixed = TRUE)
    # Todo el universo de la columna, aunque no toda la tabla.
    x <- perfil(orden_muestra = "id", muestra = 12L)
    expect_identical(x$estado, "calculado", info = tipo)
    expect_identical(x$n, 2, info = tipo)
    x <- perfil(muestra = 60L)
    expect_identical(x$estado, "calculado", info = tipo)
    expect_identical(x$n, 2, info = tipo)
    # Elegida por la huella de la clave: estimada dentro del universo.
    estados <- character()
    for (n in c(10L, 20L, 30L, 40L, 50L)) {
      p <- perfil_dbi_familias(
        con, "t", cadenas_ausencia = "qq", aplicabilidad = list(k = ~ v == 1),
        clave = "id", muestra = n
      )
      x <- disfrazados_resumen(p)
      m <- as.data.frame(p$perfil_muestra$columnas)
      m <- m[m$columna == "k", ]
      estados <- c(estados, x$estado)
      if (m$n_aplicables == 12) {
        expect_identical(x$estado, "calculado", info = paste(tipo, n))
      } else if (m$n_faltantes_disfrazados == 0) {
        expect_identical(x$estado, "no_disponible", info = paste(tipo, n))
      } else {
        expect_identical(x$estado, "estimado", info = paste(tipo, n))
        expect_equal(
          x$n, min(round(m$n_faltantes_disfrazados * 12 / m$n_aplicables), 12),
          info = paste(tipo, n)
        )
      }
      if (!is.na(x$n)) expect_lte(x$n, x$validos)
    }
    expect_true("estimado" %in% estados, info = tipo)
    # Sin saber en cuantas filas se aplica la columna no hay a que escalar.
    x <- disfrazados_resumen(perfil_dbi_familias(
      con, "t", cadenas_ausencia = "qq", clave = "id", muestra = 40L,
      aplicabilidad = list(k = ~ nchar(as.character(v)) == 1L & v == 1)
    ))
    expect_identical(x$estado, "no_disponible", info = tipo)
    expect_true(is.na(x$n), info = tipo)
    DBI::dbDisconnect(con)
  }
})

test_that("la cuenta llevada de la muestra a la tabla sigue una sola regla", {
  cuenta <- function(en_muestra, filas, aplicables, tabla, universo, validos = NA,
                     metodo = lupa:::.METODO_MUESTRA_HUELLA_MOTOR) {
    lupa:::.disfrazados_segun_muestra_dbi(
      en_muestra, filas, aplicables, tabla, universo, validos, metodo,
      cubre_tabla = filas >= tabla
    )
  }
  orden <- "primeras_filas_segun_orden"
  x <- cuenta(3, 10, 5, 100, 40, 40)
  expect_identical(x[c("n", "estado")], list(n = 24, estado = "estimado"))
  expect_identical(cuenta(3, 10, 5, 100, 40, 20)$n, 20)
  expect_identical(cuenta(3, 10, 5, 100, 5, 5)$estado, "calculado")
  expect_identical(cuenta(0, 10, 5, 100, 5, 5, orden)$n, 0)
  expect_identical(cuenta(0, 100, 5, 100, NA, 5, orden)$estado, "calculado")
  for (x in list(
    cuenta(3, 10, 5, 100, 40, 40, orden),
    cuenta(3, 10, 5, 100, 40, 40, "primeras_filas_sin_orden_garantizado"),
    cuenta(3, 10, 5, 100, 40, 40, NA_character_),
    cuenta(3, 10, 5, 100, NA, 40), cuenta(0, 10, 5, 100, 40, 40),
    cuenta(0, 10, 0, 100, 40, 40)
  )) {
    expect_identical(x$estado, "no_disponible")
    expect_true(is.na(x$n))
    expect_match(x$motivo, "`perfil_muestra` cont", fixed = TRUE)
  }
})

test_that("sin muestra el resumen dice que no conto la ausencia declarada", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  d <- data.frame(id = 1:5, k = c("a", "b", "qq", "c", "d"), v = 1:5)
  for (tipo in c("", "BLOB", "INTEGER", "TEXT")) {
    con <- sqlite_familias("t", tipo, d)
    p <- perfil_dbi_familias(
      con, "t", cadenas_ausencia = list(k = "qq"), bloque_muestra = "solo_agregados"
    )
    x <- disfrazados_resumen(p)
    expect_identical(x$estado, "no_disponible", info = tipo)
    expect_match(x$motivo, "`cadenas_ausencia`", fixed = TRUE, info = tipo)
    expect_match(x$motivo, "con_muestra", fixed = TRUE, info = tipo)
    # Solo la columna que la declaracion alcanza, y nada sin declaraciones.
    expect_length(disfrazados_resumen(p, "v")$estado, 0L)
    p <- perfil_dbi_familias(con, "t", bloque_muestra = "solo_agregados")
    expect_length(disfrazados_resumen(p)$estado, 0L)
    DBI::dbDisconnect(con)
  }
})

test_that("todo el que decide sobre la ausencia declarada en SQL usa la lectura efectiva", {
  # La ausencia declarada de una columna depende de como se lee, y el prototipo
  # del controlador no lo dice: una columna sin tipo de SQLite llega como
  # logica y una `INTEGER` que guarda texto como numero. Quien lee en SQL una
  # columna con ausencia declarada pasa por
  # `.envolturas_ausencia_declarada_columnas_dbi()`, que solo acepta
  # `.lectura_ausencia_dbi()`. Esta lista es la de las funciones que ven a la
  # vez un prototipo y una declaracion, con lo que hacen; una nueva hace fallar
  # la prueba: o pasa por esa funcion, o se agrega aca con su razon.
  conocidas <- c(
    .envolturas_ausencia_declarada_columnas_dbi = "la puerta",
    .envoltura_ausencia_declarada_dbi = "una columna, para la puerta",
    .fecha_que_puede_ser_texto_dbi = "una fecha de MariaDB, para la puerta",
    .preparar_dbi = "arma la lectura",
    .bloque_muestra_dbi = "arma la lectura: orden y huella de la muestra",
    .confirmar_textos_dbi = "lo declarado se decide en R sobre lo leido",
    .resumen_tabla_dbi = "recibe la lectura",
    .disfrazados_sin_contar_resumen_dbi = "recibe la lectura",
    .politicas_faltantes_dbi = "la cuenta: el texto guardado llega aparte",
    .politica_ausencia_resumen_dbi = "magnitudes de las columnas numericas",
    .compilar_plan_perfilado_dbi = "pasa la lectura al resumen",
    .ejecutar_resumen_perfilar_dbi = "pasa la lectura al resumen",
    plan_perfilado_dbi = "cuenta consultas",
    .plan_corrida_perfilar_dbi = "cuenta consultas",
    perfilar_dbi = paste(
      "la cuenta de una muestra cortada: el texto guardado llega aparte, y lo que",
      "`.ausencia_sin_leer_sqlite_dbi()` nombra lo decide el resumen"
    ),
    .faltantes_texto_guardado_max_dbi = "cuenta consultas",
    .perfilar_dbi_bloques = "lo declarado se decide en R sobre lo leido",
    .texto_numerico_bloques_dbi =
      "solo las que el esquema declara de texto, y lo declarado se decide en R",
    .perfil_muestra_spool_dbi = "lo declarado se decide en R sobre lo leido",
    .periodo_por_bloques_dbi = "lo declarado se decide en R sobre lo leido"
  )
  espacio <- asNamespace("lupa")
  nombres <- ls(espacio, all.names = TRUE)
  nombres <- nombres[vapply(nombres, function(n) {
    is.function(get(n, envir = espacio, inherits = FALSE))
  }, logical(1L))]
  simbolos <- lapply(stats::setNames(nombres, nombres), function(n) {
    f <- get(n, envir = espacio, inherits = FALSE)
    textos <- character()
    recorrer <- function(x) {
      if (is.character(x)) textos <<- c(textos, x)
      if (is.call(x)) for (i in seq_along(x)) {
        if (!identical(x[[i]], quote(expr = ))) recorrer(x[[i]])
      }
    }
    recorrer(body(f))
    unique(c(names(formals(f)), all.names(body(f)), textos))
  })
  con_alguno <- function(buscados) {
    nombres[vapply(simbolos, function(s) any(buscados %in% s), logical(1L))]
  }
  prototipo <- con_alguno(c(
    "prototipo", "prototipo_campo", "prototipo_lectura", "prototipo_numeros",
    "proto"
  ))
  declaracion <- con_alguno(c(
    "sentinelas_numericos", "cadenas_ausencia", "ausencia_declarada",
    ".sentinelas_de_columna", ".cadenas_de_columna",
    ".politicas_faltantes_dbi", ".condicion_centinelas_declarados_dbi",
    ".envoltura_ausencia_declarada_dbi"
  ))
  expect_setequal(intersect(prototipo, declaracion), names(conocidas))
  # Y la decision por columna se pide solo desde la puerta.
  llaman <- function(funcion) setdiff(con_alguno(funcion), funcion)
  expect_identical(llaman(".envoltura_ausencia_declarada_dbi"),
                   ".envolturas_ausencia_declarada_columnas_dbi")
  expect_setequal(llaman(".condicion_centinelas_declarados_dbi"), c(
    ".envoltura_ausencia_declarada_dbi", ".politica_ausencia_resumen_dbi"
  ))
  expect_error(
    lupa:::.envolturas_ausencia_declarada_columnas_dbi(
      NULL, "k", "k", data.frame(k = logical()), NULL, NULL, NULL, "qq"
    ), "lectura_ausencia_dbi", fixed = TRUE
  )
})

test_that("la muestra reconoce un centinela numerico en una columna REAL que guarda tambien texto", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  # SQLite escribe `999.0` el numero 999 de una columna `REAL`, y la columna se
  # lee como texto por el otro valor. La muestra que se afirma reproducible es
  # la de la tabla con la celda declarada en `NULL`.
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))
  for (tabla in c("dato", "verdad")) {
    DBI::dbExecute(con, paste0("CREATE TABLE ", tabla, " (k REAL, v INTEGER)"))
    DBI::dbExecute(con, paste0(
      "INSERT INTO ", tabla, " VALUES (1, 10), ('x', 20), (",
      if (identical(tabla, "dato")) "999" else "NULL", ", 30), (4.5, 40)"
    ))
  }
  media <- function(p) {
    x <- as.data.frame(p$perfil_muestra$columnas)
    x$media[x$columna == "v"]
  }
  for (via in list(list(orden_muestra = "k"), list(clave = "k"))) {
    for (n in 1:3) {
      info <- paste(names(via), n)
      dato <- do.call(perfil_dbi_familias, c(
        list(con, "dato", muestra = n, sentinelas_numericos = list(k = 999)), via
      ))
      verdad <- do.call(perfil_dbi_familias, c(list(con, "verdad", muestra = n), via))
      expect_true(dato$perfil_muestra$meta$origen_dbi$muestreo$reproducible,
                  info = info)
      expect_equal(media(dato), media(verdad), info = info)
    }
  }
})

test_that("los duplicados del motor reconocen toda escritura declarada que la corrida leyo", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  # Con una muestra que es una parte, la corrida lee los valores distintos del
  # texto: las celdas declaradas, escritas como sea, se igualan a los `NULL`.
  # `N/D` la reconoce el paquete pero no esta declarada: sigue siendo un valor.
  enie <- "a\u00f1o"
  escrituras <- list(
    sentinelas = c("999", "999.0", " 999", "9.99e2"),
    cadenas = c("NA", " na ", "sin 'dato'", "SIN 'DATO'", "x\\y"),
    acentos = c(enie, toupper(enie))
  )
  argumentos <- list(
    sentinelas_numericos = list(k = 999),
    cadenas_ausencia = list(k = c("na", "sin 'dato'", "x\\y", enie)),
    analizar_dependencias = FALSE, fecha = fecha_fija_familias
  )
  motores <- c("sqlite", if (requireNamespace("duckdb", quietly = TRUE)) "duckdb")
  for (motor in motores) for (cual in names(escrituras)) {
    k <- c(escrituras[[cual]], NA, NA, "N/D", "N/D", "b", "99", "999 x")
    d <- data.frame(id = 1L, k = k, stringsAsFactors = FALSE)
    con <- if (identical(motor, "sqlite")) {
      DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    } else DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), ":memory:")
    DBI::dbWriteTable(con, "t", d)
    memoria <- suppressWarnings(do.call(perfilar, c(list(d), argumentos)))$general
    p <- suppressMessages(suppressWarnings(do.call(
      perfilar_dbi, c(list(con, "t", muestra = 3L), argumentos)
    )))
    plan <- suppressMessages(suppressWarnings(do.call(plan_perfilado_dbi, c(
      list(con, "t", muestra = 3L),
      argumentos[c("sentinelas_numericos", "cadenas_ausencia")]
    ))))
    info <- paste(motor, cual)
    duplicados <- p$resumen_tabla$meta$duplicados_exactos
    expect_identical(duplicados$estado, "calculado", info = info)
    expect_identical(duplicados$fuente, "sql_groupby_canonico", info = info)
    expect_equal(as.numeric(memoria$filas_duplicadas),
                 length(escrituras[[cual]]) + 2, info = info)
    for (campo in c("filas_duplicadas", "filas_en_grupos_duplicados")) {
      expect_equal(as.numeric(duplicados[[campo]]),
                   as.numeric(memoria[[campo]]), info = paste(info, campo))
    }
    # El plan la anuncia, y fuera del minimo: depende de lo que se lea.
    emitidas <- as.numeric(p$resumen_tabla$meta$consultas$emitidas)
    expect_identical(attr(plan, "duplicados_exactos")$modo, "lista", info = info)
    fila <- plan[grepl("duplicados exactos", plan$clase_consulta, fixed = TRUE), ]
    expect_identical(fila$n_consultas, 1, info = info)
    expect_lt(as.numeric(attr(plan, "total_minimo")), attr(plan, "total"))
    expect_equal(emitidas, attr(plan, "total"), info = info)
    expect_gte(emitidas, as.numeric(attr(plan, "total_minimo")))
    expect_lte(emitidas, as.numeric(attr(plan, "total_maximo")))
    # Sin valores, las escrituras guardadas no salen en ningun SQL publicado.
    textos <- function(x) unlist(rapply(
      unclass(x), function(v) v, classes = "character", how = "unlist"
    ), use.names = FALSE)
    lista <- " IN ('"
    expect_true(any(grepl(lista, textos(p$resumen_tabla$meta), fixed = TRUE)),
                info = info)
    privado <- suppressMessages(suppressWarnings(do.call(perfilar_dbi, c(
      list(con, "t", muestra = 3L, orden_muestra = "k", incluir_valores = FALSE),
      argumentos
    ))))
    expect_identical(
      privado$resumen_tabla$meta$duplicados_exactos$filas_duplicadas,
      duplicados$filas_duplicadas, info = info
    )
    publicados <- textos(privado)
    expect_false(any(grepl(lista, publicados, fixed = TRUE)), info = info)
    tapada <- paste0(" IN (", lupa:::.LITERAL_MOTOR_OMITIDO, ")")
    expect_true(any(grepl(tapada, publicados, fixed = TRUE)), info = info)
    DBI::dbDisconnect(con)
  }
})

test_that("con una lista de escrituras incompleta no hay cifra de duplicados", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  d <- data.frame(id = 1L, k = c("NA", " na ", NA, "a", "a", "b"))
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", d)
  contar <- function(muestra = 2L) {
    meta <- perfil_dbi_familias(con, "t", cadenas_ausencia = list(k = "na"),
                                muestra = muestra)$resumen_tabla$meta
    # La consulta que no se manda queda explicada en la conciliacion.
    expect_identical(meta$consultas$conciliacion$estado, "conciliado")
    meta$duplicados_exactos
  }
  expect_identical(contar()$estado, "calculado")
  expect_equal(contar()$filas_duplicadas, 3)
  # Mas escrituras que las que entran en un `IN`, y mas valores distintos que la
  # cota de la lectura.
  for (cota in c(".COTA_ESCRITURAS_AUSENCIA_DBI", ".COTA_CARDINALIDAD_AUSENCIA_DBI")) {
    local({
      do.call(local_mocked_bindings, c(
        stats::setNames(list(1L), cota), list(.package = "lupa")
      ))
      x <- contar()
      expect_identical(x$estado, "no_disponible", info = cota)
      expect_true(is.na(x$filas_duplicadas), info = cota)
      expect_match(x$motivo, "no se leyeron enteros sus valores distintos",
                   fixed = TRUE, info = cota)
      # La muestra entera trae las escrituras. Si no entran en un `IN` el motor
      # no las puede contar, y la cifra sale de ella: RSQLite entrega lo que
      # guarda la celda.
      x <- contar(Inf)
      expect_identical(x$fuente, if (startsWith(cota, ".COTA_ESCRITURAS")) {
        "perfil_muestra"
      } else "sql_groupby_canonico", info = cota)
      expect_equal(x$filas_duplicadas, 3, info = cota)
    })
  }
})

test_that("una regla que lee un texto con centinelas se publica si la lectura confirma su forma", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  # La regla entra en el SQL con la forma canonica del centinela, antes de leer
  # los valores. Si el texto lo guarda escrito de otra forma, la cifra contaba
  # esa fila: no se publica, salvo que la muestra lea la tabla entera.
  motores <- c("sqlite", if (requireNamespace("duckdb", quietly = TRUE)) "duckdb")
  argumentos <- list(
    sentinelas_numericos = list(k = 999), aplicabilidad = list(v = ~ !is.na(k)),
    analizar_dependencias = FALSE, fecha = fecha_fija_familias
  )
  for (motor in motores) for (forma in c("999", " 999", "999.0", "9.99e2", "0999")) {
    canonica <- trimws(forma) == "999"
    d <- data.frame(k = c("a", "b", forma, "c", NA, "999 x"), v = 1:6 * 10)
    con <- if (identical(motor, "sqlite")) {
      DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    } else DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), ":memory:")
    DBI::dbWriteTable(con, "t", d)
    memoria <- suppressWarnings(do.call(perfilar, c(list(d), argumentos)))$columnas
    memoria <- memoria[memoria$columna == "v", ]
    expect_equal(memoria$media, 130 / 4, info = forma)
    for (muestra in c(Inf, 2)) {
      info <- paste(motor, dQuote(forma, FALSE), muestra)
      p <- suppressMessages(suppressWarnings(do.call(
        perfilar_dbi, c(list(con, "t", muestra = muestra), argumentos)
      )))
      resumen <- p$resumen_tabla
      fila <- resumen$columnas[resumen$columnas$columna == "v", ]
      media <- resumen$sql[resumen$sql$columna == "v" &
                             resumen$sql$metrica == "media", ]
      if (is.infinite(muestra) || canonica) {
        for (campo in c("n_aplicables", "n_faltantes", "media", "minimo",
                        "maximo", "n_distintos")) {
          expect_equal(as.numeric(fila[[campo]]), as.numeric(memoria[[campo]]),
                       info = paste(info, campo))
        }
        expect_identical(media$estado, "calculado", info = info)
        # Confirmada la forma, la cifra es la del motor.
        expect_identical(media$metodo == "perfil_muestra", !canonica,
                         info = info)
      } else {
        expect_true(is.na(fila$media) && is.na(fila$n_aplicables), info = info)
        expect_identical(media$estado, "no_disponible", info = info)
        expect_match(media$motivo, "de una forma que el SQL no reconoce",
                     fixed = TRUE, info = info)
      }
    }
    DBI::dbDisconnect(con)
  }
})

test_that("una regla que lee un texto sin leer entero no publica sobre una parte de la tabla", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(
    k = c("a", "b", "999", "c"), v = 1:4 * 10
  ))
  media <- function(...) {
    p <- perfil_dbi_familias(
      con, "t", sentinelas_numericos = list(k = 999),
      aplicabilidad = list(v = ~ !is.na(k)), ...
    )
    sql <- p$resumen_tabla$sql
    sql[sql$columna == "v" & sql$metrica == "media", ]
  }
  # Si un tope corta la muestra, los valores del texto se leen aparte.
  expect_identical(media(max_celdas_muestra = 4)$estado, "calculado")
  # Si las consultas no alcanzan para leerlos, no se publica.
  x <- media(max_celdas_muestra = 4, max_consultas = 16)
  expect_identical(x$estado, "no_disponible")
  expect_match(x$motivo, "no ley\u00f3 enteros sus valores", fixed = TRUE)
  # Sin muestra lo confirma el motor: ninguna otra celda puede ser un 999.
  expect_identical(media(bloque_muestra = "solo_agregados")$estado, "calculado")
  expect_identical(media()$estado, "calculado")
})

test_that("lo que sale de la muestra entera tiene el estado que le daria el resumen", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  # La misma regla, sin declarar la ausencia de `g`, se aplica en el SQL: los
  # estados de cada columna son los mismos por las dos vias. `i` no tiene moda,
  # `v` no tiene filas donde aplicar y `cedula` es un dato personal.
  d <- data.frame(
    g = c("a", "b", NA, "c", "a"), i = 1:5, v = c(1, 2, 3, 4, 1),
    cedula = c("12345672", "23456785", NA, "45678909", "12345672")
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", d)
  estados <- function(...) {
    p <- perfil_dbi_familias(
      con, "t", aplicabilidad = list(
        i = ~ !is.na(g), v = ~ g == "zz", cedula = ~ !is.na(g)
      ), proteger_datos_personales = TRUE, columnas_personales = "cedula", ...
    )
    sql <- p$resumen_tabla$sql
    sql <- sql[sql$columna %in% c("i", "v", "cedula"), ]
    list(estado = stats::setNames(
      as.character(sql$estado), paste(sql$columna, sql$metrica)
    ), metodo = sql$metodo[sql$columna != "cedula"],
    columnas = p$resumen_tabla$columnas)
  }
  # `cedula` es un texto con numeros: sus cuentas de signo salen siempre de la muestra.
  directo <- estados()
  expect_false("perfil_muestra" %in% directo$metodo)
  # Con la ausencia escrita de una forma corriente las cifras son las del motor;
  # con una que el SQL no reconoce salen de la muestra.
  for (forma in c("no esta", "nO EStA")) {
    d$g[3] <- forma
    DBI::dbWriteTable(con, "t", d, overwrite = TRUE)
    perfil <- estados(cadenas_ausencia = list(g = "no esta"))
    expect_identical("perfil_muestra" %in% perfil$metodo, forma != "no esta",
                     info = forma)
    expect_identical(perfil$estado, directo$estado, info = forma)
    expect_identical(perfil$estado[["i moda"]], "no_aplica", info = forma)
    expect_identical(perfil$estado[["v moda"]], "sin_valores", info = forma)
    expect_identical(perfil$estado[["cedula moda"]], "omitido_por_privacidad",
                     info = forma)
    for (campo in c("n_validos", "n_distintos", "moda", "frecuencia_moda",
                    "minimo", "media", "n_aplicables")) {
      expect_equal(perfil$columnas[[campo]][2:4],
                   directo$columnas[[campo]][2:4], info = paste(forma, campo))
    }
  }
})

test_that("la verificacion del orden da nombre a la columna envuelta", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  # SQL Server rechaza una tabla derivada con una columna sin nombre: la
  # unicidad no se verificaba y la muestra no se afirmaba reproducible.
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", data.frame(k = c("a", "na", "b"), n = 1:3))
  verificacion <- function(...) {
    perfil_dbi_familias(con, "t", muestra = 2L, orden_muestra = c("n", "k"), ...)$
      perfil_muestra$meta$origen_dbi$muestreo
  }
  x <- verificacion(cadenas_ausencia = list(k = "NA"))
  expect_true(x$reproducible)
  expect_match(x$sql_verificacion_orden,
               "SELECT `n`, CASE WHEN .* END AS `lupa_orden_2` FROM `t`")
  # Sin ausencia declarada, la consulta de siempre.
  expect_match(verificacion()$sql_verificacion_orden, "SELECT `n`, `k` FROM `t`",
               fixed = TRUE)
})
