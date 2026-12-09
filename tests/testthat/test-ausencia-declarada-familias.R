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
  # Una regla que lee cadenas declaradas no se aplica en el resumen: se declara
  # y la columna cuenta todas las filas, no las de la regla sin la ausencia.
  texto <- data.frame(
    g = c("a", "NS", "b", "a", NA, "NS", "a", "b", "a"),
    x = c(1, 2, NA, 4, 5, 6, NA, 8, 9)
  )
  DBI::dbWriteTable(con, "u", texto)
  r <- suppressWarnings(perfilar_dbi(
    con, "u", muestra = 1e6, aplicabilidad = list(x = ~ g == "a"),
    cadenas_ausencia = "NS", analizar_dependencias = FALSE,
    fecha = fecha_fija_familias
  ))
  sin_aplicar <- r$resumen_tabla$meta$politica_ausencia$sin_aplicar
  expect_true("x" %in% sin_aplicar$columna[sin_aplicar$politica == "aplicabilidad"])
  fila_x <- r$resumen_tabla$columnas
  fila_x <- fila_x[fila_x$columna == "x", ]
  expect_equal(fila_x$n_aplicables, 9)
  expect_equal(fila_x$n_faltantes, 2)
})
