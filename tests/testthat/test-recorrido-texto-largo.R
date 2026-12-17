# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

# Recorrido: lo que cambia cuando el tope de largo saca valores tiene que estar
# declarado en la fila del corte, sea el diagnostico que sea. Para cada tipo de
# hallazgo que emite el paquete hay una tabla que lo dispara, escrita como texto,
# y se alargan con espacios los valores que lo disparan, los otros o los dos. La
# misma tabla perfilada con el tope y sin el no puede tener ninguna diferencia
# que `comparar_perfiles()` afirme. Un tipo nuevo sin caso hace fallar la prueba:
# la lista de lo que decide el corte no se acuerda de el.

.rl_palabras <- function(n, largo = 6L) {
  vapply(seq_len(n), function(i) paste(sample(letters, largo, TRUE), collapse = ""), "")
}

.rl_cedulas <- function(n) {
  cuerpo <- sprintf("%07d", 1234567L + (seq_len(n) - 1L) * 131L)
  pesos <- c(2, 9, 8, 7, 6, 3, 4)
  digito <- vapply(strsplit(cuerpo, ""), function(x) {
    (10 - sum(as.integer(x) * pesos) %% 10) %% 10
  }, numeric(1L))
  paste0(cuerpo, digito)
}

# Los tipos que no salen de un texto: nada de lo suyo puede pasar el tope. Los
# cuatro ultimos miran solo columnas numericas, no numeros escritos como texto.
.rl_sin_texto <- c(
  "coordenada_fuera_dominio", "crs_no_declarado", "geometria_invalida",
  "geometria_vacia", "tipos_geometria_mixtos", "nombres_columnas_problematicos",
  "tipo_compuesto_no_analizado", "valores_no_finitos", "valores_subnormales",
  "zona_horaria_fecha_hora", "desviacion_benford",
  "relacion_aritmetica_columnas", "serie_acumulada_retrocede", "valor_concentrado"
)

.rl_casos <- function() {
  u <- function(...) intToUtf8(c(...))
  fechas <- function(n) format(as.Date("2024-01-01") + sample(0:300, n, TRUE))
  grupo <- rep(letters[1:4], 30L)
  cedulas <- .rl_cedulas(100L)
  malas <- paste0(substr(cedulas[1:3], 1L, 7L),
                  (as.integer(substr(cedulas[1:3], 8L, 8L)) + 1L) %% 10L)
  edad <- sample(20:80, 500L, TRUE)
  edad[sample(500L, 300L)] <- 5L * sample(4:16, 300L, TRUE)
  lado <- sample(10:60, 100L, TRUE)
  aprox <- function(x, ...) {
    list(datos = x, args = list(duplicados_aproximados = list(columnas = "x", ...)))
  }
  de <- function(..., args = list()) {
    list(datos = data.frame(..., stringsAsFactors = FALSE), args = args)
  }
  list(
    alta_cardinalidad = de(x = c(.rl_palabras(140L), rep("repetida", 10L))),
    anio_de_dos_digitos = de(x = format(as.Date("2024-01-01") + 0:79, "%d/%m/%y")),
    apilamiento = de(edad = as.character(edad)),
    ausencia_dependiente = de(
      x = ifelse(stats::runif(400L) < ifelse(rep(c(TRUE, FALSE), 200L), 0.7, 0.05),
                 NA, .rl_palabras(400L)),
      g = rep(c("u", "v"), 200L)
    ),
    bloqueo_por_con_perdida = aprox(
      data.frame(x = c(.rl_palabras(20L, 9L), "maria gomez", "maria gomes"),
                 z = c(rep("a", 21L), "b"), stringsAsFactors = FALSE),
      bloquear_por = "z"
    ),
    casi_clave = de(x = c(.rl_palabras(99L), "repe", "repe")),
    casi_constante = de(x = c(rep("si", 298L), "no", "no")),
    casi_duplicados_vocabulario = de(
      x = c(rep("montevideo", 40L), rep("montevidoe", 2L), rep("salto", 20L))
    ),
    celdas_multivaluadas = de(
      x = rep(c("12, 15, 18", "13", "14", "15", "16; 17", "19", "20", "21"), 4L)
    ),
    ceros_no_permitidos = de(x = c(as.character(1:60), "0", "0"),
                             args = list(columnas_sin_ceros = "x")),
    clave_con_ausentes = de(x = c(.rl_palabras(50L), NA), args = list(clave = "x")),
    clave_no_unica = de(x = c(.rl_palabras(50L), "re", "re"), args = list(clave = "x")),
    codificacion_invalida = de(
      x = c(.rl_palabras(50L), rawToChar(as.raw(c(0x61, 0xff, 0x62))))
    ),
    codificacion_rota = de(x = c(.rl_palabras(50L), paste0("ni", u(0xC3, 0xB1), "o"))),
    columnas_duplicadas = {
      z <- .rl_palabras(60L)
      de(x = z, y = z)
    },
    constante = de(x = rep("si", 60L)),
    controles_invisibles = de(x = c(.rl_palabras(50L), paste0("a", u(7), "b"))),
    dato_personal_posible = de(x = sprintf("persona%d@correo.org", 1:60)),
    digito_verificador_invalido = de(documento = c(cedulas, malas)),
    duplicados_aproximados = aprox(data.frame(
      x = c(.rl_palabras(30L, 9L), "maria gomez", "maria gomes"), stringsAsFactors = FALSE
    )),
    duplicados_exactos_columnas = aprox(data.frame(
      x = c(.rl_palabras(30L, 9L), "rosa", "rosa"), stringsAsFactors = FALSE
    )),
    duplicados_exactos_normalizados = aprox(data.frame(
      x = c(.rl_palabras(30L, 9L), "ROSA", "rosa"), stringsAsFactors = FALSE
    )),
    entidades_html = de(x = c(.rl_palabras(50L), "a&amp;b")),
    escala_mixta = de(
      altura = as.character(c(round(stats::rnorm(300L, 1.7, 0.1), 2),
                              round(stats::rnorm(25L, 170, 8))))
    ),
    espacios_sobrantes = de(x = c(.rl_palabras(50L), " a ")),
    faltantes = de(x = c(.rl_palabras(50L), rep(NA, 20L))),
    faltantes_conjuntos = de(
      x = c(.rl_palabras(100L), rep(NA, 30L)), y = c(.rl_palabras(98L), rep(NA, 32L)),
      z = .rl_palabras(130L)
    ),
    faltantes_disfrazados = de(x = c(.rl_palabras(50L), rep("N/D", 12L), rep("", 5L))),
    fecha_centinela = de(x = c(fechas(60L), rep("1900-01-01", 4L)),
                         args = list(centinelas_fecha = "1900-01-01")),
    fecha_fallecimiento_fuera_rango = de(fecha_defuncion = c(fechas(60L), "2090-01-01")),
    fecha_futura = de(x = c(fechas(60L), "2090-01-01")),
    fecha_invalida = de(x = c(fechas(60L), "2024-02-31")),
    fecha_nacimiento_fuera_rango = de(
      fecha_nacimiento = c(format(as.Date("1960-01-01") + sample(0:9000, 60L)), "1700-01-01")
    ),
    fecha_partida_columnas = de(
      anio = as.character(2001:2060), mes = as.character(rep(1:12, 5L)),
      dia = as.character(rep(1:20, 3L))
    ),
    filas_duplicadas = de(x = c("a1", "a1", .rl_palabras(40L))),
    filas_vacias = de(x = c(.rl_palabras(40L), NA, NA), y = c(.rl_palabras(40L), NA, NA)),
    formato_fecha_ambiguo = de(x = format(as.Date("2024-01-01") + rep(0:11, 5L), "%d/%m/%Y")),
    formatos_fecha_mixtos = de(
      x = c(fechas(40L), format(as.Date("2024-03-13") + 0:39, "%d/%m/%Y"))
    ),
    hora_invalida = de(x = c(sprintf("%02d:%02d", rep(0:23, 3L), 15L), "12:75")),
    identificador_con_ausentes = de(id = c(as.character(1:80), NA, NA)),
    integer64_fuera_precision_double = de(
      x = c("9007199254740993", "9007199254740995", as.character(1:60))
    ),
    largo_codigo_inconsistente = de(
      x = c(sprintf("%06d", sample(0:9999, 80L)), "123", "4567")
    ),
    mayusculas_inconsistentes = de(x = c(rep("salto", 30L), "SALTO", .rl_palabras(20L))),
    monedas_mixtas = de(x = c(paste0("$", 10:49), paste0("U$S ", 10:29))),
    negativos_no_permitidos = de(x = c(as.character(1:60), "-5"),
                                 args = list(columnas_no_negativas = "x")),
    normalizacion_unicode = de(
      x = c(rep(paste0("caf", u(0xE9)), 9L), paste0("cafe", u(0x301)), .rl_palabras(20L))
    ),
    numero_como_texto = de(x = as.character(round(stats::rnorm(80L, 50, 5), 2))),
    outliers = de(x = c(as.character(round(stats::rnorm(80L, 50, 5), 1)), "9000")),
    patron_raro = de(x = c(sprintf("A-%03d", 1:80), "B/7")),
    posible_ausencia_estructural = de(x = ifelse(grupo == "a", NA, .rl_palabras(120L)),
                                      g = grupo),
    posible_centinela_numerico = de(
      x = as.character(c(round(stats::rnorm(950L, 40, 8)), rep(9999L, 30L)))
    ),
    posible_identificador = de(x = as.character(100001:100080)),
    regla_silencia_ausencia = de(x = c(rep(NA, 160L), rep(letters[1:20], 2L)),
                                 args = list(columnas_opcionales = "x")),
    relacion_funcional_columnas = de(
      x = rep(letters[1:8], 50L), y = c("Z", rep(LETTERS[1:8], 50L)[-1L]),
      z = .rl_palabras(400L)
    ),
    relacion_orden_columnas = {
      mayor <- lado + sample(1:20, 100L, TRUE)
      mayor[1:3] <- lado[1:3] - 5L
      de(x = as.character(lado), y = as.character(mayor), z = .rl_palabras(100L))
    },
    separadores_en_campo = de(x = c(.rl_palabras(50L), "a\nb")),
    texto_truncado = de(x = c(
      vapply(1:12, function(i) paste(.rl_palabras(1L, 7L), .rl_palabras(1L, 12L)), ""),
      .rl_palabras(50L, 9L)
    )),
    tipo_declarado_distinto = de(x = as.character(sample(1:90, 80L, TRUE))),
    unidades_mixtas = de(x = c(paste0(10:49, " kg"), paste0(10:29, " g"))),
    valor_fuera_de_aplicabilidad = de(
      x = c(rep("si", 20L), rep("no", 20L)), y = c(.rl_palabras(21L), rep(NA, 19L)),
      args = list(aplicabilidad = list(y = ~ x == "si"))
    ),
    valor_fuera_dominio = de(edad = as.character(c(sample(18:80, 90L, TRUE), 430L))),
    variantes_equifrecuentes_vocabulario = de(
      x = c(rep("montevideo", 20L), rep("montevidoe", 18L), rep("salto", 20L)),
      args = list(variantes_equifrecuentes_vocabulario = TRUE)
    )
  )
}

.rl_perfil <- function(datos, args, tope) {
  base <- list(
    fecha = as.POSIXct("2026-01-01", tz = "UTC"), nombre = "t",
    proteger_datos_personales = FALSE, max_largo_valor_vocabulario = tope
  )
  suppressWarnings(suppressMessages(do.call(perfilar, c(list(datos), base, args))))
}

.rl_alargar <- function(datos, filas) {
  for (j in which(vapply(datos, is.character, logical(1L)))) {
    estas <- filas & !is.na(datos[[j]])
    datos[[j]][estas] <- paste0(strrep(" ", 70L), datos[[j]][estas])
  }
  datos
}

# Lo que se afirma entre dos perfiles, sin la fila del tope que cambio.
.rl_afirmado <- function(a, b) {
  r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
  r <- r[!startsWith(r$aspecto, "configuracion") &
           !r$cambio %in% c("no_comparable", "no_evaluado"), , drop = FALSE]
  unique(paste(r$aspecto, r$cambio, r$columna, r$valor_anterior, r$valor_actual))
}

test_that("cada tipo de hallazgo tiene un caso en el recorrido", {
  # El calculo de los tipos que emite el paquete es el de la prueba del
  # vocabulario publicado.
  fuente <- parse(test_path("test-vocabulario-publicado.R"), keep.source = FALSE)
  calculo <- Filter(function(e) {
    is.call(e) && identical(e[[1L]], as.name("<-")) &&
      identical(e[[2L]], as.name(".tipos_emitidos_por_el_codigo"))
  }, as.list(fuente))
  entorno <- new.env(parent = globalenv())
  eval(calculo[[1L]], entorno)
  emitidos <- entorno$.tipos_emitidos_por_el_codigo()
  expect_gt(length(emitidos), 50L)
  expect_identical(setdiff(emitidos, c(names(.rl_casos()), .rl_sin_texto)), character())
})

test_that("sacar textos largos no hace afirmar ninguna diferencia sobre la misma tabla", {
  skip_on_cran()
  skip_if_not_installed("stringdist")
  skip_if_not_installed("stringi")
  set.seed(7)
  casos <- .rl_casos()
  for (tipo in names(casos)) {
    datos <- casos[[tipo]]$datos
    args <- casos[[tipo]]$args
    h <- .rl_perfil(datos, args, Inf)$hallazgos
    # Sin esto, un caso que no dispara su hallazgo pasaria sin probar nada.
    expect_true(tipo %in% h$tipo_hallazgo, info = tipo)
    traza <- h$trazabilidad[h$tipo_hallazgo == tipo]
    n <- nrow(datos)
    acusadas <- seq_len(n) %in% unlist(lapply(traza, `[[`, "indices_fila"))
    for (filas in unique(list(acusadas, !acusadas, stats::runif(n) < 0.3))) {
      if (!any(filas)) next
      alargada <- .rl_alargar(datos, filas)
      cortado <- .rl_perfil(alargada, args, 60)
      entero <- .rl_perfil(alargada, args, Inf)
      info <- paste(tipo, "largas:", sum(filas), "de", n)
      expect_identical(.rl_afirmado(cortado, entero), character(), info = info)
      expect_identical(.rl_afirmado(entero, cortado), character(), info = info)
    }
  }
})
