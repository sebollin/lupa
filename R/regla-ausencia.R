#' Regla interna que describe una declaracion de ausencia por columna.
#'
#' La estructura es deliberadamente interna: las vias de memoria y DBI siguen
#' calculando cerca de sus datos, pero consultan la misma descripcion para
#' clasificar columnas y comparar centinelas.
#'
#' @keywords internal
.regla_ausencia <- function(
    columna, clase, cadenas_ausencia = NULL,
    sentinelas_numericos = .numeros_na_locales,
    centinelas_fecha = NULL, columnas_opcionales = character(),
    aplicabilidad = NULL, incorporadas = TRUE, fecha_texto = NA,
    numero_texto = NA, convencion = NA_character_,
    cotejamiento = NA_character_) {
  numeros <- .numeros_na(sentinelas_numericos)
  declarados <- .sentinelas_numericos_declarados(sentinelas_numericos)
  cadenas <- .cadenas_ausencia_columna(character(), cadenas_ausencia)
  identidades <- vapply(numeros, .texto_identidad, character(1L))
  guardas <- list(
    ambiguas = list(umbral = .min_distintos_alta_cardinalidad),
    numeracion = list(
      min_distintos = .MIN_DISTINTOS_SECUENCIA_ENTERA,
      densidad = .UMBRAL_DENSIDAD_SECUENCIA_ENTERA,
      tasa = .MIN_TASA_DISTINTOS_IDENTIFICADOR,
      factor = .FACTOR_VALOR_CONCENTRADO,
      tope = .TOPE_SALTO_FRECUENCIAS
    ),
    fechas = list(minimo = .MIN_REPETICIONES_CENTINELA_FECHA)
  )
  universo <- list(
    tipo = if (length(aplicabilidad)) "regla" else if (
      length(columnas_opcionales)
    ) "opcional" else "todo",
    regla = aplicabilidad,
    constantes = character()
  )
  firma <- paste(
    columna, clase, paste(identidades, collapse = ","),
    paste(cadenas, collapse = ","), universo[["tipo"]],
    sep = "|"
  )
  list(
    columna = columna,
    clase = clase,
    normalizacion = list(
      recorte = c(9L, 10L, 13L, 32L),
      interior = "intacto", pliegue = "mapa_lupa"
    ),
    cadenas = list(
      incorporadas = if (isTRUE(incorporadas)) cadenas else character(),
      ambiguas = intersect(cadenas, .cadenas_na_ambiguas),
      declaradas = .minusculas_para_comparar(cadenas_ausencia)
    ),
    fechas = list(
      activa = fecha_texto, minimo = .MIN_REPETICIONES_CENTINELA_FECHA,
      declaradas = centinelas_fecha
    ),
    numeros = list(
      lista = numeros, declarados = declarados,
      por_omision = !length(declarados), identidades = identidades
    ),
    guardas = guardas,
    universo = universo,
    efectos = list(),
    firma = firma,
    numero_texto = numero_texto,
    convencion = convencion,
    cotejamiento = cotejamiento
  )
}

#' Clasifica una columna para comparar ausencias.
#'
#' El tipo del motor prevalece sobre la clase que el controlador devuelve. La
#' inferencia solo participa cuando no hay tipo de motor y la columna llega como
#' texto.
#'
#' @keywords internal
.clase_comparacion_ausencia <- function(
    prototipo = NULL, tipo_motor = NULL, senas = NULL, inferencia = NULL) {
  tipo <- if (length(tipo_motor) == 1L && !is.na(tipo_motor)) {
    .minusculas_ascii(trimws(as.character(tipo_motor)))
  } else ""
  base <- sub("\\(.*", "", tipo)
  if (grepl("date$|^date|timestamp|datetime", base, useBytes = TRUE)) {
    return(if (grepl("time|timestamp|datetime", base, useBytes = TRUE)) {
      "fecha_hora"
    } else "fecha")
  }
  if (grepl("interval|duration", base, useBytes = TRUE)) return("duracion")
  if (grepl("bigint|int64|hugeint", base, useBytes = TRUE)) {
    return("entero64")
  }
  if (grepl("tinyint\\s*\\(\\s*1\\s*\\)", tipo, perl = TRUE,
            useBytes = TRUE)) return("logico")
  if (grepl("^(tinyint|smallint|mediumint|integer|int|int[248]|serial)",
            base, useBytes = TRUE)) return("entero")
  if (grepl("float4|real$|^float$", base, useBytes = TRUE)) return("real")
  if (grepl("float8|double", base, useBytes = TRUE)) return("doble")
  if (grepl("decimal|numeric|number", base, useBytes = TRUE)) {
    return("decimal")
  }
  if (grepl("money", base, useBytes = TRUE)) return("money")
  if (grepl("char|text|clob|string|varchar", base, useBytes = TRUE)) {
    inferido <- if (is.list(inferencia)) as.character(inferencia[["tipo"]]) else ""
    return(switch(
      inferido,
      entero = "numero_texto", doble = "numero_texto",
      fecha = "fecha_texto", `fecha-hora` = "fecha_texto",
      "texto"
    ))
  }
  if (inherits(prototipo, "integer64")) return("entero64")
  if (inherits(prototipo, "Date")) return("fecha")
  if (inherits(prototipo, "POSIXt")) return("fecha_hora")
  if (inherits(prototipo, "difftime")) return("duracion")
  if (inherits(prototipo, "units")) return("unidades")
  if (is.logical(prototipo)) return("logico")
  if (is.integer(prototipo)) return("entero")
  if (is.double(prototipo)) return("doble")
  if (is.character(prototipo) || is.factor(prototipo)) {
    inferido <- if (is.list(inferencia)) as.character(inferencia[["tipo"]]) else ""
    return(switch(
      inferido,
      entero = "numero_texto", doble = "numero_texto",
      fecha = "fecha_texto", `fecha-hora` = "fecha_texto",
      "texto"
    ))
  }
  "otra"
}

# La primitiva devuelve la posicion del centinela, o `NA` cuando la celda no
# coincide. La confirmacion decimal mantiene la igualdad exacta de integer64.
.centinela_ausencia <- function(
    x, numeros_na, numero = suppressWarnings(as.numeric(x))) {
  identidad <- match(numero, numeros_na)
  if (inherits(x, "integer64") && .bit64_disponible()) {
    candidatas <- which(!is.na(identidad))
    if (length(candidatas)) {
      exactos <- bit64::as.character.integer64(x[candidatas])
      referencias <- numeros_na[identidad[candidatas]]
      iguales <- referencias == trunc(referencias) & exactos ==
        bit64::as.character.integer64(
          suppressWarnings(bit64::as.integer64(referencias))
        )
      identidad[candidatas[!(iguales %in% TRUE)]] <- NA_integer_
    }
  }
  identidad
}

