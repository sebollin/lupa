# Los nombres de los campos son los que publica la memoria. Una celda `NA`
# significa que la medida no publica ese campo para esa combinacion de clase y
# parte; no equivale a `FALSE`.
.campos_efectos_ausencia <- c(
  "n_faltantes", "n_validos", "n_distintos", "frecuencia_moda",
  "minimo", "maximo", "media", "mediana", "desvio", "n_ceros",
  "n_negativos", "n_faltantes_disfrazados",
  "n_valores_excluidos_resumen"
)

.partes_efectos_ausencia <- c(
  "nulo", "nan", "infinito", "centinela_declarado",
  "centinela_incorporado", "cadena_incorporada", "blanco",
  "cadena_declarada", "fecha_centinela", "fecha_centinela_date",
  "fuera_universo", "opcional", "indeterminada"
)

.fila_efectos_ausencia <- function(
    falt = NA, val = NA, dist = NA, moda = NA, min = NA, max = NA,
    media = NA, med = NA, desv = NA, ceros = NA, neg = NA, disfr = NA,
    excl = NA) {
  setNames(
    as.list(c(
      falt, val, dist, moda, min, max, media, med, desv, ceros, neg,
      disfr, excl
    )),
    .campos_efectos_ausencia
  )
}

.clase_efectos_ausencia <- function(clase) {
  clase <- as.character(clase)[[1L]] %||% ""
  switch(
    clase,
    numero = "numero", entero = "numero", entero64 = "numero", doble = "numero",
    real = "numero", decimal = "numero", money = "numero",
    unidades = "numero", duracion = "duracion",
    numero_texto = "numero_texto", fecha_texto = "fecha_texto",
    fecha = "fecha", fecha_hora = "fecha", texto = "texto",
    "sin_fila"
  )
}

# La tabla se deriva de la medida de memoria de §7.1 del diseno. Las clases que
# todavia no tienen fila medida conservan `nulo` y dejan las demas partes sin
# decidir, en vez de inventar un efecto.
.efectos_ausencia_memoria <- function(clase) {
  efectos <- setNames(
    rep(list(.fila_efectos_ausencia()), length(.partes_efectos_ausencia)),
    .partes_efectos_ausencia
  )
  base <- .clase_efectos_ausencia(clase)
  si <- TRUE
  no <- FALSE
  if (base == "numero") {
    efectos$nulo <- .fila_efectos_ausencia(
      falt = si, val = no, dist = no, moda = no, min = no, max = no,
      media = no, med = no, desv = no, disfr = no, excl = no
    )
    efectos$nan <- .fila_efectos_ausencia(
      falt = si, val = no, dist = no, moda = no, min = no, max = no,
      media = no, med = no, desv = no, disfr = no, excl = si
    )
    efectos$infinito <- .fila_efectos_ausencia(
      falt = no, val = si, dist = si, moda = si, min = no, max = no,
      media = no, med = no, desv = no, neg = no, disfr = no, excl = si
    )
    efectos$centinela_declarado <- .fila_efectos_ausencia(
      falt = no, val = si, dist = si, moda = si, min = no, max = no,
      media = no, med = no, desv = no, ceros = no, neg = no,
      disfr = si, excl = si
    )
    efectos$centinela_incorporado <- .fila_efectos_ausencia(
      falt = no, val = si, dist = si, moda = si, min = si, max = si,
      media = si, med = si, desv = si, neg = si, disfr = si, excl = no
    )
    efectos$fuera_universo <- .fila_efectos_ausencia(
      falt = no, val = no, dist = no, moda = no, max = no,
      media = no, med = no, desv = no, disfr = no, excl = no
    )
  } else if (base == "duracion") {
    efectos$nulo <- .fila_efectos_ausencia(
      falt = si, val = no, dist = no, moda = no, min = no, max = no,
      media = no, med = no, desv = no, disfr = no, excl = no
    )
    efectos$nan <- .fila_efectos_ausencia(
      falt = si, val = no, dist = no, moda = no, min = no, max = no,
      media = no, med = no, desv = no, disfr = no, excl = si
    )
    efectos$infinito <- .fila_efectos_ausencia(
      falt = no, val = si, dist = si, moda = si, min = NA, max = no,
      media = no, med = no, desv = no, disfr = no, excl = si
    )
    efectos$centinela_declarado <- .fila_efectos_ausencia(
      falt = no, val = si, dist = si, moda = si, min = no,
      media = no, med = no, desv = no, disfr = si, excl = si
    )
    efectos$centinela_incorporado <- .fila_efectos_ausencia(
      falt = no, val = si, dist = si, moda = si, min = si,
      media = si, med = si, desv = si, disfr = si, excl = no
    )
  } else if (base == "numero_texto") {
    efectos$nulo <- .fila_efectos_ausencia(
      falt = si, val = no, dist = no, moda = no, min = no, max = no,
      media = no, med = no, desv = no, disfr = no, excl = no
    )
    efectos$centinela_declarado <- .fila_efectos_ausencia(
      falt = no, val = si, dist = si, moda = si, disfr = si, excl = si
    )
    efectos$centinela_incorporado <- .fila_efectos_ausencia(
      falt = no, val = si, dist = si, moda = si, disfr = si, excl = no
    )
    efectos$cadena_incorporada <- .fila_efectos_ausencia(
      falt = no, val = si, dist = si, moda = si, disfr = si, excl = si
    )
    efectos$blanco <- .fila_efectos_ausencia(
      falt = no, val = si, dist = si, moda = si, disfr = si, excl = si
    )
    efectos$cadena_declarada <- .fila_efectos_ausencia(
      falt = no, val = si, dist = si, moda = si, min = no, max = no,
      media = no, med = no, desv = no, ceros = no, neg = no,
      disfr = si, excl = si
    )
  } else if (base == "fecha_texto") {
    efectos$nulo <- .fila_efectos_ausencia(
      falt = si, val = no, dist = no, moda = no, desv = no,
      disfr = no, excl = no
    )
    efectos$cadena_incorporada <- .fila_efectos_ausencia(
      falt = no, val = si, dist = si, moda = si, disfr = si, excl = si
    )
    efectos$blanco <- .fila_efectos_ausencia(
      falt = no, val = si, dist = si, moda = si, disfr = si, excl = si
    )
    efectos$cadena_declarada <- .fila_efectos_ausencia(
      falt = no, val = si, dist = si, moda = si, disfr = si, excl = si
    )
    efectos$fecha_centinela <- .fila_efectos_ausencia(
      falt = no, val = si, dist = si, moda = si, disfr = si, excl = si
    )
  } else if (base == "texto") {
    efectos$nulo <- .fila_efectos_ausencia(
      falt = si, val = no, dist = no, moda = no, disfr = no, excl = no
    )
    for (parte in c("cadena_incorporada", "blanco", "cadena_declarada")) {
      efectos[[parte]] <- .fila_efectos_ausencia(
        falt = no, val = si, dist = si, moda = si, disfr = si, excl = no
      )
    }
  } else if (base == "fecha") {
    efectos$fecha_centinela_date <- .fila_efectos_ausencia(
      falt = no, val = si, dist = si, moda = si, med = si,
      disfr = no, excl = no
    )
  }
  attr(efectos, "clase") <- base
  efectos
}

.efecto_ausencia <- function(
    regla, parte, campo, predeterminado = TRUE) {
  if (!is.list(regla) || !is.list(regla[["efectos"]])) {
    return(predeterminado)
  }
  fila <- regla[["efectos"]][[parte]]
  valor <- if (is.list(fila)) fila[[campo]] else NULL
  if (length(valor) != 1L || is.na(valor)) predeterminado else isTRUE(valor)
}

.regla_cuenta_disfrazados_ausencia <- function(regla) {
  if (!is.list(regla) || !is.list(regla[["efectos"]])) return(TRUE)
  efectos <- regla[["efectos"]]
  any(vapply(efectos, function(fila) {
    is.list(fila) && isTRUE(fila[["n_faltantes_disfrazados"]])
  }, logical(1L)))
}

.sentinelas_dominio_ausencia <- function(regla) {
  if (!is.list(regla)) return(numeric())
  dominios <- regla[["dominios"]]
  incorporadas <- if (is.list(dominios)) {
    dominios[["sentinelas_incorporados"]]
  } else numeric()
  declarados <- if (is.list(regla[["numeros"]])) {
    regla[["numeros"]][["declarados"]]
  } else numeric()
  clase <- as.character(regla[["clase"]] %||% "")
  aplica_cadenas <- length(clase) == 1L &&
    clase %in% c("numero_texto", "texto")
  cadenas <- if (aplica_cadenas && is.list(regla[["cadenas"]])) {
    regla[["cadenas"]][["declaradas"]]
  } else character()
  cadenas_numericas <- if (length(cadenas)) {
    leidas <- .leer_numeros_texto(cadenas, regla[["convencion"]])
    leidas[is.finite(leidas)]
  } else numeric()
  unique(c(incorporadas, declarados, cadenas_numericas))
}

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
    dominios = list(
      sentinelas_incorporados = .SENTINELAS_DOMINIO
    ),
    efectos = .efectos_ausencia_memoria(clase),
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
