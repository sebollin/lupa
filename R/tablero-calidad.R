.columnas_medicion_tablero <- c(
  "id_medida", "id_medicion", "fecha", "metrica", "metrica_especifica",
  "metrica_instanciada", "dimension", "factor", "orientacion",
  "granularidad", "tipo_resultado", "entidad", "atributo", "fila",
  "objeto_medible", "resultado", "agregacion"
)

.tablero_vacio <- function(cobertura = NULL, marco = NULL,
                           cobertura_metricas = NULL) {
  resultado <- data.frame(
    componente = character(), dimension = character(), factor = character(),
    metrica = character(), metrica_instanciada = character(),
    entidad = character(), objeto = character(), valor = numeric(),
    orientacion = character(), agregacion = character(), umbral = numeric(),
    universo = character(), stringsAsFactors = FALSE
  )
  class(resultado) <- c("tablero_calidad", "data.frame")
  attr(resultado, "cobertura") <- .cobertura_para_tablero(
    resultado, cobertura, marco
  )
  attr(resultado, "alcance") <- .alcance_tablero(
    attr(resultado, "cobertura", exact = TRUE)
  )
  if (inherits(cobertura_metricas, "data.frame") &&
      nrow(cobertura_metricas)) {
    attr(resultado, "cobertura_metricas") <- cobertura_metricas
  }
  resultado
}

.marco_para_tablero <- function(medidas, marco = NULL) {
  if (!is.null(marco)) {
    if (!inherits(marco, "marco_calidad")) {
      .detener("`marco` debe provenir de marco_calidad().", call. = FALSE)
    }
    return(marco)
  }
  asociado <- attr(medidas, "marco_calidad", exact = TRUE)
  if (inherits(asociado, "marco_calidad")) return(asociado)
  if (inherits(medidas, "data.frame") && nrow(medidas) &&
      all(c("dimension", "factor") %in% names(medidas))) {
    # Una metrica sin dimension -lo que `metrica()` deja por omision- abortaba
    # aca con un mensaje que no la nombraba. Medido.
    sin_casilla <- is.na(medidas$dimension) | !nzchar(as.character(medidas$dimension)) |
      is.na(medidas$factor) | !nzchar(as.character(medidas$factor))
    if (any(sin_casilla)) {
      nombres <- if ("metrica_instanciada" %in% names(medidas)) {
        medidas$metrica_instanciada[sin_casilla]
      } else medidas$metrica[sin_casilla]
      .detener(
        "La m\u00e9trica '", paste(.identificadores_unicos(as.character(nombres)),
                                  collapse = "', '"),
        "' no declara dimensi\u00f3n ni factor, y el tablero no tiene d\u00f3nde ",
        "ubicarla. Declararlos en `metrica()` o pasar un `marco` que la ubique.",
        call. = FALSE
      )
    }
    pares <- .seleccionar_columnas(medidas, c("dimension", "factor"))
    pares <- pares[!duplicated(.clave_par_identificador(
      pares$dimension, pares$factor
    )), , drop = FALSE]
    agesic <- marco_agesic()
    claves <- .clave_par_identificador(
      pares$dimension, pares$factor, sep = "\r"
    )
    claves_agesic <- .clave_par_identificador(
      agesic$factores$dimension, agesic$factores$factor, sep = "\r"
    )
    if (all(.identificadores_en(claves, claves_agesic))) return(agesic)
    return(marco_calidad("Marco de la medici\u00f3n", pares))
  }
  marco_agesic()
}

.validar_cobertura_tablero <- function(cobertura) {
  requeridas <- c("marco", "dimension", "factor", "estado")
  if (!inherits(cobertura, "data.frame") ||
      !all(requeridas %in% names(cobertura))) {
    .detener(
      "`cobertura` debe provenir de cobertura_analisis().",
      call. = FALSE
    )
  }
  estados <- as.character(cobertura$estado)
  validos <- .ESTADOS_COBERTURA_ANALISIS
  if (anyNA(estados) || any(!estados %in% validos)) {
    .detener("`cobertura` contiene estados no reconocidos.", call. = FALSE)
  }
  cobertura
}

.cobertura_para_tablero <- function(tablero, cobertura = NULL, marco = NULL) {
  if (is.null(cobertura)) {
    marco <- .marco_para_tablero(tablero, marco)
    factores <- marco$factores
    cobertura <- data.frame(
      marco = marco$nombre,
      dimension = factores$dimension,
      factor = factores$factor,
      estado = ifelse(
        factores$disponibilidad == "fuera_de_alcance",
        "fuera_de_alcance", "no_declarada"
      ),
      motivo = ifelse(
        factores$disponibilidad == "fuera_de_alcance",
        "El factor queda fuera del alcance de esta versi\u00f3n.",
        "No hay una m\u00e9trica medida para este factor."
      ),
      stringsAsFactors = FALSE
    )
  } else {
    cobertura <- .validar_cobertura_tablero(cobertura)
    cobertura <- as.data.frame(cobertura, stringsAsFactors = FALSE)
    cobertura$estado <- as.character(cobertura$estado)
  }
  # El alcance que la capa anterior declaro tiene que SOBREVIVIR al cruce. La
  # cobertura publica "Parcial: el perfil obtuvo resumen en N de M columnas"
  # cuando el perfil no pudo resumir todas, y aca los dos caminos reescribian el
  # motivo con un texto fijo: el tablero publicaba "El perfil examino el factor"
  # con noventa y nueve columnas sin resumen. Es la forma exacta que este paquete
  # persigue -declarar algo y que el consumidor siguiente lo tire-, y el
  # `n_evaluados` de los hallazgos no la sufre porque viaja en su propia columna.
  .conservar_alcance_parcial <- function(motivos_previos, motivo_nuevo) {
    parcial <- !is.na(motivos_previos) & grepl("^Parcial: ", motivos_previos)
    alcance <- sub("^Parcial: el perfil obtuvo resumen en ", "", motivos_previos)
    alcance <- sub("\\. En las otras .*$", "", alcance)
    ifelse(
      parcial,
      paste0(motivo_nuevo, " El perfil obtuvo resumen en ", alcance, "."),
      motivo_nuevo
    )
  }

  if (nrow(tablero)) {
    claves_tablero <- .identificadores_unicos(.clave_par_identificador(
      tablero$dimension, tablero$factor, sep = "\r"
    ))
    claves <- .clave_par_identificador(
      cobertura$dimension, cobertura$factor, sep = "\r"
    )
    medidas <- .identificadores_en(claves, claves_tablero)
    cobertura$estado[medidas] <- "medida"
    if ("motivo" %in% names(cobertura)) {
      cobertura$motivo[medidas] <- .conservar_alcance_parcial(
        cobertura$motivo[medidas],
        "El tablero contiene al menos una m\u00e9trica para este factor."
      )
    }
    medidas_perfil <- cobertura$estado == "medida" & !medidas
    cobertura$estado[medidas_perfil] <- "no_declarada"
    if ("motivo" %in% names(cobertura)) {
      cobertura$motivo[medidas_perfil] <- .conservar_alcance_parcial(
        cobertura$motivo[medidas_perfil],
        "El perfil examin\u00f3 el factor, pero el tablero no contiene una m\u00e9trica."
      )
    }
  } else {
    medidas_perfil <- cobertura$estado == "medida"
    cobertura$estado[medidas_perfil] <- "no_declarada"
    if ("motivo" %in% names(cobertura)) {
      cobertura$motivo[medidas_perfil] <- .conservar_alcance_parcial(
        cobertura$motivo[medidas_perfil],
        "El perfil examin\u00f3 el factor, pero el tablero no contiene una m\u00e9trica."
      )
    }
  }
  cobertura$estado <- factor(
    cobertura$estado,
    levels = .ESTADOS_COBERTURA_ANALISIS
  )
  rownames(cobertura) <- NULL
  cobertura
}

.alcance_tablero <- function(cobertura, fuera_del_marco = character()) {
  estados <- if (is.null(cobertura)) character() else as.character(cobertura$estado)
  data.frame(
    factores_marco = length(estados),
    factores_medidos = sum(estados == "medida"),
    sin_metrica_declarada = sum(estados == "no_declarada"),
    no_aplican = sum(estados == "no_aplica"),
    fuera_de_alcance = sum(estados == "fuera_de_alcance"),
    # No es una casilla del marco -no suma con las cuatro anteriores-: cuenta
    # los pares que el tablero publica y este marco no declara. Sin este numero,
    # `factores_medidos: 0` al lado de una fila con valor se lee como una
    # contradiccion del objeto.
    medidos_fuera_del_marco = length(fuera_del_marco),
    stringsAsFactors = FALSE
  )
}

.validar_medidas_tablero <- function(medidas) {
  if (!inherits(medidas, "data.frame") ||
      !all(.columnas_medicion_tablero %in% names(medidas))) {
    .detener(
      "`medidas` debe ser una medici\u00f3n producida por medir() o agregar().",
      call. = FALSE
    )
  }
  if (!nrow(medidas)) {
    .error_medicion_sin_medidas(medidas, "medidas", "`medir()` o `agregar()`")
  }
  medidas <- .tabla_base(medidas)
  # Una corrida es un `id_medicion` Y una `fecha`: con el mismo id y dos fechas
  # entraban dos corridas al tablero sin que nada lo dijera.
  if (length(.identificadores_unicos(medidas$id_medicion)) != 1L ||
      length(unique(medidas$fecha)) > 1L) {
    .detener(
      "El tablero admite una sola corrida de medici\u00f3n: las medidas traen ",
      "m\u00e1s de un `id_medicion` o m\u00e1s de una `fecha`.", call. = FALSE
    )
  }
  # Una medida repetida, como en `agregar()` y `evaluar()`: dos datos con el
  # mismo identificador salian como una sola celda mezclada. Medido. Las filas
  # ya agregadas no tienen identificador propio.
  if ("id_medida" %in% names(medidas)) {
    ids <- as.character(medidas$id_medida)
    con_id <- !is.na(ids) & nzchar(ids)
    repetidas <- con_id & duplicated(.nombres_para_operar(ids)) & duplicated(con_id)
    if (any(repetidas)) {
      .detener(
        "Las medidas repiten `id_medida` -la primera, `", ids[which(repetidas)[[1L]]],
        "`-: cada medida se cuenta una vez. Una medici\u00f3n unida consigo ",
        "misma, o dos corridas con el mismo `id_medicion`, la repiten.",
        call. = FALSE
      )
    }
  }
  suprimidas <- if ("objeto_medible" %in% names(medidas)) {
    !is.na(medidas$objeto_medible) & grepl(
      "[valor suprimido]", medidas$objeto_medible, fixed = TRUE, useBytes = TRUE
    )
  } else {
    rep(FALSE, nrow(medidas))
  }
  if (!is.numeric(medidas$resultado) ||
      anyNA(medidas$resultado) && any(!suprimidas & is.na(medidas$resultado)) ||
      any(!suprimidas & !is.finite(medidas$resultado))) {
    .detener("La medici\u00f3n contiene resultados no num\u00e9ricos o no finitos.",
         call. = FALSE)
  }
  medidas$orientacion <- .orientacion_medidas(medidas)
  campos <- c(
    "metrica", "dimension", "factor", "orientacion", "granularidad",
    "tipo_resultado"
  )
  metricas <- .identificadores_unicos(medidas$metrica_instanciada)
  invalidas <- metricas[vapply(metricas, function(metrica) {
    i <- which(.identificadores_en(medidas$metrica_instanciada, metrica))
    any(vapply(.seleccionar_columnas(medidas, campos, filas = i), function(x) {
      length(unique(x)) != 1L
    }, logical(1L)))
  }, logical(1L))]
  if (length(invalidas)) {
    .detener(
      "Cada m\u00e9trica instanciada debe conservar un solo contrato: ",
      paste(invalidas, collapse = ", "), ".", call. = FALSE
    )
  }
  medidas
}

.configuracion_agregaciones <- function(medidas, agregaciones, umbrales) {
  metricas <- .identificadores_unicos(medidas$metrica_instanciada)
  tipos <- vapply(metricas, function(x) {
    unique(medidas$tipo_resultado[
      .identificadores_en(medidas$metrica_instanciada, x)
    ])[[1L]]
  }, character(1L))
  elegidas <- ifelse(tipos == "booleano", "ratio", "promedio")
  names(elegidas) <- metricas
  umbral <- stats::setNames(rep(NA_real_, length(metricas)), metricas)

  if (inherits(agregaciones, "data.frame")) {
    requeridas <- c("metrica_instanciada", "agregacion")
    if (!all(requeridas %in% names(agregaciones))) {
      .detener(
        "`agregaciones` debe contener `metrica_instanciada` y `agregacion`.",
        call. = FALSE
      )
    }
    if (anyDuplicated(.nombres_para_operar(agregaciones$metrica_instanciada))) {
      .detener("Cada m\u00e9trica puede declarar una sola agregaci\u00f3n.", call. = FALSE)
    }
    desconocidas <- .identificadores_setdiff(
      agregaciones$metrica_instanciada, metricas
    )
    if (length(desconocidas)) {
      .detener("Sobran agregaciones para: ", paste(desconocidas, collapse = ", "),
           ".", call. = FALSE)
    }
    indices <- .indice_identificador(agregaciones$metrica_instanciada, metricas)
    elegidas[indices] <- agregaciones$agregacion
    if ("umbral" %in% names(agregaciones)) {
      umbral[indices] <- agregaciones$umbral
    }
  } else if (!is.null(agregaciones)) {
    if (!is.character(agregaciones) || !length(agregaciones)) {
      .detener("`agregaciones` debe ser texto con nombres o un data frame.",
           call. = FALSE)
    }
    if (length(agregaciones) == 1L && is.null(names(agregaciones))) {
      elegidas[] <- agregaciones
    } else {
      if (is.null(names(agregaciones)) || any(!nzchar(names(agregaciones))) ||
          anyDuplicated(.nombres_para_operar(names(agregaciones)))) {
        .detener("El vector `agregaciones` debe tener nombres \u00fanicos.", call. = FALSE)
      }
      desconocidas <- .identificadores_setdiff(names(agregaciones), metricas)
      if (length(desconocidas)) {
        .detener("Sobran agregaciones para: ", paste(desconocidas, collapse = ", "),
             ".", call. = FALSE)
      }
      elegidas[.indice_identificador(names(agregaciones), metricas)] <- agregaciones
    }
  }
  if (!is.null(umbrales)) {
    if (!is.numeric(umbrales) || is.null(names(umbrales)) ||
        any(!nzchar(names(umbrales))) ||
        anyDuplicated(.nombres_para_operar(names(umbrales)))) {
      .detener("`umbrales` debe ser un vector num\u00e9rico con nombres \u00fanicos.",
           call. = FALSE)
    }
    desconocidos <- .identificadores_setdiff(names(umbrales), metricas)
    if (length(desconocidos)) {
      .detener("Sobran umbrales para: ", paste(desconocidos, collapse = ", "), ".",
           call. = FALSE)
    }
    umbral[.indice_identificador(names(umbrales), metricas)] <- umbrales
  }
  validas <- c("ratio", "promedio", "ratio_umbral")
  if (anyNA(elegidas) || any(!elegidas %in% validas)) {
    .detener(
      "Las agregaciones admitidas son `ratio`, `promedio` y `ratio_umbral`.",
      call. = FALSE
    )
  }
  if (any(elegidas == "ratio" & tipos != "booleano")) {
    .detener("`ratio` s\u00f3lo admite m\u00e9tricas booleanas.", call. = FALSE)
  }
  if (any(elegidas == "ratio_umbral" & tipos != "real")) {
    .detener("`ratio_umbral` s\u00f3lo admite m\u00e9tricas reales acotadas.",
         call. = FALSE)
  }
  requieren <- names(elegidas)[elegidas == "ratio_umbral"]
  invalidos <- requieren[
    is.na(umbral[requieren]) | !is.finite(umbral[requieren]) |
      umbral[requieren] < 0 | umbral[requieren] > 1
  ]
  if (length(invalidos)) {
    .detener(
      "`ratio_umbral` requiere un umbral en [0, 1] para: ",
      paste(invalidos, collapse = ", "), ".", call. = FALSE
    )
  }
  # Un umbral para una metrica que no lo usa se aceptaba en silencio, y el
  # tablero lo publicaba al lado de un valor que no se calculo contra el.
  # Medido.
  sobrantes <- names(umbral)[!is.na(umbral) & !names(umbral) %in% requieren]
  if (length(sobrantes)) {
    .detener(
      "Sobra el umbral de: ", paste(sobrantes, collapse = ", "),
      ". S\u00f3lo lo usa `ratio_umbral`, y su agregaci\u00f3n es otra.",
      call. = FALSE
    )
  }
  .data_frame_simple(
    metrica_instanciada = metricas,
    agregacion = unname(elegidas[.indice_identificador(metricas, names(elegidas))]),
    umbral = unname(umbral[.indice_identificador(metricas, names(umbral))]),
    stringsAsFactors = FALSE
  )
}

.claves_objeto_tablero <- function(medidas) {
  # Con el separador por omision -"."- la entidad `a.b` con el objeto `c` y la
  # entidad `a` con el objeto `b.c` caian en la misma celda, como pasaba en las
  # evaluaciones y en `agregar()`. Un caracter de control no aparece en un
  # nombre.
  granularidad <- unique(medidas$granularidad)[[1L]]
  switch(
    granularidad,
    instanciaAtributo = .codigos_filas_combinados(list(
      as.integer(addNA(.factor_por_bytes(.nombres_para_operar(medidas$entidad)))),
      as.integer(addNA(.factor_por_bytes(.nombres_para_operar(medidas$atributo))))
    )),
    atributo = .codigos_filas_combinados(list(
      as.integer(addNA(.factor_por_bytes(.nombres_para_operar(medidas$entidad)))),
      as.integer(addNA(.factor_por_bytes(.nombres_para_operar(medidas$atributo))))
    )),
    instanciaEntidad = addNA(.factor_por_bytes(.nombres_para_operar(medidas$entidad))),
    entidad = addNA(.factor_por_bytes(.nombres_para_operar(medidas$entidad))),
    # El resto de las granularidades agrupaba SOLO por `objeto_medible`, y la
    # celda publica la entidad de la primera fila del grupo. Medido a
    # `conjuntoAtributos` con dos medidas del mismo `objeto_medible` y entidades
    # `padron` y `secundario`: las dos se fundian en UNA celda con
    # `entidad = padron` y `valor = 0.5` -el promedio de 0 y 1-, y la identidad
    # de `secundario` no quedaba en ninguna columna del objeto.
    #
    # La entidad entra a la clave porque la promesa dice que es parte de la
    # identidad de la celda: agrupar por menos de lo que se publica como
    # identidad es fundir dos cosas que el objeto declara distintas.
    .codigos_filas_combinados(list(
      as.integer(addNA(.factor_por_bytes(.nombres_para_operar(medidas$entidad)))),
      as.integer(.factor_por_bytes(.nombres_para_operar(medidas$objeto_medible),
                                   exclude = NULL))
    ))
  )
}

.destino_tablero <- function(granularidad) {
  switch(
    granularidad,
    instanciaAtributo = "atributo",
    instanciaEntidad = "entidad",
    granularidad
  )
}

.objeto_tablero <- function(medidas, i, destino, varias_entidades) {
  primero <- i[[1L]]
  if (destino == "atributo") {
    # La convencion ya estaba escrita en la rama de `entidad`, que nombra la
    # tabla cuando hay varias -`(tabla: t1)`-, y esta rama recibia
    # `varias_entidades` sin usarlo. Con dos tablas que tienen una columna del
    # mismo nombre, la etiqueta publicada era `cod` para las dos.
    if (varias_entidades) {
      return(paste0(
        medidas$atributo[[primero]], " (tabla: ", medidas$entidad[[primero]], ")"
      ))
    }
    return(medidas$atributo[[primero]])
  }
  if (destino == "entidad") {
    if (varias_entidades) {
      return(paste0("(tabla: ", medidas$entidad[[primero]], ")"))
    }
    return("(tabla)")
  }
  medidas$objeto_medible[[primero]]
}

# El texto de universos del indice era FIJO: afirmaba "los componentes salen de
# universos distintos" en toda corrida, incluso con los tres componentes en
# `celdas`, e incluso por la rama "no hubo componentes combinables", donde no hay
# ningun componente del que afirmar nada. Y la promesa era declarar QUE
# componentes tienen universos distintos: el texto fijo no nombraba ninguno.
#
# El dato para decir la verdad lo publica el propio tablero, en la columna
# `universo` de cada componente. La mentira era conservadora -sobre-declaraba
# heterogeneidad- pero era una afirmacion falsa que el mismo objeto desmentia.
.advertencia_universos <- function(componentes) {
  universos <- if (is.null(componentes) || !NROW(componentes)) {
    character()
  } else {
    as.character(componentes$universo)
  }
  presentes <- unique(universos[!is.na(universos) & nzchar(universos)])
  if (!length(presentes)) {
    return(paste0(
      "No hay componentes en el \u00edndice, as\u00ed que no se afirma nada sobre sus ",
      "universos."
    ))
  }
  if (length(presentes) == 1L) {
    return(paste0(
      if (NROW(componentes) == 1L) "La componente sale del mismo universo (" else
        paste0("Los ", NROW(componentes), " componentes salen del mismo universo ("),
      presentes, "), as\u00ed que el \u00edndice combina unidades comparables. Los pesos ",
      "siguen siendo los que declar\u00f3 quien lo solicit\u00f3."
    ))
  }
  por_universo <- vapply(presentes, function(u) {
    cuales <- !is.na(universos) & universos == u
    paste0(u, ": ", paste(componentes$componente[cuales], collapse = ", "))
  }, character(1L))
  paste0(
    "Los componentes salen de ", length(presentes),
    " universos distintos, as\u00ed que el \u00edndice combina unidades que no son ",
    "comparables y s\u00f3lo lo hace porque quien lo solicit\u00f3 declar\u00f3 los pesos. ",
    "Por universo: ", paste(por_universo, collapse = "; "), "."
  )
}

.universo_tablero <- function(granularidad) {
  switch(
    granularidad,
    instanciaAtributo = "celdas",
    atributo = "columnas",
    conjuntoAtributos = "conjuntos de columnas",
    instanciaEntidad = "filas",
    entidad = "tablas",
    conjuntoEntidades = "conjuntos de tablas",
    coleccion = "bases de datos",
    granularidad
  )
}

.agregar_medidas_tablero <- function(medidas, configuracion,
                                     varias_entidades = NULL) {
  partes <- list()
  metricas <- .identificadores_unicos(medidas$metrica_instanciada)
  # Se puede recibir de afuera porque `analizar()` agrega metrica por metrica:
  # ahi `medidas` trae UNA instancia, y la etiqueta del objeto depende de si la
  # medicion ENTERA tiene varias entidades.
  if (is.null(varias_entidades)) {
    varias_entidades <- length(.identificadores_unicos(medidas$entidad)) > 1L
  }
  for (nombre in metricas) {
    filas_metrica <- which(
      .identificadores_en(medidas$metrica_instanciada, nombre)
    )
    actuales <- medidas[filas_metrica, , drop = FALSE]
    contrato <- configuracion[
      .identificadores_en(configuracion$metrica_instanciada, nombre),
      , drop = FALSE
    ]
    grupos <- split(seq_len(nrow(actuales)), .claves_objeto_tablero(actuales),
                    drop = TRUE)
    destino <- .destino_tablero(unique(actuales$granularidad)[[1L]])
    for (i in grupos) {
      primero <- i[[1L]]
      valores <- actuales$resultado[i]
      # La misma cuenta que `agregar()`: el tablero tenia la suya, sin la
      # tolerancia del borde, y las dos se equivocaban igual. Medido.
      valor <- .calcular_agregacion(
        valores, contrato$agregacion, contrato$umbral, NULL
      )
      partes[[length(partes) + 1L]] <- .data_frame_simple(
        id_medida = "",
        id_medicion = actuales$id_medicion[[primero]],
        fecha = actuales$fecha[[primero]],
        metrica = actuales$metrica[[primero]],
        metrica_especifica = actuales$metrica_especifica[[primero]],
        metrica_instanciada = actuales$metrica_instanciada[[primero]],
        dimension = actuales$dimension[[primero]],
        factor = actuales$factor[[primero]],
        orientacion = actuales$orientacion[[primero]],
        granularidad = destino,
        # El promedio de una duracion sigue siendo una duracion: rebautizarlo
        # "real" lo hacia pasar por una proporcion, y `agregar()` lo aceptaba
        # despues. Medido.
        tipo_resultado = if (identical(contrato$agregacion, "promedio") &&
                             !actuales$tipo_resultado[[primero]] %in%
                               c("booleano", "real")) {
          as.character(actuales$tipo_resultado[[primero]])
        } else "real",
        entidad = actuales$entidad[[primero]],
        atributo = if (destino == "atributo") {
          actuales$atributo[[primero]]
        } else NA_character_,
        fila = NA_integer_,
        objeto_medible = .objeto_tablero(
          actuales, i, destino, varias_entidades
        ),
        resultado = valor,
        agregacion = contrato$agregacion,
        umbral_tablero = contrato$umbral,
        universo_tablero = .universo_tablero(
          unique(actuales$granularidad)[[1L]]
        ),
        stringsAsFactors = FALSE
      )
    }
  }
  resultado <- do.call(rbind, partes)
  rownames(resultado) <- NULL
  resultado$id_medida <- .ids_medida(
    resultado$id_medicion, resultado$metrica_instanciada, "tablero-"
  )
  class(resultado) <- c("medicion", "data.frame")
  resultado
}

# La cobertura se cuenta sobre los factores DEL MARCO, asi que una medida cuyo
# par dimension-factor el marco no declara no entra en ninguna casilla: el
# objeto publicaba una fila con valor y, al lado, "se midieron 0 factores de
# este marco". Las dos cosas eran ciertas y juntas se leen como una
# contradiccion.
#
# Negarse no corresponde: declarar el marco propio y medir con las metricas de
# `lupa` es un flujo documentado -la vinieta de inicio lo hace, y su cobertura
# se satisface por `perfil_mide`, no por el par de la metrica-. Lo que faltaba
# era contar lo que queda afuera, que es lo mismo que el paquete hace en cada
# silencio que declara.
.pares_fuera_del_marco <- function(tablero, marco) {
  if (!inherits(tablero, "data.frame") || !nrow(tablero)) return(character())
  if (!inherits(marco, "marco_calidad")) return(character())
  declarados <- .clave_par_identificador(
    marco$factores$dimension, marco$factores$factor
  )
  pares <- .clave_par_identificador(tablero$dimension, tablero$factor)
  declarable <- !is.na(tablero$dimension) & !is.na(tablero$factor)
  # Una fila sin dimension tambien esta fuera del marco: no tiene casilla, y no
  # contaba en `medidos_fuera_del_marco`. Medido.
  # `paste0()` con un vector vacio devuelve UN elemento: sin la guarda de
  # `any()`, un tablero sin filas huerfanas publicaba "sin dimension: ".
  sin_casilla <- if (any(!declarable) &&
                     "metrica_instanciada" %in% names(tablero)) {
    paste0("sin dimensi\u00f3n: ", tablero$metrica_instanciada[!declarable])
  } else character()
  .identificadores_unicos(c(
    pares[declarable & !.identificadores_en(pares, declarados)], sin_casilla
  ))
}

.preparar_tablero <- function(medidas, agregaciones = NULL, umbrales = NULL,
                              marco = NULL, cobertura = NULL) {
  origen <- medidas
  cobertura_metricas <- attr(medidas, "cobertura_metricas", exact = TRUE)
  alcance_medidas <- attr(medidas, "alcance_medidas", exact = TRUE)
  desenlaces <- .desenlaces_de_objeto(medidas)
  medidas <- .validar_medidas_tablero(medidas)
  ya_agregadas <- all(!is.na(medidas$agregacion)) &&
    all(!medidas$granularidad %in% c("instanciaAtributo", "instanciaEntidad"))
  if (ya_agregadas && (!is.null(agregaciones) || !is.null(umbrales))) {
    .detener(
      "Una medici\u00f3n ya agregada conserva su agregaci\u00f3n; para cambiarla, usar las medidas de origen.",
      call. = FALSE
    )
  }
  agregada <- if (ya_agregadas) {
    medidas$umbral_tablero <- NA_real_
    # El universo es la unidad que CUENTA la proporcion -las celdas de un
    # NoNulo-, y la medicion agregada ya lo trae: recalcularlo con la
    # granularidad de la fila agregada decia "columnas", y el indice afirmaba
    # "comparables" o "no comparables" segun el camino. Medido.
    # Solo se calcula el que falta.
    calculado <- vapply(medidas$granularidad, .universo_tablero, character(1L))
    if ("universo_tablero" %in% names(medidas)) {
      falta <- is.na(medidas$universo_tablero) | !nzchar(as.character(medidas$universo_tablero))
      medidas$universo_tablero[falta] <- calculado[falta]
    } else {
      medidas$universo_tablero <- calculado
    }
    medidas
  } else {
    configuracion <- .configuracion_agregaciones(
      medidas, agregaciones, umbrales
    )
    .agregar_medidas_tablero(medidas, configuracion)
  }
  # La medicion agregada que sale de aca es la que `analizar()` evalua y
  # devuelve: lleva lo que la medicion de origen declaro, como `agregar()`.
  agregada <- .trasladar_atributos_medicion(agregada, origen)
  .armar_tablero(
    agregada, medidas, marco = marco, cobertura = cobertura,
    cobertura_metricas = cobertura_metricas, alcance_medidas = alcance_medidas,
    desenlaces = desenlaces
  )
}

# El segundo paso de `.preparar_tablero()`, separado del primero -agregar- para
# que `analizar()` pueda llegar aca con medidas que agrego metrica por metrica
# sin haber materializado nunca el detalle entero. `medidas` solo se usa para
# inferir el marco cuando no se declara.
.armar_tablero <- function(agregada, medidas, marco = NULL, cobertura = NULL,
                           cobertura_metricas = NULL, alcance_medidas = NULL,
                           desenlaces = NULL) {
  varias_entidades <- length(.identificadores_unicos(agregada$entidad)) > 1L
  objetos <- vapply(seq_len(nrow(agregada)), function(i) {
    .objeto_tablero(
      agregada, i, agregada$granularidad[[i]], varias_entidades
    )
  }, character(1L))
  tablero <- .data_frame_simple(
    componente = paste0("componente-", sprintf("%04d", seq_len(nrow(agregada)))),
    dimension = agregada$dimension,
    factor = agregada$factor,
    metrica = agregada$metrica,
    # La identidad publicada era `(metrica, objeto)` y `metrica` es el nombre
    # GENERICO: dos especializaciones de la misma generica sobre la misma columna
    # -medido: `DosDigitos@t.cod` y `Alfabetico@t.cod`- publicaban las dos filas
    # como `(Formato, cod)`, y dos entidades con la misma columna tambien. Con la
    # identidad incompleta, rehacer la celda con las claves publicadas mezclaba
    # las medidas de las dos y no reproducia ninguna: el promedio de las seis
    # daba 0,667 contra celdas de 1,0 y 0,5.
    #
    # `metrica_instanciada` sola no alcanza: en un tablero armado sobre un
    # agregado vale `agregada:ratio:Formato` para todas las filas, asi que la
    # entidad tambien se publica. Las dos mas `objeto` son la clave completa.
    metrica_instanciada = agregada$metrica_instanciada,
    entidad = agregada$entidad,
    objeto = objetos,
    valor = agregada$resultado,
    orientacion = agregada$orientacion,
    agregacion = agregada$agregacion,
    umbral = agregada$umbral_tablero,
    universo = agregada$universo_tablero,
    stringsAsFactors = FALSE
  )
  class(tablero) <- c("tablero_calidad", "data.frame")
  # La identidad publicada tiene que ser UNICA, que es lo que la documentacion
  # afirma. Las dos rutas -agrupar medidas y publicar una medicion ya agregada-
  # llegan aca, asi que la guarda va en el unico lugar por el que pasan las dos:
  # la ruta ya-agregada convertia cada fila en celda sin verificar nada, y dos
  # filas con el mismo `id_medicion`, la misma metrica instanciada, la misma
  # entidad y el mismo objeto salian como dos celdas con identidad identica y
  # valores 0,9 y 0,3 -el defecto exacto que la promesa cita como ejemplo-.
  #
  # Se rechaza nombrando el caso en vez de deduplicar: dos valores distintos para
  # la misma identidad es una contradiccion de la ENTRADA, y elegir uno seria
  # elegir por el usuario.
  clave_celda <- paste(
    .nombres_para_operar(tablero$metrica_instanciada),
    .nombres_para_operar(tablero$entidad),
    .nombres_para_operar(tablero$objeto),
    sep = "\r"
  )
  if (anyDuplicated(clave_celda)) {
    repetidas <- unique(clave_celda[duplicated(clave_celda)])
    cuales <- which(clave_celda %in% repetidas)
    .detener(
      "Dos celdas del tablero tendr\u00edan la misma identidad, y la identidad de ",
      "una celda son `metrica_instanciada`, `entidad` y `objeto`: ",
      paste0(
        "`", tablero$metrica_instanciada[cuales], "` + `",
        tablero$entidad[cuales], "` + `", tablero$objeto[cuales],
        "` (valor ", format(tablero$valor[cuales]), ")",
        collapse = "; "
      ),
      ". Revisar que las medidas provengan de una sola corrida.",
      call. = FALSE
    )
  }
  marco_elegido <- .marco_para_tablero(medidas, marco)
  fuera_del_marco <- .pares_fuera_del_marco(tablero, marco_elegido)
  cobertura_tablero <- .cobertura_para_tablero(
    tablero, cobertura, marco_elegido
  )
  attr(tablero, "cobertura") <- cobertura_tablero
  attr(tablero, "alcance") <- .alcance_tablero(
    cobertura_tablero, fuera_del_marco
  )
  attr(tablero, "pares_fuera_del_marco") <- fuera_del_marco
  attr(tablero, "marco_calidad") <- marco_elegido
  if (inherits(cobertura_metricas, "data.frame") &&
      nrow(cobertura_metricas)) {
    attr(tablero, "cobertura_metricas") <- cobertura_metricas
  }
  # El alcance parcial de una metrica -midio 3 de 4 celdas- viaja al tablero,
  # que es donde el numero se publica: `valor = 0.667` con `universo = celdas` no
  # se distingue de un 0.667 sobre las cuatro.
  if (inherits(alcance_medidas, "data.frame") && nrow(alcance_medidas)) {
    attr(tablero, "alcance_medidas") <- alcance_medidas
  }
  tablero <- .proteger_tablero_desenlaces(tablero, desenlaces)
  attr(agregada, "cobertura_tablero") <- cobertura_tablero
  attr(agregada, "marco_calidad") <- marco_elegido
  if (inherits(cobertura_metricas, "data.frame") &&
      nrow(cobertura_metricas)) {
    attr(agregada, "cobertura_metricas") <- cobertura_metricas
  }
  if (inherits(alcance_medidas, "data.frame") && nrow(alcance_medidas)) {
    attr(agregada, "alcance_medidas") <- alcance_medidas
  }
  list(tablero = tablero, medicion = agregada)
}

#' Construir un tablero de calidad
#'
#' Resume una corrida en una fila por métrica y objeto. Las métricas
#' booleanas usan `ratio` por omisión y las reales usan `promedio`; la
#' elección queda siempre en la columna `agregacion`. `ratio_umbral` sólo se
#' aplica cuando se declara también el umbral correspondiente.
#'
#' **La identidad de cada celda son tres columnas: `metrica_instanciada`,
#' `entidad` y `objeto`.** No alcanza con `metrica` y `objeto`, porque `metrica`
#' es el nombre genérico: dos tablas con una columna del mismo nombre, o dos
#' especializaciones de la misma genérica sobre la misma columna, publicarían
#' dos filas con la **misma** identidad y valores distintos, y rehacer la celda
#' con las claves publicadas mezclaría las medidas de las dos sin reproducir
#' ninguna.
#' `metrica_instanciada` sola tampoco alcanza: sobre un agregado usual vale
#' `agregada:<funcion>:<metrica>` para todas las filas, y ahí la entidad es lo
#' único que separa. En una agregación de instancias de entidad a entidad,
#' conserva además la instancia completa para que dos claves de una tabla no se
#' fundan. Cuando hay varias entidades, `objeto` además nombra la
#' tabla —`cod (tabla: t1)`—, en el mismo idioma con el que la granularidad de
#' tabla publica `(tabla: t1)`.
#'
#' Ese trío es la clave con la que se **agrupan** las medidas, y no sólo la que se
#' publica: agrupar por menos de lo que se declara como identidad funde dos cosas
#' que el objeto dice distintas. Vale también en las granularidades sin rama
#' propia —`conjuntoAtributos` entre ellas—: agrupando sólo por el objeto, dos
#' entidades con el mismo objeto saldrían como **una** celda con la entidad de
#' la primera y el promedio de las dos.
#'
#' Y la unicidad **se verifica**: si dos celdas quedaran con el mismo trío, la
#' función falla nombrando las dos y sus valores, en lugar de publicar dos filas
#' con la misma identidad. Se rechaza en vez de quedarse con una porque dos
#' valores distintos para la misma identidad es una contradicción de la entrada, y
#' elegir uno sería elegir por quien llama.
#'
#' El objeto conserva la cobertura completa del marco: factores medidos, sin
#' métrica declarada, no aplicables y fuera de alcance. [print()] muestra
#' ambos elementos para que unas pocas filas nunca se lean como cobertura total.
#'
#' Esa cobertura se cuenta sobre los factores **del marco**, así que una medida
#' cuyo par dimensión-factor el marco no declara no entra en ninguna de sus
#' casillas. Eso es legítimo —declarar el marco propio y medir con las métricas
#' de `lupa` es un flujo previsto, y la cobertura de ese marco puede satisfacerse
#' por `perfil_mide`—, pero leer «se midieron 0 factores de este marco» al lado
#' de una fila con valor parece una contradicción del objeto. Por eso el alcance
#' publica además `medidos_fuera_del_marco`, que **no** suma con las otras cuatro
#' casillas, y el atributo `pares_fuera_del_marco` los nombra.
#'
#' @param medidas Objeto creado por [medir()] (completo o con `detalle = "resumen"`), [medir_dbi()] o [agregar()]. Con un resumen, `ratio` coincide exactamente (`numerador / denominador`), no se admiten `agregaciones` ni `umbrales` propios y se rechaza si el resumen dejó métricas `no_resumible`. Un resumen recortado a algunas columnas se rechaza con clase `lupa_resumen_incompleto` y las columnas que faltan; sin `entidad_referida` el tablero trabaja y el control de lecturas de sus cuentas es `desconocido`. Las filas vacías que agrega `x[cond, ]` cuando `cond` tiene `NA` se rechazan igual: filtrar con `which()` o `subset()`.
#' @param agregaciones `NULL`, una agregación para todas las métricas, un
#'   vector con nombres de métrica instanciada o un data frame con
#'   `metrica_instanciada`, `agregacion` y, opcionalmente, `umbral`.
#' @param umbrales Vector numérico opcional con nombres de métrica
#'   instanciada. Se exige para cada `ratio_umbral` que no lo declare dentro de
#'   `agregaciones`.
#' @param marco Marco conceptual. Si se omite, usa el asociado a la medición,
#'   el marco AGESIC cuando corresponde o el conjunto de factores medidos —los
#'   tres caminos contienen lo que se publica—. Un marco declarado puede no
#'   contener los pares medidos: no se rechaza, porque informar contra la
#'   taxonomía propia es un uso previsto, pero lo que queda afuera se cuenta en
#'   `medidos_fuera_del_marco` y se nombra en `pares_fuera_del_marco`.
#' @param cobertura Cobertura opcional creada por [cobertura_analisis()].
#'
#'   **La correspondencia entre esa cobertura y `medidas` es suya, no del
#'   paquete**, igual que en [cobertura_analisis()]: el tablero cruza las dos
#'   por dimensión y factor y reescribe el estado de un factor cuando la
#'   medición lo cubre, sin verificar que las dos describan la misma tabla. Con
#'   una cobertura de otro análisis, el factor va a figurar como medido por esta
#'   corrida.
#'
#' @return Data frame S3 `tablero_calidad`. Los atributos `alcance` y
#'   `cobertura` conservan los conteos y el detalle del marco, y
#'   `pares_fuera_del_marco` nombra los pares medidos que ese marco no declara.
#'   Sobre un resumen cuyas cuentas no cierran en alguna celda (ver
#'   `estado_cuentas` en [medir()]), el atributo `cuentas` nombra esas celdas,
#'   su motivo y su diferencia, y la impresión lo muestra; sobre una
#'   consolidación (`rbind(..., prioridad = )`), cada celda lleva su `fuente` y
#'   los atributos `descartadas` y `consolidacion` viajan.
#' @export
#' @seealso [medir()], [agregar()], [indice_calidad()], [semaforo_calidad()]
#'
#' @examples
#' nucleo <- metricas_nucleo()
#' instancia <- instanciar(especializar(nucleo$NoNulo), "personas", "edad")
#' medidas <- medir(modelo(instancia), data.frame(edad = c(20, NA, 35)))
#' tablero_calidad(medidas)
tablero_calidad <- function(medidas, agregaciones = NULL, umbrales = NULL,
                            marco = NULL, cobertura = NULL) {
  if (.es_medicion_resumen(medidas)) {
    .exigir_resumen_entero(medidas, "tablero_calidad")
    return(.tablero_desde_resumen(
      medidas, agregaciones = agregaciones, umbrales = umbrales,
      marco = marco, cobertura = cobertura
    ))
  }
  if (inherits(medidas, "analisis")) {
    return(.proteger_tablero_desenlaces(
      medidas$tablero, .desenlaces_de_objeto(medidas)
    ))
  }
  .con_coberturas_frontera(
    .preparar_tablero(
      medidas, agregaciones, umbrales, marco, cobertura
    )$tablero,
    medidas
  )
}

# La cobertura de coleccion viaja PEGADA al numero, y hasta el 2026-09-05 moria
# en el primer consumidor.
#
# `agregar()` a nivel `coleccion` adjunta `cobertura_coleccion` con las tablas
# declaradas, las que entraron al numero, las que no se midieron y una
# advertencia. `NEWS.md` declara que ese es el unico nivel donde la cobertura
# viaja con el numero. Medido: una coleccion de dos tablas donde una esta vacia
# publica `0,667` -que cubre UNA de las dos- y ni `tablero_calidad()` ni
# `indice_calidad()` conservaban la pieza que lo decia.
#
# Es la misma forma que el alcance del resumen y sus lectores: declarar algo en
# un objeto que el siguiente paso descarta es, para quien lee, no declararlo.
# La cobertura de la coleccion puede estar en el atributo directo o, cuando el
# numero SUBIO de nivel -a organizacion o mas arriba-, heredada adentro de
# `cobertura_de_partes`. Los consumidores leian solo el atributo directo, asi que
# un numero de organizacion publicaba su tablero, su indice y su informe SIN la
# declaracion de que una de dos tablas quedo afuera, aunque el objeto la trajera.
# `NEWS.md` dice que «la cobertura de una parte incompleta ya no se pierde al
# subir de nivel»; se perdia en el consumidor, no en `agregar()`.
#
# Y pueden ser VARIAS: un organismo de dos colecciones, o dos colecciones
# unidas con `rbind()`. Se leia una sola -la primera- y la tabla que no habia
# entrado en la segunda no aparecia en el tablero, el indice ni el informe.
# Ahora se reunen en una: todas las tablas declaradas, las que entraron, las que
# no, y el motivo de cada una con su coleccion. Medido.
.cobertura_coleccion_de <- function(x) {
  .cobertura_frontera_de(x, "cobertura_coleccion")
}

# Las cuatro coberturas de frontera, con UN lector. Se leia solo la de la
# coleccion: `cobertura_organizacion` y las de los dos conjuntos no
# llegaban al informe ni a `print()`, y como una organizacion hereda en
# `cobertura_de_partes` las coberturas de las colecciones que SI entraron, el
# informe de un organismo con una coleccion sin medir publicaba "4 de 4 tablas,
# ninguna sin medir": lo no medido como medido. `?agregar` promete que el
# tablero, el indice, el informe, `evaluar()` e `historico_calidad()` las
# publican TODAS, y el historico del mismo objeto ya la registraba. Medido.
#
# Cada nivel nombra sus campos -la coleccion cuenta tablas; los otros, partes- y
# se lee igual: el atributo directo y las guardadas en `cobertura_de_partes` con
# ese nombre, sin repetidas y, si son varias, reunidas en una. Los nombres son
# los de `.ATRIBUTOS_COBERTURA_FRONTERA`, y un nivel nuevo sin su entrada aca se
# rechaza al leerlo en lugar de callarse.
.NIVELES_COBERTURA_FRONTERA <- list(
  cobertura_coleccion = list(
    titulo = "Cobertura de la colecci\u00f3n",
    parte = "tabla", partes = "tablas", Partes = "Tablas",
    campos = c(
      nombre = "coleccion", declaradas = "tablas_declaradas",
      en_el_numero = "tablas_en_el_numero", sin_medir = "tablas_sin_medir"
    )
  ),
  cobertura_conjunto_colecciones = list(
    titulo = "Cobertura del conjunto de colecciones",
    parte = "coleccion", partes = "colecciones", Partes = "Colecciones",
    campos = c(
      nombre = "conjunto", declaradas = "declaradas",
      en_el_numero = "en_el_numero", sin_medir = "sin_medir"
    )
  ),
  cobertura_organizacion = list(
    titulo = "Cobertura de la organizaci\u00f3n",
    parte = "coleccion", partes = "colecciones", Partes = "Colecciones",
    campos = c(
      nombre = "conjunto", declaradas = "declaradas",
      en_el_numero = "en_el_numero", sin_medir = "sin_medir"
    )
  ),
  cobertura_conjunto_organizaciones = list(
    titulo = "Cobertura del conjunto de organizaciones",
    parte = "organizacion", partes = "organizaciones", Partes = "Organizaciones",
    campos = c(
      nombre = "conjunto", declaradas = "declaradas",
      en_el_numero = "en_el_numero", sin_medir = "sin_medir"
    )
  )
)

.nivel_cobertura_frontera <- function(atributo) {
  nivel <- .NIVELES_COBERTURA_FRONTERA[[atributo]]
  if (is.null(nivel)) {
    .detener(
      "La cobertura de frontera `", atributo, "` no tiene lector: falta su ",
      "entrada en `.NIVELES_COBERTURA_FRONTERA`.", call. = FALSE
    )
  }
  nivel
}

.cobertura_frontera_de <- function(x, atributo) {
  directa <- attr(x, atributo, exact = TRUE)
  partes <- attr(x, "cobertura_de_partes", exact = TRUE)
  todas <- c(
    if (!is.null(directa)) list(directa),
    if (length(partes)) unname(partes[names(partes) %in% atributo])
  )
  todas <- .coberturas_sin_repetir(todas)
  if (!length(todas)) return(NULL)
  if (length(todas) == 1L) return(todas[[1L]])
  .unir_coberturas_frontera(todas, atributo)
}

# Todas las de un objeto, por nivel, en el orden de `.ATRIBUTOS_COBERTURA_FRONTERA`.
.coberturas_frontera_de <- function(x) {
  todas <- lapply(.ATRIBUTOS_COBERTURA_FRONTERA, function(atributo) {
    .nivel_cobertura_frontera(atributo)
    .cobertura_frontera_de(x, atributo)
  })
  names(todas) <- .ATRIBUTOS_COBERTURA_FRONTERA
  Filter(Negate(is.null), todas)
}

.unir_coberturas_frontera <- function(coberturas, atributo) {
  campos <- .nivel_cobertura_frontera(atributo)$campos
  campo <- function(nombre) lapply(coberturas, `[[`, nombre)
  nombres <- vapply(coberturas, function(cc) {
    nombre <- cc[[campos[["nombre"]]]]
    if (is.null(nombre) || !length(nombre)) NA_character_ else as.character(nombre[[1L]])
  }, character(1L))
  contar <- function(nombre) {
    sum(vapply(campo(nombre), function(v) {
      if (length(v)) as.numeric(v[[1L]]) else 0
    }, numeric(1L)))
  }
  declaradas <- contar(campos[["declaradas"]])
  en_el_numero <- contar(campos[["en_el_numero"]])
  sin_medir <- unlist(campo(campos[["sin_medir"]]), use.names = FALSE)
  motivos <- unlist(lapply(coberturas, function(cc) {
    partes <- cc[[campos[["sin_medir"]]]]
    if (!length(partes)) return(character())
    motivo <- if (length(cc$motivo_sin_medir) == length(partes)) {
      as.character(cc$motivo_sin_medir)
    } else rep("", length(partes))
    paste0(.etiqueta_cobertura_parte(atributo, cc, inicial = TRUE), ": ", motivo)
  }), use.names = FALSE)
  advertencias <- unique(unlist(campo("advertencia"), use.names = FALSE))
  salida <- list()
  salida[[campos[["nombre"]]]] <- paste(nombres, collapse = ", ")
  if (identical(atributo, "cobertura_coleccion")) salida$colecciones <- nombres
  salida[[campos[["declaradas"]]]] <- declaradas
  salida[[campos[["en_el_numero"]]]] <- en_el_numero
  salida[[campos[["sin_medir"]]]] <- as.character(sin_medir)
  salida$motivo_sin_medir <- as.character(motivos)
  salida$cobertura <- if (declaradas > 0) en_el_numero / declaradas else NA_real_
  salida$advertencia <- paste(advertencias, collapse = " ")
  # Lo que cada parte declara de mas -que entro con peso cero, que venia
  # incompleta- tambien se reune: la advertencia lo cuenta y esto lo nombra.
  for (extra in c("partes_con_peso_cero", "partes_incompletas")) {
    valores <- unique(as.character(unlist(campo(extra), use.names = FALSE)))
    if (length(valores)) salida[[extra]] <- valores
  }
  salida
}

.con_coberturas_frontera <- function(salida, origen) {
  coberturas <- .coberturas_frontera_de(origen)
  for (atributo in names(coberturas)) {
    attr(salida, atributo) <- coberturas[[atributo]]
  }
  salida
}

# Lo que cada nivel publica, como pares etiqueta-valor: la impresion y el
# informe lo leen de aca, asi que dicen lo mismo.
.resumen_cobertura_frontera <- function(cc, atributo) {
  nivel <- .nivel_cobertura_frontera(atributo)
  campos <- nivel$campos
  uno <- function(v) if (length(v)) as.character(v[[1L]]) else NA_character_
  sin_medir <- as.character(cc[[campos[["sin_medir"]]]])
  salida <- c(
    declaradas = uno(cc[[campos[["declaradas"]]]]),
    en_el_numero = uno(cc[[campos[["en_el_numero"]]]]),
    sin_medir = if (length(sin_medir)) paste(sin_medir, collapse = ", ") else "ninguna"
  )
  for (extra in c("partes_con_peso_cero", "partes_incompletas")) {
    valores <- as.character(cc[[extra]])
    if (length(valores)) salida[[extra]] <- paste(valores, collapse = ", ")
  }
  salida
}

# El motivo de cada parte que quedo afuera: el nombre solo dice QUE falta, no
# por que, y una tabla que no existe y una tabla vacia no son el mismo problema.
.detalle_cobertura_frontera <- function(cc, atributo) {
  nivel <- .nivel_cobertura_frontera(atributo)
  sin_medir <- as.character(cc[[nivel$campos[["sin_medir"]]]])
  motivos <- cc$motivo_sin_medir
  if (!length(sin_medir) || length(motivos) != length(sin_medir)) return(NULL)
  detalle <- data.frame(
    parte = sin_medir, motivo = as.character(motivos), stringsAsFactors = FALSE
  )
  names(detalle)[[1L]] <- nivel$parte
  detalle
}

# Imprimir las coberturas de frontera. Vive en un solo lugar porque la hacen
# falta cuatro objetos -la medicion, la evaluacion, el tablero y el indice- y
# escribir la misma regla dos veces es de donde salieron la mitad de los
# defectos de este paquete.
.imprimir_coberturas_frontera <- function(x) {
  coberturas <- .coberturas_frontera_de(x)
  for (atributo in names(coberturas)) {
    .imprimir_cobertura_frontera(coberturas[[atributo]], atributo)
  }
  invisible(NULL)
}

.imprimir_cobertura_frontera <- function(cc, atributo) {
  if (is.null(cc)) return(invisible(NULL))
  nivel <- .nivel_cobertura_frontera(atributo)
  resumen <- .resumen_cobertura_frontera(cc, atributo)
  cli::cli_h2(.cli_literal(nivel$titulo))
  etiquetas <- stats::setNames(
    resumen[c("declaradas", "sin_medir", "en_el_numero")],
    c(paste(nivel$Partes, "declaradas"), "Sin medir",
      .texto_celda_publicada("En el n\u00famero"))
  )
  if (!is.na(resumen["partes_con_peso_cero"])) {
    etiquetas <- c(etiquetas, "Con peso cero" = resumen[["partes_con_peso_cero"]])
  }
  if (!is.na(resumen["partes_incompletas"])) {
    etiquetas <- c(etiquetas, "Partes incompletas" = resumen[["partes_incompletas"]])
  }
  cli::cli_dl(.cli_literal(etiquetas))
  detalle <- .detalle_cobertura_frontera(cc, atributo)
  if (!is.null(detalle)) .print_data_frame_bytes(detalle, row.names = FALSE)
  if (!is.null(cc$advertencia)) cli::cli_alert_warning(.cli_literal(cc$advertencia))
  invisible(NULL)
}

#' @export
print.tablero_calidad <- function(x, ...) {
  original <- x
  x <- .marcar_objeto_para_exhibir(x)
  cli::cli_h1("Tablero de calidad")
  visible <- .proteger_tablero_desenlaces(x, .desenlaces_de_objeto(x))
  .print_data_frame_bytes(visible, row.names = FALSE)
  alcance <- attr(x, "alcance", exact = TRUE)
  if (inherits(alcance, "data.frame") && nrow(alcance)) {
    cli::cli_h2("Alcance del marco")
    .print_data_frame_bytes(alcance, row.names = FALSE)
  }
  fuera_del_marco <- attr(x, "pares_fuera_del_marco", exact = TRUE)
  if (length(fuera_del_marco)) {
    cli::cli_alert_warning(.cli_literal(paste0(
      length(fuera_del_marco),
      if (length(fuera_del_marco) == 1L) {
        " par dimensi\u00f3n-factor medido no est\u00e1 declarado en este marco"
      } else {
        " pares dimensi\u00f3n-factor medidos no est\u00e1n declarados en este marco"
      },
      ": ", paste(.texto_publicable(fuera_del_marco), collapse = ", "),
      ". No entran en la cobertura de arriba."
    )))
  }
  cobertura_metricas <- attr(x, "cobertura_metricas", exact = TRUE)
  if (inherits(cobertura_metricas, "data.frame") &&
      nrow(cobertura_metricas)) {
    cli::cli_h2("Cobertura de m\u00e9tricas")
    .print_data_frame_bytes(cobertura_metricas, row.names = FALSE)
  }
  alcance_medidas <- attr(x, "alcance_medidas", exact = TRUE)
  if (inherits(alcance_medidas, "data.frame") && nrow(alcance_medidas)) {
    cli::cli_h2("Alcance de las medidas")
    .print_data_frame_bytes(alcance_medidas, row.names = FALSE)
  }
  # El tablero LLEVA la cobertura de la coleccion como atributo y su impresion la
  # tiraba: quien lo mira en pantalla no veia que el numero se calculo sobre una
  # parte de las tablas declaradas. El indice ya la imprimia; eran dos capas del
  # mismo paquete contestando distinto a la misma pregunta.
  .imprimir_coberturas_frontera(x)
  .imprimir_cuentas_y_consolidacion(x)
  invisible(original)
}

# Un nombre que solo difiere en la forma -la tilde compuesta o separada, la
# caja- se compara por sus bytes, y el mensaje lo imprimia identico a lo
# declarado. La pista vive en un solo lugar: el validador de `agregar()` no la
# tenia, y su ayuda decia "igual que en `indice_calidad()`".
.pista_forma_distinta <- function(faltan, sobran) {
  if (!length(faltan) || !length(sobran)) return("")
  plegar <- function(v) tryCatch(.plegar_para_comparar(v), error = function(e) v)
  if (!any(plegar(faltan) %in% plegar(sobran))) return("")
  paste0(
    " Hay un nombre declarado que se ve igual pero se escribe distinto -la ",
    "tilde compuesta o separada, o la caja-: los nombres se comparan por ",
    "sus bytes."
  )
}

.validar_pesos_indice <- function(pesos, esperados, etiqueta = "pesos") {
  if (!is.numeric(pesos) || !length(pesos) || is.null(names(pesos)) ||
      anyNA(names(pesos)) || any(!nzchar(names(pesos))) ||
      anyDuplicated(.nombres_para_operar(names(pesos)))) {
    .detener("`", etiqueta, "` debe ser num\u00e9rico y tener nombres \u00fanicos.",
         call. = FALSE)
  }
  if (anyNA(pesos) || any(!is.finite(pesos)) || any(pesos < 0 | pesos > 1)) {
    .detener("`", etiqueta, "` debe contener valores en [0, 1].", call. = FALSE)
  }
  faltan <- .identificadores_setdiff(esperados, names(pesos))
  sobran <- .identificadores_setdiff(names(pesos), esperados)
  # Un nombre que solo difiere en la forma -la tilde compuesta o separada, la
  # caja- se compara por sus bytes, como en todo el paquete, y el mensaje lo
  # imprimia identico a lo declarado. Medido. Se dice.
  if (length(faltan) && length(sobran)) {
    plegar <- function(v) tryCatch(.plegar_para_comparar(v), error = function(e) v)
    parecidos <- faltan[plegar(faltan) %in% plegar(sobran)]
    if (length(parecidos)) {
      .detener(
        "Faltan ", etiqueta, " para: ", paste(parecidos, collapse = ", "), ".",
        .pista_forma_distinta(faltan, sobran), call. = FALSE
      )
    }
  }
  if (length(faltan)) {
    .detener("Faltan ", etiqueta, " para: ", paste(faltan, collapse = ", "), ".",
         call. = FALSE)
  }
  if (length(sobran)) {
    .detener("Sobran ", etiqueta, " para: ", paste(sobran, collapse = ", "), ".",
         call. = FALSE)
  }
  if (abs(sum(pesos) - 1) > sqrt(.Machine$double.eps)) {
    .detener("Los ", etiqueta, " deben sumar uno.", call. = FALSE)
  }
  pesos[.indice_identificador(esperados, names(pesos))]
}

.pesos_internos_indice <- function(componentes, pesos_internos) {
  claves_dimension <- .nombres_para_operar(componentes$dimension)
  conteos <- table(.factor_por_bytes(claves_dimension))
  claves_multiples <- names(conteos)[conteos > 1L]
  multiples <- componentes$dimension[
    match(claves_multiples, claves_dimension)
  ]
  resultado <- stats::setNames(rep(1, nrow(componentes)), componentes$componente)
  if (!length(multiples)) {
    if (!is.null(pesos_internos)) {
      .detener(
        "Sobran pesos_internos: ninguna dimensi\u00f3n requiere combinaci\u00f3n interna.",
        call. = FALSE
      )
    }
    return(resultado)
  }
  requeridos <- componentes$componente[
    .identificadores_en(componentes$dimension, multiples)
  ]
  if (is.null(pesos_internos)) {
    .detener(
      "Las dimensiones con varios componentes requieren `pesos_internos`: ",
      paste(multiples, collapse = ", "), ".", call. = FALSE
    )
  }
  if (!is.numeric(pesos_internos) || is.null(names(pesos_internos)) ||
      anyNA(pesos_internos) || any(!is.finite(pesos_internos)) ||
      any(pesos_internos < 0 | pesos_internos > 1) ||
      any(!nzchar(names(pesos_internos))) ||
      anyDuplicated(.nombres_para_operar(names(pesos_internos)))) {
    .detener("`pesos_internos` debe tener nombres \u00fanicos y valores en [0, 1].",
         call. = FALSE)
  }
  faltan <- .identificadores_setdiff(requeridos, names(pesos_internos))
  sobran <- .identificadores_setdiff(names(pesos_internos), requeridos)
  if (length(faltan)) {
    .detener("Faltan pesos_internos para: ", paste(faltan, collapse = ", "), ".",
         call. = FALSE)
  }
  if (length(sobran)) {
    .detener("Sobran pesos_internos para: ", paste(sobran, collapse = ", "), ".",
         call. = FALSE)
  }
  resultado[.indice_identificador(requeridos, names(resultado))] <-
    pesos_internos[.indice_identificador(requeridos, names(pesos_internos))]
  for (dimension in multiples) {
    componentes_dimension <- componentes$componente[
      .identificadores_en(componentes$dimension, dimension)
    ]
    indices_componentes <- .indice_identificador(
      componentes_dimension, names(resultado)
    )
    if (abs(sum(resultado[indices_componentes]) - 1) > sqrt(.Machine$double.eps)) {
      .detener("Los pesos_internos de ", dimension, " deben sumar uno.",
           call. = FALSE)
    }
  }
  resultado
}

.cobertura_indice <- function(tablero, componentes,
                              cobertura_metricas = NULL) {
  cobertura <- attr(tablero, "cobertura", exact = TRUE)
  total <- if (inherits(cobertura, "data.frame")) nrow(cobertura) else 0L
  pares <- componentes[c("dimension", "factor")]
  pares <- pares[!duplicated(.clave_par_identificador(
    pares$dimension, pares$factor
  )), , drop = FALSE]
  nombres <- if (nrow(pares)) {
    paste(pares$dimension, pares$factor, sep = " / ")
  } else character()
  no_medidas <- if (inherits(cobertura_metricas, "data.frame") &&
                    nrow(cobertura_metricas) &&
                    "metrica_instanciada" %in% names(cobertura_metricas)) {
    as.character(cobertura_metricas$metrica_instanciada)
  } else character()
  data.frame(
    factores_marco = total,
    factores_en_indice = nrow(pares),
    factores = paste(nombres, collapse = "; "),
    metricas_no_medidas = paste(no_medidas, collapse = "; "),
    stringsAsFactors = FALSE
  )
}

.nuevo_indice_sin_componentes <- function(tablero, motivo = NULL) {
  excluidas <- tablero[tablero$orientacion == "no_aplica", , drop = FALSE]
  cobertura_metricas <- attr(tablero, "cobertura_metricas", exact = TRUE)
  motivo <- if (is.null(motivo)) paste0(
    "No hay \u00edndice: todas las m\u00e9tricas tienen orientaci\u00f3n ",
    "'no_aplica' y no representan proporciones."
  ) else motivo
  resultado <- list(
    valor = NA_real_, cobertura = .cobertura_indice(
      tablero, tablero[0, ], cobertura_metricas
    ),
    cobertura_metricas = if (inherits(cobertura_metricas, "data.frame")) {
      cobertura_metricas
    } else data.frame(stringsAsFactors = FALSE),
    pesos = numeric(), pesos_internos = numeric(), componentes = tablero[0, ],
    dimensiones = data.frame(), invertidas = tablero[0, ],
    excluidas = excluidas, nivel_pesos = "dimensi\u00f3n",
    # El indice SIN componentes perdia la cobertura de la coleccion entera: el
    # numero sale `NA` -eso esta bien, no hay nada que combinar- pero la
    # declaracion de que una de dos tablas quedo afuera se tiraba, y es
    # justamente cuando mas falta hace. Viaja en el tablero como atributo.
    cobertura_coleccion = .cobertura_coleccion_de(tablero),
    combinacion_interna = "No hubo componentes combinables.",
    advertencia_universos = .advertencia_universos(tablero[0, ]),
    motivo = motivo,
    tablero = tablero
  )
  class(resultado) <- "indice_calidad"
  # Y tambien como atributo, no solo como elemento de la lista: `tablero_calidad()`
  # la conserva como atributo, asi que un consumidor generico que lea
  # `attr(x, "cobertura_coleccion")` -el mismo que funciona con el tablero- la
  # perdia al llegar al indice, que es el ultimo consumidor. La declaracion viaja
  # por las dos vias, que es lo que costaba cero y evitaba el agujero. Y las
  # cuatro coberturas de frontera, no solo la de la coleccion.
  .con_coberturas_frontera(resultado, tablero)
}

#' Calcular un índice de calidad declarado por el usuario
#'
#' Sin `pesos`, devuelve [tablero_calidad()] y nunca un puntaje. Con pesos
#' nombrados por dimensión, transforma las métricas de defecto como
#' `1 - valor`, excluye las de orientación `no_aplica` y conserva cada paso.
#'
#' Cuando una dimensión contiene varios componentes, `pesos_internos` debe
#' declarar una ponderación completa que sume uno dentro de esa dimensión.
#' No existe un promedio interno por omisión. El resultado conserva el tablero,
#' ambas capas de pesos, las inversiones, las exclusiones, los universos y la
#' cobertura del marco.
#'
#' Una métrica sin dimensión no entra al índice: se excluye con su motivo, como
#' las de orientación `no_aplica` y las cifras cuyas cuentas no cierran o son
#' parciales (el atributo `cuentas` del tablero): una cifra que no representa la
#' tabla no se combina. Un peso para una dimensión cuyas métricas se excluyeron
#' se rechaza diciéndolo.
#'
#' `advertencia_universos` **se calcula de los universos que el propio objeto
#' publica**, no es un texto fijo. Con un solo universo lo nombra y dice que las
#' unidades son comparables; con varios dice cuántos son y nombra, por universo,
#' qué componentes caen en cada uno; sin componentes no afirma nada sobre
#' universos. Así no afirma «salen de universos distintos» cuando los tres
#' componentes publican `universo = "celdas"` —una afirmación que el mismo
#' objeto desmentiría en su columna `universo`—, y nombra los componentes, que
#' es justamente lo que promete declarar.
#'
#' @param medidas Medición (completa o `medicion_resumen` de [medir()] / [medir_dbi()]), tablero o análisis de `lupa`. Un resumen recortado a algunas columnas se rechaza como en [tablero_calidad()].
#' @param pesos Vector numérico nombrado por dimensión, en `[0, 1]` y con
#'   suma uno. Si se omite, se devuelve el tablero.
#' @param pesos_internos Vector opcional nombrado por `componente`; es
#'   obligatorio para cada dimensión con más de una fila incluida.
#' @param ... Argumentos enviados a [tablero_calidad()] cuando `medidas` no es
#'   ya un tablero o análisis.
#'
#' @return Sin pesos, un `tablero_calidad`. Con pesos, un objeto S3
#'   `indice_calidad` que nunca se imprime como un número aislado.
#' @export
#' @seealso [tablero_calidad()], [semaforo_calidad()]
#'
#' @examples
#' nucleo <- metricas_nucleo()
#' instancias <- list(
#'   instanciar(especializar(nucleo$NoNulo), "padron", "codigo"),
#'   instanciar(especializar(nucleo$EntidadDuplicada), "padron")
#' )
#' medidas <- medir(modelo(instancias), data.frame(codigo = c("A", "B", "B")))
#' indice_calidad(medidas)
#' # Pesos propios de este ejemplo, no del paquete:
#' indice_calidad(
#'   medidas,
#'   pesos = c(Completitud = 0.6, Unicidad = 0.4)
#' )
indice_calidad <- function(medidas, pesos, pesos_internos = NULL, ...) {
  # El indice hereda la cobertura de coleccion de lo que recibe -sea el objeto
  # de `agregar()` o un tablero que ya la traiga-. Ver
  # `.con_coberturas_frontera()`: la pieza que dice sobre cuantas tablas de la
  # coleccion se calculo el numero tiene que llegar hasta el ultimo consumidor.
  cobertura_coleccion <- .cobertura_coleccion_de(medidas)
  if (.es_medicion_resumen(medidas)) .exigir_resumen_entero(medidas, "indice_calidad")
  tablero <- if (inherits(medidas, "analisis")) {
    tablero_calidad(medidas)
  } else if (inherits(medidas, "tablero_calidad")) {
    .proteger_tablero_desenlaces(medidas, .desenlaces_de_objeto(medidas))
  } else {
    tablero_calidad(medidas, ...)
  }
  tablero <- .con_coberturas_frontera(tablero, medidas)
  if (missing(pesos) || is.null(pesos)) return(tablero)
  cobertura_metricas <- attr(tablero, "cobertura_metricas", exact = TRUE)
  # Una metrica sin dimension no entra: el indice combina dimensiones, y pedia
  # "Faltan pesos para: NA", un nombre que su propia validacion prohibe.
  # Medido. Se excluye y se dice por que, como la no_aplica.
  sin_dimension <- is.na(tablero$dimension) | !nzchar(as.character(tablero$dimension))
  # Una cifra cuyas cuentas no cierran, o calculada sobre una parte, no
  # representa la tabla y no se combina: se excluye con su motivo, como la
  # no_aplica.
  cuentas <- attr(tablero, "cuentas", exact = TRUE)
  sin_cierre <- if (inherits(cuentas, "data.frame") && nrow(cuentas)) {
    tablero$componente %in% cuentas$componente
  } else {
    rep(FALSE, nrow(tablero))
  }
  componentes <- tablero[tablero$orientacion != "no_aplica" & !sin_dimension &
                           !sin_cierre, , drop = FALSE]
  if (!nrow(componentes)) {
    motivo <- if (!nrow(tablero)) paste0(
      "No hay \u00edndice: no hubo mediciones combinables para esta corrida. ",
      "La cobertura conserva qu\u00e9 qued\u00f3 sin medir."
    ) else NULL
    return(.nuevo_indice_sin_componentes(tablero, motivo))
  }
  if (!is.numeric(componentes$valor)) {
    return(.nuevo_indice_sin_componentes(
      tablero,
      "No hay \u00edndice: una medida declarada para suprimir no puede publicarse ni combinarse."
    ))
  }
  dimensiones <- .identificadores_unicos(componentes$dimension)
  # Un peso para una dimension cuyas metricas se excluyeron se dice asi, y no
  # como un peso que sobra sin razon. Medido.
  excluidas_dimension <- .identificadores_setdiff(
    .identificadores_unicos(tablero$dimension[!sin_dimension]), dimensiones
  )
  if (!is.null(names(pesos))) {
    pesos_excluidos <- names(pesos)[.identificadores_en(names(pesos), excluidas_dimension)]
    por_cuentas <- .identificadores_unicos(tablero$dimension[sin_cierre & !sin_dimension])
    solo_cuentas <- pesos_excluidos[.identificadores_en(pesos_excluidos, por_cuentas)]
    if (length(solo_cuentas)) {
      .detener(
        "Sobran pesos para: ", paste(solo_cuentas, collapse = ", "),
        ". Las cuentas de sus cifras no cierran o son parciales, y el ",
        "\u00edndice no combina una cifra que no representa la tabla. El detalle ",
        "est\u00e1 en `attr(tablero, \"cuentas\")`.", call. = FALSE
      )
    }
    if (length(pesos_excluidos)) {
      .detener(
        "Sobran pesos para: ", paste(pesos_excluidos, collapse = ", "),
        ". Sus m\u00e9tricas tienen orientaci\u00f3n no_aplica y el \u00edndice las ",
        "excluye: no hay valor que pesar.", call. = FALSE
      )
    }
  }
  pesos <- .validar_pesos_indice(pesos, dimensiones)
  internos <- .pesos_internos_indice(componentes, pesos_internos)
  componentes$transformacion <- ifelse(
    componentes$orientacion == "defecto", "1 - valor", "valor"
  )
  componentes$valor_indice <- ifelse(
    componentes$orientacion == "defecto",
    1 - componentes$valor, componentes$valor
  )
  componentes$peso_interno <- unname(internos[componentes$componente])
  resumen <- lapply(dimensiones, function(dimension) {
    filas <- .identificadores_en(componentes$dimension, dimension)
    valor <- sum(
      componentes$valor_indice[filas] * componentes$peso_interno[filas]
    )
    indice_peso <- .indice_identificador(dimension, names(pesos))
    peso <- unname(pesos[[indice_peso]])
    data.frame(
      dimension = dimension, valor = valor,
      peso = peso,
      aporte = valor * peso,
      combinacion_interna = if (sum(filas) == 1L) {
        "un componente; sin paso intermedio"
      } else {
        "promedio ponderado con pesos_internos declarados"
      },
      stringsAsFactors = FALSE
    )
  })
  resumen <- do.call(rbind, resumen)
  rownames(resumen) <- NULL
  excluidas <- tablero[tablero$orientacion == "no_aplica" | sin_dimension |
                         sin_cierre, , drop = FALSE]
  if (nrow(excluidas)) {
    sin_dim_excluida <- is.na(excluidas$dimension) |
      !nzchar(as.character(excluidas$dimension))
    por_cuentas <- excluidas$componente %in% tablero$componente[sin_cierre]
    excluidas$motivo_exclusion <- ifelse(
      sin_dim_excluida,
      "sin dimensi\u00f3n declarada: el \u00edndice combina dimensiones",
      ifelse(
        excluidas$orientacion == "no_aplica",
        "orientaci\u00f3n no_aplica: el valor no es una proporci\u00f3n combinable",
        "las cuentas de la cifra no cierran o son parciales: no representa la tabla"
      )
    )
    excluidas$motivo_exclusion[por_cuentas & !sin_dim_excluida &
                                 excluidas$orientacion != "no_aplica"] <-
      "las cuentas de la cifra no cierran o son parciales: no representa la tabla"
  }
  invertidas <- componentes[
    componentes$orientacion == "defecto", , drop = FALSE
  ]
  resultado <- list(
    valor = sum(resumen$aporte),
    cobertura = .cobertura_indice(tablero, componentes, cobertura_metricas),
    cobertura_metricas = if (inherits(cobertura_metricas, "data.frame")) {
      cobertura_metricas
    } else data.frame(stringsAsFactors = FALSE),
    pesos = pesos,
    pesos_internos = internos,
    componentes = componentes,
    dimensiones = resumen,
    invertidas = invertidas,
    excluidas = excluidas,
    nivel_pesos = "dimensi\u00f3n",
    combinacion_interna = paste0(
      "Dentro de cada dimensi\u00f3n se usa un solo componente o los ",
      "pesos_internos declarados; entre dimensiones se usan `pesos`."
    ),
    advertencia_universos = .advertencia_universos(componentes),
    motivo = NULL,
    # La cobertura de la coleccion viaja hasta aca: el indice publica un solo
    # numero, y decir sobre cuantas de las tablas declaradas se calculo es la
    # unica forma de que ese numero se pueda leer.
    cobertura_coleccion = cobertura_coleccion,
    tablero = tablero
  )
  class(resultado) <- "indice_calidad"
  # Y tambien como atributo, no solo como elemento de la lista: `tablero_calidad()`
  # la conserva como atributo, asi que un consumidor generico que lea
  # `attr(x, "cobertura_coleccion")` -el mismo que funciona con el tablero- la
  # perdia al llegar al indice, que es el ultimo consumidor. La declaracion viaja
  # por las dos vias, que es lo que costaba cero y evitaba el agujero. Y las
  # cuatro coberturas de frontera, no solo la de la coleccion.
  .con_coberturas_frontera(resultado, tablero)
}

#' @export
print.indice_calidad <- function(x, ...) {
  .validar_objeto_lupa(x, "indice_calidad", character(), "indice_calidad()")
  original <- x
  x <- .marcar_objeto_para_exhibir(x)
  cli::cli_h1("\u00cdndice de calidad declarado")
  if (is.na(x$valor)) {
    cli::cli_alert_warning(.cli_literal(x$motivo))
  } else {
    cli::cli_dl(.cli_literal(c("Valor" = format(x$valor, digits = 6))))
  }
  cli::cli_h2("Cobertura del \u00edndice")
  .print_data_frame_bytes(x$cobertura, row.names = FALSE)
  if (inherits(x$cobertura_metricas, "data.frame") &&
      nrow(x$cobertura_metricas)) {
    cli::cli_h2("Cobertura de m\u00e9tricas")
    .print_data_frame_bytes(x$cobertura_metricas, row.names = FALSE)
  }
  # Sobre cuantas tablas de la coleccion declarada se calculo este numero. Se
  # imprime porque un indice es UN numero: si la cobertura vive solo en un
  # atributo, quien lo lee en pantalla no la ve. La misma regla la usa el
  # tablero, asi que vive en un solo lugar.
  .imprimir_coberturas_frontera(x)
  if (inherits(x$tablero, "data.frame")) .imprimir_consolidacion(x$tablero)
  if (nrow(x$dimensiones)) {
    cli::cli_h2("Dimensiones, pesos y aportes")
    .print_data_frame_bytes(x$dimensiones, row.names = FALSE)
  }
  if (nrow(x$invertidas)) {
    cli::cli_h2("Componentes de defecto invertidos")
    .print_data_frame_bytes(x$invertidas, row.names = FALSE)
  }
  if (nrow(x$excluidas)) {
    cli::cli_h2("Componentes excluidos")
    .print_data_frame_bytes(x$excluidas, row.names = FALSE)
  }
  cli::cli_alert_info(.cli_literal(x$combinacion_interna))
  # El icono sigue al contenido: con un solo universo el texto no advierte nada,
  # dice que las unidades son comparables. Imprimirlo como advertencia leia como
  # un problema donde no hay ninguno, que es la otra mitad del texto fijo.
  universos_distintos <- length(unique(
    as.character(x$componentes$universo)[!is.na(x$componentes$universo)]
  )) > 1L
  if (universos_distintos) {
    cli::cli_alert_warning(.cli_literal(x$advertencia_universos))
  } else {
    cli::cli_alert_info(.cli_literal(x$advertencia_universos))
  }
  invisible(original)
}
