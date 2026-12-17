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
  stats::setNames(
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
  efectos <- stats::setNames(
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

# Los centinelas declarados en un `integer64`, con la comparacion del resumen
# (`.resumen_integer64()`): el texto exacto del entero contra el del centinela.
# Un centinela declarado como `integer64` conserva sus cifras exactas en el
# atributo `exactos` (`.normalizar_sentinelas_numericos()`): por encima de 2^53
# el doble lo redondea -`99999999999999999` es `1e17`- y comparar contra el
# doble no reconocia la celda que el usuario declaro.
.mascara_sentinelas_integer64 <- function(x, declarados) {
  if (!length(declarados)) return(rep(FALSE, length(x)))
  exactos <- attr(declarados, "exactos", exact = TRUE)
  identidades <- .texto_identidad(declarados)
  if (length(exactos) == length(declarados)) {
    identidades[!is.na(exactos)] <- exactos[!is.na(exactos)]
  }
  !is.na(x) & .texto_identidad(x) %in% identidades
}

# `.centinela_ausencia()` con centinelas declarados como `integer64`: cada uno
# se compara en `integer64`, por sus cifras exactas, nunca a traves del doble
# que lo redondea. Con una columna `integer64`, por las cifras de la celda; con
# una columna de dobles, solo si el centinela es un doble exacto. Los
# centinelas declarados como doble siguen la regla de siempre.
.centinela_ausencia_exacta <- function(x, numeros_na, numero, exactitud) {
  exactos <- exactitud$exactos
  dobles <- is.na(exactos)
  identidad <- rep(NA_integer_, length(numero))
  if (any(dobles)) {
    propios <- which(dobles)
    identidad <- propios[match(numero, numeros_na[propios])]
  }
  if (inherits(x, "integer64") && .bit64_disponible()) {
    textos <- bit64::as.character.integer64(x)
    if (any(dobles)) {
      # Un doble declarado confirma con su propio texto entero, como antes.
      candidatas <- which(!is.na(identidad))
      if (length(candidatas)) {
        referencias <- numeros_na[identidad[candidatas]]
        iguales <- referencias == trunc(referencias) &
          textos[candidatas] == bit64::as.character.integer64(
            suppressWarnings(bit64::as.integer64(referencias))
          )
        identidad[candidatas[!(iguales %in% TRUE)]] <- NA_integer_
      }
    }
    propios <- which(!dobles)
    encontrados <- propios[match(textos, exactos[propios])]
    libres <- is.na(identidad) & !is.na(encontrados)
    identidad[libres] <- encontrados[libres]
    return(identidad)
  }
  representables <- which(!dobles & exactitud$representable)
  if (length(representables)) {
    encontrados <- representables[match(numero, numeros_na[representables])]
    libres <- is.na(identidad) & !is.na(encontrados)
    identidad[libres] <- encontrados[libres]
  }
  identidad
}

# La mascara de la ausencia DECLARADA de una columna, en la entrada de
# `perfilar()`: las celdas que el usuario declaro ausencia con
# `sentinelas_numericos` o `cadenas_ausencia`. Se calcula una vez por columna,
# antes que cualquier otra cosa, y de ella sale la tabla con esas celdas en `NA`
# (`.datos_sin_ausencia_declarada()`) que leen todas las familias y cifras del
# perfil. Solo una lista corta y explicita ve la celda tal como esta guardada:
# las cuentas de ausencia mismas y las de presencia que aprueba la tabla de
# efectos (ver `.perfilar_columna_con_ausencia()`).
#
# La regla es la del detector de faltantes disfrazados para lo declarado, que
# lo cuenta siempre: en una columna de texto (sea un texto, un numero o una
# fecha escritos) una celda es declarada si su texto plegado es una de las
# cadenas declaradas o si escribe uno de los centinelas declarados, con la
# convencion decimal de la columna; en una columna numerica, si es uno de los
# centinelas declarados. Asi la celda que sale de las cifras es exactamente la
# que se cuenta como faltante disfrazado.
#
# Lo que no esta declarado no entra: la lista de centinelas por omision es una
# sospecha y no saca nada, igual que en el resumen, y las cadenas solo valen en
# las columnas de texto (una cadena `"-1"` no toca un `integer` ni una fecha).
# `centinelas_fecha` tampoco: su promesa hoy es acusar la fecha en
# `fecha_centinela`.
# `convencion`: la convencion decimal de la columna, cuando `x` son sus valores
# distintos y no sus celdas (la via DBI la decide con las cuentas).
.mascara_ausencia_declarada_entrada <- function(x, sentinelas_numericos = NULL,
                                                cadenas_ausencia = NULL,
                                                convencion = NULL) {
  n <- NROW(x)
  vacia <- rep(FALSE, n)
  if (!n || .es_columna_compuesta(x) || (is.list(x) && !is.factor(x)) ||
      is.raw(x) || is.logical(x) || inherits(x, c("Date", "POSIXt"))) {
    return(vacia)
  }
  declarados <- .sentinelas_numericos_declarados(sentinelas_numericos)
  if (inherits(x, "integer64")) {
    if (!length(declarados) || !.bit64_disponible()) return(vacia)
    return(.mascara_sentinelas_integer64(x, declarados))
  }
  if (is.numeric(x) || inherits(x, c("difftime", "units"))) {
    if (!length(declarados)) return(vacia)
    return(.mascara_sentinelas_resumen(suppressWarnings(as.numeric(x)), declarados))
  }
  if (!(is.character(x) || is.factor(x))) return(vacia)
  cadenas <- if (length(cadenas_ausencia)) {
    .minusculas_para_comparar(cadenas_ausencia)
  } else character()
  if (!length(cadenas) && !length(declarados)) return(vacia)
  textos <- .texto_analizable(x)$valores
  # El pliegue y la lectura de una celda dependen solo de la celda: se hacen
  # una vez por valor distinto (`.vocabulario_texto()`, con el umbral de
  # cardinalidad del resto del perfil). La convencion decimal depende de
  # cuantas celdas escriben cada forma y se decide sobre la columna entera.
  vocabulario <- .vocabulario_texto(textos, .umbral_vocabulario_barato)
  valores <- vocabulario$valores
  normalizados <- .minusculas_para_comparar(valores)
  mascara <- if (length(cadenas)) {
    !is.na(normalizados) & normalizados %in% cadenas
  } else rep(FALSE, length(valores))
  if (length(declarados)) {
    if (is.null(convencion)) {
      convencion <- .analizar_numeros_texto(
        textos, vocabulario = if (isTRUE(vocabulario$usar)) valores
      )$convencion
    }
    leidos <- .leer_numeros_texto_centinela(normalizados, convencion)
    mascara <- mascara | (!is.na(normalizados) & !is.na(leidos) &
      !is.na(.identidades_sentinelas_texto(
        normalizados, declarados, convencion, valores_leidos = leidos
      )))
  }
  if (isTRUE(vocabulario$usar)) {
    mascara <- mascara[vocabulario$indices]
    mascara[is.na(mascara)] <- FALSE
  }
  mascara
}

# Las mascaras de toda la tabla: una por columna, o `NULL` donde la columna no
# tiene ninguna celda declarada.
.ausencias_declaradas_tabla <- function(datos, nombres, sentinelas_numericos,
                                        cadenas_ausencia) {
  if (is.null(sentinelas_numericos) && is.null(cadenas_ausencia)) {
    return(vector("list", length(datos)))
  }
  lapply(seq_along(datos), function(i) {
    mascara <- .mascara_ausencia_declarada_entrada(
      datos[[i]], .sentinelas_de_columna(sentinelas_numericos, nombres[[i]]),
      .cadenas_de_columna(cadenas_ausencia, nombres[[i]])
    )
    if (any(mascara)) mascara else NULL
  })
}

# La ausencia declarada que necesita el predicado de `aplicabilidad`: la de las
# columnas que nombra alguna regla (`all.vars()`, lo mismo que lee la
# traduccion al SQL); las demas quedan en `NULL` y no se recorren.
.ausencias_declaradas_reglas <- function(datos, nombres, reglas,
                                         sentinelas_numericos,
                                         cadenas_ausencia) {
  ausencias <- vector("list", length(nombres))
  if (is.null(sentinelas_numericos) && is.null(cadenas_ausencia)) {
    return(ausencias)
  }
  leidas <- as.character(unlist(lapply(reglas, function(f) {
    if (inherits(f, "formula")) all.vars(f) else character()
  })))
  for (i in which(.nombres_presentes(nombres, unique(leidas)))) {
    mascara <- .mascara_ausencia_declarada_entrada(
      datos[[i]], .sentinelas_de_columna(sentinelas_numericos, nombres[[i]]),
      .cadenas_de_columna(cadenas_ausencia, nombres[[i]])
    )
    if (any(mascara)) ausencias[[i]] <- mascara
  }
  ausencias
}

# La mascara de la ausencia declarada con la regla de una columna ya perfilada,
# para quien la necesita fuera de la entrada de `perfilar()`: un resultado sin
# `ausencia_declarada` (la via DBI, un perfil de otra version) o una familia que
# se llama suelta. Para un numero escrito como texto reusa la mascara de
# centinelas de la lectura del resumen (`cuantitativos`).
.mascara_ausencia_declarada <- function(x, regla, cuantitativos = NULL) {
  n <- length(x)
  vacia <- rep(FALSE, n)
  if (!n || !is.list(regla) || .es_columna_compuesta(x) ||
      (is.list(x) && !is.factor(x))) {
    return(vacia)
  }
  clase <- as.character(regla[["clase"]] %||% "")
  if (length(clase) != 1L) return(vacia)
  numeros <- regla[["numeros"]]
  declarados <- if (is.list(numeros)) numeros[["declarados"]] else NULL
  if (.clase_efectos_ausencia(clase) %in% c("numero", "duracion")) {
    if (!length(declarados)) return(vacia)
    if (inherits(x, "integer64")) {
      return(.mascara_sentinelas_integer64(x, declarados))
    }
    if (!is.numeric(x) && !inherits(x, c("difftime", "units"))) return(vacia)
    return(.mascara_sentinelas_resumen(
      suppressWarnings(as.numeric(x)), declarados
    ))
  }
  if (!clase %in% c("numero_texto", "fecha_texto", "texto") ||
      !(is.character(x) || is.factor(x))) {
    return(vacia)
  }
  cadenas <- if (is.list(regla[["cadenas"]])) {
    regla[["cadenas"]][["declaradas"]]
  } else NULL
  if (!length(cadenas) && !length(declarados)) return(vacia)
  normalizados <- .minusculas_para_comparar(.texto_analizable(x)$valores)
  mascara <- if (length(cadenas)) {
    !is.na(normalizados) & normalizados %in% cadenas
  } else vacia
  if (length(declarados)) {
    sentinelas <- if (is.list(cuantitativos)) {
      cuantitativos[["mascara_sentinelas_texto"]]
    } else NULL
    if (!is.logical(sentinelas) || length(sentinelas) != n) {
      convencion <- regla[["convencion"]]
      leidos <- .leer_numeros_texto_centinela(normalizados, convencion)
      sentinelas <- !is.na(normalizados) & !is.na(leidos) &
        !is.na(.identidades_sentinelas_texto(
          normalizados, declarados, convencion, valores_leidos = leidos
        ))
    }
    mascara <- mascara | sentinelas
  }
  mascara
}

# Como leyo un perfil la ausencia declarada, en `meta$lectura_ausencia`: la
# tabla entera con esas celdas en `NA`. Un perfil que no lo registra es de una
# version en que cada familia la aplicaba por su cuenta, y sobre los mismos datos
# cuenta otra cosa (`.comparar_ausencias_deriva()`).
.LECTURA_AUSENCIA_PERFIL <- "tabla_con_na"

# Una mascara guardada por las posiciones de sus celdas marcadas, que nunca
# ocupan mas que el vector entero, y su largo en el atributo `n`
# (`.ausencia_declarada_de()` la vuelve a armar).
.mascara_compacta <- function(mascara) {
  if (!is.logical(mascara) || anyNA(mascara)) return(mascara)
  structure(which(mascara), n = length(mascara))
}

# La mascara que el resultado de una columna ya trae, o la misma calculada aca
# para quien llega sin ella.
.ausencia_declarada_de <- function(x, resultado, cuantitativos = NULL) {
  mascara <- if (is.list(resultado)) resultado[["ausencia_declarada"]] else NULL
  if (is.logical(mascara) && length(mascara) == length(x)) return(mascara)
  if (is.integer(mascara) &&
      identical(attr(mascara, "n", exact = TRUE), length(x))) {
    entera <- logical(length(x))
    entera[mascara] <- TRUE
    return(entera)
  }
  .mascara_ausencia_declarada(
    x, if (is.list(resultado)) resultado[["regla_ausencia"]] else NULL,
    cuantitativos
  )
}

# La tabla con la ausencia declarada de cada columna en `NA`: la verdad que la
# propiedad promete, escrita una vez. Solo se tocan las columnas que tienen
# alguna celda declarada; las demas siguen siendo los mismos vectores (no se
# copia la tabla). Un `integer64` sin `bit64` no se toca: sin el metodo
# registrado, `[<-` escribiria los bits de un `NA` doble.
.datos_sin_ausencia_declarada <- function(datos, ausencias) {
  if (!length(ausencias) || !any(vapply(ausencias, length, 0L) > 0L)) {
    return(datos)
  }
  for (i in seq_along(ausencias)) {
    mascara <- ausencias[[i]]
    if (i > length(datos) || !is.logical(mascara) || !any(mascara)) next
    x <- datos[[i]]
    if (length(mascara) != NROW(x)) next
    if (inherits(x, "integer64") && !.bit64_disponible()) next
    x[mascara] <- NA
    datos[[i]] <- x
  }
  datos
}

# La tabla con la ausencia que declara un perfil (`meta`) en `NA`, para un
# consumidor que recibe los datos y el perfil por separado: lee la tabla como
# la leyo el perfil. Una tabla que ya viene sin la ausencia declarada
# (`.marcar_sin_ausencia_declarada()`, la que `analizar()` reparte) no se
# vuelve a recorrer.
.datos_sin_ausencia_del_perfil <- function(datos, perfil) {
  if (!inherits(datos, "data.frame") || !is.list(perfil) ||
      !is.list(perfil$meta) ||
      isTRUE(attr(datos, "lupa_sin_ausencia_declarada", exact = TRUE))) {
    return(datos)
  }
  sentinelas <- .declaracion_desde_meta(perfil$meta, "sentinelas_numericos")
  cadenas <- .declaracion_desde_meta(perfil$meta, "cadenas_ausencia")
  if (is.null(sentinelas) && is.null(cadenas)) return(datos)
  tryCatch(
    .datos_sin_ausencia_declarada(
      datos, .ausencias_declaradas_tabla(datos, names(datos), sentinelas, cadenas)
    ),
    error = function(e) datos
  )
}

# La declaracion de ausencia de `argumentos_perfil` (de `analizar()`) como la
# lee `perfilar()`: una lista por columna resuelta contra los nombres de la
# tabla. Lo que no se declaro es `NULL` (la lista por omision no saca nada).
.resolver_declaracion_ausencia_analisis <- function(argumentos, argumento,
                                                     nombres) {
  if (!is.list(argumentos)) return(NULL)
  valor <- argumentos[[argumento]]
  if (is.null(valor) || !.es_ausencias_por_columna(valor)) return(valor)
  tryCatch(
    .resolver_ausencias_columnas(valor, nombres, argumento),
    error = function(e) NULL
  )
}

.marcar_sin_ausencia_declarada <- function(datos) {
  attr(datos, "lupa_sin_ausencia_declarada") <- TRUE
  datos
}

# La entrada de los consumidores que reciben `datos` y `perfil`: valida que el
# perfil sea de esas columnas, arma la tabla base (`.tabla_base()`) y le pone
# en `NA` la ausencia que el perfil declara. Cada consumidor nuevo que lea los
# datos con un perfil entra por aca (una prueba recorre las funciones
# exportadas con los dos argumentos).
.tabla_del_perfil <- function(datos, perfil) {
  .validar_perfil_de(perfil, datos)
  marcada <- isTRUE(attr(datos, "lupa_sin_ausencia_declarada", exact = TRUE))
  datos <- .tabla_base(datos)
  if (marcada) datos <- .marcar_sin_ausencia_declarada(datos)
  if (is.null(perfil)) return(datos)
  .datos_sin_ausencia_del_perfil(datos, perfil)
}

# La declaracion de ausencia de una llamada (`sentinelas_numericos`,
# `cadenas_ausencia`) recortada a las columnas que se van a perfilar aparte: un
# vector vale tal cual y una lista por columna solo con las columnas presentes
# (`perfilar()` rechaza un nombre que la tabla no tiene). Lo que no se declaro
# no se pasa, y rige lo de `perfilar()` por omision.
.ausencias_para_columnas <- function(argumentos, columnas) {
  salida <- list()
  if (!is.list(argumentos)) return(salida)
  for (nombre in c("sentinelas_numericos", "cadenas_ausencia")) {
    valor <- argumentos[[nombre]]
    if (is.null(valor)) next
    if (.es_ausencias_por_columna(valor)) {
      presentes <- valor[!is.na(.indice_nombre(names(valor), columnas))]
      if (length(presentes)) salida[[nombre]] <- presentes
    } else {
      salida[[nombre]] <- valor
    }
  }
  salida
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
  exactitud <- .exactos_sentinelas(numeros_na)
  if (any(!is.na(exactitud$exactos))) {
    return(.centinela_ausencia_exacta(x, numeros_na, numero, exactitud))
  }
  identidad <- match(numero, numeros_na)
  if (inherits(x, "integer64") && .bit64_disponible()) {
    candidatas <- which(!is.na(identidad))
    if (length(candidatas)) {
      exactos <- bit64::as.character.integer64(x[candidatas])
      referencias <- numeros_na[identidad[candidatas]]
      textos_referencia <- bit64::as.character.integer64(
        suppressWarnings(bit64::as.integer64(referencias))
      )
      # Un centinela declarado como `integer64` confirma con sus cifras
      # exactas, no con las del doble que lo redondea.
      declarados_exactos <- attr(numeros_na, "exactos", exact = TRUE)
      if (length(declarados_exactos) == length(numeros_na)) {
        propios <- declarados_exactos[identidad[candidatas]]
        textos_referencia[!is.na(propios)] <- propios[!is.na(propios)]
        referencias[!is.na(propios)] <- trunc(referencias[!is.na(propios)])
      }
      iguales <- referencias == trunc(referencias) &
        exactos == textos_referencia
      identidad[candidatas[!(iguales %in% TRUE)]] <- NA_integer_
    }
  }
  identidad
}
