# Nivel 7 del marco: la coleccion, una base de datos entera.
#
# La granularidad estaba declarada y no se media, y el mensaje decia que faltaba
# implementarla. Lo que faltaba era el objeto: una base es un conjunto de tablas
# y nadie le decia a `lupa` cuales la componen.
#
# El diseno esta gobernado por lo que se midio en bases reales, y las cifras
# rompen cualquier enfoque exploratorio: una coleccion puede tener ~1.730 tablas
# en 64 esquemas, y otra ~1.291 tablas en 21 esquemas con miles de millones de
# filas. Explorar todos los pares serian 1,5 millones de comparaciones.
#
# De ahi salen las cinco decisiones que sostienen todo lo demas:
#
#   1. La frontera la DECLARA el usuario. `lupa` no recorre el catalogo para
#      descubrir tablas: eso convertiria un error de permisos en un resultado.
#   2. El esquema es parte de la identidad de la tabla, no un adorno.
#   3. Los permisos parciales son el caso normal, no el borde: una credencial
#      que lee 9 tablas de 897 objetos es lo habitual. Lo que no se pudo leer va
#      a `cobertura_coleccion` con su motivo, nunca a cero.
#   4. Cada tabla declara su propio muestreo. No se promedian alcances distintos
#      como si fueran uno.
#   5. No hay snapshot: perfilar una coleccion son muchas consultas y la base
#      puede cambiar entre ellas. Cada tabla declara el momento en que se midio,
#      y el objeto declara que no hubo lectura instantanea.
#
# La sexta decision salio de correr el paquete contra bases reales, y es la que
# gobierna a las cinco anteriores cuando algo falla a medias:
#
#   6. Ante un fallo PARCIAL se devuelve lo medido con su alcance declarado.
#      Nunca el todo descartado, y nunca `0` -ni `-Inf`- por ausencia de
#      medicion. En el vocabulario de este paquete `0` significa "medido y
#      ninguno"; usarlo para "no se midio" es una afirmacion falsa. Por eso no
#      queda ni un `na.rm = TRUE` que pueda colapsar un conjunto entero de `NA`
#      en un numero: donde no hubo medicion va `NA` y su motivo va a la
#      cobertura.

# ---------------------------------------------------------------------------
# Identificadores
# ---------------------------------------------------------------------------
#
# `strsplit(tablas, ".", fixed = TRUE)` mas "primer y ultimo componente" perdia
# el medio: `catalogo.esquema.tabla` quedaba como `catalogo`.`tabla`, un
# identificador sintacticamente valido contra una tabla que no existe. El error
# de parseo se le devolvia al usuario como *"la tabla no existe"* con un
# `como_resolverlo` que lo mandaba a pedirle permisos al DBA sobre una tabla que
# ya podia leer: la inversion exacta de la decision 1.
#
# Ahora el parseo respeta el entrecomillado del motor, rechaza lo que no puede
# interpretar NOMBRANDO LA CAUSA REAL, y deja registrado si el nombre se partio,
# para que un fallo posterior pueda decirlo.

.aperturas_comilla <- c("\"", "`", "[")
.cierres_comilla <- c("\"", "`", "]")

# Separa un identificador de texto en sus partes. Un punto dentro de comillas
# dobles, comillas invertidas o corchetes pertenece al nombre y no separa nada:
# `"mi.tabla"` es UNA tabla llamada `mi.tabla`, no un esquema `mi` con una tabla
# `tabla`.
.partir_identificador <- function(texto) {
  caracteres <- .caracteres_identificador(texto)
  partes <- character()
  actual <- character()
  cierre <- NA_character_
  for (caracter in caracteres) {
    if (!is.na(cierre)) {
      actual <- c(actual, caracter)
      if (identical(caracter, cierre)) cierre <- NA_character_
      next
    }
    indice <- match(caracter, .aperturas_comilla)
    if (!is.na(indice)) {
      cierre <- .cierres_comilla[[indice]]
      actual <- c(actual, caracter)
      next
    }
    if (identical(caracter, ".")) {
      partes <- c(partes, paste(actual, collapse = ""))
      actual <- character()
      next
    }
    actual <- c(actual, caracter)
  }
  list(
    partes = c(partes, paste(actual, collapse = "")),
    abierto = !is.na(cierre)
  )
}

# Un texto que no es UTF-8 valido y no declara su codificacion -bytes latin1
# sin marca, lo que deja `read.csv()` sin `fileEncoding`- no se puede partir
# por caracteres bajo un locale UTF-8: `strsplit()` devolvia `NA` con un aviso,
# y el nombre de la tabla pasaba a ser el texto "NA" -otro identificador; la
# coleccion decia "no existe"-. Se parte por bytes: el punto, las
# comillas y los corchetes son ASCII, y ningun byte alto los imita. Los bytes
# se conservan tal cual; la guarda de la conexion decide despues si se pueden
# mandar.
.bytes_sin_declarar <- function(texto) {
  !is.na(texto) && !Encoding(texto) %in% c("latin1", "UTF-8") &&
    !validUTF8(texto)
}

.caracteres_identificador <- function(texto) {
  if (!.bytes_sin_declarar(texto)) return(strsplit(texto, "", fixed = TRUE)[[1L]])
  vapply(as.list(charToRaw(texto)), rawToChar, character(1L))
}

# Quita el entrecomillado externo y deshace el escape doblado de adentro. Sin
# esto `"esquema"."tabla"` terminaba citado otra vez y el SQL era
# `` `"esquema"`.`"tabla"` ``: dos identificadores que no existen.
.quitar_comillas_identificador <- function(parte) {
  if (.bytes_sin_declarar(parte)) {
    # Por bytes, por lo mismo que `.caracteres_identificador()`: `nchar()` y
    # `substr()` abortan sobre bytes invalidos bajo un locale UTF-8.
    bytes <- charToRaw(parte)
    largo <- length(bytes)
    if (largo < 2L) return(parte)
    indice <- match(rawToChar(bytes[[1L]]), .aperturas_comilla)
    if (is.na(indice) ||
        !identical(rawToChar(bytes[[largo]]), .cierres_comilla[[indice]])) {
      return(parte)
    }
    interior <- if (largo > 2L) rawToChar(bytes[2:(largo - 1L)]) else ""
    doble <- paste0(.aperturas_comilla[[indice]], .cierres_comilla[[indice]])
    salida <- gsub(doble, .cierres_comilla[[indice]], interior, fixed = TRUE,
                   useBytes = TRUE)
    Encoding(salida) <- "unknown"
    return(salida)
  }
  largo <- nchar(parte)
  if (largo < 2L) return(parte)
  primero <- substr(parte, 1L, 1L)
  ultimo <- substr(parte, largo, largo)
  indice <- match(primero, .aperturas_comilla)
  if (is.na(indice) || !identical(ultimo, .cierres_comilla[[indice]])) {
    return(parte)
  }
  interior <- substr(parte, 2L, largo - 1L)
  doble <- paste0(primero, .cierres_comilla[[indice]])
  gsub(doble, .cierres_comilla[[indice]], interior, fixed = TRUE)
}

.error_identificador <- function(entrada, causa, salida) {
  .detener(
    "`lupa` no puede interpretar el nombre de tabla ", .comillas_sin_locale(entrada, quote = "'"),
    ": ", causa, " ", salida,
    call. = FALSE
  )
}

.salida_data_frame_identificador <- paste(
  "Declarar la tabla con `data.frame(esquema = , tabla = )`, que conserva los",
  "nombres literales -puntos, espacios y comillas incluidos- y no los parsea,",
  "o pasar un `DBI::Id`."
)

# Devuelve un data.frame de una fila por entrada con `esquema`, `tabla` y si el
# nombre se partio en un punto.
.parsear_identificadores_texto <- function(tablas) {
  esquema <- rep(NA_character_, length(tablas))
  tabla <- rep(NA_character_, length(tablas))
  partido <- rep(FALSE, length(tablas))
  for (i in seq_along(tablas)) {
    entrada <- tablas[[i]]
    cortado <- .partir_identificador(entrada)
    if (cortado$abierto) {
      .error_identificador(
        entrada, "qued\u00f3 una comilla o un corchete sin cerrar.",
        .salida_data_frame_identificador
      )
    }
    partes <- vapply(cortado$partes, .quitar_comillas_identificador, character(1L),
                     USE.NAMES = FALSE)
    if (length(partes) > 2L) {
      .error_identificador(
        entrada,
        paste0(
          "tiene ", length(partes),
          if (length(partes) == 1L) " parte separada por puntos y `lupa` s\u00f3lo " else
            " partes separadas por puntos y `lupa` s\u00f3lo ",
          "interpreta la forma 'esquema.tabla'. No se adivina cu\u00e1l parte es el ",
          "cat\u00e1logo, cu\u00e1l el esquema y cu\u00e1l pertenece al nombre: partirlo mal ",
          "produce un identificador v\u00e1lido contra una tabla que no existe, y el ",
          "fallo posterior parece un problema de permisos."
        ),
        .salida_data_frame_identificador
      )
    }
    if (any(!nzchar(partes))) {
      .error_identificador(
        entrada,
        paste0(
          "una de las partes separadas por puntos qued\u00f3 vac\u00eda (un punto al ",
          "principio, al final o repetido)."
        ),
        .salida_data_frame_identificador
      )
    }
    if (length(partes) == 2L) {
      esquema[[i]] <- partes[[1L]]
      tabla[[i]] <- partes[[2L]]
      partido[[i]] <- TRUE
    } else {
      tabla[[i]] <- partes[[1L]]
    }
  }
  data.frame(
    esquema = esquema, tabla = tabla, partido = partido,
    stringsAsFactors = FALSE
  )
}

# `DBI::Id` es la forma canonica de nombrar una tabla en DBI y es la unica que
# no necesita parseo. Se acepta un `Id` suelto o una lista de `Id`.
.partes_id_dbi <- function(id) {
  nombres <- tryCatch(id@name, error = function(e) NULL)
  if (!length(nombres) || !is.character(nombres)) {
    .detener(
      "Un `DBI::Id` de la colecci\u00f3n no trae componentes de nombre utilizables.",
      call. = FALSE
    )
  }
  etiquetas <- names(nombres)
  # Tres componentes SI se admiten desde que el catalogo es parte de la
  # identidad. Cuatro no: no hay un nivel por encima del catalogo en el modelo
  # de DBI, asi que un identificador de cuatro partes es un nombre mal formado y
  # se rechaza **nombrando la causa**, que es lo que evita que el usuario lo lea
  # como un problema suyo de permisos.
  if (length(nombres) > 3L) {
    .detener(
      "`lupa` no admite un `DBI::Id` de m\u00e1s de tres componentes: por encima del ",
      "cat\u00e1logo no hay un nivel que la colecci\u00f3n sepa declarar. Revisar el ",
      "identificador; si el nombre lleva puntos, decl\u00e1relo con ",
      "`data.frame(catalogo = , esquema = , tabla = )`.",
      call. = FALSE
    )
  }
  # DBI ETIQUETA sus componentes -`catalog`, `schema`, `table`- y hay que leer la
  # etiqueta, no la posicion. `DBI::Id(catalog = "cat", table = "missing")` es
  # una forma valida de dos componentes, y aparearla por posicion publicaba el
  # catalogo en la columna `esquema`: la coleccion declaraba un esquema que el
  # usuario nunca nombro, y la columna `catalogo` quedaba vacia. Medido.
  #
  # La posicion sigue valiendo como respaldo, porque un controlador puede
  # devolver los componentes sin etiquetar; ahi la convencion de DBI es que las
  # tres partes van de mayor a menor alcance.
  por_etiqueta <- function(clave) {
    if (is.null(etiquetas)) return(NA_character_)
    indice <- which(etiquetas == clave)
    if (!length(indice)) return(NA_character_)
    unname(nombres[[indice[[1L]]]])
  }
  # Una etiqueta que este paquete no modela -`database`, `column`, o cualquier
  # otra- se descartaba EN SILENCIO: `DBI::Id(database = "db", table = "t")`
  # quedaba como la tabla `t`, asi que la coleccion perfilaba una tabla distinta
  # de la declarada sin decirlo. Y una etiqueta repetida perdia todas menos la
  # primera. Se rechaza **nombrando la causa**, igual que el identificador de mas
  # de tres componentes: el usuario tiene que poder ver que fue su declaracion y
  # no un problema de permisos.
  conocidas <- c("catalog", "schema", "table")
  if (!is.null(etiquetas) && any(nzchar(etiquetas))) {
    con_nombre <- etiquetas[nzchar(etiquetas)]
    ajenas <- setdiff(con_nombre, conocidas)
    if (length(ajenas)) {
      .detener(
        "Un `DBI::Id` de la colecci\u00f3n nombra componentes que `lupa` no modela: ",
        paste(ajenas, collapse = ", "),
        ". La identidad de una tabla es `catalog`, `schema` y `table`; si su ",
        "motor usa otro nivel, decl\u00e1relo con ",
        "`data.frame(catalogo = , esquema = , tabla = )`.",
        call. = FALSE
      )
    }
    repetidas <- unique(con_nombre[duplicated(con_nombre)])
    if (length(repetidas)) {
      .detener(
        "Un `DBI::Id` de la colecci\u00f3n repite el componente ",
        paste(repetidas, collapse = ", "),
        ": no se puede saber cu\u00e1l de los dos nombra la tabla.",
        call. = FALSE
      )
    }
  }
  etiquetadas <- !is.null(etiquetas) && any(etiquetas %in% conocidas)
  if (etiquetadas) {
    tabla <- por_etiqueta("table")
    if (is.na(tabla)) {
      .detener(
        "Un `DBI::Id` con `schema` y sin `table` no nombra una tabla.",
        call. = FALSE
      )
    }
    return(c(
      catalogo = por_etiqueta("catalog"), esquema = por_etiqueta("schema"),
      tabla = tabla
    ))
  }
  if (length(nombres) == 3L) {
    return(c(
      catalogo = unname(nombres[[1L]]), esquema = unname(nombres[[2L]]),
      tabla = unname(nombres[[3L]])
    ))
  }
  if (length(nombres) == 2L) {
    return(c(esquema = unname(nombres[[1L]]), tabla = unname(nombres[[2L]])))
  }
  c(esquema = NA_character_, tabla = unname(nombres[[1L]]))
}

.es_id_dbi <- function(x) {
  isS4(x) && inherits(x, "Id")
}

.exigir_texto_declarado <- function(valores, campo, permitir_na = FALSE) {
  if (is.factor(valores)) valores <- as.character(valores)
  # `data.frame(esquema = NA)` produce un vector logico de `NA`: es la forma
  # normal de declarar "sin esquema" y no un tipo equivocado.
  if (is.logical(valores) && all(is.na(valores))) {
    valores <- as.character(valores)
  }
  if (!is.character(valores)) {
    .detener(
      "La columna `", campo, "` de `tablas` debe ser de texto.", call. = FALSE
    )
  }
  if (!permitir_na && anyNA(valores)) {
    .detener(
      "La columna `", campo, "` de `tablas` no admite `NA`.", call. = FALSE
    )
  }
  vacias <- !is.na(valores) & !nzchar(valores)
  if (any(vacias)) {
    .detener(
      "La columna `", campo, "` de `tablas` no admite cadenas vac\u00edas.",
      call. = FALSE
    )
  }
  valores
}

.normalizar_tablas_coleccion <- function(tablas) {
  if (.es_id_dbi(tablas)) tablas <- list(tablas)
  if (inherits(tablas, "data.frame")) {
    tablas <- .tabla_base(tablas)
    if (!"tabla" %in% names(tablas) || !nrow(tablas)) {
      .detener(
        "`tablas` como data.frame debe traer una columna `tabla` y al menos ",
        "una fila.", call. = FALSE
      )
    }
    nombre_tabla <- .exigir_texto_declarado(tablas$tabla, "tabla")
    esquema <- if ("esquema" %in% names(tablas)) {
      .exigir_texto_declarado(tablas$esquema, "esquema", permitir_na = TRUE)
    } else {
      rep(NA_character_, nrow(tablas))
    }
    tipo <- if ("tipo" %in% names(tablas)) {
      .exigir_texto_declarado(tablas$tipo, "tipo")
    } else {
      rep("tabla", nrow(tablas))
    }
    # El catalogo es la tercera parte que usan SQL Server y otros motores. Va
    # como columna estructurada y siempre presente -`NA` cuando no existe- en
    # vez de dentro del texto: asi no hay que volver a partir nada, que es de
    # donde salian los defectos de esta seccion.
    catalogo <- if ("catalogo" %in% names(tablas)) {
      .exigir_texto_declarado(tablas$catalogo, "catalogo", permitir_na = TRUE)
    } else {
      rep(NA_character_, nrow(tablas))
    }
    return(data.frame(
      catalogo = as.character(catalogo),
      esquema = as.character(esquema), tabla = as.character(nombre_tabla),
      tipo = as.character(tipo),
      # Un nombre declarado nunca se partio: viaja literal.
      declaracion = rep("declarado", nrow(tablas)),
      stringsAsFactors = FALSE
    ))
  }
  if (is.list(tablas) && length(tablas) &&
      all(vapply(tablas, .es_id_dbi, logical(1L)))) {
    partes <- lapply(tablas, .partes_id_dbi)
    return(data.frame(
      # `.partes_id_dbi()` devuelve un vector con nombres, asi que pedirle una
      # etiqueta que no trae **sale de rango** en vez de dar NULL. Hay que
      # mirar los nombres antes de indexar.
      catalogo = vapply(partes, function(x) {
        if ("catalogo" %in% names(x)) unname(x[["catalogo"]]) else NA_character_
      }, character(1L)),
      esquema = vapply(partes, function(x) unname(x[["esquema"]]), character(1L)),
      tabla = vapply(partes, function(x) unname(x[["tabla"]]), character(1L)),
      tipo = rep("tabla", length(tablas)),
      declaracion = rep("dbi_id", length(tablas)),
      stringsAsFactors = FALSE
    ))
  }
  if (!is.character(tablas) || !length(tablas) || anyNA(tablas) ||
      !all(nzchar(tablas))) {
    .detener(
      "`tablas` debe ser un vector de nombres, una lista de `DBI::Id` o un ",
      "data.frame con columnas `esquema` y `tabla`.", call. = FALSE
    )
  }
  # Normalizado ANTES de partirlo: es el nombre que va a la conexion.
  tablas <- .nombre_para_conexion_dbi(tablas)
  parseadas <- .parsear_identificadores_texto(tablas)
  data.frame(
    catalogo = if (!is.null(parseadas$catalogo)) {
      parseadas$catalogo
    } else {
      rep(NA_character_, length(tablas))
    },
    esquema = parseadas$esquema,
    tabla = parseadas$tabla,
    tipo = rep("tabla", length(tablas)),
    declaracion = ifelse(parseadas$partido, "texto_partido", "texto_simple"),
    stringsAsFactors = FALSE
  )
}

# El identificador completo de una tabla dentro de una coleccion. Es la UNICA
# forma de armarlo: `agregacion.R` tenia una copia identica como cierre local, y
# las dos **tienen que coincidir** o la cobertura de una coleccion deja de
# cuadrar —la frontera se declara con una y se lee con la otra—.
#
# Por que lleva el esquema: usar el nombre pelado hacia que `public.personas` y
# `auditoria.personas` colapsaran en una sola tabla, y entonces medir una de las
# dos daba cobertura 1 de 1 en vez de 1 de 2. El esquema es parte de la
# identidad, no un adorno.
# Se unen las partes que existen, en orden. Sigue siendo inyectivo: `t`,
# `esq.t`, `cat.esq.t` y `cat.t` son cuatro identidades distintas, y dos tablas
# con el mismo nombre en catalogos distintos no colapsan —que era el defecto que
# tenia el nombre pelado con los esquemas—.
.identificadores_tabla <- function(esquema, tabla, catalogo = NULL) {
  if (is.null(catalogo)) catalogo <- rep(NA_character_, length(tabla))
  vapply(seq_along(tabla), function(i) {
    partes <- c(catalogo[[i]], esquema[[i]], tabla[[i]])
    paste(partes[!is.na(partes)], collapse = ".")
  }, character(1L))
}

# `dbQuoteIdentifier(con, "public.personas")` cita UN identificador que contiene
# un punto -`"public.personas"`- y no el compuesto `"public"."personas"`. Sobre
# un motor con esquemas eso consulta una tabla que no existe y el par termina
# declarado como ilegible aunque los permisos esten bien. El identificador
# compuesto se construye con `DBI::Id`.
.referencia_de_partes <- function(esquema, tabla, catalogo = NA_character_) {
  if (!is.na(catalogo)) {
    if (is.na(esquema)) {
      return(DBI::Id(catalog = catalogo, table = tabla))
    }
    return(DBI::Id(catalog = catalogo, schema = esquema, table = tabla))
  }
  if (is.na(esquema)) tabla else DBI::Id(schema = esquema, table = tabla)
}

# Una coleccion guardada antes de que existiera la columna `catalogo` se
# deserializa bien, pero al perfilarla fallaba: el codigo nuevo la lee y no esta.
# Medido: sin ese adaptador el objeto viejo se lee y no se puede perfilar.
#
# Y `catalogo` NO era la unica. Un recorrido sobre las siete columnas de una
# coleccion recien creada, quitandolas de a una, encontro cinco puertas mas:
#
#   sin `esquema`       -> aborta con "los argumentos implican un numero
#                          diferente de filas"
#   sin `tabla`         -> aborta igual
#   sin `tipo`          -> aborta igual
#   sin `identificador` -> aborta igual
#   sin `referencia`    -> **perfila CERO tablas sin abortar**, que es peor
#
# Ninguno daba un motivo declarado: el `stop()` venia de `data.frame()` al armar
# la fila de cobertura, con la corrida entera perdida, y eso es justo lo que la
# decision 6 del nivel prohibe -"ante un fallo PARCIAL se devuelve lo medido con
# su alcance declarado, nunca el todo descartado"-.
#
# Las tres clases se tratan distinto, porque son tres cosas distintas:
#
#   1. lo que se puede COMPLETAR con el valor que significa "esta coleccion no lo
#      declaro": `catalogo`, `tipo` y `declaracion`;
#   2. lo que es DERIVADO y se puede recalcular de las tres partes del nombre:
#      `identificador` y `referencia`;
#   3. lo que no se puede inventar -`tabla`, que es el nombre mismo-: se rechaza
#      nombrando la columna que falta, en vez de morir dentro de `data.frame()`.
#
# `esquema` va en la primera clase y no en la tercera por el mismo argumento con
# que se completo `catalogo`: `NA` es exactamente lo que significa -"esta
# coleccion se declaro sin esquemas"- y deja el identificador igual al que el
# objeto viejo tenia, porque se calculo sin esquema. Tratarlo de otra manera que
# a su hermano seria una inconsistencia, no una decision.
.COLUMNAS_COMPLETABLES_COLECCION <- list(
  catalogo = NA_character_,
  esquema = NA_character_,
  # Antes de que la columna existiera, todo objeto declarado era una tabla.
  tipo = "tabla",
  declaracion = NA_character_
)

.COLUMNAS_EXIGIDAS_COLECCION <- "tabla"

.completar_columnas_coleccion <- function(tablas) {
  if (!inherits(tablas, "data.frame")) return(tablas)
  faltan <- setdiff(.COLUMNAS_EXIGIDAS_COLECCION, names(tablas))
  if (length(faltan)) {
    .detener(
      "La colecci\u00f3n declarada no tiene la columna ",
      paste0("`", faltan, "`", collapse = ", "),
      ", que es parte del nombre de la tabla y no se puede completar. ",
      "Volver a declararla con coleccion().",
      call. = FALSE
    )
  }
  for (columna in names(.COLUMNAS_COMPLETABLES_COLECCION)) {
    if (!columna %in% names(tablas)) {
      tablas[[columna]] <- rep(
        .COLUMNAS_COMPLETABLES_COLECCION[[columna]], nrow(tablas)
      )
    }
  }
  # Los dos derivados se recalculan con las MISMAS funciones con que se arman en
  # `coleccion()`: recalcularlos a mano aca seria una segunda copia de la regla.
  # Lo derivado se DERIVA SIEMPRE, no solo cuando falta.
  #
  # Antes se recalculaba unicamente si la columna estaba ausente, y una copia
  # guardada que ya no corresponde a su nombre se usaba tal cual. Medido: una
  # coleccion cuya `referencia` apunta a `t2` mientras `tabla` dice `t1` publica
  # la fila `tabla = t1` con `n_filas = 7`, que son las filas de t2. La fila
  # identifica una tabla y trae los datos de otra, en silencio, que es la peor
  # categoria de respuesta. Lo mismo con un `identificador` inconsistente.
  #
  # El nombre -`catalogo`, `esquema`, `tabla`- es la DECLARACION; `identificador`
  # y `referencia` son consecuencia suya. Una consecuencia guardada no puede
  # ganarle a la declaracion de la que sale.
  #
  # Comprobado que sobre un objeto sano derivar es identico a lo guardado, asi
  # que esto no cambia ninguna coleccion bien formada.
  .derivar_columnas_coleccion(tablas)
}

# Las dos columnas derivadas, en UN solo lugar. El constructor y el adaptador
# tenian cada uno su copia, y ya habian divergido: la del adaptador armaba
# `referencia` sin el `I()` que usa el constructor.
.derivar_columnas_coleccion <- function(tablas) {
  tablas$identificador <- .identificadores_tabla(
    tablas$esquema, tablas$tabla, tablas$catalogo
  )
  tablas$referencia <- I(lapply(
    seq_len(nrow(tablas)),
    function(i) .referencia_de_partes(
      tablas$esquema[[i]], tablas$tabla[[i]], tablas$catalogo[[i]]
    )
  ))
  # El identificador se publica como "la identidad de la tabla", y pegar las
  # partes con `.` NO es inyectivo: la tabla literal `m1.d` -declarada con
  # `esquema = NA`, que es la forma documentada para nombres con puntos- y la
  # tabla `d` del esquema `m1` producen la MISMA cadena `m1.d`.
  #
  # `perfilar_coleccion()` igual lee bien cada fila, porque recorre por
  # `referencia`; lo que queda ambiguo es todo lo que resuelve POR identificador
  # con `match()`, que se queda con el primero y no avisa: la frontera de
  # `agregar(destino = "coleccion")`, los pares de `relaciones_coleccion()` y la
  # cobertura. Una de las dos tablas no tiene forma de ser nombrada.
  #
  # Se rechaza nombrando el choque, en vez de cambiar el formato del identificador
  # -que es salida publicada- o de dejar la ambiguedad en silencio. Despues de la
  # deduplicacion por `catalogo+esquema+tabla`, un identificador repetido significa
  # siempre dos declaraciones DISTINTAS que colapsan a la misma identidad.
  repetidos <- unique(
    as.character(tablas$identificador)[duplicated(as.character(tablas$identificador))]
  )
  if (length(repetidos)) {
    cuales <- which(as.character(tablas$identificador) %in% repetidos)
    detalle <- paste0(
      "`", as.character(tablas$identificador)[cuales], "` <- esquema ",
      ifelse(is.na(tablas$esquema[cuales]), "NA",
             paste0("`", tablas$esquema[cuales], "`")),
      " + tabla `", tablas$tabla[cuales], "`",
      collapse = "; "
    )
    .detener(
      "Dos tablas declaradas distintas producen el mismo identificador, as\u00ed que ",
      "una no se podr\u00eda nombrar: ", detalle,
      ". Declarar la que tiene el punto en el nombre con su esquema real, o ",
      "renombrar una de las dos en la base.",
      call. = FALSE
    )
  }
  tablas
}

# Se conserva el nombre viejo porque describe lo que hacia y hay codigo que lo
# llama; ahora completa todas las columnas completables, no solo el catalogo.
.completar_catalogo_coleccion <- function(tablas) {
  .completar_columnas_coleccion(tablas)
}

#' Declarar la frontera de una colección
#'
#' Una colección es una base de datos entera: el séptimo nivel de granularidad
#' del marco. `lupa` no la descubre recorriendo el catálogo — **la frontera la
#' declara quien conoce la base**, igual que los pesos de [indice_calidad()] o
#' el marco de [cobertura_analisis()]. Explorar el catálogo convertiría un error
#' de permisos en un resultado, y en bases reales de más de mil tablas
#' recorrerlas todas no es viable.
#'
#' Esta función no consulta nada: sólo declara. Lo que se mide viene después,
#' con [perfilar_coleccion()].
#'
#' El **esquema es parte de la identidad de la tabla**, y el **catálogo también**
#' cuando existe: `catalogo.esquema.tabla` es el nombre de tres partes que usan
#' SQL Server y otros motores. Se declara con la columna `catalogo`, y donde no
#' hay catálogo se omite —o va `NA`— y la identidad queda igual que siempre. Dos
#' tablas con el mismo nombre y esquema en catálogos distintos son **dos tablas
#' distintas**, y se cuentan como dos. Una tercera columna
#' `tipo` permite declarar qué es cada objeto —`"tabla"`, `"vista"`,
#' `"temporal"`—, porque el conteo bruto de un catálogo mezcla tablas base con
#' vistas, índices y secuencias, y no todas se perfilan igual.
#'
#' @section Cómo declarar el nombre:
#'
#' Hay tres formas, y **no son equivalentes**:
#'
#' \describe{
#'   \item{`data.frame(esquema =, tabla =)`}{**La forma recomendada para
#'     cualquier nombre no trivial.** Los nombres viajan literales: puntos,
#'     espacios y comillas incluidos. No hay parseo y por lo tanto no hay nada
#'     que se pueda parsear mal.}
#'   \item{`DBI::Id`, suelto o en una lista}{La forma canónica de DBI. Tampoco
#'     se parsea. Se admiten hasta tres componentes —catálogo, esquema y tabla—.
#'     Con cuatro o más se rechaza **nombrando la causa**: por encima del
#'     catálogo no hay un nivel que la colección sepa declarar, y devolver ese
#'     error como si fuera un problema de permisos mandaría a pedir un acceso
#'     que ya se tiene.}
#'   \item{Texto `"esquema.tabla"`}{Atajo cómodo para el caso simple. El texto
#'     **se parte en el punto**, respetando el entrecomillado del motor:
#'     un nombre entrecomillado con un punto adentro queda entero, como una
#'     sola tabla. Un nombre de tres o más
#'     partes, un punto al principio o al final, o una comilla sin cerrar se
#'     **rechazan acá**, con el motivo real. No se aceptan para fallar más tarde
#'     como si fueran un problema de permisos.}
#' }
#'
#' El atajo de texto no puede resolver una ambigüedad genuina: `"informe.2024"`
#' puede ser la tabla `2024` del esquema `informe` o una tabla llamada
#' `informe.2024`. `lupa` elige la primera lectura y lo deja anotado, de modo
#' que si después no encuentra la tabla dice que el nombre se partió. Para el
#' caso ambiguo use el data frame.
#'
#' @param conexion Conexión abierta compatible con DBI.
#' @param tablas Nombres de las tablas que componen la colección: un data frame
#'   con columnas `esquema`, `tabla` y opcionalmente `tipo`; un `DBI::Id` o una
#'   lista de `DBI::Id`; o un vector de texto `"esquema.tabla"`.
#' @param nombre Etiqueta de la colección.
#'
#' @return Objeto de clase `coleccion_lupa`: una lista con `nombre`, la
#'   `conexion` declarada, `tablas` -un data frame con una fila por tabla
#'   declarada y sus columnas de esquema y nombre-, `motor` con la clase del
#'   controlador DBI, y `n_declaradas` con la cantidad de tablas. No abre
#'   consultas ni lee datos: sólo declara qué tablas forman la colección.
#' @export
#' @seealso [perfilar_coleccion()], [perfilar_dbi()], [granularidades()]
#'
#' @examples
#' if (requireNamespace("RSQLite", quietly = TRUE) &&
#'     requireNamespace("DBI", quietly = TRUE)) {
#'   con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
#'   DBI::dbWriteTable(con, "personas", data.frame(id = 1:3, nombre = letters[1:3]))
#'   coleccion(con, "personas", nombre = "padron")
#'   # La forma literal, sin parseo, para nombres con puntos:
#'   coleccion(con, data.frame(esquema = NA, tabla = "personas"))
#'   DBI::dbDisconnect(con)
#' }
coleccion <- function(conexion, tablas, nombre = NULL) {
  .fijar_numerica_c()  # LC_NUMERIC en "C" mientras lee de la conexion
  .con_corrida_dbi(conexion, "declarar una colecci\u00f3n", {
    .validar_conexion_dbi(conexion, accion = "declarar una colecci\u00f3n")
  declaradas <- .normalizar_tablas_coleccion(tablas)
  # Los nombres declarados -por texto, por `data.frame` o por `DBI::Id`- son los
  # que van a la conexion, y se normalizan una vez, aca, como en
  # `perfilar_dbi()`: lo marcado latin1 pasa a UTF-8 y lo UTF-8 valido se marca
  # (ver `.nombre_para_conexion_dbi()`). Con un `data.frame` leido de una
  # planilla latin1, el nombre llegaba crudo a `dbListFields()`.
  for (campo in c("catalogo", "esquema", "tabla")) {
    declaradas[[campo]] <- .nombre_para_conexion_dbi(declaradas[[campo]])
  }
  # La unicidad es por la identidad COMPLETA, catalogo incluido. Mirando solo
  # `esquema.tabla`, dos tablas legitimas en catalogos distintos -el caso de
  # `cat1.esq.personas` y `cat2.esq.personas`- se rechazaban como repetidas, que
  # es rechazar una frontera valida. Es el mismo razonamiento por el que el
  # esquema entro en la identidad: lo que distingue dos tablas tiene que
  # distinguirlas tambien al contarlas.
  claves_declaradas <- do.call(paste, c(
    lapply(
      unname(declaradas[, c("catalogo", "esquema", "tabla")]),
      .nombres_para_operar
    ),
    sep = "\r"
  ))
  if (anyDuplicated(claves_declaradas)) {
    .detener("`tablas` repite una tabla.", call. = FALSE)
  }
  if (!is.null(nombre) && !.es_texto_escalar(nombre)) {
    .detener("`nombre` debe ser NULL o una cadena no vac\u00eda.", call. = FALSE)
  }
  declaradas <- .derivar_columnas_coleccion(declaradas)
  estructura <- list(
    nombre = if (is.null(nombre)) "coleccion" else nombre,
    conexion = conexion,
    tablas = declaradas,
    motor = tryCatch(
      as.character(class(conexion)[[1L]]), error = function(e) NA_character_
    ),
    n_declaradas = nrow(declaradas)
  )
  class(estructura) <- "coleccion_lupa"
  estructura
  })
}

#' @export
print.coleccion_lupa <- function(x, ...) {
  original <- x
  x <- .marcar_objeto_para_exhibir(x)
  cli::cli_text("Colecci\u00f3n declarada: {.strong {x$nombre}}")
  cli::cli_text("Motor: {x$motor}")
  cli::cli_text("Tablas declaradas: {x$n_declaradas}")
  esquemas <- .identificadores_unicos(
    x$tablas$esquema[!is.na(x$tablas$esquema)]
  )
  if (length(esquemas)) {
    cli::cli_text("Esquemas: {paste(esquemas, collapse = ', ')}")
  }
  partidas <- sum(x$tablas$declaracion %in% "texto_partido")
  if (partidas) {
    cli::cli_text(
      "Nombres partidos en el punto: {partidas} (declarar con data.frame para ",
      "conservarlos literales)."
    )
  }
  cli::cli_text(
    "La frontera es declarada: `lupa` no recorre el cat\u00e1logo."
  )
  invisible(original)
}

.cobertura_coleccion_vacia <- function() {
  data.frame(
    tabla = character(), esquema = character(), catalogo = character(),
    tipo = character(),
    alcance = character(), motivo = character(), como_resolverlo = character(),
    stringsAsFactors = FALSE
  )
}

.cobertura_metricas_vacia <- function() {
  data.frame(
    tabla = character(), esquema = character(), identificador = character(),
    columna = character(), metrica = character(), estado = character(),
    motivo = character(), como_resolverlo = character(),
    stringsAsFactors = FALSE
  )
}

.fila_cobertura_coleccion <- function(fila, alcance, motivo, como_resolverlo) {
  # El `catalogo` viaja con la fila. Sin el, una tabla declarada como
  # `cat.esq.tabla` que no se puede perfilar se publicaba en la frontera como
  # `esq.tabla`: la identidad completa se caia justo en la tabla que fallo,
  # mientras la que si se perfilo conservaba la suya. Dos mitades de la misma
  # coleccion nombradas con criterios distintos, y el motivo asociado a un
  # nombre que no es el declarado.
  data.frame(
    tabla = fila$tabla, esquema = fila$esquema,
    catalogo = if (is.null(fila$catalogo)) NA_character_ else fila$catalogo,
    tipo = fila$tipo,
    alcance = alcance, motivo = motivo, como_resolverlo = como_resolverlo,
    stringsAsFactors = FALSE
  )
}

# El `como_resolverlo` cambia segun POR QUE no se midio. El mensaje generico de
# permisos, servido ante un error de parseo, mandaba al usuario a pedirle al DBA
# acceso a una tabla que ya podia leer.
.como_resolver_tabla_ilegible <- function(fila) {
  if (identical(fila$declaracion, "texto_partido")) {
    return(paste0(
      "Antes de sospechar de los permisos: el nombre se declar\u00f3 como texto y ",
      "`lupa` lo partio en el punto, tomando '", fila$esquema,
      "' como esquema y '", fila$tabla, "' como tabla. Si el punto pertenece ",
      "al nombre, declararlo con data.frame(esquema = , tabla = ), que no lo ",
      "parsea. Si la partici\u00f3n es correcta, comprobar que la tabla existe y ",
      "que la credencial la puede leer."
    ))
  }
  paste(
    "Comprobar que la tabla existe y que la credencial la puede leer;",
    "los permisos parciales son frecuentes y no se suplen adivinando."
  )
}

.como_resolver_metrica <- function(estado, motivo = NA_character_) {
  salidas <- c(
    no_disponible = paste(
      "El motivo dice qu\u00e9 falt\u00f3. Si el motor rechaz\u00f3 la consulta, comprobar",
      "si el agregado existe en este motor y si la credencial puede ejecutarlo;",
      "el SQL exacto queda en `resumen_tabla$sql` del perfil",
      "(`conservar_perfiles = TRUE`)."
    ),
    no_aplica = paste(
      "No corresponde: el tipo con que el driver expone la columna no admite",
      "ese agregado. Si el motor s\u00ed puede calcularlo, revisar c\u00f3mo el driver",
      "mapea el tipo de la columna."
    ),
    sin_valores = paste(
      "La columna no tiene valores no nulos: no hay nada que agregar. No es",
      "un fallo, es un alcance vac\u00edo."
    )
  )
  salida <- unname(salidas[estado])
  salida <- ifelse(
    is.na(salida),
    paste(
      "Revisar el estado y el motivo del registro por m\u00e9trica en",
      "`resumen_tabla$sql` del perfil."
    ),
    salida
  )
  # La columna cuya regla de `aplicabilidad` no se aplico no tiene nada que
  # corregir en el motor.
  motivo <- rep_len(as.character(motivo), length(salida))
  sin_regla <- startsWith(ifelse(is.na(motivo), "", motivo), .PREFIJO_SIN_UNIVERSO_DBI)
  otras <- startsWith(ifelse(is.na(motivo), "", motivo), .MOTIVO_REGLA_OTRAS_FILAS)
  salida[sin_regla] <- .COMO_APLICAR_REGLA_DBI
  salida[otras] <- .REMEDIO_REGLA_OTRAS_FILAS
  salida
}

# Resumen por metrica de UNA tabla. Es lo que se sube al nivel coleccion antes
# de descartar el perfil: `n_columnas x n_metricas` filas de estado, acotado,
# frente a las decenas de miles de campos del perfil de la muestra. Sin esto,
# un motor que rechaza un agregado producia un informe INDISTINGUIBLE de uno
# donde todo se midio.
.resumen_metricas_tabla <- function(registro) {
  vacio <- list(
    n = NA_real_, calculadas = NA_real_, no_disponibles = NA_real_,
    no_medidas = NA_real_, detalle = NULL
  )
  if (!is.data.frame(registro) || !nrow(registro) ||
      !all(c("columna", "metrica", "estado") %in% names(registro))) {
    return(vacio)
  }
  estado <- as.character(registro$estado)
  no_calculada <- !(estado %in% "calculado")
  list(
    n = as.numeric(nrow(registro)),
    calculadas = as.numeric(sum(estado %in% "calculado")),
    no_disponibles = as.numeric(sum(estado %in% "no_disponible")),
    no_medidas = as.numeric(sum(no_calculada)),
    detalle = registro[no_calculada, , drop = FALSE]
  )
}

# Las divergencias de corroboracion no son un agregado SQL rechazado: son una
# diferencia declarada entre dos bloques del mismo perfil. Si se descarta el
# perfil, igual tienen que conservarse por columna y metrica para no convertir
# una evidencia publicada en silencio.
.cobertura_divergencias_metricas <- function(registro, fila) {
  vacia <- .cobertura_metricas_vacia()
  if (!is.data.frame(registro) || !nrow(registro) ||
      !all(c("bloque", "elemento", "estado", "motivo",
             "como_resolverlo") %in% names(registro))) {
    return(vacia)
  }
  indices <- which(
    as.character(registro$bloque) == "corroboracion" &
      as.character(registro$estado) == "divergencia"
  )
  if (!length(indices)) return(vacia)
  elemento <- as.character(registro$elemento[indices])
  tiene_metrica <- grepl("::", elemento, fixed = TRUE, useBytes = TRUE)
  columna <- rep(NA_character_, length(elemento))
  metrica <- elemento
  columna[tiene_metrica] <- sub("::.*$", "", elemento[tiene_metrica])
  metrica[tiene_metrica] <- sub("^.*::", "", elemento[tiene_metrica])
  data.frame(
    tabla = rep(fila$tabla, length(indices)),
    esquema = rep(fila$esquema, length(indices)),
    identificador = rep(fila$identificador, length(indices)),
    columna = columna,
    metrica = metrica,
    estado = as.character(registro$estado[indices]),
    motivo = as.character(registro$motivo[indices]),
    como_resolverlo = as.character(registro$como_resolverlo[indices]),
    stringsAsFactors = FALSE
  )
}

#' Perfilar una colección declarada
#'
#' Recorre las tablas declaradas en [coleccion()] y devuelve **una fila por
#' tabla** con su resumen exacto, más la cobertura de lo que no se pudo medir o
#' no se solicitó.
#'
#' Conserva el resumen calculado en SQL sobre toda la tabla, que es acotado, y
#' **no** retiene el perfil de la muestra de cada tabla, que es el objeto
#' pesado: con cientos de tablas eso no entra en memoria. `conservar_perfiles`
#' permite retenerlos cuando la colección es chica y se los necesita.
#'
#' Cada fila de `cobertura_coleccion` nombra la tabla con las tres partes de su
#' identidad —`catalogo`, `esquema` y `tabla`—, las mismas que [coleccion()]
#' declaró. Es lo que permite que el motivo siga pegado a la tabla cuando el
#' número sube de nivel: sin el catálogo, una tabla declarada como
#' `catalogo.esquema.tabla` se publicaría río abajo como `esquema.tabla`.
#'
#' **Lo que no se pudo medir se declara, y nunca a cero.** Una tabla que la
#' credencial no puede leer, un objeto que no es una tabla base y una tabla
#' vacía van a `cobertura_coleccion` con su motivo y su `como_resolverlo`. Un
#' motor que rechaza un agregado —o una columna cuyo tipo no lo admite— va a
#' `cobertura_metricas`, con una fila por columna y métrica, y deja además una
#' línea de resumen en `cobertura_coleccion`. Una tabla cuyo catálogo de
#' permisos no contestó se perfila con la lectura de siempre y deja una fila de
#' alcance `permisos_columnas`: si tiene columnas enmascaradas, sus métricas
#' describen la máscara. Esa cobertura por métrica **se
#' calcula antes de descartar el perfil**, así que existe también con
#' `conservar_perfiles = FALSE`. En bases institucionales los permisos parciales
#' son el caso normal, no el borde.
#'
#' **Donde no hubo medición va `NA`, no `0`.** Una tabla vacía deja
#' `prop_faltantes` en `NA` en todas sus columnas, y entonces
#' `prop_faltantes_maxima` y `n_columnas_sin_faltantes` también quedan en `NA`:
#' un máximo de `-Inf` saldría del `[0, 1]` que el paquete promete y ordenaría
#' la tabla como la de mejor calidad de la base, y un conteo afirmaría algo
#' sobre una tabla de la que no se sabe nada. `n_columnas_medidas` declara
#' sobre cuántas columnas se conoce la proporción de ausentes, para que los dos
#' números anteriores se lean con su alcance.
#'
#' **No hay lectura instantánea.** Perfilar una colección son muchas consultas y
#' la base puede cambiar entre ellas: una tabla puede truncarse después de que se
#' contaron sus filas. Por eso cada fila declara el `momento` en que se midió y
#' `meta$snapshot` declara que no lo hubo.
#'
#' Cada fila de `resumen_coleccion` trae `universo`, que nombra el universo de
#' las metricas SQL que alimentan sus agregados. En particular, con
#' `universo = "muestra_motor"`, `n_filas` sigue siendo el conteo de la tabla
#' completa pero las proporciones observadas declaran que provienen de la
#' muestra, en vez de presentarse como cifras de la tabla entera.
#'
#' `meta$lecturas` conserva el SQL emitido por las tablas perfiladas, con su
#' identidad, aunque `conservar_perfiles = FALSE`. `sql_perfil()` lo devuelve
#' como una tabla unica; los perfiles completos siguen disponibles por tabla
#' cuando se pidio conservarlos.
#'
#' **Los argumentos que nombran columnas se reparten por tabla.** Son
#' `columnas_opcionales`, `aplicabilidad`, `clave`, `orden_muestra`, `dominios`,
#' `periodos`, `columnas_codigo` y `columnas_personales`. Cada tabla recibe lo que
#' nombra columnas suyas; una `clave` o un `orden_muestra` de varias columnas, sólo
#' la que las tiene todas. Donde una no corresponde —la tabla no
#' tiene la columna declarada, o alguna de las que su regla nombra— no se
#' aplica: la tabla se perfila completa, con resumen y con muestra,
#' `cobertura_coleccion` lo dice con el alcance `declaracion_no_aplicada` y la
#' colección avisa una vez por declaración. Una columna que no está en ninguna
#' tabla es un nombre mal escrito y se rechaza antes de leer. Para saberlo, la
#' colección pregunta las columnas de cada tabla por metadatos, sólo cuando se
#' usa alguno de esos argumentos. `columnas_sin_ceros`, `columnas_no_negativas` y
#' `normalizar` no afectan a la tabla que no tiene la columna, y, como en
#' [perfilar()], un nombre que no está en ninguna no se rechaza.
#'
#' Una declaración vale en toda tabla que tenga una columna con ese nombre:
#' [coleccion()] no tiene declaraciones por tabla, salvo las de ausencia. Si un
#' nombre significa cosas distintas en dos tablas, perfilarlas por separado. Con
#' `columnas_personales`, la tabla que no tiene el nombre exacto pero sí uno que
#' sólo difiere en mayúsculas o tildes protege esa columna.
#'
#' **La declaración de ausencias, por tabla.** `sentinelas_numericos` y
#' `cadenas_ausencia` aceptan, además del vector que vale para todas las tablas,
#' una lista nombrada por identificador de tabla —como `columnas_candidatas` de
#' [relaciones_coleccion()]— cuyos elementos son lo que acepta [perfilar()]: un
#' vector o una lista por columna, `list(personas = list(edad = 99))`. Las
#' tablas que la lista no nombra reciben el valor por omisión, y un nombre que
#' no es tabla de la colección es un error antes de leer
#' (`lupa_error_argumento_dbi`), como un valor que [perfilar()] rechaza, en el
#' vector o en la lista. [ausencias_desde_propuesta()] arma esta lista.
#'
#' @section Reanudar una corrida cortada:
#' Una colección grande puede tardar horas. Con `directorio_reanudacion`, cada
#' tabla que se perfila sin consultas fallidas se guarda en ese directorio en
#' cuanto termina —un subdirectorio por corrida—, y si la corrida se corta —el
#' proceso muere, se cae la máquina, se la interrumpe, o la conexión se pierde,
#' que corta la llamada con `lupa_error_conexion_dbi`— la misma llamada con
#' `reanudar = TRUE` y una conexión nueva sigue
#' desde ahí: las tablas guardadas no vuelven a consultar la base, y se vuelven
#' a perfilar las que faltan, las que tuvieron alguna consulta fallida y las que
#' no se pudieron perfilar. La tabla que se estaba leyendo cuando la conexión
#' se perdió no se guarda, y se rehace. El objeto que se devuelve es el mismo
#' que el de una corrida sin
#' cortes, salvo lo que describe la ejecución: `meta$inicio`, `meta$fin`, la
#' duración de cada consulta en `meta$lecturas` y `resumen_coleccion$momento`,
#' que para una tabla reusada es el de su medición original. `meta$reanudacion`
#' dice qué corrida se siguió y, por tabla, si se reusó o se perfiló y por qué.
#'
#' * `reanudar = FALSE` (por omisión) empieza siempre una corrida nueva, aunque
#'   el directorio tenga otras. `reanudar = TRUE` sigue la corrida compatible
#'   más reciente y dice de cuándo es. Si esa ya terminó con todas sus tablas, o
#'   si no hay ninguna compatible, se niega con un error de clase
#'   `lupa_error_reanudacion` que dice por qué —`e$motivo` es `"terminada"`,
#'   `"sin_corrida"`, `"bloqueada"`, `"base_cambiada"`, …— y no empieza otra
#'   por su cuenta. No vuelve a una corrida sin terminar más vieja que una
#'   terminada: publicaría datos más viejos que una medición completa.
#' * Compatible es la misma base, las mismas tablas declaradas y en el mismo
#'   orden, los mismos argumentos —el error nombra el que difiere— y la misma
#'   versión de lupa, de R y del controlador. `fecha` no cuenta: la corrida
#'   reanudada usa la de la original, aunque se pase otra, y lo avisa, porque
#'   `fecha` cambia los hallazgos de fechas.
#' * La base se reconoce por su archivo: en SQLite y DuckDB, la ruta que da el
#'   motor de cada base que nombra la colección. Una base en memoria o temporal
#'   no sobrevive al proceso y se rechaza. En un motor de servidor la
#'   reanudación se rechaza por ahora: la identidad que declara cada servidor
#'   todavía no está comprobada, y sin ella podría mezclar tablas de dos bases.
#'   No se guardan la conexión ni sus credenciales.
#' * Si la base cambió desde el corte —se escribió, o el archivo se reemplazó
#'   por otro en la misma ruta, y cambió su tamaño o su fecha de
#'   modificación—, no se reanuda: las tablas guardadas la describirían como
#'   era y las que faltan como es, y el resultado no sería el de ninguna
#'   corrida. El error (`e$motivo` es `"base_cambiada"`) dice qué cambió; una
#'   corrida nueva, con `reanudar = FALSE`, la mide entera. Abrir, leer y
#'   perfilar la base no cuentan como cambio.
#' * Se rechaza con `proteger_datos_personales = TRUE` o
#'   `incluir_valores = FALSE`: para que lo reanudado sea igual habría que
#'   guardar en el disco los mensajes del motor tal como llegaron y los valores
#'   protegidos, que es lo que esa protección promete no publicar. Y con un
#'   argumento que no se puede comparar entre dos sesiones —un ambiente, un
#'   objeto S4—.
#' * Dos procesos no siguen la misma corrida a la vez: la toma el primero. El
#'   bloqueo se suelta al terminar, ante un error y ante una interrupción; si el
#'   proceso murió de golpe —`kill -9`, `SIGTERM`, un corte de luz— queda
#'   tomado, y el error dice qué proceso lo tomó, en qué máquina, desde cuándo y
#'   qué directorio borrar si se sabe que ese proceso ya no corre. lupa no lo
#'   borra solo.
#' * El directorio guarda el perfil completo de cada tabla, con lo que el
#'   perfil publica de los datos: tratarlo como a los datos. Las corridas no se
#'   borran solas.
#'
#' @param coleccion Objeto creado por [coleccion()].
#' Una colección **guardada por una versión anterior** se perfila igual: las
#' columnas que a un objeto viejo le faltan —`catalogo`, `tipo`, `declaracion`—
#' se completan con el valor que significa «esta colección no lo declaró»,
#' mientras `identificador` y `referencia`, que son derivados, se recalculan con
#' las mismas funciones que los arman. Lo único que no se puede inventar es
#' `tabla`, que es el nombre mismo: su ausencia se rechaza nombrando la columna.
#' Así una columna faltante no corta la corrida con un error que no nombra ni la
#' columna ni la tabla, ni deja **cero** tablas perfiladas sin abortar: ante un
#' fallo parcial se devuelve lo medido con su alcance declarado.
#'
#' @param muestra Filas solicitadas por tabla para el bloque en memoria. Por
#'   omision `Inf`: cada tabla se trae entera. El resumen por tabla se calcula en
#'   el motor y no depende de esto; lo que depende son los diagnosticos que miran
#'   los valores en R. Acotarlo con `muestra = n` es mas rapido a cambio de mirar
#'   menos filas, y sobre una coleccion grande conviene mirar antes
#'   [plan_perfilado_dbi()] tabla por tabla.
#' @param bloque_muestra Qué bloques se solicitan en cada tabla: `"con_muestra"`
#'   (por omisión) calcula también el perfil de la muestra, o
#'   `"solo_agregados"` evita leerla y devuelve sólo los agregados SQL. Se pasa
#'   al mismo argumento de [perfilar_dbi()] para que todas las tablas de la
#'   colección respeten la misma decisión.
#' @param conservar_perfiles Si se retienen los objetos `perfil_dbi` completos.
#'   Por omisión `FALSE`. Retenidos y con la protección activa, cada uno se
#'   protege además con los
#'   valores protegidos de las **demás** tablas de la colección: una
#'   observación de `movimientos` que cita la cédula y el nombre de un cliente
#'   se tapa aunque `movimientos` no tenga ninguna columna personal, porque la
#'   colección es un solo objeto. Esos valores se leen de la base, una consulta
#'   por columna protegida, con la regla de [perfilar()] —también la de los
#'   rellenos, con sus frecuencias—; si alguna lectura falla —también si una
#'   tabla entera no se pudo perfilar, por ejemplo porque el rol no tiene
#'   permiso sobre ella, o no se perfiló porque se declaró de otro tipo
#'   —`tipo = "vista"`—: sus valores son desconocidos—, o una tabla no
#'   se pudo clasificar porque su muestra no se leyó, en los perfiles
#'   de las otras tablas se tapan los valores y la evidencia de las columnas no
#'   personales, y `resumen_tabla$meta$proteccion_personal$otras_tablas` dice
#'   por qué. Y con esa regla, una columna que copia SIN su verificador los
#'   documentos protegidos de OTRA tabla —`tramites.ref` con la cédula de
#'   `personas` sin el dígito— se protege entera, como la que los copia en su
#'   propia tabla, y su fundamento dice de qué tabla salen: sus valores
#'   distintos se leen de la base, una consulta por columna no protegida que
#'   publica un número de seis cifras o más, que la muestra clasificó como
#'   documento o cuyos valores la muestra describe como cifras con
#'   separadores —`"4.685.467,00"`, `"4 685 467.0"`, `"4.685467e6"`, aunque
#'   los acompañe un `"S/D"`—, con la misma expresión con que la leyó
#'   [perfilar_dbi()] —`money` y `real` convertidos—; la prueba es sobre la
#'   tabla entera y en cualquier orden de las tablas, y la tabla con una copia
#'   se vuelve a perfilar con esa columna como personal; si la lectura o el
#'   nuevo perfil fallan, el perfil de esa tabla se cierra igual. Limitación
#'   conocida: ese nuevo perfil reemplaza al conservado, pero
#'   `resumen_coleccion`, `cobertura_coleccion`, `cobertura_metricas` y
#'   `meta$lecturas` quedan con lo del primero —los estados de las métricas
#'   de la copia dicen `calculado` donde el perfil dice que se ocultaron—; no
#'   publican sus valores. Con esos valores se barren también `cobertura_coleccion`,
#'   `cobertura_metricas` y `meta$lecturas`, que juntan los motivos de todas
#'   las tablas. Con o sin retenerlos, esos tres campos, los perfiles
#'   retenidos y el mensaje del motor de cada tabla pasan además por el piso
#'   con los valores que las tablas leyeron y que un mensaje del motor puede
#'   llevar —todo valor con letras,
#'   porque cualquier palabra puede ser el nombre de una columna de otra tabla,
#'   y el número que el mensaje no omite entero, como `"099;123;456"`, escrito
#'   con un signo que no une; ver [perfilar_dbi()]—, sin consultas de más: así
#'   se tapa el mensaje de una vista que cita `"Campos Cadena"`, la celda de su
#'   tabla base; y con perfiles retenidos y una tabla base incompleta —una
#'   columna protegida `ntext` de SQL Server, que no admite el `GROUP BY` que
#'   lee sus valores— el piso no se limita a las tablas completas, y el motivo
#'   de la vista no cita el valor entero. De cada uno se guarda una huella
#'   —ocho bytes de su forma plegada y sin separadores— y no el texto: la
#'   memoria no crece con el
#'   largo de los nombres que se leen, y un tramo del mensaje con la huella de
#'   uno se tapa como esté escrito; dos formas con la misma huella, una en
#'   2^52, sólo pueden tapar de más. Y cada mensaje del motor se guarda como
#'   llegó mientras dura la colección —en memoria; nunca entra al objeto— y al
#'   final se vuelve a leer con todo lo que la colección leyó: con una vista
#'   perfilada antes que su tabla base, el piso todavía no conoce el nombre
#'   cuando llega el mensaje, y releer el texto ya tapado dejaría su resto
#'   —`"De Los Campos"` de `"María De Los Campos"` en SQL Server en sueco,
#'   `"Campos Cadena"` después de un apodo entre comillas—. El orden de las
#'   tablas no cambia lo que se
#'   publica; lo vuelto a leer reemplaza a lo publicado sólo si publica menos.
#'   La relectura corre también después del cruce entre tablas, sobre lo que
#'   el cruce escribe: el motivo de `otras_tablas` lleva el mensaje del motor
#'   de la tabla que no se pudo leer, y con la vista antes que su base citaría
#'   ese resto. En ese cierre, un valor igual al nombre de una tabla o de un
#'   esquema de la colección no se tapa: es estructura, como en
#'   [perfilar_dbi()].
#'   Se reemplaza el texto tal como se publicó: si el piso de la propia tabla
#'   ya lo cambió —porque el mensaje cita entero, además, un valor protegido de
#'   esa misma tabla—, la relectura no lo encuentra y queda sólo el piso de las
#'   huellas, que tapa los valores enteros y no el resto.
#'   Y los avisos de consola de cada tabla se
#'   emiten al final, después del mismo piso que esos tres campos, con o sin
#'   perfiles: emitido en el momento, el aviso de una vista perfilada antes que
#'   su tabla base citaría la celda. También si la colección se corta —una
#'   interrupción, un error— después de leer alguna tabla: los avisos juntados
#'   salen por ese mismo piso, con los valores conocidos hasta el corte.
#'   [perfilar_dbi()] sobre una tabla sola protege sólo con los de esa tabla.
#'   Sin protección (`proteger_datos_personales = FALSE`) no se cruza nada:
#'   cada perfil retenido sale como lo dio su tabla, también si otra no se
#'   pudo perfilar.
#' @param cobertura_metricas Qué se sube a `cobertura_metricas`: `"no_medidas"`
#'   (por omisión) sólo las métricas que no se calcularon, `"completa"` todas
#'   con su estado, `"ninguna"` para omitirla. Los conteos por tabla de
#'   `resumen_coleccion` no dependen de esta elección.
#' @param tope_cobertura_metricas Máximo de filas de `cobertura_metricas`. El
#'   total real queda siempre en `meta$n_metricas_no_medidas`, aunque la tabla
#'   se haya recortado.
#' @param ... Argumentos enviados a [perfilar_dbi()]. `proteger_datos_personales`
#'   vale para toda la colección: sin protección, el mensaje de un error del
#'   motor se publica entero —el literal que hizo fallar la lectura y el SQL—
#'   también en `cobertura_coleccion`, `cobertura_metricas`, `meta$lecturas` y
#'   los avisos; ver la sección «Datos personales» de [perfilar_dbi()].
#'   Lo que va a [perfilar()] se valida al entrar, una vez; también la forma
#'   de `columnas_codigo` y `columnas_personales` (`lupa_error_argumento_dbi`).
#'   Los argumentos
#'   propios de [perfilar_dbi()] —`estrategia_distintos`, `max_consultas`,
#'   `umbral_cardinalidad` y los demás— los valida `perfilar_dbi()` en cada
#'   tabla: uno mal escrito deja cada tabla en `cobertura_coleccion` con ese
#'   motivo y sin aviso. Es una limitación conocida: si ninguna tabla se
#'   perfiló, mirar el motivo antes de sospechar de los permisos.
#' @param directorio_reanudacion `NULL` —por omisión: no se guarda nada y la
#'   llamada es la de siempre— o la ruta de un directorio donde guardar la
#'   corrida para poder reanudarla; se crea si no existe. Ver «Reanudar una
#'   corrida cortada».
#' @param reanudar `FALSE` (por omisión) empieza una corrida nueva; `TRUE` sigue
#'   la corrida compatible más reciente de `directorio_reanudacion`. Ver
#'   «Reanudar una corrida cortada».
#'
#' @return Objeto de clase `perfil_coleccion` con `resumen_coleccion`,
#'   `cobertura_coleccion`, `cobertura_metricas`, `meta` y, si se pidió,
#'   `perfiles`. Con `directorio_reanudacion`, `meta$reanudacion` describe la
#'   corrida: `corrida`, `directorio`, `creada`, `intento`, `reanudada`,
#'   `tablas` —una fila por tabla, con `origen` (`"reusada"` o `"perfilada"`),
#'   `motivo` por el que se perfiló y `estado` (`"limpia"`, `"degradada"` o
#'   `"fallida"`)—, `lineas_descartadas` y `fecha`.
#' @export
#' @seealso [coleccion()], [perfilar_dbi()], [relaciones_coleccion()],
#'   [detectar_tablas_codigos()]
#'
#' @examples
#' if (requireNamespace("RSQLite", quietly = TRUE) &&
#'     requireNamespace("DBI", quietly = TRUE)) {
#'   con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
#'   DBI::dbWriteTable(con, "personas", data.frame(id = 1:3, nombre = letters[1:3]))
#'   perfilar_coleccion(coleccion(con, "personas", nombre = "padron"))
#'   DBI::dbDisconnect(con)
#' }
perfilar_coleccion <- function(coleccion, muestra = Inf,
                               conservar_perfiles = FALSE,
                               cobertura_metricas = c("no_medidas", "completa",
                                                      "ninguna"),
                               tope_cobertura_metricas = 20000L,
                               bloque_muestra = c("con_muestra", "solo_agregados"),
                               ..., directorio_reanudacion = NULL,
                               reanudar = FALSE) {
  .fijar_numerica_c()  # LC_NUMERIC en "C" mientras lee de la conexion
  if (!inherits(coleccion, "coleccion_lupa")) {
    .detener(
      "`coleccion` debe ser una colecci\u00f3n declarada por coleccion().",
      call. = FALSE
    )
  }
  if (!is.logical(conservar_perfiles) || length(conservar_perfiles) != 1L ||
      is.na(conservar_perfiles)) {
    .detener("`conservar_perfiles` debe ser TRUE o FALSE.", call. = FALSE)
  }
  .validar_argumentos_reanudacion(directorio_reanudacion, reanudar)
  # Lo que `perfilar_dbi()` no toma por nombre viaja a `perfilar()`, y se valida
  # aca, una vez: tabla por tabla, una `fecha` invalida o una errata hacian
  # fallar cada `perfilar_dbi()` entero y la coleccion perdia los resumenes SQL.
  extras <- list(...)
  hacia_perfilar <- if (is.null(names(extras))) {
    rep(TRUE, length(extras))
  } else {
    is.na(pmatch(names(extras), setdiff(
      names(formals(perfilar_dbi)),
      c("conexion", "tabla", "muestra", "bloque_muestra", "...")
    ), duplicates.ok = FALSE))
  }
  argumentos_perfil <- .argumentos_para_perfilar(extras[hacia_perfilar])
  .validar_argumentos_para_perfilar(
    argumentos_perfil, propios = .ARGUMENTOS_PROPIOS_DBI
  )
  # Y la forma de las columnas declaradas, que vale igual para todas las tablas
  # (ver `.validar_columnas_declaradas_dbi()`); las ausencias, abajo.
  .validar_columnas_declaradas_dbi(argumentos_perfil)
  # La declaracion de ausencias por tabla: una lista nombrada por identificador
  # de tabla, como `columnas_candidatas` de `relaciones_coleccion()`. Cada tabla
  # recibe su elemento -un vector o una lista por columna- y las que la lista
  # no nombra, el valor por omision de `perfilar()`.
  ausencias_de_lista <- .ausencias_por_tabla_coleccion(extras, coleccion)
  # `columnas_opcionales`, `aplicabilidad`, `clave`, `dominios` y `periodos`
  # nombran columnas que no todas las tablas tienen: cada tabla recibe lo que le
  # corresponde, y donde no se aplican se declara (ver
  # `.universo_por_tabla_coleccion()`).
  universo_por_tabla <- .universo_por_tabla_coleccion(extras, coleccion)
  # Los argumentos de una tabla, a partir de los que la coleccion le pasaria a
  # todas (`base`): los de `...` o los de la reanudacion. Una sola funcion para
  # los dos caminos, que es lo que faltaba: la reanudacion no repartia nada.
  argumentos_de_tabla <- function(identificador, base) {
    if (!is.null(ausencias_de_lista)) {
      base <- ausencias_de_lista(identificador, base)
    }
    if (!is.null(universo_por_tabla)) {
      base <- universo_por_tabla$argumentos(identificador, base)
    }
    base
  }
  ausencias_por_tabla <- if (is.null(ausencias_de_lista) &&
                             is.null(universo_por_tabla)) NULL else {
    function(identificador) argumentos_de_tabla(identificador, extras)
  }
  proteger <- .protege_argumentos(argumentos_perfil)
  # `incluir_valores` viaja en `...` hasta cada `perfilar_dbi()`, con el nombre
  # que R le completa: se lee igual, porque tambien decide el mensaje del motor
  # de la coleccion.
  formales_dbi <- setdiff(
    names(formals(perfilar_dbi)),
    c("conexion", "tabla", "muestra", "bloque_muestra", "...")
  )
  completos <- if (is.null(names(extras))) {
    rep(NA_character_, length(extras))
  } else {
    formales_dbi[pmatch(names(extras), formales_dbi, duplicates.ok = FALSE)]
  }
  incluir_valores <- extras[which(completos %in% "incluir_valores")]
  incluir_valores <- if (length(incluir_valores)) incluir_valores[[1L]] else TRUE
  # Sin proteccion, el mensaje del motor se publica entero -el de cada tabla y
  # el de la coleccion-: antes de la primera lectura, y hasta la salida. Ver
  # `.protege_mensaje_motor()`.
  .fijar_proteccion_motor(proteger, incluir_valores = incluir_valores)
  cobertura_metricas <- .elegir_opcion(cobertura_metricas)
  bloque_muestra <- .elegir_opcion(
    bloque_muestra, c("con_muestra", "solo_agregados")
  )
  if (!is.numeric(tope_cobertura_metricas) ||
      length(tope_cobertura_metricas) != 1L ||
      is.na(tope_cobertura_metricas) || tope_cobertura_metricas < 0) {
    .detener(
      "`tope_cobertura_metricas` debe ser un n\u00famero no negativo.", call. = FALSE
    )
  }
  tope_cobertura_metricas <- as.numeric(tope_cobertura_metricas)
  conexion <- coleccion$conexion
  .con_corrida_dbi(conexion, "perfilar una colecci\u00f3n", {
    .validar_conexion_dbi(conexion, accion = "perfilar una colecci\u00f3n")
  # Un objeto de otra generacion del esquema se completa antes de leerlo: el
  # paquete ya establecio ese precedente para `catalogo`, y el recorrido mostro
  # que habia cinco columnas mas en el mismo estado.
  declaradas <- .completar_columnas_coleccion(coleccion$tablas)
  # Con `directorio_reanudacion`, lo que no se puede reanudar se rechaza aca,
  # antes de perfilar, y se toma el bloqueo de la corrida: ver
  # `.preparar_reanudacion_coleccion()`. Sin directorio devuelve NULL sin mirar
  # sus otros argumentos, y el bucle es el de siempre.
  reanudacion <- .preparar_reanudacion_coleccion(
    directorio_reanudacion, reanudar, conexion, declaradas,
    configuracion = list(
      muestra = muestra, conservar_perfiles = conservar_perfiles,
      cobertura_metricas = cobertura_metricas,
      tope_cobertura_metricas = tope_cobertura_metricas,
      bloque_muestra = bloque_muestra
    ),
    extras = extras,
    # El nombre completo de cada argumento de `...`, con las dos reglas de
    # arriba: el de `perfilar_dbi()` si casa con uno de sus formales, el de
    # `perfilar()` si no.
    nombres_extras = if (is.null(names(extras))) {
      rep("", length(extras))
    } else {
      replace(completos, hacia_perfilar, names(argumentos_perfil))
    },
    proteger = proteger, incluir_valores = incluir_valores
  )
  # Si la conexion se pierde, lo ya perfilado queda guardado y el mensaje lo
  # dice: ver `.condicion_conexion_perdida_dbi()`.
  if (!is.null(reanudacion)) .marcar_corrida_reanudable_dbi(conexion)
  # Los nombres de las tablas declaradas, para el mensaje del motor: ver
  # `.sin_literales_motor()`. Cada `perfilar_dbi()` suma los de sus columnas.
  identificadores_previos <- .sumar_identificadores_motor(c(
    declaradas$tabla, declaradas$esquema, declaradas$identificador
  ))
  on.exit(.fijar_identificadores_motor(identificadores_previos), add = TRUE)
  # Y los valores protegidos que lee cada tabla, para el mensaje del motor de
  # las demas: ver `.activar_valores_motor()`.
  valores_motor_previos <- .activar_valores_motor()
  on.exit(.fijar_valores_motor(valores_motor_previos), add = TRUE)
  # Y cada mensaje del motor como llego, para volver a leerlo al final con todo
  # lo que la coleccion leyo: ver `.activar_mensajes_motor()`.
  mensajes_motor_previos <- .activar_mensajes_motor()
  on.exit(.fijar_mensajes_motor(mensajes_motor_previos), add = TRUE)
  nombres_columnas <- character()
  inicio <- Sys.time()
  cobertura <- list()
  metricas <- list()
  lecturas <- list()
  resumenes <- list()
  perfiles <- list()
  protegidos_tablas <- list()
  # El piso final de los textos que la coleccion publica por su cuenta -los
  # motivos de `cobertura_coleccion`, `cobertura_metricas` y `meta$lecturas`, y
  # los avisos de consola-, con los valores que conoce cuando corre: ver abajo,
  # donde se aplica. Una funcion y no un tramo del final, para que el aviso que
  # sale cuando la coleccion se corta pase por el MISMO piso.
  #
  # Primero cada mensaje del motor se vuelve a leer desde
  # como llego, con todo lo que la coleccion leyo (`.repasar_mensajes_motor()`):
  # con la vista leida antes que su tabla base, el piso al armarlo no conocia
  # el nombre y la segunda pasada dejaba su resto. Y el piso con las huellas de
  # lo leido corre tambien con perfiles retenidos: corria solo sin ellos, y con
  # perfiles usaba solo los valores de las tablas completas -una tabla base
  # con una columna protegida `ntext`, que no admite `GROUP BY`, quedaba
  # incompleta y el motivo de la vista citaba su valor ENTERO-.
  piso_final_textos <- function(tablas) {
    pares <- .pares_mensajes_motor()
    tablas <- lapply(tablas, .repasar_mensajes_motor, pares = pares)
    textos_motor <- unlist(lapply(tablas, function(tabla) {
      if (is.data.frame(tabla)) as.character(tabla$motivo)
    }), use.names = FALSE)
    valores <- .valores_conocidos_en(c(textos_motor, .crudos_mensajes_motor()))
    if (conservar_perfiles && length(protegidos_tablas)) {
      completos <- Filter(function(x) isTRUE(x$completo), protegidos_tablas)
      valores_tablas <- unique(unlist(lapply(completos, `[[`, "valores"),
                                      use.names = FALSE))
      fechas_tablas <- unique(unlist(lapply(completos, `[[`, "fechas"),
                                     use.names = FALSE))
      valores <- c(valores, .valores_identificantes(valores_tablas,
                                                    fechas_tablas))
    }
    valores <- unique(valores)
    if (length(valores)) {
      intocables <- unique(c(
        nombres_columnas, as.character(declaradas$tabla),
        as.character(declaradas$esquema),
        as.character(declaradas$identificador)
      ))
      intocables <- intocables[!is.na(intocables) & nzchar(intocables)]
      tablas <- lapply(tablas, function(tabla) {
        .proteger_textos_salida(tabla, valores, intocables = intocables)
      })
    }
    tablas
  }
  # Y los avisos de consola de cada `perfilar_dbi()`, que se juntan y se emiten
  # al final, despues del mismo piso que los tres campos de motivos: ver
  # `.emitir_avisos_coleccion()`. Si la coleccion se cortaba despues
  # de leer una tabla y antes del piso final -una interrupcion, un error-, los
  # avisos juntados salian como llegaron, y el de una vista leida antes que su
  # tabla base citaba el celular protegido que la coleccion ya habia leido.
  # Ahora pasan por el mismo piso tambien al salir, con los valores que se
  # conocian. Si el piso falla, el texto del aviso no se publica.
  avisos_tablas <- list()
  if (!is.null(universo_por_tabla)) avisos_tablas <- universo_por_tabla$avisos
  avisos_emitidos <- FALSE
  on.exit(if (!avisos_emitidos && length(avisos_tablas)) {
    .emitir_avisos_coleccion(avisos_tablas, tryCatch(
      piso_final_textos(list(
        avisos = .tabla_avisos_coleccion(avisos_tablas)
      ))[["avisos"]]$motivo,
      error = function(e) rep(.LITERAL_MOTOR_OMITIDO, length(avisos_tablas))
    ))
  }, add = TRUE, after = FALSE)
  # TODO camino que saltea una tabla pasa por aca: la cobertura dice por que, y
  # la tabla queda registrada como no leida, asi que las demas cierran del lado
  # seguro -sus valores protegidos son tan desconocidos como los de una tabla
  # ilegible-. Con solo las dos tablas que fallan registradas, el objeto
  # declarado `tipo = "vista"` seguia haciendo `next` antes de registrarse: el
  # perfil conservado de `movimientos` publicaba la cedula y el nombre de los
  # clientes de la vista y `otras_tablas` no decia nada. Medido.
  # Una regla escrita tres veces es una regla escrita una vez.
  saltear_tabla <- function(motivo, como_resolverlo, motivo_protegidos) {
    cobertura[[length(cobertura) + 1L]] <<- .fila_cobertura_coleccion(
      fila, "tabla", motivo, como_resolverlo
    )
    if (conservar_perfiles) {
      protegidos_tablas[[identificador]] <<- .tabla_ilegible_coleccion(
        identificador, motivo_protegidos
      )
    }
    invisible(NULL)
  }
  n_metricas_no_medidas <- 0
  n_divergencias <- 0L
  filas_metricas <- 0
  metricas_truncadas <- FALSE

  # Una coleccion es el caso donde mas se nota el silencio: son muchas tablas y
  # cada una puede tardar minutos. La barra avanza por tabla -un total conocido-
  # y dice cual esta perfilando, que es lo que permite saber si una se trabo.
  # Con dos tablas o menos no aparece: termina antes de servir.
  barra_tablas <- if (.progreso_activo(nrow(declaradas), 3)) {
    cli::cli_progress_bar(
      "Perfilando tablas", total = nrow(declaradas),
      .envir = environment(), clear = TRUE
    )
  } else NULL

  for (i in seq_len(nrow(declaradas))) {
    fila <- declaradas[i, , drop = FALSE]
    identificador <- fila$identificador
    if (!is.null(barra_tablas)) {
      try(
        cli::cli_progress_update(
          id = barra_tablas, set = i - 1L,
          status = .marcar_para_exhibir(identificador)
        ),
        silent = TRUE
      )
    }
    if (!identical(fila$tipo, "tabla")) {
      saltear_tabla(
        paste0(
          "El objeto se declar\u00f3 como '", fila$tipo,
          "' y no como tabla base; no se perfil\u00f3."
        ),
        paste(
          "Declarar el objeto con tipo 'tabla' si corresponde perfilarlo, o",
          "perfilar la tabla base que lo respalda."
        ),
        paste0("se declar\u00f3 '", fila$tipo, "' y no se perfil\u00f3")
      )
      next
    }
    # Una tabla ya guardada por una corrida que se corto entra al bucle con lo
    # mismo que traeria `perfilar_dbi()` -su perfil, su `momento` y sus avisos,
    # en orden-, y todo lo que sigue corre igual que sin cortes.
    guardado <- if (is.null(reanudacion)) NULL else reanudacion$leer(i)
    if (!is.null(guardado)) {
      momento <- guardado$momento
      referencia <- declaradas$referencia[[i]]
      avisos_tablas <- c(avisos_tablas, guardado$avisos)
      perfil <- guardado$perfil
    } else {
      momento <- Sys.time()
      referencia <- declaradas$referencia[[i]]
      avisos_antes <- length(avisos_tablas)
      perfil <- tryCatch(
        withCallingHandlers(
          if (is.null(reanudacion)) {
            if (is.null(ausencias_por_tabla)) {
              perfilar_dbi(
                conexion, referencia, muestra = muestra,
                bloque_muestra = bloque_muestra, ...
              )
            } else {
              do.call(perfilar_dbi, c(
                list(conexion, referencia, muestra = muestra,
                     bloque_muestra = bloque_muestra),
                ausencias_por_tabla(identificador)
              ))
            }
          } else {
            # Con la `fecha` de la corrida que se reanuda. Por una funcion de
            # `...` y no con los valores en la llamada, para que `perfilar_dbi()`
            # se vea llamada igual que siempre.
            do.call(function(...) {
              perfilar_dbi(
                conexion, referencia, muestra = muestra,
                bloque_muestra = bloque_muestra, ...
              )
            }, argumentos_de_tabla(identificador, reanudacion$argumentos))
          },
          warning = function(w) {
            avisos_tablas[[length(avisos_tablas) + 1L]] <<- w
            invokeRestart("muffleWarning")
          }
        ),
        error = function(e) {
          .repropagar_transaccion_dbi(e)
          e
        }
      )
      # En el borde de la tabla, sin ningun resultado abierto: si el
      # controlador reabrio la sesion sin avisar, la tabla que sigue se leeria
      # en otra. No cuesta una sentencia.
      .comprobar_sesion_corrida_dbi(conexion)
      # Fuera del `tryCatch`: si no se puede guardar, la llamada se corta, en
      # lugar de seguir sin punto de reanudacion.
      if (!is.null(reanudacion)) {
        reanudacion$comprometer(
          i, momento, perfil,
          avisos_tablas[seq_len(length(avisos_tablas) - avisos_antes) +
                          avisos_antes]
        )
      }
    }
    if (inherits(perfil, "condition")) {
      # Una tabla que no se pudo leer tambien deja sin verificar a las demas:
      # sus valores protegidos son desconocidos. Se hacia `next` antes de
      # registrarla y `.proteger_perfiles_entre_tablas()` solo miraba las
      # registradas: con un rol sin permiso sobre `clientes`, el perfil
      # conservado de `movimientos` publicaba en su moda la cedula y el nombre
      # del cliente. Medido. En bases institucionales los
      # permisos parciales son el caso normal.
      saltear_tabla(
        paste0("No se pudo perfilar la tabla: ", .mensaje_motor(perfil)),
        .como_resolver_tabla_ilegible(fila),
        "no se pudo perfilar"
      )
      next
    }
    # Desestructurar tambien va dentro del `tryCatch`. Si `perfilar_dbi()` no
    # falla pero devuelve algo con otra forma -una version distinta del paquete,
    # un objeto a medio construir-, el error al leer sus piezas no estaba
    # capturado y **rompia el bucle entero**: se perdian todas las tablas ya
    # perfiladas y el usuario no recibia ni el resumen ni la cobertura. Un
    # silencio total es el peor resultado posible para este paquete.
    piezas <- tryCatch({
      resumen <- perfil$resumen_tabla
      if (is.null(resumen) || is.null(resumen$columnas)) {
        .detener("el perfil no trae `resumen_tabla$columnas`", call. = FALSE)
      }
      muestra_perfil <- perfil$perfil_muestra
      cobertura_filas_analizadas <- .cobertura_dbi_vacia()
      if (!is.null(muestra_perfil) &&
          (is.null(muestra_perfil$meta) ||
           !"filas_analizadas" %in% names(muestra_perfil$meta))) {
        # Un perfil presente sin este campo no permite afirmar cuantas filas
        # vio el consumidor. No se convierte en NULL silenciosamente: la
        # ausencia queda en la misma cobertura que el resto de la via DBI.
        cobertura_filas_analizadas <- .registro_cobertura_dbi(
          "perfil_muestra", fila$identificador, "no_disponible",
          "no_disponible:perfil_muestra_filas_analizadas_ausente",
          paste(
            "El perfil de muestra no declara `meta$filas_analizadas`; no se",
            "puede resumir su cobertura sin inventar el denominador."
          )
        )
      }
      list(
        filas = resumen$meta$filas,
        analizadas = if (is.null(muestra_perfil) ||
                         nrow(cobertura_filas_analizadas)) {
          NA_real_
        } else {
          muestra_perfil$meta$filas_analizadas
        },
        prop_faltantes = resumen$columnas$prop_faltantes,
        n_columnas = nrow(resumen$columnas),
        # Se lee ANTES de descartar el perfil: es la unica oportunidad.
        sql = resumen$sql,
        cobertura_tabla = if (is.data.frame(resumen$cobertura)) {
          resumen$cobertura
        } else {
          .cobertura_dbi_vacia()
        },
        universo = if (is.null(resumen$meta$universo)) {
          NA_character_
        } else {
          as.character(resumen$meta$universo)
        },
        cobertura_muestra = rbind(resumen$cobertura[
          resumen$cobertura$bloque == "perfil_muestra", , drop = FALSE
        ], cobertura_filas_analizadas),
        permisos_sin_consultar = resumen$meta$permisos_sin_consultar
      )
    }, error = function(e) e)
    if (inherits(piezas, "condition")) {
      saltear_tabla(
        paste0(
          "La tabla se perfil\u00f3 pero su resultado no tiene la forma esperada: ",
          .mensaje_motor(piezas)
        ),
        paste(
          "Comprobar que la versi\u00f3n instalada de lupa y la que produjo el",
          "perfil sean la misma."
        ),
        "no se pudo perfilar"
      )
      next
    }
    filas_tabla <- piezas$filas
    analizadas <- piezas$analizadas
    prop_faltantes <- piezas$prop_faltantes
    n_filas_tabla <- as.numeric(
      if (length(filas_tabla)) filas_tabla[[1L]] else NA_real_
    )

    # Nunca `na.rm = TRUE` sobre un conjunto que puede ser entero de `NA`:
    # `max()` devuelve `-Inf` y `sum()` devuelve `0`, y las dos cosas son
    # afirmaciones sobre algo que no se midio.
    conocidas <- prop_faltantes[!is.na(prop_faltantes)]
    n_columnas_medidas <- as.numeric(length(conocidas))
    prop_maxima <- if (length(conocidas)) max(conocidas) else NA_real_
    sin_faltantes <- if (length(conocidas)) {
      as.numeric(sum(conocidas %in% 0))
    } else NA_real_

    estado_metricas <- .resumen_metricas_tabla(piezas$sql)
    if (!is.na(estado_metricas$no_medidas)) {
      n_metricas_no_medidas <- n_metricas_no_medidas + estado_metricas$no_medidas
    }
    divergencias_metricas <- .cobertura_divergencias_metricas(
      piezas$cobertura_tabla, fila
    )
    if (nrow(divergencias_metricas)) {
      n_divergencias <- n_divergencias + nrow(divergencias_metricas)
      cobertura[[length(cobertura) + 1L]] <- .fila_cobertura_coleccion(
        fila, "divergencias",
        paste0(
          "El perfil interno declar\u00f3 ", nrow(divergencias_metricas),
          if (nrow(divergencias_metricas) == 1L) {
            " divergencia entre sus bloques. El detalle por columna y"
          } else {
            " divergencias entre sus bloques. El detalle por columna y"
          },
          " m\u00e9trica queda en `cobertura_metricas`."
        ),
        paste(
          "Revisar la divergencia y repetir bajo una lectura consistente si",
          "se necesita decidir cu\u00e1l valor representa al dato."
        )
      )
    }

    permisos_sin_consultar <- .cobertura_permisos_sin_consultar_coleccion(
      piezas$permisos_sin_consultar, fila
    )
    if (!is.null(permisos_sin_consultar)) {
      cobertura[[length(cobertura) + 1L]] <- permisos_sin_consultar
    }

    if (is.data.frame(piezas$sql) && nrow(piezas$sql)) {
      lecturas[[length(lecturas) + 1L]] <- cbind(
        data.frame(
          tabla = rep(fila$tabla, nrow(piezas$sql)),
          esquema = rep(fila$esquema, nrow(piezas$sql)),
          identificador = rep(identificador, nrow(piezas$sql)),
          stringsAsFactors = FALSE
        ),
        piezas$sql
      )
    }

    resumenes[[length(resumenes) + 1L]] <- data.frame(
      tabla = fila$tabla,
      esquema = fila$esquema,
      identificador = identificador,
      n_columnas = as.numeric(piezas$n_columnas),
      n_filas = n_filas_tabla,
      # Agregados exactos sobre toda la tabla, calculados en SQL: se conservan
      # porque son acotados. El perfil de la muestra, que es el objeto pesado,
      # no se retiene salvo que se pida.
      prop_faltantes_maxima = prop_maxima,
      n_columnas_sin_faltantes = sin_faltantes,
      n_columnas_medidas = n_columnas_medidas,
      n_metricas_declaradas = estado_metricas$n,
      n_metricas_calculadas = estado_metricas$calculadas,
      n_metricas_no_disponibles = estado_metricas$no_disponibles,
      universo = piezas$universo,
      muestra_solicitada = if (identical(bloque_muestra, "con_muestra")) {
        as.numeric(muestra)
      } else NA_real_,
      muestra_analizada = as.numeric(
        if (length(analizadas)) analizadas[[1L]] else NA_real_
      ),
      momento = momento,
      stringsAsFactors = FALSE
    )

    cobertura_muestra <- piezas$cobertura_muestra
    if (is.data.frame(cobertura_muestra) && nrow(cobertura_muestra)) {
      estados_muestra <- as.character(cobertura_muestra$estado)
      indice_estado <- which(estados_muestra %in%
        c("no_solicitado", "no_disponible"))[1L]
      if (!is.na(indice_estado)) {
        estado_muestra <- estados_muestra[[indice_estado]]
        alcance_muestra <- if (identical(estado_muestra, "no_solicitado")) {
          "muestra_no_solicitada"
        } else {
          "muestra_no_disponible"
        }
        cobertura[[length(cobertura) + 1L]] <- .fila_cobertura_coleccion(
          fila, alcance_muestra,
          as.character(cobertura_muestra$motivo[[indice_estado]]),
          as.character(cobertura_muestra$como_resolverlo[[indice_estado]])
        )
      }
    }

    # Una declaracion de la coleccion que esta tabla no puede recibir -la
    # columna no esta- no se le aplico, y se dice.
    declaracion_omitida <- if (is.null(universo_por_tabla)) NULL else
      universo_por_tabla$omitidas(identificador)
    if (is.data.frame(declaracion_omitida) && nrow(declaracion_omitida)) {
      cobertura[[length(cobertura) + 1L]] <- .fila_cobertura_coleccion(
        fila, "declaracion_no_aplicada",
        .motivo_declaracion_no_aplicada(declaracion_omitida),
        paste(
          "Nada, si la columna no corresponde a esta tabla. Para declarar",
          "distinto en cada tabla, perfilarlas por separado o partir la",
          "colecci\u00f3n."
        )
      )
    }

    # Una tabla vacia no es un caso exotico: es rutina institucional -tabla
    # recien creada, staging truncada, particion del mes que viene-. Antes se
    # informaba como exito con `-Inf` y ceros; ahora se declara.
    if (!is.na(n_filas_tabla) && n_filas_tabla == 0) {
      cobertura[[length(cobertura) + 1L]] <- .fila_cobertura_coleccion(
        fila, "tabla_vacia",
        paste(
          "La tabla tiene cero filas: se ley\u00f3 su estructura pero no hay nada",
          "que medir. Las proporciones quedan en NA, no en cero."
        ),
        paste(
          "Comprobar si la tabla deber\u00eda tener datos -staging truncada,",
          "partici\u00f3n futura, carga pendiente-. Si est\u00e1 vac\u00eda por dise\u00f1o, no",
          "hay nada que corregir."
        )
      )
    } else if (n_columnas_medidas == 0 && piezas$n_columnas > 0) {
      cobertura[[length(cobertura) + 1L]] <- .fila_cobertura_coleccion(
        fila, "medicion_incompleta",
        paste0(
          "La tabla se perfilo pero no se pudo medir la proporci\u00f3n de ",
          "ausentes en ninguna de sus ", piezas$n_columnas,
          if (piezas$n_columnas == 1L) " columna." else " columnas."
        ),
        paste(
          "Revisar `cobertura_metricas` para ver qu\u00e9 rechaz\u00f3 el motor en cada",
          "columna."
        )
      )
    }

    if (!is.na(estado_metricas$no_disponibles) &&
        estado_metricas$no_disponibles > 0 &&
        (is.na(n_filas_tabla) || n_filas_tabla != 0)) {
      detalle <- estado_metricas$detalle
      rechazadas <- detalle[detalle$estado %in% "no_disponible", , drop = FALSE]
      ejemplos <- utils::head(
        paste0(rechazadas$columna, "/", rechazadas$metrica), 3L
      )
      # El resumen NO puede atribuir la causa. Decia "El motor rechazo N de M
      # agregados", y medido con `max_consultas = 3` ninguna consulta la
      # rechazo el motor: se emitieron exactamente las tres que el presupuesto
      # del usuario permitia, y el motivo real -"se agoto el presupuesto
      # declarado en `max_consultas`"- estaba una tabla mas abajo. La fila que
      # resume no puede desmentir a la que detalla.
      motivos <- unique(as.character(rechazadas$motivo))
      motivos <- motivos[!is.na(motivos) & nzchar(motivos)]
      cobertura[[length(cobertura) + 1L]] <- .fila_cobertura_coleccion(
        fila, "metricas",
        # Las cifras, con la escritura publicada: `paste0()` de un doble sigue
        # a `scipen` y con -9 decia "1.4e+01 de 1.05e+02".
        paste0(
          "No se calcularon ",
          .formatear_numero_publicado(estado_metricas$no_disponibles), " de ",
          .formatear_numero_publicado(estado_metricas$n),
          " agregados de esta tabla (por ejemplo ",
          paste(ejemplos, collapse = ", "), "). ",
          if (length(motivos) == 1L) {
            paste0("Motivo: ", motivos[[1L]], " ")
          } else if (length(motivos) > 1L) {
            paste0(
              "Los motivos no son uno solo: hay ", length(motivos),
              if (length(motivos) == 1L) {
                " distinto, por columna y m\u00e9trica. "
              } else " distintos, por columna y m\u00e9trica. "
            )
          } else {
            ""
          },
          "La tabla se perfilo, pero no completa."
        ),
        paste(
          "El detalle por columna y m\u00e9trica est\u00e1 en `cobertura_metricas`, con",
          "el motivo de cada uno: puede ser el motor, un tipo que no admite el",
          "agregado o un presupuesto declarado que se agot\u00f3."
        )
      )
    }

    if (!identical(cobertura_metricas, "ninguna") &&
        ((is.data.frame(piezas$sql) && nrow(piezas$sql)) ||
         nrow(divergencias_metricas))) {
      seleccion <- if (identical(cobertura_metricas, "completa")) {
        piezas$sql
      } else {
        estado_metricas$detalle
      }
      if (!is.null(seleccion) && nrow(seleccion)) {
        seleccion <- seleccion[, c("columna", "metrica", "estado", "motivo"),
                               drop = FALSE]
      } else {
        seleccion <- data.frame(
          columna = character(), metrica = character(), estado = character(),
          motivo = character(), stringsAsFactors = FALSE
        )
      }
      seleccion$como_resolverlo <- rep(NA_character_, nrow(seleccion))
      if (nrow(divergencias_metricas)) {
        seleccion <- rbind(
          divergencias_metricas[, c(
            "columna", "metrica", "estado", "motivo", "como_resolverlo"
          ), drop = FALSE],
          seleccion
        )
      }
      if (nrow(seleccion)) {
        disponibles <- max(0, tope_cobertura_metricas - filas_metricas)
        if (nrow(seleccion) > disponibles) {
          seleccion <- seleccion[seq_len(disponibles), , drop = FALSE]
          metricas_truncadas <- TRUE
        }
      }
      if (nrow(seleccion)) {
        filas_metricas <- filas_metricas + nrow(seleccion)
        metricas[[length(metricas) + 1L]] <- data.frame(
          tabla = rep(fila$tabla, nrow(seleccion)),
          esquema = rep(fila$esquema, nrow(seleccion)),
          identificador = rep(identificador, nrow(seleccion)),
          columna = as.character(seleccion$columna),
          metrica = as.character(seleccion$metrica),
          estado = as.character(seleccion$estado),
          motivo = as.character(seleccion$motivo),
          como_resolverlo = ifelse(
            is.na(seleccion$como_resolverlo),
            .como_resolver_metrica(
              as.character(seleccion$estado), as.character(seleccion$motivo)
            ),
            as.character(seleccion$como_resolverlo)
          ),
          stringsAsFactors = FALSE
        )
      }
    }

    nombres_columnas <- c(nombres_columnas, tryCatch(
      as.character(perfil$resumen_tabla$columnas$columna),
      error = function(e) character()
    ))
    if (conservar_perfiles) {
      perfiles[[identificador]] <- perfil
      protegidos_tablas[[identificador]] <-
        .valores_protegidos_tabla_coleccion(conexion, referencia, perfil)
    }
  }
  # La columna que copia SIN su verificador los documentos
  # protegidos de OTRA tabla -`tramites.ref` con la cedula de `personas`- se
  # protege entera, como la que los copia en su propia tabla: con perfiles
  # retenidos publicaba su minimo, su maximo y su mediana, que son cedulas, y
  # la ayuda promete proteger cada perfil con los valores de las demas tablas
  # "con la regla de `perfilar()`". La prueba es la misma regla
  # (`.copia_de_documentos()`) sobre los valores distintos de la tabla entera,
  # leidos de la base; la tabla con una copia se vuelve a perfilar con esa
  # copia declarada como columna personal (`.copias_externas()`), para que la
  # proteja la misma maquinaria por las dos puertas, en `meta$familias` y en
  # su piso. Si no se puede leer o perfilar otra vez, se cierra.
  if (conservar_perfiles && proteger && length(perfiles) &&
      length(protegidos_tablas) > 1L) {
    copias_tablas <- .copias_entre_tablas_coleccion(
      conexion, perfiles, protegidos_tablas, declaradas,
      umbral = argumentos_perfil[["umbral_documento_verificado"]] %||% 0.9
    )
    for (identificador in names(copias_tablas)) {
      copias <- copias_tablas[[identificador]]
      referencia <- declaradas$referencia[[
        match(identificador, declaradas$identificador)
      ]]
      perfil <- if (is.data.frame(copias) && nrow(copias)) {
        previas <- .fijar_copias_externas(copias)
        tryCatch(
          suppressWarnings(if (is.null(ausencias_por_tabla)) {
            perfilar_dbi(
              conexion, referencia, muestra = muestra,
              bloque_muestra = bloque_muestra, ...
            )
          } else {
            do.call(perfilar_dbi, c(
              list(conexion, referencia, muestra = muestra,
                   bloque_muestra = bloque_muestra),
              ausencias_por_tabla(identificador)
            ))
          }),
          error = function(e) e,
          finally = .fijar_copias_externas(previas)
        )
      } else NULL
      protegidas <- tryCatch(
        as.character(perfil$resumen_tabla$meta$proteccion_personal$columnas),
        error = function(e) character()
      )
      if (!inherits(perfil, "perfil_dbi") || !is.data.frame(copias) ||
          !all(.nombres_para_operar(copias$columna) %in%
                 .nombres_para_operar(protegidas))) {
        perfiles[[identificador]] <- .cerrar_perfil_coleccion(
          perfiles[[identificador]],
          attr(copias, "motivo", exact = TRUE) %||% paste0(
            "no se pudo volver a perfilar `", identificador, "` con las ",
            "columnas que copian documentos de otra tabla"
          ),
          c(as.character(declaradas$tabla), as.character(declaradas$esquema),
            as.character(declaradas$identificador))
        )
        next
      }
      perfiles[[identificador]] <- perfil
      protegidos_tablas[[identificador]] <-
        .valores_protegidos_tabla_coleccion(conexion, referencia, perfil)
    }
  }
  # El piso cruza tablas: ver `.proteger_perfiles_entre_tablas()`. Con UNA
  # tabla conservada tambien, si otra quedo registrada sin leer. Solo con la
  # proteccion activa: sin ella ninguna tabla protege, pero
  # una tabla sin leer -o declarada `tipo = "vista"`- quedaba registrada con sus
  # valores desconocidos, y los perfiles de las demas se cerraban igual -la moda
  # `Montevideo` de una columna de ciudades salia `[valor protegido]`-: una
  # proteccion que el usuario apago y que costaba diagnostico.
  # Los perfiles conservados llevan los mismos mensajes del
  # motor que los motivos de la coleccion -`resumen_tabla$sql`, `$cobertura`-:
  # se vuelven a leer desde como llegaron antes del piso entre tablas, que
  # puede cambiar su texto.
  if (conservar_perfiles && proteger && length(perfiles)) {
    pares <- .pares_mensajes_motor()
    perfiles <- lapply(perfiles, .repasar_mensajes_motor, pares = pares)
  }
  if (conservar_perfiles && proteger && length(perfiles) &&
      length(protegidos_tablas) > 1L) {
    perfiles <- .proteger_perfiles_entre_tablas(perfiles, protegidos_tablas, c(
      as.character(declaradas$tabla), as.character(declaradas$esquema),
      as.character(declaradas$identificador)
    ))
    # Y otra vez DESPUES: el piso entre tablas escribe en cada
    # perfil `meta$proteccion_personal$otras_tablas` con el motivo de la tabla
    # que no se pudo leer, que lleva el mensaje del motor como se publico al
    # leerla. Con la vista antes que su base, ese mensaje citaba el resto de un
    # nombre protegido -"De Los Campos" en sueco, "Campos Cadena" tras un apodo
    # entre comillas en ingles- y se escribia despues del repaso, que no lo
    # veia. El repaso es lo ultimo que cambia el texto de los perfiles; despues
    # solo el piso de las huellas, que tapa. La primera pasada queda: el piso
    # entre tablas puede cambiar el texto que ya estaba y entonces el repaso no
    # lo encontraria.
    perfiles <- lapply(perfiles, .repasar_mensajes_motor, pares = pares)
  }
  # Y despues, el piso con las huellas de lo que los mensajes del motor citan:
  # si una tabla quedo incompleta, el piso entre tablas cierra los valores de
  # celda pero no los motivos, y el de la vista citaba el valor entero.
  if (conservar_perfiles && proteger && length(perfiles)) {
    perfiles <- .proteger_perfiles_con_mensajes_motor(perfiles, c(
      as.character(declaradas$tabla), as.character(declaradas$esquema),
      as.character(declaradas$identificador)
    ))
  }

  resumen_coleccion <- if (length(resumenes)) {
    do.call(rbind, resumenes)
  } else {
    data.frame(
      tabla = character(), esquema = character(), identificador = character(),
      n_columnas = numeric(), n_filas = numeric(),
      prop_faltantes_maxima = numeric(), n_columnas_sin_faltantes = numeric(),
      n_columnas_medidas = numeric(), n_metricas_declaradas = numeric(),
      n_metricas_calculadas = numeric(), n_metricas_no_disponibles = numeric(),
      universo = character(),
      muestra_solicitada = numeric(), muestra_analizada = numeric(),
      momento = as.POSIXct(character()), stringsAsFactors = FALSE
    )
  }
  cobertura_coleccion <- if (length(cobertura)) {
    do.call(rbind, cobertura)
  } else {
    .cobertura_coleccion_vacia()
  }
  tabla_metricas <- if (length(metricas)) {
    do.call(rbind, metricas)
  } else {
    .cobertura_metricas_vacia()
  }
  tabla_lecturas <- if (length(lecturas)) {
    do.call(rbind, lecturas)
  } else {
    NULL
  }
  rownames(resumen_coleccion) <- NULL
  rownames(cobertura_coleccion) <- NULL
  rownames(tabla_metricas) <- NULL
  # El piso entre tablas cubre tambien lo que la coleccion publica por su
  # cuenta: los motivos de `cobertura_coleccion`, `cobertura_metricas` y
  # `meta$lecturas` juntan los de todas las tablas, y un mensaje del motor de
  # una vista citaba el celular protegido de `clientes`, que el piso entre
  # tablas solo buscaba en `perfiles`. Medido. Con los valores
  # que se leyeron -los de `conservar_perfiles = TRUE`-. Solo el texto: los
  # numeros de estas tablas son conteos y momentos.
  #
  # Sin perfiles, el mensaje del motor llega con solo lo permitido
  # (`.sin_literales_motor()`), que no lo tapa todo. Medido: un valor
  # hecho de lo permitido -`Campos Cadena`, dos palabras del vocabulario- citado
  # por la vista se publicaba en los tres campos aunque la coleccion habia leido
  # la tabla base. El mensaje ya pasa por el piso con los valores que la
  # coleccion conocia al armarlo; aca se pasan los tres campos con todos los que
  # conocio al final -una vista perfilada antes que su tabla base-, que son
  # pocos: los que el mensaje puede llevar (`.activar_valores_motor()`).
  #
  # Y el aviso de consola es una salida mas: con la vista antes que su tabla
  # base, el objeto quedaba limpio y el aviso "El resumen SQL se calculo ...
  # pero la muestra no" de la vista publicaba `Campos Cadena`, porque se emitia
  # antes de leer la base. Medido. Los avisos se juntaron
  # arriba y pasan aca por el mismo piso, como una cuarta tabla de motivos.
  # Con `piso_final_textos()`, armada arriba.
  tablas_textos <- piso_final_textos(list(
    cobertura = cobertura_coleccion, metricas = tabla_metricas,
    lecturas = tabla_lecturas,
    avisos = .tabla_avisos_coleccion(avisos_tablas)
  ))
  cobertura_coleccion <- tablas_textos[["cobertura"]]
  tabla_metricas <- tablas_textos[["metricas"]]
  tabla_lecturas <- tablas_textos[["lecturas"]]
  avisos_emitidos <- TRUE
  .emitir_avisos_coleccion(avisos_tablas, tablas_textos[["avisos"]]$motivo)

  # `n_sin_perfilar` cuenta tablas que no se perfilaron. Las filas de alcance
  # `tabla_vacia`, `medicion_incompleta` y `metricas` describen tablas que SI
  # estan en `resumen_coleccion`: sumarlas romperia la identidad
  # `n_declaradas = n_perfiladas + n_sin_perfilar`.
  alcance <- cobertura_coleccion$alcance
  estructura <- list(
    resumen_coleccion = resumen_coleccion,
    cobertura_coleccion = cobertura_coleccion,
    cobertura_metricas = tabla_metricas,
    meta = list(
      nombre = coleccion$nombre,
      motor = coleccion$motor,
      n_declaradas = nrow(declaradas),
      n_perfiladas = nrow(resumen_coleccion),
      n_sin_perfilar = sum(alcance %in% "tabla"),
      n_vacias = sum(alcance %in% "tabla_vacia"),
      n_con_metricas_rechazadas = sum(alcance %in% "metricas"),
      n_metricas_no_medidas = n_metricas_no_medidas,
      n_divergencias = n_divergencias,
      lecturas = tabla_lecturas,
      cobertura_metricas_modo = cobertura_metricas,
      cobertura_metricas_truncada = metricas_truncadas,
      tope_cobertura_metricas = tope_cobertura_metricas,
      inicio = inicio,
      fin = Sys.time(),
      snapshot = FALSE,
      nota_snapshot = paste(
        "No hubo lectura instant\u00e1nea: cada tabla se midi\u00f3 en su propio",
        "momento y la base pudo cambiar entre consultas. La columna `momento`",
        "de `resumen_coleccion` declara cu\u00e1ndo se midi\u00f3 cada una."
      ),
      nota_cobertura = paste(
        "Donde no hubo medici\u00f3n va NA, nunca 0 ni -Inf.",
        "`n_columnas_medidas` declara sobre cu\u00e1ntas columnas se conoce la",
      "proporci\u00f3n de ausentes, `cobertura_metricas` qu\u00e9 agregado no se",
      "pudo calcular y qu\u00e9 divergencia se declar\u00f3 en cada columna."
      ),
      frontera = "declarada por el usuario"
    )
  )
  if (conservar_perfiles) estructura$perfiles <- perfiles
  # Lo ultimo, ya armado el objeto: la corrida queda terminada recien cuando
  # se pudo devolver. Si algo fallaba despues del bucle, reanudar la rearma sin
  # volver a consultar.
  if (!is.null(reanudacion)) estructura$meta$reanudacion <- reanudacion$cerrar()
  class(estructura) <- "perfil_coleccion"
  estructura
  })
}

# Los textos de los avisos juntados, como una tabla de motivos: la forma en que
# pasan por el piso final de `perfilar_coleccion()`. Leidos como el mensaje del
# motor (`.texto_condicion_motor()`): el aviso de un controlador armado con cli
# llega con sus lineas, sin vinetas ni cortes; el del paquete, igual que antes.
.tabla_avisos_coleccion <- function(avisos) {
  data.frame(
    motivo = vapply(avisos, function(w) {
      tryCatch(.texto_condicion_motor(w), error = function(e) NA_character_)
    }, character(1L)),
    stringsAsFactors = FALSE
  )
}

# Lo que `perfilar_dbi()` declaro sobre el catalogo de permisos de una tabla
# (`meta$permisos_sin_consultar`, ver `.columnas_tabla_dbi()`), subido a
# `cobertura_coleccion` con el mismo motivo y el mismo remedio: sin conservar
# los perfiles, la fila de la tabla se descartaba con ellos y la coleccion
# publicaba como dato lo que podia ser una mascara, sin decirlo.
.cobertura_permisos_sin_consultar_coleccion <- function(parte, fila) {
  if (length(parte) != 1L || is.na(parte)) return(NULL)
  .fila_cobertura_coleccion(
    fila, "permisos_columnas", .motivo_permisos_sin_consultar_dbi(parte),
    .remedio_permisos_sin_consultar_dbi(parte)
  )
}

# Emite los avisos que `perfilar_coleccion()` junto de sus tablas, en orden y
# con su clase, cada uno con su texto ya pasado por el piso final (`textos`).
# Un aviso cuyo texto el piso no cambio sale como llego; uno que cambio sale
# con la misma clase y el texto tapado. Tambien cuando la coleccion se corta:
# ver `perfilar_coleccion()`.
.emitir_avisos_coleccion <- function(avisos, textos = NULL) {
  for (k in seq_along(avisos)) {
    aviso <- avisos[[k]]
    texto <- if (k <= length(textos)) textos[[k]] else NA_character_
    original <- tryCatch(conditionMessage(aviso), error = function(e) NA_character_)
    if (!is.na(texto) && !identical(texto, original)) {
      aviso <- structure(
        class = class(aviso),
        list(message = texto, call = tryCatch(conditionCall(aviso),
                                              error = function(e) NULL))
      )
    }
    .avisar(aviso)
  }
  invisible(NULL)
}

# Los valores protegidos de UNA tabla de la coleccion, leidos de la base, para
# tapar los de esa tabla en el perfil de las OTRAS. Medido: con
# `clientes` (cedula y nombre) y `movimientos` (una observacion que cita al
# cliente), el perfil de `movimientos` conservado en la coleccion publicaba en
# su moda y sus ejemplos la cedula y el nombre que el perfil de `clientes`
# tapaba. Cada `perfilar_dbi()` protege su tabla; la coleccion es un solo
# objeto y la promesa es sobre el objeto.
#
# Con la misma regla que la lectura fuera de la muestra de `perfilar_dbi()`
# -fechas de una columna de fechas fuera, el telefono con forma de fecha
# adentro-, y la de los rellenos con sus frecuencias, de un `GROUP BY`: el
# `99999999` de una cedula casi clave no tapa el de un `monto` de otra tabla. Si
# la lectura falla o son demasiados, `completo = FALSE` y quien protege cierra.
.valores_protegidos_tabla_coleccion <- function(conexion, referencia, perfil) {
  vacio <- list(valores = character(), fechas = character(), completo = TRUE,
                motivo = NA_character_)
  proteccion <- tryCatch(perfil$resumen_tabla$meta$proteccion_personal,
                         error = function(e) NULL)
  sensibles <- as.character(proteccion$columnas)
  if (!isTRUE(proteccion$aplicada) || !length(sensibles)) return(vacio)
  incompleto <- function(motivo) {
    list(valores = character(), fechas = character(), completo = FALSE,
         motivo = motivo)
  }
  # Sin la muestra no hubo clasificacion: la tabla protegio TODAS sus columnas
  # y no se sabe cuales son personales. Leer los valores de todas para barrer
  # las otras tablas taparia cualquier texto que coincida; se cierra del lado
  # seguro, sin leer nada, como cuando la lectura falla.
  if (!identical(proteccion$base, "perfil_muestra")) {
    return(incompleto(
      "una tabla no se pudo clasificar porque su muestra no se ley\u00f3"
    ))
  }
  tryCatch({
    sqlite <- grepl("sqlite", .senas_conexion_dbi(conexion), fixed = TRUE, useBytes = TRUE)
    tabla_sql <- .citar_identificador_dbi(conexion, referencia)
    valores <- character()
    fechas <- character()
    # La columna se lee con la expresion con que la leyo `perfilar_dbi()`
    # -`meta$lectura_convertida`, ver `.lectura_convertida_dbi()`-: un `money`
    # leido crudo por RPostgres da `0` en cada celda.
    convertidas <- tryCatch(perfil$resumen_tabla$meta$lectura_convertida,
                            error = function(e) NULL)
    for (columna in sensibles) {
      lectura <- .expresion_lectura_coleccion(conexion, columna, convertidas,
                                              sqlite)
      campo <- lectura$campo
      expresion <- lectura$expresion
      sql <- paste0(
        "SELECT ", expresion, " AS valor, COUNT(*) AS n FROM ", tabla_sql,
        " WHERE ", campo, " IS NOT NULL GROUP BY ", expresion
      )
      respuesta <- .consultar_dbi(
        conexion, sql, NULL, filas = .MAXIMO_VALORES_PROTEGIDOS_DBI + 1L,
        etapa = "proteccion_coleccion"
      )
      if (!isTRUE(respuesta$ok)) {
        return(incompleto(paste0(
          "no se pudieron leer los valores de `", columna, "`: ",
          respuesta$motivo
        )))
      }
      if (!NROW(respuesta$datos)) next
      if (NROW(respuesta$datos) > .MAXIMO_VALORES_PROTEGIDOS_DBI) {
        return(incompleto(paste0(
          "`", columna, "` tiene m\u00e1s de ",
          format(.MAXIMO_VALORES_PROTEGIDOS_DBI, big.mark = ".",
                 decimal.mark = ",", scientific = FALSE),
          if (as.numeric(.MAXIMO_VALORES_PROTEGIDOS_DBI) == 1L) {
            " valor distinto"
          } else " valores distintos"
        )))
      }
      leidos <- .texto_de_valores_dbi(respuesta$datos[[1L]])
      cuentas <- as.numeric(respuesta$datos[[2L]])
      fechas <- unique(c(fechas, .fechas_de_columna_no_fecha(leidos)))
      fuera <- if (.columna_de_fechas(leidos)) .forma_de_fecha(leidos) else
        rep(FALSE, length(leidos))
      rellenos <- .rellenos_de_frecuencias(leidos, cuentas)
      fuera <- fuera | .recortar_bytes(leidos) %in% rellenos
      valores <- unique(c(valores, leidos[!fuera & !is.na(leidos)]))
    }
    list(valores = valores, fechas = fechas, completo = TRUE,
         motivo = NA_character_)
  }, error = function(e) incompleto(.mensaje_motor(e)))
}

# Lo que se registra de una tabla de la coleccion que no se perfilo -porque no
# se pudo o porque se declaro de otro tipo-: sus valores son desconocidos, asi
# que las demas cierran del lado seguro. El motivo nombra la tabla -que ya se
# publica en la cobertura- y no el mensaje del motor, que puede citar un valor.
.tabla_ilegible_coleccion <- function(identificador,
                                      motivo = "no se pudo perfilar") {
  list(valores = character(), fechas = character(), completo = FALSE,
       motivo = paste0("la tabla `", identificador, "` ", motivo))
}

# Los valores protegidos que lee la coleccion y que citan los mensajes del motor
# -con sus huellas, `.valores_conocidos_en()` sobre cada mensaje como llego-
# se tapan en cada perfil conservado, con el piso de `perfilar()`.
.proteger_perfiles_con_mensajes_motor <- function(perfiles, nombres = character()) {
  # Sobre lo que llego y sobre lo que se publico: un mensaje que no se puede
  # leer por caracteres vuelve entero como valor conocido, y el que esta en los
  # perfiles es el publicado.
  conocidos <- tryCatch(
    .valores_conocidos_en(c(.crudos_mensajes_motor(),
                            .publicados_mensajes_motor())),
    error = function(e) .publicados_mensajes_motor()
  )
  if (!length(conocidos)) return(perfiles)
  for (identificador in names(perfiles)) {
    perfil <- perfiles[[identificador]]
    intocables <- unique(c(
      as.character(perfil$resumen_tabla$columnas$columna), nombres
    ))
    intocables <- intocables[!is.na(intocables) & nzchar(intocables)]
    perfil$resumen_tabla <- .proteger_textos_salida(
      perfil$resumen_tabla, conocidos, intocables = intocables
    )
    perfil$perfil_muestra <- .proteger_textos_salida(
      perfil$perfil_muestra, conocidos, intocables = intocables
    )
    perfiles[[identificador]] <- perfil
  }
  perfiles
}

# Las columnas de cada perfil conservado que copian SIN su verificador los
# documentos protegidos de las DEMAS tablas de la coleccion, con la regla de
# `perfilar()` (`.copia_de_documentos()`): una lista por identificador de
# tabla con un data.frame de copias -columna, proporcion, evaluados, de (la
# tabla de donde salen los documentos) y origen `"tabla"`-.
#
# Las candidatas son las columnas no protegidas que publican un extremo de
# seis cifras o mas -en el resumen o en la muestra- o que la muestra clasifico
# como documento: las demas no publican un numero que pueda ser un documento
# sin su verificador, y sus textos los barre el piso entre tablas. Sus valores
# distintos se leen de la base, una consulta por candidata, como los de las
# columnas protegidas (`.valores_protegidos_tabla_coleccion()`): la prueba es
# sobre la tabla entera, no sobre la muestra. Una columna con mas distintos que
# el tope no es una copia de una tabla que se pudo leer entera. Si la lectura
# falla, la lista lleva para esa tabla un data.frame vacio con el `motivo`, y
# quien llama la cierra.
.copias_entre_tablas_coleccion <- function(conexion, perfiles, protegidos,
                                           declaradas, umbral = 0.9) {
  completos <- Filter(function(x) isTRUE(x$completo), protegidos)
  prefijos_de <- lapply(completos, function(x) .prefijos_de_valores(x$valores))
  prefijos_de <- prefijos_de[lengths(prefijos_de) > 0L]
  if (!length(prefijos_de)) return(list())
  salida <- list()
  for (identificador in names(perfiles)) {
    otros <- prefijos_de[setdiff(names(prefijos_de), identificador)]
    if (!length(otros)) next
    candidatas <- .candidatas_copia_coleccion(perfiles[[identificador]])
    if (!length(candidatas)) next
    indice <- match(identificador, declaradas$identificador)
    if (is.na(indice)) next
    referencia <- declaradas$referencia[[indice]]
    todos <- .prefijos_ordenados(otros)
    filas <- list()
    fallida <- NULL
    for (columna in candidatas) {
      leidos <- .distintos_columna_coleccion(
        conexion, referencia, columna,
        convertidas = tryCatch(
          perfiles[[identificador]]$resumen_tabla$meta$lectura_convertida,
          error = function(e) NULL
        )
      )
      if (!isTRUE(leidos$ok)) {
        fallida <- leidos$motivo
        break
      }
      if (isTRUE(leidos$demasiados)) next
      copia <- .copia_de_documentos(leidos$valores, otros, todos,
                                    umbral = umbral)
      if (is.null(copia)) next
      filas[[length(filas) + 1L]] <- data.frame(
        columna = columna, proporcion = copia$proporcion,
        evaluados = copia$evaluados, de = copia$de, origen = "tabla",
        stringsAsFactors = FALSE
      )
    }
    if (!is.null(fallida)) {
      salida[[identificador]] <- structure(.copias_vacias(), motivo = fallida)
    } else if (length(filas)) {
      salida[[identificador]] <- do.call(rbind, filas)
    }
  }
  salida
}

.candidatas_copia_coleccion <- function(perfil) {
  protegidas <- .nombres_para_operar(as.character(
    perfil$resumen_tabla$meta$proteccion_personal$columnas
  ))
  candidatas <- character()
  for (tabla in list(perfil$resumen_tabla$columnas,
                     perfil$perfil_muestra$columnas)) {
    if (!is.data.frame(tabla) || !"columna" %in% names(tabla)) next
    grandes <- rep(FALSE, nrow(tabla))
    for (campo in intersect(c("minimo", "maximo", "mediana"), names(tabla))) {
      v <- tabla[[campo]]
      if (!is.numeric(v)) next
      v <- suppressWarnings(as.numeric(v))
      # Seis cifras o mas: tambien la cedula de seis cifras sin su
      # verificador.
      grandes <- grandes | (!is.na(v) & abs(v) >= 1e5)
    }
    candidatas <- c(candidatas, as.character(tabla$columna[grandes]))
  }
  clasificacion <- perfil$perfil_muestra$datos_personales
  if (is.data.frame(clasificacion) && nrow(clasificacion)) {
    candidatas <- c(candidatas, as.character(
      clasificacion$columna[clasificacion$tipo %in% "documento_identidad"]
    ))
  }
  # Y toda columna cuyos valores la muestra describe como cifras
  # con separadores -un patron de `9` con puntos, comas, espacios, guiones o un
  # exponente: `"4.685.467,00"`, `"4 685 467.0"`, `"4.685467e6"`, aunque la
  # acompanen centinelas como `"S/D"`-, que no es de fechas. Esas copias no
  # publican un extremo numerico -se infieren texto o identificador- y quedaban
  # afuera: el perfil publicaba su moda y sus ejemplos, que `perfilar()` sobre
  # la misma tabla protege. La candidata se prueba con la misma regla
  # (`.copia_de_documentos()`), asi que una de mas solo cuesta su consulta.
  patrones <- perfil$perfil_muestra$patrones
  if (is.list(patrones) && length(patrones)) {
    tipos <- perfil$perfil_muestra$columnas
    # Las de numeros ya las mira el extremo, y las de fechas no copian nada.
    fuera <- if (is.data.frame(tipos) &&
                 all(c("columna", "tipo_inferido") %in% names(tipos))) {
      as.character(tipos$columna[tipos$tipo_inferido %in% c(
        "fecha", "fecha-hora", "logico", "entero", "doble", "integer64"
      )])
    } else character()
    cifras <- names(patrones)[vapply(patrones, function(p) {
      formas <- tryCatch(as.character(p$patron), error = function(e) character())
      any(grepl("^[+-]?9[9+., '/_-]*(?:[aA][+-]?9[9+]*)?$", formas,
                perl = TRUE, useBytes = TRUE))
    }, logical(1L))]
    candidatas <- c(candidatas, setdiff(cifras, fuera))
  }
  candidatas <- unique(candidatas[!is.na(candidatas)])
  candidatas[!.nombres_para_operar(candidatas) %in% protegidas]
}

# Los valores distintos de una columna, leidos de la base con un `GROUP BY`,
# como los de las protegidas: `ok`, `valores`, y `demasiados` si pasan el tope.
#
# Con la expresion con que la leyo `perfilar_dbi()`
# (`.expresion_lectura_coleccion()`). Leida cruda, una copia en una columna
# `money` llegaba en ceros y en una `real` con `extra_float_digits = 0`
# redondeada a seis cifras, la prueba no la reconocia, y el perfil -que si la
# leyo convertida- publicaba sus extremos.
.distintos_columna_coleccion <- function(conexion, referencia, columna,
                                         convertidas = NULL) {
  tryCatch({
    sqlite <- grepl("sqlite", .senas_conexion_dbi(conexion), fixed = TRUE,
                    useBytes = TRUE)
    tabla_sql <- .citar_identificador_dbi(conexion, referencia)
    lectura <- .expresion_lectura_coleccion(conexion, columna, convertidas,
                                            sqlite)
    campo <- lectura$campo
    expresion <- lectura$expresion
    sql <- paste0(
      "SELECT ", expresion, " AS valor FROM ", tabla_sql,
      " WHERE ", campo, " IS NOT NULL GROUP BY ", expresion
    )
    respuesta <- .consultar_dbi(
      conexion, sql, NULL, filas = .MAXIMO_VALORES_PROTEGIDOS_DBI + 1L,
      etapa = "proteccion_coleccion"
    )
    if (!isTRUE(respuesta$ok)) {
      return(list(ok = FALSE, motivo = paste0(
        "no se pudieron leer los valores de `", columna, "`: ",
        respuesta$motivo
      )))
    }
    datos <- respuesta$datos
    list(
      ok = TRUE,
      valores = if (NROW(datos)) datos[[1L]] else character(),
      demasiados = NROW(datos) > .MAXIMO_VALORES_PROTEGIDOS_DBI
    )
  }, error = function(e) {
    list(ok = FALSE, motivo = paste0(
      "no se pudieron leer los valores de `", columna, "`: ", .mensaje_motor(e)
    ))
  })
}

# La expresion con que la coleccion lee los valores de una columna: la MISMA
# con que la leyo `perfilar_dbi()` (`meta$lectura_convertida`, ver
# `.lectura_convertida_dbi()`) -un `money` leido crudo por RPostgres da `0` en
# cada celda-; en SQLite, como texto. Una funcion para las dos lecturas de
# valores de la coleccion: la de las columnas protegidas
# (`.valores_protegidos_tabla_coleccion()`) y la de las candidatas a copia
# (`.distintos_columna_coleccion()`), que con una expresion propia leia la
# columna cruda.
.expresion_lectura_coleccion <- function(conexion, columna, convertidas = NULL,
                                         sqlite = FALSE) {
  campo <- .citar_identificador_dbi(conexion, columna)
  expresion <- if (isTRUE(sqlite)) paste0("CAST(", campo, " AS TEXT)") else campo
  if (NROW(convertidas)) {
    indice <- .indice_nombre(columna, as.character(convertidas$columna))
    if (!is.na(indice)) expresion <- as.character(convertidas$lectura[[indice]])
  }
  list(campo = campo, expresion = expresion)
}

# Un perfil conservado que no se pudo verificar contra las demas tablas se
# cierra como cuando una tabla no se pudo leer (`.proteger_perfiles_entre_tablas()`):
# se tapan los valores y la evidencia de las columnas no personales, y se dice.
.cerrar_perfil_coleccion <- function(perfil, motivo, nombres = character()) {
  if (is.null(perfil)) return(perfil)
  sensibles <- as.character(
    perfil$resumen_tabla$meta$proteccion_personal$columnas
  )
  nombres <- unique(as.character(nombres))
  nombres <- nombres[!is.na(nombres) & nzchar(nombres)]
  cerrado <- .cerrar_fuera_de_muestra_dbi(
    perfil$resumen_tabla, perfil$perfil_muestra, sensibles,
    nombres_tabla = nombres
  )
  perfil$resumen_tabla <- cerrado$resumen
  perfil$perfil_muestra <- cerrado$perfil
  perfil$resumen_tabla$meta$proteccion_personal$otras_tablas <- paste0(
    "No verificada: ", motivo,
    ". Se taparon los valores y la evidencia de las columnas no personales."
  )
  perfil
}

# Cada perfil conservado se barre con los valores protegidos de las DEMAS tablas
# de la coleccion, con el piso de `perfilar()`. Si los de alguna no se pudieron
# leer, se cierra como en `perfilar_dbi()` cuando no verifica fuera de la
# muestra: se tapan los valores y la evidencia de las columnas no personales, y
# se dice. `nombres`: los de las tablas y esquemas de la coleccion, intocables
# como los de las columnas y fuera del cierre como valor (ver
# `.cerrar_fuera_de_muestra_dbi()`).
.proteger_perfiles_entre_tablas <- function(perfiles, protegidos,
                                            nombres = character()) {
  nombres <- unique(as.character(nombres))
  nombres <- nombres[!is.na(nombres) & nzchar(nombres)]
  for (identificador in names(perfiles)) {
    otros <- protegidos[setdiff(names(protegidos), identificador)]
    if (!length(otros)) next
    perfil <- perfiles[[identificador]]
    intocables <- unique(c(
      as.character(perfil$resumen_tabla$columnas$columna), nombres
    ))
    if (all(vapply(otros, function(x) isTRUE(x$completo), logical(1L)))) {
      valores <- unique(unlist(lapply(otros, `[[`, "valores"), use.names = FALSE))
      fechas <- unique(unlist(lapply(otros, `[[`, "fechas"), use.names = FALSE))
      if (!length(valores)) next
      perfil$resumen_tabla <- .proteger_con_valores_dbi(
        perfil$resumen_tabla, valores, intocables, fechas
      )
      perfil$perfil_muestra <- .proteger_con_valores_dbi(
        perfil$perfil_muestra, valores, intocables, fechas
      )
    } else {
      sensibles <- as.character(
        perfil$resumen_tabla$meta$proteccion_personal$columnas
      )
      cerrado <- .cerrar_fuera_de_muestra_dbi(
        perfil$resumen_tabla, perfil$perfil_muestra, sensibles,
        nombres_tabla = nombres
      )
      perfil$resumen_tabla <- cerrado$resumen
      perfil$perfil_muestra <- cerrado$perfil
      motivos <- vapply(otros, function(x) {
        if (isTRUE(x$completo)) NA_character_ else as.character(x$motivo)
      }, character(1L))
      perfil$resumen_tabla$meta$proteccion_personal$otras_tablas <- paste0(
        "No verificada: ", paste(stats::na.omit(motivos), collapse = "; "),
        ". Se taparon los valores y la evidencia de las columnas no personales."
      )
    }
    perfiles[[identificador]] <- perfil
  }
  perfiles
}

#' @export
print.perfil_coleccion <- function(x, ...) {
  .validar_objeto_lupa(
    x, "perfil_coleccion", "resumen_coleccion", "perfilar_coleccion()"
  )
  original <- x
  x <- .marcar_objeto_para_exhibir(x)
  cli::cli_text("Perfil de colecci\u00f3n: {.strong {x$meta$nombre}}")
  cli::cli_text(
    "Tablas: {x$meta$n_perfiladas} perfiladas de {x$meta$n_declaradas} declaradas"
  )
  if (x$meta$n_sin_perfilar) {
    cli::cli_text(
      "Sin perfilar: {x$meta$n_sin_perfilar} (ver `cobertura_coleccion`)"
    )
  }
  if (isTRUE(x$meta$n_vacias > 0)) {
    cli::cli_text(
      "Vac\u00edas: {x$meta$n_vacias} (cero filas: nada que medir, no cero faltantes)"
    )
  }
  if (isTRUE(x$meta$n_con_metricas_rechazadas > 0)) {
    cli::cli_text(
      # "rechazados por el motor" atribuia la causa sin saberla: el recorte
      # puede venir del presupuesto declarado por quien llama.
      "Con agregados no calculados: {x$meta$n_con_metricas_rechazadas} (ver `cobertura_metricas`)"
    )
  }
  # El recorte de `cobertura_metricas` solo estaba en `meta`: la consola
  # mostraba la coleccion como si la tabla listara todo lo no medido.
  if (isTRUE(x$meta$cobertura_metricas_truncada)) {
    cli::cli_text(
      "M\u00e9tricas no medidas: {x$meta$n_metricas_no_medidas}; ",
      "`cobertura_metricas` lista {nrow(x$cobertura_metricas)} (recortada a ",
      "`tope_cobertura_metricas` = {x$meta$tope_cobertura_metricas})"
    )
  }
  cli::cli_text("Sin lectura instant\u00e1nea: cada tabla trae su `momento`.")
  .imprimir_decisiones(original)
  invisible(original)
}

# Las relaciones entre tablas son el punto donde el costo explota. Con 1.730
# tablas hay 1.495.585 pares no dirigidos, y una clave foranea **es dirigida**,
# asi que son casi tres millones de direcciones, mas las autorreferenciales. Y
# el costo real no depende del numero de tablas sino de las combinaciones de
# columnas entre ellas.
#
# Por eso los pares se declaran, igual que la frontera. Explorar todos no es una
# opcion cara: es una opcion imposible.
#
# Y estimar el costo no puede costar mas que medirlo. Materializar los pares y
# recorrerlos uno a uno pagaba 22 segundos y 245 MB con 1700 tablas para
# devolver cuatro numeros. El mismo numero sale por formula cerrada:
# con `c_i` columnas por tabla, la suma de `c_i * c_j` sobre los pares dirigidos
# `i != j` es `(sum c_i)^2 - sum c_i^2`.

# Las columnas de una tabla de la coleccion y lo que la credencial lee de ellas
# (`.columnas_tabla_dbi()`), o `NULL` si no se pudieron consultar. Esa funcion ya
# resuelve adentro la falla del listado y la del catalogo -la "lectura de
# siempre"- y deja salir a proposito una sola condicion:
# `lupa_error_transaccion_dbi`, la de una transaccion que el motor deshizo. Esa
# no es "no se pudo consultar": la lectura de la coleccion la tragaba, caia a
# `SELECT *` ya fuera de la transaccion del usuario y comparaba columnas
# enmascaradas -dos `xxxx` sin un valor comun salian relacionadas con cobertura
# 1- mientras `perfilar_dbi()` y `perfilar_coleccion()`, con la misma falla, se
# detenian, como promete `?perfilar_dbi`. Las tres consultas de la coleccion
# pasan por aca.
.columnas_tabla_coleccion <- function(conexion, referencia, catalogo = TRUE) {
  tryCatch(
    .columnas_tabla_dbi(conexion, referencia, catalogo = catalogo),
    error = function(e) {
      .repropagar_transaccion_dbi(e)
      if (.es_interrupcion_dbi(e)) .detener(e)
      NULL
    }
  )
}

# Las columnas de cada tabla de la coleccion (`.columnas_tabla_coleccion()`),
# preguntadas una vez por tabla y recordadas por el consultor que las pregunto.
# `relaciones_coleccion()` le pasa el mismo a la validacion de
# `columnas_candidatas` y a su lector: antes cada uno preguntaba por su cuenta,
# y en SQL Server eran dos consultas de catalogo mas por tabla declarada -cuatro
# por par-, con la misma respuesta. Lo recordado viaja con el consultor y no
# queda en el paquete: otra llamada arma otro y vuelve a preguntar. La clave es
# la tabla declarada, no la grafia con que se la nombro.
.consultor_columnas_coleccion <- function(coleccion) {
  consultadas <- new.env(parent = emptyenv())
  function(identificador) {
    k <- .indice_identificador(identificador, coleccion$tablas$identificador)
    clave <- .clave_cache_coleccion(
      if (is.na(k)) identificador else coleccion$tablas$identificador[[k]]
    )
    if (exists(clave, envir = consultadas, inherits = FALSE)) {
      return(get(clave, envir = consultadas, inherits = FALSE))
    }
    info <- .columnas_tabla_coleccion(
      coleccion$conexion,
      if (is.na(k)) identificador else coleccion$tablas$referencia[[k]]
    )
    assign(clave, info, envir = consultadas)
    info
  }
}

# Lee el ancho de cada tabla por metadatos. `dbListFields()` es la via
# declarada por DBI y no ejecuta una consulta contra los datos; el
# `SELECT * WHERE 1 = 0` queda como reserva para los drivers que no la
# implementan. Se consultan SOLO las tablas que hacen falta.
.columnas_por_tabla_coleccion <- function(coleccion, identificadores) {
  indices <- .indice_identificador(
    identificadores, coleccion$tablas$identificador
  )
  anchos <- vapply(seq_along(indices), function(j) {
    k <- indices[[j]]
    if (is.na(k)) return(NA_real_)
    referencia <- coleccion$tablas$referencia[[k]]
    # Sin consultar el catalogo de permisos: con mil tablas son dos viajes mas
    # por tabla para una estimacion (ver `.columnas_tabla_dbi()`).
    campos <- .columnas_tabla_coleccion(
      coleccion$conexion, referencia, catalogo = FALSE
    )$campos
    if (!is.null(campos) && length(campos)) return(as.numeric(length(campos)))
    tryCatch({
      esquema <- .traer_consulta_dbi(
        coleccion$conexion,
        paste0(
          "SELECT * FROM ",
          .citar_identificador_dbi(coleccion$conexion, referencia),
          " WHERE 1 = 0"
        )
      )
      as.numeric(ncol(esquema))
    }, error = function(e) {
      .repropagar_transaccion_dbi(e)
      NA_real_
    })
  }, numeric(1L))
  names(anchos) <- identificadores
  anchos
}

#' Estimar el costo de buscar relaciones en una colección
#'
#' Cuenta cuántas comparaciones de columnas implicaría buscar claves foráneas
#' entre los pares indicados, **antes** de hacerlas. El número que importa no es
#' la cantidad de tablas sino la de pares de columnas: dos tablas de cincuenta
#' columnas son dos mil quinientas comparaciones.
#'
#' Sin `pares` estima sobre todos los pares dirigidos de la colección, que es
#' justamente lo que suele mostrar por qué hay que declararlos. Ese caso **no
#' materializa los pares**: la suma de `c_i * c_j` sobre los pares dirigidos es
#' `sum(c)^2 - sum(c^2)`, así que el trabajo es lineal en el número de
#' tablas y no cuadrático. Estimar el costo no puede costar más que medirlo.
#'
#' Sólo se consulta el ancho de las tablas que los pares nombran, por metadatos
#' (`DBI::dbListFields()`), no leyendo datos.
#'
#' **Una tabla cuyo esquema no se puede leer no se suma como cero.** Queda
#' declarada en `tablas_sin_esquema` y los pares que la involucran se cuentan en
#' `n_pares_sin_estimar`: el número devuelto cubre `n_pares_estimados`, no todos
#' los pares.
#'
#' @param coleccion Objeto creado por [coleccion()].
#' @param pares Data frame con columnas `tabla_1` y `tabla_2`. Un data frame
#'   con cero filas es una declaración válida de «ningún par». Sin `pares`
#'   —`NULL`—, todos los pares dirigidos.
#' @param columnas_candidatas Lista nombrada por identificador de tabla. Cada
#'   entrada declara las columnas que pueden participar de una relación; las
#'   tablas no nombradas conservan todas sus columnas. La declaración reduce
#'   tanto la lectura como el número de comparaciones.
#'
#' @return Lista con `n_tablas`, `n_pares_dirigidos`, `n_pares_declarados`,
#'   `n_pares_estimados`, `n_pares_sin_estimar`, `n_comparaciones_columnas`,
#'   `n_tablas_sin_esquema`, `tablas_sin_esquema` y `alcance`. También publica
#'   `columnas_candidatas` y el alcance real de las comparaciones.
#' @export
#' @seealso [relaciones_coleccion()], [coleccion()]
#'
#' @examples
#' if (requireNamespace("RSQLite", quietly = TRUE) &&
#'     requireNamespace("DBI", quietly = TRUE)) {
#'   con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
#'   DBI::dbWriteTable(con, "personas", data.frame(id = 1:3, nombre = letters[1:3]))
#'   DBI::dbWriteTable(con, "visitas", data.frame(persona_id = 1:3, dia = 1:3))
#'   estimar_costo_coleccion(
#'     coleccion(con, c("personas", "visitas")),
#'     columnas_candidatas = list(personas = "id", visitas = "persona_id")
#'   )
#'   DBI::dbDisconnect(con)
#' }
estimar_costo_coleccion <- function(coleccion, pares = NULL,
                                    columnas_candidatas = NULL) {
  .fijar_numerica_c()  # LC_NUMERIC en "C" mientras lee de la conexion
  if (!inherits(coleccion, "coleccion_lupa")) {
    .detener("`coleccion` debe venir de coleccion().", call. = FALSE)
  }
  .con_corrida_dbi(coleccion$conexion, "estimar el costo de una colecci\u00f3n", {
  columnas_candidatas <- .validar_columnas_candidatas_coleccion(
    coleccion, columnas_candidatas
  )
  n <- coleccion$n_declaradas
  todos <- is.null(pares)
  # `n * (n - 1L)` con `n` entero desborda a partir de 46.342 tablas y devuelve
  # `NA` con un warning. El catalogo de un data lake lo alcanza.
  n_pares_dirigidos <- as.numeric(n) * (as.numeric(n) - 1)

  if (todos) {
    identificadores <- coleccion$tablas$identificador
    anchos <- .columnas_por_tabla_coleccion(coleccion, identificadores)
    if (!is.null(columnas_candidatas)) {
      anchos <- vapply(names(anchos), function(identificador) {
        candidatas <- columnas_candidatas[[identificador]]
        if (is.na(anchos[[identificador]]) || is.null(candidatas)) {
          anchos[[identificador]]
        } else {
          as.numeric(length(candidatas))
        }
      }, numeric(1L))
      names(anchos) <- identificadores
    }
    conocidos <- anchos[!is.na(anchos)]
    k <- length(conocidos)
    n_pares_estimados <- as.numeric(k) * (as.numeric(k) - 1)
    comparaciones <- if (k >= 2L) {
      sum(conocidos)^2 - sum(conocidos^2)
    } else if (n < 2L) {
      # Menos de dos tablas son cero pares dirigidos: eso si se midio.
      0
    } else {
      NA_real_
    }
    sin_esquema <- names(anchos)[is.na(anchos)]
    n_pares_declarados <- NA_real_
    n_pares_sin_estimar <- n_pares_dirigidos - n_pares_estimados
    alcance <- "todos los pares dirigidos de la colecci\u00f3n"
  } else {
    pares <- .validar_pares_coleccion(coleccion, pares, exigir = FALSE)
    identificadores <- .identificadores_unicos(c(pares$tabla_1, pares$tabla_2))
    anchos <- if (length(identificadores)) {
      .columnas_por_tabla_coleccion(coleccion, identificadores)
    } else {
      stats::setNames(numeric(), character())
    }
    if (!is.null(columnas_candidatas) && length(anchos)) {
      anchos <- vapply(names(anchos), function(identificador) {
        indice_candidatas <- .indice_identificador(
          identificador, names(columnas_candidatas)
        )
        candidatas <- if (is.na(indice_candidatas)) {
          NULL
        } else columnas_candidatas[[indice_candidatas]]
        indice_ancho <- .indice_identificador(identificador, names(anchos))
        if (is.na(anchos[[indice_ancho]]) || is.null(candidatas)) {
          anchos[[indice_ancho]]
        } else {
          as.numeric(length(candidatas))
        }
      }, numeric(1L))
      names(anchos) <- identificadores
    }
    a <- anchos[.indice_identificador(pares$tabla_1, names(anchos))]
    b <- anchos[.indice_identificador(pares$tabla_2, names(anchos))]
    producto <- as.numeric(a) * as.numeric(b)
    estimables <- !is.na(producto)
    n_pares_estimados <- as.numeric(sum(estimables))
    # Cero pares declarados son cero comparaciones -eso si se midio-. Pares
    # declarados de los que no se pudo leer ni uno son `NA`, no cero.
    comparaciones <- if (!nrow(pares)) {
      0
    } else if (any(estimables)) {
      sum(producto[estimables])
    } else {
      NA_real_
    }
    sin_esquema <- names(anchos)[is.na(anchos)]
    n_pares_declarados <- as.numeric(nrow(pares))
    n_pares_sin_estimar <- as.numeric(sum(!estimables))
    alcance <- "los pares declarados"
  }

  list(
    n_tablas = n,
    n_pares_dirigidos = n_pares_dirigidos,
    n_pares_declarados = n_pares_declarados,
    n_pares_estimados = n_pares_estimados,
    n_pares_sin_estimar = n_pares_sin_estimar,
    n_comparaciones_columnas = comparaciones,
    columnas_candidatas = columnas_candidatas,
    n_tablas_sin_esquema = as.numeric(length(sin_esquema)),
    tablas_sin_esquema = sin_esquema,
    alcance = alcance,
    nota = paste(
      "Una clave for\u00e1nea es dirigida, as\u00ed que los pares son n*(n-1) y no",
      "n*(n-1)/2. El costo real lo dan las comparaciones de columnas, no el",
      "n\u00famero de tablas. Las tablas sin esquema legible no se suman como cero:",
      "quedan en `tablas_sin_esquema` y sus pares en `n_pares_sin_estimar`."
    )
  )
  })
}

# `pares` con cero filas significaba "error" y el mensaje decia que faltaban las
# columnas `tabla_1` y `tabla_2` cuando el data.frame SI las traia: mentia sobre
# la causa. Cero pares es una declaracion legitima -"no compares nada"- y ahora
# se acepta. `NULL` sigue significando "todos".
.validar_pares_coleccion <- function(coleccion, pares, exigir = TRUE) {
  declaradas <- coleccion$tablas$identificador
  if (is.null(pares)) {
    if (exigir) {
      .detener(
        "`pares` debe declarar qu\u00e9 tablas se comparan. Explorar todos los ",
        "pares no es viable: una colecci\u00f3n de mil tablas tiene casi un mill\u00f3n ",
        "de pares dirigidos. Usar estimar_costo_coleccion() para verlo.",
        call. = FALSE
      )
    }
    if (length(declaradas) < 2L) {
      return(.pares_vacios_coleccion())
    }
    combinaciones <- expand.grid(
      tabla_1 = declaradas, tabla_2 = declaradas,
      stringsAsFactors = FALSE, KEEP.OUT.ATTRS = FALSE
    )
    distintas <- .nombres_para_operar(combinaciones$tabla_1) !=
      .nombres_para_operar(combinaciones$tabla_2)
    salida <- combinaciones[distintas, ]
    rownames(salida) <- NULL
    attr(salida, "repetidos_descartados") <- 0
    return(salida)
  }
  if (!inherits(pares, "data.frame") ||
      !all(c("tabla_1", "tabla_2") %in% names(pares))) {
    .detener(
      "`pares` debe ser un data.frame con columnas `tabla_1` y `tabla_2`.",
      call. = FALSE
    )
  }
  pares <- .tabla_base(pares)
  if (!nrow(pares)) return(.pares_vacios_coleccion())
  tabla_1 <- as.character(pares$tabla_1)
  tabla_2 <- as.character(pares$tabla_2)
  if (anyNA(tabla_1) || anyNA(tabla_2) ||
      !all(nzchar(tabla_1)) || !all(nzchar(tabla_2))) {
    .detener(
      "`pares` no admite `NA` ni cadenas vac\u00edas en `tabla_1` ni en `tabla_2`.",
      call. = FALSE
    )
  }
  desconocidas <- .identificadores_setdiff(
    c(tabla_1, tabla_2), declaradas
  )
  if (length(desconocidas)) {
    .detener(
      "`pares` nombra tablas que no est\u00e1n declaradas en la colecci\u00f3n: ",
      paste(unique(desconocidas), collapse = ", "),
      ". Declaradas: ", paste(declaradas, collapse = ", "), ".",
      call. = FALSE
    )
  }
  # Un par de una tabla consigo misma produce una "relacion" trivial de cada
  # columna con ella misma y una relectura identica. No se acepta en silencio.
  autorreferenciales <- .nombres_para_operar(tabla_1) ==
    .nombres_para_operar(tabla_2)
  if (any(autorreferenciales)) {
    .detener(
      "`pares` declara pares de una tabla consigo misma: ",
      paste(.identificadores_unicos(tabla_1[autorreferenciales]),
            collapse = ", "),
      ". Comparar una tabla contra si misma devuelve cada columna emparejada ",
      "con ella misma y vuelve a leer la tabla dos veces; las claves for\u00e1neas ",
      "autorreferenciales no se detectan por este camino.",
      call. = FALSE
    )
  }
  clave <- .clave_par_identificador(tabla_1, tabla_2, sep = "\r")
  unicos <- !duplicated(clave)
  salida <- data.frame(
    tabla_1 = tabla_1[unicos], tabla_2 = tabla_2[unicos],
    stringsAsFactors = FALSE
  )
  attr(salida, "repetidos_descartados") <- sum(!unicos)
  salida
}

.pares_vacios_coleccion <- function() {
  salida <- data.frame(
    tabla_1 = character(), tabla_2 = character(), stringsAsFactors = FALSE
  )
  attr(salida, "repetidos_descartados") <- 0
  salida
}

.relaciones_coleccion_vacias <- function() {
  data.frame(
    tabla_1 = character(), tabla_2 = character(),
    columna_tabla1 = character(), columna_tabla2 = character(),
    cardinalidad = character(), n_valores_comunes = numeric(),
    cobertura_tabla1_en_tabla2 = numeric(),
    cobertura_tabla2_en_tabla1 = numeric(),
    filas_leidas_1 = numeric(), filas_leidas_2 = numeric(),
    filas_totales_1 = numeric(), filas_totales_2 = numeric(),
    muestreado_1 = logical(), muestreado_2 = logical(),
    momento = as.POSIXct(character()),
    .columnas_huerfanos_relacion_vacias(), stringsAsFactors = FALSE
  )
}

.cobertura_podas_vacia <- function() {
  data.frame(
    tabla_1 = character(), tabla_2 = character(),
    columna_tabla1 = character(), columna_tabla2 = character(),
    motivo = character(), detalle = character(), stringsAsFactors = FALSE
  )
}

.validar_columnas_candidatas_coleccion <- function(
    coleccion, columnas, columnas_de = .consultor_columnas_coleccion(coleccion)) {
  if (is.null(columnas)) return(NULL)
  if (!is.list(columnas) || is.null(names(columnas)) ||
      anyNA(names(columnas)) || any(!nzchar(names(columnas))) ||
      anyDuplicated(.nombres_para_operar(names(columnas)))) {
    .detener(
      "`columnas_candidatas` debe ser una lista nombrada por identificador de tabla.",
      call. = FALSE
    )
  }
  declaradas <- coleccion$tablas$identificador
  desconocidas <- .identificadores_setdiff(names(columnas), declaradas)
  if (length(desconocidas)) {
    .detener(
      "`columnas_candidatas` nombra tablas no declaradas en la colecci\u00f3n: ",
      paste(desconocidas, collapse = ", "), ".", call. = FALSE
    )
  }
  for (identificador in names(columnas)) {
    candidatas <- columnas[[identificador]]
    if (!is.character(candidatas) || !length(candidatas) ||
        anyNA(candidatas) || any(!nzchar(candidatas))) {
      .detener(
        "`columnas_candidatas` para `", identificador,
        "` debe ser un vector de nombres no vac\u00edo.", call. = FALSE
      )
    }
    # Las columnas de la tabla, tambien las que la credencial no puede leer: en
    # PostgreSQL `dbListFields()` no las lista, y una candidata que existe se
    # rechazaba como inexistente. La lectura la deja afuera y lo declara.
    campos <- columnas_de(identificador)$campos
    if (length(campos)) {
      # La misma regla que `orden` y que `orden_muestra` de `perfilar_dbi()`:
      # la grafia exacta primero y, si no esta, sin distinguir mayusculas, como
      # compara el motor. Antes `IMPORTE` daba "nombra columnas inexistentes"
      # sobre la columna `importe` de SQL Server, mientras `orden = "ID"` en la
      # misma conexion se aceptaba.
      indices <- .resolver_columnas_dbi(candidatas, campos)
      desconocidas <- candidatas[is.na(indices)]
      if (length(desconocidas)) {
        .detener(
          "`columnas_candidatas` nombra columnas inexistentes en `",
          identificador, "`: ", paste(desconocidas, collapse = ", "), ".",
          call. = FALSE
        )
      }
      candidatas <- campos[unique(indices)]
    }
    columnas[[identificador]] <- candidatas[
      !duplicated(.nombres_para_operar(candidatas))
    ]
  }
  columnas
}

.validar_orden_coleccion <- function(coleccion, orden) {
  if (is.null(orden) || is.character(orden)) return(orden)
  nombres <- names(orden)
  if (is.null(nombres) || anyNA(nombres) || any(!nzchar(nombres)) ||
      anyDuplicated(.nombres_para_operar(nombres))) {
    .detener(
      "`orden` como lista debe estar nombrado una sola vez por identificador de tabla.",
      call. = FALSE
    )
  }
  declaradas <- coleccion$tablas$identificador
  desconocidas <- .identificadores_setdiff(nombres, declaradas)
  if (length(desconocidas)) {
    .detener(
      "`orden` nombra tablas no declaradas en la colecci\u00f3n: ",
      paste(desconocidas, collapse = ", "), ".", call. = FALSE
    )
  }
  for (identificador in nombres) {
    indice <- .indice_identificador(identificador, nombres)
    columnas <- orden[[indice]]
    if (!is.character(columnas) || !length(columnas) || anyNA(columnas) ||
        any(!nzchar(columnas))) {
      .detener(
        "`orden` para `", identificador,
        "` debe ser un vector de nombres no vac\u00edo.", call. = FALSE
      )
    }
  }
  orden
}

# Convierte los extremos que devuelve DBI a la representacion de la relacion.
# Si el motor no devuelve un valor convertible, el rango queda sin evidencia.
.rango_desde_agregados_coleccion <- function(minimo, maximo, plantilla,
                                             familia) {
  rango <- tryCatch({
    valores <- c(minimo, maximo)
    if (familia == "fecha") {
      valores <- if (inherits(plantilla, "Date")) {
        as.Date(as.character(valores))
      } else {
        suppressWarnings(as.Date(as.character(valores)))
      }
    } else if (familia == "fecha-hora") {
      valores <- if (is.numeric(valores)) {
        as.POSIXct(as.numeric(valores), origin = "1970-01-01", tz = "UTC")
      } else {
        suppressWarnings(as.POSIXct(as.character(valores), tz = "UTC"))
      }
    } else {
      # Un extremo que no llega como numero no es el extremo de una columna
      # numerica: en SQLite una columna sin afinidad guarda tipos mezclados, y
      # todo TEXT ordena despues de todo numero, asi que un solo '5' guardado
      # como texto ES el `MAX`. `as.numeric()` lo convertia y la poda "cierta"
      # declaraba disjuntos [1, 5] y [50, 60] sobre 11 filas comunes. Medido.
      # Sin un rango numerico confiable la poda no se aplica, que
      # es lo que la ayuda promete cuando el motor no puede entregarlo.
      numerico <- function(v) is.numeric(v) || inherits(v, "integer64")
      if (!numerico(minimo) || !numerico(maximo)) {
        .detener("extremos no num\u00e9ricos", call. = FALSE)
      }
      valores <- suppressWarnings(as.numeric(valores))
    }
    .rango_relacion(valores, familia)
  }, error = function(e) NULL)
  if (is.null(rango) || !all(is.finite(rango))) NULL else rango
}

# Un entero de 64 bits que el driver entrega como doble pierde exactitud por
# encima de 2^53: dos BIGINT distintos caen en el mismo doble y la comparacion
# los iguala. Medido sobre `dbConnect(duckdb::duckdb())`, que
# entrega BIGINT como doble por omision: tres identificadores contra otros tres,
# ninguno comun en el motor -`fk IN (SELECT id ...)` da 0-, y el objeto
# publicaba `m:1`, 2 valores comunes y cobertura 1. `perfilar_dbi()` ya se
# abstenia ante la misma conexion (`.conexion_entrega_bigint_como_doble_dbi()`).
#
# La guarda mira la columna LEIDA y no solo la conexion: HUGEINT y
# DECIMAL(18, 0) llegan como doble aun pidiendo `integer64`, y el tipo del motor
# no viaja en `dbColumnInfo()` -dice `numeric` para BIGINT y para DOUBLE-. Un
# doble que no alcanza 2^53 representa exacto todo entero que pudo haber sido,
# asi que solo se declara la columna que lo alcanza.
.marcar_enteros_inexactos_coleccion <- function(rangos, datos, conexion) {
  if (!is.list(rangos) || !is.data.frame(datos) || !ncol(datos)) return(rangos)
  como_doble <- NULL
  for (nombre in names(datos)) {
    x <- datos[[nombre]]
    if (!is.double(x) || inherits(x, c("integer64", "Date", "POSIXt", "difftime"))) {
      next
    }
    if (!any(is.finite(x) & abs(x) >= .MAX_ENTERO_EXACTO_DBI)) next
    if (is.null(como_doble)) {
      como_doble <- isTRUE(tryCatch(
        .conexion_entrega_bigint_como_doble_dbi(conexion),
        error = function(e) FALSE
      ))
    }
    especificacion <- rangos[[nombre]]
    if (!is.list(especificacion)) {
      especificacion <- list(
        rango = .rango_relacion_sin_evidencia(), origen = "no_disponible"
      )
    }
    especificacion$no_comparable <- list(
      motivo = "entero_como_doble",
      detalle = paste0(
        "la columna llega como doble con valores de al menos 2^53 en valor ",
        "absoluto, donde un doble no distingue dos enteros consecutivos: si en ",
        "el motor es un entero ancho, dos valores distintos pudieron fundirse. ",
        if (como_doble) {
          .remedio_entero_doble_dbi(conexion)
        } else {
          paste(
            "Si es HUGEINT o DECIMAL, comparar una vista que la convierta a",
            "texto."
          )
        }
      )
    )
    rangos[[nombre]] <- especificacion
  }
  rangos
}

# Lector con cache. `leer()` se llamaba DOS VECES POR PAR, sin cache: dos pares
# que comparten una tabla la leian dos veces, y con veinte pares sobre cinco
# tablas se pagaban cuarenta lecturas para cinco tablas distintas.
#
# El `LIMIT` literal tampoco es portable: sobre un motor que no lo acepta
# **todos** los pares caian a `sin_comparar` -honesto, e inutil-. Ahora el
# `LIMIT` es el primer intento y `dbSendQuery()` + `dbFetch(n = )`, que es
# DBI puro y acota la lectura en el cliente, es la reserva.
# El alcance de la lectura de una tabla, sacado de la bitacora del lector: la
# tabla leyo `filas_leidas` y el total es `filas_totales` -o `NA` cuando la
# lectura quedo truncada, que es cuando `muestreado` vale TRUE-. Se busca por
# identificador normalizado, no por igualdad de cadena.
.alcance_lectura_tabla <- function(bitacora, tabla) {
  vacio <- list(filas_totales = NA_real_, muestreado = NA)
  if (is.null(bitacora) || !NROW(bitacora)) return(vacio)
  cuales <- which(
    .nombres_para_operar(as.character(bitacora$tabla)) ==
      .nombres_para_operar(as.character(tabla))
  )
  cuales <- cuales[!is.na(bitacora$ok[cuales]) & bitacora$ok[cuales]]
  if (!length(cuales)) return(vacio)
  fila <- cuales[[1L]]
  list(
    filas_totales = as.numeric(bitacora$filas_totales[[fila]]),
    muestreado = as.logical(bitacora$muestreado[[fila]])
  )
}

# La clave de una tabla en los entornos de cache, en ASCII: los bytes del
# nombre ya normalizado, en hexadecimal. `assign()` y `exists()` vuelven la clave
# un simbolo, y eso la traduce al nativo: bajo `C` una tabla con acento avisaba
# "unable to translate" en cada lectura de `relaciones_coleccion()`, y el texto
# `pa<U+00ED>s` escrito asi y la tabla `pa\u00eds` daban el mismo simbolo.
.clave_cache_coleccion <- function(identificador) {
  bytes <- charToRaw(.nombres_para_operar(identificador))
  paste0("t", paste(as.character(bytes), collapse = ""))
}

# Las columnas que una lectura de la coleccion dejo afuera porque la sesion no
# las puede escribir, dichas con el motivo y el remedio de la guarda. `NA` si no
# dejo ninguna.
.nota_columnas_no_escribibles_coleccion <- function(no_escribibles,
                                                    orden_omitido) {
  partes <- character()
  if (length(no_escribibles)) {
    partes <- c(partes, paste0(
      if (length(no_escribibles) == 1L) {
        "No se ley\u00f3 la columna "
      } else "No se leyeron las columnas ",
      # Escrito sin consultar el locale: un nombre con bytes sueltos dejaba el
      # motivo entero sin ser UTF-8 valido, y eso aborta al imprimirlo.
      paste0("`", .comillas_sin_locale(no_escribibles), "`", collapse = ", "),
      ": ",
      .motivo_no_representable_dbi("su nombre", texto = no_escribibles)
    ))
  }
  if (length(orden_omitido)) {
    partes <- c(partes, paste0(
            "La lectura va sin `ORDER BY`: se declar\u00f3 `orden` (",
      paste(.comillas_sin_locale(orden_omitido), collapse = ", "), ") y ",
      .motivo_no_representable_dbi(
        "el nombre de una de esas columnas", texto = orden_omitido
      )
    ))
  }
  if (!length(partes)) return(NA_character_)
  paste(partes, collapse = " ")
}

# Las podas de cualquier columna que la lectura dejo afuera: `fuera_1` y
# `fuera_2` nombran cada columna con su motivo -`columna_no_escribible`,
# `columna_sin_permiso` (la credencial no la puede leer) o
# `columna_enmascarada` (llega con la mascara de SQL Server)-. Una fila por
# combinacion que no se comparo; el motivo es el de la columna que quedo afuera
# (la de la primera tabla si quedaron las dos).
.podas_columnas_fuera_coleccion <- function(t1, t2, candidatas_1, candidatas_2,
                                            fuera_1, fuera_2) {
  omitidas_1 <- names(fuera_1)
  omitidas_2 <- names(fuera_2)
  if (is.null(omitidas_1)) omitidas_1 <- character()
  if (is.null(omitidas_2)) omitidas_2 <- character()
  combinaciones <- rbind(
    expand.grid(c1 = omitidas_1, c2 = c(candidatas_2, omitidas_2),
                stringsAsFactors = FALSE),
    expand.grid(c1 = candidatas_1, c2 = omitidas_2, stringsAsFactors = FALSE)
  )
  if (!nrow(combinaciones)) return(.cobertura_podas_vacia()[0L, , drop = FALSE])
  de_la_1 <- .identificadores_en(combinaciones$c1, omitidas_1)
  omitida <- ifelse(de_la_1, combinaciones$c1, combinaciones$c2)
  motivo <- ifelse(
    de_la_1,
    unname(fuera_1)[.indice_identificador(combinaciones$c1, omitidas_1)],
    unname(fuera_2)[.indice_identificador(combinaciones$c2, omitidas_2)]
  )
  data.frame(
    tabla_1 = rep(t1, nrow(combinaciones)),
    tabla_2 = rep(t2, nrow(combinaciones)),
    columna_tabla1 = combinaciones$c1, columna_tabla2 = combinaciones$c2,
    motivo = motivo,
    detalle = vapply(seq_along(omitida), function(k) {
      columna <- omitida[[k]]
      switch(
        motivo[[k]],
        columna_sin_permiso = paste0(
          "La columna `", .comillas_sin_locale(columna), "`: ",
          .motivo_columna_sin_permiso_dbi()
        ),
        columna_enmascarada = paste0(
          "La columna `", .comillas_sin_locale(columna), "`: ",
          .motivo_columna_enmascarada_dbi()
        ),
        tipo_mixto = paste0(
          "La columna `", .comillas_sin_locale(columna), "`: ",
          .motivo_poda_tipo_mixto_dbi()
        ),
        .motivo_no_representable_dbi(
          paste0("La columna `", .comillas_sin_locale(columna), "`"),
          texto = columna
        )
      )
    }, character(1L)),
    stringsAsFactors = FALSE
  )
}

# Las columnas que una lectura de la coleccion dejo afuera por permiso o por
# mascara, dichas en el motivo de la lectura. `NA` si no dejo ninguna.
.nota_columnas_fuera_coleccion <- function(fuera, orden_fuera = character()) {
  partes <- character()
  for (codigo in c("columna_sin_permiso", "columna_enmascarada", "tipo_mixto")) {
    columnas <- names(fuera)[unname(fuera) == codigo]
    if (!length(columnas)) next
    partes <- c(partes, paste0(
      if (length(columnas) == 1L) "No se comparo la columna " else
        "No se compararon las columnas ",
      paste0("`", .comillas_sin_locale(columnas), "`", collapse = ", "), ": ",
      switch(
        codigo,
        columna_sin_permiso = .motivo_columna_sin_permiso_dbi(),
        columna_enmascarada = .motivo_columna_enmascarada_dbi(),
        .motivo_poda_tipo_mixto_dbi()
      )
    ))
  }
  if (length(orden_fuera)) {
    partes <- c(partes, paste0(
      "La lectura va sin `ORDER BY`: se declar\u00f3 `orden` (",
      paste(.comillas_sin_locale(orden_fuera), collapse = ", "),
      ") y una de esas columnas no se puede leer o llega enmascarada."
    ))
  }
  if (!length(partes)) return(NA_character_)
  paste(partes, collapse = " ")
}

# Una lectura de la coleccion que fallo, con su motivo ya legible -paso por
# `.mensaje_motor()` en la lectura- y si el fallo fue de codificacion, para
# que el remedio sea el de la guarda y no el de permisos.
.condicion_lectura_coleccion <- function(motivo, codificacion = FALSE) {
  structure(
    class = c("lupa_lectura_coleccion", "error", "condition"),
    list(message = motivo, call = NULL, codificacion = isTRUE(codificacion))
  )
}

# Los nombres leidos, tomados de la fuente del paquete (`dbListFields()` o la
# seleccion resuelta contra el) cuando el controlador los devolvio en bytes que
# no son UTF-8 valido. Se renombra por posicion solo si la lectura trae tantas
# columnas como la fuente y todos los demas nombres coinciden en su lugar: si
# no, no hay como saber cual es cual y quedan como llegaron.
#
# `fuente` es una funcion: se pide -un `dbListFields()` mas por tabla- solo
# cuando hay algun nombre que corregir, que es el caso raro.
.nombres_de_la_fuente_coleccion <- function(datos, fuente) {
  actuales <- names(datos)
  if (!length(actuales)) return(datos)
  invalidos <- !is.na(actuales) & !Encoding(actuales) %in% c("latin1", "UTF-8") &
    !validUTF8(actuales)
  if (!any(invalidos)) return(datos)
  # La fuente se publica como la da `dbListFields()`, con sus bytes y su marca:
  # es lo que publica `perfilar_coleccion()`, y asi aparean por igualdad.
  fuente <- fuente()
  if (is.null(fuente) || length(fuente) != length(actuales)) return(datos)
  fuente <- as.character(fuente)
  if (!identical(.nombres_para_operar(actuales[!invalidos]),
                 .nombres_para_operar(fuente[!invalidos]))) {
    return(datos)
  }
  names(datos)[invalidos] <- fuente[invalidos]
  datos
}

.lector_tablas_coleccion <- function(conexion, coleccion, muestra, orden,
                                     tope_cache_mb, columnas_candidatas = NULL,
                                     columnas_de = .consultor_columnas_coleccion(
                                       coleccion
                                     )) {
  cache <- new.env(parent = emptyenv())
  cache_rangos <- new.env(parent = emptyenv())
  bitacora <- list()
  usados_mb <- 0
  lecturas <- 0
  reutilizaciones <- 0
  consultas_rangos <- 0L
  cache_completa <- TRUE

  referencia_de <- function(identificador) {
    k <- .indice_identificador(identificador, coleccion$tablas$identificador)
    if (is.na(k)) identificador else coleccion$tablas$referencia[[k]]
  }
  # Las columnas de cada tabla y cuales puede leer la credencial, una vez por
  # tabla, de la MISMA funcion que usa `perfilar_dbi()`
  # (`.columnas_tabla_dbi()`): resuelven el `orden` declarado, nombran las
  # columnas de un `SELECT *` y dicen cuales no se pueden leer o llegan
  # enmascaradas. Las pregunta el consultor que tambien uso la validacion de
  # `columnas_candidatas` (`.consultor_columnas_coleccion()`).
  info_de <- columnas_de
  campos_de <- function(identificador) {
    info <- info_de(identificador)
    if (is.null(info) || !length(info$campos)) NULL else info$campos
  }
  # Las columnas que una lectura dejo afuera por permiso o por mascara, con su
  # motivo: el par las declara en `cobertura_podas`.
  cache_fuera <- new.env(parent = emptyenv())
  fuera_de <- function(identificador) {
    cache_key <- .clave_cache_coleccion(identificador)
    if (exists(cache_key, envir = cache_fuera, inherits = FALSE)) {
      return(get(cache_key, envir = cache_fuera, inherits = FALSE))
    }
    stats::setNames(character(), character())
  }
  orden_de <- function(identificador) {
    if (is.null(orden)) return(character())
    columnas <- if (is.character(orden)) {
      orden
    } else {
      indice <- .indice_identificador(identificador, names(orden))
      if (is.na(indice)) NULL else orden[[indice]]
    }
    if (is.null(columnas)) return(character())
    columnas <- .nombre_para_conexion_dbi(as.character(columnas))
    campos <- campos_de(identificador)
    if (!is.null(campos)) {
      # La regla de `columnas_candidatas` y de `orden_muestra`: ver
      # `.resolver_columnas_dbi()`.
      indices <- .resolver_columnas_dbi(columnas, campos)
      if (!anyNA(indices)) columnas <- campos[indices]
    }
    columnas
  }

  candidatas_de <- function(identificador) {
    if (is.null(columnas_candidatas)) return(NULL)
    indice <- .indice_identificador(identificador, names(columnas_candidatas))
    columnas <- if (is.na(indice)) NULL else columnas_candidatas[[indice]]
    if (is.null(columnas)) NULL else as.character(columnas)
  }

  # La expresion con que se lee cada columna, la MISMA de `perfilar_dbi()`:
  # `.lectura_convertida_dbi()`. RPostgres lee `0` en toda celda `money`, y
  # `MIN`/`MAX` de una columna `money` tambien: la coleccion leia los importes
  # en cero, inventaba `fac.importe -> nota.importe` m:m con cobertura 1 entre
  # dos tablas sin un valor comun, y podaba con `rangos_disjuntos` la relacion
  # que si existe (60 comunes en el motor). Estaba cerrado en `perfilar_dbi()`,
  # pero la lectura de la coleccion y la consulta de rangos no pasaban por ahi.
  # Ahora las dos toman la expresion de aca.
  #
  # Saber el tipo en el motor cuesta una consulta de cero filas por tabla, y se
  # paga solo en las conexiones donde la lectura convierte algo. `columnas`
  # vacia es la tabla entera (`SELECT *`); con una lista -las candidatas, o las
  # columnas legibles de la tabla- se leen esas. Sin conversion la consulta no
  # cambia.
  cache_lectura <- new.env(parent = emptyenv())
  cache_relleno <- new.env(parent = emptyenv())
  cache_tipos <- new.env(parent = emptyenv())
  cache_marcadas <- new.env(parent = emptyenv())
  todo_texto_relleno <- identical(
    .motor_permisos_columnas_dbi(conexion), "sqlserver"
  )
  # La mezcla de tipos de las columnas de SQLite de cada tabla, medida una vez
  # por tabla con una sentencia (`.detectar_tipo_mixto_sqlite_dbi()`), con el
  # tipo declarado leido en la misma sentencia y la regla de `perfilar_dbi()`:
  # se leen de una sola forma, y la comparacion poda solo la de entero ancho.
  cache_mixto <- new.env(parent = emptyenv())
  tipo_mixto_de <- function(identificador, tabla_sql, columnas) {
    if (!.es_sqlite_tipo_mixto_dbi(conexion)) return(NULL)
    nombres <- if (length(columnas)) as.character(columnas) else {
      campos_de(identificador)
    }
    if (!length(nombres)) return(NULL)
    cache_key <- .clave_cache_coleccion(identificador)
    previo <- if (exists(cache_key, envir = cache_mixto, inherits = FALSE)) {
      get(cache_key, envir = cache_mixto, inherits = FALSE)
    } else NULL
    medidas <- if (is.null(previo)) character() else attr(previo, "medidas")
    faltan <- nombres[!.nombres_presentes(nombres, medidas)]
    if (length(faltan)) {
      # El tipo declarado viene en la misma sentencia, y de el sale la
      # afinidad de cada columna: la regla es la de `perfilar_dbi()`.
      declarados <- .sql_tipo_declarado_sqlite_dbi(
        conexion, referencia_de(identificador), faltan
      )
      consultar_tipos <- function(sql) {
        respuesta <- .consultar_dbi(
          conexion, sql, NULL, etapa = "tipos_mezclados"
        )
        if (isTRUE(respuesta$ok)) respuesta$datos else NULL
      }
      nuevo <- if (is.null(declarados)) .lectura_tipo_mixto_vacia_dbi() else {
        .detectar_tipo_mixto_sqlite_dbi(
          conexion, tabla_sql, faltan,
          vapply(faltan, function(x) .citar_identificador_dbi(conexion, x),
                 character(1L), USE.NAMES = FALSE),
          afinidad = NULL,
          consultar = consultar_tipos,
          tipo_declarado_sql = declarados,
          # La columna que el controlador entrega como tiempo sigue con su
          # lectura (`.lee_texto_sqlite_dbi()`).
          temporales = .temporales_sin_prototipo_sqlite_dbi(
            conexion, tabla_sql, faltan, consultar_tipos
          )
        )
      }
      previo <- if (is.null(previo)) nuevo else rbind(previo, nuevo)
      # Los nombres de las auxiliares, para todas las medidas de la tabla y
      # contra todas sus columnas: ninguna coincide con una del usuario.
      previo <- .auxiliares_tipo_mixto_dbi(
        previo, unique(c(campos_de(identificador), nombres))
      )
      attr(previo, "medidas") <- c(medidas, faltan)
      assign(cache_key, previo, envir = cache_mixto)
    }
    previo[.nombres_presentes(previo$columna, nombres), , drop = FALSE]
  }
  lectura_de <- function(identificador, tabla_sql, columnas) {
    citar <- function(x) {
      .citar_identificador_dbi(conexion, as.character(x))
    }
    if (length(columnas)) {
      columnas <- columnas[vapply(
        columnas, function(columna) .nombre_representable_dbi(
          conexion, columna
        ), logical(1L), USE.NAMES = FALSE
      )]
    }
    sin_conversion <- list(
      seleccion_sql = if (length(columnas)) {
        paste(citar(columnas), collapse = ", ")
      } else "*",
      expresiones = character()
    )
    guardar <- function(salida, tipos = NULL) {
      assign(.clave_cache_coleccion(identificador), salida$expresiones,
             envir = cache_lectura)
      if (!is.null(tipos) && length(tipos)) {
        assign(.clave_cache_coleccion(identificador), tipos,
               envir = cache_tipos)
      }
      actuales <- if (is.data.frame(salida$convertidas) &&
                      "columna" %in% names(salida$convertidas)) {
        as.character(salida$convertidas$columna)
      } else character()
      cache_key <- .clave_cache_coleccion(identificador)
      previos <- if (exists(cache_key, envir = cache_relleno,
                            inherits = FALSE)) {
        get(cache_key, envir = cache_relleno, inherits = FALSE)
      } else character()
      assign(cache_key, unique(c(previos, actuales)), envir = cache_relleno)
      salida
    }
    # SQLite: las columnas que guardan tipos distintos se leen de una sola
    # forma (ver `.detectar_tipo_mixto_sqlite_dbi()`), con la expresion de sus
    # extremos (`NA` donde no hay rango numerico) y las que la comparacion poda
    # (`podar`): las decide `R/tipo-mixto-sqlite-dbi.R`.
    mixtas <- if (!is.na(tabla_sql)) {
      tipo_mixto_de(identificador, tabla_sql, columnas)
    } else NULL
    if (NROW(mixtas)) {
      nombres <- if (length(columnas)) columnas else campos_de(identificador)
      seleccion <- .proyeccion_tipo_mixto_dbi(
        conexion, nombres, citar(nombres), mixtas, comparar = TRUE
      )
      return(guardar(list(
        seleccion_sql = paste(seleccion, collapse = ", "),
        expresiones = .expresion_rango_tipo_mixto_dbi(mixtas),
        podar = .podar_tipo_mixto_dbi(mixtas), tipo_mixto = mixtas
      )))
    }
    if (is.na(tabla_sql) || (!.lectura_puede_convertir_dbi(conexion) &&
                             is.na(.motor_fecha_marcada_dbi(conexion)))) {
      return(guardar(sin_conversion))
    }
    esquema <- .leer_esquema_dbi(
      conexion,
      .sql_esquema_dbi(tabla_sql, if (length(columnas)) citar(columnas) else "*"),
      NULL, etapa = "esquema"
    )
    campos <- if (length(columnas)) as.character(columnas) else {
      names(esquema$datos)
    }
    if (length(campos)) {
      campos <- campos[vapply(
        campos, function(campo) .nombre_representable_dbi(
          conexion, campo
        ), logical(1L), USE.NAMES = FALSE
      )]
    }
    tipos_para_conversion <- if (!is.null(esquema$tipos_motor)) {
      esquema$tipos_motor
    } else esquema$tipos
    tipos_lectura <- if (!is.null(tipos_para_conversion) &&
                         length(tipos_para_conversion) == length(campos)) {
      stats::setNames(as.character(tipos_para_conversion), campos)
    } else NULL
    if (!isTRUE(esquema$ok) || is.null(tipos_para_conversion) ||
        !length(campos) || length(campos) != length(tipos_para_conversion)) {
      return(guardar(sin_conversion, tipos_lectura))
    }
    campos_sql <- citar(campos)
    # Las columnas `BIT` de MySQL y MariaDB: ver `.columnas_bit_dbi()`.
    bits <- .columnas_bit_dbi(
      conexion, campos, esquema$datos, esquema$tipos,
      info_de(identificador)$tipos_motor
    )
    convertida <- .lectura_convertida_dbi(
      conexion, campos, campos_sql, esquema$tipos_motor,
      tipos = esquema$tipos, bits = bits
    )
    cambia <- convertida$campos_sql != campos_sql
    # Las fechas que el controlador no sabe leer (`infinity`) se leen con lo que
    # guarda el motor: ver `.fechas_marcadas_dbi()`.
    tipos_marca <- tipos_para_conversion
    if (identical(.motor_fecha_marcada_dbi(conexion), "mariadb")) {
      # RMariaDB informa la clase de R; que un entero no tiene signo lo dice el
      # catalogo.
      tipos_marca <- vapply(seq_along(campos), function(i) {
        if (bits[[i]] %in% "varios") return("bigint unsigned")
        as.character(.atributo_columna_dbi(
          info_de(identificador)$tipos_motor, campos[[i]]
        ) %||% NA_character_)
      }, character(1L))
    }
    marcadas <- .fechas_marcadas_dbi(
      conexion, campos, esquema$datos, tipos_marca,
      nombres_tabla = c(campos, campos_de(identificador)), comparar = TRUE
    )
    if (!any(cambia) && is.null(marcadas)) {
      return(guardar(sin_conversion, tipos_lectura))
    }
    proyeccion <- .proyeccion_fechas_marcadas_dbi(
      conexion, campos, convertida$proyeccion_sql, marcadas
    )
    assign(.clave_cache_coleccion(identificador), marcadas,
           envir = cache_marcadas)
    guardar(list(
      seleccion_sql = paste(
        .lista_select_dbi(conexion, proyeccion, marcadas), collapse = ", "
      ),
      expresiones = stats::setNames(convertida$campos_sql[cambia], campos[cambia]),
      convertidas = convertida$convertidas, fechas_marcadas = marcadas,
      bits = bits
    ), tipos_lectura)
  }
  expresion_de <- function(identificador, nombre, columna_sql) {
    cache_key <- .clave_cache_coleccion(identificador)
    expresiones <- if (exists(cache_key, envir = cache_lectura, inherits = FALSE)) {
      get(cache_key, envir = cache_lectura, inherits = FALSE)
    } else character()
    if (!length(expresiones)) return(columna_sql)
    indice <- .indice_nombre(nombre, names(expresiones))
    if (is.na(indice)) columna_sql else unname(expresiones[[indice]])
  }
  rellenos_de <- function(identificador) {
    cache_key <- .clave_cache_coleccion(identificador)
    if (exists(cache_key, envir = cache_relleno, inherits = FALSE)) {
      return(get(cache_key, envir = cache_relleno, inherits = FALSE))
    }
    character()
  }
  tipos_de <- function(identificador) {
    cache_key <- .clave_cache_coleccion(identificador)
    if (exists(cache_key, envir = cache_tipos, inherits = FALSE)) {
      return(get(cache_key, envir = cache_tipos, inherits = FALSE))
    }
    character()
  }

  marcadas_de <- function(identificador) {
    cache_key <- .clave_cache_coleccion(identificador)
    if (exists(cache_key, envir = cache_marcadas, inherits = FALSE)) {
      get(cache_key, envir = cache_marcadas, inherits = FALSE)
    } else NULL
  }

  rangos_universo <- function(identificador, datos) {
    cache_key <- .clave_cache_coleccion(identificador)
    if (exists(cache_key, envir = cache_rangos, inherits = FALSE)) {
      return(get(cache_key, envir = cache_rangos, inherits = FALSE))
    }
    nombres <- candidatas_de(identificador)
    if (is.null(nombres)) nombres <- names(datos)
    nombres <- .identificadores_unicos(nombres[nombres %in% names(datos)])
    sin_evidencia <- function(origen, motivo = NA_character_) {
      list(
        rango = .rango_relacion_sin_evidencia(), origen = origen,
        motivo = motivo
      )
    }
    salida <- stats::setNames(
      lapply(nombres, function(nombre) sin_evidencia("no_aplicable")),
      nombres
    )
    familias <- vapply(
      nombres, function(nombre) .familia_relacion(datos[[nombre]]),
      character(1L)
    )
    medibles <- which(familias %in% c("numerica", "fecha", "fecha-hora"))
    if (length(medibles)) {
      # Un nombre que la guarda no deja citar no llega a la sentencia: se
      # declara y no se manda nada con el. Antes la cita quedaba en `NA` y el
      # motor recibia `FROM NA` (y leia una tabla `NA` si existia).
      referencia <- referencia_de(identificador)
      tabla_sql <- tryCatch(
        .citar_identificador_dbi(conexion, referencia),
        error = function(e) e
      )
      citas <- lapply(nombres[medibles], function(nombre) tryCatch(
        .citar_identificador_dbi(conexion, nombre),
        error = function(e) e
      ))
      rechazadas <- vapply(citas, inherits, logical(1L), what = "condition")
      if (inherits(tabla_sql, "condition")) {
        for (k in medibles) {
          salida[[nombres[[k]]]] <- sin_evidencia(
            "no_disponible", paste0("MIN/MAX: ", conditionMessage(tabla_sql))
          )
        }
        medibles <- integer()
      } else if (any(rechazadas)) {
        for (j in which(rechazadas)) {
          salida[[nombres[[medibles[[j]]]]]] <- sin_evidencia(
            "no_disponible", paste0("MIN/MAX: ", conditionMessage(citas[[j]]))
          )
        }
        citas <- citas[!rechazadas]
        medibles <- medibles[!rechazadas]
      }
    }
    if (length(medibles)) {
      # La columna cuya lectura no tiene extremo numerico -una de SQLite que
      # guarda texto o BLOB con numeros, ver `.expresion_rango_tipo_mixto_dbi()`-
      # no entra a la sentencia: su `MAX` seria un texto.
      expresiones_rango <- vapply(seq_along(medibles), function(k) {
        as.character(expresion_de(
          identificador, nombres[[medibles[[k]]]], citas[[k]]
        ))
      }, character(1L))
      sin_rango <- is.na(expresiones_rango)
      for (k in which(sin_rango)) {
        salida[[nombres[[medibles[[k]]]]]] <- sin_evidencia(
          "no_disponible", .MOTIVO_RANGO_TIPO_MIXTO_DBI
        )
      }
      expresiones_rango <- expresiones_rango[!sin_rango]
      medibles <- medibles[!sin_rango]
    }
    if (length(medibles)) {
      alias_minimos <- paste0("lupa_rango_", seq_along(medibles), "_min")
      alias_maximos <- paste0("lupa_rango_", seq_along(medibles), "_max")
      # Un extremo puede ser una fecha que el controlador no sabe leer: lleva su
      # auxiliar, como la columna (`.fechas_marcadas_dbi()`).
      marcadas_rango <- .fechas_marcadas_rango_dbi(
        marcadas_de(identificador), nombres[medibles],
        c(alias_minimos, alias_maximos)
      )
      fechas_previas <- .fijar_fechas_marcadas_dbi(marcadas_rango)
      on.exit(.restaurar_fechas_marcadas_dbi(fechas_previas), add = TRUE)
      extremo <- function(funcion, columna_sql, alias) {
        valor <- paste0(funcion, "(", columna_sql, ")")
        k <- match(alias, marcadas_rango$columna)
        if (is.na(k) || !NROW(marcadas_rango)) {
          return(paste0(valor, " AS ", alias))
        }
        .con_fecha_marcada_dbi(
          conexion, paste0(valor, " AS ", alias), valor, marcadas_rango, k
        )
      }
      # Lo que mide cada marca: `MIN` o `MAX` de la columna, por su alias.
      valores_marcados <- function(marcadas) {
        if (!NROW(marcadas)) return(marcadas)
        valores <- c(
          paste0("MIN(", expresiones_rango, ")"),
          paste0("MAX(", expresiones_rango, ")")
        )
        marcadas$valor <- valores[
          match(marcadas$columna, c(alias_minimos, alias_maximos))
        ]
        marcadas
      }
      expresiones <- unlist(lapply(seq_along(medibles), function(k) {
        columna_sql <- expresiones_rango[[k]]
        c(
          extremo("MIN", columna_sql, alias_minimos[[k]]),
          extremo("MAX", columna_sql, alias_maximos[[k]])
        )
      }))
      sql_rangos <- paste0(
        "SELECT ", paste(.lista_select_dbi(
          conexion, expresiones, valores_marcados(marcadas_rango)
        ), collapse = ", "), " FROM ", tabla_sql
      )
      resultado <- tryCatch({
        consultas_rangos <<- consultas_rangos + 1L
        .traer_consulta_dbi(conexion, sql_rangos)
      }, error = function(e) {
        .repropagar_transaccion_dbi(e)
        e
      })
      if (inherits(resultado, "condition") || !nrow(resultado)) {
        motivo <- if (inherits(resultado, "condition")) {
          .mensaje_motor(resultado)
        } else {
          "la consulta de rangos no devolvi\u00f3 una fila"
        }
        for (k in medibles) {
          salida[[nombres[[k]]]] <- sin_evidencia(
            "no_disponible", paste0("MIN/MAX: ", motivo)
          )
        }
      } else {
        for (k in seq_along(medibles)) {
          indice <- medibles[[k]]
          nombre <- nombres[[indice]]
          extremos <- tryCatch(
            c(
              resultado[[alias_minimos[[k]]]][[1L]],
              resultado[[alias_maximos[[k]]]][[1L]]
            ),
            error = function(e) NULL
          )
          rango <- if (is.null(extremos)) NULL else {
            .rango_desde_agregados_coleccion(
              extremos[[1L]], extremos[[2L]], datos[[nombre]],
              familias[[indice]]
            )
          }
          salida[[nombre]] <- if (is.null(rango)) {
            sin_evidencia("no_disponible", "MIN/MAX no convertible")
          } else {
            list(
              rango = rango, origen = "universo_db", consulta = sql_rangos
            )
          }
        }
      }
    }
    assign(cache_key, salida, envir = cache_rangos)
    salida
  }

  leer <- function(identificador) {
    cache_key <- .clave_cache_coleccion(identificador)
    if (exists(cache_key, envir = cache, inherits = FALSE)) {
      reutilizaciones <<- reutilizaciones + 1L
      return(get(cache_key, envir = cache, inherits = FALSE))
    }
    referencia <- referencia_de(identificador)
    tabla_sql <- tryCatch(
      .citar_identificador_dbi(conexion, referencia),
      error = function(e) e
    )
    # La guarda no deja citar el nombre: no se lee nada y se declara, como una
    # tabla sin columnas que se puedan nombrar.
    if (inherits(tabla_sql, "condition")) {
      motivo_tabla <- conditionMessage(tabla_sql)
      lecturas <<- lecturas + 1L
      bitacora[[length(bitacora) + 1L]] <<- data.frame(
        tabla = identificador, sql = NA_character_, via = NA_character_,
        filas_leidas = NA_real_, filas_totales = NA_real_, muestreado = NA,
        orden_declarado = FALSE, momento = Sys.time(), ok = FALSE,
        motivo = motivo_tabla, stringsAsFactors = FALSE
      )
      return(.condicion_lectura_coleccion(motivo_tabla, codificacion = TRUE))
    }
    columnas_orden <- orden_de(identificador)
    columnas_seleccionadas <- candidatas_de(identificador)
    # Una columna que la credencial no puede leer no se nombra en ninguna
    # consulta, y una enmascarada no se compara: sus valores son la mascara, y
    # dos columnas `xxxx` sin un solo valor comun salian relacionadas con
    # cobertura 1. Sin candidatas declaradas la lectura deja de ser
    # `SELECT *` -que con un permiso por columna se rechaza entero: el par se
    # perdia, y por odbc caia R- y nombra las demas.
    info <- info_de(identificador)
    if (length(columnas_orden) && !is.null(info) &&
        identical(.motor_permisos_columnas_dbi(conexion), "sqlserver") &&
        length(info$tipos_motor)) {
      posiciones_tipo <- .indice_nombre(
        columnas_orden, names(info$tipos_motor)
      )
      tipos_orden <- as.character(info$tipos_motor[posiciones_tipo])
      no_ordenables <- vapply(
        tipos_orden, .tipo_sqlserver_sin_agregados_dbi, logical(1L)
      )
      if (any(no_ordenables, na.rm = TRUE)) {
        .detener(
          "SQL Server no puede ordenar la colecci\u00f3n por las columnas de tipo ",
          "no comparable: ",
          paste(columnas_orden[which(no_ordenables)], collapse = ", "), ".",
          call. = FALSE
        )
      }
    }
    fuera <- stats::setNames(character(), character())
    if (!is.null(info) && (length(info$ilegibles) || length(info$enmascaradas))) {
      fuera <- c(
        stats::setNames(rep("columna_sin_permiso", length(info$ilegibles)),
                        info$ilegibles),
        stats::setNames(rep("columna_enmascarada", length(info$enmascaradas)),
                        info$enmascaradas)
      )
      if (is.null(columnas_seleccionadas)) {
        columnas_seleccionadas <- info$campos
      }
      sale <- .nombres_presentes(columnas_seleccionadas, names(fuera))
      fuera <- fuera[.nombres_presentes(names(fuera), columnas_seleccionadas[sale])]
      columnas_seleccionadas <- columnas_seleccionadas[!sale]
      if (length(columnas_orden) &&
          any(.nombres_presentes(columnas_orden,
                                 c(info$ilegibles, info$enmascaradas)))) {
        orden_fuera <- columnas_orden
        columnas_orden <- character()
      } else orden_fuera <- character()
    } else orden_fuera <- character()
    assign(.clave_cache_coleccion(identificador), fuera, envir = cache_fuera)
    # `orden` dice POR QUE columnas ordenar, no CUALES leer. Sin candidatas
    # declaradas para la tabla, la lectura trae todas sus columnas -lo que
    # promete `?relaciones_coleccion`: una tabla no nombrada conserva todas-, y
    # las de orden solo se suman a una seleccion que ya existe. Antes, con
    # `orden` y sin candidatas, la consulta era `SELECT id ... ORDER BY id`: la
    # comparacion veia una columna por tabla, las demas relaciones
    # desaparecian sin aviso y el objeto se declaraba `estable` (0 relaciones
    # de 2, siguiendo el `como_resolverlo` del propio paquete).
    # Una columna que la sesion no puede escribir -bajo `C`, una no ASCII por
    # odbc- no entra en la consulta, y no se lleva a la tabla entera con ella:
    # antes `columnas_candidatas = list(t = c("id", "a\u00f1o"))` perdia el par
    # completo, tambien `id`, con un motivo de permisos. Es lo que
    # hace `perfilar_dbi()`: lee las demas y declara la que no, con su remedio.
    # Una de `orden` que no se puede escribir deja la lectura SIN `ORDER BY`
    # -no se puede ordenar como se declaro-, y la bitacora lo dice: la lectura
    # no es repetible y `estable` sale FALSE.
    #
    # Y un nombre con bytes que no son UTF-8 valido y no declaran codificacion
    # -`orden` leido de un CSV latin1 sin `fileEncoding`- no se escribe con
    # NINGUN controlador: RSQLite abortaba en `dbQuoteIdentifier()` con un error
    # de R ("input string 1 is invalid"), y adivinarle la codificacion es
    # inventar el nombre.
    escribible <- function(columna) {
      !.bytes_sin_declarar(columna) &&
        .nombre_representable_dbi(conexion, columna)
    }
    no_escribibles <- character()
    if (is.null(columnas_seleccionadas) && !is.null(info) &&
        length(info$campos)) {
      campos_escribibles <- vapply(
        info$campos, escribible, logical(1L), USE.NAMES = FALSE
      )
      if (any(!campos_escribibles)) {
        no_escribibles <- info$campos[!campos_escribibles]
        columnas_seleccionadas <- info$campos[campos_escribibles]
      }
    }
    if (length(columnas_seleccionadas)) {
      escribibles <- vapply(columnas_seleccionadas, escribible, logical(1L),
                            USE.NAMES = FALSE)
      no_escribibles <- columnas_seleccionadas[!escribibles]
      columnas_seleccionadas <- columnas_seleccionadas[escribibles]
    }
    orden_omitido <- character()
    if (length(columnas_orden) &&
        !all(vapply(columnas_orden, escribible, logical(1L), USE.NAMES = FALSE))) {
      orden_omitido <- columnas_orden
      columnas_orden <- character()
    }
    nota_lectura <- .nota_columnas_no_escribibles_coleccion(
      no_escribibles, orden_omitido
    )
    nota_fuera <- .nota_columnas_fuera_coleccion(fuera, orden_fuera)
    if (!is.na(nota_fuera)) {
      nota_lectura <- if (is.na(nota_lectura)) nota_fuera else {
        paste(nota_lectura, nota_fuera)
      }
    }
    # Si el catalogo no dijo cuales se leen o llegan enmascaradas, la lectura
    # es la de siempre y su motivo lo dice: ver `.columnas_tabla_dbi()`.
    nota_permisos <- .nota_permisos_sin_consultar_dbi(
      if (is.null(info)) NA_character_ else info$permisos_sin_consultar
    )
    if (!is.na(nota_permisos)) {
      nota_lectura <- if (is.na(nota_lectura)) nota_permisos else {
        paste(nota_lectura, nota_permisos)
      }
    }
    columnas_lectura <- if (is.null(columnas_seleccionadas)) {
      character()
    } else {
      .identificadores_unicos(c(columnas_seleccionadas, columnas_orden))
    }
    alias_orden <- if (length(columnas_orden)) {
      .citar_identificador_dbi(conexion, "lupa_orden")
    } else ""
    tabla_fuente_sql <- if (nzchar(alias_orden)) {
      paste0(tabla_sql, " AS ", alias_orden)
    } else tabla_sql
    if ((length(no_escribibles) || length(fuera)) &&
        !length(columnas_seleccionadas)) {
      # Ninguna candidata se puede escribir ni leer: no queda nada que comparar.
      lecturas <<- lecturas + 1L
      bitacora[[length(bitacora) + 1L]] <<- data.frame(
        tabla = identificador, sql = NA_character_, via = NA_character_,
        filas_leidas = NA_real_, filas_totales = NA_real_, muestreado = NA,
        orden_declarado = FALSE, momento = Sys.time(), ok = FALSE,
        motivo = nota_lectura, stringsAsFactors = FALSE
      )
      return(.condicion_lectura_coleccion(
        nota_lectura, codificacion = length(no_escribibles) > 0L
      ))
    }
    # La proyeccion lee cada columna con la expresion de `perfilar_dbi()`: ver
    # `lectura_de()`. `columnas_lectura` vacia es la tabla entera.
    momento <- Sys.time()
    # Lo que el controlador entregue en latin1 en ESTA lectura se declara en su
    # motivo: ver `.texto_del_controlador_dbi()`.
    texto_antes <- .texto_anotado_dbi(conexion)
    # Se pide UNA fila mas que el tope. Con eso la lectura contesta exacto la
    # pregunta que faltaba -"¿de cuantas?"-: si vuelven `muestra + 1` filas, la
    # tabla tiene mas y la lectura esta truncada; si vuelven menos o iguales, la
    # lectura es completa y las filas leidas SON el total de la tabla.
    #
    # Antes el objeto publicaba `filas_leidas = 10000` sobre una tabla de 300.000
    # y el total no aparecia en ninguna ruta del objeto, asi que una cobertura de
    # 0,1 no se distinguia de "10.000 filas de 10.000". La alternativa era un
    # `COUNT(*)` por tabla, que en un motor grande cuesta mucho mas que una fila.
    tope_lectura <- if (is.finite(muestra)) muestra + 1 else muestra
    # Sin tope no hay `LIMIT` que escribir: `format(Inf)` mandaba `LIMIT Inf`,
    # una consulta que todo motor rechaza -PostgreSQL busca una columna `inf`-.
    # Fuera de una transaccion costaba una consulta rechazada por tabla; dentro
    # de una, la abortaba. Se lee directo por la via sin
    # `LIMIT`, la que ya terminaba leyendo.
    ejecutar_lectura <- function(columnas, aplicar_orden = TRUE) {
      lectura_local <- lectura_de(identificador, tabla_sql, columnas)
      # Las auxiliares de las columnas mezcladas de esta tabla se juntan al
      # leer, con la clase de almacenamiento donde hay BLOB (ver
      # `.armar_tipo_mixto_sqlite_dbi()`).
      lectura_mixta_previa <- .fijar_lectura_tipo_mixto_dbi(
        lectura_local$tipo_mixto, comparar = TRUE
      )
      on.exit(.restaurar_lectura_tipo_mixto_dbi(lectura_mixta_previa), add = TRUE)
      fechas_previas <- .fijar_fechas_marcadas_dbi(lectura_local$fechas_marcadas)
      on.exit(.restaurar_fechas_marcadas_dbi(fechas_previas), add = TRUE)
      bits_previos <- .fijar_bits_logicos_dbi(conexion, lectura_local$bits)
      on.exit(.restaurar_bits_logicos_dbi(bits_previos), add = TRUE)
      seleccion_local <- lectura_local$seleccion_sql
      orden_local <- if (length(columnas_orden) && isTRUE(aplicar_orden)) {
        paste0(
          " ORDER BY ",
          paste(paste0(alias_orden, ".",
                       .citar_identificador_dbi(conexion, columnas_orden)),
                collapse = ", ")
        )
      } else ""
      leer_sin_limite <- function(sql) {
        consulta <- .enviar_consulta_dbi(conexion, sql)
        on.exit(.limpiar_consulta_dbi(consulta, conexion), add = TRUE)
        tipos <- tryCatch(
          as.character(.dbi(
            "dbColumnInfo", conexion, DBI::dbColumnInfo(consulta)
          )$type),
          error = function(e) NULL
        )
        leido <- .traer_filas_dbi(consulta, n = tope_lectura, conexion)
        list(
          datos = .marcar_utf8_tabla(
            .fecha_cero_del_controlador_dbi(conexion, leido)
          ), mixtas = lectura_local$podar,
          sql = sql, via = "fetch_acotado", tipos = tipos,
          orden_aplicado = length(columnas_orden) > 0L && isTRUE(aplicar_orden)
        )
      }
      motivo_limite_local <- NA_character_
      if (is.finite(muestra)) {
        sql_limite <- paste0(
          "SELECT ", seleccion_local, " FROM ", tabla_fuente_sql, orden_local,
          " LIMIT ", format(tope_lectura, scientific = FALSE)
        )
        limitado <- tryCatch(
          {
            leido <- .traer_consulta_dbi(conexion, sql_limite)
            list(ok = TRUE, valor = list(
              datos = .marcar_utf8_tabla(leido),
              mixtas = lectura_local$podar,
              sql = sql_limite, via = "limit",
              orden_aplicado = length(columnas_orden) > 0L &&
                isTRUE(aplicar_orden)
            ))
          },
          error = function(e) {
            .repropagar_transaccion_dbi(e)
            list(ok = FALSE, error = e, motivo = e)
          }
        )
        if (isTRUE(limitado$ok)) {
          return(list(ok = TRUE, valor = limitado$valor))
        }
        motivo_limite_local <- limitado$motivo
      }
      sql_llano <- paste0(
        "SELECT ", seleccion_local, " FROM ", tabla_fuente_sql, orden_local
      )
      sin_limite <- tryCatch(
        list(ok = TRUE, valor = leer_sin_limite(sql_llano)),
        error = function(e) {
          .repropagar_transaccion_dbi(e)
          list(ok = FALSE, error = e)
        }
      )
      if (isTRUE(sin_limite$ok)) {
        return(list(ok = TRUE, valor = sin_limite$valor))
      }
      list(ok = FALSE, error = sin_limite$error,
           motivo_limite = motivo_limite_local)
    }
    columnas_para_aislar <- if (length(columnas_lectura)) {
      columnas_lectura
    } else campos_de(identificador)
    # Sin candidatas declaradas la promesa es `SELECT *`: solo se enumeran las
    # columnas si esa lectura falla y hace falta aislar la culpable.
    lectura_emitida <- ejecutar_lectura(columnas_lectura)
    resultado <- if (isTRUE(lectura_emitida$ok)) {
      lectura_emitida$valor
    } else lectura_emitida$error
    motivo_limite <- NA_character_
    nota_aislamiento <- NA_character_
    if (inherits(resultado, "condition") && length(columnas_para_aislar) > 1L) {
      tope_descarte <- min(
        (if (length(columnas_orden)) 4L else 2L) *
          length(columnas_para_aislar), .TOPE_SONDAS_DESCARTE_DBI
      )
      aislamiento <- .aislar_ilegibles_dbi(
        function(indices) {
          prueba <- ejecutar_lectura(columnas_para_aislar[indices])
          isTRUE(prueba$ok)
        },
        function() TRUE, length(columnas_para_aislar), tope_descarte
      )
      culpables <- aislamiento$culpables
      if (length(columnas_orden) &&
          length(culpables) == length(columnas_para_aislar) &&
          aislamiento$sondas < tope_descarte) {
        # Si la propia columna de orden falla, mantenerla en todas las sondas
        # hace que parezcan culpables tambien las columnas sanas. Se repite el
        # aislamiento sin `ORDER BY` solo en ese caso y con el saldo restante.
        sin_orden <- .aislar_ilegibles_dbi(
          function(indices) {
            prueba <- ejecutar_lectura(
              columnas_para_aislar[indices], aplicar_orden = FALSE
            )
            isTRUE(prueba$ok)
          },
          function() TRUE, length(columnas_para_aislar),
          tope_descarte - aislamiento$sondas
        )
        culpables <- sin_orden$culpables
        aislamiento$sondas <- aislamiento$sondas + sin_orden$sondas
      }
      if (length(culpables) && length(culpables) < length(columnas_para_aislar)) {
        quedan <- setdiff(seq_along(columnas_para_aislar), culpables)
        indices_orden <- .resolver_columnas_dbi(
          columnas_orden, columnas_para_aislar
        )
        recuperada <- ejecutar_lectura(
          columnas_para_aislar[quedan],
          aplicar_orden = !any(indices_orden %in% culpables)
        )
        if (isTRUE(recuperada$ok)) {
          resultado <- recuperada$valor
          columnas_lectura <- columnas_para_aislar[quedan]
          fuera <- c(
            fuera,
            stats::setNames(
              rep("columna_lectura_fallida", length(culpables)),
              columnas_para_aislar[culpables]
            )
          )
          fuera <- fuera[!duplicated(names(fuera))]
          assign(.clave_cache_coleccion(identificador), fuera, envir = cache_fuera)
          nota_aislamiento <- paste(
            "La lectura conjunta fall\u00f3; se aislaron por descarte las columnas",
            paste(columnas_para_aislar[culpables], collapse = ", "),
            "y se compararon las dem\u00e1s."
          )
        }
      }
    }
    lecturas <<- lecturas + 1L
    if (inherits(resultado, "condition")) {
      # El motor puede citar columnas de la tabla en su diagnostico (por
      # ejemplo, `Candidate bindings`). Se suman antes de publicar el motivo,
      # igual que en la via anterior, para no ocultar un nombre de columna que
      # ya forma parte del objeto de salida.
      .sumar_identificadores_motor(campos_de(identificador))
      if (!isTRUE(lectura_emitida$ok) &&
          inherits(lectura_emitida$motivo_limite, "condition")) {
        motivo_limite <- .mensaje_motor(lectura_emitida$motivo_limite)
      }
      # Fallaron las dos vias: se declaran las dos, y se nombra el `ORDER BY`
      # como causa posible cuando se declaro uno. Un motivo que solo cuenta el
      # segundo intento esconde por que se llego hasta ahi.
      motivo_llano <- .mensaje_motor(resultado)
      motivo <- paste0(
        if (is.finite(muestra)) {
          paste0("con LIMIT: ", motivo_limite, "; sin LIMIT: ")
        } else "",
        motivo_llano,
        if (length(columnas_orden)) {
          paste0(
            ". Se declar\u00f3 `orden` (", paste(columnas_orden, collapse = ", "),
            "): comprobar que esas columnas existen en la tabla."
          )
        } else "",
        if (!is.na(nota_aislamiento)) paste0(". ", nota_aislamiento) else "",
        if (!is.na(nota_lectura)) paste0(". ", nota_lectura) else ""
      )
      bitacora[[length(bitacora) + 1L]] <<- data.frame(
        tabla = identificador, sql = NA_character_, via = NA_character_,
        filas_leidas = NA_real_, filas_totales = NA_real_, muestreado = NA,
        orden_declarado = FALSE,
        momento = momento, ok = FALSE,
        motivo = motivo, stringsAsFactors = FALSE
      )
      # El motivo YA paso por `.mensaje_motor()`: viaja como condicion propia de
      # la lectura, que `relaciones_coleccion()` publica tal cual. Como
      # `simpleError()` se volvia a pasar como mensaje ajeno, y la segunda
      # pasada tapaba las palabras del motivo legible: "El nombre no se puede
      # [literal omitido] en la [literal omitido]...".
      return(.condicion_lectura_coleccion(
        motivo,
        codificacion = inherits(resultado, "lupa_error_codificacion_dbi")
      ))
    }
    # Los nombres de las columnas leidas tambien los publica el resultado: el
    # mensaje del motor de una consulta posterior (los rangos) los cita en claro.
    .sumar_identificadores_motor(names(resultado$datos))
    # La fila de sobra no viaja al resultado: sirvio para saber si habia mas.
    truncada <- is.finite(muestra) && nrow(resultado$datos) > muestra
    if (truncada) {
      resultado$datos <- resultado$datos[seq_len(muestra), , drop = FALSE]
    }
    # Los nombres de las columnas leidas son los de la MISMA fuente que el resto
    # del paquete: `dbListFields()` -o la seleccion, que ya se resolvio contra
    # el-. Bajo `C`, FreeTDS devuelve los nombres de `SELECT *` en el juego de
    # caracteres del cliente, latin1, y `dbListFields()` en UTF-8:
    # `relaciones_coleccion()` publicaba `a\xf1o` donde `perfilar_coleccion()`
    # de la misma sesion publicaba `a\u00f1o`, devuelto como candidata daba
    # error, y leido en una sesion UTF-8 abortaba `nchar()`.
    resultado$datos <- .nombres_de_la_fuente_coleccion(
      resultado$datos,
      function() {
        if (length(columnas_lectura)) columnas_lectura else campos_de(identificador)
      }
    )
    # SQLite: una columna de enteros y reales con un entero que un doble no
    # representa (ver `.podar_tipo_mixto_dbi()`) no se compara: leida como
    # doble, dos enteros distintos pueden quedar como uno. Queda en
    # `cobertura_podas` con su motivo. Las demas columnas mezcladas se comparan
    # sobre su lectura unica.
    if (length(resultado$mixtas)) {
      sale <- .nombres_presentes(
        names(resultado$datos), names(resultado$mixtas)
      )
      if (any(sale)) {
        fuera <- c(fuera, stats::setNames(
          rep("tipo_mixto", sum(sale)), names(resultado$datos)[sale]
        ))
        fuera <- fuera[!duplicated(names(fuera))]
        assign(.clave_cache_coleccion(identificador), fuera, envir = cache_fuera)
        resultado$datos <- resultado$datos[!sale]
        nota_mixta <- .nota_columnas_fuera_coleccion(
          fuera[unname(fuera) == "tipo_mixto"]
        )
        nota_lectura <- if (is.na(nota_lectura)) nota_mixta else {
          paste(nota_lectura, nota_mixta)
        }
      }
    }
    nota_texto <- .nota_texto_controlador_dbi(
      conexion, names(resultado$datos), resultado$tipos,
      .texto_anotado_desde_dbi(conexion, texto_antes)
    )
    if (!is.na(nota_texto)) {
      nota_lectura <- if (is.na(nota_lectura)) nota_texto else {
        paste(nota_lectura, nota_texto)
      }
    }
    if (!is.na(nota_aislamiento)) {
      nota_lectura <- if (is.na(nota_lectura)) nota_aislamiento else {
        paste(nota_lectura, nota_aislamiento)
      }
    }
    bitacora[[length(bitacora) + 1L]] <<- data.frame(
      tabla = identificador, sql = resultado$sql, via = resultado$via,
      filas_leidas = as.numeric(nrow(resultado$datos)),
      # `filas_totales` es el total de la tabla cuando la lectura fue completa, y
      # `NA` cuando quedo truncada: ahi lo unico que se sabe es que hay mas de
      # `muestra`, y publicar el tope como si fuera el total seria la mentira que
      # esto viene a cerrar.
      filas_totales = if (truncada) NA_real_ else as.numeric(nrow(resultado$datos)),
      muestreado = truncada,
      orden_declarado = isTRUE(resultado$orden_aplicado),
      # Una lectura sin las columnas que no se pudieron escribir es una lectura
      # hecha (`ok`), y su motivo dice cuales faltan y por que.
      momento = momento, ok = TRUE, motivo = nota_lectura,
      stringsAsFactors = FALSE
    )
    tamano_mb <- as.numeric(utils::object.size(resultado$datos)) / 1024^2
    if (usados_mb + tamano_mb <= tope_cache_mb) {
      assign(cache_key, resultado$datos, envir = cache)
      usados_mb <<- usados_mb + tamano_mb
    } else {
      cache_completa <<- FALSE
    }
    resultado$datos
  }

  list(
    leer = leer,
    # Las candidatas de una tabla salen de la MISMA busqueda con que se arma su
    # lectura -por identificador normalizado-: la comparacion y la consulta no
    # pueden contestar distinto sobre que columnas participan.
    candidatas = candidatas_de,
    fuera = fuera_de,
    rellenos = rellenos_de,
    tipos = tipos_de,
    todo_texto = todo_texto_relleno,
    rangos_universo = rangos_universo,
    # Las columnas mezcladas de una tabla que se compararon (ver
    # `.detectar_tipo_mixto_sqlite_dbi()`), y entre ellas las que se leen con
    # la clase de almacenamiento: las de BLOB.
    tipo_mixto = function(identificador) {
      cache_key <- .clave_cache_coleccion(identificador)
      mixtas <- if (exists(cache_key, envir = cache_mixto, inherits = FALSE)) {
        get(cache_key, envir = cache_mixto, inherits = FALSE)
      } else NULL
      if (!NROW(mixtas)) return(.lectura_tipo_mixto_vacia_dbi())
      mixtas[!(mixtas$ancho %in% TRUE), , drop = FALSE]
    },
    bitacora = function() {
      if (length(bitacora)) {
        salida <- do.call(rbind, bitacora)
        rownames(salida) <- NULL
        salida
      } else {
        data.frame(
          tabla = character(), sql = character(), via = character(),
          filas_leidas = numeric(), filas_totales = numeric(),
          muestreado = logical(), orden_declarado = logical(),
          momento = as.POSIXct(character()), ok = logical(),
          motivo = character(), stringsAsFactors = FALSE
        )
      }
    },
    estado = function() {
      list(
        lecturas = lecturas, reutilizaciones = reutilizaciones,
        consultas_rangos = consultas_rangos,
        tablas_en_cache = length(ls(cache)), memoria_cache_mb = usados_mb,
        cache_completa = cache_completa
      )
    }
  )
}

#' Buscar claves foráneas candidatas entre pares declarados
#'
#' Corre [detectar_relaciones()] sobre los pares de tablas que se declaren, y
#' devuelve las relaciones candidatas junto con la cobertura de los pares que no
#' se pudieron comparar.
#'
#' **Los pares se declaran, igual que la frontera.** Con mil tablas hay casi un
#' millón de pares dirigidos, así que explorar todos no es una opción cara sino
#' una opción imposible. [estimar_costo_coleccion()] permite verlo antes.
#'
#' **Cada tabla se lee una sola vez.** Los pares repetidos se descartan, los
#' pares de una tabla consigo misma se rechazan, y las lecturas se guardan en
#' una caché con presupuesto de memoria declarado: dos pares que comparten una
#' tabla no la leen dos veces. `meta$lecturas` deja el SQL exacto, la vía
#' usada, las filas leídas y el momento de cada lectura.
#'
#' **El orden no se supone.** Sin `orden`, una lectura acotada devuelve un
#' subconjunto arbitrario y el resultado declara `meta$estable = FALSE`. Declarar
#' columnas de orden hace la lectura repetible.
#'
#' **Una columna que la sesión no puede escribir no se lleva la tabla.** Con
#' odbc bajo el locale `C` -un `Rscript` de cron- un nombre no ASCII no se
#' puede mandar, y un nombre con bytes que no son UTF-8 válido y no declaran su
#' codificación -un CSV latin1 leído sin `fileEncoding`- no se manda con ningún
#' controlador. Una candidata así sale de la lectura y sus combinaciones quedan
#' en `cobertura_podas` con motivo `columna_no_escribible` y el remedio en
#' `detalle`; las demás se comparan. Una columna de `orden` así deja la lectura
#' de esa tabla sin `ORDER BY` —no se puede ordenar como se declaró—, y
#' `meta$lecturas` y `meta$estable` lo dicen. Los nombres publicados son los de
#' `DBI::dbListFields()`, los mismos que publica [perfilar_coleccion()], aunque
#' el controlador devuelva los de la lectura en otra codificación.
#'
#' **Una columna que la credencial no puede leer, o que llega enmascarada, no
#' se compara y no se lleva la tabla.** Las columnas de cada tabla y lo que la
#' credencial puede leer de ellas salen del catálogo del motor, de la misma
#' función que usa [perfilar_dbi()]: en PostgreSQL `pg_attribute` con
#' `has_column_privilege()` —`dbListFields()` de RPostgres no lista las
#' columnas sin privilegio—, y en SQL Server `sys.columns` con
#' `HAS_PERMS_BY_NAME()` y `sys.masked_columns` (enmascaramiento dinámico, salvo
#' que la credencial tenga `UNMASK`). Sin candidatas declaradas la lectura nombra
#' las demás columnas en vez de `SELECT *`, que con un permiso por columna se
#' rechaza entero, y la columna no se nombra en ninguna consulta. Sus
#' combinaciones quedan en `cobertura_podas` con motivo `columna_sin_permiso` o
#' `columna_enmascarada`: una columna enmascarada lee la máscara —`xxxx`—, y dos
#' así parecerían relacionadas sin compartir un solo valor. Una columna de
#' `orden` así deja la lectura sin `ORDER BY`, como la que no se puede escribir.
#' Si el catálogo no contesta —un sinónimo, una tabla de otra base—, la tabla se
#' lee como siempre y `meta$lecturas$motivo` lo declara: dos columnas
#' enmascaradas se compararían como dato.
#'
#' **Los valores se leen como los lee [perfilar_dbi()].** RPostgres entrega `0`
#' en toda celda `money`, y `MIN`/`MAX` de una columna `money` también: la
#' lectura de cada tabla y la consulta de rangos de la poda la leen convertida
#' en el motor —`CAST(x AS NUMERIC)`—, con la misma expresión que
#' `perfilar_dbi()` publica en `meta$lectura_convertida`. Saber el tipo cuesta
#' una consulta de cero filas por tabla, sólo en las conexiones donde la lectura
#' convierte algo. Y el texto que el controlador entrega en latin1 con la marca
#' UTF-8 —odbc con FreeTDS bajo un locale que no es UTF-8, sobre una columna
#' `varchar`— se lee como latin1, así que se compara con el de una `nvarchar`;
#' la lectura lo declara en `meta$lecturas$motivo`, con el remedio, porque un
#' carácter fuera de latin1 llega como `?` (ver «Fallo parcial» en
#' [perfilar_dbi()]). Con `muestra = Inf` no se escribe `LIMIT`: la tabla se
#' lee entera por la vía sin tope. Dentro de una transacción del usuario, la
#' lectura sigue la regla de [perfilar_dbi()]: en PostgreSQL cada sentencia va
#' dentro de un punto de guardado y la transacción no queda abortada.
#'
#' Cada par se compara sobre una muestra de filas de cada tabla, y el resultado
#' declara ese alcance: una relación candidata sobre una muestra **no es una
#' clave foránea comprobada**, es un indicio que hay que confirmar contra el
#' diccionario de datos.
#'
#' Las columnas de ancho fijo (`char(n)` y equivalentes del controlador) se
#' leen sin el relleno final que forma parte de su representación en el motor.
#' Así, una clave `char` y su contraparte `varchar` se comparan por el valor
#' lógico que el motor iguala, no por los espacios que entrega DBI.
#' En SQL Server la misma regla alcanza a los pares de texto `varchar` contra
#' `varchar`, porque su cotejamiento ignora los espacios finales. En PostgreSQL
#' no se recortan todas las columnas de texto: se normaliza el lado `bpchar` y
#' la contraparte `varchar` que el motor compara con él, pero un `text` conserva
#' su espacio final porque PostgreSQL lo distingue. Así la relación publicada
#' sigue la igualdad del motor, no una igualdad de cadenas recortadas.
#'
#' Si una lectura conjunta falla en una fila, la colección aísla por descarte
#' las columnas culpables y deja sus nombres en `cobertura_podas` con motivo
#' `columna_lectura_fallida`; las columnas sanas conservan sus relaciones. En
#' SQLite, la mezcla de tipos de cada columna leída, con o sin tipo declarado
#' (como en [perfilar_dbi()]), se mide en el motor —una sentencia por tabla,
#' con `typeof()`; una columna con tipo declarado que guarda un solo tipo se lee
#' como siempre— y la columna se compara con la misma lectura única de [perfilar_dbi()]: la de
#' solo números, como doble; la de números y texto, como texto —ningún texto se lee
#' como `0`, que es lo que hacía RSQLite según la primera fila que llegaba—; y
#' en un par con una columna que guarda algún `BLOB`, los dos lados se comparan
#' con su clase de almacenamiento: un `BLOB` solo aparea con un `BLOB` de los
#' mismos bytes. Fuera de eso se compara por valor, como entre columnas con
#' tipo declarado: el real `2.0` y el texto `'2'` son el mismo valor, aunque el
#' motor, sin una afinidad que los convierta, no iguala un REAL con un TEXT; el
#' par lo dice en una fila de `cobertura_pares` (y no cuenta en
#' `meta$pares_faltantes`). Sus extremos no entran en la poda por `rangos_disjuntos`: el
#' `MAX` de una columna que guarda texto con números es un texto. Una columna
#' de enteros y reales con algún entero de valor absoluto de al menos 2^53, que
#' un doble no representa, queda en `cobertura_podas` con motivo `tipo_mixto` y
#' no se compara. Si
#' se declaró `orden`, el aislamiento repite las sondas sin `ORDER BY` sólo
#' cuando la propia columna de orden es la culpable, y `meta$estable` se calcula
#' desde las lecturas que realmente llevaron ese orden.
#'
#' **Con la tabla de referencia truncada la cobertura es una cota inferior.** Un
#' valor de `tabla_2` que no está entre las filas leídas de `tabla_1` puede
#' estar en las demás, así que la cobertura sólo puede subir al leer más. Una
#' combinación de columnas que con la referencia truncada no alcanza
#' `umbral_cobertura` no se descarta en silencio, **aunque otra del mismo par
#' lo alcance**: un indicador de dos valores llega a cobertura 1 trivialmente, y
#' no puede borrar la clave foránea que quedó en 0,5 por la lectura. El par
#' queda en `cobertura_pares` como «sin conclusión» —una fila por par, no una
#' por combinación—, con cuántas combinaciones no alcanzaron el umbral, las
#' cinco de mayor cobertura medida con su cota, cuántas lo alcanzaron —que están
#' en `relaciones`— y cómo resolverlo. `meta$pares_sin_conclusion` los cuenta
#' —también están en `pares_comparados`, porque se compararon—.
#'
#' Los motivos de `cobertura_pares` citan en claro lo que el usuario declaró y
#' lo que el resto de la salida ya publica: los nombres de las tablas, de sus
#' esquemas y de sus columnas, y las de `orden` y `columnas_candidatas`; el
#' resto del mensaje del motor sigue la regla de [perfilar_dbi()].
#'
#' **El alcance se declara por par y en la fila.** Cada relación publica
#' `filas_leidas_1`/`filas_leidas_2` —cuántas se compararon—, y además
#' `filas_totales_1`/`filas_totales_2` y `muestreado_1`/`muestreado_2`: cuando la
#' lectura fue completa, el total de la tabla es exacto; cuando quedó truncada,
#' el total va `NA` y `muestreado` vale `TRUE`, porque lo único que se sabe es
#' que hay más filas que el tope. Publicar el tope como si fuera el total sería
#' decir que se leyó todo. Para saberlo se pide **una fila más** que el tope, que
#' cuesta mucho menos que un `COUNT(*)` por tabla y contesta exacto; esa fila de
#' sobra no viaja al resultado.
#'
#' Los atributos de [detectar_relaciones()] no viajan en `relaciones`:
#' sobrevivirían sólo los del **primer** par publicado —`rbind()` conserva los
#' del primer argumento—, con etiquetas `tabla1`/`tabla2` que no nombran a
#' ningún par, y con dos pares dirían `muestreado = FALSE` aunque el segundo
#' hubiera leído 10.000 filas de 20.000. Lo que dirían vive en las columnas, una
#' por par, y el conteo de pares en `meta`, que cuenta todos.
#'
#' Las columnas candidatas se podan antes de materializar cada comparación. Las
#' podas quedan declaradas en `cobertura_podas`, con su motivo y conteo.
#' La poda cierta por rangos usa `MIN` y `MAX` sobre el universo completo de
#' cada tabla, no sobre las filas de la muestra. Si el motor no puede entregar
#' ese rango, la comparación sigue sin aplicar esa poda.
#'
#' **Un entero ancho que llega como doble no se compara.** Por encima de 2^53 un
#' doble no distingue dos enteros consecutivos, y `dbConnect(duckdb::duckdb())`
#' entrega BIGINT como doble por omisión: dos identificadores distintos se
#' fundirían y el objeto afirmaría una relación que el motor no tiene. Una
#' columna leída como doble con algún valor de al menos 2^53 en valor absoluto
#' deja sus pares en `sin_comparar`, con motivo `entero_como_doble` en
#' `cobertura_podas` y el remedio en el detalle: conectar pidiendo `integer64`
#' —`duckdb(bigint = "integer64")`, o `bigint = "integer64"` en RSQLite—.
#'
#' El campo `detalle` de una poda por rangos disjuntos **no publica extremos que
#' identifiquen**: si el mínimo o el máximo de un lado llega al piso de la
#' protección —seis caracteres o más—, ese rango sale como `[valor protegido]`.
#' El mínimo de una columna de documentos es el documento de una persona real, y
#' el par mínimo–máximo acota además a todos los valores intermedios.
#'
#' **Cuántas filas quedan huérfanas, no cuáles.** Cada relación publica los
#' cuatro conteos de [detectar_relaciones()] —`n_filas_huerfanas_tabla1`,
#' `n_filas_huerfanas_tabla2`, `n_valores_huerfanos_tabla1` y
#' `n_valores_huerfanos_tabla2`—, **sobre las filas leídas**, igual que la
#' cobertura: con una lectura truncada cuentan sólo las filas leídas, y si la
#' truncada es la tabla de referencia cuentan de más, porque un valor que no
#' está entre sus filas leídas puede estar en las demás. Un ausente no es
#' huérfano. Las filas no se nombran: sus posiciones serían las de esta
#' lectura, que no sirven para buscarlas en el motor. Y los valores huérfanos
#' no se publican:
#' son celdas de una columna que suele ser un identificador, y esta función no
#' sabe si es un dato personal —por eso ya tapa los extremos en `detalle`—.
#' Para ver cuáles son, leer las dos tablas y llamar a [detectar_relaciones()],
#' que nombra las filas, o pedirlo al motor con un `NOT EXISTS`. Calcular los
#' conteos no agrega ninguna consulta.
#'
#' @param coleccion Objeto creado por [coleccion()].
#' @param pares Data frame con columnas `tabla_1` y `tabla_2`. Cero filas es una
#'   declaración válida de «ningún par».
#' @param columnas_candidatas Lista nombrada por identificador de tabla. Cada
#'   vector declara las columnas que pueden participar; una tabla no nombrada
#'   conserva todas sus columnas. Un nombre se busca con la grafía exacta y,
#'   si no está, sin distinguir mayúsculas —como `orden` y como `orden_muestra`
#'   de [perfilar_dbi()]—; uno que no existe da `lupa_error_argumento_dbi`, la
#'   clase de todo argumento mal formado de esta función.
#' @param muestra Filas traídas por tabla para comparar, y **el mismo tope con
#'   que se calcula cada cobertura**: se reenvía a [detectar_relaciones()], así
#'   que la evidencia publicada y la cobertura salen de las mismas filas,
#'   también con `muestra > 1e5`. Sin reenviarlo regiría el tope por omisión de
#'   esa función, y la fila se contradiría a sí misma: `n_valores_comunes`
#'   contado sobre la lectura entera junto a una cobertura calculada sobre un
#'   submuestreo que ningún campo declara.
#' @param umbral_cobertura Cobertura mínima para informar una relación.
#' @param orden Columnas para `ORDER BY`: un vector de texto que se aplica a
#'   todas las tablas, o una lista nombrada por identificador de tabla. Sin él
#'   la lectura no es repetible y el objeto lo declara. Ordena la lectura y no
#'   la recorta: una tabla sin `columnas_candidatas` se lee con todas sus
#'   columnas, y a una con candidatas se le suman las de orden sólo para
#'   ordenar.
#' @param tope_cache_mb Presupuesto de memoria para la caché de lecturas, en
#'   megabytes. Al agotarse se sigue leyendo sin cachear y `meta` lo declara.
#' @param tope_memoria_mb Presupuesto de memoria para resultados de relaciones,
#'   en megabytes. Al agotarse, las combinaciones pendientes se declaran en
#'   `cobertura_podas` y los pares pendientes en `cobertura_pares`.
#'
#' @return Objeto `relaciones_coleccion` con `relaciones`, `cobertura_pares`,
#'   `cobertura_podas` y `meta`. En `relaciones`, las cuatro columnas de conteo
#'   de huérfanos van al final.
#' @export
#' @param podar Si se aplican las podas que cambiarían lo informado —tipos
#'   incompatibles y cardinalidades imposibles—, tal como en
#'   [detectar_relaciones()]. `FALSE` por omisión; la poda cierta por rangos
#'   disjuntos del universo se aplica siempre porque no cambia ninguna fila.
#' @seealso [coleccion()], [estimar_costo_coleccion()], [detectar_relaciones()]
#'
#' @examples
#' if (requireNamespace("RSQLite", quietly = TRUE) &&
#'     requireNamespace("DBI", quietly = TRUE)) {
#'   con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
#'   DBI::dbWriteTable(con, "personas", data.frame(id = 1:20, nombre = letters[1:20]))
#'   DBI::dbWriteTable(con, "visitas", data.frame(persona_id = c(1:15, 1:5)))
#'   col <- coleccion(con, c("personas", "visitas"), nombre = "padron")
#'   relaciones_coleccion(
#'     col, pares = data.frame(tabla_1 = "personas", tabla_2 = "visitas"),
#'     columnas_candidatas = list(personas = "id", visitas = "persona_id"),
#'     orden = list(personas = "id", visitas = "persona_id")
#'   )
#'   DBI::dbDisconnect(con)
#' }
relaciones_coleccion <- function(coleccion, pares, muestra = 1e4,
                                 umbral_cobertura = 0.9, orden = NULL,
                                 tope_cache_mb = 512,
                                 columnas_candidatas = NULL,
                                 podar = FALSE,
                                 tope_memoria_mb = 512) {
  .fijar_numerica_c()  # LC_NUMERIC en "C" mientras lee de la conexion
  .con_corrida_dbi(if (inherits(coleccion, "coleccion_lupa")) {
    coleccion$conexion
  }, "medir relaciones de una colecci\u00f3n", {
  # Un argumento malo aborta con la clase de la via, como en `perfilar_dbi()`:
  # antes salia como `simpleError`.
  .argumento_dbi({
    if (!inherits(coleccion, "coleccion_lupa")) {
      .detener("`coleccion` debe venir de coleccion().", call. = FALSE)
    }
    if (!is.numeric(umbral_cobertura) || length(umbral_cobertura) != 1L ||
        is.na(umbral_cobertura) || umbral_cobertura < 0 ||
        umbral_cobertura > 1) {
      .detener("`umbral_cobertura` debe estar entre 0 y 1.", call. = FALSE)
    }
    if (!is.numeric(tope_cache_mb) || length(tope_cache_mb) != 1L ||
        is.na(tope_cache_mb) || tope_cache_mb < 0) {
      .detener("`tope_cache_mb` debe ser un n\u00famero no negativo.", call. = FALSE)
    }
    if (!is.numeric(tope_memoria_mb) || length(tope_memoria_mb) != 1L ||
        is.na(tope_memoria_mb) || tope_memoria_mb < 0) {
      .detener("`tope_memoria_mb` debe ser un n\u00famero no negativo.", call. = FALSE)
    }
    if (!is.null(orden) && !is.character(orden) && !is.list(orden)) {
      .detener(
        "`orden` debe ser NULL, un vector de nombres de columnas o una lista ",
        "nombrada por identificador de tabla.", call. = FALSE
      )
    }
    pares <- .validar_pares_coleccion(coleccion, pares, exigir = TRUE)
    orden <- .validar_orden_coleccion(coleccion, orden)
    columnas_de <- .consultor_columnas_coleccion(coleccion)
    columnas_candidatas <- .validar_columnas_candidatas_coleccion(
      coleccion, columnas_candidatas, columnas_de
    )
    muestra <- .validar_muestra_dbi(muestra)
  })
  repetidos <- attr(pares, "repetidos_descartados")
  if (is.null(repetidos)) repetidos <- 0
  conexion <- coleccion$conexion
  # Los nombres que el mensaje del motor puede citar en claro: los de las tablas
  # y sus esquemas, y los de las columnas que el usuario declaro en `orden` y en
  # `columnas_candidatas` -la misma regla que `perfilar_dbi()` y
  # `perfilar_coleccion()`-. Antes el motivo de una lectura
  # publicaba `column "[literal omitido]" does not exist ... SELECT * FROM
  # "[literal omitido]"."[literal omitido]"` para un `orden` mal escrito.
  # Cada lectura suma los nombres de las columnas que leyo.
  declaradas <- .completar_columnas_coleccion(coleccion$tablas)
  identificadores_previos <- .sumar_identificadores_motor(c(
    declaradas$tabla, declaradas$esquema, declaradas$identificador,
    "lupa_orden",
    if (is.list(orden)) unlist(orden, use.names = FALSE) else orden,
    unlist(columnas_candidatas, use.names = FALSE)
  ))
  on.exit(.fijar_identificadores_motor(identificadores_previos), add = TRUE)

  lector <- .lector_tablas_coleccion(
    conexion, coleccion, muestra, orden, tope_cache_mb, columnas_candidatas,
    columnas_de
  )

  encontradas <- list()
  sin_comparar <- list()
  podas <- list()
  memoria_resultado_mb <- 0
  combinaciones_comparadas <- 0
  pares_parciales <- 0L
  pares_presupuesto <- 0L
  pares_sin_conclusion <- 0L
  # Los pares que se compararon y llevan una fila en `cobertura_pares` solo
  # para declarar la comparacion de columnas mezcladas: no faltan.
  pares_lectura_unica <- 0L
  for (i in seq_len(nrow(pares))) {
    t1 <- pares$tabla_1[[i]]
    t2 <- pares$tabla_2[[i]]
    if (is.finite(tope_memoria_mb) &&
        memoria_resultado_mb >= tope_memoria_mb) {
      pares_presupuesto <- pares_presupuesto + 1L
      sin_comparar[[length(sin_comparar) + 1L]] <- data.frame(
        tabla_1 = t1, tabla_2 = t2,
        motivo = paste0(
          "No se comparo el par: se agoto `tope_memoria_mb` (",
          tope_memoria_mb, ")."
        ),
        como_resolverlo = paste(
          "Aumentar `tope_memoria_mb` o procesar los pares en varias corridas;",
          "las combinaciones pendientes no se interpretan como ausencia de relaci\u00f3n."
        ), stringsAsFactors = FALSE
      )
      next
    }
    momento <- Sys.time()
    d1 <- lector$leer(t1)
    d2 <- lector$leer(t2)
    fallo <- if (inherits(d1, "condition")) {
      d1
    } else if (inherits(d2, "condition")) d2 else NULL
    if (!is.null(fallo)) {
      # El motivo de una lectura de la coleccion ya es legible: no se vuelve a
      # pasar por `.mensaje_motor()`, que lo leia como mensaje ajeno y lo tapaba.
      propia <- inherits(fallo, "lupa_lectura_coleccion")
      # Si todas las candidatas quedaron afuera, la lectura no llega a la fase
      # de comparacion. Aun asi la combinacion tiene que quedar en
      # `cobertura_podas`, en particular cuando las dos unicas candidatas estan
      # enmascaradas: no es una tabla inexistente ni un error de lectura.
      declaradas_1 <- lector$candidatas(t1)
      declaradas_2 <- lector$candidatas(t2)
      fuera_1 <- lector$fuera(t1)
      fuera_2 <- lector$fuera(t2)
      if (length(fuera_1) || length(fuera_2)) {
        podas[[length(podas) + 1L]] <- .podas_columnas_fuera_coleccion(
          t1, t2,
          if (is.null(declaradas_1)) character() else declaradas_1,
          if (is.null(declaradas_2)) character() else declaradas_2,
          fuera_1, fuera_2
        )
      }
      sin_comparar[[length(sin_comparar) + 1L]] <- data.frame(
        tabla_1 = t1, tabla_2 = t2,
        motivo = paste0(
          "No se pudo leer el par: ",
          if (propia) conditionMessage(fallo) else .mensaje_motor(fallo)
        ),
        como_resolverlo = if (propia && isTRUE(fallo$codificacion)) {
          paste(
            "La sesi\u00f3n no puede escribir un nombre de la consulta (ver el",
            "motivo): correr la sesi\u00f3n con un locale UTF-8, o declarar la",
            "codificaci\u00f3n del nombre al leerlo. El SQL exacto de cada intento",
            "queda en `meta$lecturas`."
          )
        } else {
          paste(
            "Comprobar que las dos tablas existen y que la credencial las puede",
            "leer. El SQL exacto de cada intento queda en `meta$lecturas`."
          )
        },
        stringsAsFactors = FALSE
      )
      next
    }
    # Las candidatas que se compararon son las declaradas que se LEYERON: una
    # que la sesion no pudo escribir no esta en la lectura, y sus combinaciones
    # quedan en `cobertura_podas` con el motivo.
    declaradas_1 <- lector$candidatas(t1)
    declaradas_2 <- lector$candidatas(t2)
    candidatas_1 <- if (is.null(declaradas_1)) {
      names(d1)
    } else .identificadores_intersect(declaradas_1, names(d1))
    candidatas_2 <- if (is.null(declaradas_2)) {
      names(d2)
    } else .identificadores_intersect(declaradas_2, names(d2))
    # Y las que la lectura dejo afuera por permiso o por mascara,
    # declaradas o no: cada combinacion que no se comparo queda con su motivo.
    fuera_1 <- lector$fuera(t1)
    fuera_2 <- lector$fuera(t2)
    omitidas_1 <- if (is.null(declaradas_1)) character() else {
      .identificadores_setdiff(declaradas_1, c(names(d1), names(fuera_1)))
    }
    omitidas_2 <- if (is.null(declaradas_2)) character() else {
      .identificadores_setdiff(declaradas_2, c(names(d2), names(fuera_2)))
    }
    if (length(omitidas_1) || length(omitidas_2) || length(fuera_1) ||
        length(fuera_2)) {
      podas[[length(podas) + 1L]] <- .podas_columnas_fuera_coleccion(
        t1, t2, candidatas_1, candidatas_2,
        c(stats::setNames(rep("columna_no_escribible", length(omitidas_1)),
                          omitidas_1), fuera_1),
        c(stats::setNames(rep("columna_no_escribible", length(omitidas_2)),
                          omitidas_2), fuera_2)
      )
    }
    # Las columnas mezcladas de SQLite que el par compara (las de entero
    # ancho ya quedaron podadas): ver `.detectar_tipo_mixto_sqlite_dbi()`.
    mixtas_1 <- lector$tipo_mixto(t1)
    mixtas_1 <- mixtas_1[.nombres_presentes(mixtas_1$columna, candidatas_1), ,
                         drop = FALSE]
    mixtas_2 <- lector$tipo_mixto(t2)
    mixtas_2 <- mixtas_2[.nombres_presentes(mixtas_2$columna, candidatas_2), ,
                         drop = FALSE]
    rangos <- list(
      tabla1 = .marcar_enteros_inexactos_coleccion(
        lector$rangos_universo(t1, d1), d1, conexion
      ),
      tabla2 = .marcar_enteros_inexactos_coleccion(
        lector$rangos_universo(t2, d2), d2, conexion
      )
    )
    relacion <- tryCatch(
      detectar_relaciones(
        d1, d2, columnas_candidatas = list(candidatas_1, candidatas_2),
        # `muestra` se REENVIA. Sin esto valia el defecto de
        # `detectar_relaciones()` -1e5- y con `muestra > 1e5` la coleccion leia
        # mas filas de las que la cobertura usaba: el objeto publicaba
        # `filas_leidas_1 = 200000` y `meta$muestra_por_tabla = 2e5` como
        # evidencia, y la cobertura se calculaba sobre un submuestreo de 1e5 que
        # no se declaraba en ningun campo documentado.
        #
        # Medido: sobre las 200.000 filas que el objeto decia haber comparado la
        # cobertura es 0,499995 y el objeto publicaba 0, y la fila se contradecia
        # a si misma -`n_valores_comunes = 99999` junto a `cobertura = 0`-. Quien
        # llama declaro `muestra` y la funcion la ignoraba para el calculo
        # mientras la publicaba como alcance.
        muestra = muestra,
        umbral_cobertura = umbral_cobertura, podar = podar,
        tope_memoria_mb = if (is.finite(tope_memoria_mb)) {
          max(0, tope_memoria_mb - memoria_resultado_mb)
        } else Inf,
        .rangos = rangos,
        .rellenos_finales = list(
          tabla1 = lector$rellenos(t1), tabla2 = lector$rellenos(t2),
          todo_texto = lector$todo_texto,
          tipos = list(
            tabla1 = lector$tipos(t1), tabla2 = lector$tipos(t2)
          ),
          motor = .motor_permisos_columnas_dbi(conexion)
        ),
        # Los conteos de huerfanos llegan; la traza por fila no se calcula. Sus
        # indices serian posiciones en esta lectura, que no sirven para buscar
        # la fila en el motor, y ubicarlas cuesta una pasada por columna.
        .trazar_huerfanas = FALSE,
        # Las columnas mezcladas de SQLite con BLOB llegan escritas con su
        # clase de almacenamiento; en sus pares la otra columna se escribe
        # igual (ver `.clave_almacenamiento_dbi()`).
        .claves_almacenamiento = list(
          tabla1 = with(mixtas_1, columna[clase == "blob"]),
          tabla2 = with(mixtas_2, columna[clase == "blob"])
        )
      ), error = function(e) e
    )
    if (inherits(relacion, "condition")) {
      # `detectar_relaciones()` compara en memoria lo ya leido: su error es del
      # paquete, no del motor, y no se tapa como mensaje ajeno: tapado asi se
      # leia "`[literal omitido]` para [literal omitido] debe ser un [literal
      # omitido]...". Solo sus literales entre comillas, que podrian citar un
      # valor, siguen la regla de la proteccion.
      sin_comparar[[length(sin_comparar) + 1L]] <- data.frame(
        tabla_1 = t1, tabla_2 = t2,
        motivo = paste0("No se pudo comparar: ", .mensaje_propio_dbi(relacion)),
        como_resolverlo = "Revisar los tipos de las columnas comparadas.",
        stringsAsFactors = FALSE
      )
      next
    }
    # El par se comparo; si compara columnas mezcladas, lo dice: por valor,
    # que no es la regla del motor para una columna sin tipo declarado.
    # Una columna de afinidad numerica que guarda solo texto se lee como texto
    # y se compara como cualquier columna de texto: no es una mezcla que
    # declarar.
    mezcladas_1 <- .sin_solo_texto_tipo_mixto_dbi(mixtas_1)
    mezcladas_2 <- .sin_solo_texto_tipo_mixto_dbi(mixtas_2)
    if (nrow(mezcladas_1) || nrow(mezcladas_2)) {
      sin_comparar[[length(sin_comparar) + 1L]] <- .fila_par_tipo_mixto_dbi(
        t1, t2, mezcladas_1$columna, mezcladas_2$columna
      )
      pares_lectura_unica <- pares_lectura_unica + 1L
    }
    podas_relacion <- attr(relacion, "podas", exact = TRUE)
    if (nrow(podas_relacion)) {
      podas[[length(podas) + 1L]] <- data.frame(
        tabla_1 = rep(t1, nrow(podas_relacion)),
        tabla_2 = rep(t2, nrow(podas_relacion)),
        podas_relacion, stringsAsFactors = FALSE
      )
    }
    if (isTRUE(attr(relacion, "presupuesto_memoria_agotado", exact = TRUE))) {
      pares_parciales <- pares_parciales + 1L
    }
    combinaciones_comparadas <- combinaciones_comparadas +
      as.numeric(attr(relacion, "n_pares_comparados", exact = TRUE))
    memoria_relacion_mb <- attr(relacion, "memoria_resultado_mb", exact = TRUE)
    if (length(memoria_relacion_mb) && is.finite(memoria_relacion_mb)) {
      memoria_resultado_mb <- max(memoria_resultado_mb, memoria_relacion_mb)
    }
    if (!nrow(relacion)) next
    # `which()` y no la mascara: un par no comparado trae cobertura `NA`, y
    # `datos[NA, ]` devuelve una fila entera de `NA` en vez de ninguna. Lo que
    # no se comparo ya esta declarado en `cobertura_podas`; aca no corresponde.
    candidatas <- relacion[
      which(relacion$cobertura_tabla2_en_tabla1 >= umbral_cobertura), ,
      drop = FALSE
    ]
    alcance_1 <- .alcance_lectura_tabla(lector$bitacora(), t1)
    alcance_2 <- .alcance_lectura_tabla(lector$bitacora(), t2)
    # Con la tabla de REFERENCIA truncada la cobertura no es una estimacion
    # con ruido: es una cota inferior -un valor que no esta entre las filas
    # leidas puede estar en las demas-. Medido: una FK perfecta
    # de 20.000 filas, leidas 10.000 de cada lado, daba 0,4962 y el par
    # desaparecia de todas las salidas, cuando `detectar_relaciones()`
    # promete para su propio muestreo conservar completa la referencia. El
    # par se compara igual; lo que no se afirma es que no tenga relacion.
    #
    # La declaracion es de las combinaciones que no alcanzaron el umbral, y no
    # depende de las demas. Antes solo se declaraba si NINGUNA combinacion del
    # par lo alcanzaba: un indicador `activo` de dos valores, que llega a
    # cobertura 1 trivialmente, borraba de toda salida la FK
    # `id -> cliente_id` (0,4996 sobre las filas leidas, 5000 de 5000 en el
    # motor). Sigue siendo UNA fila por par -no una por cada
    # combinacion trivial-: cuantas quedaron sin conclusion y las que llegaron
    # mas alto, hasta cinco, con su cota. Una sola no alcanzaba: `id -> activo`
    # (0,5, dos valores) le ganaba a la FK (0,4996).
    comparadas <- !.pegar_clave_compuesta(list(
      relacion$columna_tabla1, relacion$columna_tabla2
    )) %in% .pegar_clave_compuesta(list(
      podas_relacion$columna_tabla1, podas_relacion$columna_tabla2
    ))
    cobertura_par <- relacion$cobertura_tabla2_en_tabla1
    debajo <- comparadas &
      (is.na(cobertura_par) | cobertura_par < umbral_cobertura)
    if (isTRUE(alcance_1$muestreado) && any(debajo)) {
      pares_sin_conclusion <- pares_sin_conclusion + 1L
      # Las que llegaron a algo, de mayor a menor: son las que pueden ser una
      # relacion recortada por la lectura. Las que quedaron en cero se cuentan.
      medidas <- which(debajo & !is.na(cobertura_par) & cobertura_par > 0)
      # La cobertura es numerica y no tiene `NA` en `medidas`; la ordenacion
      # explicita conserva el desempate por bytes del paquete y no depende del
      # locale de la sesion.
      medidas <- medidas[.orden_por_bytes(cobertura_par[medidas],
                                          decreasing = TRUE)]
      # La cota de una clave de alta cardinalidad no puede quedar enterrada
      # por indicadores triviales de dos o tres valores. Se conserva el top de
      # cobertura y se agrega el top de valores comunes, que es la evidencia
      # que distingue una candidata de una coincidencia accidental.
      comunes <- suppressWarnings(as.numeric(
        relacion$n_valores_comunes[medidas]
      ))
      conocidos <- which(!is.na(comunes))
      por_comunes <- if (length(conocidos)) {
        medidas[conocidos[.orden_por_bytes(comunes[conocidos], decreasing = TRUE)]]
      } else character()
      mostradas <- unique(c(utils::head(medidas, 5L),
                            utils::head(por_comunes, 5L)))
      cotas <- if (length(mostradas)) paste0(
        "`", .comillas_sin_locale(relacion$columna_tabla1[mostradas]), "` -> `",
        .comillas_sin_locale(relacion$columna_tabla2[mostradas]), "` ",
        signif(cobertura_par[mostradas], 4), collapse = ", "
      ) else NA_character_
      sin_conclusion <- sum(debajo)
      sin_comparar[[length(sin_comparar) + 1L]] <- data.frame(
        tabla_1 = t1, tabla_2 = t2,
        motivo = paste0(
        "Sin conclusi\u00f3n: la tabla de referencia `", t1, "` se ley\u00f3 ",
          "truncada (", nrow(d1),
          if (nrow(d1) == 1L) " fila) y " else " filas) y ",
          if (nrow(candidatas)) {
          paste0(
            sin_conclusion,
            if (sin_conclusion == 1L) {
              " combinaci\u00f3n de columnas no alcanz\u00f3 "
            } else {
              " combinaciones de columnas no alcanzaron "
            }
          )
          } else "ninguna columna alcanz\u00f3 ",
          "`umbral_cobertura` (", umbral_cobertura, ")",
          if (!is.na(cotas)) {
            paste0(
              " -la mayor fue ", signif(cobertura_par[[mostradas[[1L]]]], 4),
              ": ", cotas,
              if (sin_conclusion > length(mostradas)) {
                paste0(
                  "; ", sin_conclusion - length(mostradas),
                  if (length(medidas) > length(mostradas)) " m\u00e1s" else " en 0"
                )
              } else "",
              "-"
            )
          } else " -todas en 0 sobre las filas le\u00eddas-",
          ". Con la referencia incompleta la cobertura medida es una cota ",
          "inferior, as\u00ed que ",
          if (nrow(candidatas)) "no se descartan" else "el par no se descarta",
          " como sin relaci\u00f3n.",
          if (nrow(candidatas)) {
            paste0(
              " Lo alcanzaron ", nrow(candidatas),
              if (nrow(candidatas) == 1L) " combinaci\u00f3n, que " else
                " combinaciones, que ",
              "est\u00e1n en `relaciones`."
            )
          } else ""
        ),
        como_resolverlo = paste(
          "Aumentar `muestra` hasta leer completa la tabla de referencia, o",
          "declarar `orden` por la clave en las dos tablas para alinear las",
          "lecturas, y volver a comparar."
        ),
        stringsAsFactors = FALSE
      )
    }
    if (!nrow(candidatas)) next
    candidatas$tabla_1 <- t1
    candidatas$tabla_2 <- t2
    candidatas$filas_leidas_1 <- nrow(d1)
    candidatas$filas_leidas_2 <- nrow(d2)
    # El alcance se publica POR PAR y en la fila, no como atributo del objeto.
    # Antes lo unico que sobrevivia eran los atributos de `detectar_relaciones()`
    # del PRIMER par publicado -`do.call(rbind, ...)` conserva los del primer
    # argumento-, con etiquetas `tabla1`/`tabla2` que no nombran a ningun par:
    # medido, con dos pares publicados decian `filas_totales = c(5, 5)` y
    # `muestreado = c(FALSE, FALSE)` mientras el segundo par habia leido 10.000
    # filas de 20.000, y `n_pares_totales` contaba uno de dos.
    candidatas$filas_totales_1 <- alcance_1$filas_totales
    candidatas$filas_totales_2 <- alcance_2$filas_totales
    candidatas$muestreado_1 <- alcance_1$muestreado
    candidatas$muestreado_2 <- alcance_2$muestreado
    candidatas$momento <- momento
    # Los conteos de huerfanos van al final de la fila, para que las columnas
    # que `relaciones` ya publicaba conserven su posicion. Se quitan y se
    # vuelven a poner -no se reordena con `[`- porque seleccionar columnas
    # descarta los atributos de la tabla.
    for (conteo in names(.columnas_huerfanos_relacion())) {
      valores <- candidatas[[conteo]]
      candidatas[[conteo]] <- NULL
      candidatas[[conteo]] <- valores
    }
    encontradas[[length(encontradas) + 1L]] <- candidatas
    memoria_resultado_mb <- memoria_resultado_mb +
      as.numeric(utils::object.size(candidatas)) / 1024^2
  }

  relaciones <- if (length(encontradas)) {
    unidas <- do.call(rbind, encontradas)
    # Y los atributos heredados del primer par se retiran: describen UN par y se
    # leian como si describieran el objeto entero. Lo que dicen ahora vive en las
    # columnas `filas_totales_*` y `muestreado_*`, una por par, y el conteo de
    # pares vive en `meta`, que si cuenta todos.
    for (sobrante in c(
      "filas_totales", "filas_analizadas", "muestreado", "n_pares_totales",
      "n_pares_comparados", "n_pares_podados", "podas", "memoria_resultado_mb"
    )) {
      attr(unidas, sobrante) <- NULL
    }
    unidas
  } else {
    .relaciones_coleccion_vacias()
  }
  cobertura_pares <- if (length(sin_comparar)) {
    do.call(rbind, sin_comparar)
  } else {
    data.frame(
      tabla_1 = character(), tabla_2 = character(), motivo = character(),
      como_resolverlo = character(), stringsAsFactors = FALSE
    )
  }
  cobertura_podas <- if (length(podas)) {
    do.call(rbind, podas)
  } else {
    .cobertura_podas_vacia()
  }
  rownames(relaciones) <- NULL
  rownames(cobertura_pares) <- NULL
  rownames(cobertura_podas) <- NULL
  estado <- lector$estado()
  bitacora <- lector$bitacora()
  estructura <- list(
    relaciones = relaciones,
    cobertura_pares = cobertura_pares,
    meta = list(
      coleccion = coleccion$nombre,
      pares_declarados = nrow(pares),
      # Un par sin conclusion SE COMPARO -con la referencia truncada- y esta en
      # `cobertura_pares` porque su respuesta falta; no se resta dos veces.
      pares_comparados = nrow(pares) - nrow(cobertura_pares) +
        pares_sin_conclusion + pares_lectura_unica,
      pares_faltantes = nrow(cobertura_pares) - pares_lectura_unica,
      pares_sin_conclusion = pares_sin_conclusion,
      pares_parciales = pares_parciales,
      pares_sin_comparar_por_presupuesto = pares_presupuesto,
      pares_repetidos_descartados = repetidos,
      muestra_por_tabla = muestra,
      umbral_cobertura = umbral_cobertura,
      tablas_distintas = length(.identificadores_unicos(
        c(pares$tabla_1, pares$tabla_2)
      )),
      lecturas_realizadas = estado$lecturas,
      lecturas_evitadas_por_cache = estado$reutilizaciones,
      tablas_en_cache = estado$tablas_en_cache,
      memoria_cache_mb = estado$memoria_cache_mb,
      cache_completa = estado$cache_completa,
      tope_cache_mb = tope_cache_mb,
      tope_memoria_mb = tope_memoria_mb,
      memoria_resultado_mb = memoria_resultado_mb,
      combinaciones_comparadas = combinaciones_comparadas,
      combinaciones_podadas = nrow(cobertura_podas),
      consultas_rangos = estado$consultas_rangos,
      columnas_candidatas = columnas_candidatas,
      podas_por_motivo = if (nrow(cobertura_podas)) {
        as.list(table(.factor_por_bytes(cobertura_podas$motivo)))
      } else list(),
      lecturas = bitacora,
      orden_declarado = orden,
      # `estable` sale de la BITACORA -si cada lectura llevo `ORDER BY`- y no de
      # si el argumento vino. Miraba `!is.null(orden)`, que es una pregunta
      # distinta: medido con `orden = list(t11 = "id")` sobre dos tablas, la
      # lectura de `t09` salia sin `ORDER BY` -la bitacora lo declaraba con
      # `orden_declarado = FALSE`- y el objeto publicaba `estable = TRUE`. Y con
      # `orden = list("id")` -una lista sin nombres- NINGUNA tabla recibia orden y
      # `estable` seguia en `TRUE`. El objeto se contradecia a si mismo: el dato
      # correcto ya estaba en la bitacora, dos campos mas arriba.
      #
      # Sin ninguna lectura exitosa no se afirma que sea repetible: no hay nada
      # de lo que afirmarlo.
      estable = local({
        realizadas <- if (NROW(bitacora)) {
          which(!is.na(bitacora$ok) & bitacora$ok)
        } else integer()
        length(realizadas) > 0L &&
          all(bitacora$orden_declarado[realizadas])
      }),
      nota_orden = local({
        realizadas <- if (NROW(bitacora)) {
          which(!is.na(bitacora$ok) & bitacora$ok)
        } else integer()
        sin_orden <- realizadas[!bitacora$orden_declarado[realizadas]]
        if (!length(realizadas)) {
          "No hubo ninguna lectura, as\u00ed que no se afirma nada sobre su repetibilidad."
        } else if (!length(sin_orden)) {
          paste(
            "Se declar\u00f3 `orden` para todas las tablas le\u00eddas: la lectura es",
            "repetible mientras las columnas de orden identifiquen las filas de",
            "forma \u00fanica."
          )
        } else if (length(sin_orden) == length(realizadas)) {
          paste(
            "Ninguna lectura llev\u00f3 `ORDER BY`, as\u00ed que una lectura acotada",
            "devuelve un subconjunto arbitrario: el resultado no es repetible",
            "entre corridas ni entre motores."
          )
        } else {
          paste0(
            "Solo parte de las tablas se ley\u00f3 con `ORDER BY`. Sin orden, la ",
            "lectura de ",
            paste0("`", bitacora$tabla[sin_orden], "`", collapse = ", "),
            " devuelve un subconjunto arbitrario, as\u00ed que el resultado no es ",
            "repetible."
          )
        }
      }),
      alcance = paste(
        "Cada par se compar\u00f3 sobre una muestra de filas de cada tabla. Una",
        "relaci\u00f3n candidata sobre una muestra no es una clave for\u00e1nea",
        "comprobada: es un indicio que hay que confirmar contra el diccionario",
        "de datos."
      )
    )
  )
  estructura$cobertura_podas <- cobertura_podas
  class(estructura) <- "relaciones_coleccion"
  estructura
  })
}
