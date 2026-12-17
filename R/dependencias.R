.limite_clave_dependencia <- 2^53

.clave_dependencia_segura <- function(k_x, k_y) {
  as.numeric(k_x) * as.numeric(k_y) <= .limite_clave_dependencia
}

.codificar_parejas_dependencia <- function(grupo, y) {
  valores_y <- unique(y)
  k_x <- length(unique(grupo))
  k_y <- length(valores_y)
  if (.clave_dependencia_segura(k_x, k_y)) {
    clave <- (as.numeric(grupo) - 1) * k_y + match(y, valores_y)
    return(match(clave, unique(clave)))
  }
  # Con el separador por omision -"."- el par (`a.b`, `c`) y el par (`a`,
  # `b.c`) eran el mismo, y una dependencia que no se cumple parecia cumplirse.
  # Es el mismo arreglo que el de las evaluaciones.
  .codigos_filas(data.frame(
    grupo = grupo, dependiente = .nombres_para_operar(y),
    stringsAsFactors = FALSE
  ))
}

# `posiciones` es la fila de cada par valido en los vectores recibidos: la
# particion descarta los ausentes, y sin ella las filas que rompen una
# dependencia no se pueden nombrar en la tabla. `claves_x` y `claves_y` son las de
# cada columna entera (`.valores_relacion()`, que las escribe valor por valor):
# quien compara muchos pares las escribe una vez por columna y no una por par, que
# era casi toda la busqueda.
.particion_dependencia <- function(x, y, claves_x = .valores_relacion(x),
                                   claves_y = .valores_relacion(y)) {
  validos <- !is.na(x) & !is.na(y)
  x <- claves_x[validos]
  y <- claves_y[validos]
  n <- length(x)
  if (!n) {
    return(list(
      n = 0L, x = x, y = y, grupo = integer(), pareja = integer(),
      conteos = integer(), grupos = 0L, posiciones = integer()
    ))
  }
  valores_x <- unique(x)
  grupo <- match(x, valores_x)
  pareja <- .codificar_parejas_dependencia(grupo, y)
  list(
    n = n, x = x, y = y, grupo = grupo, pareja = pareja,
    conteos = tabulate(pareja), grupos = length(valores_x),
    posiciones = which(validos)
  )
}

# La ausencia declarada tiene que quitarse antes de agrupar, no despues de
# publicar la dependencia: una misma fila invalida los dos sentidos del par.
# La decision sobre la identidad la toma la mascara del resumen. Para texto que
# el resumen reconoce como numero se usa su conversion, y para texto categorico
# se conserva la identidad textual que la relacion puede comparar.
.mascara_sentinelas_relacion <- function(x, sentinelas_numericos = NULL) {
  declarados <- .sentinelas_numericos_declarados(sentinelas_numericos)
  if (!length(declarados) || !length(x) || is.raw(x) ||
      is.list(x) || .es_columna_compuesta(x) || inherits(x, c("Date", "POSIXt"))) {
    return(rep(FALSE, length(x)))
  }
  if (inherits(x, "integer64")) {
    # La misma comparacion que el perfil: un doble decide quien puede coincidir y
    # el entero exacto lo confirma. Comparar el texto del entero con el doble
    # (`"100000" %in% 1e5`) no encuentra el centinela redondo, que el doble
    # escribe `1e+05`.
    identidad <- tryCatch(
      .centinela_ausencia(x, declarados),
      error = function(e) NULL
    )
    return(!is.na(x) & !is.na(identidad))
  }
  valores <- if (is.numeric(x)) {
    as.numeric(x)
  } else if (inherits(x, "difftime")) {
    as.numeric(x)
  } else if (is.character(x) || is.factor(x)) {
    texto <- .texto_analizable(x)$valores
    inferencia <- tryCatch(
      .inferir_tipo_interno(texto, muestra = Inf, conservar_cache = TRUE),
      error = function(e) NULL
    )
    cuantitativos <- if (!is.null(inferencia) &&
                         as.character(inferencia$tipo) %in% c("entero", "doble")) {
      tryCatch(
        .valores_cuantitativos(
          texto, inferencia, inferencia$formatos_fecha,
          sentinelas_numericos = declarados
        ),
        error = function(e) NULL
      )
    } else NULL
    if (is.list(cuantitativos) && cuantitativos$clase %in% c("numero", "integer64")) {
      cuantitativos$valores
    } else {
      texto
    }
  } else {
    return(rep(FALSE, length(x)))
  }
  identidad <- tryCatch(
    .centinela_ausencia(valores, declarados),
    error = function(e) NULL
  )
  if (is.null(identidad) || length(identidad) != length(valores)) {
    return(rep(FALSE, length(valores)))
  }
  !is.na(valores) & !is.na(identidad)
}

# Una sola validacion para las tres puertas que reciben la declaracion: el
# perfil, las dependencias y las asociaciones. Las dos ultimas aceptan `NULL`,
# que es no declarar nada.
.validar_sentinelas_numericos <- function(sentinelas_numericos,
                                          permitir_nulo = FALSE) {
  if (permitir_nulo && is.null(sentinelas_numericos)) {
    return(invisible(NULL))
  }
  # La forma por columna: `R/ausencias-columna.R`.
  if (.es_ausencias_por_columna(sentinelas_numericos)) {
    .validar_nombres_ausencias(sentinelas_numericos, "sentinelas_numericos")
    for (valores in sentinelas_numericos) .validar_vector_sentinelas(valores)
    return(invisible(NULL))
  }
  .validar_vector_sentinelas(sentinelas_numericos)
}

.enmascarar_sentinelas_relacion <- function(datos, sentinelas_numericos = NULL) {
  # Con la forma por columna, cada columna enmascara con su entrada.
  por_columna <- .es_ausencias_por_columna(sentinelas_numericos)
  if (!por_columna &&
      !length(.sentinelas_numericos_declarados(sentinelas_numericos))) {
    return(datos)
  }
  nombres <- names(datos)
  for (i in seq_along(datos)) {
    propios <- if (por_columna) {
      .sentinelas_de_columna(sentinelas_numericos, nombres[[i]])
    } else {
      sentinelas_numericos
    }
    mascara <- .mascara_sentinelas_relacion(
      datos[[i]], propios
    )
    if (any(mascara)) {
      valores <- datos[[i]]
      valores[mascara] <- NA
      datos[[i]] <- valores
    }
  }
  datos
}

.resumen_dependencia <- function(x, y, particion = NULL) {
  if (is.null(particion)) particion <- .particion_dependencia(x, y)
  n <- particion$n
  if (!n) {
    return(list(cumplimiento = NA_real_, n = 0L, grupos = 0L,
                violaciones = 0L, grupos_conflicto = integer()))
  }
  grupo <- particion$grupo
  pareja <- particion$pareja
  conteos <- particion$conteos
  primera <- !duplicated(pareja)
  grupo_pareja <- integer(length(conteos))
  grupo_pareja[pareja[primera]] <- grupo[primera]
  maximos <- tapply(conteos, grupo_pareja, max)
  conformes <- sum(maximos)
  n_valores_por_grupo <- tabulate(grupo_pareja, nbins = max(grupo))
  grupos_conflicto <- which(n_valores_por_grupo > 1L)
  list(
    cumplimiento = conformes / n,
    n = n,
    grupos = particion$grupos,
    violaciones = n - conformes,
    grupos_conflicto = grupos_conflicto,
    grupo = grupo,
    x = particion$x,
    y = particion$y,
    fila_modal = if (conformes < n) {
      .fila_modal_dependencia(primera, pareja, grupo, conteos, maximos)
    } else integer()
  )
}

# La pareja modal de cada grupo sale del MISMO maximo que cuenta los conformes:
# decidida en otro lugar, las filas que rompen la dependencia podrian no sumar
# sus violaciones. Se guarda la primera fila (entre las validas) de esa pareja
# y no su codigo, porque el codigo depende de la codificacion elegida en
# `.codificar_parejas_dependencia()` y la fila no. Con empate en el maximo gana
# la pareja que aparece primero en la tabla: `"ZZ" -> "a" | "b"` con tres filas
# cada una toma `"a"` si su primera fila esta antes, y las tres de `"b"` son
# las que rompen.
.fila_modal_dependencia <- function(primera, pareja, grupo, conteos, maximos) {
  maximo_grupo <- integer(max(grupo))
  maximo_grupo[as.integer(names(maximos))] <- as.integer(maximos)
  primeras_filas <- which(primera)
  candidatas <- primeras_filas[
    conteos[pareja[primeras_filas]] == maximo_grupo[grupo[primeras_filas]]
  ]
  modal <- candidatas[!duplicated(grupo[candidatas])]
  fila_modal <- integer(length(maximo_grupo))
  fila_modal[grupo[modal]] <- modal
  fila_modal
}

# Las filas cuya pareja no es la modal de su grupo, como posiciones en los
# vectores que recibio la particion. Son exactamente `violaciones`: la moda
# de cada grupo es la de `.fila_modal_dependencia()`, cuyo conteo es el maximo
# que suma los conformes.
.filas_rompen_dependencia <- function(particion, resumen) {
  if (!particion$n || !length(resumen$fila_modal)) return(integer())
  pareja <- particion$pareja
  particion$posiciones[
    pareja != pareja[resumen$fila_modal[particion$grupo]]
  ]
}

.evidencia_dependencia <- function(resumen, max_ejemplos = 5L) {
  if (!length(resumen$grupos_conflicto)) return("")
  # La primera fila de cada grupo, en una pasada: de a un grupo recorria la tabla
  # entera por cada uno de los que tienen un conflicto.
  representantes <- match(resumen$grupos_conflicto, resumen$grupo)
  orden <- .orden_por_bytes(
    resumen$x[representantes], resumen$grupos_conflicto
  )
  ejemplos <- utils::head(resumen$grupos_conflicto[orden], max_ejemplos)
  paste(vapply(ejemplos, function(grupo) {
    indices <- which(resumen$grupo == grupo)
    valores <- unique(resumen$y[indices])
    valores <- valores[.orden_por_bytes(valores)]
    paste0(
      .comillas_sin_locale(.bytes_de_clave_relacion(resumen$x[[indices[[1L]]]]), quote = '"'),
      " -> ",
      paste(.comillas_sin_locale(
        .bytes_de_clave_relacion(valores), quote = '"'
      ), collapse = " | ")
  )
  }, character(1L)), collapse = "; ")
}

# Un texto con bytes invalidos se compara por su clave de
# bytes, `<lupa-byte:4D6172ED61>`, y no como `NA`. Esa clave sirve para agrupar;
# la evidencia vuelve a los bytes, que `encodeString()` escribe como la
# consola: `"Mar\xeda"`.
.bytes_de_clave_relacion <- function(x) {
  if (!is.character(x) || !length(x)) return(x)
  claves <- !is.na(x) & grepl("^<lupa-byte:([0-9A-F]{2})+>$", x, perl = TRUE)
  if (any(claves)) {
    x[claves] <- vapply(x[claves], function(clave) {
      hex <- substr(clave, 12L, nchar(clave) - 1L)
      pares <- substring(hex, seq(1L, nchar(hex), 2L), seq(2L, nchar(hex), 2L))
      rawToChar(as.raw(strtoi(pares, 16L)))
    }, character(1L), USE.NAMES = FALSE)
  }
  x
}

# Una sola funcion contesta "¿esta proporcion alcanza el umbral?", y la usan
# los DOS lugares que lo preguntan: la poda -con el maximo de conformes que el
# par podria llegar a tener- y el filtro del informe -con los conformes reales-.
#
# Escribirlas por separado costo tres correcciones en la misma noche, porque dos
# expresiones algebraicamente equivalentes no son iguales en punto flotante:
# `d > n * (1 - umbral)` pierde el borde con `umbral = 0.8`, `n - d < n * umbral`
# lo pierde con `0.56`, y cada forma tiene su propio conjunto de umbrales donde
# falla. Mientras la poda y el filtro sean expresiones distintas, la unica manera
# de saber que coinciden es probar todos los umbrales; compartiendo funcion, no
# hay nada que coincidir.
#
# No lleva tolerancia a proposito: una tolerancia cambiaria lo que el umbral
# significa, y eso seria parte del contrato publico, no un detalle interno.
.alcanza_umbral_dependencia <- function(conformes, n, umbral) {
  if (length(n) != 1L || is.na(n) || n <= 0) return(FALSE)
  proporcion <- conformes / n
  is.finite(proporcion) && proporcion >= umbral
}

# Si faltan valores en cualquiera de las dos columnas, las cardinalidades de
# `estadisticas` no pertenecen al mismo subconjunto que `.resumen_dependencia`
# y no sirven para acotar nada. Sin ausentes, en cambio, ya son exactamente las
# cardinalidades del subconjunto valido y la cota es segura: cada grupo de X
# puede aportar como maximo un valor modal de Y, asi que al menos `k_y - k_x`
# apariciones contradicen X -> Y. La cota de pares distinta es mas fuerte, pero
# reutiliza la particion que de todos modos necesita el resumen cuando el par
# sobrevive: si hay `P` pares distintos, cada uno de los `k_x` grupos puede
# conservar como maximo una pareja modal, asi que hay al menos `P - k_x`
# violaciones. `P` se calcula sobre el subconjunto valido.
.poda_dependencia_cardinalidad <- function(estadistica_x, estadistica_y,
                                           n, umbral) {
  if (estadistica_x$n != n || estadistica_y$n != n) return(FALSE)
  # La comparacion NO se escribe `d > n * (1 - umbral)`: `1 - 0.8` da
  # 0,19999999999999996 y `5 * (1 - 0.8)` da 0,99999999999999978, asi que con
  # `d = 1` la resta dispara la poda y se pierde un par cuyo cumplimiento vale
  # exactamente el umbral -y el filtro de informe es `cumplimiento < umbral`,
  # o sea que igualarlo SI se informa-. Escrita como el maximo alcanzable
  # contra lo que el umbral exige, el borde no se pierde: medido sobre 200.000
  # casos, la forma anterior podaba de mas 88 veces y esta ninguna.
  # La comparacion se hace con la DIVISION y no con el producto. Escribirla
  # `n - d < n * umbral` parece equivalente y no lo es: `25 * 0.56` da
  # 14.000000000000002, asi que `14 < 25 * 0.56` es cierto y se poda un par
  # cuyo cumplimiento maximo vale exactamente 0,56. Con `(n - d) / n < umbral`
  # el borde se conserva. Barrido con umbrales de hasta seis decimales y `n`
  # hasta un millon: la forma del producto poda de mas, esta no falla en
  # ninguno de los dos sentidos.
  maximo_conformes <- n - (estadistica_y$n_distintos - estadistica_x$n_distintos)
  !.alcanza_umbral_dependencia(maximo_conformes, n, umbral)
}

# Las filas que acierta la moda del dependiente sin agrupar, sobre las mismas
# filas que el resumen: las que tienen los dos valores presentes.
.conformes_sin_determinante <- function(particion) {
  if (!particion$n) return(0L)
  max(tabulate(match(particion$y, unique(particion$y))))
}

# Tasa de valores distintos del determinante desde la cual un par con dependiente
# casi constante se descarta si su ventaja sale solo de grupos de una fila.
# Medido: los determinantes del falso positivo -una fecha, un monto- tienen 0,6;
# una categoria con 40 valores en 1000 filas, 0,04.
.MIN_TASA_DETERMINANTE_VACUO <- 0.5

# La dependencia le gana a la moda del dependiente dentro de los grupos del
# determinante que tienen mas de una fila? Los grupos de una fila siempre
# acierta su unico valor, asi que no prueban nada.
.ventaja_en_grupos_repetidos <- function(particion) {
  if (!particion$n) return(FALSE)
  tamano <- tabulate(particion$grupo, nbins = particion$grupos)
  repetidas <- tamano[particion$grupo] > 1L
  if (!any(repetidas)) return(FALSE)
  conteo_pareja <- particion$conteos
  grupo_pareja <- integer(length(conteo_pareja))
  primera <- !duplicated(particion$pareja)
  grupo_pareja[particion$pareja[primera]] <- particion$grupo[primera]
  maximos <- tapply(conteo_pareja, grupo_pareja, max)
  conformes <- sum(maximos[tamano[as.integer(names(maximos))] > 1L])
  claves_y <- match(particion$y, unique(particion$y))
  moda_y <- which.max(tabulate(claves_y))
  conformes > sum(claves_y[repetidas] == moda_y)
}

# Lo mismo sobre la tabla entera, cuando la busqueda leyo una muestra. En una
# muestra los grupos se parten: un lote de dos filas deja una, y una dependencia
# que sostienen unos pocos lotes parecia sostenida por filas sueltas. Medido: se
# dejaba de publicar una dependencia exacta con siete filas fuera de la moda.
# `x`, los valores del determinante (`.valores_relacion()`); `codigos_y`, los del
# dependiente como enteros. Solo se miran los grupos con alguna fila fuera de la
# moda: los demas aciertan lo mismo que ella.
.ventaja_en_la_tabla <- function(x, codigos_y) {
  validas <- !is.na(x) & !is.na(codigos_y)
  moda <- which.max(tabulate(codigos_y[validas]))
  otras <- which(validas & codigos_y != moda)
  if (!length(otras)) return(FALSE)
  grupos <- unique(x[otras])
  de_la_moda <- which(validas & codigos_y == moda)
  con_la_moda <- tabulate(match(x[de_la_moda], grupos), length(grupos))
  grupo <- match(x[otras], grupos)
  clave <- (grupo - 1) * max(codigos_y[otras]) + codigos_y[otras]
  pareja <- match(clave, unique(clave))
  conteos <- tabulate(pareja)
  grupo_pareja <- grupo[!duplicated(pareja)]
  # Un grupo de una fila no prueba nada.
  con_mas_de_una <- con_la_moda + tabulate(grupo, length(grupos)) > 1L
  any(con_mas_de_una[grupo_pareja] & conteos > con_la_moda[grupo_pareja])
}

.poda_dependencia_pares <- function(particion, umbral) {
  if (!particion$n) return(FALSE)
  # Misma forma que la cota debil, y por el mismo motivo de exactitud.
  maximo_conformes <- particion$n -
    (length(particion$conteos) - particion$grupos)
  !.alcanza_umbral_dependencia(maximo_conformes, particion$n, umbral)
}

#' Detectar dependencias funcionales entre columnas
#'
#' Busca pares ordenados `determinante -> dependiente`. El cumplimiento es la
#' proporción de filas que coincide con el valor modal del dependiente para
#' cada valor del determinante; por eso una dependencia aproximada señala
#' directamente las filas minoritarias que pueden ser errores de carga. Esta
#' función no devuelve esas filas: [perfilar()] publica cada dependencia que no
#' es exacta como el hallazgo `relacion_funcional_columnas`, con las filas que
#' la rompen en su `trazabilidad`. El valor modal es el más frecuente; si dos
#' empatan, el que aparece primero en la tabla, y las filas del otro son las que
#' cuentan en `n_violaciones`.
#'
#' Para evitar resultados vacíos o triviales, se omiten por defecto las claves
#' únicas, los determinantes cuya tasa de valores distintos alcanza
#' `umbral_casi_clave`, los determinantes cuya moda alcanza
#' `umbral_casi_constante` y los dependientes constantes. Tampoco se informa un
#' par cuyo determinante no acierta más filas que la moda del dependiente sin
#' agrupar: con un dependiente casi constante —un `estado` que vale `"ACTIVO"`
#' en el 99,7 % de las filas— cualquier columna alcanzaría el umbral sin
#' aportar nada. Si ese dependiente casi constante tiene una proporción modal de
#' al menos `umbral_casi_constante`, tampoco se informa un par con determinante
#' de tasa de valores distintos de 0,5 o más cuya ventaja sobre la moda sale sólo
#' de valores del determinante que aparecen en una única fila: esa fila queda "explicada" por sí misma, sin que ningún grupo repetido
#' la sostenga. El
#' valor predeterminado de `umbral = 0.995` exige que como máximo 5 de cada
#' 1.000 filas contradigan la relación. Los ausentes de cualquiera de las dos
#' columnas no integran el cálculo.
#' El descarte ocurre antes de construir agrupaciones. El valor predeterminado
#' `umbral_casi_clave = 0.8` excluye determinantes con menos de 1,25 filas por
#' valor distinto en promedio: aun si cumplen, suelen describir una casi-clave
#' y no una regla reutilizable.
#' Las columnas compuestas —matrices o arreglos de más de una dimensión— no se
#' toman como determinantes ni dependientes: no son valores escalares por fila.
#'
#' El costo crece aproximadamente como `columnas^2 * filas`. `max_columnas`
#' conserva las primeras columnas analizables, `max_comparaciones` limita el
#' número de pares columna a columna y `muestra` aplica una única muestra de
#' filas enteras a toda la tabla, de modo que las relaciones entre filas no se
#' rompen. La muestra parte la tabla en tantos tramos consecutivos como filas
#' pide y toma una de cada tramo, en una posición que sale de un hash
#' determinista del número de tramo: es la misma en cada corrida, no usa el
#' generador de números aleatorios ni su estado, y no se alinea con datos
#' periódicos. `max_trabajo` acota el producto entre pares posibles y filas
#' analizadas. Es un presupuesto estimado, no una medición de segundos: permite
#' que el tope efectivo de pares baje cuando la tabla tiene muchas filas. Los
#' atributos del resultado declaran todos los recortes.
#'
#' Una muestra conserva cada fila entera, pero no la cantidad de filas por
#' valor: sobre datos agrupados en filas consecutivas, la muestra toma a lo
#' sumo una fila de cada tramo y el determinante parece una clave. Por eso los
#' descartes por casi-clave y casi-constante se verifican sobre la columna
#' completa; si sólo la muestra los produjo, el motivo es
#' `casi_clave_solo_en_muestra` o `casi_constante_solo_en_muestra`, la columna
#' sigue fuera —evaluarla sobre esa muestra daría dependencias exactas sin
#' evidencia— y [perfilar()] lo declara en `cobertura_diagnosticos`.
#'
#' Lo que la muestra encuentra se recalcula sobre la tabla completa: cada
#' dependencia publicada sale con el cumplimiento, los grupos, las violaciones
#' y la evidencia de todas las filas, y la que ya no alcanza el criterio no se
#' publica. Una muestra puede mostrar exacta una relación que la tabla
#' contradice —una muestra sistemática, a paso fijo, se alineaba con un panel
#' mensual cuyo tamaño hacía que el paso cayera justo en el período, y tomaba
#' siempre los mismos meses—. El recálculo cuesta una pasada por dependencia publicada y entra
#' en `max_trabajo`; las que no entran conservan las cifras de la muestra, y
#' [perfilar()] lo declara.
#'
#' @param datos Tabla que se desea examinar.
#' @param umbral Cumplimiento mínimo en `[0, 1]`.
#' @param muestra Máximo de filas; `Inf` desactiva el muestreo.
#' @param max_columnas Máximo de columnas analizadas.
#' @param max_comparaciones Máximo de pares determinante-dependiente que se
#'   comparan. `Inf` desactiva el presupuesto.
#' @param max_trabajo Máximo de unidades fila-par estimadas. `Inf` desactiva el
#'   presupuesto que escala con las filas; se combina con
#'   `max_comparaciones` y se aplica el límite más restrictivo.
#' @param umbral_casi_constante Proporción modal a partir de la cual un
#'   determinante se descarta por casi constante.
#' @param umbral_casi_clave Tasa de valores distintos a partir de la cual un
#'   determinante se descarta por casi clave, salvo que `incluir_claves` sea
#'   verdadero.
#' @param incluir_claves Si se incluyen determinantes únicos, que satisfacen
#'   dependencias de forma trivial.
#' @param min_observaciones Mínimo de pares presentes para informar una
#'   dependencia.
#' @param max_ejemplos Máximo de contradicciones concretas en `evidencia`.
#' @param proteger_datos_personales Si los valores de las columnas clasificadas
#'   como dato personal se ocultan en `evidencia`. `FALSE` por omisión; los
#'   nombres de columna y los conteos se conservan igual. La clasificación se
#'   hace aquí por léxico y por forma —esta función no recibe un perfil—, así
#'   que lo que sólo quien conoce los datos sabe personal entra por
#'   `columnas_personales`. [perfilar()] la llama con `FALSE` porque protege el
#'   perfil entero después.
#' @param columnas_personales Columnas que traen datos personales, declaradas
#'   con la misma forma que acepta [perfilar()]: nombres de columna, o un vector
#'   con nombre donde el nombre es la columna y el valor es el tipo. Sin ella,
#'   una columna que el léxico no reconoce —un legajo interno— publica sus
#'   valores en `evidencia`. Sólo tiene efecto con
#'   `proteger_datos_personales = TRUE`.
#' @param sentinelas_numericos Vector de valores declarados como ausencia. Las
#'   celdas que contienen un valor declarado no participan en la dependencia,
#'   igual que una celda `NA`; por eso `n_evaluados` cuenta sólo las filas con
#'   ambas columnas presentes. La lista por omisión no se considera una
#'   declaración. Acepta también una lista por columna, como en [perfilar()]:
#'   cada columna enmascara sólo lo declarado para ella, y un nombre que la
#'   tabla no tiene es un error.
#'
#' @return Data frame de clase `dependencias_funcionales`, ordenado por
#'   cumplimiento y soporte. `evidencia` cita contradicciones concretas, y **no
#'   publica los valores de una columna clasificada como dato personal**: la
#'   evidencia de un par que nombra una columna personal sale entera como
#'   `[evidencia protegida]` —lo mismo que en el perfil— y, en las demás, lo que
#'   repite un valor de una columna personal de la tabla —una observación que
#'   cita la cédula— se tapa con el mismo piso que aplica [perfilar()]. Los atributos `muestreado`, `filas_analizadas`,
#'   `columnas_analizadas`, `columnas_omitidas`, `columnas_descartadas` y
#'   `truncado` documentan el alcance efectivo. `n_pares_posibles`,
#'   `n_pares_comparados`, `n_pares_sin_comparar` y `max_comparaciones`
#'   documentan el presupuesto de comparaciones. `trabajo_estimado`,
#'   `trabajo_comparado`, `trabajo_sin_comparar`, `unidad_trabajo` y
#'   `max_trabajo` documentan el presupuesto por filas. Con muestra,
#'   `verificadas_tabla_completa` dice, fila por fila, si las cifras se
#'   recalcularon sobre la tabla completa, y `n_descartadas_tabla_completa`
#'   cuenta las que la muestra mostraba y la tabla no sostiene.
#'   `columnas_descartadas`
#'   es un data frame que explica por qué una columna no se usó como
#'   determinante. Una columna cuyo nombre se repite en la tabla no entra en
#'   ninguna dependencia, de ningún lado, y se descarta con el motivo
#'   `nombre_repetido`: la fila diría `k -> k` sin decir cuál columna es cuál.
#' @export
#'
#' @seealso [detectar_claves()], [proponer_modelo()], [perfilar()]
#'
#' @examples
#' datos <- data.frame(
#'   codigo = rep(1:3, each = 4),
#'   descripcion = rep(c("A", "B", "C"), each = 4),
#'   valor = seq_len(12)
#' )
#' detectar_dependencias(datos, min_observaciones = 4)
detectar_dependencias <- function(datos, umbral = 0.995, muestra = 1e5,
                                  max_columnas = 100L,
                                  umbral_casi_constante = 0.95,
                                  umbral_casi_clave = 0.8,
                                  incluir_claves = FALSE,
                                  min_observaciones = 10L,
                                  max_ejemplos = 5L,
                                   max_comparaciones = 200000L,
                                   max_trabajo = 100000000,
                                   proteger_datos_personales = FALSE,
                                   columnas_personales = character(),
                                   sentinelas_numericos = NULL) {
  limite_muestra <- .validar_muestra(muestra)
  if (is.data.frame(datos) && nrow(datos) > limite_muestra) {
    huella <- .indices_huella_tabla(datos, limite_muestra)
    muestra <- .muestra_con_indices(limite_muestra, huella$indices)
  }
  .detectar_dependencias_interno(
    datos, umbral = umbral, muestra = muestra, max_columnas = max_columnas,
    umbral_casi_constante = umbral_casi_constante,
    umbral_casi_clave = umbral_casi_clave, incluir_claves = incluir_claves,
    min_observaciones = min_observaciones, max_ejemplos = max_ejemplos,
    max_comparaciones = max_comparaciones, max_trabajo = max_trabajo,
    proteger_datos_personales = proteger_datos_personales,
    columnas_personales = columnas_personales,
    sentinelas_numericos = sentinelas_numericos
  )
}

# La busqueda de la funcion exportada, y algo mas que solo pide `perfilar()`:
# con `filas_rompen = TRUE`, el atributo interno `filas_rompen` lleva, por cada
# dependencia publicada que no es exacta, las filas de la tabla que la rompen
# -a lo sumo `max_filas`-, las posiciones de sus dos columnas y el alcance de
# esas filas. Es el patron de `detectar_formatos_fecha()`: el atributo no se
# publica, lo consume `.hallazgos_relacion_funcional()`, y la funcion exportada
# no lo pide, asi que no paga su costo ni cambia lo que devuelve.
.detectar_dependencias_interno <- function(datos, umbral = 0.995, muestra = 1e5,
                                           max_columnas = 100L,
                                           umbral_casi_constante = 0.95,
                                           umbral_casi_clave = 0.8,
                                           incluir_claves = FALSE,
                                           min_observaciones = 10L,
                                           max_ejemplos = 5L,
                                           max_comparaciones = 200000L,
                                           max_trabajo = 100000000,
                                           proteger_datos_personales = FALSE,
                                           columnas_personales = character(),
                                           sentinelas_numericos = NULL,
                                           filas_rompen = FALSE,
                                           max_filas = 1000L) {
  .validar_datos_tabla(datos)
  datos <- .tabla_base(datos)
  # La misma entrada que el perfil: un nivel `NA` de un factor es un faltante
  # -la dependencia lo contaba entre los pares presentes- y un `POSIXlt` es el
  # instante de un `POSIXct`. Ver `.normalizar_columnas_entrada()`.
  datos <- .normalizar_columnas_entrada(datos)
  .validar_sentinelas_numericos(sentinelas_numericos, permitir_nulo = TRUE)
  if (.es_ausencias_por_columna(sentinelas_numericos)) {
    sentinelas_numericos <- .resolver_ausencias_columnas(
      sentinelas_numericos, names(datos), "sentinelas_numericos"
    )
  }
  datos <- .enmascarar_sentinelas_relacion(
    datos, sentinelas_numericos
  )
  .validar_bandera_proteccion(proteger_datos_personales)
  columnas_personales <- .normalizar_columnas_personales(
    columnas_personales, names(datos)
  )
  proporciones <- list(umbral, umbral_casi_constante, umbral_casi_clave)
  if (!.son_numeros_escalares(proporciones)) {
    .detener("Los umbrales deben ser proporciones finitas en [0, 1].",
         call. = FALSE)
  }
  proporciones <- unlist(proporciones)
  if (anyNA(proporciones) || any(!is.finite(proporciones)) ||
      any(proporciones < 0 | proporciones > 1)) {
    .detener("Los umbrales deben ser proporciones finitas en [0, 1].",
         call. = FALSE)
  }
  limite <- .validar_muestra(muestra)
  # Uno por uno: unidos con `c()`, un `NULL` o un `list()` desaparecian y dos
  # valores pasaban como dos limites validos, para abortar despues en `if` o en
  # `head()`. Y el mensaje nombra cual.
  max_columnas <- .validar_entero_positivo(max_columnas, "max_columnas")
  min_observaciones <- .validar_entero_positivo(
    min_observaciones, "min_observaciones"
  )
  max_ejemplos <- .validar_entero_positivo(max_ejemplos, "max_ejemplos")
  if (!is.numeric(max_comparaciones) || length(max_comparaciones) != 1L ||
      is.na(max_comparaciones) || max_comparaciones <= 0 ||
      (!is.infinite(max_comparaciones) &&
       max_comparaciones != floor(max_comparaciones))) {
    .detener(
      "`max_comparaciones` debe ser un entero positivo o Inf.",
      call. = FALSE
  )
  }
  max_comparaciones <- if (is.infinite(max_comparaciones)) {
    Inf
  } else as.numeric(max_comparaciones)
  if (!is.numeric(max_trabajo) || length(max_trabajo) != 1L ||
      is.na(max_trabajo) || max_trabajo <= 0 ||
      (!is.infinite(max_trabajo) && max_trabajo != floor(max_trabajo))) {
    .detener(
      "`max_trabajo` debe ser un entero positivo o Inf.",
      call. = FALSE
  )
  }
  max_trabajo <- if (is.infinite(max_trabajo)) Inf else as.numeric(max_trabajo)
  if (!is.logical(incluir_claves) || length(incluir_claves) != 1L ||
      is.na(incluir_claves)) {
    .detener("`incluir_claves` debe ser un l\u00f3gico escalar sin NA.", call. = FALSE)
  }
  # `raw` entra por aca aunque sea un vector atomico: agrupar exige ordenar, y
  # `order()` no implementa ese tipo. Sin este filtro, una columna `raw` no
  # produce un diagnostico sino un error crudo de R -"tipo no implementado 'raw'
  # en 'orderVector1'"- que aborta el perfil entero. Un tipo que no se puede
  # agrupar se declara, no revienta.
  analizables <- which(!vapply(datos, function(x) {
    is.list(x) || .es_columna_compuesta(x) || is.raw(x)
  }, logical(1L)))
  seleccion <- utils::head(analizables, as.integer(max_columnas))
  # La desambiguacion es para nombres de trabajo, no para la salida: un sufijo
  # que no existe en `names(datos)` rompe la correspondencia del diagnostico.
  nombres <- names(datos)
  # Una muestra que no se alinea con datos periodicos: ver
  # `.muestrear_filas_dispersas()`.
  muestreo <- .muestrear_filas_dispersas(nrow(datos), muestra)
  # `as.data.frame()` antes de recortar: sobre un objeto `sf`, seleccionar
  # columnas vuelve a pegar la geometria que `seleccion` habia excluido, y
  # entonces `muestra_datos` queda con mas columnas que `seleccion`. Ademas de
  # traer al analisis una columna que no corresponde, desalinea los indices con
  # los que despues se buscan los nombres.
  muestra_datos <- .seleccionar_columnas(
    datos, seleccion, filas = muestreo$valores
  )
  normalizados <- lapply(muestra_datos, .valores_relacion)
  estadistica <- function(x) {
    presentes <- x[!is.na(x)]
    n <- length(presentes)
    if (!n) {
      return(list(
        n = 0L, proporcion_moda = NA_real_, tasa_distintos = NA_real_,
        es_clave = FALSE, n_distintos = 0L
      ))
    }
    unicos <- unique(presentes)
    frecuencias <- tabulate(match(presentes, unicos), nbins = length(unicos))
    list(
      n = n,
      proporcion_moda = max(frecuencias) / n,
      tasa_distintos = length(unicos) / n,
      es_clave = length(unicos) == n,
      n_distintos = length(unicos)
  )
  }
  estadisticas <- lapply(normalizados, estadistica)
  motivos <- vapply(estadisticas, function(x) {
    if (x$n < min_observaciones) return("soporte_insuficiente")
    if (x$proporcion_moda >= umbral_casi_constante) return("casi_constante")
    if (!incluir_claves &&
        (x$es_clave || x$tasa_distintos >= umbral_casi_clave)) {
      return("casi_clave")
    }
    ""
  }, character(1L))
  # Los motivos se deciden sobre la MUESTRA, y ni la tasa de distintos ni la
  # proporcion modal sobreviven al submuestreo. Sobre datos agrupados en
  # corridas consecutivas -`1,1,2,2,...`- una muestra de una fila por tramo
  # toma a lo sumo una por grupo y el determinante parece una clave; sobre
  # `a,b,a,b` una muestra a paso fijo tomaba solo `a` y la columna parecia
  # constante. El descarte se publicaba con el motivo de la
  # TABLA, y la tabla de dependencias vacia se leia como "no hay dependencias"
  # cuando la tabla completa si la tenia. Evaluar el par sobre esa muestra no
  # arreglaria nada -cada grupo tendria una sola fila y la dependencia saldria
  # exacta sin evidencia-, asi que el descarte se mantiene y se dice por que:
  # se verifica sobre la columna completa, una pasada O(n) por columna, y si la
  # tabla no cumple el criterio el motivo lo declara.
  if (isTRUE(muestreo$muestreado)) {
    for (i in which(motivos %in% c("casi_clave", "casi_constante"))) {
      completa <- estadistica(.valores_relacion(.subset2(datos, seleccion[[i]])))
      if (identical(motivos[[i]], "casi_constante") &&
          !isTRUE(completa$proporcion_moda >= umbral_casi_constante)) {
        motivos[[i]] <- "casi_constante_solo_en_muestra"
      } else if (identical(motivos[[i]], "casi_clave") &&
                 !isTRUE(completa$es_clave) &&
                 !isTRUE(completa$tasa_distintos >= umbral_casi_clave)) {
        motivos[[i]] <- "casi_clave_solo_en_muestra"
      }
    }
  }
  # Una columna cuyo nombre se repite no entra en ninguna dependencia, de ningun
  # lado: la fila decia `k -> k` dos veces y no habia forma de saber que el
  # primer `k` era una columna y el segundo otra. Se descarta con su motivo.
  repetidos_seleccion <- .nombres_repetidos(nombres)[seleccion]
  motivos[repetidos_seleccion] <- "nombre_repetido"
  determinantes <- which(!nzchar(motivos))
  dependientes_variables <- vapply(
    estadisticas, function(x) x$n_distintos > 1L, logical(1L)
  ) & !repetidos_seleccion
  comparaciones_posibles <- if (length(determinantes)) {
    sum(vapply(determinantes, function(i) {
      sum(dependientes_variables[seq_along(seleccion)] &
        seq_along(seleccion) != i)
    }, numeric(1L)))
  } else 0
  filas_trabajo <- muestreo$analizados
  trabajo_estimado <- as.numeric(comparaciones_posibles) * filas_trabajo
  max_comparaciones_trabajo <- if (is.infinite(max_trabajo) ||
      filas_trabajo == 0L) {
    Inf
  } else floor(max_trabajo / filas_trabajo)
  max_comparaciones_efectivo <- min(
    max_comparaciones, max_comparaciones_trabajo
  )
  filas <- list()
  pares_publicados <- list()
  indices_rompen <- list()
  k <- 0L
  comparaciones <- 0
  presupuesto_agotado <- FALSE

  if (length(seleccion) >= 2L && length(determinantes)) {
    codigos_tabla <- vector("list", length(seleccion))
    for (i in determinantes) {
      x <- muestra_datos[[i]]
      x_tabla <- NULL
      for (j in seq_along(seleccion)) {
        if (i == j || !dependientes_variables[[j]]) next
        if (is.finite(max_comparaciones_efectivo) &&
            comparaciones >= max_comparaciones_efectivo) {
          presupuesto_agotado <- TRUE
          sin_comparar <- list(
            determinantes = nombres[seleccion[determinantes[determinantes >= i]]],
            dependientes = nombres[seleccion[seq.int(j, length(seleccion))]]
          )
          break
        }
        comparaciones <- comparaciones + 1
        if (.poda_dependencia_cardinalidad(
            estadisticas[[i]], estadisticas[[j]], filas_trabajo, umbral
        )) next
        particion <- .particion_dependencia(
          x, muestra_datos[[j]], normalizados[[i]], normalizados[[j]]
        )
        if (.poda_dependencia_pares(particion, umbral)) next
        resumen <- .resumen_dependencia(
          x, muestra_datos[[j]], particion = particion
        )
        # `n - violaciones` es exactamente `conformes`: los dos son conteos
        # enteros y la resta no pierde nada.
        if (resumen$n < min_observaciones ||
            !.alcanza_umbral_dependencia(
              resumen$n - resumen$violaciones, resumen$n, umbral
            )) next
        # Un determinante que no acierta mas filas que la moda sola del
        # dependiente no aporta nada: con `estado = "ACTIVO"` en el 99,66 % de
        # las filas, CADA columna de la tabla -el departamento, el turno, el
        # lote- "determinaba" el estado con cumplimiento 0,9966, la misma
        # proporcion que la moda sin agrupar, y se publicaban cinco
        # dependencias cuya evidencia mostraba los dos estados en cada grupo.
        # Es la generalizacion del dependiente constante, que ya se omitia: el
        # umbral se alcanza sin mirar el determinante.
        if (resumen$n - resumen$violaciones <=
            .conformes_sin_determinante(particion)) next
        # Con un dependiente casi constante la ventaja sobre la moda puede venir
        # solo de valores del determinante que aparecen una vez: la unica fila
        # distinta cae en su propio grupo y "queda explicada" sin que ningun
        # grupo con mas de una fila la sostenga. Con un `monto` casi unico, tres
        # columnas "determinaban" a una columna con 298 `A` y 2 `B`. Solo se
        # aplica a un determinante con tasa de distintos alta -muchos grupos de
        # una fila-: una `ciudad` con 40 valores en 1000 filas, donde dos
        # aparecen una vez, es una relacion real con categorias raras.
        # Con una muestra se decide sobre la tabla (`.ventaja_en_la_tabla()`).
        if (isTRUE(estadisticas[[j]]$proporcion_moda >= umbral_casi_constante) &&
            isTRUE(estadisticas[[i]]$tasa_distintos >=
                     .MIN_TASA_DETERMINANTE_VACUO)) {
          gana <- if (isTRUE(muestreo$muestreado)) {
            if (is.null(x_tabla)) {
              x_tabla <- .valores_relacion(.subset2(datos, seleccion[[i]]))
            }
            if (is.null(codigos_tabla[[j]])) {
              y <- .valores_relacion(.subset2(datos, seleccion[[j]]))
              codigos_tabla[[j]] <- match(y, unique(y[!is.na(y)]))
            }
            .ventaja_en_la_tabla(x_tabla, codigos_tabla[[j]])
          } else .ventaja_en_grupos_repetidos(particion)
          if (!gana) next
        }
        k <- k + 1L
        pares_publicados[[k]] <- c(seleccion[[i]], seleccion[[j]])
        filas[[k]] <- data.frame(
          determinante = nombres[[seleccion[[i]]]],
          dependiente = nombres[[seleccion[[j]]]],
          cumplimiento = resumen$cumplimiento,
          n_evaluados = resumen$n,
          n_grupos = resumen$grupos,
          n_violaciones = resumen$violaciones,
          exacta = resumen$violaciones == 0L,
          evidencia = .evidencia_dependencia(resumen, max_ejemplos),
          stringsAsFactors = FALSE
        )
        # Las filas que rompen salen de la misma particion que cuenta
        # `n_violaciones`; con muestra, son filas de la muestra, que
        # `muestreo$valores` devuelve a su posicion en la tabla.
        if (filas_rompen) {
          indices_rompen[[k]] <- muestreo$valores[utils::head(
            .filas_rompen_dependencia(particion, resumen), max_filas
          )]
        }
      }
      if (presupuesto_agotado) break
    }
  }
  verificacion <- .verificar_dependencias_tabla_completa(
    filas, pares_publicados, datos, muestreo, umbral, min_observaciones,
    max_ejemplos, max_trabajo,
    indices_rompen = if (filas_rompen) indices_rompen, max_filas = max_filas
  )
  filas <- verificacion$filas
  resultado <- if (length(filas)) {
    do.call(rbind, filas)
  } else {
    .data_frame_simple(
      determinante = character(), dependiente = character(),
      cumplimiento = numeric(), n_evaluados = integer(),
      n_grupos = integer(), n_violaciones = integer(), exacta = logical(),
      evidencia = character(), stringsAsFactors = FALSE
  )
  }
  verificadas <- verificacion$verificadas
  # Lo que acompana a cada fila viaja con ella en el reordenamiento, como
  # `verificadas`.
  pares_publicados <- verificacion$pares
  indices_rompen <- verificacion$indices_rompen
  if (nrow(resultado)) {
    orden <- .orden_por_bytes(
      -resultado$cumplimiento, -resultado$n_evaluados,
      .nombres_para_operar(resultado$determinante),
      .nombres_para_operar(resultado$dependiente)
    )
    resultado <- resultado[orden, , drop = FALSE]
    verificadas <- verificadas[orden]
    pares_publicados <- pares_publicados[orden]
    if (filas_rompen) indices_rompen <- indices_rompen[orden]
    rownames(resultado) <- NULL
  }
  # La evidencia cita VALORES de la tabla -`"2.107.507-7" -> "Rosario ..." |
  # ...`- y esta funcion es exportada: sin esto publicaba la cedula y el nombre
  # de las columnas personales en `evidencia` y en `print()` mientras
  # `perfilar()`, sobre la misma tabla, decia `[evidencia protegida]`. Medido:
  # 536 apariciones, 72 cedulas, en una tabla de movimientos. Se cierra como en
  # `clasificar_variables()` y `detectar_discordancias()`, con la misma regla:
  # por columna, la evidencia de un par que nombra una columna personal sale
  # entera como en `perfilar()`; y el piso, para el documento escrito en otra
  # columna -una observacion que lo cita-. `perfilar()` llama con la proteccion apagada porque protege el
  # perfil entero despues, respetando la declaracion del usuario.
  if (proteger_datos_personales && nrow(resultado) &&
      any(nzchar(resultado$evidencia))) {
    personales <- .columnas_personales_rapidas(
      datos, declaradas = columnas_personales
    )
    if (length(personales)) {
      claves_personales <- .nombres_para_operar(personales)
      propias <- nzchar(resultado$evidencia) & (
        .nombres_para_operar(resultado$determinante) %in% claves_personales |
          .nombres_para_operar(resultado$dependiente) %in% claves_personales
      )
      resultado$evidencia[propias] <- "[evidencia protegida]"
      identificantes <- .valores_identificantes(
        .valores_publicables_protegidos(datos, personales),
        .fechas_que_identifican(datos, personales)
      )
      if (length(identificantes)) {
        resultado <- .proteger_textos_salida(
          resultado, identificantes, intocables = nombres
        )
      }
    }
  }
  class(resultado) <- c("dependencias_funcionales", "data.frame")
  attr(resultado, "filas_totales") <- nrow(datos)
  attr(resultado, "filas_analizadas") <- muestreo$analizados
  attr(resultado, "muestreado") <- muestreo$muestreado
  attr(resultado, "columnas_analizadas") <- nombres[seleccion]
  attr(resultado, "columnas_omitidas") <- nombres[setdiff(seq_along(datos), seleccion)]
  # Quedar fuera por el tope y quedar fuera porque el tipo no se puede agrupar
  # son dos hechos distintos, y el motivo que se informa tiene que decir cual
  # fue: subir `max_columnas` resuelve el primero y no hace nada con el segundo.
  attr(resultado, "columnas_no_analizables") <-
    nombres[setdiff(seq_along(datos), analizables)]
  attr(resultado, "columnas_descartadas") <- .data_frame_simple(
    columna = nombres[seleccion[nzchar(motivos)]],
    motivo = unname(motivos[nzchar(motivos)]),
    stringsAsFactors = FALSE
  )
  attr(resultado, "n_pares_posibles") <- as.numeric(comparaciones_posibles)
  attr(resultado, "n_pares_comparados") <- as.numeric(comparaciones)
  attr(resultado, "n_pares_sin_comparar") <- as.numeric(
    max(0, comparaciones_posibles - comparaciones)
   )
  attr(resultado, "max_comparaciones") <- max_comparaciones
   attr(resultado, "max_comparaciones_efectivo") <-
     max_comparaciones_efectivo
   attr(resultado, "trabajo_estimado") <- trabajo_estimado
   attr(resultado, "trabajo_comparado") <- as.numeric(comparaciones) * filas_trabajo
   attr(resultado, "trabajo_sin_comparar") <- as.numeric(
     max(0, trabajo_estimado - attr(resultado, "trabajo_comparado"))
   )
   attr(resultado, "unidad_trabajo") <- "fila-par"
   attr(resultado, "max_trabajo") <- max_trabajo
  attr(resultado, "presupuesto_agotado") <- presupuesto_agotado
  # Los pares se recorren en el orden de las columnas, asi que el presupuesto
  # deja afuera un final: el determinante donde se agoto, desde un dependiente,
  # y todos los que venian despues.
  if (presupuesto_agotado) attr(resultado, "sin_comparar") <- sin_comparar
  # Solo con muestra: sin ella no hay nada que verificar y el objeto queda como
  # siempre.
  if (isTRUE(muestreo$muestreado)) {
    attr(resultado, "verificadas_tabla_completa") <- verificadas
    attr(resultado, "n_descartadas_tabla_completa") <- verificacion$descartadas
  }
  attr(resultado, "truncado") <- length(seleccion) < length(analizables) ||
    presupuesto_agotado
  # El tope aplicado se conserva: sin el, quien ve columnas omitidas no puede
  # saber contra que se recortaron ni que valor pasar para evitarlo.
  attr(resultado, "max_columnas") <- as.integer(max_columnas)
  attr(resultado, "seleccion_posicional") <- !isTRUE(muestreo$muestreado)
  attr(resultado, "umbral") <- umbral
  # Las cifras de una dependencia que el presupuesto no dejo recalcular son de
  # la muestra, y sus filas tambien: el alcance lo dice.
  if (filas_rompen) {
    attr(resultado, "filas_rompen") <- lapply(
      seq_len(nrow(resultado)), function(i) {
        list(
          indices = as.integer(indices_rompen[[i]]),
          posiciones = as.integer(pares_publicados[[i]]),
          alcance = if (isTRUE(verificadas[[i]])) {
            "completo"
          } else "muestra_dependencias"
        )
      }
    )
  }
  resultado
}

# **Una dependencia que casi se cumple es un hallazgo con sus filas**, como sus
# hermanas `relacion_orden_columnas` y `relacion_aritmetica_columnas`. La ayuda
# de `detectar_dependencias()` prometia que una dependencia aproximada "senala
# directamente las filas minoritarias que pueden ser errores de carga", y
# ninguna salida las nombraba: `"MO" -> "Montevideo" | "Salto"` quedaba en
# `perfil$dependencias` sin hallazgo y sin filas. Uno por cada dependencia
# publicada que no es exacta y por sentido -`a -> b` y `b -> a` son dos
# afirmaciones y en general las rompen filas distintas-. La traza viene armada
# desde la busqueda, con las filas de la misma particion que cuenta
# `n_violaciones`, asi que su total es `n_afectados` por construccion.
.hallazgos_relacion_funcional <- function(dependencias, nombres_texto = NULL) {
  trazas <- attr(dependencias, "filas_rompen", exact = TRUE)
  if (!is.data.frame(dependencias) || !nrow(dependencias) ||
      length(trazas) != nrow(dependencias)) {
    return(list())
  }
  umbral <- attr(dependencias, "umbral", exact = TRUE)
  filas_analizadas <- attr(dependencias, "filas_analizadas", exact = TRUE)
  lapply(which(!dependencias$exacta), function(i) {
    traza <- trazas[[i]]
    determinante <- as.character(dependencias$determinante[[i]])
    dependiente <- as.character(dependencias$dependiente[[i]])
    textos <- if (length(nombres_texto) && length(traza$posiciones) == 2L) {
      nombres_texto[traza$posiciones]
    } else c(determinante, dependiente)
    n_evaluados <- dependencias$n_evaluados[[i]]
    n_violaciones <- dependencias$n_violaciones[[i]]
    de_muestra <- identical(traza$alcance, "muestra_dependencias")
    columna_hallazgo <- paste(determinante, dependiente, sep = ",")
    relacion <- paste0(textos[[1L]], " -> ", textos[[2L]])
    hallazgo <- .nuevo_hallazgo(
      columna_hallazgo, "relacion_funcional_columnas", "sospechoso",
      paste0(
        "La dependencia funcional ", relacion, " se rompe en una ",
        "minor\u00eda de las filas con las dos columnas presentes."
      ),
      paste0(
        .formatear_decimal_publicado(dependencias$cumplimiento[[i]], 4L),
        " de cumplimiento; ", n_violaciones, " de ", n_evaluados,
        if (n_violaciones == 1L) " fila no tiene" else " filas no tienen",
        " el valor de ", textos[[2L]], " m\u00e1s frecuente para su valor de ",
        textos[[1L]], " (", dependencias$n_grupos[[i]],
        if (dependencias$n_grupos[[i]] == 1L) " grupo" else " grupos",
        "; umbral: ", .formatear_numero_publicado(umbral), "). ",
        if (de_muestra) {
          paste0(
            "Cifras y filas de la muestra de ", filas_analizadas,
            " filas: el presupuesto de trabajo no alcanz\u00f3 para ",
            "recalcularlas sobre la tabla. "
          )
        },
        "Contradicciones: ", dependencias$evidencia[[i]]
      ),
      paste0(
        "Revisar esas filas en el origen: si ", relacion, " es una regla ",
        "del negocio, son posibles errores de carga y la regla se puede ",
        "formalizar con ReglaIntegridadIntraEntidad(", textos[[1L]], ",",
        textos[[2L]], "); si no lo es, no hay nada que corregir."
      ),
      n_evaluados, n_violaciones, "fila"
    )
    hallazgo$trazabilidad[[1L]] <- .trazabilidad_vacia(
      estado = "disponible", indices = traza$indices, total = n_violaciones,
      alcance = traza$alcance, limite = Inf
    )
    hallazgo$trazabilidad[[1L]]$columnas <- c(determinante, dependiente)
    hallazgo
  })
}

# **Lo que la muestra publica se verifica sobre la tabla.** Los descartes por
# casi-clave y casi-constante ya se verificaban sobre la columna completa; el
# cumplimiento de lo que se publicaba, no. Una muestra por huella tambien puede
# ver una relacion exacta que la tabla contradice: sus prioridades dependen de
# los valores y del numero de aparicion, no de que una rareza periodica caiga en
# una rejilla de posiciones. Cada par publicado se recalcula sobre las filas
# completas y sale con esas cifras, o no sale si ya no alcanza el criterio. El
# costo es una pasada por par publicado, y se acota con el mismo `max_trabajo`
# de la busqueda, en filas-par: lo que no entra conserva las cifras de la
# muestra y lo dice `verificadas_tabla_completa`.
.verificar_dependencias_tabla_completa <- function(filas, pares, datos, muestreo,
                                                   umbral, min_observaciones,
                                                   max_ejemplos, max_trabajo,
                                                   indices_rompen = NULL,
                                                   max_filas = 1000L) {
  verificadas <- rep(!isTRUE(muestreo$muestreado), length(filas))
  if (!isTRUE(muestreo$muestreado) || !length(filas)) {
    return(list(
      filas = filas, verificadas = verificadas, descartadas = 0L,
      pares = pares, indices_rompen = indices_rompen
    ))
  }
  n_filas <- as.numeric(nrow(datos))
  cupo <- if (is.infinite(max_trabajo) || !n_filas) Inf else
    floor(max_trabajo / n_filas)
  # Las de mayor cumplimiento primero: son las que la muestra pudo haber hecho
  # exactas sin serlo, y las que un lector toma por reglas.
  orden <- .orden_por_bytes(
    -vapply(filas, function(f) f$cumplimiento[[1L]], numeric(1L)),
    seq_along(filas)
  )
  conservar <- rep(TRUE, length(filas))
  # Las claves de una columna se escriben una vez y se sueltan despues del ultimo
  # par que la usa.
  orden <- orden[seq_len(min(length(orden), cupo))]
  por_usar <- unlist(pares[orden])
  claves <- list()
  for (f in orden) {
    par <- pares[[f]]
    for (columna in as.character(par)) {
      if (is.null(claves[[columna]])) {
        claves[[columna]] <- .valores_relacion(.subset2(datos, as.integer(columna)))
      }
    }
    x <- .subset2(datos, par[[1L]])
    y <- .subset2(datos, par[[2L]])
    particion <- .particion_dependencia(
      x, y, claves[[as.character(par[[1L]])]], claves[[as.character(par[[2L]])]]
    )
    por_usar <- por_usar[-(1:2)]
    claves <- claves[names(claves) %in% as.character(por_usar)]
    resumen <- .resumen_dependencia(x, y, particion = particion)
    verificadas[[f]] <- TRUE
    conformes <- resumen$n - resumen$violaciones
    if (resumen$n < min_observaciones ||
        !.alcanza_umbral_dependencia(conformes, resumen$n, umbral) ||
        conformes <= .conformes_sin_determinante(particion)) {
      conservar[[f]] <- FALSE
      next
    }
    filas[[f]]$cumplimiento <- resumen$cumplimiento
    filas[[f]]$n_evaluados <- resumen$n
    filas[[f]]$n_grupos <- resumen$grupos
    filas[[f]]$n_violaciones <- resumen$violaciones
    filas[[f]]$exacta <- resumen$violaciones == 0L
    filas[[f]]$evidencia <- .evidencia_dependencia(resumen, max_ejemplos)
    # Recalculada sobre la tabla, sus filas tambien son de la tabla, de la
    # misma particion que sus cifras.
    if (!is.null(indices_rompen)) {
      indices_rompen[[f]] <- utils::head(
        .filas_rompen_dependencia(particion, resumen), max_filas
      )
    }
  }
  list(
    filas = filas[conservar], verificadas = verificadas[conservar],
    descartadas = sum(!conservar), pares = pares[conservar],
    indices_rompen = if (!is.null(indices_rompen)) indices_rompen[conservar]
  )
}

# Por indice y no por nombre: `datos[[nombre]]` traduce el nombre, y uno marcado
# `bytes` -un encabezado `latin1` declarado asi- hacia abortar `analizar()` y
# `planificar_limpieza()`, con y sin proteccion ("no se permite traduccion de
# cadenas con \"bytes\""), mientras `perfilar()` corria. Medido.
.mapa_dependencia <- function(datos, determinante, dependiente,
                              soporte_minimo = 2L) {
  indices <- .indice_nombre(c(determinante, dependiente), names(datos))
  x <- if (!is.na(indices[[1L]])) datos[[indices[[1L]]]]
  y <- if (!is.na(indices[[2L]])) datos[[indices[[2L]]]]
  validos <- !is.na(x) & !is.na(y)
  pares <- data.frame(
    determinante = x[validos], dependiente = y[validos],
    stringsAsFactors = FALSE
  )
  if (!nrow(pares)) return(pares)
  codigos <- .codigos_filas(pares["determinante"])
  grupos <- split(seq_len(nrow(pares)), codigos)
  filas <- lapply(grupos, function(indices) {
    valores <- unique(.valores_relacion(pares$dependiente[indices]))
    if (length(valores) != 1L || length(indices) < soporte_minimo) return(NULL)
    pares[indices[[1L]], , drop = FALSE]
  })
  filas <- Filter(Negate(is.null), filas)
  if (length(filas)) do.call(rbind, filas) else pares[0, , drop = FALSE]
}

# Los pares de una busqueda que no se compararon, en el orden determinante,
# dependiente: del primer determinante que el presupuesto corto, los
# dependientes que faltaban; de los siguientes, todos (`NA`). Y los publicados
# con las cifras de la muestra.
.pares_sin_comparar_dependencias <- function(sin_comparar, determinante,
                                             dependiente) {
  primero <- utils::head(sin_comparar$determinantes, 1L)
  siguientes <- sin_comparar$determinantes[-1L]
  faltaban <- if (length(primero)) sin_comparar$dependientes
  list(
    primera = as.character(c(rep(primero, length(faltaban)), siguientes, determinante)),
    segunda = as.character(c(faltaban, rep(NA_character_, length(siguientes)), dependiente))
  )
}

# El recorte por cantidad de columnas quedaba solo en los atributos del objeto
# de dependencias, mientras el recorte hermano de la busqueda aritmetica si
# declaraba el suyo en `cobertura_diagnosticos`. Es el mismo hecho y el usuario
# lo busca en el mismo lugar.
.cobertura_dependencias <- function(dependencias) {
  no_analizables <- attr(
    dependencias, "columnas_no_analizables", exact = TRUE
  )
  truncado_columnas <- length(setdiff(
    attr(dependencias, "columnas_omitidas", exact = TRUE), no_analizables
  )) > 0L
  presupuesto_agotado <- isTRUE(attr(
    dependencias, "presupuesto_agotado", exact = TRUE
  ))
  descartadas <- attr(dependencias, "columnas_descartadas", exact = TRUE)
  por_muestra <- if (is.data.frame(descartadas) && nrow(descartadas)) {
    descartadas[grepl("_solo_en_muestra$", descartadas$motivo), , drop = FALSE]
  } else {
    data.frame(columna = character(), motivo = character())
  }
  repetidas <- if (is.data.frame(descartadas) && nrow(descartadas)) {
    columnas_repetidas <- descartadas$columna[descartadas$motivo == "nombre_repetido"]
    columnas_repetidas[!duplicated(.nombres_para_operar(columnas_repetidas))]
  } else character()
  verificadas <- attr(dependencias, "verificadas_tabla_completa", exact = TRUE)
  sin_verificar <- if (length(verificadas)) sum(!verificadas) else 0L
  if (!truncado_columnas && !presupuesto_agotado &&
      !length(no_analizables) && !nrow(por_muestra) && !length(repetidas) &&
      !sin_verificar) {
    return(NULL)
  }
  omitidas <- attr(dependencias, "columnas_omitidas", exact = TRUE)
  analizadas <- attr(dependencias, "columnas_analizadas", exact = TRUE)
  tope <- attr(dependencias, "max_columnas", exact = TRUE)
  diagnostico_columna <- if (length(omitidas)) {
    paste(omitidas, collapse = ",")
  } else if (nrow(por_muestra) && !truncado_columnas &&
             !length(no_analizables)) {
    paste(por_muestra$columna, collapse = ",")
  } else if (length(repetidas) && !truncado_columnas &&
             !length(no_analizables)) {
    paste(repetidas, collapse = ",")
  } else {
    paste(analizadas, collapse = ",")
  }
  motivos <- character()
  soluciones <- character()
  if (length(no_analizables)) {
    motivos <- c(motivos, paste0(
      "No se buscaron dependencias en ", length(no_analizables),
      if (length(no_analizables) == 1L) " columna cuyo tipo no se puede agrupar -lista, matriz o vector " else
        " columnas cuyo tipo no se puede agrupar -listas, matrices y vectores ",
      "de bytes-: ", paste(no_analizables, collapse = ", "), "."
    ))
    soluciones <- c(soluciones, paste0(
      "Convertir la columna a un tipo comparable si tiene que intervenir en ",
      "el diagn\u00f3stico; el tope de columnas no cambia esto."
    ))
  }
  if (length(repetidas)) {
    motivos <- c(motivos, paste0(
      "No se buscaron dependencias en las columnas cuyo nombre se repite: ",
      paste(repetidas, collapse = ", "), ". Una dependencia se publica por ",
      "nombre, y ese nombre no dice cu\u00e1l de las columnas es."
    ))
    soluciones <- c(soluciones, paste0(
      "Renombrarlas -por ejemplo con `names(datos) <- make.unique(names(datos))`- ",
      "y volver a perfilar."
    ))
  }
  if (truncado_columnas) {
    motivos <- c(motivos, paste0(
      "La b\u00fasqueda de dependencias se limit\u00f3 a las primeras ",
      if (is.null(tope)) length(analizadas) else tope,
      if (length(analizadas) == 1L) " columna analizable por posici\u00f3n: analiz\u00f3 " else
        " columnas analizables por posici\u00f3n: analiz\u00f3 ", length(analizadas),
      if (length(omitidas) == 1L) " y dej\u00f3 1 fuera del diagn\u00f3stico." else
        paste0(" y dej\u00f3 ", length(omitidas), " fuera del diagn\u00f3stico.")
    ))
    soluciones <- c(soluciones, paste0(
      "Aumentar `max_columnas_dependencias` o perfilar por bloques si las ",
      "columnas omitidas deben intervenir. La selecci\u00f3n es por posici\u00f3n, ",
      "as\u00ed que reordenar las columnas cambia cu\u00e1les entran."
    ))
  }
  if (nrow(por_muestra)) {
    motivos <- c(motivos, paste0(
      "La muestra de ", attr(dependencias, "filas_analizadas", exact = TRUE),
      if (attr(dependencias, "filas_analizadas", exact = TRUE) == 1L) " fila hizo parecer clave o constante a columnas que en la tabla " else
        " filas hicieron parecer clave o constante a columnas que en la tabla ",
      "completa no lo son, y se descartaron: ",
      paste0(por_muestra$columna, " (", por_muestra$motivo, ")", collapse = ", "),
      ". Sus dependencias no se evaluaron: que no aparezcan no significa que no ",
      "las haya."
    ))
    soluciones <- c(soluciones, paste0(
      "Perfilar con `muestra = Inf` -o llamar a `detectar_dependencias()` con ",
      "`muestra = Inf`- si la tabla lo permite. Pasa cuando los datos vienen ",
      "agrupados en filas consecutivas y la muestra, que toma una fila de cada ",
      "tramo de la tabla, toma una sola de cada grupo."
    ))
  }
  if (sin_verificar) {
    motivos <- c(motivos, paste0(
      sin_verificar,
      if (sin_verificar == 1L) " dependencia publicada conserva" else
        " dependencias publicadas conservan",
      " el cumplimiento de la muestra de ",
      attr(dependencias, "filas_analizadas", exact = TRUE), " filas: el ",
      "presupuesto de trabajo no alcanz\u00f3 para recalcularlas sobre las ",
      attr(dependencias, "filas_totales", exact = TRUE), " filas de la tabla. ",
      "`attr(dependencias, \"verificadas_tabla_completa\")` dice cu\u00e1les."
    ))
    soluciones <- c(soluciones, paste0(
      "Aumentar `max_trabajo_dependencias` -o `max_trabajo` en ",
      "`detectar_dependencias()`- para recalcularlas todas."
    ))
  }
  if (presupuesto_agotado) {
    motivos <- c(motivos, paste0(
      "El presupuesto de trabajo se agot\u00f3: se compararon ",
      attr(dependencias, "n_pares_comparados", exact = TRUE), " de ",
      attr(dependencias, "n_pares_posibles", exact = TRUE),
      if (attr(dependencias, "n_pares_posibles", exact = TRUE) == 1L) " par determinante-dependiente y " else
        " pares determinante-dependiente y ",
      attr(dependencias, "trabajo_comparado", exact = TRUE), " de ",
      attr(dependencias, "trabajo_estimado", exact = TRUE),
      if (attr(dependencias, "trabajo_estimado", exact = TRUE) == 1L) " unidad fila-par; quedaron " else
        " unidades fila-par; quedaron ",
      attr(dependencias, "n_pares_sin_comparar", exact = TRUE),
      if (attr(dependencias, "n_pares_sin_comparar", exact = TRUE) == 1L) " par y " else " pares y ",
      attr(dependencias, "trabajo_sin_comparar", exact = TRUE),
      if (attr(dependencias, "trabajo_sin_comparar", exact = TRUE) == 1L) " unidad sin comparar." else " unidades sin comparar."
    ))
    soluciones <- c(soluciones, paste0(
      "Aumentar `max_trabajo` o `max_comparaciones`, o reducir `muestra`, si se ",
      "necesita cubrir m\u00e1s pares. El costo aproximado es O(columnas^2 x filas)."
    ))
  }
  # Los topes que cortaron, como la dependencia (la comparacion de perfiles no
  # afirma lo que no se recorrio entero), y las columnas que dejaron afuera:
  # * las que no entraron por `max_columnas_dependencias`;
  # * los determinantes que el presupuesto de pares no termino de comparar: el
  #   menor de `max_comparaciones_dependencias` y `max_trabajo_dependencias`
  #   sobre las filas;
  # * las de una dependencia que `max_trabajo_dependencias` no dejo recalcular
  #   sobre la tabla, cuyas cifras son las de la muestra.
  # Las causas de los datos -tipos que no se agrupan, nombres repetidos- no
  # nombran ninguno, y la muestra tiene su propia regla.
  sin_comparar <- if (presupuesto_agotado) {
    attr(dependencias, "sin_comparar", exact = TRUE)
  }
  sin_recalcular <- if (sin_verificar) which(!verificadas) else integer()
  topes <- unique(c(
    if (truncado_columnas) "max_columnas_dependencias",
    if (presupuesto_agotado) {
      if (isTRUE(attr(dependencias, "max_comparaciones_efectivo", exact = TRUE) ==
                   attr(dependencias, "max_comparaciones", exact = TRUE))) {
        "max_comparaciones_dependencias"
      } else "max_trabajo_dependencias"
    },
    if (length(sin_recalcular)) "max_trabajo_dependencias"
  ))
  # Sin saber que quedo sin comparar -un objeto de otra version-, cualquiera
  # de las analizadas.
  afuera <- unique(c(
    if (truncado_columnas) setdiff(omitidas, no_analizables),
    if (presupuesto_agotado) {
      if (is.null(sin_comparar)) analizadas else sin_comparar$determinantes
    },
    dependencias$determinante[sin_recalcular],
    dependencias$dependiente[sin_recalcular]
  ))
  corte <- if (length(topes) && !(presupuesto_agotado && is.null(sin_comparar))) {
    .corte_cobertura(
      # Las que no entraron, en cualquier lugar de la relacion; y del
      # presupuesto, los pares que no se compararon o no se recalcularon: una
      # relacion `a -> b` comparada no depende de que `b -> a` no lo este.
      decide = list(.alcance_corte(
        "relacion_funcional_columnas",
        columnas = if (truncado_columnas) {
          setdiff(omitidas, no_analizables)
        } else character(),
        pares = .pares_sin_comparar_dependencias(
          if (presupuesto_agotado) sin_comparar,
          dependencias$determinante[sin_recalcular],
          dependencias$dependiente[sin_recalcular]
        )
      )),
      otras = unique(c(
        no_analizables, repetidas,
        if (nrow(por_muestra)) por_muestra$columna
      ))
    )
  }
  .nuevo_diagnostico_no_evaluado(
    "dependencias_funcionales",
    diagnostico_columna,
    paste(motivos, collapse = " "),
    paste(soluciones, collapse = " "),
    dependencia = if (length(topes)) paste(topes, collapse = ", ") else NA_character_,
    columnas = unique(c(
      omitidas, no_analizables, repetidas,
      if (nrow(por_muestra)) por_muestra$columna else character(), afuera
    )),
    corte = corte
  )
}
