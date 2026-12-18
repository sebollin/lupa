.cadenas_na_naniar_1_1_0 <- c(
  "missing", "NA", "N A", "N/A", "#N/A", "NA ", " NA", "N /A",
  "N / A", " N / A", "N / A ", "na", "n a", "n/a", "na ", " na",
  "n /a", "n / a", " a / a", "n / a ", "NULL", "null", "", "?",
  "*", "."
)
# [naniar](https://github.com/njtierney/naniar) publica los tres últimos valores
# escapados para expresiones regulares.
# Aquí se adaptan a literales porque la detección usa igualdad con %in%.

# La familia "no disponible" faltaba entera: la lista tenia `s/d`, `s/i` y `n/c`
# con sus formas, y `n/d` -de las abreviaturas mas comunes del espanol- no
# estaba en ninguna.
.cadenas_na_locales <- c(
  "n.a", "n.a.", "nan", "none", "nil", "not available",
  "s/d", "s.d", "s.d.", "s.i", "s.i.", "s/i",
  "n/d", "n.d", "n.d.", "no disponible",
  "sin dato", "sin datos", "sin informaci\u00f3n", "sin informacion",
  "no corresponde", "n/c", "-", ".", "..", "...", "[]"
)

# Las formas de DOS LETRAS SIN SEPARADOR son ambiguas y su veredicto depende de
# la COLUMNA, no del valor. Medido en el banco de datos reales: en una columna
# de codigos de estado de EE.UU. -51 valores distintos- `perfilar()` publicaba
# `faltantes_disfrazados` con severidad **error** y evidencia "NC (59); SD (7)",
# acusando a Carolina del Norte y Dakota del Sur. Pero en una columna de dos
# valores, `c("SI", "SD")`, ese mismo `SD` es "sin dato" y retirarlo del
# vocabulario es correcto: hay un test que lo exige desde antes.
#
# Lo que separa los dos casos es el TAMANO DEL VOCABULARIO: un sistema de
# codigos tiene muchos valores distintos; una columna con un centinela tiene
# pocos. Se reusa el mismo piso que el paquete ya usa para decidir si una
# cardinalidad es alta.
.cadenas_na_ambiguas <- c("sd", "nc", "nd")

.cadenas_na_locales_ambiguas_aplican <- function(normalizados) {
  distintos <- length(unique(normalizados[!is.na(normalizados)]))
  isTRUE(distintos < .min_distintos_alta_cardinalidad)
}

.numeros_na_locales <- c(-9, -99, -999, -9999, 999)

#' Sentinelas numéricos publicados por [naniar](https://github.com/njtierney/naniar)
#'
#' Vector para solicitar explícitamente la lista numérica completa publicada
#' por [naniar](https://github.com/njtierney/naniar). Sus autores incluyen a
#' [Nicholas Tierney](https://github.com/njtierney), [Di Cook](https://github.com/dicook),
#' [Miles McBain](https://github.com/milesmcbain) y [Colin Fay](https://github.com/ColinFay).
#' Incluye `66`, `77`,
#' `88` y `9999`, que pueden ser edades,
#' códigos o años legítimos y por eso no se aplican de forma predeterminada.
#' Se usa como `perfilar(datos, sentinelas_numericos = sentinelas_naniar)`.
#' Tanto este vector como las cadenas de ausencia incorporadas en el paquete
#' están congelados con referencia a [naniar](https://github.com/njtierney/naniar)
#' 1.1.0; no cambian según la versión instalada.
#'
#' @format Vector numérico de ocho elementos.
#' @source `naniar::common_na_numbers`, versión 1.1.0. Véase el
#' [repositorio de naniar](https://github.com/njtierney/naniar).
#' @docType data
#' @export
#' @seealso [perfilar()], [planificar_limpieza()]
#'
#' @examples
#' sentinelas_naniar
#' datos <- data.frame(codigo = c(1, 66, 9999))
#' perfil <- perfilar(
#'   datos, sentinelas_numericos = sentinelas_naniar,
#'   analizar_dependencias = FALSE
#' )
#' perfil$columnas[, c("columna", "n_faltantes_disfrazados")]
sentinelas_naniar <- c(-9, -99, -999, -9999, 9999, 66, 77, 88)

.cadenas_na <- function() {
  valores <- c(
    .cadenas_na_naniar_1_1_0, .cadenas_na_locales, .cadenas_na_ambiguas
  )
  unique(.minusculas_para_comparar(valores))
}

.normalizar_sentinelas_numericos <- function(valores) {
  .rechazar_ausencias_sin_resolver(valores, "sentinelas_numericos")
  if (is.null(valores) || !length(valores)) return(numeric())
  # Un centinela declarado como `integer64` conserva sus cifras exactas en el
  # atributo `exactos`, paralelo al vector: el doble redondea por encima de 2^53
  # (`99999999999999999` es `1e17`) y la comparacion con una columna
  # `integer64` confirma con ese texto (`.centinela_ausencia()`). Un vector ya
  # normalizado trae el atributo y lo conserva.
  exactos <- if (inherits(valores, "integer64") && .bit64_disponible()) {
    bit64::as.character.integer64(valores)
  } else attr(valores, "exactos", exact = TRUE)
  numericos <- suppressWarnings(as.numeric(valores))
  presentes <- !is.na(numericos)
  if (length(exactos) != length(numericos) || all(is.na(exactos))) {
    return(.sort_por_bytes(unique(numericos[presentes])))
  }
  # Dos centinelas exactos distintos que redondean al mismo doble
  # (`99999999999999998` y `99999999999999999` son los dos `1e17`) siguen
  # siendo dos: la identidad de cada uno es su texto exacto, no su doble.
  numericos <- numericos[presentes]
  exactos <- as.character(exactos[presentes])
  identidad <- ifelse(is.na(exactos), .texto_identidad(numericos), exactos)
  unicos <- !duplicated(identidad)
  numericos <- numericos[unicos]
  exactos <- exactos[unicos]
  orden <- .orden_por_bytes(numericos, exactos)
  salida <- numericos[orden]
  attr(salida, "exactos") <- exactos[orden]
  salida
}

# Los centinelas que se pueden comparar como doble: los declarados como doble y
# los `integer64` que un doble escribe exacto. Un `integer64` que el doble
# redondea no es ningun doble, y comparado asi sacaba de las cifras un valor que
# no se declaro (`9007199254740992` por el centinela `9007199254740993`).
.sentinelas_comparables_como_doble <- function(sentinelas) {
  if (!length(sentinelas)) return(numeric())
  exactitud <- .exactos_sentinelas(sentinelas)
  as.numeric(sentinelas)[exactitud$representable]
}

# Las marcas del catalogo hechas de un solo signo repetido (`*`, `-`, `.`) que en
# la columna son un escalon de una escala. En una puntuacion de `*` a `*****`, la
# `*` es la nota mas baja, y contarla como faltante hacia que el plan por omision
# la borrara. Es la misma guarda que la de `sd` y `nc`: el veredicto depende de la
# columna, no del valor.
#
# Una escala es una columna hecha de ese signo: dos largos o mas (`*` y `**`
# alcanzan) y ningun otro valor presente, salvo marcas de ausencia cuando la
# escala trae un escalon que no es marca. Junto a texto, codigos o anotaciones,
# `**` y `***` son notas o separadores y la `*` sigue siendo una ausencia; y en
# `.`, `..` y `s/d`, todas marcas, no hay escala que mirar.
.marcas_de_una_familia <- function(normalizados, cadenas, declaradas = character()) {
  patron <- "^([^[:alnum:][:space:]])\\1*$"
  de_un_signo <- cadenas[grepl(patron, cadenas, perl = TRUE)]
  if (!length(de_un_signo) || !length(normalizados)) return(character())
  valores <- unique(normalizados[!is.na(normalizados) & nzchar(normalizados)])
  if (!any(de_un_signo %in% valores)) return(character())
  repetidos <- valores[grepl(patron, valores, perl = TRUE)]
  signo_de <- substr(repetidos, 1L, 1L)
  marcas <- c(cadenas, declaradas)
  signos <- unique(signo_de)
  escalas <- signos[vapply(signos, function(signo) {
    familia <- repetidos[signo_de == signo]
    resto <- setdiff(valores, familia)
    length(familia) >= 2L && (!length(resto) ||
      (all(resto %in% marcas) && !all(familia %in% marcas)))
  }, logical(1L))]
  de_un_signo[substr(de_un_signo, 1L, 1L) %in% escalas]
}

# Las cifras exactas de cada centinela normalizado (`NA` donde se declaro como
# doble) y si cada una es un doble exacto: un centinela `integer64` se compara
# en `integer64`, y con un doble solo si el doble lo escribe exacto
# (`9007199254740993` no es ningun doble; `9007199254740992` si).
.exactos_sentinelas <- function(sentinelas) {
  exactos <- attr(sentinelas, "exactos", exact = TRUE)
  if (length(exactos) != length(sentinelas)) {
    exactos <- rep(NA_character_, length(sentinelas))
  }
  representable <- is.na(exactos)
  if (any(!representable) && .bit64_disponible()) {
    cuales <- which(!representable)
    ida <- suppressWarnings(bit64::as.character.integer64(
      bit64::as.integer64(as.numeric(sentinelas[cuales]))
    ))
    representable[cuales] <- !is.na(ida) & ida == exactos[cuales]
  }
  list(exactos = as.character(exactos), representable = representable)
}

# El vocabulario de ausencia que vale para UNA columna, ya normalizada. Una sola
# regla para el detector y para el plan: el plan leia los marcadores de los datos
# contra el catalogo COMPLETO, sin la guarda de `sd`, `nc` y `nd` en columnas de
# diez o mas valores distintos. Sobre doce codigos de dos letras con `sd` y `nd`
# mas un `S/D`, el perfil detectaba solo `S/D`, y el plan publicaba
# `valores = c("sd", "nd", "s/d")`, decia que "sd, nd" podian ser legitimos -no
# se habian detectado- y por eso dejaba sin recomendar la conversion que el
# hallazgo si sostenia. Medido.
#
# Lo declarado atraviesa la guarda del vocabulario, igual que un centinela
# numerico declarado atraviesa la de la secuencia densa: el paquete no tiene con
# que contradecir a quien conoce el dato.
.cadenas_ausencia_columna <- function(normalizados, cadenas_ausencia = NULL) {
  .rechazar_ausencias_sin_resolver(cadenas_ausencia, "cadenas_ausencia")
  cadenas <- .cadenas_na()
  if (!.cadenas_na_locales_ambiguas_aplican(normalizados)) {
    cadenas <- setdiff(cadenas, .cadenas_na_ambiguas)
  }
  declaradas <- if (length(cadenas_ausencia)) {
    .minusculas_para_comparar(cadenas_ausencia)
  } else character()
  cadenas <- setdiff(cadenas, .marcas_de_una_familia(normalizados, cadenas, declaradas))
  unique(c(cadenas, declaradas))
}

# El numero de cada texto para compararlo con los centinelas: con la convencion
# decimal de la columna, si el perfil publico una. La usan el detector y la
# accion `convertir_sentinelas_numericos`, que tienen que marcar las mismas
# celdas.
.leer_numeros_texto_centinela <- function(texto, convencion = NULL) {
  if (length(convencion) == 1L && !is.na(convencion) &&
      nzchar(as.character(convencion))) {
    return(.leer_numeros_texto(texto, as.character(convencion)))
  }
  suppressWarnings(as.numeric(texto))
}

.numeros_na <- function(valores = .numeros_na_locales) {
  .normalizar_sentinelas_numericos(valores)
}

# `convencion` es la convencion decimal que el perfil publica para la columna en
# `numero_texto_convencion`. Con ella, un centinela escrito en texto se lee como
# lee el resto del perfil -`.leer_numeros_texto()`-: `"-999,00"` en una columna
# `decimal_coma` es -999, como su `minimo`. Con `as.numeric()` era `NA`, y la
# columna publicaba `minimo = -999` con cero disfrazados y sin `NoNulo`, al
# lado de la misma cifra escrita `"-999.00"`, que si contaba.
# Sin convencion -o vacia: la columna no se lee como numero- la lectura es la
# de siempre.
# Las formas de fecha escritas solo con ceros o solo con nueves -`00-00-00`,
# `9999-99-99`, `0000-00-00`, `00000000`- no son fechas mal escritas: son
# marcas de "sin dato". Se reconocen por la forma y por los digitos, no por el
# tipo, y se exigen repetidas: una aparicion sola puede ser un error de carga y
# sigue siendo una fecha imposible. La misma regla la usan el detector de
# faltantes disfrazados y el diagnostico de fechas imposibles.
# El borde que se quita es el del paquete (`.recortar_borde_texto()`), el de los
# marcadores: una fecha centinela con un espacio duro al borde es la misma marca.
.centinelas_fecha_texto <- function(
    valores, minimo = .MIN_REPETICIONES_CENTINELA_FECHA, pesos = NULL) {
  valores <- as.character(valores)
  n <- length(valores)
  if (!n) return(rep(FALSE, n))
  # Una fecha centinela solo tiene ceros y nueves: si aparece cualquier digito
  # del 1 al 8 no puede serlo. La guarda es una sola pasada barata y evita la
  # expresion completa sobre una columna de fechas normales, donde el dia
  # puede empezar con cero. Va antes del recorte, que no cambia los digitos:
  # recortar con la definicion del paquete cuesta mas que `trimws()`, y sobre
  # cien mil valores distintos sin ninguna fecha centinela se recortaba todo.
  inicio <- !is.na(valores) & !grepl("[1-8]", valores, useBytes = TRUE)
  if (!any(inicio)) return(rep(FALSE, n))
  valores[inicio] <- .recortar_borde_texto(valores[inicio])
  forma <- rep(FALSE, n)
  forma[inicio] <- grepl(
    paste0(
      "^(?:[0-9]{8}|[0-9]{1,4}[-/.][0-9]{1,2}[-/.][0-9]{1,4}",
      "(?:[ T][0-9]{2}:[0-9]{2}(?::[0-9]{2}(?:\\.[0-9]+)?)?",
      "(?:Z|[+-][0-9]{2}:[0-9]{2})?)?)$"
    ),
    valores[inicio], perl = TRUE, useBytes = TRUE
  )
  if (!any(forma)) return(rep(FALSE, n))
  # Solo sobre las que tienen la forma: el resto no se recorto y puede traer
  # bytes que la expresion no lee.
  digitos <- rep(NA_character_, n)
  digitos[forma] <- gsub("[^0-9]", "", valores[forma], useBytes = TRUE)
  candidato <- forma & !is.na(digitos) &
    (grepl("^0+$", digitos) | grepl("^9+$", digitos))
  if (!any(candidato)) return(rep(FALSE, n))
  unicos <- unique(valores[candidato])
  indices <- match(valores[candidato], unicos)
  if (is.null(pesos)) {
    cuentas <- tabulate(indices, nbins = length(unicos))
  } else {
    pesos <- rep(pesos, length.out = n)[candidato]
    cuentas <- numeric(length(unicos))
    for (i in seq_along(indices)) {
      cuentas[indices[[i]]] <- cuentas[indices[[i]]] + pesos[[i]]
    }
  }
  repetidos <- unicos[cuentas >= minimo]
  candidato & valores %in% repetidos
}

# A que centinela de la lista corresponde cada celda numerica, o `NA`. La regla
# es una sola y la usan el perfil y la accion que reemplaza los centinelas, para
# que `aplicar()` cambie lo que el plan conto. `unclass()` de un `integer64` es
# un `double` cuyos bits son el entero, y `as.numeric()` lo redondea por encima
# de 2^53, donde `9007199254740993` pasaba por el centinela
# `9007199254740992`: el doble solo decide quien PUEDE coincidir -el redondeo es
# monotono: lo que es igual exacto tambien lo es redondeado-, y la coincidencia
# se confirma con el entero exacto.
.identidad_sentinelas_numericas <- function(x, numeros_na,
                                            numero = suppressWarnings(as.numeric(x))) {
  .centinela_ausencia(x, numeros_na, numero)
}

.detectar_faltantes_disfrazados <- function(
    x, sentinelas_numericos = .numeros_na_locales,
    detectar_sentinelas_numericos = TRUE,
    cadenas_ausencia = NULL, convencion = NULL, fechas = FALSE,
    centinelas_fecha = NULL) {
  n <- length(x)
  numeros_na <- .numeros_na(sentinelas_numericos)
  if (!n) {
    return(list(
      n = 0L, proporcion = 0, mascara = logical(), evidencia = "",
      n_textuales = 0L, n_numericos = 0L,
      posicion_sentinela = integer(), sentinelas = numeros_na
    ))
  }

  mascara <- rep(FALSE, n)
  mascara_textual <- rep(FALSE, n)
  mascara_numerica <- rep(FALSE, n)
  # A que centinela de la lista corresponde cada celda, o `NA`. Sale de la misma
  # comparacion que arma la mascara, para que quien llama pueda decir CUALES
  # centinelas conto y no solo cuantas celdas: el plan de limpieza convertia la
  # lista entera, y con ella un `999` que el perfil no habia contado.
  identidad <- rep(NA_integer_, n)
  # Las celdas que solo la regla de las fechas marca. El catalogo compara el
  # texto plegado y la fecha centinela el texto exacto, y quien publica que
  # marcadores se contaron tiene que saber con cual de las dos reglas.
  mascara_fecha <- NULL
  if (is.character(x) || is.factor(x)) {
    textos <- .texto_analizable(x)$valores
    normalizados <- .minusculas_para_comparar(textos)
    cadenas <- .cadenas_ausencia_columna(normalizados, cadenas_ausencia)
    mascara_textual <- !is.na(normalizados) & normalizados %in% cadenas
    if (isTRUE(fechas)) {
      mascara_fecha <- if (is.null(centinelas_fecha)) {
        .centinelas_fecha_texto(textos)
      } else {
        !is.na(textos) & .recortar_borde_texto(textos) %in% centinelas_fecha
      }
      mascara_fecha <- mascara_fecha & !mascara_textual
      mascara_textual <- mascara_textual | mascara_fecha
    }
    numericos <- .leer_numeros_texto_centinela(normalizados, convencion)
    identidad <- .identidades_sentinelas_texto(
      normalizados, numeros_na, convencion, valores_leidos = numericos
    )
    mascara_numerica <- detectar_sentinelas_numericos &
      !is.na(normalizados) & !is.na(numericos) & !is.na(identidad)
    mascara <- mascara_textual | mascara_numerica
    etiquetas <- textos[mascara]
    etiquetas[!nzchar(.recortar_borde_texto(etiquetas))] <- "<blanco>"
  } else if (
    (is.numeric(x) || inherits(x, c("difftime", "units"))) &&
      !inherits(x, c("Date", "POSIXt"))
  ) {
    # `is.numeric()` da FALSE sobre un `difftime` y sobre un `units`, asi que las
    # dos clases quedaban fuera de la deteccion sin que nada lo dijera. Medido con
    # las MISMAS cifras en dos columnas: la `doble` publicaba
    # `n_faltantes_disfrazados_numericos = 2` y la `difftime` publicaba 0, las dos
    # con la misma `media = -1758` distorsionada por el `-9999`. Es la regresion
    # que abrio el dia que `difftime` dejo de abstenerse del resumen: entro a la
    # maquinaria cuantitativa por una puerta y no por esta.
    #
    # `Date` y `POSIXt` siguen afuera a proposito: un `-9999` en un calendario es
    # una fecha de 1942, no un codigo de ausencia.
    #
    # La comparacion se hace sobre el numero, que es donde viven los centinelas:
    # `as.numeric()` de un `difftime` de minutos da los minutos. Un `integer64`
    # se compara con su propia regla, la de `.identidad_sentinelas_numericas()`.
    numero <- suppressWarnings(as.numeric(x))
    identidad <- .identidad_sentinelas_numericas(x, numeros_na, numero)
    es_entero64 <- inherits(x, "integer64") && .bit64_disponible()
    mascara_numerica <- detectar_sentinelas_numericos &
      !is.na(numero) & !is.na(identidad)
    mascara <- mascara_numerica
    # La etiqueta del valor, no su escritura en la sesion: con `scipen = -9` el
    # centinela -99 salia `-9.9e+01` en la evidencia, que ademas se relee como
    # lista de marcadores. Un `integer64` la publica con sus digitos exactos.
    etiquetas <- if (es_entero64) {
      bit64::as.character.integer64(x[mascara])
    } else {
      .etiqueta_numero_reversible(numero[mascara])
    }
  } else {
    etiquetas <- character()
  }

  # El mismo defecto que `R/patrones.R:87`, una funcion mas alla: `table()`
  # ordena sus niveles con la intercalacion del locale y `sort()` conserva ese
  # orden en los empates, asi que con ocho etiquetas de igual frecuencia y seis
  # lugares en la evidencia el desempate lo decidia la maquina. Medido: una
  # sesion publicaba `SIN DATO` y la otra no. Desempate por bytes.
  conteo_etiquetas <- table(etiquetas)
  tabla <- conteo_etiquetas[.orden_por_bytes(-as.integer(conteo_etiquetas),
                                 .clave_bytes(names(conteo_etiquetas)),
                                 method = "radix")]
  evidencia <- if (length(tabla)) {
    paste0(names(utils::head(tabla, 6L)), " (", as.integer(utils::head(tabla, 6L)), ")",
           collapse = "; ")
  } else {
    ""
  }
  cantidad <- sum(mascara)
  list(
    n = cantidad,
    proporcion = cantidad / n,
    mascara = mascara,
    evidencia = evidencia,
    n_textuales = sum(mascara_textual),
    n_numericos = sum(mascara_numerica & !mascara_textual),
    # Las submascaras salen para que un universo aplicable declarado pueda
    # recortar los conteos sin volver a detectar.
    mascara_textual = mascara_textual,
    mascara_fecha = mascara_fecha,
    mascara_numerica = mascara_numerica & !mascara_textual,
    # La posicion en `sentinelas` del centinela de cada celda. Quien llama la
    # reduce a los centinelas contados y la descarta: es un vector del largo de
    # la columna y no se guarda en el resultado.
    posicion_sentinela = identidad,
    sentinelas = numeros_na
  )
}

# Los marcadores de ausencia que hay en una columna, y si la lista es completa.
#
# La primera version los leia de la EVIDENCIA del hallazgo, y la evidencia se
# recorta a los seis marcadores mas frecuentes: un `NA` poco frecuente -el
# codigo de Namibia- quedaba fuera de la vista y la conversion se autoaplicaba
# igual, destruyendolo. Ahora se leen de los DATOS cuando estan, que es lo
# habitual. La evidencia queda de respaldo para cuando `planificar_limpieza()`
# recibe el perfil solo, y ahi se detecta si vino recortada: si los conteos
# que muestra no suman el total de textuales, hay marcadores que no se ven, y
# `completa = FALSE` obliga a quien llama a ser prudente.
#
# El plan ya no los busca asi: lee los que el perfil decidio, de la traza del
# hallazgo (`.marcadores_decididos_de_traza()`). Esta lectura queda para un
# perfil que no los publica, y entonces la accion no se recomienda.
.marcadores_de_ausencia <- function(columna_datos, evidencia, n_textuales,
                                    declarados = character()) {
  if (!is.null(columna_datos) && (is.character(columna_datos) ||
                                  is.factor(columna_datos))) {
    textos <- .texto_analizable(columna_datos)$valores
    todos <- .minusculas_para_comparar(textos)
    catalogo <- .cadenas_ausencia_columna(todos, declarados)
    normalizados <- unique(todos[!is.na(todos)])
    return(list(marcadores = normalizados[normalizados %in% catalogo],
                completa = TRUE))
  }
  if (is.null(evidencia) || !length(evidencia) || is.na(evidencia[[1L]]) ||
      !nzchar(evidencia[[1L]])) {
    return(list(marcadores = character(), completa = FALSE))
  }
  partes <- strsplit(
    .declarar_utf8_valido(as.character(evidencia)[[1L]]), "; ", fixed = TRUE
  )[[1L]]
  marcadores <- .minusculas_para_comparar(sub("\\s*\\([0-9]+\\)$", "", partes))
  conteos <- suppressWarnings(as.integer(sub("^.*\\(([0-9]+)\\)$", "\\1", partes)))
  completa <- !anyNA(conteos) && !is.na(n_textuales) &&
    sum(conteos) >= n_textuales
  list(marcadores = marcadores, completa = completa)
}

# Si alguno de esos marcadores podria ser un valor legitimo de la columna.
#
# `NA` es el codigo ISO de Namibia, `NULL` puede ser un apellido. Nadie, en
# cambio, escribe `S/D`, `sin dato`, `-` o `?` como dato: llevan puntuacion o
# espacios y no se confunden. El criterio es alfanumerico y no solo alfabetico:
# un codigo como `NA1` es tan plausible como `NA`.
#
# Lo que el usuario DECLARO en `cadenas_ausencia` no se discute. La deteccion
# ya dice que lo declarado atraviesa la guarda del vocabulario porque el
# paquete no tiene con que contradecir a quien conoce el dato, y el plan no
# puede contradecirlo despues: pedirle que confirme lo que acaba de afirmar.
.marcadores_ambiguos <- function(marcadores, declarados = character()) {
  if (!length(marcadores)) return(character())
  propios <- setdiff(marcadores, .minusculas_para_comparar(declarados))
  propios[grepl("^[[:alnum:]]+$", propios)]
}

