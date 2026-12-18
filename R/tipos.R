.estado_tipo_inferido_desde_formatos <- function(tipo, formatos) {
  if (!tipo %in% c("fecha", "fecha-hora") ||
      !is.data.frame(formatos) ||
      !all(c("n", "estado") %in% names(formatos))) {
    return(NA_character_)
  }
  con_valores <- !is.na(formatos$n) & formatos$n > 0
  if (!any(con_valores)) return(NA_character_)
  estados <- as.character(formatos$estado[con_valores])
  if (any(estados == "candidato", na.rm = TRUE)) {
    return("candidato")
  }
  if (!anyNA(estados) && all(estados == "confirmado")) {
    "confirmado"
  } else {
    NA_character_
  }
}

.inferencia <- function(tipo, compatibles, n, muestreo, candidatos,
                        formatos_fecha = NULL) {
  estructura <- list(
    tipo = tipo,
    proporcion = if (n) compatibles / n else NA_real_,
    compatibles = as.integer(compatibles),
    n_analizados = as.integer(n),
    muestreado = muestreo$muestreado,
    candidatos = candidatos,
    formatos_fecha = formatos_fecha,
    estado_tipo_inferido = .estado_tipo_inferido_desde_formatos(
      tipo, formatos_fecha
    )
  )
  class(estructura) <- "inferencia_tipo"
  estructura
}

# El criterio que decide si el tipo de una columna se infiere de sus valores
# -y entonces sobre las filas de la muestra- o es el de su clase: se infiere en
# lo que R guarda como texto o como factor, con la clase que traiga encima
# (`glue`, `noquote`). Es el unico lugar donde esta escrito:
# `.inferir_tipo_interno()` decide con el, `.perfilar_columna()` elige con el
# que vector le pasa, y quien lee un perfil ya hecho pregunta lo mismo con
# `.fila_infirio_tipo_de_los_valores()`.
.tipo_se_infiere_de_los_valores <- function(x) {
  is.character(x) || is.factor(x)
}

# La misma pregunta sobre una fila de `columnas` de un perfil, que no guarda el
# vector. Se responde con lo que la decision deja publicado: cuando el tipo no
# se infiere, `.inferir_tipo_interno()` devuelve el declarado, asi que un tipo
# inferido distinto del declarado solo sale de los valores. Los dos coinciden
# tambien en una columna de texto que se infiere `texto`: por eso cuentan
# ademas los tipos que `.tipo_declarado()` le da a lo que el criterio acepta
# sin otra clase. Sin alguno de los dos datos no se sabe, y se responde que
# si, que es la respuesta que frena.
.fila_infirio_tipo_de_los_valores <- function(tipo_declarado, tipo_inferido) {
  uno <- function(valor) {
    valor <- as.character(valor)
    if (length(valor) == 1L) valor else NA_character_
  }
  tipo_declarado <- uno(tipo_declarado)
  tipo_inferido <- uno(tipo_inferido)
  if (is.na(tipo_declarado) || is.na(tipo_inferido)) return(TRUE)
  if (!identical(tipo_declarado, tipo_inferido)) return(TRUE)
  sin_otra_clase <- list(
    character(), factor(character()), factor(character(), ordered = TRUE)
  )
  sin_otra_clase <- sin_otra_clase[vapply(
    sin_otra_clase, .tipo_se_infiere_de_los_valores, logical(1L)
  )]
  tipo_declarado %in% vapply(sin_otra_clase, .tipo_declarado, character(1L))
}

# Las clases de cada FORMA distinta con que la inferencia cuenta: un literal
# logico, un entero, lo que el lector comun lee como numero, una hora y la
# estructura de un identificador. Es la clasificacion de
# `.inferir_tipo_interno()`, escrita una sola vez: la inferencia la pesa con las
# filas de su muestra y la via DBI con las cuentas de cada valor de la tabla
# (`.decision_tipo_pares_dbi()`), sin otra copia de los patrones.
#
# Una letra suelta es un literal logico solo con su par -`T` con `F` o
# `false`, `S` con `N` o `no`, y al reves-. Sola es un codigo: `F` y `M` es el
# sexo de un plantel, no un logico, y con el umbral de 0,8 dieciseis `F` y
# cuatro `M` salian `logico`, con un `tipo_declarado_distinto` falso; una
# columna de puras `F` se habria convertido en `FALSE`. Es la regla del
# `0`/`1` -una forma que suele ser codigo no prueba un logico por si sola-
# aplicada a las letras. `logicos` queda en `FALSE` si ninguna forma es un
# literal alfabetico; `logicos_base` y `alfabeticos` lo conservan para quien
# tiene que saber que pasaria si apareciera uno.
#
# Es doble lo que el lector comun lee con la convencion decimal de la columna.
# La inferencia contaba con una expresion propia y se desincronizo del resumen:
# `.5` junto a `1.234,56` daba compatibilidad 1 con cuatro de nueve valores
# fuera del resumen, y `3.5e2` en una columna de coma decimal se contaba sin
# leerse. Lo que el lector no lee no cuenta: un separador seguido de tres
# digitos sin evidencia de convencion (`1.500`), un grupo de miles que empieza
# con cero (`099.123.456`) o un exponente que desborda el doble (`1e400`).
#
# Un numero DECIMAL con una unidad de medida conocida pegada (`4197.38ml`)
# tiene letras y digitos pero no es un codigo: es el mismo numero con unidad
# que `4197.38 ml`, que la separacion deja fuera de la forma de identificador.
# Solo las unidades de la lista cerrada: `1.0beta`, `1.01a` o `12.5s` son
# versiones, secciones o coordenadas, y siguen siendo codigo, como `101a`.
# Un numero escrito con todas sus cifras y una unidad pegada detras: la unidad
# es lo que captura.
.PATRON_NUMERO_CON_UNIDAD <- "^[+-]?(?:[0-9]+(?:[.,][0-9]+)?|[.,][0-9]+)([^0-9.,+-][^.,+-]*)$"

.formas_inferencia_tipo <- function(formas, convencion_numero_texto) {
  formas_minusculas <- .minusculas_para_comparar(formas, recortar = FALSE)
  logicos_base <- formas_minusculas %in% c(
    "true", "false", "t", "f", "si", "s\u00ed", "s", "no", "n", "0", "1"
  )
  verdadero_tf <- any(formas_minusculas %in% c("t", "true"))
  falso_tf <- any(formas_minusculas %in% c("f", "false"))
  verdadero_sn <- any(formas_minusculas %in% c("s", "si", "s\u00ed"))
  falso_sn <- any(formas_minusculas %in% c("n", "no"))
  sin_par <- (formas_minusculas == "t" & !falso_tf) |
    (formas_minusculas == "f" & !verdadero_tf) |
    (formas_minusculas == "s" & !falso_sn) |
    (formas_minusculas == "n" & !verdadero_sn)
  logicos_base[sin_par] <- FALSE
  alfabeticos <- logicos_base & grepl("[[:alpha:]]", formas, perl = TRUE)
  logicos <- if (any(alfabeticos)) {
    logicos_base
  } else {
    rep(FALSE, length(formas))
  }
  enteros <- grepl("^[+-]?[0-9]+$", formas, perl = TRUE)
  dobles <- is.finite(suppressWarnings(
    .leer_numeros_texto(formas, convencion_numero_texto)
  ))
  horas <- grepl(.EXPRESION_HORA_VALIDA, formas, perl = TRUE)
  forma_id <- grepl("^[[:alnum:]_.:/-]+$", formas, perl = TRUE)
  tiene_cero_inicial <- grepl("^0[0-9]+$", formas, perl = TRUE)
  tiene_letras_numeros <- grepl("[[:alpha:]]", formas, perl = TRUE) &
    grepl("[[:digit:]]", formas, perl = TRUE) &
    !.forma_cientifica_numero_texto(formas)
  con_unidad <- forma_id & tiene_letras_numeros &
    grepl("[0-9][.,][0-9]|^[+-]?[.,][0-9]", formas, perl = TRUE)
  if (any(con_unidad)) {
    candidatas <- formas[con_unidad]
    con_unidad[con_unidad] <- .compatibles_numero_texto(candidatas)$compatible &
      .unidad_de_medida_conocida(sub("^.*[0-9]", "", candidatas))
  }
  # Un entero con unidad (`5ml`) tiene la forma de un codigo, salvo que toda la
  # columna escriba numeros con esa misma unidad: `5ml`, `10ml`, `2.5ml` son
  # cantidades, y todas distintas salian `identificador` desde cinco filas. La
  # unidad tiene que estar escrita como en la lista, en minusculas y sin plegar
  # (`1234CC`, `12KG` o `W` junto a `w` son sufijos de codigo), y tener dos letras
  # o mas (`1v`, `12m2` son versiones y codigos tanto como cantidades); y ningun
  # numero puede traer ceros a la izquierda (`007kg` es un codigo con relleno).
  candidatas <- forma_id & tiene_letras_numeros & !con_unidad
  if (sum(candidatas) >= 2L) {
    con_numero <- tiene_letras_numeros & forma_id
    unidad <- trimws(sub(.PATRON_NUMERO_CON_UNIDAD, "\\1", formas[con_numero], perl = TRUE))
    escrita <- grepl(.PATRON_NUMERO_CON_UNIDAD, formas[con_numero], perl = TRUE) &
      !grepl("^[+-]?0[0-9]", formas[con_numero], perl = TRUE) &
      unidad %in% .UNIDADES_MEDIDA_NUMERO &
      nchar(gsub("[^[:alpha:]]", "", unidad, perl = TRUE)) >= 2L
    if (all(escrita) && length(unique(unidad)) == 1L) {
      con_unidad <- con_unidad | candidatas
    }
  }
  estructura_id <- forma_id &
    (tiene_cero_inicial | (tiene_letras_numeros & !con_unidad))
  list(
    logicos = logicos, logicos_base = logicos_base, alfabeticos = alfabeticos,
    enteros = enteros, dobles = dobles, horas = horas,
    estructura_id = estructura_id, minusculas = formas_minusculas
  )
}

# La cadena de decision de la inferencia, con las condiciones ya evaluadas: el
# primer tipo cuya condicion se cumple. Con un decimal entre enteros el tipo es
# `doble`, que es el que cubre a todos: por ser enteros el 80 % salia `entero`
# con compatibilidad 0,8 y el hallazgo anunciaba "convertir dejaria 1 de 5
# valores en NA" sobre una columna que el resumen leia entera y el plan
# convertia sin ningun `NA`. Escrita una sola vez: la usa
# `.inferir_tipo_interno()` y, con cada combinacion de las condiciones que
# dependen de que filas caen en la muestra, la via DBI.
.tipo_por_condiciones <- function(logico, fecha, hora, identificador,
                                  doble_decimal, entero, doble,
                                  tipo_fecha = "fecha") {
  if (isTRUE(logico)) return("logico")
  if (isTRUE(fecha)) return(tipo_fecha)
  if (isTRUE(hora)) return("hora")
  if (isTRUE(identificador)) return("identificador")
  if (isTRUE(doble_decimal)) return("doble")
  if (isTRUE(entero)) return("entero")
  if (isTRUE(doble)) return("doble")
  "texto"
}

#' Inferir el tipo implícito de un vector
#'
#' Para columnas de texto distingue valores lógicos, enteros, dobles, fechas,
#' fechas-hora, horas, identificadores y texto. Además de la etiqueta devuelve
#' la proporción de valores compatibles, siempre en la escala `[0, 1]`.
#' Los textos compuestos únicamente por `0` y `1` se consideran enteros; para
#' inferir un lógico debe aparecer al menos un literal alfabético como `sí`,
#' `no`, `true` o `false`. Una letra suelta (`T`, `F`, `S`, `N`) cuenta como
#' literal sólo si aparece también su opuesto —`T` con `F` o `false`, `S` con
#' `N` o `no`, y al revés—: sola es un código, y una columna de `F` y `M` no es
#' lógica. Los literales se reconocen sin distinguir mayúsculas —`SÍ` es `sí`—
#' con el pliegue de caja de [normalizacion()], que no depende del locale.
#' Un separador seguido de exactamente tres dígitos (`1.500`, `1,500`) cuenta
#' como número sólo si la columna aporta evidencia de una sola convención
#' decimal, con punto o con coma por igual. Un número con los miles agrupados
#' —`1.234,56`, `1,234.56`, `12.500.000`— cuenta como número si agrupa los miles
#' de a tres con la convención de la columna o, cuando la columna aporta
#' evidencia de las dos, con la que trae el propio valor (`1.234,56` sólo admite
#' la coma decimal): es como lo lee el resumen de [perfilar()]. Sin evidencia de
#' convención no cuenta, y un primer grupo de miles que empieza con cero
#' (`099.123.456`, la forma de un teléfono) no es un número en ninguna.
#' Un separador decimal que abre el número (`.5`, `,5`) se lee igual que `0.5`
#' o `0,5` y aporta la misma evidencia de convención; mezclado con la
#' convención contraria, la columna queda `mixta`. La notación científica
#' (`1e5`, `1.2E-05`, `1,5e3`) es un número, y no la forma de un identificador,
#' cualquiera sea el signo del exponente; un exponente que desborda el doble
#' (`1e400`) no lo es. Si la proporción de números alcanza el umbral y alguno
#' trae decimales, el tipo inferido es `doble` aunque la mayoría sean enteros:
#' es el tipo que los cubre a todos. Un número con unidad o moneda (`12 kg`,
#' `USD 35`) no cuenta como entero ni como doble: [perfilar()] lo informa como
#' número escrito como texto.
#'
#' @param x Vector que se desea examinar. Una tabla —también la de una columna
#'   que da `tibble[, "f"]`— se rechaza: se pasa la columna, `tabla[["f"]]`.
#' @param umbral Proporción mínima para asignar un tipo implícito.
#' @param muestra Máximo de valores que se analizan. Si el vector supera ese
#' limite, la muestra se elige por una huella determinista del valor canonico y
#' su numero de aparicion, independiente del orden de entrada.
#'
#' @return Lista de clase `inferencia_tipo` con `tipo`, `proporcion`, conteos,
#'   candidatos evaluados y, cuando corresponde, formatos de fecha. `n_analizados`
#'   y `muestreado` declaran cuántos valores sostienen la proporción. El resultado
#'   público no conserva cachés internos del perfilado.
#' @export
#' @seealso [detectar_formatos_fecha()], [descubrir_patrones()], [perfilar()]
#'
#' @examples
#' inferir_tipo(c("1", "2", "3"))
#' inferir_tipo(c("2020-01-01", "31/12/2020"))
inferir_tipo <- function(x, umbral = 0.8, muestra = 1e5) {
  # En la funcion exportada: es la regla de la entrada publica. Los llamadores
  # internos ya le pasan una columna.
  .validar_vector_no_tabla(x)
  .inferir_tipo_interno(x, umbral, muestra, conservar_cache = FALSE)
}

.inferir_tipo_interno <- function(x, umbral = 0.8, muestra = 1e5,
                                  conservar_cache = TRUE,
                                  convencion_numero_texto = NULL) {
  if (length(umbral) != 1L || is.na(umbral) || umbral < 0 || umbral > 1) {
    .detener("`umbral` debe estar entre 0 y 1.", call. = FALSE)
  }
  muestreo <- .muestrear_vector(x, muestra)
  declarada <- .tipo_declarado(x)

  if (!.tipo_se_infiere_de_los_valores(x)) {
    n <- sum(!is.na(muestreo$valores))
    candidatos <- .data_frame_simple(
      tipo = declarada, compatibles = n,
      proporcion = if (n) 1 else NA_real_, stringsAsFactors = FALSE
    )
    return(.inferencia(declarada, n, n, muestreo, candidatos))
  }

  valores <- .texto_analizable(muestreo$valores)$valores
  # Con el borde del paquete, que es el de los lectores: lo que aca cuenta como
  # numero o como fecha es lo que ellos leen. Y un blanco no es un valor presente:
  # una celda de solo un espacio duro lo es para el perfil y para la conversion
  # (`.presentes_para_convertir()`). Contada aca, doce fechas y un blanco daban
  # compatibilidad 12/13 y el plan bloqueaba la conversion.
  valores <- .recortar_borde_texto(valores)
  valores <- valores[!is.na(valores) & nzchar(valores)]
  n <- length(valores)
  if (!n) {
    candidatos <- data.frame(
      tipo = character(), compatibles = integer(), proporcion = numeric(),
      stringsAsFactors = FALSE
    )
    return(.inferencia("desconocido", 0L, 0L, muestreo, candidatos))
  }

  # La clasificacion barata -siete pasadas de expresiones regulares- se hace
  # sobre las FORMAS distintas y se pesa por frecuencia, porque las proporciones
  # cuentan filas y no formas. `.vocabulario_texto()` decide si conviene: cuando
  # no, devuelve el vector entero con `indices = seq_len(n)`, los pesos son todos
  # 1 y la cuenta es la de siempre. Por eso hay UN camino que a veces trabaja
  # sobre menos valores, y no dos: dos copias de los mismos siete patrones es
  # pedir que algun dia difieran.
  vocabulario <- .vocabulario_texto(valores, .umbral_vocabulario_barato)
  formas <- vocabulario$valores
  pesos <- tabulate(vocabulario$indices, nbins = length(formas))

  # Es doble lo que el lector comun lee -`.leer_numeros_texto()`, el mismo
  # del resumen y de la conversion de tipo-, con la convencion decimal de la
  # columna: la que el perfil publica en `numero_texto_convencion` cuando
  # llama `perfilar()`, o la de los valores analizados. La convencion solo
  # decide la lectura de una forma de numero que trae separador: si no hay
  # ninguna, no se calcula.
  if (is.null(convencion_numero_texto)) {
    con_separador <- grepl("[.,]", formas, perl = TRUE)
    convencion_numero_texto <- if (
      any(con_separador) && any(.formas_numero_texto(formas[con_separador]))
    ) {
      .analizar_numeros_texto(valores)$convencion
    } else ""
  }
  clases <- .formas_inferencia_tipo(formas, convencion_numero_texto)
  logicos <- clases$logicos
  enteros <- clases$enteros
  dobles <- clases$dobles
  horas <- clases$horas
  estructura_id <- clases$estructura_id

  formatos <- .detectar_formatos_fecha_interno(
    valores, muestra = muestra, vocabulario = vocabulario
  )
  # `valores` ya es la muestra de la columna. Restituir el alcance exterior
  # evita que el resultado del perfil declare como completo un vector
  # intermedio que ya perdió las filas no muestreadas.
  attr(formatos, "total") <- muestreo$total
  attr(formatos, "analizados") <- muestreo$analizados
  attr(formatos, "muestreado") <- muestreo$muestreado
  n_fechas <- attr(formatos, "compatibles")
  formatos_hora <- if (nrow(formatos)) grepl("%H", formatos$formato) else logical()
  tipo_fecha <- if (any(formatos_hora)) "fecha-hora" else "fecha"

  # `n_distintos` sale de `.vocabulario_texto()` ANTES de que decida si usa el
  # vocabulario, asi que vale en los dos casos.
  proporcion_distintos <- vocabulario$n_distintos / n
  n_id <- sum(estructura_id * pesos)

  conteos <- c(
    logico = sum(logicos * pesos),
    entero = sum(enteros * pesos),
    doble = sum(dobles * pesos),
    fecha = if (identical(tipo_fecha, "fecha")) n_fechas else 0L,
    `fecha-hora` = if (identical(tipo_fecha, "fecha-hora")) n_fechas else 0L,
    hora = sum(horas * pesos),
    identificador = n_id,
    texto = n
  )
  candidatos <- .data_frame_simple(
    tipo = names(conteos),
    compatibles = as.integer(conteos),
    proporcion = as.numeric(conteos) / n,
    stringsAsFactors = FALSE
  )

  cumple <- function(nombre) conteos[[nombre]] / n >= umbral
  tipo <- .tipo_por_condiciones(
    logico = cumple("logico"),
    fecha = n_fechas / n >= umbral,
    hora = cumple("hora"),
    identificador = proporcion_distintos >= 0.9 && n_id / n >= umbral,
    doble_decimal = cumple("doble") && any(dobles & !enteros),
    entero = cumple("entero"),
    doble = cumple("doble"),
    tipo_fecha = tipo_fecha
  )

  compatibles <- if (identical(tipo, "fecha") || identical(tipo, "fecha-hora")) {
    n_fechas
  } else {
    conteos[[tipo]]
  }
  if (!conservar_cache) {
    # Los dos intermedios de la deteccion: ninguno es parte de lo que
    # `inferir_tipo()` publica.
    attr(formatos, "meses_texto") <- NULL
    attr(formatos, "asignacion") <- NULL
  }
  .inferencia(tipo, compatibles, n, muestreo, candidatos, formatos)
}

#' @export
print.inferencia_tipo <- function(x, ...) {
  .cat_publicado(
    x$tipo, sprintf(
      " (%.1f%%; %d de %d valores compatibles)\n",
      100 * x$proporcion, x$compatibles, x$n_analizados
    )
  )
  invisible(x)
}

# Lo que convertir la columna al tipo inferido perderia aunque todos sus valores
# sean compatibles. La evidencia de `tipo_declarado_distinto` decia "la
# conversion no pierde ningun valor" solo porque la proporcion compatible era 1,
# al lado de un plan que declaraba la misma conversion destructiva o la
# bloqueaba. Son las razones de ese plan, leidas del perfil y de la columna:
#
# - un numero escrito con cero inicial (`007`) lo pierde como numero: la regla
#   de `.evaluar_conversion()`, sobre la misma representacion;
# - un numero con mas cifras de las que guarda un `double`: la regla del plan,
#   `.cifras_que_redondea_un_doble()`;
# - una convencion decimal no decidida (`ambigua`, `mixta`) obliga a elegir;
# - lecturas de fecha sin decidir -dia/mes, el siglo de un ano de dos cifras-;
# - dos escrituras distintas que quedan en el mismo valor -`2020-01-31` y
#   `31/01/2020`, `1` y `1.0`-: la conversion no es inyectiva. Mezclar formatos
#   sin que ninguno choque no pierde nada, y el plan la deja `lista`.
#
# `meses_texto`, los meses escritos que la inferencia ya leyo, para no volver a
# detectarlos. `numeros_texto`, el analisis de los numeros escritos como texto
# de la columna, con el que el perfil decidio `numero_como_texto`: ver
# `.fila_con_numeros_como_texto()`.
#
# Devuelve las frases para la evidencia, vacio si no hay ninguna, y `NULL` si no
# puede saberlo -sin la columna-: entonces la evidencia no afirma nada.
.riesgos_conversion_tipo <- function(x, fila, formatos = NULL,
                                     meses_texto = NULL,
                                     numeros_texto = NULL) {
  tipo <- as.character(fila$tipo_inferido[[1L]])
  numero <- tipo %in% c("entero", "doble", "integer64")
  fecha <- tipo %in% c("fecha", "fecha-hora")
  if (!numero && !fecha) return(character())
  if (is.null(x) || !(is.character(x) || is.factor(x))) return(NULL)
  riesgos <- character()
  antes <- .texto_representacion_conversion(x)
  convencion <- ""
  frecuencias <- NULL
  if (numero && "numero_texto_convencion" %in% names(fila)) {
    convencion <- as.character(fila$numero_texto_convencion[[1L]])
    if (length(convencion) != 1L || is.na(convencion)) convencion <- ""
  }
  # En ASCII la igualdad de R conserva la escritura. Con una convencion ya
  # fijada, cada lectura decide por valor y los conteos se pueden ponderar.
  if (nzchar(convencion) && length(antes) >= 128L && !is.object(x) &&
      .es_ascii(antes)) {
    vocabulario <- .vocabulario_texto(antes, .umbral_vocabulario_barato)
    if (vocabulario$usar) {
      antes <- vocabulario$valores
      frecuencias <- tabulate(vocabulario$indices, length(antes))
    }
  }
  contar <- function(marca) {
    if (is.null(frecuencias)) sum(marca) else sum(frecuencias[marca])
  }
  # Los lectores reciben el texto que midio el perfil -el que deja
  # `.texto_analizable()`-, no la columna cruda, como en
  # `.indices_hallazgo_columna()`. Una celda sin marca con un byte que no es
  # UTF-8 valido -un CSV en latin-1 leido sin declarar la codificacion- hacia
  # abortar `trimws()` dentro del lector, y con el `perfilar()` entero, en una
  # sesion UTF-8; bajo `C` se leia. Esa celda ya esta fuera del analisis textual
  # y contada en `n_codificacion_invalida`: no es un numero ni una fecha. `antes`
  # sigue siendo lo almacenado, porque los ceros y las escrituras que chocan se
  # cuentan como los cuenta el plan, `.evaluar_conversion()`.
  texto <- if (is.null(frecuencias)) .texto_analizable(x)$valores else antes
  plural <- function(n, uno, varios) {
    paste0(.miles_trabajo(n), if (n == 1L) uno else varios)
  }
  # Un valor presente que el analisis dejo fuera por no ser UTF-8 valido no lo
  # lee ninguna conversion: el plan la bloquea -"1 de 8 valores presentes no se
  # lee"- y la evidencia decia que no se perdia ningun valor.
  ilegibles <- !is.na(antes) & is.na(texto)
  if (any(ilegibles)) {
    riesgos <- c(riesgos, plural(
      sum(ilegibles),
      " valor no es texto UTF-8 v\u00e1lido y la conversi\u00f3n no lo lee",
      " valores no son texto UTF-8 v\u00e1lido y la conversi\u00f3n no los lee"
    ))
  }
  if (numero) {
    ceros <- .ceros_de_relleno(antes, convencion)
    if (any(ceros)) {
      riesgos <- c(riesgos, plural(
        contar(ceros), " valor tiene cero inicial y como n\u00famero lo pierde",
        " valores tienen cero inicial y como n\u00famero lo pierden"
      ))
    }
    indecisa <- convencion %in% c("ambigua", "mixta")
    leidos <- suppressWarnings(.leer_numeros_texto(
      texto, if (nzchar(convencion)) convencion else NULL
    ))
    # Un entero fuera del rango de `integer` es compatible con el tipo y la
    # conversion del plan no lo representa: queda bloqueada, con los mismos
    # limites que `.convertir_tipo()`. La frase decia "no pierde ningun valor".
    if (identical(tipo, "entero")) {
      fuera_rango <- !is.na(leidos) & is.finite(leidos) &
        (leidos < -.Machine$integer.max | leidos > .Machine$integer.max)
      if (any(fuera_rango)) {
        riesgos <- c(
          riesgos,
          paste0(
            plural(
              contar(fuera_rango),
              " valor no entra en un entero",
              " valores no entran en un entero"
            ),
            "; la conversi\u00f3n a entero no se recomienda"
          )
        )
      }
    }
    # La precision con la regla del plan, sobre los numeros que el resumen lee:
    # esta frase miraba solo `omitidos_precision`, que el resumen declara para
    # los enteros mayores que 2^53, y dejaba afuera los decimales de 18 cifras
    # que el plan si marca destructivos. Ver `.cifras_que_redondea_un_doble()`.
    redondeados <- .cifras_que_redondea_un_doble(
      .recortar_borde_texto(texto), leidos
    )
    if (any(redondeados)) {
      doble <- " de las que guarda un n\u00famero de doble precisi\u00f3n"
      riesgos <- c(riesgos, plural(
        contar(redondeados), paste0(" valor tiene m\u00e1s cifras", doble),
        paste0(" valores tienen m\u00e1s cifras", doble)
      ))
    } else if ("estado_resumen_cuantitativo" %in% names(fila) &&
               identical(as.character(fila$estado_resumen_cuantitativo[[1L]]),
                         "omitidos_precision")) {
      riesgos <- c(riesgos, paste0(
        "hay valores con m\u00e1s cifras de las que guarda un n\u00famero de ",
        "doble precisi\u00f3n"
      ))
    }
    if (indecisa) {
      riesgos <- c(riesgos, paste0(
        "la convenci\u00f3n decimal no est\u00e1 decidida (", convencion, ")"
      ))
    }
    # Con `numero_como_texto` el plan convierte por la via regional, que lee
    # menos que la inferencia: la notacion cientifica es un numero para el
    # lector comun -por eso la compatibilidad puede ser 1- y no responde al
    # formato regional. El perfil ya lo midio: son los valores que le faltan a
    # `proporcion_numeros_texto` para llegar a 1, y con uno solo la conversion
    # regional no se ejecuta. La frase decia "no pierde ningun valor" al lado
    # de esa accion bloqueada. Un numero con un sufijo o un codigo que no se
    # convierte (`12 KG`) tampoco esta en esa proporcion: la conversion regional
    # no lo lee.
    if (.fila_con_numeros_como_texto(fila, numeros_texto) &&
        isTRUE(fila[["proporcion_numeros_texto"]] < 1)) {
      riesgos <- c(riesgos, paste0(
        "hay valores presentes que no responden al formato num\u00e9rico ",
        "regional -la notaci\u00f3n cient\u00edfica, por ejemplo- y la ",
        "conversi\u00f3n regional no los lee"
      ))
    }
    # Con la convencion sin decidir el plan ya bloquea: no se cuentan choques.
    despues <- if (indecisa) NULL else leidos
  } else {
    if (!is.data.frame(formatos) || !all(c("n", "estado") %in% names(formatos))) {
      return(NULL)
    }
    con_valores <- !is.na(formatos$n) & formatos$n > 0
    if (any(con_valores & formatos$estado %in% "candidato")) {
      riesgos <- c(riesgos, "hay valores con m\u00e1s de una lectura de fecha")
    }
    despues <- tryCatch(
      as.numeric(.parsear_fechas(x, formatos, meses_texto = meses_texto,
                                 valores_preparados = texto)),
      error = function(e) NULL
    )
    # `fecha` se guarda como `Date`: dos instantes del mismo dia son el mismo.
    if (!is.null(despues) && identical(tipo, "fecha")) {
      despues <- floor(despues / 86400)
    }
  }
  # Sin la lectura no se sabe si dos escrituras chocan: no se afirma nada.
  if (is.null(despues) || length(despues) != length(antes)) {
    return(if (length(riesgos)) riesgos else NULL)
  }
  # La misma cuenta que `.evaluar_conversion()`: cada valor de llegada con mas
  # de una escritura de partida.
  presentes <- !is.na(antes) & nzchar(.recortar_bytes(antes)) &
    !is.na(despues)
  if (any(presentes)) {
    claves <- .nombres_para_operar(antes)[presentes]
    convertidos <- despues[presentes]
    # Los pares distintos por la posicion de cada lado, sin `unique()` sobre un
    # `data.frame`, que arma una lista por fila. La clave es un entero exacto
    # mientras el producto quepa en la mantisa; un complejo no sirve: su hash
    # combina las dos partes y, con las dos iguales, todas las claves chocan.
    n_pares <- length(claves)
    lado_a <- match(claves, claves)
    lado_b <- match(convertidos, convertidos)
    par <- if (n_pares <= 2^26) {
      lado_a + (lado_b - 1) * n_pares
    } else {
      paste(lado_a, lado_b)
    }
    convertidos <- convertidos[!duplicated(par)]
    repetidos <- convertidos[duplicated(convertidos)]
    chocan <- presentes & despues %in% repetidos
    if (any(chocan)) {
      riesgos <- c(riesgos, plural(
        contar(chocan),
        " valor escrito de otra forma queda igual a otro al convertir",
        " valores escritos de formas distintas quedan iguales al convertir"
      ))
    }
  }
  riesgos
}

# Los valores que un `double` no guarda con las cifras con que vinieron escritos:
# la regla con que `.evaluar_conversion()` declara destructiva una conversion
# (`n_redondeados`). Un entero se compara contra su valor exacto -por encima de
# 2^53 el `double` guarda otro-; un decimal, a la precision con que vino
# escrito -`0,123456789012345678` vuelve `0,123456789012345677`-. Los digitos
# que cuentan son los de la mantisa, sin ceros en los bordes: los separadores y
# el exponente no cambian cuales son.
.cifras_que_redondea_un_doble <- function(texto, valores) {
  redondeados <- rep(FALSE, length(valores))
  if (length(texto) != length(valores)) return(redondeados)
  finitos <- !is.na(texto) & !is.na(valores) & is.finite(valores)
  # Corre sobre cada valor de la columna: con TRE y tres pasadas eran 0,3 s por
  # columna de cien mil filas.
  significativos <- function(x) {
    x <- gsub("[^0-9]", "", sub("[eE].*$", "", x, perl = TRUE), perl = TRUE)
    gsub("^0+|0+$", "", x, perl = TRUE)
  }
  enteros <- which(finitos & valores == floor(valores))
  if (length(enteros)) {
    antes <- significativos(texto[enteros])
    despues <- significativos(sprintf("%.0f", abs(valores[enteros])))
    redondeados[enteros] <- nzchar(antes) & antes != despues
  }
  decimales <- which(finitos & valores != floor(valores))
  if (length(decimales)) {
    antes <- significativos(texto[decimales])
    cifras <- pmax(1L, nchar(antes))
    despues <- significativos(sprintf("%.*g", cifras, abs(valores[decimales])))
    redondeados[decimales] <- nzchar(antes) & antes != despues
  }
  redondeados
}

# La reversibilidad de una conversión se evalúa sobre la representación que
# recibe el usuario, no sobre una igualdad numérica. Así se conservan ceros
# iniciales, separadores y formatos de fecha cuando una acción se ofrece como
# no destructiva.
# Un instante, con todas sus cifras: `format()` sin formato sigue a
# `options(digits.secs)`, y con el valor por omision dos instantes del mismo
# segundo eran una colision. Ver `.texto_instante_utc()`.
.texto_representacion_conversion <- function(x) {
  if (inherits(x, "POSIXt")) {
    return(.texto_instante_utc(x))
  }
  # Declarada: se compara con `.nombres_para_operar()` y se recorta, y un
  # `unknown` junto a un `UTF-8` avisaba bajo `C`.
  .declarar_utf8_valido(as.character(x))
}

# Si un numero escrito trae ceros de relleno: un cero delante de otra cifra de
# la parte entera. Como numero se pierden -`0012,50` y `12,50` son el mismo
# numero-, asi que ninguna conversion a numero es reversible sobre el valor.
#
# La regla miraba solo el comienzo del texto, `^0[0-9]`, y el signo lo
# escondia: `-0012,50` y `+0021,75` salian de la conversion regional
# recomendados, reversibles y sin sus ceros, mientras `0012,50` se bloqueaba. El
# signo no cambia nada, y tampoco lo que va antes o despues del numero -una
# moneda, una unidad, el porcentaje- ni el espacio del borde: `USD 000101`,
# `-0012%` y `-0012,5 kg` pierden los ceros igual. Se mira la escritura y el
# cuerpo del numero (`.componentes_numero_texto()`), y con la convencion
# decimal de la columna tambien el numero sin separadores de miles
# (`0.012,50`). Un cero solo (`0`, `-0`) o delante de la coma decimal (`-0,50`)
# no es relleno.
#
# El atributo `moneda_delante` marca los que llevan la moneda delante
# (`USD 000101`, `$ -0012,50`): el plan decide por la columna si son codigos de
# documento o importes mal escritos (ver `.celdas_con_moneda_y_ceros()`), pero
# la perdida se cuenta siempre.
#
# Es la unica regla: la usan el plan y el registro (`.evaluar_conversion()`) y
# la evidencia del perfil (`.riesgos_conversion_tipo()`), que tienen que contar
# lo mismo.
.ceros_de_relleno <- function(texto, convencion = NULL) {
  texto <- as.character(texto)
  salida <- rep(FALSE, length(texto))
  delante <- rep(FALSE, length(texto))
  # Solo un texto con algun cero puede tenerlos: la descomposicion no corre
  # sobre el resto de la columna.
  candidatos <- which(
    !is.na(texto) & grepl("0", texto, fixed = TRUE, useBytes = TRUE)
  )
  if (!length(candidatos)) {
    attr(salida, "moneda_delante") <- delante
    return(salida)
  }
  forma <- function(v) {
    !is.na(v) & grepl(
      "^[+-]?[[:space:]]*0[0-9]", .recortar_bytes(v),
      perl = TRUE, useBytes = TRUE
    )
  }
  crudo <- texto[candidatos]
  relleno <- forma(crudo)
  delante_candidatos <- rep(FALSE, length(crudo))
  if (length(convencion) == 1L && !is.na(convencion)) {
    convencion <- as.character(convencion)
    if (identical(convencion, "es-UY")) convencion <- "decimal_coma"
  }
  # La descomposicion lee texto: lo que no es UTF-8 valido se decide solo por
  # su escritura.
  legible <- .texto_analizable(crudo)$valores
  revisar <- which(!relleno & !is.na(legible))
  if (length(revisar)) {
    partes <- .componentes_numero_texto(legible[revisar])
    cuerpo <- as.character(partes$cuerpo)
    cuerpo[!(partes$compatible %in% TRUE)] <- NA_character_
    en_cuerpo <- forma(cuerpo)
    if (length(convencion) == 1L && !is.na(convencion) &&
        convencion %in% c("decimal_coma", "decimal_punto")) {
      en_cuerpo <- en_cuerpo | forma(
        .normalizar_separadores_numero(cuerpo, convencion)
      )
    }
    relleno[revisar] <- en_cuerpo
    # Lo que no empieza con el numero y trae moneda la lleva delante.
    delante_candidatos[revisar] <- en_cuerpo &
      nzchar(as.character(partes$moneda)) &
      !grepl("^[+-]?[[:space:]]*[0-9]",
             .recortar_borde_texto(legible[revisar]), perl = TRUE)
  }
  salida[candidatos] <- relleno
  delante[candidatos] <- delante_candidatos
  attr(salida, "moneda_delante") <- delante
  salida
}
