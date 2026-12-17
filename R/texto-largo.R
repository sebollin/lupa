# Que hay en los textos que el tope de largo deja afuera.
#
# `max_largo_valor_vocabulario` saca de los diagnosticos de texto los valores
# mas largos, y comparar dos perfiles necesita saber si lo que uno no publica
# tampoco estaba ahi: un control invisible que aparece en un valor corto no es
# nuevo si el perfil anterior lo tenia en uno largo que no miro. Que los dos
# hayan sacado lo mismo no lo contesta -el mismo texto con `&amp;` en los dos
# lados esconde la misma entidad en los dos-, y una huella de los valores se
# revierte probando. Se le hace a cada valor largo la pregunta previa del propio
# diagnostico, que es barata y que no deja pasar nada de lo que el diagnostico
# acusa, y la fila de cobertura registra la respuesta, nunca el valor.
#
# Lo que no se puede contestar con poco trabajo cuenta como que puede estar.

# Un texto que pasa el tope no siempre llega: PostgreSQL, MySQL, MariaDB y SQL
# Server mandan en su lugar una marca con sus caracteres, sus bytes y su MD5
# (`.campos_sql_muestra_dbi()`). Sirve para contar distintos y repetidos, y su
# largo es el del texto; de lo demas no dice nada. `.texto_largo()` la reconoce y
# la aparta de los diagnosticos como a cualquier texto largo.
#
# Se lee como una frase, y sin puntuacion: donde un hallazgo cita el valor -"el
# mas frecuente es"- dice lo que es, y no tiene la forma de un identificador, de
# una lista ni de un numero.
.MARCA_TEXTO_SIN_LEER <- c("texto de ", " caracteres y ", " bytes sin leer md5 ")

# La pregunta barata, la unica que paga una columna sin ninguna.
.puede_haber_marca <- function(textos) {
  any(startsWith(textos, .MARCA_TEXTO_SIN_LEER[[1L]]), na.rm = TRUE)
}

.extraer_textos_largos_dbi <- function(valores) {
  valores <- as.character(valores)
  n <- length(valores)
  salida <- list(es_largo = rep(FALSE, n), caracteres = rep(NA_real_, n),
                 bytes = rep(NA_real_, n))
  candidatos <- which(startsWith(valores, .MARCA_TEXTO_SIN_LEER[[1L]]))
  if (!length(candidatos)) return(salida)
  forma <- paste0(
    "^", .MARCA_TEXTO_SIN_LEER[[1L]], "([0-9]+)", .MARCA_TEXTO_SIN_LEER[[2L]],
    "([0-9]+)", .MARCA_TEXTO_SIN_LEER[[3L]], "[0-9A-Fa-f]{32}$"
  )
  candidatos <- candidatos[
    grepl(forma, valores[candidatos], perl = TRUE, useBytes = TRUE)
  ]
  salida$es_largo[candidatos] <- TRUE
  leer <- function(cual) {
    as.numeric(sub(forma, cual, valores[candidatos], perl = TRUE, useBytes = TRUE))
  }
  salida$caracteres[candidatos] <- leer("\\1")
  salida$bytes[candidatos] <- leer("\\2")
  salida
}

# Como se cita un texto que no llego: lo que mide, sin el resumen de su contenido.
.citar_texto_sin_leer <- function(valor) {
  valor <- as.character(valor)
  sin_leer <- which(.extraer_textos_largos_dbi(valor)$es_largo)
  valor[sin_leer] <- sub(
    " bytes sin leer md5 [0-9A-Fa-f]{32}$", " bytes, sin leer", valor[sin_leer],
    perl = TRUE, useBytes = TRUE
  )
  valor
}

.columnas_con_textos_sin_leer <- function(datos, columnas) {
  columnas <- intersect(as.character(columnas), names(datos))
  columnas[vapply(columnas, function(columna) {
    any(.extraer_textos_largos_dbi(datos[[columna]])$es_largo)
  }, logical(1L))]
}

# El largo de cada texto, que en uno que no llego es el que dice su marca.
.largos_de_textos <- function(x) {
  largos <- .nchar_texto_seguro(as.character(x))
  marcas <- .extraer_textos_largos_dbi(x)
  # Sin marcas sigue siendo un entero, como lo da `nchar()`.
  if (any(marcas$es_largo)) {
    largos[marcas$es_largo] <- marcas$caracteres[marcas$es_largo]
  }
  largos
}

.resumen_longitud_con_marcas <- function(x) {
  largos <- .largos_de_textos(x)
  largos <- largos[!is.na(largos)]
  c(minimo = min(largos), maximo = max(largos), media = mean(largos),
    n_resumidas = length(largos))
}

# La moda de una columna donde el valor mas frecuente no llego. Su frecuencia si
# se sabe, porque la marca distingue un texto de otro.
.MOTIVO_MODA_TEXTO_SIN_LEER <- paste(
  "La moda no se publica: el valor m\u00e1s frecuente supera",
  "`max_largo_valor_vocabulario` y el motor mand\u00f3 su largo y un resumen, no",
  "su contenido; `frecuencia_moda` s\u00ed es la suya."
)
.REMEDIO_MODA_TEXTO_SIN_LEER <- paste(
  "Subir `max_largo_valor_vocabulario`, o usar `Inf`, para leer esos textos",
  "enteros."
)

.modas_sin_leer <- function(columnas) {
  if (!nrow(columnas)) return(integer())
  which(.extraer_textos_largos_dbi(columnas$moda)$es_largo)
}

# Sin repetidos no hay moda que callar.
.cobertura_moda_sin_leer <- function(columnas) {
  filas <- .modas_sin_leer(columnas)
  filas <- filas[columnas$frecuencia_moda[filas] > 1]
  if (!length(filas)) return(NULL)
  do.call(rbind, lapply(as.character(columnas$columna[filas]), function(columna) {
    .nuevo_diagnostico_no_evaluado(
      "moda", columna, .MOTIVO_MODA_TEXTO_SIN_LEER, .REMEDIO_MODA_TEXTO_SIN_LEER,
      columnas = columna
    )
  }))
}

# Bytes que se miran por columna en las preguntas que cuestan: alrededor de dos
# segundos cada una. Las demas cuestan milesimas por megabyte.
.BYTES_MIRAR_TEXTO_LARGO <- c(codificacion = 4e6, mayusculas = 2e7, patrones = 1e7)

# Los patrones de los valores cortados que se registran: los que no pasan ese
# largo, y hasta esa cantidad. El de un documento arrastra su puntuacion y no
# se parece al de ningun valor corto.
.MAX_LARGO_PATRON_CORTADO <- 100L
.MAX_PATRONES_CORTADOS <- 50L

# De los que no se escriben queda la huella, para saber si cambiaron: la del
# patron entero o, si leerlo entero no vale el trabajo, la de su comienzo. Los
# textos con el mismo patron tienen el mismo comienzo, asi que cuantas filas
# comparten uno es lo mas que puede tener cualquier patron que empiece asi. El
# de un comienzo que junta menos que este peso no se lee entero.
.SIMBOLOS_COMIENZO_PATRON <- 90L
.MIN_PESO_PATRON_OCULTO <- 0.01

# Los diagnosticos que miran valor por valor, o una pareja de valores: lo que
# encuentran entre los que entraron esta, con o sin los largos. El corte los
# puede esconder o dejar cortos en la cuenta, no inventar.
.DIAGNOSTICOS_POR_VALOR <- c(
  "espacios_sobrantes", "controles_invisibles", "entidades_html",
  "separadores_en_campo", "mayusculas_inconsistentes", "codificacion_rota",
  "normalizacion_unicode"
)

# Lo que sale de clasificar una columna como dato personal: el hallazgo, los que
# dependen de que tipo sea y el que se retira si los valores verifican.
.DIAGNOSTICOS_DE_DATO_PERSONAL <- c(
  "dato_personal_posible", "digito_verificador_invalido",
  "fecha_nacimiento_fuera_rango", "fecha_fallecimiento_fuera_rango",
  "largo_codigo_inconsistente"
)

# La tabla para clasificar los datos personales. Los textos largos entran todos,
# que es lo que decide si la columna se protege, pero no enteros: un valor es un
# correo, un documento o una fecha por su forma de punta a punta, sin los
# espacios del borde, y esas formas son cortas. Un correo con diez mil espacios
# detras es el correo; de un documento de paginas alcanzan el comienzo y el final,
# que ya no son ninguna de ellas. Lo que haya adentro no cuenta, como en un texto
# corto: la columna se protege si sus valores son personales, no si los mencionan.
.datos_para_clasificar <- function(datos, datos_texto_caro, resultados) {
  for (i in seq_along(resultados)) {
    largo <- resultados[[i]]$texto_largo
    if (!isTRUE(largo$n_valores > 0L)) next
    valores <- as.character(datos[[i]])
    # De uno que no llego no hay puntas que mirar.
    valores[largo$sin_leer] <- NA_character_
    valores[largo$mascara] <- .extremos_para_clasificar(valores[largo$mascara])
    datos_texto_caro[[i]] <- valores
  }
  datos_texto_caro
}

# Caracteres de cada punta: entre las dos pasan por mucho el largo de un correo.
.CARACTERES_PUNTA_CLASIFICAR <- 500L

.extremos_para_clasificar <- function(x) {
  x <- .recortar_borde_texto(x)
  n <- .nchar_texto_seguro(x)
  largos <- which(n > 2L * .CARACTERES_PUNTA_CLASIFICAR)
  x[largos] <- paste0(
    substr(x[largos], 1L, .CARACTERES_PUNTA_CLASIFICAR),
    substr(x[largos], n[largos] - .CARACTERES_PUNTA_CLASIFICAR + 1L, n[largos])
  )
  x
}

# Si `f` contesta que si para algun valor, de a lotes y hasta la primera. Pasado
# el tope de bytes no se sabe, y cuenta como que si.
.alguno_de_los_largos <- function(textos, f, tope = Inf, lote = 500L) {
  textos <- textos[!is.na(textos)]
  vistos <- 0
  for (desde in seq.int(1L, by = lote, length.out = ceiling(length(textos) / lote))) {
    if (vistos > tope) return(TRUE)
    bloque <- textos[seq.int(desde, min(desde + lote - 1L, length(textos)))]
    if (any(f(bloque), na.rm = TRUE)) return(TRUE)
    vistos <- vistos + sum(nchar(bloque, type = "bytes"))
  }
  FALSE
}

# Si alguna pareja de valores con al menos uno largo es la misma con la forma
# que da `forma`: la pregunta entera del diagnostico, no una previa.
.pareja_con_un_largo <- function(textos, cortos, forma) {
  formas <- forma(textos)
  anyDuplicated(formas) > 0L || any(formas %in% forma(cortos))
}

# `x`, la columna; `mascara`, los valores que saco el tope; `patrones`, los que
# se formaron sin ellos; `esperado`, si el largo de las cifras no es un desvio
# (`.desvios_patron_raro_detectados()`). Devuelve `puede`, que diagnosticos
# puede cambiar lo que quedo afuera; `completos`, los patrones de la columna con
# esos valores adentro; y `patrones`, los de esos valores con su cuenta. Los dos
# ultimos, `NULL` si no se sabe.
.mirar_textos_largos <- function(x, mascara, patrones, muestra,
                                 distinguir_mayusculas, expandir,
                                 umbral_patron_raro, max_patrones, esperado) {
  # Un valor que no es texto valido no llega aca: no tiene largo que medir, y el
  # diagnostico lo acusa aparte.
  textos <- unique(.texto_analizable(unique(as.character(x[mascara])))$valores)
  textos <- textos[!is.na(textos)]
  cortos <- function() {
    valores <- .texto_analizable(unique(as.character(x[!mascara & !is.na(x)])))$valores
    valores[!is.na(valores)]
  }
  por_bytes <- function(patron) {
    function(v) grepl(patron, v, useBytes = TRUE, perl = TRUE)
  }
  puede <- c(
    controles_invisibles = .alguno_de_los_largos(
      textos, por_bytes(.patron_bytes_control_invisible)
    ),
    separadores_en_campo = .alguno_de_los_largos(
      textos, por_bytes(.patron_bytes_salto_linea)
    ),
    entidades_html = .alguno_de_los_largos(textos, .entidades_html_en_texto),
    codificacion_rota = .alguno_de_los_largos(
      textos, .codificacion_rota_candidata,
      tope = .BYTES_MIRAR_TEXTO_LARGO[["codificacion"]]
    ),
    # Sin `stringi` el diagnostico no corre, y la fila de esa dependencia lo dice.
    normalizacion_unicode = !.stringi_disponible() || .pareja_con_un_largo(
      textos, cortos(), stringi::stri_trans_nfc
    ),
    mayusculas_inconsistentes =
      sum(nchar(textos, type = "bytes")) > .BYTES_MIRAR_TEXTO_LARGO[["mayusculas"]] ||
      .pareja_con_un_largo(textos, cortos(), .normalizacion_minusculas_vector)
  )
  cortados <- .patrones_de_textos_largos(
    x, mascara, muestra, distinguir_mayusculas, expandir
  )
  completos <- .con_patrones_cortados(
    x, mascara, cortados, muestra, distinguir_mayusculas, expandir,
    umbral_patron_raro, max_patrones
  )
  if (!is.null(completos)) {
    attr(completos, "desvios_patron_raro") <- .desvios_patron_raro_detectados(
      completos, esperado, umbral_patron_raro
    )
  }
  # El tope de un campo se busca en la columna entera; lo unico que cambia con
  # los cortados es la proporcion de cada patron, que solo puede descartarlo. Si
  # esa proporcion no se sabe, alcanza con que la busqueda no de nada sin ella.
  detectar <- function(p) {
    .detectar_texto_truncado(
      texto, patrones = p, distinguir_mayusculas = distinguir_mayusculas,
      expandir = expandir
    )
  }
  texto <- .texto_analizable(x)$valores
  puede[["texto_truncado"]] <- if (is.null(completos)) {
    !is.null(detectar(NULL))
  } else !identical(detectar(patrones), detectar(completos))
  list(puede = puede, completos = completos, patrones = cortados)
}

# Lo que el perfil publica de `patron_raro` con estos patrones, escrito por el
# mismo codigo que lo escribe en el perfil: los hallazgos con sus desvios, y los
# motivos por los que el diagnostico se declina o se queda corto. De un motivo se
# compara el texto sin las cifras: que el patron dominante ocupe 0,41 o 0,47 es
# el mismo motivo.
.publicado_patron_raro <- function(patrones, umbral_patron_raro,
                                   umbral_patron_dominante) {
  hallazgos <- character()
  motivos <- character()
  .hallazgos_patron_raro(
    patrones, "", umbral_patron_raro, umbral_patron_dominante,
    agregar = function(h) {
      hallazgos <<- c(hallazgos, paste(h$tipo_hallazgo, h$severidad))
    },
    agregar_cobertura = function(diagnostico, columna, motivo, como) {
      motivos <<- c(motivos, paste(diagnostico, gsub("[0-9]+([.,][0-9]+)*", "#", motivo)))
    }
  )
  list(
    hallazgos = hallazgos, motivos = motivos,
    # Todos, y no los que caben en la evidencia.
    desvios = if (length(hallazgos)) {
      .sort_por_bytes(attr(patrones, "desvios_patron_raro", exact = TRUE))
    }
  )
}

# Si los textos cortados cambian lo que se publica de `patron_raro`. `afuera`, el
# de `.mirar_textos_largos()`; `patrones`, los que se formaron sin ellos.
.largos_cambian_patron_raro <- function(patrones, afuera, umbral_patron_raro,
                                        umbral_patron_dominante) {
  if (is.null(afuera$completos)) return(TRUE)
  publicado <- function(p) {
    .publicado_patron_raro(p, umbral_patron_raro, umbral_patron_dominante)
  }
  ahora <- publicado(afuera$completos)
  # Los mismos patrones raros con mas filas tambien es otro hallazgo.
  !identical(publicado(patrones), ahora) ||
    any(ahora$desvios %in% afuera$patrones$patron)
}

# Los patrones de los valores cortados que entraron en la muestra de patrones,
# con cuantas filas tiene cada uno. `largos`: las filas cuyo patron pasa el tope
# de largo, que ningun patron mas corto puede ser; `otros`: las que no se sabe.
# `ocultos` y `resto`: lo que se sabe de unas y otras (`.patrones_ocultos()`).
.patrones_de_textos_largos <- function(x, mascara, muestra,
                                       distinguir_mayusculas, expandir) {
  if (length(x) > .validar_muestra(muestra) &&
      is.null(.indices_precalculados_muestra(muestra, length(x)))) return(NULL)
  filas <- .muestrear_vector(seq_along(x), muestra)$valores
  valores <- .texto_analizable(.texto_publicable(
    as.character(x[filas[mascara[filas]]])
  ))$valores
  valores <- valores[!is.na(valores)]
  unicos <- unique(valores)
  cuentas <- tabulate(match(valores, unicos), nbins = length(unicos))
  generalizar <- function(v) .generalizar_a_patron(v, distinguir_mayusculas, expandir)
  # El patron del comienzo es el comienzo del patron: si ya paso el tope, el
  # entero tambien, y no hace falta leer el resto del documento para saber que no
  # se escribe. El ultimo simbolo puede ser distinto, porque la corrida sigue.
  comienzo <- generalizar(substr(unicos, 1L, 4L * .MAX_LARGO_PATRON_CORTADO))
  pasa <- nchar(comienzo, type = "chars") > .MAX_LARGO_PATRON_CORTADO + 1L
  comienzo[!pasa] <- NA_character_
  comienzo <- substr(.texto_publicable(comienzo), 1L, .SIMBOLOS_COMIENZO_PATRON)
  bytes <- as.numeric(nchar(unicos, type = "bytes"))
  patron <- rep(NA_character_, length(unicos))
  # Lo que entra en el trabajo que queda, en este orden.
  leer <- function(cuales, disponible) cuales[cumsum(bytes[cuales]) <= disponible]
  faltan <- leer(which(!pasa), .BYTES_MIRAR_TEXTO_LARGO[["patrones"]])
  # Un comienzo que comparten pocas filas no puede ser el de un patron que pese.
  de_comienzo <- match(comienzo, unique(comienzo[pasa]))
  peso <- rep(0, length(unicos))
  if (any(pasa)) {
    peso[pasa] <- rowsum(as.numeric(cuentas[pasa]), de_comienzo[pasa])[
      as.character(de_comienzo[pasa]), 1L
    ]
  }
  presentes <- sum(!is.na(x[filas]))
  pesan <- which(pasa & peso >= .MIN_PESO_PATRON_OCULTO * presentes)
  faltan <- c(faltan, leer(
    pesan[.orden_por_bytes(-peso[pesan])],
    .BYTES_MIRAR_TEXTO_LARGO[["patrones"]] - sum(bytes[faltan])
  ))
  if (length(faltan)) {
    patron[faltan] <- .texto_publicable(generalizar(unicos[faltan]))
    pasa[faltan] <- nchar(patron[faltan], type = "chars") > .MAX_LARGO_PATRON_CORTADO
  }
  se_escriben <- !is.na(patron) & !pasa
  formas <- unique(patron[se_escriben])
  por_forma <- if (length(formas)) {
    as.integer(rowsum(cuentas[se_escriben], match(patron[se_escriben], formas))[, 1L])
  } else integer()
  quedan <- if (length(formas)) {
    utils::head(.orden_por_bytes(-por_forma, formas), .MAX_PATRONES_CORTADOS)
  } else integer()
  escritos <- se_escriben & patron %in% formas[quedan]
  c(
    list(
      patron = formas[quedan], n = por_forma[quedan],
      largos = as.integer(sum(cuentas[pasa])),
      otros = as.integer(sum(cuentas) - sum(cuentas[pasa]) - sum(por_forma[quedan])),
      total = as.integer(sum(cuentas))
    ),
    .patrones_ocultos(patron[!escritos], comienzo[!escritos], cuentas[!escritos])
  )
}

# Lo que se guarda de los patrones que no se escriben. `ocultos`, una fila por
# patron: la huella del entero, o `NA` si no se leyo; la de su comienzo, o `NA`
# si tampoco se sabe, y cuantas filas lo tienen -con el entero en `NA`, cuantas
# comparten lo que se sabe, que es lo mas que puede tener uno solo-. `resto`: lo
# mas que puede tener uno que no entro en la lista.
.patrones_ocultos <- function(patron, comienzo, cuentas) {
  sabido <- !is.na(patron)
  comienzo[sabido] <- substr(patron[sabido], 1L, .SIMBOLOS_COMIENZO_PATRON)
  clave <- ifelse(sabido, paste0("e", .clave_bytes(patron)),
                  paste0("c", .clave_bytes(comienzo)))
  claves <- unique(clave)
  if (!length(claves)) return(list(ocultos = .ocultos_vacios(), resto = 0L))
  n <- as.integer(rowsum(cuentas, match(clave, claves))[, 1L])
  orden <- .orden_por_bytes(-n, claves)
  quedan <- utils::head(orden, .MAX_PATRONES_CORTADOS)
  primera <- match(claves[quedan], clave)
  list(
    ocultos = data.frame(
      comienzo = .huella_patron(comienzo[primera]),
      entero = .huella_patron(patron[primera]), n = n[quedan],
      arroba = grepl("@", paste(comienzo[primera], patron[primera]), fixed = TRUE,
                     useBytes = TRUE),
      stringsAsFactors = FALSE
    ),
    resto = max(0L, n[setdiff(orden, quedan)])
  )
}

.ocultos_vacios <- function() {
  data.frame(comienzo = character(), entero = character(), n = integer(),
             arroba = logical(), stringsAsFactors = FALSE)
}

.huella_patron <- function(patron) {
  huella <- rep(NA_character_, length(patron))
  sabidos <- !is.na(patron)
  if (any(sabidos)) huella[sabidos] <- .md5_textos(.clave_bytes(patron[sabidos]))
  huella
}

# Los patrones de la columna con los valores cortados adentro, si se sabe el de
# cada uno: un patron generalizado es su propio patron, asi que alcanza con
# poner el de cada valor en su lugar. `NULL` si alguno no se sabe.
.con_patrones_cortados <- function(x, mascara, cortados, muestra,
                                   distinguir_mayusculas, expandir,
                                   umbral_patron_raro, max_patrones) {
  if (is.null(cortados) || cortados$largos > 0L || cortados$otros > 0L) return(NULL)
  generalizar <- function(v) .generalizar_a_patron(v, distinguir_mayusculas, expandir)
  texto <- as.character(x)
  unicos <- unique(texto[mascara])
  en_su_lugar <- generalizar(.texto_analizable(.texto_publicable(unicos))$valores)
  if (!identical(generalizar(en_su_lugar), en_su_lugar)) return(NULL)
  texto[mascara] <- en_su_lugar[match(texto[mascara], unicos)]
  descubrir_patrones(
    texto, distinguir_mayusculas = distinguir_mayusculas, expandir = expandir,
    max_patrones = max_patrones, muestra = muestra,
    umbral_raro = umbral_patron_raro, proteger_datos_personales = FALSE
  )
}

# Lo que decide el corte de los textos largos en un diagnostico de la columna,
# para la fila de cobertura. `afuera`: lo que dice `.mirar_textos_largos()`;
# `NULL` si los valores no llegaron, que es no saber nada. La fila del texto
# largo lleva los patrones y lo que no tiene fila propia entre `dependientes`.
.corte_texto_largo <- function(diagnostico, columna, afuera = NULL,
                               dependientes = character()) {
  # Lo que no esta contestado con un `FALSE` puede estar.
  no_pueden <- names(afuera$puede)[afuera$puede %in% FALSE]
  puede <- function(tipos) setdiff(tipos, no_pueden)
  por_valor <- function(tipos) {
    tipos <- puede(tipos)
    # De un valor que no llego no se sabe ni si es texto valido.
    if (is.null(afuera) && "codificacion_rota" %in% tipos) {
      tipos <- c(tipos, "codificacion_invalida")
    }
    if (length(tipos)) list(.alcance_corte(tipos, columna, si = c("falta", "cambia")))
  }
  entero <- function(tipos) if (length(tipos)) list(.alcance_corte(tipos, columna))
  decide <- if (identical(diagnostico, "texto_largo_no_evaluado")) {
    sin_fila <- setdiff(.DIAGNOSTICOS_POR_VALOR, c(dependientes, "espacios_sobrantes"))
    c(entero(c(if (is.null(afuera$patrones)) "patron", puede("texto_truncado"))),
      por_valor(sin_fila))
  } else if (diagnostico %in% .DIAGNOSTICOS_POR_VALOR) {
    por_valor(diagnostico)
  } else if (identical(diagnostico, "dato_personal_posible")) {
    entero(.DIAGNOSTICOS_DE_DATO_PERSONAL)
  } else if (startsWith(diagnostico, "duplicados_")) {
    # Todos salen de una sola comparacion de filas, y se publican en las
    # columnas que se compararon o en la del bloqueo.
    list(.alcance_corte(.ARGUMENTOS_PERFIL_DERIVA$duplicados_aproximados$hallazgos))
  } else entero(puede(diagnostico))
  corte <- .corte_cobertura(decide = if (is.null(decide)) list() else decide)
  if (identical(diagnostico, "texto_largo_no_evaluado")) {
    corte$patrones <- afuera$patrones
    corte$patrones$ocultos$arroba <- NULL
  }
  # Las filas que no estan en el denominador del hallazgo.
  if (identical(diagnostico, "patron_raro")) corte$fuera <- afuera$patrones$total
  corte
}

# Los patrones de los textos cortados sin los que traen una arroba, que son los
# que muestran la forma de un correo adentro de otro texto: quedan como no
# sabidos. La columna se protege si sus valores son correos, no si los mencionan.
.sin_patrones_de_correo <- function(patrones) {
  con_arroba <- grepl("@", patrones$patron, fixed = TRUE, useBytes = TRUE)
  patrones$otros <- as.integer(patrones$otros + sum(patrones$n[con_arroba]))
  # Su huella tampoco: de ellos queda cuantas filas son.
  ocultos <- patrones$ocultos
  ocultos[ocultos$arroba, c("comienzo", "entero")] <- NA_character_
  patrones$ocultos <- rbind(ocultos, data.frame(
    comienzo = rep(NA_character_, sum(con_arroba)),
    entero = rep(NA_character_, sum(con_arroba)),
    n = patrones$n[con_arroba], arroba = rep(TRUE, sum(con_arroba)),
    stringsAsFactors = FALSE
  ))
  patrones$patron <- patrones$patron[!con_arroba]
  patrones$n <- patrones$n[!con_arroba]
  patrones
}

# La cobertura de las columnas protegidas sin nada que dependa de los valores:
# cada corte dice que puede haber escondido todo lo suyo. Que el texto largo de
# una protegida tenga una entidad HTML o un salto de linea es un dato de ese
# texto.
.cobertura_sin_distinguir <- function(cobertura, filas) {
  operativas <- .nombres_para_operar(as.character(cobertura$columna))
  de_largos <- as.character(cobertura$dependencia) %in% "texto_largo_no_evaluado"
  for (i in which(filas)) {
    corte <- .corte_de_cobertura(cobertura, i)
    if (is.null(corte)) next
    diagnostico <- as.character(cobertura$diagnostico[[i]])
    columna <- as.character(cobertura$columna[[i]])
    corte <- if (identical(diagnostico, "texto_largo_no_evaluado") || de_largos[[i]]) {
      .corte_texto_largo(diagnostico, columna, dependientes = as.character(
        cobertura$diagnostico[de_largos & operativas == operativas[[i]]]
      ))
    } else if (identical(as.character(cobertura$dependencia[[i]]),
                         "max_proporcion_grupo_vocabulario")) {
      .corte_grupo_mayor(columna)
    } else corte
    cobertura$columnas[[i]] <- .con_corte_cobertura(cobertura$columnas[[i]], corte)
  }
  cobertura
}
