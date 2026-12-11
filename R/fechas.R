.preparar_fecha_parseo <- function(x, formato) {
  if (!grepl("%z", formato, fixed = TRUE, useBytes = TRUE)) return(x)
  x <- sub("Z$", "+0000", x, perl = TRUE)
  sub("([+-][0-9]{2}):([0-9]{2})$", "\\1\\2", x, perl = TRUE)
}

# RFC 3339 (seccion 5.6) admite `t` y `z` en minuscula por `T` y `Z`, y la tabla
# de formatos -y `strptime()`- solo las conocen en mayuscula: una columna de
# instantes de una API con `z` salia `identificador`, sin rango, mientras la
# misma con `Z` era `fecha-hora`. Se suben las dos letras solo en un texto que
# ya tiene la forma entera de una fecha-hora -digitos, separadores, la hora y,
# si esta, la zona-, que es ASCII: ninguna otra escritura cambia. Lo llaman,
# una vez por columna, la deteccion y la lectura de las fechas, y la validez de
# un formato cuando quien la llama no lo hizo -la conversion de `aplicar()`-.
.designadores_fecha_hora_mayuscula <- function(x) {
  if (!length(x)) return(x)
  minuscula <- !is.na(x) & (
    grepl("t", x, fixed = TRUE, useBytes = TRUE) |
      grepl("z", x, fixed = TRUE, useBytes = TRUE)
  )
  if (!any(minuscula)) return(x)
  candidatos <- minuscula
  candidatos[minuscula] <- grepl(
    paste0(
      "^[0-9][0-9./-]*[0-9][Tt ][0-9]{2}:[0-9]{2}",
      "(?::[0-9]{2}(?:[.][0-9]+)?)?(?:[Zz]|[+-][0-9]{2}:[0-9]{2})?$"
    ),
    x[minuscula], perl = TRUE, useBytes = TRUE
  )
  if (!any(candidatos)) return(x)
  y <- x[candidatos]
  y <- sub("^([0-9][0-9./-]*[0-9])t", "\\1T", y, perl = TRUE)
  y <- sub("z$", "Z", y, perl = TRUE)
  x[candidatos] <- y
  x
}

.es_fecha_valida <- function(x, formato, expresion, granularidad = "dia",
                             designadores = TRUE, solo_forma = FALSE,
                             segundos_intercalares = FALSE) {
  # Declarado, y solo lo legible: un texto que no es UTF-8 valido no es una
  # fecha en ninguna sesion, y bajo un locale UTF-8 hacia abortar el `grepl()`.
  x <- .declarar_utf8_valido(as.character(x))
  # `designadores = FALSE` cuando quien llama ya subio la `t` y la `z` de la
  # columna entera: la deteccion prueba decenas de formatos sobre los mismos
  # valores y no tiene por que repetir la pasada en cada uno.
  if (isTRUE(designadores) &&
      grepl("T%H", formato, fixed = TRUE, useBytes = TRUE)) {
    x <- .designadores_fecha_hora_mayuscula(x)
  }
  legibles <- !is.na(x) & (Encoding(x) == "latin1" | validUTF8(x))
  coincide <- rep(FALSE, length(x))
  # Sin nada legible no se llama a `grepl()`: en Windows cada llamada con
  # `perl = TRUE` cuesta unos 47 us aunque el vector este vacio, y `perfilar()`
  # probaba asi 147 formatos por columna sobre vectores vacios.
  if (any(legibles)) {
    coincide[legibles] <- grepl(expresion, x[legibles], perl = TRUE)
  }
  # `solo_forma`: cuales valores tienen la forma del formato, sin decidir si
  # existen en el calendario. Lo usa el diagnostico de fechas imposibles.
  if (isTRUE(solo_forma)) return(coincide)
  valido <- rep(FALSE, length(x))
  if (any(coincide)) {
    valores <- x[coincide]
    if (identical(granularidad, "mes")) {
      separador <- if (grepl("-", formato, fixed = TRUE, useBytes = TRUE)) "-" else "/"
      partes <- do.call(rbind, strsplit(valores, separador, fixed = TRUE))
      anios <- if (startsWith(formato, "%Y")) {
        suppressWarnings(as.integer(partes[, 1L]))
      } else {
        suppressWarnings(as.integer(partes[, 2L]))
      }
      meses <- if (startsWith(formato, "%Y")) {
        suppressWarnings(as.integer(partes[, 2L]))
      } else {
        suppressWarnings(as.integer(partes[, 1L]))
      }
      valido_convertido <- !is.na(anios) & !is.na(meses) &
        anios >= 1800L & anios <= 2100L & meses >= 1L & meses <= 12L
    } else {
      preparados <- .preparar_fecha_parseo(valores, formato)
      # `strptime()` avisa en ingles sobre un huso fuera de +/-14:00 y devuelve
      # NA: el aviso salia crudo de `perfilar()`, sin nombrar la columna. El NA
      # ya dice que el valor no es una fecha.
      convertido <- suppressWarnings(.strptime_utc(preparados, formato))
      valido_convertido <- !is.na(convertido)
      # El segundo 60 es el intercalar de ISO 8601 y solo existe a las 23:59.
      # `strptime()` lo devuelve como 60 y lo normaliza al minuto siguiente;
      # `POSIXct` no puede guardarlo sin cambiarlo. Se acepta como escritura
      # valida y no se acusa, pero no se publica convertido. Cualquier otro
      # segundo mayor que 59 sigue siendo invalido. La deteccion de formatos
      # mira la forma dominante y no acepta el intercalar: un valor raro no
      # convierte la columna en otro formato. Solo el diagnostico de fechas
      # imposibles lo pide.
      if (grepl("%S", formato, fixed = TRUE, useBytes = TRUE) || grepl("%T", formato, fixed = TRUE, useBytes = TRUE)) {
        segundos <- suppressWarnings(as.numeric(convertido$sec))
        valido_convertido <- valido_convertido &
          !is.na(segundos) & segundos < 60
        if (isTRUE(segundos_intercalares)) {
          intercalar <- which(!is.na(segundos) & segundos >= 60 & segundos < 61)
          if (length(intercalar)) {
            hora_minuto <- sub(
              "^.*[ T]([0-9]{2}):([0-9]{2}):.*$", "\\1:\\2",
              valores[intercalar], perl = TRUE
            )
            ok <- !is.na(hora_minuto) & hora_minuto == "23:59"
            valido_convertido[intercalar[ok]] <- TRUE
          }
        }
      }
      # La hora 24 es el mismo caso: `strptime()` acepta `24:00` y lo normaliza
      # a la medianoche del dia siguiente, y `2024-01-31 24:00` se publicaba
      # como el 1 de febrero. ISO 8601 la admite como fin del dia, pero el
      # paquete no publica una fecha civil que nadie escribio. Ya normalizado,
      # `convertido$hour` dice 0: la hora se lee del texto, los dos digitos
      # antes del primer `:` -la parte de fecha no tiene ninguno-.
      if (grepl("%H", formato, fixed = TRUE, useBytes = TRUE)) {
        horas <- suppressWarnings(as.integer(
          sub("^[^:]*([0-9]{2}):.*$", "\\1", valores, perl = TRUE)
        ))
        valido_convertido <- valido_convertido & !is.na(horas) & horas < 24L
      }
      if (startsWith(formato, "%Y%m%d")) {
        anios <- suppressWarnings(as.integer(substr(valores, 1L, 4L)))
        valido_convertido <- valido_convertido &
          anios >= 1800L & anios <= 2100L
      }
    }
    valido[coincide] <- valido_convertido
  }
  valido
}

.construir_especificaciones_fecha <- function() {
  bases <- data.frame(
    formato = c(
      "%Y-%m", "%m/%Y", "%Y/%m",
      "%Y-%m-%d", "%d/%m/%Y", "%m/%d/%Y", "%d-%m-%Y",
      "%m-%d-%Y", "%Y/%m/%d", "%d.%m.%Y", "%m.%d.%Y",
      "%Y%m%d", "%d/%m/%y", "%m/%d/%y", "%d-%m-%y",
      "%m-%d-%y", "%d.%m.%y", "%m.%d.%y", "%y-%m-%d"
    ),
    expresion = c(
      "[0-9]{4}-[0-9]{1,2}",
      "[0-9]{1,2}/[0-9]{4}",
      "[0-9]{4}/[0-9]{1,2}",
      "[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}",
      "[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}",
      "[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}",
      "[0-9]{1,2}-[0-9]{1,2}-[0-9]{4}",
      "[0-9]{1,2}-[0-9]{1,2}-[0-9]{4}",
      "[0-9]{4}/[0-9]{1,2}/[0-9]{1,2}",
      "[0-9]{1,2}\\.[0-9]{1,2}\\.[0-9]{4}",
      "[0-9]{1,2}\\.[0-9]{1,2}\\.[0-9]{4}",
      "[0-9]{8}",
      "[0-9]{1,2}/[0-9]{1,2}/[0-9]{2}",
      "[0-9]{1,2}/[0-9]{1,2}/[0-9]{2}",
      "[0-9]{1,2}-[0-9]{1,2}-[0-9]{2}",
      "[0-9]{1,2}-[0-9]{1,2}-[0-9]{2}",
      "[0-9]{1,2}\\.[0-9]{1,2}\\.[0-9]{2}",
      "[0-9]{1,2}\\.[0-9]{1,2}\\.[0-9]{2}",
      "[0-9]{2}-[0-9]{1,2}-[0-9]{1,2}"
    ),
    # `%y-%m-%d` va en el grupo de `%d-%m-%y` y `%m-%d-%y`: con guion y dos
    # cifras en cada parte, `01-02-03` es UNA escritura con tres lecturas. Fuera
    # del grupo contaba como una representacion aparte -`formatos_fecha_mixtos`,
    # severidad error, sobre una columna homogenea- y publicaba
    # `n_inequivocos = n` para valores que los otros dos formatos leen igual.
    grupo_base = c(
      "", "", "",
      "", "barra4", "barra4", "guion4", "guion4", "", "punto4",
      "punto4", "", "barra2", "barra2", "guion2", "guion2",
      "punto2", "punto2", "guion2"
    ),
    anio_dos_digitos = c(rep(FALSE, 12L), rep(TRUE, 7L)),
    granularidad = c(rep("mes", 3L), rep("dia", 16L)),
    stringsAsFactors = FALSE
  )
  sufijos <- data.frame(
    formato = c(
      "", " %H:%M", " %H:%M:%S", " %H:%M:%OS",
      "T%H:%M", "T%H:%M:%S", "T%H:%M:%OS",
      "T%H:%M:%S%z", "T%H:%M:%OS%z"
    ),
    expresion = c(
      "", " [0-9]{2}:[0-9]{2}", " [0-9]{2}:[0-9]{2}:[0-9]{2}",
      " [0-9]{2}:[0-9]{2}:[0-9]{2}\\.[0-9]+",
      "T[0-9]{2}:[0-9]{2}", "T[0-9]{2}:[0-9]{2}:[0-9]{2}",
      "T[0-9]{2}:[0-9]{2}:[0-9]{2}\\.[0-9]+",
      "T[0-9]{2}:[0-9]{2}:[0-9]{2}(?:Z|[+-][0-9]{2}:[0-9]{2})",
      "T[0-9]{2}:[0-9]{2}:[0-9]{2}\\.[0-9]+(?:Z|[+-][0-9]{2}:[0-9]{2})"
    ),
    stringsAsFactors = FALSE
  )

  resultado <- list()
  k <- 0L
  for (i in seq_len(nrow(bases))) {
    sufijos_aplicables <- if (identical(bases$granularidad[[i]], "mes")) {
      1L
    } else {
      seq_len(nrow(sufijos))
    }
    for (j in sufijos_aplicables) {
      k <- k + 1L
      resultado[[k]] <- data.frame(
        formato = paste0(bases$formato[[i]], sufijos$formato[[j]]),
        expresion = paste0("^", bases$expresion[[i]], sufijos$expresion[[j]], "$"),
        ambiguo = nzchar(bases$grupo_base[[i]]),
        anio_dos_digitos = bases$anio_dos_digitos[[i]],
        grupo_ambiguo = if (nzchar(bases$grupo_base[[i]])) {
          paste0(bases$grupo_base[[i]], "-", j)
        } else {
          ""
        },
        granularidad = bases$granularidad[[i]],
        stringsAsFactors = FALSE
      )
    }
  }
  do.call(rbind, resultado)
}

# La tabla no depende de nada: se arma una vez, al instalar el paquete. Armada
# en cada llamada eran 147 `data.frame()` y un `rbind` por columna y por
# contexto, y se llevaba el 40 % de `analizar()` sobre una tabla de 13 filas.
.especificaciones_fecha_tabla <- .construir_especificaciones_fecha()

.especificaciones_fecha <- function() .especificaciones_fecha_tabla

# Los caracteres que una expresion de la tabla exige en todo valor que case con
# ella: lo que queda al sacar las clases (`[0-9]{4}`, `[+-]`), los grupos con
# alternativas (`(?:Z|...)`) y las anclas, con el punto escapado leido como
# punto. Sirve para descartar sin probarlo un formato que no puede casar: si
# ningun valor de la columna tiene `/`, ningun `%d/%m/%Y` va a casar, y su
# mascara es toda FALSE sin pasar por `.es_fecha_valida()`.
#
# Tiene que ser una condicion necesaria, nunca de mas: ante cualquier cosa que
# no sepa leer -un punto sin escapar, un cuantificador sobre un literal, un
# parentesis que quedo- no exige nada, y el formato se prueba como siempre.
.literales_exigidos_fecha <- function(expresion) {
  vapply(expresion, function(e) {
    x <- gsub("\\(\\?:[^()]*\\)([?*+]|\\{[0-9,]+\\})?", "", e, perl = TRUE)
    x <- gsub("\\[[^]]*\\]([?*+]|\\{[0-9,]+\\})?", "", x, perl = TRUE)
    x <- sub("^\\^", "", x, perl = TRUE)
    x <- sub("\\$$", "", x, perl = TRUE)
    x <- gsub("\\.", "\001", x, fixed = TRUE)
    if (grepl("[][(){}|?*+\\\\^$.]", x, perl = TRUE)) return("")
    x <- gsub("\001", ".", x, fixed = TRUE)
    # Un conjunto de caracteres en el orden de sus bytes, sin `sort()`: el de base
    # ordena con el locale, y esto corre al instalar, antes que `.sort_por_bytes()`.
    caracteres <- unique(strsplit(x, "", fixed = TRUE)[[1L]])
    ascii <- strsplit(rawToChar(as.raw(1:127)), "", fixed = TRUE)[[1L]]
    paste(c(intersect(ascii, caracteres), setdiff(caracteres, ascii)), collapse = "")
  }, character(1L), USE.NAMES = FALSE)
}

# Se calcula al instalar, junto con la tabla, y se usa solo si la tabla que se
# recibe es esta: si no, se calcula al vuelo.
.literales_especificaciones_fecha_tabla <- list(
  expresion = .especificaciones_fecha_tabla$expresion,
  literales = .literales_exigidos_fecha(.especificaciones_fecha_tabla$expresion)
)

# Que formatos de la tabla pueden casar con algun valor, por los caracteres que
# exigen. Una mascara descartada aca es la misma que `.es_fecha_valida()`
# devolveria: ningun valor casa con la expresion, todo FALSE.
.formatos_fecha_posibles <- function(valores, especificaciones) {
  tabla <- .literales_especificaciones_fecha_tabla
  literales <- if (identical(especificaciones$expresion, tabla$expresion)) {
    tabla$literales
  } else {
    .literales_exigidos_fecha(especificaciones$expresion)
  }
  exigidos <- strsplit(literales, "", fixed = TRUE)
  caracteres <- unique(unlist(exigidos, use.names = FALSE))
  # `useBytes`: los caracteres exigidos son ASCII, y asi un texto que no sea
  # UTF-8 valido no hace abortar la busqueda. Contarlo presente solo hace que
  # se pruebe un formato de mas, nunca de menos.
  presentes <- caracteres[vapply(caracteres, function(caracter) {
    any(grepl(caracter, valores, fixed = TRUE, useBytes = TRUE), na.rm = TRUE)
  }, logical(1L), USE.NAMES = FALSE)]
  vapply(exigidos, function(l) all(l %in% presentes), logical(1L))
}

.meses_fecha_lupa <- c(
  enero = 1L, ene = 1L, january = 1L, jan = 1L,
  febrero = 2L, feb = 2L, february = 2L,
  marzo = 3L, mar = 3L, march = 3L,
  abril = 4L, abr = 4L, april = 4L, apr = 4L,
  mayo = 5L, may = 5L,
  junio = 6L, jun = 6L, june = 6L,
  julio = 7L, jul = 7L, july = 7L,
  agosto = 8L, ago = 8L, august = 8L, aug = 8L,
  septiembre = 9L, sep = 9L, sept = 9L, september = 9L,
  setiembre = 9L, set = 9L,
  octubre = 10L, oct = 10L, october = 10L,
  noviembre = 11L, nov = 11L, november = 11L,
  diciembre = 12L, dic = 12L, december = 12L, dec = 12L
)

.meses_fecha_regex <- paste(names(.meses_fecha_lupa), collapse = "|")

.fecha_mes_valida <- function(dia, mes, anio, dos_digitos) {
  anio_comprobacion <- ifelse(dos_digitos, 2000L + anio, anio)
  texto <- sprintf("%04d-%02d-%02d", anio_comprobacion, mes, dia)
  convertido <- as.Date(texto, format = "%Y-%m-%d")
  en_rango <- anio_comprobacion >= 1800L & anio_comprobacion <= 2100L
  !is.na(convertido) & en_rango & format(convertido, "%Y-%m-%d") == texto
}

.detectar_meses_regexec <- function(expresion, texto) {
  regexec(expresion, texto, perl = TRUE)
}

.detectar_meses_texto <- function(valores) {
  .parsear_meses_texto(valores, solo_forma = FALSE)
}

# `solo_forma = TRUE` devuelve tambien la forma de los valores que no existen en
# el calendario: el diagnostico de fechas imposibles necesita saber que
# `30 de febrero de 2022` esta escrito como fecha aunque no sea una fecha. La
# deteccion de formatos usa la forma estricta: un valor imposible no convierte
# la columna en fecha por si solo.
.parsear_meses_texto <- function(valores, solo_forma = FALSE) {
  n <- length(valores)
  formatos <- rep("", n)
  dias <- rep(NA_integer_, n)
  meses <- rep(NA_integer_, n)
  anios <- rep(NA_integer_, n)
  dos_digitos <- rep(FALSE, n)
  validos <- rep(FALSE, n)
  formados <- rep(FALSE, n)
  nombres_mes <- rep(NA_character_, n)
  patrones <- list(
    list(
      expresion = paste0(
        "^([0-9]{1,2})[[:space:]]+de[[:space:]]+(",
        .meses_fecha_regex,
        ")[[:space:]]+de[[:space:]]+([0-9]{2}|[0-9]{4})$"
      ),
      formato = "de"
    ),
    list(
      expresion = paste0(
        "^([0-9]{1,2})[-[:space:]](", .meses_fecha_regex,
        ")[-[:space:]]([0-9]{2}|[0-9]{4})$"
      ),
      formato = "separado"
    ),
    list(
      expresion = paste0(
        "^(", .meses_fecha_regex,")[[:space:]]+([0-9]{1,2})",
        "(?:,)?[[:space:]]+([0-9]{2}|[0-9]{4})$"
      ),
      formato = "ingles"
    ),
    list(
      expresion = paste0(
        "^(", .meses_fecha_regex,")[[:space:]]+([0-9]{4})$"
      ),
      formato = "mes_anio"
    )
  )
  texto_original <- .recortar_borde_texto(as.character(valores))
  # La fecha debe empezar por un día o por el nombre del mes. Además de
  # expresar la estructura completa, esta guarda evita cuatro pasadas de
  # expresiones regulares sobre texto libre que sólo menciona un mes.
  candidatos <- !is.na(texto_original) & grepl(
    .regex_sin_caja(paste0(
      "^(?:[0-9]{1,2}[[:space:]]+de[[:space:]]+|",
      "[0-9]{1,2}[-[:space:]]|(?:", .meses_fecha_regex,
      ")[[:space:]]+)"
    )), texto_original, perl = TRUE
  )
  if (any(candidatos)) {
    indices_candidatos <- which(candidatos)
    # Los nombres de mes son ASCII; se pliega la caja sólo en los candidatos,
    # sin consultar `LC_TIME` ni recorrer de nuevo el resto de la columna.
    texto <- texto_original[indices_candidatos]
    texto <- chartr(
      "ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz", texto
    )
    for (patron in patrones) {
      coincidencias <- regmatches(
        texto,
        .detectar_meses_regexec(patron$expresion, texto)
      )
      indices_locales <- which(
        if (isTRUE(solo_forma)) {
          !formados[indices_candidatos] & lengths(coincidencias) > 1L
        } else {
          !validos[indices_candidatos] & lengths(coincidencias) > 1L
        }
      )
      if (!length(indices_locales)) next
      indices <- indices_candidatos[indices_locales]
      capturas <- coincidencias[indices_locales]
      if (identical(patron$formato, "de") ||
          identical(patron$formato, "separado")) {
        dias_candidatos <- as.integer(vapply(capturas, `[[`, character(1L), 2L))
        nombres_candidatos <- vapply(capturas, `[[`, character(1L), 3L)
        anios_texto <- vapply(capturas, `[[`, character(1L), 4L)
      } else if (identical(patron$formato, "ingles")) {
        nombres_candidatos <- vapply(capturas, `[[`, character(1L), 2L)
        dias_candidatos <- as.integer(vapply(capturas, `[[`, character(1L), 3L))
        anios_texto <- vapply(capturas, `[[`, character(1L), 4L)
      } else {
        nombres_candidatos <- vapply(capturas, `[[`, character(1L), 2L)
        dias_candidatos <- rep.int(1L, length(indices))
        anios_texto <- vapply(capturas, `[[`, character(1L), 3L)
      }
      meses_candidatos <- unname(.meses_fecha_lupa[nombres_candidatos])
      anios_candidatos <- as.integer(anios_texto)
      dos_candidatos <- nchar(anios_texto) == 2L
      validos_candidatos <- .fecha_mes_valida(
        dias_candidatos, meses_candidatos, anios_candidatos, dos_candidatos
      )
      if (!isTRUE(solo_forma) && !any(validos_candidatos)) next
      filas_asignar <- if (isTRUE(solo_forma)) {
        seq_along(indices)
      } else {
        which(validos_candidatos)
      }
      indices_asignar <- indices[filas_asignar]
      nombres_asignar <- nombres_candidatos[filas_asignar]
      dos_asignar <- dos_candidatos[filas_asignar]
      nombre_formato <- if (identical(patron$formato, "de")) {
        paste0("%d de %", ifelse(nchar(nombres_asignar) > 3L, "B", "b"),
               " de %", ifelse(dos_asignar, "y", "Y"))
      } else if (identical(patron$formato, "separado")) {
        separadores <- lapply(
          regmatches(
            texto[match(indices_asignar, indices_candidatos)],
            regexec("^[0-9]{1,2}([-[:space:]])[^-[:space:]]+([-[:space:]])",
                    texto[match(indices_asignar, indices_candidatos)], perl = TRUE)
          ),
          function(partes) partes[-1L]
        )
        paste0(
          "%d", vapply(separadores, `[[`, character(1L), 1L), "%",
          ifelse(nchar(nombres_asignar) > 3L, "B", "b"),
          vapply(separadores, `[[`, character(1L), 2L), "%",
          ifelse(dos_asignar, "y", "Y")
        )
      } else if (identical(patron$formato, "ingles")) {
        comas <- grepl(",", texto[match(indices_asignar, indices_candidatos)],
                       fixed = TRUE, useBytes = TRUE)
        paste0(
          "%", ifelse(nchar(nombres_asignar) > 3L, "B", "b"),
          " %d", ifelse(comas, ",", ""), " %",
          ifelse(dos_asignar, "y", "Y")
        )
      } else {
        paste0("%", ifelse(nchar(nombres_asignar) > 3L, "B", "b"), " %Y")
      }
      formatos[indices_asignar] <- nombre_formato
      dias[indices_asignar] <- dias_candidatos[filas_asignar]
      meses[indices_asignar] <- meses_candidatos[filas_asignar]
      anios[indices_asignar] <- anios_candidatos[filas_asignar]
      dos_digitos[indices_asignar] <- dos_asignar
      validos[indices_asignar] <- if (isTRUE(solo_forma)) {
        validos_candidatos[filas_asignar]
      } else {
        TRUE
      }
      if (isTRUE(solo_forma)) formados[indices_asignar] <- TRUE
      nombres_mes[indices_asignar] <- nombres_asignar
    }
  }
  # `%B` o `%b` se decide por el largo del nombre, y `may` es las dos cosas: el
  # nombre completo en ingles y la abreviatura de `mayo`. Etiquetado `%b`, una
  # columna inglesa de nombres completos con un mayo publicaba dos
  # representaciones -`formatos_fecha_mixtos`, severidad error-. Se le da la
  # etiqueta de sus vecinos: si la misma estructura aparece con `%B` y no con
  # `%b` en el resto de la columna, `may` es nombre completo; si no, queda como
  # estaba.
  es_may <- validos & !is.na(nombres_mes) & nombres_mes == "may"
  if (any(es_may) && any(validos & !es_may)) {
    resto <- unique(formatos[validos & !es_may])
    for (formato in unique(formatos[es_may])) {
      completo <- sub("%b", "%B", formato, fixed = TRUE)
      if (!identical(completo, formato) && completo %in% resto &&
          !formato %in% resto) {
        formatos[es_may & formatos == formato] <- completo
      }
    }
  }
  filas <- list()
  formatos_validos <- unique(formatos[validos])
  for (formato in formatos_validos) {
    indices <- which(validos & formatos == formato)
    dos <- any(dos_digitos[indices])
    filas[[length(filas) + 1L]] <- .fila_formato(
      formato, length(indices), n,
      estado = if (dos) "candidato" else "confirmado",
      anio_dos_digitos = dos,
      granularidad = if (formato %in% c("%B %Y", "%b %Y")) {
        "mes"
      } else {
        "dia"
      }
    )
  }
  list(
    formatos = formatos, dias = dias, meses = meses, anios = anios,
    anio_dos_digitos = dos_digitos, validos = validos,
    filas = if (length(filas)) do.call(rbind, filas) else NULL
  )
}

.ponderar_meses_texto <- function(meses, indices, pesos, total) {
  if (!length(indices)) return(meses)
  expandido <- meses
  for (campo in c(
    "formatos", "dias", "meses", "anios", "anio_dos_digitos", "validos"
  )) {
    expandido[[campo]] <- meses[[campo]][indices]
  }
  if (!is.null(meses$filas)) {
    n <- vapply(meses$filas$formato, function(formato) {
      sum(pesos[meses$validos & meses$formatos == formato])
    }, numeric(1L))
    if (all(n <= .Machine$integer.max)) n <- as.integer(n)
    expandido$filas$n <- n
    expandido$filas$proporcion <- if (total) n / total else NA_real_
    expandido$filas$n_inequivocos <- n
  }
  expandido
}

.fila_formato <- function(formato, n, total, estado = "confirmado",
                          n_inequivocos = n, n_ambiguos = 0L,
                          grupo_ambiguo = "", anio_dos_digitos = FALSE,
                          granularidad = "dia") {
  # Con las filas de cada forma (`pesos_formas`) una cuenta puede pasar del
  # maximo de un `integer`: queda en doble. Sin pesos nunca pasa.
  cuenta <- function(v) {
    if (is.double(v) && any(abs(v) > .Machine$integer.max, na.rm = TRUE)) {
      v
    } else as.integer(v)
  }
  .data_frame_simple(
    formato = formato,
    n = cuenta(n),
    proporcion = if (total) n / total else NA_real_,
    estado = estado,
    n_inequivocos = cuenta(n_inequivocos),
    n_ambiguos = cuenta(n_ambiguos),
    grupo_ambiguo = grupo_ambiguo,
    anio_dos_digitos = anio_dos_digitos,
    granularidad = granularidad,
    stringsAsFactors = FALSE
  )
}

#' Detectar formatos de fecha
#'
#' Reconoce formatos de fecha y fecha-hora sin escoger arbitrariamente entre
#' día/mes y mes/día. Cuando todos los valores con barra, guion o punto son
#' ambiguos, devuelve todas sus lecturas posibles con estado `"candidato"`:
#' día/mes y mes/día y, con guion y dos dígitos en cada parte (`01-02-03`),
#' también año/mes/día. Esas lecturas son una sola representación. El atributo
#' `formatos_mixtos`
#' indica si hay evidencia de dos o más representaciones en la columna.
#' El nombre `May` es a la vez el mes completo en inglés y la abreviatura de
#' `mayo`: se cuenta como `%B` o `%b` según cómo escriba el mes el resto de la
#' columna, y no como una representación aparte.
#' Se aceptan días y meses con uno o dos dígitos. Los años de dos dígitos se
#' detectan, pero siempre quedan como candidatos y se señalan en la columna
#' `anio_dos_digitos`: el siglo no se interpreta en silencio.
#' También reconoce meses escritos en español rioplatense (`setiembre` y
#' `set`) y en inglés, incluida la abreviatura `sept`, con la estructura
#' completa de una fecha o como mes y año. La tabla interna de nombres no usa
#' `LC_TIME`, por lo que el resultado
#' es independiente del locale del proceso; los nombres de mes dentro de una
#' oración no se reconocen. Un mes escrito desambigua día/mes, pero un año de
#' dos dígitos sigue siendo candidato. Los formatos escritos de mes y año,
#' igual que las fechas compactas, exigen un año entre 1800 y 2100.
#' El formato compacto `%Y%m%d` exige un año entre 1800 y 2100 para evitar que
#' identificadores de ocho dígitos se clasifiquen parcialmente como fechas.
#' Una hora con segundo 60 no se acepta: R la leería como el minuto siguiente.
#' Tampoco la hora `24:00`: R la leería como la medianoche del día siguiente,
#' y el perfil publicaría una fecha que nadie escribió.
#' El separador `T` y la zona `Z` de una fecha-hora se reconocen también en
#' minúscula (`2020-01-31t23:30:00z`), como lo admite RFC 3339 (sección 5.6).
#' Un `POSIXlt` se lee como el `POSIXct` del mismo instante: el atributo
#' `n_filas_fecha_civil_distinta_utc` cuenta igual en las dos clases.
#'
#' @param x Vector de texto, fechas o fechas-hora.
#' @param muestra Máximo de valores que se analizan. Si el vector supera ese
#' limite, la muestra se elige por una huella determinista del valor canonico y
#' su numero de aparicion, independiente del orden de entrada.
#'
#' @return Data frame con formato, frecuencia, proporción, estado, granularidad
#'   (`"dia"` o `"mes"`) y conteos de casos inequívocos y ambiguos. Los
#'   atributos informan el muestreo, la cantidad de valores compatibles y la
#'   presencia de formatos mixtos.
#' @export
#' @seealso [inferir_tipo()], [perfilar()]
#'
#' @examples
#' detectar_formatos_fecha(c("2020-01-31", "31/01/2020"))
#' detectar_formatos_fecha(c("01/02/2020", "02/03/2020"))
detectar_formatos_fecha <- function(x, muestra = 1e5) {
  resultado <- .detectar_formatos_fecha_interno(x, muestra)
  attr(resultado, "meses_texto") <- NULL
  attr(resultado, "asignacion") <- NULL
  resultado
}

# El resultado público no lleva el parser intermedio de meses. El recorrido
# interno lo conserva sólo hasta pasarlo al resumen de la columna.
#
# `asignacion = TRUE` conserva ademas lo que la deteccion calcula para contar
# y despues descarta: que formas cuenta cada fila de la tabla. Es lo unico que
# permite decir en que filas de la columna esta escrito cada formato sin
# escribir una segunda regla al lado de esta; la tabla sola no alcanza, porque
# el `n` de una lectura ambigua no es la mascara de su formato. Viaja en el
# atributo `asignacion`, que es interno: lo pide y lo consume
# `.filas_formatos_fecha()`, y no se publica.
#
# `pesos_formas`, cuantas filas tiene cada valor de `x` cuando `x` son las
# formas distintas de una columna (ya analizables y recortadas): la deteccion
# es la de la columna entera, con las cuentas en lugar de las filas, sin
# reconstruirla. La usa la via DBI (`.fechas_formas_dbi()`). Sin `pesos_formas`
# no cambia nada.
.detectar_formatos_fecha_interno <- function(x, muestra = 1e5,
                                              vocabulario = NULL,
                                              asignacion = FALSE,
                                              pesos_formas = NULL) {
  .validar_vector_no_tabla(x)
  muestra_x <- if (is.null(pesos_formas)) {
    .muestrear_vector(x, muestra)
  } else {
    list(valores = x, total = sum(pesos_formas),
         analizados = sum(pesos_formas), muestreado = FALSE)
  }
  valores_originales <- muestra_x$valores

  if (inherits(valores_originales, "POSIXt")) {
    # `format()` de un `POSIXlt` ignora `tz`: devuelve la hora de pared que trae
    # adentro, asi que la fecha civil "en UTC" era la de origen y
    # `n_filas_fecha_civil_distinta_utc` salia 0 donde el mismo instante como
    # `POSIXct` daba 2. `perfilar()` ya lo convertia antes de llegar aca; la
    # funcion exportada no. `as.POSIXct()` conserva la zona declarada.
    if (inherits(valores_originales, "POSIXlt")) {
      valores_originales <- as.POSIXct(valores_originales)
    }
    n <- sum(!is.na(valores_originales))
    resultado <- .fila_formato("%Y-%m-%d %H:%M:%S", n, n)
    resultado$grupo_ambiguo <- NULL
    class(resultado) <- c("formatos_fecha", "data.frame")
    attr(resultado, "total") <- muestra_x$total
    attr(resultado, "analizados") <- muestra_x$analizados
    attr(resultado, "muestreado") <- muestra_x$muestreado
    attr(resultado, "compatibles") <- n
    attr(resultado, "formatos_mixtos") <- FALSE
    attr(resultado, "zona_horaria_origen") <- .zona_horaria_origen(valores_originales)
    attr(resultado, "n_filas_fecha_civil_distinta_utc") <-
      .fechas_civiles_distintas_utc(valores_originales)
    return(resultado)
  }
  if (inherits(valores_originales, "Date")) {
    n <- sum(!is.na(valores_originales))
    resultado <- .fila_formato("%Y-%m-%d", n, n)
    resultado$grupo_ambiguo <- NULL
    class(resultado) <- c("formatos_fecha", "data.frame")
    attr(resultado, "total") <- muestra_x$total
    attr(resultado, "analizados") <- muestra_x$analizados
    attr(resultado, "muestreado") <- muestra_x$muestreado
    attr(resultado, "compatibles") <- n
    attr(resultado, "formatos_mixtos") <- FALSE
    return(resultado)
  }

  # El borde es el del paquete (`.recortar_espacios_borde()`), el de
  # `n_espacios_borde`: una fecha con un espacio de cifra (U+2007) o duro al
  # borde es la misma fecha. Con `trimws()` no se leia, y una fecha declarada en
  # `centinelas_fecha` escrita asi no se contaba. Lo que llega es UTF-8 valido o
  # `NA` (`.texto_analizable()`).
  valores <- .texto_analizable(valores_originales)$valores
  valores <- .recortar_espacios_borde(valores)
  presentes <- !is.na(valores) & nzchar(valores)
  valores <- valores[presentes]
  total <- length(valores)
  if (!is.null(pesos_formas)) {
    pesos_formas <- as.numeric(pesos_formas[presentes])
    total <- sum(pesos_formas)
    vocabulario <- list(
      valores = valores, indices = seq_along(valores), usar = TRUE,
      n_distintos = length(valores)
    )
  }
  if (is.null(vocabulario)) {
    vocabulario <- .vocabulario_texto(valores, .umbral_vocabulario_barato)
  }
  formas <- vocabulario$valores
  pesos <- if (is.null(pesos_formas)) {
    tabulate(vocabulario$indices, nbins = length(formas))
  } else pesos_formas
  meses_formas <- .detectar_meses_texto(formas)
  meses_texto <- if (isTRUE(vocabulario$usar)) {
    .ponderar_meses_texto(meses_formas, vocabulario$indices, pesos, total)
  } else {
    meses_formas
  }
  cubiertos <- meses_formas$validos
  filas_meses <- if (!is.null(meses_texto$filas)) {
    split(meses_texto$filas, seq_len(nrow(meses_texto$filas)))
  } else list()
  filas <- filas_meses
  # Con `asignacion`, al lado de cada fila de la tabla van las formas que esa
  # fila cuenta -indices de `formas`-, y aparte las que dos lecturas probadas
  # aceptan y por eso no cuenta ninguna (`entre`). Y, para toda celda que mas
  # de una lectura de un grupo acepta, cuales son (`lecturas_ambiguas`). Un mes
  # escrito lo cuenta la fila de su formato: es la mascara con la que
  # `.detectar_meses_texto()` armo esa fila.
  formas_filas <- if (asignacion) {
    lapply(unname(filas_meses), function(fila) {
      which(meses_formas$validos & meses_formas$formatos == fila$formato)
    })
  } else NULL
  formas_entre <- integer()
  lecturas_ambiguas <- list()
  # Los identificadores numéricos de ocho dígitos son frecuentes y no deben
  # atravesar las decenas de formatos de fecha si ni siquiera contienen un
  # año plausible. La guarda conserva la misma semántica del formato compacto
  # (%Y%m%d), pero evita trabajo costoso antes de llamar a `strptime()`.
  if (total && !any(cubiertos) &&
      all(grepl("^[0-9]{8}$", formas, perl = TRUE))) {
    anios <- suppressWarnings(as.integer(substr(formas, 1L, 4L)))
    plausibles <- anios >= 1800L & anios <= 2100L
    convertido <- rep(as.POSIXct(NA, tz = "UTC"), length(formas))
    if (any(plausibles)) {
      convertido[plausibles] <- .strptime_utc(formas[plausibles], "%Y%m%d")
    }
    valido <- !is.na(convertido)
    n_validos <- sum(pesos[valido])
    resultado <- if (any(valido)) {
      .fila_formato("%Y%m%d", n_validos, total)
    } else {
      .fila_formato("%Y%m%d", 0L, total)
    }
    if (!any(valido)) resultado <- resultado[0, , drop = FALSE]
    resultado$grupo_ambiguo <- NULL
    class(resultado) <- c("formatos_fecha", "data.frame")
    attr(resultado, "total") <- muestra_x$total
    attr(resultado, "analizados") <- muestra_x$analizados
    attr(resultado, "muestreado") <- muestra_x$muestreado
    attr(resultado, "compatibles") <- n_validos
    attr(resultado, "formatos_mixtos") <- FALSE
    attr(resultado, "meses_texto") <- meses_texto
    return(resultado)
  }
  indices_restantes <- which(!cubiertos)
  # Una vez por columna, y no en cada uno de los formatos de abajo: ver
  # `.designadores_fecha_hora_mayuscula()`.
  valores_numericos <- .designadores_fecha_hora_mayuscula(
    formas[indices_restantes]
  )
  base_fecha <- paste0(
    "(?:[0-9]{4}[-/.][0-9]{1,2}[-/.][0-9]{1,2}|",
    "[0-9]{4}(?:-|/)[0-9]{1,2}|[0-9]{1,2}/[0-9]{4}|",
    "[0-9]{1,2}[-/.][0-9]{1,2}[-/.][0-9]{4}|",
    "[0-9]{1,2}[-/.][0-9]{1,2}[-/.][0-9]{2}|",
    "[0-9]{2}-[0-9]{1,2}-[0-9]{1,2}|[0-9]{8})"
  )
  sufijo_hora <- paste0(
    "(?:[ T][0-9]{2}:[0-9]{2}(?::[0-9]{2}(?:\\.[0-9]+)?)?",
    "(?:Z|[+-][0-9]{2}:[0-9]{2})?)?"
  )
  candidatos_fecha <- grepl(
    paste0("^", base_fecha, sufijo_hora, "$"), valores_numericos, perl = TRUE
  )
  indices_numericos <- indices_restantes[candidatos_fecha]
  valores <- valores_numericos[candidatos_fecha]
  pesos_numericos <- pesos[indices_numericos]
  especificaciones <- .especificaciones_fecha()
  # Sin candidatos no hay nada que probar, y una columna que no es de fechas
  # pagaba igual 147 llamadas a `.es_fecha_valida()` sobre un vector vacio:
  # medido, 1323 de las 1480 llamadas al perfilar la tabla del README. Con
  # candidatos, el formato que exige un caracter que ningun valor
  # tiene tampoco se prueba. En los dos casos la mascara es la que
  # `.es_fecha_valida()` devolveria, asi que la deteccion no cambia.
  posibles <- if (length(valores)) {
    .formatos_fecha_posibles(valores, especificaciones)
  } else {
    rep(FALSE, nrow(especificaciones))
  }
  ninguna <- rep(FALSE, length(valores))
  mascaras <- lapply(seq_len(nrow(especificaciones)), function(i) {
    if (!posibles[[i]]) return(ninguna)
    .es_fecha_valida(
      valores,
      especificaciones$formato[[i]],
      especificaciones$expresion[[i]],
      especificaciones$granularidad[[i]],
      designadores = FALSE
    )
  })
  names(mascaras) <- especificaciones$formato
  k <- length(filas)

  no_ambiguos <- which(!especificaciones$ambiguo)
  for (i in no_ambiguos) {
    mascara <- mascaras[[i]]
    if (any(mascara)) {
      k <- k + 1L
      filas[[k]] <- .fila_formato(
        especificaciones$formato[[i]], sum(pesos_numericos[mascara]), total,
        estado = if (especificaciones$anio_dos_digitos[[i]]) {
          "candidato"
        } else {
          "confirmado"
        },
        anio_dos_digitos = especificaciones$anio_dos_digitos[[i]],
        granularidad = especificaciones$granularidad[[i]]
      )
      if (asignacion) formas_filas[[k]] <- indices_numericos[mascara]
      cubiertos[indices_numericos] <- cubiertos[indices_numericos] | mascara
    }
  }

  grupos <- unique(especificaciones$grupo_ambiguo[especificaciones$ambiguo])
  # Un grupo reune las lecturas posibles de una MISMA escritura: dia/mes y
  # mes/dia, y con guion y dos cifras tambien ano/mes/dia. Estaba escrito para
  # dos lecturas -`indice_dmy` e `indice_mdy`-; con la tercera se cuenta, para
  # cada valor, cuantas lecturas del grupo lo aceptan. Con dos lecturas el
  # resultado es el de siempre.
  for (grupo in grupos) {
    indices <- which(especificaciones$grupo_ambiguo == grupo)
    # Un grupo cuyas lecturas se descartaron todas arriba no lee ningun valor:
    # es el `next` de `!any(con_valores)`, sin armar antes sus cuentas. Con 54
    # grupos, armarlas era lo que mas costaba de la deteccion.
    if (!any(posibles[indices])) next
    mascaras_grupo <- mascaras[indices]
    lecturas <- Reduce(`+`, lapply(mascaras_grupo, as.integer))
    ambiguos <- lecturas >= 2L
    solos <- lapply(mascaras_grupo, function(mascara) mascara & lecturas == 1L)
    con_solo <- vapply(solos, any, logical(1L))
    con_valores <- vapply(mascaras_grupo, any, logical(1L))
    pesos_grupo <- pesos_numericos
    anio_dos <- any(especificaciones$anio_dos_digitos[indices])
    estado_resuelto <- if (anio_dos) "candidato" else "confirmado"

    if (!any(con_valores)) {
      next
    }
    cubiertos[indices_numericos] <- cubiertos[indices_numericos] |
      lecturas > 0L
    # Que lecturas del grupo acepta cada celda que lee mas de una, en todas las
    # ramas de abajo: con eso la traza sabe si una celda solo admite lecturas
    # con el ano de dos cifras, o si admite varias de las que cita un hallazgo.
    if (asignacion) {
      lecturas_ambiguas <- c(lecturas_ambiguas, .lecturas_de_celdas_ambiguas(
        mascaras_grupo, ambiguos, especificaciones$formato[indices],
        especificaciones$anio_dos_digitos[indices], indices_numericos
      ))
    }

    if (!any(con_solo)) {
      # Ningun valor tiene una sola lectura: todas las que leen algo son
      # candidatas, y lo que cada una lee es ambiguo.
      for (posicion in which(con_valores)) {
        n_lee <- sum(pesos_grupo[mascaras_grupo[[posicion]]])
        k <- k + 1L
        filas[[k]] <- .fila_formato(
          especificaciones$formato[[indices[[posicion]]]], n_lee, total,
          estado = "candidato", n_inequivocos = 0L, n_ambiguos = n_lee,
          grupo_ambiguo = grupo, anio_dos_digitos = anio_dos
        )
        if (asignacion) {
          formas_filas[[k]] <- indices_numericos[mascaras_grupo[[posicion]]]
        }
      }
    } else if (sum(con_solo) == 1L) {
      posicion <- which(con_solo)
      mascara <- mascaras_grupo[[posicion]]
      # Con tres lecturas puede quedar algo que la resuelta NO lee y otras dos
      # si -`25-12-31` junto a `01-25-95`-: sigue siendo ambiguo entre ellas, se
      # publica como tal en vez de quedar cubierto sin ninguna fila que lo
      # cuente, y es una segunda representacion: la resuelta deja de compartir
      # unidad con el grupo.
      otras <- setdiff(which(con_valores), posicion)
      hay_resto <- any(vapply(otras, function(otra) {
        any(mascaras_grupo[[otra]] & !mascara)
      }, logical(1L)))
      k <- k + 1L
      filas[[k]] <- .fila_formato(
        especificaciones$formato[[indices[[posicion]]]],
        sum(pesos_grupo[mascara]), total,
        estado = estado_resuelto,
        n_inequivocos = sum(pesos_grupo[solos[[posicion]]]),
        n_ambiguos = sum(pesos_grupo[mascara & ambiguos]),
        grupo_ambiguo = if (anio_dos && !hay_resto) grupo else "",
        anio_dos_digitos = anio_dos
      )
      if (asignacion) formas_filas[[k]] <- indices_numericos[mascara]
      for (otra in otras) {
        resto <- mascaras_grupo[[otra]] & !mascara
        if (!any(resto)) next
        k <- k + 1L
        filas[[k]] <- .fila_formato(
          especificaciones$formato[[indices[[otra]]]],
          sum(pesos_grupo[resto]), total,
          estado = "candidato", n_inequivocos = 0L,
          n_ambiguos = sum(pesos_grupo[resto]),
          grupo_ambiguo = grupo, anio_dos_digitos = anio_dos
        )
        if (asignacion) formas_filas[[k]] <- indices_numericos[resto]
      }
    } else {
      # Dos o mas lecturas probadas cada una por valores que solo ella lee: son
      # representaciones distintas, y cuentan como tales aunque el ano de dos
      # cifras las deje candidatas. Con la unidad del grupo, `13/01/20` y
      # `01/13/20` -o `25-12-95` y `95-12-25`- no eran formatos mixtos, y los
      # mismos con ano de cuatro cifras si.
      for (posicion in which(con_solo)) {
        k <- k + 1L
        filas[[k]] <- .fila_formato(
          especificaciones$formato[[indices[[posicion]]]],
          sum(pesos_grupo[solos[[posicion]]]), total,
          estado = estado_resuelto,
          n_inequivocos = sum(pesos_grupo[solos[[posicion]]]),
          n_ambiguos = sum(pesos_grupo[ambiguos]),
          grupo_ambiguo = "", anio_dos_digitos = anio_dos
        )
        if (asignacion) {
          formas_filas[[k]] <- indices_numericos[solos[[posicion]]]
        }
      }
      # Lo que dos lecturas probadas aceptan no lo cuenta el `n` de ninguna
      # -va a `n_ambiguos`-, pero esta escrito como fecha, y en esas lecturas:
      # `01/12/20` junto a `13/06/20` y `06/30/20` es `%d/%m/%y` o `%m/%d/%y`
      # (sus lecturas quedaron en `lecturas_ambiguas`, arriba).
      if (asignacion) {
        formas_entre <- c(formas_entre, indices_numericos[ambiguos])
      }
    }
  }

  if (length(filas)) {
    # Los nombres de fila se descartan dos lineas abajo: ver `.apilar_filas()`.
    resultado <- .apilar_filas(filas)
    orden <- .orden_por_bytes(-resultado$n, resultado$formato)
    resultado <- resultado[orden, , drop = FALSE]
    rownames(resultado) <- NULL
    # La misma permutacion que la tabla: cada fila sigue al lado de sus formas.
    if (asignacion) formas_filas <- formas_filas[orden]
  } else {
    resultado <- .data_frame_simple(
      formato = character(), n = integer(), proporcion = numeric(),
      estado = character(), n_inequivocos = integer(), n_ambiguos = integer(),
      grupo_ambiguo = character(), anio_dos_digitos = logical(),
      granularidad = character(),
      stringsAsFactors = FALSE
    )
  }

  unidades <- .representaciones_formatos_fecha(resultado)
  mixtos <- length(unique(unidades)) >= 2L
  resultado$grupo_ambiguo <- NULL
  class(resultado) <- c("formatos_fecha", "data.frame")
  attr(resultado, "total") <- muestra_x$total
  attr(resultado, "analizados") <- muestra_x$analizados
  attr(resultado, "muestreado") <- muestra_x$muestreado
  attr(resultado, "compatibles") <- sum(pesos[cubiertos])
  attr(resultado, "formatos_mixtos") <- mixtos
  attr(resultado, "meses_texto") <- meses_texto
  if (asignacion) {
    attr(resultado, "asignacion") <- list(
      # Donde esta cada valor analizado en el vector recibido, y cual es su
      # forma: con las dos cosas una forma vuelve a sus filas.
      posiciones = which(presentes), indices = vocabulario$indices,
      n_formas = length(formas), formas = formas_filas,
      representaciones = unidades, entre = formas_entre,
      lecturas_ambiguas = lecturas_ambiguas
    )
  }
  resultado
}

# La representacion de cada fila de la tabla de formatos: un formato confirmado
# es una, y las lecturas candidatas de un mismo grupo ambiguo son una sola
# -`%d/%m/%y` y `%m/%d/%y` leen las mismas celdas-. Es la unidad con la que la
# deteccion decide `formatos_mixtos` y la que reparte las filas de la columna
# entre dominantes y variantes; por eso esta escrita una vez.
.representaciones_formatos_fecha <- function(tabla) {
  representacion <- tabla$formato
  agrupada <- tabla$estado == "candidato" & nzchar(tabla$grupo_ambiguo)
  representacion[agrupada] <- tabla$grupo_ambiguo[agrupada]
  representacion
}

# Los formatos que nombra `formato_fecha_ambiguo`: los candidatos que no se
# pueden resolver. Un candidato que lo es solo por el ano de dos cifras, con
# valores que nadie mas lee, tiene su hallazgo propio.
.formatos_fecha_ambiguos <- function(formatos) {
  formatos[
    formatos$estado == "candidato" &
      (!formatos$anio_dos_digitos | formatos$n_inequivocos == 0L), ,
    drop = FALSE
  ]
}

# Los formatos que nombra `anio_de_dos_digitos`.
.formatos_fecha_anio_corto <- function(formatos) {
  formatos[formatos$anio_dos_digitos, , drop = FALSE]
}

# En que filas esta escrito cada formato, sobre la columna entera.
#
# La tabla de formatos del perfil cuenta: dice cuantos valores lee cada formato
# y no cuales. Aca la misma deteccion corre sobre todo el texto -sin muestra- y
# deja ademas la asignacion que usa para contar. `texto` es el que analizo el
# perfil: el de `.texto_en_el_universo()`.
#
# Devuelve `NULL` cuando la deteccion no reparte formas: fechas nativas, o una
# columna de ocho cifras, que no producen ningun hallazgo de formato.
.filas_formatos_fecha <- function(texto) {
  tabla <- .detectar_formatos_fecha_interno(
    texto, muestra = Inf, asignacion = TRUE
  )
  asignacion <- attr(tabla, "asignacion", exact = TRUE)
  if (is.null(asignacion) || !nrow(tabla)) return(NULL)
  # La representacion de cada forma. Cero es "no es una fecha"; el codigo
  # negativo, "es una fecha y no pertenece a ninguna representacion": la leen
  # dos lecturas probadas, o la cuentan filas de representaciones distintas.
  representaciones <- unique(asignacion$representaciones)
  codigos <- match(asignacion$representaciones, representaciones)
  de_forma <- integer(asignacion$n_formas)
  for (k in seq_along(asignacion$formas)) {
    formas <- asignacion$formas[[k]]
    previo <- de_forma[formas]
    de_forma[formas] <- ifelse(
      previo == 0L | previo == codigos[[k]], codigos[[k]], -1L
    )
  }
  de_forma[asignacion$entre] <- -1L
  list(
    formatos = tabla$formato,
    formas = asignacion$formas,
    n_formas = asignacion$n_formas,
    posiciones = asignacion$posiciones,
    indices = asignacion$indices,
    lecturas_ambiguas = asignacion$lecturas_ambiguas,
    # La tabla de la columna entera, con lo que deciden los hallazgos: la traza
    # nombra los formatos que encuentra esta deteccion, no los de la muestra.
    tabla = .data_frame_simple(
      formato = tabla$formato, estado = tabla$estado,
      n_inequivocos = tabla$n_inequivocos,
      anio_dos_digitos = tabla$anio_dos_digitos, stringsAsFactors = FALSE
    ),
    representaciones = representaciones,
    # Por valor analizado, en el orden de `posiciones`.
    representacion = de_forma[asignacion$indices]
  )
}

# Las filas escritas en alguno de `formatos`, en orden de fila: las que cuenta
# el `n` de esas filas de la tabla, y las que solo esas lecturas aceptan. Estas
# ultimas no las cuenta el `n` de ningun formato -estan entre dos lecturas
# probadas- y por eso, con mas de un formato, las filas pueden ser mas que la
# suma de sus `n`. Con un formato solo son exactamente su `n`: una celda entre
# dos lecturas necesita las dos.
.filas_de_formatos_fecha <- function(asignacion, formatos) {
  cuenta <- logical(asignacion$n_formas)
  elegidas <- which(asignacion$formatos %in% formatos)
  cuenta[unlist(asignacion$formas[elegidas], use.names = FALSE)] <- TRUE
  for (celdas in asignacion$lecturas_ambiguas) {
    if (all(celdas$formatos %in% formatos)) cuenta[celdas$formas] <- TRUE
  }
  asignacion$posiciones[cuenta[asignacion$indices]]
}

# Las celdas que mas de una lectura de un grupo acepta, partidas por el
# conjunto de lecturas que las aceptan: una entrada por conjunto, con sus
# formatos, si cada uno tiene el ano de dos cifras y sus formas.
.lecturas_de_celdas_ambiguas <- function(mascaras, ambiguos, formatos,
                                         anio_dos, formas) {
  if (!any(ambiguos)) return(list())
  bits <- 2L^(seq_along(mascaras) - 1L)
  lectoras <- Reduce(`+`, lapply(seq_along(mascaras), function(p) {
    as.integer(mascaras[[p]][ambiguos]) * bits[[p]]
  }))
  formas_ambiguas <- formas[ambiguos]
  lapply(unique(lectoras), function(codigo) {
    leen <- bitwAnd(as.integer(codigo), as.integer(bits)) > 0L
    list(
      formatos = formatos[leen], anio_dos = anio_dos[leen],
      formas = formas_ambiguas[lectoras == codigo]
    )
  })
}

# Las lecturas con el ano de dos cifras que encuentra la columna entera: las de
# su tabla y las que solo aceptan celdas ambiguas. Con ellas,
# `.filas_de_formatos_fecha()` nombra toda fila cuya escritura solo admite
# lecturas con el ano corto, la haya visto o no la muestra.
.lecturas_anio_corto <- function(asignacion) {
  tabla <- asignacion$tabla
  c(tabla$formato[tabla$anio_dos_digitos], unlist(lapply(
    asignacion$lecturas_ambiguas, function(celdas) {
      celdas$formatos[celdas$anio_dos]
    }
  ), use.names = FALSE))
}

# Las filas cuya escritura admite dos o mas de `lecturas`.
.filas_que_admiten_varias <- function(asignacion, lecturas) {
  cuenta <- logical(asignacion$n_formas)
  for (celdas in asignacion$lecturas_ambiguas) {
    if (sum(celdas$formatos %in% lecturas) >= 2L) cuenta[celdas$formas] <- TRUE
  }
  asignacion$posiciones[cuenta[asignacion$indices]]
}

# Todas las filas con fecha, partidas entre la representacion dominante y las
# demas. Dominante es la que tiene mas filas, si es una sola: con empate en el
# primer lugar no hay ninguna y todas las filas son variantes, que es lo que
# hace `variantes_equifrecuentes_vocabulario` cuando ninguna evidencia dice
# cual es la correcta. Una celda que dos lecturas probadas leen distinto no es
# de ninguna representacion y va con las variantes.
.reparto_filas_formatos_fecha <- function(asignacion) {
  representacion <- asignacion$representacion
  filas_por_representacion <- tabulate(
    representacion[representacion > 0L], length(asignacion$representaciones)
  )
  maximo <- max(filas_por_representacion, 0L)
  dominante <- which(filas_por_representacion == maximo)
  es_dominante <- if (maximo > 0L && length(dominante) == 1L) {
    representacion == dominante
  } else {
    rep(FALSE, length(representacion))
  }
  list(
    variantes = asignacion$posiciones[representacion != 0L & !es_dominante],
    dominantes = asignacion$posiciones[es_dominante]
  )
}

.meses_texto_para_formas <- function(meses_texto, textos, formas) {
  campos <- c(
    "formatos", "dias", "meses", "anios", "anio_dos_digitos", "validos"
  )
  valido <- !is.null(meses_texto) &&
    all(campos %in% names(meses_texto)) &&
    length(meses_texto$validos) == length(textos)
  if (!valido) return(.detectar_meses_texto(formas))
  indices <- match(formas, textos)
  if (anyNA(indices)) return(.detectar_meses_texto(formas))
  salida <- meses_texto
  for (campo in campos) salida[[campo]] <- meses_texto[[campo]][indices]
  salida$filas <- NULL
  salida
}

.parsear_fechas <- function(x, formatos = detectar_formatos_fecha(x),
                            meses_texto = NULL, vocabulario = NULL,
                            valores_preparados = NULL) {
  valores <- if (is.null(valores_preparados)) {
    .texto_analizable(x)$valores
  } else {
    valores_preparados
  }
  # El mismo borde que la deteccion de formatos (arriba).
  valores <- .recortar_borde_texto(valores)
  salida <- rep(as.POSIXct(NA, tz = "UTC"), length(valores))
  if (!nrow(formatos)) {
    return(salida)
  }
  presentes <- !is.na(valores) & nzchar(valores)
  textos <- valores[presentes]
  posiciones <- which(presentes)
  # Un vocabulario ajeno vale solo si cubre exactamente estos textos: armado con
  # otro borde, una celda que aca queda vacia corria todos los indices.
  if (is.null(vocabulario) || length(vocabulario$indices) != length(textos)) {
    vocabulario <- .vocabulario_texto(
      textos, .umbral_vocabulario_barato
    )
  }
  formas <- vocabulario$valores
  indices_vocabulario <- vocabulario$indices
  convertidas <- rep(as.POSIXct(NA, tz = "UTC"), length(formas))
  granularidades <- if ("granularidad" %in% names(formatos)) {
    formatos$granularidad
  } else {
    rep("dia", nrow(formatos))
  }
  formatos_meses <- unique(formatos$formato[
    grepl("%[Bb]", formatos$formato) &
      granularidades != "mes"
  ])
  meses <- if (length(formatos_meses)) {
    .meses_texto_para_formas(meses_texto, textos, formas)
  } else NULL
  for (formato in formatos_meses[formatos$estado[
      match(formatos_meses, formatos$formato)
    ] == "confirmado"]) {
    indices <- which(meses$validos & meses$formatos == formato)
    if (!length(indices)) next
    fechas <- as.Date(sprintf(
      "%04d-%02d-%02d", meses$anios[indices], meses$meses[indices],
      meses$dias[indices]
    ), format = "%Y-%m-%d")
    convertidas[indices] <- as.POSIXct(fechas, tz = "UTC")
  }
  confirmados <- formatos$formato[
    formatos$estado == "confirmado" & granularidades != "mes"
  ]
  especificaciones <- .especificaciones_fecha()
  # La `t` y la `z` de RFC 3339 se leen como la deteccion las leyo: ver
  # `.designadores_fecha_hora_mayuscula()`. Una vez, antes de los formatos.
  formas_fecha <- .designadores_fecha_hora_mayuscula(formas)
  # Dos cambios, y los dos sacan una regla escrita dos veces.
  #
  # La VALIDEZ es la misma de la deteccion -`.es_fecha_valida()`-. Esta copia
  # convertia todo lo que `strptime()` aceptaba, sin el filtro de ano del formato
  # compacto: `99991231` -que la deteccion y la documentacion excluyen- entraba al
  # resumen como `maximo_fecha = 9999-12-31`.
  #
  # Y un valor se convierte solo si los formatos confirmados que lo leen
  # COINCIDEN. Antes ganaba el primero de la tabla -el de mas filas, y en empate
  # el que va primero alfabeticamente-, asi que en una columna con `13/06/2020` y
  # `06/30/2020` el `01/12/2020` era el 1 de diciembre o el 12 de enero segun una
  # fila que no tenia nada que ver. Si dos formatos lo leen distinto, queda sin
  # convertir: elegir seria inventar.
  elegida <- rep(NA_real_, length(formas))
  conflicto <- rep(FALSE, length(formas))
  for (formato in confirmados) {
    indice_especificacion <- match(formato, especificaciones$formato)
    if (is.na(indice_especificacion)) next
    patron <- especificaciones$expresion[[indice_especificacion]]
    aplica <- is.na(convertidas) & grepl(patron, formas_fecha, perl = TRUE)
    if (!any(aplica)) next
    validos <- .es_fecha_valida(formas_fecha[aplica], formato, patron,
                                designadores = FALSE)
    if (!any(validos)) next
    preparados <- .preparar_fecha_parseo(formas_fecha[aplica][validos], formato)
    convertido <- as.numeric(as.POSIXct(suppressWarnings(
      .strptime_utc(preparados, formato)
    ), tz = "UTC"))
    indices <- which(aplica)[validos]
    choca <- !is.na(elegida[indices]) & !is.na(convertido) &
      elegida[indices] != convertido
    conflicto[indices[choca]] <- TRUE
    toma <- is.na(elegida[indices]) & !is.na(convertido)
    elegida[indices[toma]] <- convertido[toma]
  }
  usar <- is.na(convertidas) & !is.na(elegida) & !conflicto
  convertidas[usar] <- as.POSIXct(elegida[usar], origin = "1970-01-01", tz = "UTC")
  if (length(posiciones)) salida[posiciones] <- convertidas[indices_vocabulario]
  salida
}
