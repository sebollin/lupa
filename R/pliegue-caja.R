# El mapa de transliteracion no sirve para bajar caja: reemplazar `E` aguda por
# `E` pierde justo la distincion que este paso debe conservar. Estas entradas son
# puntos de codigo, no caracteres literales, para que el mapa sea auditable y el
# fuente siga siendo ASCII fuera de comentarios.
.MAPA_MINUSCULAS_ACENTUADAS <- c(
  `00C0` = 0x00E0, `00C1` = 0x00E1, `00C2` = 0x00E2, `00C3` = 0x00E3,
  `00C4` = 0x00E4, `00C5` = 0x00E5, `00C6` = 0x00E6, `00C7` = 0x00E7,
  `00C8` = 0x00E8, `00C9` = 0x00E9, `00CA` = 0x00EA, `00CB` = 0x00EB,
  `00CC` = 0x00EC, `00CD` = 0x00ED, `00CE` = 0x00EE, `00CF` = 0x00EF,
  `00D0` = 0x00F0, `00D1` = 0x00F1, `00D2` = 0x00F2, `00D3` = 0x00F3,
  `00D4` = 0x00F4, `00D5` = 0x00F5, `00D6` = 0x00F6, `00D8` = 0x00F8,
  `00D9` = 0x00F9, `00DA` = 0x00FA, `00DB` = 0x00FB, `00DC` = 0x00FC,
  `00DD` = 0x00FD, `00DE` = 0x00FE,
  `0100` = 0x0101, `0102` = 0x0103, `0104` = 0x0105, `0106` = 0x0107,
  `0108` = 0x0109, `010A` = 0x010B, `010C` = 0x010D, `010E` = 0x010F,
  `0110` = 0x0111, `0112` = 0x0113, `0114` = 0x0115, `0116` = 0x0117,
  `0118` = 0x0119, `011A` = 0x011B, `011C` = 0x011D, `011E` = 0x011F,
  `0120` = 0x0121, `0122` = 0x0123, `0124` = 0x0125, `0126` = 0x0127,
  `0128` = 0x0129, `012A` = 0x012B, `012C` = 0x012D, `012E` = 0x012F,
  # U+0130, la I mayuscula con punto, es la unica mayuscula latina que
  # faltaba, y es justo la que motiva todo esto: sin entrada propia caia en
  # `tolower()`, que la baja a `i` en un locale UTF-8 y la deja intacta bajo
  # `C`. Se fija a `i` -que es lo que dan glibc y la intencion del usuario al
  # comparar- para que el resultado no dependa de la configuracion regional.
  `0130` = 0x0069,
  `0132` = 0x0133, `0134` = 0x0135, `0136` = 0x0137, `0139` = 0x013A,
  `013B` = 0x013C, `013D` = 0x013E, `013F` = 0x0140, `0141` = 0x0142,
  `0143` = 0x0144, `0145` = 0x0146, `0147` = 0x0148, `014A` = 0x014B,
  `014C` = 0x014D, `014E` = 0x014F, `0150` = 0x0151, `0152` = 0x0153,
  `0154` = 0x0155, `0156` = 0x0157, `0158` = 0x0159, `015A` = 0x015B,
  `015C` = 0x015D, `015E` = 0x015F, `0160` = 0x0161, `0162` = 0x0163,
  `0164` = 0x0165, `0166` = 0x0167, `0168` = 0x0169, `016A` = 0x016B,
  `016C` = 0x016D, `016E` = 0x016F, `0170` = 0x0171, `0172` = 0x0173,
  `0174` = 0x0175, `0176` = 0x0177, `0178` = 0x00FF, `0179` = 0x017A,
  `017B` = 0x017C, `017D` = 0x017E,
  `0218` = 0x0219, `021A` = 0x021B,
  `1E9E` = 0x00DF
)

# Fuera del latin, el pliegue caia en `tolower()`, que depende del locale: bajo
# un locale UTF-8 bajaba el cirilico y el griego, y bajo `C` no, asi que
# `detectar_claves()` sobre {MOSKVA, moskva} en cirilico daba un veredicto
# distinto segun la sesion -medido sobre 584 pares mayuscula/minuscula: 3 fallan
# en UTF-8 y 303 bajo `C`-. Se agregan al mapa, por rangos, los alfabetos con caja
# mas usados -griego, cirilico, armenio y el latin de ancho completo-; lo que
# queda afuera se CONSERVA en cualquier locale, como promete el pliegue.
.MAPA_MINUSCULAS_OTROS_ALFABETOS <- local({
  pares <- function(desde, hasta, salto) {
    mayusculas <- seq.int(desde, hasta)
    stats::setNames(mayusculas + salto, sprintf("%04X", mayusculas))
  }
  alternos <- function(desde, hasta) {
    mayusculas <- seq.int(desde, hasta, by = 2L)
    stats::setNames(mayusculas + 1L, sprintf("%04X", mayusculas))
  }
  c(
    # Griego: las mayusculas basicas y las acentuadas.
    pares(0x0391, 0x03A1, 32L), pares(0x03A3, 0x03AB, 32L),
    c(`0386` = 0x03AC, `0388` = 0x03AD, `0389` = 0x03AE, `038A` = 0x03AF,
      `038C` = 0x03CC, `038E` = 0x03CD, `038F` = 0x03CE),
    # Cirilico basico y sus extensiones de a pares.
    pares(0x0410, 0x042F, 32L), pares(0x0400, 0x040F, 80L),
    alternos(0x0460, 0x0480), alternos(0x048A, 0x04BE),
    c(`04C0` = 0x04CF), alternos(0x04C1, 0x04CD), alternos(0x04D0, 0x052E),
    # Armenio.
    pares(0x0531, 0x0556, 48L),
    # Latin de ancho completo y la schwa.
    pares(0xFF21, 0xFF3A, 32L), c(`018F` = 0x0259)
  )
})

# Declara como UTF-8 lo que no declara codificacion -`unknown` o `bytes`- y
# cuyos bytes son UTF-8 valido. Se MARCA, no se convierte: los bytes no cambian,
# y lo que no es UTF-8 valido queda como esta. Es la declaracion que promete
# `?normalizacion` -"despues de declarar como UTF-8 los bytes validos, por lo
# que no dependen de `LC_CTYPE`"- y vive en un solo lugar porque la necesitan
# tambien las acciones de texto de `aplicar()`.
#
# Estaba escrita tres veces con dos criterios. La normalizacion y el perfil
# marcaban `unknown` y `bytes`; las acciones de texto solo `bytes`. Un CSV leido
# sin `encoding` deja `unknown`, y bajo `LC_CTYPE=C` `enc2utf8()` escapa esos
# bytes como texto ASCII (`<c3><b1>`): el perfil media dos celdas reparables, el
# plan proponia `reparar_codificacion` como `lista` y `aplicar()` la dejaba
# `fallida` sin cambiar nada, mientras bajo un locale UTF-8 reparaba las dos.
#
# `marcas = "unknown"` es para quien trata lo `bytes` aparte a proposito -las
# acciones que lo recortan por bytes y lo devuelven declarado `bytes`-.
#
# Regla de uso: la declaracion va ANTES de la primera primitiva de texto que
# reciba el valor -`trimws()`, `sub()`, `gsub()`, `gregexpr()`, `nchar()`-, no
# despues. `.textos_para_plegar(trimws(x))` declara tarde: el argumento se evalua
# antes, y bajo `C` `trimws()` sobre un vector con marcas mezcladas avisa
# "unable to translate" o aborta.
.declarar_utf8_valido <- function(textos, marcas = c("unknown", "bytes")) {
  if (!is.character(textos) || !length(textos)) return(textos)
  if (.todo_ascii(textos)) return(textos)
  # Solo una cadena con bytes fuera de ASCII puede recibir la marca: a una ASCII
  # R no se la pone, asi que declararla no cambia nada. La declaracion se pide
  # en cada operacion de texto sobre la misma columna -decenas de veces por
  # perfil-, y sobre una columna ASCII copiaba y remarcaba el vector entero cada
  # vez para dejarlo igual. Lo que ya declara su codificacion sale primero, sin
  # mirar sus bytes.
  candidatos <- which(!is.na(textos) & Encoding(textos) %in% marcas)
  if (!length(candidatos)) return(textos)
  # Separar las ASCII cuesta leer los bytes de cada candidata -dos llamadas a
  # PCRE, con su costo fijo de unos 47 microsegundos en Windows- y solo paga
  # cuando son muchas y casi todas ASCII: con menos de dos mil, o sobre una
  # columna sin marca y toda acentuada, es trabajo de mas. Se decide por las
  # primeras cien; los dos caminos marcan lo mismo.
  todos <- length(candidatos) == length(textos)
  if (length(candidatos) >= 2000L &&
      mean(.no_ascii(textos[candidatos[seq_len(100L)]])) < 0.5) {
    candidatos <- candidatos[.no_ascii(if (todos) textos else textos[candidatos])]
    if (!length(candidatos)) return(textos)
    todos <- length(candidatos) == length(textos)
  }
  validos <- candidatos[validUTF8(if (todos) textos else textos[candidatos])]
  if (length(validos)) {
    marcados <- textos[validos]
    Encoding(marcados) <- "UTF-8"
    textos[validos] <- marcados
  }
  textos
}

# Convierte una cadena marcada `latin1` antes de entregarla a una primitiva de
# texto. R usa Windows-1252 para `enc2utf8()`: eso es lo correcto para los
# archivos que llegan de planillas, pero sus cinco bytes sin correspondencia
# se vuelven el texto literal `<81>`, `<8D>`, `<8F>`, `<90>` o `<9D>`. En una
# cadena declarada `latin1` esos bytes son los puntos C1 correspondientes, asi
# que solo esos tramos se convierten por punto de codigo y el resto conserva la
# traduccion Windows-1252 que ya usa el paquete.
#
# Las cadenas sin ninguno de esos bytes -casi todas- se traducen juntas: la
# traduccion es la misma celda por celda, y recorrerlas de a una le cobraba a
# una columna `latin1` entera lo que solo necesitan las pocas que los traen.
.latin1_a_utf8 <- function(textos, marcas = NULL) {
  if (!is.character(textos) || !length(textos)) return(textos)
  if (is.null(marcas)) marcas <- Encoding(textos)
  indices <- which(!is.na(textos) & marcas == "latin1")
  if (!length(indices)) return(textos)
  indefinidos <- c(0x81L, 0x8dL, 0x8fL, 0x90L, 0x9dL)
  salida <- textos
  con_indefinidos <- .con_bytes_sin_windows_1252(textos[indices])
  directos <- indices[!con_indefinidos]
  if (length(directos)) salida[directos] <- enc2utf8(textos[directos])
  for (indice in indices[con_indefinidos]) {
    bytes <- as.integer(charToRaw(textos[[indice]]))
    posiciones <- which(bytes %in% indefinidos)
    partes <- character()
    inicio <- 1L
    for (posicion in posiciones) {
      if (posicion > inicio) {
        tramo <- rawToChar(as.raw(bytes[inicio:(posicion - 1L)]))
        Encoding(tramo) <- "latin1"
        partes <- c(partes, enc2utf8(tramo))
      }
      partes <- c(partes, intToUtf8(bytes[[posicion]]))
      inicio <- posicion + 1L
    }
    if (inicio <= length(bytes)) {
      tramo <- rawToChar(as.raw(bytes[inicio:length(bytes)]))
      Encoding(tramo) <- "latin1"
      partes <- c(partes, enc2utf8(tramo))
    }
    salida[[indice]] <- paste0(partes, collapse = "")
  }
  salida
}

# Si cada cadena trae alguno de los cinco bytes que Windows-1252 no define. Se
# pregunta por bytes y sin traducir: es lo que decide si `enc2utf8()` alcanza.
.con_bytes_sin_windows_1252 <- function(textos) {
  !is.na(textos) & grepl(
    "[\\x81\\x8D\\x8F\\x90\\x9D]", textos, perl = TRUE, useBytes = TRUE
  )
}

# Las celdas `latin1` que la igualdad de R no lee como las lee el paquete.
.indices_latin1_sin_windows_1252 <- function(x) {
  if (!is.character(x) || !length(x)) return(integer())
  # Un `NA` no tiene marca (`Encoding()` lo da `unknown`), asi que no hace falta
  # descartarlo aparte: se pregunta por cada columna de cada tabla, y casi
  # siempre para contestar que no hay ninguna.
  latin1 <- which(Encoding(x) == "latin1")
  if (!length(latin1)) return(integer())
  latin1[.con_bytes_sin_windows_1252(x[latin1])]
}

# Si dos celdas, dos filas o dos columnas son el mismo dato se decide con la
# lectura de las acciones de texto (`.texto_para_operar()`), no con la de R. La
# igualdad de R -`==`, `unique()`, `duplicated()`, `identical()`, `match()`-
# traduce una cadena `latin1` con `enc2utf8()`, y esos cinco bytes pasan a ser el
# texto `<81>`: una celda `latin1` y la misma en UTF-8 contaban como dos valores,
# dos filas que solo diferian en la marca no eran duplicadas, y la misma celda
# `latin1` era igual al texto de cuatro letras `<81>`, que es otro dato.
#
# Solo se convierten esas celdas. Con las demas la igualdad de R ya coincide
# con la del paquete, y dejarlas como llegaron no le cobra nada a una columna
# sin esos bytes, que son casi todas. La copia es para comparar: nada de lo que
# se publica sale de aca.
.leer_latin1_sin_windows_1252 <- function(x) {
  if (is.factor(x)) {
    niveles <- levels(x)
    cambiar <- .indices_latin1_sin_windows_1252(niveles)
    if (!length(cambiar)) return(x)
    niveles[cambiar] <- .latin1_a_utf8(niveles[cambiar])
    # Dos niveles que eran el mismo texto quedan en uno, y sus codigos tambien:
    # si no, el factor seguiria separando lo que la lectura ya junto.
    unicos <- unique(niveles)
    atributos <- attributes(x)
    codigos <- match(niveles, unicos)[as.integer(x)]
    atributos$levels <- unicos
    attributes(codigos) <- atributos
    return(codigos)
  }
  cambiar <- .indices_latin1_sin_windows_1252(x)
  if (!length(cambiar)) return(x)
  x[cambiar] <- .latin1_a_utf8(x[cambiar])
  x
}

.leer_latin1_sin_windows_1252_tabla <- function(datos) {
  if (!inherits(datos, "data.frame") || !ncol(datos)) return(datos)
  cambiar <- which(vapply(datos, function(columna) {
    texto <- if (is.factor(columna)) levels(columna) else columna
    length(.indices_latin1_sin_windows_1252(texto)) > 0L
  }, logical(1L)))
  if (!length(cambiar)) return(datos)
  # `[[<-` sobre un `data.table` le deja la referencia interna invalida y
  # avisa en el proximo `:=`: la copia para comparar se arma como `data.frame`.
  if (inherits(datos, "data.table")) {
    datos <- as.data.frame(datos, stringsAsFactors = FALSE)
  }
  for (i in cambiar) datos[[i]] <- .leer_latin1_sin_windows_1252(datos[[i]])
  datos
}

# Deja cada valor en una forma segura para `trimws()` y las expresiones
# regulares. Las cadenas ilegibles sin marca quedan intactas: la accion que las
# recibe decide no tocarlas, en vez de inventar una codificacion.
.texto_para_operar <- function(textos, marcas = c("unknown", "bytes")) {
  textos <- as.character(textos)
  if (length(textos) == 1L && !is.na(textos)) {
    marca <- Encoding(textos)
    if (identical(marca, "latin1")) return(.latin1_a_utf8(textos))
    if (marca %in% marcas && validUTF8(textos)) Encoding(textos) <- "UTF-8"
    return(textos)
  }
  if (.todo_ascii(textos)) return(textos)
  textos <- .declarar_utf8_valido(textos, marcas = marcas)
  marcas_texto <- Encoding(textos)
  if (!any(marcas_texto == "latin1")) return(textos)
  .latin1_a_utf8(textos, marcas = marcas_texto)
}

# Mide caracteres sin pedirle a R que interprete una cadena que se declaro como
# bytes o que trae una secuencia invalida. En esos casos no hay una cantidad de
# caracteres que el paquete pueda afirmar: se devuelve NA, mientras el largo en
# bytes sigue disponible para los topes y las claves.
.nchar_texto_seguro <- function(textos) {
  textos <- as.character(textos)
  if (!length(textos)) return(integer())
  latin1 <- !is.na(textos) & Encoding(textos) == "latin1"
  if (any(latin1)) textos[latin1] <- enc2utf8(textos[latin1])
  validos <- !is.na(textos)
  if (any(validos)) {
    trabajo <- textos[validos]
    interpretables <- !is.na(trabajo) &
      Encoding(trabajo) %in% c("unknown", "bytes") & validUTF8(trabajo)
    if (any(interpretables)) {
      marcados <- trabajo[interpretables]
      Encoding(marcados) <- "UTF-8"
      trabajo[interpretables] <- marcados
    }
    invalidos <- !is.na(trabajo) & !validUTF8(trabajo)
    if (any(invalidos)) trabajo[invalidos] <- NA_character_
    textos[validos] <- trabajo
  }
  nchar(textos, type = "chars", allowNA = TRUE)
}

# Deja el vector en un estado que las operaciones Unicode puedan leer sin
# depender del locale.
# Los que ya son UTF-8 valido se MARCAN -conserva los acentos, que es lo que el
# pliegue necesita-; los que no, se reparan con `iconv(sub = "byte")`, que es
# determinista aunque quede feo. Lo marcado UTF-8 se deja como esta.
#
# Lo marcado `latin1` se CONVIERTE, y la reparacion lee los bytes como UTF-8.
# Las dos cosas dependian del locale: `chartr()` traduce un
# `latin1` al nativo, y bajo `C` lo escapaba -la I con tilde `latin1` bajaba a
# `s<cd>` y no a la i con tilde que da una sesion UTF-8-; y `iconv()` sin `from`
# lee la cadena en la codificacion de la sesion, asi que bajo `C` una celda con
# un byte suelto perdia tambien sus letras validas (`jos<c3><a9>` contra la e
# con tilde). `iconv()` de `latin1` a UTF-8, y de UTF-8 a UTF-8, no miran el
# locale.
.textos_para_plegar <- function(textos) {
  if (!length(textos)) return(textos)
  textos <- .texto_para_operar(textos)
  sin_marca <- !is.na(textos) & Encoding(textos) %in% c("unknown", "bytes")
  if (!any(sin_marca)) return(textos)
  irreparables <- sin_marca
  irreparables[sin_marca] <- !validUTF8(textos[sin_marca])
  if (any(irreparables)) {
    rotos <- textos[irreparables]
    Encoding(rotos) <- "bytes"
    textos[irreparables] <- iconv(rotos, from = "UTF-8", to = "UTF-8", sub = "byte")
  }
  textos
}

# `chartr()` para cualquier texto. No lee U+FFFE ni U+FFFF -los da por UTF-8
# invalido, aunque `validUTF8()` y las expresiones regulares los aceptan-, y con
# una sola celda que los traiga abortaba el perfil entero ("invalid input ... in
# 'utf8towcs'"). A `stringdist` le pasa lo mismo (`.textos_para_distancia()`); al
# resto de lo que usa el paquete, no. Traduce caracter por caracter, asi
# que en esas celdas se traduce el resto y esos dos quedan como estan. No se
# escapan, como el byte suelto de `.textos_para_plegar()`: son texto valido, y lo
# que sale de aca tambien lo escribe `aplicar()`.
#
# Solo se paga cuando `chartr()` fallo; con cualquier otro motivo el error es el
# suyo. Todo el paquete traduce por aca.
.chartr_texto <- function(origen, destino, x) {
  tryCatch(chartr(origen, destino, x), error = function(e) {
    if (!is.character(x)) x <- as.character(x)
    con <- !is.na(x) & Encoding(x) != "latin1" &
      grepl("\\xEF\\xBF[\\xBE\\xBF]", x, perl = TRUE, useBytes = TRUE)
    puntos <- lapply(x[con], utf8ToInt)
    planos <- unlist(puntos)
    if (!length(planos) || anyNA(planos)) .detener(e)
    legibles <- setdiff(unique(planos), c(0xFFFEL, 0xFFFFL))
    traducidos <- utf8ToInt(chartr(origen, destino, intToUtf8(legibles)))
    lugar <- match(planos, legibles)
    planos[!is.na(lugar)] <- traducidos[lugar[!is.na(lugar)]]
    celdas <- split(planos, rep(seq_along(puntos), lengths(puntos)))
    x[con] <- vapply(celdas, intToUtf8, character(1L), USE.NAMES = FALSE)
    x[!con] <- chartr(origen, destino, x[!con])
    x
  })
}

# Minusculas ASCII que no dependen del locale. Para el vocabulario del propio
# paquete y de los motores -palabras de SQL, tipos, `PRIMARY`, digitos
# hexadecimales-: `tolower()` y `toupper()` consultan `LC_CTYPE` aun sobre ASCII
# -bajo un locale turco la `I` baja a la i sin punto y la `i` sube a la I con
# punto-, y `chartr()` con dos alfabetos ASCII no lo consulta.
.MINUSCULAS_ASCII <- "abcdefghijklmnopqrstuvwxyz"
.MAYUSCULAS_ASCII <- "ABCDEFGHIJKLMNOPQRSTUVWXYZ"
.minusculas_ascii <- function(x) {
  .chartr_texto(.MAYUSCULAS_ASCII, .MINUSCULAS_ASCII, x)
}
.mayusculas_ascii <- function(x) {
  .chartr_texto(.MINUSCULAS_ASCII, .MAYUSCULAS_ASCII, x)
}

# Un patron que casa sin distinguir la caja ASCII, con clases explicitas y no con
# `ignore.case = TRUE` ni `(?i)`. Sobre texto ASCII R no entra en modo UTF, y TRE
# y PCRE pliegan con las tablas de caja del locale: bajo un locale turco la `I` y
# la `i` no se pliegan, y `grepl("abril", "ABRIL", ignore.case = TRUE)` da FALSE
# -`ABRIL 2024` dejaba de ser fecha y `point(1 2)` de ser WKT-. Cada
# letra ASCII fuera de un escape y de una clase entre corchetes se escribe con sus
# dos cajas -`abril` pasa a `[aA][bB][rR][iI][lL]`-, que casa igual en cualquier
# locale y en los dos motores. Una clase entre corchetes se deja como esta y
# tiene que traer ya las dos cajas de cada letra; un modificador `(?i)` o similar
# se rechaza. No agrega grupos: las referencias `\1` siguen apuntando al mismo.
# Los patrones son del paquete, asi que la traduccion se guarda una vez.
.regex_sin_caja <- local({
  memoria <- new.env(parent = emptyenv())
  function(patron) {
    if (!is.character(patron) || length(patron) != 1L || is.na(patron) ||
        !nzchar(patron)) {
      .detener("`patron` debe ser un texto no vac\u00edo.", call. = FALSE)
    }
    hecho <- get0(patron, envir = memoria, inherits = FALSE)
    if (!is.null(hecho)) return(hecho)
    piezas <- regmatches(patron, gregexpr(paste0(
      "\\\\[pPx]\\{[^}]*\\}|\\\\[\\s\\S]|",
      "\\[\\^?\\]?(?:\\[:[a-z]+:\\]|\\\\[pPx]\\{[^}]*\\}|\\\\[\\s\\S]|[^]\\\\])*\\]|",
      "\\(\\?P?<[A-Za-z_][A-Za-z0-9_]*>|\\(\\?[A-Za-z^-]|[\\s\\S]"
    ), patron, perl = TRUE))[[1L]]
    letra <- function(x) grepl("^[A-Za-z]$", x, perl = TRUE)
    salida <- vapply(piezas, function(pieza) {
      if (startsWith(pieza, "(?") && grepl("^\\(\\?[A-Za-z^-]$", pieza, perl = TRUE)) {
        .detener("El patr\u00f3n trae un modificador en l\u00ednea: ", pieza, call. = FALSE)
      }
      if (startsWith(pieza, "[") && nchar(pieza, type = "bytes") > 1L) {
        cuerpo <- gsub(
          "\\[:[a-z]+:\\]|\\\\[pPx]\\{[^}]*\\}|\\\\[\\s\\S]", "", pieza,
          perl = TRUE
        )
        letras <- regmatches(cuerpo, gregexpr("[A-Za-z]", cuerpo, perl = TRUE))[[1L]]
        cerrada <- all(.minusculas_ascii(letras) %in% letras) &&
          all(.mayusculas_ascii(letras) %in% letras)
        if (!cerrada) {
          .detener("La clase ", pieza, " no trae las dos cajas de sus letras.",
               call. = FALSE)
        }
        return(pieza)
      }
      if (letra(pieza)) {
        return(paste0("[", .minusculas_ascii(pieza), .mayusculas_ascii(pieza), "]"))
      }
      pieza
    }, character(1L), USE.NAMES = FALSE)
    hecho <- paste(salida, collapse = "")
    assign(patron, hecho, envir = memoria)
    hecho
  }
})

.normalizacion_minusculas_vector <- local({
  mapa <- c(.MAPA_MINUSCULAS_ACENTUADAS, .MAPA_MINUSCULAS_OTROS_ALFABETOS)
  origen <- paste0(
    intToUtf8(strtoi(names(mapa), base = 16L), multiple = TRUE),
    collapse = ""
  )
  destino <- paste0(
    intToUtf8(unname(mapa), multiple = TRUE),
    collapse = ""
  )
  function(textos, no_ascii = NULL) {
    # `chartr()` interpreta el texto SEGUN EL LOCALE cuando la cadena no declara
    # su codificacion, y aborta con "invalid input multibyte string" si los bytes
    # no son validos ahi. Un CSV en espanol leido con `read.csv()` sale con
    # `Encoding()` en `unknown` -es el caso mas comun que existe- y bajo
    # `LC_CTYPE=C` esos bytes no son interpretables: `perfilar()` moria con un
    # error crudo de R. El comentario de `.clave_bytes()` en `R/utils.R` ya
    # nombraba este mismo defecto para el orden; faltaba aplicarlo aca.
    #
    # No alcanza con `.clave_bytes()`: repara, pero deja los acentos escapados
    # como bytes -`caf<c3><89>` y `caf<c3><a9>`-, y entonces `CAFE` con tilde y
    # `cafe` con tilde dejan de plegarse juntos, que es justo lo que esta
    # funcion existe para hacer. Hay que MARCAR lo que ya es UTF-8 valido, y
    # reparar solo lo que no lo es.
    textos <- .textos_para_plegar(textos)
    # El mapa solo tiene letras no ASCII: sobre una celda ASCII no cambia nada,
    # y pasarle la columna entera obligaba a `chartr()` a leer en UTF-8 cada
    # celda. Se aplica a las celdas que pueden tener una de esas letras;
    # `no_ascii`, si llega, es la mascara de antes de plegar, que las contiene.
    textos <- .en_celdas_no_ascii(
      textos, function(x) .chartr_texto(origen, destino, x), no_ascii
    )
    # El ASCII se baja con `chartr()`, no con `tolower()`: lo que no esta en el
    # mapa se conserva igual en cualquier locale, y la `I` no se vuelve U+0131
    # bajo un locale turco.
    .minusculas_ascii(textos)
  }
})

# Pliegue para COMPARAR un valor protegido con sus variantes, que no es el de la
# normalizacion: alla se conservan los acentos -`papa` y `papá` son palabras
# distintas-, y aca todo lo cosmetico se pliega porque el error caro es publicar
# el nombre de una persona. Se midio por donde se escapaba:
# fuera del latin occidental (vietnamita sin marcas, griego, cirilico, armenio y
# georgiano en otra caja, ancho completo y medio ancho, ligaduras, letras
# matematicas), con el valor en otra codificacion, y con el valor ESCAPADO, que
# es como el paquete publica un espacio duro o un salto de linea.
#
# Lo que hace, en este orden:
#
#   1. Deshace los escapes con que el paquete publica lo que no se ve
#      (`.desescapar_para_comparar()`): el barrido compara el valor crudo contra
#      el texto ya publicado, y en ese texto un espacio duro es `<U+00A0>`.
#   2. Todo pasa a UTF-8 valido. Lo marcado `latin1` se convierte; lo que no
#      declara codificacion y es UTF-8 valido se marca; y en lo que no lo es se
#      conservan las secuencias UTF-8 validas y cada byte suelto se lee como
#      CP1252 (`.reparar_utf8_por_byte()`). Leer la celda ENTERA como latin1
#      rompia las letras validas de una celda con un solo byte cortado, y latin1
#      convierte en controles los bytes 0x80-0x9F que en CP1252 -lo que escribe
#      Windows- son letras de apellidos: `s` y `z` con caron, `oe`.
#   3. Cada letra o digito pasa a su forma plegada con el mapa generado de
#      Unicode (`data-raw/mapa_pliegue_comparar.R`): caja, compatibilidad y
#      marcas en un paso.
#   4. La transliteracion del paquete y el pliegue ASCII terminan lo que el
#      mapa deja: `ae` por la ligadura, `o` por la O con trazo.
#
# El costo de este pliegue era casi todo fijo: `chartr()` arma su tabla con el
# mapa entero -tres mil pares- en cada llamada, unos 0,6 ms aunque la entrada sea
# una palabra, y la proteccion lo llama cientos de veces por informe con pocos
# textos cada vez (160 llamadas en `analizar()` sobre la tabla de ejemplo, 12
# textos de mediana). Dos atajos, que dan lo mismo que el camino largo:
#
#   - La entrada toda ASCII. Ningun caracter ASCII esta en los mapas -ni en el
#     de Unicode, ni en la transliteracion, ni en las minusculas acentuadas- ni
#     casa las letras modificadoras: de todo el camino solo le toca la caja
#     ASCII. Eran 92 de las 138 llamadas que no venian vacias.
#   - El mapa reducido a los caracteres que aparecen. `chartr()` cambia cada
#     caracter por separado, y el mapa no tiene guiones -que `chartr()` lee como
#     rango- ni origenes repetidos: el par de un caracter que no esta en la
#     entrada no cambia nada. Averiguar cuales estan cuesta por caracter, y
#     pasados unos 60 KB de entrada cuesta mas que la tabla entera (medido): desde
#     32 KB va el mapa entero, cuyo costo fijo ya no pesa.
#
# `atajos = FALSE` recorre siempre el camino largo; es la referencia con que se
# prueban los atajos.
.plegar_para_comparar <- local({
  codigos_uno <- strtoi(names(.PLIEGUE_COMPARAR_UNO), base = 16L)
  destinos_uno <- unname(.PLIEGUE_COMPARAR_UNO)
  letras_origen_uno <- intToUtf8(codigos_uno, multiple = TRUE)
  letras_destino_uno <- intToUtf8(destinos_uno, multiple = TRUE)
  origen_uno <- paste0(letras_origen_uno, collapse = "")
  destino_uno <- paste0(letras_destino_uno, collapse = "")
  tope_mapa_reducido <- 32768
  fuentes_varios <- strtoi(names(.PLIEGUE_COMPARAR_VARIOS), base = 16L)
  destinos_varios <- vapply(
    strsplit(unname(.PLIEGUE_COMPARAR_VARIOS), " ", fixed = TRUE),
    function(hex) intToUtf8(strtoi(hex, base = 16L)),
    character(1L)
  )
  clase_varios <- paste0(
    "[", paste0(intToUtf8(fuentes_varios, multiple = TRUE), collapse = ""), "]"
  )
  sigma_final <- intToUtf8(0x03C2)
  sigma <- intToUtf8(0x03C3)
  # `desescapar`: solo para el TEXTO PUBLICADO, nunca para el valor protegido. Un
  # valor con una barra literal -el usuario de dominio `CORP` barra `nrodriguez`-
  # desescapado perdia la `n` y no se reconocia en su propia cita. `invalidos`:
  # como se lee lo que no es UTF-8 valido, byte por byte conservando las
  # secuencias validas, o la celda entera como CP1252; quien compara mira las
  # dos, porque un par latin1 puede ser por azar una letra UTF-8 valida.
  function(textos, desescapar = FALSE, invalidos = c("por_byte", "entero"),
           atajos = TRUE) {
    invalidos <- match.arg(invalidos)
    textos <- as.character(textos)
    if (!length(textos)) return(textos)
    if (desescapar) textos <- .desescapar_para_comparar(textos)
    # Despues de desescapar: el escape `<lupa-byte:E9>` es ASCII y lo que deja no.
    if (atajos && .es_ascii(textos)) return(.minusculas_ascii(textos))
    marcas <- Encoding(textos)
    presentes <- !is.na(textos)
    en_latin1 <- presentes & marcas == "latin1"
    if (any(en_latin1)) {
      textos[en_latin1] <- iconv(textos[en_latin1], from = "latin1", to = "UTF-8")
    }
    # Tambien lo marcado UTF-8 que no lo es: `paste0()` de un texto UTF-8 con un
    # byte suelto marca el resultado como UTF-8, y `chartr()` aborta sobre el.
    sin_marca <- presentes & (marcas %in% c("unknown", "bytes") |
                                (marcas == "UTF-8" & !validUTF8(textos)))
    if (any(sin_marca)) {
      validos <- sin_marca & validUTF8(textos)
      if (any(validos)) {
        marcados <- textos[validos]
        Encoding(marcados) <- "UTF-8"
        textos[validos] <- marcados
      }
      rotos <- sin_marca & !validos
      if (any(rotos)) {
        textos[rotos] <- if (identical(invalidos, "por_byte")) {
          .reparar_utf8_por_byte(textos[rotos])
        } else {
          .leer_entero_cp1252(textos[rotos])
        }
      }
    }
    # Aca todo lo presente es UTF-8 valido, marcado o ASCII; si no lo fuera, el
    # camino largo.
    puntos <- NULL
    if (atajos &&
        sum(nchar(textos[presentes], type = "bytes")) <= tope_mapa_reducido &&
        all(validUTF8(textos[presentes])) &&
        !any(Encoding(textos[presentes]) %in% c("latin1", "bytes"))) {
      puntos <- unique(utf8ToInt(paste0(textos[presentes], collapse = "")))
      if (anyNA(puntos)) puntos <- NULL
    }
    if (is.null(puntos)) {
      textos <- .chartr_texto(origen_uno, destino_uno, textos)
      con_varios <- presentes & grepl(clase_varios, textos, perl = TRUE)
    } else {
      cuales <- match(puntos, codigos_uno)
      mapeados <- cuales[!is.na(cuales)]
      if (length(mapeados)) {
        textos <- .chartr_texto(
          paste0(letras_origen_uno[mapeados], collapse = ""),
          paste0(letras_destino_uno[mapeados], collapse = ""), textos
        )
      }
      # Los caracteres que quedan despues del mapa: si ninguno tiene pliegue de
      # varios caracteres, la clase no casa en ningun texto.
      quedan <- c(puntos[is.na(cuales)], destinos_uno[mapeados])
      con_varios <- if (any(quedan %in% fuentes_varios)) {
        presentes & grepl(clase_varios, textos, perl = TRUE)
      } else {
        rep(FALSE, length(textos))
      }
    }
    if (any(con_varios)) {
      textos[con_varios] <- vapply(textos[con_varios], function(texto) {
        puntos <- utf8ToInt(texto)
        if (anyNA(puntos)) return(texto)
        partes <- intToUtf8(puntos, multiple = TRUE)
        cuales <- match(puntos, fuentes_varios)
        partes[!is.na(cuales)] <- destinos_varios[cuales[!is.na(cuales)]]
        paste0(partes, collapse = "")
      }, character(1L), USE.NAMES = FALSE)
    }
    # Las letras modificadoras que son un acento con lugar propio -el agudo
    # U+02CA, el grave, el circunflejo, el caron, el macron, las marcas de acento
    # y de largo: U+02C6 a U+02D1- se borran como las tildes. Para Unicode son
    # letras (`Lm`), el mapa las conservaba y nada mas las sacaba: el nombre
    # protegido escrito con el agudo modificador en lugar de la tilde se
    # publicaba, mientras con el acento U+00B4, que es un signo, se tapaba.
    # Medido.
    #
    # Y tambien el resto de las letras modificadoras que hacen de acento
    # o de apostrofo: la prima U+02B9, el apostrofo modificador U+02BC -el que la
    # ayuda acepta en ASCII-, los semianillos, el circunflejo bajo U+A788, la
    # tilde vertical U+2E2F, y las del armenio y el n'ko. Doce de cuarenta y
    # cinco con nombre de acento quedaban: el nombre protegido escrito con una
    # de ellas en lugar de la tilde se publicaba. Va todo el bloque de las
    # letras modificadoras de espaciado (U+02B0 a U+02FF): lo que alli es una
    # letra con forma de compatibilidad -la h volada- ya lo plego el mapa, como
    # a la ele con tilde U+AB5E, que es una letra y queda como tal. Solo
    # pegadas a una letra, que es donde hacen de acento: entre cifras, la prima
    # sigue sin unir un numero, como dice la ayuda.
    textos <- gsub(paste0(
      "(?<=\\p{L})[\u02b0-\u02ff\u0559\u07f4\u07f5\u2e2f\ua788]|",
      "[\u02b0-\u02ff\u0559\u07f4\u07f5\u2e2f\ua788](?=\\p{L})"
    ), "", textos, perl = TRUE)
    textos <- .transliterar_ascii(textos)
    textos <- .normalizacion_minusculas_vector(textos)
    gsub(sigma_final, sigma, textos, fixed = TRUE)
  }
})

# Las formas con que el paquete publica lo que no se ve, vueltas a lo que eran:
# `<U+00A0>` y ` ` al caracter, `\xe9` y `<lupa-byte:E9>` al byte, y los
# controles escritos `\n`, `\t` -que al comparar son separadores- a un espacio.
# Solo para comparar: el texto publicado no se toca. Se aplica a las agujas y a
# las celdas por igual, asi que un valor que de verdad contiene `<U+00A0>` como
# texto se compara igual de los dos lados.
.desescapar_para_comparar <- local({
  patron <- paste0(
    "<U\\+[0-9A-Fa-f]{4,6}>|<lupa-byte:[0-9A-Fa-f]+>|",
    "\\\\x[0-9A-Fa-f]{2}|\\\\u[0-9A-Fa-f]{4}|\\\\U[0-9A-Fa-f]{8}|",
    "\\\\[ntrvf\"\\\\]"
  )
  como_bytes <- function(x) rawToChar(charToRaw(x))
  decodificar <- function(token) {
    if (startsWith(token, "<lupa-byte:")) {
      hex <- substr(token, 12L, nchar(token) - 1L)
      if (nchar(hex) %% 2L) return(" ")
      bytes <- strtoi(substring(
        hex, seq(1L, nchar(hex), 2L), seq(2L, nchar(hex), 2L)
      ), base = 16L)
      bytes[bytes == 0L] <- 32L
      return(rawToChar(as.raw(bytes)))
    }
    if (startsWith(token, "<U+")) {
      codigo <- strtoi(substr(token, 4L, nchar(token) - 1L), base = 16L)
    } else if (startsWith(token, "\\x")) {
      byte <- strtoi(substr(token, 3L, 4L), base = 16L)
      return(rawToChar(as.raw(if (byte == 0L) 32L else byte)))
    } else if (startsWith(token, "\\u") || startsWith(token, "\\U")) {
      codigo <- strtoi(substr(token, 3L, nchar(token)), base = 16L)
    } else {
      letra <- substr(token, 2L, 2L)
      return(if (letra %in% c("\"", "\\")) letra else " ")
    }
    if (is.na(codigo) || codigo <= 0L || codigo > 0x10FFFF ||
        (codigo >= 0xD800 && codigo <= 0xDFFF)) {
      return(" ")
    }
    como_bytes(intToUtf8(codigo))
  }
  function(textos) {
    con <- !is.na(textos) &
      grepl(patron, textos, perl = TRUE, useBytes = TRUE)
    if (!any(con)) return(textos)
    elegidos <- textos[con]
    Encoding(elegidos) <- "bytes"
    coincidencias <- gregexpr(patron, elegidos, perl = TRUE, useBytes = TRUE)
    regmatches(elegidos, coincidencias) <- lapply(
      regmatches(elegidos, coincidencias),
      function(tokens) vapply(tokens, decodificar, character(1L), USE.NAMES = FALSE)
    )
    elegidos <- vapply(elegidos, como_bytes, character(1L), USE.NAMES = FALSE)
    textos[con] <- elegidos
    textos
  }
})

# Lo que no es UTF-8 valido, sin tirar lo que si lo es: `iconv()` de UTF-8 a
# UTF-8 marca cada byte invalido como `<xx>`, y cada uno se lee como CP1252 -o
# latin1 en los cinco bytes que CP1252 no define-. Una celda con un solo byte
# cortado conserva asi sus letras validas.
.reparar_utf8_por_byte <- local({
  tabla <- NULL
  function(textos) {
    if (is.null(tabla)) {
      tabla <<- vapply(0x80:0xFF, function(byte) {
        crudo <- rawToChar(as.raw(byte))
        cp1252 <- iconv(crudo, from = "CP1252", to = "UTF-8")
        if (is.na(cp1252)) cp1252 <- intToUtf8(byte)
        cp1252
      }, character(1L))
    }
    Encoding(textos) <- "bytes"
    marcados <- iconv(textos, from = "UTF-8", to = "UTF-8", sub = "byte")
    coincidencias <- gregexpr("<[0-9a-f]{2}>", marcados, useBytes = TRUE)
    regmatches(marcados, coincidencias) <- lapply(
      regmatches(marcados, coincidencias),
      function(tokens) {
        tabla[strtoi(substr(tokens, 2L, 3L), base = 16L) - 127L]
      }
    )
    salida <- vapply(marcados, function(x) rawToChar(charToRaw(x)),
                     character(1L), USE.NAMES = FALSE)
    validos <- validUTF8(salida)
    Encoding(salida[validos]) <- "UTF-8"
    salida
  }
})

# Mayusculas y forma titulo SIN depender del locale, para las acciones de caja
# del plan de limpieza. Usaban `toupper()`, `tolower()` y `\b` de PCRE: el titulo
# ponia la mayuscula DESPUES de una letra acentuada -`Pena` con enie salia
# `PenA`, `Angel` con tilde `aNgel`- porque sin `(*UCP)` la letra acentuada no es
# de palabra, y bajo `C` lo no ASCII quedaba sin tocar. Es el mismo mapa de la
# normalizacion, al reves; la I con punto y la doble ese mayuscula no se
# invierten, porque `i` y la doble ese minuscula tienen su propia mayuscula.
.a_mayusculas_vector <- local({
  mapa <- c(.MAPA_MINUSCULAS_ACENTUADAS, .MAPA_MINUSCULAS_OTROS_ALFABETOS)
  mapa <- mapa[!names(mapa) %in% c("0130", "1E9E")]
  minusculas <- c(unname(mapa), 0x03C2L)
  mayusculas <- c(strtoi(names(mapa), base = 16L), 0x03A3L)
  unicas <- !duplicated(minusculas)
  origen <- paste0(intToUtf8(minusculas[unicas], multiple = TRUE), collapse = "")
  destino <- paste0(intToUtf8(mayusculas[unicas], multiple = TRUE), collapse = "")
  function(textos) {
    textos <- .textos_para_plegar(textos)
    .mayusculas_ascii(.chartr_texto(origen, destino, textos))
  }
})

# Cada palabra con su inicial en mayuscula y el resto en minuscula. Empieza
# palabra la letra que no sigue a otra letra ni a una marca combinante: `o'neil`
# da `O'Neil`, que es la salvedad que el plan ya declara.
.a_titulo_vector <- function(textos) {
  textos <- .normalizacion_minusculas_vector(textos)
  validos <- !is.na(textos) & validUTF8(textos)
  if (!any(validos)) return(textos)
  elegidos <- textos[validos]
  coincidencias <- gregexpr("(?<![\\p{L}\\p{M}])\\p{L}", elegidos, perl = TRUE)
  regmatches(elegidos, coincidencias) <- lapply(
    regmatches(elegidos, coincidencias), .a_mayusculas_vector
  )
  textos[validos] <- elegidos
  textos
}

# Lo que no es UTF-8 valido leido ENTERO como CP1252: latin1 y despues los
# controles C1 a las letras que esos bytes son en Windows-1252.
.leer_entero_cp1252 <- local({
  origen <- NULL
  destino <- NULL
  function(textos) {
    if (is.null(origen)) {
      tabla <- .REFERENCIAS_HTML_WINDOWS_1252
      origen <<- paste0(intToUtf8(as.integer(names(tabla)), multiple = TRUE),
                        collapse = "")
      destino <<- paste0(intToUtf8(unname(tabla), multiple = TRUE), collapse = "")
    }
    Encoding(textos) <- "bytes"
    salida <- iconv(textos, from = "latin1", to = "UTF-8")
    .chartr_texto(origen, destino, salida)
  }
})
