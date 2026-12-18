# Una columna con MAS DE UNA DIMENSION -una matriz o un arreglo guardados en un
# `data.frame` con `I()`- no es una columna de valores por fila, y se resume
# aparte. La regla estaba escrita dos veces y las dos versiones NO coincidian:
# aca se preguntaba `is.matrix(x)`, que es FALSE para un arreglo de tres
# dimensiones, mientras `perfilar()` si contaba los arreglos. Consecuencia
# medida: sobre una tabla de CUATRO filas, la columna de un arreglo 4x2x2
# publicaba `n = 16` -los elementos del arreglo-, `n_distintos = 16`,
# `minimo 1`, `maximo 16`, y de ahi salia un hallazgo `posible_identificador`.
# Una cifra cuya unidad no es la fila, publicada al lado del conteo de filas de
# la tabla.
#
# Una columna `data.frame` anidada -la que deja `jsonlite::fromJSON()` o un
# tibble empaquetado con `tidyr::pack()`- es el caso hermano que la regla no
# enumeraba: no es matriz ni arreglo, caia por el camino comun, y `is.na()`
# sobre ella devuelve una matriz de CELDAS. Medido: doce filas con 27 celdas
# ausentes publicaban `n_faltantes = 27`, `prop_faltantes = 2.25` y una traza
# con indices hasta 34, filas que la tabla no tiene. Es compuesta por la misma
# razon que la matriz: varios valores por fila, sin una semantica de celda que
# el paquete pueda inventar.
.es_arreglo_compuesto <- function(x) {
  is.matrix(x) || (is.array(x) && length(dim(x)) > 1L)
}
.es_columna_compuesta <- function(x) {
  .es_arreglo_compuesto(x) || is.data.frame(x) || .es_columna_sin_escritura(x)
}

# Una columna cuyos valores no se pueden escribir como texto entra por la misma
# puerta que la matriz y la tabla anidada: el paquete no tiene un valor por fila
# que leer, y cualquier escritura que eligiera inventaria el dato. El caso medido
# es la `vctrs_rcrd` -varios campos por fila, como una tabla
# anidada sin serlo-, sobre la que `as.character()` y `format()` abortan, igual
# que sobre un `vctrs_vctr` sin conversion declarada. Abortaba 22 de las 29
# llamadas del catalogo desde tres sitios distintos -los formatos de fecha, el
# clasificador de datos personales y la identidad de las relaciones-, porque el
# paquete solo trataba como lista lo que sobrevivia a `as.character()`. Tampoco
# se lee como numero (`as.double()` aborta igual); y aunque una clase se dejara
# leer como numero, las etapas de texto abortarian sobre ella: lo que decide es
# la escritura.
#
# Se pregunta por la PROPIEDAD y no por la clase, una vez por columna, y con eso
# las etapas que ya preguntan `.es_columna_compuesta()` la declaran
# `tipo_compuesto_no_analizado` en vez de tocarla. La prueba es sobre el prefijo
# vacio: la conversion de estas clases se decide por el tipo y no por los
# valores, asi que cuesta lo mismo sobre diez filas que sobre diez millones.
# Las clases de base que siempre se escriben no pagan ni eso.
#
# Una clase sin metodo de `[` lo pierde al recortar -`x[0L]` es un `double`
# comun-, y la pregunta es sobre la clase: el prefijo vacio se arma con sus
# atributos. Si ni eso se puede armar, no se decide: la columna sigue por el
# camino de siempre.
.es_columna_sin_escritura <- function(x) {
  if (!is.object(x) || is.data.frame(x)) return(FALSE)
  if (is.factor(x) || inherits(x, c("Date", "POSIXt", "difftime"))) {
    return(FALSE)
  }
  vacia <- tryCatch(x[0L], error = function(e) NULL)
  if (is.null(vacia) || !identical(oldClass(vacia), oldClass(x))) {
    vacia <- tryCatch({
      atributos <- attributes(x)
      atributos[c("names", "dim", "dimnames", "row.names")] <- NULL
      prefijo <- unclass(x)[0L]
      attributes(prefijo) <- atributos
      prefijo
    }, error = function(e) NULL)
    if (is.null(vacia)) return(FALSE)
  }
  inherits(
    tryCatch(as.character(vacia), error = function(e) e), "error"
  )
}
.moda_columna <- function(x, claves = NULL, sobre = NULL) {
  validos <- !is.na(x)
  # Dos ausencias distintas, y la diferencia importa: sin valores validos la
  # frecuencia es cero porque se conto y no hay ninguno; sobre una columna de
  # listas no se pudo contar, y eso es NA. Confundirlas hacia que un hallazgo
  # informara cero afectados sobre datos validos.
  if (!any(validos)) {
    return(list(valor = NA_character_, frecuencia = 0L))
  }
  if (is.list(x)) {
    return(list(valor = NA_character_, frecuencia = NA_integer_))
  }
  # `integer64` tiene rama propia, y hace falta.
  #
  # `bit64` NO registra sus metodos S3 cuando solo esta cargado -medido:
  # `getS3method("as.character", "integer64", optional = TRUE)` devuelve `NULL`
  # dentro del espacio de nombres-. Ahi cualquier operacion de base sobre una
  # columna `integer64` la degrada a `double` y REINTERPRETA SUS BITS: `x[1]`,
  # `c()`, `unique()` y `unlist()` lo hacen. Medido sobre una columna con
  # 9007199254740992 y 9007199254740993, la moda publicada era
  # `4.4501477170144e-308`, que son los bits del primero leidos como `double`.
  # Con `bit64` adjunto en la sesion del usuario salia bien: el numero publicado
  # dependia de lo que el usuario tuviera cargado.
  #
  # Se trabaja con el texto exacto -que conserva el valor- y el desempate se
  # calcula aparte sobre el orden numerico, para no cambiar el criterio respecto
  # de una columna `double` equivalente.
  if (inherits(x, "integer64")) {
    if (!.bit64_disponible()) {
      return(list(valor = NA_character_, frecuencia = NA_integer_))
    }
    etiquetas <- bit64::as.character.integer64(x)
    etiquetas <- etiquetas[validos]
    if (!length(etiquetas)) {
      return(list(valor = NA_character_, frecuencia = 0L))
    }
    distintos <- unique(etiquetas)
    frecuencias <- tabulate(match(etiquetas, distintos), nbins = length(distintos))
    maximas <- which(frecuencias == max(frecuencias))
    if (length(maximas) > 1L) {
      numericos <- bit64::as.integer64(distintos[maximas])
      maximas <- maximas[.orden_por_bytes(bit64::rank.integer64(numericos))]
    }
    posicion <- maximas[[1L]]
    return(list(valor = distintos[[posicion]],
                frecuencia = as.integer(frecuencias[[posicion]])))
  }
  # Los valores invalidos no se pueden leer como texto, pero si se pueden
  # comparar por su representacion de bytes. La clave es solo para igualdad y
  # desempate: la moda publicada sigue siendo el valor almacenado original.
  if (is.character(x) || is.factor(x)) {
    if (is.null(claves)) claves <- .clave_bytes(x)
    validos_clave <- !is.na(x) & !is.na(claves)
    if (!any(validos_clave)) {
      return(list(valor = NA_character_, frecuencia = 0L))
    }
    sobre <- .mapa_distintos_bloques(claves)
    por_bloques <- .moda_mapa_distintos(sobre)
    if (!is.null(por_bloques)) {
      indice <- match(por_bloques$valor, claves, nomatch = 0L)
      if (length(indice) && indice[[1L]] > 0L) {
        return(list(
          valor = .texto_valor(x[indice[[1L]]]),
          frecuencia = por_bloques$frecuencia
        ))
      }
    }
    valores <- claves[validos_clave]
    unicos <- unique(valores)
    indices <- match(valores, unicos)
    frecuencias <- tabulate(indices, nbins = length(unicos))
    maximas <- which(frecuencias == max(frecuencias))
    if (length(maximas) > 1L) {
      orden <- .orden_seguro(unicos[maximas])
      if (length(orden) == length(maximas)) maximas <- maximas[orden]
    }
    posicion <- maximas[[1L]]
    indice <- which(validos_clave)[match(unicos[[posicion]], valores)]
    return(list(
      valor = .texto_valor(x[indice[[1L]]]),
      frecuencia = as.integer(frecuencias[[posicion]])
    ))
  }
  # `sobre`: el mapa de distintos de `x`, si quien llama ya lo armo.
  por_bloques <- .moda_mapa_distintos(
    if (is.null(sobre)) .mapa_distintos_bloques(x) else sobre
  )
  if (!is.null(por_bloques)) return(por_bloques)
  valores <- x[validos]
  unicos <- unique(valores)
  # `unique()` devuelve en orden de aparicion y `which.max()` toma el primer
  # maximo, asi que ante un empate la moda salia por el orden de las filas: la
  # columna 1,2,3,0,-4 daba moda 1, y la misma columna invertida daba -4. El
  # veredicto no puede depender de la forma fisica de la tabla.
  #
  # El desempate es por valor ascendente, que es el mismo criterio que ya usaba
  # la via DBI -`ORDER BY frecuencia DESC, columna ASC`- y estaba documentado
  # solo de aquel lado. Ahora las dos puertas dan la misma moda sobre los mismos
  # datos.
  #
  # `method = "radix"` en texto: el orden por omision depende de la
  # configuracion regional, y con eso el desempate cambiaria de una maquina a
  # otra. Es el mismo cuidado que en el recorte del vocabulario.
  # `order()` no sabe ordenar todos los tipos: sobre una columna de blobs
  # (`raw`) tira "unimplemented type 'raw' in 'orderVector1'". Se ordena por una
  # clave equivalente donde hace falta, y si aun asi no se puede, se deja el
  # orden de aparicion: es peor que ordenar, pero mucho mejor que romper el
  # perfil entero por una columna exotica.
  orden <- .orden_seguro(unicos)
  if (length(orden) == length(unicos)) unicos <- unicos[orden]
  indices <- match(valores, unicos)
  frecuencias <- tabulate(indices, nbins = length(unicos))
  posicion <- which.max(frecuencias)
  list(
    valor = .texto_moda(unicos[posicion]),
    frecuencia = as.integer(frecuencias[[posicion]])
  )
}

.resumen_longitud <- function(x) {
  if (!is.character(x) && !is.factor(x)) {
    return(c(minimo = NA_real_, maximo = NA_real_, media = NA_real_,
             n_resumidas = NA_real_))
  }
  .resumen_longitudes_bloques(x)
}

# Un entero escrito sin nada mas, partido como lo compara el paquete: sus cifras
# sin `+` ni ceros a la izquierda, si es negativo, y el texto que lo identifica,
# el de `.texto_identidad()` y de `integer64`. "-0" es el cero: no es negativo,
# y el extremo que lo tiene es "0". Contado como negativo, la columna
# `c("-0", "5", "9007199254740993")` publicaba `minimo_exacto = "-0"` y
# `n_negativos = 1`.
.partes_entero_texto <- function(texto) {
  sin_mas <- sub("^\\+", "", texto)
  digitos <- sub("^0+(?=[0-9])", "", sub("^-", "", sin_mas), perl = TRUE)
  negativos <- startsWith(sin_mas, "-") & digitos != "0"
  identidad <- digitos
  identidad[negativos] <- paste0("-", digitos[negativos])
  list(digitos = digitos, negativos = negativos, identidad = identidad)
}

# Un texto numerico que identifica un centinela declarado conserva ese valor y
# no el doble que resulte de leerlo. `R_strtod()` acumula las cifras en
# `long double`, y donde ese tipo es un doble -macOS sobre arm64- un entero de
# mas de 2^53 llega a otro doble: "1152921504606846976", que es 2^60, se leia
# 2^60 - 128. La identidad comun tambien cubre las formas regionales y la
# escritura corta de fracciones.
.centinelas_enteros_por_texto <- function(texto, valores,
                                          sentinelas_numericos,
                                          convencion = NULL,
                                          identidades = NULL) {
  if (!length(sentinelas_numericos) || length(texto) != length(valores)) {
    return(valores)
  }
  posicion <- identidades
  if (is.null(posicion)) {
    posicion <- .identidades_sentinelas_texto(
      texto, sentinelas_numericos, convencion, valores_leidos = valores
    )
  }
  cuales <- !is.na(posicion)
  valores[cuales] <- as.double(sentinelas_numericos[posicion[cuales]])
  valores
}

# Un entero escrito como TEXTO por encima de 2^53 no sobrevive al doble, y el
# resumen publicaba el redondeo como si fuera el dato: sobre la columna
# `c("9007199254740993", "9007199254740994", "9007199254740995")` -tres impares-
# se publicaba `minimo = 9007199254740992` y `maximo = 9007199254740996`, dos
# valores que NINGUNA fila contiene, con `estado_resumen_cuantitativo =
# "calculados"`. La decision ya estaba tomada para `integer64` -medidas en `NA`,
# extremos exactos como texto y `omitidos_precision`- y este camino la esquivaba
# por llegar como texto. Es la misma columna y ahora recibe la misma respuesta.
#
# Las comparaciones se hacen por longitud y con `method = "radix"`: comparar
# decimales con `<` depende del locale, y este paquete ya se quemo con eso.
#
# Los centinelas declarados salen antes de todo, con la regla de la rama
# numerica y de `integer64`: no entran en los extremos, los conteos ni la
# mediana, y se cuentan como excluidos. Se reconocen por el texto que
# identifica al numero (`.texto_identidad()`, la comparacion de `integer64`).
# Esta rama no los sacaba: con `-999` declarado publicaba `minimo_exacto =
# "-999"` y `n_negativos = 1`, mientras `integer64` con los mismos valores
# publicaba el menor de los otros. Si sin ellos ningun valor pasa de 2^53, la
# columna es la de un resumen comun y se devuelve `NULL`.
#
# `pesos`, cuantas filas tiene cada valor de `texto`: la via DBI pasa los
# valores distintos de la columna con sus cuentas, y los conteos y las
# centrales salen de las filas, como sobre la columna entera. Sin `pesos` cada
# valor es una fila.
#
# `legibles`, los textos que se leen como numero. Los demas -una cadena de
# ausencia como `S/D`, un texto suelto- quedan fuera de las magnitudes y se
# cuentan como excluidos en otro lado: no pueden apagar la guarda de los que
# si son enteros. Con un `S/D` declarado se publicaba `9007199254740992` como
# maximo de una columna cuyo maximo es `9007199254740993`. Lo legible que no es
# finito (`Inf`, `NaN`, `1e400`) tampoco entra: `no_finitos` lo marca, y se
# cuenta como excluido.
#
# La guarda mira lo que entra en las magnitudes, sea cual sea el tipo inferido:
# un decimal declarado como ausencia hacia inferir `doble` y la apagaba. Con
# decimales entre los valores que entran, los extremos salen del texto con sus
# cifras (`.extremos_exactos_con_fraccion()`); la mediana y los conteos, de
# `valores` (los dobles leidos), y la mediana se publica si sus centrales caben
# exactas.
#
# Y mira el numero, no como esta escrito: `9007199254740993.0` es el mismo entero
# que `9007199254740993`, y con la parte decimal no entraba en la guarda: se
# publicaba `9007199254740992` como `calculados`. Un decimal que pasa de 2^53
# tampoco cabe, porque ahi el doble no distingue ni las unidades. La notacion
# cientifica queda afuera: no dice todas sus cifras. `convencion` es la decimal de
# la columna.
.extremos_enteros_texto_fuera_de_precision <- function(
    texto, tipo, sentinelas_numericos = numeric(), mascara_ausencia = NULL,
    pesos = NULL, legibles = NULL, no_finitos = NULL, valores = NULL,
    convencion = NULL) {
  # La compuerta no lee el tipo inferido: un decimal declarado como ausencia
  # hacia inferir `doble` y apagaba la guarda de los enteros que si entran en
  # las magnitudes. Vale para toda columna numerica.
  if (!as.character(tipo)[1L] %in% c("entero", "doble")) return(NULL)
  # Sin ninguna lectura que llegue a 2^53 no hay nada que mirar: el redondeo es
  # monotono, y un entero escrito que pasa de 2^53 - 1 se lee como 2^53 o mas.
  if (is.numeric(valores) && length(valores) == length(texto) &&
      !any(!is.nan(valores) & abs(valores) >= 2^53, na.rm = TRUE)) {
    return(NULL)
  }
  leido <- if (is.logical(legibles) && length(legibles) == length(texto)) {
    legibles | (is.logical(mascara_ausencia) &
                  length(mascara_ausencia) == length(texto) &
                  mascara_ausencia %in% TRUE)
  } else TRUE
  indices_presentes <- which(!is.na(texto) & nzchar(texto) & leido)
  presentes <- texto[indices_presentes]
  if (!length(presentes)) return(NULL)
  # Lo legible que no es finito (`Inf`, `NaN`, `1e400`) queda fuera de las
  # magnitudes y se cuenta como excluido, como en el resumen comun, con el
  # mismo desglose: la guarda decide solo las magnitudes que el redondeo
  # cambia, y `n_nan` y `n_infinito_*` (y el hallazgo que los lee) no lo son.
  n_no_finitos <- 0
  desglose <- c(n_nan = 0, n_infinito_positivo = 0, n_infinito_negativo = 0)
  if (is.logical(no_finitos) && length(no_finitos) == length(texto)) {
    afuera <- no_finitos %in% TRUE & !is.na(texto) & !(
      is.logical(mascara_ausencia) &
        length(mascara_ausencia) == length(texto) & mascara_ausencia %in% TRUE
    )
    peso <- if (is.null(pesos)) rep(1, length(texto)) else as.numeric(pesos)
    n_no_finitos <- sum(peso[afuera])
    if (is.numeric(valores) && length(valores) == length(texto)) {
      desglose <- c(
        n_nan = sum(peso[afuera & is.nan(valores)]),
        n_infinito_positivo = sum(peso[
          afuera & is.infinite(valores) & valores > 0
        ]),
        n_infinito_negativo = sum(peso[
          afuera & is.infinite(valores) & valores < 0
        ])
      )
    }
  }
  if (is.null(pesos)) {
    n_no_finitos <- as.integer(n_no_finitos)
    desglose <- vapply(desglose, as.integer, integer(1L))
  }
  filas <- if (is.null(pesos)) {
    rep(1, length(presentes))
  } else as.numeric(pesos)[indices_presentes]
  # Las cuentas de una fila por valor son `integer`, como siempre; con pesos
  # se cuentan en doble: pasan de 2^31 en una tabla de miles de millones.
  contar <- if (is.null(pesos)) function(v) as.integer(sum(v)) else sum
  # Los centinelas y las cadenas numericas declaradas salen antes de mirar la
  # forma de los valores: son ausencia, y no entran en las magnitudes.
  n_sentinelas <- 0L
  centinela <- if (is.logical(mascara_ausencia) &&
                   length(mascara_ausencia) == length(texto)) {
    mascara_ausencia[indices_presentes] %in% TRUE
  } else if (length(sentinelas_numericos)) {
    !is.na(.identidades_sentinelas_texto(presentes, sentinelas_numericos))
  } else rep(FALSE, length(presentes))
  if (any(centinela)) {
    n_sentinelas <- contar(filas[centinela])
    presentes <- presentes[!centinela]
    filas <- filas[!centinela]
    indices_presentes <- indices_presentes[!centinela]
  }
  if (!length(presentes)) return(NULL)
  # Lo que entra en las magnitudes. Los numeros escritos con todas sus cifras se
  # miran por su texto; una notacion cientifica no dice todas sus cifras, pero
  # tampoco apaga la guarda.
  escritos <- .partes_numero_escrito(presentes, convencion)
  if (!any(escritos$completo)) return(NULL)
  limite <- "9007199254740991"
  partes <- .partes_entero_texto(escritos$entera[escritos$completo])
  enteros <- escritos$completo & !escritos$con_fraccion
  negativos <- partes$negativos
  digitos <- partes$digitos
  largo <- nchar(digitos)
  # Con fraccion, el propio limite ya se pasa: `9007199254740991.5` se lee 2^53.
  excede <- any(largo > nchar(limite) | (
    digitos == limite & escritos$con_fraccion[escritos$completo]
  ))
  if (!excede) {
    iguales <- digitos[largo == nchar(limite)]
    if (length(iguales)) {
      mayor <- .sort_por_bytes(c(iguales, limite), method = "radix",
                    decreasing = TRUE)[[1L]]
      excede <- !identical(mayor, limite)
    }
  }
  if (!excede) return(NULL)
  # Con valores que no son enteros escritos la guarda corre igual. Los extremos
  # salen del texto; la mediana y los conteos, de los dobles leidos.
  if (!all(enteros)) {
    leidos <- if (is.numeric(valores) && length(valores) == length(texto)) {
      as.numeric(valores)[indices_presentes]
    } else suppressWarnings(as.numeric(presentes))
    # El redondeo es monotono: el orden de los dobles es el de los valores, y
    # las centrales leidas son el redondeo de las exactas.
    orden <- .orden_por_bytes(leidos)
    acumuladas <- cumsum(filas[orden])
    n <- acumuladas[length(acumuladas)]
    posicion <- function(k) leidos[orden][which(acumuladas >= k)[[1L]]]
    centrales <- if (n %% 2 == 1) {
      posicion((n + 1) %/% 2)
    } else c(posicion(n %/% 2), posicion(n %/% 2 + 1))
    extremos <- .extremos_exactos_con_fraccion(
      presentes, escritos, convencion, leidos
    )
    return(list(
      minimo_exacto = extremos$minimo, maximo_exacto = extremos$maximo,
      n_ceros = contar(filas[leidos == 0]),
      n_negativos = contar(filas[leidos < 0]),
      centrales = centrales,
      n_sentinelas = n_sentinelas, n_no_finitos = n_no_finitos,
      desglose_no_finitos = desglose
    ))
  }
  filas <- filas[enteros]
  mayor_magnitud <- function(v) {
    v[.orden_por_bytes(nchar(v), v, method = "radix", decreasing = TRUE)][[1L]]
  }
  menor_magnitud <- function(v) {
    v[.orden_por_bytes(nchar(v), v, method = "radix")][[1L]]
  }
  positivos <- digitos[!negativos]
  magnitudes_negativas <- digitos[negativos]
  maximo <- if (length(positivos)) {
    mayor_magnitud(positivos)
  } else {
    paste0("-", menor_magnitud(magnitudes_negativas))
  }
  minimo <- if (length(magnitudes_negativas)) {
    paste0("-", mayor_magnitud(magnitudes_negativas))
  } else {
    menor_magnitud(positivos)
  }
  # Las centrales por valor, con el mismo orden: los negativos de mayor a menor
  # magnitud y despues los demas de menor a mayor. La mediana la decide
  # `.mediana_centrales_exactas()`, como la de un `integer64`. Un "-0" ya es el
  # cero y va con los demas.
  debajo <- digitos[negativos]
  encima <- digitos[!negativos]
  orden_debajo <- .orden_por_bytes(
    nchar(debajo), debajo, method = "radix", decreasing = TRUE
  )
  orden_encima <- .orden_por_bytes(nchar(encima), encima, method = "radix")
  # `paste0("-", character())` da "-": sin negativos no se pega nada.
  ordenados <- c(
    if (length(debajo)) paste0("-", debajo[orden_debajo]),
    encima[orden_encima]
  )
  filas_ordenadas <- c(filas[negativos][orden_debajo],
                       filas[!negativos][orden_encima])
  n <- sum(filas_ordenadas)
  # Las posiciones `(n + 1) %/% 2` y `(n + 2) %/% 2` del orden por valor,
  # contadas en filas: con un peso por valor son los mismos indices de siempre.
  acumuladas <- cumsum(filas_ordenadas)
  posicion <- function(k) which(acumuladas >= k)[[1L]]
  centrales <- if (n %% 2 == 1) {
    ordenados[posicion((n + 1) %/% 2)]
  } else {
    ordenados[c(posicion(n %/% 2), posicion(n %/% 2 + 1))]
  }
  list(
    minimo_exacto = minimo, maximo_exacto = maximo,
    n_ceros = contar(filas[digitos == "0"]),
    n_negativos = contar(filas[negativos]),
    centrales = centrales,
    n_sentinelas = n_sentinelas, n_no_finitos = n_no_finitos,
    desglose_no_finitos = desglose
  )
}

# El menor y el mayor de una columna con algun valor que no es un entero
# escrito, con todas sus cifras: `9007199254740993`, `-3.5`. Medido: con un solo
# `12.50` entre enteros no quedaba ninguno de los dos, y el hallazgo mandaba a
# usarlos. Se comparan como texto: el signo, cuantas cifras enteras, esas cifras y
# la fraccion sin sus ceros finales. Un numero en notacion cientifica no dice sus
# cifras: si por su doble (`leidos`; el redondeo es monotono) puede ser el extremo,
# ese extremo queda en `NA`.
.extremos_exactos_con_fraccion <- function(presentes, escritos, convencion,
                                           leidos) {
  completo <- escritos$completo
  entera <- escritos$entera[completo]
  digitos <- .partes_entero_texto(entera)$digitos
  decimal <- escritos$con_fraccion[completo]
  fraccion <- character(length(digitos))
  fraccion[decimal] <- sub("0+$", "", sub("^[^.]*[.]", "", .normalizar_numeros_texto(
    presentes[completo][decimal], convencion, recortado = TRUE
  )))
  negativos <- startsWith(entera, "-") & (digitos != "0" | decimal)
  dobles <- leidos[completo]
  sin_cifras <- leidos[!completo]
  extremo <- function(mayor) {
    # El maximo es el de mayor magnitud de los que no son negativos o, si no hay,
    # el de menor magnitud de los que si. El minimo, al reves.
    de_ese_lado <- if (mayor) !negativos else negativos
    alejado <- any(de_ese_lado)
    cuales <- which(if (alejado) de_ese_lado else !de_ese_lado)
    largo <- nchar(digitos[cuales])
    cuales <- cuales[largo == if (alejado) max(largo) else min(largo)]
    cual <- cuales[[.orden_por_bytes(
      digitos[cuales], fraccion[cuales], method = "radix", decreasing = alejado
    )[[1L]]]]
    doble <- dobles[[cual]]
    if (!isTRUE(all(if (mayor) sin_cifras < doble else sin_cifras > doble))) {
      return(NA_character_)
    }
    paste0(
      if (negativos[[cual]]) "-", digitos[[cual]],
      if (decimal[[cual]]) paste0(".", fraccion[[cual]])
    )
  }
  list(minimo = extremo(FALSE), maximo = extremo(TRUE))
}

# Un numero escrito con todas sus cifras, leido con la convencion de la columna:
# `completo` si lo es (sin exponente), su parte `entera` con el signo, y si tiene
# una fraccion que no es cero.
.partes_numero_escrito <- function(texto, convencion = NULL) {
  normalizado <- .normalizar_numeros_texto(texto, convencion, recortado = TRUE)
  completo <- !is.na(normalizado) &
    grepl("^[+-]?[0-9]+(?:[.][0-9]+)?$", normalizado, perl = TRUE)
  list(
    completo = completo, entera = sub("[.].*$", "", normalizado),
    con_fraccion = completo & grepl("[.]0*[1-9]", normalizado, perl = TRUE)
  )
}

.valores_cuantitativos <- function(x, inferencia, formatos,
                                   meses_texto = NULL, vocabulario = NULL,
                                   valores_preparados = NULL,
                                   sentinelas_numericos = numeric(),
                                   regla = NULL, pesos = NULL) {
  if (is.list(regla) && is.list(regla[["numeros"]])) {
    sentinelas_numericos <- .sentinelas_numericos_declarados(
      regla[["numeros"]][["lista"]]
    )
  }
  if (inherits(x, "POSIXt")) {
    return(list(valores = as.numeric(x), clase = "fecha-hora",
                n_fechas_resumidas = sum(is.finite(x)),
                n_fechas_excluidas_granularidad = 0L))
  }
  if (inherits(x, "Date")) {
    # `is.finite()` y no `!is.na()`: una fecha puede ser `Inf` -`f[2] <- Inf` sobre
    # un `Date` alcanza- y el resumen la deja afuera, asi que contarla como
    # resumida publica un universo que no se midio. La rama `POSIXt` de arriba ya
    # usaba `is.finite()`: era la misma pregunta contestada con dos expresiones, y
    # sobre el mismo dato una decia 2 y la otra 3.
    return(list(valores = as.numeric(x) * 86400, clase = "fecha",
                n_fechas_resumidas = sum(is.finite(x)),
                n_fechas_excluidas_granularidad = 0L))
  }
  if (inherits(x, "integer64")) {
    return(list(valores = x, clase = "integer64",
                n_fechas_resumidas = NA_integer_,
                n_fechas_excluidas_granularidad = NA_integer_))
  }
  # `difftime` se abstenia del resumen entero -todo en `NA` y
  # `estado_resumen_cuantitativo = "no_aplica"`-, y el motivo escrito era que sin
  # una unidad publicada no se publica el numero. Con el campo `unidad` ese motivo
  # ya no vale: la fila publica `days`, `hours` o lo que la columna declare al lado
  # de sus cifras.
  #
  # Era ademas el unico que se abstenia: `Date` y `POSIXt` publican `desvio` en
  # segundos desde antes. Seguir absteniendose era la inconsistencia, no la
  # prudencia. `is.numeric()` da FALSE sobre un `difftime`, asi que sin esta rama
  # caia hasta `clase = "ninguna"`.
  #
  # Los valores van en la unidad DECLARADA por la columna, sin convertir a
  # segundos: convertirlos publicaria un numero que no esta en la columna, y la
  # unidad que viaja es la que `.unidad_del_resumen()` lee del mismo atributo.
  if (inherits(x, "difftime")) {
    return(list(valores = as.numeric(x), clase = "numero",
                n_fechas_resumidas = NA_integer_,
                n_fechas_excluidas_granularidad = NA_integer_,
                n_valores_excluidos_resumen = 0L,
                estado = "calculados"))
  }
  if (is.numeric(x)) {
    return(list(valores = as.numeric(x), clase = "numero",
                n_fechas_resumidas = NA_integer_,
                n_fechas_excluidas_granularidad = NA_integer_,
                n_valores_excluidos_resumen = 0L,
                estado = "calculados"))
  }
  if (is.character(x) || is.factor(x)) {
    if (inferencia$tipo %in% c("entero", "doble")) {
      texto <- .recortar_borde_texto(as.character(x))
      # Con la convencion decimal que el perfil publica para la columna, no con
      # un `sub(",", ".")` propio: ver `.leer_numeros_texto()`. Lo que esa
      # convencion no puede leer se cuenta abajo como excluido.
      valores <- .leer_numeros_texto(
        texto, inferencia[["convencion_numero_texto"]]
      )
      identidades_sentinelas <- .identidades_sentinelas_texto(
        texto, sentinelas_numericos,
        inferencia[["convencion_numero_texto"]], valores_leidos = valores,
        recortado = TRUE
      )
      valores <- .centinelas_enteros_por_texto(
        texto, valores, sentinelas_numericos,
        inferencia[["convencion_numero_texto"]], identidades_sentinelas
      )
      mascara_sentinelas_texto <- !is.na(identidades_sentinelas)
      cadenas_numericas_declaradas <-
        .mascara_cadenas_numericas_declaradas(x, inferencia, regla)
      if (length(cadenas_numericas_declaradas) ==
          length(mascara_sentinelas_texto)) {
        mascara_sentinelas_texto <- mascara_sentinelas_texto |
          cadenas_numericas_declaradas
      }
      indices_sentinelas_numericos <- !is.na(identidades_sentinelas)
      if (any(indices_sentinelas_numericos)) {
        valores[indices_sentinelas_numericos] <- as.double(
          sentinelas_numericos[identidades_sentinelas[
            indices_sentinelas_numericos
          ]]
        )
      }
      # Los textos presentes que no llegan a numero no son NA de origen y no
      # pueden desaparecer sin dejar alcance.
      #
      # Esto NO depende del muestreo, y estaba escrito como si dependiera: la
      # rama tenia un `else 0L` literal, heredado de que el pendiente que la
      # origino hablaba de `muestra`. La conversion descarta lo que no puede
      # leer haya muestra o no. Medido sobre mil valores -900 que dicen "100",
      # sesenta "1.234,5" y cuarenta "no-numero"-, la MISMA columna informaba
      # `n_valores_excluidos_resumen = 0` con estado `calculados` sin muestrear,
      # y 100 con `calculados_sobre_valores` con `muestra = 50`. Los cien
      # valores quedaban afuera en los dos casos; lo unico que cambiaba era si
      # se decia.
      # `!is.na(x)` y no `nzchar(texto)`: el recorte convierte `" "` en `""`, y el
      # `nzchar()` descartaba los blancos de la cuenta. Un blanco NO es una
      # ausencia declarada -el paquete lo cuenta en `n_blancos`, lo sospecha en
      # `n_faltantes_disfrazados` y deja `n_faltantes` en cero-, asi que su
      # exclusion se declara como cualquier otra. Medido sobre mil filas -900
      # que dicen "10" y 100 en blanco-: la media publicada era 10 sobre 900
      # valores, con `n_valores_excluidos_resumen = 0` y estado `calculados`,
      # mientras los mismos 100 como texto ilegible si se declaraban.
      #
      # `NA` sigue afuera de la cuenta, y debe: ahi la ausencia esta declarada y
      # se informa en `n_faltantes`, que es su lugar.
      n_excluidas <- as.integer(sum(
        !is.na(x) & is.na(valores) & !is.nan(valores)
      ))
      # Un entero escrito que el doble lee como infinito es un valor de la
      # columna, y su texto lo da exacto: entra en la guarda de precision.
      # `1e400` no es un entero escrito y queda fuera, como `Inf`.
      desbordados <- if (any(is.infinite(valores))) {
        is.infinite(valores) & .partes_numero_escrito(
          texto, inferencia[["convencion_numero_texto"]]
        )$completo
      } else rep(FALSE, length(valores))
      return(list(valores = valores, clase = "numero",
                  n_fechas_resumidas = NA_integer_,
                  n_fechas_excluidas_granularidad = NA_integer_,
                  n_valores_excluidos_resumen = n_excluidas,
                  mascara_sentinelas_texto = mascara_sentinelas_texto,
                  # La clasificacion de la guarda: un entero escrito que el
                  # doble lee como infinito es un valor, no un no finito. La
                  # leen el resumen, sus limites de Tukey y las trazas.
                  desbordados = desbordados,
                  fuera_de_precision =
                    .extremos_enteros_texto_fuera_de_precision(
                      texto, inferencia$tipo, sentinelas_numericos,
                      convencion = inferencia[["convencion_numero_texto"]],
                      mascara_ausencia = mascara_sentinelas_texto,
                      pesos = pesos,
                      legibles = is.finite(valores) | desbordados,
                      no_finitos = (!is.na(valores) & !is.finite(valores) |
                        is.nan(valores)) & !desbordados,
                      valores = valores
                    ),
                  estado = if (n_excluidas > 0L) {
                    "calculados_sobre_valores"
                  } else "calculados"))
    }
    if (inferencia$tipo %in% c("fecha", "fecha-hora")) {
      muestreado <- isTRUE(inferencia$muestreado)
      granularidades <- if (is.data.frame(formatos) &&
          "granularidad" %in% names(formatos)) {
        formatos$granularidad[formatos$estado == "confirmado"]
      } else character()
      tiene_mes <- any(granularidades == "mes")
      tiene_dia <- any(granularidades == "dia")
      # `granularidad_incompleta` esta definido para "una columna de periodos
      # expresados SOLO como mes y ano", y se aplicaba mirando unicamente los
      # formatos CONFIRMADOS: una columna con tres fechas `03/04/2023` -dia,
      # ambiguas, candidatas- y un `01/2023` caia aca y publicaba ese estado,
      # culpando a la granularidad de un bloqueo que era de la ambiguedad
      # dia/mes. Si hay formatos de dia aunque sean candidatos, la columna no es
      # de periodos mensuales y sigue el camino general, donde lo que no se pudo
      # leer se cuenta y se declara.
      granularidades_candidatas <- if (is.data.frame(formatos) &&
          all(c("granularidad", "estado") %in% names(formatos))) {
        formatos$granularidad[formatos$estado == "candidato"]
      } else character()
      tiene_dia_candidato <- any(granularidades_candidatas == "dia")
      if (tiene_mes && !tiene_dia && !tiene_dia_candidato) {
        presentes <- .presentes_para_convertir(x)
        return(list(
          valores = numeric(), clase = "fecha_granularidad_incompleta",
          n_fechas_resumidas = 0L,
          n_fechas_excluidas_granularidad = if (muestreado) {
            as.integer(sum(presentes))
          } else {
            sum(formatos$n[formatos$estado == "confirmado" &
              formatos$granularidad == "mes"], na.rm = TRUE)
          },
          # El campo general cuenta TODO valor presente que no sostiene el
          # resumen -la documentacion lo dice con esas palabras, "sea un periodo
          # de mes o un texto que ningun formato pudo leer"- y aca quedaba en
          # `NA`: una columna de periodos mensuales publicaba `NA` excluidos
          # mientras `n_fechas_excluidas_granularidad` contaba tres. No depende
          # del muestreo: en esta rama ningun valor presente entra al resumen.
          n_valores_excluidos_resumen = as.integer(sum(presentes))
        ))
      }
      fechas <- .parsear_fechas(
        x, formatos, meses_texto = meses_texto, vocabulario = vocabulario,
        valores_preparados = valores_preparados
      )
      excluidas <- if (tiene_mes) {
        sum(formatos$n[formatos$estado == "confirmado" &
          formatos$granularidad == "mes"], na.rm = TRUE)
      } else 0L
      # Un blanco es un valor PRESENTE que no llego a fecha, igual que un texto
      # ilegible: el recorte lo deja en `""` y un `nzchar()` lo descartaba de la
      # cuenta. No es una ausencia declarada -eso es `NA`, y se informa en
      # `n_faltantes`-. Mismo arreglo que en la conversion a numero.
      presentes <- !is.na(x)
      # Todo lo que esta presente y no llego a fecha: los periodos de mes, que
      # no se convierten a proposito, y lo que ningun formato pudo leer. No
      # depende del muestreo -la conversion descarta igual- y por eso ya no se
      # calcula solo cuando `muestreado`.
      no_entraron <- as.integer(sum(presentes & is.na(fechas)))
      return(list(
        valores = as.numeric(fechas), clase = inferencia$tipo,
        # El estado nombra la RAZON, y `calculados_sobre_dias` nombra una:
        # quedaron afuera periodos de mes. Cuando no hay ninguno y lo que quedo
        # afuera son valores que ningun formato pudo leer -blancos, texto
        # ilegible-, la razon es otra y se usa el mismo vocabulario que la
        # conversion a numero. Antes las dos decian `calculados_sobre_dias`, y
        # quien lo leyera buscaba una granularidad que no existia.
        estado = if (tiene_mes) {
          "calculados_sobre_dias"
        } else if (no_entraron > 0L) {
          "calculados_sobre_valores"
        } else "calculados",
        n_fechas_resumidas = sum(is.finite(fechas)),
        # Los dos campos cuentan cosas distintas, y hubo una tanda en que
        # contaron la misma: con muestra, los fallos de PARSEO se sumaban al
        # campo que se llama `granularidad`, asi que una columna con noventa
        # fechas solo-mes y diez ilegibles publicaba cien "excluidas por
        # granularidad" y quien lo leyera buscaba una granularidad que explicaba
        # noventa de esos cien.
        #
        # `n_fechas_excluidas_granularidad` cuenta lo que su nombre dice: las
        # fechas que quedaron fuera por ser de granularidad mes.
        #
        # Con muestra no se puede: ese numero sale de `formatos$n`, que esta
        # contado SOBRE LA MUESTRA, mientras el resumen corre sobre la columna
        # entera. Publicarlo daria 4 donde son 90. Atribuir la causa exigiria
        # rehacer la deteccion sobre todo, que es justo el costo que el muestreo
        # existe para evitar. Entonces se informa `NA`, siguiendo la regla que el
        # paquete ya declara en su `\value`: cuando el camino no puede conocer un
        # conteo, informa NA y nunca cero. El total sigue estando, sin atribuir,
        # en `n_valores_excluidos_resumen`.
        n_fechas_excluidas_granularidad = if (muestreado) {
          NA_integer_
        } else {
          excluidas
        },
        # `n_valores_excluidos_resumen` es el campo general del paquete para
        # "valores presentes que no sostienen el resumen", cualquiera sea la
        # causa; la granularidad es un subconjunto suyo.
        n_valores_excluidos_resumen = no_entraron
      ))
    }
  }
  list(valores = numeric(), clase = "ninguna",
       n_fechas_resumidas = NA_integer_,
       n_fechas_excluidas_granularidad = NA_integer_,
       n_valores_excluidos_resumen = NA_integer_)
}

# Cuantas veces el hueco mas grande tiene que superar al tipico para que el
# valor que lo abre deje de ser cola y pase a ser anomalia.
#
# El numero no se eligio: se barrio. Sobre un banco de quince columnas con la
# respuesta conocida, contando por separado los dos errores -callar un dato malo
# cuesta mas que hablar de mas-, la meseta sin errores va de 10 a 50:
#
#     6, 8    ->  habla de mas 2 veces
#     10 a 50 ->  sin errores
#     75 o mas -> calla un dato malo
#
# Estaba en 10, pegado al borde inferior. 20 queda dentro de la meseta con
# margen de los dos lados, y del lado que importa -callar- el margen es mayor.
# Los otros dos umbrales se barrieron igual: la densidad no da errores entre 0,2
# y 0,6 y esta en 0,5; el minimo de distintos no da errores entre 3 y 15 y esta
# en 5. Los tres estan en el centro de su meseta, no en un borde.
.FACTOR_SALTO_ESCALA <- 20

# La otra via: el hueco mas grande como proporcion del rango. Las numeraciones
# reales del banco no pasan de 0,067 y los casos a informar arrancan en 0,409.
.PROPORCION_SALTO_ESCALA <- 0.25

# Umbrales con que se decide que una columna entera es una numeracion densa. Los
# usan la memoria (`.resumen_secuencia_entera()`) y la guarda de las consultas
# agregadas (`.faltantes_dbi_mapa()`): una sola definicion, para que el mismo
# dato reciba el mismo veredicto venga de un data.frame o de una base.
.UMBRAL_DENSIDAD_SECUENCIA_ENTERA <- 0.8
.MIN_DISTINTOS_SECUENCIA_ENTERA <- 20L

.resumen_secuencia_entera <- function(x, inferencia, formatos,
                                      umbral_densidad = .UMBRAL_DENSIDAD_SECUENCIA_ENTERA,
                                      min_distintos = .MIN_DISTINTOS_SECUENCIA_ENTERA,
                                      cuantitativos = NULL,
                                      sentinelas_numericos = NULL,
                                      ausencia = NULL) {
  vacio <- list(
    densa = FALSE, densidad = NA_real_, n_posiciones = NA_real_,
    n_huecos = NA_real_, hueco_maximo = NA_real_, salto_de_escala = FALSE,
    moda_sobresale = FALSE, no_evaluada = FALSE,
    motivo_no_evaluada = NA_character_,
    umbral_densidad = umbral_densidad,
    min_distintos = as.integer(min_distintos)
  )
  # Se miraba el tipo inferido y solo se aceptaba `entero`, pero unas lineas mas
  # abajo se comprueba que todos los valores sean enteros, que es la condicion
  # real. La del tipo dejaba afuera a las columnas guardadas como `double` con
  # valores enteros -que es como llegan casi todas por la puerta DBI, y como las
  # devuelven varios lectores de CSV-, asi que el mismo codigo se describia
  # distinto segun como estuviera almacenado. Medido: un codigo 1..284 con 179
  # valores fuera de los limites de Tukey se callaba como `integer` y se
  # senalaba como `double`.
  # `integer64` es la TERCERA forma de guardar lo mismo, y quedo afuera cuando
  # se agrego `doble` a esta lista. Medido: la columna `1:1000` se publica como
  # `posible_identificador` guardada en `entero` o en `double`, y como
  # `faltantes_disfrazados` guardada en `integer64` -porque sin secuencia densa
  # detectada, el `999` que trae la lista por omision de centinelas deja de estar
  # protegido por "esto es una numeracion"-. El mismo dato, dos hallazgos
  # distintos, decididos por el almacenamiento.
  #
  # Se creia que esto no podia depender de `bit64` porque no esta en Imports:
  # alcanzaria con el texto de `inferencia$tipo`. La medicion demostro lo
  # contrario: `as.numeric()` sobre un `integer64` sin sus metodos S3
  # registrados reinterpreta los bits y convierte 1, 2, 3... en denormales.
  # `requireNamespace()` registra esos metodos aunque el paquete no este
  # adjunto. Si no esta instalado, la secuencia queda declarada como no
  # evaluada en vez de publicar un `FALSE` inventado.
  # Los valores se llevan a `double` para medir la secuencia; con
  # identificadores por encima de 2^53 eso perderia precision, y por eso se
  # comprueba antes -si no entran, no se mide y se declara vacio, que es lo que
  # corresponde: no se inventa una densidad sobre numeros redondeados-.
  if (!as.character(inferencia$tipo) %in% c("entero", "doble", "integer64")) {
    return(vacio)
  }
  if (is.null(cuantitativos)) {
    cuantitativos <- .valores_cuantitativos(x, inferencia, formatos)
  }
  if (!identical(cuantitativos$clase, "numero") &&
      !identical(cuantitativos$clase, "integer64")) {
    return(vacio)
  }
  if (identical(cuantitativos$clase, "integer64") &&
      !.bit64_disponible()) {
    vacio$densa <- NA
    vacio$salto_de_escala <- NA
    vacio$moda_sobresale <- NA
    vacio$no_evaluada <- TRUE
    vacio$motivo_no_evaluada <-
      "No se pudo evaluar la secuencia entera porque falta el paquete opcional 'bit64'."
    return(vacio)
  }
  presentes <- !is.na(x)
  # La ausencia declarada no es una posicion de la numeracion: un `-5555`
  # declarado en `1:40` publicaba 5.595 posiciones, densidad 0,006 y un salto de
  # escala, al lado de un `minimo` de 1 que ya lo dejaba afuera. Ver
  # `.mascara_ausencia_declarada()`.
  if (is.logical(ausencia) && length(ausencia) == length(presentes)) {
    presentes <- presentes & !ausencia
  }
  valores <- cuantitativos$valores
  if (identical(cuantitativos$clase, "integer64")) {
    finitos <- valores[presentes & !is.na(valores)]
    # El aviso de `bit64` -"integer precision lost while converting to double"-
    # se silencia a proposito: la conversion es la MEDICION, no un descuido.
    # Se esta preguntando si estos valores entran en un `double`, y si no
    # entran no se mide. Dejarlo salir haria que la comprobacion avise en el
    # unico caso donde se porta bien.
    if (length(finitos) &&
        any(suppressWarnings(abs(as.numeric(finitos))) > 2^53)) {
      # No se mide, y eso se DECLARA, igual que cuando falta `bit64`: devolvia
      # `vacio` y publicaba tres veredictos `FALSE` -"no es densa", "sin salto",
      # "sin moda sobresaliente"- sobre una numeracion que podia ser densa de
      # verdad, sin fila en la cobertura. Medido con 9e18 + 1..1000.
      vacio$densa <- NA
      vacio$salto_de_escala <- NA
      vacio$moda_sobresale <- NA
      vacio$no_evaluada <- TRUE
      vacio$motivo_no_evaluada <- paste(
        "No se evalu\u00f3 la secuencia entera: hay valores por encima de 2^53, que",
        "en un doble se redondean, y no se mide una densidad sobre n\u00fameros",
        "redondeados."
      )
      return(vacio)
    }
    valores <- suppressWarnings(as.numeric(valores))
  }
  if (!any(presentes) || length(valores) != length(x) ||
      any(!is.finite(valores[presentes])) ||
      any(valores[presentes] != floor(valores[presentes]))) {
    return(vacio)
  }
  distintos <- .sort_por_bytes(unique(valores[presentes]))
  if (!length(distintos)) return(vacio)
  n_posiciones <- max(distintos) - min(distintos) + 1
  if (!is.finite(n_posiciones) || n_posiciones < 1) return(vacio)
  densidad <- length(distintos) / n_posiciones
  # Un valor separado del resto por un hueco desproporcionado no es la cola de
  # la numeracion: es una anomalia, y es justo lo que hay que mirar. Un `120`
  # entre edades de 18 a 70 deja un hueco de 50 donde el tipico es 1; un `2000`
  # detras de 1..1000 deja uno de 1.000. Sin esta medida, la densidad sola
  # tapaba los dos casos, porque un valor fuera de escala de hasta el doble del
  # maximo no baja la densidad lo suficiente.
  # La densidad cuenta la COBERTURA del rango e ignora cuantas veces aparece
  # cada valor: mil valores distintos sobre mil posiciones dan densidad 1
  # aunque uno de ellos aparezca ciento una veces, que es exactamente la firma
  # de un centinela escondido en una numeracion. Lo que separa un centinela de
  # una clave foranea legitima no es el TAMANO de la moda -las claves foraneas
  # tienen modas grandes y legitimas- sino su FORMA: si sobresale del resto de
  # la distribucion. Se usa el criterio que el paquete ya tiene decidido para
  # el caso hermano en `concentracion.R`, en vez de inventar otro umbral.
  # Medido sobre las diez columnas numericas reales del banco, el mayor
  # cociente es 1,71 -`zip`-, con `brewery_id` en 1,63; el caso que hay que
  # atrapar da 101. El factor 5 queda en el medio con margen a los dos lados.
  frecuencias <- tabulate(
    match(valores[presentes], distintos), nbins = length(distintos)
  )
  # Que un valor SOBRESALGA de la distribucion se mide por el SALTO entre
  # frecuencias consecutivas, ordenadas de mayor a menor, mirando solo las
  # primeras posiciones. Es el mismo idioma que `salto_de_escala` usa unas
  # lineas abajo con los huecos: lo que delata a un centinela no es que su
  # frecuencia sea grande sino que haya un ACANTILADO entre el grupo que
  # sobresale y el resto.
  #
  # Tres reglas alternativas no sirven, y cada una tiene un caso que la rompe.
  # Contra el segundo valor: derrotada por un senuelo legitimo que
  # infla el segundo puesto -{6, 5, 1, ...} da 1,2-. Contra la frecuencia
  # tipica exigiendo forma de numeracion: derrotada por un centinela masivo
  # sobre una clave foranea -{100, 4, 4, ...}, mediana 4-. Y la disyuncion de
  # las dos: derrotada por VARIOS centinelas empatados, que se cubren entre si
  # en el segundo puesto -{499, 499, 499, 2, ...} deja `max == segundo` y la
  # comparacion vacua, callando mil cuatrocientos noventa y siete valores-.
  #
  # El acantilado ve los tres, porque no le importa quien es el segundo sino
  # donde se corta la distribucion. Medido sobre los ataques conocidos y las
  # diez columnas numericas del banco real mas dos formas de clave foranea:
  # los ataques dan entre 4,75 y 249,50 y todo lo legitimo entre 1,00 y 1,71.
  #
  # Se miran solo las primeras posiciones porque el grupo que sobresale esta
  # arriba; en la cola una caida de 2 a 1 da un salto de 2 que no dice nada, y
  # sin ese tope `beers$abv` daba 3,00 por una caida a mitad de su cola.
  ordenadas <- .sort_por_bytes(frecuencias, decreasing = TRUE)
  salto_frecuencias <- 1
  if (length(ordenadas) >= 2L) {
    razones <- ordenadas[-length(ordenadas)] /
      pmax(1, ordenadas[-1L])
    razones <- razones[seq_len(min(length(razones), .TOPE_SALTO_FRECUENCIAS))]
    if (length(razones)) salto_frecuencias <- max(razones)
  }
  moda_sobresale <- length(distintos) >= 3L &&
    isTRUE(salto_frecuencias >= .FACTOR_VALOR_CONCENTRADO)
  densa <- length(distintos) >= min_distintos &&
    densidad >= umbral_densidad &&
    .numeracion_sin_repetir_conteos(
      length(distintos), sum(frecuencias), max(frecuencias)
    )
  huecos <- if (length(distintos) > 1L) diff(distintos) else numeric()
  hueco_tipico <- if (length(huecos)) stats::median(huecos) else NA_real_
  if (!is.finite(hueco_tipico) || hueco_tipico <= 0) hueco_tipico <- 1
  hueco_maximo <- if (length(huecos)) max(huecos) else 0
  list(
    # `densa` responde si los distintos cubren suficientemente su rango Y casi
    # no se repiten: cubrir el rango sola la cumple tambien una magnitud entera
    # que se cargo con filas suficientes (`.numeracion_sin_repetir_conteos()`,
    # en `hallazgos.R`). La forma de la frecuencia es otra señal: la guarda de
    # centinelas la consulta, pero los escudos de numeración no deben depender
    # de que una moda legítima sobresalga, y por eso la regla descuenta el
    # excedente de la moda.
    densa = densa,
    densidad = as.numeric(densidad),
    n_posiciones = as.numeric(n_posiciones),
    n_huecos = as.numeric(n_posiciones - length(distintos)),
    hueco_maximo = as.numeric(hueco_maximo),
    hueco_tipico = as.numeric(hueco_tipico),
    # Hay salto de escala por dos vias, y hacen falta las dos. La primera
    # compara el hueco con el tipico, y se le escapa una columna de pocos
    # valores: puntajes del 1 al 13 con un 22 repetido veinte veces abren un
    # hueco de 9 sobre un tipico de 1, que no llega al factor y deja la columna
    # clasificada como numeracion, callando veinte valores extremos.
    #
    # La segunda mira el hueco contra el RANGO, y ahi la separacion es limpia:
    # las numeraciones reales llegan a 0,067 -el mayor es un codigo de 1 a 15- y
    # los casos que hay que informar empiezan en 0,409. Entre medio no hay
    # ninguno, asi que cualquier umbral entre 0,10 y 0,40 da cero errores sobre
    # el banco; 0,25 queda en el centro de esa meseta.
    salto_de_escala = length(distintos) >= 3L && hueco_maximo > 1 &&
      (hueco_maximo >= .FACTOR_SALTO_ESCALA * hueco_tipico ||
         hueco_maximo / n_posiciones >= .PROPORCION_SALTO_ESCALA),
    moda_sobresale = moda_sobresale,
    umbral_densidad = umbral_densidad,
    min_distintos = as.integer(min_distintos),
    estadisticos_guarda = if (is.null(sentinelas_numericos)) {
      NULL
    } else {
      .estadisticos_guarda_numeracion(
        valores, presentes, sentinelas_numericos,
        resumen_con = if (densa) list(
          n_valores = sum(presentes), n_distintos = length(distintos),
          minimo = min(valores[presentes]), maximo = max(valores[presentes]),
          frecuencia_moda = max(frecuencias),
          top = ordenadas[seq_len(min(
            length(ordenadas), .TOPE_SALTO_FRECUENCIAS + 1L
          ))]
        ) else NULL,
        calcular_forma = densa,
        distintos = distintos,
        frecuencias = frecuencias,
        ordenadas = ordenadas
      )
    }
  )
}

.valores_numericos_secuencia <- function(x, inferencia, formatos,
                                         cuantitativos = NULL) {
  if (!as.character(inferencia$tipo) %in%
      c("entero", "doble", "integer64")) {
    return(numeric())
  }
  if (is.null(cuantitativos)) {
    cuantitativos <- tryCatch(
      .valores_cuantitativos(x, inferencia, formatos),
      error = function(e) NULL
    )
  }
  if (is.null(cuantitativos) ||
      !(cuantitativos$clase %in% c("numero", "integer64"))) {
    return(numeric())
  }
  if (identical(cuantitativos$clase, "integer64") &&
      !.bit64_disponible()) {
    return(numeric())
  }
  suppressWarnings(as.numeric(cuantitativos$valores))
}

.candidatos_sentinelas_presentes <- function(valores, sentinelas_numericos) {
  candidatos <- .numeros_na(sentinelas_numericos)
  presentes <- !is.na(valores) & is.finite(valores)
  if (!length(candidatos) || !any(presentes)) return(numeric())
  candidatos[vapply(candidatos, function(candidato) {
    any(presentes & valores == candidato)
  }, logical(1L))]
}

.rango_numeracion_sin_candidatos <- function(valores, candidatos) {
  presentes <- !is.na(valores) & is.finite(valores)
  if (!length(candidatos) || !any(presentes)) return(NULL)
  restantes <- valores[presentes & !(valores %in% candidatos)]
  if (!length(restantes)) return(NULL)
  range(restantes)
}

.resumen_frecuencias_guarda <- function(valores, resumen = NULL) {
  if (!is.null(resumen)) return(resumen)
  if (!length(valores)) {
    return(list(
      n_valores = 0L, n_distintos = 0L, minimo = NA_real_, maximo = NA_real_,
      frecuencia_moda = NA_real_, top = numeric()
    ))
  }
  distintos <- unique(valores)
  frecuencias <- tabulate(
    match(valores, distintos), nbins = length(distintos)
  )
  top <- .sort_por_bytes(frecuencias, decreasing = TRUE)
  top <- top[seq_len(min(length(top), .TOPE_SALTO_FRECUENCIAS + 1L))]
  list(
    n_valores = length(valores), n_distintos = length(distintos),
    minimo = min(valores), maximo = max(valores),
    frecuencia_moda = max(frecuencias),
    top = top
  )
}

.estadisticos_guarda_numeracion <- function(
    valores, presentes = !is.na(valores), sentinelas_numericos = numeric(),
    resumen_con = NULL, calcular_forma = TRUE, distintos = NULL,
    frecuencias = NULL, ordenadas = NULL) {
  if (is.null(valores)) valores <- numeric()
  if (length(presentes) != length(valores)) {
    presentes <- rep(TRUE, length(valores))
  }
  presentes <- as.logical(presentes)
  finitos <- !is.na(valores) & is.finite(valores)
  valores_con <- valores[finitos]
  lista <- .numeros_na(sentinelas_numericos)
  if (length(distintos) && length(frecuencias) == length(distintos)) {
    posiciones <- match(lista, distintos)
    frecuencias_lista <- numeric(length(lista))
    validas <- !is.na(posiciones)
    frecuencias_lista[validas] <- frecuencias[posiciones[validas]]
  } else {
    frecuencias_lista <- vapply(lista, function(candidato) {
      sum(valores_con == candidato)
    }, numeric(1L))
  }
  candidatos <- lista[frecuencias_lista > 0]
  frecuencias_candidatos <- frecuencias_lista[frecuencias_lista > 0]
  rango_sin <- if (length(candidatos)) {
    valores_sin <- if (length(distintos) &&
                       length(frecuencias) == length(distintos)) {
      distintos[!(distintos %in% candidatos)]
    } else valores_con[!(valores_con %in% candidatos)]
    if (length(valores_sin)) range(valores_sin) else NULL
  } else {
    NULL
  }
  con <- if (isTRUE(calcular_forma)) {
    if (!is.null(resumen_con)) {
      resumen_con
    } else if (length(distintos) && length(frecuencias) == length(distintos)) {
      top <- if (is.null(ordenadas)) {
        .sort_por_bytes(frecuencias, decreasing = TRUE)
      } else ordenadas
      top <- top[seq_len(min(length(top), .TOPE_SALTO_FRECUENCIAS + 1L))]
      list(
        n_valores = sum(frecuencias), n_distintos = length(distintos),
        minimo = min(distintos), maximo = max(distintos),
        frecuencia_moda = max(frecuencias), top = top
      )
    } else .resumen_frecuencias_guarda(valores_con)
  } else NULL
  moda_sobresale <- if (is.list(con)) {
    razones <- if (length(con$top) >= 2L) {
      con$top[-length(con$top)] / pmax(1, con$top[-1L])
    } else numeric()
    razones <- razones[seq_len(min(length(razones), .TOPE_SALTO_FRECUENCIAS))]
    con$n_distintos >= 3L && length(razones) > 0L &&
      max(razones) >= .FACTOR_VALOR_CONCENTRADO
  } else FALSE
  list(
    con = con,
    candidatos = candidatos,
    frecuencias_candidatos = as.numeric(frecuencias_candidatos),
    rango_sin = rango_sin,
    vecinos = if (length(distintos) &&
                  length(frecuencias) == length(distintos)) {
      .vecinos_de_centinelas(candidatos, distintos, frecuencias, lista)
    } else if (all(is.finite(valores[presentes & !is.na(valores)]))) {
      .vecinos_de_centinelas(candidatos, valores_con, NULL, lista)
    } else NULL,
    moda_sobresale = moda_sobresale
  )
}

# Un candidato de la lista por omision que se repite como sus vecinos es un valor mas
# de la columna: el cliente 999 de una tabla de pedidos. Sus vecinos son los valores
# distintos a `.VENTANA_VECINOS_CENTINELA` o menos y del mismo signo. Con al menos
# `.MIN_VECINOS_CENTINELA`, no se acusa al que aparece hasta
# `.FACTOR_FRECUENCIA_VECINOS` veces lo que aparece uno de ellos en promedio
# (`.es_un_valor_mas_conteos()`). La misma regla corre en SQL
# (`.vecinos_centinelas_sql_dbi()`).
#
# No cuentan como vecinos los multiplos de `.REDONDEO_VECINOS_CENTINELA` ni los otros
# centinelas de la lista. Los sueldos y los importes se cargan redondeados: con 990 y
# 1000 de vecinos, un `999` de verdad entre sueldos terminados en cero no se veia
# nunca, ni al 2 %. Y se compara con el promedio y no con el vecino mas frecuente
# porque un solo `1001` muy repetido tapaba al 999.
#
# Medido con `benchmark/medir_vecinos_centinela.R`, que usa estas constantes. En 4.640
# claves sanas con un 999 legitimo, de 1.000 a 100.000 filas y con entre el 10 y el
# 100 % de los numeros presentes, se acusaba el 85 % y queda el 3,1 %. De los
# centinelas de verdad, en 18 clases de columna, se ven todos al 2 y al 10 %, y al
# 0,5 % el 83,7 % en 1.000 filas y el 99,7 % en 10.000.
.VENTANA_VECINOS_CENTINELA <- 200
.MIN_VECINOS_CENTINELA <- 10L
.FACTOR_FRECUENCIA_VECINOS <- 4
.REDONDEO_VECINOS_CENTINELA <- 5

.ventana_vecinos_centinela <- function(candidato) {
  desde <- candidato - .VENTANA_VECINOS_CENTINELA
  hasta <- candidato + .VENTANA_VECINOS_CENTINELA
  if (candidato < 0) c(desde, min(hasta, -1)) else c(max(desde, 0), hasta)
}

# Cuantos vecinos distintos tiene cada candidato y cuantas filas suman, o `NULL`
# si la columna no es entera. `frecuencias = NULL`: `valores` trae las filas.
.vecinos_de_centinelas <- function(candidatos, valores, frecuencias, lista) {
  if (!length(candidatos) || any(valores != floor(valores))) return(NULL)
  cuentas <- vapply(candidatos, function(candidato) {
    ventana <- .ventana_vecinos_centinela(candidato)
    cerca <- valores >= ventana[[1L]] & valores <= ventana[[2L]] &
      valores %% .REDONDEO_VECINOS_CENTINELA != 0 & !(valores %in% lista)
    if (is.null(frecuencias)) {
      c(length(unique(valores[cerca])), sum(cerca))
    } else {
      c(sum(cerca), sum(frecuencias[cerca]))
    }
  }, numeric(2L))
  list(distintos = cuentas[1L, ], filas = cuentas[2L, ])
}

# Los candidatos repetidos que la regla de los vecinos dejo de contar, con sus
# filas: `c("999" = 3)`. Van a `meta$centinelas_con_vecinos`, para que
# `comparar_perfiles()` los sume donde el otro perfil los conto. El que aparece una
# vez no va: no lo contaba ninguna version.
.contados_sin_vecinos <- function(candidatos, frecuencias, efectivos) {
  fuera <- !(candidatos %in% efectivos) & frecuencias > 1
  stats::setNames(as.numeric(frecuencias[fuera]), candidatos[fuera])
}

.tabla_centinelas_con_vecinos <- function(por_columna) {
  por_columna <- por_columna[lengths(por_columna) > 0L]
  data.frame(
    columna = rep(as.character(names(por_columna)), lengths(por_columna)),
    valor = as.numeric(unlist(lapply(por_columna, names), use.names = FALSE)),
    n = as.numeric(unlist(por_columna, use.names = FALSE)),
    stringsAsFactors = FALSE
  )
}

# La regla, con las cuentas de `.vecinos_de_centinelas()` o del motor. Los dos lados
# se comparan en enteros, sin dividir, para que contesten igual en el borde.
.es_un_valor_mas_conteos <- function(frecuencias_candidatos, vecinos) {
  if (is.null(vecinos)) return(rep(FALSE, length(frecuencias_candidatos)))
  vecinos$distintos >= .MIN_VECINOS_CENTINELA &
    frecuencias_candidatos * vecinos$distintos <=
      .FACTOR_FRECUENCIA_VECINOS * vecinos$filas
}

# La guarda se decide POR CANDIDATO, no por columna. Decidirla por columna fue
# el defecto siguiente: en `c(1:1500, rep(1501:1505, each = 200), rep(-9, 200))`
# el `-9` cae fuera del rango y abre la guarda con razon, pero una vez abierta se
# marcaba tambien el `999` que la propia secuencia trae UNA vez, en su lugar. Dos
# candidatos con evidencia opuesta compartian un solo interruptor.
#
# Un candidato entra si muestra alguna senal propia: cae **fuera del rango** de la
# numeracion -un `-9` en una numeracion de 1 a 1505- o su frecuencia **sobresale**
# del resto. Un valor de la lista que aparece dentro del rango y sin destacarse no
# es sospechoso de nada: es un numero mas de la numeracion.
.sentinelas_que_abren_guarda_conteos <- function(
    candidatos, rango, frecuencias_candidatos, frecuencia_moda,
    moda_sobresale) {
  if (!length(candidatos)) return(numeric())
  fuera <- if (is.null(rango)) {
    rep(FALSE, length(candidatos))
  } else {
    candidatos < rango[[1L]] | candidatos > rango[[2L]]
  }
  sobresale <- isTRUE(moda_sobresale) &
    frecuencias_candidatos == frecuencia_moda
  candidatos[fuera | sobresale]
}

.sentinelas_que_abren_guarda <- function(valores, candidatos, rango,
                                         secuencia_entera) {
  if (!length(candidatos)) return(numeric())
  presentes <- !is.na(valores) & is.finite(valores)
  if (!any(presentes)) return(numeric())
  distintos <- .sort_por_bytes(unique(valores[presentes]))
  frecuencias <- tabulate(match(valores[presentes], distintos),
                          nbins = length(distintos))
  frecuencias_candidatos <- vapply(candidatos, function(candidato) {
    sum(presentes & valores == candidato)
  }, numeric(1L))
  .sentinelas_que_abren_guarda_conteos(
    candidatos, rango, frecuencias_candidatos, max(frecuencias),
    secuencia_entera$moda_sobresale
  )
}

# Una sola decision para las dos puertas que miran una numeracion: el resumen
# de la columna y la cobertura de `perfilar_por()`. El grupo no debe volver a
# inventar si la guarda de la columna entera estaba cerrada.
.decision_guarda_numeracion <- function(estadisticos, secuencia_entera,
                                        sentinelas_numericos,
                                        sentinelas_declarados =
                                          .sentinelas_numericos_declarados(
                                            sentinelas_numericos
                                          )) {
  candidatos <- estadisticos$candidatos
  rango <- estadisticos$rango_sin
  efectivos <- if (isTRUE(secuencia_entera$densa) &&
                   !length(sentinelas_declarados)) {
    .sentinelas_que_abren_guarda_conteos(
      candidatos, rango, estadisticos$frecuencias_candidatos,
      estadisticos$con$frecuencia_moda, estadisticos$moda_sobresale
    )
  } else if (!length(sentinelas_declarados)) {
    .sentinelas_sin_apariciones_unicas_conteos(
      candidatos, estadisticos$frecuencias_candidatos, rango,
      sentinelas_numericos, estadisticos$vecinos
    )
  } else {
    sentinelas_numericos
  }
  list(
    candidatos = candidatos,
    rango = rango,
    sentinelas_efectivos = efectivos,
    con_vecinos = if (isTRUE(secuencia_entera$densa) ||
                      length(sentinelas_declarados)) numeric() else {
      .contados_sin_vecinos(
        candidatos, estadisticos$frecuencias_candidatos, efectivos
      )
    },
    detectar_sentinelas = length(sentinelas_declarados) > 0L ||
      !isTRUE(secuencia_entera$densa) || length(efectivos) > 0L,
    guarda_cerrada = isTRUE(secuencia_entera$densa) &&
      !length(efectivos)
  )
}

# Las tres decisiones que `perfilar()` toma mirando la columna entera y que
# `perfilar_por()` comparte con los grupos: la secuencia y su guarda de
# numeracion, el centinela conjeturado y el identificador para Benford. Se
# arman con las mismas piezas que `.perfilar_columna()`, no con una copia. Los
# valores que se leen como numero pueden venir guardados como texto o factor;
# la conversion pasa por la misma inferencia y la misma convencion decimal que
# el perfil. No devuelve nada mas: lo que no es de esas tres decisiones lo
# decide cada grupo con su rebanada.
# Cuantos valores tiene que pesar la inferencia de tipo de una columna con
# cadenas declaradas ausentes para decidir sin ellas. Con el umbral de 0,8 que
# usa el perfil, recien con cinco valores la decision tolera uno que no encaja
# (4/5); con menos, la inferencia exige unanimidad, y uno, dos o tres valores
# deciden solos. Por debajo, el tipo es el de la columna guardada, como si no se
# hubiera declarado nada. Un centinela numerico declarado cuenta: es un numero.
.MIN_VALORES_TIPO_SIN_DECLARADAS <- 5L
.alcanzan_para_el_tipo <- function(n) isTRUE(n >= .MIN_VALORES_TIPO_SIN_DECLARADAS)

.contexto_decisiones_columna <- function(
    x, sentinelas_numericos, aplicable = NULL, muestra = 1e5,
    clave_declarada = FALSE, cadenas_ausencia = NULL) {
  vacio <- list(
    fila = NULL, secuencia = NULL, cuantitativo = NULL, guarda = NULL,
    es_identificador = FALSE, regla_ausencia = NULL
  )
  if (.es_columna_compuesta(x)) return(vacio)
  aplicable <- if (is.null(aplicable)) {
    rep(TRUE, NROW(x))
  } else {
    as.logical(aplicable)
  }
  if (length(aplicable) != NROW(x)) return(vacio)

  preparacion <- .texto_analizable(x)
  x_analisis <- preparacion$valores
  x_identidad <- preparacion$valores_identidad
  if (is.null(x_identidad)) {
    # Un BLOB se compara y se infiere por su clase aunque no se pueda escribir
    # como texto -una lista de `raw` de varios bytes-.
    x_identidad <- if (.es_columna_blob(x)) x else x_analisis
  }
  if (!all(aplicable)) {
    x_analisis[!aplicable] <- NA
    if (inherits(x_identidad, "sfc")) {
      x_identidad <- x_identidad[aplicable]
    } else {
      x_identidad[!aplicable] <- NA
    }
  }

  # El tipo y la convencion decimal, sin las cadenas declaradas, como en
  # `.perfilar_columna_con_ausencia()`. Si no quedan valores suficientes para el
  # tipo, deciden con ellas.
  declaradas <- .mascara_ausencia_declarada_entrada(x, NULL, cadenas_ausencia)
  x_tipo <- x_analisis
  if (any(declaradas) && length(declaradas) == length(x_tipo) &&
      any(!declaradas & !is.na(x_tipo))) {
    x_tipo[declaradas] <- NA
  }
  se_infiere <- !.es_columna_blob(x) && .tipo_se_infiere_de_los_valores(x_analisis)
  claves_identidad <- if (is.character(x_identidad) ||
                          is.factor(x_identidad)) {
    .clave_bytes(x_identidad)
  } else NULL
  n_distintos <- .n_distintos_columna(
    x_identidad, claves = claves_identidad, rapido = TRUE
  )
  vocabulario <- if (
    (is.character(x_tipo) || is.factor(x_tipo)) &&
      NROW(x_tipo) > 1L && is.finite(n_distintos) &&
      n_distintos / NROW(x_tipo) <= .umbral_vocabulario_codificacion
  ) {
    unique(x_tipo[!is.na(x_tipo)])
  } else NULL
  decidir <- function(x_tipo, vocabulario) {
    numeros_texto <- .analizar_numeros_texto(
      x_tipo, vocabulario = vocabulario, n_distintos = n_distintos,
      directo = is.null(vocabulario) &&
        (is.character(x_tipo) || is.factor(x_tipo))
    )
    list(numeros_texto = numeros_texto, inferencia = .inferir_tipo_interno(
      if (se_infiere) x_tipo else x_identidad, muestra = muestra,
      conservar_cache = TRUE, convencion_numero_texto = numeros_texto$convencion
    ))
  }
  decision <- decidir(x_tipo, vocabulario)
  if (se_infiere && !identical(x_tipo, x_analisis) &&
      !.alcanzan_para_el_tipo(decision$inferencia$n_analizados)) {
    decision <- decidir(x_analisis, if (is.null(vocabulario)) NULL else {
      unique(x_analisis[!is.na(x_analisis)])
    })
  }
  numeros_texto <- decision$numeros_texto
  inferencia <- decision$inferencia
  formatos <- inferencia$formatos_fecha
  if (is.null(formatos)) formatos <- detectar_formatos_fecha(
    x_analisis, muestra = muestra
  )
  inferencia$convencion_numero_texto <- numeros_texto$convencion
  regla <- .regla_ausencia(
    columna = "", clase = .clase_comparacion_ausencia(
      prototipo = x, inferencia = inferencia
    ), cadenas_ausencia = cadenas_ausencia,
    sentinelas_numericos = sentinelas_numericos,
    fecha_texto = as.character(inferencia$tipo) %in%
      c("fecha", "fecha-hora"),
    numero_texto = as.character(inferencia$tipo) %in% c("entero", "doble"),
    convencion = inferencia$convencion_numero_texto
  )
  sentinelas_declarados <- .sentinelas_numericos_declarados(
    sentinelas_numericos
  )
  cuantitativos_secuencia <- tryCatch(
    .valores_cuantitativos(
      x_analisis, inferencia, formatos, regla = regla
    ),
    error = function(e) NULL
  )
  # La misma mascara que la columna en `.perfilar_columna()`.
  ausencia_declarada <- .mascara_ausencia_declarada(
    x, regla, if (all(aplicable)) cuantitativos_secuencia
  )
  secuencia <- tryCatch(
    .resumen_secuencia_entera(
      x_analisis, inferencia, formatos,
      cuantitativos = cuantitativos_secuencia,
      sentinelas_numericos = sentinelas_numericos,
      ausencia = ausencia_declarada
    ),
    error = function(e) NULL
  )
  if (is.null(secuencia)) return(vacio)
  valores_numericos <- tryCatch(
    .valores_numericos_secuencia(
      x_analisis, inferencia, formatos,
      cuantitativos = cuantitativos_secuencia
    ),
    error = function(e) NULL
  )
  cuantitativo <- if (length(sentinelas_declarados)) tryCatch(
    .valores_cuantitativos(
      x_analisis, inferencia, formatos,
      sentinelas_numericos = sentinelas_declarados, regla = regla
    ),
    error = function(e) NULL
  ) else cuantitativos_secuencia
  cuantitativo <- tryCatch(
    .resumen_cuantitativo(
      x_analisis, inferencia, formatos,
      sentinelas_numericos = sentinelas_numericos,
      valores_preparados = x_analisis,
      cuantitativos = cuantitativo, regla = regla
    ),
    error = function(e) NULL
  )
  if (is.null(cuantitativo)) return(vacio)
  moda <- .moda_columna(x_identidad, claves = claves_identidad)
  n_aplicables <- sum(aplicable)
  n_faltantes <- sum(is.na(x_identidad) & aplicable)
  n_validos <- n_aplicables - n_faltantes
  tasa_distintos <- if (n_validos) n_distintos / n_validos else NA_real_
  fila <- list(
    tipo_declarado = .tipo_declarado(x),
    tipo_inferido = inferencia$tipo,
    n_distintos = n_distintos,
    n_aplicables = n_aplicables,
    n_faltantes = n_faltantes,
    frecuencia_moda = moda$frecuencia,
    densidad_sin_centinela = cuantitativo$densidad_sin_centinela,
    salto_de_escala_secuencia_entera = secuencia$salto_de_escala,
    moda_sobresale_secuencia_entera = secuencia$moda_sobresale,
    densidad_secuencia_entera = secuencia$densidad,
    secuencia_entera_densa = secuencia$densa,
    tasa_distintos = tasa_distintos
  )
  # `posible_identificador` no se comparte con los grupos, pero es una de las
  # tres razones por las que Benford excluye una columna: se calcula para eso.
  posible <- isTRUE(tryCatch(
    .decision_identificador_numerico(fila)$posible,
    error = function(e) FALSE
  ))
  guarda <- if (is.null(valores_numericos)) NULL else tryCatch(
    .decision_guarda_numeracion(
      secuencia$estadisticos_guarda %||% .estadisticos_guarda_numeracion(
        valores_numericos, !is.na(x_analisis), sentinelas_numericos,
        calcular_forma = isTRUE(secuencia$densa)
      ),
      secuencia, sentinelas_numericos,
      sentinelas_declarados
    ),
    error = function(e) NULL
  )
  secuencia$estadisticos_guarda <- NULL
  # Benford decide sobre el universo del resumen, que es el que `perfilar()` le
  # pasa: lo que el usuario declaro centinela no es un valor de la columna.
  # Decidir sobre los valores crudos daba otra respuesta que la tabla entera.
  # Medido con `c(1:2000, rep(8888, 20))` y `sentinelas_numericos = 8888`:
  # `perfilar()` excluye la columna por correlativa -sin los 8888 es `1:2000`-,
  # y aca los veinte 8888 rompian la numeracion, la columna no salia
  # identificadora y un grupo publicaba `desviacion_benford`. Solo un numero
  # sin clase es candidato a Benford; a las demas clases no les cambia nada.
  universo_benford <- if (.es_numerico_pelado(x)) {
    .universo_del_resumen(list(x), sentinelas_numericos, list(aplicable))[[1L]]
  } else valores_numericos
  motivos <- .motivos_identificador_benford(
    universo_benford, inferencia$tipo, posible, clave_declarada
  )
  list(
    fila = fila, secuencia = secuencia, cuantitativo = cuantitativo,
    guarda = guarda, es_identificador = length(motivos) > 0L,
    regla_ausencia = regla
  )
}

# Un `999` que aparece UNA vez, en su lugar, dentro de un catalogo `1:1000 +
# 2001:3000` salia acusado de ser una ausencia codificada. Una sola aparicion no
# es una codificacion de ausencia: es un numero.
#
# La lista de por omision **pertenece al paquete** -lo dice su propio comentario
# mas abajo: "sirve para sospechar de codigos comunes, pero no alcanza para
# afirmar que son ausencia en una columna concreta"-. Exigirle que el candidato
# se repita es el paquete afinando su propia sospecha, y por eso la regla se
# aplica SOLO a esa lista.
#
# Cuidado con el criterio de las "tres cosas a la vez" que se lee mas abajo
# -extremo, que se repita, forma de centinela-: pertenece a OTRO mecanismo, el
# que sospecha de valores que NO estan en la lista, y su propio texto aclara que
# "no cambia `faltantes_disfrazados`". Tomarlo prestado para justificar esto
# seria sacarlo de su alcance.
#
# Sale de la lista solo el candidato que ademas cae **dentro** del rango de los
# demas valores. Uno que aparece una vez y esta fuera del rango -un `-9` suelto
# en una numeracion de 1 a 60- sigue entrando: ahi la rareza esta en el valor, no
# en su frecuencia.
.sentinelas_sin_apariciones_unicas <- function(valores, candidatos, rango,
                                              sentinelas_numericos) {
  # SOLO sobre la lista de por omision, que es la unica que el paquete aplica sin
  # que nadie la pida. Pedir `sentinelas_naniar` es -en palabras del propio
  # paquete- "optar por una heuristica MAS ANCHA", y angostarla aca contradice
  # esa eleccion: sobre `c(66, 77, 88, 45, 30, ...)` sacaba el `66` porque cae
  # dentro del rango de las edades y aparece una vez. Lo vigila
  # `test-declarado-contra-sospechado.R`.
  #
  # La comparacion es de CONJUNTO y no con `identical()`: con `identical()`, la
  # misma lista escrita al reves daba el resultado contrario.
  if (!identical(.numeros_na(sentinelas_numericos),
                 .numeros_na(.numeros_na_locales))) {
    return(sentinelas_numericos)
  }
  if (!length(candidatos) || is.null(rango)) return(sentinelas_numericos)
  presentes <- !is.na(valores) & is.finite(valores)
  if (!any(presentes)) return(sentinelas_numericos)
  unicos_en_rango <- vapply(candidatos, function(candidato) {
    dentro <- candidato >= rango[[1L]] && candidato <= rango[[2L]]
    dentro && sum(presentes & valores == candidato) == 1L
  }, logical(1L))
  if (!any(unicos_en_rango)) return(sentinelas_numericos)
  descartados <- candidatos[unicos_en_rango]
  # Se filtra en el espacio NORMALIZADO, no indexando la lista original. La
  # primera version calculaba la mascara sobre `.numeros_na(...)` -que hace
  # `sort(unique(...))`- y la aplicaba sobre `sentinelas_numericos`, que viene en
  # el orden del usuario. Con la lista por omision los dos ordenes son
  # `-9, -99, -999, -9999, 999` y `-9999, -999, -99, -9, 999`: descartar `-9`
  # sacaba `-9999`. O sea que dejaba pasar el falso positivo que venia a matar Y
  # **silenciaba ausencias reales**, que es el error peor de los dos. Solo `999`
  # funcionaba, porque es la posicion 5 en los dos ordenes, y los casos de prueba
  # usaban justo ese.
  #
  # Devolver la lista normalizada no cambia nada aguas abajo:
  # `.detectar_faltantes_disfrazados()` la normaliza igual antes de usarla.
  normalizados <- .numeros_na(sentinelas_numericos)
  normalizados[!(normalizados %in% descartados)]
}

.sentinelas_sin_apariciones_unicas_conteos <- function(
    candidatos, frecuencias_candidatos, rango, sentinelas_numericos,
    vecinos = NULL) {
  if (!identical(.numeros_na(sentinelas_numericos),
                 .numeros_na(.numeros_na_locales))) {
    return(sentinelas_numericos)
  }
  if (!length(candidatos) || is.null(rango)) return(sentinelas_numericos)
  valores_de_la_columna <- candidatos >= rango[[1L]] &
    candidatos <= rango[[2L]] &
    (frecuencias_candidatos == 1L |
       .es_un_valor_mas_conteos(frecuencias_candidatos, vecinos))
  if (!any(valores_de_la_columna)) return(sentinelas_numericos)
  descartados <- candidatos[valores_de_la_columna]
  normalizados <- .numeros_na(sentinelas_numericos)
  normalizados[!(normalizados %in% descartados)]
}

# Un valor centinela -el `9999` que quiere decir "no sabemos"- no se puede
# reconocer por su forma sola: `9999` es una edad imposible y un codigo postal
# perfectamente valido. Por eso la lista de `sentinelas_numericos` no lo trae
# por omision, y hace bien: marcarlo siempre produciria falsos en cualquier
# columna donde ese numero es un dato.
#
# Lo que si lo distingue es que cumpla las **tres** cosas a la vez: que sea un
# valor extremo, que se repita, y que tenga forma de centinela. Un codigo postal
# 9999 repetido treinta veces no es extremo dentro de su columna; un monto real
# de 9999 no se repite; un ano 1999 no tiene forma de centinela. Medido sobre
# ocho columnas con la respuesta conocida -tres con centinela y cinco donde el
# mismo numero es un dato real-, las tres senales juntas aciertan las ocho.
#
# Esto no cambia `faltantes_disfrazados`, que sigue contando solo lo que la
# lista declarada dice. Es una senal aparte, que se informa para que el usuario
# decida si agrega ese valor a su lista.
.MIN_REPETICIONES_CENTINELA <- 5L

# El vector predeterminado pertenece al paquete: sirve para sospechar de
# codigos comunes, pero no alcanza para afirmar que son ausencia en una
# columna concreta. Si el usuario reemplaza la politica completa, en cambio,
# cada valor que entrega es una declaracion. Comparar el vector completo evita
# que el default no vacio empiece a alterar estadisticas publicadas sin una
# decision explicita.
# Que valores dijo el USUARIO que son ausencia, y cuales trae el paquete.
#
# La distincion gobierna los resumenes: lo declarado sale de la media, lo
# supuesto no. Las listas que el paquete publica -la de por omision y
# `sentinelas_naniar`- son heuristicas suyas, no afirmaciones de nadie sobre una
# columna concreta. Pedir `sentinelas_naniar` es optar por una heuristica MAS
# ANCHA, y la documentacion del paquete avisa por que no viene por omision:
# `66`, `77` y `88` tambien pueden ser edades, codigos o anos legitimos. Si eso
# contara como declaracion, elegir esa lista convertiria en `error` una columna
# de edades y sacaria esos valores del promedio, que es justo lo contrario de lo
# que el aviso promete.
#
# El limite es el que se puede sostener: un vector que el usuario compone es una
# declaracion. Si compone el mismo conjunto que alguna de las listas publicadas,
# se lo trata como heuristica; el orden, la clase y los duplicados no cambian esa
# respuesta.
.sentinelas_numericos_declarados <- function(sentinelas_numericos) {
  if (is.null(sentinelas_numericos)) {
    return(numeric())
  }
  normalizados <- .normalizar_sentinelas_numericos(sentinelas_numericos)
  if (setequal(normalizados, .normalizar_sentinelas_numericos(
    .numeros_na_locales
  )) || setequal(normalizados, .normalizar_sentinelas_numericos(
    sentinelas_naniar
  ))) {
    return(numeric())
  }
  normalizados
}

.mascara_sentinelas_resumen <- function(valores, sentinelas_numericos) {
  if (!length(valores) || !length(sentinelas_numericos)) {
    return(rep(FALSE, length(valores)))
  }
  identidad <- tryCatch(
    .centinela_ausencia(valores, sentinelas_numericos),
    error = function(e) NULL
  )
  if (is.null(identidad) || length(identidad) != length(valores)) {
    return(rep(FALSE, length(valores)))
  }
  !is.na(valores) & !is.na(identidad)
}

# **Se probo descartar al candidato que tiene vecinos inmediatos y se retiro.**
# La idea era que un centinela esta solo mientras que un codigo de catalogo vive
# en un tramo, y sobre el caso que la motivo funcionaba: `222` entre `221` y
# `223` daba razon de vecinos 1,00 y los centinelas sueltos 0,00.
#
# Lo que la tumbo es la codificacion mas comun que existe en microdatos de
# encuesta: `9999` = "no sabe" junto a `9998` = "no contesta". Medido sobre una
# columna de horas trabajadas con treinta `9999` y veinticinco `9998`, el `9998`
# contaba como vecino -razon 0,833-, descartaba al `9999`, y como el `9998` no
# tiene forma de digito repetido tampoco entraba por su cuenta: los dos
# centinelas quedaban invisibles Y la columna dejaba de verse como numeracion,
# asi que salian **cincuenta y cinco codigos de ausencia informados como valores
# extremos de una magnitud**.
#
# No hay senal de forma que separe `221/222/223` de `9998/9999`: en los dos
# casos son valores contiguos, extremos y repetidos. La diferencia es semantica.
# Y la regla del paquete es que una guarda solo entra si no calla nada real, asi
# que se prefiere el falso positivo del `222` -un aviso que dice que lo decida
# quien conoce la columna- antes que callar un centinela verdadero.

.centinela_por_tres_senales <- function(valores, iqr,
                                       sentinelas_numericos = NULL,
                                       q1 = NULL, q3 = NULL) {
  vacio <- list(valor = NA_real_, n = NA_integer_,
                densidad_sin_centinela = NA_real_)
  if (!length(valores) || !is.finite(iqr) || iqr <= 0) return(vacio)
  if (length(valores) < 20L) return(vacio)
  if (is.null(q1) || is.null(q3)) {
    q <- stats::quantile(
      valores, probs = c(0.25, 0.75), names = FALSE, type = 7
    )
    q1 <- q[[1L]]
    q3 <- q[[2L]]
  }
  extremos <- valores[valores < q1 - 1.5 * iqr |
                        valores > q3 + 1.5 * iqr]
  if (!length(extremos)) return(vacio)
  frecuencias <- table(extremos)
  repetidos <- suppressWarnings(
    as.numeric(names(frecuencias)[frecuencias >= .MIN_REPETICIONES_CENTINELA])
  )
  if (!length(repetidos)) return(vacio)
  # Un digito repetido tres veces o mas, con o sin signo: `999`, `-999`, `9999`,
  # `8888`, `7777`. Empezo siendo solo nueves y se amplio midiendo: sobre doce
  # columnas con la respuesta conocida, solo-nueves acertaba diez y se perdia
  # dos centinelas reales -`8888` y `7777` en columnas de edad-, y el patron
  # ancho acierta las doce sin inventar ninguno.
  #
  # Los controles que se le pasaron: un codigo `111` en una columna de 100 a
  # 200, un `0` repetido veinticinco veces entre cantidades, y un `222` entre
  # mediciones de 200 a 260. Ninguno es extremo dentro de su columna.
  #
  # **Y ahi estaba la trampa**, que se descubrio despues: los tres controles
  # eligen valores que no son extremos, o sea que ninguno ejercita la unica
  # situacion en que esta senal puede hacer dano. Se probaba el caso comodo y se
  # leia el resultado como si cubriera el dificil. El `222` de un tramo de
  # codigos altos dentro de una columna concentrada abajo SI es extremo, y ahi
  # esta forma decidia sola. Lo frena la guarda de vecinos, mas abajo.
  con_forma <- repetidos[grepl("^-?([0-9])\\1{2,}$", as.character(repetidos))]
  # Los valores que la lista de sentinelas YA cuenta como ausencia no son asunto
  # de este diagnostico: `faltantes_disfrazados` los informa. Sin este descarte
  # los dos hallazgos se contradecian sobre la misma columna -uno decia que el
  # `999` era una ausencia y el otro que "no se cuenta como ausencia porque no
  # esta declarado", cuando si lo estaba-.
  #
  # Con que severidad los informa depende de QUIEN lo dijo, y este comentario
  # afirmaba `error` a secas, que era falso para la mitad de los casos:
  # `error` si el usuario reemplazo `sentinelas_numericos` -es su declaracion-,
  # y `sospechoso` si el valor viene de la lista por omision, que es una
  # corazonada del paquete. La regla vive en `R/hallazgos.R`, en la rama
  # `solo_numericos`.
  declarados <- suppressWarnings(as.numeric(sentinelas_numericos))
  declarados <- declarados[is.finite(declarados)]
  if (length(declarados)) con_forma <- setdiff(con_forma, declarados)
  if (!length(con_forma)) return(vacio)
  elegido <- con_forma[[which.max(abs(con_forma))]]
  # Una numeracion con un centinela adentro deja de parecer numeracion: el
  # `9999` abre un hueco enorme y hunde la densidad, asi que sobre un
  # identificador de 1 a 4000 con quince `9999` se volvian a correr Benford y
  # los limites de Tukey. Medido: la densidad cae de 0,625 a 0,250 por culpa del
  # centinela.
  #
  # La columna sin el centinela es lo que hay que mirar para decidir si es una
  # numeracion. El centinela se informa igual, por su cuenta.
  restantes <- valores[valores != elegido]
  distintos <- unique(restantes)
  densidad_limpia <- if (length(distintos) > 1L) {
    rango <- max(distintos) - min(distintos) + 1
    if (is.finite(rango) && rango > 0) length(distintos) / rango else NA_real_
  } else NA_real_
  list(
    valor = as.numeric(elegido),
    n = as.integer(sum(valores == elegido)),
    densidad_sin_centinela = as.numeric(densidad_limpia)
  )
}

# Los estados que significan "esta clase NO produce resumen cuantitativo". Es la
# condicion con la que el campo `unidad` se calla: una unidad de cifras que no
# existen no contesta la pregunta del campo.
#
# Son dos y no uno, y eso costo un defecto: la rama principal miraba solo
# `no_aplica`, y la de columnas compuestas escribe su propio estado
# -`tipo_compuesto_no_analizado`- y publicaba la unidad sin condicion. Medido: una
# matriz con `attr(m, "units") <- "kg"` publicaba `unidad = "kg"` junto a
# `media = NA`, que es la forma exacta que el arreglo del `factor` habia venido a
# cerrar; la columna de listas, cuyo estado SI es `no_aplica`, salia callada. El
# comentario que lo justificaba decia "como en `difftime`", y esa analogia se
# vencio el mismo dia: `difftime` publica cifras desde que dejo de abstenerse.
#
# Es un vocabulario CERRADO del paquete -no una lista de clases-, asi que
# enumerarlo aca es la forma correcta; lo que no puede volver a pasar es que la
# condicion se escriba dos veces y una se quede corta.
.ESTADOS_SIN_RESUMEN_CUANTITATIVO <- c(
  "no_aplica", "tipo_compuesto_no_analizado"
)

.resumen_vacio_cuantitativo <- function(estado = "no_aplica") {
  list(
    minimo = NA_real_, maximo = NA_real_, media = NA_real_,
    mediana = NA_real_, desvio = NA_real_, minimo_exacto = NA_character_,
    maximo_exacto = NA_character_, minimo_fecha = NA_character_,
    maximo_fecha = NA_character_, media_fecha = NA_character_,
    mediana_fecha = NA_character_, n_ceros = NA_integer_,
    n_negativos = NA_integer_, n_outliers = NA_integer_,
    centinela_valor = NA_real_, centinela_repeticiones = NA_integer_,
    densidad_sin_centinela = NA_real_, n_nan = 0L,
    n_infinito_positivo = 0L, n_infinito_negativo = 0L,
    n_fechas_resumidas = NA_integer_,
    n_fechas_excluidas_granularidad = NA_integer_,
    n_valores_excluidos_resumen = NA_integer_,
    estado_outliers = "no_aplica", motivo_outliers = NA_character_,
    estado_resumen_cuantitativo = estado
  )
}

# `columnas_codigo`. La regla de numeracion de
# `hallazgos.R` dejo de tratar como identificador a un codigo que se repite
# -un codigo de catalogo no se distingue por su forma de una magnitud que lleno
# su rango-, y un `EstCod` de 1 a 284 recibia 181 outliers falsos. Pasarlo como
# texto o factor no lo evitaba: el paquete infiere numero y calcula igual. Lo
# que el paquete no puede saber lo declara quien conoce el dato, como
# `columnas_opcionales` y `columnas_personales`.
#
# Una regla, en un solo lugar: TODAS las vias que aceptan las declaraciones de
# `perfilar()` -`perfilar_dbi()` para su `perfil_muestra`, `perfilar_por()` en
# cada grupo, `analizar()`, `perfilar_coleccion()`- perfilan por aca, y lo que
# no pasa por `perfilar()` -el `resumen_tabla` de `perfilar_dbi()`- llama a
# esta misma validacion.
.normalizar_columnas_codigo <- function(columnas_codigo, nombres) {
  if (is.null(columnas_codigo)) return(character())
  if (!is.character(columnas_codigo) || anyNA(columnas_codigo)) {
    .detener("`columnas_codigo` debe ser un vector de nombres de columna.",
         call. = FALSE)
  }
  if (!length(columnas_codigo)) return(character())
  # `nombres = NULL`: se valida la forma y no la existencia, como en
  # `.normalizar_columnas_personales()`. La via DBI la valida al entrar, antes
  # de conocer las columnas de la tabla, y la existencia despues del esquema.
  if (is.null(nombres)) return(columnas_codigo)
  indices <- .indice_nombre(columnas_codigo, nombres)
  if (anyNA(indices)) {
    .detener("`columnas_codigo` nombra columnas inexistentes: ",
         .pegar_texto(columnas_codigo[is.na(indices)], collapse = ", "), ".",
         call. = FALSE)
  }
  .identificadores_unicos(nombres[indices])
}

# Lo que una columna declarada como codigo NO publica: las cifras que solo
# tienen sentido sobre una magnitud. `media`, `mediana` y `desvio` describen
# una distribucion, y el promedio de unos codigos no es un dato; los limites
# de Tukey suponen esa distribucion -que un codigo quede lejos de la mediana no
# dice nada-, y el centinela de tres senales se mide contra esos limites. Lo
# demas se conserva, porque describe los VALORES y no una magnitud: `minimo` y
# `maximo` -el tramo de codigos observado, donde aparece un codigo fuera de
# catalogo-, los conteos, la moda, los distintos y los faltantes disfrazados.
# El estado lo declara, como `omitidos_precision` declara lo suyo.
#
# Solo actua sobre un resumen numerico calculado: una columna de texto o de
# fechas declarada como codigo no tiene esas cifras y no cambia.
.resumen_codigo_declarado <- function(cuantitativo) {
  # Un entero que pasa de 2^53 no publica media ni desvio, pero si la mediana
  # cuando sus centrales caben en un doble (`.mediana_centrales_exactas()`). La
  # de un codigo no es un dato: se saca, y el estado sigue diciendo la
  # precision, que es lo que retuvo el resto.
  if (identical(cuantitativo$estado_resumen_cuantitativo, "omitidos_precision")) {
    cuantitativo$mediana <- NA_real_
    return(cuantitativo)
  }
  numerico <- cuantitativo$estado_resumen_cuantitativo %in%
    c("calculados", "calculados_sobre_valores") &&
    is.na(cuantitativo$minimo_fecha) && is.na(cuantitativo$maximo_fecha)
  if (!isTRUE(numerico)) return(cuantitativo)
  cuantitativo$media <- NA_real_
  cuantitativo$mediana <- NA_real_
  cuantitativo$desvio <- NA_real_
  cuantitativo$n_outliers <- NA_integer_
  cuantitativo$centinela_valor <- NA_real_
  cuantitativo$centinela_repeticiones <- NA_integer_
  cuantitativo$densidad_sin_centinela <- NA_real_
  cuantitativo$estado_outliers <- "codigo_declarado"
  cuantitativo$motivo_outliers <- paste(
    "No se evaluaron los l\u00edmites de Tukey: la columna se declar\u00f3 en",
    "`columnas_codigo`, as\u00ed que es un c\u00f3digo y no una magnitud. Que un c\u00f3digo",
    "quede lejos de la mediana no dice nada de su calidad."
  )
  cuantitativo$estado_resumen_cuantitativo <- "omitidos_codigo"
  cuantitativo
}

# La mediana de enteros que se tienen exactos -un `integer64`, o enteros
# escritos como texto- en una columna con algun valor que el doble no
# representa. Es la regla de `perfilar_dbi()` (`.causa_mediana_inexacta_dbi()`)
# con las centrales a la vista: la mediana depende solo de ellas, y se publica si
# cada una cabe exacta en un doble -valor absoluto menor que 2^53-. Entonces es
# la de `median()` sobre esos dobles, la misma que da una columna que no pasa de
# 2^53 con esas centrales. Si alguna no cabe, `NA`: su doble ya no es el valor.
# La columna entera se negaba, y la mediana de `{1, 2, 2^63 - 1}` es 2.
#
# Una regla en un solo lugar: la usan `perfilar()` -y con el `perfil_muestra` y
# el spool de `muestra_motor`, que perfilan lo leido-, para `integer64` y para el
# texto, y la via por bloques sobre el mapa de distintos.
.mediana_centrales_exactas <- function(centrales) {
  if (!length(centrales) || length(centrales) > 2L) return(NA_real_)
  if (inherits(centrales, "integer64")) {
    if (!.bit64_disponible()) return(NA_real_)
    exactas <- as.logical(.integer64_exacto_en_doble(centrales))
    if (!isTRUE(all(exactas))) return(NA_real_)
    return(stats::median(as.numeric(centrales)))
  }
  # Las centrales ya leidas (la guarda con decimales entre los valores): el
  # doble es el valor si queda por debajo de 2^53.
  if (is.double(centrales)) {
    if (!all(is.finite(centrales) & abs(centrales) < .MAX_ENTERO_EXACTO_DBI)) {
      return(NA_real_)
    }
    return(stats::median(centrales))
  }
  # Texto de un entero: el doble que lee R es el valor si este queda por debajo
  # de 2^53 en valor absoluto, y desde ahi el redondeo es monotono -nunca cae
  # por debajo de 2^53-, asi que el mismo umbral sobre lo leido decide.
  dobles <- suppressWarnings(as.numeric(as.character(centrales)))
  if (!all(is.finite(dobles) & abs(dobles) < .MAX_ENTERO_EXACTO_DBI)) {
    return(NA_real_)
  }
  stats::median(dobles)
}

# Las una o dos centrales de un `integer64` sin `NA`, en su clase: las
# posiciones `(n + 1) %/% 2` y `(n + 2) %/% 2` del orden por valor, que son las
# que promedia `median()`. `.sort_por_bytes()` ordena un `integer64` por su
# rango, no por sus bits.
.centrales_enteros_exactos <- function(valores) {
  n <- length(valores)
  if (!n) return(valores)
  ordenados <- .sort_por_bytes(valores)
  ordenados[unique(c((n + 1L) %/% 2L, (n + 2L) %/% 2L))]
}

.resumen_integer64 <- function(x, sentinelas_numericos = NULL, regla = NULL) {
  vacio <- .resumen_vacio_cuantitativo("sin_valores")
  if (is.list(regla) && is.list(regla[["numeros"]])) {
    sentinelas_completos <- regla[["numeros"]][["lista"]]
    sentinelas_numericos <- regla[["numeros"]][["declarados"]]
  } else {
    sentinelas_completos <- sentinelas_numericos
    sentinelas_numericos <- .sentinelas_numericos_declarados(
      sentinelas_numericos
    )
  }
  mascara_sentinelas <- .mascara_sentinelas_integer64(x, sentinelas_numericos)
  n_excluidos <- as.integer(sum(mascara_sentinelas))
  n_presentes_integer64 <- as.integer(sum(!is.na(x)))
  vacio$n_valores_excluidos_resumen <- n_excluidos
  if (n_excluidos > 0L) {
    x <- x[!mascara_sentinelas]
    vacio$estado_resumen_cuantitativo <- "calculados_sobre_valores"
  }
  validos <- !is.na(x)
  if (!any(validos)) {
    # La misma distincion que en la rama `double`: si la columna TENIA valores y
    # los centinelas se los llevaron todos, `sin_valores` es falso.
    # El estado se escribia arriba, apenas habia excluidos, ANTES de saber si
    # quedaba algo: con seis centinelas de seis valores publicaba
    # `calculados_sobre_valores` junto a `minimo`, `media` y `desvio` en `NA`. El
    # README fija el enunciado -"si no sobrevive ningun valor utilizable el estado
    # dice `sin_valores` en vez de afirmar que calculo algo"- y la rama `double`
    # sobre el mismo dato ya lo decia: era la misma pregunta contestada dos veces.
    vacio$estado_resumen_cuantitativo <- if (n_presentes_integer64 > 0L) {
      "sin_valores_utilizables"
    } else {
      "sin_valores"
    }
    return(vacio)
  }
  if (!.bit64_disponible()) {
    vacio$estado_resumen_cuantitativo <- "requiere_bit64"
    return(vacio)
  }
  valores <- x[validos]
  minimo_exacto <- as.character(min(valores))
  maximo_exacto <- as.character(max(valores))
  # La frontera es la de toda la via DBI, escrita una vez.
  seguros <- .integer64_exacto_en_doble(valores)
  if (!all(seguros)) {
    vacio$minimo_exacto <- minimo_exacto
    vacio$maximo_exacto <- maximo_exacto
    vacio$n_ceros <- as.integer(sum(valores == bit64::as.integer64(0)))
    vacio$n_negativos <- as.integer(sum(valores < bit64::as.integer64(0)))
    # La mediana no depende de toda la columna sino de sus centrales.
    vacio$mediana <- .mediana_centrales_exactas(
      .centrales_enteros_exactos(valores)
    )
    vacio$estado_resumen_cuantitativo <- "omitidos_precision"
    return(vacio)
  }
  resultado <- .resumen_cuantitativo(
    as.numeric(valores),
    list(tipo = "doble"),
    data.frame(stringsAsFactors = FALSE),
    sentinelas_numericos = sentinelas_completos, regla = regla
  )
  resultado$minimo_exacto <- minimo_exacto
  resultado$maximo_exacto <- maximo_exacto
  resultado$n_valores_excluidos_resumen <- n_excluidos
  if (n_excluidos > 0L) {
    resultado$estado_resumen_cuantitativo <- "calculados_sobre_valores"
  }
  resultado
}

.fecha_resumida <- function(valor, clase) {
  if (!is.finite(valor)) {
    return(NA_character_)
  }
  if (identical(clase, "fecha")) {
    return(format(
      as.POSIXct(valor, origin = "1970-01-01", tz = "UTC"),
      "%Y-%m-%d", tz = "UTC"
    ))
  }
  format(
    as.POSIXct(valor, origin = "1970-01-01", tz = "UTC"),
    "%Y-%m-%d %H:%M:%S UTC", tz = "UTC"
  )
}

.mascara_cadenas_numericas_declaradas <- function(x, inferencia, regla) {
  if (!is.list(regla) || !identical(regla[["clase"]], "numero_texto") ||
      !(is.character(x) || is.factor(x))) {
    return(rep(FALSE, length(x)))
  }
  declaradas <- regla[["cadenas"]][["declaradas"]]
  if (!length(declaradas)) return(rep(FALSE, length(x)))
  convencion <- regla[["convencion"]]
  leidas <- .leer_numeros_texto(declaradas, convencion)
  # Las que el resumen lee como valor, finito o no. Se pedia `is.finite()`, y
  # una cadena declarada que se lee `Inf` o `NaN` -`"Inf"`, `"NaN"`, un entero
  # de 400 cifras que el doble lleva a infinito- se contaba como faltante
  # disfrazado y ADEMAS entraba al resumen: `valores_no_finitos` la acusaba
  # como error y el entero enorme salia de `maximo_exacto`. Las que no se leen
  # (`"nada"`) ya quedan afuera como texto ilegible y contarlas aca las contaria
  # dos veces.
  numericas <- declaradas[!is.na(leidas) | is.nan(leidas)]
  if (!length(numericas)) return(rep(FALSE, length(x)))
  textos <- .texto_analizable(x)[["valores"]]
  normalizados <- .minusculas_para_comparar(textos)
  !is.na(normalizados) & normalizados %in% numericas
}

# Los limites de Tukey y el centinela de tres senales de los valores finitos
# del resumen: una regla, la de la rama comun y la de la guarda de precision.
.tukey_resumen <- function(valores, sentinelas_numericos) {
  cuartiles <- stats::quantile(
    valores, probs = c(0.25, 0.75), na.rm = TRUE, names = FALSE, type = 7
  )
  # `valores` ya fue filtrado con `is.finite()`: `na.rm = TRUE` conserva la
  # semantica del IQR anterior y tambien deja la llamada segura si este bloque
  # vuelve a recibir valores ausentes en el futuro.
  iqr <- cuartiles[[2L]] - cuartiles[[1L]]
  centinela <- .centinela_por_tres_senales(
    valores, iqr, sentinelas_numericos,
    q1 = cuartiles[[1L]], q3 = cuartiles[[2L]]
  )
  if (length(valores) < 20L) {
    n_outliers <- NA_integer_
    estado_outliers <- "no_evaluado"
    motivo_outliers <- paste0(
      "No se evaluaron los l\u00edmites de Tukey: hay ", length(valores),
      " valores finitos y se requieren al menos 20. Reunir m\u00e1s observaciones",
      " o declarar otro criterio antes de interpretar outliers."
    )
  } else if (!is.finite(iqr) || iqr <= 0) {
    n_outliers <- NA_integer_
    estado_outliers <- "no_evaluado"
    motivo_outliers <- paste(
      "No se evaluaron los l\u00edmites de Tukey porque el recorrido",
      "intercuart\u00edlico es cero; no hay una distancia distributiva que medir.",
      "Reunir valores con variaci\u00f3n o declarar otro criterio antes de",
      "interpretar outliers."
    )
  } else {
    n_outliers <- sum(valores < cuartiles[[1L]] - 1.5 * iqr |
      valores > cuartiles[[2L]] + 1.5 * iqr)
    estado_outliers <- "evaluado"
    motivo_outliers <- NA_character_
  }
  list(
    cuartiles = cuartiles, iqr = iqr, centinela = centinela,
    n_outliers = n_outliers, estado_outliers = estado_outliers,
    motivo_outliers = motivo_outliers
  )
}

.resumen_cuantitativo <- function(x, inferencia, formatos,
                                  meses_texto = NULL,
                                  sentinelas_numericos = NULL,
                                  vocabulario = NULL,
                                  valores_preparados = NULL,
                                  cuantitativos = NULL, regla = NULL,
                                  ausencia = NULL) {
  if (is.list(regla) && is.list(regla[["numeros"]])) {
    sentinelas_numericos <- regla[["numeros"]][["lista"]]
  }
  sentinelas_declarados <- .sentinelas_numericos_declarados(
    sentinelas_numericos
  )
  if (is.null(cuantitativos)) {
    cuantitativos <- .valores_cuantitativos(
      x, inferencia, formatos, meses_texto = meses_texto,
      vocabulario = vocabulario, valores_preparados = valores_preparados,
      sentinelas_numericos = sentinelas_declarados, regla = regla
    )
  }
  if (identical(cuantitativos$clase, "fecha_granularidad_incompleta")) {
    salida <- .resumen_vacio_cuantitativo("granularidad_incompleta")
    salida$n_fechas_resumidas <- cuantitativos$n_fechas_resumidas
    salida$n_fechas_excluidas_granularidad <-
      cuantitativos$n_fechas_excluidas_granularidad
    salida$n_valores_excluidos_resumen <-
      cuantitativos$n_valores_excluidos_resumen
    return(salida)
  }
  if (identical(cuantitativos$clase, "integer64")) {
    return(.resumen_integer64(
      cuantitativos$valores,
      sentinelas_numericos = sentinelas_numericos, regla = regla
    ))
  }
  # La misma respuesta que `integer64` para el mismo dato escrito como texto:
  # las medidas quedan en `NA` -porque el doble no las puede sostener-, los
  # extremos salen exactos y el estado lo declara. Se arma mas abajo, con los
  # valores finitos que entran: la guarda decide solo lo que el redondeo
  # cambia, y lo demas del resumen sale como en la rama comun.
  fuera <- cuantitativos$fuera_de_precision
  n_previos_guarda <- as.integer(
    if (is.null(cuantitativos$n_valores_excluidos_resumen)) {
      0L
    } else {
      cuantitativos$n_valores_excluidos_resumen
    }
  )
  valores_originales <- cuantitativos$valores
  # Cuantos valores PRESENTES tenia la columna antes de excluir nada, **en el
  # universo que el resumen mide**. "Presente" se define igual que en
  # `n_faltantes`, que es la nocion del paquete: medido, una columna de cinco
  # `NaN` publica `n_faltantes = 5` y `n_distintos = 0` -el `NaN` cuenta como
  # ausente- y una de cinco `Inf` publica `n_faltantes = 0` y `n_distintos = 1`.
  # Inventar otra definicion aca haria que dos campos de la misma fila contaran
  # cosas distintas.
  #
  # El universo importa y la primera version de este comentario lo omitia: `x` ya
  # llega con las filas fuera de la aplicabilidad declarada marcadas como
  # ausentes, asi que la relacion que se cumple es
  # `n_aplicables - n_faltantes`, NO `n - n_faltantes`. Medido con
  # `aplicabilidad = list(v = ~ FALSE)` sobre cinco valores: `n_aplicables = 0`,
  # `n_faltantes = 0`, y el estado sale `sin_valores` -correcto, porque en el
  # universo que se resume no hay ningun valor presente-, mientras la fila
  # declara los cinco en `n_presentes_fuera_de_aplicabilidad`. No es una
  # contradiccion, y un estado como `sin_valores_utilizables` seria lo falso.
  n_presentes_resumen <- as.integer(sum(!is.na(valores_originales)))
  # Con la regla de la columna, la mascara es la de la ausencia declarada
  # (`.mascara_ausencia_declarada()`): la que `.perfilar_columna()` calcula una
  # vez y pasa aca y a las demas familias. Del resumen sale lo que se lee como
  # valor -incluidos `NaN` e infinitos-: lo que no se lee ya quedo afuera como
  # ilegible, y contarlo de nuevo lo contaria dos veces. Asi tambien sale una
  # fecha escrita que se declaro en `cadenas_ausencia` (`"1850-01-01"`), que
  # entraba al `minimo_fecha` contada ademas como faltante disfrazado.
  mascara_sentinelas <- if (is.list(regla)) {
    declarada <- if (is.logical(ausencia) &&
                     length(ausencia) == length(valores_originales)) {
      ausencia
    } else {
      .mascara_ausencia_declarada(x, regla, cuantitativos)
    }
    if (length(declarada) == length(valores_originales)) {
      declarada & (!is.na(valores_originales) | is.nan(valores_originales))
    } else {
      rep(FALSE, length(valores_originales))
    }
  } else if (!is.null(cuantitativos$mascara_sentinelas_texto)) {
    cuantitativos$mascara_sentinelas_texto
  } else if (identical(cuantitativos$clase, "numero")) {
    .mascara_sentinelas_resumen(
      valores_originales, sentinelas_declarados
    )
  } else {
    rep(FALSE, length(valores_originales))
  }
  if (!.efecto_ausencia(
    regla, "centinela_declarado", "n_valores_excluidos_resumen"
  )) {
    mascara_sentinelas[] <- FALSE
  }
  n_sentinelas_excluidos <- as.integer(sum(mascara_sentinelas))
  n_previos_excluidos <- suppressWarnings(as.numeric(
    cuantitativos$n_valores_excluidos_resumen
  ))
  if (length(n_previos_excluidos) != 1L ||
      !is.finite(n_previos_excluidos)) {
    n_previos_excluidos <- 0
  }
  n_excluidos_resumen <- as.integer(
    n_previos_excluidos + n_sentinelas_excluidos
  )
  cuantitativos$n_valores_excluidos_resumen <- n_excluidos_resumen
  if (identical(cuantitativos$clase, "numero") &&
      n_excluidos_resumen > 0L) {
    cuantitativos$estado <- "calculados_sobre_valores"
  }
  # Una fecha declarada ausencia tambien queda afuera, y el estado lo dice como
  # en los numeros; `calculados_sobre_dias` nombra otra razon y se conserva.
  # `n_fechas_resumidas` es el universo del resumen de fechas: sin las que
  # salieron, o publicaba 40 fechas resumidas junto a 6 excluidas de 40.
  if (n_sentinelas_excluidos > 0L &&
      identical(cuantitativos$estado, "calculados")) {
    cuantitativos$estado <- "calculados_sobre_valores"
  }
  if (n_sentinelas_excluidos > 0L &&
      startsWith(as.character(cuantitativos$clase), "fecha") &&
      length(cuantitativos$n_fechas_resumidas) == 1L &&
      !is.na(cuantitativos$n_fechas_resumidas)) {
    cuantitativos$n_fechas_resumidas <- as.integer(
      cuantitativos$n_fechas_resumidas -
        sum(mascara_sentinelas & is.finite(valores_originales))
    )
  }
  valores <- valores_originales[!mascara_sentinelas]
  n_nan <- if (is.numeric(valores)) sum(is.nan(valores)) else 0L
  n_infinito_positivo <- if (is.numeric(valores)) {
    sum(is.infinite(valores) & valores > 0, na.rm = TRUE)
  } else 0L
  n_infinito_negativo <- if (is.numeric(valores)) {
    sum(is.infinite(valores) & valores < 0, na.rm = TRUE)
  } else 0L
  # Los presentes que no son finitos tampoco entraron al resumen, y hasta aca
  # no se contaban como excluidos. Los dos README prometen lo contrario con
  # todas las letras -"un resumen cuantitativo sigue dejando afuera lo que no
  # vale como numero -`NaN`, `Inf`, ...- y cuando lo hace lo dice:
  # `n_valores_excluidos_resumen` los cuenta, `estado_resumen_cuantitativo`
  # deja de decir `calculados`"-. Medido sobre 28 finitos con un `Inf` y un
  # `-Inf`: `n_valores_excluidos_resumen = 0`, estado `calculados`, y el minimo
  # y la media ya calculados sin ellos.
  #
  # `n_nan` y `n_infinito_*` siguen publicando el desglose; esto agrega el
  # total, que es lo que el resto del paquete lee para declarar el alcance.
  n_no_finitos <- as.integer(n_nan + n_infinito_positivo + n_infinito_negativo)
  # La condicion miraba `clase == "numero"`, y el descarte de la linea siguiente
  # -`valores[is.finite(valores)]`- NO mira la clase: pasa para todas. Con una
  # fecha `Inf`, el resumen se calculaba sobre los finitos y la fila publicaba
  # `n_valores_excluidos_resumen = 0` con estado `calculados`, en las DOS clases
  # temporales. Lo que decide es si quedo algo afuera, no de que clase es la
  # columna; para `integer64` y para las columnas sin resumen el total de no
  # finitos es cero, asi que ahi no cambia nada.
  if (n_no_finitos > 0L) {
    n_excluidos_resumen <- as.integer(n_excluidos_resumen + n_no_finitos)
    cuantitativos$n_valores_excluidos_resumen <- n_excluidos_resumen
    cuantitativos$estado <- "calculados_sobre_valores"
  }
  valores <- valores[is.finite(valores)]
  vacio <- .resumen_vacio_cuantitativo(if (
    identical(cuantitativos$clase, "ninguna")) "no_aplica" else "sin_valores"
  )
  vacio$n_nan <- as.integer(n_nan)
  vacio$n_infinito_positivo <- as.integer(n_infinito_positivo)
  vacio$n_infinito_negativo <- as.integer(n_infinito_negativo)
  vacio$n_fechas_resumidas <- if (!is.null(cuantitativos$n_fechas_resumidas)) {
    cuantitativos$n_fechas_resumidas
  } else NA_integer_
  vacio$n_fechas_excluidas_granularidad <- if (
    !is.null(cuantitativos$n_fechas_excluidas_granularidad)
  ) cuantitativos$n_fechas_excluidas_granularidad else NA_integer_
  vacio$n_valores_excluidos_resumen <- if (
    !is.null(cuantitativos$n_valores_excluidos_resumen)
  ) cuantitativos$n_valores_excluidos_resumen else NA_integer_
  vacio$estado_resumen_cuantitativo <- if (!is.null(cuantitativos$estado)) {
    cuantitativos$estado
  } else vacio$estado_resumen_cuantitativo
  if (!is.null(fuera)) {
    salida <- .resumen_vacio_cuantitativo("omitidos_precision")
    salida$minimo_exacto <- fuera$minimo_exacto
    salida$maximo_exacto <- fuera$maximo_exacto
    salida$n_ceros <- fuera$n_ceros
    salida$n_negativos <- fuera$n_negativos
    # Los no finitos que quedaron afuera, con el desglose del resumen comun
    # (un entero escrito que el doble lee como infinito es un valor, no un
    # infinito).
    desglose <- fuera$desglose_no_finitos
    if (length(desglose)) {
      salida$n_nan <- as.integer(desglose[["n_nan"]])
      salida$n_infinito_positivo <- as.integer(
        desglose[["n_infinito_positivo"]]
      )
      salida$n_infinito_negativo <- as.integer(
        desglose[["n_infinito_negativo"]]
      )
    }
    # La mediana, por sus centrales, como en `integer64`. Los centinelas
    # declarados ya salieron (`.extremos_enteros_texto_fuera_de_precision()`):
    # los extremos, los conteos y la mediana son los de los mismos valores que
    # en las otras ramas, y los excluidos se cuentan.
    salida$mediana <- .mediana_centrales_exactas(fuera$centrales)
    salida$n_valores_excluidos_resumen <- n_previos_guarda +
      as.integer(fuera$n_sentinelas %||% 0L) +
      as.integer(fuera$n_no_finitos %||% 0L)
    # Los limites de Tukey se publican si el redondeo no los toca: los
    # cuartiles no usan ningun valor de 2^53 o mas (con esos valores como
    # infinitos siguen finitos) y los limites quedan por debajo de 2^53.
    # Entonces cada valor cae del mismo lado de cada limite que su doble, y la
    # cuenta es la exacta. Un entero escrito que el doble lee como infinito es
    # un valor: entra con su signo como infinito, que es de que lado de los
    # limites cae (tiene mas cifras que cualquier limite). Si no, se declara.
    # La densidad de la numeracion no se mide sobre valores redondeados.
    desbordados <- cuantitativos$desbordados
    con_desbordados <- if (is.logical(desbordados) &&
                           length(desbordados) == length(valores_originales)) {
      valores_originales[desbordados %in% TRUE & !mascara_sentinelas]
    } else numeric()
    valores_tukey <- c(valores, con_desbordados)
    tukey <- .tukey_resumen(valores_tukey, sentinelas_numericos)
    marcados <- valores_tukey
    grandes <- abs(marcados) >= 2^53
    marcados[grandes] <- sign(marcados[grandes]) * Inf
    cuartiles_marcados <- if (length(marcados)) stats::quantile(
      marcados, probs = c(0.25, 0.75), names = FALSE, type = 7
    ) else c(NA_real_, NA_real_)
    limites <- c(
      cuartiles_marcados,
      tukey$cuartiles[[1L]] - 1.5 * tukey$iqr,
      tukey$cuartiles[[2L]] + 1.5 * tukey$iqr
    )
    if (all(is.finite(limites) & abs(limites) < 2^53)) {
      salida$n_outliers <- tukey$n_outliers
      salida$estado_outliers <- tukey$estado_outliers
      salida$motivo_outliers <- tukey$motivo_outliers
      salida$centinela_valor <- tukey$centinela$valor
      salida$centinela_repeticiones <- tukey$centinela$n
    } else {
      salida$motivo_outliers <- paste(
        "No se evaluaron los l\u00edmites de Tukey: sus cuartiles o sus",
        "l\u00edmites dependen de valores de 2^53 o m\u00e1s, que en un doble",
        "se redondean."
      )
    }
    return(salida)
  }
  if (!length(valores)) {
    # Sin un solo valor utilizable no se calculo nada, y el estado que venia
    # describe la columna entera: `calculados`, o `calculados_sobre_valores` si
    # algo quedo afuera. `sin_valores` ya existia en
    # `.resumen_vacio_cuantitativo()` y esta rama lo pisaba dos lineas antes,
    # asi que por este camino no se publicaba nunca: una columna de treinta
    # `Inf` salia `calculados` con el minimo, el maximo y la media en `NA`.
    # Dos afirmaciones distintas, que compartian un nombre. `sin_valores` era
    # cierto de una columna vacia y de una de puros `NA`, y FALSO de una de
    # treinta `Inf` -hay treinta valores, ninguno sirve- y de una donde los
    # centinelas se llevaron todo. Medido: cinco situaciones publicaban
    # `sin_valores`, y en tres el nombre mentia.
    vacio$estado_resumen_cuantitativo <- if (
      identical(cuantitativos$clase, "ninguna")
    ) {
      "no_aplica"
    } else if (n_presentes_resumen > 0L) {
      "sin_valores_utilizables"
    } else {
      "sin_valores"
    }
    if (cuantitativos$clase %in% c("numero", "integer64")) {
      vacio$estado_outliers <- "no_evaluado"
      vacio$motivo_outliers <- paste(
        "No se evaluaron los l\u00edmites de Tukey porque no hay valores finitos;",
        "se requieren al menos 20 valores finitos y un IQR positivo."
      )
    }
    return(vacio)
  }

  # Los numeros sin mascara de texto excluyen por valor en
  # `.resumen_cuantitativo_bloques()`, sin copiar la columna; lo demas -texto
  # leido como numero, fechas- recorta con la mascara.
  valores_basicos <- if (!is.null(cuantitativos$mascara_sentinelas_texto) ||
                         (!identical(cuantitativos$clase, "numero") &&
                            any(mascara_sentinelas))) {
    valores_originales[!mascara_sentinelas]
  } else {
    valores_originales
  }
  basicos <- .resumen_cuantitativo_bloques(
    valores_basicos,
    contar_signos = identical(cuantitativos$clase, "numero"),
    excluir = if (is.null(cuantitativos$mascara_sentinelas_texto) &&
                 identical(cuantitativos$clase, "numero")) {
      .sentinelas_comparables_como_doble(sentinelas_declarados)
    } else {
      numeric()
    }
  )
  minimo <- basicos$minimo
  maximo <- basicos$maximo
  media <- basicos$media
  # La mediana sigue saliendo de `median()` y no del cuantil 0,5. No son lo
  # mismo hasta el ultimo bit: `median()` promedia los dos centrales con
  # `(a + b) / 2` y `quantile(type = 7)` interpola con `a + 0,5 * (b - a)`, que
  # redondean distinto cuando los centrales son de magnitudes muy dispares.
  # Medido con `c(-1000, 0.000111, 0.25, 1000)`: 0,12505549999999999 contra
  # 0,12505550000000001, y la diferencia llegaba a la mediana informada.
  # Ahorrar un recorrido no vale cambiar un numero que se publica.
  mediana <- stats::median(valores)
  desvio <- basicos$desvio
  # El desvio de valores finitos puede no caber en un doble -dos valores de
  # +-1,7e308 tienen un desvio de 2,4e308-, y el doble mas cercano seria `Inf`.
  # Un infinito no es un desvio: se publica `NA`, como el resumen que el motor
  # calcula, y no un `Inf` con estado `calculados`. `valores_no_finitos` sigue
  # diciendo si la columna trae infinitos de verdad.
  if (length(desvio) == 1L && is.infinite(desvio)) desvio <- NA_real_
  tukey <- .tukey_resumen(valores, sentinelas_numericos)
  centinela <- tukey$centinela
  n_outliers <- tukey$n_outliers
  estado_outliers <- tukey$estado_outliers
  motivo_outliers <- tukey$motivo_outliers

  if (identical(cuantitativos$clase, "numero")) {
    return(list(
      minimo = minimo, maximo = maximo, media = media, mediana = mediana,
      desvio = desvio, minimo_exacto = NA_character_, maximo_exacto = NA_character_,
      minimo_fecha = NA_character_, maximo_fecha = NA_character_,
      media_fecha = NA_character_, mediana_fecha = NA_character_,
      n_ceros = basicos$n_ceros, n_negativos = basicos$n_negativos,
      n_outliers = n_outliers, centinela_valor = centinela$valor,
      centinela_repeticiones = centinela$n,
      densidad_sin_centinela = centinela$densidad_sin_centinela,
      estado_outliers = estado_outliers, motivo_outliers = motivo_outliers,
      n_nan = as.integer(n_nan),
      n_infinito_positivo = as.integer(n_infinito_positivo),
      n_infinito_negativo = as.integer(n_infinito_negativo),
      n_fechas_resumidas = NA_integer_,
      n_fechas_excluidas_granularidad = NA_integer_,
      n_valores_excluidos_resumen = cuantitativos$n_valores_excluidos_resumen,
      estado_resumen_cuantitativo = cuantitativos$estado,
      # Ver el comentario de `n_resumidos` en la lista del final de esta misma
      # funcion. ESTA lista y esa son dos copias de casi el mismo conjunto de
      # campos -la de aca es la via numerica, la otra la temporal-, y agregar el
      # campo a una sola fue lo que hizo que la primera version de este arreglo
      # publicara "un numero que no se pudo establecer" en los seis casos
      # medidos. Si se toca una, hay que tocar la otra.
      n_resumidos = length(valores)
    ))
  }

  list(
    minimo = NA_real_, maximo = NA_real_, media = NA_real_, mediana = NA_real_,
    desvio = desvio, minimo_exacto = NA_character_, maximo_exacto = NA_character_,
    minimo_fecha = .fecha_resumida(minimo, cuantitativos$clase),
    maximo_fecha = .fecha_resumida(maximo, cuantitativos$clase),
    media_fecha = .fecha_resumida(media, cuantitativos$clase),
    mediana_fecha = .fecha_resumida(mediana, cuantitativos$clase),
    n_ceros = 0L, n_negativos = 0L, n_outliers = n_outliers,
    centinela_valor = centinela$valor, centinela_repeticiones = centinela$n,
    densidad_sin_centinela = centinela$densidad_sin_centinela,
    estado_outliers = estado_outliers, motivo_outliers = motivo_outliers,
    n_nan = as.integer(n_nan),
    n_infinito_positivo = as.integer(n_infinito_positivo),
    n_infinito_negativo = as.integer(n_infinito_negativo),
    n_fechas_resumidas = if (startsWith(cuantitativos$clase, "fecha") &&
        !is.null(cuantitativos$n_fechas_resumidas)) {
      cuantitativos$n_fechas_resumidas
    } else NA_integer_,
    n_fechas_excluidas_granularidad = if (
      startsWith(cuantitativos$clase, "fecha") &&
        !is.null(cuantitativos$n_fechas_excluidas_granularidad)
    ) cuantitativos$n_fechas_excluidas_granularidad else NA_integer_,
    n_valores_excluidos_resumen = if (
      !is.null(cuantitativos$n_valores_excluidos_resumen)
    ) cuantitativos$n_valores_excluidos_resumen else NA_integer_,
    estado_resumen_cuantitativo = if (!is.null(cuantitativos$estado)) {
      cuantitativos$estado
    } else "calculados",
    # Cuantos valores entraron al resumen, CONTADOS aca, donde se calculan.
    #
    # La fila de cobertura publicaba esta cifra derivandola con aritmetica sobre
    # otros tres campos -`aplicables - faltantes - excluidos`- y por eso se
    # rompio DOS veces: primero porque el `NaN` estaba en dos de los tres
    # sumandos y se restaba dos veces, y despues porque el arreglo de eso supuso
    # que todo `NaN` esta en `n_faltantes`, que es falso para un `"NaN"` de
    # TEXTO -`is.na("NaN")` es FALSE, asi que la columna lo cuenta como presente-
    # y la cifra salia sobrestimada. Medido: `c("10","20","NaN","30","40")`
    # publicaba "se calculo sobre 5" con `media = 25`, que es el promedio de
    # cuatro valores.
    #
    # Una cifra derivada de otras tres hereda todas sus definiciones de
    # presencia. Contarla en el unico lugar que sabe cuantos valores uso -este-
    # la vuelve una medicion. No se publica en la fila: viaja en el resultado de
    # la columna para que la cobertura la lea.
    n_resumidos = length(valores)
  )
}

.umbral_vocabulario_barato <- 0.5
.umbral_vocabulario_codificacion <- 0.8

# La deduplicacion se activa segun la cardinalidad. En 240.000 filas, cuatro
# valores fueron claramente favorables y 132.610 valores ya hicieron mas caro
# el recorrido para predicados baratos; la reparacion de codificacion siguio
# siendo favorable hasta una relacion de 0,8.
.vocabulario_texto <- function(textos, umbral, valores = NULL) {
  n <- length(textos)
  presentes <- !is.na(textos)
  if (is.null(valores)) valores <- unique(textos[presentes])
  distintos <- length(valores)
  usar <- n > 1L && distintos > 0L && distintos / n <= umbral
  if (usar) {
    indices <- match(textos, valores)
  } else {
    valores <- textos
    indices <- seq_len(n)
  }
  list(
    valores = valores,
    indices = indices,
    usar = usar,
    n_distintos = distintos
  )
}

.componentes_numero_texto_optimizado <- function(textos, valores = NULL) {
  vocabulario <- .vocabulario_texto(
    textos, .umbral_vocabulario_barato, valores = valores
  )
  partes <- .componentes_numero_texto(vocabulario$valores)
  if (isTRUE(vocabulario$usar)) {
    partes <- lapply(partes, function(valores) valores[vocabulario$indices])
  }
  partes
}

# Las celdas que nombra cada hallazgo de numeros escritos como texto, sobre la
# descomposicion de `.componentes_numero_texto()`. La trazabilidad las pide con
# `.mascara_trazas_numero()`.
.mascaras_trazas_numero <- function(partes) {
  list(
    numero_como_texto = partes$compatible & partes$especial,
    unidades_mixtas = partes$compatible & nzchar(partes$unidad),
    monedas_mixtas = partes$compatible & nzchar(partes$moneda)
  )
}

# El perfil descompone la columna para contar los numeros escritos como texto,
# y la trazabilidad de `numero_como_texto`, `unidades_mixtas` y `monedas_mixtas`
# la volvia a descomponer entera para nombrar las filas. Las mascaras viajan
# con el texto sobre el que se armaron, como los `cache_` del diagnostico de
# texto. Sin mascara si alguna celda presente quedo afuera de la
# descomposicion: un vocabulario que no la cubre la deja en `NA`, y la
# trazabilidad descompondria esa celda.
.cache_trazas_numero <- function(textos, partes) {
  if (anyNA(partes$compatible[!is.na(textos)])) return(NULL)
  c(list(textos = textos), .mascaras_trazas_numero(partes))
}

# La mascara de un tipo: la del perfil si se armo sobre el mismo texto, o la de
# una descomposicion nueva. La descomposicion es celda por celda; lo que la
# columna no lee sale de su `convencion`, la que el perfil publica.
.mascara_trazas_numero <- function(cache, texto, tipo, convencion = "") {
  if (is.list(cache) && identical(cache$textos, texto)) return(cache[[tipo]])
  partes <- tryCatch(.componentes_numero_texto_optimizado(texto),
                     error = function(e) NULL)
  if (is.null(partes)) return(NULL)
  partes <- .partes_que_se_leen(partes, .presentes_para_convertir(texto), convencion)
  .mascaras_trazas_numero(partes)[[tipo]]
}

.analizar_codificacion_vocabulario <- function(textos, valores = NULL,
                                              max_iteraciones = 20L,
                                              con_cache = FALSE) {
  if (!is.null(valores) && length(textos) > 1L &&
      length(valores) / length(textos) > .umbral_vocabulario_codificacion) {
    return(.analizar_codificacion(
      textos, max_iteraciones = max_iteraciones
    ))
  }
  vocabulario <- .vocabulario_texto(
    textos, .umbral_vocabulario_codificacion, valores = valores
  )
  if (!isTRUE(vocabulario$usar)) {
    return(.analizar_codificacion(
      textos, max_iteraciones = max_iteraciones
    ))
  }
  unico <- .analizar_codificacion(
    vocabulario$valores, max_iteraciones = max_iteraciones
  )
  reparados <- rep(NA_character_, length(textos))
  estados <- rep(NA_character_, length(textos))
  pasos <- vector("list", length(textos))
  consumidas <- vector("list", length(textos))
  presentes <- !is.na(vocabulario$indices)
  reparados[presentes] <- unico$reparados[vocabulario$indices[presentes]]
  estados[presentes] <- unico$estados[vocabulario$indices[presentes]]
  pasos[presentes] <- unico$pasos[vocabulario$indices[presentes]]
  consumidas[presentes] <- unico$consumidas[vocabulario$indices[presentes]]
  clasificacion <- .ftfy_mascaras_codificacion(textos, reparados, estados)
  reparables <- clasificacion$reparables
  parciales <- clasificacion$parciales
  irreparables <- clasificacion$irreparables
  afectados <- clasificacion$afectados
  evidencia <- .ftfy_evidencia_codificacion(
    textos, reparados, estados, afectados, irreparables
  )
  candidatos_expandidos <- rep(FALSE, length(textos))
  candidatos_expandidos[presentes] <-
    unico$candidatos[vocabulario$indices[presentes]]
  salida <- list(
    n = sum(afectados), n_reparables = sum(reparables),
    n_reparables_parcialmente = sum(parciales),
    n_irreparables = sum(irreparables),
    n_no_se_pudo = sum(clasificacion$no_se_pudo),
    evidencia = evidencia, reparados = reparados, estados = estados,
    pasos = pasos, afectados = afectados,
    candidatos = candidatos_expandidos, valores = as.character(textos),
    consumidas = consumidas,
    estado = .ftfy_estado_agregado(estados)
  )
  if (isTRUE(con_cache)) {
    # Estos campos conservan la salida sin expandir para que la mascara de
    # invisibles la alinee con el mismo vocabulario sin volver a reparar. El
    # resto del resultado sigue alineado a `textos` para los conteos publicados.
    salida$valores <- vocabulario$valores
    salida$candidatos_valores <- unico$candidatos
    salida$reparados_valores <- unico$reparados
    salida$estados_valores <- unico$estados
    salida$consumidas_valores <- unico$consumidas
  }
  salida
}

# El texto de una celda en la forma con que se lo lee como numero: declarado
# (`.declarar_utf8_valido()`), sin lo que no es UTF-8 valido -que no es un
# numero en ninguna sesion- y recortado con el borde del paquete
# (`.recortar_borde_texto()`), el mismo con que se lee una fecha y se reconoce un
# centinela. La comparten la descomposicion del numero regional y la conversion de
# tipo de `aplicar()`.
.texto_legible_recortado <- function(x) {
  texto <- .texto_para_operar(as.character(x))
  invalidos <- !is.na(texto) & Encoding(texto) != "latin1" & !validUTF8(texto)
  texto[invalidos] <- NA_character_
  .recortar_borde_texto(texto)
}

# La moneda que acompana a un numero escrito como texto. La comparten la forma
# completa de `.componentes_numero_texto()` y la pregunta barata de
# `.inicio_numero_texto()`, que tienen que reconocer lo mismo.
#
# Un simbolo -`U$S` o un simbolo monetario de Unicode (`\p{Sc}`: el peso, el
# euro, la libra)- es moneda delante o detras del numero, pegado o separado. La
# forma europea lo escribe detras, y se contaba solo delante: `1.234,56 $`
# quedaba como texto, sin hallazgo y sin conversion, mientras `$ 1.234,56` se
# convertia; y lo mismo con el euro. `U$S` se escribe pegado igual que `$`.
#
# El espacio junto a un simbolo es cualquier espacio, como en el recorte del
# borde de los validadores: el duro (U+00A0) o el fino (U+202F) con que una
# planilla separa el simbolo es la misma escritura que el espacio ASCII. Se
# escribe con clases de PCRE y no con los caracteres, para que el patron siga
# siendo ASCII y no obligue a leer en UTF-8 una columna que es toda ASCII.
#
# Un codigo de tres mayusculas solo es moneda separado del numero: pegado
# (`35USD`) es un codigo como `12A`.
.simbolo_moneda_numero <- "(?:U\\$S|\\p{Sc})"
.clase_espacio_numero <- "[[:space:]\\p{Z}]"
.espacio_moneda_numero <- paste0(.clase_espacio_numero, "*")
# El codigo de tres letras se separa del numero con la misma clase de espacio
# que el simbolo: `USD` + espacio duro + `35` es el mismo importe que con el
# espacio comun. Es la unica escritura de esa regla: la forma completa y la
# extraccion de abajo la usan las dos.
.espacio_codigo_numero <- paste0(.clase_espacio_numero, "+")
.moneda_delante_numero <- paste0(
  "(?:[[:upper:]]{3}", .espacio_codigo_numero, "|", .simbolo_moneda_numero,
  .espacio_moneda_numero, ")"
)

# La forma completa de un numero escrito como texto, con su moneda o su unidad:
#
# - Moneda: un codigo de tres mayusculas separado del numero por espacios,
#   delante o detras, que ademas tiene que ser ISO 4217 -se valida en
#   `.componentes_numero_texto()`: `LEY 18331` no es un importe-; o un simbolo
#   delante o detras, pegado o separado. Una sola: con moneda delante y detras
#   (`$ 35 $`, `USD 35 EUR`) el valor no es un numero, porque convertirlo
#   obligaria a elegir cual de las dos vale.
# - Unidad: `%` o una abreviatura alfabetica que termina en minuscula. Las
#   mayusculas pegadas al numero (`12A`, `13B`, `500GB`) se reservan para
#   codigos: ese valor no es un numero, traiga o no separador decimal. La
#   unidad puede seguir a una moneda escrita delante (`$ 35 kg`), no a una
#   escrita detras.
#
# El separador decimal puede abrir el numero: `,5` es `0,5` y `.5` es `0.5`,
# con la misma evidencia de convencion que su gemelo con el cero escrito.
#
# Los patrones se arman una vez y no en cada llamada: el lector se llama varias
# veces por columna en cada perfil. Quien lo usa le pasa el vector entero y no
# valor por valor: `.detectar_multivaluados()` lo llamaba una vez por cada celda
# con coma, y en una columna de 200.000 decimales eso era casi todo el perfil.
# Las unidades de medida que el paquete reconoce sin duda: es UNA lista para las
# dos formas -`4.25 kg` separada y `4.25kg` pegada-; la diferencia entre ellas es
# solo si la conversion se marca por omision, y se decide en el plan.
# Las unidades de medida que el paquete reconoce sin duda. La forma de numero
# con unidad acepta cualquier tramo de letras que termina en minuscula, y eso
# alcanza para LEER `12 kg` o `1.5 beta`, pero no para decidir nada sobre una
# columna: `1.0beta`, `1.01a` y `12.5s` son versiones, secciones y coordenadas, y
# quitarles la letra es perder el dato. Quien decide si un sufijo es una unidad
# -la inferencia de tipo y el plan de conversion- pregunta aca, y solo aca.
.UNIDADES_MEDIDA_NUMERO <- c(
  # longitud, superficie y volumen
  "mm", "cm", "dm", "m", "km", "ha", "m2", "m3", "km2", "cm2", "mm2",
  "m\u00b2", "m\u00b3", "km\u00b2", "cm\u00b2", "mm\u00b2",
  "ml", "cl", "dl", "l", "lt", "cc", "gal",
  # masa
  "mg", "g", "kg", "t", "tn", "ton", "oz", "lb", "lbs",
  # energia, potencia y carga
  "cal", "kcal", "j", "kj", "mj", "wh", "kwh", "mwh", "mah", "ah",
  "w", "kw", "mw", "v", "kv", "va", "kva", "ohm", "hz", "khz", "mhz", "ghz",
  # tiempo
  "s", "ms", "min", "h", "hs", "hr", "hrs", "seg",
  # temperatura, presion y otras
  "\u00b0c", "\u00b0f", "pa", "kpa", "hpa", "mpa", "bar", "psi", "ppm", "rpm", "db",
  "mol", "rad", "deg", "lbf",
  # longitud y superficie en unidades inglesas, velocidad, volumen culinario
  "in", "ft", "yd", "mi", "nmi", "sqft", "sqm", "mph", "kph", "kn",
  "qt", "pt", "cup", "tbsp", "tsp",
  # pantalla y datos
  "px", "dpi", "bit", "byte", "bps",
  # datos
  "kb", "mb", "gb", "tb", "pb", "kib", "mib", "gib"
)
.unidad_de_medida_conocida <- function(unidad) {
  unidad <- as.character(unidad)
  !is.na(unidad) &
    .minusculas_para_comparar(unidad, recortar = FALSE) %in%
      .UNIDADES_MEDIDA_NUMERO
}
# Dos formas de escribir un numero con algo pegado que el perfil lee como numero
# pero que tambien puede ser un codigo, y cuya conversion borra lo que lo
# acompana: la unidad PEGADA al numero (`1.5m`, `2.0l`: puede ser una version o un
# codigo de producto; `50%` no, es un porcentaje) y un importe con codigo de
# moneda -codigo o simbolo- y ceros a la izquierda en la parte entera (`USD 000101`,
# `$ 000101`: puede ser un codigo de documento). El plan las ofrece, pero no las marca.
.celdas_con_unidad_pegada <- function(texto) {
  texto <- .texto_legible_recortado(texto)
  !is.na(texto) & grepl("[0-9][[:alpha:]]", texto, perl = TRUE)
}
.celdas_con_moneda_y_ceros <- function(texto) {
  texto <- .texto_legible_recortado(texto)
  moneda_delante <- paste0(
    "(?:[[:upper:]]{3}", .espacio_codigo_numero, "|", .simbolo_moneda_numero,
    .espacio_moneda_numero, ")"
  )
  moneda_detras <- paste0(
    "(?:", .espacio_codigo_numero, "[[:upper:]]{3}|", .espacio_moneda_numero,
    .simbolo_moneda_numero, ")"
  )
  !is.na(texto) & grepl(
    paste0(
      "^", moneda_delante, "[+-]?0[0-9]|^[+-]?0[0-9][0-9.,]*", moneda_detras, "$"
    ),
    texto, perl = TRUE
  )
}
.unidad_detras_numero <- paste0(
  .espacio_moneda_numero, "(?:%|[[:alpha:]]*[[:lower:]])"
)
.moneda_detras_numero <- paste0(
  .espacio_codigo_numero, "[[:upper:]]{3}|", .espacio_moneda_numero,
  .simbolo_moneda_numero
)
.forma_numero_texto <- function(numero, unidad = .unidad_detras_numero) {
  paste0(
    "^(?:", .moneda_delante_numero, "[+-]?", numero, "(?:",
    unidad, ")?|[+-]?", numero, "(?:", unidad,
    "|", .moneda_detras_numero, ")?)$"
  )
}
.numero_coma_texto <- "(?:(?:[0-9]{1,3}(?:\\.[0-9]{3})+|[0-9]+)(?:,[0-9]+)?|,[0-9]+)"
.numero_punto_texto <- "(?:(?:[0-9]{1,3}(?:,[0-9]{3})+|[0-9]+)(?:\\.[0-9]+)?|\\.[0-9]+)"
.patron_coma_numero_texto <- .forma_numero_texto(.numero_coma_texto)
.patron_punto_numero_texto <- .forma_numero_texto(.numero_punto_texto)

# La misma forma con lo que la conversion rechaza: un tramo de letras que
# termina en mayuscula en el lugar de la unidad (`12 KG`, `850K`, `1.5TB`), y
# -como en la forma de arriba- cualquier codigo de tres mayusculas, que
# `.compatibles_numero_texto()` descarta si no es ISO 4217 (`ABC 13`). Esos
# valores no se convierten, porque convertirlos perderia lo que los acompana;
# pero siguen escritos como numeros, y para decidir si la columna guarda numeros
# como texto cuentan como tales. Se pregunta solo por los valores que la forma
# de arriba no acepto: ver `.numeros_sin_conversion()`.
.sufijo_sin_conversion_numero <- paste0(
  .espacio_moneda_numero, "[[:alpha:]]*[[:upper:]]"
)
.patron_coma_numero_sin_conversion <- .forma_numero_texto(
  .numero_coma_texto, .sufijo_sin_conversion_numero
)
.patron_punto_numero_sin_conversion <- .forma_numero_texto(
  .numero_punto_texto, .sufijo_sin_conversion_numero
)
.patron_prefijo_moneda_numero <- paste0("^[[:space:]]*", .moneda_delante_numero)
.patron_simbolo_prefijo_numero <- paste0(
  "^[[:space:]]*(", .simbolo_moneda_numero, ")"
)
.patron_simbolo_sufijo_numero <- paste0(
  .espacio_moneda_numero, "(", .simbolo_moneda_numero, ")$"
)

# La forma completa de un numero escrito como texto -`compatible`- y los
# codigos de moneda de tres letras que la deciden: la primera parte de
# `.componentes_numero_texto()`, que la usa tal cual. `.detectar_multivaluados()`
# solo pregunta si una celda con coma ya es un numero regional, y armaba para
# eso la descomposicion entera -unidad, moneda, evidencia de cada separador-.
.compatibles_numero_texto <- function(x) {
  # La declaracion va antes de la primera primitiva. Sin ella, un
  # importe con el simbolo del euro en UTF-8 sin marca -un CSV leido sin
  # `encoding`- no casaba con `\\p{Sc}` bajo `C`: el perfil proponia
  # `convertir_numero_regional`, la comprobacion del plan la daba por no
  # ejecutable y `aplicar()` no convertia, mientras en una sesion UTF-8 si.
  # Lo que no es UTF-8 valido no es un numero en ninguna sesion: bajo un locale
  # UTF-8 `trimws()` abortaba sobre el y bajo `C` lo leia por bytes.
  texto <- .texto_legible_recortado(x)
  # Lo que acompana a un numero se reconoce como moneda o como unidad, o el
  # valor no es un numero. La forma completa -`compatible`- y la extraccion de
  # mas abajo usan las mismas definiciones. Antes la forma aceptaba cualquier
  # tramo de letras detras del numero y la unidad solo el que termina en
  # minuscula: `12 KG` no se contaba, pero `1.5TB` si -por su punto-, sin
  # unidad que publicar, y la conversion, que lee con esta misma funcion, le
  # quitaba el `TB` a toda la columna sin decirlo. La forma esta escrita en
  # `.forma_numero_texto()`.
  patron_coma <- .patron_coma_numero_texto
  patron_punto <- .patron_punto_numero_texto
  # La notacion cientifica (`1e3`, `1,5E+06`) no entra en estas formas: es un
  # numero para la inferencia y el resumen, que la leen con
  # `.leer_numeros_texto()`, pero no un numero escrito con separador regional,
  # unidad o moneda. Aca no se cuenta, y la conversion regional, que lee con
  # esta misma funcion, no la convierte.
  compatible_coma <- !is.na(texto) & grepl(patron_coma, texto, perl = TRUE)
  compatible_punto <- !is.na(texto) & grepl(patron_punto, texto, perl = TRUE)
  compatible <- compatible_coma | compatible_punto
  # El resto de la extraccion cruza un salto de linea interno con `(?s)`, como
  # la del simbolo en `.componentes_numero_texto()`: la forma completa acepta
  # `USD 12\nkg` -el espacio entre el numero y la unidad puede ser un salto-, y
  # sin `(?s)` el `.*` no llegaba al final, el reemplazo no ocurria y la
  # validacion ISO recibia el texto entero, que no es un codigo: el valor
  # dejaba de ser un numero.
  patron_codigo_prefijo <- paste0(
    "^[[:space:]]*([[:upper:]]{3})", .espacio_codigo_numero
  )
  codigo_prefijo <- compatible & grepl(
    patron_codigo_prefijo, texto, perl = TRUE
  )
  codigo_delante <- rep("", length(texto))
  codigo_delante[codigo_prefijo] <- sub(
    paste0("(?s)", patron_codigo_prefijo, ".*$"), "\\1", texto[codigo_prefijo],
    perl = TRUE
  )
  patron_codigo_sufijo <- paste0(
    .espacio_codigo_numero, "([[:upper:]]{3})$"
  )
  codigo_sufijo <- .grepl_entre(compatible, patron_codigo_sufijo, texto)
  codigo_detras <- rep("", length(texto))
  codigo_detras[codigo_sufijo] <- sub(
    paste0("(?s)^.*", patron_codigo_sufijo), "\\1", texto[codigo_sufijo],
    perl = TRUE
  )
  # Tres mayusculas son una moneda solo si son un codigo ISO 4217, con la lista
  # de `validar_iso4217()`. Las que no lo son no acompanan a un numero: el
  # valor deja de ser compatible, y con eso ni se cuenta ni se convierte.
  codigos <- unique(c(
    codigo_delante[codigo_prefijo], codigo_detras[codigo_sufijo]
  ))
  if (length(codigos)) {
    falsos <- codigos[!(validar_iso4217(codigos) %in% TRUE)]
    if (length(falsos)) {
      sin_moneda <- (codigo_prefijo & codigo_delante %in% falsos) |
        (codigo_sufijo & codigo_detras %in% falsos)
      compatible_coma[sin_moneda] <- FALSE
      compatible_punto[sin_moneda] <- FALSE
      compatible[sin_moneda] <- FALSE
      codigo_prefijo[sin_moneda] <- FALSE
      codigo_sufijo[sin_moneda] <- FALSE
      codigo_delante[sin_moneda] <- ""
    }
  }
  list(
    texto = texto, compatible = compatible,
    compatible_coma = compatible_coma, compatible_punto = compatible_punto,
    codigo_prefijo = codigo_prefijo, codigo_sufijo = codigo_sufijo,
    codigo_delante = codigo_delante, codigo_detras = codigo_detras
  )
}

# `cuales & grepl()`, sin preguntar por los demas: un patron que busca al final del
# texto prueba cada corrida de espacios desde todos sus caracteres, y solo los
# textos con forma de numero la tienen corta.
.grepl_entre <- function(cuales, patron, x) {
  salida <- rep(FALSE, length(x))
  salida[cuales] <- grepl(patron, x[cuales], perl = TRUE)
  salida
}

.componentes_numero_texto <- function(x) {
  forma <- .compatibles_numero_texto(x)
  texto <- forma$texto
  compatible <- forma$compatible
  compatible_coma <- forma$compatible_coma
  compatible_punto <- forma$compatible_punto
  codigo_prefijo <- forma$codigo_prefijo
  codigo_sufijo <- forma$codigo_sufijo
  codigo_delante <- forma$codigo_delante
  codigo_detras <- forma$codigo_detras
  patron_prefijo <- .patron_prefijo_moneda_numero
  moneda <- codigo_delante
  # El simbolo se publica tal como esta escrito, delante o detras: `$ 10` y
  # `20 $` son la misma moneda, y `$` y `U$S` son dos. `(?s)` deja que el resto
  # cruce un salto de linea interno (`$ 35\nkg` responde a la forma), que sin
  # el dejaba el texto entero como moneda. Las extracciones corren solo si hay
  # a quien extraerle: cada patron se compila en cada llamada.
  simbolo_prefijo <- compatible & grepl(
    .patron_simbolo_prefijo_numero, texto, perl = TRUE
  )
  if (any(simbolo_prefijo)) {
    moneda[simbolo_prefijo] <- sub(
      paste0("(?s)", .patron_simbolo_prefijo_numero, ".*$"), "\\1",
      texto[simbolo_prefijo], perl = TRUE
    )
  }
  simbolo_sufijo <- .grepl_entre(
    compatible, .patron_simbolo_sufijo_numero, texto
  )
  if (any(simbolo_sufijo)) {
    moneda[simbolo_sufijo] <- sub(
      paste0("(?s)^.*?", .patron_simbolo_sufijo_numero), "\\1",
      texto[simbolo_sufijo], perl = TRUE
    )
  }
  sin_prefijo <- codigo_sufijo & !nzchar(moneda)
  moneda[sin_prefijo] <- codigo_detras[sin_prefijo]
  tiene_moneda <- nzchar(moneda)
  cuerpo <- texto
  cuerpo <- sub(patron_prefijo, "", cuerpo, perl = TRUE)
  # El simbolo escrito detras se quita antes de buscar la unidad: lo que queda
  # es el numero, como cuando la moneda va delante.
  if (any(simbolo_sufijo)) {
    cuerpo[simbolo_sufijo] <- sub(
      .patron_simbolo_sufijo_numero, "", cuerpo[simbolo_sufijo], perl = TRUE
    )
  }
  # La unidad es el tramo alfabetico entero cuando termina en minuscula, o `%`:
  # lo mismo que `unidad_detras` acepta arriba. Lo otro que la forma admite
  # detras del numero es la moneda: el codigo, que no es una unidad, y el
  # simbolo, ya quitado.
  tiene_unidad <- compatible & grepl("(?:%|[[:lower:]])$", cuerpo, perl = TRUE)
  unidad <- rep("", length(texto))
  unidad[tiene_unidad] <- sub(
    paste0("^.*?", .espacio_moneda_numero, "(%|[[:alpha:]]+)$"), "\\1",
    cuerpo[tiene_unidad],
    perl = TRUE
  )
  # Cada corrida se prueba una vez, desde su primer caracter. Probada desde todos,
  # un texto de diez mil letras o espacios que no terminan el valor tardaba mas de
  # medio segundo.
  sin_unidad <- sub(
    paste0("(?<!", .clase_espacio_numero, ")", .clase_espacio_numero, "*+",
           "(?:%|(?<![[:alpha:]])[[:alpha:]]++)$"), "", cuerpo, perl = TRUE
  )
  tiene_coma <- grepl(",", sin_unidad, fixed = TRUE, useBytes = TRUE)
  tiene_punto <- grepl(".", sin_unidad, fixed = TRUE, useBytes = TRUE)
  punto_tres <- grepl(
    "^[+-]?[0-9]{1,3}(?:\\.[0-9]{3})+$", sin_unidad, perl = TRUE
  )
  coma_tres <- grepl(
    "^[+-]?[0-9]{1,3}(?:,[0-9]{3})+$", sin_unidad, perl = TRUE
  )
  # Un separador seguido de tres digitos es evidencia cuando no puede agrupar
  # miles: detras de cuatro digitos o mas, o abriendo el numero. `,500` es
  # medio, igual que `0,500`; con uno, dos o mas de tres digitos detras el
  # separador inicial ya es evidencia por la expresion anterior.
  evidencia_coma <- compatible_coma & (
    grepl("\\.[0-9]{3}(?:\\.[0-9]{3})*,[0-9]+$", sin_unidad, perl = TRUE) |
      grepl(",[0-9]{1,2}$|,[0-9]{4,}$", sin_unidad, perl = TRUE) |
      grepl("^[+-]?(?:[0-9]{4,})?,[0-9]{3}$", sin_unidad, perl = TRUE)
  )
  evidencia_punto <- compatible_punto & (
    grepl(",[0-9]{3}(?:,[0-9]{3})*\\.[0-9]+$", sin_unidad, perl = TRUE) |
      grepl("\\.[0-9]{1,2}$|\\.[0-9]{4,}$", sin_unidad, perl = TRUE) |
      grepl("^[+-]?(?:[0-9]{4,})?\\.[0-9]{3}$", sin_unidad, perl = TRUE)
  )
  especial <- tiene_coma | tiene_punto | tiene_moneda | nzchar(unidad)
  list(
    texto = texto, compatible = compatible, especial = especial,
    cuerpo = sin_unidad, unidad = unidad, tiene_coma = tiene_coma,
    tiene_punto = tiene_punto, punto_tres = punto_tres, coma_tres = coma_tres,
    compatible_coma = compatible_coma, compatible_punto = compatible_punto,
    evidencia_coma = evidencia_coma, evidencia_punto = evidencia_punto,
    moneda = moneda
  )
}

# La notacion cientifica: una mantisa con a lo sumo un separador y su
# exponente, con signo o sin el (`1e5`, `1.2E-05`, `1,5e+3`). La inferencia la
# cuenta como numero antes de conjeturar un identificador -tiene letras y
# digitos, y con valores distintos salia `identificador` o `doble` segun el
# signo del exponente-, y el lector resuelve su separador sin la convencion.
.forma_cientifica_numero_texto <- function(x) {
  posicion <- regexpr(
    "^[+-]?(?:[0-9]+(?:[.,][0-9]+)?|[.,][0-9]+)[eE][+-]?[0-9]+$",
    x, perl = TRUE
  )
  !is.na(x) & posicion > 0L
}

# Un numero que empieza con el separador decimal: `.5`, `,5`, `-.25`.
.separador_inicial_numero_texto <- function(x) {
  !is.na(x) & grepl("^[+-]?[.,][0-9]+$", x, perl = TRUE)
}

# El separador que abre un numero y el de la mantisa de la notacion cientifica
# solo pueden ser decimales: ninguna convencion los lee como miles. Con la
# regla general, `.5` en una columna de coma decimal perdia el punto -quedaba
# 5- y `3.5e2` quedaba sin lectura, mientras la inferencia contaba los dos.
#
# `con_miles` son los valores que traen el separador de miles de la convencion:
# los unicos cuya lectura cambia, y los unicos sobre los que se pregunta. El
# lector pasa por aca en cada lectura de la columna, y en una columna de punto
# decimal sin ninguna coma no cuesta nada.
.separador_solo_decimal <- function(x, con_miles) {
  if (any(con_miles)) {
    candidatos <- x[con_miles]
    con_miles[con_miles] <- .separador_inicial_numero_texto(candidatos) |
      .forma_cientifica_numero_texto(candidatos)
  }
  con_miles
}

# Si el texto empieza como un numero escrito como texto: la moneda delante, el
# signo, y un digito o el separador decimal que abre el numero. Es la pregunta
# barata con que el analisis decide si mira la columna (al menos el 80 % de los
# valores presentes), y la hacen igual sus dos caminos. La moneda delante es la
# misma que acepta la forma completa (`.moneda_delante_numero`): si no, un
# valor que la forma cuenta podia quedar fuera antes de preguntarle. Y el borde,
# el de los lectores (`.recortar_espacios_borde()`).
.patron_inicio_numero_texto <- paste0(
  "^[\\s\\p{Z}]*", .moneda_delante_numero, "?[+-]?(?:[0-9]|[.,][0-9])"
)

.inicio_numero_texto <- function(x) {
  grepl(.patron_inicio_numero_texto, x, perl = TRUE)
}

# Resuelve los separadores de un numero escrito como texto segun la convencion
# decimal: con `decimal_coma` el punto agrupa miles y la coma es decimal; con
# `decimal_punto`, al reves. Es el texto que la remediacion le pasa a
# `as.numeric()` -`.texto_regional_normalizado()`- y el que el resumen
# cuantitativo lee de la misma columna. Escrita una vez: el perfil publicaba
# `numero_texto_convencion = "decimal_coma"` y resumia `1.500` como 1,5 con un
# `sub(",", ".")` propio, mientras la limpieza del mismo paquete, con la
# convencion publicada, convertia el mismo texto en 1500.
.normalizar_separadores_numero <- function(texto, convencion,
                                           separador_libre = NULL) {
  coma <- identical(convencion, "decimal_coma")
  if (!coma && !identical(convencion, "decimal_punto")) return(texto)
  # Quien ya lo calculo sobre el mismo vector lo pasa, para no repetir la
  # pasada en cada lectura de la columna.
  if (is.null(separador_libre)) {
    separador_libre <- .separador_solo_decimal(
      texto,
      !is.na(texto) & grepl(
        if (coma) "." else ",", texto, fixed = TRUE, useBytes = TRUE
      )
    )
  }
  normalizado <- if (coma) {
    sub(",", ".", gsub(".", "", texto, fixed = TRUE), fixed = TRUE)
  } else {
    gsub(",", "", texto, fixed = TRUE)
  }
  if (any(separador_libre)) {
    normalizado[separador_libre] <- sub(
      ",", ".", texto[separador_libre], fixed = TRUE
    )
  }
  normalizado
}

# El numero que el perfil lee en cada texto de una columna inferida entera o
# doble, con la convencion decimal que el MISMO perfil publica en
# `numero_texto_convencion` -si no llega, se calcula con la misma funcion que la
# publica-.
#
# - `decimal_coma` y `decimal_punto`: la normalizacion compartida. El separador
#   de miles solo vale agrupando de a tres; un punto que no agrupa en una columna
#   de coma decimal no tiene lectura con esa convencion y queda afuera. El
#   separador que abre el numero y el de una mantisa con exponente no agrupan
#   nunca: ver `.separador_solo_decimal()`.
# - `ambigua` y `mixta`: la columna no decide. Cada valor se lee con su PROPIA
#   evidencia -`2,5` y `1.234,5` solo admiten una lectura- y el que no la tiene
#   -`1.500`, `1,500`- queda afuera: elegir seria inventar, igual que con una
#   fecha que dos formatos leen distinto.
# - sin separadores, o sin convencion evaluada: la lectura de siempre.
#
# Y en todas, dos reglas que valen para cualquier convencion:
#
# - un valor cuyo primer grupo de miles empieza con cero -`099.123.456`, o
#   `0.500` con coma decimal- no es un importe en ninguna: es un telefono o un
#   codigo, y quitarle los separadores lo volvia `99123456`;
# - solo se lee la FORMA que la inferencia cuenta como numero
#   (`.formas_numero_texto()`): el resumen recorre la columna entera y la
#   inferencia puede haber mirado una muestra, y `as.numeric()` lee mas de lo
#   que la inferencia valido -`0x1A` es 26, `5.` es 5-. Lo que entraba asi al
#   maximo y a la media lo hacia sin declararse.
#
# Lo que queda afuera vuelve `NA`, y quien llama lo cuenta y lo declara
# (`n_valores_excluidos_resumen`), como cualquier texto que no llega a numero.
# `NaN` e `Inf` escritos siguen siendo `NaN` e `Inf`: el resumen los cuenta en
# sus propios campos y no en el maximo.
#
# El borde que se quita es el del paquete (`.recortar_borde_texto()`): con
# `trimws()`, un `-999` declarado y escrito con un espacio duro al borde era un
# faltante disfrazado para la deteccion y un texto ilegible para el resumen.
# `recortado` lo pasa quien ya lo recorto: la columna se lee varias veces por
# perfil.
.normalizar_numeros_texto <- function(texto, convencion = NULL,
                                      recortado = FALSE) {
  if (!recortado) texto <- .recortar_borde_texto(as.character(texto))
  # Una celda que no es UTF-8 valido no es un numero y no se lee. El perfil ya la
  # saca antes de llegar aca; una accion lee la columna como esta, y por esa sola
  # celda las expresiones de abajo fallaban y la accion quedaba sin correr en
  # todas las demas filas.
  ilegibles <- !validUTF8(texto) & Encoding(texto) != "latin1"
  if (any(ilegibles)) texto[ilegibles] <- NA_character_
  con_separador <- !is.na(texto) & grepl("[.,]", texto, perl = TRUE)
  if (!any(con_separador)) {
    return(texto)
  }
  if (is.null(convencion)) {
    convencion <- .analizar_numeros_texto(texto)$convencion
  }
  convencion <- if (length(convencion) == 1L && !is.na(convencion)) {
    as.character(convencion)
  } else ""
  if (identical(convencion, "es-UY")) convencion <- "decimal_coma"
  normalizado <- texto
  if (convencion %in% c("decimal_coma", "decimal_punto")) {
    coma <- identical(convencion, "decimal_coma")
    miles <- if (coma) "." else ","
    agrupado <- if (coma) .patron_miles_coma else .patron_miles_punto
    con_miles <- con_separador & grepl(miles, texto, fixed = TRUE, useBytes = TRUE)
    separador_libre <- .separador_solo_decimal(texto, con_miles)
    sin_lectura <- con_miles & !separador_libre &
      !grepl(agrupado, texto, perl = TRUE)
    normalizado[sin_lectura] <- NA_character_
    normalizado <- .normalizar_separadores_numero(
      normalizado, convencion, separador_libre
    )
  } else if (convencion %in% c("ambigua", "mixta")) {
    partes <- .componentes_numero_texto(texto[con_separador])
    propia <- rep(NA_character_, sum(con_separador))
    propia[partes$evidencia_coma & !partes$evidencia_punto] <- "decimal_coma"
    propia[partes$evidencia_punto & !partes$evidencia_coma] <- "decimal_punto"
    leidos <- texto[con_separador]
    # La misma regla que con la convencion de la columna, con la del valor:
    # los miles agrupan de a tres y sin cero adelante. `099.123,45` trae la
    # coma y su primer grupo empieza con cero; `1.23,5` no agrupa.
    cero <- (propia %in% "decimal_coma" &
               grepl(".", leidos, fixed = TRUE, useBytes = TRUE) &
               !grepl(.patron_miles_coma, leidos, perl = TRUE)) |
      (propia %in% "decimal_punto" &
         grepl(",", leidos, fixed = TRUE, useBytes = TRUE) &
         !grepl(.patron_miles_punto, leidos, perl = TRUE))
    propia[cero] <- NA_character_
    for (lectura in c("decimal_coma", "decimal_punto")) {
      cuales <- !is.na(propia) & propia == lectura
      leidos[cuales] <- .normalizar_separadores_numero(leidos[cuales], lectura)
    }
    leidos[is.na(propia)] <- NA_character_
    normalizado[con_separador] <- leidos
  } else {
    normalizado <- sub(",", ".", texto, fixed = TRUE)
  }
  normalizado
}

# El lector comun: lo usan la inferencia del tipo, el resumen, la frase de
# `tipo_declarado_distinto` y la conversion de tipo, y por eso cuentan y leen lo
# mismo. No atraviesa una unidad ni una moneda: `12 kg` y `USD 35` no son
# numeros para el, sino numeros escritos como texto, que cuenta y convierte
# `.componentes_numero_texto()`.
.leer_numeros_texto <- function(texto, convencion = NULL) {
  texto <- .recortar_borde_texto(as.character(texto))
  normalizado <- .normalizar_numeros_texto(texto, convencion, recortado = TRUE)
  .solo_formas_numero(suppressWarnings(as.numeric(normalizado)), texto)
}

# Los miles agrupados de a tres, con el primer grupo sin cero adelante, y la
# parte decimal con el otro separador. Los comparten la inferencia y el lector.
.patron_miles_coma <- "^[+-]?[1-9][0-9]{0,2}(?:\\.[0-9]{3})+(?:,[0-9]+)?$"
.patron_miles_punto <- "^[+-]?[1-9][0-9]{0,2}(?:,[0-9]{3})+(?:\\.[0-9]+)?$"

# Las formas que la inferencia cuenta como numero, antes de la convencion: un
# solo separador con su exponente (`1234,56`, `1.5e3`, `.5`), o los miles
# agrupados de a tres sin cero adelante (`1.234,56`, `1,234.56`, `1.234.567`).
# Que una forma este aca no dice que se lea: la convencion decide. Dice que lo
# que no esta no se lee nunca.
.formas_numero_texto <- function(texto) {
  !is.na(texto) & (
    grepl("^[+-]?(?:[0-9]+(?:[.,][0-9]+)?|[.,][0-9]+)(?:[eE][+-]?[0-9]+)?$",
          texto, perl = TRUE) |
      grepl(.patron_miles_coma, texto, perl = TRUE) |
      grepl(.patron_miles_punto, texto, perl = TRUE)
  )
}

.solo_formas_numero <- function(valores, texto) {
  leidos <- is.finite(valores)
  if (any(leidos)) {
    fuera <- leidos
    fuera[leidos] <- !.formas_numero_texto(texto[leidos])
    valores[fuera] <- NA_real_
  }
  valores
}

.frecuencias_unidades_numero <- function(partes, presentes) {
  unidades <- partes$unidad[presentes & partes$compatible & nzchar(partes$unidad)]
  if (!length(unidades)) return(stats::setNames(integer(), character()))
  niveles <- unique(unidades)
  salida <- tabulate(match(unidades, niveles), nbins = length(niveles))
  stats::setNames(as.integer(salida), niveles)
}

.frecuencias_monedas_numero <- function(partes, presentes) {
  monedas <- partes$moneda[presentes & partes$compatible & nzchar(partes$moneda)]
  if (!length(monedas)) return(stats::setNames(integer(), character()))
  niveles <- unique(monedas)
  salida <- tabulate(match(monedas, niveles), nbins = length(niveles))
  stats::setNames(as.integer(salida), niveles)
}

# El tipo de cada parte, para un vector de partes: la deteccion pregunta por
# todas las partes de la columna de una vez. Cada pregunta se hace solo sobre lo
# que las anteriores no resolvieron, en el orden de siempre: entero,
# alfanumerico (solo letras y digitos, con al menos uno de cada uno),
# identificador con separador y, si no, texto.
.tipo_parte_multivaluada <- function(valores) {
  tipos <- rep("texto", length(valores))
  if (!length(valores)) return(tipos)
  numerico <- grepl("^[+]?[0-9]+$", valores, perl = TRUE)
  tipos[numerico] <- "numerico"
  pendientes <- which(!numerico)
  alfanumerico <- pendientes[
    grepl("^[[:alnum:]]+$", valores[pendientes], perl = TRUE)
  ]
  alfanumerico <- alfanumerico[
    grepl("[[:alpha:]]", valores[alfanumerico], perl = TRUE)
  ]
  alfanumerico <- alfanumerico[
    grepl("[0-9]", valores[alfanumerico], perl = TRUE)
  ]
  tipos[alfanumerico] <- "alfanumerico"
  pendientes <- pendientes[tipos[pendientes] == "texto"]
  identificador <- pendientes[grepl(
    "^[+]?[0-9]{4,8}[-./][0-9]+$", valores[pendientes], perl = TRUE
  )]
  tipos[identificador] <- "identificador"
  tipos
}

# Las partes recortadas de cada celda, en una pasada sobre todas las celdas.
# Devuelve cuales valen como lista -al menos dos partes y ninguna vacia-, sus
# partes en el orden de las celdas y cuantas partes tiene cada una.
.partir_celdas_multivaluadas <- function(textos, delimitador) {
  piezas <- strsplit(textos, delimitador, fixed = TRUE)
  largos <- lengths(piezas)
  partes <- .recortar_borde_texto(unlist(piezas, use.names = FALSE))
  celda <- rep.int(seq_along(textos), largos)
  vacias <- tabulate(celda[!nzchar(partes)], nbins = length(textos))
  validas <- largos >= 2L & vacias == 0L
  list(
    validas = validas,
    partes = partes[validas[celda]],
    largos = largos[validas]
  )
}

.patron_partes_multivaluada <- function(valores, expandir = FALSE) {
  # El patron de cada parte, con la misma generalizacion que publica
  # `descubrir_patrones()`: solo se compara la homogeneidad de las partes, asi
  # que no hace falta su tabla. Se la armaba y se la descartaba, y en una
  # columna de listas era la mitad del costo de esta comparacion.
  .generalizar_a_patron(
    valores, distinguir_mayusculas = TRUE, expandir = expandir
  )
}

.detectar_multivaluados <- function(x) {
  vacio <- list()
  if (!is.character(x) && !is.factor(x)) return(vacio)
  textos <- as.character(x)
  presentes <- !is.na(textos) & nzchar(.recortar_borde_texto(textos))
  n_presentes <- sum(presentes)
  if (n_presentes < 2L) return(vacio)

  # La columna se mira entera en cada pasada y no celda por celda: cada llamada
  # chica a una expresion regular tiene un costo fijo -en Windows, decenas de
  # microsegundos-, y una columna de 200.000 celdas con coma las multiplicaba
  # por cientos de miles. No cambia ninguna respuesta. R elige como lee un
  # vector mirando las marcas de codificacion de todos sus valores, pero las
  # clases de estas expresiones son ASCII y la columna llega de
  # `.texto_analizable()`, con todo lo que no es ASCII marcado UTF-8 y valido.
  # Cada pregunta descarta un delimitador sin dejar rastro, asi que van de la
  # mas barata a la mas cara.
  maximo_celdas <- max(1L, floor(n_presentes / 2L))
  # Las celdas sin ningun delimitador no dependen del delimitador que se mira:
  # se leen una sola vez, la primera vez que hacen falta.
  resto <- NULL
  candidatos <- list()
  for (delimitador in c(",", ";", "|")) {
    indices <- which(presentes & grepl(delimitador, textos, fixed = TRUE))
    if (!length(indices)) next
    if (delimitador == ",") {
      # No convertir un decimal o un separador de miles en una lista de
      # valores: si la celda completa ya es un numero regional, se excluye. Va
      # antes de partir las celdas: en una columna de decimales con coma no
      # queda ninguna, y no hay nada que partir.
      numericas <- .compatibles_numero_texto(textos[indices])$compatible
      indices <- indices[!numericas]
      if (!length(indices)) next
    }
    division <- .partir_celdas_multivaluadas(textos[indices], delimitador)
    if (!any(division$validas)) next
    indices <- indices[division$validas]
    # Si mas de la mitad de las celdas presentes traen el delimitador, es la
    # forma de la columna y no una lista dentro de ella.
    if (length(indices) > maximo_celdas) next
    partes <- division$partes
    tipo_dominante <- unique(.tipo_parte_multivaluada(partes))
    if (length(tipo_dominante) != 1L ||
        !tipo_dominante %in% c("numerico", "alfanumerico", "identificador")) {
      next
    }
    # Un entero se compara por su patron comprimido (`9+`), que admite largos
    # parecidos; lo demas, por el expandido, que exige el mismo largo.
    expandir <- tipo_dominante != "numerico"
    patron_partes <- .patron_partes_multivaluada(partes, expandir = expandir)
    homogeneas <- if (tipo_dominante == "numerico") {
      length(unique(patron_partes)) == 1L &&
        (max(nchar(partes)) - min(nchar(partes)) <= 2L)
    } else {
      length(unique(patron_partes)) == 1L &&
        length(unique(nchar(partes))) == 1L
    }
    if (!homogeneas) next

    if (is.null(resto)) {
      indices_resto <- which(presentes & !grepl(
        "[,;|]", textos, perl = TRUE
      ))
      resto <- .recortar_borde_texto(textos[indices_resto])
      tipos_resto <- .tipo_parte_multivaluada(resto)
    }
    if (length(resto)) {
      resto_dominante <- resto[tipos_resto == tipo_dominante]
      if (!length(resto_dominante)) next
      patrones_resto <- .patron_partes_multivaluada(
        resto_dominante, expandir = expandir
      )
      if (!all(patrones_resto %in% unique(patron_partes))) next
    }
    candidatos[[length(candidatos) + 1L]] <- list(
      delimitador = delimitador,
      indices = indices,
      n_celdas = length(indices),
      valores_por_celda = table(division$largos),
      n_valores = length(partes)
    )
  }
  if (!length(candidatos)) return(vacio)
  indices <- .sort_por_bytes(unique(unlist(lapply(candidatos, `[[`, "indices"))))
  distribuciones <- lapply(candidatos, `[[`, "valores_por_celda")
  niveles <- .sort_por_bytes(unique(as.integer(unlist(lapply(
    distribuciones, names
  )))))
  frecuencias_valores <- stats::setNames(vapply(niveles, function(n) {
    sum(vapply(distribuciones, function(distribucion) {
      # Una `table` aborta cuando se le pide un nombre que no tiene, en lugar
      # de devolver `NULL`. Con listas de tres valores separadas por `,` y de
      # dos separadas por `;`, la de `,` no tiene `2`, y `perfilar()` abortaba
      # la tabla entera.
      nombre <- as.character(n)
      if (nombre %in% names(distribucion)) {
        as.integer(distribucion[[nombre]])
      } else {
        0L
      }
    }, integer(1L)))
  }, integer(1L)), as.character(niveles))
  list(list(
    delimitador = paste(vapply(candidatos, `[[`, character(1L), "delimitador"),
                        collapse = " / "),
    indices = indices,
    n_celdas = length(indices),
    valores_por_celda = frecuencias_valores,
    n_valores = sum(vapply(candidatos, `[[`, numeric(1L), "n_valores"))
  ))
}

.convencion_de_partes <- function(partes, presentes, especiales) {
  hay_evidencia_coma <- any(partes$evidencia_coma[presentes])
  hay_evidencia_punto <- any(partes$evidencia_punto[presentes])
  if (hay_evidencia_coma && hay_evidencia_punto) {
    "mixta"
  } else if (hay_evidencia_coma) {
    "decimal_coma"
  } else if (hay_evidencia_punto) {
    "decimal_punto"
  } else if (any((partes$punto_tres | partes$coma_tres) & especiales)) {
    "ambigua"
  } else {
    "sin_separadores"
  }
}

# Cuales de esos numeros, ya sin unidad ni moneda, no se leen con la convencion
# decimal de la columna. Lo preguntan el perfil, que los cuenta, y la conversion
# del plan, que se detiene con uno: si lo contestan por separado, el perfil dice
# que la columna se puede convertir y el plan que no.
.numeros_sin_lectura <- function(cuerpo, convencion) {
  distintos <- unique(cuerpo)
  leidos <- .leer_numeros_texto(distintos, convencion)
  (is.na(leidos) & !is.nan(leidos))[match(cuerpo, distintos)]
}

# `099.123.456` junto a `1.234,56` tiene la forma de un numero con miles, pero
# los miles no empiezan con cero: es un telefono o un codigo, y la columna no lo
# lee. Deja de contar como numero escrito como texto y queda en `sin_lectura`.
# Solo con una convencion decimal, y solo si alguno trae el separador de miles:
# sin el, todo lo que tiene la forma se lee.
.partes_que_se_leen <- function(partes, presentes, convencion) {
  miles <- switch(convencion, decimal_coma = partes$tiene_punto,
                  decimal_punto = partes$tiene_coma, NULL)
  candidatos <- which(presentes & partes$compatible)
  if (is.null(miles) || !any(miles[candidatos])) return(partes)
  fuera <- candidatos[.numeros_sin_lectura(partes$cuerpo[candidatos], convencion)]
  if (!length(fuera)) return(partes)
  for (campo in c("compatible", "compatible_coma", "compatible_punto")) {
    partes[[campo]][fuera] <- FALSE
  }
  partes$sin_lectura <- seq_along(partes$compatible) %in% fuera
  partes
}

# Las dos formas de analizar numeros escritos como texto -la directa y la que
# pasa por el vocabulario- comparten toda la interpretacion: convencion decimal,
# unidad y moneda. Lo unico que cambia entre ellas es COMO se obtienen `partes`,
# `presentes` y `especiales`; una vez que estan, la lectura es la misma.
#
# Estaba escrita dos veces, cuarenta y ocho lineas cada una. No es solo
# repeticion: las dos tienen que dar el mismo veredicto sobre los mismos
# valores, o la misma columna se describiria distinto segun por que camino se
# la miro.
#
# Un valor con la forma de un numero y un sufijo que no es una unidad o un
# codigo que no es ISO 4217 (`12 KG`, `ABC 13`) no se convierte, pero sigue
# escrito como un numero. Para decidir si la columna guarda numeros como texto
# cuenta como tal: entra en `proporcion_forma`, la proporcion con que se decide
# `numero_como_texto` (`.fila_con_numeros_como_texto()`). No entra en
# `proporcion`, la de los valores que la conversion lee, que es la que publica
# `proporcion_numeros_texto` y la que leen la frase de `tipo_declarado_distinto`
# y el motivo del plan; y `seguro` queda falso mientras haya alguno. Su numero se
# mira contra la convencion como el de cualquier otro valor. Sin contarlo, un
# solo `12 KG` entre cuatro valores dejaba la proporcion en 0,75 y apagaba el
# hallazgo de la columna entera, tambien para `1,5` y `2,5`, que son numeros.
.interpretar_numeros_texto <- function(partes, presentes, especiales,
                                      n_presentes) {
  sin_conversion <- .numeros_sin_conversion(partes, presentes)
  convencion <- .convencion_de_partes(partes, presentes, especiales)
  compatibles_convencion <- switch(
    convencion,
    decimal_coma = partes$compatible_coma,
    decimal_punto = partes$compatible_punto,
    sin_separadores = partes$compatible,
    partes$compatible
  )
  if (!is.null(sin_conversion)) {
    compatibles_convencion <- compatibles_convencion | switch(
      convencion,
      decimal_coma = sin_conversion$coma,
      decimal_punto = sin_conversion$punto,
      sin_conversion$forma
    )
  }
  # Un telefono entre importes no vuelve ambigua la convencion de los importes.
  sin_lectura <- if (is.null(partes$sin_lectura)) FALSE else
    presentes & partes$sin_lectura
  compatibles_convencion <- compatibles_convencion | sin_lectura
  ambiguos <- convencion %in% c("ambigua", "mixta") |
    any(presentes & !compatibles_convencion)
  unidades <- unique(partes$unidad[presentes & partes$compatible])
  unidades_no_vacias <- unidades[nzchar(unidades)]
  unidad_consistente <- length(unidades_no_vacias) <= 1L &&
    !(length(unidades_no_vacias) && any(!nzchar(unidades)))
  monedas <- unique(partes$moneda[presentes & partes$compatible])
  monedas_no_vacias <- monedas[nzchar(monedas)]
  moneda_consistente <- length(monedas_no_vacias) <= 1L &&
    !(length(monedas_no_vacias) && any(!nzchar(monedas)))
  compatibles <- sum(presentes & partes$compatible)
  n_sin_conversion <- if (is.null(sin_conversion)) 0L else
    sum(presentes & sin_conversion$forma)
  evidencia <- paste(
    .comillas_sin_locale(utils::head(unique(partes$texto[especiales]), 6L), quote = '"'),
    collapse = "; "
  )
  if (n_sin_conversion > 0L) {
    evidencia <- paste0(
      evidencia, "; ", .miles_trabajo(n_sin_conversion),
      if (n_sin_conversion == 1L) {
        " valor lleva un sufijo o un c\u00f3digo que no es una unidad ni una moneda y no se convierte: "
      } else {
        " valores llevan un sufijo o un c\u00f3digo que no es una unidad ni una moneda y no se convierten: "
      },
      paste(.comillas_sin_locale(utils::head(unique(
        partes$texto[presentes & sin_conversion$forma]
      ), 3L), quote = '"'), collapse = "; ")
    )
  }
  n_sin_lectura <- sum(sin_lectura)
  if (n_sin_lectura > 0L) {
    evidencia <- paste0(
      evidencia, "; ", .miles_trabajo(n_sin_lectura),
      if (n_sin_lectura == 1L) {
        " valor agrupa de a tres cifras con un cero adelante, no se lee como n\u00famero y no se convierte: "
      } else {
        " valores agrupan de a tres cifras con un cero adelante, no se leen como n\u00fameros y no se convierten: "
      },
      paste(.comillas_sin_locale(utils::head(
        unique(partes$texto[sin_lectura]), 3L
      ), quote = '"'), collapse = "; ")
    )
  }
  list(
    n = sum(especiales),
    proporcion = if (n_presentes) compatibles / n_presentes else NA_real_,
    # Con la forma y no con la lectura: unos telefonos no apagan el hallazgo de
    # los importes de la misma columna.
    proporcion_forma = if (n_presentes) {
      (compatibles + n_sin_conversion + n_sin_lectura) / n_presentes
    } else NA_real_,
    ambiguo = isTRUE(ambiguos),
    seguro = compatibles == n_presentes && !isTRUE(ambiguos) &&
      unidad_consistente && moneda_consistente,
    evidencia = evidencia,
    unidad = if (length(unidades_no_vacias) == 1L) unidades_no_vacias else "",
    moneda = if (length(monedas_no_vacias) == 1L) monedas_no_vacias else "",
    convencion = convencion,
    unidades = .frecuencias_unidades_numero(partes, presentes),
    monedas = .frecuencias_monedas_numero(partes, presentes),
    n_presentes = n_presentes
  )
}

# Los valores presentes con la forma de un numero que la conversion no lee
# porque lo que los acompana no es una unidad ni una moneda: ver
# `.patron_coma_numero_sin_conversion`. Se pregunta solo por los que no son
# `compatible`, y una vez por texto distinto: en una columna sin ninguno no
# cuesta nada y devuelve `NULL`.
.numeros_sin_conversion <- function(partes, presentes) {
  candidatos <- which(presentes & !partes$compatible)
  # Los que no se leen por sus miles no llevan un sufijo rechazado: ver
  # `.partes_que_se_leen()`.
  if (!is.null(partes$sin_lectura)) {
    candidatos <- candidatos[!partes$sin_lectura[candidatos]]
  }
  if (!length(candidatos)) return(NULL)
  textos <- partes$texto[candidatos]
  valores <- unique(textos)
  en_coma <- grepl(.patron_coma_numero_sin_conversion, valores, perl = TRUE)
  en_punto <- grepl(.patron_punto_numero_sin_conversion, valores, perl = TRUE)
  if (!any(en_coma | en_punto)) return(NULL)
  posicion <- match(textos, valores)
  coma <- punto <- rep(FALSE, length(presentes))
  coma[candidatos] <- en_coma[posicion]
  punto[candidatos] <- en_punto[posicion]
  list(coma = coma, punto = punto, forma = coma | punto)
}

# Si el perfil lee la columna como numeros escritos como texto: hay alguno con
# separador regional, unidad o moneda, y al menos el 80 % de los valores
# presentes responde a esa forma o a la de un numero con un sufijo o un codigo
# que no se convierte (`12 KG`, `ABC 13`). Es la condicion con que se publica
# `numero_como_texto`, y por eso la que manda la conversion del plan por la via
# regional. La preguntan el hallazgo, su cobertura y la frase de
# `tipo_declarado_distinto` (`.riesgos_conversion_tipo()`), que tiene que decir
# lo mismo que ese plan; las tres en el perfil, con el analisis de la columna a
# mano.
#
# La proporcion es `proporcion_forma` del analisis (`numeros_texto`, ver
# `.interpretar_numeros_texto()`), no `proporcion_numeros_texto`: esa cuenta
# solo lo que la conversion lee, y con ella un `12 KG` entre cuatro valores
# apagaba el hallazgo para los otros tres. Un analisis que no llego a
# interpretar la columna no trae `proporcion_forma`; entonces decide la fila, y
# su `n_numeros_texto` es cero o `NA`.
.fila_con_numeros_como_texto <- function(fila, numeros_texto) {
  n <- fila[["n_numeros_texto"]]
  proporcion <- if (is.list(numeros_texto) &&
                    length(numeros_texto[["proporcion_forma"]]) == 1L) {
    numeros_texto[["proporcion_forma"]]
  } else {
    fila[["proporcion_numeros_texto"]]
  }
  length(n) == 1L && isTRUE(n > 0L) && length(proporcion) == 1L &&
    is.finite(proporcion) && proporcion >= 0.8
}

# `pesos`, si viene, es cuantas filas representa cada elemento de `x`: lo pasa
# quien ya agrupo la columna por valor, como la cuenta de faltantes disfrazados
# de `perfilar_dbi()`, y de la salida usa solo `convencion`. Para ella lo unico
# que se mide en filas es el umbral de valores que empiezan como numero; lo
# demas sale de que formas aparecen, no de cuantas veces. Los conteos que la
# acompanan siguen siendo por elemento.
.analizar_numeros_texto_directo <- function(x, umbral_compatibilidad = 0.8,
                                            pesos = NULL) {
  vacio <- list(
    n = 0L, proporcion = NA_real_, ambiguo = FALSE, seguro = FALSE,
    evidencia = "", unidad = "", moneda = "", convencion = "",
    unidades = stats::setNames(integer(), character()),
    monedas = stats::setNames(integer(), character()), n_presentes = 0L
  )
  if (!is.character(x) && !is.factor(x)) return(vacio)
  textos <- as.character(x)
  # Una celda de solo espacios no es un valor presente -el perfil la cuenta
  # como ausencia-. Contada, bajaba la proporcion de la columna: con mas de un
  # 20 % de celdas asi la convencion no se evaluaba y `1.500` se leia 1,5, y con
  # una sola la conversion regional quedaba bloqueada. Los espacios son los del
  # paquete, no los de ASCII: una planilla deja un espacio duro en la celda
  # vacia.
  presentes <- .presentes_para_convertir(textos)
  n_presentes <- sum(presentes)
  vacio$n_presentes <- n_presentes
  if (!n_presentes || !any(grepl("[0-9]", textos[presentes], perl = TRUE))) {
    return(vacio)
  }
  inicio_numerico <- .inicio_numero_texto(textos[presentes])
  # Misma distincion que en `.analizar_numeros_texto()`: `n = 0` afirma "no hay
  # ninguno", y es falso cuando SI los vio y decidio no contarlos. La regla vive
  # en dos funciones -esta es el camino directo- y las dos tienen que decir lo
  # mismo; que estuviera escrita dos veces es como se desincronizan.
  proporcion_inicio <- if (is.null(pesos)) {
    mean(inicio_numerico)
  } else {
    pesos_presentes <- as.numeric(pesos)[presentes]
    sum(pesos_presentes[inicio_numerico]) / sum(pesos_presentes)
  }
  if (proporcion_inicio < umbral_compatibilidad) {
    if (proporcion_inicio > 0) vacio$n <- NA_integer_
    return(vacio)
  }
  partes <- .componentes_numero_texto(textos)
  especiales <- presentes & partes$compatible & partes$especial
  if (!any(especiales)) return(vacio)
  partes <- .partes_que_se_leen(
    partes, presentes, .convencion_de_partes(partes, presentes, especiales)
  )
  especiales <- especiales & partes$compatible
  salida <- .interpretar_numeros_texto(partes, presentes, especiales, n_presentes)
  salida$cache_trazas_numero <- .cache_trazas_numero(textos, partes)
  salida
}

.analizar_numeros_texto <- function(x, umbral_compatibilidad = 0.8,
                                    vocabulario = NULL, n_distintos = NULL,
                                    directo = FALSE) {
  if (isTRUE(directo)) {
    return(.analizar_numeros_texto_directo(x, umbral_compatibilidad))
  }
  vacio <- list(
    n = 0L, proporcion = NA_real_, ambiguo = FALSE, seguro = FALSE,
    evidencia = "", unidad = "", moneda = "", convencion = "",
    unidades = stats::setNames(integer(), character()),
    monedas = stats::setNames(integer(), character()), n_presentes = 0L
  )
  if (!is.character(x) && !is.factor(x)) return(vacio)
  textos <- as.character(x)
  # Una celda de solo espacios no es un valor presente -el perfil la cuenta
  # como ausencia-. Contada, bajaba la proporcion de la columna: con mas de un
  # 20 % de celdas asi la convencion no se evaluaba y `1.500` se leia 1,5, y con
  # una sola la conversion regional quedaba bloqueada. Los espacios son los del
  # paquete, no los de ASCII: una planilla deja un espacio duro en la celda
  # vacia.
  presentes <- .presentes_para_convertir(textos)
  n_presentes <- sum(presentes)
  vacio$n_presentes <- n_presentes
  if (is.null(vocabulario) && !is.null(n_distintos) &&
      length(textos) > 1L && is.finite(n_distintos) &&
      n_distintos / length(textos) > .umbral_vocabulario_barato) {
    vocabulario_numeros <- list(
      valores = textos, indices = seq_len(length(textos)), usar = FALSE
    )
  } else {
    vocabulario_numeros <- .vocabulario_texto(
      textos, .umbral_vocabulario_barato, valores = vocabulario
    )
  }
  if (isTRUE(vocabulario_numeros$usar)) {
    valores_vocabulario <- vocabulario_numeros$valores
    indices_vocabulario <- vocabulario_numeros$indices
    tiene_digitos_vocabulario <- !is.na(valores_vocabulario) &
      grepl("[0-9]", valores_vocabulario, perl = TRUE)
    tiene_digitos <- tiene_digitos_vocabulario[indices_vocabulario]
  } else {
    valores_vocabulario <- textos
    indices_vocabulario <- seq_len(length(textos))
    tiene_digitos <- !is.na(textos) &
      grepl("[0-9]", textos, perl = TRUE)
  }
  if (!n_presentes || !any(tiene_digitos[presentes])) {
    return(vacio)
  }
  if (isTRUE(vocabulario_numeros$usar)) {
    inicio_vocabulario <- .inicio_numero_texto(valores_vocabulario)
    inicio_numerico <- inicio_vocabulario[indices_vocabulario]
    partes <- .componentes_numero_texto_optimizado(
      textos, valores = valores_vocabulario
    )
  } else {
    inicio_numerico <- rep(FALSE, length(textos))
    inicio_numerico[presentes] <- .inicio_numero_texto(textos[presentes])
    partes <- .componentes_numero_texto(textos)
  }
  proporcion_inicio <- mean(inicio_numerico[presentes])
  if (proporcion_inicio < umbral_compatibilidad) {
    # `n = 0` afirma "no hay ninguno", y eso es falso cuando SI los vio y decidio
    # no contarlos: una columna con tres de cuatro valores numericos-como-texto
    # publicaba `n_numeros_texto = 0` al lado de `proporcion_numeros_texto = NA`.
    # Los dos campos decian cosas distintas del mismo hecho -uno "cero", el otro
    # "no lo se"- y el paquete tiene la convencion contraria: lo que no se midio
    # va `NA`, nunca `0`, porque el cero afirma.
    #
    # Se distingue por eso: si no vio NINGUNO, cero es un hecho y se publica; si
    # vio algunos y no llego al umbral, no los midio como tales y va `NA`.
    if (proporcion_inicio > 0) {
      vacio$n <- NA_integer_
    }
    return(vacio)
  }
  especiales <- presentes & partes$compatible & partes$especial
  if (!any(especiales)) {
    return(vacio)
  }
  partes <- .partes_que_se_leen(
    partes, presentes, .convencion_de_partes(partes, presentes, especiales)
  )
  especiales <- especiales & partes$compatible
  salida <- .interpretar_numeros_texto(partes, presentes, especiales, n_presentes)
  salida$cache_trazas_numero <- .cache_trazas_numero(textos, partes)
  salida
}

.codigos_espacios_invisibles <- c(
  0x00A0, 0x1680, 0x2000:0x200A, 0x2028, 0x2029, 0x202F,
  0x205F, 0x3000
)

# Los invisibles de transporte: no se ven, no aportan contenido y rompen las
# comparaciones. Ademas de las marcas de direccion, el guion blando, el BOM y
# los espacios de ancho cero, entran los operadores invisibles de la matematica
# (U+2061 a U+2064), los seis controles de formato que Unicode declara en desuso
# (U+206A a U+206F), los cuatro rellenos del hangul (U+115F, U+1160, U+3164 y
# U+FFA0: letras que no dibujan nada, y que en texto actual solo aparecen para
# simular un valor) y la etiqueta de idioma U+E0001, tambien en desuso. Fuera
# de esta lista ningun contador los veia y ninguna accion los tocaba: una clave
# con un U+2063 adentro no cruzaba con la misma sin el, y el perfil no decia nada.
.codigos_invisibles_eliminables <- c(
  0x00AD, 0x061C, 0x115F, 0x1160, 0x180E, 0x200B, 0x200E, 0x200F,
  0x202A:0x202E, 0x2060:0x2064, 0x2066:0x206F, 0x3164, 0xFEFF, 0xFFA0,
  0xE0001
)

.codigos_invisibles_significativos <- c(0x200C, 0x200D)

# Las etiquetas U+E0020 a U+E007F arman las banderas de Inglaterra, Escocia o
# Gales detras de U+1F3F4: quitarlas deja la bandera negra sola. Fuera de esa
# secuencia no dibujan nada y rompen las comparaciones, y ningun contador las
# veia. Son un conjunto aparte: se detectan -cuentan en los controles
# invisibles- y no se quitan, porque ninguna accion distingue la bandera de la
# basura; el hallazgo lo dice. No van con ZWJ y ZWNJ porque no cuentan como
# uniones: `n_invisibles_significativos` sigue diciendo cuantas uniones hay.
.codigos_etiquetas_unicode <- 0xE0020:0xE007F
.codigos_c0_no_separadores <- c(0:8, 14L:31L)
.codigos_c1 <- 127L:159L
.codigos_salto_linea_set <- 9L:13L
.codigos_control_eliminable_set <- c(
  .codigos_c0_no_separadores, .codigos_c1,
  .codigos_invisibles_eliminables
)

# Los que, sin otro caracter al lado, no dibujan nada: una celda hecha solo de
# ellos no tiene texto. Son los de todas las listas de arriba y los que solo
# modifican al vecino -los selectores de variacion, la tecla envolvente U+20E3 y el
# unidor de grafemas U+034F- o dibujan un blanco, el braille U+2800. Estos no van
# en las otras listas: en un emoji o en un texto braille aportan, y ninguna accion
# los quita.
.codigos_sin_texto <- c(
  32L, .codigos_salto_linea_set, .codigos_espacios_invisibles,
  .codigos_control_eliminable_set, .codigos_invisibles_significativos,
  .codigos_etiquetas_unicode,
  0x034F, 0x17B4:0x17B5, 0x180B:0x180F, 0x20E3, 0x2800, 0xFE00:0xFE0F,
  0xFFF9:0xFFFB, 0x1D173:0x1D17A, 0xE0100:0xE01EF
)

# Un caracter que no es de esos. `(*UTF)`: un vector todo ASCII no pone al motor
# de expresiones en UTF-8, y los codigos de arriba no entran en un byte.
.patron_con_texto <- local({
  codigos <- sort(unique(as.integer(.codigos_sin_texto)), method = "radix")
  tramo <- cumsum(c(TRUE, diff(codigos) != 1L))
  desde <- tapply(codigos, tramo, min)
  hasta <- tapply(codigos, tramo, max)
  paste0("(*UTF)[^", paste(sprintf("\\x{%X}-\\x{%X}", desde, hasta), collapse = ""), "]")
})
.codigos_control_invisible_set <- c(
  .codigos_c0_no_separadores, .codigos_c1,
  .codigos_espacios_invisibles, .codigos_invisibles_eliminables,
  .codigos_invisibles_significativos, .codigos_etiquetas_unicode
)

.codigos_control_eliminable <- function(codigos) {
  # Los separadores C0 (tabulacion, LF, VT, FF y CR) tienen un diagnostico y
  # una estrategia propios. Los restantes C0/C1 son controles de transporte.
  codigos %in% .codigos_control_eliminable_set
}

.codigos_control_invisible <- function(codigos) {
  # La deteccion informa todos los invisibles, incluidos los espacios Unicode
  # y ZWJ/ZWNJ; la remediacion separa los grupos por neutralidad semantica.
  codigos %in% .codigos_control_invisible_set
}

# Una expresion que casa los BYTES UTF-8 de cualquiera de esos puntos de codigo,
# armada de los mismos conjuntos para que no haya una segunda lista que
# mantener. Se aplica con `useBytes = TRUE`, que lee los bytes como los lee
# `utf8ToInt()`: sin traducir y sin mirar la marca. En UTF-8 valido una
# secuencia solo puede empezar en el borde de un caracter -los bytes de
# continuacion no son nunca iniciales-, asi que casar los bytes es lo mismo que
# encontrar el punto de codigo. El cero no entra: no hay cadenas con NUL.
.patron_bytes_codigos <- function(codigos) {
  codigos <- unique(as.integer(codigos[codigos > 0L]))
  secuencias <- vapply(codigos, function(codigo) {
    paste0("\\x", as.character(charToRaw(intToUtf8(codigo))), collapse = "")
  }, character(1L))
  paste0("(?:", paste0(secuencias, collapse = "|"), ")")
}

# Lo que miran las cinco preguntas de `.predicados_invisibles()`: los controles
# e invisibles y los separadores de linea.
.patron_bytes_predicados_invisibles <- .patron_bytes_codigos(c(
  .codigos_control_invisible_set, .codigos_salto_linea_set
))

# Cada grupo por separado, para saber que puede haber en los textos que el tope
# de largo saca (`.mirar_textos_largos()`).
.patron_bytes_control_invisible <- .patron_bytes_codigos(
  .codigos_control_invisible_set
)
.patron_bytes_salto_linea <- .patron_bytes_codigos(.codigos_salto_linea_set)

# Y las etiquetas solas, para que el hallazgo sepa si las hay.
.patron_bytes_etiquetas_unicode <- .patron_bytes_codigos(
  .codigos_etiquetas_unicode
)

# El espacio duro o el fino entre el simbolo de moneda -o el codigo- y el numero
# (`$ 35`, `USD 35`) es la escritura del importe, no un invisible perdido: la
# forma de numero con moneda lo admite a proposito. Acusarlo como control
# invisible daba un `error` sobre una columna de importes correcta. Solo se
# perdona UN espacio invisible: la celda entera es un numero con su moneda, ese
# espacio no esta en el borde ni pegado a otro espacio, y la celda no trae
# ningun otro invisible. Dos espacios duros, o un duro junto a uno comun, son
# basura que el perfil sigue acusando, y un duro dentro de texto libre tambien.
# Quien normaliza espacios (`.normalizar_espacios_invisibles()`) usa esta misma
# pregunta para no tocar lo que el perfil no cuenta.
.celdas_importe_con_espacio_duro <- function(textos) {
  salida <- rep(FALSE, length(textos))
  # Solo las celdas con un caracter no ASCII y algun digito pueden ser un
  # importe con espacio duro: lo demas se descarta con dos preguntas baratas, sin
  # leer la forma de numero.
  candidatas <- which(
    !is.na(textos) & grepl("[^\x01-\x7f]", textos, useBytes = TRUE) &
      grepl("[0-9]", textos, useBytes = TRUE)
  )
  if (!length(candidatas)) return(salida)
  forma <- .compatibles_numero_texto(textos[candidatas])
  # Un codigo de moneda con ceros a la izquierda (`PEN<NBSP>000001`) puede ser un
  # codigo de documento, y su espacio duro es parte de el: se sigue acusando.
  es_numero <- which(
    forma$compatible & forma$texto == textos[candidatas] &
      !.celdas_con_moneda_y_ceros(textos[candidatas])
  )
  blancos <- c(9:13, 32L, .codigos_espacios_invisibles)
  for (k in es_numero) {
    codigos <- .codigos_decodificables(textos[[candidatas[[k]]]])
    if (is.null(codigos)) next
    p <- which(codigos %in% .codigos_espacios_invisibles)
    if (length(p) != 1L || p == 1L || p == length(codigos)) next
    if (codigos[[p - 1L]] %in% blancos || codigos[[p + 1L]] %in% blancos) next
    if (any(.codigos_control_invisible(codigos[-p]))) next
    salida[[candidatas[[k]]]] <- TRUE
  }
  salida
}

.predicados_invisibles <- function(textos, codificacion = NULL) {
  n <- length(textos)
  salida <- list(
    control = rep(FALSE, n), eliminable = rep(FALSE, n),
    espacio = rep(FALSE, n), significativo = rep(FALSE, n),
    separador = rep(FALSE, n)
  )
  ambiguo <- rep(FALSE, n)
  attr(salida, "ambiguo") <- ambiguo
  if (!n) return(salida)
  # Las cinco preguntas miran solo controles, invisibles y separadores de linea:
  # una celda que no trae ninguno contesta que no a todas, y no hace falta
  # decodificarla. Antes eso se decidia para la columna entera -si era ASCII
  # imprimible-, y bastaba un caracter acentuado o un simbolo de moneda para que
  # cada celda pasara por el bucle de abajo: decodificar, preguntar por mojibake
  # con dos `grepl()` de un solo valor y comparar contra seis conjuntos.
  # Medido: el 8 % de perfilar una tabla de importes con euros, y 286.363 de
  # sus 287.286 llamadas a `grepl(perl = TRUE)` de un valor. Ahora se decide por
  # celda, con la misma lectura de bytes que hace `utf8ToInt()`; una celda que
  # no es UTF-8 valido decodifica a `NA` y tambien contestaba que no.
  con_codigos <- which(grepl(
    .patron_bytes_predicados_invisibles, textos, useBytes = TRUE, perl = TRUE
  ))
  if (!length(con_codigos)) return(salida)
  consumidos_por_celda <- .ftfy_posiciones_consumidas_vector(
    textos, codificacion = codificacion
  )
  for (i in con_codigos) {
    texto <- textos[[i]]
    if (is.na(texto)) next
    # .texto_analizable() sanea los bytes UTF-8 inválidos antes de llegar
    # aquí; por eso esta única pasada no necesita un tryCatch por predicado.
    codigos <- utf8ToInt(texto)
    consumidos <- consumidos_por_celda[[i]]
    if (is.null(consumidos) || length(consumidos) != length(codigos)) {
      consumidos <- rep(FALSE, length(codigos))
    }
    no_ascii <- codigos > 0x7fL
    solo_c1 <- any(codigos %in% 0x80L:0x9fL) &&
      all(codigos[no_ascii] %in% 0x80L:0x9fL) &&
      identical(.ftfy_reparar_uno(texto)$estado, "no_se_pudo")
    salida$control[[i]] <- any(
      .codigos_control_invisible(codigos) & (!consumidos | solo_c1)
    )
    proteccion <- list(
      candidatos = .ftfy_mascara_proteccion(texto),
      mascaras = list(consumidos),
      posiciones_ambiguas = list(.ftfy_posiciones_ambiguas(texto))
    )
    ambiguo[[i]] <- any(proteccion$posiciones_ambiguas[[1L]])
    candidato_inicial <- proteccion$candidatos
    texto_desde_codigos <- function(valores) {
      paste0(intToUtf8(valores, multiple = TRUE), collapse = "")
    }
    decidir_accion <- function(afectados, transformar, valores_nuevos) {
      if (!any(afectados)) return(FALSE)
      candidato_nuevo <- .ftfy_mascara_candidatos(
        texto_desde_codigos(valores_nuevos)
      )
      if (!isTRUE(candidato_inicial) && !isTRUE(candidato_nuevo)) {
        return(TRUE)
      }
      transformar(texto, proteccion)$n > 0L
    }
    eliminable <- .codigos_control_eliminable(codigos) & !consumidos
    if (any(eliminable)) {
      salida$eliminable[[i]] <- decidir_accion(
        eliminable, .quitar_controles_invisibles,
        codigos[!.codigos_control_eliminable(codigos) | consumidos]
      )
    }
    espacios <- codigos %in% .codigos_espacios_invisibles & !consumidos
    if (any(espacios)) {
      nuevos_espacios <- codigos
      nuevos_espacios[espacios] <- 32L
      salida$espacio[[i]] <- decidir_accion(
        espacios, .normalizar_espacios_invisibles, nuevos_espacios
      )
    }
    salida$significativo[[i]] <- any(
      codigos %in% .codigos_invisibles_significativos & !consumidos
    )
    separador <- codigos %in% .codigos_salto_linea_set & !consumidos
    if (any(separador)) {
      nuevos_separadores <- codigos
      nuevos_separadores[separador] <- 32L
      salida$separador[[i]] <- decidir_accion(
        separador, .reemplazar_separadores, nuevos_separadores
      )
    }
  }
  # El espacio duro de un importe (`$ 35`, `USD 35`) no es un invisible perdido:
  # ver `.celdas_importe_con_espacio_duro()`.
  candidatas <- which(
    salida$espacio & !salida$eliminable & !salida$significativo &
      !salida$separador & !ambiguo
  )
  if (length(candidatas)) {
    importe <- candidatas[.celdas_importe_con_espacio_duro(textos[candidatas])]
    salida$espacio[importe] <- FALSE
    salida$control[importe] <- FALSE
  }
  attr(salida, "ambiguo") <- ambiguo
  salida
}

# El paquete cubre las entidades HTML habituales en datos en espanol y todas
# las referencias numericas Unicode. No se interpreta cualquier texto entre
# '&' y ';': el nombre debe pertenecer a este mapa.
.entidades_html_comunes <- c(
  quot = "\"", amp = "&", apos = "'", lt = "<", gt = ">", nbsp = "\u00a0",
  iexcl = "\u00a1", cent = "\u00a2", pound = "\u00a3", curren = "\u00a4",
  yen = "\u00a5", sect = "\u00a7", copy = "\u00a9", reg = "\u00ae",
  deg = "\u00b0", plusmn = "\u00b1", para = "\u00b6", middot = "\u00b7",
  laquo = "\u00ab", raquo = "\u00bb", iquest = "\u00bf", euro = "\u20ac",
  Aacute = "\u00c1", Acirc = "\u00c2", Atilde = "\u00c3", Auml = "\u00c4",
  Agrave = "\u00c0", Aring = "\u00c5", Ccedil = "\u00c7",
  Eacute = "\u00c9", Ecirc = "\u00ca", Euml = "\u00cb", Egrave = "\u00c8",
  Iacute = "\u00cd", Icirc = "\u00ce", Iuml = "\u00cf", Igrave = "\u00cc",
  Ntilde = "\u00d1", Oacute = "\u00d3", Ocirc = "\u00d4", Otilde = "\u00d5",
  Ouml = "\u00d6", Ograve = "\u00d2", Uacute = "\u00da", Ucirc = "\u00db",
  Uuml = "\u00dc", Ugrave = "\u00d9", Yacute = "\u00dd",
  aacute = "\u00e1", acirc = "\u00e2", atilde = "\u00e3", auml = "\u00e4",
  agrave = "\u00e0", aring = "\u00e5", ccedil = "\u00e7",
  eacute = "\u00e9", ecirc = "\u00ea", euml = "\u00eb", egrave = "\u00e8",
  iacute = "\u00ed", icirc = "\u00ee", iuml = "\u00ef", igrave = "\u00ec",
  ntilde = "\u00f1", oacute = "\u00f3", ocirc = "\u00f4", otilde = "\u00f5",
  ouml = "\u00f6", ograve = "\u00f2", uacute = "\u00fa", ucirc = "\u00fb",
  uuml = "\u00fc", ugrave = "\u00f9", yacute = "\u00fd", yuml = "\u00ff"
)

# La misma gramatica la usan dos funciones que tienen que coincidir: esta la usa
# para **detectar** entidades y `.decodificar_entidades_html()` para
# **repararlas**. Escritas por separado, si una cambiaba se detectaba lo que no
# se reparaba, o al reves, y ninguna de las dos avisaba. Es el mismo
# acoplamiento que tenian las tres copias de la generalizacion de patrones.
.PATRON_ENTIDAD_HTML <-
  "&(?:#(?:[xX][0-9A-Fa-f]{1,6}|[0-9]{1,7})|[A-Za-z][A-Za-z0-9]+);"

.entidades_html_en_texto <- function(textos) {
  patron <- .PATRON_ENTIDAD_HTML
  salida <- rep(FALSE, length(textos))
  # Toda entidad empieza con `&`, y ese byte es el mismo en UTF-8, en latin1 y
  # en lo declarado `bytes`, y no aparece dentro de ningun caracter de varios
  # bytes: una celda sin el no puede traer una entidad. Preguntar celda por
  # celda -declarar su codificacion, buscar la gramatica- era el 14 % de
  # perfilar una tabla de importes sin un solo `&`.
  con_ampersand <- which(grepl("&", textos, fixed = TRUE, useBytes = TRUE))
  if (!length(con_ampersand)) return(salida)
  salida[con_ampersand] <- vapply(textos[con_ampersand], function(texto) {
    if (is.na(texto)) return(FALSE)
    texto <- .texto_para_operar(texto)
    if (!validUTF8(texto)) return(FALSE)
    posiciones <- gregexpr(patron, texto, perl = TRUE)[[1L]]
    if (identical(posiciones[[1L]], -1L)) return(FALSE)
    encontrados <- regmatches(texto, list(posiciones))[[1L]]
    any(vapply(encontrados, .entidad_html_valida, logical(1L)))
  }, logical(1L), USE.NAMES = FALSE)
  salida
}

.entidad_html_valida <- function(entidad) {
  cuerpo <- substring(entidad, 2L, nchar(entidad) - 1L)
  if (startsWith(cuerpo, "#x") || startsWith(cuerpo, "#X")) {
    punto <- suppressWarnings(strtoi(substring(cuerpo, 3L), base = 16L))
    return(is.finite(punto) && punto > 0L && punto <= 0x10FFFF &&
      !(punto >= 0xD800 && punto <= 0xDFFF))
  }
  if (startsWith(cuerpo, "#")) {
    punto <- suppressWarnings(as.numeric(substring(cuerpo, 2L)))
    return(is.finite(punto) && punto > 0 && punto <= 0x10FFFF &&
      !(punto >= 0xD800 && punto <= 0xDFFF))
  }
  cuerpo %in% names(.entidades_html_comunes)
}

.escapar_texto_visible <- function(texto) {
  if (is.na(texto)) return(NA_character_)
  # `Encoding(x) == "bytes"` es una declaracion de que el contenido NO debe
  # interpretarse como texto, y esto es publicacion. Sin este paso el mismo
  # valor salia de dos formas distintas EN EL MISMO OBJETO: la tabla del perfil
  # lo publicaba `ni\xc3\xb1o` -marca intacta- y la evidencia del hallazgo lo
  # publicaba `nino` con la enie armada, sin marca. Quien lee el informe no
  # podia saber que eran el mismo valor, que es exactamente lo que el hallazgo
  # le pide mirar antes de unificar.
  texto <- .texto_publicable(texto)
  # `latin1` NO es `bytes`: se convierte antes de mirar `validUTF8()`, porque
  # sus bytes no son UTF-8 validos. La conversion comun conserva tambien los
  # cinco puntos C1 que no tienen nombre en Windows-1252.
  texto <- .latin1_a_utf8(texto)
  # Y lo que aun no decodifica no se puede describir como caracteres. Antes se
  # intentaba igual: `utf8ToInt()` devuelve `NA` -no vacio, no error- y ese
  # `NA` llegaba al `if` de mas abajo y ABORTABA la corrida. Una columna
  # `latin1` de un CSV viejo con valores repetidos tumbaba `detectar_claves()`
  # entero. Se publica como lo imprime R, que es lo que ya hacen `moda` y la
  # tabla de patrones para el mismo caso.
  if (!validUTF8(texto)) {
    Encoding(texto) <- "bytes"
    texto <- .texto_publicable(texto)
  }
  codigos <- tryCatch(utf8ToInt(texto), error = function(e) integer())
  # Ultima red: si despues de todo lo anterior sigue sin decodificar, se
  # devuelve el texto tal como se lo publica en vez de entrar al bucle con un
  # `NA`. Devolver "" seria peor que abortar: afirmaria que el valor es la
  # cadena vacia.
  if (anyNA(codigos)) return(texto)
  if (!length(codigos)) return("")
  partes <- vapply(codigos, function(codigo) {
    if (codigo == 9L) return("\\t")
    if (codigo == 10L) return("\\n")
    if (codigo == 11L) return("\\v")
    if (codigo == 12L) return("\\f")
    if (codigo == 13L) return("\\r")
    if (.codigos_control_invisible(codigo)) {
      return(sprintf("<U+%04X>", codigo))
    }
    intToUtf8(codigo)
  }, character(1L), USE.NAMES = FALSE)
  paste0(partes, collapse = "")
}

.evidencia_texto_visible <- function(textos, mascara) {
  ejemplos <- utils::head(unique(textos[which(mascara)]), 6L)
  if (!length(ejemplos)) return("")
  # La tabla de patrones rinde los valores declarados `bytes` antes de
  # generalizarlos. La evidencia debe pasar por la misma vista; si se la
  # interpreta como UTF-8 aqui, las dos superficies publican cadenas distintas.
  ejemplos <- .texto_publicable(ejemplos)
  paste0(
    paste(vapply(ejemplos, .escapar_texto_visible, character(1L)), collapse = "; "),
    .nota_escapes(ejemplos)
  )
}

.stringi_disponible <- function() {
  requireNamespace("stringi", quietly = TRUE)
}

.bit64_disponible <- function() {
  requireNamespace("bit64", quietly = TRUE)
}

.texto_largo <- function(x, max_largo) {
  vacio <- list(
    mascara = NULL,
    n_valores = 0L,
    max_bytes = 0,
    max_caracteres = 0
  )
  if (!(is.character(x) || is.factor(x)) || !length(x) ||
      is.infinite(max_largo)) {
    return(vacio)
  }
  textos <- suppressWarnings(as.character(x))
  bytes <- suppressWarnings(nchar(textos, type = "bytes", allowNA = TRUE))
  # Los que el motor no mando pesan lo que dice su marca.
  marcas <- if (.puede_haber_marca(textos)) .extraer_textos_largos_dbi(textos)
  sin_leer <- marcas$es_largo
  if (!any(sin_leer)) sin_leer <- NULL
  bytes[sin_leer] <- marcas$bytes[sin_leer]
  observados_bytes <- bytes[!is.na(bytes)]
  maximo_bytes <- if (length(observados_bytes)) {
    max(observados_bytes)
  } else 0
  hay_largo <- is.finite(maximo_bytes) && maximo_bytes > max_largo
  if (!hay_largo && is.null(sin_leer)) return(vacio)
  caracteres <- .nchar_texto_seguro(textos)
  if (!is.null(caracteres)) caracteres[sin_leer] <- marcas$caracteres[sin_leer]
  mascara <- !is.na(textos) & bytes > max_largo
  mascara[sin_leer] <- TRUE
  vacio$sin_leer <- sin_leer
  if (!is.null(caracteres)) {
    mascara <- mascara | (!is.na(caracteres) & caracteres > max_largo)
  }
  vacio$mascara <- mascara
  vacio$n_valores <- as.integer(sum(mascara))
  observados_caracteres <- if (is.null(caracteres)) {
    observados_bytes
  } else caracteres[!is.na(caracteres)]
  vacio$max_bytes <- if (length(observados_bytes)) {
    max(observados_bytes)
  } else 0
  vacio$max_caracteres <- if (length(observados_caracteres)) {
    max(observados_caracteres)
  } else 0
  vacio
}

.marca_texto_largo <- function(x, mascara) {
  if (!(is.character(x) || is.factor(x))) return(x)
  if (!any(mascara)) return(x)
  salida <- if (is.factor(x)) as.character(x) else x
  salida[mascara] <- "texto_largo_no_evaluado"
  salida
}

.diagnosticar_texto <- function(x, vocabulario = NULL) {
  vacio <- list(
    n_espacios_borde = 0L,
    evidencia_espacios = "",
    n_variantes_mayusculas = 0L,
    evidencia_mayusculas = "",
    n_variantes_unicode = NA_integer_,
    evidencia_unicode = "",
    # Una columna vacía o compuesta sólo por NA no contiene texto no ASCII que
    # evaluar: la ausencia de `stringi` no limita ese caso.
    unicode_evaluado = TRUE,
    n_codificacion_rota = 0L,
    n_codificacion_reparable = 0L,
    n_codificacion_reparable_parcialmente = 0L,
    n_codificacion_irreparable = 0L,
    n_codificacion_no_se_pudo = 0L,
    estado_codificacion_reparacion = "no_parece_roto",
    evidencia_codificacion = "",
    n_codificacion_invalida = 0L,
    evidencia_codificacion_invalida = "",
    n_controles_invisibles = 0L,
    evidencia_controles_invisibles = "",
    n_invisibles_eliminables = 0L,
    evidencia_invisibles_eliminables = "",
    n_espacios_invisibles = 0L,
    evidencia_espacios_invisibles = "",
    n_invisibles_significativos = 0L,
    evidencia_invisibles_significativos = "",
    n_etiquetas_unicode = 0L,
    n_entidades_html = 0L,
    evidencia_entidades_html = "",
    n_separadores_en_campo = 0L,
    evidencia_separadores_en_campo = ""
  )
  if (!is.character(x) && !is.factor(x)) {
    return(vacio)
  }
  preparacion <- .texto_analizable(x)
  textos <- preparacion$valores
  # Los seis tipos de evidencia de mas abajo PUBLICAN valores, y publicar no es
  # analizar. Pasandoles `textos` -la forma interpretada- un mismo valor salia
  # de dos formas en el mismo perfil: la tabla de patrones publicaba
  # `ca\xc3\xb1\xc3\xb3n ` y el hallazgo `espacios_sobrantes` publicaba
  # `"canon "` con los acentos armados. Quien lee el hallazgo y va a verificar
  # contra la tabla no encuentra el valor que le mostraron. La regla es la
  # misma que usan las variantes del vocabulario: lo declarado `bytes` se
  # publica desde el original; para el resto, la forma analizada ES la
  # publicable, porque en `latin1` R convierte sin perder nada.
  publicables <- .vista_publicable(preparacion$valores_identidad, textos)
  vacio$n_codificacion_invalida <- length(preparacion$posiciones)
  if (length(preparacion$posiciones)) {
    mostradas <- utils::head(preparacion$posiciones, 8L)
    vacio$evidencia_codificacion_invalida <- paste0(
      length(preparacion$posiciones),
      if (length(preparacion$posiciones) == 1L) " valor; fila: " else " valores; filas: ",
      paste(mostradas, collapse = ", "),
      if (length(preparacion$posiciones) > length(mostradas)) ", ..." else ""
    )
  }
  validos <- !is.na(textos)
  if (!any(validos)) {
    if (length(preparacion$posiciones)) {
      campos_codificacion <- c(
        "n_codificacion_rota", "n_codificacion_reparable",
        "n_codificacion_reparable_parcialmente", "n_codificacion_irreparable",
        "n_codificacion_no_se_pudo"
      )
      vacio[campos_codificacion] <- lapply(
        campos_codificacion, function(.) NA_integer_
      )
      vacio$estado_codificacion_reparacion <- NA_character_
      # `n_codificacion_invalida` sigue contando los valores y el hallazgo de
      # error sigue explicando su exclusion; estas banderas declaran que las
      # pasadas que dependen de texto valido no llegaron a ejecutarse.
      vacio$unicode_evaluado <- FALSE
    }
    return(vacio)
  }

  unicos <- if (is.null(vocabulario)) {
    unique(textos[validos])
  } else {
    vocabulario
  }
  codificacion <- .analizar_codificacion_vocabulario(
    textos, valores = unicos, con_cache = TRUE
  )
  if (length(textos) > 1L &&
      length(unicos) / length(textos) <= .umbral_vocabulario_barato) {
    vocabulario_barato <- .vocabulario_texto(
      textos, .umbral_vocabulario_barato, valores = unicos
    )
    espacios_unicos <- .celdas_texto_protegidas(
      unicos, "recortar_espacios"
    )
    espacios <- validos &
      espacios_unicos[vocabulario_barato$indices]
  } else {
    espacios_unicos <- .celdas_texto_protegidas(
      unicos, "recortar_espacios"
    )
    espacios <- validos & espacios_unicos[match(textos, unicos)]
  }
  # `unique()` sobre una cadena marcada `bytes` ABORTA en el minimo declarado -R
  # 4.1- con "translating strings with bytes encoding is not allowed", y estos
  # ejemplos salen de la columna del usuario, que puede traer esa marca. Medido:
  # `perfilar()` se caia ahi sobre una columna `latin1` valida. Se deduplica por
  # la clave de bytes, que no traduce.
  ejemplos_espacios <- utils::head(
    .identificadores_unicos(publicables[espacios]), 6L
  )
  # Los valores ASCII sin espacios, controles ni ampersands no pueden contener
  # invisibles Unicode, codificacion rota ni entidades HTML. En ese caso basta
  # con resolver la unica señal ASCII restante -variantes de mayusculas- y se
  # evita una llamada a `utf8ToInt()` por valor.
  if (.es_ascii(unicos) && !any(grepl(
    "[[:space:]&\\x00-\\x1F\\x7F]", unicos,
    useBytes = TRUE, perl = TRUE
  ))) {
    vocabulario_predicados <- .vocabulario_texto(
      textos, .umbral_vocabulario_barato, valores = unicos
    )
    .predicados_invisibles(vocabulario_predicados$valores)
    minusculas <- .normalizacion_minusculas_vector(unicos)
    colision <- duplicated(minusculas) | duplicated(minusculas, fromLast = TRUE)
    variantes <- .publicables_por_forma(unicos[colision], textos, publicables)
    vacio$n_variantes_mayusculas <- length(variantes)
    vacio$evidencia_mayusculas <- paste(
      .citar_publicable(utils::head(variantes, 6L)), collapse = "; "
    )
    vacio$n_variantes_unicode <- 0L
    return(vacio)
  }
  minusculas <- .normalizacion_minusculas_vector(unicos)
  colision <- duplicated(minusculas) | duplicated(minusculas, fromLast = TRUE)
  variantes <- .publicables_por_forma(unicos[colision], textos, publicables)
  solo_ascii <- !any(grepl("[^\\x01-\\x7F]", unicos, perl = TRUE))
  if (solo_ascii) {
    evidencia_unicode <- ""
    n_variantes_unicode <- 0L
    unicode_evaluado <- TRUE
  } else if (.stringi_disponible()) {
    normalizados_unicode <- stringi::stri_trans_nfc(unicos)
    colision_unicode <- duplicated(normalizados_unicode) |
      duplicated(normalizados_unicode, fromLast = TRUE)
    variantes_unicode <- unicos[colision_unicode]
    evidencia_unicode <- paste(
      stringi::stri_escape_unicode(utils::head(variantes_unicode, 6L)),
      collapse = "; "
    )
    n_variantes_unicode <- length(variantes_unicode)
    unicode_evaluado <- TRUE
  } else {
    evidencia_unicode <- "Se necesita el paquete opcional 'stringi'."
    n_variantes_unicode <- NA_integer_
    unicode_evaluado <- FALSE
  }
  vocabulario_predicados <- .vocabulario_texto(
    textos, .umbral_vocabulario_barato, valores = unicos
  )
  invisibles <- .predicados_invisibles(
    vocabulario_predicados$valores, codificacion = codificacion
  )
  mapear_resultado <- function(evaluados) {
    if (isTRUE(vocabulario_predicados$usar)) {
      evaluados[vocabulario_predicados$indices]
    } else {
      evaluados
    }
  }
  controles <- mapear_resultado(invisibles$control)
  eliminables <- mapear_resultado(invisibles$eliminable)
  espacios_invisibles <- mapear_resultado(invisibles$espacio)
  significativos <- mapear_resultado(invisibles$significativo)
  ambiguos <- attr(invisibles, "ambiguo")
  if (!is.logical(ambiguos) || length(ambiguos) != length(
    vocabulario_predicados$valores
  )) {
    ambiguos <- rep(FALSE, length(vocabulario_predicados$valores))
  }
  # Las etiquetas cuentan entre los controles y no tienen accion; el hallazgo
  # las explica aparte. Se buscan solo en las celdas que ya traen un control.
  etiquetas_unicas <- invisibles$control
  con_control <- which(etiquetas_unicas)
  if (length(con_control)) {
    etiquetas_unicas[con_control] <- grepl(
      .patron_bytes_etiquetas_unicode,
      vocabulario_predicados$valores[con_control],
      useBytes = TRUE, perl = TRUE
    )
  }
  etiquetas <- mapear_resultado(etiquetas_unicas)
  saltos <- mapear_resultado(invisibles$separador)
  entidades_unicas <- .celdas_texto_protegidas(
    vocabulario_predicados$valores, "decodificar_entidades_html"
  )
  entidades <- mapear_resultado(entidades_unicas)
  invisibles_cache <- list(
    control = controles, eliminable = eliminables,
    espacio = espacios_invisibles, significativo = significativos,
    separador = saltos,
    ambiguo = mapear_resultado(ambiguos)
  )

  list(
    n_espacios_borde = sum(espacios),
    evidencia_espacios = paste0(
      paste(.citar_publicable(ejemplos_espacios), collapse = "; "),
      .nota_escapes(ejemplos_espacios)
    ),
    n_variantes_mayusculas = length(variantes),
    evidencia_mayusculas = paste(
      .citar_publicable(utils::head(variantes, 6L)), collapse = "; "
    ),
    n_variantes_unicode = n_variantes_unicode,
    evidencia_unicode = evidencia_unicode,
    unicode_evaluado = unicode_evaluado,
    n_codificacion_rota = codificacion$n,
    n_codificacion_reparable = codificacion$n_reparables,
    n_codificacion_reparable_parcialmente = codificacion$n_reparables_parcialmente,
    n_codificacion_irreparable = codificacion$n_irreparables,
    n_codificacion_no_se_pudo = codificacion$n_no_se_pudo,
    estado_codificacion_reparacion = codificacion$estado,
    evidencia_codificacion = codificacion$evidencia,
    n_codificacion_invalida = length(preparacion$posiciones),
    evidencia_codificacion_invalida = vacio$evidencia_codificacion_invalida,
    n_controles_invisibles = sum(controles, na.rm = TRUE),
    evidencia_controles_invisibles = .evidencia_texto_visible(publicables, controles),
    n_invisibles_eliminables = sum(eliminables, na.rm = TRUE),
    evidencia_invisibles_eliminables = .evidencia_texto_visible(publicables, eliminables),
    n_espacios_invisibles = sum(espacios_invisibles, na.rm = TRUE),
    evidencia_espacios_invisibles = .evidencia_texto_visible(publicables, espacios_invisibles),
    n_invisibles_significativos = sum(significativos, na.rm = TRUE),
    evidencia_invisibles_significativos = .evidencia_texto_visible(publicables, significativos),
    # No se publica en el perfil: decide como explica el hallazgo lo que
    # ninguna accion quita.
    n_etiquetas_unicode = sum(etiquetas, na.rm = TRUE),
    n_entidades_html = sum(entidades, na.rm = TRUE),
    evidencia_entidades_html = .evidencia_texto_visible(publicables, entidades),
    n_separadores_en_campo = sum(saltos, na.rm = TRUE),
    evidencia_separadores_en_campo = .evidencia_texto_visible(publicables, saltos),
    # `.indices_hallazgo_columna()` se ejecuta despues, durante la construccion
    # de hallazgos. Estas mascaras son el resultado de la misma pasada: volver a
    # descubrirlas alli repetia el filtro y la alineacion sobre la columna.
    cache_invisibles = invisibles_cache,
    cache_codificacion_afectados = codificacion$afectados
  )
}

# El mapa de distintos de una columna que no es texto, para el conteo de
# distintos y para la moda del perfil: los dos lo armaban por separado sobre el
# mismo vector, con los mismos argumentos, y armarlo es casi un tercio de
# perfilar mil filas por veinte columnas (un objeto por valor nuevo). Se arma
# solo donde los dos lo usarian: un vector atomico con algun valor, que no es
# texto ni `integer64` (la moda de `integer64` va por su propio camino). En
# cualquier otro caso cada uno sigue con lo suyo.
.mapa_identidad_columna <- function(x, claves = NULL) {
  if (!is.null(claves) || is.character(x) || is.factor(x) ||
      !is.atomic(x) || !is.null(dim(x)) || inherits(x, "integer64") ||
      !any(!is.na(x))) {
    return(NULL)
  }
  .mapa_distintos_bloques(x)
}

.n_distintos_columna <- function(x, claves = NULL, rapido = FALSE,
                                 sobre = NULL) {
  validos <- tryCatch(!is.na(x), error = function(e) NULL)
  if (is.null(validos) || length(validos) != length(x)) return(NA_integer_)
  if (!any(validos)) return(0L)
  if (is.character(x) || is.factor(x)) {
    if (is.null(claves)) claves <- .clave_bytes(x)
    if (any(validos & is.na(claves))) return(NA_integer_)
    return(as.integer(length(unique(claves[validos]))))
  }
  if (isTRUE(rapido) && (is.numeric(x) || inherits(x, "integer64"))) {
    return(as.integer(length(unique(x[validos]))))
  }
  # El acumulador de distintos conserva valores atomicos. Las columnas de
  # listas (incluidas `sfc` y `POSIXlt`) siguen necesitando la igualdad de la
  # pasada unica: intentar guardarlas como representantes del data.frame del
  # mapa puede expandirlas o hacerlas no construibles. La migracion solo toma
  # la via por bloques para las clases que esa representacion puede conservar.
  # `sobre` es el mapa de distintos de `x` si quien llama ya lo armo: ver
  # `.mapa_identidad_columna()`.
  if (is.null(sobre)) {
    sobre <- if (is.atomic(x) && is.null(dim(x))) {
      .mapa_distintos_bloques(x)
    } else {
      NULL
    }
  }
  if (!is.null(sobre) && identical(sobre$estado, "calculado")) {
    return(as.integer(nrow(sobre$resultado)))
  }
  presentes <- x[validos]
  # Los bytes de un BLOB se comparan como los de una lista cualquiera: el `unique()`
  # de la clase `blob` falla con `raw` en vctrs 0.6.5 sobre R 4.2, y la columna
  # quedaba sin distintos.
  if (is.list(presentes) && inherits(presentes, "blob")) presentes <- c(unclass(presentes))
  tryCatch(as.integer(length(unique(presentes))),
           error = function(e) NA_integer_)
}

# Recorta un resultado de faltantes disfrazados al universo aplicable. La
# mascara elemento a elemento es lo que permite hacerlo sin volver a detectar.
.restringir_disfrazados <- function(disfrazados, aplicable) {
  if (is.null(aplicable) || all(aplicable)) return(disfrazados)
  mascara <- disfrazados$mascara & aplicable
  n_aplicables <- sum(aplicable)
  disfrazados$mascara <- mascara
  disfrazados$n <- sum(mascara)
  disfrazados$proporcion <- if (n_aplicables) sum(mascara) / n_aplicables else NA_real_
  if (!is.null(disfrazados$mascara_textual)) {
    disfrazados$mascara_textual <- disfrazados$mascara_textual & aplicable
    disfrazados$n_textuales <- sum(disfrazados$mascara_textual)
  }
  if (!is.null(disfrazados$mascara_fecha)) {
    disfrazados$mascara_fecha <- disfrazados$mascara_fecha & aplicable
  }
  if (!is.null(disfrazados$mascara_numerica)) {
    disfrazados$mascara_numerica <- disfrazados$mascara_numerica & aplicable
    disfrazados$n_numericos <- sum(disfrazados$mascara_numerica)
  }
  disfrazados
}

# Los centinelas numericos que el detector CONTO, despues de recortar al
# universo aplicable: los de las celdas de `mascara_numerica`, que es la mascara
# de `n_faltantes_disfrazados_numericos`. Salen de la misma comparacion que el
# conteo y por eso no pueden discrepar de el. Es lo que el hallazgo publica en
# su traza y lo que el plan de limpieza convierte; la posicion por celda -un
# vector del largo de la columna- se descarta aca y no viaja con el resultado.
.con_sentinelas_contados <- function(disfrazados) {
  posicion <- disfrazados$posicion_sentinela
  sentinelas <- disfrazados$sentinelas
  disfrazados$posicion_sentinela <- NULL
  disfrazados$sentinelas <- NULL
  contados <- numeric()
  mascara <- disfrazados$mascara_numerica
  if (length(posicion) && length(mascara) == length(posicion)) {
    presentes <- unique(posicion[mascara])
    presentes <- presentes[!is.na(presentes)]
    if (length(presentes)) {
      contados <- as.numeric(sentinelas[.sort_por_bytes(presentes)])
    }
  }
  disfrazados$sentinelas_contados <- contados
  disfrazados
}

# Los marcadores textuales que el detector CONTO, despues de recortar al
# universo aplicable: los de las celdas de `mascara_textual`, que es la mascara
# de `n_faltantes_disfrazados_textuales`. Cada uno en la forma con que lo
# reconocio su regla: los del catalogo -o declarados- plegados, como los
# compara el catalogo, y las fechas centinela con el texto exacto recortado,
# porque esa regla distingue `0000-00-00T00:00:00Z` de su escritura en
# minusculas, que no es una fecha centinela. Es lo que el hallazgo publica en
# su traza y lo que convierte el plan de limpieza: el plan los volvia a buscar
# en los datos que recibia, sin el universo aplicable ni la compuerta de tipo,
# y convertia otra cosa que la que el perfil habia contado. La mascara de las
# fechas se descarta aca: es del largo de la columna.
.con_marcadores_contados <- function(disfrazados, x) {
  textual <- disfrazados$mascara_textual
  fecha <- disfrazados$mascara_fecha
  disfrazados$mascara_fecha <- NULL
  marcadores <- character()
  fechas <- character()
  if (length(textual) == length(x) && any(textual) &&
      (is.character(x) || is.factor(x))) {
    celdas <- which(textual)
    textos <- .texto_analizable(x[celdas])$valores
    de_fecha <- if (length(fecha) == length(textual)) {
      fecha[celdas]
    } else {
      rep(FALSE, length(celdas))
    }
    disfrazados$orden_marcadores_plan <- list(
      marcadores = unique(.minusculas_para_comparar(textos[!de_fecha])),
      fechas = unique(.recortar_borde_texto(textos[de_fecha]))
    )
    marcadores <- .sort_por_bytes(unique(.minusculas_para_comparar(
      textos[!de_fecha]
    )))
    fechas <- .sort_por_bytes(unique(.recortar_borde_texto(textos[de_fecha])))
  }
  disfrazados$marcadores_contados <- marcadores
  disfrazados$centinelas_fecha_contados <- fechas
  disfrazados
}

# Los faltantes disfrazados de una columna -sentinelas numericos y cadenas que
# dicen ausencia-, con la politica entera de `perfilar()`. Estaba escrita dentro
# de `.perfilar_columna()`, y `detectar_claves()` llamaba a la casi-clave SIN
# mascara: medido, 190 documentos distintos mas diez "SIN DATO"
# salian casi-clave con concentracion 1 y colision "SIN DATO (10)", mientras
# `perfilar()` sobre la misma tabla contaba diez faltantes disfrazados y ningun
# hallazgo de clave. Una regla escrita dos veces contestaba distinto sobre la
# misma columna; ahora hay una sola.
.faltantes_disfrazados_columna <- function(x_analisis, inferencia, formatos,
                                           secuencia_entera,
                                           sentinelas_numericos,
                                           sentinelas_declarados,
                                           cadenas_ausencia, aplicable,
                                           nombre = NULL,
                                           cuantitativos = NULL,
                                           regla = NULL,
                                           ausencia = NULL,
                                           declaradas_en_na = FALSE) {
  if (is.list(regla) && is.list(regla[["numeros"]])) {
    sentinelas_numericos <- regla[["numeros"]][["lista"]]
    sentinelas_declarados <- regla[["numeros"]][["declarados"]]
  }
  # La guarda de la numeracion mira la columna sin su ausencia declarada, como
  # la secuencia que publica la fila (`.resumen_secuencia_entera()`).
  if (!is.logical(ausencia) || length(ausencia) != length(x_analisis)) {
    ausencia <- .mascara_ausencia_declarada(x_analisis, regla, cuantitativos)
  }
  # `cuantitativos` es la lectura de la columna como numero, si quien llama ya
  # la hizo: ver `.perfilar_columna()`.
  valores_numericos <- .valores_numericos_secuencia(
    x_analisis, inferencia, formatos, cuantitativos = cuantitativos
  )
  # Una duracion (`difftime`) o una medida con unidad (`units`) es un numero con
  # una clase encima, y el detector ya la compara como numero. La guarda de la
  # numeracion, en cambio, solo conoce los tipos `entero`, `doble` e
  # `integer64`: para estas dos clases no habia ni valores ni secuencia, y
  # corria como si no hubiera numeracion que proteger. Medido: `1:1000`
  # guardado como `integer` publicaba cero faltantes disfrazados, y guardado
  # como `difftime` o como `units` publicaba uno, el 999 que la numeracion trae
  # una vez en su lugar. El mismo dato con dos respuestas, decididas por la
  # clase. Aca se mide la numeracion de esos numeros con las mismas dos
  # funciones; el resumen de secuencia que la fila publica no cambia.
  if (inherits(x_analisis, c("difftime", "units"))) {
    numeros <- suppressWarnings(as.numeric(x_analisis))
    como_numero <- list(tipo = "doble")
    secuencia_entera <- .resumen_secuencia_entera(
      numeros, como_numero, NULL,
      sentinelas_numericos = sentinelas_numericos, ausencia = ausencia
    )
    valores_numericos <- .valores_numericos_secuencia(
      numeros, como_numero, NULL
    )
  }
  estadisticos_guarda <- secuencia_entera$estadisticos_guarda
  if (is.null(estadisticos_guarda)) {
    if (length(valores_numericos) == length(ausencia) && any(ausencia)) {
      valores_numericos[ausencia] <- NA
    }
    estadisticos_guarda <- .estadisticos_guarda_numeracion(
      valores_numericos, !is.na(x_analisis) & !ausencia,
      sentinelas_numericos,
      calcular_forma = isTRUE(secuencia_entera$densa)
    )
  }
  guarda <- .decision_guarda_numeracion(
    estadisticos_guarda, secuencia_entera, sentinelas_numericos,
    sentinelas_declarados
  )
  # Sobre una numeracion limpia la guarda no corre entera: corre SOLO para los
  # candidatos que muestran una senal propia. Sobre cualquier otra columna corre
  # completa, como siempre. Una declaracion explicita la atraviesa igual.
  # `!length(sentinelas_declarados)` no sobra: **una declaracion explicita
  # atraviesa la guarda entera**, y filtrar por candidato tambien es la guarda.
  # Sin esa condicion, declarar `sentinelas_numericos = c(999)` sobre una
  # numeracion de 501 a 1000 no marcaba nada -999 esta dentro del rango y no
  # sobresale-, o sea que el paquete ignoraba lo que el usuario acababa de
  # decirle. Lo atrapo `test-grupos-guiado.R`.
  sentinelas_efectivos <- guarda$sentinelas_efectivos
  detectar_sentinelas <- guarda$detectar_sentinelas
  # La convencion decimal que la fila publica: un centinela escrito con ella
  # -`"-999,00"` en una columna `decimal_coma`- se lee como lo lee el resumen.
  convencion <- inferencia[["convencion_numero_texto"]]
  # Las marcas de ausencia con forma de fecha (`00-00-00`) solo se buscan en
  # una columna que el perfil ya lee como fecha: en un codigo de texto no son
  # una marca de nada.
  es_fecha <- as.character(inferencia$tipo) %in% c("fecha", "fecha-hora")
  # Dentro de `perfilar_por()`, la repeticion que convierte un codigo de ceros o
  # nueves en marca de ausencia se mide en la columna entera, no en la rebanada:
  # un centinela partido entre dos grupos sigue siendo una marca de la columna.
  centinelas_fecha <- NULL
  consultar_fecha <- .CONTEXTO_POR$centinelas_fecha_columna
  if (isTRUE(es_fecha) && is.function(consultar_fecha) &&
      length(nombre) == 1L && !is.na(nombre)) {
    centinelas_fecha <- consultar_fecha(nombre)
  }
  detectar <- function(efectivos, detectar_numericos) {
    .restringir_disfrazados(.detectar_faltantes_disfrazados(
      x_analisis, sentinelas_numericos = efectivos,
      cadenas_ausencia = cadenas_ausencia, convencion = convencion,
      # Una numeracion compacta no apaga por si sola la corazonada: un candidato
      # fuera de su rango o cuya frecuencia es la moda sobresaliente vuelve a
      # abrirla. Una declaracion explicita siempre atraviesa la guarda.
      detectar_sentinelas_numericos = detectar_numericos,
      fechas = es_fecha, centinelas_fecha = centinelas_fecha
    ), aplicable)
  }
  faltantes_disfrazados <- detectar(sentinelas_efectivos, detectar_sentinelas)
  # Dentro de `perfilar_por()` la guarda de la numeracion es la de la columna
  # entera, no la de la rebanada: ver `.disfrazados_con_la_columna_entera()`.
  # Fuera de esa llamada no cambia nada.
  faltantes_disfrazados <- .disfrazados_con_la_columna_entera(
    faltantes_disfrazados, nombre, guarda, sentinelas_declarados, detectar
  )
  # Los centinelas que la traza publica salen de la mascara ya decidida, la
  # misma que cuenta: tambien dentro de `perfilar_por()`.
  faltantes_disfrazados <- .con_sentinelas_contados(faltantes_disfrazados)
  faltantes_disfrazados$con_vecinos <- guarda$con_vecinos
  # Y los marcadores textuales, de la misma mascara.
  faltantes_disfrazados <- .con_marcadores_contados(
    faltantes_disfrazados, x_analisis
  )
  declarados <- .sentinelas_numericos_declarados(sentinelas_numericos)
  # Sin centinelas declarados no hay ninguna celda que coincida con uno: el
  # conteo es cero sin volver a leer la columna. La segunda deteccion repetia
  # entera la primera -declarar, plegar, leer cada numero- para contestar eso.
  # Lo mismo en la columna de la verdad, donde las celdas declaradas ya son
  # `NA` (`declaradas_en_na`, ver `.perfilar_columna_con_ausencia()`).
  if (!length(declarados) || isTRUE(declaradas_en_na)) {
    faltantes_disfrazados$n_numericos_declarados <- 0L
    return(faltantes_disfrazados)
  }
  faltantes_declarados <- .detectar_faltantes_disfrazados(
    x_analisis,
    sentinelas_numericos = declarados,
    detectar_sentinelas_numericos = TRUE, convencion = convencion
  )
  faltantes_declarados <- .restringir_disfrazados(
    faltantes_declarados, aplicable
  )
  # El total conserva la señal del paquete y la política completa, pero la
  # distinción entre declarado y adivinado queda disponible para la guarda de
  # severidad de `hallazgos.R`.
  faltantes_disfrazados$n_numericos_declarados <-
    as.integer(faltantes_declarados$n_numericos)
  faltantes_disfrazados
}

# Los faltantes disfrazados de la columna guardada sin las celdas que la
# verdad ya tiene en `NA`: lo que la deteccion sobre la columna de la verdad
# encontraria, sin volver a detectar. Las cuentas y las mascaras se recortan; la
# evidencia y los marcadores contados quedan los de la columna guardada, que son
# los que se publican.
.disfrazados_sin_celdas <- function(disfrazados, quitar, aplicable = NULL) {
  if (!is.list(disfrazados) || !is.logical(quitar) ||
      length(quitar) != length(disfrazados$mascara)) {
    return(disfrazados)
  }
  for (campo in c("mascara", "mascara_textual", "mascara_fecha",
                  "mascara_numerica", "mascara_grupo")) {
    m <- disfrazados[[campo]]
    if (is.logical(m) && length(m) == length(quitar)) {
      disfrazados[[campo]] <- m & !quitar
    }
  }
  disfrazados$n <- sum(disfrazados$mascara)
  if (!is.null(disfrazados$mascara_textual)) {
    disfrazados$n_textuales <- sum(disfrazados$mascara_textual)
  }
  if (!is.null(disfrazados$mascara_numerica)) {
    disfrazados$n_numericos <- sum(disfrazados$mascara_numerica)
  }
  disfrazados$n_numericos_declarados <- 0L
  universo <- if (is.logical(aplicable) && length(aplicable) == length(quitar)) {
    sum(aplicable)
  } else length(quitar)
  disfrazados$proporcion <- if (universo) disfrazados$n / universo else NA_real_
  disfrazados
}

# Una columna con ausencia declarada se perfila dos veces, y no en partes:
#
# - `x`, la columna con las celdas declaradas en `NA`, da TODO el perfil: las
#   magnitudes, la secuencia, la concentracion, los textos (caja, espacios,
#   invisibles, patrones, largos), los numeros escritos, los formatos de fecha,
#   y la fila que leen todos los hallazgos. Una familia que se agregue manana
#   respeta la declaracion sin saber que existe.
# - `original`, la columna tal como se guardo, da solo lo que tiene que ver la
#   celda declarada, y es una lista corta: las cuentas de ausencia
#   (`n_faltantes`, los faltantes disfrazados y sus proporciones, lo que el
#   resumen dejo afuera y su estado: la celda declarada se cuenta una vez, como
#   disfrazada, y queda en `n_valores_excluidos_resumen`) y las de presencia que
#   aprueba la tabla de efectos (`n_distintos`, la moda: la celda guardada es un
#   valor distinto y puede ser la moda). El tipo inferido no: sale de la verdad,
#   como el resto del perfil.
#
# La fila publicada (`fila_publicada`) es la de la verdad con esas cuentas; los
# hallazgos de faltantes la leen a ella y el resto de los hallazgos la fila de
# la verdad (`fila`). Antes cada familia aplicaba la declaracion por su cuenta, y
# las que no la conocian -los formatos de fecha, los numeros escritos, los datos
# personales, el largo de los codigos, la casi clave- seguian leyendo la celda:
# un `"01/01/1900"` declarado en una columna de fechas ISO publicaba
# `formatos_fecha_mixtos` como error.
# Las celdas declaradas que votan el tipo de la columna de la verdad: las de un
# centinela numerico (`-999`, `"0"`), con su texto. Una cadena declarada (`S/D`)
# no es un valor de ningun tipo y no vota. `NULL` si no hay ninguna.
.celdas_que_votan_el_tipo <- function(original, ausencia, cadenas_ausencia,
                                      aplicable = NULL) {
  if (!(is.character(original) || is.factor(original)) || !is.logical(ausencia) ||
      length(ausencia) != NROW(original) || !any(ausencia)) {
    return(NULL)
  }
  cadenas <- .mascara_ausencia_declarada_entrada(original, NULL, cadenas_ausencia)
  mascara <- ausencia & !cadenas
  if (is.logical(aplicable) && length(aplicable) == length(mascara)) {
    mascara <- mascara & aplicable
  }
  if (!any(mascara)) return(NULL)
  list(mascara = mascara,
       valores = .texto_analizable(original[mascara])$valores)
}

.perfilar_columna_con_ausencia <- function(
    x, original, ausencia, nombre, muestra, max_patrones,
    distinguir_mayusculas, expandir, umbral_patron_raro,
    sentinelas_numericos, aplicable = NULL, cadenas_ausencia = NULL,
    codigo = FALSE,
    max_largo_valor_vocabulario = .MAX_LARGO_VALOR_CASI_DUPLICADOS) {
  cuentas <- .perfilar_columna(
    original, nombre, muestra, max_patrones, distinguir_mayusculas, expandir,
    umbral_patron_raro, sentinelas_numericos, aplicable = aplicable,
    cadenas_ausencia = cadenas_ausencia, codigo = codigo,
    max_largo_valor_vocabulario = max_largo_valor_vocabulario,
    ausencia = ausencia, solo_cuentas = TRUE
  )
  verdad <- .perfilar_columna(
    x, nombre, muestra, max_patrones, distinguir_mayusculas, expandir,
    umbral_patron_raro, sentinelas_numericos, aplicable = aplicable,
    cadenas_ausencia = cadenas_ausencia, codigo = codigo,
    max_largo_valor_vocabulario = max_largo_valor_vocabulario,
    inferencia_dada = cuentas$inferencia,
    restituir_tipo = .celdas_que_votan_el_tipo(
      original, ausencia, cadenas_ausencia, aplicable
    ),
    disfrazados_dados = .disfrazados_sin_celdas(
      cuentas$faltantes_disfrazados, ausencia, aplicable
    )
  )
  fila <- verdad$fila
  publicada <- fila
  n_aplicables <- fila$n_aplicables
  n_faltantes <- cuentas$n_faltantes
  disfrazados <- cuentas$faltantes_disfrazados
  publicada$n_faltantes <- n_faltantes
  publicada$prop_faltantes <- if (n_aplicables) {
    n_faltantes / n_aplicables
  } else NA_real_
  publicada$n_faltantes_disfrazados <- disfrazados$n
  publicada$n_faltantes_disfrazados_textuales <- disfrazados$n_textuales
  publicada$n_faltantes_disfrazados_numericos <- disfrazados$n_numericos
  publicada$prop_faltantes_disfrazados <- if (n_aplicables) {
    disfrazados$n / n_aplicables
  } else NA_real_
  publicada$n_faltantes_totales <- n_faltantes + disfrazados$n
  publicada$prop_faltantes_totales <- if (n_aplicables) {
    (n_faltantes + disfrazados$n) / n_aplicables
  } else NA_real_
  n_validos <- n_aplicables - n_faltantes
  publicada$n_distintos <- cuentas$n_distintos
  publicada$tasa_distintos <- if (n_validos && !is.na(cuentas$n_distintos)) {
    cuentas$n_distintos / n_validos
  } else NA_real_
  publicada$moda <- cuentas$moda$valor
  publicada$frecuencia_moda <- cuentas$moda$frecuencia
  # Toda celda declarada presente en el universo del resumen quedo afuera de el:
  # las que se leian como valor y las que no (un `"nada"` declarado en una
  # columna de numeros escritos). Se suman a lo que la verdad ya excluyo. Sin
  # resumen cuantitativo (un texto, un factor) no hay nada de donde quedar
  # afuera: la cifra es la de la verdad, y tampoco hay fila de cobertura.
  excluidas <- fila$n_valores_excluidos_resumen
  con_resumen <- !as.character(fila$estado_resumen_cuantitativo) %in%
    .ESTADOS_SIN_RESUMEN_CUANTITATIVO
  if (length(excluidas) == 1L && !is.na(excluidas) && isTRUE(con_resumen) &&
      cuentas$n_declaradas_presentes > 0L) {
    publicada$n_valores_excluidos_resumen <- as.integer(
      excluidas + cuentas$n_declaradas_presentes
    )
    estado <- as.character(fila$estado_resumen_cuantitativo)
    estado <- if (identical(estado, "calculados")) {
      "calculados_sobre_valores"
    } else if (identical(estado, "sin_valores")) {
      "sin_valores_utilizables"
    } else estado
    if (!identical(estado, as.character(fila$estado_resumen_cuantitativo))) {
      publicada$estado_resumen_cuantitativo <- estado
      publicada$unidad <- if (estado %in% .ESTADOS_SIN_RESUMEN_CUANTITATIVO) {
        NA_character_
      } else .unidad_del_resumen(original)
    }
  }
  verdad$fila_publicada <- publicada
  verdad$faltantes_disfrazados <- disfrazados
  verdad$ausencia_declarada <- .mascara_compacta(ausencia)
  verdad
}

.perfilar_columna <- function(x, nombre, muestra, max_patrones,
                              distinguir_mayusculas, expandir,
                              umbral_patron_raro,
                              sentinelas_numericos,
                              aplicable = NULL,
                              cadenas_ausencia = NULL,
                              codigo = FALSE,
                              max_largo_valor_vocabulario =
                                .MAX_LARGO_VALOR_CASI_DUPLICADOS,
                              ausencia = NULL, original = NULL,
                              restituir_tipo = NULL,
                              inferencia_dada = NULL,
                              solo_cuentas = FALSE,
                              disfrazados_dados = NULL) {
  if (.es_columna_compuesta(x)) {
    return(.perfilar_columna_matriz(
      x, nombre, muestra, max_patrones, distinguir_mayusculas, expandir,
      umbral_patron_raro, sentinelas_numericos,
      max_largo_valor_vocabulario
    ))
  }
  # `x` llega con la ausencia declarada en `NA` y `original` es la columna tal
  # como se guardo: ver `.perfilar_columna_con_ausencia()`.
  if (!is.null(original) && is.logical(ausencia) &&
      length(ausencia) == NROW(x) && any(ausencia)) {
    return(.perfilar_columna_con_ausencia(
      x, original, ausencia, nombre, muestra, max_patrones,
      distinguir_mayusculas, expandir, umbral_patron_raro,
      sentinelas_numericos, aplicable = aplicable,
      cadenas_ausencia = cadenas_ausencia, codigo = codigo,
      max_largo_valor_vocabulario = max_largo_valor_vocabulario
    ))
  }
  # El universo aplicable se resuelve primero porque gobierna todos los conteos
  # de ausencia de abajo. Sin declaracion, toda la columna aplica y el resto se
  # reduce al comportamiento de siempre.
  sentinelas_declarados <- .sentinelas_numericos_declarados(
    sentinelas_numericos
  )
  aplicable <- if (is.null(aplicable)) {
    # `NROW()`, por la misma razon que `n`: una columna compuesta tiene tantas filas
    # como la tabla, no tantas como campos.
    rep(TRUE, NROW(x))
  } else {
    # `as.logical()` borraria el conteo de indeterminados que viaja como
    # atributo, y la fila volveria a confundir "no corresponde" con "no se sabe".
    # La mascara POR FILA viaja por el mismo motivo y se perdia en el mismo
    # lugar: se reponen las dos, o el arreglo de mas abajo no ve nada.
    indeterminados <- attr(aplicable, "n_indeterminados", exact = TRUE)
    por_fila <- attr(aplicable, "indeterminados_por_fila", exact = TRUE)
    convertida <- as.logical(aplicable)
    attr(convertida, "n_indeterminados") <- indeterminados
    if (!is.null(por_fila) && length(por_fila) == length(convertida)) {
      attr(convertida, "indeterminados_por_fila") <- por_fila
    }
    convertida
  }
  # La mascara entra solo para decidir en que se gasta el presupuesto geometrico:
  # primero en el universo.
  geometria <- .perfilar_geometria(
    x, aplicable = if (isTRUE(all(aplicable))) NULL else aplicable
  )
  # El analisis de geometria corre sobre la columna cruda -no puede ser de otro
  # modo: necesita la `sfc` entera para leer su CRS y sus tipos- asi que el universo
  # aplicable se aplica despues, sobre sus conteos y sus indices. Ver
  # `.restringir_geometria_al_universo()`.
  if (!all(aplicable)) {
    geometria <- .restringir_geometria_al_universo(geometria, aplicable)
  }
  preparacion_texto <- .texto_analizable(x)
  x_analisis <- preparacion_texto$valores
  # Esta vista conserva los valores para los conteos y las lecturas baratas.
  # El tope se calcula despues de aplicar el universo y solo modifica la vista
  # de las operaciones textuales costosas.
  x_analisis_diagnostico <- x_analisis
  # La columna tal cual, para lo que compara por igualdad en vez de leer texto.
  # Sobre una columna no analizable como texto, `valores` son ausentes
  # declarados: inferir el tipo ahi diria "desconocido" sobre una columna cuyo
  # tipo se conoce perfectamente.
  x_identidad <- preparacion_texto$valores_identidad
  if (is.null(x_identidad)) {
    # Un BLOB se infiere por su clase aunque no se pueda escribir como texto
    # -una lista de `raw` de varios bytes-: la clase `blob` ya lo declaraba.
    x_identidad <- if (.es_columna_blob(x)) x else x_analisis
  }
  # Un byte no es un texto escrito por una persona. `.texto_analizable()` da a
  # una columna `raw` su escritura hexadecimal -`0a`, `1f`-, que sirve para
  # compararla y publicarla, pero no es una convencion que el dato tenga: leida
  # como texto escrito, se median `numero_como_texto` y
  # `unidades_mixtas` sobre los doce bytes con una letra hexadecimal -"0a" era
  # un cero con la unidad "a"- y `patron_raro` sobre `9a` entre `99`. Las
  # etapas que interpretan la escritura reciben ausentes, como una lista de
  # objetos; lo que compara por igualdad -distintos, moda- sigue con los bytes.
  escrito <- !is.raw(x)
  if (!escrito) x_analisis <- rep(NA_character_, length(x))
  # Las filas fuera del universo salen del analisis, no solo de los conteos.
  # Dejarlas dentro hacia que `n_distintos` contara valores que no aplican
  # mientras `n_validos` ya solo contaba los aplicables, y `tasa_distintos`
  # podia pasar de 1, que es imposible. Se marcan como ausentes en vez de
  # recortarse para que los indices de fila sigan alineados con la tabla.
  if (!all(aplicable)) {
    x_analisis[!aplicable] <- NA
    if (inherits(x_identidad, "sfc")) {
      # Una geometria no admite `NA`: `sf` convierte la asignacion en una
      # geometria VACIA -`POINT EMPTY`, con `is.na()` en FALSE-, que cuenta como
      # un valor mas (`tasa_distintos = 1.5` sobre dos geometrias aplicables), y
      # sobre la primera fila aborta -"object(s) should be of class 'sfg'"-. Aca
      # `x_identidad` solo alimenta la inferencia, que sale de la clase, y
      # agregados que no miran posiciones; los conteos por fila de la geometria
      # ya se restringieron arriba. Se recorta a las filas aplicables.
      x_identidad <- x_identidad[aplicable]
    } else {
      x_identidad[!aplicable] <- NA
    }
  }
  texto_largo <- .texto_largo(
    x_analisis, max_largo_valor_vocabulario
  )
  # La vista completa conserva los valores largos para identidad, conteos,
  # inferencia y longitudes. Las operaciones textuales costosas reciben una
  # vista aparte con esas filas enmascaradas mas abajo.
  x_analisis_diagnostico <- x_analisis
  x_texto_diagnostico <- if (is.character(x) || is.factor(x)) {
    salida <- x
    if (!all(aplicable)) salida[!aplicable] <- NA_character_
    if (any(texto_largo$mascara)) {
      salida[texto_largo$mascara] <- NA_character_
    }
    salida
  } else {
    .marca_texto_largo(x_analisis, texto_largo$mascara)
  }
  n <- NROW(x)
  claves_identidad <- if (is.character(x_identidad) || is.factor(x_identidad)) {
    .clave_bytes(x_identidad)
  } else NULL
  sobre_identidad <- .mapa_identidad_columna(x_identidad, claves_identidad)
  n_distintos <- .n_distintos_columna(
    x_identidad, claves = claves_identidad, sobre = sobre_identidad
  )
  vocabulario_texto <- if (
    (is.character(x_analisis_diagnostico) ||
       is.factor(x_analisis_diagnostico)) &&
      n > 1L && is.finite(n_distintos) &&
      n_distintos / n <= .umbral_vocabulario_codificacion
  ) {
    unique(x_analisis_diagnostico[!is.na(x_analisis_diagnostico)])
  } else {
    NULL
  }
  vocabulario_texto_caro <- if (
    is.null(vocabulario_texto) || !any(texto_largo$mascara)
  ) {
    vocabulario_texto
  } else {
    unique(x_analisis_diagnostico[
      !is.na(x_analisis_diagnostico) & !texto_largo$mascara
    ])
  }
  vocabulario_numeros <- if (
    is.null(vocabulario_texto) &&
      (is.character(x_analisis_diagnostico) ||
         is.factor(x_analisis_diagnostico))
  ) x_analisis_diagnostico else vocabulario_texto
  numeros_texto <- .analizar_numeros_texto(
    x_analisis_diagnostico, vocabulario = vocabulario_numeros,
    n_distintos = n_distintos,
    directo = is.null(vocabulario_texto) &&
      (is.character(x_analisis_diagnostico) ||
         is.factor(x_analisis_diagnostico))
  )
  # La convencion decimal de la columna se decide antes de inferir el tipo: la
  # inferencia cuenta como numero lo que el lector comun lee con ella, que es
  # lo que despues lee el resumen. Aunque infiera sobre una muestra, la
  # convencion es la de la columna entera.
  # El perfilado conserva el resultado intermedio sólo durante esta llamada;
  # la función exportada `inferir_tipo()` nunca devuelve ese caché.
  # Tambien en la columna de la verdad: el tipo es el de los valores que quedan.
  # Con setenta `S/D` declarados y treinta importes, la columna guardada votaba
  # `texto` y la columna perdia el resumen, los atipicos y los negativos que
  # publica con esas celdas vacias. Un centinela numerico declarado si vota
  # (`restituir_tipo`): es un numero, y dice que la columna es de numeros. Si
  # quedan menos valores de los que la inferencia necesita para pesar evidencia
  # (`.alcanzan_para_el_tipo()`), decide la guardada (`inferencia_dada`): dos
  # numeros entre noventa y seis `S/D` de un campo libre no hacen una columna de
  # numeros.
  se_infiere <- !.es_columna_blob(x) &&
    .tipo_se_infiere_de_los_valores(x_analisis_diagnostico)
  x_tipo <- if (se_infiere) x_analisis_diagnostico else x_identidad
  restituido <- se_infiere && is.list(restituir_tipo) &&
    length(restituir_tipo$mascara) == NROW(x_tipo)
  convencion_tipo <- numeros_texto$convencion
  if (restituido) {
    x_tipo[restituir_tipo$mascara] <- restituir_tipo$valores
    # Con su convencion decimal: `1.152.921.504.606.846.976,0` la trae.
    convencion_tipo <- .analizar_numeros_texto(x_tipo)$convencion
  }
  inferencia <- .inferir_tipo_interno(
    x_tipo, muestra = muestra, conservar_cache = TRUE,
    convencion_numero_texto = convencion_tipo
  )
  # Una columna cuyo tipo no sale de los valores -un numero guardado como
  # numero- tiene el de su clase, y sus cuentas son las de la columna guardada:
  # ahi el centinela declarado es un valor de esa clase y vota, como en una de
  # texto. Con la de la verdad, `c(-9, 1.25, ..., NA)` con `-9` declarado
  # contaba cinco valores analizados donde la misma columna escrita como texto
  # contaba seis.
  if (!is.null(inferencia_dada) &&
      (!se_infiere || !.alcanzan_para_el_tipo(inferencia$n_analizados))) {
    inferencia <- inferencia_dada
    restituido <- TRUE
  }
  # Los formatos, los de esta columna, sin las celdas declaradas.
  formatos <- if (restituido && !is.null(inferencia$formatos_fecha)) {
    .detectar_formatos_fecha_interno(x_analisis_diagnostico, muestra = muestra)
  } else inferencia$formatos_fecha
  if (is.null(formatos)) {
    formatos <- detectar_formatos_fecha(
      x_analisis_diagnostico, muestra = muestra
    )
  }
  if (!is.null(inferencia$formatos_fecha)) inferencia$formatos_fecha <- formatos
  # El tipo y su estado deben salir de la misma tabla de formatos. En texto,
  # esta es la tabla que ya uso `.inferir_tipo_interno` para calcular
  # `compatibles`; para fechas nativas es la deteccion que acaba de completar
  # el mismo canal por columna.
  inferencia$estado_tipo_inferido <- .estado_tipo_inferido_desde_formatos(
    inferencia$tipo, formatos
  )
  meses_texto <- attr(formatos, "meses_texto", exact = TRUE)
  zona_horaria_origen <- .zona_horaria_origen(x)
  n_filas_fecha_civil_distinta_utc <- .fechas_civiles_distintas_utc(x)
  attr(formatos, "zona_horaria_origen") <- zona_horaria_origen
  attr(formatos, "n_filas_fecha_civil_distinta_utc") <-
    n_filas_fecha_civil_distinta_utc
  # The month parser is an internal hand-off between type inference and the
  # column summary. It must not remain attached to the public profile table.
  attr(formatos, "meses_texto") <- NULL
  # Tampoco la asignacion de formas a formatos, que es del mismo orden: un
  # intermedio de la deteccion. Hoy nadie la pide por este camino; si alguna
  # vez se reusa aca la deteccion para las filas de un hallazgo, la tabla que
  # se publica sigue sin llevarla.
  attr(formatos, "asignacion") <- NULL
  patrones <- if (!solo_cuentas &&
                   (is.character(x_analisis) || is.factor(x_analisis))) {
    # `proteger_datos_personales = FALSE` no es un descuido: `perfilar()` protege
    # el perfil ENTERO despues, y ahi respeta la declaracion del usuario. Si se
    # enmascarara tambien aca, `proteger_datos_personales = FALSE` dejaria de
    # obedecerse y el paquete ignoraria lo que el usuario acaba de pedirle. La
    # proteccion de `descubrir_patrones()` es para quien la llama suelta.
    # Se pasa la columna ORIGINAL rendida para publicar, no `x_analisis`.
    # `x_analisis` ya paso por `.texto_analizable()`, que marca UTF-8 lo
    # declarado `bytes` -a proposito, para que las operaciones de texto
    # trabajen-, asi que al llegar aca la declaracion ya no esta y el perfil
    # publicaba el caracter en `patron` y en `ejemplos` mientras `print()` del
    # mismo dato mostraba la forma escapada.
    #
    # `descubrir_patrones()` vuelve a analizar por dentro, asi que sobre todo lo
    # que no lleva esa marca el resultado es el mismo.
    # Solo cuando la columna ES texto. `x_analisis` puede ser character aunque
    # `x` no lo sea -una columna-lista que `.texto_analizable()` aplano-, y ahi
    # pasar el original hace que `descubrir_patrones()` lo rechace: "`x` debe
    # ser un vector atomico". Lo atrapo la suite.
    descubrir_patrones(
      x_texto_diagnostico,
      distinguir_mayusculas = distinguir_mayusculas,
      expandir = expandir,
      max_patrones = max_patrones,
      muestra = muestra,
      umbral_raro = umbral_patron_raro,
      proteger_datos_personales = FALSE
    )
  } else {
    estructura <- .data_frame_simple(
      patron = character(), n = integer(), proporcion = numeric(),
      ejemplos = character(), stringsAsFactors = FALSE
    )
    class(estructura) <- c("patrones", "data.frame")
    estructura
  }
  # `NROW()` y no `length()`. Para un vector son lo mismo; para una columna cuyo
  # valor es un `data.frame` -lo que devuelve un driver al leer un `STRUCT`- o una
  # matriz, `length()` cuenta sus CAMPOS y no sus filas: medido, una columna
  # `STRUCT(a, b)` sobre una tabla de tres filas publicaba `n = 2` mientras
  # `general$filas` decia 3, y por DBI el bloque de muestra discrepaba del resumen
  # SQL sin que nada declarara la diferencia. La columna tiene tres valores; lo que
  # no se puede es analizarlos como texto, y eso ya se declara aparte.
  #
  # Ademas alinea `n` con la mascara del universo, que llega con el largo de la
  # TABLA: con `aplicabilidad` declarada sobre una columna compuesta, `n` y
  # `sum(aplicable)` describian universos de distinto tamano.
  # El universo aplicable. Sin declaracion, toda la columna aplica y todo lo de
  # abajo se reduce al comportamiento de siempre. Con declaracion, las filas
  # donde la columna no corresponde salen del denominador: un ausente por
  # diseno no es un ausente por error, y contarlos juntos era informar como
  # defecto lo que es la forma del dato.
  n_aplicables <- sum(aplicable)
  n_indeterminados <- attr(aplicable, "n_indeterminados", exact = TRUE)
  if (is.null(n_indeterminados)) n_indeterminados <- 0L
  n_no_aplica <- n - n_aplicables - n_indeterminados
  n_faltantes <- sum(is.na(x) & aplicable)
  # Un valor presente donde la regla dice que no corresponde es un hallazgo por
  # derecho propio, no algo para descartar en silencio. Las filas donde el
  # predicado NO SE PUDO DECIDIR no entran: ahi la regla no dice que no
  # corresponda, dice que no sabe, y contarlas aca las publicaba como error
  # ajeno a lo que la propia fila declara una columna antes.
  indeterminado_por_fila <- attr(aplicable, "indeterminados_por_fila", exact = TRUE)
  if (is.null(indeterminado_por_fila) ||
      length(indeterminado_por_fila) != length(aplicable)) {
    indeterminado_por_fila <- rep(FALSE, length(aplicable))
  }
  n_presentes_fuera <- sum(!is.na(x) & !aplicable & !indeterminado_por_fila)
  n_presentes_indeterminadas <- sum(!is.na(x) & indeterminado_por_fila)
  # La identidad describe la representacion almacenada: los bytes invalidos
  # se pueden distinguir sin decodificarlos y no son faltantes. Los analisis
  # textuales tienen su propio alcance, declarado por
  # `n_codificacion_invalida` y el hallazgo correspondiente.
  n_validos <- n_aplicables - n_faltantes
  # La convencion decimal que la fila publica viaja con la inferencia a TODO lo
  # que lee la columna como numero -la secuencia entera, los faltantes
  # disfrazados, el resumen cuantitativo-, y por eso se calcula antes que ellos:
  # leian `1.500` como 1,5 al lado de `numero_texto_convencion = "decimal_coma"`.
  # Ver `.leer_numeros_texto()`.
  inferencia$convencion_numero_texto <- numeros_texto$convencion
  # La secuencia, los faltantes disfrazados y el resumen leian la columna como
  # numero cada uno por su cuenta, con la misma llamada: en los tipos numericos
  # los meses y el vocabulario de fechas que recibe el resumen no entran en la
  # lectura. Se lee una vez y viaja, como en `.contexto_decisiones_columna()`.
  # Con centinelas declarados el resumen los saca al leer, y lee aparte.
  regla <- .regla_ausencia(
    columna = nombre, clase = .clase_comparacion_ausencia(
      prototipo = x, inferencia = inferencia
    ), cadenas_ausencia = cadenas_ausencia,
    sentinelas_numericos = sentinelas_numericos,
    fecha_texto = as.character(inferencia$tipo) %in%
      c("fecha", "fecha-hora"),
    numero_texto = as.character(inferencia$tipo) %in% c("entero", "doble"),
    convencion = inferencia$convencion_numero_texto
  )
  cuantitativos_columna <- if (as.character(inferencia$tipo) %in%
                                 c("entero", "doble", "integer64")) {
    .valores_cuantitativos(
      x_analisis_diagnostico, inferencia, formatos, regla = regla
    )
  } else NULL
  # La ausencia declarada, una sola vez: la usa el resumen y viaja en el
  # resultado a toda familia que lea los valores. Ver
  # `.mascara_ausencia_declarada()`. Se mide sobre la columna entera y no solo
  # sobre el universo aplicable: las relaciones entre columnas leen todas las
  # filas, y una celda declarada no es un valor en ninguna. La mascara de
  # centinelas que ya armo la lectura como numero se reusa cuando cubre la
  # columna entera.
  ausencia_declarada <- if (is.logical(ausencia) &&
                            length(ausencia) == NROW(x)) {
    ausencia
  } else {
    .mascara_ausencia_declarada(
      x, regla, if (all(aplicable)) cuantitativos_columna
    )
  }
  valor_concentrado <- if (!solo_cuentas) {
    .estadisticos_valor_concentrado(x_identidad, ausencia_declarada)
  }
  secuencia_entera <- .resumen_secuencia_entera(
    x_analisis_diagnostico, inferencia, formatos,
    cuantitativos = cuantitativos_columna,
    sentinelas_numericos = sentinelas_numericos,
    ausencia = ausencia_declarada
  )
  # Los desvios de `patron_raro` se deciden cuando la fila ya esta armada, mas
  # abajo: la numeracion se lee de ella.
  # La mascara se calcula en UNA funcion, que tambien usa `detectar_claves()`.
  # En la columna de la verdad los faltantes disfrazados son los de la columna
  # guardada sin las celdas declaradas (`disfrazados_dados`): no se detectan otra
  # vez. Ver `.perfilar_columna_con_ausencia()`.
  faltantes_disfrazados <- if (!is.null(disfrazados_dados)) {
    disfrazados_dados
  } else {
    .faltantes_disfrazados_columna(
      x_analisis_diagnostico, inferencia, formatos, secuencia_entera,
      sentinelas_numericos,
      sentinelas_declarados, cadenas_ausencia, aplicable, nombre = nombre,
      cuantitativos = cuantitativos_columna, regla = regla,
      ausencia = ausencia_declarada,
      declaradas_en_na = !is.null(inferencia_dada)
    )
  }
  secuencia_entera$estadisticos_guarda <- NULL
  rol_propuesto <- .propuesta_escala(x, inferencia$tipo)$rol
  casi_clave <- if (!solo_cuentas) .resumen_casi_clave(
    x_analisis_diagnostico, rol = rol_propuesto, tipo_implicito = inferencia$tipo,
    # Dentro de `perfilar_por()`, la que el grupo decide solo: ver
    # `.disfrazados_con_la_columna_entera()`. Fuera, la misma mascara.
    disfrazados = faltantes_disfrazados$mascara_grupo %||%
      faltantes_disfrazados$mascara
  )
  vocabulario_fecha <- if (
    !solo_cuentas &&
    (is.character(x_analisis_diagnostico) ||
       is.factor(x_analisis_diagnostico)) &&
      inferencia$tipo %in% c("fecha", "fecha-hora")
  ) {
    # El borde del lector (`.parsear_fechas()`): con `trimws()` las formas
    # conservaban un espacio duro o de cifra y el resumen no leia fechas que la
    # inferencia ya contaba.
    textos_fecha <- .recortar_borde_texto(x_analisis_diagnostico)
    presentes_fecha <- !is.na(textos_fecha) & nzchar(textos_fecha)
    # El vocabulario entero: el resumen es una medida de la columna, y una fecha
    # con diez mil espacios delante es la misma fecha.
    valores_fecha <- if (is.null(vocabulario_texto)) NULL else {
      unicos <- .recortar_borde_texto(vocabulario_texto)
      unique(unicos[!is.na(unicos) & nzchar(unicos)])
    }
    .vocabulario_texto(
      textos_fecha[presentes_fecha], .umbral_vocabulario_barato,
      valores = valores_fecha
    )
  } else NULL
  moda <- .moda_columna(
    x_identidad, claves = claves_identidad, sobre = sobre_identidad
  )
  # Las cuentas de la columna guardada: ver `.perfilar_columna_con_ausencia()`.
  if (solo_cuentas) {
    return(list(
      inferencia = inferencia, regla_ausencia = regla,
      n_faltantes = n_faltantes, n_distintos = n_distintos, moda = moda,
      faltantes_disfrazados = faltantes_disfrazados,
      n_declaradas_presentes = as.integer(sum(
        ausencia_declarada & !is.na(x_analisis_diagnostico)
      ))
    ))
  }
  longitudes <- if (is.null(texto_largo$sin_leer)) {
    .resumen_longitud(x_analisis)
  } else .resumen_longitud_con_marcas(x_analisis)
  cuantitativo <- .resumen_cuantitativo(
    x_analisis_diagnostico, inferencia, formatos, meses_texto = meses_texto,
    sentinelas_numericos = sentinelas_numericos,
    vocabulario = vocabulario_fecha,
    valores_preparados = x_analisis_diagnostico,
    # En la columna de la verdad (`inferencia_dada`) las celdas declaradas ya
    # son `NA`: la lectura de la secuencia sirve tal cual y no se lee otra vez.
    cuantitativos = if (!length(sentinelas_declarados) ||
                        !is.null(inferencia_dada)) cuantitativos_columna,
    regla = regla, ausencia = ausencia_declarada
  )
  # Declarada en `columnas_codigo`: ver `.resumen_codigo_declarado()`.
  if (isTRUE(codigo)) cuantitativo <- .resumen_codigo_declarado(cuantitativo)
  # Los diagnosticos de texto miran solo el universo aplicable, como ya lo
  # hacen el analisis y la identidad de mas arriba. Recibian la columna CRUDA
  # mientras su `vocabulario` venia armado sobre `x_analisis`, ya enmascarado:
  # dos vistas distintas en la misma llamada. Con `aplicabilidad` declarada,
  # `espacios_sobrantes` contaba la columna entera y trazaba solo lo aplicable,
  # y el paquete disparaba su propia alarma -"cuenta 6 y traza 4"-. Se marca
  # como ausente en vez de recortar, por el mismo motivo que arriba: para que
  # los indices de fila sigan alineados con la tabla.
  x_texto <- if (escrito) x_texto_diagnostico else {
    rep(NA_character_, length(x))
  }
  if (!all(aplicable)) {
    # Una geometria no admite `NA` -ver arriba, `x_identidad`- y los
    # diagnosticos de texto la tratan igual que a una columna de ausentes
    # (medido: mismo resultado), asi que se le pasa eso.
    if (inherits(x_texto, "sfc")) {
      x_texto <- rep(NA_character_, length(x_texto))
    } else {
      x_texto[!aplicable] <- NA
    }
  }
  diagnostico_texto <- .diagnosticar_texto(
    x_texto, vocabulario = vocabulario_texto_caro
  )
  if (is.character(x_analisis_diagnostico) ||
      is.factor(x_analisis_diagnostico)) {
    espacios_completos <- !is.na(x_analisis_diagnostico) &
      .celdas_texto_protegidas(
        as.character(x_analisis_diagnostico), "recortar_espacios"
      )
    diagnostico_texto$n_espacios_borde <- as.integer(sum(espacios_completos))
    if (any(espacios_completos)) {
      publicables_completos <- .vista_publicable(
        preparacion_texto$valores_identidad, x_analisis_diagnostico
      )
      diagnostico_texto$evidencia_espacios <- paste(
        .citar_publicable(utils::head(
          .identificadores_unicos(publicables_completos[espacios_completos]),
          6L
        )), collapse = "; "
      )
    }
  }
  multivaluados <- if (is.character(x_analisis_diagnostico) ||
                       is.factor(x_analisis_diagnostico)) {
    .detectar_multivaluados(x_analisis_diagnostico)
  } else list()
  n_blancos <- if (is.character(x_analisis_diagnostico) ||
                   is.factor(x_analisis_diagnostico)) {
    sum(!is.na(x_analisis_diagnostico) &
          !nzchar(.recortar_borde_texto(as.character(x_analisis_diagnostico))))
  } else {
    0L
  }

  fila <- .data_frame_simple(
    columna = nombre,
    tipo_declarado = .tipo_declarado(x),
    tipo_inferido = inferencia$tipo,
    estado_tipo_inferido = inferencia$estado_tipo_inferido,
    proporcion_tipo_inferido = inferencia$proporcion,
    n_filas_analizadas_tipo = inferencia$n_analizados,
    muestreado_tipo_inferido = inferencia$muestreado,
    n = n,
    # El denominador de toda proporcion de ausencia es el universo aplicable,
    # no el total de filas. Sin declaracion son el mismo numero.
    n_aplicables = n_aplicables,
    n_no_aplica = n_no_aplica,
    n_aplicabilidad_indeterminada = n_indeterminados,
    n_presentes_en_aplicabilidad_indeterminada = n_presentes_indeterminadas,
    n_presentes_fuera_de_aplicabilidad = n_presentes_fuera,
    n_faltantes = n_faltantes,
    prop_faltantes = if (n_aplicables) n_faltantes / n_aplicables else NA_real_,
    n_faltantes_disfrazados = faltantes_disfrazados$n,
    n_faltantes_disfrazados_textuales = faltantes_disfrazados$n_textuales,
    n_faltantes_disfrazados_numericos = faltantes_disfrazados$n_numericos,
    prop_faltantes_disfrazados = if (n_aplicables) {
      faltantes_disfrazados$n / n_aplicables
    } else NA_real_,
    n_faltantes_totales = n_faltantes + faltantes_disfrazados$n,
    prop_faltantes_totales = if (n_aplicables) {
      (n_faltantes + faltantes_disfrazados$n) / n_aplicables
    } else {
      NA_real_
    },
    n_distintos = n_distintos,
    tasa_distintos = if (n_validos && !is.na(n_distintos)) {
      n_distintos / n_validos
    } else NA_real_,
    secuencia_entera_densa = secuencia_entera$densa,
    densidad_secuencia_entera = secuencia_entera$densidad,
    n_posiciones_secuencia_entera = secuencia_entera$n_posiciones,
    n_huecos_secuencia_entera = secuencia_entera$n_huecos,
    hueco_maximo_secuencia_entera = secuencia_entera$hueco_maximo,
    salto_de_escala_secuencia_entera = secuencia_entera$salto_de_escala,
    moda_sobresale_secuencia_entera = secuencia_entera$moda_sobresale,
    umbral_densidad_secuencia_entera = secuencia_entera$umbral_densidad,
    min_distintos_secuencia_entera = secuencia_entera$min_distintos,
    moda = moda$valor,
    frecuencia_moda = moda$frecuencia,
    longitud_minima = unname(longitudes[["minimo"]]),
    longitud_maxima = unname(longitudes[["maximo"]]),
    longitud_media = unname(longitudes[["media"]]),
    # El universo de las tres de arriba: sobre cuantos valores se calcularon.
    # `nchar()` no puede medir un valor cuyos bytes no son UTF-8 valido, y esos
    # quedaban afuera sin que nada lo dijera. Se declara igual que
    # `n_fechas_resumidas` declara el del resumen de fecha; la CAUSA viaja aparte,
    # en `n_codificacion_invalida`.
    n_longitudes_resumidas = as.integer(unname(longitudes[["n_resumidas"]])),
    minimo = cuantitativo$minimo,
    maximo = cuantitativo$maximo,
    media = cuantitativo$media,
    mediana = cuantitativo$mediana,
    desvio = cuantitativo$desvio,
    minimo_exacto = cuantitativo$minimo_exacto,
    maximo_exacto = cuantitativo$maximo_exacto,
    minimo_fecha = cuantitativo$minimo_fecha,
    maximo_fecha = cuantitativo$maximo_fecha,
    media_fecha = cuantitativo$media_fecha,
    mediana_fecha = cuantitativo$mediana_fecha,
    n_fechas_resumidas = cuantitativo$n_fechas_resumidas,
    n_fechas_excluidas_granularidad =
      cuantitativo$n_fechas_excluidas_granularidad,
    n_valores_excluidos_resumen = cuantitativo$n_valores_excluidos_resumen,
    n_ceros = cuantitativo$n_ceros,
    n_negativos = cuantitativo$n_negativos,
    n_outliers = cuantitativo$n_outliers,
    centinela_valor = cuantitativo$centinela_valor,
    centinela_repeticiones = cuantitativo$centinela_repeticiones,
    densidad_sin_centinela = cuantitativo$densidad_sin_centinela,
    n_nan = cuantitativo$n_nan,
    n_infinito_positivo = cuantitativo$n_infinito_positivo,
    n_infinito_negativo = cuantitativo$n_infinito_negativo,
    estado_resumen_cuantitativo = cuantitativo$estado_resumen_cuantitativo,
    # La unidad viaja al lado de las cifras que califica. Sin ella, cuatro
    # columnas `units` distintas -`kg`, `km/h`, `m^2`, `kg*m/s^2`- publicaban la
    # MISMA fila, y un `Period` de dos dias publicaba `172800` sin decir que eran
    # segundos. Ver `.unidad_del_resumen()`.
    #
    # Y se calla cuando la fila no publica NINGUNA cifra cuantitativa, que es lo
    # que el campo promete calificar. El atributo `units` circula como metadato en
    # datos importados y lo lleva cualquier clase: medido, un `factor` con
    # `attr(x, "units") <- "kg"` publicaba `unidad = "kg"` junto a `media = NA` y
    # `estado_resumen_cuantitativo = "no_aplica"`. Una unidad de cifras que no
    # existen no contesta la pregunta del campo.
    #
    # El discriminador es `no_aplica` -"esta clase no se resume"- y no una lista
    # de clases: una columna `units` de puros `NA` sigue declarando su unidad,
    # porque su clase SI se resume y la unidad dice en que estarian sus cifras.
    unidad = if (
      cuantitativo$estado_resumen_cuantitativo %in%
        .ESTADOS_SIN_RESUMEN_CUANTITATIVO
    ) {
      NA_character_
    } else {
      .unidad_del_resumen(x)
    },
    zona_horaria_origen = zona_horaria_origen,
    n_filas_fecha_civil_distinta_utc = n_filas_fecha_civil_distinta_utc,
    fecha_civil_distinta_utc = if (is.na(n_filas_fecha_civil_distinta_utc)) {
      NA
    } else n_filas_fecha_civil_distinta_utc > 0L,
    # Como llego la geometria y si se pudo interpretar. Sin esto, una columna
    # WKT o WKB queda indistinguible de un texto cualquiera aguas abajo, y la
    # cobertura conceptual llega a afirmar que la geometria no aplica sobre
    # datos que si son geometricos.
    representacion_geometria = if (is.null(geometria$representacion_geometria)) {
      NA_character_
    } else {
      geometria$representacion_geometria
    },
    motivo_representacion = if (is.null(geometria$motivo_representacion)) {
      NA_character_
    } else {
      geometria$motivo_representacion
    },
    crs_declarado = geometria$crs_declarado,
    tipo_geometria = geometria$tipo_geometria,
    dimension_geometria = geometria$dimension_geometria,
    dimensiones_no_evaluadas = geometria$dimensiones_no_evaluadas,
    n_geometrias_vacias = geometria$n_geometrias_vacias,
    n_geometrias_invalidas = geometria$n_geometrias_invalidas,
    n_validez_evaluados = geometria$n_validez_evaluados,
    validez_criterio = geometria$validez_criterio,
    validez_preprocesamiento = geometria$validez_preprocesamiento,
    n_fuera_de_dominio = geometria$n_fuera_de_dominio,
    n_dominio_evaluados = geometria$n_dominio_evaluados,
    n_bbox_evaluados = geometria$n_bbox_evaluados,
    # El trabajo que hizo el presupuesto geometrico. `?perfilar` los promete
    # publicados y solo existian dentro del analisis: la unica traza era el texto
    # de la cobertura, y solo cuando habia recorte.
    n_geometrias_analizadas = geometria$n_geometrias_analizadas,
    n_vertices_analizados = geometria$n_vertices_analizados,
    bbox_alcance = geometria$bbox_alcance,
    bbox_xmin = geometria$bbox_xmin,
    bbox_xmax = geometria$bbox_xmax,
    bbox_ymin = geometria$bbox_ymin,
    bbox_ymax = geometria$bbox_ymax,
    detalle_proteccion_personal = NA_character_,
    n_blancos = n_blancos,
    n_espacios_borde = diagnostico_texto$n_espacios_borde,
    n_variantes_mayusculas = diagnostico_texto$n_variantes_mayusculas,
    n_variantes_unicode = diagnostico_texto$n_variantes_unicode,
    unicode_evaluado = if (isTRUE(preparacion_texto$analizable) && escrito &&
                           (is.character(x_analisis) || is.factor(x_analisis))) {
      diagnostico_texto$unicode_evaluado
    } else {
      NA
    },
    n_codificacion_rota = diagnostico_texto$n_codificacion_rota,
    n_codificacion_reparable = diagnostico_texto$n_codificacion_reparable,
    n_codificacion_reparable_parcialmente = diagnostico_texto$n_codificacion_reparable_parcialmente,
    n_codificacion_irreparable = diagnostico_texto$n_codificacion_irreparable,
    n_codificacion_no_se_pudo = diagnostico_texto$n_codificacion_no_se_pudo,
    estado_codificacion_reparacion = diagnostico_texto$estado_codificacion_reparacion,
    n_codificacion_invalida = diagnostico_texto$n_codificacion_invalida,
    n_controles_invisibles = diagnostico_texto$n_controles_invisibles,
    n_invisibles_eliminables = diagnostico_texto$n_invisibles_eliminables,
    n_espacios_invisibles = diagnostico_texto$n_espacios_invisibles,
    n_invisibles_significativos = diagnostico_texto$n_invisibles_significativos,
    n_entidades_html = diagnostico_texto$n_entidades_html,
    n_separadores_en_campo = diagnostico_texto$n_separadores_en_campo,
    n_numeros_texto = numeros_texto$n,
    proporcion_numeros_texto = numeros_texto$proporcion,
    numero_texto_ambiguo = numeros_texto$ambiguo,
    numero_texto_seguro = numeros_texto$seguro,
    numero_texto_unidad = numeros_texto$unidad,
    numero_texto_moneda = numeros_texto$moneda,
    numero_texto_convencion = numeros_texto$convencion,
    stringsAsFactors = FALSE
  )
  # En una numeracion que arranca en 1 los valores de una cifra son su comienzo:
  # que difieran del dominante solo en el largo de la corrida de digitos no es un
  # desvio. Lo decidia solo `secuencia_entera_densa`, y un identificador con
  # huecos -`sample(1:4557, 3159)`, densidad 0,693- recibia `patron_raro` al
  # lado de `posible_identificador`. Ahora lo decide tambien la numeracion, la
  # misma respuesta de `.decision_identificador_numerico()` que publica
  # `posible_identificador`. La cobertura densa sigue alcanzando por si sola: un
  # tramo lleno sin repetir trae todos los largos por construccion, sea o no un
  # identificador -`c(1:2000, rep(500, 500))` no es numeracion por la moda que
  # sobresale y sus `1` a `9` tampoco son desvios-.
  largo_esperado <- isTRUE(secuencia_entera$densa) ||
    isTRUE(.decision_identificador_numerico(fila)$parece)
  attr(patrones, "desvios_patron_raro") <- .desvios_patron_raro_detectados(
    patrones, largo_esperado, umbral_patron_raro
  )
  # De lo que no llego no se sabe nada, y la cobertura lo dice asi.
  if (texto_largo$n_valores > 0L && is.null(texto_largo$sin_leer)) {
    entera <- as.character(x)
    if (!all(aplicable)) entera[!aplicable] <- NA_character_
    texto_largo$afuera <- .mirar_textos_largos(
      entera, texto_largo$mascara, patrones, muestra, distinguir_mayusculas,
      expandir, umbral_patron_raro, max_patrones, largo_esperado
    )
  }
  indices_muestra <- attr(muestra, "indices_muestra", exact = TRUE)
  total_muestra <- attr(muestra, "total_muestra", exact = TRUE)

  list(
    fila = fila,
    inferencia = inferencia,
    formatos = formatos,
    # Interno: los meses en texto ya detectados, para que la validez de
    # dominio no vuelva a recorrer los valores. No se publica.
    meses_texto = meses_texto,
    patrones = patrones,
    indices_muestra = indices_muestra,
    total_muestra = total_muestra,
    secuencia_entera = secuencia_entera,
    casi_clave = casi_clave,
    faltantes_disfrazados = faltantes_disfrazados,
    regla_ausencia = regla,
    # No se guarda la mascara entera: un vector logico por columna, retenido
    # hasta el final del perfil, se notaba en el pico de memoria.
    ausencia_declarada = .mascara_compacta(ausencia_declarada),
    diagnostico_texto = diagnostico_texto,
    numeros_texto = numeros_texto,
    multivaluados = multivaluados,
    valor_concentrado = valor_concentrado,
    geometria = geometria,
    cuantitativo = cuantitativo,
    sentinelas_numericos_declarados = sentinelas_declarados,
    # La mascara viaja con el resultado para que la trazabilidad pueda nombrar
    # las filas del hallazgo de valor fuera de aplicabilidad.
    aplicable = aplicable,
    # La declaracion `columnas_codigo`, para los hallazgos: la marca del resumen
    # numerico no existe en un codigo guardado como texto que no se lee numero.
    codigo = isTRUE(codigo),
    texto_largo = texto_largo
  )
}

.perfilar_columna_matriz <- function(x, nombre, muestra, max_patrones,
                                     distinguir_mayusculas, expandir,
                                     umbral_patron_raro,
                                     sentinelas_numericos,
                                     max_largo_valor_vocabulario =
                                       .MAX_LARGO_VALOR_CASI_DUPLICADOS) {
  resultado <- .perfilar_columna(
    rep(NA_character_, NROW(x)), nombre, muestra, max_patrones,
    distinguir_mayusculas, expandir, umbral_patron_raro,
    sentinelas_numericos,
    max_largo_valor_vocabulario = max_largo_valor_vocabulario
  )
  fila <- resultado$fila
  # `.tipo_declarado()` y no `"matriz"` fijo: una tabla anidada es compuesta y
  # declara su propia clase.
  fila$tipo_declarado <- .tipo_declarado(x)
  fila$tipo_inferido <- "desconocido"
  fila$estado_tipo_inferido <- NA_character_
  fila$proporcion_tipo_inferido <- NA_real_
  fila$n_filas_analizadas_tipo <- NA_integer_
  fila$muestreado_tipo_inferido <- NA
  fila$n <- NROW(x)
  enteros_na <- c(
    "n_aplicables", "n_no_aplica", "n_aplicabilidad_indeterminada",
    "n_presentes_en_aplicabilidad_indeterminada",
    "n_presentes_fuera_de_aplicabilidad",
    "n_faltantes", "n_faltantes_disfrazados",
    "n_faltantes_disfrazados_textuales",
    "n_faltantes_disfrazados_numericos", "n_faltantes_totales",
    "n_distintos", "frecuencia_moda", "n_ceros", "n_negativos",
    "n_outliers", "n_nan", "n_infinito_positivo", "n_infinito_negativo",
    "n_valores_excluidos_resumen",
    "n_blancos", "n_espacios_borde", "n_variantes_mayusculas",
    "representacion_geometria", "motivo_representacion",
    "n_variantes_unicode", "n_codificacion_rota",
    "n_codificacion_reparable", "n_codificacion_reparable_parcialmente",
    "n_codificacion_irreparable", "n_codificacion_no_se_pudo",
    "n_codificacion_invalida", "n_controles_invisibles",
    "n_invisibles_eliminables", "n_espacios_invisibles",
    "n_invisibles_significativos", "n_entidades_html",
    "n_separadores_en_campo", "n_numeros_texto"
  )
  fila[enteros_na] <- NA_integer_
  reales_na <- c(
    "prop_faltantes", "prop_faltantes_disfrazados",
    "prop_faltantes_totales", "tasa_distintos", "longitud_minima",
    "longitud_maxima", "longitud_media", "minimo", "maximo", "media",
    "mediana", "desvio", "proporcion_numeros_texto"
  )
  fila[reales_na] <- NA_real_
  fila$moda <- NA_character_
  fila$minimo_exacto <- NA_character_
  fila$maximo_exacto <- NA_character_
  fila$minimo_fecha <- NA_character_
  fila$maximo_fecha <- NA_character_
  fila$media_fecha <- NA_character_
  fila$mediana_fecha <- NA_character_
  fila$estado_resumen_cuantitativo <- "tipo_compuesto_no_analizado"
  # Una columna compuesta no publica ninguna cifra cuantitativa, asi que su unidad
  # se calla, igual que en la rama principal. La version anterior la publicaba
  # "como en `difftime`", y esa analogia dejo de valer el dia que `difftime`
  # empezo a publicar cifras.
  fila$unidad <- if (
    fila$estado_resumen_cuantitativo %in% .ESTADOS_SIN_RESUMEN_CUANTITATIVO
  ) {
    NA_character_
  } else {
    .unidad_del_resumen(x)
  }
  fila$zona_horaria_origen <- NA_character_
  fila$n_filas_fecha_civil_distinta_utc <- NA_integer_
  fila$fecha_civil_distinta_utc <- NA
  fila$unicode_evaluado <- NA
  fila$numero_texto_ambiguo <- FALSE
  fila$numero_texto_seguro <- FALSE
  fila$numero_texto_unidad <- ""
  fila$numero_texto_moneda <- ""
  fila$numero_texto_convencion <- ""
  resultado$fila <- fila
  resultado$inferencia$tipo <- "desconocido"
  resultado$inferencia$proporcion <- NA_real_
  resultado$inferencia$estado_tipo_inferido <- NA_character_
  resultado$inferencia$compatibles <- 0L
  resultado$inferencia$n_analizados <- 0L
  # Una columna sin escritura no tiene dimensiones: sus componentes son los
  # campos de su registro, si los tiene, o el valor entero.
  sin_escritura <- !is.data.frame(x) && !.es_arreglo_compuesto(x)
  resultado$estructura_no_analizada <- list(
    tipo = if (is.data.frame(x)) {
      "tabla"
    } else if (sin_escritura) {
      "sin_escritura"
    } else {
      "matriz"
    },
    filas = NROW(x),
    # Un registro guarda sus campos con nombre y del largo de la tabla; una
    # lista de objetos guarda uno por fila.
    componentes = if (sin_escritura) {
      campos <- unclass(x)
      if (is.list(campos) && length(campos) && !is.null(names(campos)) &&
          all(lengths(campos) == NROW(x))) length(campos) else 1L
    } else {
      NCOL(x)
    },
    clase = class(x)[[1L]],
    dimensiones = dim(x)
  )
  resultado
}
