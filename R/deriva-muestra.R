# Que prueba de la tabla una muestra de sus filas, para `comparar_perfiles()`.
#
# Una proporcion leida en una muestra no es la de la tabla: es la de las filas
# leidas, y la tabla puede tener otra. Medido: la misma tabla de 40 filas con un
# valor cambiado en otra columna, leida de a 13, sacaba de la muestra una fila y
# entraba otra, y un formato que no cambio pasaba de 10 a 11 de 13 (`modificado`,
# 7,7 puntos). La muestra se sortea por la huella de las filas, asi que cuantos
# casos trae de los que hay en la tabla sigue la hipergeometrica: de ahi sale
# entre que proporciones puede estar la tabla, sin aproximar, tambien con pocas
# filas y con una muestra que es casi toda la tabla.

# Lo menos y lo mas que puede ser en la tabla la proporcion que una lectura midio
# en sus `lectura$leidos` valores, si quedaron `lectura$sin_leer` filas. Con cada
# cota, ver lo que se vio tiene probabilidad mayor que `cola`. Las filas sin leer
# cuentan todas como un valor: si alguna es un ausente, la cota es mas ancha, no
# mas angosta. `minimo` y `maximo` son la misma, salvo que el perfil no diga la
# cuenta exacta.
.proporcion_en_la_tabla_deriva <- function(minimo, maximo, lectura, cola) {
  leidos <- lectura$leidos
  if (!isTRUE(lectura$sin_leer > 0)) return(c(minimo, maximo))
  total <- leidos + lectura$sin_leer
  # La proporcion del perfil por su denominador es un entero, salvo la coma
  # flotante.
  menos <- max(0, floor(minimo * leidos + 1e-6))
  mas <- min(leidos, ceiling(maximo * leidos - 1e-6))
  # La primera cuenta de la tabla, entre `desde` y `hasta`, que cumple `cumple`,
  # que es falso hasta una y cierto desde ahi.
  primero <- function(desde, hasta, cumple) {
    while (desde < hasta) {
      medio <- floor((desde + hasta) / 2)
      if (cumple(medio)) hasta <- medio else desde <- medio + 1
    }
    desde
  }
  abajo <- primero(menos, menos + lectura$sin_leer, function(en_la_tabla) {
    stats::phyper(menos - 1, en_la_tabla, total - en_la_tabla, leidos,
                  lower.tail = FALSE) > cola
  })
  arriba <- primero(mas, mas + lectura$sin_leer + 1, function(en_la_tabla) {
    en_la_tabla > mas + lectura$sin_leer ||
      stats::phyper(mas, en_la_tabla, total - en_la_tabla, leidos) <= cola
  }) - 1
  c(abajo, arriba) / total
}

# La probabilidad de cada cola para que dos intervalos que no se tocan sean tan
# raros como `.Z_RUIDO_DERIVA` errores tipicos de la diferencia, que es el nivel
# del resto de la deriva. Si una sola lectura es una muestra, es la de ese
# valor; si lo son las dos, que fallen a la vez es mas raro que que falle una.
.cola_de_las_lecturas_deriva <- function(lectura_a, lectura_b) {
  error <- vapply(list(lectura_a, lectura_b), function(x) {
    if (!isTRUE(x$sin_leer > 0)) return(0)
    sqrt(x$sin_leer / ((x$leidos + x$sin_leer - 1) * x$leidos))
  }, numeric(1L))
  if (!any(error > 0)) return(0)
  stats::pnorm(-.Z_RUIDO_DERIVA * sqrt(sum(error^2)) / sum(error))
}

# Si el cambio de una proporcion entre dos lecturas es de las tablas y no de las
# filas que cada una leyo: las proporciones que puede tener una tabla y las que
# puede tener la otra no se tocan, en el sentido de `delta`. Con las dos tablas
# leidas enteras, siempre. `lectura` es `leidos`, los valores que entraron en la
# proporcion, y `sin_leer`, las filas de la tabla que no se leyeron. Devuelve
# `probado`, `minimo` -lo menos que cambio la tabla, de donde sale la severidad
# (`.grado_probado_deriva()`)- y, si no esta probado, el motivo para la
# descripcion de la fila.
.cambio_de_la_tabla_deriva <- function(antes, ahora, delta, lectura_a, lectura_b) {
  if (!isTRUE(lectura_a$sin_leer > 0) && !isTRUE(lectura_b$sin_leer > 0)) {
    return(list(probado = TRUE, minimo = abs(delta), motivo = NA_character_))
  }
  cola <- .cola_de_las_lecturas_deriva(lectura_a, lectura_b)
  a <- .proporcion_en_la_tabla_deriva(antes$minimo, antes$maximo, lectura_a, cola)
  b <- .proporcion_en_la_tabla_deriva(ahora$minimo, ahora$maximo, lectura_b, cola)
  separadas <- if (delta > 0) b[[1L]] - a[[2L]] else a[[1L]] - b[[2L]]
  if (isTRUE(separadas > 0)) {
    return(list(probado = TRUE, minimo = separadas, motivo = NA_character_))
  }
  leyo <- function(lectura, cotas, nombre) {
    if (!isTRUE(lectura$sin_leer > 0)) {
      return(paste0("la lectura ", nombre, " ley\u00f3 la tabla entera"))
    }
    paste0(
      "con los ", .texto_numero_deriva(lectura$leidos), " valores que ley\u00f3 la",
      " lectura ", nombre, " su tabla puede tener ",
      .proporcion_entre_deriva(list(minimo = cotas[[1L]], maximo = cotas[[2L]]))
    )
  }
  list(probado = FALSE, minimo = 0, motivo = paste0(
    "la diferencia cabe en lo que cambia una muestra de las mismas filas a",
    " otra: ", leyo(lectura_a, a, "anterior"), "; ", leyo(lectura_b, b, "nueva")
  ))
}

# La severidad de un cambio de proporcion, y la frase que la explica. Es la del
# cambio que las lecturas prueban y no la del que midieron en sus filas: con una
# muestra el cambio puede ser de la tabla y no llegar al umbral. Medido, con
# 20.000 filas leidas de a 5.000 y un patron que baja 19,08 puntos: las muestras
# veian 20,22 y salia `error` en 51 de 80 pares de tablas. `medido` es lo que
# cambio en las filas leidas y `minimo`, lo menos que cambio la tabla.
.grado_probado_deriva <- function(medido, minimo, umbral_error) {
  if (!.alcanza_umbral_deriva(medido, umbral_error)) {
    return(list(severidad = "sospechoso", aviso = ""))
  }
  if (.alcanza_umbral_deriva(min(abs(medido), minimo), umbral_error)) {
    return(list(severidad = "error", aviso = ""))
  }
  list(severidad = "sospechoso", aviso = paste0(
    " La severidad es la del cambio de la tabla que las filas le\u00eddas prueban:",
    " al menos ", .formatear_decimal_publicado(minimo, 4L), "."
  ))
}

# Lo menos que puede tener la tabla de un patron que esta en una sola lectura.
.minimo_en_la_tabla_deriva <- function(proporcion, lectura) {
  .proporcion_en_la_tabla_deriva(
    proporcion$minimo, proporcion$maximo, lectura,
    .cola_de_las_lecturas_deriva(lectura, list(sin_leer = 0))
  )[[1L]]
}

# El tipo que una muestra infirio de los valores de una columna puede no ser el
# de la columna entera, y con el van el resumen y los diagnosticos que solo
# corren con ese tipo. Aunque las dos lecturas infieran lo mismo: medido, con el
# 79 % de una columna de texto en numeros en las dos entregas, dos muestras
# infieren `doble` y salia `rango modificado` de una columna que la tabla entera
# lee como texto y no tiene rango. El perfil ya trae con que saberlo: el resumen
# se calcula sobre la columna entera, y los valores que dejo afuera son los que
# no cumplen el tipo; de una hora, las invalidas que conto `hora_invalida`. Si
# con esas cuentas no se decide -un formato de fecha sin confirmar, ausencias
# declaradas que salieron del resumen-, queda la proporcion de la muestra. `NA`
# si es el de la columna; si no, la frase que lo dice.
.tipo_ajeno_a_la_columna_deriva <- function(perfil, indice, lectura) {
  if (isTRUE(lectura$cubre)) return(NA_character_)
  campo <- function(nombre) {
    valor <- perfil$columnas[[nombre]]
    if (is.null(valor)) NA else valor[[indice]]
  }
  cifra <- function(nombre) {
    valor <- suppressWarnings(as.numeric(campo(nombre)))
    if (is.finite(valor)) valor else 0
  }
  tipo <- as.character(campo("tipo_inferido"))
  exigida <- formals(.inferir_tipo_interno)$umbral
  valores <- cifra("n_aplicables") - cifra("n_faltantes") - cifra("n_blancos")
  no_cumple <- function(cumplen) {
    paste0(
      "la muestra infiri\u00f3 `", tipo, "` y en la columna entera lo cumple a lo",
      " sumo la proporci\u00f3n ", .formatear_decimal_publicado(cumplen / valores, 4L),
      " de los valores, menos que la que se exige (",
      .formatear_decimal_publicado(exigida), ")"
    )
  }
  if (valores < 1) return(NA_character_)
  if (identical(tipo, "hora")) {
    invalidas <- perfil$hallazgos$n_afectados[
      perfil$hallazgos$tipo_hallazgo %in% "hora_invalida" &
        .nombres_para_operar(as.character(perfil$hallazgos$columna)) %in%
          .nombres_para_operar(as.character(campo("columna")))
    ]
    if (length(invalidas) != 1L || is.na(invalidas) ||
        (valores - invalidas) / valores >= exigida) return(NA_character_)
    return(no_cumple(valores - invalidas))
  }
  if (!tipo %in% c("entero", "doble", "fecha", "fecha-hora") ||
      as.character(campo("estado_resumen_cuantitativo")) %in%
        c(NA, .ESTADOS_SIN_RESUMEN_CUANTITATIVO)) {
    return(NA_character_)
  }
  cumplen <- cifra("n_aplicables") - cifra("n_faltantes") -
    cifra("n_valores_excluidos_resumen")
  if (cumplen / valores >= exigida) return(NA_character_)
  formatos <- perfil$formatos_fecha
  formatos <- if (is.list(formatos) && length(formatos) >= indice) {
    formatos[[indice]]
  }
  sin_confirmar <- is.data.frame(formatos) && "estado" %in% names(formatos) &&
    any(!formatos$estado %in% "confirmado")
  # Una ausencia declarada sale del resumen aunque cumpla el tipo, y una fecha
  # de otra granularidad tambien.
  a_lo_sumo <- min(valores, cumplen + cifra("n_faltantes_disfrazados") +
                     cifra("n_fechas_excluidas_granularidad"))
  if (!sin_confirmar && a_lo_sumo / valores < exigida) return(no_cumple(a_lo_sumo))
  leidos <- cifra("n_filas_analizadas_tipo")
  proporcion <- cifra("proporcion_tipo_inferido")
  if (leidos < 1) return(NA_character_)
  cotas <- .proporcion_en_la_tabla_deriva(
    proporcion, proporcion,
    list(leidos = leidos, sin_leer = lectura$total - lectura$filas),
    stats::pnorm(-.Z_RUIDO_DERIVA)
  )
  if (cotas[[1L]] >= exigida) return(NA_character_)
  paste0(
    "la muestra infiri\u00f3 `", tipo, "` de ", .texto_numero_deriva(leidos),
    if (leidos == 1) " valor" else " valores", ", que no alcanzan para saber",
    " si es el tipo de la columna entera"
  )
}

# Los hallazgos que salen igual con el tipo que infirio la muestra y con el de la
# columna entera. Medido en las columnas de texto de 1.141 pares de tablas donde
# la muestra infirio otro tipo: estos salieron con las mismas cuentas y la misma
# severidad en todas, de 10 a 170 veces cada uno; `outliers`, `fecha_invalida`,
# `formatos_fecha_mixtos`, `hora_invalida` y `tipo_declarado_distinto`, en
# ninguna. Se suman a `.TIPOS_HALLAZGO_SIN_COMPUERTA_DERIVA`. Los segundos, solo
# si el tipo no es de fecha: con el, se buscan ademas los centinelas de fecha
# escritos, como `0000-00-00`.
.TIPOS_HALLAZGO_IGUAL_CON_OTRO_TIPO_DERIVA <- c(
  "alta_cardinalidad", "constante", "numero_como_texto"
)
.TIPOS_HALLAZGO_IGUAL_SIN_FECHA_DERIVA <- c(
  "casi_duplicados_vocabulario", "faltantes", "faltantes_disfrazados"
)

# La frase de `.tipo_ajeno_a_la_columna_deriva()` si el tipo ajeno de alguna de
# las columnas condiciona `que` -un tipo de hallazgo, o el aspecto de una cifra-,
# y `NA` si no. `ajena` es la de `.compuertas_deriva()`.
.tipo_ajeno_que_condiciona_deriva <- function(que, columna, ajena, miembros = NULL) {
  que <- as.character(que)
  if (!length(ajena) || que %in% c(.TIPOS_HALLAZGO_SIN_COMPUERTA_DERIVA,
                                   .TIPOS_HALLAZGO_IGUAL_CON_OTRO_TIPO_DERIVA)) {
    return(NA_character_)
  }
  for (nombre in names(ajena)) {
    if (que %in% .TIPOS_HALLAZGO_IGUAL_SIN_FECHA_DERIVA && !ajena[[nombre]]$fecha) next
    if (.columna_entre_deriva(columna, nombre, miembros)) return(ajena[[nombre]]$motivo)
  }
  NA_character_
}

# Si la severidad o la cuenta de un hallazgo que los dos perfiles traen cambio en
# las tablas: las dos salen de que proporcion de los valores alcanza, y con una
# muestra esa proporcion puede ser de las filas leidas. Medido: seis fechas
# futuras, todas las de la columna, leidas de a cinco y de a cuatro, pasaban de
# `ok` -la columna entera- a `sospechoso`. Un diagnostico que lee la columna
# entera no tiene nada que probar. `a` y `b` son filas de
# `.resumir_hallazgos_deriva()` y `evaluados`, el denominador de cada lado.
.hallazgo_cambio_en_la_tabla_deriva <- function(a, b, evaluados, perfiles,
                                                lecturas, posiciones) {
  si <- list(probado = TRUE, motivo = NA_character_)
  if (is.null(lecturas$a) || is.null(lecturas$b)) return(si)
  tipo <- as.character(b$tipo_hallazgo)
  # La cuenta de pares sale de la tabla entera (`.pares_del_perfil_deriva()`).
  if (tipo %in% c(.TIPOS_HALLAZGO_COLUMNA_ENTERA_DERIVA,
                  names(.CUENTAS_DE_PARES_DERIVA))) return(si)
  hallazgos <- list(a, b)
  lados <- lapply(1:2, function(i) {
    lectura <- lecturas[[c("a", "b")[[i]]]]
    entera <- isTRUE(lectura$cubre) ||
      isTRUE(hallazgos[[i]]$evaluados_contables > lectura$filas)
    list(leidos = evaluados[[i]],
         sin_leer = if (entera) 0 else lectura$total - lectura$filas)
  })
  if (lados[[1L]]$sin_leer == 0 && lados[[2L]]$sin_leer == 0) return(si)
  por_fila <- as.character(c(a$unidad_conteo, b$unidad_conteo)) %in%
    .UNIDADES_POR_FILA_DERIVA
  cuentas <- as.numeric(c(a$n_afectados, b$n_afectados))
  if (!all(por_fila) || anyNA(cuentas) || anyNA(evaluados) || any(evaluados < 1)) {
    return(list(probado = FALSE, motivo = paste(
      "sale de las filas le\u00eddas y al menos una lectura es una muestra"
    )))
  }
  # Con menos valores que los que hacen falta para decidirla, la lectura de un
  # hallazgo de dominio -valores sueltos o la columna entera- no es la de la
  # tabla, aunque la proporcion haya cambiado.
  pocos <- vapply(lados, function(x) {
    x$sin_leer > 0 && x$leidos < .MIN_VALORES_GUARDA_DOMINIO
  }, logical(1L))
  if (any(pocos) && tipo %in% .TIPOS_HALLAZGO_DOMINIO &&
      !identical(as.character(a$severidad), as.character(b$severidad))) {
    return(list(probado = FALSE, motivo = paste0(
      "la lectura ", if (pocos[[1L]]) "anterior" else "nueva", " ley\u00f3 ",
      .texto_numero_deriva(lados[[which(pocos)[[1L]]]]$leidos),
      " de sus valores, y con menos de ",
      .texto_numero_deriva(.MIN_VALORES_GUARDA_DOMINIO),
      " no se distingue un valor suelto de la columna entera"
    )))
  }
  p <- pmin(1, cuentas / evaluados)
  cola <- .cola_de_las_lecturas_deriva(lados[[1L]], lados[[2L]])
  if (identical(tipo, "patron_raro")) {
    cotas <- lapply(1:2, function(i) {
      if (lados[[i]]$sin_leer == 0) return(c(p[[i]], p[[i]]))
      .patron_raro_en_la_tabla_deriva(perfiles[[i]], posiciones[[i]], lados[[i]], cola)
    })
    sube <- p[[2L]] > p[[1L]]
    separadas <- if (sube) cotas[[2L]][[1L]] - cotas[[1L]][[2L]] else
      cotas[[1L]][[1L]] - cotas[[2L]][[2L]]
    if (isTRUE(separadas > 0)) {
      return(list(probado = TRUE, minimo = separadas, motivo = NA_character_))
    }
    return(list(probado = FALSE, motivo = paste(
      "que un patr\u00f3n sea raro lo decide su proporci\u00f3n en las filas",
      "le\u00eddas, y en la tabla puede no serlo"
    )))
  }
  prueba <- .cambio_de_la_tabla_deriva(
    list(minimo = p[[1L]], maximo = p[[1L]]), list(minimo = p[[2L]], maximo = p[[2L]]),
    p[[2L]] - p[[1L]], lados[[1L]], lados[[2L]]
  )
  # Valores sueltos o la columna entera lo decide de que lado de un tope esta la
  # proporcion: que haya cambiado no prueba que lo haya cruzado.
  if (prueba$probado && tipo %in% .TIPOS_HALLAZGO_DOMINIO &&
      !identical(as.character(a$severidad), as.character(b$severidad))) {
    pasa <- if (identical(tipo, "fecha_centinela")) {
      function(x) x >= .UMBRAL_CENTINELA_MAYORIA
    } else function(x) x > .UMBRAL_DOMINIO_INFERIDO_FUERA
    cruza <- vapply(1:2, function(i) {
      cotas <- .proporcion_en_la_tabla_deriva(p[[i]], p[[i]], lados[[i]], cola)
      pasa(cotas[[1L]]) != pasa(cotas[[2L]])
    }, logical(1L))
    if (pasa(p[[1L]]) != pasa(p[[2L]]) && any(cruza)) {
      return(list(probado = FALSE, motivo = paste0(
        "que sean valores sueltos o la columna entera lo decide su proporci\u00f3n",
        " en las filas le\u00eddas, y con las que ley\u00f3 la lectura ",
        if (cruza[[1L]]) "anterior" else "nueva", " la tabla puede quedar del",
        " otro lado"
      )))
    }
  }
  prueba
}

# Entre que proporciones de la tabla pueden estar los valores que `patron_raro`
# cuenta, si el perfil leyo una muestra. Raro es un juicio de proporcion: un
# patron es raro si no pasa `umbral_patron_raro` y otro alcanza
# `umbral_patron_dominante`, y uno que en la muestra es el 4,9 % puede ser el
# 5,1 % de la tabla. Lo menos son los que son raros con cualquiera de las tablas
# posibles; lo mas, todos los que podrian serlo. Con lo menos en cero, el
# hallazgo puede no estar en la tabla.
.patron_raro_en_la_tabla_deriva <- function(perfil, indice, lectura, cola) {
  nada <- c(0, 1)
  patrones <- if (length(indice) == 1L && !is.na(indice)) perfil$patrones[[indice]]
  resumen <- attr(patrones, "resumen_patrones", exact = TRUE)
  raro <- perfil$meta[["umbral_patron_raro", exact = TRUE]]
  dominante <- perfil$meta[["umbral_patron_dominante", exact = TRUE]]
  if (!is.data.frame(resumen) || !nrow(resumen) || is.null(raro) ||
      is.null(dominante)) return(nada)
  conocidos <- rbind(
    resumen[c("patron", "n")], as.data.frame(patrones)[c("patron", "n")]
  )
  conocidos <- conocidos[!duplicated(.clave_patron(conocidos$patron)), , drop = FALSE]
  cota <- function(n) {
    .proporcion_en_la_tabla_deriva(n / lectura$leidos, n / lectura$leidos, lectura, cola)
  }
  cotas <- vapply(conocidos$n, cota, numeric(2L))
  desvios <- .clave_patron(conocidos$patron) %in%
    .clave_patron(attr(patrones, "desvios_patron_raro", exact = TRUE))
  # El primero es el dominante. Uno que no pasa el umbral y no esta entre los
  # desvios solo difiere en el largo de una corrida de cifras: no es raro en
  # ninguna tabla.
  primero <- seq_along(conocidos$n) == 1L
  solo_largo <- !primero & !desvios & conocidos$n / lectura$leidos <= raro
  seguros <- !primero & desvios & cotas[2L, ] <= raro
  nunca <- primero | solo_largo | cotas[1L, ] > raro
  menos <- if (cotas[1L, 1L] >= dominante) cota(sum(conocidos$n[seguros]))[[1L]] else 0
  c(menos, cota(lectura$leidos - sum(conocidos$n[nunca]))[[2L]])
}

# Si un `patron_raro` de una lectura que muestreo esta tambien en su tabla. Los
# demas hallazgos de una muestra nombran filas que la muestra vio, y lo que una
# lectura vio existe; este es un juicio sobre la proporcion de lo leido.
.raro_tambien_en_la_tabla_deriva <- function(hallazgo, perfil, indice, lectura) {
  si <- list(afirma = TRUE, motivo = NA_character_)
  if (!identical(as.character(hallazgo$tipo_hallazgo), "patron_raro") ||
      is.null(lectura) || isTRUE(lectura$cubre)) return(si)
  leidos <- as.numeric(hallazgo$n_evaluados)
  cotas <- if (isTRUE(leidos >= 1)) {
    .patron_raro_en_la_tabla_deriva(
      perfil, indice,
      list(leidos = leidos, sin_leer = lectura$total - lectura$filas), 0.01
    )
  } else c(0, 1)
  if (cotas[[1L]] > 0) return(si)
  list(afirma = FALSE, motivo = paste0(
    "que un patr\u00f3n sea raro lo decide su proporci\u00f3n en las ",
    .texto_numero_deriva(lectura$filas), " filas le\u00eddas de ",
    .texto_numero_deriva(lectura$total), ", y en la tabla puede no serlo"
  ))
}
