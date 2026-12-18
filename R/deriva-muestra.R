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
  if (!is.finite(lectura$sin_leer)) return(c(0, 1))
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
# raros como `.Z_RUIDO_DERIVA` errores tipicos, el nivel del resto de la deriva.
# Se separan en falso solo si yerra alguna de las dos cotas, asi que a cada
# lectura que es una muestra le toca una parte igual del nivel: la cuenta es
# exacta, sin suponer nada de la forma de las dos hipergeometricas. Repartirlo
# como si tuvieran que errar las dos fallaba cuando una lectura era casi su tabla
# entera: su cota es casi un hecho, y alcanzaba con que errara la otra. Medido: el
# 0,37 % de 3.000 pares de tablas con la misma proporcion, contra el 0,05 % del
# nivel.
.cola_de_las_lecturas_deriva <- function(lectura_a, lectura_b) {
  muestras <- sum(vapply(list(lectura_a, lectura_b), function(x) {
    isTRUE(x$sin_leer > 0)
  }, logical(1L)))
  if (!muestras) return(0)
  stats::pnorm(-.Z_RUIDO_DERIVA) / muestras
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
  if (!all(is.finite(c(lectura_a$sin_leer, lectura_b$sin_leer)))) {
    return(list(probado = FALSE, minimo = 0, motivo = paste(
      "una de las lecturas es una muestra de una tabla cuyas filas no se",
      "contaron"
    )))
  }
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

# Lo menos y lo mas que puede ser en la tabla una proporcion que un objeto de una
# base midio en su muestra. Si la eligio la huella de la clave, las cotas de
# `.proporcion_en_la_tabla_deriva()`. Las primeras filas de una tabla no son un
# sorteo -lo que se empezo a cargar como `S/D` esta al final-, y de ellas no se
# sabe nada de las demas.
.proporcion_de_muestra_dbi_deriva <- function(proporcion, lado, leidos = NULL) {
  perfil <- lado$perfil
  total <- suppressWarnings(as.numeric(perfil$meta$filas_totales_fuente))
  filas <- suppressWarnings(as.numeric(perfil$meta$filas_analizadas))
  if (is.null(leidos)) leidos <- filas
  if (is.null(perfil$meta$muestra_huella) || length(total) != 1L || is.na(total) ||
      length(filas) != 1L || is.na(filas) || !isTRUE(leidos >= 1) ||
      !isTRUE(is.finite(proporcion))) return(c(0, 1))
  .proporcion_en_la_tabla_deriva(
    proporcion, proporcion, list(leidos = leidos, sin_leer = total - filas),
    stats::pnorm(-.Z_RUIDO_DERIVA)
  )
}

# Entre que proporciones de la tabla pueden estar los faltantes de una columna cuyo
# resumen SQL conto los `NULL` y no los disfrazados. De los disfrazados, los que la muestra vio existen, y los
# demas pueden estar en las filas que no leyo. Cuantos caben sale de lo que el
# motor si conto sobre la tabla entera:
# * una fecha y un logico no tienen ninguno;
# * un centinela numerico esta entre los extremos de la columna;
# * un marcador es un valor distinto. Si la muestra vio todos los distintos de la
#   tabla, no hay otros; si faltan `u`, son a lo sumo `u` de la lista;
# * ningun valor se repite mas que la moda, y los distintos que no son marcadores
#   ocupan al menos una fila cada uno;
# * si la moda de la tabla es un marcador, son al menos los de la moda. Con un solo
#   marcador, que la muestra vio, son justo esos.
# Medido: con las cotas de un sorteo, la misma tabla con los `S/D` en la segunda
# mitad daba un cambio. `total` es la metrica del denominador.
.faltantes_de_la_tabla_deriva <- function(lado, fila, columna, total) {
  cifra <- function(metrica) {
    x <- .cifra_sql_dbi(lado$resumen, columna, metrica)
    valor <- suppressWarnings(as.numeric(x$valor))
    if (length(valor) != 1L || !is.finite(valor) ||
        !(is.na(x$estado) || identical(x$estado, "calculado"))) NA_real_ else valor
  }
  de_la_muestra <- function(campo) .valor_columna_deriva(fila, campo)
  familia <- .familia_tipo_deriva(fila[["tipo_declarado"]])
  vistos <- de_la_muestra("n_faltantes_disfrazados")
  meta <- lado$perfil$meta
  filas <- cifra(total)
  nulos <- cifra("n_faltantes")
  if (anyNA(c(filas, nulos)) || filas < 1) return(c(0, 1))
  if (identical(familia, "logico") ||
      (identical(familia, "fecha") && !length(meta[["centinelas_fecha"]]))) {
    return(rep(nulos / filas, 2L))
  }
  presentes <- filas - nulos
  leidos <- de_la_muestra("n_aplicables")
  sin_leer <- presentes - (leidos - de_la_muestra("n_faltantes"))
  if (anyNA(c(vistos, sin_leer))) return(c(nulos / filas, 1))
  sin_leer <- max(0, sin_leer)
  posibles <- vistos + sin_leer
  distintos <- cifra("n_distintos")
  moda <- cifra("frecuencia_moda")
  # Una ausencia declarada para una columna sola no esta en estas listas.
  if (!is.na(distintos) && !sum(lengths(meta[["ausencias_por_columna"]]))) {
    vistas <- .marcadores_vistos_deriva(lado$perfil, columna, vistos)
    numeros <- unique(as.numeric(
      meta[["sentinelas_numericos"]] %||% .numeros_na_locales
    ))
    textos <- if (!identical(familia, "numero")) {
      unique(c(.cadenas_na(), .minusculas_para_comparar(meta$cadenas_ausencia)))
    }
    if (identical(familia, "numero")) {
      numeros <- numeros[!((numeros < cifra("minimo")) %in% TRUE |
                             (numeros > cifra("maximo")) %in% TRUE)]
    }
    lista <- length(numeros) + length(textos)
    sin_ver <- .distintos_sin_ver_deriva(lado, fila, columna, distintos)
    caben <- if (is.null(vistas)) min(lista, sin_ver + min(vistos, lista)) else {
      length(vistas) + min(sin_ver, max(0, lista - length(vistas)))
    }
    valor_moda <- as.character(.cifra_sql_dbi(lado$resumen, columna, "moda")$valor)
    es_marcador <- length(valor_moda) == 1L && !is.na(valor_moda) && (
      .minusculas_para_comparar(valor_moda) %in%
        c(setdiff(textos, .cadenas_na_ambiguas), .minusculas_para_comparar(vistas)) ||
        (identical(familia, "numero") &&
           suppressWarnings(as.numeric(valor_moda)) %in% numeros)
    )
    if (es_marcador && !is.na(moda)) vistos <- max(vistos, moda)
    posibles <- min(
      posibles, caben * (if (is.na(moda)) Inf else moda),
      max(vistos, presentes - (distintos - caben))
    )
    if (caben == 0) posibles <- 0
  }
  # Enteros, para que dos tablas iguales den la misma cifra y no una parecida.
  posibles <- max(vistos, floor(posibles))
  sorteo <- filas * .proporcion_de_muestra_dbi_deriva(
    de_la_muestra("n_faltantes_disfrazados") / leidos, lado, leidos
  )
  (nulos + c(max(vistos, ceiling(sorteo[[1L]] - 1e-6)),
             min(posibles, floor(sorteo[[2L]] + 1e-6)))) / filas
}

# Los marcadores que la muestra conto en una columna, como estan escritos, de la
# evidencia de su hallazgo. `NULL` si no se sabe cuantos son: la evidencia trae los
# seis mas frecuentes.
.marcadores_vistos_deriva <- function(perfil, columna, vistos) {
  if (vistos < 1) return(character())
  h <- perfil$hallazgos
  cual <- which(h$tipo_hallazgo %in% "faltantes_disfrazados" &
                  .nombres_para_operar(as.character(h$columna)) %in%
                    .nombres_para_operar(columna))
  if (length(cual) != 1L) return(NULL)
  leidos <- .marcadores_de_ausencia(NULL, as.character(h$evidencia[[cual]]), vistos)
  # Los blancos se cuentan juntos, y pueden ser varias escrituras.
  if (isTRUE(leidos$completa) && !"<blanco>" %in% leidos$marcadores) leidos$marcadores
}

# Cuantos valores distintos de la tabla no vio la muestra. El motor los cuenta con
# el cotejamiento de la columna, que puede juntar `Salto` y `SALTO`: si la muestra
# trae las dos escrituras, lo que R cuenta no se puede restar.
.distintos_sin_ver_deriva <- function(lado, fila, columna, distintos) {
  vistos <- .valor_columna_deriva(fila, "n_distintos")
  h <- lado$perfil$hallazgos
  mezcla <- any(
    h$tipo_hallazgo %in% c("mayusculas_inconsistentes", "espacios_sobrantes") &
      .nombres_para_operar(as.character(h$columna)) %in% .nombres_para_operar(columna)
  )
  if (is.na(vistos) || mezcla) return(distintos)
  max(0, distintos - vistos)
}

# Los centinelas por omision que un perfil no conto en una columna por ser un valor
# mas de ella, con sus filas (`meta$centinelas_con_vecinos`). `NULL` si el perfil no
# lo registra: es de una version que los contaba.
.centinelas_con_vecinos_deriva <- function(meta, columna) {
  tabla <- meta[["centinelas_con_vecinos", exact = TRUE]]
  if (!is.data.frame(tabla)) return(NULL)
  de_ella <- .nombres_para_operar(as.character(tabla$columna)) %in%
    .nombres_para_operar(columna)
  stats::setNames(tabla$n[de_ella], tabla$valor[de_ella])
}

# Los que hay que sumarle a un lado para leerlo con la regla del otro: los que el
# otro conto, o pudo contar. Si el otro no conto ninguno, su cuenta es cero con las
# dos reglas y no se suma nada: los pedidos nuevos del cliente 999 no son faltantes.
.centinelas_a_sumar_deriva <- function(propios, del_otro, el_otro_conto) {
  if (!length(propios) || !isTRUE(el_otro_conto)) return(numeric())
  propios[!(names(propios) %in% names(del_otro))]
}

# Los faltantes de los dos lados con la misma regla para los centinelas por omision.
# La regla de los vecinos (`.es_un_valor_mas_conteos()`) es posterior a la 0.1.2, y
# entre dos perfiles que la tienen puede contestar distinto si a una columna le
# crecen los vecinos. Los `999` que un lado conto y el otro no estan contados en los
# dos, asi que se suman: la comparacion es exacta y no pierde ningun cambio.
.misma_regla_de_vecinos_deriva <- function(a, b, lado_a, lado_b, nombre_a,
                                           nombre_b, fila_a, fila_b) {
  leer <- function(x, lado, nombre, fila) {
    del_motor <- !is.null(x$filas)
    meta <- if (del_motor) lado$resumen$meta else lado$perfil$meta
    list(
      propios = .centinelas_con_vecinos_deriva(meta, nombre),
      conto = if (del_motor) x$disfrazados > 0 else {
        .valor_columna_deriva(fila, "n_faltantes_disfrazados") > 0
      },
      filas = if (del_motor) x$filas else .valor_columna_deriva(fila, "n_aplicables")
    )
  }
  de_a <- leer(a, lado_a, nombre_a, fila_a)
  de_b <- leer(b, lado_b, nombre_b, fila_b)
  sumar <- function(x, propio, otro) {
    faltan <- .centinelas_a_sumar_deriva(propio$propios, otro$propios, otro$conto)
    mas <- sum(faltan) / propio$filas
    if (!length(faltan) || !is.finite(mas)) return(list(x = x, aviso = character()))
    for (campo in intersect(c("valor", "disfrazados", "cotas"), names(x))) {
      x[[campo]] <- x[[campo]] + mas
    }
    list(x = x, aviso = paste0(names(faltan), " (", .texto_numero_deriva(faltan), ")"))
  }
  con_a <- sumar(a, de_a, de_b)
  con_b <- sumar(b, de_b, de_a)
  avisos <- c(
    if (length(con_a$aviso)) paste0(paste(con_a$aviso, collapse = ", "), " en el anterior"),
    if (length(con_b$aviso)) paste0(paste(con_b$aviso, collapse = ", "), " en el nuevo")
  )
  list(
    a = con_a$x, b = con_b$x,
    aviso = if (length(avisos)) paste0(
      "Se suman, para leer los dos perfiles con la misma regla, los centinelas que ",
      "uno no cont\u00f3 por ser un valor m\u00e1s de la columna: ",
      paste(avisos, collapse = "; "), "."
    )
  )
}

# Los hallazgos que esa regla decide, en la forma de `.politicas_cortes_deriva()`:
# `faltantes_disfrazados`; `casi_clave`, que no cuenta lo que falta; y `faltantes` solo
# si esos centinelas lo hacen cruzar uno de sus umbrales. Medido con la regla y sin ella sobre
# las mismas tablas: no mueve otro.
.politicas_vecinos_deriva <- function(anterior, actual, mapa_a, mapa_b, comunes) {
  perfiles <- list(anterior, actual)
  if (!any(vapply(perfiles, function(p) {
    NROW(p$meta[["centinelas_con_vecinos", exact = TRUE]]) > 0L
  }, logical(1L)))) return(list())
  mapas <- list(mapa_a, mapa_b)
  salida <- lapply(comunes, function(clave) {
    lados <- lapply(1:2, function(k) {
      lugar <- match(clave, mapas[[k]]$clave)
      nombre <- mapas[[k]]$original[[lugar]]
      fila <- as.list(perfiles[[k]]$columnas[mapas[[k]]$indice[[lugar]], ])
      list(
        nombre = nombre, fila = fila,
        propios = .centinelas_con_vecinos_deriva(perfiles[[k]]$meta, nombre),
        conto = .valor_columna_deriva(fila, "n_faltantes_disfrazados") > 0,
        umbrales = suppressWarnings(as.numeric(unlist(
          perfiles[[k]]$meta[c("umbral_faltantes_sospechoso", "umbral_faltantes_error")]
        )))
      )
    })
    faltan <- lapply(1:2, function(k) .centinelas_a_sumar_deriva(
      lados[[k]]$propios, lados[[3L - k]]$propios, lados[[3L - k]]$conto
    ))
    if (!any(lengths(faltan))) return(NULL)
    cruza <- any(vapply(1:2, function(k) {
      propio <- .valor_columna_deriva(lados[[k]]$fila, "prop_faltantes_totales")
      mas <- sum(faltan[[k]]) / .valor_columna_deriva(lados[[k]]$fila, "n_aplicables")
      umbrales <- lados[[k]]$umbrales
      length(faltan[[k]]) > 0L &&
        any((propio > umbrales) != (propio + mas > umbrales), na.rm = TRUE)
    }, logical(1L)))
    list(
      argumentos = "version", fila = NA_character_,
      tipos = c("faltantes_disfrazados", "casi_clave", if (cruza) "faltantes"),
      excepto = character(),
      columnas = .nombres_para_operar(c(lados[[1L]]$nombre, lados[[2L]]$nombre)),
      solo_hallazgos = TRUE,
      motivo = paste0(
        "uno de los dos perfiles no cuenta ",
        paste(unique(unlist(lapply(faltan, names))), collapse = ", "),
        " como faltante en esta columna, porque es un valor m\u00e1s de ella, y el ",
        "otro s\u00ed"
      )
    )
  })
  salida[!vapply(salida, is.null, logical(1L))]
}

# Si cambio la proporcion de faltantes de la tabla entre dos lados de
# `.faltantes_lado_deriva()`: las cotas de uno y otro no se tocan. Con las dos
# cifras contadas enteras, siempre. Si se tocan, pero los `NULL` que el motor conto
# enteros cambian al menos `umbral` y la cifra tambien, se afirma ese cambio
# (`solo_nulos`): puede ser que los disfrazados de antes se hayan vuelto `NULL`, y
# no es un `error`. `minimo`, lo menos que cambio, de donde sale la severidad.
.cambio_de_faltantes_deriva <- function(antes, ahora, umbral) {
  delta <- ahora$valor - antes$valor
  a <- antes$cotas
  b <- ahora$cotas
  # Una tabla sin filas no tiene proporcion, y no hay nada que acotar.
  if (anyNA(c(a, b, delta))) return(NULL)
  separadas <- if (isTRUE(delta > 0)) b[[1L]] - a[[2L]] else a[[1L]] - b[[2L]]
  exactas <- a[[1L]] == a[[2L]] && b[[1L]] == b[[2L]]
  # Un cambio que llega al umbral tiene que estar probado hasta ahi: la cifra de
  # las primeras filas no dice cuanto de lo que falta es de la tabla.
  alcanza <- separadas > 0 &&
    (!.alcanza_umbral_deriva(delta, umbral) || .alcanza_umbral_deriva(separadas, umbral))
  if (isTRUE(exactas) || isTRUE(alcanza)) {
    return(list(probado = TRUE, minimo = if (isTRUE(exactas)) abs(delta) else separadas,
                solo_nulos = FALSE, aviso = ""))
  }
  nulos <- ahora$nulos - antes$nulos
  if (isTRUE(is.finite(nulos)) && .alcanza_umbral_deriva(nulos, umbral) &&
      .alcanza_umbral_deriva(delta, umbral) && sign(nulos) == sign(delta)) {
    return(list(probado = TRUE, minimo = 0, solo_nulos = TRUE, aviso = paste(
      "Se comparan s\u00f3lo los `NULL`, que el motor cont\u00f3 en las dos tablas",
      "enteras: los disfrazados de una no se contaron."
    )))
  }
  leyo <- function(x, nombre) {
    paste0(
      "la entrega ", nombre, " puede tener ",
      .proporcion_entre_deriva(list(minimo = x[[1L]], maximo = min(1, x[[2L]])))
    )
  }
  list(probado = FALSE, minimo = 0, solo_nulos = FALSE, aviso = paste0(
    "los disfrazados de una de las dos tablas no se contaron enteros. Con lo que la",
    " muestra vio y lo que cont\u00f3 el motor, ", leyo(a, "anterior"), " y ",
    leyo(b, "nueva"), ".", .texto_nulos_exactos_deriva(antes$nulos, ahora$nulos)
  ))
}

# Lo que si se sabe cuando no se afirma un cambio de faltantes: la proporcion de
# `NULL`, si el motor la conto sobre la tabla entera en los dos lados. Medido: con
# 2 puntos mas de `NULL` en cinco columnas, la fila solo decia que no se sabia.
# Vacio si falta la de alguno. Dos proporciones distintas no salen iguales por el
# redondeo.
.texto_nulos_exactos_deriva <- function(antes, ahora) {
  if (!isTRUE(is.finite(antes)) || !isTRUE(is.finite(ahora))) return("")
  for (cifras in c(4L, 6L, 8L, 12L)) {
    texto <- vapply(
      c(antes, ahora), .formatear_decimal_publicado, character(1L), cifras
    )
    if (antes == ahora || texto[[1L]] != texto[[2L]]) break
  }
  paste0(
    " Los `NULL` s\u00ed se compararon, porque el motor los cont\u00f3 en las dos tablas",
    " enteras: ",
    if (antes == ahora) paste0("son la misma proporci\u00f3n (", texto[[1L]], ").") else {
      paste0("pasaron de ", texto[[1L]], " a ", texto[[2L]], ".")
    }
  )
}
