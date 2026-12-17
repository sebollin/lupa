# La trazabilidad tiene dos ejes que no se pisan: `estado` dice si se pudo
# localizar y hasta donde, y `localizador` dice CON QUE se localiza. Una
# trazabilidad puede ser al mismo tiempo por clave y truncada; meter las dos
# cosas en un solo campo perderia informacion.
# El limite de filas que se publica: entero mientras quepa, y el mismo numero
# como doble pasado 2^31 - 1. `as.integer()` lo volvia `NA` con un aviso por
# traza: `max_filas_huerfanas = 2^31 + 1` publicaba `limite = NA`.
.limite_trazabilidad <- function(limite) {
  if (is.infinite(limite) || limite > .Machine$integer.max) {
    as.numeric(limite)
  } else {
    as.integer(limite)
  }
}

.trazabilidad_vacia <- function(estado = "no_disponible",
                                indices = integer(), total = NA_real_,
                                alcance = "no_evaluado", limite = 1000L,
                                claves = NULL) {
  indices <- as.integer(indices[!is.na(indices)])
  total <- if (length(total) && is.finite(total)) as.numeric(total) else NA_real_
  truncado <- estado %in% c("disponible", "truncada") &&
    is.finite(total) && length(indices) < total
  if (truncado) estado <- "truncada"
  hay_claves <- !is.null(claves) && is.data.frame(claves) && nrow(claves) > 0L
  list(
    estado = estado,
    localizador = if (hay_claves) {
      "clave_declarada"
    } else if (length(indices)) {
      "indice_fila"
    } else {
      "ninguno"
    },
    indices_fila = indices,
    claves = if (hay_claves) claves else NULL,
    total = total,
    mostrados = length(indices),
    truncado = truncado,
    limite = .limite_trazabilidad(limite),
    alcance = alcance
  )
}

.trazabilidad_indices <- function(indices, alcance, limite = 1000L,
                                  clave = NULL, datos = NULL) {
  indices <- as.integer(indices[!is.na(indices)])
  total <- length(indices)
  mostrados <- utils::head(indices, limite)
  .trazabilidad_vacia(
    # Las dos ramas de este `if` devolvian "disponible", que es un resto de una
    # correccion: con cero indices el objeto decia `estado = "disponible"` y a la
    # vez `localizador = "ninguno"` y `mostrados = 0`, o sea prometia una
    # localizacion que no existe. Un consumidor que mire `estado` para decidir si
    # puede ubicar filas decidia mal.
    #
    # La rama vacia va a `no_disponible`, que es el valor por omision de
    # `.trazabilidad_vacia()` y el que `.limitar_trazabilidad()` ya sabe saltear.
    estado = if (total) "disponible" else "no_disponible",
    indices = mostrados,
    # Y por la misma razon el total de esa rama es `NA`, no cero: una traza
    # `no_disponible` no conoce cuantas filas hay -por eso no esta disponible-, y
    # publicar `total = 0` al lado de un hallazgo con filas afectadas afirmaba
    # un conteo que nadie hizo. Es el valor por omision de
    # `.trazabilidad_vacia()`.
    total = if (total) total else NA_real_,
    alcance = alcance, limite = limite,
    claves = .claves_de_filas(datos, clave, mostrados)
  )
}

.limitar_trazabilidad <- function(trazabilidad, limite = 1000L,
                                  clave = NULL, datos = NULL) {
  if (!is.list(trazabilidad) ||
      identical(trazabilidad$estado, "no_disponible")) {
    return(trazabilidad)
  }
  indices <- as.integer(trazabilidad$indices_fila)
  indices <- indices[!is.na(indices)]
  trazabilidad$limite <- .limite_trazabilidad(limite)
  trazabilidad$indices_fila <- utils::head(indices, limite)
  trazabilidad$mostrados <- length(trazabilidad$indices_fila)
  trazabilidad$truncado <- is.finite(trazabilidad$total) &&
    trazabilidad$mostrados < trazabilidad$total
  if (length(trazabilidad$n_filas_formas_variantes) == 1L &&
      is.finite(trazabilidad$n_filas_formas_variantes)) {
    trazabilidad$mostrados_formas_variantes <- min(
      trazabilidad$mostrados, trazabilidad$n_filas_formas_variantes
    )
    trazabilidad$mostrados_formas_dominantes <- max(
      0L, trazabilidad$mostrados - trazabilidad$mostrados_formas_variantes
    )
  }
  trazabilidad$estado <- if (trazabilidad$truncado) {
    "truncada"
  } else {
    "disponible"
  }
  if (!is.null(clave)) {
    trazabilidad$claves <- .claves_de_filas(
      datos, clave, trazabilidad$indices_fila
    )
  }
  hay_claves <- !is.null(trazabilidad$claves) &&
    is.data.frame(trazabilidad$claves) && nrow(trazabilidad$claves) > 0L
  trazabilidad$localizador <- if (hay_claves) {
    "clave_declarada"
  } else if (length(trazabilidad$indices_fila)) {
    "indice_fila"
  } else {
    "ninguno"
  }
  trazabilidad
}

# Las claves se devuelven como data frame: una fila por indice mostrado y una
# columna por componente de la clave. Concatenarlas perderia los tipos y haria
# ambigua una clave compuesta cuyos valores contengan el separador.
.claves_de_filas <- function(datos, clave, indices) {
  if (is.null(clave) || !length(clave) || is.null(datos)) return(NULL)
  if (!length(indices)) return(NULL)
  indices_columnas <- .indice_nombre(clave, names(datos))
  faltantes <- clave[is.na(indices_columnas)]
  if (length(faltantes)) return(NULL)
  salida <- .seleccionar_columnas(
    datos, names(datos)[indices_columnas], filas = indices
  )
  rownames(salida) <- NULL
  salida
}

# Un `double` subnormal -0 < |x| < 2,2e-308- no es una medicion. Sale de
# reinterpretar un patron de bits o de un desbordamiento por defecto, y en los
# dos casos el numero que se publica no significa nada.
#
# El caso que lo motivo, medido con DBI y sin lupa de por medio: el controlador
# de duckdb escribe una columna `integer64` como DOUBLE reinterpretando los
# bits, y `SELECT min(big), max(big)` devuelve 1,06e-314 y 2,47e-314 donde los
# datos eran 2147483648 y 5000000000. La misma tabla en SQLite sale intacta. La
# basura queda EN LA BASE, asi que perfilar_dbi() la describe fielmente y el
# resumen SQL coincide con la muestra: no hay divergencia que declarar y el
# absurdo se publica como un dato calculado.
#
# El riesgo de falso positivo se midio sobre datos administrativos: 140 columnas
# numericas de 17 archivos reales, cero subnormales, y el valor no nulo mas
# chico de todo el banco es 0,001 -unas 4,5e304 veces el umbral-.
#
# Pero ESE BANCO NO ES TODO EL MUNDO, y la primera version de este comentario
# decia "no hay dato real cerca de esta frontera", que es falso: `2^-1050` da
# 8,3e-317, y un calculo que desborda por defecto es una magnitud real. Por
# eso la severidad es `sospechoso` y no `error`, y el texto dice que no es
# concluyente. El hallazgo publica un hecho medido -hay valores subnormales- y
# no un veredicto sobre su origen.
.n_subnormales <- function(x) {
  # `oldClass(x)` en vez de una lista de clases: `Date`, `POSIXct`, `difftime`,
  # `integer64`, `units` y `hms` son todos `double` por debajo, y `abs()` no
  # esta definido para varios de ellos. Enumerar las clases a mano deja afuera
  # la proxima; exigir que no haya clase las cubre a todas y deja pasar
  # exactamente lo que esta senal describe: una columna numerica pelada.
  if (!is.double(x) || !is.null(oldClass(x))) return(0L)
  valores <- x[!is.na(x)]
  if (!length(valores)) return(0L)
  as.integer(sum(
    is.finite(valores) & valores != 0 & abs(valores) < .Machine$double.xmin
  ))
}

.nuevo_hallazgo <- function(columna, tipo, severidad, descripcion,
                            evidencia, sugerencia, n_evaluados = NA_real_,
                            n_afectados = NA_real_, unidad_conteo = NA_character_,
                            estado_reparacion = NA_character_) {
  # Una fila por elemento de `columna` y `evidencia`: un detector que informa
  # muchos casos del mismo tipo los arma de una vez (ver `columnas_duplicadas`
  # en `.construir_hallazgos()`, un hallazgo por grupo). Cada fila lleva su
  # propia traza vacia.
  n_filas <- max(length(columna), length(evidencia), 1L)
  data.frame(
    columna = columna,
    tipo_hallazgo = tipo,
    severidad = severidad,
    descripcion = descripcion,
    evidencia = evidencia,
    sugerencia = sugerencia,
    n_evaluados = as.numeric(n_evaluados),
    n_afectados = as.numeric(n_afectados),
    unidad_conteo = as.character(unidad_conteo),
    estado_reparacion = as.character(estado_reparacion),
    trazabilidad = I(rep(list(.trazabilidad_vacia()), n_filas)),
    stringsAsFactors = FALSE
  )
}

# La tasa de valores distintos sola no alcanza: con dos valores en tres filas da
# 0,67 y supera cualquier umbral razonable, aunque una columna de dos valores no
# puede tener cardinalidad alta. Por debajo de este numero de valores distintos
# la columna es una categoria, se mire como se mire, y eso es una conclusion
# medida y no una falta de medicion.
.min_distintos_alta_cardinalidad <- 10L

# Un identificador o un codigo no son magnitudes, y hay pruebas que solo
# describen magnitudes: Benford supone un proceso multiplicativo, y los limites
# de Tukey suponen una distribucion. Que un codigo quede lejos de la mediana es
# cierto y no significa nada.
#
# Dos senales, y hacen falta las dos. La primera es la DENSIDAD: una numeracion
# ocupa un tramo compacto de los enteros -`MotId` cubre el 69 % de los que hay
# entre su minimo y su maximo- y una magnitud se reparte por varios ordenes
# -0,005 % para montos entre 9 y 9.999.999-. La unicidad no sirve para esto,
# porque un monto tambien es casi unico.
#
# La segunda es la AUSENCIA DE UN SALTO DE ESCALA. La densidad sola no alcanza:
# un valor fuera de escala de hasta el doble del maximo no la baja lo
# suficiente, asi que quedaban tapados justo los casos que hay que ver. Un `120`
# entre edades de 18 a 70 deja la densidad en 0,52 y el hallazgo se perdia; un
# `2000` detras de 1..1000 la deja en 0,5005 y tambien. Lo que si los delata es
# el hueco que abren: 50 y 1.000 donde el tipico es 1.
#
# Medido sobre un banco de quince columnas con la respuesta conocida -seis
# numeraciones reales y nueve magnitudes con un dato malo dentro-, cruzar las dos
# senales acierta catorce y **no calla ningun dato malo real**. La densidad sola
# acertaba once y callaba dos. Su unico error es hablar de mas sobre un
# identificador disperso, que es el lado barato de equivocarse.
#
# **No se apaga: se declara.** Lo que dejo de decirse queda en
# `cobertura_diagnosticos` con el motivo medido.
.MIN_DENSIDAD_NUMERACION <- 0.5

# Con menos de cinco valores distintos una densidad alta no dice nada. Estaba en
# veinte y era un salto arbitrario: un codigo de diecinueve valores recibia el
# falso positivo y el mismo codigo con un valor mas no lo recibia.
.MIN_DISTINTOS_NUMERACION <- 5L

# La unicidad a partir de la cual una columna se lee como identificador: es el
# mismo 0,9 que exige el tipo inferido `identificador` en `tipos.R`. La usan el
# texto de `posible_identificador` y la regla de numeracion de abajo, que explica
# por que la densidad sola no alcanza.
.MIN_TASA_DISTINTOS_IDENTIFICADOR <- 0.9

# **La densidad sola dependia del numero de filas.** Mide cuantos enteros DISTINTOS
# ocupan el rango y no mira cuanto se repite cada uno, y una magnitud entera
# acotada termina ocupando todos los enteros de su rango si hay filas
# suficientes. Medido sobre `floor(10^runif(n, 0, 4))` -Benford por
# construccion-: densidad 0,094 con 2.000 filas, 0,444 con 20.000 y 0,97 con
# 200.000, donde la guarda la daba por "secuencia correlativa" con cada valor
# repetido unas veinte veces. Con un 20 % de montos fabricados en 5000..5999
# callaba un chi cuadrado de 93.078. Es el mismo defecto por el que se retiro el
# criterio de unicidad (abajo): el veredicto cambiaba con las filas y callaba
# magnitudes reales. Y no era solo Benford: la misma densidad decidia
# `posible_identificador` -una edad de 18 a 90 con 20.000 filas salia "codigo
# de catalogo, no una magnitud"- y las guardas de Tukey, de centinelas y de
# patrones.
#
# Lo que una numeracion tiene y una magnitud que lleno su rango no, es que sus
# valores no se repiten. La condicion es una conjuncion -densa Y casi sin
# repetir-, la que ya describe `perfilar_por()`, y no depende de `n`: sorteando
# con reposicion, la densidad solo llega a 0,5 cuando ya hay un 28 % de filas
# repetidas (la cota es la del sorteo uniforme, `(1 - exp(-t)) / t` en
# `t = log 2`: 0,72 de unicidad), asi que las dos condiciones no se cumplen
# juntas con ningun tamano. Medido sobre cinco distribuciones y ocho tamanos, de
# 300 a 200.000 filas: la unicidad mas alta entre las columnas densas fue 0,659.
# Un correlativo de verdad -`1:n`, con o sin huecos- tiene unicidad 1 con
# cualquier `n`.
#
# No es el criterio retirado de abajo: aquel reconocia una clave POR su
# unicidad, y callaba las magnitudes unicas por mecanismo. Aca la unicidad es una
# condicion mas, y solo puede quitarle a una columna el trato de numeracion,
# nunca darselo.
#
# Un solo valor que concentra filas -un centinela, un codigo por omision- no es
# que la numeracion se repita: se descuenta el excedente de la moda.
# `c(1:2000, rep(500, 500))` sigue siendo una numeracion con un valor
# concentrado, como fija `test-N76`. Descontar un valor no abre la ventana: en
# las mismas 40 columnas sorteadas, mas otras ocho con un tercio de las filas en
# un solo valor, la unicidad sin el excedente de la moda llego a 0,662 entre las
# densas.
#
# El costo esta del lado barato: una numeracion que se repite -un codigo de
# catalogo, el identificador del hogar en una tabla de personas- no se distingue
# por su forma de una magnitud que lleno su rango, asi que ya no se trata como
# numeracion, y Benford, Tukey o la lista de centinelas pueden hablar de mas
# sobre ella. Es la misma eleccion que el paquete hizo con el identificador
# disperso.
#
# La regla se escribe una vez y cada sitio le pasa sus conteos: los valores
# distintos, los valores presentes y la frecuencia de la moda. Benford la llama
# con el vector crudo (`.numeracion_sin_repetir()`), `.resumen_secuencia_entera()`
# con sus frecuencias, y la guarda de la fila resumida con `n_distintos`,
# `tasa_distintos` y `frecuencia_moda`.
.numeracion_sin_repetir_conteos <- function(n_distintos, n_valores,
                                            frecuencia_moda) {
  conteos <- suppressWarnings(as.numeric(c(n_distintos, n_valores,
                                           frecuencia_moda)))
  if (length(conteos) != 3L || any(!is.finite(conteos)) ||
      conteos[[2L]] <= 0 || conteos[[3L]] < 1) {
    return(FALSE)
  }
  conteos[[1L]] / (conteos[[2L]] - conteos[[3L]] + 1) >=
    .MIN_TASA_DISTINTOS_IDENTIFICADOR
}

# **Se probo reconocer la clave dispersa por unicidad y se retiro.** El problema
# es real: sobre una clave repartida en un rango ancho se emite
# `desviacion_benford`, que afirma un problema de calidad sobre una columna que
# no tiene distribucion que analizar. Y la densidad no puede resolverlo, porque
# una clave de 1 a 2.300.000 tiene densidad 0,0043 -mas dispersa que un monto,
# que da 0,0096-: no hay umbral sobre ese eje que los separe.
#
# El criterio que se probo era "unicidad que el azar no explica": con `n` valores
# en `P` posiciones el azar produce del orden de `n^2/(2P)` coincidencias, y no
# tener ninguna cuando se esperaban muchas significa que algo las prohibe. Falla
# por dos motivos medidos:
#
# 1. **Depende de cuantas filas se cargaron, no de la columna.** El estadistico
#    crece con el cuadrado de `n`, asi que la misma clave de cedulas cambia de
#    veredicto al pasar las ~5.200 filas. Medido: un padron de 2.000 filas recibe
#    `desviacion_benford` y el mismo padron con 30.000 se reconoce bien. Eso es
#    una propiedad de la consulta, no del dato.
# 2. **Calla magnitudes reales.** Una lectura acumulada de medidor, un timestamp
#    en segundos, una coordenada UTM redondeada y un monto que solo se llena en
#    algunos expedientes son unicos por su mecanismo, no por ser claves. Sobre la
#    lectura de medidor con un valor absurdo adentro, el criterio se tragaba el
#    valor absurdo -y cuanto mas sutil el error, mas seguro se lo tragaba-.
#
# La regla del paquete es que una guarda solo entra si no calla nada real. Esta
# callaba, asi que no entra: se prefiere hablar de mas sobre un identificador
# disperso, que es el lado barato de equivocarse, y queda dicho arriba.

.parece_identificador_numerico <- function(fila) {
  # No alcanza con `entero`: por la puerta DBI casi todo llega como `doble`, y
  # varios lectores de CSV tambien. La densidad solo se mide cuando todos los
  # valores son enteros, asi que el tipo de almacenamiento no aporta nada.
  # `integer64` es la tercera forma de guardar lo mismo, y `.resumen_secuencia_entera()`
  # ya la mide: sin ella aca, `bit64::as.integer64(1:1000)` era numeracion solo
  # por la via de la secuencia densa, y con huecos no lo era.
  tipos_numericos <- c("entero", "doble", "integer64")
  numerico <- as.character(fila$tipo_inferido) %in% tipos_numericos ||
    as.character(fila$tipo_declarado) %in% tipos_numericos
  if (!isTRUE(numerico)) return(FALSE)
  # Densa no alcanza: una numeracion casi no repite valores, y una magnitud que
  # lleno su rango si. Es la regla de `.numeracion_sin_repetir_conteos()`, con
  # los conteos de la fila. Con un centinela adentro la moda es el centinela, y
  # descontar su excedente mira la numeracion sin el.
  if (!.numeracion_sin_repetir_conteos(
    fila$n_distintos, fila$n_aplicables - fila$n_faltantes,
    fila$frecuencia_moda
  )) {
    return(FALSE)
  }
  # La secuencia densa -`secuencia_entera_densa`, densidad 0,8 y veinte
  # distintos- con unicidad de 0,9 es el caso mas claro de numeracion, y es un
  # caso de esta regla, no otra regla: era `identificador_secuencial`, que
  # decidia `posible_identificador` y `tipo_declarado_distinto` por su cuenta.
  # Las dos guardas de forma de abajo no la descartan: con el tramo lleno en un
  # 80 %, un bloque de treinta numeros borrados abre un "salto de escala" (31
  # contra un hueco tipico de 1) y un centinela pegado al tramo hace sobresalir
  # la moda, pero ninguno de los dos puede quedar fuera de los limites de Tukey
  # y la columna sigue siendo la numeracion que era. Medido: sin esta linea,
  # `1:3159` con un bloque borrado perdia `posible_identificador` y recibia
  # `desviacion_benford`.
  if (isTRUE(fila$secuencia_entera_densa) &&
      isTRUE(is.finite(fila$tasa_distintos) &&
               fila$tasa_distintos >= .MIN_TASA_DISTINTOS_IDENTIFICADOR)) {
    return(TRUE)
  }
  # Un centinela adentro hunde la densidad y abre el salto: un identificador de
  # 1 a 4000 con quince `9999` pasaba de densidad 0,625 a 0,250 y dejaba de
  # reconocerse. Si sacando el centinela la columna es compacta, la numeracion
  # esta ahi y el centinela es lo que hay que informar aparte.
  densidad_limpia <- suppressWarnings(as.numeric(fila$densidad_sin_centinela))
  hay_centinela <- isTRUE(is.finite(densidad_limpia))
  if (hay_centinela) {
    distintos_limpios <- suppressWarnings(as.numeric(fila$n_distintos)) - 1
    return(
      isTRUE(densidad_limpia >= .MIN_DENSIDAD_NUMERACION) &&
        isTRUE(is.finite(distintos_limpios) &&
                 distintos_limpios >= .MIN_DISTINTOS_NUMERACION)
    )
  }
  if (isTRUE(fila$salto_de_escala_secuencia_entera)) return(FALSE)
  # Una numeracion limpia reparte: ningun valor sobresale del resto. Si uno
  # sobresale, la columna no es una numeracion aunque cubra su rango, y la
  # guarda de centinelas tiene que seguir mirandola.
  if (isTRUE(fila$moda_sobresale_secuencia_entera)) return(FALSE)
  densidad <- suppressWarnings(as.numeric(fila$densidad_secuencia_entera))
  distintos <- suppressWarnings(as.numeric(fila$n_distintos))
  isTRUE(is.finite(densidad) && densidad >= .MIN_DENSIDAD_NUMERACION) &&
    isTRUE(is.finite(distintos) && distintos >= .MIN_DISTINTOS_NUMERACION)
}

# **Una sola respuesta a "es una numeracion?"** La contestaban cuatro reglas
# dentro del mismo perfil, y no coincidian: `secuencia_entera_densa` (densidad
# 0,8 y veinte distintos), su variante unica `identificador_secuencial` (que
# apagaba `tipo_declarado_distinto`), `.parece_identificador_numerico()` (densidad
# 0,5, cinco distintos, sin salto de escala, que apaga Tukey) y la condicion de
# `posible_identificador`, que aceptaba cualquiera de ellas. Medido sobre
# `as.character(sample(1:4557, 3159))`, densidad 0,693: el perfil la llamaba
# identificador, proponia convertirla a numero y le marcaba `patron_raro` por
# los valores de una cifra, que en una numeracion que arranca en 1 son su
# comienzo y no un desvio. La misma columna sin huecos recibia solo el primero.
#
# Ahora decide `.parece_identificador_numerico()`, con sus guardas de cantidad y
# de tipo, y esa respuesta (`numeracion`) es la que leen `posible_identificador`,
# la exclusion de la conversion en `tipo_declarado_distinto` y los desvios de
# `patron_raro` (`.perfilar_columna()`). `secuencia_entera_densa` sigue
# publicada como medicion de cobertura del tramo, sin decidir si la columna es
# un identificador; la numeracion densa y casi unica -lo que era
# `identificador_secuencial`- es un caso de la numeracion, no una regla aparte,
# y la evidencia de `posible_identificador` lo publica con
# `secuencia_entera_densa=TRUE`.
#
# `posible_identificador` tiene ademas la otra puerta, que no es una numeracion:
# el texto con forma de identificador -ceros a la izquierda, letras y digitos-
# que `tipos.R` infiere como `identificador` con la misma unicidad de 0,9.
.decision_identificador_numerico <- function(fila) {
  numeracion <- .parece_identificador_numerico(fila)
  n_validos <- suppressWarnings(as.numeric(
    fila$n_aplicables - fila$n_faltantes
  ))
  forma_identificador <-
    identical(as.character(fila$tipo_inferido), "identificador") &&
    isTRUE(is.finite(fila$tasa_distintos) &&
             fila$tasa_distintos >= .MIN_TASA_DISTINTOS_IDENTIFICADOR)
  list(
    parece = numeracion,
    posible = isTRUE(n_validos > 1) && (numeracion || forma_identificador)
  )
}

# Un identificador con ausentes: ver el llamado en `.hallazgos_columnas()`.
.MIN_VALIDOS_IDENTIFICADOR_CON_AUSENTES <- 20L
.MAX_PROPORCION_AUSENTES_IDENTIFICADOR <- 0.10

# La columna con lo que esta fuera del universo aplicable declarado como `NA`:
# lo que no pertenece al universo no se cuenta ni se acusa.
.columna_en_el_universo <- function(x, aplicable) {
  if (is.null(aplicable) || !is.atomic(x) || is.list(x) ||
      length(aplicable) != length(x) || all(aplicable, na.rm = TRUE)) {
    return(x)
  }
  x[!as.logical(aplicable)] <- NA
  x
}

# Palabras que convierten un nombre de clave en una magnitud o en una
# numeracion: `id_peso` es un peso e `id_secuencia` es la numeracion de la
# tabla, no una clave. Se comparan como tokens completos del nombre. Las
# palabras de dinero salen de la lista unica `.PALABRAS_DE_IMPORTE`, para no
# mantener una segunda copia que se desincronice.
.PALABRAS_MAGNITUD_IDENTIFICADOR <- c(
  .PALABRAS_DE_IMPORTE,
  "peso", "pesos", "ratio",
  "ventas", "venta", "hijos", "hijo",
  "ingreso", "ingresos", "puntaje", "puntajes",
  "precio", "precios", "valor", "valores",
  "promedio", "promedios", "suma", "sumas", "conteo", "conteos",
  "numeracion", "numeraciones", "secuencia", "secuencias",
  "correlativo", "correlativos", "consecutivo", "consecutivos",
  "edad", "edades", "distancia", "distancias", "duracion", "duraciones",
  "tiempo", "tiempos", "temperatura", "temperaturas", "altura", "alturas",
  "ancho", "anchos", "largo", "largos", "nota", "notas", "score", "scores",
  "amount", "amounts", "price", "prices", "weight", "weights", "sales",
  "children", "order", "orders", "count", "counts", "sum", "quantity",
  "quantities", "income", "incomes", "value", "values", "balance",
  "balances", "age", "ages", "distance", "distances", "duration",
  "durations", "time", "times", "temperature", "temperatures", "height",
  "heights", "width", "widths", "length", "lengths"
)

# Palabras que piden un numero de algo. Seguidas de un sustantivo en plural
# nombran un conteo (`num_votos`, `number_of_items`); seguidas de uno en
# singular, o precedidas por el sustantivo (`order_number`), nombran un
# identificador. Es la unica diferencia que separa `num_votos` de
# `num_documento`, y se mide sobre el nombre, no sobre los valores.
.PALABRAS_NUMERO_NOMBRE <- c("num", "numero", "nro", "number")

# En castellano "numero de orden" es ambiguo: puede ser una posicion en una
# lista o un pedido. Ante la ambiguedad el paquete no afirma, asi que cualquier
# nombre con el token `orden` queda del lado que no se acusa. El ingles
# `order_number` si nombra un pedido y sigue del lado de las claves.
.PALABRAS_ORDEN_AMBIGUAS <- c("orden", "ordenes")

# Conectores que no cambian de que habla el numero: `numero_de_hijos` y
# `number_of_items` cuentan lo mismo que `num_hijos` y `num_items`.
.CONECTORES_NUMERO_NOMBRE <- c(
  "de", "del", "of", "the", "la", "el", "los", "las", "y", "and"
)

# Singulares que terminan en `s` y que la terminacion sola confundiria con un
# plural. Los plurales regulares del castellano y del ingles terminan en `s`;
# un nombre como `status_number` o `numero_mes` no es un conteo.
.SINGULARES_TERMINADOS_EN_S <- c(
  "mes", "pais", "autobus", "compas", "atlas", "virus", "caos", "gas",
  "lunes", "martes", "miercoles", "jueves", "viernes",
  "status", "analysis", "basis", "series", "species", "address", "class"
)

.es_plural_numero_nombre <- function(token) {
  if (!nzchar(token) || token %in% .SINGULARES_TERMINADOS_EN_S) return(FALSE)
  grepl("[^s]s$", token, perl = TRUE, useBytes = TRUE)
}

# Lo que el nombre con un numero de algo decide, o `NA` si no trae esa forma:
# `TRUE` identificador, `FALSE` conteo. Se mira el sustantivo que acompana al
# numero -el siguiente, saltando conectores, o el anterior cuando el numero
# cierra el nombre-. Un plural es un conteo; un singular es un identificador,
# como `num_documento` y `order_number`. La ambiguedad de `orden` se resuelve
# antes, en `.nombre_es_identificador_numerico()`.
.veredicto_numero_nombre <- function(tokens) {
  posiciones <- which(tokens %in% .PALABRAS_NUMERO_NOMBRE)
  if (!length(posiciones)) return(NA)
  for (i in posiciones) {
    posteriores <- if (i < length(tokens)) tokens[(i + 1L):length(tokens)]
    if (!length(posteriores) ||
        all(posteriores %in% .CONECTORES_NUMERO_NOMBRE)) {
      j <- i - 1L
      while (j >= 1L && tokens[[j]] %in% .CONECTORES_NUMERO_NOMBRE) {
        j <- j - 1L
      }
      if (j >= 1L) {
        return(!.es_plural_numero_nombre(tokens[[j]]))
      }
    } else {
      j <- i + 1L
      while (j <= length(tokens) && tokens[[j]] %in% .CONECTORES_NUMERO_NOMBRE) {
        j <- j + 1L
      }
      if (j <= length(tokens)) {
        return(!.es_plural_numero_nombre(tokens[[j]]))
      }
    }
  }
  NA
}

# Un nombre de columna que se lee como identificador por palabra completa: el
# token `id` aparece como token, no dentro de `valid` o `paid`, y no lo
# acompania una magnitud. `id_cliente` y `codigo_postal` si; `id_peso` y
# `documento_monto` no. Un numero de algo decide antes que la lista de
# palabras: `num_votos` cuenta votos y `num_documento` identifica. La palabra
# `orden` es ambigua y se decide antes que el numero: `nro_orden` no se acusa.
.nombre_es_identificador_numerico <- function(nombre) {
  tokens <- .dominio_tokens(nombre)
  if (!length(tokens)) return(FALSE)
  if (any(tokens %in% .PALABRAS_ORDEN_AMBIGUAS)) return(FALSE)
  veredicto <- .veredicto_numero_nombre(tokens)
  if (identical(veredicto, FALSE)) return(FALSE)
  if (identical(veredicto, TRUE)) return(TRUE)
  if (any(tokens %in% .PALABRAS_MAGNITUD_IDENTIFICADOR)) return(FALSE)
  any(tokens %in% .NOMBRES_CLAVE_PROBABLE)
}

# Un identificador numerico con ausentes es una columna entera cuyo nombre se
# lee como clave, con todos sus valores presentes distintos y pocos ausentes.
# No importa donde empiece ni si sus valores son una numeracion: una clave
# autoincremental `1..n` con faltantes es justamente lo que hay que informar,
# y una numeracion que no es clave la deja afuera el nombre (`conteo`,
# `id_secuencia`), no el maximo. Asi lo decide `.nombre_es_identificador_numerico()`.
.es_identificador_numerico <- function(x, fila, aplicable, nombre) {
  tipo <- as.character(fila$tipo_inferido)
  if (length(tipo) != 1L ||
      !tipo %in% c("entero", "doble", "integer64")) {
    return(FALSE)
  }
  if (length(nombre) != 1L || is.na(nombre) || !nzchar(nombre) ||
      !.nombre_es_identificador_numerico(nombre)) {
    return(FALSE)
  }
  en_universo <- if (!is.null(aplicable) && length(aplicable) == length(x)) {
    as.logical(aplicable)
  } else rep(TRUE, length(x))
  presentes <- x[!is.na(x) & en_universo]
  if (!length(presentes)) return(FALSE)
  numericos <- suppressWarnings(as.numeric(presentes))
  !any(!is.finite(numericos)) && !any(numericos != trunc(numericos))
}

.identificador_con_ausentes <- function(x, fila, aplicable = NULL,
                                        nombre = NULL) {
  n_filas <- suppressWarnings(as.numeric(fila$n_aplicables))
  n_ausentes <- suppressWarnings(as.numeric(fila$n_faltantes))
  distintos <- suppressWarnings(as.numeric(fila$n_distintos))
  if (length(n_filas) != 1L || length(n_ausentes) != 1L ||
      length(distintos) != 1L ||
      !isTRUE(is.finite(n_filas) && is.finite(n_ausentes) &&
                is.finite(distintos)) ||
      n_ausentes < 1 || n_ausentes > .MAX_PROPORCION_AUSENTES_IDENTIFICADOR * n_filas) {
    return(NULL)
  }
  n_validos <- n_filas - n_ausentes
  if (n_validos < .MIN_VALIDOS_IDENTIFICADOR_CON_AUSENTES ||
      distintos != n_validos || is.list(x) || .es_columna_compuesta(x)) {
    return(NULL)
  }
  en_universo <- if (!is.null(aplicable) && length(aplicable) == length(x)) {
    as.logical(aplicable)
  } else rep(TRUE, length(x))
  indices <- which(is.na(x) & en_universo)
  # Si el conteo del resumen y el de la columna no coinciden no se afirma nada.
  if (length(indices) != n_ausentes) return(NULL)
  # La unicidad se mide como el resto del perfil: sin espacios de borde ni
  # diferencia de mayusculas. Un blanco o `K1 ` junto a `K1` no son valores
  # distintos, y un blanco no es un valor presente.
  if (is.character(x) || is.factor(x)) {
    presentes <- as.character(x)[!is.na(x) & en_universo]
    plegados <- .minusculas_para_comparar(presentes)
    if (anyNA(plegados) || any(!nzchar(plegados)) ||
        length(unique(plegados)) != length(plegados)) {
      return(NULL)
    }
  } else if (!.es_identificador_numerico(x, fila, aplicable, nombre)) {
    return(NULL)
  }
  list(
    n_filas = n_filas, n_ausentes = n_ausentes, n_validos = n_validos,
    indices = indices
  )
}

.cobertura_diagnosticos_vacia <- function() {
  data.frame(
    diagnostico = character(), columna = character(), motivo = character(),
    como_resolverlo = character(), dependencia = character(),
    columnas = I(list()),
    stringsAsFactors = FALSE
  )
}

.patrones_raros_recortados <- function(patrones) {
  raros_trazabilidad <- attr(
    patrones, "patrones_raros_trazabilidad", exact = TRUE
  )
  n_raros_trazabilidad <- attr(
    patrones, "n_patrones_raros_trazabilidad", exact = TRUE
  )
  if (is.character(raros_trazabilidad) &&
      length(n_raros_trazabilidad) == 1L &&
      is.finite(n_raros_trazabilidad)) {
    return(length(raros_trazabilidad) < n_raros_trazabilidad)
  }
  resumen <- attr(patrones, "resumen_patrones", exact = TRUE)
  if (is.null(resumen) || !is.data.frame(resumen)) return(FALSE)
  n_raros <- attr(patrones, "n_patrones_raros", exact = TRUE)
  if (length(n_raros) == 1L && is.finite(n_raros)) {
    return(n_raros > max(0L, nrow(resumen) - 1L))
  }
  # Without the count, exhaustiveness cannot be established safely.
  TRUE
}

.alcance_patron_raro <- function(patrones) {
  parcial <- isTRUE(.patrones_raros_recortados(patrones))
  muestreado <- isTRUE(attr(patrones, "muestreado", exact = TRUE))
  if (parcial && muestreado) {
    "muestra_patrones+patrones_parciales"
  } else if (parcial) {
    "patrones_parciales"
  } else if (muestreado) {
    "muestra_patrones"
  } else {
    "completo"
  }
}

# El largo de un codigo. El patron de forma de `patron_raro` junta las corridas
# de digitos -`9+`-, asi que `00123` y `123` son el MISMO patron y ninguna regla
# de forma ve que a un codigo se le perdieron los ceros de la izquierda -lo que
# pasa al abrir la columna como numero y volver a guardarla-. Esta mide el largo
# de la corrida de digitos, por grupo de prefijo y sufijo (`AB-`, `CD-`): cada
# prefijo puede tener su propio ancho.
#
# Para no acusar a una columna sana exige tres cosas, las tres medidas:
# - la columna es un codigo: al menos el 80 % de sus valores son un prefijo corto
#   sin digitos, UNA corrida de digitos y un sufijo corto -una fecha, un decimal
#   o una frase no lo son-;
# - el grupo tiene un largo dominante (al menos `.LARGO_CODIGO_MIN_DOMINANTE` de
#   sus valores) y el codigo es RELLENADO: algun valor de ese largo empieza con
#   cero. Sin eso, un numero de 1 a 99999 escrito sin relleno tiene valores de
#   todos los largos y ninguno esta mal;
# - un valor esta mal si tiene MENOS digitos que el dominante. Uno con mas puede
#   ser un codigo que desbordo su ancho, y no se acusa.
.LARGO_CODIGO_MIN_VALORES <- 10L
.LARGO_CODIGO_MIN_DOMINANTE <- 0.8
.LARGO_CODIGO_MIN_FORMA <- 0.8
# El relleno se sostiene con evidencia propia: al menos tres valores del largo
# dominante con cero a la izquierda y no menos del 2 % de ellos. Un solo valor
# no distingue un codigo rellenado de uno que casualmente empieza con cero.
.LARGO_CODIGO_MIN_RELLENO <- 0.02

# Un valor corto solo es un cero perdido si, rellenado con ceros hasta el largo
# dominante, su principio es uno que los valores dominantes tienen: pertenece.
# Un fijo de ocho cifras `21234567` rellenado es `021234567`, y los celulares
# dominantes empiezan todos con `09`: no hay un `02` entre ellos, asi que ese
# fijo no perdio nada. Un `00598...` de trece cifras contra un fijo de ocho pide
# cinco ceros seguidos que ningun dominante tiene. Un departamento `7` es `07` y
# `07` esta entre los `01`..`09`. Se mide posicion por posicion, no por el
# prefijo entero -un codigo de cinco cifras al azar casi nunca repite el prefijo
# `001`-: cada posicion de relleno tiene que ser un cero en al menos el 1 % de
# los dominantes (y dos), y la cifra con que empieza el valor corto tiene que
# aparecer en la posicion siguiente con esa misma frecuencia.
.LARGO_CODIGO_MIN_APARICION <- 0.01

.cortos_con_relleno_posible <- function(digitos_dominantes, digitos_cortos,
                                        dominante) {
  minimo <- max(2L, ceiling(.LARGO_CODIGO_MIN_APARICION * length(digitos_dominantes)))
  cifras <- lapply(seq_len(dominante), function(j) substr(digitos_dominantes, j, j))
  ceros <- vapply(cifras, function(v) sum(v == "0"), numeric(1L))
  z <- dominante - nchar(digitos_cortos, type = "bytes")
  inicial <- substr(digitos_cortos, 1L, 1L)
  clave <- paste(z, inicial)
  veredicto <- vapply(unique(clave), function(k) {
    parte <- strsplit(k, " ", fixed = TRUE)[[1L]]
    zk <- as.integer(parte[[1L]])
    all(ceros[seq_len(zk)] >= minimo) &&
      sum(cifras[[zk + 1L]] == parte[[2L]]) >= minimo
  }, logical(1L))
  unname(veredicto[clave])
}

.largo_codigo_inconsistente <- function(x) {
  if (!(is.character(x) || is.factor(x))) return(NULL)
  valores <- tryCatch(as.character(x), error = function(e) NULL)
  if (is.null(valores)) return(NULL)
  posiciones <- which(!is.na(valores) & nzchar(valores))
  if (length(posiciones) < .LARGO_CODIGO_MIN_VALORES) return(NULL)
  patron_forma <- "^[^0-9]{0,6}[0-9]+[^0-9]{0,3}$"
  # Una muestra pareja descarta rapido las columnas que no son codigos -casi
  # todas las de texto-, sin recortar ni medir la columna entera.
  if (length(posiciones) > 2000L) {
    paso <- posiciones[unique(round(seq(1, length(posiciones), length.out = 2000L)))]
    if (mean(grepl(patron_forma, .recortar_bytes(valores[paso]), perl = TRUE,
                   useBytes = TRUE)) < 0.5 * .LARGO_CODIGO_MIN_FORMA) {
      return(NULL)
    }
  }
  texto <- .recortar_bytes(valores[posiciones])
  # Si todos miden lo mismo, los de un mismo prefijo y sufijo tienen las mismas
  # cifras: no hay uno corto.
  bytes <- nchar(texto, type = "bytes")
  if (all(bytes == bytes[[1L]])) return(NULL)
  forma <- grepl(patron_forma, texto, perl = TRUE, useBytes = TRUE)
  if (mean(forma) < .LARGO_CODIGO_MIN_FORMA) return(NULL)
  posiciones <- posiciones[forma]
  texto <- texto[forma]
  prefijo <- sub("[0-9].*$", "", texto, perl = TRUE, useBytes = TRUE)
  sufijo <- sub("^.*[0-9]", "", texto, perl = TRUE, useBytes = TRUE)
  digitos <- gsub("[^0-9]", "", texto, perl = TRUE, useBytes = TRUE)
  largo <- nchar(digitos, type = "bytes")
  con_cero <- largo >= 2L & startsWith(digitos, "0")
  grupo <- paste(prefijo, sufijo, sep = "\r")
  afectados <- integer()
  evaluados <- 0L
  detalle <- NULL
  cortos_largos <- integer()
  for (g in unique(grupo)) {
    en_grupo <- which(grupo == g)
    if (length(en_grupo) < .LARGO_CODIGO_MIN_VALORES) next
    cuenta <- table(largo[en_grupo])
    dominante <- max(as.integer(names(cuenta)[cuenta == max(cuenta)]))
    if (dominante < 2L ||
        max(cuenta) / length(en_grupo) < .LARGO_CODIGO_MIN_DOMINANTE) next
    del_dominante <- en_grupo[largo[en_grupo] == dominante]
    n_cero <- sum(con_cero[del_dominante])
    if (n_cero < 3L || n_cero / length(del_dominante) < .LARGO_CODIGO_MIN_RELLENO) next
    cortos <- en_grupo[largo[en_grupo] < dominante]
    cortos <- cortos[.cortos_con_relleno_posible(
      digitos[del_dominante], digitos[cortos], dominante
    )]
    if (!length(cortos)) next
    afectados <- c(afectados, posiciones[cortos])
    evaluados <- evaluados + length(en_grupo)
    cortos_largos <- c(cortos_largos, largo[cortos])
    if (is.null(detalle) || length(en_grupo) > detalle$n_grupo) {
      detalle <- list(
        largo_dominante = dominante, n_grupo = length(en_grupo),
        n_dominante = as.integer(max(cuenta)), n_con_relleno = n_cero
      )
    }
  }
  if (!length(afectados)) return(NULL)
  marca <- logical(length(valores))
  marca[afectados] <- TRUE
  detalle$indices <- which(marca)
  detalle$n_evaluados <- evaluados
  detalle$largos_cortos <- which(tabulate(cortos_largos) > 0L)
  detalle
}

# `largo_esperado` dice si la columna trae por construccion valores de todos los
# largos de digitos -una numeracion o un tramo de enteros lleno-; ver el
# llamado en `.perfilar_columna()`.
.desvios_patron_raro_detectados <- function(patrones,
                                            largo_esperado,
                                            umbral_patron_raro) {
  resumen <- attr(patrones, "resumen_patrones", exact = TRUE)
  if (is.null(resumen) || !is.data.frame(resumen) || !nrow(resumen)) {
    return(NULL)
  }
  raros <- attr(patrones, "patrones_raros_trazabilidad", exact = TRUE)
  if (!is.character(raros)) {
    raros <- if (nrow(resumen) > 1L) resumen[-1L, "patron"] else character()
    # Frontera inclusiva, como en `descubrir_patrones()`: ver el comentario alli.
    raros <- as.character(raros[
      !is.na(resumen[-1L, "proporcion"]) &
        resumen[-1L, "proporcion"] <= umbral_patron_raro
    ])
  }
  raros <- unique(raros[!is.na(raros)])
  if (isTRUE(largo_esperado) && length(raros)) {
    solo_largo <- .patrones_solo_largo_corrida_numerica(
      resumen$patron[[1L]], raros
    )
    raros <- raros[!solo_largo]
  }
  raros
}

.desvios_patron_raro_presentacion <- function(patrones) {
  resumen <- attr(patrones, "resumen_patrones", exact = TRUE)
  desvios <- attr(patrones, "desvios_patron_raro", exact = TRUE)
  if (is.null(resumen) || !is.data.frame(resumen)) {
    return(data.frame(
      patron = character(), n = integer(), proporcion = numeric(),
      ejemplos = character(), stringsAsFactors = FALSE
    ))
  }
  nombres <- if (is.data.frame(desvios) && "patron" %in% names(desvios)) {
    as.character(desvios$patron)
  } else if (is.character(desvios)) {
    desvios
  } else character()
  resumen[resumen$patron %in% nombres, , drop = FALSE]
}

# El esquema de la tabla de hallazgos, en un solo lugar. Estaba escrito inline
# aca y `perfilar_por()` armaba el suyo con dos columnas, asi que sin hallazgos
# el objeto por grupo perdia once: la forma dependia del contenido y quien lo
# consumia no podia distinguir "no se miro" de "salio limpio".
.hallazgos_vacios <- function() {
  data.frame(
    columna = character(), tipo_hallazgo = character(),
    # El mismo factor ordenado que lleva la tabla con filas: si el vacio
    # trajera texto, `rbind` de los dos degradaria la severidad a caracter y
    # el orden `ok < sospechoso < error` se perderia sin aviso.
    severidad = factor(
      character(), levels = c("ok", "sospechoso", "error"), ordered = TRUE
    ),
    descripcion = character(),
    evidencia = character(), sugerencia = character(),
    n_evaluados = numeric(), n_afectados = numeric(),
    unidad_conteo = character(),
    estado_reparacion = character(),
    trazabilidad = I(list()),
    stringsAsFactors = FALSE
  )
}

# El corte de `max_proporcion_grupo_vocabulario`: los hallazgos que tenian los
# grupos que descarto, o los que podian tener.
.corte_grupo_mayor <- function(columna, descartados = c(
    "casi_duplicados_vocabulario", "variantes_equifrecuentes_vocabulario")) {
  .corte_cobertura(decide = if (length(descartados)) {
    list(.alcance_corte(descartados, columna, si = c("falta", "cambia")))
  } else list())
}

# Lo que un tope dejo afuera de un diagnostico, para la comparacion de dos
# perfiles (`.cortes_distintos_deriva()`).
#
# `decide`: los hallazgos que el corte puede cambiar, como una lista de
# `.alcance_corte()`: los que no se pudo probar que falten en lo que quedo
# afuera. Sin ella, los del diagnostico de la fila en las columnas que la fila
# nombra. Una lista vacia es que no puede cambiar ninguno. `otras`: las columnas
# que la fila nombra por una causa que no es el tope.
#
# Nunca lleva un valor ni un resumen de el: puede ser un dato personal, y el
# resumen sin sal de un valor corto se revierte probando.
.corte_cobertura <- function(decide = NULL, otras = NULL) {
  if (!is.null(decide)) list(decide = decide, otras = as.character(otras))
}

# Hallazgos que un corte puede cambiar, y donde:
# * `columnas`: los que nombran alguna; `NULL`, en cualquiera;
# * `pares`: ademas, los de un par ordenado de columnas (`primera`, `segunda`;
#   `NA` en la segunda es cualquiera), que es como se busca una dependencia;
# * `si`: `"falta"`, los que el perfil cortado no publica y el otro si -el
#   corte los pudo esconder-; `"sobra"`, los que publica solo el -los pudo
#   crear-; `"cambia"`, los que estan en los dos. `NULL`, los tres.
.alcance_corte <- function(hallazgos, columnas = NULL, pares = NULL, si = NULL) {
  list(hallazgos = hallazgos, columnas = columnas, pares = pares, si = si)
}

# El corte viaja como atributo de las columnas de su fila, que es una lista
# interna: no agrega una columna a la tabla, y `rbind()` con la cobertura de un
# perfil de otra version sigue andando.
.con_corte_cobertura <- function(columnas, corte) {
  if (is.null(corte)) return(columnas)
  columnas <- as.character(columnas)
  attr(columnas, "corte") <- corte
  columnas
}

.nuevo_diagnostico_no_evaluado <- function(diagnostico, columna, motivo,
                                           como_resolverlo,
                                           dependencia = NA_character_,
                                           columnas = NULL, corte = NULL) {
  columnas <- if (is.null(columnas)) NULL else as.character(columnas)
  columnas <- .con_corte_cobertura(columnas, corte)
  data.frame(
    diagnostico = as.character(diagnostico),
    columna = as.character(columna),
    motivo = as.character(motivo),
    como_resolverlo = as.character(como_resolverlo),
    dependencia = as.character(dependencia),
    columnas = I(list(columnas)),
    stringsAsFactors = FALSE
  )
}

# Un valor de texto cuyos bytes no son UTF-8 validos y cuya codificacion nadie
# declaro no se puede analizar: no hay forma de adivinar si `0xE9` era una `e`
# con tilde, una `i` con dieresis o basura. Descartarlo es correcto. Hacerlo en
# silencio no lo es, y era lo que pasaba: esos valores se volvian NA antes de
# llegar a cualquier diagnostico, y el perfil informaba `n_distintos` sobre los
# que quedaron y `n_faltantes` sin contarlos. Medido sobre una columna Latin-1
# de cinco valores distintos, el perfil decia `n_distintos = 2`,
# `n_faltantes = 0` y cero filas de cobertura.
#
# Lo que R sabe convertir ya se convierte en `.texto_analizable()`. Esto declara
# lo que queda, que es texto de codificacion desconocida.
.cobertura_texto_indescifrable <- function(datos, nombres) {
  filas <- list()
  for (i in seq_along(nombres)) {
    columna <- datos[[i]]
    if (!is.character(columna) && !is.factor(columna)) next
    analizable <- .texto_analizable(columna)
    descartados <- length(analizable$posiciones)
    if (!descartados) next
    presentes <- sum(!is.na(as.character(columna)))
    filas[[length(filas) + 1L]] <- .nuevo_diagnostico_no_evaluado(
      "texto_no_descifrable", nombres[[i]],
      paste0(
        "No se pudieron analizar ", descartados, " de ", presentes,
        if (presentes == 1L) " valor presente: sus bytes no son UTF-8 v\u00e1lidos y la columna no " else
          " valores presentes: sus bytes no son UTF-8 v\u00e1lidos y la columna no ",
        "declara su codificaci\u00f3n. Quedaron fuera de todo diagn\u00f3stico ",
        "de texto, y por eso no cuentan ni como distintos ni como faltantes."
      ),
      paste(
        "Leer el archivo declarando su codificaci\u00f3n \u2014por ejemplo",
        "`read.csv(..., fileEncoding = \"ISO-8859-1\")`\u2014 o marcarla con",
        "`Encoding(x) <- \"latin1\"`. El texto con codificaci\u00f3n declarada se",
        "convierte y se analiza; lo que no se puede identificar se descarta, y",
        "esta fila es la que lo dice."
      )
    )
  }
  if (!length(filas)) return(NULL)
  do.call(rbind, filas)
}

# Las relaciones de orden son una extension del diagnostico, no una metrica:
# encuentran pares de columnas que parecen compartir una relacion aritmetica
# estable para que el usuario pueda declararla despues en el marco de calidad.
# Un `bigint` de Postgres llega como `integer64`, y la trazabilidad lo rechazaba:
# el hallazgo se publicaba -`outliers`, `valores_no_finitos`- y la guarda tenia
# que avisar que no habia con que nombrar las filas. El conteo salia y la
# localizacion no, sobre un tipo que en una base administrativa es de los mas
# comunes.
#
# Se acepta convirtiendo a doble, y con una condicion: por encima de 2^53 la
# conversion deja de ser exacta y dos valores distintos pueden volverse el
# mismo. Ahi la traza no se entrega a medias -se declara con su motivo-, porque
# una fila mal senalada es peor que una fila sin senalar.
#
# La comprobacion no compara contra 2^53: hace la ida y vuelta a `integer64` y
# mira si el valor volvio igual, que es la unica forma de saberlo sin suponer
# nada del formato. Hubo una constante con el limite y quedo sin usar por esta
# misma decision.

# Los enteros escritos que el doble lee como infinito, que el resumen cuenta
# como valores (`.valores_cuantitativos()`): una mascara alineada con `valores`,
# sin las posiciones que la traza ya dejo en `NA`.
.desbordados_traza <- function(cuantitativos, valores) {
  desbordados <- if (is.list(cuantitativos)) cuantitativos$desbordados
  if (!is.logical(desbordados) || length(desbordados) != length(valores)) {
    return(rep(FALSE, length(valores)))
  }
  desbordados %in% TRUE & !is.na(valores)
}

.numerico_trazable <- function(cuantitativos) {
  if (is.null(cuantitativos)) return(NULL)
  clase <- cuantitativos$clase
  if (clase %in% c("numero", "fecha", "fecha-hora")) {
    return(suppressWarnings(as.numeric(cuantitativos$valores)))
  }
  if (!identical(clase, "integer64")) return(NULL)
  originales <- cuantitativos$valores
  valores <- suppressWarnings(as.numeric(originales))
  # Comparar el doble ya convertido contra el limite no alcanza, y el caso que
  # lo rompe es exactamente uno: 2^53+1 redondea a 2^53, asi que `abs > 2^53` da
  # falso y dos enteros distintos quedan iguales. La unica comprobacion que no
  # depende de donde caiga el redondeo es la vuelta completa: convertir a doble
  # y de vuelta a entero, y exigir que nada haya cambiado.
  regreso <- tryCatch(bit64::as.integer64(valores), error = function(e) NULL)
  if (is.null(regreso)) return(NULL)
  presentes <- !is.na(originales)
  if (any(presentes & (is.na(regreso) | regreso != originales))) return(NULL)
  excluidos <- cuantitativos$excluidos_traza
  if (is.logical(excluidos) && length(excluidos) == length(valores)) {
    valores[excluidos] <- NA_real_
  }
  valores
}

.tipo_orden_columna <- function(x, fila) {
  if (inherits(x, "Date")) return("fecha")
  if (inherits(x, "POSIXt")) return("fecha-hora")
  if (inherits(x, "integer64")) return(NA_character_)
  if (is.numeric(x)) return("numero")
  tipo <- as.character(fila$tipo_inferido[[1L]])
  if (tipo %in% c("fecha", "fecha-hora", "entero", "doble")) {
    if (tipo %in% c("entero", "doble")) "numero" else tipo
  } else NA_character_
}

# La convencion decimal que la fila publica, para leer la columna como numero
# con la misma regla que el resumen -ver `.leer_numeros_texto()`-. Un perfil
# guardado por una version anterior puede no traer el campo: entonces `NULL`, y
# la lectura la calcula con la misma funcion que la publica.
.convencion_numero_texto_fila <- function(fila) {
  if (!"numero_texto_convencion" %in% names(fila)) return(NULL)
  valor <- fila[["numero_texto_convencion"]]
  if (!length(valor) || is.na(valor[[1L]])) return(NULL)
  as.character(valor[[1L]])
}

.valores_orden_columna <- function(x, fila, formatos, regla = NULL,
                                   ausencia = NULL) {
  # El texto que midio el perfil, como en `.valores_cuantitativos_hallazgo()`:
  # sobre la columna cruda, una celda sin marca que no es UTF-8 valido hacia
  # abortar `trimws()` en una sesion UTF-8, el `tryCatch()` de abajo devolvia
  # `NULL` y la columna salia de la comparacion de orden sin que el alcance lo
  # dijera; bajo `C` se leia y la celda se contaba en
  # `n_valores_excluidos_conversion`.
  if (is.character(x) || is.factor(x)) x <- .texto_analizable(x)$valores
  # La ausencia declarada de la columna (`.mascara_ausencia_declarada()`) sale
  # ANTES de leer: un `"-1"` declarado en la columna de fin se comparaba con el
  # inicio y la fila salia acusada de estar fuera de orden, o bajaba el
  # cumplimiento y callaba la violacion real. Y una cadena declarada que no se
  # lee como numero (`"nada"`) contaba como conversion parcial y sacaba la
  # columna entera de la comparacion.
  if (is.logical(ausencia) && length(ausencia) == length(x) &&
      any(ausencia)) {
    x[ausencia] <- NA
  }
  inferencia <- list(
    tipo = as.character(fila$tipo_inferido[[1L]]),
    muestreado = isTRUE(fila$muestreado_tipo_inferido[[1L]]),
    convencion_numero_texto = .convencion_numero_texto_fila(fila)
  )
  cuantitativos <- tryCatch(
    .valores_cuantitativos(
      x, inferencia, formatos, regla = regla
    ),
    error = function(e) NULL
  )
  valores <- .numerico_trazable(cuantitativos)
  if (!is.null(valores)) {
    attr(valores, "n_valores_excluidos_resumen") <-
      cuantitativos$n_valores_excluidos_resumen
  }
  valores
}

# Solapamiento relativo de los rangos intercuartilicos. Las columnas ya llegan
# convertidas a una escala numerica comun (incluidas Date y POSIXct). Un rango
# de anchura cero se trata explicitamente: dos constantes solo son comparables
# si tienen el mismo valor, y una constante se solapa si cae dentro del rango
# intercuartil de la otra columna.
.solapamiento_iqr_orden <- function(a, b) {
  a <- a[is.finite(a)]
  b <- b[is.finite(b)]
  if (!length(a) || !length(b)) return(NA_real_)
  qa <- stats::quantile(a, c(0.25, 0.75), na.rm = TRUE,
                        names = FALSE, type = 7)
  qb <- stats::quantile(b, c(0.25, 0.75), na.rm = TRUE,
                        names = FALSE, type = 7)
  if (any(!is.finite(c(qa, qb)))) return(NA_real_)
  anchura_a <- qa[[2L]] - qa[[1L]]
  anchura_b <- qb[[2L]] - qb[[1L]]
  if (anchura_a == 0 && anchura_b == 0) {
    return(as.numeric(qa[[1L]] == qb[[1L]]))
  }
  if (anchura_a == 0) {
    return(as.numeric(qa[[1L]] >= qb[[1L]] && qa[[1L]] <= qb[[2L]]))
  }
  if (anchura_b == 0) {
    return(as.numeric(qb[[1L]] >= qa[[1L]] && qb[[1L]] <= qa[[2L]]))
  }
  ancho_comun <- max(0, min(qa[[2L]], qb[[2L]]) -
    max(qa[[1L]], qb[[1L]]))
  as.numeric(ancho_comun / max(anchura_a, anchura_b))
}

# Una brecha con IQR cero aporta evidencia fila a fila aun cuando las bandas
# centrales no se solapan: al menos la mitad central conserva exactamente el
# mismo desplazamiento. Se usa como criterio estricto, sin tolerancia oculta.
.iqr_brecha_orden <- function(a, b) {
  brecha <- b - a
  brecha <- brecha[is.finite(brecha)]
  if (!length(brecha)) return(NA_real_)
  cuartiles <- stats::quantile(
    brecha, c(0.25, 0.75), na.rm = TRUE, names = FALSE, type = 7
  )
  if (any(!is.finite(cuartiles))) return(NA_real_)
  as.numeric(cuartiles[[2L]] - cuartiles[[1L]])
}

.razon_permutacion_orden <- function(a, b, proporcion) {
  a <- a[is.finite(a)]
  b <- b[is.finite(b)]
  if (!length(a) || !length(b) || !is.finite(proporcion)) return(NA_real_)
  ordenada <- .sort_por_bytes(b)
  n <- length(ordenada)
  esperada <- mean((n - findInterval(a, ordenada, left.open = TRUE)) / n)
  if (!is.finite(esperada) || esperada == 0) return(NA_real_)
  as.numeric(proporcion / esperada)
}

.alcance_orden_columnas <- function(nombres, seleccion, max_columnas,
                                    tipos, n_filas, umbral,
                                    umbral_solapamiento = 0.1) {
  grupos <- .dividir_por_bytes(seleccion, tipos[seleccion])
  pares <- if (length(grupos)) {
    sum(vapply(grupos, function(x) choose(length(x), 2L), numeric(1L)))
  } else 0
  grupos_analizados <- .dividir_por_bytes(nombres[seleccion], tipos[seleccion])
  pares_analizados <- if (length(grupos_analizados)) {
    sum(vapply(grupos_analizados, function(x) choose(length(x), 2L), numeric(1L)))
  } else 0
  list(
    filas_evaluadas = as.numeric(n_filas),
    columnas_comparables = nombres[which(!is.na(tipos))],
    columnas_analizadas = nombres[seleccion],
    columnas_omitidas = nombres[setdiff(which(!is.na(tipos)), seleccion)],
    pares_comparables = as.numeric(pares),
    pares_analizados = as.numeric(pares_analizados),
    truncado = length(which(!is.na(tipos))) > max_columnas,
    max_columnas = as.integer(max_columnas),
    umbral_cumplimiento = as.numeric(umbral),
    umbral_solapamiento_iqr = as.numeric(umbral_solapamiento),
    umbral_iqr_brecha = 0,
    pares_descartados_magnitud = 0,
    pares_rescatados_brecha_estable = 0,
    pares_evaluados_orden = 0,
    columnas_conversion_parcial = character(),
    n_valores_excluidos_conversion = 0,
    pares_descartados_conversion_parcial = 0,
    minimo_filas = 3L
  )
}

# `resultados` estaba en la firma y el cuerpo no lo tocaba: el llamador
# construia y pasaba un objeto que esta funcion habia dejado de consumir. Es la
# senal mas clara de un refactor a medio terminar, y hace creer que hay una
# dependencia que no existe.
.detectar_orden_columnas <- function(datos, columnas,
                                     formatos_fecha, umbral = 0.95,
                                     max_columnas = 20L,
                                     umbral_solapamiento = 0.1,
                                     nombres_texto = names(datos),
                                     resultados = NULL) {
  n_columnas <- ncol(datos)
  nombres <- names(datos)
  if (!n_columnas || !nrow(datos)) {
    return(list(
      hallazgos = list(),
      alcance = .alcance_orden_columnas(
        character(), integer(), max_columnas, character(), nrow(datos), umbral,
        umbral_solapamiento
      )
    ))
  }
  tipos <- vapply(seq_len(n_columnas), function(i) {
    .tipo_orden_columna(datos[[i]], columnas[i, , drop = FALSE])
  }, character(1L))
  comparables <- which(!is.na(tipos))
  seleccion <- utils::head(comparables, max_columnas)
  alcance <- .alcance_orden_columnas(
    nombres, seleccion, max_columnas, tipos, nrow(datos), umbral,
    umbral_solapamiento
  )
  if (length(seleccion) < 2L) return(list(hallazgos = list(), alcance = alcance))

  grupos <- .dividir_por_bytes(seleccion, tipos[seleccion])
  pares <- lapply(grupos, function(indices) {
    if (length(indices) < 2L) return(NULL)
    utils::combn(indices, 2L, simplify = FALSE)
  })
  pares <- unlist(pares, recursive = FALSE)
  if (!length(pares)) return(list(hallazgos = list(), alcance = alcance))

  # La conversion semantica de una columna se hace una sola vez. Sin esta
  # cache, una tabla ancha volveria a parsear cada columna por cada par.
  valores <- lapply(seleccion, function(indice) {
    resultado <- if (is.list(resultados) && length(resultados) >= indice) {
      resultados[[indice]]
    } else NULL
    .valores_orden_columna(
      datos[[indice]], columnas[indice, , drop = FALSE],
      formatos_fecha[[indice]],
      regla = resultado$regla_ausencia,
      ausencia = .ausencia_declarada_de(datos[[indice]], resultado)
    )
  })
  names(valores) <- as.character(seleccion)

  excluidas_conversion <- vapply(valores, function(x) {
    n <- attr(x, "n_valores_excluidos_resumen", exact = TRUE)
    if (length(n) == 1L && is.finite(n)) as.numeric(n) else 0
  }, numeric(1L))
  parciales <- seleccion[excluidas_conversion > 0]
  alcance$columnas_conversion_parcial <- nombres[parciales]
  alcance$n_valores_excluidos_conversion <- sum(excluidas_conversion)
  if (length(parciales)) {
    pares_validos <- vapply(pares, function(par) {
      !any(par %in% parciales)
    }, logical(1L))
    alcance$pares_descartados_conversion_parcial <- sum(!pares_validos)
    pares <- pares[pares_validos]
  }
  if (!length(pares)) return(list(hallazgos = list(), alcance = alcance))

  hallazgos <- list()
  for (par in pares) {
    izquierda <- valores[[as.character(par[[1L]])]]
    derecha <- valores[[as.character(par[[2L]])]]
    if (is.null(izquierda) || is.null(derecha) ||
        length(izquierda) != length(derecha)) next
    comparables_fila <- is.finite(izquierda) & is.finite(derecha)
    n_evaluados <- sum(comparables_fila)
    if (n_evaluados < 3L) next
    izquierda <- izquierda[comparables_fila]
    derecha <- derecha[comparables_fila]
    filas <- which(comparables_fila)
    solapamiento <- .solapamiento_iqr_orden(izquierda, derecha)
    iqr_brecha <- .iqr_brecha_orden(izquierda, derecha)
    brecha_estable <- is.finite(iqr_brecha) && iqr_brecha == 0
    magnitudes_separadas <- !is.finite(solapamiento) ||
      solapamiento < umbral_solapamiento
    if (magnitudes_separadas && !brecha_estable) {
      alcance$pares_descartados_magnitud <-
        alcance$pares_descartados_magnitud + 1
      next
    }
    if (magnitudes_separadas && brecha_estable) {
      alcance$pares_rescatados_brecha_estable <-
        alcance$pares_rescatados_brecha_estable + 1
    }
    # Aca hubo una guarda que descartaba el par cuando ambas columnas parecian
    # numeraciones y la brecha entre ellas no era constante. Se saco: **perdia
    # relaciones reales**. Sobre un banco de cinco pares con la respuesta
    # conocida, se llevaba puesto `anio_inicio <= anio_fin` con duracion
    # variable de uno a diez anios -tres violaciones reales sin informar-, que es
    # de las reglas de integridad mas comunes que hay en una base administrativa.
    #
    # La brecha constante, que era la senal para rescatar el par, solo describe
    # `fin = inicio + k`. Una vigencia real dura lo que dura.
    #
    # Y del otro lado no hay nada que ganar: se midio `IQR(brecha) / rango` en
    # los pares reales y en los espurios y no separa -0,167 en el par real,
    # 0,016 en el espurio-. Un par de contadores independientes supera el umbral
    # de cumplimiento por azar segun la muestra: con una semilla da 0,96 y se
    # informa, con otra da 0,91 y no. Contra eso no hay guarda estructural, y
    # cambiar un falso positivo ocasional por perder `inicio <= fin` es un mal
    # negocio.
    alcance$pares_evaluados_orden <- alcance$pares_evaluados_orden + 1
    cumple_izquierda <- izquierda <= derecha
    cumple_derecha <- derecha <= izquierda
    proporcion_izquierda <- mean(cumple_izquierda)
    proporcion_derecha <- mean(cumple_derecha)
    if (proporcion_izquierda == proporcion_derecha) next
    direccion_izquierda <- proporcion_izquierda > proporcion_derecha
    proporcion <- if (direccion_izquierda) {
      proporcion_izquierda
    } else proporcion_derecha
    razon_permutacion <- if (direccion_izquierda) {
      .razon_permutacion_orden(izquierda, derecha, proporcion)
    } else {
      .razon_permutacion_orden(derecha, izquierda, proporcion)
    }
    # Con pocas filas se permite una sola inversion para no perder el caso
    # minimo (2 de 3); desde 20 comparables se exige el umbral medido de 95 %.
    umbral_efectivo <- if (n_evaluados < 20L) {
      (n_evaluados - 1) / n_evaluados
    } else umbral
    if (proporcion < umbral_efectivo || proporcion >= 1) next
    if (direccion_izquierda) {
      primero <- par[[1L]]
      segundo <- par[[2L]]
      incumple <- !cumple_izquierda
    } else {
      primero <- par[[2L]]
      segundo <- par[[1L]]
      incumple <- !cumple_derecha
    }
    indices_incumplen <- filas[incumple]
    ejemplos <- utils::head(indices_incumplen, 5L)
    evidencia_ejemplos <- if (length(ejemplos)) paste(vapply(
      ejemplos,
      function(fila) paste0(
        "fila ", fila, ": ", nombres_texto[[primero]], "=",
        .texto_valor(datos[[primero]][fila]), "; ", nombres_texto[[segundo]],
        "=", .texto_valor(datos[[segundo]][fila])
      ), character(1L)
    ), collapse = " | ") else "sin ejemplos"
    nombre_primero <- nombres[[primero]]
    nombre_segundo <- nombres[[segundo]]
    nombre_primero_texto <- nombres_texto[[primero]]
    nombre_segundo_texto <- nombres_texto[[segundo]]
    hallazgos[[length(hallazgos) + 1L]] <- .nuevo_hallazgo(
      paste(nombre_primero, nombre_segundo, sep = ","),
      "relacion_orden_columnas", "sospechoso",
      paste0(
        "La relaci\u00f3n ", nombre_primero_texto, " <= ",
        nombre_segundo_texto,
        " se rompe en una minor\u00eda de las filas comparables."
      ),
      paste0(
        .formatear_decimal_publicado(proporcion),
        " de cumplimiento; ", length(indices_incumplen), " de ",
        n_evaluados, if (n_evaluados == 1L) " fila fuera de orden. " else " filas fuera de orden. ",
        "Solapamiento intercuartil: ",
        .formatear_decimal_publicado(solapamiento), "; umbral: ",
        .formatear_decimal_publicado(umbral_solapamiento), ". ",
        "IQR de la brecha: ", .formatear_decimal_publicado(iqr_brecha),
        "; criterio alternativo: ", .formatear_decimal_publicado(0), ". ",
        "Raz\u00f3n de permutaci\u00f3n descriptiva (observado/esperado al permutar filas): ",
        if (is.finite(razon_permutacion)) {
          .formatear_decimal_publicado(razon_permutacion)
        } else "NA",
        "; no filtra la detecci\u00f3n. ",
        evidencia_ejemplos
      ),
      paste0(
        "Formalizar la relaci\u00f3n con ReglaIntegridadIntraEntidad(",
        nombre_primero_texto, ",", nombre_segundo_texto,
        ") y revisar las filas se\u00f1aladas antes de corregirlas."
      ),
      n_evaluados, length(indices_incumplen), "fila"
    )
    # Las dos columnas viajan por POSICION hasta la traza: con un nombre
    # repetido, "x,x" no dice cuales son. Ver `.indice_columna_hallazgo()`.
    ultimo <- length(hallazgos)
    hallazgos[[ultimo]]$trazabilidad[[1L]]$posicion_columna <-
      c(primero, segundo)
    hallazgos[[ultimo]]$trazabilidad[[1L]]$columnas <-
      c(nombre_primero, nombre_segundo)
  }
  list(hallazgos = hallazgos, alcance = alcance)
}

.unir_componentes_vocabulario <- function(n, pares) {
  if (n < 2L || !nrow(pares)) return(seq_len(n))
  padre <- seq_len(n)
  rango <- integer(n)
  raiz <- function(x) {
    while (padre[[x]] != x) {
      padre[[x]] <<- padre[[padre[[x]]]]
      x <- padre[[x]]
    }
    x
  }
  unir <- function(a, b) {
    ra <- raiz(a)
    rb <- raiz(b)
    if (ra == rb) return(invisible(NULL))
    if (rango[[ra]] < rango[[rb]]) {
      padre[[ra]] <<- rb
    } else if (rango[[ra]] > rango[[rb]]) {
      padre[[rb]] <<- ra
    } else {
      padre[[rb]] <<- ra
      rango[[ra]] <<- rango[[ra]] + 1L
    }
    invisible(NULL)
  }
  for (i in seq_len(nrow(pares))) unir(pares[i, 1L], pares[i, 2L])
  vapply(seq_len(n), raiz, integer(1L))
}

# Recibe un vector de tokens numericos y normaliza cada uno: saca los
# separadores de miles y los ceros de relleno. Un token que no es un entero ni
# un numero con miles queda como esta.
.normalizar_token_numerico_vocabulario <- function(token) {
  token <- as.character(token)
  miles <- grepl("^[0-9]{1,3}(?:[.,][0-9]{3})+$", token, perl = TRUE)
  token[miles] <- gsub("[.,]", "", token[miles])
  entero <- miles | grepl("^[0-9]+$", token, perl = TRUE)
  token[entero] <- sub("^0+", "", token[entero])
  token[entero & !nzchar(token)] <- "0"
  token
}

# La firma se armaba valor por valor: un `gregexpr()` por valor y dos `grepl()`
# por token. Sobre una columna de 500 codigos eran 0,016 s por columna (medido
# con 300), y en Windows cada `grepl(perl = TRUE)` paga ademas un costo fijo.
# Ahora la columna entera pasa una vez por cada expresion; la firma de cada
# valor es la misma.
.firmas_numericas_vocabulario <- function(textos) {
  firmas <- character(length(textos))
  con_texto <- which(!is.na(textos) & nzchar(textos))
  if (!length(con_texto)) return(firmas)
  posiciones <- gregexpr(
    "[0-9]+(?:[.,][0-9]+)*", textos[con_texto], perl = TRUE
  )
  tokens <- regmatches(textos[con_texto], posiciones)
  n_tokens <- lengths(tokens)
  con_numero <- which(n_tokens > 0L)
  if (!length(con_numero)) return(firmas)
  normalizados <- .normalizar_token_numerico_vocabulario(
    unlist(tokens[con_numero], use.names = FALSE)
  )
  n_tokens <- n_tokens[con_numero]
  unico <- n_tokens == 1L
  salida <- character(length(con_numero))
  # La mayoria de los valores tiene un solo numero: su firma es ese token, y
  # solo los demas necesitan juntar sus tokens con el separador.
  inicio <- cumsum(c(1L, n_tokens[-length(n_tokens)]))
  salida[unico] <- normalizados[inicio[unico]]
  if (!all(unico)) {
    tanda <- rep.int(seq_along(n_tokens), n_tokens)
    en_varios <- !unico[tanda]
    partes <- split(normalizados[en_varios], tanda[en_varios])
    salida[!unico] <- vapply(
      partes, paste, character(1L), collapse = "\u001f", USE.NAMES = FALSE
    )
  }
  firmas[con_texto[con_numero]] <- salida
  firmas
}

# Clasifica la forma de la diferencia como evidencia, nunca como filtro. Se
# aplica solo a las aristas que ya sobrevivieron al detector, no al cuadrado
# completo del vocabulario.
# Un token que aparece en buena parte de la columna es parte del FORMATO, no una
# errata. Medido sobre PED/Flight, el detector agrupaba
#
#   [12:00 a.m. (5) / 12:00 p.m. (42)]     <- doce horas de diferencia
#   [7:10 a.m. (100) / 7:10 p.m. (18)]
#
# porque `a.m.` y `p.m.` difieren en una letra. Pero los dos aparecen en casi
# todos los valores de esa columna: la diferencia es una distincion sistematica
# del formato y no una variante de escritura. En cambio
#
#   [1:48 p.m. (27) / 1:48 p.m.  Delayed (1)]
#
# difiere en un token que aparece UNA vez, y ese si es un problema real: es el
# estado del vuelo pegado dentro de una columna de hora.
#
# El discriminante es esa asimetria: si TODOS los tokens que distinguen a dos
# formas son comunes en la columna, la diferencia es del formato.
.token_frecuencias_vocabulario <- function(formas) {
  if (!length(formas)) return(integer())
  tokens <- strsplit(trimws(as.character(formas)), "[[:space:]]+", perl = TRUE)
  tabla <- table(.factor_por_bytes(unlist(lapply(tokens, unique), use.names = FALSE)))
  stats::setNames(as.integer(tabla), names(tabla))
}

# Por debajo de este vocabulario la proporcion no dice nada: con cinco formas,
# un token que aparece en una ya esta en el 20 %.
.MIN_FORMAS_TOKEN_SISTEMATICO <- 20L

.diferencia_sistematica_vocabulario <- function(a, b, frecuencias, n_formas,
                                                minimo = 0.2) {
  if (!length(frecuencias) || !n_formas) return(FALSE)
  tokens_a <- strsplit(trimws(as.character(a)), "[[:space:]]+", perl = TRUE)[[1L]]
  tokens_b <- strsplit(trimws(as.character(b)), "[[:space:]]+", perl = TRUE)[[1L]]
  # Tres condiciones antes de descartar nada, y las tres salieron de romper la
  # suite con una version que no las tenia (44 pruebas caidas):
  #
  # 1. **Varios tokens.** Si el valor es un solo token, "el token que difiere" es
  #    el valor entero, y entonces la regla borra justamente el caso central del
  #    detector: `Marano` contra `Marebo`. La idea de "marca de formato" solo
  #    existe cuando hay un token que acompana y otro que distingue.
  # 2. **Misma cantidad de tokens.** Cuando cambia -como al pegar "Delayed"- no
  #    se descarta nada, que es justo lo que hay que conservar.
  # 3. **Vocabulario suficiente.** "Aparece en toda la columna" no significa nada
  #    sobre cinco formas: ahi cualquier token pasa el umbral por aritmetica.
  if (length(tokens_a) < 2L) return(FALSE)
  if (length(tokens_a) != length(tokens_b)) return(FALSE)
  if (n_formas < .MIN_FORMAS_TOKEN_SISTEMATICO) return(FALSE)
  distintos <- which(tokens_a != tokens_b)
  if (!length(distintos)) return(FALSE)
  proporcion <- function(token) {
    valor <- frecuencias[[token]]
    if (is.null(valor) || is.na(valor)) 0 else valor / n_formas
  }
  all(vapply(distintos, function(i) {
    proporcion(tokens_a[[i]]) >= minimo && proporcion(tokens_b[[i]]) >= minimo
  }, logical(1L)))
}

# Dos formas de un mismo grupo pueden diferir por dos motivos que piden dos
# arreglos distintos: **la misma palabra escrita de otra manera** -mayusculas,
# acentos, puntuacion- se corrige normalizando la columna entera, y una
# **errata** se corrige en las filas donde aparece.
#
# La distancia de edicion no los separa. Medido sobre 1.718 pares crudo/canonico
# que un humano normalizo a mano en un registro real: las 416 variantes de
# escritura estan a distancia media 2,29 y las 422 erratas a 1,56, asi que
# ordenar por distancia clasifica al reves. Lo que si los separa es si colapsan
# al quitar caja, acentos y puntuacion.
.clave_sin_escritura <- function(x) {
  # Declarado antes de `enc2utf8()`, que sobre un `unknown` consulta `LC_CTYPE`
  # y bajo `C` escapa sus bytes (la misma regla que la reparacion de
  # codificacion).
  y <- tryCatch(enc2utf8(.declarar_utf8_valido(as.character(x))),
                error = function(e) as.character(x))
  y <- tryCatch(
    .transliterar_ascii(y),
    error = function(e) y
  )
  y[is.na(y)] <- ""
  # `.transliterar_ascii()` ya saco los acentos, pero `tolower()` sigue
  # dependiendo del locale: bajo `tr_TR` la `I` baja a `U+0131` y la clave
  # canonica cambia. El ayudante fija la `I` antes de delegar.
  # Y las letras se reconocen por su clase Unicode, no con `[:alnum:]`: bajo
  # `LC_CTYPE=C` esa clase es solo ASCII y borraba toda palabra griega o
  # cirilica, que quedaba en una clave vacia igual a las demas.
  gsub("[^\\p{L}\\p{N}]", "", .normalizacion_minusculas_vector(y), perl = TRUE)
}

# De un grupo de formas, cuantas son la dominante escrita de otra manera.
.variantes_de_escritura_vocabulario <- function(formas) {
  if (length(formas) < 2L) return(0L)
  claves <- .clave_sin_escritura(formas)
  sum(claves[-1L] == claves[[1L]] & nzchar(claves[[1L]]))
}

.clase_diferencia_vocabulario <- function(a, b) {
  a <- trimws(as.character(a)); b <- trimws(as.character(b))
  tokens_a <- strsplit(a, "[[:space:]]+", perl = TRUE)[[1L]]
  tokens_b <- strsplit(b, "[[:space:]]+", perl = TRUE)[[1L]]
  if (length(tokens_a) != length(tokens_b)) return("mixta")
  if (length(tokens_a) == 1L) return("token_unico")
  distintos <- which(tokens_a != tokens_b)
  if (!length(distintos)) return("sin_diferencia")
  clases <- vapply(distintos, function(i) {
    izquierda <- tokens_a[[i]]; derecha <- tokens_b[[i]]
    izq <- strsplit(izquierda, "", fixed = TRUE)[[1L]]
    der <- strsplit(derecha, "", fixed = TRUE)[[1L]]
    limite <- min(length(izq), length(der))
    prefijo <- 0L
    while (prefijo < limite && identical(izq[[prefijo + 1L]], der[[prefijo + 1L]])) {
      prefijo <- prefijo + 1L
    }
    sufijo <- 0L
    while (sufijo < (limite - prefijo) &&
           identical(izq[[length(izq) - sufijo]], der[[length(der) - sufijo]])) {
      sufijo <- sufijo + 1L
    }
    if (prefijo >= 2L || sufijo >= 2L ||
        grepl(izquierda, derecha, fixed = TRUE) ||
        grepl(derecha, izquierda, fixed = TRUE)) {
      "dentro_de_palabra"
    } else {
      "token_completo"
    }
  }, character(1L))
  if (all(clases == "dentro_de_palabra")) "dentro_de_palabra" else
    if (all(clases == "token_completo")) "token_completo" else "mixta"
}

.patrones_solo_largo_corrida_numerica <- function(dominante, desvios) {
  forma <- function(x) gsub("9\\+|9+", "<N>", as.character(x), perl = TRUE)
  !is.na(desvios) & forma(desvios) == forma(dominante) &
    as.character(desvios) != as.character(dominante)
}

# Un presupuesto que no se puede leer no ayuda a decidir: 64638000000 sin
# separadores no dice nada. `decimal.mark` va explicito porque por omision es
# el punto y compartirlo con el separador de miles hace que R avise.
.miles_trabajo <- function(x) {
  format(
    round(as.numeric(x)), big.mark = ".", decimal.mark = ",",
    scientific = FALSE, trim = TRUE
  )
}

.alcance_vocabulario_largo <- function(
    textos, presentes, columna, max_valores, max_pares, metodo, p, umbral,
    max_proporcion_grupo, umbral_variante_rara, min_asimetria_variante,
    min_asimetria_general, min_participacion_dominante,
    max_asimetria_equifrecuente, max_trabajo, n_excluidos_faltantes,
    max_largo_valor) {
  valores <- unique(textos[presentes])
  largos_valores <- .nchar_texto_seguro(valores)
  largos_valores <- largos_valores[is.finite(largos_valores)]
  largos_filas <- .largos_de_textos(textos[presentes])
  largos_filas <- largos_filas[is.finite(largos_filas)]
  # La regla de proximidad trabaja sobre el VOCABULARIO -los valores distintos-,
  # asi que esa es la unidad en la que promete, y hay que medirla aparte: un
  # unico valor largo repetido en cien filas no son cien valores largos.
  largos_valores <- .largos_de_textos(unique(textos[presentes]))
  largos_valores <- largos_valores[is.finite(largos_valores)]
  suma_largos <- sum(largos_valores)
  trabajo <- if (length(largos_valores)) {
    (suma_largos^2 - sum(largos_valores^2)) / 2
  } else 0
  n_valores <- length(valores)
  list(
    grupos = list(), grupos_equifrecuentes = list(),
    alcance = list(
      n_valores_distintos = n_valores,
      n_excluidos_faltantes_disfrazados = n_excluidos_faltantes,
      n_valores_evaluados = 0L,
      n_unidades_normalizadas = NA_integer_,
      n_unidades_comparadas = 0L,
      n_unidades_sin_comparar = NA_integer_,
      n_pares_posibles = if (n_valores) choose(n_valores, 2L) else 0,
      n_pares_comparados = 0,
      n_pares_sin_comparar = if (n_valores) choose(n_valores, 2L) else 0,
      truncado = TRUE,
      trabajo_estimado = trabajo,
      trabajo_comparado = 0,
      trabajo_sin_comparar = trabajo,
      unidad_trabajo = "comparaciones de caracter",
      max_trabajo = max_trabajo,
      motivo_presupuesto = "max_largo_valor",
      distancia_disponible = .stringdist_disponible(),
      motivo_distancia = "",
      metodo = metodo, p = p, umbral = umbral,
      max_valores = max_valores, max_pares = max_pares,
      max_proporcion_grupo = max_proporcion_grupo,
      min_valores_limite = 20L, min_tamano_grupo_limite = 10L,
      limite_aplicado = FALSE,
      tamano_grupo_maximo = 0L, proporcion_grupo_maximo = 0,
      tamano_grupo_maximo_numerico = 0L,
      proporcion_grupo_maximo_numerico = 0,
      tamano_grupo_maximo_sin_numeros = 0L,
      proporcion_grupo_maximo_sin_numeros = 0,
      aplicable_sin_numeros = TRUE,
      evaluado_aparte_sin_numeros = FALSE,
      n_candidatos_distancia = 0L,
      n_candidatos_edicion_corta = 0L,
      n_descartados_frecuencia_edicion_corta = 0L,
      max_largo_edicion_corta = 6L, max_distancia_edicion_corta = 1L,
      umbral_variante_rara = umbral_variante_rara,
      min_asimetria_variante = min_asimetria_variante,
      min_asimetria_general = min_asimetria_general,
      n_grupos_bajo_piso_asimetria = 0L,
      n_grupos_sin_variante_rara = 0L,
      n_pares_equifrecuentes = 0,
      n_pares_cadenas_equifrecuentes = 0,
      max_asimetria_equifrecuente = max_asimetria_equifrecuente,
      min_participacion_dominante = min_participacion_dominante,
      n_pares_descartados_numeros = 0,
      n_pares_descartados_formato = 0,
      motivo_grupos = "", aplicable = TRUE,
      largo_excedido = TRUE,
      # `n_valores_largos` contaba FILAS y decia "valores". La regla de
      # proximidad trabaja sobre el vocabulario -los valores distintos-, asi que
      # esa era la unidad prometida y no la medida: con un unico valor largo
      # repetido en cien filas el motivo publicaba "100 valores superan".
      # El fixture que lo tapaba tenia una fila por valor, donde las dos cuentas
      # coinciden y ninguna prueba podia separarlas.
      n_valores_largos = sum(largos_valores > max_largo_valor),
      n_filas_largas = sum(largos_filas > max_largo_valor),
      largo_maximo = if (length(largos_filas)) max(largos_filas) else 0,
      max_largo_valor = max_largo_valor,
      columna = columna
    )
  )
}

# Devuelve la variante `j` del grupo TAL COMO LLEGO, con su marca. `variantes`
# guarda la forma interpretada porque la traza indexa por valor contra el texto
# analizado y `match()` aborta si un lado viene marcado `bytes`. Publicar y
# aparear son dos usos distintos del mismo dato y por eso viajan en dos campos.
.variante_publicable <- function(grupo, j) {
  publicables <- grupo$variantes_publicables
  if (is.null(publicables) || length(publicables) < j || is.na(publicables[[j]])) {
    return(grupo$variantes[[j]])
  }
  publicables[[j]]
}

.grupos_casi_duplicados_vocabulario <- function(x, perfil, columna,
                                                max_valores = 5000L,
                                                max_pares = 2000000L,
                                                metodo = "jw", p = 0.1,
                                                umbral = 0.10, nucleos = 2L,
                                                max_proporcion_grupo = 0.5,
                                                umbral_variante_rara = 0.05,
                                                min_asimetria_variante = 10,
                                                min_asimetria_general = 2,
                                                min_participacion_dominante = 0.5,
                                                excluir = NULL,
                                                detectar_variantes_equifrecuentes = FALSE,
                                                max_asimetria_equifrecuente = 2,
                                                max_trabajo = 2e10,
                                                max_largo_valor =
                                                  .MAX_LARGO_VALOR_CASI_DUPLICADOS) {
  if (!is.numeric(max_trabajo) || length(max_trabajo) != 1L ||
      is.na(max_trabajo) || max_trabajo <= 0 ||
      (!is.infinite(max_trabajo) && max_trabajo != floor(max_trabajo))) {
    .detener(
      "`max_trabajo` debe ser un entero positivo o Inf.",
      call. = FALSE
    )
  }
  max_trabajo <- if (is.infinite(max_trabajo)) Inf else as.numeric(max_trabajo)
  max_largo_valor <- .validar_largo_valor_duplicados(
    max_largo_valor, "max_largo_valor_vocabulario"
  )
  if (!(is.character(x) || is.factor(x)) || .es_columna_compuesta(x) ||
      is.list(x)) {
    return(NULL)
  }
  .analizable_vocabulario <- .texto_analizable(x)
  textos <- suppressWarnings(as.character(.analizable_vocabulario$valores))
  # `textos` es la forma INTERPRETADA, y tiene que serlo: comparar
  # vocabulario exige que `tolower()` y la normalizacion vean caracteres y
  # no octetos sueltos. Pero lo que se PUBLICA no puede salir de ahi. Un
  # valor declarado `bytes` se interpreta para analizarlo y despues se
  # informaba ya interpretado, asi que el mismo valor salia de dos formas
  # en el mismo objeto: la tabla del perfil publicaba `ni\xc3\xb1o` y la
  # evidencia del hallazgo publicaba la enie armada. `valores_identidad`
  # es el original con su marca, y de ahi salen las variantes que se
  # informan. Analizar por la forma interpretada, publicar el original.
  originales_vocabulario <- .vista_publicable(
    .analizable_vocabulario$valores_identidad, textos
  )
  if (is.null(excluir)) excluir <- rep(FALSE, length(textos))
  if (!is.logical(excluir) || length(excluir) != length(textos)) {
    .detener("`excluir` debe ser una m\u00e1scara l\u00f3gica del largo de `x`.", call. = FALSE)
  }
  excluir[is.na(excluir)] <- FALSE
  presentes_originales <- !is.na(textos) & nzchar(textos)
  n_excluidos_faltantes <- sum(presentes_originales & excluir)
  presentes <- presentes_originales & !excluir
  if (!any(presentes)) return(NULL)
  # El tope se mide sobre el valor YA NORMALIZADO, que es el que se compara.
  #
  # La regla hermana -`detectar_duplicados_aproximados()`- ya se habia corregido,
  # y esta quedo con el defecto: medía `nchar(textos)` crudo y comparaba sobre
  # `normalizados`. Con perfil `amplio`, que expande ligaduras, una columna de
  # 5.101 caracteres publicaba `largo_excedido = FALSE` y `largo_maximo = 5101`
  # mientras comparaba cadenas de **15.303**, un 53 % por encima del tope
  # declarado de 10.000. Medido el 2026-08-29.
  #
  # Arreglar un consumidor y dejar el otro es peor que no arreglar ninguno: la
  # nota que anuncia el arreglo pasa a ser cierta a medias.
  perfil_columna <- .normalizacion_para_columna(perfil, columna)
  # La normalizacion es valor a valor: se calcula una vez por forma distinta y
  # se reparte a las filas. Normalizar cada fila repetia el trabajo tantas
  # veces como se repite el valor -sobre una mezcla de 200.000 filas era el 40 %
  # de este diagnostico-, y las formas normalizadas se reusan abajo para
  # comparar.
  presentes_texto <- textos[presentes]
  formas_presentes <- unique(presentes_texto)
  normalizadas_presentes <- .normalizacion_aplicar(
    formas_presentes, perfil_columna
  )
  textos_comparados <- textos
  textos_comparados[presentes] <- normalizadas_presentes[
    match(presentes_texto, formas_presentes)
  ]
  # El largo maximo es el mismo sobre las formas que sobre las filas.
  largos_comparados <- .largos_de_textos(normalizadas_presentes)
  largos_comparados <- largos_comparados[is.finite(largos_comparados)]
  # Un solo numero para las dos ramas. Antes, la que excluia publicaba el largo
  # comparado y la que no excluia publicaba el crudo: el mismo campo significaba
  # dos cosas segun el camino, y quien leyera dos informes no podia compararlos.
  largo_maximo_comparado <- if (length(largos_comparados)) {
    max(largos_comparados)
  } else {
    0
  }
  if (is.finite(max_largo_valor)) {
    largos <- largos_comparados
    if (any(largos > max_largo_valor)) {
      return(.alcance_vocabulario_largo(
        textos_comparados, presentes, columna, max_valores, max_pares, metodo, p, umbral,
        max_proporcion_grupo, umbral_variante_rara, min_asimetria_variante,
        min_asimetria_general, min_participacion_dominante,
        max_asimetria_equifrecuente, max_trabajo, n_excluidos_faltantes,
        max_largo_valor
      ))
    }
  }
  # El vocabulario se ordena antes de recortar, y no se toma en el orden en que
  # las formas aparecen. Ese detalle decide el resultado: sobre la columna
  # `nombre` de "Ejes de vias de circulacion" de Montevideo -45.400 filas, 8.318
  # formas distintas- las MISMAS filas dan, segun como vengan ordenadas,
  #
  #   orden de llegada     26 grupos       desordenado (3 semillas)  70, 71, 85
  #   orden alfabetico    148 grupos
  #
  # y el paquete promete que el veredicto no depende de la forma fisica de la
  # tabla. Tomar las primeras en aparecer lo hacia depender.
  #
  # Ordenar tiene ademas una razon de fondo y no solo de reproducibilidad: los
  # casi-duplicados quedan **adyacentes** -`CAMINO CARRASCO` junto a `CAMINO
  # AGRARIOS`-, asi que el corte cae entre familias en vez de partirlas. Una
  # muestra al azar rompe pares: si de un grupo de dos sobrevive uno, el grupo
  # desaparece. Por eso el azar rinde 70-85 y el orden rinde 148.
  #
  # `method = "radix"` no es un detalle: el orden por omision depende de la
  # configuracion regional de la maquina, y eso cambiaria el resultado de una
  # computadora a otra. El radix ordena por bytes, igual en todas.
  formas <- .ordenar_por_bytes(formas_presentes)
  n_total <- length(formas)
  n_evaluados <- min(n_total, max_valores)
  crudos <- formas[seq_len(n_evaluados)]
  posicion <- match(presentes_texto, crudos)
  # Un representante ORIGINAL por forma: el primer presente que cae en ella.
  # Es el mismo apareo que usa la tabla de frecuencias -contar por la clave,
  # publicar el valor-. Si alguna forma quedara sin representante, se informa
  # la forma interpretada antes que nada: feo, pero no vacio.
  presentes_publicables <- originales_vocabulario[presentes]
  representante <- match(seq_len(n_evaluados), posicion)
  publicables <- presentes_publicables[representante]
  sin_representante <- is.na(publicables) & !is.na(crudos)
  if (any(sin_representante)) publicables[sin_representante] <- crudos[sin_representante]
  # Una forma puede juntar SECUENCIAS DE BYTES DISTINTAS: `ni<f1>o` declarado
  # latin1 y `ni<c3><b1>o` declarado bytes se interpretan los dos como la misma
  # palabra y se cuentan juntos, que es lo correcto porque el vocabulario se
  # compara por caracteres. Pero entonces la etiqueta no puede ser la de UN
  # original: publicar `ni\xc3\xb1o (3)` afirma que esa secuencia aparece tres
  # veces cuando aparece una. Peor: cual de las dos se publicaba dependia de
  # cual llegara primero, asi que las MISMAS filas en distinto orden daban
  # etiquetas distintas. El conteo esta en unidad de caracteres, asi que la
  # etiqueta solo puede bajar a unidad de bytes cuando toda la forma es una
  # sola secuencia. Si no, se publica la forma interpretada, que es la unidad
  # en la que se conto.
  claves_publicables <- .clave_bytes(presentes_publicables)
  clave_representante <- claves_publicables[representante][posicion]
  mezcladas <- !is.na(posicion) & !is.na(claves_publicables) &
    !is.na(clave_representante) & claves_publicables != clave_representante
  if (any(mezcladas)) {
    formas_mezcladas <- unique(posicion[mezcladas])
    publicables[formas_mezcladas] <- crudos[formas_mezcladas]
  }
  frecuencias <- tabulate(posicion[!is.na(posicion)], nbins = n_evaluados)
  normalizados <- normalizadas_presentes[match(crudos, formas_presentes)]
  clases <- match(normalizados, unique(normalizados))
  n_unidades <- max(clases, 0L)
  valores_norm <- unique(normalizados)
  longitudes <- if (n_unidades) {
    as.numeric(.nchar_texto_seguro(valores_norm))
  } else numeric()
  longitudes[is.na(longitudes)] <- 0
  # La unidad es la comparacion de un caracter contra otro, que es el bucle
  # interno de la distancia: comparar dos valores de largos L1 y L2 cuesta del
  # orden de L1 x L2. Contar pares por largo medio -en vez de por el producto-
  # subestima las cadenas largas: medido, el mismo presupuesto compraba 5,3
  # millones de unidades por segundo con valores de 900 caracteres y 44
  # millones con valores de 40. Ocho veces de diferencia es no tener modelo.
  #
  # La suma de L_i x L_j sobre todos los pares de un prefijo sale exacta y en
  # tiempo lineal de ((suma)^2 - suma de cuadrados) / 2, sin materializar la
  # matriz. Y es creciente en k, que es lo que necesita el corte.
  trabajo_prefijo <- if (n_unidades) {
    suma <- cumsum(longitudes)
    (suma^2 - cumsum(longitudes^2)) / 2
  } else numeric()
  # El mismo `split()` se calculaba aqui y otra vez, identico, en el bucle de
  # mas abajo.
  grupos_de_clase <- split(seq_along(clases), clases)
  representantes <- vapply(grupos_de_clase, `[[`, integer(1L), 1L)
  # Aca conviven dos espacios de indices, y confundirlos no da error: da otra
  # respuesta. Las FORMAS -`crudos`, `publicables`, `frecuencias`, `pares`-
  # son los valores tal como se escribieron; las UNIDADES -`valores_norm`,
  # `frecuencia_unidad`, `firmas_numericas` y todo lo que compara distancias-
  # son las formas ya normalizadas, y una clase exacta (`ALFA`, `Alfa`) junta
  # varias formas en una unidad. Sin clases exactas la unidad `k` es la forma
  # `k` y cualquier mezcla pasa inadvertida; con una sola clase delante, cada
  # unidad que viene despues apunta a la forma anterior. Medido: con `ALFA` y
  # `Alfa` antes de `Montevideo`/`Montevido` el grupo equifrecuente y su fila
  # de cobertura desaparecian, y en una columna de horas con una clase delante
  # el filtro de formato leia otro par y publicaba 23 falsos `a.m.`/`p.m.`.
  #
  # La regla es una: lo que sale del espacio de unidades sale traducido a
  # formas, como en `aristas_estrellas()`. Un par se lee por la forma
  # representante de cada unidad, y un grupo se publica con todas las formas
  # de sus unidades, como los grupos del camino principal.
  disponible <- .stringdist_disponible()
  firmas_numericas <- if (disponible) {
    .firmas_numericas_vocabulario(valores_norm)
  } else {
    rep("", length(valores_norm))
  }
  # Y el `rbind()` copiaba la matriz entera en cada vuelta. Se arma la lista y
  # se une una sola vez: medido en el tope realista -2.500 clases de dos- da
  # 0,0116 s contra 0,0056 s, con los mismos pares y en el mismo orden.
  con_pares <- Filter(function(g) length(g) > 1L, grupos_de_clase)
  pares <- if (length(con_pares)) {
    # Para unir una clase exacta basta una estrella: no materializamos el
    # cuadrado de pares que ya son iguales por normalizacion.
    do.call(rbind, lapply(con_pares, function(grupo) {
      cbind(grupo[[1L]], grupo[-1L])
    }))
  } else {
    matrix(integer(), ncol = 2L)
  }
  max_unidades_pares <- if (is.infinite(max_pares)) n_unidades else {
    floor((1 + sqrt(1 + 8 * max_pares)) / 2)
  }
  max_unidades_trabajo <- if (is.infinite(max_trabajo)) n_unidades else {
    dentro <- which(trabajo_prefijo <= max_trabajo)
    if (length(dentro)) max(dentro) else 1L
  }
  max_unidades <- min(
    n_unidades, max(1L, max_unidades_pares),
    max(1L, max_unidades_trabajo)
  )
  trabajo_posible <- if (n_unidades) trabajo_prefijo[[n_unidades]] else 0
  trabajo_comparado <- if (max_unidades) {
    trabajo_prefijo[[max_unidades]]
  } else 0
  trabajo_sin_comparar <- max(0, trabajo_posible - trabajo_comparado)
  motivo_presupuesto <- paste(c(
    if (max_unidades_trabajo < n_unidades) "max_trabajo" else character(),
    if (max_unidades_pares < n_unidades) "max_pares" else character()
  ), collapse = "+")
  distancia_pares <- data.frame(
    fila_1 = integer(), fila_2 = integer(), distancia = numeric(),
    origen = character(),
    stringsAsFactors = FALSE
  )
  distancia_pares_sin_filtro <- distancia_pares
  frecuencia_unidad <- as.numeric(tapply(frecuencias, clases, sum))
  n_candidatos_distancia <- 0L
  n_candidatos_edicion_corta <- 0L
  n_descartados_frecuencia_edicion_corta <- 0L
  n_pares_descartados_numeros <- 0L
  n_pares_descartados_formato <- 0L
  hay_firmas_numericas_distintas <- length(unique(firmas_numericas)) > 1L
  frecuencias_token <- .token_frecuencias_vocabulario(crudos)
  n_formas_token <- length(crudos)
  max_asimetria_equifrecuente <- as.numeric(max_asimetria_equifrecuente)
  # Aca solo se registran los pares; los componentes se arman despues, cuando
  # ya se sabe que publico el camino principal. Armarlos mientras se
  # registraban unia la pareja que el camino principal forma con la que no
  # forma, y despues ya no habia como separarlas (ver mas abajo).
  registrar_equifrecuentes <- function(fila_1, fila_2, distancia) {
    if (!length(fila_1)) return(invisible(NULL))
    frecuencias_1 <- frecuencia_unidad[fila_1]
    frecuencias_2 <- frecuencia_unidad[fila_2]
    menor <- pmin(frecuencias_1, frecuencias_2)
    mayor <- pmax(frecuencias_1, frecuencias_2)
    conservar <- is.finite(menor) & menor > 0 &
      mayor / menor <= max_asimetria_equifrecuente
    if (!any(conservar)) return(invisible(NULL))
    fila_1 <- fila_1[conservar]
    fila_2 <- fila_2[conservar]
    distancia <- distancia[conservar]
    # Se guardan en formas: los grupos que los consumen estan en formas, y
    # de aca solo se leen para publicar (`crudos`) y para aparear contra
    # esos grupos. Los extremos se guardan tambien con el detector apagado,
    # porque la fila de cobertura cuenta los pares de los grupos que declara
    # y no todos los que se registraron; la distancia solo se publica con el
    # detector encendido.
    pares_equifrecuentes_1 <<- c(
      pares_equifrecuentes_1, as.integer(representantes[fila_1])
    )
    pares_equifrecuentes_2 <<- c(
      pares_equifrecuentes_2, as.integer(representantes[fila_2])
    )
    if (isTRUE(detectar_variantes_equifrecuentes)) {
      distancias_equifrecuentes <<- c(distancias_equifrecuentes, distancia)
    }
    invisible(NULL)
  }
  pares_equifrecuentes_1 <- integer()
  pares_equifrecuentes_2 <- integer()
  distancias_equifrecuentes <- numeric()
  if (disponible && max_unidades > 1L) {
    if (hay_firmas_numericas_distintas) {
      mejor_frecuencia_sin_filtro <- numeric(n_unidades)
      mejor_hub_sin_filtro <- integer(n_unidades)
      mejor_distancia_sin_filtro <- numeric(n_unidades)
      empate_mejor_hub_sin_filtro <- logical(n_unidades)
      mejor_origen_sin_filtro <- rep("distancia", n_unidades)
    }
    mejor_frecuencia <- numeric(n_unidades)
    mejor_hub <- integer(n_unidades)
    mejor_distancia <- numeric(n_unidades)
    empate_mejor_hub <- logical(n_unidades)
    mejor_origen <- rep("distancia", n_unidades)
    actualizar_estrellas <- function(fila_1, fila_2, distancia,
                                     sin_filtro = FALSE,
                                     origen = "distancia") {
      frecuencia <- if (sin_filtro) mejor_frecuencia_sin_filtro else {
        mejor_frecuencia
      }
      hub <- if (sin_filtro) mejor_hub_sin_filtro else mejor_hub
      distancias <- if (sin_filtro) mejor_distancia_sin_filtro else {
        mejor_distancia
      }
      empates <- if (sin_filtro) empate_mejor_hub_sin_filtro else {
        empate_mejor_hub
      }
      origenes <- if (sin_filtro) mejor_origen_sin_filtro else mejor_origen
      # Cada par une la forma menos frecuente (`bajo`) con la mas frecuente
      # (`alto`), y cada `bajo` se queda con el `alto` de frecuencia maxima; si
      # dos lo alcanzan, queda empatado. Se hacia par por par en un bucle de R,
      # y una columna de 500 codigos entrega unos 77.000 pares cercanos: medido
      # sobre 300 columnas, 0,03 s por columna, un tercio del detector.
      #
      # El resultado del bucle no depende del orden salvo en un punto, y se
      # conserva: si un `bajo` alcanza un maximo nuevo, el centro, la distancia
      # y el origen son los del PRIMER par que lo alcanza en el orden de
      # llegada, y queda empatado si otro par mas llega al mismo maximo. Si el
      # maximo de la tanda solo iguala al que ya tenia, queda empatado y el
      # centro anterior no cambia; si es menor, no cambia nada. El orden
      # `radix` es estable y por eso respeta el de llegada dentro de cada
      # `bajo`.
      primero <- as.integer(fila_1)
      segundo <- as.integer(fila_2)
      frecuencia_primero <- frecuencia_unidad[primero]
      frecuencia_segundo <- frecuencia_unidad[segundo]
      utiles <- which(frecuencia_primero != frecuencia_segundo)
      if (length(utiles)) {
        primero_es_bajo <- frecuencia_primero[utiles] <
          frecuencia_segundo[utiles]
        bajo <- ifelse(primero_es_bajo, primero[utiles], segundo[utiles])
        alto <- ifelse(primero_es_bajo, segundo[utiles], primero[utiles])
        frecuencia_alta <- frecuencia_unidad[alto]
        distancia_util <- distancia[utiles]
        orden <- .orden_por_bytes(bajo, -frecuencia_alta)
        bajo_ordenado <- bajo[orden]
        alta_ordenada <- frecuencia_alta[orden]
        abre <- !duplicated(bajo_ordenado)
        tramo <- cumsum(abre)
        nodos <- bajo_ordenado[abre]
        maximos <- alta_ordenada[abre]
        ganador <- orden[abre]
        n_en_maximo <- tabulate(
          tramo[alta_ordenada == maximos[tramo]], nbins = length(nodos)
        )
        previa <- frecuencia[nodos]
        mejora <- maximos > previa
        iguala <- maximos == previa
        if (any(mejora)) {
          destino <- nodos[mejora]
          frecuencia[destino] <- maximos[mejora]
          hub[destino] <- alto[ganador[mejora]]
          distancias[destino] <- distancia_util[ganador[mejora]]
          origenes[destino] <- origen
          empates[destino] <- n_en_maximo[mejora] > 1L
        }
        if (any(iguala)) empates[nodos[iguala]] <- TRUE
      }
      if (sin_filtro) {
        mejor_frecuencia_sin_filtro <<- frecuencia
        mejor_hub_sin_filtro <<- hub
        mejor_distancia_sin_filtro <<- distancias
        empate_mejor_hub_sin_filtro <<- empates
        mejor_origen_sin_filtro <<- origenes
      } else {
        mejor_frecuencia <<- frecuencia
        mejor_hub <<- hub
        mejor_distancia <<- distancias
        empate_mejor_hub <<- empates
        mejor_origen <<- origenes
      }
      invisible(NULL)
    }
    registrar_candidatos <- function(fila_1, fila_2, distancia,
                                     edicion_corta = FALSE) {
      origen <- if (edicion_corta) {
        "distancia_edicion_corta"
      } else {
        "distancia"
      }
      if (edicion_corta) {
        distancias_jw <- .distancias_pares_duplicados(
          valores_norm[fila_1], valores_norm[fila_2], metodo, nucleos, p
        )
        no_cubiertos <- is.finite(distancias_jw) & distancias_jw > umbral
        frecuencia_1 <- frecuencia_unidad[fila_1]
        frecuencia_2 <- frecuencia_unidad[fila_2]
        menor <- pmin(frecuencia_1, frecuencia_2)
        mayor <- pmax(frecuencia_1, frecuencia_2)
        cumple_frecuencia <- menor / sum(presentes) <=
          umbral_variante_rara & mayor / menor >= min_asimetria_variante &
          mayor / sum(presentes) >= min_participacion_dominante
        n_candidatos_edicion_corta <<- n_candidatos_edicion_corta +
          sum(no_cubiertos)
        n_descartados_frecuencia_edicion_corta <<-
          n_descartados_frecuencia_edicion_corta +
          sum(no_cubiertos & !cumple_frecuencia)
        conservar <- no_cubiertos & cumple_frecuencia
        if (!any(conservar)) return(invisible(NULL))
        fila_1 <- fila_1[conservar]
        fila_2 <- fila_2[conservar]
        distancia <- distancia[conservar]
      }
      if (hay_firmas_numericas_distintas) {
        actualizar_estrellas(
          fila_1, fila_2, distancia, sin_filtro = TRUE, origen = origen
        )
      }
      compatibles <- firmas_numericas[fila_1] == firmas_numericas[fila_2]
      n_pares_descartados_numeros <<- n_pares_descartados_numeros +
        sum(!compatibles)
      if (!any(compatibles)) return(invisible(NULL))
      fila_1 <- fila_1[compatibles]
      fila_2 <- fila_2[compatibles]
      distancia <- distancia[compatibles]
      # El filtro mira los tokens de las formas escritas -`frecuencias_token`
      # cuenta por forma- y el par llega en unidades: se lee la forma
      # representante de cada una, la misma que el grupo publica.
      forma_1 <- representantes[fila_1]
      forma_2 <- representantes[fila_2]
      del_formato <- vapply(seq_along(fila_1), function(k) {
        .diferencia_sistematica_vocabulario(
          crudos[[forma_1[[k]]]], crudos[[forma_2[[k]]]],
          frecuencias_token, n_formas_token
        )
      }, logical(1L))
      n_pares_descartados_formato <<- n_pares_descartados_formato +
        sum(del_formato)
      if (all(del_formato)) return(invisible(NULL))
      fila_1 <- fila_1[!del_formato]
      fila_2 <- fila_2[!del_formato]
      distancia <- distancia[!del_formato]
      registrar_equifrecuentes(fila_1, fila_2, distancia)
      n_candidatos_distancia <<- n_candidatos_distancia + length(fila_1)
      actualizar_estrellas(fila_1, fila_2, distancia, origen = origen)
      invisible(NULL)
    }
    .comparar_bloques_duplicados(
      valores_norm[seq_len(max_unidades)], seq_len(max_unidades),
      metodo, umbral, bloque = min(1000L, max_unidades), max_resultados = 1L,
      on_pairs = registrar_candidatos, nucleos = nucleos, p = p,
      solo_pares = TRUE
    )
    # Con el umbral Jaro--Winkler vigente, una sustitucion entra siempre desde
    # siete caracteres. La ruta de edicion cubre la zona ciega hasta seis.
    max_largo_edicion_corta <- 6L
    indices_cortos <- which(
      seq_len(n_unidades) <= max_unidades &
        .nchar_texto_seguro(valores_norm) <=
          max_largo_edicion_corta
    )
    if (length(indices_cortos) > 1L) {
      .comparar_bloques_duplicados(
        valores_norm[indices_cortos], indices_cortos,
        "lv", 1, bloque = min(1000L, length(indices_cortos)),
        max_resultados = 1L,
        on_pairs = function(fila_1, fila_2, distancia) {
          # Dos valores de un solo caracter distintos no son uno la errata del
          # otro: a esa longitud toda sustitucion es "un caracter de diferencia"
          # y no queda nada comun que se haya escrito mal. `A` y `B` de una
          # columna casi constante, o `M` y `F`, entraban como casi duplicados.
          dos_de_un_caracter <-
            .nchar_texto_seguro(valores_norm[fila_1]) == 1L &
            .nchar_texto_seguro(valores_norm[fila_2]) == 1L
          dos_de_un_caracter[is.na(dos_de_un_caracter)] <- FALSE
          if (any(dos_de_un_caracter)) {
            fila_1 <- fila_1[!dos_de_un_caracter]
            fila_2 <- fila_2[!dos_de_un_caracter]
            distancia <- distancia[!dos_de_un_caracter]
          }
          if (!length(fila_1)) return(invisible(NULL))
          registrar_candidatos(
            fila_1, fila_2, distancia, edicion_corta = TRUE
          )
        }, nucleos = nucleos, p = p, solo_pares = TRUE
      )
    }
    aristas_estrellas <- function(mejor_hub, mejor_distancia,
                                  empate_mejor_hub,
                                  origen = rep("distancia", n_unidades)) {
      # Solo sobreviven estrellas centradas en un maximo local unico. Una hoja
      # nunca se conecta a otra hoja ni a un nodo que ya depende de un tercero:
      # asi se evita el cierre transitivo de cadenas.
      hojas <- which(mejor_hub > 0L & !empate_mejor_hub)
      aristas <- hojas[vapply(hojas, function(hoja) {
        hub <- mejor_hub[[hoja]]
        mejor_hub[[hub]] == 0L && !empate_mejor_hub[[hub]]
      }, logical(1L))]
      if (!length(aristas)) return(data.frame(
        fila_1 = integer(), fila_2 = integer(), distancia = numeric(),
        origen = character(),
        stringsAsFactors = FALSE
      ))
      data.frame(
        fila_1 = representantes[mejor_hub[aristas]],
        fila_2 = representantes[aristas],
        distancia = mejor_distancia[aristas],
        origen = origen[aristas],
        stringsAsFactors = FALSE
      )
    }
    distancia_pares <- aristas_estrellas(
      mejor_hub, mejor_distancia, empate_mejor_hub, mejor_origen
    )
    if (hay_firmas_numericas_distintas) {
      distancia_pares_sin_filtro <- aristas_estrellas(
        mejor_hub_sin_filtro, mejor_distancia_sin_filtro,
        empate_mejor_hub_sin_filtro, mejor_origen_sin_filtro
      )
    } else {
      distancia_pares_sin_filtro <- distancia_pares
    }
  }
  todas_las_aristas <- rbind(
    pares,
    if (nrow(distancia_pares)) as.matrix(
      distancia_pares[, c("fila_1", "fila_2"), drop = FALSE]
    )
    else matrix(integer(), ncol = 2L)
  )
  componentes <- .unir_componentes_vocabulario(n_evaluados, todas_las_aristas)
  grupos <- split(seq_len(n_evaluados), componentes)
  grupos <- grupos[lengths(grupos) > 1L]
  tamano_grupo_maximo_numerico <- if (length(grupos)) {
    max(lengths(grupos))
  } else 0L
  proporcion_grupo_maximo_numerico <- if (n_evaluados) {
    tamano_grupo_maximo_numerico / n_evaluados
  } else 0
  aristas_sin_filtro <- rbind(
    pares,
    if (nrow(distancia_pares_sin_filtro)) as.matrix(
      distancia_pares_sin_filtro[, c("fila_1", "fila_2"), drop = FALSE]
    ) else matrix(integer(), ncol = 2L)
  )
  componentes_sin_filtro <- .unir_componentes_vocabulario(
    n_evaluados, aristas_sin_filtro
  )
  grupos_sin_filtro <- split(seq_len(n_evaluados), componentes_sin_filtro)
  grupos_sin_filtro <- grupos_sin_filtro[lengths(grupos_sin_filtro) > 1L]
  tamano_grupo_maximo <- if (length(grupos_sin_filtro)) {
    max(lengths(grupos_sin_filtro))
  } else tamano_grupo_maximo_numerico
  proporcion_grupo_maximo <- if (n_evaluados) {
    tamano_grupo_maximo / n_evaluados
  } else 0
  # Un vocabulario pequeno puede contener un grupo facil de inspeccionar, pero
  # un componente que ya tiene muchas variantes es una senal de que se esta
  # agrupando la columna entera. El limite se activa por cualquiera de esas dos
  # senales y solo suprime si ademas la proporcion es grande.
  min_valores_limite <- 20L
  min_tamano_grupo_limite <- 10L
  limite_aplicado <- n_evaluados >= min_valores_limite ||
    tamano_grupo_maximo >= min_tamano_grupo_limite
  # Las fusiones exactas siguen siendo evidencia util aunque `stringdist` no
  # este instalado; el limite evita solamente entregar grupos enormes cuando
  # el diagnostico de distancia esta disponible y puede haber encadenamiento.
  aplicable <- !limite_aplicado || !disponible ||
    proporcion_grupo_maximo <= max_proporcion_grupo
  # Ese limite mide el componente previo al filtro numerico, y es lo que una
  # familia numerada necesita: `Zona 01` ... `Zona 15` con frecuencias
  # desparejas forman un componente antes del filtro, el filtro los separa, y
  # medido despues la familia pasaria en pedazos. Pero el mismo componente
  # decidia tambien sobre los grupos SIN numeros de la columna, y a esos el
  # filtro nunca los une con una forma que tenga numeros: una arista de
  # distancia solo sobrevive entre firmas numericas iguales, y la de un texto
  # sin digitos es vacia. Medido: 40 codigos `valor_n` desparejos junto a
  # `Montevideo` (90) y `Montevido` (4) abarcaban 0,930 del vocabulario, la
  # columna quedaba "no aplica" y la errata, que sola se publica, no salia.
  #
  # Por eso el limite de la columna decide sobre los grupos con numeros, y un
  # grupo sin numeros se juzga ademas con el mismo limite medido sobre los
  # grupos sin numeros, con el mismo vocabulario de denominador: lo que la
  # columna diria si la familia numerada no se encadenara. Solo rescata, nunca
  # suprime: si el limite de la columna admite, todo sale como antes, y una
  # cadena sin numeros que sola no aplica tampoco aplica aca.
  con_numeros_unidad <- nzchar(firmas_numericas)
  grupo_con_numeros <- vapply(grupos, function(indices) {
    any(con_numeros_unidad[clases[indices]])
  }, logical(1L))
  tamano_grupo_maximo_sin_numeros <- if (any(!grupo_con_numeros)) {
    max(lengths(grupos[!grupo_con_numeros]))
  } else 0L
  proporcion_grupo_maximo_sin_numeros <- if (n_evaluados) {
    tamano_grupo_maximo_sin_numeros / n_evaluados
  } else 0
  aplicable_sin_numeros <- !disponible ||
    !(n_evaluados >= min_valores_limite ||
        tamano_grupo_maximo_sin_numeros >= min_tamano_grupo_limite) ||
    proporcion_grupo_maximo_sin_numeros <= max_proporcion_grupo
  admitido_por_limite <- function(con_numeros) {
    aplicable | (!con_numeros & aplicable_sin_numeros)
  }
  # Los hallazgos que saldrian si el limite admitiera la columna, para la fila
  # de cobertura: con la misma regla del piso de asimetria, sin armar los
  # grupos, que pueden ser enormes. Sin ningun grupo, el diagnostico informa
  # que no se formaron, que tambien es un hallazgo.
  descartados <- character()
  if (!aplicable) {
    admitidos <- admitido_por_limite(grupo_con_numeros)
    publicable <- function(indices) {
      if (nrow(pares) > 0L && any(pares[, 1L] %in% indices & pares[, 2L] %in% indices)) {
        return(TRUE)
      }
      asimetria <- max(frecuencias[indices]) / min(frecuencias[indices])
      !is.finite(asimetria) || asimetria >= min_asimetria_general
    }
    if (any(vapply(grupos[!admitidos], publicable, logical(1L))) ||
        (!any(vapply(grupos[admitidos], publicable, logical(1L))) && disponible &&
           (n_pares_descartados_numeros > 0L || n_candidatos_distancia > 0L))) {
      descartados <- "casi_duplicados_vocabulario"
    }
    grupos <- grupos[admitidos]
  }
  # Se declara si hubo algo sin numeros que juzgar aparte: sin eso, el motivo
  # de "no aplica" no puede decir a que parte de la columna se refiere.
  evaluado_aparte_sin_numeros <- !aplicable && length(grupos) > 0L
  grupos_publicados <- list()
  if (!length(grupos)) {
    grupos_salida <- list()
  } else {
    grupos_salida <- lapply(grupos, function(indices) {
      frecuencias_grupo <- frecuencias[indices]
      distancias_grupo <- distancia_pares[
        distancia_pares$fila_1 %in% indices &
          distancia_pares$fila_2 %in% indices, "distancia"
      ]
      indices_unidades <- unique(clases[indices])
      exacta <- nrow(pares) > 0L && any(
        pares[, 1L] %in% indices & pares[, 2L] %in% indices
      )
      por_distancia <- length(distancias_grupo) > 0L
      aristas_grupo <- distancia_pares[
        distancia_pares$fila_1 %in% indices &
          distancia_pares$fila_2 %in% indices, , drop = FALSE
      ]
      usa_edicion_corta <- por_distancia &&
        any(aristas_grupo$origen == "distancia_edicion_corta")
      frecuencias_minoritarias <- frecuencias_grupo[
        frecuencias_grupo < max(frecuencias_grupo)
      ]
      distancia_total <- if (por_distancia &&
          length(indices_unidades) > 1L) {
        matriz <- as.matrix(.matriz_distancias_duplicados(
          valores_norm[indices_unidades], valores_norm[indices_unidades],
          metodo, nucleos, p
        ))
        valores <- matriz[upper.tri(matriz)]
        valores[is.finite(valores)]
      } else numeric()
      list(
        variantes = crudos[indices], variantes_publicables = publicables[indices], frecuencias = frecuencias_grupo,
        asimetria = max(frecuencias_grupo) / min(frecuencias_grupo),
        asimetria_minima = if (length(frecuencias_minoritarias)) {
          max(frecuencias_grupo) / max(frecuencias_minoritarias)
        } else NA_real_,
        participacion_variante_minoritaria_maxima = if (
          length(frecuencias_minoritarias)
        ) {
          max(frecuencias_minoritarias) / sum(presentes)
        } else NA_real_,
        usa_edicion_corta = usa_edicion_corta,
        distancia_minima = if (length(distancia_total)) {
          min(distancia_total)
        } else NA_real_,
        distancia_maxima = if (length(distancia_total)) {
          max(distancia_total)
        } else NA_real_,
        clase_diferencia = if (!por_distancia) {
          "normalizacion_exacta"
        } else {
          clases_aristas <- vapply(seq_len(nrow(aristas_grupo)), function(j) {
            .clase_diferencia_vocabulario(
              crudos[[aristas_grupo$fila_1[[j]]]],
              crudos[[aristas_grupo$fila_2[[j]]]]
            )
          }, character(1L))
          if (!length(clases_aristas)) "indeterminada" else
            if (all(clases_aristas == "dentro_de_palabra")) {
              "dentro_de_palabra"
            } else if (all(clases_aristas == "token_completo")) {
              "token_completo"
            } else if (all(clases_aristas == "token_unico")) {
              "token_unico"
            } else "mixta"
        },
        origen = paste(c(
          if (exacta) "normalizacion" else character(),
          if (por_distancia && !usa_edicion_corta) "distancia" else character(),
          if (usa_edicion_corta) "distancia_edicion_corta" else character()
        ), collapse = "+")
      )
    })
    # Piso de asimetria, y SOLO para los grupos que se formaron por distancia.
    #
    # Sin el, cualquier par dentro del umbral se abre con cualquier desbalance, y
    # una asimetria de 1,5 es evidencia muy floja de una errata: significa que
    # las dos formas son casi igual de comunes. Medido sobre tablas limpias y
    # sobre erratas sembradas, la separacion es limpia:
    #
    #   falsos positivos (este/oeste)            asimetria 1,0 a 1,5
    #   erratas reales (Montevideo/Montevido)    asimetria 9,0 a 66,7
    #
    # Pero el piso NO puede aplicarse a los grupos que se formaron porque su
    # forma normalizada coincide. `Montevideo`, `MONTEVIDEO` y `Montevideo ` son
    # tres grafias del mismo valor, y con una aparicion cada una su asimetria es
    # 1,0: es una deteccion real y aplicarle el piso la mataria. Ahi la
    # diferencia no es una conjetura sobre una errata, es una equivalencia
    # comprobada.
    #
    # Y el costo de este piso, que hay que declarar en vez de esconder: una
    # errata SISTEMATICA que afecta a la mitad de los registros tiene asimetria
    # cercana a 1 y deja de informarse. `Montevideo` cinco veces contra
    # `Montevido` cinco veces es un caso real -dos operadores, una plantilla
    # rota- y es mas grave que el falso positivo que el piso evita. Por eso los
    # grupos descartados por el piso no desaparecen: se cuentan y el alcance los
    # declara.
    conserva <- vapply(grupos_salida, function(grupo) {
      solo_por_distancia <- !grepl("normalizacion", grupo$origen, fixed = TRUE, useBytes = TRUE)
      if (!solo_por_distancia) return(TRUE)
      asimetria <- grupo$asimetria
      !is.finite(asimetria) || asimetria >= min_asimetria_general
    }, logical(1L))
    n_grupos_bajo_piso <- sum(!conserva)
    grupos_salida <- grupos_salida[conserva]
    grupos_publicados <- grupos[conserva]
  }
  if (length(grupos_salida)) {
    orden <- .orden_por_bytes(-vapply(grupos_salida, `[[`, numeric(1L), "asimetria"),
                   seq_along(grupos_salida))
    grupos_salida <- grupos_salida[orden]
  }
  if (!exists("n_grupos_bajo_piso", inherits = FALSE)) n_grupos_bajo_piso <- 0L
  # Cada par cercano se declara una sola vez, y lo que se decide es el PAR, no
  # el grupo: un par esta declarado si el camino principal publico sus dos
  # extremos en un mismo grupo, y de los demas sale todo lo que esta via
  # publica -los grupos que cuenta N, los pares que cuenta M, la asimetria y
  # las distancias de cada grupo-. Una sola definicion para las tres cosas.
  #
  # Antes se decidia por candidato entero: se descartaba solo si todas sus
  # formas estaban en un mismo grupo publicado. Con una tercera forma colgando
  # de la pareja publicada el candidato ya no cabia entero y se contaba con la
  # pareja adentro. Medido: `Montevideo` (100), `Montevido` (50) y
  # `Montividoo` (50) publicaban [Montevideo / Montevido] y, en la misma
  # salida, "1 grupo de formas cercanas no se formo... 2 pares", que contaba
  # esa misma pareja; con el detector encendido salia otra vez dentro de
  # [Montevideo / Montevido / Montividoo]. Y al reves: si la pareja publicada
  # empujaba la asimetria del candidato por encima del tope, el par que
  # quedaba suelto no se declaraba en ningun lado.
  #
  # La forma que comparten el grupo publicado y el par que no lo esta se
  # nombra en los dos, como ya pasa con una clase exacta empatada con su
  # vecina: el camino principal publica la clase y esta via la pareja, con las
  # grafias de la clase. Sacar la forma compartida dejaria al par sin uno de
  # sus extremos, o sea sin declarar.
  #
  # `grupos_publicados` es posterior al piso y al limite, asi que lo que el
  # piso deja afuera no esta ahi y se sigue contando: esta via cubre
  # justamente eso. Descartar por tocar una clase, en cambio, callaba la
  # pareja empatada: sin centro de frecuencia no hay arista, el camino
  # principal publica solo la clase, y la pareja no salia ni en la fila de
  # cobertura ni, con el detector encendido, como hallazgo. Y en el borde del
  # piso (`Montevideo` (50) contra `Montevido` (25) da 2, que llega al piso
  # sin pasar el tope) la pareja esta publicada y no se cuenta.
  grupo_publicado_forma <- integer(n_evaluados)
  for (k in seq_along(grupos_publicados)) {
    grupo_publicado_forma[grupos_publicados[[k]]] <- k
  }
  grupo_extremo_1 <- grupo_publicado_forma[pares_equifrecuentes_1]
  grupo_extremo_2 <- grupo_publicado_forma[pares_equifrecuentes_2]
  par_sin_declarar <- !(grupo_extremo_1 > 0L &
                          grupo_extremo_1 == grupo_extremo_2)
  # Los componentes se arman sobre unidades, y el candidato sale en formas:
  # cada forma va al componente de su unidad, igual que los grupos del
  # camino principal salen de `split(seq_len(n_evaluados), componentes)`.
  # Los pares se recorren en el orden en que se registraron, asi que sin
  # pares declarados los componentes -y el orden de los grupos- son los de
  # siempre. Y un par publicado tampoco une componentes: dos empates que solo
  # se tocan por una pareja que el camino principal ya formo son dos grupos
  # que no se formaron, no uno con la pareja adentro.
  unidad_extremo_1 <- clases[pares_equifrecuentes_1]
  unidad_extremo_2 <- clases[pares_equifrecuentes_2]
  unidad_activa <- logical(n_unidades)
  unidad_activa[c(unidad_extremo_1[par_sin_declarar],
                  unidad_extremo_2[par_sin_declarar])] <- TRUE
  componentes_equifrecuentes <- .unir_componentes_vocabulario(
    n_unidades,
    cbind(unidad_extremo_1, unidad_extremo_2)[par_sin_declarar, , drop = FALSE]
  )
  cadenas_sobre_el_tope <- list()
  grupos_equifrecuentes_candidatos <- if (length(unidad_activa)) {
    # Las variantes que se publican y sus frecuencias son de formas. La
    # asimetria no: es de unidades, la misma con que `registrar_equifrecuentes()`
    # admitio cada par. Por forma, una clase exacta reparte su unidad entre
    # grafias, y `MONTEVIDEO` (10) + `Montevideo` (40) contra `Montevido` (50),
    # que es un empate, daba 5 y el candidato se perdia.
    componente_forma <- componentes_equifrecuentes[clases]
    activa_forma <- unidad_activa[clases]
    candidatos <- split(which(activa_forma), componente_forma[activa_forma])
    dentro_del_tope <- function(indices) {
      frecuencias_unidades <- frecuencia_unidad[unique(clases[indices])]
      length(indices) > 1L &&
        max(frecuencias_unidades) / min(frecuencias_unidades) <=
          max_asimetria_equifrecuente
    }
    # Lo que el tope deja afuera tambien se declara: cada par esta dentro del
    # tope, pero la cadena que forman lo pasa de punta a punta -25, 20 y 10
    # con tope 2- y no se agrupa. Sin declararlos, esos pares no salian en
    # ningun lado.
    cadenas_sobre_el_tope <- Filter(Negate(dentro_del_tope), candidatos)
    Filter(dentro_del_tope, candidatos)
  } else list()
  # La misma regla del limite, y no una segunda: las aristas equifrecuentes se
  # registran despues del filtro numerico, asi que un candidato tampoco mezcla
  # formas con y sin numeros. Sus indices son de formas, como los de `grupos`.
  if (!aplicable && length(grupos_equifrecuentes_candidatos)) {
    admitidos <- admitido_por_limite(vapply(
      grupos_equifrecuentes_candidatos,
      function(indices) any(con_numeros_unidad[clases[indices]]), logical(1L)
    ))
    if (isTRUE(detectar_variantes_equifrecuentes) && !all(admitidos)) {
      descartados <- c(descartados, "variantes_equifrecuentes_vocabulario")
    }
    grupos_equifrecuentes_candidatos <- grupos_equifrecuentes_candidatos[admitidos]
    evaluado_aparte_sin_numeros <- evaluado_aparte_sin_numeros ||
      length(grupos_equifrecuentes_candidatos) > 0L
  }
  # Una cadena fuera del limite ya la declara la fila de "no aplica" de la
  # columna; se cuentan las que el limite admite, con la misma regla.
  if (!aplicable && length(cadenas_sobre_el_tope)) {
    cadenas_sobre_el_tope <- cadenas_sobre_el_tope[
      admitido_por_limite(vapply(
        cadenas_sobre_el_tope,
        function(indices) any(con_numeros_unidad[clases[indices]]), logical(1L)
      ))
    ]
  }
  # La fila de cobertura dice "N grupos de formas cercanas no se formaron...
  # Se identificaron M pares", y M se lee como los pares de esos N grupos. Se
  # cuentan entonces solo los pares sin declarar con los dos extremos en un
  # candidato que quedo contado: no los que el camino principal ya publico
  # -aunque el candidato toque ese grupo por otra forma, sus dos extremos
  # pueden caer adentro-, ni los de una cadena que el filtro de asimetria o
  # el limite dejaron afuera. Medido: con la estrella `Zona A`..`Zona O`
  # publicada, sus hojas empatadas sumaban 91 de los 507 pares que se
  # atribuian a otros dos grupos.
  formas_contadas <- unlist(grupos_equifrecuentes_candidatos, use.names = FALSE)
  n_pares_equifrecuentes <- sum(
    par_sin_declarar &
      pares_equifrecuentes_1 %in% formas_contadas &
      pares_equifrecuentes_2 %in% formas_contadas
  )
  # Los pares de las cadenas, contados con la misma definicion: sin declarar
  # por el camino principal y con los dos extremos en una cadena. Una cadena
  # es otro componente que los candidatos contados, asi que ningun par entra
  # en las dos cuentas.
  formas_en_cadenas <- unlist(cadenas_sobre_el_tope, use.names = FALSE)
  n_pares_cadenas_equifrecuentes <- sum(
    par_sin_declarar &
      pares_equifrecuentes_1 %in% formas_en_cadenas &
      pares_equifrecuentes_2 %in% formas_en_cadenas
  )
  grupos_equifrecuentes <- list()
  if (isTRUE(detectar_variantes_equifrecuentes) &&
      length(grupos_equifrecuentes_candidatos)) {
    grupos_equifrecuentes <- lapply(
      grupos_equifrecuentes_candidatos,
      function(indices) {
        aristas <- which(
          par_sin_declarar &
            pares_equifrecuentes_1 %in% indices &
            pares_equifrecuentes_2 %in% indices
        )
        frecuencias_grupo <- frecuencias[indices]
        # La asimetria que se publica es la que el criterio acoto: la
        # evidencia la declara junto a `max_asimetria_equifrecuente`.
        frecuencias_unidades <- frecuencia_unidad[unique(clases[indices])]
        distancias_grupo <- distancias_equifrecuentes[aristas]
        clases_aristas <- vapply(aristas, function(j) {
          .clase_diferencia_vocabulario(
            crudos[[pares_equifrecuentes_1[[j]]]],
            crudos[[pares_equifrecuentes_2[[j]]]]
          )
        }, character(1L))
        clase <- if (!length(clases_aristas)) "indeterminada" else
          if (all(clases_aristas == "dentro_de_palabra")) {
            "dentro_de_palabra"
          } else if (all(clases_aristas == "token_completo")) {
            "token_completo"
          } else if (all(clases_aristas == "token_unico")) {
            "token_unico"
          } else "mixta"
        list(
          variantes = crudos[indices], variantes_publicables = publicables[indices], frecuencias = frecuencias_grupo,
          asimetria = max(frecuencias_unidades) / min(frecuencias_unidades),
          distancia_minima = if (length(distancias_grupo)) {
            min(distancias_grupo)
          } else NA_real_,
          distancia_maxima = if (length(distancias_grupo)) {
            max(distancias_grupo)
          } else NA_real_,
          clase_diferencia = clase,
          origen = "distancia_equifrecuente"
        )
      }
    )
  }
  list(
    grupos = grupos_salida,
    grupos_equifrecuentes = grupos_equifrecuentes,
    alcance = list(
      n_valores_distintos = n_total,
      n_excluidos_faltantes_disfrazados = n_excluidos_faltantes,
      n_valores_evaluados = n_evaluados,
      n_unidades_normalizadas = n_unidades,
      n_unidades_comparadas = if (disponible) max_unidades else 0L,
       n_unidades_sin_comparar = max(
         0L, n_unidades - if (disponible) max_unidades else 0L
       ),
      n_pares_posibles = if (n_unidades) choose(n_unidades, 2L) else 0,
      n_pares_comparados = if (disponible && max_unidades > 1L) {
        choose(max_unidades, 2L)
      } else 0,
      n_pares_sin_comparar = (if (n_unidades) choose(n_unidades, 2L) else 0) -
        (if (disponible && max_unidades > 1L) choose(max_unidades, 2L) else 0),
      truncado = n_evaluados < n_total || max_unidades < n_unidades,
       trabajo_estimado = trabajo_posible,
       trabajo_comparado = if (disponible) trabajo_comparado else 0,
       trabajo_sin_comparar = if (disponible) trabajo_sin_comparar else
         trabajo_posible,
      unidad_trabajo = "comparaciones de caracter",
      max_trabajo = max_trabajo,
      max_largo_valor = max_largo_valor,
      largo_excedido = FALSE,
      n_valores_largos = 0L,
      n_filas_largas = 0L,
      largo_maximo = largo_maximo_comparado,
      motivo_presupuesto = motivo_presupuesto,
      distancia_disponible = disponible,
      motivo_distancia = if (disponible) "" else
        "No se calcul\u00f3 la distancia: falta el paquete opcional 'stringdist'.",
      metodo = metodo, p = p, umbral = umbral,
      max_valores = max_valores, max_pares = max_pares,
      max_proporcion_grupo = max_proporcion_grupo,
      min_valores_limite = min_valores_limite,
      min_tamano_grupo_limite = min_tamano_grupo_limite,
      limite_aplicado = limite_aplicado,
      descartados = descartados,
      tamano_grupo_maximo = tamano_grupo_maximo,
      proporcion_grupo_maximo = proporcion_grupo_maximo,
      tamano_grupo_maximo_numerico = tamano_grupo_maximo_numerico,
      proporcion_grupo_maximo_numerico = proporcion_grupo_maximo_numerico,
      tamano_grupo_maximo_sin_numeros = tamano_grupo_maximo_sin_numeros,
      proporcion_grupo_maximo_sin_numeros = proporcion_grupo_maximo_sin_numeros,
      aplicable_sin_numeros = aplicable_sin_numeros,
      evaluado_aparte_sin_numeros = evaluado_aparte_sin_numeros,
      n_candidatos_distancia = n_candidatos_distancia,
      n_candidatos_edicion_corta = n_candidatos_edicion_corta,
      n_descartados_frecuencia_edicion_corta =
        n_descartados_frecuencia_edicion_corta,
      max_largo_edicion_corta = 6L,
      max_distancia_edicion_corta = 1L,
      umbral_variante_rara = umbral_variante_rara,
      min_asimetria_variante = min_asimetria_variante,
      min_asimetria_general = min_asimetria_general,
      n_grupos_bajo_piso_asimetria = as.integer(n_grupos_bajo_piso),
      n_grupos_sin_variante_rara = as.integer(
        length(grupos_equifrecuentes_candidatos)
      ),
      n_pares_equifrecuentes = as.numeric(n_pares_equifrecuentes),
      n_pares_cadenas_equifrecuentes = as.numeric(n_pares_cadenas_equifrecuentes),
      max_asimetria_equifrecuente = max_asimetria_equifrecuente,
      min_participacion_dominante = min_participacion_dominante,
      n_pares_descartados_numeros = n_pares_descartados_numeros,
      n_pares_descartados_formato = n_pares_descartados_formato,
      motivo_grupos = if (disponible && n_candidatos_distancia > 0L &&
          !nrow(distancia_pares)) "sin_asimetria" else "",
      aplicable = aplicable
    )
  )
}

.hallazgos_casi_duplicados_vocabulario <- function(
    datos, columnas, perfil, resultados = NULL, max_proporcion_grupo = 0.5,
    umbral_variante_rara = 0.05, min_asimetria_variante = 10,
    min_asimetria_general = 2, min_participacion_dominante = 0.5,
    detectar_variantes_equifrecuentes = FALSE,
    max_asimetria_equifrecuente = 2, max_trabajo = 2e10,
    max_largo_valor = .MAX_LARGO_VALOR_CASI_DUPLICADOS) {
  max_grupos_mostrados <- 20L
  max_variantes_mostradas <- 20L
  hallazgos <- list()
  cobertura <- list()
  for (i in seq_along(datos)) {
    excluir <- if (!is.null(resultados) && length(resultados) >= i &&
        !is.null(resultados[[i]]$faltantes_disfrazados$mascara)) {
      resultados[[i]]$faltantes_disfrazados$mascara
    } else NULL
    grupos <- .grupos_casi_duplicados_vocabulario(
      datos[[i]], perfil, columnas[[i]],
      max_proporcion_grupo = max_proporcion_grupo,
      umbral_variante_rara = umbral_variante_rara,
      min_asimetria_variante = min_asimetria_variante,
      min_asimetria_general = min_asimetria_general,
      min_participacion_dominante = min_participacion_dominante,
      detectar_variantes_equifrecuentes = detectar_variantes_equifrecuentes,
      max_asimetria_equifrecuente = max_asimetria_equifrecuente,
      max_trabajo = max_trabajo,
      max_largo_valor = max_largo_valor,
      excluir = excluir
    )
    if (!is.null(grupos) && !isTRUE(grupos$alcance$distancia_disponible)) {
      cobertura[[length(cobertura) + 1L]] <- .nuevo_diagnostico_no_evaluado(
        "proximidad_vocabulario", columnas[[i]],
        "No se pudo evaluar la proximidad del vocabulario: falta el paquete opcional 'stringdist'.",
        "Instalar el paquete 'stringdist' para comparar valores cercanos del vocabulario.",
        "stringdist"
      )
    }
    if (is.null(grupos)) next
    alcance <- grupos$alcance
    if (isTRUE(alcance$largo_excedido)) {
      cobertura[[length(cobertura) + 1L]] <- .nuevo_diagnostico_no_evaluado(
        "proximidad_vocabulario", columnas[[i]],
        paste0(
          "No se evalu\u00f3 la proximidad del vocabulario: ",
          alcance$n_valores_largos,
          if (alcance$n_valores_largos == 1L) " valor distinto en " else " valores distintos en ",
          alcance$n_filas_largas,
          if (alcance$n_filas_largas == 1L) " fila supera `max_largo_valor_vocabulario = " else
            " filas superan `max_largo_valor_vocabulario = ",
          alcance$max_largo_valor, "` caracteres; el largo m\u00e1ximo observado es ",
          alcance$largo_maximo,
          ". La columna completa qued\u00f3 fuera de la comparaci\u00f3n para no usar",
          " una distancia de edici\u00f3n que no discrimina bien textos largos."
        ),
        paste0(
          "Subir `max_largo_valor_vocabulario` si la columna contiene valores",
          " que deben compararse, o usar `Inf` expl\u00edcitamente para recuperar",
          " el comportamiento anterior sin tope."
        ),
        # La columna entera quedo sin comparar: decide todo lo suyo.
        dependencia = "texto_largo_no_evaluado", columnas = columnas[[i]]
      )
      next
    }
    # Sin `stringdist` no se compara ningun par, y el recorte por presupuesto es
    # un efecto de eso: la fila decia "se comparo entre si a las 0 primeras" y
    # recomendaba subir `max_trabajo_vocabulario`, que no arregla nada. La fila
    # de la dependencia que falta, de arriba, ya dice lo que hay que hacer.
    if (isTRUE(alcance$truncado) && isTRUE(alcance$distancia_disponible)) {
      cobertura[[length(cobertura) + 1L]] <- .nuevo_diagnostico_no_evaluado(
        "proximidad_vocabulario", columnas[[i]],
        # "Unidades" nombraba dos cosas distintas en la misma frase -formas
        # normalizadas y unidades de trabajo-, y quedaban una al lado de la
        # otra. Las formas se llaman formas.
        paste0(
          "El vocabulario excede el alcance de comparaci\u00f3n: se evaluaron ",
          .miles_trabajo(alcance$n_valores_evaluados), " de ",
          .miles_trabajo(alcance$n_valores_distintos),
          if (alcance$n_valores_distintos == 1L) " valor distinto, que es " else " valores distintos, que son ",
          .miles_trabajo(alcance$n_unidades_normalizadas),
          if (alcance$n_unidades_normalizadas == 1L) " forma normalizada, y se compar\u00f3 entre s\u00ed a la " else " formas normalizadas, y se compar\u00f3 entre s\u00ed a las ",
          .miles_trabajo(alcance$n_unidades_comparadas),
          if (alcance$n_unidades_comparadas == 1L) " primera en orden alfab\u00e9tico. Eso es " else " primeras en orden alfab\u00e9tico. Eso son ",
          .miles_trabajo(alcance$n_pares_comparados), " de ",
          .miles_trabajo(alcance$n_pares_posibles),
          if (alcance$n_pares_posibles == 1L) " par posible y " else " pares posibles y ",
          .miles_trabajo(alcance$trabajo_comparado), " de ",
          .miles_trabajo(alcance$trabajo_estimado),
          " ", alcance$unidad_trabajo, ". Quedaron ",
          .miles_trabajo(alcance$n_unidades_sin_comparar),
          if (alcance$n_unidades_sin_comparar == 1L) " forma y " else " formas y ",
          .miles_trabajo(alcance$n_pares_sin_comparar),
          if (alcance$n_pares_sin_comparar == 1L) " par sin comparar por " else " pares sin comparar por ", alcance$motivo_presupuesto, "."
        ),
        # Decir cuantas formas quedaron afuera sin decir cuales son deja
        # suponer que se comparo una muestra. No lo es: el corte toma un tramo
        # del alfabeto, asi que lo que queda afuera son las formas que empiezan
        # mas adelante, no un subconjunto cualquiera.
        paste0(
          "Aumentar `max_trabajo_vocabulario` si se necesita cubrir m\u00e1s valores; ",
          "el l\u00edmite interno de pares no es un argumento de `perfilar()`. Tambi\u00e9n ",
          "se puede dividir el vocabulario en ",
          "subconjuntos con significado com\u00fan. Las formas comparadas son las ",
          "primeras en orden alfab\u00e9tico, no una muestra: lo que queda afuera es ",
          "el tramo final del alfabeto. El resultado no depende del orden de ",
          "las filas."
        ),
        # El tope que corto el insumo, como la dependencia: la comparacion de
        # perfiles no afirma lo que este diagnostico no recorrio entero. No
        # registra el corte: lo que queda afuera es el final del alfabeto, y
        # donde empieza depende de todos los valores. La misma cuenta con los
        # mismos largos puede ser otro tramo, y decir cual es decir valores.
        dependencia = "max_trabajo_vocabulario"
      )
    }
    # Los grupos que el piso de asimetria descarto no desaparecen: se declaran.
    # Un error sistematico que afecta al 40 % de los registros tiene asimetria
    # 1,5 y cae bajo el piso; el piso existe porque `este`/`oeste` tambien cae
    # ahi, y por la forma son indistinguibles. Lo honesto no es elegir cual
    # sacrificar en silencio, es decir cuantos quedaron afuera.
    if (isTRUE(alcance$n_grupos_bajo_piso_asimetria > 0L)) {
      cobertura[[length(cobertura) + 1L]] <- .nuevo_diagnostico_no_evaluado(
        "proximidad_vocabulario", columnas[[i]],
        paste0(
          alcance$n_grupos_bajo_piso_asimetria,
          if (alcance$n_grupos_bajo_piso_asimetria == 1L) {
            " grupo de valores cercanos no se inform\u00f3"
          } else " grupos de valores cercanos no se informaron",
          " porque su asimetr\u00eda de frecuencias qued\u00f3 por debajo de ",
          .formatear_numero_publicado(alcance$min_asimetria_general),
          ": las formas son casi igual de comunes y no se puede distinguir una",
          " errata sistem\u00e1tica de dos valores leg\u00edtimamente parecidos."
        ),
        paste0(
          "Bajar `min_asimetria_vocabulario` si en esta columna interesan las",
          " variantes de frecuencia pareja, sabiendo que aumenta el ruido."
        )
      )
    }
    # Con la columna fuera del limite, los candidatos que quedan son los sin
    # numeros que se juzgaron aparte; los demas ya no se cuentan. Las cadenas
    # que pasan el tope de punta a punta van en la misma fila, en una
    # clausula aparte, y la fila sale tambien si son lo unico que hay: cada
    # par cercano se declara en algun lado.
    n_pares_cadenas <- alcance$n_pares_cadenas_equifrecuentes
    hay_cadenas <- isTRUE(n_pares_cadenas > 0)
    hay_sin_variante_rara <- isTRUE(alcance$n_grupos_sin_variante_rara > 0L) &&
      (isTRUE(alcance$aplicable) ||
         isTRUE(alcance$evaluado_aparte_sin_numeros))
    if (hay_sin_variante_rara || hay_cadenas) {
      tope_equifrecuente <- formatC(
        alcance$max_asimetria_equifrecuente, format = "f", digits = 1
      )
      nueva_cobertura <- .nuevo_diagnostico_no_evaluado(
        "proximidad_vocabulario", columnas[[i]],
        paste0(
          if (hay_sin_variante_rara) paste0(
            alcance$n_grupos_sin_variante_rara,
            if (alcance$n_grupos_sin_variante_rara == 1L) {
              " grupo de formas cercanas no se form\u00f3"
            } else " grupos de formas cercanas no se formaron",
            " porque sus frecuencias fueron parecidas: el criterio de variante",
            " rara no pudo distinguir una forma correcta de otra.",
            if (alcance$n_pares_equifrecuentes == 1L) {
              " Se identific\u00f3 "
            } else " Se identificaron ",
            .formatear_numero_publicado(alcance$n_pares_equifrecuentes),
            if (alcance$n_pares_equifrecuentes == 1L) " par cercano con asimetr\u00eda <= " else " pares cercanos con asimetr\u00eda <= ",
            tope_equifrecuente, "."
          ),
          if (hay_cadenas) paste0(
            if (hay_sin_variante_rara) {
              if (n_pares_cadenas == 1) " Otro " else " Otros "
            } else "",
            .formatear_numero_publicado(n_pares_cadenas),
            if (n_pares_cadenas == 1) {
              paste0(
                " par cercano, con asimetr\u00eda <= ", tope_equifrecuente,
                " entre sus formas, forma parte de una cadena"
              )
            } else {
              paste0(
                " pares cercanos, con asimetr\u00eda <= ", tope_equifrecuente,
                " entre ellos, forman cadenas"
              )
            },
            " cuya asimetr\u00eda de punta a punta supera ", tope_equifrecuente,
            " y no se agrupan."
          )
        ),
        paste0(
          if (hay_sin_variante_rara) paste0(
            "Activar un detector de formas equifrecuentes con conocimiento del ",
            "dominio, o revisar los pares manualmente; no se puede elegir una ",
            "forma correcta s\u00f3lo por su frecuencia."
          ),
          if (hay_sin_variante_rara && hay_cadenas) " ",
          if (hay_cadenas) paste0(
            "Las cadenas se pueden agrupar subiendo ",
            "`max_asimetria_equifrecuente_vocabulario`, o revisar sus pares ",
            "manualmente."
          )
        )
      )
      indice_cobertura <- which(vapply(cobertura, function(x) {
        identical(x$diagnostico[[1L]], "proximidad_vocabulario") &&
          isTRUE(.nombres_para_operar(x$columna[[1L]]) %in%
                 .nombres_para_operar(columnas[[i]]))
      }, logical(1L)))
      if (length(indice_cobertura)) {
        indice_cobertura <- indice_cobertura[[1L]]
        cobertura[[indice_cobertura]]$motivo <- paste(
          cobertura[[indice_cobertura]]$motivo,
          nueva_cobertura$motivo, sep = " "
        )
        cobertura[[indice_cobertura]]$como_resolverlo <- paste(
          cobertura[[indice_cobertura]]$como_resolverlo,
          nueva_cobertura$como_resolverlo, sep = " "
        )
      } else {
        cobertura[[length(cobertura) + 1L]] <- nueva_cobertura
      }
    }
    if (!isTRUE(alcance$aplicable)) {
      cobertura[[length(cobertura) + 1L]] <- .nuevo_diagnostico_no_evaluado(
        "proximidad_vocabulario", columnas[[i]],
        paste0(
          "El grupo candidato mayor abarca ",
          formatC(alcance$proporcion_grupo_maximo,
                  format = "f", digits = 3),
          if (isTRUE(alcance$evaluado_aparte_sin_numeros)) {
            # El motivo tiene que decir a que parte de la columna se
            # refiere: la misma columna publica un hallazgo con los grupos
            # sin numeros, y "no aplica" a secas lo contradiria.
            paste0(
              " del vocabulario y el diagn\u00f3stico no aplica a las formas",
              " con n\u00fameros. Las formas sin n\u00fameros, que el filtro",
              " num\u00e9rico nunca une con ellas, se evaluaron aparte: su",
              " grupo mayor abarca ",
              formatC(alcance$proporcion_grupo_maximo_sin_numeros,
                      format = "f", digits = 3),
              " del vocabulario."
            )
          } else " del vocabulario y el diagn\u00f3stico no aplica."
        ),
        paste0(
          "Usar una regla de dominio espec\u00edfica para la columna o ajustar ",
          "el criterio de agrupaci\u00f3n con conocimiento del vocabulario."
        ),
        # El tope que lo dejo sin correr, como la dependencia (ver la fila del
        # truncado, arriba). Lo que deja afuera es una clase entera de grupos:
        # los que tienen numeros, o todos si los demas tampoco entran.
        dependencia = "max_proporcion_grupo_vocabulario",
        columnas = columnas[[i]],
        # Los grupos se formaron y el tope los descarto: se sabe si entre ellos
        # habia un hallazgo. Lo que publica de los que evaluo aparte no depende
        # del tope.
        corte = .corte_grupo_mayor(columnas[[i]], alcance$descartados)
      )
    }
    hay_grupos <- length(grupos$grupos) > 0L
    hay_grupos_equifrecuentes <- length(grupos$grupos_equifrecuentes) > 0L
    resultado_negativo <- !hay_grupos &&
      isTRUE(alcance$distancia_disponible) &&
      !isTRUE(alcance$truncado) && isTRUE(alcance$aplicable) &&
       (identical(alcance$motivo_grupos, "sin_asimetria") ||
        isTRUE(alcance$n_pares_descartados_numeros > 0L))
    if (!hay_grupos && !resultado_negativo && !hay_grupos_equifrecuentes) next
    if (hay_grupos || resultado_negativo) {
    grupos_a_mostrar <- utils::head(grupos$grupos, max_grupos_mostrados)
    evidencia_grupos <- vapply(grupos_a_mostrar, function(grupo) {
      indices <- seq_len(min(length(grupo$variantes), max_variantes_mostradas))
      variantes <- paste(vapply(indices, function(j) {
        paste0(.escapar_texto_visible(.variante_publicable(grupo, j)), " (",
               .formatear_numero_publicado(grupo$frecuencias[[j]]), ")")
      }, character(1L)), collapse = " / ")
      if (length(grupo$variantes) > max_variantes_mostradas) {
        variantes <- paste0(
          variantes, " / ... ",
          .formatear_numero_publicado(
            length(grupo$variantes) - max_variantes_mostradas
            ),
            if (length(grupo$variantes) - max_variantes_mostradas == 1L) {
              " variante no mostrada"
            } else " variantes no mostradas"
        )
      }
      distancia <- if (is.finite(grupo$distancia_minima)) {
        paste0("; distancia_minima=", formatC(
          grupo$distancia_minima, format = "f", digits = 4
        ), "; distancia_maxima=", formatC(
          grupo$distancia_maxima, format = "f", digits = 4
        ))
      } else ""
      criterio_corto <- if (isTRUE(grupo$usa_edicion_corta)) {
        paste0(
          "; asimetria_minima=",
          formatC(grupo$asimetria_minima, format = "f", digits = 1),
          "; participacion_variante_minoritaria_maxima=",
          formatC(
            grupo$participacion_variante_minoritaria_maxima,
            format = "f", digits = 3
          )
        )
      } else ""
      # Cuantas de las formas del grupo son la dominante escrita de otra
      # manera. Sin esto, el grupo mezcla variantes de escritura con erratas y
      # el usuario no sabe si el arreglo es normalizar la columna o corregir
      # filas.
      n_escritura <- .variantes_de_escritura_vocabulario(grupo$variantes)
      escritura <- if (n_escritura > 0L) {
        # Se dice QUE SE COMPARO, no que sean la misma palabra. La comparacion
        # ignora acentos, y en espanol el acento distingue palabras: `papa` y
        # `papa` con tilde colapsa con `papa`, igual que `ano` con tilde y `ano`,
        # o `mas` con tilde y `mas`. El mismo mecanismo que junta `Jose` con
        # `Jose` con tilde -que si es la misma- junta esas otras, y no hay forma
        # de separarlas sin un diccionario del idioma.
        #
        # Afirmar "es la misma palabra escrita distinto" seria decir lo que no
        # se sabe. Informar en que difieren es un hecho verificable, y le deja
        # la lectura a quien conoce la columna.
        paste0(
          "; ", n_escritura, " de ", length(grupo$variantes) - 1L,
          " variantes difieren de la forma dominante s\u00f3lo en may\u00fasculas, ",
          "acentos o puntuaci\u00f3n (en espa\u00f1ol el acento puede cambiar la ",
          "palabra: conviene mirarlas antes de unificar)"
        )
      } else ""
      paste0("[", variantes, "]; asimetria=",
             formatC(grupo$asimetria, format = "f", digits = 1),
             "; origen=", grupo$origen,
             "; clase_diferencia=", grupo$clase_diferencia, distancia,
             escritura, criterio_corto)
    }, character(1L))
    grupos_texto <- if (length(evidencia_grupos)) {
      paste(evidencia_grupos, collapse = "; ")
    } else if (!isTRUE(alcance$aplicable) &&
               isTRUE(alcance$tamano_grupo_maximo_numerico > 0L)) {
      "No se entrega el grupo mayor: excede el l\u00edmite de proporci\u00f3n"
    } else if (isTRUE(alcance$n_pares_descartados_numeros > 0L)) {
      paste0(
        "No se formaron grupos por distancia: ",
        .formatear_numero_publicado(alcance$n_pares_descartados_numeros),
        if (alcance$n_pares_descartados_numeros == 1L) " par cercano se descart\u00f3 por secuencias num\u00e9ricas incompatibles" else
          " pares cercanos se descartaron por secuencias num\u00e9ricas incompatibles"
      )
    } else if (identical(alcance$motivo_grupos, "sin_asimetria")) {
      paste0(
        "No se formaron grupos por distancia: ",
        .formatear_numero_publicado(alcance$n_candidatos_distancia),
        if (alcance$n_candidatos_distancia == 1L) " par cercano no tuvo un centro de frecuencia \u00fanico" else
          " pares cercanos no tuvieron un centro de frecuencia \u00fanico"
      )
    } else if (!isTRUE(alcance$distancia_disponible)) {
      alcance$motivo_distancia
    } else {
      "No se enumeraron grupos dentro del alcance comparado"
    }
    hay_distancia <- length(grupos$grupos) > 0L && any(vapply(
      grupos$grupos,
      function(grupo) grepl("distancia", grupo$origen, fixed = TRUE, useBytes = TRUE),
      logical(1L)
    ))
    descripcion_grupos <- if (hay_distancia) {
      "Se detectaron valores cercanos; la distancia es heur\u00edstica y no confirma identidad."
    } else {
      "Hay grupos cuya forma normalizada coincide; eso no confirma que sean la misma entidad."
    }
    severidad <- if (hay_grupos) "sospechoso" else "ok"
    hallazgos[[length(hallazgos) + 1L]] <- .nuevo_hallazgo(
      columnas[[i]], "casi_duplicados_vocabulario", severidad,
      if (length(evidencia_grupos)) {
        descripcion_grupos
      } else if (isTRUE(alcance$n_pares_descartados_numeros > 0L)) {
        "No se formaron grupos porque las diferencias num\u00e9ricas se consideran entidades distintas; revisar con una regla espec\u00edfica si la columna usa otra codificaci\u00f3n."
      } else if (identical(alcance$motivo_grupos, "sin_asimetria")) {
        "No se formaron grupos por distancia porque no hubo asimetr\u00eda de frecuencia; usar detectar_duplicados_aproximados() para comparar filas."
      } else {
        descripcion_grupos
      },
      paste0(
        grupos_texto,
        "; alcance: ",
        .formatear_numero_publicado(alcance$n_valores_evaluados), " de ",
        .formatear_numero_publicado(alcance$n_valores_distintos),
        if (alcance$n_valores_distintos == 1L) " valor; " else " valores; ",
        .formatear_numero_publicado(alcance$n_pares_comparados),
        if (alcance$n_pares_comparados == 1L) " par comparado de " else " pares comparados de ",
        .formatear_numero_publicado(alcance$n_pares_posibles),
        "; truncado=", alcance$truncado,
        "; unidades normalizadas: ",
        .formatear_numero_publicado(alcance$n_unidades_comparadas), " de ",
        .formatear_numero_publicado(alcance$n_unidades_normalizadas),
        "; grupos: ", .formatear_numero_publicado(length(grupos$grupos)),
        ", mostrados: ", .formatear_numero_publicado(length(grupos_a_mostrar)),
        "; grupo_maximo: ",
        .formatear_numero_publicado(alcance$tamano_grupo_maximo), " (",
        formatC(alcance$proporcion_grupo_maximo, format = "f", digits = 3),
        "); limite_aplicado=", alcance$limite_aplicado,
        "; valores_excluidos_faltantes_disfrazados=",
        .formatear_numero_publicado(alcance$n_excluidos_faltantes_disfrazados),
        "; motivo_grupos=", alcance$motivo_grupos, ". ",
        "pares descartados por secuencia num\u00e9rica=",
        .formatear_numero_publicado(alcance$n_pares_descartados_numeros),
        "; grupo_maximo compatible=",
        .formatear_numero_publicado(alcance$tamano_grupo_maximo_numerico), " (",
        formatC(alcance$proporcion_grupo_maximo_numerico,
                format = "f", digits = 3), "). ",
        # Solo cuando el limite de la columna no admitio y los grupos sin
        # numeros se juzgaron aparte: en cualquier otro caso la evidencia es
        # la de siempre.
        if (isTRUE(alcance$evaluado_aparte_sin_numeros)) paste0(
          "grupo_maximo sin numeros=",
          .formatear_numero_publicado(alcance$tamano_grupo_maximo_sin_numeros),
          " (", formatC(alcance$proporcion_grupo_maximo_sin_numeros,
                        format = "f", digits = 3),
          "); las formas con n\u00fameros quedan fuera del l\u00edmite. "
        ) else "",
        alcance$motivo_distancia,
        " criterio_edicion_corta: distancia_edicion<=",
        .formatear_numero_publicado(alcance$max_distancia_edicion_corta),
        "; largo<=", .formatear_numero_publicado(alcance$max_largo_edicion_corta),
        "; participacion_variante<=",
        formatC(alcance$umbral_variante_rara, format = "f", digits = 3),
        "; asimetria>=",
        formatC(alcance$min_asimetria_variante, format = "f", digits = 1),
        "; participacion_dominante>=",
        formatC(
          alcance$min_participacion_dominante, format = "f", digits = 3
        ),
        "; candidatos=",
        .formatear_numero_publicado(alcance$n_candidatos_edicion_corta),
        "; descartados_por_frecuencia=",
        .formatear_numero_publicado(alcance$n_descartados_frecuencia_edicion_corta),
        "."
      ),
      if (isTRUE(alcance$aplicable) ||
          isTRUE(alcance$evaluado_aparte_sin_numeros)) {
        if (identical(alcance$motivo_grupos, "sin_asimetria")) {
          "Usar detectar_duplicados_aproximados() para comparar filas cuando no hay una frecuencia central."
        } else {
          paste0(
            "Revisar las variantes y declarar una normalizaci\u00f3n o regla de remediaci\u00f3n editable",
            if (hay_distancia) "; la distancia no confirma identidad." else "."
          )
        }
      } else {
        "Revisar la columna con un alcance o criterio de vocabulario m\u00e1s espec\u00edfico."
      },
      alcance$n_valores_evaluados,
      if (hay_grupos) {
        sum(vapply(grupos$grupos, function(g) length(g$variantes), integer(1L)))
      } else 0,
      "valor_distinto"
    )
    if (hay_grupos) {
      textos <- tryCatch(
        suppressWarnings(as.character(.texto_analizable(datos[[i]])$valores)),
        error = function(e) NULL
      )
      particion_grupos <- lapply(grupos$grupos, function(grupo) {
        dominante <- which.max(grupo$frecuencias)
        list(
          variantes = grupo$variantes[-dominante],
          dominantes = grupo$variantes[dominante]
        )
      })
      variantes <- unique(c(
        unlist(lapply(particion_grupos, `[[`, "variantes"),
               use.names = FALSE),
        unlist(lapply(particion_grupos, `[[`, "dominantes"),
               use.names = FALSE)
      ))
      valores_variantes <- unique(unlist(lapply(
        particion_grupos, `[[`, "variantes"
      ), use.names = FALSE))
      valores_dominantes <- unique(unlist(lapply(
        particion_grupos, `[[`, "dominantes"
      ), use.names = FALSE))
      # Un barrido de la columna por cada variante costaba k veces el largo de
      # la columna. Medido sobre 500.000 filas y 200 variantes: 0,965 s contra
      # 0,018 s con un solo barrido, o sea 54 veces. El paquete ya usa esta
      # forma en el detector de unidades, unas lineas mas abajo.
      #
      # El conjunto de indices es el mismo; cambia el orden DENTRO de cada
      # grupo, que pasa de agrupado-por-valor a orden de fila. Los dos grupos
      # siguen separados y concatenados en el mismo orden, que es de lo que
      # depende `.limitar_trazabilidad()` para partir la traza. Cuando la traza
      # se trunca cambian las filas de ejemplo que se muestran, y mostrar las
      # primeras filas donde aparece es mas util para ir a verificar que
      # mostrarlas agrupadas por valor.
      indices_por_valor <- function(valores) {
        if (is.null(textos) || !length(valores)) return(integer())
        which(!is.na(textos) & textos %in% valores)
      }
      indices_variantes <- indices_por_valor(valores_variantes)
      indices_dominantes <- indices_por_valor(valores_dominantes)
      indices <- c(indices_variantes, indices_dominantes)
      indices_unidades <- if (!is.null(textos)) {
        match(variantes, textos)
      } else integer()
      indices_unidades <- as.integer(indices_unidades[!is.na(indices_unidades)])
      traza <- .trazabilidad_indices(indices, "completo", limite = Inf)
      traza$indices_unidades <- indices_unidades
      traza$n_filas_formas_variantes <- length(indices_variantes)
      traza$n_filas_formas_dominantes <- length(indices_dominantes)
      hallazgo <- hallazgos[[length(hallazgos)]]
      hallazgo$trazabilidad <- I(list(traza))
      hallazgos[[length(hallazgos)]] <- hallazgo
    }
    }
    if (hay_grupos_equifrecuentes) {
      grupos_a_mostrar <- utils::head(
        grupos$grupos_equifrecuentes, max_grupos_mostrados
      )
      evidencia_grupos <- vapply(grupos_a_mostrar, function(grupo) {
        indices <- seq_len(min(length(grupo$variantes), max_variantes_mostradas))
        variantes <- paste(vapply(indices, function(j) {
          paste0(.escapar_texto_visible(.variante_publicable(grupo, j)), " (",
                 grupo$frecuencias[[j]], ")")
        }, character(1L)), collapse = " / ")
        distancia <- if (is.finite(grupo$distancia_minima)) {
          paste0("; distancia_minima=", formatC(
            grupo$distancia_minima, format = "f", digits = 4
          ), "; distancia_maxima=", formatC(
            grupo$distancia_maxima, format = "f", digits = 4
          ))
        } else ""
        paste0(
          "[", variantes, "]; asimetria=",
          formatC(grupo$asimetria, format = "f", digits = 1),
          "; origen=", grupo$origen,
          "; clase_diferencia=", grupo$clase_diferencia, distancia
        )
      }, character(1L))
      valores <- unique(unlist(lapply(
        grupos$grupos_equifrecuentes, `[[`, "variantes"
      ), use.names = FALSE))
      textos <- tryCatch(
        suppressWarnings(as.character(.texto_analizable(datos[[i]])$valores)),
        error = function(e) NULL
      )
      indices <- if (is.null(textos)) integer() else unlist(lapply(
        valores, function(valor) which(!is.na(textos) & textos == valor)
      ), use.names = FALSE)
      indices_unidades <- if (is.null(textos)) integer() else as.integer(
        # `match` es O(n) sobre la columna entera y se pagaba dos veces. La
        # rama hermana, unas lineas mas arriba, ya lo hacia con uno solo.
        { posiciones <- match(valores, textos)
          posiciones[!is.na(posiciones)] }
      )
      traza <- .trazabilidad_indices(indices, "completo", limite = Inf)
      traza$indices_unidades <- indices_unidades
      traza$n_filas_formas_variantes <- length(indices)
      traza$n_filas_formas_dominantes <- 0L
      nuevo <- .nuevo_hallazgo(
        columnas[[i]], "variantes_equifrecuentes_vocabulario", "sospechoso",
        "Dos formas cercanas se reparten la columna; ninguna evidencia dice cu\u00e1l es la correcta.",
        paste(
          paste(evidencia_grupos, collapse = "; "),
          "; alcance: ", alcance$n_valores_evaluados, " de ",
          alcance$n_valores_distintos,
          if (alcance$n_valores_distintos == 1L) " valor; " else " valores; ",
          length(grupos$grupos_equifrecuentes),
          " grupos; max_asimetria_equifrecuente=",
          formatC(alcance$max_asimetria_equifrecuente,
                  format = "f", digits = 1), sep = ""
        ),
        "Revisar el dominio y declarar una forma can\u00f3nica s\u00f3lo con evidencia externa; la frecuencia no decide entre las formas.",
        alcance$n_valores_evaluados,
        sum(vapply(
          grupos$grupos_equifrecuentes, function(g) length(g$variantes),
          integer(1L)
        )),
        "valor_distinto"
      )
      nuevo$trazabilidad <- I(list(traza))
      hallazgos[[length(hallazgos) + 1L]] <- nuevo
    }
  }
  salida <- hallazgos
  attr(salida, "cobertura_diagnosticos") <- if (length(cobertura)) {
    do.call(rbind, cobertura)
  } else {
    .cobertura_diagnosticos_vacia()
  }
  salida
}

.detalle_no_finitos_resumen <- function(fila) {
  # El desglose sale de los campos que el perfil ya publica, para que el motivo
  # y la fila de la columna digan el mismo numero.
  leer <- function(nombre) {
    if (!nombre %in% names(fila)) return(0)
    valor <- suppressWarnings(as.numeric(fila[[nombre]][[1L]]))
    if (length(valor) != 1L || !is.finite(valor)) 0 else valor
  }
  n_nan <- leer("n_nan")
  infinitos <- leer("n_infinito_positivo") + leer("n_infinito_negativo")
  no_finitos <- n_nan + infinitos
  if (no_finitos <= 0) return("")
  # El `NaN` se separa del resto de los no finitos a proposito: es el unico que la
  # columna cuenta como AUSENTE -`n_faltantes` y `n_distintos` lo tratan asi-,
  # mientras un `Inf` cuenta como presente. Sin la distincion, el motivo llamaba
  # "valores presentes" a un total que mezclaba los dos, y sobre una columna de
  # puros `NaN` decia que habia treinta presentes mientras la misma fila publicaba
  # `n_faltantes = 30`.
  # El termino paraguas -"valores no finitos"- se CONSERVA, porque es el
  # vocabulario que los dos README publican y por el que tres pruebas buscan esta
  # fila. Lo que se agrega es el desglose que faltaba, que es donde vive la
  # distincion de presencia.
  detalle <- c(
    if (infinitos > 0) {
      paste0(
        .formatear_numero_publicado(infinitos),
        if (infinitos == 1) {
          " infinito (`Inf` o `-Inf`), presente y no utilizable"
        } else {
          " infinitos (`Inf` o `-Inf`), presentes y no utilizables"
        }
      )
    },
    if (n_nan > 0) {
      # El desglose dice QUE quedo afuera y no como lo cuenta la columna. La
      # version anterior afirmaba "que la columna cuenta como ausente", y eso es
      # falso cuando el `NaN` llega como TEXTO: `is.na("NaN")` es FALSE, asi que
      # la fila publica `n_faltantes = 0` y `n_distintos = 5`. Medido sobre
      # `c("10","20","NaN","30","40")`. Como quien cuenta la presencia es
      # `n_faltantes`, que esta en la misma fila, el desglose no necesita
      # repetirlo -y repetirlo mal era una contradiccion nueva-.
      paste0(.formatear_numero_publicado(n_nan), " `NaN`")
    }
  )
  paste0(
    ", de las cuales ", .formatear_numero_publicado(no_finitos),
    if (no_finitos == 1) {
      " es un valor no finito"
    } else {
      " son valores no finitos"
    },
    ": ", paste(detalle, collapse = " y ")
  )
}

# Los hallazgos que cuentan formatos de fecha y no filas. Los nombra el conteo,
# que les pone la unidad, y la traza, que les busca las celdas.
.TIPOS_HALLAZGO_FORMATO_FECHA <- c(
  "formato_fecha_ambiguo", "anio_de_dos_digitos", "formatos_fecha_mixtos"
)

.conteo_hallazgo_columna <- function(tipo, fila, resultado, n_validos) {
  # Los cuatro patrones de exactitud ya traen el denominador que midieron -los
  # valores presentes, los enteros distintos de cero, los textos no vacios- y
  # no el total de la columna. El conteo central no lo sabe y no debe pisarlo:
  # una serie con tres ausentes se evaluo sobre 497 valores, no sobre 500.
  if (tipo %in% c(
    "texto_truncado", "apilamiento", "serie_acumulada_retrocede",
    "escala_mixta"
  )) {
    return(list(
      n_evaluados = NA_real_, n_afectados = NA_real_,
      unidad_conteo = NA_character_
    ))
  }
  n <- if (length(fila$n) && is.finite(fila$n[[1L]])) {
    as.numeric(fila$n[[1L]])
  } else NA_real_
  # `tipos_geometria_mixtos` habla de la COLUMNA -sus geometrias son de tipos
  # mixtos-, asi que su universo es el universo APLICABLE: las filas que la regla
  # dejo afuera no son parte ni del denominador ni del numerador. Se ajusta `n`
  # ANTES del `switch`, que es lo que usa para los dos, para no escribir la misma
  # cuenta en dos lugares. Medido: publicaba "cuenta 7 y traza 5" con el aviso del
  # paquete contra si mismo.
  #
  # Restar solo `n_no_aplica` dejaba adentro las filas donde la regla quedo
  # indeterminada, que tampoco son del universo: "cuenta 5 y traza 3" otra vez,
  # y 2 afectadas sobre un universo vacio. El universo de los hallazgos de unidad
  # `geometria` es el de las geometrias MEDIDAS del universo -el analisis ya lo
  # recorto por la mascara, que deja afuera indeterminadas y no aplicables-, y
  # tampoco cuenta lo que no es una geometria: un `NA` de una columna de texto o
  # un valor que no convirtio. `geometria_vacia` usaba las filas de la tabla por
  # el mismo motivo: 2 vacias "de 10" sobre un universo de 6, 1 "de 10" sobre 7
  # WKT presentes.
  if (tipo %in% c("tipos_geometria_mixtos", "geometria_vacia")) {
    medidas <- suppressWarnings(
      as.numeric(resultado$geometria$n_geometrias_medidas)
    )
    if (length(medidas) == 1L && isTRUE(is.finite(medidas))) n <- medidas
  }
  afectados <- switch(
    tipo,
    # Las filas donde esta el valor centinela: se contaron al detectarlo, asi
    # que el hallazgo puede decir a cuantas alcanza en vez de dejarlo en NA.
    posible_centinela_numerico = {
      repeticiones <- suppressWarnings(as.numeric(fila$centinela_repeticiones))
      if (length(repeticiones) && isTRUE(is.finite(repeticiones))) {
        repeticiones
      } else NA_real_
    },
    tipo_compuesto_no_analizado = if (!is.null(resultado$estructura_no_analizada)) {
      as.numeric(resultado$estructura_no_analizada$filas)
    } else NA_real_,
    constante = {
      # La variante "columna vacia escrita de otra forma" puede tener VARIAS
      # formas de ausencia, y lo que cuentan su descripcion y su traza son todas.
      # Contar la frecuencia de la moda daba 3 al lado de "los 4 que hay".
      # (Sin `return()`: adentro de una rama de `switch()` sale de la funcion
      # entera, no de la rama.)
      disfrazados <- suppressWarnings(as.numeric(fila$n_faltantes_disfrazados))
      frecuencia <- as.numeric(fila$frecuencia_moda)
      if (length(disfrazados) && isTRUE(is.finite(disfrazados)) &&
          disfrazados > 0 && isTRUE(disfrazados >= n_validos)) {
        disfrazados
      } else if (length(frecuencia) && isTRUE(is.finite(frecuencia))) {
        # Si no, el hallazgo solo se emite cuando n_distintos == 1, asi que el
        # unico valor ocupa todas las filas validas: la frecuencia es conocible
        # por definicion aunque no se haya podido contar sobre la columna.
        frecuencia
      } else {
        as.numeric(n_validos)
      }
    },
    casi_clave = if (!is.null(resultado$casi_clave)) {
      as.numeric(resultado$casi_clave$n_filas_en_colision)
    } else NA_real_,
    valor_concentrado = if (!is.null(resultado$valor_concentrado)) {
      as.numeric(resultado$valor_concentrado$frecuencia_moda)
    } else NA_real_,
    # Cuentas de ausencia: de la fila publicada, la de la columna guardada (ver
    # `.perfilar_columna_con_ausencia()`).
    faltantes = {
      publicada <- resultado$fila_publicada %||% fila
      as.numeric(publicada$n_faltantes + publicada$n_faltantes_disfrazados)
    },
    valor_fuera_de_aplicabilidad =
      as.numeric(fila$n_presentes_fuera_de_aplicabilidad),
    faltantes_disfrazados = as.numeric(
      (resultado$fila_publicada %||% fila)$n_faltantes_disfrazados
    ),
    espacios_sobrantes = as.numeric(fila$n_espacios_borde),
    controles_invisibles = as.numeric(fila$n_controles_invisibles),
    entidades_html = as.numeric(fila$n_entidades_html),
    separadores_en_campo = as.numeric(fila$n_separadores_en_campo),
    mayusculas_inconsistentes = as.numeric(fila$n_variantes_mayusculas),
    normalizacion_unicode = as.numeric(fila$n_variantes_unicode),
    codificacion_invalida = as.numeric(fila$n_codificacion_invalida),
    codificacion_rota = as.numeric(fila$n_codificacion_rota),
    valores_no_finitos = as.numeric(
      fila$n_nan + fila$n_infinito_positivo + fila$n_infinito_negativo
    ),
    ceros_no_permitidos = as.numeric(fila$n_ceros),
    negativos_no_permitidos = as.numeric(fila$n_negativos),
    outliers = as.numeric(fila$n_outliers),
    celdas_multivaluadas = if (length(resultado$multivaluados)) {
      sum(vapply(resultado$multivaluados, `[[`, numeric(1L), "n_celdas"))
    } else 0,
    numero_como_texto = as.numeric(fila$n_numeros_texto),
    unidades_mixtas = if (!is.null(resultado$numeros_texto$unidades)) {
      sum(resultado$numeros_texto$unidades)
    } else NA_real_,
    monedas_mixtas = if (!is.null(resultado$numeros_texto$monedas)) {
      sum(resultado$numeros_texto$monedas)
    } else NA_real_,
    zona_horaria_fecha_hora = as.numeric(fila$n_filas_fecha_civil_distinta_utc),
    geometria_invalida = as.numeric(fila$n_geometrias_invalidas),
    geometria_vacia = as.numeric(fila$n_geometrias_vacias),
    coordenada_fuera_dominio = as.numeric(fila$n_fuera_de_dominio),
    tipos_geometria_mixtos = n,
    patron_raro = {
      completo <- !isTRUE(.patrones_raros_recortados(resultado$patrones))
      desvios <- attr(resultado$patrones, "desvios_patron_raro",
                      exact = TRUE)
      if (completo && is.data.frame(desvios) && nrow(desvios) &&
          "n" %in% names(desvios)) {
        sum(desvios$n, na.rm = TRUE)
      } else NA_real_
    },
    NA_real_
  )
  if (tipo %in% c("mayusculas_inconsistentes", "normalizacion_unicode")) {
    n_distintos <- fila$n_distintos[[1L]]
    n <- if (length(n_distintos) && isTRUE(is.finite(n_distintos))) {
      as.numeric(n_distintos)
    } else {
      NA_real_
    }
  }
  unidad <- if (tipo %in% .TIPOS_HALLAZGO_FORMATO_FECHA) {
    "formato"
  } else if (tipo %in% c(
    "mayusculas_inconsistentes", "normalizacion_unicode"
  )) {
    "valor_distinto"
  } else if (tipo %in% c(
    "posible_identificador", "alta_cardinalidad", "tipo_declarado_distinto",
    "integer64_fuera_precision_double", "integer64_sin_soporte",
    "crs_no_declarado"
  )) {
    "columna"
  } else if (tipo %in% c(
    "geometria_invalida", "geometria_vacia", "coordenada_fuera_dominio",
    "tipos_geometria_mixtos"
  )) {
    "geometria"
  } else "fila"
  if (unidad == "formato") {
    n <- if (!is.null(resultado$formatos)) nrow(resultado$formatos) else NA_real_
    afectados <- if (tipo == "formato_fecha_ambiguo") {
      sum(resultado$formatos$estado == "candidato")
    } else if (tipo == "anio_de_dos_digitos") {
      sum(resultado$formatos$anio_dos_digitos)
    } else {
      nrow(resultado$formatos)
    }
  } else if (unidad == "columna") {
    n <- 1
    afectados <- 1
  } else if (tipo == "patron_raro") {
    # El denominador es el de las proporciones que el propio hallazgo publica:
    # las filas con valor, sin los ausentes, que no tienen patron. `analizados`
    # -las filas de la muestra, con sus `NA`- queda solo como respaldo para un
    # objeto de patrones que no traiga el campo.
    evaluados <- attr(resultado$patrones, "n_evaluados", exact = TRUE)
    analizados <- attr(resultado$patrones, "analizados", exact = TRUE)
    if (length(evaluados) == 1L && isTRUE(is.finite(evaluados))) {
      n <- as.numeric(evaluados)
    } else if (!is.null(analizados) && is.finite(analizados)) {
      n <- as.numeric(analizados)
    }
  } else if (tipo == "geometria_invalida") {
    n <- as.numeric(resultado$geometria$n_validez_evaluados)
  } else if (tipo == "coordenada_fuera_dominio") {
    n <- as.numeric(resultado$geometria$n_dominio_evaluados)
  }
  # Cuando se declaro un universo aplicable, el denominador de un diagnostico
  # que cuenta filas es ese universo y no la tabla entera: informar "1 de 1000"
  # sobre una columna cuyo universo declarado es 300 contradice la propia
  # declaracion. Solo alcanza a la unidad `fila`; los diagnosticos que cuentan
  # valores distintos ya operan sobre los presentes, que son aplicables por
  # construccion.
  if (identical(unidad, "fila") && !is.null(fila$n_aplicables) &&
      isTRUE(is.finite(fila$n_aplicables[[1L]])) &&
      isTRUE(is.finite(n)) && isTRUE(n == fila$n[[1L]]) &&
      fila$n_aplicables[[1L]] < fila$n[[1L]]) {
    n <- as.numeric(fila$n_aplicables[[1L]])
  }
  # `valor_fuera_de_aplicabilidad` cuenta filas de AFUERA del universo, asi que
  # su denominador no es el universo aplicable: con una regla que deja el
  # universo vacio publicaba "1000 afectados de 0 evaluados". Las filas que
  # pudieron producir este error son las que la regla declaro no aplicables.
  if (identical(tipo, "valor_fuera_de_aplicabilidad") &&
      !is.null(fila$n_no_aplica) && isTRUE(is.finite(fila$n_no_aplica[[1L]]))) {
    n <- as.numeric(fila$n_no_aplica[[1L]])
  }
  # Y el mismo razonamiento para los diagnosticos que se calculan SOBRE EL
  # RESUMEN CUANTITATIVO: sus numeros salen de los valores que llegaron a
  # numero, asi que su denominador es ese subconjunto y no la columna entera.
  #
  # Medido: mil filas -900 utiles y 100 que no convierten, con cincuenta ceros y
  # cincuenta negativos entre las utiles-. `ceros_no_permitidos`,
  # `negativos_no_permitidos` y `outliers` publicaban `n_evaluados = 1000` sobre
  # 900 valores evaluados. `filas_duplicadas` no entra en la lista y no debe:
  # cuenta filas, no valores convertidos.
  #
  # El alcance ya estaba declarado en `n_valores_excluidos_resumen` y en
  # `cobertura_diagnosticos`; lo que faltaba era que el propio hallazgo lo
  # respetara, porque nadie que lee una fila de `hallazgos` esta obligado a
  # cruzarla con otra tabla.
  #
  # La guarda estaba, y no corria en el caso mas comun de todos: exigia
  # `n_valores_excluidos_resumen > 0`, que es el caso del texto que no
  # convierte, y dejaba afuera los `NA` de siempre. Medido: mil filas con
  # cincuenta ausentes y ningun valor no convertible publicaban
  # `n_evaluados = 1000` sobre los 950 valores que entraron al resumen, con
  # `n_faltantes = 50` en la misma corrida. La condicion es si algo NO llego al
  # resumen, y los ausentes son la primera forma de no llegar.
  # La pregunta que decide si un tipo entra en esta lista, escrita para que la
  # proxima incorporacion no dependa de acordarse: **¿los numeros de este
  # diagnostico salen de los valores que llegaron al resumen cuantitativo?** Si la
  # respuesta es si, su denominador es ese subconjunto. `filas_duplicadas` no entra
  # y no debe: cuenta filas, no valores convertidos. `faltantes` y
  # `faltantes_disfrazados` tampoco: miran la columna entera, y por eso pueden
  # publicar un denominador distinto en la misma columna sin contradecirse.
  # `patron_raro` tampoco entra: su denominador es el de sus propias
  # proporciones -las filas con valor, sin ausentes-, y se fija arriba.
  #
  # `posible_centinela_numerico` faltaba, y se notaba mirando dos filas hermanas:
  # sobre la misma columna y en la misma corrida, `ceros_no_permitidos` y `outliers`
  # publicaban `n_evaluados = 26` y el centinela publicaba 28, contando como
  # evaluadas dos filas -una ausente y una no convertible- donde su deteccion no
  # miro nada. Su valor y sus repeticiones salen del resumen, igual que los otros.
  sobre_resumen <- c(
    "outliers", "ceros_no_permitidos", "negativos_no_permitidos",
    "posible_centinela_numerico"
  )
  if (tipo %in% sobre_resumen && identical(unidad, "fila") &&
      isTRUE(is.finite(n))) {
    # El subconjunto se CUENTA donde se calcula el resumen -`n_resumidos`-, y no
    # se deriva restando. Es la misma resta que la fila de cobertura ya habia
    # tenido que abandonar, y por el mismo motivo: el `NaN` esta en
    # `n_faltantes` -es ausente- y TAMBIEN en `n_valores_excluidos_resumen`
    # -los README prometen que ese campo cuenta los no finitos-, asi que se
    # restaba dos veces. Medido: `c(0, 1, 2, NaN, NaN, NaN, 5, -3)` publicaba
    # `n_evaluados = 2` en `ceros_no_permitidos` sobre los cinco valores que
    # promedia la media publicada, y la misma columna con `NA` en vez de `NaN`
    # publicaba 5. Con la mitad o mas de `NaN` la resta llegaba a cero y la
    # guarda devolvia la columna entera. La resta queda solo como respaldo para
    # las ramas que no cuentan -la de precision insuficiente-, donde no hay
    # `NaN` que duplicar.
    contado <- resultado$cuantitativo$n_resumidos
    contado <- if (is.null(contado) || length(contado) != 1L) {
      NA_real_
    } else {
      suppressWarnings(as.numeric(contado))
    }
    if (isTRUE(is.finite(contado))) {
      return(list(n_evaluados = contado, n_afectados = afectados,
                  unidad_conteo = unidad))
    }
    excluidos <- if (!is.null(fila$n_valores_excluidos_resumen) &&
                     isTRUE(is.finite(fila$n_valores_excluidos_resumen[[1L]]))) {
      fila$n_valores_excluidos_resumen[[1L]]
    } else 0L
    faltantes <- if (!is.null(fila$n_faltantes) &&
                     isTRUE(is.finite(fila$n_faltantes[[1L]]))) {
      fila$n_faltantes[[1L]]
    } else 0L
    entraron <- n - faltantes - excluidos
    if (isTRUE(is.finite(entraron)) && entraron > 0) n <- as.numeric(entraron)
  }
  list(n_evaluados = n, n_afectados = afectados, unidad_conteo = unidad)
}

# Un patron es una secuencia de clases con su multiplicidad: `a+9+@a.a+` son
# letras, digitos, arroba, letra, punto y letras, con `+` donde hay una corrida.
# Esto separa las dos clases de desvio: el que cambia la ESTRUCTURA -otra
# secuencia de clases- del que solo cambia el LARGO de una corrida, como
# `persona9@` frente a `persona300@`.
#
# La distincion no cambia la severidad: esta medido y decidido que el caso
# legitimo y el sospechoso son indistinguibles por la forma -un correo con
# numero corto es normal, una cedula de un digito no lo es-. Se declara para que
# quien lea el hallazgo lo resuelva de un vistazo en vez de comparar patrones a
# ojo.
.tokens_patron_raro <- function(patron) {
  if (!length(patron) || is.na(patron) || !nzchar(patron)) return(NULL)
  caracteres <- strsplit(patron, "", fixed = TRUE)[[1L]]
  clases <- character(0)
  multiples <- logical(0)
  i <- 1L
  while (i <= length(caracteres)) {
    mas <- i < length(caracteres) && identical(caracteres[[i + 1L]], "+")
    clases <- c(clases, caracteres[[i]])
    multiples <- c(multiples, mas)
    i <- i + if (mas) 2L else 1L
  }
  list(clases = clases, multiples = multiples)
}

.desvio_solo_por_largo <- function(dominante, desvio) {
  a <- .tokens_patron_raro(dominante)
  b <- .tokens_patron_raro(desvio)
  if (is.null(a) || is.null(b)) return(FALSE)
  identical(a$clases, b$clases) && !identical(a$multiples, b$multiples)
}

.clase_desvio_patron_raro <- function(dominante, desvios) {
  if (!length(desvios)) return(NA_character_)
  solo_largo <- vapply(
    desvios, .desvio_solo_por_largo, logical(1L), dominante = dominante
  )
  if (all(solo_largo)) {
    "largo_de_corrida"
  } else if (any(solo_largo)) {
    "mixto"
  } else {
    "estructural"
  }
}

# El resumen cuantitativo y los indices deben operar sobre la misma vista. En
# particular, un texto declarado como tal puede ser numerico por inferencia.
.valores_cuantitativos_hallazgo <- function(x, fila, resultado) {
  tipo <- tryCatch(as.character(fila$tipo_inferido[[1L]]),
                   error = function(e) NULL)
  if (is.null(tipo) || !length(tipo) || is.na(tipo)) return(NULL)
  valores <- tryCatch(.texto_analizable(x)$valores,
                      error = function(e) NULL)
  if (is.null(valores)) return(NULL)
  cuantitativos <- tryCatch(
    .valores_cuantitativos(
      valores,
      list(tipo = tipo,
           convencion_numero_texto = .convencion_numero_texto_fila(fila)),
      resultado$formatos,
      sentinelas_numericos =
        resultado$sentinelas_numericos_declarados %||% numeric(),
      regla = resultado$regla_ausencia
    ),
    error = function(e) NULL
  )
  if (is.null(cuantitativos)) return(NULL)
  # Los centinelas declarados se ENMASCARAN, no se borran. Este vector es la
  # base de las trazas de `valores_no_finitos`, `ceros_no_permitidos`,
  # `negativos_no_permitidos` y `outliers`, que hacen `which()` sobre el: borrar
  # posiciones lo acortaba y cada indice quedaba corrido hacia arriba tantas
  # filas como centinelas hubiera antes. Medido: con `-1` declarado en las tres
  # primeras filas, el cero de la fila 20 se trazaba en la 17, el negativo de la
  # 25 en la 22 y el outlier de la 30 en la 27 -filas sanas, con estado
  # `disponible`-, y la guarda de coherencia no lo veia porque la cuenta
  # coincidia. Es el mismo criterio que la aplicabilidad: marcar como ausente en
  # vez de recortar, para que los indices sigan alineados con la tabla.
  #
  # La mascara es la de la ausencia declarada que decidio el resumen de la
  # columna (`.mascara_ausencia_declarada()`), tambien para las fechas: una
  # fecha escrita y declarada en `cadenas_ausencia` salia trazada como atipica.
  mascara <- if (is.null(resultado$regla_ausencia) &&
                 is.null(resultado$ausencia_declarada)) {
    # Sin regla (un resultado armado a mano): los centinelas que trae.
    sentinelas <- resultado$sentinelas_numericos_declarados %||% numeric()
    if (identical(cuantitativos$clase, "integer64")) {
      .mascara_sentinelas_integer64(cuantitativos$valores, sentinelas)
    } else if (!is.null(cuantitativos$mascara_sentinelas_texto)) {
      cuantitativos$mascara_sentinelas_texto
    } else if (identical(cuantitativos$clase, "numero")) {
      .mascara_sentinelas_resumen(cuantitativos$valores, sentinelas)
    } else NULL
  } else {
    .ausencia_declarada_de(x, resultado, cuantitativos)
  }
  if (!is.logical(mascara) || length(mascara) != length(cuantitativos$valores) ||
      !any(mascara)) {
    return(cuantitativos)
  }
  if (identical(cuantitativos$clase, "integer64")) {
    # Sobre `integer64` no se asigna `NA` con `[<-`: sin el metodo de `bit64`
    # registrado, la asignacion escribe los bits de un `NA` doble, que no es el
    # `NA` de `integer64`. La mascara viaja aparte y la aplica
    # `.numerico_trazable()` despues de convertir a doble.
    cuantitativos$excluidos_traza <- mascara
  } else if (is.numeric(cuantitativos$valores)) {
    cuantitativos$valores[mascara] <- NA_real_
  }
  cuantitativos
}

.indices_patron_raro <- function(x, resultado, expandir = FALSE,
                                 distinguir_mayusculas = TRUE) {
  desvios <- attr(resultado$patrones, "desvios_patron_raro", exact = TRUE)
  raros <- if (is.data.frame(desvios) && "patron" %in% names(desvios)) {
    as.character(desvios$patron)
  } else if (is.character(desvios)) {
    desvios
  } else character()
  if (!length(raros)) return(NULL)
  total <- length(x)
  analizados <- attr(resultado$patrones, "analizados")
  muestreado <- isTRUE(attr(resultado$patrones, "muestreado"))
  base <- if (muestreado && is.finite(analizados)) {
    indices_muestra <- resultado$indices_muestra
    total_muestra <- resultado$total_muestra
    if (!is.null(indices_muestra) &&
        (is.null(total_muestra) || identical(as.numeric(total_muestra),
                                              as.numeric(total))) &&
        is.numeric(indices_muestra) && !anyNA(indices_muestra) &&
        all(indices_muestra >= 1L) && all(indices_muestra <= total)) {
      as.integer(indices_muestra)
    } else {
      unique(as.integer(round(seq.int(1, total, length.out = analizados))))
    }
  } else {
    seq_len(total)
  }
  valores <- tryCatch(.texto_analizable(x[base])$valores,
                      error = function(e) NULL)
  if (is.null(valores)) return(NULL)
  patrones <- as.character(valores)
  validos <- !is.na(patrones)
  # La misma generalizacion que usa `descubrir_patrones()`, y por la misma
  # funcion: estas dos comparan sus resultados unas lineas mas abajo, asi que
  # tenerlas escritas por separado era una divergencia esperando pasar.
  patrones[validos] <- .generalizar_a_patron(
    patrones[validos], distinguir_mayusculas, expandir
  )
  # The detector already chose `raros`; this branch only maps that decision to
  # row positions and never applies a second rarity criterion.
  base[which(!is.na(patrones) & patrones %in% unique(raros))]
}

# Las filas de una colision de formas -`mayusculas_inconsistentes`,
# `normalizacion_unicode`- con las VARIANTES primero: en cada grupo, la forma
# guardada mas frecuente es la dominante (ante un empate, la que aparece antes)
# y las demas son variantes. Primero van las filas de todas las variantes, en
# orden de fila, y despues las de las dominantes.
#
# Es la decision que el paquete ya tomo para `casi_duplicados_vocabulario`, el
# diagnostico hermano con la misma unidad y la misma semantica de traza: que el
# truncado no se lleve lo accionable. Aca la traza concatenaba los grupos en el
# orden alfabetico de `split()` y cada grupo en orden de fila, y
# `max_filas_hallazgo` cortaba por delante. Medido: treinta `"Montevideo"` y un
# `"MONTEVIDEO"` en la fila 31, con limite 10, publicaban una traza de diez filas
# identicas -ningun testigo de la colision que el hallazgo afirma-; y con dos
# grupos, el segundo entero quedaba afuera. El conjunto de filas no cambia: solo
# el orden.
.filas_colision_variantes_primero <- function(grupos, texto) {
  variantes <- list()
  dominantes <- list()
  for (g in grupos) {
    formas <- .nombres_para_operar(texto[g])
    distintas <- unique(formas)
    if (length(distintas) < 2L) next
    frecuencias <- tabulate(match(formas, distintas), nbins = length(distintas))
    es_dominante <- formas == distintas[[which.max(frecuencias)]]
    variantes[[length(variantes) + 1L]] <- g[!es_dominante]
    dominantes[[length(dominantes) + 1L]] <- g[es_dominante]
  }
  c(
    .sort_por_bytes(as.integer(unlist(variantes, use.names = FALSE))),
    .sort_por_bytes(as.integer(unlist(dominantes, use.names = FALSE)))
  )
}

# El universo aplicable tambien gobierna la traza de lo que se cuenta sobre los
# numeros. El texto ya lo recibia (abajo) y el resumen tambien
# (`x_analisis[!aplicable] <- NA`), pero los valores con que se trazan
# `outliers`, ceros y negativos salian de la columna entera. Medido: 950 valores
# en el universo y 50 `9999`/`9998` fuera; el resumen contaba 4 valores fuera de
# los limites de Tukey -cuartiles del universo- y la traza nombraba 3 -cuartiles
# con los 50 de afuera-, y el paquete se acusaba de una traza incoherente. Sobre
# enteros no se veia porque la guarda de densidad tomaba la columna por
# numeracion y callaba Tukey; en decimales salia igual.
.cuantitativos_en_el_universo <- function(cuantitativos, aplicable) {
  if (is.null(cuantitativos) || is.null(aplicable) ||
      length(aplicable) != length(cuantitativos$valores) ||
      all(aplicable)) {
    return(cuantitativos)
  }
  fuera <- !as.logical(aplicable)
  fuera[is.na(fuera)] <- TRUE
  if (identical(cuantitativos$clase, "integer64")) {
    # Sobre `integer64` no se asigna `NA` con `[<-` (ver
    # `.valores_cuantitativos_hallazgo()`): la mascara viaja aparte.
    previos <- cuantitativos$excluidos_traza
    if (!is.logical(previos) || length(previos) != length(fuera)) {
      previos <- rep(FALSE, length(fuera))
    }
    cuantitativos$excluidos_traza <- previos | fuera
  } else if (is.numeric(cuantitativos$valores)) {
    cuantitativos$valores[fuera] <- NA
  }
  cuantitativos
}

# El texto de la columna tal como lo analizo el perfil: lo que
# `.texto_analizable()` deja leer, con las filas de fuera del universo como
# ausentes. Lo usan las trazas que vuelven a mirar el texto, para mirar el mismo
# que midio el hallazgo.
#
# El universo aplicable entra ACA, antes de formar los grupos, y no despues
# recortando el resultado. Recortar deja la traza nombrando filas que el conteo
# no cuenta: medido, con `A`, `a` y `c` aplicables y `c`, `C` fuera del universo,
# `mayusculas_inconsistentes` contaba 2 valores distintos y citaba `"A"; "a"`,
# mientras la traza nombraba las filas 1, 2 y 3 -la 3 vale `c`, que colisiona con
# la `C` de una fila NO aplicable-. Dos universos en la misma fila del hallazgo, y
# el propio paquete disparando su alarma de trazabilidad incoherente sobre un
# perfil intacto.
#
# Es el mismo paso que `columnas.R` ya hace antes de diagnosticar el texto, y por
# el mismo motivo: se marca como ausente en vez de recortar el vector, para que
# los indices de fila sigan alineados con la tabla.
.texto_en_el_universo <- function(x, aplicable = NULL) {
  texto <- tryCatch(.texto_analizable(x)$valores, error = function(e) NULL)
  if (!is.null(texto) && !is.null(aplicable) &&
      length(aplicable) == length(texto) && !all(aplicable)) {
    texto[!aplicable] <- NA
  }
  texto
}

.indices_hallazgo_columna <- function(tipo, x, fila, resultado,
                                      expandir = FALSE,
                                      distinguir_mayusculas = TRUE,
                                      aplicable = NULL) {
  ## Las filas donde esta el valor centinela. Se conoce cual es -el perfil lo
  ## midio- asi que decir cuantas son y no cuales seria contarlas sin
  ## nombrarlas, que es la incoherencia que la guarda de trazabilidad persigue.
  ## En una columna protegida el valor viaja como NA y no hay indices que dar,
  ## que es correcto: nombrar las filas seria senalar los valores.
  ##
  ## Las filas se buscan sobre la MISMA conversion que midio el valor -la del
  ## resumen cuantitativo- y no con `as.numeric(x)` sobre la columna cruda. La
  ## regla estaba escrita dos veces y la segunda no convertia como la primera:
  ## sobre un `factor`, `as.numeric()` devuelve los codigos de nivel, y sobre
  ## `"8888,0"` devuelve `NA`. Medido: cinco `8888` en las filas 41 a 45 de una
  ## columna factor, o escritos con coma decimal, daban la traza vacia y el aviso
  ## de incoherencia, mientras `outliers` -que ya usaba esta conversion- trazaba
  ## las mismas cinco filas.
  if (identical(tipo, "posible_centinela_numerico")) {
    valor <- suppressWarnings(as.numeric(fila$centinela_valor))
    if (!length(valor) || !isTRUE(is.finite(valor))) return(NULL)
    if (is.character(x) || is.factor(x)) {
      texto <- .texto_analizable(x)$valores
      convencion <- .convencion_numero_texto_fila(fila)
      numeros <- .leer_numeros_texto(texto, convencion)
      identidad <- .identidades_sentinelas_texto(
        texto, valor, convencion, valores_leidos = numeros
      )
      return(which(!is.na(identidad)))
    }
    numeros <- .numerico_trazable(
      .valores_cuantitativos_hallazgo(x, fila, resultado)
    )
    if (is.null(numeros) || length(numeros) != NROW(x)) return(NULL)
    return(which(!is.na(numeros) & numeros == valor))
  }
  ## Vale para cualquier tipo de columna: las filas con valor fuera del universo
  ## aplicable son las que la propia mascara declarada senala.
  if (identical(tipo, "valor_fuera_de_aplicabilidad")) {
    aplicable <- resultado$aplicable
    if (is.null(aplicable)) return(NULL)
    # Las filas indeterminadas no son filas fuera del universo: la regla no
    # dijo que no, dijo que no sabe.
    indeterminado <- attr(aplicable, "indeterminados_por_fila", exact = TRUE)
    if (is.null(indeterminado) || length(indeterminado) != length(aplicable)) {
      indeterminado <- rep(FALSE, length(aplicable))
    }
    return(which(!is.na(x) & !aplicable & !indeterminado))
  }
  # La condicion es que el analisis de geometria haya dejado sus indices, no que
  # la columna sea un objeto `sfc`. Estaba al reves, y eso descartaba una traza
  # que el paquete ya tenia calculada.
  #
  # Importa por como llegan las geometrias de una base: por DBI vienen como texto
  # WKT o como blob WKB, no como `sfc`. Con `inherits(x, "sfc")` el `switch` no
  # corria, `idx` quedaba NULL y la traza salia `no_disponible` -avisando de una
  # incoherencia que no existia, porque los indices estaban ahi-. Contra una tabla
  # PostGIS real eso produjo
  # `coordenada_fuera_dominio en geom: traza no disponible`.
  #
  # Los indices son posiciones de fila: valen igual este la geometria como `sfc`,
  # como texto o como binario. Mirar la clase de la columna era mirar lo que no
  # decidia.
  geometria <- resultado$geometria
  if (is.list(geometria)) {
    idx <- switch(
      tipo,
      geometria_invalida = geometria$indices_invalidas,
      geometria_vacia = geometria$indices_vacias,
      coordenada_fuera_dominio = geometria$indices_fuera_de_dominio,
      tipos_geometria_mixtos = geometria$indices_geometrias,
      NULL
    )
    if (!is.null(idx)) return(as.integer(idx))
  }
  if (.es_columna_compuesta(x)) {
    if (tipo == "tipo_compuesto_no_analizado") return(seq_len(NROW(x)))
    return(NULL)
  }
  if (is.list(x)) {
    ## Una columna de lista no admite analisis de texto, pero sus ausencias si
    ## son conocibles: `is.na()` las identifica elemento a elemento, y es el
    ## mismo criterio con el que se contaron. Contarlas sin nombrarlas era la
    ## unica incoherencia que la guarda seguia encontrando sobre estas columnas.
    if (identical(tipo, "faltantes")) return(which(is.na(x)))
    ## Y por el mismo criterio, en una columna constante las filas afectadas son
    ## todas las no ausentes: el unico valor distinto las ocupa por definicion.
    ## Contarlas sin nombrarlas era la incoherencia que quedaba.
    if (identical(tipo, "constante")) return(which(!is.na(x)))
    return(NULL)
  }
  n <- length(x)
  if (!n) return(integer())
  texto <- .texto_en_el_universo(x, aplicable)
  texto_completo <- texto
  mascara_largos <- tryCatch(resultado$texto_largo$mascara,
                              error = function(e) NULL)
  if (is.character(texto) && is.logical(mascara_largos) &&
      length(mascara_largos) == length(texto) && any(mascara_largos)) {
    texto[mascara_largos] <- NA
  }
  cuantitativos <- NULL
  cuantitativos_evaluados <- FALSE
  obtener_cuantitativos <- function() {
    if (!cuantitativos_evaluados) {
      cuantitativos <<- .cuantitativos_en_el_universo(
        .valores_cuantitativos_hallazgo(x, fila, resultado), aplicable
      )
      cuantitativos_evaluados <<- TRUE
    }
    cuantitativos
  }
  invisibles <- NULL
  obtener_invisibles <- function() {
    if (is.null(invisibles) && !is.null(texto) && is.character(texto)) {
      cache <- resultado$diagnostico_texto$cache_invisibles
      cache_valido <- is.list(cache) &&
        all(vapply(cache, function(mascara) {
          is.logical(mascara) && length(mascara) == length(texto)
        }, logical(1L)))
      if (cache_valido) {
        invisibles <<- cache
      } else {
        vocabulario <- .vocabulario_texto(texto, .umbral_vocabulario_barato)
        calculados <- .predicados_invisibles(vocabulario$valores)
        ambiguos <- attr(calculados, "ambiguo")
        if (isTRUE(vocabulario$usar)) {
          calculados <- lapply(calculados, function(mascara) {
            resultado <- mascara[vocabulario$indices]
            resultado[is.na(resultado)] <- FALSE
            resultado
          })
          ambiguos <- ambiguos[vocabulario$indices]
        }
        attr(calculados, "ambiguo") <- ambiguos
        invisibles <<- calculados
      }
    }
    invisibles
  }
  idx <- switch(
    tipo,
    tipo_compuesto_no_analizado = seq_len(n),
    # Las filas afectadas de una columna constante son todas las no ausentes: el
    # unico valor distinto las ocupa por definicion, la misma regla que ya rige
    # arriba para las columnas de lista. Comparar el texto contra la moda fallaba
    # en fecha-hora -`as.character()` del vector no lleva la zona y la moda
    # publicada si-, la traza salia vacia y el paquete se acusaba a si mismo de
    # una incoherencia en cualquier columna constante de fecha-hora.
    constante = which(!is.na(x)),
    valor_concentrado = {
      concentracion <- resultado$valor_concentrado
      if (!is.list(concentracion)) {
        NULL
      } else {
        tryCatch(
          which(!is.na(x) & x == concentracion$valor),
          error = function(e) NULL
        )
      }
    },
    casi_clave = if (!is.null(resultado$casi_clave)) {
      resultado$casi_clave$indices
    } else NULL,
    faltantes = {
      mascara <- tryCatch(resultado$faltantes_disfrazados$mascara,
                          error = function(e) NULL)
      if (is.null(mascara) || length(mascara) != n) NULL else
        which(is.na(x) | mascara)
    },
    faltantes_disfrazados = {
      mascara <- tryCatch(resultado$faltantes_disfrazados$mascara,
                          error = function(e) NULL)
      if (is.null(mascara) || length(mascara) != n) NULL else which(mascara)
    },
    espacios_sobrantes = if (is.null(texto_completo)) NULL else
      which(!is.na(texto_completo) &
        .celdas_texto_protegidas(texto_completo, "recortar_espacios")),
    controles_invisibles = {
      invisibles <- obtener_invisibles()
      if (is.null(invisibles)) NULL else which(invisibles$control)
    },
    entidades_html = if (is.null(texto)) NULL else
      which(.celdas_texto_protegidas(texto, "decodificar_entidades_html")),
    separadores_en_campo = {
      invisibles <- obtener_invisibles()
      if (is.null(invisibles)) NULL else which(invisibles$separador)
    },
    mayusculas_inconsistentes = if (is.null(texto)) NULL else {
      presentes <- !is.na(texto)
      # Datos del usuario. Bajo `LC_CTYPE=C`, `tolower("CAF\u00c9")` deja el
      # acento en mayuscula, los grupos no coinciden y el paquete terminaba
      # emitiendo doce avisos de defecto PROPIO -"es un problema de lupa, no de
      # sus datos"- sobre una tabla perfectamente ordinaria. El locale `C` no es
      # exotico: es el de muchos contenedores y el de varias verificaciones.
      canon <- .normalizacion_minusculas_vector(texto)
      canon_operativo <- .nombres_para_operar(canon[presentes])
      grupos <- .dividir_por_bytes(seq_len(n)[presentes], canon_operativo)
      .filas_colision_variantes_primero(grupos, texto)
    },
    normalizacion_unicode = if (is.null(texto) ||
      !requireNamespace("stringi", quietly = TRUE)) NULL else {
        presentes <- !is.na(texto)
        normal <- stringi::stri_trans_nfc(texto[presentes])
        grupos <- .dividir_por_bytes(
          which(presentes), .nombres_para_operar(normal)
        )
        .filas_colision_variantes_primero(grupos, texto)
      },
    codificacion_invalida = tryCatch(
      .texto_analizable(x)$posiciones, error = function(e) NULL
    ),
    codificacion_rota = if (is.null(texto)) NULL else {
      afectados_cache <- resultado$diagnostico_texto$cache_codificacion_afectados
      if (is.logical(afectados_cache) && length(afectados_cache) == length(texto)) {
        which(afectados_cache)
      } else {
        cod <- tryCatch(.analizar_codificacion_vocabulario(texto), error = function(e) NULL)
        if (is.null(cod) || is.null(cod$afectados)) NULL else
          which(cod$afectados)
      }
    },
    numero_como_texto = ,
    unidades_mixtas = ,
    monedas_mixtas = if (is.null(texto_completo)) NULL else {
      # La mascara del perfil si la armo sobre este mismo texto: ver
      # `.cache_trazas_numero()`.
      mascara <- .mascara_trazas_numero(
        resultado$numeros_texto$cache_trazas_numero, texto_completo, tipo,
        resultado$numeros_texto$convencion
      )
      if (is.null(mascara)) NULL else which(
        !is.na(texto_completo) & nzchar(texto_completo) & mascara
      )
    },
    celdas_multivaluadas = if (is.null(resultado$multivaluados)) NULL else {
      unlist(lapply(resultado$multivaluados, `[[`, "indices"),
             use.names = FALSE)
    },
    zona_horaria_fecha_hora = if (inherits(x, "POSIXt")) {
      presentes <- !is.na(x)
      zona <- .zona_horaria_origen(x)
      if (identical(zona, "sin_declarar")) return(NULL)
      origen <- format(x, "%Y-%m-%d", tz = zona)
      utc <- format(x, "%Y-%m-%d", tz = "UTC")
      which(presentes & origen != utc)
    } else NULL,
    valores_no_finitos = {
      cuantitativos_traza <- obtener_cuantitativos()
      valores <- .numerico_trazable(cuantitativos_traza)
      apartadas <- resultado$nan_apartados
      if (is.null(valores)) {
        apartadas
      } else {
        # Un entero escrito que el doble lee como infinito es un valor, como
        # en el resumen (`desbordados`, la clasificacion de la guarda).
        no_finitos <- (is.nan(valores) | is.infinite(valores)) &
          !.desbordados_traza(cuantitativos_traza, valores)
        no_finitos[apartadas] <- TRUE
        which(no_finitos)
      }
    },
    ceros_no_permitidos = {
      cuantitativos <- obtener_cuantitativos()
      if (is.null(cuantitativos) || !identical(cuantitativos$clase, "numero")) {
        NULL
      } else {
        valores <- cuantitativos$valores
        which(is.finite(valores) & valores == 0)
      }
    },
    negativos_no_permitidos = {
      cuantitativos <- obtener_cuantitativos()
      if (is.null(cuantitativos) || !identical(cuantitativos$clase, "numero")) {
        NULL
      } else {
        valores <- cuantitativos$valores
        which((is.finite(valores) | .desbordados_traza(cuantitativos, valores)) &
                valores < 0)
      }
    },
    valores_subnormales = {
      # Se traza sobre la columna entera y no sobre el resumen cuantitativo,
      # que no distingue un subnormal de un cero. La misma guarda de clase que
      # `.n_subnormales()`, por la misma razon.
      if (!is.double(x) || !is.null(oldClass(x))) {
        NULL
      } else {
        which(
          !is.na(x) & is.finite(x) & x != 0 & abs(x) < .Machine$double.xmin
        )
      }
    },
    outliers = {
      cuantitativos_traza <- obtener_cuantitativos()
      valores_traza <- .numerico_trazable(cuantitativos_traza)
      if (is.null(valores_traza)) {
        NULL
      } else {
        tryCatch({
          valores <- valores_traza
          finitos <- is.finite(valores) |
            .desbordados_traza(cuantitativos_traza, valores)
          valores_finitos <- valores[finitos]
          if (length(valores_finitos) < 4L) integer() else {
            q <- stats::quantile(valores_finitos, c(0.25, 0.75), names = FALSE)
            iqr <- q[[2L]] - q[[1L]]
            which(finitos & (
              valores < q[[1L]] - 1.5 * iqr |
                valores > q[[2L]] + 1.5 * iqr
            ))
          }
        }, error = function(e) NULL)
      }
    },
    patron_raro = .indices_patron_raro(
      if (is.character(x) || is.factor(x)) {
        x_texto <- x
        if (is.logical(mascara_largos) && length(mascara_largos) == length(x)) {
          x_texto[mascara_largos] <- NA_character_
        }
        x_texto
      } else x,
      resultado, expandir, distinguir_mayusculas
    ),
    NULL
  )
  if (is.null(idx)) return(NULL)
  as.integer(idx)
}

.trazabilidad_hallazgo <- function(tipo, hallazgo, datos, nombres,
                                   resultados, expandir, aproximados,
                                   indice_hallazgo, tipos_hallazgos, limite,
                                   distinguir_mayusculas = TRUE,
                                  clave = NULL, posicion = NULL,
                                  asignaciones_fecha = NULL) {
  unidad <- as.character(hallazgo$unidad_conteo[[1L]])
  # Solo lo contado en columnas no tiene filas que nombrar. Un hallazgo contado
  # en formatos si: las celdas escritas en esos formatos (mas abajo).
  if (identical(unidad, "columna")) {
    return(.trazabilidad_vacia("no_aplica", alcance = "no_aplica", limite = limite))
  }
  trazabilidad_precalculada <- hallazgo$trazabilidad[[1L]]
  if (tipo %in% c(
      "casi_duplicados_vocabulario", "variantes_equifrecuentes_vocabulario",
      "fecha_nacimiento_fuera_rango", "fecha_fallecimiento_fuera_rango",
      "largo_codigo_inconsistente", "digito_verificador_invalido",
      "posible_ausencia_estructural", "regla_silencia_ausencia",
      "faltantes_conjuntos", "ausencia_dependiente", "filas_vacias",
      "valor_fuera_dominio", "fecha_futura", "fecha_centinela",
      "casi_constante", "hora_invalida", "fecha_invalida",
      "identificador_con_ausentes",
      "texto_truncado", "apilamiento", "serie_acumulada_retrocede",
      "escala_mixta"
    ) &&
      is.list(trazabilidad_precalculada) &&
      !identical(trazabilidad_precalculada$estado, "no_disponible")) {
    return(.limitar_trazabilidad(
      trazabilidad_precalculada, limite = limite, clave = clave, datos = datos
    ))
  }
  if (tipo %in% c(
      "duplicados_aproximados", "duplicados_exactos_columnas",
      "duplicados_exactos_normalizados"
    )) {
    if (is.null(aproximados) || !nrow(aproximados$pares)) {
      return(.trazabilidad_vacia(limite = limite))
    }
    anteriores <- seq_len(indice_hallazgo - 1L)
    ocurrencia <- 1L + sum(
      tipos_hallazgos[anteriores] == tipo
    )
    tipo_par <- switch(
      tipo,
      duplicados_exactos_columnas = "exacto",
      duplicados_exactos_normalizados = "exacto_normalizado",
      "aproximado"
    )
    indices_pares <- which(aproximados$pares$tipo_par == tipo_par)
    if (ocurrencia > length(indices_pares)) {
      return(.trazabilidad_vacia(limite = limite))
    }
    pares <- aproximados$pares[indices_pares[[ocurrencia]], , drop = FALSE]
    parcial <- aproximados$alcance$n_pares_comparados[[1L]] <
      aproximados$alcance$n_pares_posibles[[1L]]
    traza <- .trazabilidad_indices(
      c(pares$fila_1[[1L]], pares$fila_2[[1L]]),
      if (parcial) "comparacion_parcial" else "comparacion_completa", limite,
      clave = clave, datos = datos
    )
    columnas_traza <- aproximados$columnas
    if (is.null(columnas_traza) || !length(columnas_traza)) {
      columnas_traza <- .separar_nombres_columnas_historico(
        as.character(hallazgo$columna[[1L]]), sep = ", "
      )
    }
    traza$columnas <- as.character(columnas_traza)
    return(traza)
  }
  if (tipo == "filas_duplicadas") {
    duplicadas <- .filas_duplicadas_base(datos)
    indices <- if (is.null(duplicadas)) {
      integer()
    } else {
      which(duplicadas$adelante | duplicadas$atras)
    }
    traza <- .trazabilidad_indices(
      indices, "completo", limite, clave = clave, datos = datos
    )
    return(traza)
  }
  # La unicidad de la clave se evalua entre filas completas. Las filas con
  # ausentes tienen su hallazgo propio y no se mezclan con esta traza.
  if (tipo %in% c("clave_no_unica", "clave_con_ausentes")) {
    if (is.null(clave) || !length(clave) ||
        anyNA(.indice_nombre(clave, names(datos)))) {
      return(.trazabilidad_vacia(limite = limite))
    }
    valores <- .seleccionar_columnas(datos, clave)
    filas_con_ausentes <- .filas_clave_con_ausentes(valores)
    if (is.null(filas_con_ausentes)) {
      return(.trazabilidad_vacia(limite = limite))
    }
    if (tipo == "clave_con_ausentes") {
      indices <- which(filas_con_ausentes)
    } else {
      indices_completas <- which(!filas_con_ausentes)
      duplicadas <- .filas_duplicadas_base(
        valores[indices_completas, , drop = FALSE]
      )
      if (is.null(duplicadas)) {
        return(.trazabilidad_vacia(limite = limite))
      }
      indices <- indices_completas[which(
        duplicadas$adelante | duplicadas$atras
      )]
    }
    return(.trazabilidad_indices(
      indices, "completo", limite, clave = clave, datos = datos
    ))
  }
  if (tipo == "relacion_orden_columnas") {
    traza_original <- hallazgo$trazabilidad[[1L]]
    nombres_par <- if (is.list(traza_original) &&
                       length(traza_original$columnas) == 2L) {
      as.character(traza_original$columnas)
    } else {
      .separar_nombres_columnas_historico(
        as.character(hallazgo$columna[[1L]]), sep = ","
      )
    }
    if (length(nombres_par) != 2L) {
      return(.trazabilidad_vacia(limite = limite))
    }
    # Por la posicion que dejo el detector: con un nombre repetido, "x,x"
    # resolvia las dos a la primera columna y comparaba la columna consigo
    # misma. Sin posicion y con un nombre repetido, la traza no esta disponible.
    indices_columnas <- if (length(posicion) == 2L) {
      c(
        .indice_columna_hallazgo(nombres_par[[1L]], nombres, posicion[[1L]]),
        .indice_columna_hallazgo(nombres_par[[2L]], nombres, posicion[[2L]])
      )
    } else {
      c(
        .indice_columna_hallazgo(nombres_par[[1L]], nombres),
        .indice_columna_hallazgo(nombres_par[[2L]], nombres)
      )
    }
    if (anyNA(indices_columnas)) {
      return(.trazabilidad_vacia(limite = limite))
    }
    # Con la misma mascara que el detector: sin ella la traza volvia a leer la
    # celda declarada y nombraba una fila que el hallazgo no cuenta.
    lado <- function(k) {
      tryCatch(
        .valores_orden_columna(
          datos[[k]], resultados[[k]]$fila, resultados[[k]]$formatos,
          regla = resultados[[k]]$regla_ausencia,
          ausencia = .ausencia_declarada_de(datos[[k]], resultados[[k]])
        ),
        error = function(e) NULL
      )
    }
    izquierda <- lado(indices_columnas[[1L]])
    derecha <- lado(indices_columnas[[2L]])
    if (is.null(izquierda) || is.null(derecha) ||
        length(izquierda) != length(derecha)) {
      return(.trazabilidad_vacia(limite = limite))
    }
    comparables <- is.finite(izquierda) & is.finite(derecha)
    indices <- which(comparables & izquierda > derecha)
    traza <- .trazabilidad_indices(
      indices, "completo", limite, clave = clave, datos = datos
    )
    traza$columnas <- nombres_par
    return(traza)
  }
  # Las dos relaciones cuya traza deja armada su detector, con todas las filas
  # que la rompen (o con las primeras y su total): aca solo se recorta al tope.
  if (tipo %in% c(
      "relacion_aritmetica_columnas", "relacion_funcional_columnas"
    )) {
    trazabilidad <- hallazgo$trazabilidad[[1L]]
    if (!is.list(trazabilidad)) {
      return(.trazabilidad_vacia(limite = limite))
    }
    traza <- if (identical(trazabilidad$estado, "no_disponible")) {
      trazabilidad
    } else {
      .limitar_trazabilidad(
        trazabilidad, limite = limite, clave = clave, datos = datos
      )
    }
    columnas_traza <- trazabilidad$columnas
    if (!length(columnas_traza)) {
      columnas_traza <- .separar_nombres_columnas_historico(
        as.character(hallazgo$columna[[1L]]), sep = ","
      )
    }
    if (length(columnas_traza)) traza$columnas <- as.character(columnas_traza)
    return(traza)
  }
  if (tipo == "bloqueo_por_con_perdida") {
    return(.trazabilidad_vacia(
      estado = "no_disponible",
      total = hallazgo$n_afectados[[1L]],
      alcance = "bloqueo_fuera_de_alcance", limite = limite
    ))
  }
  nombre <- as.character(hallazgo$columna[[1L]])
  indice <- .indice_columna_hallazgo(nombre, nombres, posicion)
  if (is.na(indice)) return(.trazabilidad_vacia(limite = limite))
  if (tipo %in% .TIPOS_HALLAZGO_FORMATO_FECHA) {
    return(.trazabilidad_formato_fecha(
      tipo, datos, indice, resultados[[indice]], limite, clave,
      asignaciones_fecha
    ))
  }
  indices <- .indices_hallazgo_columna(
    tipo, datos[[indice]], resultados[[indice]]$fila,
    resultados[[indice]], expandir, distinguir_mayusculas,
    aplicable = resultados[[indice]]$aplicable
  )
  # Si se declaro un universo aplicable, la traza no puede nombrar filas que
  # quedaron fuera: el conteo ya las excluye y nombrarlas igual produce la
  # incoherencia que la guarda detecta con razon. El hallazgo del valor fuera de
  # aplicabilidad es la excepcion, porque justamente vive ahi.
  aplicable <- resultados[[indice]]$aplicable
  if (!is.null(indices) && !is.null(aplicable) && !all(aplicable) &&
      !identical(tipo, "valor_fuera_de_aplicabilidad")) {
    indices <- indices[aplicable[indices]]
  }
  if (tipo == "patron_raro") {
    alcance <- .alcance_patron_raro(resultados[[indice]]$patrones)
    traza <- if (is.null(indices)) {
      .trazabilidad_vacia(alcance = alcance, limite = limite)
    } else {
      .trazabilidad_indices(
        indices, alcance, limite, clave = clave, datos = datos
      )
    }
    patrones <- resultados[[indice]]$patrones
    traza$n_patrones_raros <- attr(
      patrones, "n_patrones_raros", exact = TRUE
    )
    traza$n_patrones_raros_trazabilidad <- length(attr(
      patrones, "patrones_raros_trazabilidad", exact = TRUE
    ))
    traza$limite_patrones_raros_trazabilidad <- attr(
      patrones, "limite_patrones_raros_trazabilidad", exact = TRUE
    )
    return(traza)
  }
  if (tipo == "faltantes_disfrazados") {
    traza <- if (is.null(indices)) {
      .trazabilidad_vacia(limite = limite)
    } else {
      .trazabilidad_indices(
        indices, "completo", limite, clave = clave, datos = datos
      )
    }
    # Los centinelas numericos que el detector conto en la columna: la evidencia
    # muestra solo las seis marcas mas frecuentes, y el plan de limpieza
    # necesita el conjunto entero para convertir esas celdas y ninguna otra.
    # Con la traza vacia tambien: que no haya indices no cambia que se conto.
    contados <- resultados[[indice]]$faltantes_disfrazados$sentinelas_contados
    traza$sentinelas_contados <- if (is.numeric(contados)) {
      as.numeric(contados)
    } else {
      numeric()
    }
    # Lo mismo con las marcas textuales: el plan convierte esos textos, los
    # que el perfil decidio, en lugar de volver a buscarlos en los datos.
    disfrazados <- resultados[[indice]]$faltantes_disfrazados
    marcadores <- disfrazados$marcadores_contados
    fechas <- disfrazados$centinelas_fecha_contados
    traza$marcadores_contados <- if (is.character(marcadores)) {
      marcadores
    } else {
      character()
    }
    traza$centinelas_fecha_contados <- if (is.character(fechas)) {
      fechas
    } else {
      character()
    }
    orden <- disfrazados$orden_marcadores_plan
    if (is.list(orden) && is.character(orden$marcadores) &&
        is.character(orden$fechas)) {
      attr(traza, "orden_marcadores_plan") <- orden
    }
    return(traza)
  }
  if (is.null(indices)) {
    return(.trazabilidad_vacia(limite = limite))
  }
  .trazabilidad_indices(
    indices, "completo", limite, clave = clave, datos = datos
  )
}

# La traza de un hallazgo que cuenta formatos de fecha: las celdas escritas en
# formatos con el problema que el hallazgo afirma. Es la regla de la unidad hermana
# `valor_distinto` con el formato en el lugar del valor, y por eso `total` no es
# `n_afectados` -uno cuenta filas y el otro formatos-.
#
# - `formatos_fecha_mixtos` cuenta todos los formatos: van todas las filas con
#   fecha, las de las representaciones no dominantes primero para que el tope
#   no se lleve lo accionable, y el reparto con los nombres que ya usan los
#   hallazgos de vocabulario.
# - `anio_de_dos_digitos`: toda fila cuya escritura solo admite lecturas con el
#   ano de dos cifras, tambien las que dos de esas lecturas aceptan y no cuenta
#   el `n` de ninguna -`01/12/20` entre `%d/%m/%y` y `%m/%d/%y`-.
# - `formato_fecha_ambiguo`: toda fila escrita en una lectura que la columna
#   entera no puede resolver.
#
# Las filas salen de la columna ENTERA, y los formatos tambien: la traza
# contesta en que filas esta el problema, y eso no depende de lo que vio la
# muestra. Puede nombrar filas escritas en formatos que la muestra no llego a
# ver; la evidencia y `n_afectados` siguen siendo los de la muestra.
# Eso cuesta una segunda deteccion, y por eso se paga solo aca -cuando el
# hallazgo salio- y una vez por columna: `asignaciones`, un entorno que comparten
# los hallazgos de la misma llamada, guarda la de cada columna para sus tres
# tipos.
.trazabilidad_formato_fecha <- function(tipo, datos, indice, resultado,
                                        limite, clave = NULL,
                                        asignaciones = NULL) {
  llave <- as.character(indice)
  asignacion <- if (is.environment(asignaciones)) asignaciones[[llave]] else NULL
  if (is.null(asignacion)) {
    texto <- .texto_en_el_universo(datos[[indice]], resultado$aplicable)
    asignacion <- if (is.character(texto)) {
      tryCatch(.filas_formatos_fecha(texto), error = function(e) NULL)
    } else NULL
    # `FALSE` y no `NULL`: que no haya asignacion tambien se recuerda.
    if (is.null(asignacion)) asignacion <- FALSE
    if (is.environment(asignaciones)) asignaciones[[llave]] <- asignacion
  }
  if (!is.list(asignacion)) return(.trazabilidad_vacia(limite = limite))
  reparto <- NULL
  if (identical(tipo, "formatos_fecha_mixtos")) {
    reparto <- .reparto_filas_formatos_fecha(asignacion)
    indices <- c(reparto$variantes, reparto$dominantes)
  } else if (identical(tipo, "anio_de_dos_digitos")) {
    indices <- .filas_de_formatos_fecha(
      asignacion, .lecturas_anio_corto(asignacion)
    )
  } else {
    indices <- .filas_de_formatos_fecha(
      asignacion, .formatos_fecha_ambiguos(asignacion$tabla)$formato
    )
    # La muestra no pudo resolver una lectura que la columna entera si
    # resuelve -los valores que la deciden cayeron fuera de la muestra-: no
    # queda ninguna fila ambigua del modo que el hallazgo dice. Se nombran
    # entonces las celdas que admiten dos o mas de las lecturas que el hallazgo
    # cita, que son las que lo hicieron salir; nombrar ninguna dejaria un
    # hallazgo de formato sin filas.
    if (!length(indices)) {
      indices <- .filas_que_admiten_varias(
        asignacion, .formatos_fecha_ambiguos(resultado$formatos)$formato
      )
    }
  }
  traza <- .trazabilidad_indices(indices, "completo", limite = Inf)
  if (identical(traza$estado, "no_disponible")) {
    return(.trazabilidad_vacia(limite = limite))
  }
  if (!is.null(reparto)) {
    traza$n_filas_formas_variantes <- length(reparto$variantes)
    traza$n_filas_formas_dominantes <- length(reparto$dominantes)
  }
  .limitar_trazabilidad(traza, limite = limite, clave = clave, datos = datos)
}

.agregar_trazabilidad_hallazgos <- function(
    hallazgos, datos, nombres, resultados, expandir = FALSE,
    aproximados = NULL, limite = 1000L, distinguir_mayusculas = TRUE,
    clave = NULL) {
  if (!nrow(hallazgos)) {
    hallazgos$trazabilidad <- I(list())
    return(hallazgos)
  }
  tipos_hallazgos <- as.character(hallazgos$tipo_hallazgo)
  # La posicion de la columna que dejo el detector, si la dejo. Se lee antes de
  # calcular las trazas -que reemplazan a la provisoria- y no se publica.
  posiciones <- lapply(hallazgos$trazabilidad, function(traza) {
    if (is.list(traza)) traza[["posicion_columna"]] else NULL
  })
  # Un hallazgo contado en columnas no tiene filas que trazar, y
  # `.trazabilidad_hallazgo()` le devuelve la traza `no_aplica` antes de mirar
  # nada mas. Se resuelve aca, sin extraer la fila con `hallazgos[i, ]`: cuando
  # `columnas_duplicadas` publicaba un hallazgo por par, 300 columnas iguales
  # eran 44.850, y extraer cada fila de esa tabla costaba 4,4 de los 10,1 s de
  # esta funcion. Sigue valiendo para cualquier tabla con muchos hallazgos
  # contados en columnas.
  sin_filas <- as.character(hallazgos$unidad_conteo) %in% "columna"
  traza_no_aplica <- .trazabilidad_vacia(
    "no_aplica", alcance = "no_aplica", limite = limite
  )
  # Ver `.trazabilidad_formato_fecha()`: una deteccion por columna, no por
  # hallazgo.
  asignaciones_fecha <- new.env(parent = emptyenv())
  trazabilidad <- vector("list", nrow(hallazgos))
  trazabilidad[sin_filas] <- list(traza_no_aplica)
  trazabilidad[!sin_filas] <- lapply(which(!sin_filas), function(i) {
    traza <- .trazabilidad_hallazgo(
      as.character(hallazgos$tipo_hallazgo[[i]]), hallazgos[i, , drop = FALSE],
      datos, nombres, resultados, expandir, aproximados, i,
      tipos_hallazgos, limite, distinguir_mayusculas, clave = clave,
      posicion = posiciones[[i]], asignaciones_fecha = asignaciones_fecha
    )
    # Las filas completas de una traza cortada sirven para no repetir filas
    # entre hallazgos (ver `.dominio_una_voz()`); tampoco se publican.
    if (is.list(traza)) {
      traza[["posicion_columna"]] <- NULL
      traza[["indices_completos"]] <- NULL
    }
    traza
  })
  hallazgos$trazabilidad <- I(trazabilidad)
  # Solo tres tipos se ajustan con su traza. Recorrer los demas no cambiaba
  # nada y buscaba igual la columna de cada uno entre todos los nombres, que
  # crece con el producto de hallazgos por columnas: 5,2 s con 300 columnas
  # iguales.
  ajustables <- which(tipos_hallazgos %in% c(
    "patron_raro", "casi_duplicados_vocabulario",
    "variantes_equifrecuentes_vocabulario"
  ))
  for (i in ajustables) {
    traza <- hallazgos$trazabilidad[[i]]
    tipo <- as.character(hallazgos$tipo_hallazgo[[i]])
    indice_resultado <- .indice_columna_hallazgo(
      as.character(hallazgos$columna[[i]]), nombres, posiciones[[i]]
    )
    if (tipo == "patron_raro" && is.list(traza) &&
        !identical(traza$estado, "no_disponible") &&
        isTRUE(is.finite(traza$total)) &&
        !is.na(indice_resultado) &&
        !isTRUE(.patrones_raros_recortados(
          resultados[[indice_resultado]]$patrones
        )) && is.na(hallazgos$n_afectados[[i]])) {
      hallazgos$n_afectados[[i]] <- traza$total
    }
    if (tipo %in% c(
        "casi_duplicados_vocabulario", "variantes_equifrecuentes_vocabulario"
      ) &&
        length(traza$mostrados_formas_dominantes) == 1L &&
        length(traza$mostrados_formas_variantes) == 1L) {
      hallazgos$evidencia[[i]] <- paste0(
        hallazgos$evidencia[[i]], "; traza: ",
        .formatear_numero_publicado(traza$mostrados),
        if (traza$mostrados == 1L) " fila mostrada (" else " filas mostradas (",
        .formatear_numero_publicado(traza$mostrados_formas_variantes),
        " formas variantes, ",
        .formatear_numero_publicado(traza$mostrados_formas_dominantes),
        " formas dominantes); total=",
        .formatear_numero_publicado(traza$total)
      )
    }
  }
  .advertir_incoherencias_trazabilidad(
    hallazgos, datos, nombres,
    aplicables = lapply(resultados, `[[`, "aplicable"),
    posiciones = posiciones
  )
  hallazgos
}

# La columna de la que habla un hallazgo, por su POSICION cuando el detector la
# dejo. El nombre no la identifica si la tabla lo repite: buscandola por nombre
# siempre salia la primera, y la traza del outlier de la segunda columna `x`
# apuntaba a la fila del outlier de la primera, publicada como `disponible`
# (medido: filas 4 y 4 donde a mano son 4 y 10). Es la misma regla que con los
# nombres marcados `bytes`: la columna se busca por su posicion.
#
# Sin posicion y con un nombre repetido no hay respuesta, y se dice: `NA`, que
# deja la traza `no_disponible` en vez de apuntar a la columna equivocada.
.indice_columna_hallazgo <- function(nombre, nombres, posicion = NULL) {
  if (length(posicion) == 1L && !is.na(posicion) &&
      posicion >= 1L && posicion <= length(nombres) &&
      identical(
        .nombres_para_operar(nombres[[posicion]]),
        .nombres_para_operar(nombre)
      )) {
    return(as.integer(posicion))
  }
  indice <- .indice_nombre(nombre, nombres)
  if (is.na(indice) || .nombres_repetidos(nombres)[[indice]]) {
    return(NA_integer_)
  }
  indice
}

.indices_unidades_valor_distinto <- function(tipo, x, trazabilidad,
                                            aplicable = NULL) {
  if (tipo %in% c(
      "casi_duplicados_vocabulario", "variantes_equifrecuentes_vocabulario"
    )) {
    representantes <- trazabilidad$indices_unidades
    if (is.null(representantes)) return(NULL)
    textos <- tryCatch(
      suppressWarnings(as.character(.texto_analizable(x)$valores)),
      error = function(e) NULL
    )
    if (is.null(textos)) return(NULL)
    unidades <- textos[as.integer(representantes)]
    return(list(
      indices = which(!is.na(textos) & textos %in% unidades),
      n_unidades = length(representantes)
    ))
  }
  textos <- tryCatch(
    suppressWarnings(as.character(.texto_analizable(x)$valores)),
    error = function(e) NULL
  )
  if (is.null(textos)) return(NULL)
  # La guarda tiene que recomputar sobre EL MISMO universo que la traza, o acusa una
  # incoherencia que no existe. Es la otra mitad del par: si las dos mitades no
  # miran lo mismo, el aviso dispara aunque las dos esten bien por separado.
  if (!is.null(aplicable) && length(aplicable) == length(textos) &&
      !all(aplicable)) {
    textos[!aplicable] <- NA_character_
  }
  presentes <- !is.na(textos)
  unicos <- unique(textos[presentes])
  if (tipo == "mayusculas_inconsistentes") {
    # La otra mitad del mismo par: aca se arma la trazabilidad que se compara
    # contra los grupos de arriba. Si las dos no pliegan igual, el aviso de
    # inconsistencia dispara aunque las dos esten bien por separado.
    canonicos <- .normalizacion_minusculas_vector(unicos)
  } else if (tipo == "normalizacion_unicode" &&
             requireNamespace("stringi", quietly = TRUE)) {
    canonicos <- stringi::stri_trans_nfc(unicos)
  } else {
    return(NULL)
  }
  colision <- duplicated(canonicos) | duplicated(canonicos, fromLast = TRUE)
  list(
    indices = which(presentes & textos %in% unicos[colision]),
    n_unidades = sum(colision)
  )
}

# Un hallazgo informativo (`ok`) que cuenta filas: `posible_ausencia_estructural`
# y `regla_silencia_ausencia`. Los demas informativos cuentan columnas o cuentan
# cero, y no tienen filas que deber.
.informativo_cuenta_filas <- function(unidad, afectados) {
  !is.na(unidad) & unidad == "fila" & is.finite(afectados) & afectados > 0
}

.advertir_incoherencias_trazabilidad <- function(hallazgos, datos = NULL,
                                                 nombres = NULL,
                                                 aplicables = NULL,
                                                 posiciones = NULL) {
  if (!nrow(hallazgos)) return(invisible(hallazgos))
  # Sin `severidad` no se puede decidir: la guarda salta los hallazgos
  # informativos que no cuentan filas comparando ese campo, y sin
  # el acusaria a todos. Desde que esta guarda corre tambien al PUBLICAR, le
  # llegan objetos a los que les falta una columna, y acusar sin el campo que
  # decide es una acusacion falsa.
  campos <- c("severidad", "n_afectados", "unidad_conteo", "trazabilidad")
  if (!all(campos %in% names(hallazgos))) return(invisible(hallazgos))
  problemas <- character()
  # La guarda corre en dos momentos: al construir el perfil, con los datos, y
  # al publicarlo -`hallazgos()`, `reportar()`-, sin ellos. Lo que se construye
  # ahora tiene que nombrar las filas de todo hallazgo que las cuenta. Lo que se
  # publica puede ser un perfil guardado por una version anterior, que dejaba
  # sin filas a los hallazgos de formato de fecha (`no_aplica`) y a los dos
  # informativos de ausencia (la traza vacia con la que nacen): esas dos formas
  # se toleran solo ahi. Acusarlas seria avisar, sobre un archivo de ayer, de un
  # problema que ese archivo no tiene.
  construyendo <- !is.null(datos)
  # Las filas que el recorrido de abajo saltea sin acusar nada se separan antes,
  # de una vez: las informativas (`ok`), las que no traen una traza, y las
  # contadas en columnas con su traza `no_aplica`. Cuando
  # `columnas_duplicadas` publicaba un hallazgo por par, 1.000 columnas iguales
  # eran 499.500, todos de la ultima clase, y recorrerlos de a uno costaba 10 s
  # al perfilar y otros 8 en cada `hallazgos()`. Las demas filas siguen el recorrido completo, en el
  # mismo orden. Un objeto editado a mano con columnas de otro tipo lo sigue
  # entero.
  revisar <- seq_len(nrow(hallazgos))
  if (is.numeric(hallazgos$n_afectados) && is.list(hallazgos$trazabilidad) &&
      (is.character(hallazgos$severidad) || is.factor(hallazgos$severidad)) &&
      (is.character(hallazgos$unidad_conteo) ||
       is.factor(hallazgos$unidad_conteo))) {
    trazas <- hallazgos$trazabilidad
    severidades <- as.character(hallazgos$severidad)
    afectados_todos <- hallazgos$n_afectados
    unidades <- as.character(hallazgos$unidad_conteo)
    informativa <- !is.na(severidades) & severidades == "ok" &
      !.informativo_cuenta_filas(unidades, afectados_todos)
    sin_traza <- !vapply(trazas, is.list, logical(1L))
    no_aplica_declarada <- !informativa & !sin_traza &
      is.finite(afectados_todos) & afectados_todos != 0 &
      !is.na(unidades) &
      (unidades == "columna" | (unidades == "formato" & !construyendo))
    no_aplica_declarada[no_aplica_declarada] <- vapply(
      trazas[no_aplica_declarada], function(traza) {
        identical(traza$estado, "no_aplica") ||
          identical(traza$alcance, "no_aplica")
      }, logical(1L)
    )
    revisar <- which(!(informativa | sin_traza | no_aplica_declarada))
  }
  for (i in revisar) {
    severidad <- as.character(hallazgos$severidad[[i]])
    afectados <- hallazgos$n_afectados[[i]]
    unidad <- as.character(hallazgos$unidad_conteo[[i]])
    traza <- hallazgos$trazabilidad[[i]]
    if (!is.list(traza)) next
    # Un informativo no afirma un defecto y casi siempre cuenta columnas o
    # cuenta cero. El que cuenta filas se revisa como cualquier otro: decia
    # "200 ausencias" sin nombrar ninguna y la guarda no lo miraba.
    informativo <- identical(severidad, "ok")
    if (informativo && !isTRUE(.informativo_cuenta_filas(unidad, afectados))) {
      next
    }
    etiqueta <- paste0(
      as.character(hallazgos$tipo_hallazgo[[i]]), " en ",
      as.character(hallazgos$columna[[i]])
    )
    if (isTRUE(is.finite(afectados)) && afectados == 0) {
      problemas <- c(problemas, paste0(etiqueta, ": n_afectados=0"))
      next
    }
    if (!isTRUE(is.finite(afectados)) || is.na(unidad)) next
    no_aplica <- identical(traza$estado, "no_aplica") ||
      identical(traza$alcance, "no_aplica")
    if (identical(unidad, "formato") && no_aplica) {
      if (construyendo) {
        problemas <- c(problemas, paste0(
          etiqueta, ": hallazgo de formato sin filas"
        ))
      }
      next
    }
    if (identical(unidad, "columna") && !no_aplica) {
      problemas <- c(problemas, paste0(etiqueta, ": falta no_aplica"))
      next
    }
    if (no_aplica || unidad %in% c("par", "valor_positivo")) next
    # Una traza retenida a proposito -los indices de una muestra del motor sin
    # orden demostrado estable- no es una incoherencia: el perfil la declara
    # en `cobertura_diagnosticos`. Solo ese alcance se exime; cualquier otra
    # traza `no_disponible` sigue acusandose.
    if (identical(traza$estado, "no_disponible") &&
        identical(traza$alcance, .ALCANCE_TRAZA_ORDEN_INESTABLE)) next
    if (identical(traza$estado, "no_disponible")) {
      if (informativo && !construyendo &&
          identical(traza$alcance, "no_evaluado")) next
      problemas <- c(problemas, paste0(etiqueta, ": traza no disponible"))
      next
    }
    total <- traza$total
    indices <- unique(as.integer(traza$indices_fila))
    if (!isTRUE(is.finite(total)) ||
        (total != length(indices) && !isTRUE(traza$truncado))) {
      problemas <- c(problemas, paste0(
        etiqueta, ": total de traza no coincide con sus \u00edndices"
      ))
      next
    }
    # El reparto entre formas variantes y dominantes parte el total: si no lo
    # suma, `mostrados_formas_variantes` ya no dice cuantas de las filas
    # mostradas son las accionables.
    variantes <- traza$n_filas_formas_variantes
    dominantes <- traza$n_filas_formas_dominantes
    if ((length(variantes) || length(dominantes)) &&
        !isTRUE(length(variantes) == 1L && length(dominantes) == 1L &&
                  variantes + dominantes == total)) {
      problemas <- c(problemas, paste0(
        etiqueta, ": el reparto de la traza no suma su total"
      ))
      next
    }
    if (unidad %in% c("fila", "geometria")) {
      if (total != afectados) {
        problemas <- c(problemas, paste0(
          etiqueta, ": cuenta ", afectados, " y traza ", total
        ))
      }
      next
    }
    if (unidad == "valor_distinto" && !is.null(datos) &&
        !is.null(nombres)) {
      columna <- as.character(hallazgos$columna[[i]])
      indice_columna <- .indice_columna_hallazgo(
        columna, nombres,
        if (length(posiciones) >= i) posiciones[[i]] else NULL
      )
      esperados <- if (!is.na(indice_columna)) {
        .indices_unidades_valor_distinto(
          as.character(hallazgos$tipo_hallazgo[[i]]),
          datos[[indice_columna]], traza,
          aplicable = if (is.list(aplicables)) {
            aplicables[[indice_columna]]
          } else {
            NULL
          }
        )
      } else NULL
      if (!is.null(esperados)) {
        esperados_filas <- unique(as.integer(esperados$indices))
        if (esperados$n_unidades != afectados ||
            total != length(esperados_filas) ||
            any(!indices %in% esperados_filas) ||
            (!isTRUE(traza$truncado) &&
              any(!esperados_filas %in% indices))) {
          problemas <- c(problemas, paste0(
            etiqueta, ": unidades y filas trazadas no coinciden"
          ))
        }
      }
    }
  }
  # Las condiciones de arriba comparan dos salidas del propio `lupa` -lo que
  # el hallazgo afirma contra las filas que se le adjuntaron-, y ninguna mira los
  # datos del usuario. No hay nada que corregir en la tabla, y decir "la
  # trazabilidad contiene incoherencias" mandaba a buscar en los datos algo que
  # esta en el codigo.
  #
  # Es una guarda de invariante contra regresiones, y su destinatario nunca fue
  # quien usa el paquete: `tests/testthat/test-guardas-trazabilidad.R` la dispara
  # **mutando `n_afectados` a mano** despues de perfilar, y comprueba con
  # `expect_no_warning()` que el perfil intacto no la emite.
  if (length(problemas)) {
    condicion <- structure(
      list(
        message = paste0(
          "Un hallazgo qued\u00f3 con su trazabilidad inconsistente. ",
          "**Es un problema de `lupa`, no de sus datos**: no hay nada que ",
          "corregir en la tabla.
",
          "Lo que significa para lo que est\u00e1 leyendo: las filas que respaldan ",
          "ese hallazgo pueden no corresponderse con lo que el hallazgo cuenta. ",
          "El hallazgo se conserva para no ocultar la evidencia.
",
          "Si modific\u00f3 a mano el objeto del perfil, esa es la causa m\u00e1s ",
          "probable; si no, conviene reportarlo con este detalle: ",
          paste(problemas, collapse = "; "), "."
        ),
        call = NULL
      ),
      class = c("lupa_trazabilidad_incoherente", "warning", "condition")
    )
    .avisar(condicion)
  }
  invisible(hallazgos)
}

.tipos_equivalentes <- function(declarado, inferido) {
  if (identical(declarado, inferido)) {
    return(TRUE)
  }
  if (declarado %in% c("factor", "factor-ordenado", "texto") &&
      inferido %in% c("texto", "identificador", "desconocido")) {
    return(TRUE)
  }
  # Un `tipo_declarado` que NO pertenece al vocabulario comparable -porque es el
  # nombre de una clase de R, como `difftime`, `hms` o `units`- no puede
  # contradecir al tipo inferido: son dos afirmaciones sobre cosas distintas. Sin
  # esto, publicar la clase real haria disparar un `tipo_declarado_distinto`
  # falso en toda columna de duracion. Se comparan los tipos que el paquete
  # produce; una clase ajena se declara y no se discute.
  !(declarado %in% .VOCABULARIO_TIPOS_COMPARABLES)
}

# Los tipos que el paquete produce, y por lo tanto los unicos que puede comparar
# entre si. Lo que cae afuera es el nombre de una clase de R que se publica tal
# cual porque el dato la trae.
.VOCABULARIO_TIPOS_COMPARABLES <- c(
  "entero", "doble", "texto", "logico", "factor", "factor-ordenado",
  "fecha", "fecha-hora", "integer64", "matriz", "identificador", "desconocido"
)

.hallazgos_geometria_compuestos <- function(
    resultado, fila, nombre, geometria, estado_outliers,
    agregar, agregar_cobertura) {
    if (identical(estado_outliers, "codigo_declarado")) {
      agregar_cobertura(
        "outliers", nombre, resultado$cuantitativo$motivo_outliers,
        paste(
          "Si la columna es una magnitud y no un c\u00f3digo, quitarla de",
          "`columnas_codigo` para medir sus l\u00edmites de Tukey."
        )
      )
    } else if (identical(estado_outliers, "no_evaluado")) {
      agregar_cobertura(
        "outliers", nombre, resultado$cuantitativo$motivo_outliers,
        paste(
          "Reunir al menos 20 valores finitos con variaci\u00f3n, o declarar otro",
          "criterio de distancia antes de interpretar outliers."
        )
      )
    }
    if (isTRUE(resultado$secuencia_entera$no_evaluada)) {
      agregar_cobertura(
        "secuencia_entera", nombre,
        resultado$secuencia_entera$motivo_no_evaluada,
        "Instalar el paquete 'bit64' para registrar sus m\u00e9todos y medir la secuencia entera.",
        "bit64"
      )
    }
    # La columna se reconocio como geometrica y no se pudo convertir: la
    # geometria aplica y lo que falta es la medicion. Antes esto no producia
    # ninguna fila y `cobertura_diagnosticos` quedaba vacia sobre una columna
    # espacial, que es la forma silenciosa del mismo defecto.
    if (!isTRUE(geometria$aplica) &&
        !is.null(geometria$motivo_representacion) &&
        !is.na(geometria$motivo_representacion)) {
      agregar_cobertura(
        "perfil_geometria", nombre, geometria$motivo_representacion,
        paste(
          "Convertir la columna a una geometr\u00eda de 'sf' antes de perfilar, o",
            "declarar que la columna no es geom\u00e9trica."
        )
      )
    }
    if (isTRUE(geometria$aplica)) {
      # Lo que no convirtio y no borro la medicion de la columna: se declara con
      # su cifra, como el recorte del presupuesto.
      if (isTRUE(geometria$geometria_convertida) &&
          isTRUE(geometria$n_valores_no_convertidos > 0L) &&
          !is.null(geometria$motivo_conversion) &&
          !is.na(geometria$motivo_conversion)) {
        agregar_cobertura(
          "perfil_geometria", nombre, geometria$motivo_conversion,
          paste(
            "Revisar esos valores en la fuente: los que no tienen la forma de",
            "su representaci\u00f3n no se entregan a sf para no arriesgar el proceso."
          )
        )
      }
      if (isTRUE(geometria$geometrias_recortadas)) {
        del_recorte <- .hallazgos_del_recorte_geometria(geometria)
        agregar_cobertura(
          "perfil_geometria", nombre,
          paste0(
            geometria$motivo_recorte,
            if (length(del_recorte) == 5L) {
              " De los valores convertidos salen todos los hallazgos de geometr\u00eda de la columna."
            } else if (length(del_recorte)) {
              paste0(
                " De lo analizado salen ",
                paste0("`", del_recorte, "`", collapse = ", "),
                "; los dem\u00e1s hallazgos de geometr\u00eda se midieron completos."
              )
            }
          ),
          paste(
            "Subir el presupuesto con options(lupa.max_geometrias=) o",
            "options(lupa.max_vertices=) si la columna entera debe evaluarse."
          ),
          # El presupuesto que corto, como la dependencia: sus dos topes se
          # suben juntos y se nombran por el primero. No registra que quedo
          # afuera -son las geometrias que saltea la rejilla, y decir cuales
          # es decir valores-, pero si que hallazgos salen de las analizadas:
          # los demas se midieron en la columna entera.
          "lupa.max_geometrias", columnas = nombre,
          # Lo que encontro entre las que miro es real, salvo la falta de CRS.
          corte = .corte_cobertura(decide = list(
            .alcance_corte(setdiff(del_recorte, "crs_no_declarado"), nombre,
                           si = c("falta", "cambia")),
            .alcance_corte(intersect(del_recorte, "crs_no_declarado"), nombre,
                           si = c("sobra", "cambia"))
          ))
        )
      }
      if (isTRUE(geometria$n_validez_no_evaluados > 0L)) {
        agregar_cobertura(
          "geometria_invalida", nombre,
          paste0(
            "La validez topol\u00f3gica no se pudo evaluar en ",
            geometria$n_validez_no_evaluados,
            if (geometria$n_validez_no_evaluados == 1L) " geometr\u00eda; el conteo informado cubre " else
              " geometr\u00edas; el conteo informado cubre ",
            if (geometria$n_validez_evaluados == 1L) "la restante." else
              paste0("las ", geometria$n_validez_evaluados, " restantes.")
          ),
          "Revisar esas geometr\u00edas con st_is_valid() para saber por qu\u00e9 fallan."
        )
      }
      if (isTRUE(geometria$n_dominio_no_evaluados > 0L)) {
        agregar_cobertura(
          "coordenada_fuera_dominio", nombre,
          paste0(
            "El dominio no se pudo evaluar en ",
            geometria$n_dominio_no_evaluados,
            if (geometria$n_dominio_no_evaluados == 1L) " geometr\u00eda; el conteo informado cubre " else
              " geometr\u00edas; el conteo informado cubre ",
            if (geometria$n_dominio_evaluados == 1L) "la restante." else
              paste0("las ", geometria$n_dominio_evaluados, " restantes.")
          ),
          "Revisar el CRS declarado y las coordenadas de esas geometr\u00edas."
        )
      }
      if (isFALSE(geometria$sf_evaluado)) {
        sin_sf <- .sf_no_disponible()
        agregar_cobertura(
          "perfil_geometria", nombre,
          paste0("No se evalu\u00f3 la geometr\u00eda porque ", sin_sf$causa, "."),
          sin_sf$remedio,
          "sf"
        )
      } else {
        if (length(geometria$dimensiones_omitidas)) {
          dimensiones <- paste(geometria$dimensiones_omitidas, collapse = " y ")
          agregar_cobertura(
            "dimensiones_geometria_no_evaluadas", nombre,
            if ("M" %in% geometria$dimensiones_omitidas) {
              retiradas <- if ("Z" %in% geometria$dimensiones_omitidas) {
                "Z y M"
              } else {
                "M"
              }
              paste0(
                "El perfil geom\u00e9trico no evalu\u00f3 ", dimensiones,
                " como dimensiones de medida; para la validez topol\u00f3gica ",
                "retiro ", retiradas,
                " con st_zm() y evalu\u00f3 la geometr\u00eda XY."
              )
            } else {
              paste0(
                "El perfil geom\u00e9trico usa solamente X e Y; no evalu\u00f3 la dimensi\u00f3n ",
                dimensiones, "."
              )
            },
            paste0(
              "Evaluar ", dimensiones,
              " con reglas que declaren su unidad y dominio esperados."
            )
          )
        }
        if (is.na(fila$crs_declarado[[1L]])) {
          agregar(.nuevo_hallazgo(
            nombre, "crs_no_declarado", "error",
            "La columna geom\u00e9trica no declara un CRS; sin \u00e9l no se puede validar el dominio ni comparar posiciones.",
            "CRS ausente; n_fuera_de_dominio queda en NA.",
            "Declarar el CRS de origen sin transformar ni asumir EPSG:4326 por omisi\u00f3n."
          ))
        }
        if (isFALSE(geometria$validez_evaluada)) {
          agregar_cobertura(
            "validez_geometria", nombre,
            paste0("No se pudo evaluar st_is_valid(): ", geometria$motivo_validez),
            "Revisar que las geometr\u00edas tengan una representaci\u00f3n compatible con sf.",
            "sf"
          )
        } else if (isTRUE(fila$n_geometrias_invalidas > 0L)) {
          validez_geografica_planar <- identical(
            geometria$validez_criterio, "planar"
          ) && isTRUE(geometria$crs_geografico)
          agregar(.nuevo_hallazgo(
            nombre, "geometria_invalida",
            if (validez_geografica_planar) "sospechoso" else "error",
            if (validez_geografica_planar) {
              paste0(
                "La columna contiene geometr\u00edas no v\u00e1lidas bajo el criterio ",
                "planar aplicado; en un CRS geogr\u00e1fico esto requiere revisi\u00f3n."
              )
            } else {
              "La columna contiene geometr\u00edas topol\u00f3gicamente inv\u00e1lidas bajo el criterio planar."
            },
            if (validez_geografica_planar) {
              paste0(
                fila$n_geometrias_invalidas,
                " geometr\u00edas no v\u00e1lidas en el plano; este resultado no afirma ",
                "invalidez esf\u00e9rica."
              )
            } else {
              paste(
                fila$n_geometrias_invalidas,
                "geometr\u00edas inv\u00e1lidas seg\u00fan st_is_valid() con criterio planar."
              )
            },
            if (validez_geografica_planar) {
              paste0(
                "Revisar la geometr\u00eda con un criterio esf\u00e9rico adecuado antes ",
                "de repararla."
              )
            } else {
              "Revisar la causa de invalidez antes de reparar o usar las geometr\u00edas."
            }
          ))
        }
        if (isTRUE(fila$n_geometrias_vacias > 0L)) {
          agregar(.nuevo_hallazgo(
            nombre, "geometria_vacia", "sospechoso",
            "La columna contiene geometr\u00edas vac\u00edas.",
            paste(fila$n_geometrias_vacias, "geometr\u00edas vac\u00edas seg\u00fan st_is_empty()."),
            "Confirmar si la ausencia de coordenadas es v\u00e1lida o debe representarse como NA."
          ))
        }
        if (!is.na(fila$crs_declarado[[1L]]) &&
            isFALSE(geometria$dominio_evaluado)) {
          agregar_cobertura(
            "dominio_geometria", nombre,
            paste0("No se pudo evaluar el dominio del CRS declarado: ",
                   geometria$motivo_dominio),
            "Revisar que la definici\u00f3n del CRS permita transformar y validar sus coordenadas.",
            "sf"
          )
        } else if (isTRUE(fila$n_fuera_de_dominio > 0L)) {
          agregar(.nuevo_hallazgo(
            nombre, "coordenada_fuera_dominio", "error",
            paste0(
              "La columna contiene geometr\u00edas cuyos valores, interpretados en ",
              "las unidades del CRS declarado, quedan fuera de su \u00e1rea de uso. ",
              "Este control detecta unidades incompatibles, como grados donde ",
              "se esperan metros; no detecta una zona UTM equivocada cuando ",
              "los valores caen dentro del \u00e1rea de esa zona."
            ),
            paste0(
              fila$n_fuera_de_dominio,
              " geometr\u00edas fuera del dominio global o del \u00e1rea de uso de ",
              fila$crs_declarado, "."
            ),
            "Corregir el CRS declarado o las coordenadas desde la fuente; no reproyectar para ocultar el error."
          ))
        }
        if (isTRUE(geometria$tipos_geometria_mixtos)) {
          agregar(.nuevo_hallazgo(
            nombre, "tipos_geometria_mixtos", "sospechoso",
            "La misma columna mezcla tipos de geometr\u00eda.",
            paste(geometria$tipos_geometria, collapse = " y "),
            "Confirmar si la mezcla es parte del modelo o separar los tipos en columnas o capas expl\u00edcitas."
          ))
        }
      }
    }

    if (identical(fila$estado_resumen_cuantitativo, "tipo_compuesto_no_analizado")) {
      estructura <- resultado$estructura_no_analizada
      if (isTRUE(estructura$filas > 0L)) {
        sin_escritura <- identical(estructura$tipo, "sin_escritura")
        agregar(.nuevo_hallazgo(
          nombre, "tipo_compuesto_no_analizado", "sospechoso",
          if (sin_escritura) {
            paste0(
              "Los valores de la columna (clase `", estructura$clase,
              "`) no se pueden escribir como texto; ",
              "no se analizaron porque cualquier escritura que eligiera ",
              "el paquete inventar\u00eda el valor."
            )
          } else {
            paste0(
              "La columna contiene ",
              if (identical(estructura$tipo, "tabla")) {
                "una tabla anidada (una columna data.frame)"
              } else {
                "una matriz"
              },
              " por fila; no se aplan\u00f3 porque mezclar ",
              "sus componentes inventar\u00eda una sem\u00e1ntica de celda."
            )
          },
          paste0(
            estructura$filas, if (estructura$filas == 1L) " fila y " else " filas y ", estructura$componentes,
            if (estructura$componentes == 1L) " componente por fila; m\u00e9tricas por valor en NA." else
              " componentes por fila; m\u00e9tricas por valor en NA."
          ),
          if (sin_escritura) {
            "Convertir la columna a tipos de base -una columna por campo- antes de perfilarla."
          } else {
            "Separar los componentes en columnas con significado expl\u00edcito antes de perfilarlos."
          }
        ))
      } else {
        agregar_cobertura(
          "tipo_compuesto_no_analizado", nombre,
          "La columna matricial no tiene filas sobre las que evaluar sus componentes.",
          "Perfilar una entrega con filas para evaluar la estructura compuesta."
        )
      }
    }
}

.hallazgos_faltantes_identificadores <- function(
    resultado, fila, nombre, n_validos, datos, i,
    clave_declarada, umbral_alta_cardinalidad,
    agregar, agregar_cobertura) {
    # Cruce con los faltantes disfrazados. `n_distintos` y `n_validos` cuentan
    # los valores tal como estan guardados, y no descuentan los que dicen
    # ausencia sin ser `NA`. Una columna entera de `"N/A"` daba `n_distintos`
    # igual a 1 y el hallazgo afirmaba, con estas palabras, que la columna
    # "contiene un unico valor **no ausente**". Es falso: no contiene ninguno.
    # La medida ya estaba calculada en la misma fila.
    todo_disfrazado <- isTRUE(
      is.finite(fila$n_faltantes_disfrazados) &&
        fila$n_faltantes_disfrazados > 0L &&
        fila$n_faltantes_disfrazados >= n_validos
    )
    if (todo_disfrazado) {
      agregar(.nuevo_hallazgo(
        nombre, "constante", "sospechoso",
        paste(
          "La columna no tiene ning\u00fan valor: los", fila$n_faltantes_disfrazados,
          "que hay dicen ausencia sin estar codificados como NA, as\u00ed que es una",
          "columna vac\u00eda escrita de otra forma, no una columna constante."
        ),
        # La evidencia cuenta lo MISMO que la descripcion y la traza: todas las
        # formas de ausencia. Con dos formas -`""` y `" "`- decia "Valor unico:
        # ; frecuencia: 3" al lado de "los 4 que hay", y el paquete se acusaba a
        # si mismo sobre datos sin tocar.
        paste0(
          fila$n_faltantes_disfrazados, " de ", n_validos,
          if (n_validos == 1L) " valor dice " else " valores dicen ",
          "ausencia; el m\u00e1s frecuente: \"", fila$moda, "\" (",
          fila$frecuencia_moda, ")"
        ),
        paste(
          "Convertir esos valores a NA antes de decidir si la columna aporta",
          "algo; `faltantes_disfrazados` los enumera."
        )
      ))
    } else if (!is.na(fila$n_distintos) && fila$n_distintos == 1L &&
        isTRUE(n_validos > 1L)) {
      # La condicion real es que la moda no se haya podido representar, no la
      # etiqueta del tipo: una columna `sfc` declara "sfc_POINT" y quedaba fuera.
      valor_sin_representar <- !isTRUE(is.finite(fila$frecuencia_moda[[1L]]))
      agregar(.nuevo_hallazgo(
        nombre, "constante", "sospechoso",
        "La columna contiene un \u00fanico valor no ausente.",
        if (valor_sin_representar) {
          paste0(
            "El valor no se pudo representar como texto; frecuencia: ",
            n_validos
          )
        } else {
          paste0("Valor: ", .citar_texto_sin_leer(fila$moda), "; frecuencia: ",
                 fila$frecuencia_moda)
        },
        "Confirmar si la columna aporta informaci\u00f3n o si corresponde retirarla."
      ))
      if (valor_sin_representar) {
        agregar_cobertura(
          "constante", nombre,
          "Se midi\u00f3 un \u00fanico valor distinto y la frecuencia se deduce de las filas v\u00e1lidas, pero el valor no se pudo representar como texto porque la columna no es at\u00f3mica.",
          "Separar los componentes de la columna o declarar una representaci\u00f3n textual antes de informar el valor."
        )
      }
    }

    concentracion <- resultado$valor_concentrado
    if (is.list(concentracion) && isTRUE(concentracion$dispara)) {
      agregar(.nuevo_hallazgo(
        nombre, "valor_concentrado", "sospechoso",
        paste(
          "Un valor modal concentra una fracci\u00f3n inusualmente alta de la",
          "columna. Es una sospecha para revisar, no una acusaci\u00f3n de que el",
          "valor sea incorrecto."
        ),
        paste0(
          "Valor modal: ", .texto_valor(concentracion$valor),
          "; frecuencia de la moda: ",
          .formatear_numero_publicado(concentracion$frecuencia_moda),
          "; frecuencia del segundo valor: ",
          .formatear_numero_publicado(concentracion$frecuencia_segundo),
          "; cociente moda/segundo: ",
          .formatear_decimal_publicado(concentracion$cociente),
          "; fracci\u00f3n de la moda sobre v\u00e1lidos: ",
          .formatear_decimal_publicado(concentracion$fraccion)
        ),
        paste(
          "Revisar el valor modal y el proceso que origina la columna;",
          "confirmar si la concentraci\u00f3n es esperable o si hay un relleno o",
          "una codificaci\u00f3n repetida."
        )
      ))
    }

    # Casi constante: ver `.casi_constante()`. Se calla cuando `valor_concentrado`
    # ya dijo lo mismo de la columna y cuando lo que domina son ausencias
    # escritas de otra forma, que `faltantes_disfrazados` nombra.
    casi_constante <- if (is.data.frame(datos) && i <= ncol(datos) &&
        !(is.list(concentracion) && isTRUE(concentracion$dispara)) &&
        !isTRUE(suppressWarnings(
          as.numeric(fila$n_faltantes_disfrazados) > 0.5 * n_validos
        ))) {
      .casi_constante(
        .columna_en_el_universo(datos[[i]], resultado$aplicable), fila
      )
    }
    if (!is.null(casi_constante)) {
      hallazgo_casi_constante <- .nuevo_hallazgo(
        nombre, "casi_constante", "ok",
        paste(
          "La columna casi no var\u00eda: un valor ocupa casi todos los valores",
          "presentes. Es una propiedad observada, no un defecto."
        ),
        paste0(
          .formatear_numero_publicado(length(casi_constante$indices)),
          " de ", .formatear_numero_publicado(casi_constante$n_validos),
          " filas difieren del valor com\u00fan (", .texto_valor(casi_constante$valor),
          ", ", .formatear_numero_publicado(casi_constante$frecuencia_moda),
          "; ",
          .formatear_decimal_publicado(
            casi_constante$frecuencia_moda / casi_constante$n_validos
          ),
          "); valores distintos: ",
          .formatear_numero_publicado(casi_constante$n_distintos),
          "; raz\u00f3n de frecuencias (primero sobre segundo): ",
          .formatear_decimal_publicado(casi_constante$razon_frecuencias, 1L),
          "; porcentaje de valores \u00fanicos: ",
          .formatear_decimal_publicado(casi_constante$porcentaje_unicos, 2L),
          ". criterio_casi_constante: proporci\u00f3n de la moda>=",
          .formatear_decimal_publicado(.UMBRAL_CASI_CONSTANTE),
          " con al menos ", .MIN_VALIDOS_CASI_CONSTANTE, " valores presentes ",
          "(varianza casi nula, como `caret::nearZeroVar()`, con un umbral m\u00e1s ",
          "exigente)."
        ),
        paste(
          "Seg\u00fan el uso: una columna que casi no var\u00eda aporta poco a un",
          "an\u00e1lisis de varianza, pero puede ser un per\u00edodo, un pa\u00eds o un estado",
          "\u00fanicos, o la marca de un evento raro. Si los pocos valores distintos",
          "pudieran ser errores de carga, revisarlos."
        ),
        casi_constante$n_validos, length(casi_constante$indices), "fila"
      )
      hallazgo_casi_constante$trazabilidad <- I(list(
        .trazabilidad_indices(casi_constante$indices, "completo", limite = Inf)
      ))
      agregar(hallazgo_casi_constante)
    }

    casi_clave <- resultado$casi_clave
    if (!is.null(casi_clave) && isTRUE(casi_clave$es_casi_clave)) {
      agregar(.nuevo_hallazgo(
        nombre, "casi_clave", "sospechoso",
        paste0(
          "La columna es casi una clave, pero concentra sus colisiones en ",
          "muy pocos valores."
        ),
        paste0(
          casi_clave$n_distintos,
          if (casi_clave$n_distintos == 1L) " valor distinto de " else " valores distintos de ",
          casi_clave$n_filas,
          if (casi_clave$n_filas == 1L) " fila" else " filas",
          " (", .formatear_decimal_publicado(casi_clave$tasa_distintos), "); ",
          casi_clave$n_valores_colisionados,
          if (casi_clave$n_valores_colisionados == 1L) " valor colisionado; " else " valores colisionados; ",
          casi_clave$n_filas_en_colision,
          if (casi_clave$n_filas_en_colision == 1L) " fila en colisi\u00f3n; " else " filas en colisi\u00f3n; ",
          casi_clave$n_duplicados_excedentes,
          if (casi_clave$n_duplicados_excedentes == 1L) " duplicado excedente; " else " duplicados excedentes; ",
          "concentracion_colisiones=",
          .formatear_decimal_publicado(casi_clave$concentracion_colisiones),
          ". ",
          "Colisiones: ", .evidencia_colisiones_casi_clave(casi_clave), ". ",
          "criterio_casi_clave: n_filas>=",
          casi_clave$min_filas,
          ", tasa_distintos>=",
          .formatear_decimal_publicado(casi_clave$umbral_unicidad),
          " y concentracion_colisiones>=",
          .formatear_decimal_publicado(casi_clave$umbral_concentracion), ". ",
          "criterio_rol_casi_clave: rol=",
          casi_clave$rol,
          "; roles_temporales_excluidos=fecha,fecha-hora. ",
          "criterio_tipo_casi_clave: tipo=",
          casi_clave$tipo_almacenamiento,
          "; valores_fraccionarios_finitos=",
          casi_clave$n_valores_fraccionarios_finitos,
          "; doble_admitido_solo_sin_fraccionarios_finitos=TRUE."
        ),
        paste0(
          "Revisar los valores y filas en colisi\u00f3n; corregirlos o confirmar ",
          "que la columna no es una clave antes de usarla como identificador."
        )
      ))
    }

    # Dos lugares del paquete contestaban la misma pregunta -si la columna es una
    # numeracion- con reglas distintas, y no coincidian. Aca se exigia
    # `secuencia_entera_densa`, que pide densidad 0,8 y veinte distintos; la
    # guarda que decide callar Benford y los limites de Tukey usa 0,5, cinco
    # distintos y la ausencia de salto de escala.
    #
    # El resultado medido: un `MotId` de 1 a 4557 sobre 3.159 filas tiene
    # densidad 0,694. Las guardas lo trataban como numeracion y callaban dos
    # diagnosticos, y este hallazgo no disparaba, asi que **el perfil se
    # quedaba callado sobre dos pruebas sin decir nunca que habia detectado una
    # numeracion**. Eso se cerro: la densidad 0,694 de aquel caso hoy se
    # reconoce por las dos vias.
    #
    # Lo que NO es cierto -y el comentario lo afirmaba- es que las dos preguntas
    # se contesten con el mismo criterio. No se contestan, y no pueden: esta mira
    # la FILA RESUMIDA -y rechaza la moda acantilada, que es la firma de un
    # centinela- y la guarda de Benford mira la COLUMNA CRUDA. Medido sobre
    # `c(1:2000, rep(500, 500))`: la guarda contesta que si y este criterio que
    # no, asi que el perfil publica `valor_concentrado` y ningun
    # `posible_identificador` mientras la cobertura de Benford excluye la columna.
    # Que difieran es defendible -son dos preguntas con dos propositos-; lo que
    # no era defendible era el motivo publicado, que nombraba una disyuncion de
    # tres condiciones sin decir cual, con dos de ellas falsas en esa salida. Eso
    # se arreglo en `benford.R`: ahora el motivo nombra el hecho.
    #
    # Dentro de la fila resumida la respuesta si es una: la de la guarda de
    # Tukey, que tambien decide `tipo_declarado_distinto` y `patron_raro`. La
    # condicion de aca aceptaba ademas una secuencia densa y unica que esa
    # guarda rechazaba. Ver `.decision_identificador_numerico()`.
    decision_identificador <- .decision_identificador_numerico(fila)
    # Un identificador que tiene `NA`. Sin una clave declarada nadie lo pregunto:
    # `clave_con_ausentes` solo existe para la clave que el usuario declara.
    # Se dice solo cuando la columna es un posible identificador, todos sus
    # valores presentes son distintos y los ausentes son pocos; un identificador
    # opcional con muchos ausentes -un documento que no todos tienen- es dato
    # legitimo y no se acusa. Una clave declarada ya recibe `clave_con_ausentes`.
    #
    # El identificador de texto es el que `tipos.R` infiere como
    # `identificador`. El numerico entra por otra puerta: nombre de clave y
    # valores enteros distintos. El nombre decide si la columna es una clave o
    # una numeracion o un conteo. Ver `.es_identificador_numerico()`.
    tipo_identificador <- as.character(fila$tipo_inferido)
    es_numerico <- length(tipo_identificador) == 1L &&
      tipo_identificador %in% c("entero", "doble", "integer64")
    if ((isTRUE(decision_identificador$posible) || es_numerico) &&
        is.data.frame(datos) &&
        i <= ncol(datos) && !(nombre %in% clave_declarada)) {
      sin_valor <- .identificador_con_ausentes(
        datos[[i]], fila, resultado$aplicable, nombre
      )
      if (!is.null(sin_valor)) {
        hallazgo_ausentes <- .nuevo_hallazgo(
          nombre, "identificador_con_ausentes", "ok",
          paste(
            "La columna parece un identificador -todos sus valores presentes",
            "son distintos- y tiene ausentes. Sin `clave=` no se sabe si es",
            "obligatorio."
          ),
          paste0(
            sin_valor$n_ausentes,
            if (sin_valor$n_ausentes == 1L) " ausente de " else " ausentes de ",
            sin_valor$n_filas, " filas (",
            .formatear_decimal_publicado(sin_valor$n_ausentes / sin_valor$n_filas),
            "); los ", sin_valor$n_validos,
            " valores presentes son distintos. criterio_identificador_con_ausentes:",
            " al menos ", .MIN_VALIDOS_IDENTIFICADOR_CON_AUSENTES,
            " valores presentes, todos distintos, y no m\u00e1s de ",
            .formatear_decimal_publicado(.MAX_PROPORCION_AUSENTES_IDENTIFICADOR),
            " de ausentes.",
            if (es_numerico) paste0(
              " En una columna num\u00e9rica, adem\u00e1s, el nombre se lee",
              " como clave: una numeraci\u00f3n 1..n con ausentes tambi\u00e9n",
              " se informa."
            ) else ""
          ),
          paste(
            "Si es la clave de la tabla, declararla con `clave=`: ah\u00ed",
            "`clave_con_ausentes` la mide y nombra las filas sin valor. Si es un",
            "identificador opcional, es esperable."
          ),
          sin_valor$n_filas, sin_valor$n_ausentes, "fila"
        )
        hallazgo_ausentes$trazabilidad <- I(list(
          .trazabilidad_indices(sin_valor$indices, "completo", limite = Inf)
        ))
        agregar(hallazgo_ausentes)
      }
    }
    if (isTRUE(decision_identificador$posible)) {
      # Una numeracion puede ser casi unica -un identificador de fila- o
      # repetirse mucho -un codigo de catalogo-, y son dos cosas distintas que
      # merecen dos textos distintos. Exigir unicidad alta para las dos dejaba
      # al codigo sin diagnostico: sobre `EstCod`, de 1 a 284 con tasa 0,097,
      # las guardas callaban los limites de Tukey y Benford por tratarse de una
      # numeracion **y el perfil no decia en ninguna parte que lo fuera**. Es el
      # mismo hueco que tenia `MotId` por el lado de la densidad, visto desde el
      # otro extremo.
      #
      # La coherencia se mantiene por el otro lado. Una numeracion
      # que se repite no se distingue de una magnitud que lleno su rango -una
      # edad de 18 a 90 con 20.000 filas recibia este texto de "codigo de
      # catalogo"-, asi que ni las guardas ni este hallazgo la tratan ya como
      # numeracion (`.numeracion_sin_repetir_conteos()`). El texto de codigo
      # queda para la numeracion casi unica con un solo valor concentrado.
      es_unico <- isTRUE(is.finite(fila$tasa_distintos) &&
                           fila$tasa_distintos >=
                             .MIN_TASA_DISTINTOS_IDENTIFICADOR)
      agregar(.nuevo_hallazgo(
        nombre, "posible_identificador", "ok",
        if (es_unico) {
          "La forma y la alta unicidad son compatibles con un identificador."
        } else {
          paste(
            "Los valores ocupan un tramo compacto de los enteros y se repiten:",
            "la forma es la de un c\u00f3digo de cat\u00e1logo, no la de una magnitud."
          )
        },
        paste0(
          fila$n_distintos,
          if (fila$n_distintos == 1L) " valor distinto de " else " valores distintos de ",
          n_validos,
          if (n_validos == 1L) " valor" else " valores",
          " (", .formatear_decimal_publicado(fila$tasa_distintos), ")",
          if (isTRUE(fila$secuencia_entera_densa)) paste0(
            "; secuencia_entera_densa=TRUE; densidad=",
            .formatear_decimal_publicado(fila$densidad_secuencia_entera),
            "; umbral=",
            .formatear_decimal_publicado(fila$umbral_densidad_secuencia_entera)
          ) else if (is.finite(fila$densidad_secuencia_entera)) paste0(
            "; densidad del tramo de enteros=",
            .formatear_decimal_publicado(fila$densidad_secuencia_entera)
          ) else ""
        ),
        if (es_unico) {
          "Validar con el diccionario de datos si corresponde declarar una clave."
        } else {
          paste(
            "Validar con el diccionario de datos si es un c\u00f3digo; si lo es,",
            "declarar su cat\u00e1logo permite medir los valores fuera de dominio."
          )
        }
      ))
    } else if (
      fila$tipo_declarado %in% c("texto", "factor", "factor-ordenado") &&
        is.finite(fila$tasa_distintos) &&
        fila$tasa_distintos > umbral_alta_cardinalidad &&
        fila$tasa_distintos < 1 &&
        fila$n_distintos >= .min_distintos_alta_cardinalidad
    ) {
      # Hubo aca una guarda que callaba este hallazgo cuando los valores
      # promediaban 40 caracteres o mas, por suponerlos texto libre. Se saco:
      # **el largo no distingue una categoria de la prosa**, y fallaba en los
      # dos sentidos. Medido: un catalogo de sesenta categorias de producto con
      # etiquetas de 49 caracteres dejaba de medirse -y su cardinalidad alta es
      # justo la senal de normalizacion rota que hay que ver-, mientras que
      # comentarios libres de diez caracteres se seguian marcando.
      #
      # Y no hacia falta: el hallazgo **no afirma que sea un defecto**. Dice que
      # la cardinalidad es alta y ofrece las tres lecturas -texto libre,
      # identificador o categoria mal normalizada- para que decida quien conoce
      # la columna. Callarlo era responder por el usuario una pregunta que el
      # texto ya le estaba haciendo bien.
      agregar(.nuevo_hallazgo(
        nombre, "alta_cardinalidad", "sospechoso",
        "La columna categ\u00f3rica tiene alta cardinalidad.",
        paste0(
          "Tasa de valores distintos: ",
          .formatear_decimal_publicado(fila$tasa_distintos)
        ),
        "Revisar si es texto libre, un identificador o una categor\u00eda mal normalizada."
      ))
    }

    # Lo que no se pudo decidir se declara, en vez de contarse como error: si
    # hay valores presentes en filas donde el predicado quedo indeterminado, el
    # diagnostico no pudo evaluarse sobre ellas y eso es una cobertura, no un
    # hallazgo.
    if (!is.null(fila$n_presentes_en_aplicabilidad_indeterminada) &&
        isTRUE(fila$n_presentes_en_aplicabilidad_indeterminada > 0L)) {
      agregar_cobertura(
        "valor_fuera_de_aplicabilidad", nombre,
        paste0(
          "En ", fila$n_presentes_en_aplicabilidad_indeterminada,
          if (fila$n_presentes_en_aplicabilidad_indeterminada == 1L) " fila con valor presente el predicado de aplicabilidad no se pudo " else
            " filas con valor presente el predicado de aplicabilidad no se pudo ",
          "determinar, as\u00ed que no se sabe si esos valores corresponden al ",
          "universo o no."
        ),
        paste0(
          "Completar las columnas de las que depende la regla, o declarar una ",
          "regla que no dependa de valores ausentes."
        )
      )
    }

    # El espejo del faltante falso: un valor presente donde la regla declarada
    # dice que la columna no corresponde. Sin aplicabilidad declarada este
    # conteo es cero y el hallazgo no existe.
    if (!is.null(fila$n_presentes_fuera_de_aplicabilidad) &&
        isTRUE(fila$n_presentes_fuera_de_aplicabilidad > 0L)) {
      agregar(.nuevo_hallazgo(
        nombre, "valor_fuera_de_aplicabilidad", "sospechoso",
        "La columna tiene valores en filas donde la regla declarada dice que no corresponde.",
        paste0(
          fila$n_presentes_fuera_de_aplicabilidad,
          if (fila$n_presentes_fuera_de_aplicabilidad == 1L) " valor presente fuera del universo aplicable de " else
            " valores presentes fuera del universo aplicable de ",
          fila$n_no_aplica, if (fila$n_no_aplica == 1L) " fila." else " filas."
        ),
        "Revisar la regla de aplicabilidad o el proceso que carga la columna."
      ))
    }
    decision_identificador
}

.hallazgos_faltantes_fechas_tipo <- function(
    resultado, fila, nombre, codigo_declarado,
    decision_identificador, datos, i,
    umbral_faltantes_sospechoso, umbral_faltantes_error,
    agregar, agregar_cobertura) {
    # Los faltantes son cuentas de ausencia: se leen de la fila publicada, la de
    # la columna guardada, donde una celda declarada es un faltante disfrazado y
    # no un ausente real (ver `.perfilar_columna_con_ausencia()`). El resto de
    # esta funcion lee la fila de la verdad.
    fila_verdad <- fila
    fila <- resultado$fila_publicada %||% fila
    if (is.finite(fila$prop_faltantes_totales) &&
        fila$prop_faltantes_totales > umbral_faltantes_sospechoso) {
      severidad <- if (fila$prop_faltantes_totales > umbral_faltantes_error) {
        "error"
      } else {
        "sospechoso"
      }
      # La rebaja existe por una buena razon: `9999` puede ser una edad, un
      # codigo postal o un ano, y no se declara un `error` sobre una corazonada
      # del paquete. Pero no distinguia la corazonada de la DECLARACION: cuando
      # el usuario reemplaza `sentinelas_numericos` esta afirmando que esos
      # valores son ausencia -la documentacion llama a ese vector "la politica
      # completa"-, y su palabra vale lo mismo que un `NA`.
      #
      # Medido antes de esto, sobre mil filas con umbral de error en 0,4:
      # 600 `NA` reales daban `error`; los mismos 600 declarados como centinela
      # daban `sospechoso`; y 300 `NA` mas 300 centinelas daban `error`. La
      # misma columna cambiaba de veredicto segun como se escribiera la ausencia.
      if (severidad == "error" && fila$n_faltantes == 0L &&
          resultado$faltantes_disfrazados$n_textuales == 0L &&
          (resultado$faltantes_disfrazados$n_numericos_declarados %||% 0L) == 0L) {
        severidad <- "sospechoso"
      }
      agregar(.nuevo_hallazgo(
        nombre, "faltantes", severidad,
        "La proporci\u00f3n total de faltantes supera el umbral configurado.",
          paste0(
            fila$n_faltantes,
            if (fila$n_faltantes == 1L) " ausente real y " else " ausentes reales y ",
            fila$n_faltantes_disfrazados,
            if (fila$n_faltantes_disfrazados == 1L) " disfrazado (" else " disfrazados (",
            .formatear_decimal_publicado(fila$prop_faltantes_totales),
            " del total)"
          ),
        "Revisar la obligatoriedad del campo y el proceso que origina los faltantes."
      ))
    }

    if (isTRUE(fila$n_faltantes_disfrazados > 0L)) {
      # "Solo numericos" quiere decir "solo lo que el paquete supuso": un
      # centinela que el usuario declaro ya no es una suposicion que haya que
      # confirmar, y por eso no rebaja la severidad ni pide confirmarlo.
      solo_numericos <- resultado$faltantes_disfrazados$n_textuales == 0L &&
        (resultado$faltantes_disfrazados$n_numericos_declarados %||% 0L) == 0L
      agregar(.nuevo_hallazgo(
        nombre, "faltantes_disfrazados",
        if (solo_numericos) "sospechoso" else "error",
        "Hay valores que representan ausencia sin estar codificados como NA.",
        resultado$faltantes_disfrazados$evidencia,
        if (solo_numericos) {
          paste(
            "Confirmar que los sentinelas num\u00e9ricos representan ausencia antes",
            "de normalizarlos: se se\u00f1alan porque no est\u00e1n entre valores",
            "vecinos que se repitan como ellos. Si lo son, declararlos con",
            "`sentinelas_numericos`."
          )
        } else {
          "Normalizar estas representaciones a NA conservando su significado si fuera necesario."
        }
      ))
    }
    fila <- fila_verdad

    candidatos_fecha <- .formatos_fecha_ambiguos(resultado$formatos)
    if (nrow(candidatos_fecha) &&
        fila$tipo_inferido %in% c("fecha", "fecha-hora")) {
      # Con guion y dos cifras la ambiguedad tambien puede ser del ano con el
      # dia -`25-12-31`-, y la descripcion lo dice en vez de nombrar solo el
      # par dia/mes.
      con_anio_primero <- any(startsWith(candidatos_fecha$formato, "%y"))
      agregar(.nuevo_hallazgo(
        nombre, "formato_fecha_ambiguo", "sospechoso",
        if (con_anio_primero) {
          paste0(
            "La columna es compatible con fecha, pero no permite distinguir ",
            "el orden de d\u00eda, mes y a\u00f1o; el rango temporal no se calcula."
          )
        } else {
          paste0(
            "La columna es compatible con fecha, pero no permite distinguir ",
            "d\u00eda/mes de mes/d\u00eda; el rango temporal no se calcula."
          )
        },
        paste(candidatos_fecha$formato, collapse = " o "),
        "Desambiguar el formato con el origen de los datos antes de convertir la columna."
      ))
    }

    formatos_anio_corto <- .formatos_fecha_anio_corto(resultado$formatos)
    if (nrow(formatos_anio_corto) &&
        fila$tipo_inferido %in% c("fecha", "fecha-hora")) {
      agregar(.nuevo_hallazgo(
        nombre, "anio_de_dos_digitos", "sospechoso",
        paste0(
          "La fecha expresa el a\u00f1o con dos d\u00edgitos y no permite decidir ",
          "el siglo sin conocimiento del dominio; el rango temporal no se calcula."
        ),
        paste(unique(formatos_anio_corto$formato), collapse = " o "),
        "Confirmar el siglo con el origen antes de convertir a una fecha completa."
      ))
    }

    if (isTRUE(attr(resultado$formatos, "formatos_mixtos")) &&
        fila$tipo_inferido %in% c("fecha", "fecha-hora")) {
      evidencia <- paste0(
        paste0(resultado$formatos$formato, " (", resultado$formatos$n, ")",
               collapse = "; "),
        .nota_conteo_muestral(resultado$formatos)
      )
      agregar(.nuevo_hallazgo(
        nombre, "formatos_fecha_mixtos", "error",
        "Conviven dos o m\u00e1s formatos de fecha o fecha-hora.",
        evidencia,
        "Estandarizar la columna a un \u00fanico formato antes de convertirla a fecha."
      ))
    }

    # El tipo y los formatos pueden haberse descubierto sobre una muestra,
    # mientras que el resumen cuantitativo recorre la columna entera. Si la
    # conversion deja valores presentes afuera, el resumen es parcial y esa
    # perdida de cobertura debe quedar visible junto a los otros diagnosticos.
    #
    # Se lee de un solo campo. Antes las fechas se contaban por
    # `n_fechas_excluidas_granularidad`, que ahora cuenta SOLO la granularidad
    # -y queda en `NA` cuando hay muestra, porque ahi la causa no es atribuible
    # sobre la columna entera-. El total de lo que no entro al resumen, sea cual
    # sea la causa, vive en `n_valores_excluidos_resumen` para numeros y para
    # fechas por igual, asi que la bifurcacion por tipo sobra y ademas dejaba la
    # cobertura muda justo en el caso muestreado.
    # Lo que el resumen dejo afuera es una cuenta de ausencia: la de la fila
    # publicada, con las celdas declaradas (ver `.perfilar_columna_con_ausencia()`).
    fila_cuentas <- resultado$fila_publicada %||% fila
    n_excluidas_resumen <- if ("n_valores_excluidos_resumen" %in% names(fila_cuentas)) {
      suppressWarnings(as.numeric(fila_cuentas$n_valores_excluidos_resumen[[1L]]))
    } else {
      0
    }
    # La fila se decidia por una LISTA de estados, y la promesa esta escrita
    # sobre el NUMERO: "siempre que ese total sea mayor que cero, el perfil
    # agrega una fila `resumen_cuantitativo`". Medido: tres fechas ambiguas
    # publicaban `n_valores_excluidos_resumen = 3` con estado `sin_valores` y la
    # cobertura vacia, y una columna de periodos mensuales hacia lo mismo. Los
    # dos estados que la lista nombraba son los del resumen PARCIAL; el del
    # resumen que no se pudo calcular quedaba afuera, que es justo donde el
    # silencio se lee como conformidad.
    # `omitidos_codigo` tambien: la columna declarada como codigo calcula su
    # `minimo` y su `maximo` sobre lo que pudo leer.
    estado_parcial <- fila_cuentas$estado_resumen_cuantitativo[[1L]] %in% c(
      "calculados_sobre_dias", "calculados_sobre_valores", "omitidos_codigo"
    )
    if (is.finite(n_excluidas_resumen) && n_excluidas_resumen > 0) {
      analizados <- attr(resultado$formatos, "analizados", exact = TRUE)
      total <- attr(resultado$formatos, "total", exact = TRUE)
      if (is.null(analizados) || !length(analizados) ||
          !is.finite(as.numeric(analizados[[1L]]))) {
        analizados <- fila$n_filas_analizadas_tipo[[1L]]
      }
      if (is.null(total) || !length(total) ||
          !is.finite(as.numeric(total[[1L]]))) {
        total <- fila$n[[1L]]
      }
      # `fila` NO trae una columna `n_validos`: el conteo valido se deriva como
      # `n_aplicables - n_faltantes`. Pedirlo por un nombre que no existe devolvia
      # `numeric(0)`, y al concatenarlo el mensaje salia SIN la cifra -"se calculo
      # sobre  valores"-, con el hueco donde iba el numero. Justo esta fila de
      # cobertura existe para declarar CUANTO se midio, asi que perder ese numero
      # es perder lo unico que la fila aporta. No rompia nada ni avisaba: por eso
      # sobrevivio.
      # La cifra se LEE de donde se calculo el resumen, no se deriva restando.
      #
      # Se derivaba como `aplicables - faltantes - excluidos` y se rompio dos
      # veces por eso. Primero el `NaN` estaba en dos de los tres sumandos y se
      # restaba dos veces: veintiocho unos con un `NaN` y un `Inf` publicaban "se
      # calculo sobre 27" cuando los finitos son 28. Despues, el arreglo de eso
      # -descontar `n_nan` una vez- supuso que todo `NaN` esta en `n_faltantes`, y
      # eso es falso para un `"NaN"` de TEXTO: `is.na("NaN")` es FALSE, asi que la
      # columna lo cuenta como presente y la cifra salia sobrestimada. Medido:
      # `c("10","20","NaN","30","40")` publicaba "sobre 5" con `media = 25`, que
      # es el promedio de cuatro.
      #
      # Una cifra derivada de otras tres hereda todas sus definiciones de
      # presencia, y este numero es lo unico que esta fila aporta. Ahora
      # `.resumen_cuantitativo()` publica `n_resumidos` -el largo del vector que
      # resumio- y aca se lee. Las fechas siguen con su propio conteo, que ya se
      # contaba en el origen por el mismo motivo.
      resumidas <- if (fila$tipo_inferido %in% c("fecha", "fecha-hora")) {
        fila$n_fechas_resumidas[[1L]]
      } else {
        contado <- resultado$cuantitativo$n_resumidos
        if (is.null(contado) || !length(contado)) NA_real_ else {
          valor <- suppressWarnings(as.numeric(contado[[1L]]))
          if (length(valor) != 1L || !is.finite(valor)) NA_real_ else valor
        }
      }
      # Y si aun asi no hay cifra, se DICE, en vez de dejar el hueco: informar
      # "no se pudo establecer" es la conducta que el paquete promete; un espacio
      # en blanco no declara nada.
      resumidas_texto <- if (length(resumidas) != 1L || is.na(resumidas)) {
        "un n\u00famero que no se pudo establecer"
      } else {
        .formatear_numero_publicado(resumidas)
      }
      # Cuando no se calculo nada, decir "se calculo sobre 0 valores" describe
      # mal lo que paso: no hubo resumen, y eso es lo que hay que declarar.
      encabezado <- if (!isTRUE(estado_parcial) ||
                        (length(resumidas) == 1L && !is.na(resumidas) &&
                         resumidas == 0)) {
        "El resumen cuantitativo no se pudo calcular y dej\u00f3 afuera "
      } else {
        paste0(
          "El resumen cuantitativo se calcul\u00f3 sobre ", resumidas_texto,
          " valores y dej\u00f3 afuera "
        )
      }
      agregar_cobertura(
        "resumen_cuantitativo", nombre,
        paste0(
          encabezado,
          .formatear_numero_publicado(n_excluidas_resumen),
          # "que no pudo convertir" era cierto cuando lo unico que quedaba
          # afuera era texto ilegible. Desde que los presentes no finitos se
          # cuentan como excluidos -un `Inf` convierte perfecto y no se puede
          # usar-, la frase describia mal la mitad de los casos. Se dice lo que
          # el resumen hizo, y el desglose cuando hay no finitos.
          #
          # Y la palabra "presentes" solo va cuando la fila declara alguno: sin
          # ninguno, lo que quedo afuera son celdas que la columna cuenta como
          # ausentes -`NaN`-, y llamarlas presentes es la contradiccion que
          # cerro esta linea. El conteo NO cambia: los dos README prometen que
          # `n_valores_excluidos_resumen` cuenta los no finitos, y eso sigue.
          if (n_excluidas_resumen == 1) {
            " celda que no pudo usar"
          } else {
            " celdas que no pudo usar"
          },
          .detalle_no_finitos_resumen(fila),
          "; el tipo o formato se",
          " descubri\u00f3 sobre una muestra de ",
          .formatear_numero_publicado(analizados), " de ",
          .formatear_numero_publicado(total),
          " filas."
        ),
        "Revisar los valores fuera de la muestra y confirmar el tipo o formato antes de usar el rango completo."
      )
    }

    # Un desvio `NA` con dos o mas valores finitos resumidos no es un desvio que
    # falta: es uno que no cabe en un doble -dos valores de +-1,7e308 tienen un
    # desvio de 2,4e308-, y publicar `Inf` seria publicar un infinito donde hay
    # un numero finito. Se declara en vez de dejar un `NA` que se lee igual que
    # "no se calculo"; el resumen que calcula el motor dice lo mismo.
    n_resumidos_desvio <- suppressWarnings(as.numeric(
      resultado$cuantitativo$n_resumidos[1L]
    ))
    if (as.character(fila$tipo_inferido[[1L]]) %in% c("entero", "doble") &&
        as.character(fila$estado_resumen_cuantitativo[[1L]]) %in%
          c("calculados", "calculados_sobre_valores") &&
        isTRUE(is.na(fila$desvio[[1L]])) && isTRUE(is.finite(fila$minimo[[1L]])) &&
        length(n_resumidos_desvio) == 1L && isTRUE(n_resumidos_desvio >= 2)) {
      agregar_cobertura(
        "resumen_cuantitativo", nombre,
        paste0(
          "No se public\u00f3 el desv\u00edo est\u00e1ndar: el desv\u00edo verdadero de los ",
          .formatear_numero_publicado(n_resumidos_desvio),
          " valores finitos no cabe en un n\u00famero de doble precisi\u00f3n ",
          "(m\u00e1s de 1,8e308), y se deja `NA` en vez de `Inf`."
        ),
        "Reescalar la columna o calcular el desv\u00edo en otra unidad antes de usarlo."
      )
    }

    # Un texto con el desplazamiento escrito -`2020-01-31T23:30:00-03:00`- se
    # publica como instante UTC -`2020-02-01 02:30:00 UTC`-, y su fecha civil
    # puede no ser la escrita: es la pregunta de `zona_horaria_fecha_hora`. El
    # conteo es un campo de las columnas `POSIXt` y queda en `NA`, pero callado:
    # ni hallazgo ni fila de cobertura, mientras la misma columna como
    # `POSIXct` sin zona declarada si declaraba que no se evaluo. Se declara
    # igual que ese caso.
    formatos_columna <- resultado$formatos
    # `zona_horaria_origen` es `NA` justo en lo que no es `POSIXt`.
    texto_con_desplazamiento <- "zona_horaria_origen" %in% names(fila) &&
      is.na(fila$zona_horaria_origen[[1L]]) &&
      identical(as.character(fila$tipo_inferido[[1L]]), "fecha-hora") &&
      is.data.frame(formatos_columna) &&
      all(c("formato", "estado", "n") %in% names(formatos_columna)) &&
      any(grepl("%z", formatos_columna$formato, fixed = TRUE, useBytes = TRUE) &
            formatos_columna$estado == "confirmado" &
            !is.na(formatos_columna$n) & formatos_columna$n > 0L)
    if (identical(fila$zona_horaria_origen[[1L]], "sin_declarar")) {
      agregar_cobertura(
        "zona_horaria_fecha_hora", nombre,
        "No se evalu\u00f3 el cambio de fecha civil a UTC porque la zona horaria de origen no est\u00e1 declarada.",
        "Declarar attr(x, 'tzone') con la zona horaria de origen antes de interpretar el calendario civil."
      )
    } else if (texto_con_desplazamiento) {
      agregar_cobertura(
        "zona_horaria_fecha_hora", nombre,
        paste0(
          "No se evalu\u00f3 el cambio de fecha civil a UTC: la columna es texto con ",
          "el desplazamiento horario escrito, el resumen publica el instante en ",
          "UTC y su fecha puede no ser la escrita."
        ),
        paste0(
          "Convertir la columna a POSIXct y declarar attr(x, 'tzone') con la ",
          "zona de origen antes de interpretar el calendario civil."
        )
      )
    } else if (isTRUE(fila$fecha_civil_distinta_utc)) {
      agregar(.nuevo_hallazgo(
        nombre, "zona_horaria_fecha_hora", "sospechoso",
        "La conversi\u00f3n de fecha-hora a UTC cambia la fecha civil del dato.",
        paste0(
          "Zona de origen: ", fila$zona_horaria_origen,
          "; ", fila$n_filas_fecha_civil_distinta_utc,
          " valores cambian de fecha civil al expresarse en UTC."
        ),
        "Conservar la zona de origen al interpretar el calendario civil y revisar los valores se\u00f1alados."
      ))
    }

    # Una numeracion no es una magnitud que convertir: la misma respuesta que
    # publico `posible_identificador` unas lineas arriba. Se exigia aca una
    # numeracion densa y casi unica, otra regla, y un identificador con huecos
    # -densidad 0,693- recibia a la vez "posible identificador" y "convertir a
    # numero". Ver `.decision_identificador_numerico()`.
    numeracion <- isTRUE(decision_identificador$parece)
    # Un codigo declarado en `columnas_codigo` y guardado como texto ya tiene su
    # tipo: el hallazgo pedia "convertir la columna de forma explicita" a numero,
    # que es la magnitud que la declaracion niega -`"006"` pierde el cero-.
    codigo_en_texto <- codigo_declarado &&
      as.character(fila$tipo_declarado) %in%
        c("texto", "factor", "factor-ordenado") &&
      as.character(fila$tipo_inferido) %in% c("entero", "doble", "integer64")
    if (!.tipos_equivalentes(fila$tipo_declarado, fila$tipo_inferido) &&
        fila$tipo_inferido != "desconocido" && !numeracion &&
        !codigo_en_texto) {
      # La proporcion compatible se calculaba, se imprimia en la evidencia y no
      # decidia nada: el hallazgo sugeria "convertir la columna" igual con 0,98
      # que con 0,85, y esas dos conversiones no cuestan lo mismo -la segunda
      # deja quince de cada cien filas en `NA`-. La capa de remediacion ya
      # distingue los dos casos y exige compatibilidad total antes de proponer
      # la conversion; el hallazgo no lo decia.
      #
      # Tambien se declara si la proporcion salio de una muestra, que es otro
      # campo que estaba calculado y no viajaba a ninguna parte.
      compatible <- suppressWarnings(as.numeric(fila$proporcion_tipo_inferido))
      analizadas <- suppressWarnings(as.numeric(fila$n_filas_analizadas_tipo))
      incompatibles <- if (is.finite(compatible) && is.finite(analizadas)) {
        round(analizadas * (1 - compatible))
      } else NA_real_
      sobre_muestra <- isTRUE(fila$muestreado_tipo_inferido)
      # Que todos los valores sean compatibles no dice que convertirlos no
      # pierda nada: `007` es compatible con entero y pierde el cero, y una
      # columna con tres formatos de fecha une escrituras distintas. Son las
      # razones por las que el plan declara la conversion destructiva o la
      # bloquea; la evidencia las nombra, y solo sin ninguna afirma que no se
      # pierde nada. Ver `.riesgos_conversion_tipo()`.
      riesgos_conversion <- if (isTRUE(compatible == 1)) {
        .riesgos_conversion_tipo(
          if (is.data.frame(datos) && i <= ncol(datos)) datos[[i]] else NULL,
          fila, resultado$formatos,
          # Los meses escritos que la inferencia ya leyo: sin ellos se volvian a
          # detectar, una pasada entera sobre la columna por segunda vez.
          meses_texto = attr(resultado$inferencia$formatos_fecha, "meses_texto",
                             exact = TRUE),
          numeros_texto = resultado$numeros_texto
        )
      } else character()
      sin_perdida <- isTRUE(compatible == 1) && !is.null(riesgos_conversion) &&
        !length(riesgos_conversion)
      agregar(.nuevo_hallazgo(
        nombre, "tipo_declarado_distinto", "sospechoso",
        "El tipo declarado no coincide con el tipo impl\u00edcito dominante.",
        paste0(
          paste0(
            "Declarado: ", fila$tipo_declarado, "; inferido: ",
            fila$tipo_inferido, " (",
            .formatear_decimal_publicado(compatible), " compatible)"
          ),
          if (is.finite(incompatibles) && incompatibles > 0) paste0(
            "; convertir dejar\u00eda ", .miles_trabajo(incompatibles), " de ",
            .miles_trabajo(analizadas),
            if (analizadas == 1L) " valor en NA" else " valores en NA"
          ) else if (sin_perdida) {
            "; la conversi\u00f3n no pierde ning\u00fan valor"
          } else if (length(riesgos_conversion)) {
            paste0("; ", paste(riesgos_conversion, collapse = "; "))
          } else "",
          if (sobre_muestra) paste0(
            "; medido sobre una muestra de ", .miles_trabajo(analizadas),
            if (analizadas == 1L) " fila, no sobre la columna entera" else
              " filas, no sobre la columna entera"
          ) else ""
        ),
        if (isTRUE(compatible == 1) && !length(riesgos_conversion)) {
          "Confirmar el tipo esperado y convertir la columna de forma expl\u00edcita."
        } else if (length(riesgos_conversion)) {
          paste(
            "Confirmar el tipo esperado. Antes de convertir, resolver lo que",
            "la conversi\u00f3n perder\u00eda: el plan de limpieza la declara",
            "destructiva o la bloquea."
          )
        } else {
          paste(
            "Confirmar el tipo esperado. Antes de convertir, revisar los valores",
            "que no encajan: la conversi\u00f3n los vuelve NA sin avisar."
          )
        }
      ))
    }
}

# `patron_raro` de una columna, desde sus patrones (`columna`): el hallazgo, o por
# que no se evaluo entero. Aparte porque la fila de los textos largos pregunta lo
# mismo con otros patrones (`.largos_cambian_patron_raro()`).
.hallazgos_patron_raro <- function(columna, nombre, umbral_patron_raro,
                                   umbral_patron_dominante, agregar,
                                   agregar_cobertura) {
    patrones <- attr(columna, "resumen_patrones")
    raros <- .desvios_patron_raro_presentacion(columna)
    proporcion_dominante <- if (!is.null(patrones) && nrow(patrones)) {
      as.numeric(patrones$proporcion[[1L]])
    } else {
      NA_real_
    }
    # `nrow(patrones) > 1L` sobraba y callaba el caso mas claro: con veinte valores
    # en cinco patrones y ninguno dominante -el mayor ocupa 0,25 contra un umbral de
    # 0,5- el resumen que llega aca tiene UNA fila, asi que la condicion no se
    # cumplia y el perfil sali­a sin hallazgo y con `cobertura_diagnosticos` VACIA.
    # El README y una vinieta prometen que en ese caso la ausencia se declara. Que el
    # resumen traiga una fila o cinco no cambia el hecho que se declara: que el
    # patron dominante no alcanza el umbral.
    if (is.finite(proporcion_dominante) &&
        proporcion_dominante < umbral_patron_dominante) {
      agregar_cobertura(
        "patron_raro", nombre,
        paste0(
          "No se evalu\u00f3 patron_raro porque el patr\u00f3n dominante ocupa ",
          .formatear_decimal_publicado(proporcion_dominante),
          " de los valores analizados; es menor que ",
          "umbral_patron_dominante=",
          .formatear_decimal_publicado(umbral_patron_dominante), "."
        ),
        paste0(
          "Revisar la variabilidad de la columna o ajustar ",
          "umbral_patron_dominante (valor actual: ",
          .formatear_decimal_publicado(umbral_patron_dominante),
          ") antes de volver a perfilar."
        )
      )
    } else if (!is.null(patrones) && nrow(patrones) > 1L &&
               nrow(raros) > 0L &&
               proporcion_dominante >= umbral_patron_dominante) {
      n_excluidos <- attr(
        columna,
        "n_filas_patrones_no_dominantes_excluidos",
        exact = TRUE
      )
      if (length(n_excluidos) != 1L || !is.finite(n_excluidos)) {
        n_excluidos <- NA_integer_
      }
      evidencia <- paste0(
        raros$patron, " [", raros$ejemplos, "]",
        collapse = "; "
      )
      clase_desvio <- .clase_desvio_patron_raro(
        patrones$patron[[1L]], raros$patron
      )
      agregar(.nuevo_hallazgo(
        nombre, "patron_raro", "sospechoso",
        paste0(
          "Hay valores infrecuentes que no siguen el patr\u00f3n dominante; ",
          "los patrones de frecuencia intermedia no se consideran desv\u00edos."
        ),
        paste0(
          "Dominante: ", patrones$patron[[1L]],
          " (proporcion_dominante=",
          .formatear_decimal_publicado(proporcion_dominante),
          "). Desv\u00edos: ",
          paste(utils::head(strsplit(evidencia, "; ", fixed = TRUE)[[1L]], 6L),
                collapse = "; "),
          if (!is.na(clase_desvio)) {
            paste0("; clase_desvio=", clase_desvio)
          } else "",
          "; desvio_unicamente_largo_corrida_numerica=",
          identical(clase_desvio, "largo_de_corrida"),
          "; patrones_no_dominantes_excluidos_por_umbral=",
          if (is.na(n_excluidos)) "NA" else as.character(n_excluidos),
          if (is.na(n_excluidos) || n_excluidos != 1L) " filas (umbral_patron_raro=" else
            " fila (umbral_patron_raro=",
          .formatear_decimal_publicado(umbral_patron_raro),
          ")",
          .nota_conteo_muestral(columna)
        ),
        "Revisar los valores concretos y validar el formato esperado."
      ))
      if (isTRUE(.patrones_raros_recortados(columna))) {
        n_raros <- attr(columna, "n_patrones_raros",
                        exact = TRUE)
        limite_raros <- attr(
          columna, "limite_patrones_raros_trazabilidad",
          exact = TRUE
        )
        agregar_cobertura(
          "patron_raro", nombre,
          paste0(
            "Se detectaron ", n_raros,
            if (n_raros == 1L) " patr\u00f3n raro, pero la trazabilidad conserva s\u00f3lo " else
              " patrones raros, pero la trazabilidad conserva s\u00f3lo ",
            limite_raros,
            if (limite_raros == 1L) " nombre; la enumeraci\u00f3n de filas no cubre " else
              " nombres; la enumeraci\u00f3n de filas no cubre todos",
            " los patrones raros. El resumen y la evidencia siguen mostrando",
            " como m\u00e1ximo seis."
          ),
          paste0(
            "Revisar la distribuci\u00f3n completa de patrones o aumentar el l\u00edmite ",
            "de trazabilidad antes de usar la enumeraci\u00f3n de filas como exhaustiva."
          )
        )
      }
    } else if (is.finite(proporcion_dominante) &&
               isTRUE(attr(columna, "muestreado", exact = TRUE))) {
      # Sin patrones raros EN LA MUESTRA no hay hallazgo, y eso es correcto; lo
      # que faltaba era decir que la enumeracion fue parcial. Cuando si hay
      # hallazgo, su `alcance = "muestra_patrones"` lo declara; cuando no hay,
      # nada lo declaraba salvo `meta$filas_analizadas`, y la regla del contrato
      # automatico -revisar `nrow(cobertura_diagnosticos)`- leia "perfil
      # limpio". Medido: seis filas raras de 200 fuera de la rejilla de
      # `muestra = 67` publicaban cero hallazgos `patron_raro` y una cobertura
      # vacia; con `muestra = Inf` se publicaban las seis.
      analizados <- attr(columna, "analizados", exact = TRUE)
      total <- attr(columna, "total", exact = TRUE)
      agregar_cobertura(
        "patron_raro", nombre,
        paste0(
          "patron_raro se evalu\u00f3 sobre una muestra de ",
          .formatear_numero_publicado(analizados), " de ",
          .formatear_numero_publicado(total),
          " filas y no encontr\u00f3 patrones raros en ella; un patr\u00f3n raro ",
            "presente s\u00f3lo fuera de la muestra no se detecta."
        ),
        paste0(
          "Volver a perfilar con un valor mayor de `muestra` -`Inf` recorre ",
          "todas las filas- para evaluar patron_raro sobre la columna entera."
        )
      )
    }
}

.hallazgos_patrones_texto <- function(
    resultado, fila, nombre, datos, i,
    umbral_patron_raro, umbral_patron_dominante,
    agregar, agregar_cobertura) {
    .hallazgos_patron_raro(
      resultado$patrones, nombre, umbral_patron_raro, umbral_patron_dominante,
      agregar, agregar_cobertura
    )

    # Los ceros perdidos de un codigo no cambian su patron de forma: ver
    # `.largo_codigo_inconsistente()`. `umbral_patron_raro = 0` apaga los avisos
    # de forma, tambien este.
    if (is.finite(umbral_patron_raro) && umbral_patron_raro > 0 &&
        is.data.frame(datos) && i <= ncol(datos)) {
      largo <- .largo_codigo_inconsistente(datos[[i]])
      if (!is.null(largo)) {
        hallazgo_largo <- .nuevo_hallazgo(
          nombre, "largo_codigo_inconsistente", "sospechoso",
          paste0(
            "Hay valores con menos d\u00edgitos que el largo dominante de la ",
            "columna, que se escribe con ceros a la izquierda: pueden ser ",
            "c\u00f3digos a los que se les perdi\u00f3 el relleno."
          ),
          paste0(
            "Largo dominante del grupo mayor: ", largo$largo_dominante,
            " d\u00edgitos (",
            largo$n_dominante, " de ", largo$n_grupo,
            " valores con la misma forma; ", largo$n_con_relleno,
            " con cero a la izquierda). Valores m\u00e1s cortos: ",
            length(largo$indices), ", de ",
            paste(largo$largos_cortos, collapse = ", "), " d\u00edgitos."
          ),
          paste0(
            "Confirmar con la fuente si el c\u00f3digo tiene largo fijo; si lo ",
            "tiene, restituir el relleno y no leer la columna como n\u00famero. ",
            "Si no, son otra numeraci\u00f3n o otro formato v\u00e1lido ",
            "-un c\u00f3digo de otro pa\u00eds, una serie anterior- y no hay ",
            "p\u00e9rdida."
          ),
          largo$n_evaluados, length(largo$indices), "fila"
        )
        hallazgo_largo$trazabilidad <- I(list(
          .trazabilidad_indices(largo$indices, "completo", limite = Inf)
        ))
        agregar(hallazgo_largo)
      }
    }
    # Horas y fechas con la forma pero que no existen. Es un aviso de forma:
    # `umbral_patron_raro = 0` lo apaga igual que a `largo_codigo_inconsistente`.
    if (is.finite(umbral_patron_raro) && umbral_patron_raro > 0 &&
        is.data.frame(datos) && i <= ncol(datos)) {
      temporal <- .temporales_imposibles(
        .columna_en_el_universo(datos[[i]], resultado$aplicable),
        fila$tipo_inferido, resultado$formatos, nombre
      )
      if (!is.null(temporal)) {
        es_hora <- temporal$es_hora
        hallazgo_temporal <- .nuevo_hallazgo(
          nombre, if (es_hora) "hora_invalida" else "fecha_invalida", "sospechoso",
          if (es_hora) {
            paste(
              "Hay valores con forma de hora que no son una hora v\u00e1lida:",
              "minutos mayores que 59, segundos mayores que 59 salvo el",
              "intercalar 23:59:60, u hora mayor que 23."
            )
          } else {
            paste(
              "Hay valores con forma de fecha que no existen en el calendario:",
              "un d\u00eda o un mes fuera de rango, como el 30 de febrero."
            )
          },
          paste0(
            length(temporal$indices), " de ", temporal$n_evaluados,
            if (es_hora) " valores con forma de hora" else
              " valores con forma de fecha",
            "; ejemplos: ",
            paste0("\"", temporal$ejemplos, "\"", collapse = ", "),
            if (es_hora) paste0(
              "; minutos o segundos fuera de 0-59: ",
              temporal$n_minutos_segundos,
              "; hora 24 o mayor: ", temporal$n_horas_altas,
              if (temporal$n_horas_altas > 0) paste(
                " (si la columna es una duraci\u00f3n y no una hora del d\u00eda,",
                "pueden ser v\u00e1lidas)"
              ) else "",
              if (temporal$n_fin_dia > 0) paste0(
                "; no se cuentan los ", temporal$n_fin_dia,
                " valores 24:00, que algunos sistemas usan como fin del d\u00eda"
              ) else ""
            ) else ""
          ),
          if (es_hora) {
            paste(
              "Revisar con la fuente los valores se\u00f1alados y corregirlos; al",
              "convertir la columna a hora quedar\u00edan como NA."
            )
          } else {
            paste(
              "Revisar con la fuente los valores se\u00f1alados y corregirlos; al",
              "convertir la columna a fecha quedar\u00edan como NA."
            )
          },
          temporal$n_evaluados, length(temporal$indices), "fila"
        )
        hallazgo_temporal$trazabilidad <- I(list(
          .trazabilidad_indices(temporal$indices, "completo", limite = Inf)
        ))
        agregar(hallazgo_temporal)
      }
    }
    if (isTRUE(fila$n_espacios_borde > 0L)) {
      agregar(.nuevo_hallazgo(
        nombre, "espacios_sobrantes", "sospechoso",
        "Hay texto con espacios sobrantes al inicio o al final.",
        paste0(
          fila$n_espacios_borde,
          if (identical(as.numeric(fila$n_espacios_borde), 1)) " valor" else " valores",
          "; ejemplos: ",
          resultado$diagnostico_texto$evidencia_espacios
        ),
        "Recortar los espacios del borde, tambi\u00e9n los de Unicode como el espacio duro, que trimws() no quita, despu\u00e9s de confirmar que no son significativos."
      ))
    }
    if (isTRUE(fila$n_controles_invisibles > 0L)) {
      # El hallazgo decidia con el total y tiene los tres subtotales al lado,
      # calculados y sin consultar. Son tres cosas distintas con tres acciones
      # distintas, y se informaban como una sola con severidad `error` fija:
      #
      #   - invisibles de transporte -BOM, ZWSP-: basura, hay que sacarla;
      #   - espacios Unicode -NBSP-: pueden ser deliberados, hay que mirarlos;
      #   - ZWJ/ZWNJ significativos: **parte del texto**, no hay nada que hacer.
      #
      # Una columna cuyo unico invisible es un ZWJ significativo -un emoji
      # compuesto, una ligadura- no tiene ningun defecto, y se marcaba `error`.
      # `n_invisibles_significativos` no lo consultaba ningun archivo del
      # paquete. La capa de remediacion si separa los tres casos.
      eliminables <- suppressWarnings(as.numeric(fila$n_invisibles_eliminables))
      espacios <- suppressWarnings(as.numeric(fila$n_espacios_invisibles))
      significativos <- suppressWarnings(
        as.numeric(fila$n_invisibles_significativos)
      )
      hay <- function(x) isTRUE(is.finite(x) && x > 0)
      # Las etiquetas Unicode de las banderas se cuentan entre los controles y,
      # como ZWJ/ZWNJ, no se quitan: pueden ser parte del texto. El hallazgo las
      # trata igual -`sospechoso`- y las nombra, porque una columna con
      # banderas de Escocia no tiene ningun ZWJ.
      etiquetas <- suppressWarnings(
        as.numeric(resultado$diagnostico_texto$n_etiquetas_unicode)
      )
      solo_significativos <- (hay(significativos) || hay(etiquetas)) &&
        !hay(eliminables) && !hay(espacios)
      con_etiquetas <- solo_significativos && hay(etiquetas)
      cache_invisibles <- resultado$diagnostico_texto$cache_invisibles
      ambiguos <- if (is.list(cache_invisibles) &&
                      is.logical(cache_invisibles$ambiguo)) {
        sum(cache_invisibles$ambiguo, na.rm = TRUE)
      } else 0
      hay_ambiguos <- isTRUE(ambiguos > 0)
      # Y puede no haber nada de eso: el control se conto pero la accion no lo
      # quita, porque es parte de una letra mal convertida o porque sin el la
      # celda se leeria como una. El hallazgo recomendaba eliminarlo con un plan
      # que no traia ninguna accion para hacerlo. Se exige el cero medido: un
      # conteo que no se pudo medir no dice que no haya accion.
      sin_accion <- isTRUE(eliminables == 0) && isTRUE(espacios == 0) &&
        isTRUE(significativos == 0) && !hay(etiquetas)
      # Cuando solo hay uniones de ancho cero no hay nada que ELIMINAR, pero eso
      # no las vuelve correctas: un ZWJ entre `Juan` y `Perez` no tiene funcion
      # tipografica -el ZWJ une emojis y liga escrituras arabes o indicas, no
      # letras latinas- y rompe las comparaciones igual, porque `Juan<ZWJ>Perez`
      # no es `Juan Perez`. El paquete no puede saber si la union corresponde a
      # esa columna, asi que baja de `error` a `sospechoso` y lo dice: no
      # afirma que sea basura ni que este bien.
      agregar(.nuevo_hallazgo(
        nombre, "controles_invisibles",
        if (solo_significativos) "sospechoso" else "error",
        if (hay_ambiguos) {
          paste(
            "Hay invisibles junto a un byte que puede iniciar una letra de dos",
            "bytes. El detector no puede decidir si son texto legitimo o el",
            "segundo byte de una letra rota; la limpieza los deja como estan."
          )
        } else if (con_etiquetas) {
          paste(
            "Los \u00fanicos caracteres invisibles son de los que forman parte de",
            "una secuencia: etiquetas Unicode, que arman banderas como la de",
            "Escocia detr\u00e1s de U+1F3F4, o uniones de ancho cero (ZWJ/ZWNJ),",
            "que unen emojis y ligan escrituras como el \u00e1rabe. Fuera de su",
            "secuencia no cumplen ninguna funci\u00f3n y rompen las comparaciones",
            "sin verse."
          )
        } else if (solo_significativos) {
          paste(
            "Los \u00fanicos caracteres invisibles son uniones de ancho cero",
            "(ZWJ/ZWNJ). Unen emojis y ligan escrituras como el \u00e1rabe, y ah\u00ed",
            "forman parte del texto; entre letras latinas no cumplen ninguna",
            "funci\u00f3n y rompen las comparaciones sin verse."
          )
        } else if (sin_accion) {
          paste(
            "Hay controles invisibles que ninguna acci\u00f3n del plan quita: son",
            "parte de una letra mal convertida, o sin ellos la celda se leer\u00eda",
            "como una y la reparaci\u00f3n de la codificaci\u00f3n la cambiar\u00eda."
          )
        } else {
          paste0(
            "Hay controles, espacios Unicode o marcas invisibles dentro de los ",
            "valores; los ZWJ/ZWNJ se informan porque pueden ser sem\u00e1nticos."
          )
        },
        resultado$diagnostico_texto$evidencia_controles_invisibles,
        if (hay_ambiguos) {
          paste(
            "Revisar esas celdas y corregirlas en la fuente o a mano: quitar o",
            "normalizar el invisible podria destruir el segundo byte de una",
            "letra rota que el detector no puede decidir."
          )
        } else if (con_etiquetas) {
          paste(
            "Mirar entre qu\u00e9 caracteres est\u00e1n: si forman un emoji o ligan",
            "una escritura que lo requiere, no hay nada que hacer; si separan",
            "palabras, hay que eliminarlos."
          )
        } else if (solo_significativos) {
          paste(
            "Mirar entre qu\u00e9 caracteres est\u00e1n: si unen emojis o ligan una",
            "escritura que lo requiere, no hay nada que hacer; si separan",
            "palabras latinas, hay que eliminarlas."
          )
        } else if (sin_accion) {
          paste(
            "Revisar esas celdas y corregirlas en la fuente o a mano: quitar el",
            "control desde el plan dejar\u00eda un texto que la reparaci\u00f3n de",
            "la codificaci\u00f3n reescribe."
          )
        } else if (hay(eliminables) && !hay(espacios) && !hay(significativos)) {
          paste0(
            "Eliminar ", .miles_trabajo(eliminables),
            if (eliminables == 1L) " invisible de " else " invisibles de ",
            "transporte: no aportan nada y rompen las comparaciones."
          )
        } else {
          "Eliminar s\u00f3lo los invisibles de transporte; revisar los espacios Unicode y conservar ZWJ/ZWNJ cuando tengan significado."
        }
      ))
    }
    if (isTRUE(fila$n_entidades_html > 0L)) {
      agregar(.nuevo_hallazgo(
        nombre, "entidades_html", "sospechoso",
        "Hay entidades HTML sin decodificar dentro de los valores.",
        resultado$diagnostico_texto$evidencia_entidades_html,
        "Decodificar las entidades HTML s\u00f3lo despu\u00e9s de confirmar que la columna proviene de una fuente escapada."
      ))
    }
    if (isTRUE(fila$n_separadores_en_campo > 0L)) {
      agregar(.nuevo_hallazgo(
        nombre, "separadores_en_campo", "sospechoso",
        "Hay saltos de l\u00ednea dentro de los valores de texto.",
        resultado$diagnostico_texto$evidencia_separadores_en_campo,
        "Reemplazar los saltos por espacios s\u00f3lo despu\u00e9s de confirmar que no son parte del contenido leg\u00edtimo."
      ))
    }
    if (isTRUE(fila$n_variantes_mayusculas > 0L)) {
      agregar(.nuevo_hallazgo(
        nombre, "mayusculas_inconsistentes", "sospechoso",
        "Conviven valores que s\u00f3lo se diferencian por may\u00fasculas y min\u00fasculas.",
        resultado$diagnostico_texto$evidencia_mayusculas,
        "Definir y aplicar una convenci\u00f3n de capitalizaci\u00f3n para la columna."
      ))
    }
    if (isFALSE(fila$unicode_evaluado[[1L]])) {
      agregar_cobertura(
        "normalizacion_unicode", nombre,
        "No se pudo evaluar la normalizaci\u00f3n Unicode: falta el paquete opcional 'stringi'.",
        "Instalar el paquete 'stringi' para evaluar equivalencias Unicode NFC/NFD.",
        "stringi"
      )
    } else if (!is.na(fila$n_variantes_unicode) && fila$n_variantes_unicode > 0L) {
      agregar(.nuevo_hallazgo(
        nombre, "normalizacion_unicode", "sospechoso",
        paste0(
          "Conviven textos visualmente equivalentes con representaciones ",
          "Unicode NFC y NFD distintas."
        ),
        resultado$diagnostico_texto$evidencia_unicode,
        paste0(
          "Confirmar el dominio y normalizar a NFC sin alterar el contenido ",
          "visible del texto."
        )
      ))
    }
    if (isTRUE(fila$n_codificacion_invalida > 0L)) {
      agregar(.nuevo_hallazgo(
        nombre, "codificacion_invalida", "error",
        paste0(
          "Hay texto con secuencias de bytes que no forman UTF-8 v\u00e1lido; ",
          "esos valores se excluyeron de los an\u00e1lisis textuales."
        ),
        resultado$diagnostico_texto$evidencia_codificacion_invalida,
        paste0(
          "Volver a leer la fuente declarando su codificaci\u00f3n original; no ",
          "reinterpretar ni reemplazar los bytes sin ese dato."
        )
      ))
    }
    if (isTRUE(fila$n_codificacion_rota > 0L)) {
      reparables_total <- fila$n_codificacion_reparable[[1L]] +
        if ("n_codificacion_reparable_parcialmente" %in% names(fila)) {
          fila$n_codificacion_reparable_parcialmente[[1L]]
        } else 0
      agregar(.nuevo_hallazgo(
        nombre, "codificacion_rota", "error",
        "Hay texto con se\u00f1ales de una conversi\u00f3n de codificaci\u00f3n incorrecta.",
        resultado$diagnostico_texto$evidencia_codificacion,
        if (isTRUE(reparables_total > 0L)) {
          paste0(
            "Reparar los valores cuyo viaje por las codificaciones conocidas ",
            "cierra en texto UTF-8; revisar manualmente los caracteres perdidos."
          )
        } else {
          "Recuperar el dato desde la fuente: el car\u00e1cter original ya no est\u00e1 disponible."
        },
        estado_reparacion = fila$estado_codificacion_reparacion[[1L]]
      ))
    }
}

.hallazgos_numeros_restricciones <- function(
    resultado, fila, nombre, datos, i, codigo_declarado,
    columnas_sin_ceros, columnas_no_negativas,
    distinguir_mayusculas, expandir, agregar, agregar_cobertura) {
    # Un codigo declarado no es un numero escrito como texto: `numero_como_texto`
    # pedia "convertir de forma explicita", y el plan lo hacia -
    # `convertir_numero_regional`, `lista`, `aplicar = TRUE`-, asi que `aplicar()`
    # dejaba `numeric` el rubro `"1.1"` que el usuario declaro codigo y el perfil
    # de la salida le publicaba media y desvio. Es la misma
    # promesa que `tipo_declarado_distinto` ya cumplia: el codigo no recibe lo que
    # solo tiene sentido sobre una magnitud. Las unidades y las monedas mezcladas
    # salen de la misma lectura de la columna como cantidad, y se omiten con ella.
    # Se declara en `cobertura_diagnosticos`, solo si alguno habria salido.
    lectura_numerica <- .fila_con_numeros_como_texto(
      fila, resultado$numeros_texto
    ) ||
      length(resultado$numeros_texto$unidades) > 1L ||
      length(resultado$numeros_texto$monedas) > 1L
    if (codigo_declarado && lectura_numerica) {
      agregar_cobertura(
        "numero_como_texto", nombre,
        paste(
          "No se evaluaron `numero_como_texto`, `unidades_mixtas` ni",
          "`monedas_mixtas`: la columna se declar\u00f3 en `columnas_codigo`, as\u00ed",
          "que es un c\u00f3digo y no una cantidad escrita como texto, y no se",
          "propone convertirla a n\u00famero."
        ),
        paste(
          "Si la columna es una cantidad y no un c\u00f3digo, quitarla de",
          "`columnas_codigo`."
        )
      )
    }
    if (!codigo_declarado &&
        .fila_con_numeros_como_texto(fila, resultado$numeros_texto)) {
      agregar(.nuevo_hallazgo(
        nombre, "numero_como_texto", "sospechoso",
        if (isTRUE(fila$numero_texto_ambiguo)) {
          paste0(
            "La columna parece num\u00e9rica, pero un separador seguido por tres ",
            "d\u00edgitos puede representar decimales o miles sin evidencia adicional."
          )
        } else {
          paste0(
            "La columna contiene n\u00fameros escritos con una convenci\u00f3n decimal, ",
            "unidad o moneda identificable."
          )
        },
        resultado$numeros_texto$evidencia,
        if (isTRUE(fila$numero_texto_seguro)) {
          "Convertir de forma expl\u00edcita conservando en la bit\u00e1cora la convenci\u00f3n y la unidad."
        } else {
          "Confirmar la convenci\u00f3n decimal y la unidad antes de convertir."
        }
      ))
    }

    unidades <- resultado$numeros_texto$unidades
    if (!codigo_declarado && length(unidades) > 1L) {
      evidencia_unidades <- paste(
        paste0(names(unidades), " (", as.integer(unidades), ")"),
        collapse = "; "
      )
      agregar(.nuevo_hallazgo(
        nombre, "unidades_mixtas", "sospechoso",
        paste0(
          "La columna num\u00e9rica escrita como texto mezcla dos o m\u00e1s sufijos ",
          "de unidad; el perfil no los convierte ni supone equivalencias."
        ),
        paste0(
          "Unidades observadas: ", evidencia_unidades,
          "; celdas con unidad: ", sum(unidades)
        ),
        "Separar o normalizar las unidades seg\u00fan una regla declarada antes de sumar o comparar los valores."
      ))
    }

    monedas <- resultado$numeros_texto$monedas
    if (!codigo_declarado && length(monedas) > 1L) {
      evidencia_monedas <- paste(
        paste0(names(monedas), " (", as.integer(monedas), ")"),
        collapse = "; "
      )
      agregar(.nuevo_hallazgo(
        nombre, "monedas_mixtas", "sospechoso",
        paste0(
          "La columna num\u00e9rica escrita como texto mezcla dos o m\u00e1s monedas; ",
          "el perfil no convierte ni supone tasas de cambio."
        ),
        paste0(
          "Monedas observadas: ", evidencia_monedas,
          "; celdas con moneda: ", sum(monedas),
          if (sum(monedas) == 1L) " celda" else " celdas"
        ),
        "Separar las monedas o declarar una regla de negocio antes de sumar o comparar los valores."
      ))
    }

    if (length(resultado$multivaluados)) {
      for (multivaluado in resultado$multivaluados) {
        distribucion <- multivaluado$valores_por_celda
        evidencia_celdas <- paste(
          paste0(names(distribucion), " valores: ",
                 as.integer(distribucion),
                 ifelse(as.integer(distribucion) == 1L, " celda", " celdas")),
          collapse = "; "
        )
        agregar(.nuevo_hallazgo(
          nombre, "celdas_multivaluadas", "sospechoso",
          paste0(
            "Una minoria homogenea de celdas contiene varios valores; las ",
            "partes comparten tipo y patr\u00f3n con el resto de la columna."
          ),
          paste0(
            "Delimitador: ", multivaluado$delimitador,
            "; celdas: ", multivaluado$n_celdas,
            "; ", evidencia_celdas,
            "; valores separados: ", multivaluado$n_valores
          ),
          "Separar los valores en filas o en una estructura relacionada antes de contar, unir o validar el dominio."
        ))
      }
    }

    if (identical(fila$estado_resumen_cuantitativo, "omitidos_precision")) {
      # Llega tambien una columna de TEXTO con enteros grandes, y decir "la
      # columna integer64" describia un almacenamiento que no es el suyo.
      es_integer64 <- identical(as.character(fila$tipo_declarado), "integer64")
      exacto <- function(x) if (is.na(x)) "no se sabe" else x
      agregar(.nuevo_hallazgo(
        nombre, "integer64_fuera_precision_double", "sospechoso",
        paste0(
          if (es_integer64) "La columna integer64 excede" else
            "Los enteros de la columna exceden",
          " el rango de enteros exactamente ",
          "representables por double; se omiten estad\u00edsticos aproximados."
        ),
        paste0(
          "M\u00ednimo exacto: ", exacto(fila$minimo_exacto),
          "; m\u00e1ximo exacto: ", exacto(fila$maximo_exacto)
        ),
        if (es_integer64) {
          "Conservar la clase integer64 y usar los extremos exactos informados."
        } else if (is.na(fila$minimo_exacto) || is.na(fila$maximo_exacto)) {
          paste(
            "No convertirla a double: dejarla como texto. Un extremo no se informa",
            "porque puede ser un n\u00famero en notaci\u00f3n cient\u00edfica, que no dice",
            "todas sus cifras."
          )
        } else {
          paste(
            "No convertirla a double: leerla como integer64 o dejarla como texto,",
            "y usar los extremos exactos informados."
          )
        }
      ))
    } else if (identical(fila$estado_resumen_cuantitativo, "requiere_bit64")) {
      agregar_cobertura(
        "integer64_sin_soporte", nombre,
        "La clase integer64 no se resumi\u00f3 porque falta su soporte opcional.",
        "Instalar el paquete 'bit64' para calcular extremos exactos.",
        "bit64"
      )
    }

    n_inf <- fila$n_infinito_positivo + fila$n_infinito_negativo
    if (isTRUE(n_inf > 0L) || isTRUE(fila$n_nan > 0L)) {
      agregar(.nuevo_hallazgo(
        nombre, "valores_no_finitos", "error",
        paste0(
          "La columna contiene NaN o infinitos; los estad\u00edsticos de rango ",
          "describen s\u00f3lo los valores finitos."
        ),
        paste0(
          "NaN: ", fila$n_nan, "; +Inf: ", fila$n_infinito_positivo,
          "; -Inf: ", fila$n_infinito_negativo
        ),
        "Revisar operaciones indefinidas o divisiones por cero en el origen."
      ))
    }

    if (.nombres_para_operar(nombre) %in% .nombres_para_operar(columnas_sin_ceros) &&
        !is.na(fila$n_ceros) && fila$n_ceros > 0L) {
      agregar(.nuevo_hallazgo(
        nombre, "ceros_no_permitidos", "sospechoso",
        "La columna contiene ceros aunque se configur\u00f3 como no admisible.",
        paste(fila$n_ceros, "ceros"),
        "Verificar si los ceros son v\u00e1lidos o representan otro estado."
      ))
    }
    # Se cuenta sobre la columna entera y no sobre el resumen: aca los datos
    # estan a mano, asi que no hace falta agregar un campo publico al perfil
    # para llevar el conteo -y agregar un campo cambia lo que lee el resto-.
    # Por su posicion: `resultados` y `datos` estan en el mismo orden, y con un
    # nombre repetido la busqueda por nombre contaba los subnormales de la
    # primera columna en el hallazgo de la segunda.
    indice_datos <- if (is.null(datos) || i > length(datos)) {
      NA_integer_
    } else {
      i
    }
    n_subnormales <- if (is.na(indice_datos)) {
      0L
    } else {
      .n_subnormales(datos[[indice_datos]])
    }
    if (n_subnormales > 0L) {
      agregar(.nuevo_hallazgo(
        nombre, "valores_subnormales", "sospechoso",
        paste(
          "La columna contiene valores subnormales. Casi siempre salen de",
          "reinterpretar un patr\u00f3n de bits o de un desbordamiento por defecto,",
          "y entonces las estad\u00edsticas describen esos valores y no los datos",
          "que se quiso guardar. No es concluyente: un c\u00e1lculo que desborda",
          "por defecto -`2^-1050` da 8,3e-317- es una magnitud real a esa",
          "escala."
        ),
        paste0(
          n_subnormales, " de ", sum(!is.na(datos[[indice_datos]])),
          if (sum(!is.na(datos[[indice_datos]])) == 1L) " valor por debajo de " else
            " valores por debajo de ", format(.Machine$double.xmin, digits = 3),
          " en valor absoluto, sin ser cero."
        ),
        paste(
          "Revisar c\u00f3mo se escribi\u00f3 la columna. Un caso conocido: escribir una",
          "columna `integer64` en algunos motores la guarda como doble",
          "reinterpretando los bits. Si la columna son probabilidades o",
          "verosimilitudes calculadas, el aviso no aplica."
        ),
        n_evaluados = sum(!is.na(datos[[indice_datos]])),
        n_afectados = n_subnormales, unidad_conteo = "valor"
      ))
    }
    if (.nombres_para_operar(nombre) %in% .nombres_para_operar(columnas_no_negativas) &&
        !is.na(fila$n_negativos) && fila$n_negativos > 0L) {
      agregar(.nuevo_hallazgo(
        nombre, "negativos_no_permitidos", "sospechoso",
        "La columna contiene valores negativos aunque se configur\u00f3 como no negativa.",
        paste0(fila$n_negativos,
               if (fila$n_negativos == 1L) " valor negativo" else " valores negativos"),
        "Corregir los valores o ajustar la restricci\u00f3n del dominio."
      ))
    }
    # Un valor que cumple las tres senales a la vez -extremo, repetido y con
    # forma de todo nueves- es un centinela, aunque no este en la lista
    # declarada. Ninguna de las tres alcanza sola: `9999` es una edad imposible
    # y un codigo postal valido, un monto real no se repite, y un ano 1999 no
    # tiene esa forma. Por eso la lista por omision no lo trae y hace bien.
    #
    # Se informa aparte de `faltantes_disfrazados`, que sigue contando solo lo
    # declarado. Aca no se afirma que sea ausencia: se dice que tiene la forma
    # de serlo y se ofrece la accion.
    if (!is.na(fila$centinela_valor) &&
        !is.na(fila$centinela_repeticiones)) {
      agregar(.nuevo_hallazgo(
        nombre, "posible_centinela_numerico", "sospechoso",
        # La descripcion nombra un valor de la columna, asi que en una columna
        # protegida no puede decirlo. La evidencia ya salia protegida y la
        # descripcion no: la fuga entraba por ahi.
        if (isTRUE(fila$dato_personal_protegido)) {
          paste0(
            "Un valor aparece ", fila$centinela_repeticiones,
            if (fila$centinela_repeticiones == 1L) " vez, queda " else " veces, queda ",
            "fuera de los l\u00edmites de la columna y tiene la forma de los c\u00f3digos ",
            "que se usan para decir \"sin dato\". No se nombra porque la columna ",
            "est\u00e1 protegida, y no se cuenta como ausencia porque no est\u00e1 ",
            "declarado."
          )
        } else {
          paste0(
            "El valor ", .texto_valor(fila$centinela_valor), " aparece ",
            fila$centinela_repeticiones,
            if (fila$centinela_repeticiones == 1L) " vez, queda fuera de los l\u00edmites de " else
              " veces, queda fuera de los l\u00edmites de ",
            "la columna y tiene la forma de los c\u00f3digos que se usan para decir ",
            "\"sin dato\". No se cuenta como ausencia porque no est\u00e1 declarado."
          )
        },
        if (isTRUE(fila$dato_personal_protegido)) {
          paste0(
            "Repeticiones: ", fila$centinela_repeticiones,
            if (fila$centinela_repeticiones == 1L) " vez; valores fuera de los l\u00edmites: " else
              " veces; valores fuera de los l\u00edmites: ", fila$n_outliers,
            if (fila$n_outliers == 1L) " valor" else " valores"
          )
        } else {
          paste0(
            "Valor: ", .texto_valor(fila$centinela_valor), "; repeticiones: ",
            fila$centinela_repeticiones,
            if (fila$centinela_repeticiones == 1L) " vez; valores fuera de los l\u00edmites: " else
              " veces; valores fuera de los l\u00edmites: ", fila$n_outliers,
            if (fila$n_outliers == 1L) " valor" else " valores"
          )
        },
        # Decia solo "agregarlo para que se cuente como faltante", y eso dejaba
        # sin decir lo que mas le importa a quien lee: que pasa con la media.
        # Antes no pasaba nada -declararlo movia `n_faltantes_disfrazados` y la
        # media seguia en 537,9 sobre una columna cuya verdad era 40-, y ahora
        # si: el valor declarado sale de los resumenes y el alcance queda
        # declarado. `moda` y `n_distintos` siguen describiendo lo guardado,
        # igual que con `Inf` y `NaN`.
        paste0(
          "Si es un c\u00f3digo de ausencia, agregarlo a `sentinelas_numericos`: ",
          "pasa a contarse como faltante y sale de `media`, `mediana`, ",
          "`minimo`, `maximo` y `desvio`, que declaran cu\u00e1ntos valores dejaron ",
          "afuera en `n_valores_excluidos_resumen`. `moda` y `n_distintos` ",
          "siguen describiendo lo que hay guardado. Si es un dato real, no hay ",
          "nada que hacer."
        )
      ))
    }

    if (!is.na(fila$n_outliers) && fila$n_outliers > 0L) {
      if (.parece_identificador_numerico(fila)) {
        agregar_cobertura(
          "outliers", nombre,
          paste0(
            "No se evaluaron los l\u00edmites de Tukey: la columna es de enteros y ",
            "cubre ",
            # La decision se toma con la densidad sin el centinela cuando hay
            # uno, y el texto imprimia la otra: sobre `1..1000` con quince
            # `9999` decidia con 100 % y publicaba "cubre 10 %", que leido como
            # evidencia dice lo contrario de lo que la regla concluyo. El motivo
            # tiene que nombrar el numero que decidio, y decir de donde sale.
            sprintf(
              "%.0f%%",
              100 * suppressWarnings(as.numeric(
                if (isTRUE(is.finite(as.numeric(fila$densidad_sin_centinela)))) {
                  fila$densidad_sin_centinela
                } else {
                  fila$densidad_secuencia_entera
                }
              ))
            ),
            if (isTRUE(is.finite(
              suppressWarnings(as.numeric(fila$densidad_sin_centinela))
            ))) {
              " de los enteros entre su m\u00ednimo y su m\u00e1ximo una vez descontado el centinela"
            } else {
              " de los enteros entre su m\u00ednimo y su m\u00e1ximo"
            },
            ", as\u00ed que es una ",
            "numeraci\u00f3n -un identificador o un c\u00f3digo- y no una magnitud. ",
            "Los l\u00edmites de Tukey describen una distribuci\u00f3n; que un c\u00f3digo ",
            "quede lejos de la mediana no dice nada de su calidad. Se habr\u00edan ",
            "se\u00f1alado ", fila$n_outliers,
            if (fila$n_outliers == 1L) " valor." else " valores."
          ),
          paste(
            "Si la columna es una magnitud y no una numeraci\u00f3n, revisar por qu\u00e9",
            "sus valores ocupan un tramo tan compacto de los enteros. Un valor",
          "fuera de escala rompe esa compacidad y vuelve a se\u00f1alarse."
          )
        )
      } else {
        agregar(.nuevo_hallazgo(
          nombre, "outliers", "sospechoso",
          paste(
            "Hay valores muy alejados del grueso de la columna: quedan fuera de",
            "la horquilla que va del primer al tercer cuartil ampliada una vez y",
            "media a cada lado (el criterio de Tukey, 1,5 x IQR)."
          ),
          paste(fila$n_outliers, "valores"),
          paste(
            "Mirar esos valores: un centinela como 9999 o una fecha de 1900",
            "aparecen as\u00ed, y tambi\u00e9n un dato real poco frecuente. Estar lejos",
            "no los vuelve errores."
          )
        ))
      }
    }

    # Los cuatro patrones de exactitud que el perfil no publicaba. Se emiten
    # ADEMAS de `outliers`: ese hallazgo ya dice que hay valores alejados, y lo
    # que faltaba era la causa. Una columna declarada codigo no es una cantidad
    # ni un texto libre, y no recibe estos diagnosticos.
    if (!is.null(datos) && !codigo_declarado) {
      for (hallazgo_exactitud in .hallazgos_exactitud_columna(
        nombre, datos[[i]], fila, resultado, datos,
        distinguir_mayusculas = distinguir_mayusculas, expandir = expandir
      )) {
        agregar(hallazgo_exactitud)
      }
    }
}

.hallazgos_columnas <- function(resultados, columnas,
                                umbral_alta_cardinalidad,
                                umbral_faltantes_sospechoso,
                                umbral_faltantes_error,
                                umbral_patron_raro,
                                umbral_patron_dominante,
                                columnas_sin_ceros,
                                columnas_no_negativas,
                                datos = NULL,
                                clave_declarada = NULL,
                                distinguir_mayusculas = TRUE,
                                expandir = FALSE) {
  hallazgos <- list()
  cobertura <- list()
  k <- 0L
  agregar <- function(x) {
    conteo <- .conteo_hallazgo_columna(
      as.character(x$tipo_hallazgo[[1L]]), fila, resultado, n_validos
    )
    # El contador central deriva los conteos del resumen de la columna, y para
    # un tipo que no conoce devuelve NA. Cuando no sabe, se respeta lo que el
    # hallazgo ya trae: hay diagnosticos que cuentan sobre la columna entera
    # -no sobre el resumen- y perdian su conteo al pasar por aca.
    #
    # No cambia ningun conteo existente: de las 23 llamadas a
    # `.nuevo_hallazgo()` de esta funcion, ninguna otra pasa conteos, asi que
    # para todas ellas el valor propio ya era NA.
    preferir <- function(central, propio) {
      if (length(central) && !is.na(central)) central else propio
    }
    x$n_evaluados <- preferir(conteo$n_evaluados, x$n_evaluados)
    x$n_afectados <- preferir(conteo$n_afectados, x$n_afectados)
    x$unidad_conteo <- preferir(conteo$unidad_conteo, x$unidad_conteo)
    # La posicion de la columna viaja con el hallazgo hasta su traza: el nombre
    # no la identifica cuando la tabla lo repite. Ver
    # `.indice_columna_hallazgo()`.
    if (is.list(x$trazabilidad[[1L]])) {
      x$trazabilidad[[1L]]$posicion_columna <- i
    }
    k <<- k + 1L
    hallazgos[[k]] <<- x
  }
  agregar_cobertura <- function(diagnostico, columna, motivo,
                               como_resolverlo, dependencia = NA_character_,
                               columnas = NULL, corte = NULL) {
    cobertura[[length(cobertura) + 1L]] <<- .nuevo_diagnostico_no_evaluado(
      diagnostico, columna, motivo, como_resolverlo, dependencia,
      columnas = columnas, corte = corte
    )
  }

  for (i in seq_along(resultados)) {
    resultado <- resultados[[i]]
    fila <- resultado$fila
    nombre <- columnas[[i]]
    # `n_distintos`, la moda y la constante describen la representacion
    # almacenada, que tambien puede comparar bytes invalidos. La exclusion de
    # esos valores pertenece al analisis textual y ya se declara aparte.
    n_validos <- fila$n_aplicables - fila$n_faltantes

    geometria <- resultado$geometria
    estado_outliers <- resultado$cuantitativo$estado_outliers
    # Declarada en `columnas_codigo`. La marca del resumen -`codigo_declarado`-
    # solo existe cuando hubo un resumen numerico que omitir: un codigo de texto
    # como `"10,5"` o `"$10"` no lo tiene, y la declaracion vale igual.
    codigo_declarado <- isTRUE(resultado$codigo) ||
      identical(estado_outliers, "codigo_declarado")
    .hallazgos_geometria_compuestos(
      resultado, fila, nombre, geometria, estado_outliers, agregar,
      agregar_cobertura
    )
    decision_identificador <- .hallazgos_faltantes_identificadores(
      resultado, fila, nombre, n_validos, datos, i, clave_declarada,
      umbral_alta_cardinalidad, agregar, agregar_cobertura
    )
    .hallazgos_faltantes_fechas_tipo(
      resultado, fila, nombre, codigo_declarado, decision_identificador,
      datos, i, umbral_faltantes_sospechoso, umbral_faltantes_error,
      agregar, agregar_cobertura
    )
    .hallazgos_patrones_texto(
      resultado, fila, nombre, datos, i,
      umbral_patron_raro, umbral_patron_dominante,
      agregar, agregar_cobertura
    )
    .hallazgos_numeros_restricciones(
      resultado, fila, nombre, datos, i, codigo_declarado,
      columnas_sin_ceros, columnas_no_negativas, distinguir_mayusculas,
      expandir, agregar, agregar_cobertura
    )
  }
  salida <- hallazgos
  attr(salida, "cobertura_diagnosticos") <- if (length(cobertura)) {
    do.call(rbind, cobertura)
  } else {
    .cobertura_diagnosticos_vacia()
  }
  salida
}

.nombres_columnas_problematicos <- function(nombres) {
  if (!length(nombres)) {
    return(data.frame(
      original = character(), propuesto = character(),
      codificacion_invalida = logical(), stringsAsFactors = FALSE
    ))
  }
  crudos <- as.character(nombres)
  codificacion_invalida <- !is.na(crudos) &
    Encoding(crudos) %in% c("unknown", "bytes") & !validUTF8(crudos)
  originales <- crudos
  originales[is.na(originales)] <- ""
  operativos <- .nombres_para_operar(originales)
  propuestos <- .nombres_make_names(originales)
  problema <- operativos != trimws(operativos) |
    operativos != .nombres_para_operar(propuestos) |
    duplicated(operativos) | duplicated(operativos, fromLast = TRUE) |
    codificacion_invalida
  data.frame(
    original = originales[problema],
    propuesto = propuestos[problema],
    codificacion_invalida = codificacion_invalida[problema],
    stringsAsFactors = FALSE
  )
}

.normalizar_nombre_fecha <- function(x) {
  y <- .transliterar_ascii(.nombres_para_operar(x))
  .normalizacion_minusculas_vector(gsub("[^[:alnum:]]+", "_", y, perl = TRUE))
}

.detectar_fecha_partida <- function(datos, nombres, max_candidatos = 10000L) {
  vacio <- function(posibles = 0, evaluados = 0L) {
    list(
      hallados = character(),
      alcance = list(
        n_candidatos_posibles = as.numeric(posibles),
        n_candidatos_evaluados = as.numeric(evaluados),
        n_candidatos_sin_comparar = as.numeric(max(
          0, posibles - evaluados
        )),
        max_candidatos = as.integer(max_candidatos),
        truncado = posibles > evaluados
      )
    )
  }
  if (ncol(datos) < 3L || !nrow(datos)) return(vacio())
  normalizados <- .normalizar_nombre_fecha(nombres)
  roles <- list(
    anio = "(?:anio|ano|year)", mes = "(?:mes|month)", dia = "(?:dia|day)"
  )
  indices <- lapply(roles, function(patron) {
    which(grepl(paste0("(^|_)", patron, "($|_)"), normalizados, perl = TRUE))
  })
  if (any(lengths(indices) == 0L)) return(vacio())
  inter_anio_mes <- length(intersect(indices$anio, indices$mes))
  inter_anio_dia <- length(intersect(indices$anio, indices$dia))
  inter_mes_dia <- length(intersect(indices$mes, indices$dia))
  inter_todos <- length(Reduce(intersect, indices))
  posibles <- prod(lengths(indices)) -
    inter_anio_mes * length(indices$dia) -
    inter_anio_dia * length(indices$mes) -
    inter_mes_dia * length(indices$anio) + 2 * inter_todos
  hallados <- character()
  # Las columnas involucradas viajan por POSICION. Antes el conteo se derivaba
  # partiendo el TEXTO de la evidencia por `+` y recortando lo que sigue a un
  # parentesis, asi que un nombre de columna legal rompia el conteo en las dos
  # direcciones: con `anio+bis` el hallazgo publicaba `n_afectados = 4` sobre una
  # tabla de TRES columnas -rompiendo `n_afectados <= n_evaluados`, que es imposible
  # con un conteo honesto-, y con `anio (provisorio)` el recorte lo fundia con la
  # columna `anio` real y subcontaba. El dato no se saca de una impresion.
  posiciones_halladas <- integer()
  evaluados <- 0L
  agotado <- FALSE
  for (anio in indices$anio) {
    for (mes in indices$mes) {
      for (dia in indices$dia) {
        posicion <- c(anio, mes, dia)
        if (length(unique(posicion)) != 3L) next
        if (evaluados >= max_candidatos) {
          agotado <- TRUE
          break
        }
        evaluados <- evaluados + 1L
        valores <- lapply(posicion, function(j) {
          suppressWarnings(as.integer(
            .recortar_borde_texto(as.character(datos[[j]]))
          ))
        })
        names(valores) <- c("anio", "mes", "dia")
        presentes <- Reduce(`&`, lapply(valores, Negate(is.na)))
        if (sum(presentes) < 3L) next
        en_rango <- valores$anio >= 1800L & valores$anio <= 2100L &
          valores$mes >= 1L & valores$mes <= 12L &
          valores$dia >= 1L & valores$dia <= 31L
        # Con el formato dicho. Sin el, `as.Date()` lo adivina por el PRIMER
        # elemento y, si ese no es una fecha, aborta: un mes `0` -el codigo
        # habitual de "mes desconocido"-, un 30 de febrero o un `NA` en la
        # primera fila (`sprintf()` lo escribe `  NA`) tiraban `perfilar()`
        # entero. Es la forma de `R/fechas.R`: lo que no es fecha queda `NA`.
        fechas <- suppressWarnings(as.Date(sprintf(
          "%04d-%02d-%02d", valores$anio, valores$mes, valores$dia
        ), format = "%Y-%m-%d"))
        proporcion <- mean(en_rango[presentes] & !is.na(fechas[presentes]))
        if (is.finite(proporcion) && proporcion >= 0.8) {
          hallados <- c(hallados, paste0(
            nombres[[posicion[[3L]]]], " + ", nombres[[posicion[[2L]]]],
            " + ", nombres[[posicion[[1L]]]], " (",
            .formatear_decimal_publicado(proporcion), " v\u00e1lidas)"
          ))
          posiciones_halladas <- c(posiciones_halladas, posicion)
        }
      }
      if (agotado) break
    }
    if (agotado) break
  }
  list(
    hallados = unique(hallados),
    columnas = .sort_por_bytes(unique(posiciones_halladas)),
    alcance = list(
      n_candidatos_posibles = as.numeric(posibles),
      n_candidatos_evaluados = as.numeric(evaluados),
      n_candidatos_sin_comparar = as.numeric(max(0, posibles - evaluados)),
      max_candidatos = as.integer(max_candidatos),
      truncado = posibles > evaluados
    )
  )
}

.columnas_duplicadas <- function(datos, nombres) {
  .grupos_de_columnas_identicas(datos, seq_len(ncol(datos)), nombres)
}

# Las filas de `columnas_duplicadas` que forman cada grupo. El detector deja la
# clase en el atributo `grupo`; sin el -una tabla armada a mano- las filas de un
# grupo son las consecutivas con la misma primera columna, que es como las
# ordena el detector.
# Las posiciones en la tabla de las columnas de un grupo, la primera y despues
# las repetidas. Sin las que deja el detector -una tabla armada a mano-, por
# nombre, que con nombres repetidos da la primera de las que se llaman igual.
.posiciones_grupo_duplicadas <- function(duplicadas, filas, posiciones, columnas) {
  if (is.list(posiciones) && length(posiciones) == 2L &&
      length(posiciones[[1L]]) == nrow(duplicadas) &&
      length(posiciones[[2L]]) == nrow(duplicadas)) {
    return(as.integer(c(posiciones[[1L]][[filas[[1L]]]], posiciones[[2L]][filas])))
  }
  .indice_nombre(
    c(duplicadas$columna_1[[filas[[1L]]]], duplicadas$columna_2[filas]), columnas
  )
}

.nombres_repetidos_en_tabla <- function(columnas) {
  claves <- .nombres_para_operar(as.character(columnas))
  claves %in% claves[duplicated(claves)]
}

# Un nombre que, puesto suelto entre los ` = ` de la evidencia, no se lee como
# un nombre y uno solo: vacio, con espacios al borde, con un separador de la
# evidencia o de una lista de columnas (`=`, `;`, `,`), con comillas, o con algo
# que al publicarse se escapa.
.nombre_ambiguo_en_evidencia_duplicadas <- function(nombres) {
  nombres <- as.character(nombres)
  ambiguo <- is.na(nombres)
  presentes <- !ambiguo
  ambiguo[presentes] <- !nzchar(nombres[presentes]) |
    grepl("^[[:space:]]|[[:space:]]$|[=;,\"]", nombres[presentes],
          perl = TRUE, useBytes = TRUE)
  for (i in which(!ambiguo)) {
    ambiguo[[i]] <- isTRUE(tryCatch(
      .hay_escapes_al_publicar(nombres[[i]]), error = function(e) TRUE
    ))
  }
  ambiguo
}

.filas_por_grupo_duplicadas <- function(duplicadas, grupo = NULL) {
  if (is.null(grupo) || length(grupo) != nrow(duplicadas)) {
    primera <- .nombres_para_operar(duplicadas$columna_1)
    grupo <- cumsum(c(TRUE, primera[-1L] != primera[-length(primera)]))
  }
  unname(split(seq_len(nrow(duplicadas)), match(grupo, unique(grupo))))
}

.construir_hallazgos <- function(datos, resultados, columnas, duplicadas,
                                 umbral_alta_cardinalidad,
                                 umbral_faltantes_sospechoso,
                                 umbral_faltantes_error,
                                 umbral_patron_raro,
                                 umbral_patron_dominante,
                                 columnas_sin_ceros,
                                 columnas_no_negativas,
                                 n_filas_duplicadas,
                                 n_filas_en_grupos_duplicados,
                                 relaciones_orden = list(),
                                 relaciones_aritmeticas = list(),
                                 relaciones_funcionales = list(),
                                 normalizacion = NULL,
                                 detectar_casi_duplicados = TRUE,
                                 max_proporcion_grupo = 0.5,
                                 umbral_variante_rara = 0.05,
                                 min_asimetria_variante = 10,
                                 min_asimetria_general = 2,
                                 min_participacion_dominante = 0.5,
                                 detectar_variantes_equifrecuentes = FALSE,
                                 max_asimetria_equifrecuente = 2,
                                 max_trabajo = 2e10,
                                 max_largo_valor =
                                   .MAX_LARGO_VALOR_CASI_DUPLICADOS,
                                 hallazgos_dominio = list(),
                                 clave_declarada = NULL,
                                 evaluacion_clave = NULL,
                                 trazador_tiempos = NULL,
                                 nombres_texto = NULL,
                                 duplicadas_texto = NULL,
                                 grupo_duplicadas = NULL,
                                 posiciones_duplicadas = NULL,
                                 distinguir_mayusculas = TRUE,
                                 expandir = FALSE) {
  if (is.null(nombres_texto)) nombres_texto <- .marcar_utf8_textos(columnas)
  if (is.null(duplicadas_texto)) duplicadas_texto <- duplicadas
  if (is.null(grupo_duplicadas)) {
    grupo_duplicadas <- attr(duplicadas, "grupo", exact = TRUE)
  }
  if (is.null(posiciones_duplicadas)) {
    posiciones_duplicadas <- list(
      attr(duplicadas, "posicion_1", exact = TRUE),
      attr(duplicadas, "posicion_2", exact = TRUE)
    )
  }
  hallazgos_columnas <- .hallazgos_columnas(
    resultados, columnas, umbral_alta_cardinalidad,
    umbral_faltantes_sospechoso, umbral_faltantes_error,
    umbral_patron_raro, umbral_patron_dominante,
    columnas_sin_ceros, columnas_no_negativas, datos = datos,
    clave_declarada = clave_declarada,
    distinguir_mayusculas = distinguir_mayusculas, expandir = expandir
  )
  cobertura <- attr(hallazgos_columnas, "cobertura_diagnosticos", exact = TRUE)
  if (is.null(cobertura)) cobertura <- .cobertura_diagnosticos_vacia()
  hallazgos <- hallazgos_columnas
  hallazgos_vocabulario <- if (isTRUE(detectar_casi_duplicados)) {
    .medir_etapa_dbi(
      trazador_tiempos, "casi_duplicados_vocabulario",
      .hallazgos_casi_duplicados_vocabulario(
        datos, columnas, normalizacion, resultados = resultados,
        max_proporcion_grupo = max_proporcion_grupo,
        umbral_variante_rara = umbral_variante_rara,
        min_asimetria_variante = min_asimetria_variante,
        min_asimetria_general = min_asimetria_general,
        min_participacion_dominante = min_participacion_dominante,
        detectar_variantes_equifrecuentes = detectar_variantes_equifrecuentes,
        max_asimetria_equifrecuente = max_asimetria_equifrecuente,
        max_trabajo = max_trabajo,
        max_largo_valor = max_largo_valor
      )
    )
  } else {
    .registrar_etapa_dbi(
      trazador_tiempos, "casi_duplicados_vocabulario",
      estado = "no_solicitado"
    )
    list()
  }
  cobertura_vocabulario <- attr(
    hallazgos_vocabulario, "cobertura_diagnosticos", exact = TRUE
  )
  if (!is.null(cobertura_vocabulario) && nrow(cobertura_vocabulario)) {
    cobertura <- rbind(cobertura, cobertura_vocabulario)
  }
  if (length(hallazgos_vocabulario)) {
    hallazgos <- c(hallazgos, hallazgos_vocabulario)
  }
  # Una clave declarada responde dos preguntas distintas. Se publican por
  # separado para que el hallazgo y `meta$clave` compartan universo: los
  # ausentes impiden garantizar NOT NULL y las repeticiones se buscan solo
  # entre las filas con la clave completa.
  if (!is.null(evaluacion_clave) && !is.null(clave_declarada) &&
      length(clave_declarada) &&
      !anyNA(.indice_nombre(clave_declarada, names(datos))) &&
      nrow(datos)) {
    # El nombre entra a una FRASE, no a un campo que se cruce con los datos
    # -para eso estan `columna` y la traza, que lo guardan byte por byte-. Un
    # nombre sin marca que no es UTF-8 -`fread()` sobre un CSV latin-1- se pegaba
    # crudo junto al texto del paquete, que va marcado UTF-8, y `paste0()` marcaba
    # la frase entera: la `descripcion` decia ser UTF-8 con un byte `a0` suelto
    # adentro. Se rinde como lo muestra la consola, `ciudad\xa0`, igual que los
    # niveles de `clasificar_variables()`, y lo declarado `bytes` a su forma
    # imprimible; lo que ya es UTF-8 valido queda igual.
    clave_texto <- .marcar_utf8_textos(
      .publicar_sin_marca_ilegible(.texto_publicable(clave_declarada))
    )
    valores_clave <- .seleccionar_columnas(datos, clave_declarada)
    filas_con_ausentes <- .filas_clave_con_ausentes(valores_clave)
    nombre_clave <- if (length(clave_declarada) == 1L) {
      paste0("la columna `", clave_texto, "`")
    } else {
      paste0(
        "las columnas ",
        paste0("`", clave_texto, "`", collapse = ", ")
      )
    }
    if (identical(evaluacion_clave$ausencia_nulos$estado, "refutada") &&
        !is.null(filas_con_ausentes)) {
      indices_ausentes <- which(filas_con_ausentes)
      n_ausentes <- evaluacion_clave$ausencia_nulos$valores_ausentes
      n_filas_ausentes <- length(indices_ausentes)
      hallazgos[[length(hallazgos) + 1L]] <- .nuevo_hallazgo(
        NA_character_, "clave_con_ausentes", "error",
        paste0(
          "La clave declarada contiene valores ausentes: ", nombre_clave,
          if (length(clave_declarada) == 1L) {
            " no garantiza la restricci\u00f3n NOT NULL."
          } else {
            " no garantizan la restricci\u00f3n NOT NULL."
          }
        ),
        paste0(
          n_filas_ausentes, if (n_filas_ausentes == 1L) " fila" else " filas",
          " con al menos un valor ausente en la clave (", n_ausentes,
          if (n_ausentes == 1L) " valor ausente)" else " valores ausentes)"
        ),
        paste(
          "Completar los valores ausentes o revisar si la clave declarada",
          "es la adecuada."
        ),
        nrow(datos), n_filas_ausentes, "fila"
      )
    }
    if (identical(evaluacion_clave$unicidad$estado, "refutada") &&
        !is.null(filas_con_ausentes)) {
      indices_completas <- which(!filas_con_ausentes)
      duplicadas_completas <- .filas_duplicadas_base(
        valores_clave[indices_completas, , drop = FALSE]
      )
      if (!is.null(duplicadas_completas)) {
        colisionan <- duplicadas_completas$adelante |
          duplicadas_completas$atras
        indices_colision <- indices_completas[which(colisionan)]
        if (length(indices_colision)) {
          n_valores_repetidos <- nrow(unique(
            valores_clave[indices_colision, , drop = FALSE]
          ))
          hallazgos[[length(hallazgos) + 1L]] <- .nuevo_hallazgo(
            NA_character_, "clave_no_unica", "error",
            paste0(
              "La clave declarada no identifica filas \u00fanicas entre las ",
              "filas con la clave completa: ", nombre_clave,
              if (length(clave_declarada) == 1L) {
                " repite valores."
              } else {
                " repiten valores."
              }
            ),
            paste0(
              length(indices_colision),
              if (length(indices_colision) == 1L) " fila con la clave completa en " else
                " filas con la clave completa en ",
              n_valores_repetidos,
              if (n_valores_repetidos == 1L) {
                " valor repetido"
              } else {
                " valores repetidos"
              }
            ),
            paste(
              "Revisar si sobra una columna en la clave, si hay duplicados",
              "de carga o si la clave real es otra. La trazabilidad sigue",
              "localizando por ella, pero un valor puede se\u00f1alar m\u00e1s de una",
              "fila."
            ),
            length(indices_completas), length(indices_colision), "fila"
          )
        }
      }
    }
  }
  if (n_filas_duplicadas > 0L) {
    hallazgos[[length(hallazgos) + 1L]] <- .nuevo_hallazgo(
      NA_character_, "filas_duplicadas", "error",
      "La tabla contiene filas duplicadas exactas.",
      paste0(
        n_filas_en_grupos_duplicados,
        if (n_filas_en_grupos_duplicados == 1L) " fila en grupos duplicados (" else
          " filas en grupos duplicados (",
        n_filas_duplicadas,
        if (identical(as.numeric(n_filas_duplicadas), 1)) " excedente)" else " excedentes)"
      ),
      "Definir una clave y revisar la causa antes de eliminar duplicados.",
      nrow(datos), n_filas_en_grupos_duplicados, "fila"
    )
  }
  # Sin filas, dos columnas son triviamente iguales y la comparacion no tiene
  # contenido sobre el que apoyarse. Eso se declara en vez de afirmarse.
  if (nrow(datos) == 0L && ncol(datos) >= 2L) {
    cobertura <- rbind(cobertura, .nuevo_diagnostico_no_evaluado(
      "columnas_duplicadas", NA_character_,
      paste(
        "No se compararon las columnas entre s\u00ed porque la tabla no tiene",
        "filas: dos columnas vac\u00edas coinciden sin que eso sea evidencia."
      ),
      "Perfilar una tabla con al menos una fila para comparar contenidos."
    ))
  } else if (nrow(duplicadas)) {
    # Un hallazgo por GRUPO de columnas iguales, como `filas_duplicadas` por
    # sus filas: la igualdad es una equivalencia, y el grupo dice todo lo que
    # decian sus pares. Con uno por par, k columnas iguales eran
    # k (k - 1) / 2 hallazgos -499.500 con 1.000 columnas- y cada consumidor
    # pagaba por ellos: el plan proponia eliminar la misma columna varias
    # veces y fallaba al aplicarse, el informe desplazaba otros hallazgos fuera
    # de sus filas y planificar se estimaba en un dia. `columna` es la primera
    # del grupo en el orden de los datos, la que el plan conserva; la evidencia
    # nombra a todas, y `n_afectados` las cuenta a todas, como las filas en
    # grupos de `filas_duplicadas`. Con dos columnas la fila es la de siempre.
    filas_grupo <- .filas_por_grupo_duplicadas(duplicadas, grupo_duplicadas)
    primeras <- vapply(filas_grupo, function(f) f[[1L]], integer(1L))
    n_miembros <- lengths(filas_grupo) + 1L
    # El mismo `paste()` que armaba el par, para que con dos columnas el texto
    # salga con los mismos bytes y la misma marca. Salvo que algun nombre no se
    # pueda leer suelto entre los ` = `: ahi el grupo entero se cita, y un
    # nombre que se repite en la tabla lleva ademas su posicion. Sin eso,
    # `X = X` publicaba una igualdad sin decir de que columnas, y una columna
    # llamada `A = B` igual a `C` se leia como un grupo de tres.
    repetidos <- .nombres_repetidos_en_tabla(columnas)
    miembros_texto <- vapply(filas_grupo, function(f) {
      nombres_grupo <- c(
        duplicadas_texto$columna_1[[f[[1L]]]], duplicadas_texto$columna_2[f]
      )
      posiciones <- .posiciones_grupo_duplicadas(
        duplicadas, f, posiciones_duplicadas, columnas
      )
      repetido <- !is.na(posiciones) & repetidos[posiciones]
      repetido[is.na(repetido)] <- FALSE
      if (!any(repetido) &&
          !any(.nombre_ambiguo_en_evidencia_duplicadas(nombres_grupo))) {
        return(paste(nombres_grupo, collapse = " = "))
      }
      citados <- .citar_publicable(nombres_grupo)
      citados[repetido] <- paste0(
        citados[repetido], " (columna ", posiciones[repetido], ")"
      )
      paste(citados, collapse = " = ")
    }, character(1L))
    hallazgos[[length(hallazgos) + 1L]] <- .nuevo_hallazgo(
      duplicadas$columna_1[primeras], "columnas_duplicadas", "sospechoso",
      ifelse(
        n_miembros == 2L,
        "Dos columnas tienen el mismo contenido.",
        paste0(
          .formatear_numero_publicado(n_miembros),
          " columnas tienen el mismo contenido."
        )
      ),
      paste0(
        miembros_texto,
        "; comparadas sobre ", nrow(datos),
        if (nrow(datos) == 1L) " fila" else " filas"
      ),
      ifelse(
        n_miembros == 2L,
        "Confirmar si ambas columnas son necesarias o si existe redundancia.",
        "Confirmar si todas las columnas son necesarias o si existe redundancia."
      ),
      ncol(datos), n_miembros, "columna"
    )
  }
  nombres_problematicos <- .nombres_columnas_problematicos(nombres_texto)
  if (nrow(nombres_problematicos)) {
    # El original se cita con el citador del paquete: `encodeString()` escapa la
    # barra de su propio `\xNN` y un nombre declarado `bytes` salia `"caf\\xe9"`
    # mientras el mismo nombre sin marca salia `"caf\xe9"`.
    evidencia <- paste0(
      .citar_publicable(nombres_problematicos$original),
      " -> ",
      .comillas_sin_locale(nombres_problematicos$propuesto, quote = '"'),
      collapse = "; "
    )
    hay_codificacion_invalida <- any(nombres_problematicos$codificacion_invalida)
    hallazgos[[length(hallazgos) + 1L]] <- .nuevo_hallazgo(
      NA_character_, "nombres_columnas_problematicos", "sospechoso",
      if (hay_codificacion_invalida) {
        paste(
          "La tabla contiene nombres de columna no sint\u00e1cticos o duplicados",
          "y al menos uno tiene bytes cuya codificaci\u00f3n no se pudo establecer."
        )
      } else {
        "La tabla contiene nombres de columna no sint\u00e1cticos o duplicados."
      },
      evidencia,
      if (hay_codificacion_invalida) {
        paste(
          "Volver a leer la fuente declarando su codificaci\u00f3n, por ejemplo",
          "con `fileEncoding = \"ISO-8859-1\"`, o renombrar despu\u00e9s de",
          "confirmar los bytes. No se adivin\u00f3 el car\u00e1cter: el perfil s\u00f3lo us\u00f3",
          "una clave operativa UTF-8 y conserva el nombre original."
        )
      } else {
        "Renombrar las columnas con nombres sint\u00e1cticos, \u00fanicos y sin espacios al borde."
      },
      ncol(datos), nrow(nombres_problematicos), "columna"
    )
  }
  fechas_partidas <- .detectar_fecha_partida(datos, nombres_texto)
  if (length(fechas_partidas$hallados)) {
    # El conteo sale de las posiciones que el detector encontro, no de partir el
    # texto de la evidencia: ver el comentario en `.detectar_fecha_partida()`.
    columnas_partidas <- fechas_partidas$columnas
    hallazgos[[length(hallazgos) + 1L]] <- .nuevo_hallazgo(
      NA_character_, "fecha_partida_columnas", "sospechoso",
      "La tabla parece representar una fecha mediante columnas separadas de a\u00f1o, mes y d\u00eda.",
      paste(fechas_partidas$hallados, collapse = "; "),
      "Confirmar la sem\u00e1ntica y construir una fecha expl\u00edcita sin descartar las columnas de origen.",
      ncol(datos), length(columnas_partidas), "columna"
    )
  }
  if (isTRUE(fechas_partidas$alcance$truncado)) {
    cobertura <- rbind(cobertura, .nuevo_diagnostico_no_evaluado(
      "fecha_partida_columnas", NA_character_,
      paste0(
        "La b\u00fasqueda de fechas partidas compar\u00f3 ",
        fechas_partidas$alcance$n_candidatos_evaluados, " de ",
        fechas_partidas$alcance$n_candidatos_posibles,
        " combinaciones de columnas; quedaron ",
        fechas_partidas$alcance$n_candidatos_sin_comparar,
        " sin comparar por el presupuesto de ",
        fechas_partidas$alcance$max_candidatos, "."
      ),
      "Reducir las columnas candidatas, o solicitar una regla de fecha expl\u00edcita por nombre y rol.",
      # El tope interno que corto la busqueda, como la dependencia. Las
      # combinaciones que no se probaron pueden tener la fecha, aunque sean las
      # mismas en las dos entregas.
      dependencia = "max_candidatos_fecha_partida",
      corte = .corte_cobertura(decide = list(
        .alcance_corte("fecha_partida_columnas", si = c("falta", "cambia"))
      ))
    ))
  }
  if (length(relaciones_orden)) {
    hallazgos <- c(hallazgos, relaciones_orden)
  }
  if (length(relaciones_aritmeticas)) {
    hallazgos <- c(hallazgos, relaciones_aritmeticas)
  }
  if (length(relaciones_funcionales)) {
    hallazgos <- c(hallazgos, relaciones_funcionales)
  }
  if (length(hallazgos_dominio)) {
    # La lectura de la escala de 0 a 1 de una proporcion no repite las filas
    # que `escala_mixta` ya nombra en la misma columna (ver
    # `.dominio_una_voz()`).
    hallazgos <- c(hallazgos, .dominio_una_voz(hallazgos_dominio, hallazgos))
  }

  if (length(hallazgos)) {
    resultado <- do.call(rbind, hallazgos)
  } else {
    resultado <- .hallazgos_vacios()
  }
  resultado$severidad <- factor(
    resultado$severidad,
    levels = c("ok", "sospechoso", "error"), ordered = TRUE
  )
  rownames(resultado) <- NULL
  attr(resultado, "cobertura_diagnosticos") <- cobertura
  resultado
}
