#' @export
`[.deriva_perfil` <- function(x, ...) {
  resultado <- NextMethod("[")
  .conservar_atributos_objeto(resultado, x)
}

#' @export
rbind.deriva_perfil <- function(..., deparse.level = 1) {
  # Una deriva guardada antes de que existieran las columnas de universo no las
  # trae, y `rbind()` de base aborta con columnas distintas: se agregan en `NA`,
  # que es lo que dicen sobre esas filas -no se sabe de que filas salieron-.
  objetos <- lapply(list(...), .completar_universo_deriva)
  resultado <- do.call(
    .unir_con_marca_sin_proteger, c(objetos, list(deparse.level = deparse.level))
  )
  # Lo que no se comparo por la proteccion se declara en un atributo, y
  # `rbind()` conserva solo el del primer objeto: unir dos derivas callaba lo que
  # declaraba la segunda. Se unen los de todas, como la marca de proteccion.
  declarados <- Filter(
    function(x) inherits(x, "data.frame"),
    lapply(objetos, function(objeto) {
      attr(objeto, "campos_protegidos", exact = TRUE)
    })
  )
  if (length(declarados) && inherits(resultado, "data.frame")) {
    unidos <- do.call(rbind, declarados)
    unidos <- unidos[!duplicated(unidos), , drop = FALSE]
    rownames(unidos) <- NULL
    attr(resultado, "campos_protegidos") <- unidos
  }
  resultado
}

.deriva_perfil_vacia <- function() {
  resultado <- data.frame(
    columna = character(), aspecto = character(), cambio = character(),
    severidad = character(), valor_anterior = character(),
    valor_actual = character(), delta = numeric(),
    cambio_relativo = numeric(), significativo = logical(),
    fecha_anterior = as.POSIXct(character(), tz = "UTC"),
    fecha_actual = as.POSIXct(character(), tz = "UTC"),
    descripcion = character(), evidencia = character(),
    universo_anterior = character(), universo_actual = character(),
    stringsAsFactors = FALSE
  )
  resultado$severidad <- factor(
    resultado$severidad, levels = c("ok", "sospechoso", "error"),
    ordered = TRUE
  )
  class(resultado) <- c("deriva_perfil", "data.frame")
  resultado
}

.validar_perfil_deriva <- function(x, nombre) {
  if (!inherits(x, "perfil") || !inherits(x$columnas, "data.frame") ||
      !is.list(x$patrones) || !inherits(x$hallazgos, "data.frame") ||
      is.null(x$meta$fecha_hora)) {
    .detener(
      "`", nombre, "` debe ser un objeto producido por perfilar() o por ",
      "perfilar_dbi().", call. = FALSE
    )
  }
  x
}

# Las columnas que dicen de que filas sale la cifra de cada lado. Viajan en las
# filas y no en un atributo por la misma razon que la configuracion del
# historico: un atributo no sobrevive a `write.csv()`.
.CAMPOS_UNIVERSO_DERIVA <- c("universo_anterior", "universo_actual")

.completar_universo_deriva <- function(x) {
  if (!inherits(x, "data.frame")) return(x)
  for (campo in setdiff(.CAMPOS_UNIVERSO_DERIVA, names(x))) {
    x[[campo]] <- rep(NA_character_, nrow(x))
  }
  x
}

.mapa_columnas_perfil <- function(perfil) {
  nombres <- as.character(perfil$columnas$columna)
  nombres[is.na(nombres) | !nzchar(nombres)] <- "<sin_nombre>"
  data.frame(
    clave = .nombres_unicos(.nombres_para_operar(nombres)), original = nombres,
    indice = seq_along(nombres), stringsAsFactors = FALSE
  )
}

.distinto_deriva <- function(a, b) {
  if (length(a) != 1L || length(b) != 1L) return(TRUE)
  if (is.na(a) && is.na(b)) return(FALSE)
  if (is.na(a) || is.na(b)) return(TRUE)
  !isTRUE(all.equal(a, b, check.attributes = FALSE))
}

# Un numero publicado en la deriva no puede depender de como imprime la sesion
# ni juntar dos valores distintos, y `format(x, digits = 8)` hacia las dos cosas.
# Con `scipen = 0` el rango [210000000011, 210000001000] salia `[2.1e+11,
# 2.1e+11]` -dos extremos distintos impresos iguales-, otro salia `[1e+06,
# 1040000]` -dos notaciones en el mismo rango-, y con `scipen = 100` los mismos
# perfiles se publicaban con todas sus cifras. Se escribe con la forma mas corta
# que vuelve al valor, la de `.texto_identidad()`: un entero con todas sus
# cifras, una fraccion con 15, 16 o 17. No mira `scipen` ni `digits`.
# La marca decimal SI sigue a `OutDec`: mostrar `3,5` a quien pidio coma es una
# decision del paquete, y la evidencia de la deriva ya
# la respeta con `.formatear_decimal_publicado()`. Un objeto con las dos marcas
# es peor que cualquiera de las dos.
.texto_numero_deriva <- function(x) {
  texto <- .texto_identidad(x)
  marca <- getOption("OutDec", ".")
  if (!identical(marca, ".")) texto <- gsub(".", marca, texto, fixed = TRUE)
  texto
}

# El separador de los extremos no puede chocar con la marca decimal: con
# `OutDec = ","` el rango de 1,5 a 3 se publicaba `[1,5, 3]`, que se lee de dos
# maneras. Con coma decimal los extremos se separan con punto y coma, que es como
# se escriben los intervalos en esa notacion.
#
# La coma no viene solo de `OutDec`: con `LC_NUMERIC` en coma la escritura
# publicada -`format()`, el `sprintf()` de C- ya la trae aunque `OutDec` sea
# punto, y `detectar_relaciones()` publicaba `[0,125, 0,75]`. Se
# mira tambien el texto de los extremos: el separador es "; " si alguno lleva
# coma. Quien publica varios rangos juntos pasa el separador de todos.
.separador_rango_deriva <- function(textos) {
  coma <- !identical(getOption("OutDec", "."), ".") ||
    any(grepl(",", textos, fixed = TRUE, useBytes = TRUE))
  if (coma) "; " else ", "
}

.texto_rango_deriva <- function(minimo, maximo,
                                separador = .separador_rango_deriva(
                                  c(minimo, maximo)
                                )) {
  paste0("[", minimo, separador, maximo, "]")
}

.texto_deriva <- function(x) {
  if (!length(x) || is.na(x)) return(NA_character_)
  if (is.numeric(x)) return(.texto_numero_deriva(x))
  texto <- as.character(x)
  # Una diferencia que el canal no muestra es una diferencia que el lector no
  # puede ver. Recortar espacios cambia el patron de `a+\a+9\a+9a ` a
  # `a+\a+9\a+9a`, y la deriva informaba seis cambios con severidad `error`
  # cuyos `valor_anterior` y `valor_actual` se imprimian IDENTICOS: el espacio
  # final no se ve. Se cita el valor solo cuando hace falta -espacio al borde,
  # cadena vacia, o algo que haya que escapar-, para que la diferencia se vea
  # sin agregar ruido al resto.
  # Los dos motivos para citar son distintos y no se pueden mezclar. Si hay algo
  # que escapar, se rinde con el renderizador del paquete. Si lo unico que pasa
  # es que el valor tiene un espacio al borde o esta vacio, se lo encierra entre
  # comillas TAL CUAL: pasarlo por `encodeString()` duplicaria las barras del
  # propio patron y la fila citada dejaria de casar con la que no lo esta.
  if (.hay_escapes_al_publicar(texto)) return(.citar_publicable(texto))
  if (!nzchar(texto) || !identical(texto, trimws(texto))) {
    return(paste0('"', texto, '"'))
  }
  texto
}

# Los hallazgos que salen de los patrones de formato: el patron raro, y el
# texto truncado, que pliega los valores con las mismas opciones de patron.
.HALLAZGOS_DE_LOS_PATRONES_DERIVA <- c("patron_raro", "texto_truncado")

# Como entra cada argumento de `perfilar()` en `comparar_perfiles()`. La lista
# es de TODOS los argumentos, y una prueba exige que coincida con
# `formals(perfilar)`: un argumento nuevo que habilite un hallazgo o mueva una
# vara no puede quedar afuera en silencio, que es como quedaron
# `casi_duplicados_vocabulario` y `ausencia_estructural` -un hallazgo
# `resuelto, ok` con los mismos datos- y los umbrales de las relaciones entre
# columnas -hallazgos que aparecian sin fila de configuracion-. Las clases:
#
# * `habilita`: el argumento decide SI corre un diagnostico. Si el perfil nuevo
#   lo apago o retiro la declaracion, sus hallazgos del anterior se publican
#   `no_evaluado` y no `resuelto`; `forma` y `meta` dicen como leerlo (ver
#   `.declinados_por_declaracion_retirada()`).
# * `vara`: cambia si un hallazgo se emite o con que severidad; un cambio se
#   declara en la fila `configuracion_umbrales` (`.configuracion_umbrales_perfil()`).
#   Una declaracion puede ser las dos cosas (`columnas_sin_ceros`).
# * `politica`: tiene su propia fila, `fila`, y `condiciona` dice que hallazgos
#   decide: si esa fila se publica, lo que dice de ellos un perfil y no el otro
#   no se afirma (ver `.politicas_que_condicionan_deriva()`). `"todos"` cuando
#   la politica redefine que es un valor, una ausencia o el universo de una
#   columna, que es de donde leen casi todos los diagnosticos de esa columna;
#   `alcance` dice en cuales columnas puede actuar (`.alcance_politica_deriva()`):
#   las que entraron, salieron o cambiaron de declaracion, o aquellas donde
#   puede estar un valor que las dos listas tratan distinto. `excepto` son los
#   tipos que, medidos, no decide en esas columnas, y `condiciona_en_la_tabla`
#   los que decide en cualquier columna. Fuera de esos, un hallazgo de la
#   tabla -sin columna- no lo decide ninguna: medido moviendo cada una sobre
#   cinco tablas fijas, ninguna cambio uno.
#   Si varios argumentos escriben la misma fila, cuenta cada uno solo si su
#   valor en `meta` (`meta`, o el campo con su nombre) no es el mismo.
# * `limite`: acota el trabajo de un diagnostico; si lo corta, el perfil lo
#   declara en `cobertura_diagnosticos` y el hallazgo sale `no_evaluado` por esa
#   via (`.diagnosticos_declinados_deriva()`).
# * `sin_hallazgo`: no cambia `perfil$hallazgos` -sus resultados viven en otra
#   tabla, acotan la evidencia o solo avisan-.
# * `identidad`: los datos, su nombre y la fecha.
#
# Que la lista coincida con los argumentos no alcanza: `duplicados_aproximados`
# estaba en ella con la clase equivocada. Una prueba perfila un dato fijo con
# cada argumento movido y exige que la clase explique lo que cambia: un
# `sin_hallazgo` no cambia ningun hallazgo, y ningun `resuelto` sale sin una
# fila de configuracion que lo explique (test-O164).
#
# Una fila de configuracion que avisa no alcanza para afirmar los hallazgos que
# la politica decide. Medido sobre los mismos datos: con `normalizar = FALSE`,
# `casi_duplicados_vocabulario` salia `resuelto, ok` debajo de una fila que
# decia "un hallazgo que desaparece al apagarla no es una mejora"; con
# `distinguir_mayusculas = FALSE`, `patron_raro` salia `resuelto` debajo de
# "sus patrones no se comparan"; y declarar un centinela, un dominio, una
# cadena de ausencia, una columna opcional o una regla de aplicabilidad hacia
# aparecer, resolverse o agravarse hallazgos sin que cambiara un dato.
.ARGUMENTOS_PERFIL_DERIVA <- list(
  datos = list(clase = "identidad"),
  nombre = list(clase = "identidad"),
  fecha = list(clase = "identidad"),
  # Los patrones se forman con estos argumentos, y de ellos salen el patron
  # raro y el texto truncado (que pliega sus valores con las mismas opciones).
  # La muestra y sus topes solo deciden que filas se leen: lo que una lectura
  # que muestreo no puede probar lo decide la regla de la lectura
  # (`.otra_lectura_lo_habria_visto()`), no esta.
  muestra = list(
    clase = "politica", fila = "configuracion_patrones",
    condiciona = character()
  ),
  # Recorta los patrones que se muestran, no los que se buscan: medido sobre
  # cuatro tablas fijas, no cambia ningun hallazgo.
  max_patrones = list(
    clase = "politica", fila = "configuracion_patrones",
    condiciona = character()
  ),
  distinguir_mayusculas = list(
    clase = "politica", fila = "configuracion_patrones",
    condiciona = .HALLAZGOS_DE_LOS_PATRONES_DERIVA
  ),
  expandir = list(
    clase = "politica", fila = "configuracion_patrones",
    condiciona = .HALLAZGOS_DE_LOS_PATRONES_DERIVA
  ),
  umbral_faltantes_sospechoso = list(clase = "vara", meta = "umbral_faltantes_sospechoso"),
  umbral_faltantes_error = list(clase = "vara", meta = "umbral_faltantes_error"),
  umbral_alta_cardinalidad = list(clase = "vara", meta = "umbral_alta_cardinalidad"),
  umbral_patron_dominante = list(clase = "vara", meta = "umbral_patron_dominante"),
  umbral_patron_raro = list(clase = "vara", meta = "umbral_patron_raro"),
  columnas_sin_ceros = list(
    clase = c("vara", "habilita"), meta = "columnas_sin_ceros",
    forma = "columnas", hallazgos = "ceros_no_permitidos"
  ),
  columnas_no_negativas = list(
    clase = c("vara", "habilita"), meta = "columnas_no_negativas",
    forma = "columnas", hallazgos = "negativos_no_permitidos"
  ),
  # La regla de dominio de una columna decide sus hallazgos de dominio (los de
  # `.TIPOS_HALLAZGO_DOMINIO`, que una prueba exige iguales a estos).
  dominios = list(
    clase = "politica", fila = "configuracion_dominios",
    condiciona = c("valor_fuera_dominio", "fecha_futura", "fecha_centinela"),
    alcance = "dominios"
  ),
  columnas_codigo = list(clase = "vara", meta = "columnas_codigo"),
  clave = list(
    clase = "habilita", meta = "declaracion_clave", forma = "tabla",
    hallazgos = c("clave_no_unica", "clave_con_ausentes")
  ),
  # Una columna opcional es la de universo aplicable en sus celdas presentes:
  # cambia lo que se cuenta sobre las filas -los faltantes, la constancia, los
  # disfrazados, las ausencias que se explican-, no lo que se mide sobre los
  # valores. Medido sobre dieciseis tablas, cada columna con faltantes
  # declarada o no: los tipos de `excepto` aparecieron en la columna y ninguno
  # cambio. Y la ausencia conjunta de las OTRAS columnas cambia, porque la
  # opcional sale del grupo (`condiciona_en_la_tabla`).
  columnas_opcionales = list(
    clase = "politica", fila = "configuracion_columnas_opcionales",
    condiciona = "todos", alcance = "opcionales",
    excepto = c(
      "alta_cardinalidad", "casi_duplicados_vocabulario", "desviacion_benford",
      "fecha_futura", "mayusculas_inconsistentes", "outliers", "patron_raro",
      "posible_identificador", "tipo_declarado_distinto"
    ),
    condiciona_en_la_tabla = "faltantes_conjuntos"
  ),
  # Tambien habilita: un valor presente fuera del universo declarado es el
  # hallazgo `valor_fuera_de_aplicabilidad`, que sin la declaracion no se busca.
  aplicabilidad = list(
    clase = c("politica", "habilita"), fila = "configuracion_aplicabilidad",
    meta = "declaracion_aplicabilidad", forma = "columnas",
    hallazgos = "valor_fuera_de_aplicabilidad",
    condiciona = "todos", alcance = "aplicabilidad",
    condiciona_en_la_tabla = "faltantes_conjuntos"
  ),
  ausencia_estructural = list(
    clase = "habilita", meta = "ausencia_estructural", forma = "interruptor",
    hallazgos = c(
      "posible_ausencia_estructural", "faltantes_conjuntos",
      "ausencia_dependiente", "filas_vacias"
    )
  ),
  # La ausencia declarada se lee como `NA` en todo el perfil: cuando la
  # declaracion alcanza celdas, decide todo lo que lee la tabla, tambien los
  # hallazgos de la tabla entera (una fila cuyas celdas son todas declaradas es
  # una fila vacia; una clave con una celda declarada tiene ausentes) y los
  # aspectos de las columnas alcanzadas que leen sus valores (`lee_la_mascara`,
  # ver `.ASPECTOS_LEEN_LA_MASCARA_DERIVA`).
  sentinelas_numericos = list(
    clase = "politica", fila = "configuracion_sentinelas_numericos",
    condiciona = "todos", alcance = "sentinelas",
    condiciona_en_la_tabla = "todos", en_la_tabla_con_disfrazados = TRUE,
    lee_la_mascara = TRUE
  ),
  cadenas_ausencia = list(
    clase = "politica", fila = "configuracion_cadenas_ausencia",
    condiciona = "todos", alcance = "cadenas",
    condiciona_en_la_tabla = "todos", en_la_tabla_con_disfrazados = TRUE,
    lee_la_mascara = TRUE
  ),
  # Las fechas declaradas como centinela cambian que se acusa: su propia fila.
  # Los periodos y el resumen de fechas viven en sus tablas, no en `hallazgos`.
  centinelas_fecha = list(
    clase = "politica", fila = "configuracion_centinelas_fecha",
    condiciona = "todos", alcance = "centinelas_fecha"
  ),
  periodos = list(clase = "sin_hallazgo"),
  resumen_fechas = list(clase = "sin_hallazgo"),
  # Desde que una dependencia casi exacta es el hallazgo
  # `relacion_funcional_columnas`, apagar la busqueda o mover sus umbrales
  # cambia los hallazgos: apagada, una dependencia rota salia `resuelto, ok`
  # con los mismos datos. Los topes de trabajo acotan y lo declaran en
  # `cobertura_diagnosticos` (`dependencias_funcionales`).
  analizar_dependencias = list(
    clase = "habilita", meta = "analizar_dependencias", forma = "interruptor",
    hallazgos = "relacion_funcional_columnas"
  ),
  umbral_dependencia = list(clase = "vara", meta = "umbral_dependencia"),
  umbral_casi_clave_dependencia = list(
    clase = "vara", meta = "umbral_casi_clave_dependencia"
  ),
  max_columnas_dependencias = list(clase = "limite"),
  datos_personales_permitidos = list(clase = "vara", meta = "datos_personales_permitidos"),
  # La proteccion tapa valores en la evidencia, pero no cambia que hallazgos
  # se emiten (medido moviendola sobre cuatro tablas fijas); lo que habilita
  # `columnas_personales` lo dice su declaracion.
  proteger_datos_personales = list(
    clase = "politica", fila = "configuracion_proteccion",
    condiciona = character()
  ),
  columnas_personales = list(
    clase = c("politica", "habilita"), fila = "proteccion",
    meta = "columnas_personales_declaradas", forma = "columnas",
    hallazgos = "dato_personal_posible", condiciona = character()
  ),
  validadores_personales = list(clase = "vara", meta = "validadores_personales"),
  umbral_documento_verificado = list(clase = "vara", meta = "umbral_documento_verificado"),
  muestra_validadores = list(clase = "vara", meta = "muestra_validadores"),
  # Se clasificaba `sin_hallazgo` y produce hallazgos: apagarlo publicaba un
  # par de columnas duplicado como `resuelto, ok` con los mismos datos. No viaja
  # en `meta`: lo que corrio queda
  # en `perfil$duplicados_aproximados` (ver `.duplicados_evaluados_perfil()`).
  duplicados_aproximados = list(
    clase = c("habilita", "politica"), forma = "duplicados",
    fila = "configuracion_duplicados_aproximados",
    hallazgos = c(
      "duplicados_exactos_columnas", "duplicados_exactos_normalizados",
      "duplicados_aproximados"
    ),
    # Lo que decide cada parametro que la fila compara, medido sobre los
    # mismos datos: el umbral, el metodo y `p` deciden que pares son
    # parecidos, no si dos valores son iguales; el largo maximo decide que
    # valores entran, tambien a los iguales.
    condiciona = "duplicados_aproximados",
    condiciona_por_parametro = list(
      metodo = "duplicados_aproximados", umbral = "duplicados_aproximados",
      p = "duplicados_aproximados",
      max_largo_valor = c(
        "duplicados_exactos_columnas", "duplicados_exactos_normalizados",
        "duplicados_aproximados"
      )
    )
  ),
  # Decide que valores son el mismo para el vocabulario y para los duplicados
  # aproximados, que la heredan (`.hallazgos_casi_duplicados_vocabulario()`,
  # `.detectar_duplicados_aproximados()`). Dos valores guardados iguales son
  # iguales con cualquier normalizacion: no decide `duplicados_exactos_columnas`
  # (medido). Puede declararse por columna, y rige donde cambio la que se usa.
  normalizar = list(
    clase = "politica", fila = "configuracion_normalizacion",
    meta = "normalizacion", alcance = "normalizacion",
    condiciona = c(
      "casi_duplicados_vocabulario", "variantes_equifrecuentes_vocabulario",
      "duplicados_aproximados", "duplicados_exactos_normalizados"
    )
  ),
  max_filas_hallazgo = list(clase = "sin_hallazgo"),
  umbral_orden_columnas = list(clase = "vara", meta = "umbral_orden_columnas"),
  max_columnas_orden = list(clase = "vara", meta = "max_columnas_orden"),
  umbral_solapamiento_orden = list(clase = "vara", meta = "umbral_solapamiento_orden"),
  umbral_aritmetica = list(clase = "vara", meta = "umbral_aritmetica"),
  min_filas_aritmetica = list(clase = "vara", meta = "min_filas_aritmetica"),
  tolerancia_aritmetica = list(clase = "vara", meta = "tolerancia_aritmetica"),
  max_columnas_aritmetica = list(clase = "vara", meta = "max_columnas_aritmetica"),
  casi_duplicados_vocabulario = list(
    clase = "habilita", meta = "casi_duplicados_vocabulario",
    forma = "interruptor", hallazgos = "casi_duplicados_vocabulario"
  ),
  max_proporcion_grupo_vocabulario = list(clase = "limite"),
  umbral_variante_rara_vocabulario = list(clase = "vara", meta = "umbral_variante_rara_vocabulario"),
  min_asimetria_vocabulario_corto = list(clase = "vara", meta = "min_asimetria_vocabulario_corto"),
  min_asimetria_vocabulario = list(clase = "vara", meta = "min_asimetria_vocabulario"),
  min_participacion_dominante_vocabulario_corto = list(
    clase = "vara", meta = "min_participacion_dominante_vocabulario_corto"
  ),
  variantes_equifrecuentes_vocabulario = list(
    clase = "habilita", meta = "variantes_equifrecuentes_vocabulario",
    forma = "interruptor", hallazgos = "variantes_equifrecuentes_vocabulario"
  ),
  max_asimetria_equifrecuente_vocabulario = list(
    clase = "vara", meta = "max_asimetria_equifrecuente_vocabulario"
  ),
  max_comparaciones_dependencias = list(clase = "limite"),
  max_trabajo_vocabulario = list(clase = "limite"),
  max_trabajo_dependencias = list(clase = "limite"),
  max_largo_valor_vocabulario = list(clase = "limite"),
  max_celdas_muestra = list(
    clase = "politica", fila = "configuracion_patrones",
    condiciona = character()
  ),
  max_bytes_muestra = list(
    clase = "politica", fila = "configuracion_patrones",
    condiciona = character()
  ),
  avisar_costo_tabla_ancha = list(clase = "sin_hallazgo"),
  umbral_celdas_aviso_tabla_ancha = list(clase = "sin_hallazgo")
)

# Los campos de `meta` de los argumentos de una clase, en el orden de la lista.
.argumentos_perfil_deriva_de_clase <- function(clase) {
  elegidos <- Filter(
    function(x) clase %in% x$clase && !is.null(x$meta),
    .ARGUMENTOS_PERFIL_DERIVA
  )
  unname(vapply(elegidos, function(x) x$meta, character(1L)))
}

# Lo declarado, no lo que resulto: los topes de la muestra deciden que filas se
# miran igual que `muestra`, pero cuantas filas entraron depende de los datos.
# Con la muestra efectiva en la fila, una tabla de 100.000 filas contra la misma
# con una mas -entera de un lado, muestreada del otro- y una tabla cuyo tope de
# bytes recorta distinto en cada entrega declaraban las corridas no comparables,
# y un patron nuevo desaparecia de la deriva. La 0.1.2 los comparaba. Todas las
# versiones publicadas guardan los siete campos en `meta`.
.configuracion_patrones_perfil <- function(perfil) {
  campos <- c(
    "muestra", "max_celdas_muestra", "max_bytes_muestra", "max_patrones",
    "distinguir_mayusculas", "expandir", "umbral_patron_raro"
  )
  if (!all(campos %in% names(perfil$meta))) return(NULL)
  perfil$meta[campos]
}

# La normalizacion es la cuarta politica que redefine lo que se mide, y la
# unica que no se declaraba. Medido: con los MISMOS datos y `normalizar = FALSE`
# desaparece `casi_duplicados_vocabulario`, y la deriva informaba "Un hallazgo
# del perfil anterior ya no esta presente" con severidad `ok`. En monitoreo,
# apagar la normalizacion se leia como "los datos mejoraron". El `meta` guardaba
# la politica y la comparacion no la miraba.
# Las varas que deciden si un hallazgo se emite y con que severidad. Se comparan
# como CONJUNTO y en una sola fila: seis filas separadas serian ruido, y lo que
# el lector necesita saber es que la vara cambio, no cual de los seis umbrales.
.proteccion_declarada_perfil <- function(perfil) {
  # `perfilar()` declara su politica en `meta$proteger_datos_personales`. La via
  # DBI usa `meta$proteccion_personal$aplicada`, asi que se miran las dos y se
  # devuelve NA cuando ninguna esta: sin declaracion no se afirma nada.
  if (!is.list(perfil)) return(NA)
  meta <- perfil$meta
  if (!is.null(meta$proteger_datos_personales)) {
    valor <- meta$proteger_datos_personales[[1L]]
    if (is.logical(valor) && !is.na(valor)) return(valor)
  }
  aplicada <- meta$proteccion_personal$aplicada
  if (length(aplicada) == 1L && is.logical(aplicada) && !is.na(aplicada)) {
    return(aplicada)
  }
  NA
}

.configuracion_umbrales_perfil <- function(perfil) {
  # Las varas son las de `.ARGUMENTOS_PERFIL_DERIVA` con clase `vara`, en su
  # orden: las seis del principio y `columnas_codigo`, y tambien las de las
  # relaciones entre columnas, el vocabulario y los datos personales, que
  # cambiaban hallazgos y severidades sin esta fila.
  campos <- .argumentos_perfil_deriva_de_clase("vara")
  presentes <- intersect(campos, names(perfil$meta))
  if (!length(presentes)) return(NULL)
  # Un perfil que no trae `columnas_codigo` -guardado antes de que el argumento
  # existiera- no declaraba ningun codigo. Se la cuenta como "ninguna",
  # en su lugar de la lista, para que comparar contra un perfil viejo no
  # publique un cambio de vara que no hubo.
  presentes <- intersect(campos, c(presentes, "columnas_codigo"))
  valores <- lapply(presentes, function(campo) {
    valor <- perfil$meta[[campo]]
    if (is.null(valor) || !length(valor)) "ninguna"
    else {
      texto <- as.character(valor)
      texto <- texto[!duplicated(.clave_bytes(texto))]
      paste(.clave_bytes(.ordenar_por_bytes(texto)), collapse = "/")
    }
  })
  stats::setNames(unlist(valores, use.names = FALSE), presentes)
}

# La normalizacion general y la de cada columna que declara la suya
# (`normalizar = list(ciudad = FALSE)`). Se miraba solo la general, y apagarla
# en una columna no publicaba la fila: `casi_duplicados_vocabulario` de esa
# columna salia `resuelto, ok` con los mismos datos.
.configuracion_normalizacion_perfil <- function(perfil) {
  if (!"normalizacion" %in% names(perfil$meta)) return(NULL)
  por_columna <- perfil$meta$normalizacion$por_columna
  por_columna <- if (is.list(por_columna) && length(por_columna) &&
                     !is.null(names(por_columna))) {
    nombres <- .clave_bytes(names(por_columna))
    orden <- .orden_por_bytes(nombres)
    stats::setNames(lapply(por_columna[orden], .normalizacion_canonica_deriva),
                    nombres[orden])
  } else list()
  list(general = .normalizacion_canonica_deriva(perfil$meta$normalizacion$general),
       por_columna = por_columna)
}

# Las politicas son CONJUNTOS: el orden en que se escriben es un artefacto de
# la declaracion. Sin ordenar, `normalizacion(proteger = c("n", "u"))` contra
# `normalizacion(proteger = c("u", "n"))` producia una fila
# "modificado / error" cuyo valor anterior y actual eran IDENTICOS: la fila se
# contradecia sola. Es la misma regla que el paquete ya fija para los pesos de
# `agregar()`: la misma declaracion escrita en otro orden da el mismo numero.
.normalizacion_canonica_deriva <- function(x) {
  if (is.list(x) && !is.null(x$proteger)) {
    proteger <- as.character(x$proteger)
    proteger <- proteger[!duplicated(.clave_bytes(proteger))]
    x$proteger <- .clave_bytes(.ordenar_por_bytes(proteger))
  }
  x
}

# Si dos politicas registradas en `meta` son la misma. Una lista con nombres
# se compara por sus nombres -como la aplica el perfil, con la clave de
# `.nombres_para_operar()`- y no por posicion: `all.equal()` sin atributos
# ignora los nombres, y `normalizar = list(ciudad = FALSE)` contra
# `list(estado = FALSE)`, o un dominio declarado en `a` contra el mismo en `b`,
# daban la misma politica: no se publicaba la fila y la comparacion afirmaba
# hallazgos de las dos columnas con los mismos datos. Dos vacios son el mismo.
.misma_politica_deriva <- function(a, b) {
  if (!length(a) && !length(b)) return(TRUE)
  if (is.list(a) || is.list(b)) {
    if (!is.list(a) || !is.list(b) || length(a) != length(b)) return(FALSE)
    nombres_a <- names(a)
    nombres_b <- names(b)
    if (!is.null(nombres_a) || !is.null(nombres_b)) {
      if (is.null(nombres_a) || is.null(nombres_b)) return(FALSE)
      claves_a <- .nombres_para_operar(nombres_a)
      claves_b <- .nombres_para_operar(nombres_b)
      if (anyDuplicated(claves_a) || anyDuplicated(claves_b)) {
        if (!identical(claves_a, claves_b)) return(FALSE)
      } else {
        lugar <- match(claves_a, claves_b)
        if (anyNA(lugar)) return(FALSE)
        b <- b[lugar]
      }
    }
    for (i in seq_along(a)) {
      if (!.misma_politica_deriva(a[[i]], b[[i]])) return(FALSE)
    }
    return(TRUE)
  }
  isTRUE(all.equal(a, b, check.attributes = FALSE))
}

.configuracion_aplicabilidad_perfil <- function(perfil) {
  if (!"declaracion_aplicabilidad" %in% names(perfil$meta)) return(NULL)
  valores <- as.character(perfil$meta$declaracion_aplicabilidad)
  valores <- valores[!duplicated(.clave_bytes(valores))]
  .clave_bytes(.ordenar_por_bytes(valores))
}

# `columnas_opcionales` redefine el universo de completitud de una columna -sus
# celdas presentes- igual que `aplicabilidad` redefine el aplicable, y el perfil
# la registra en `meta$columnas_opcionales`. La comparacion no
# la leia: el mismo dato perfilado sin y con la declaracion -la que el paquete
# recomienda en `posible_ausencia_estructural`- salia `faltantes 0,54 -> 0 ok`, y
# al retirarla `0 -> 0,54 error` con `hallazgo faltantes aparecido`, un deterioro
# que no ocurrio, sin la fila de configuracion que si tenia `aplicabilidad`.
# Un perfil que no trae ese campo -guardado antes de que se registrara- no dice
# si la declaro: ahi no se sabe, y no se compara, como con `aplicabilidad`.
.configuracion_opcionales_perfil <- function(perfil) {
  if (!"columnas_opcionales" %in% names(perfil$meta)) return(NULL)
  valores <- as.character(perfil$meta$columnas_opcionales)
  valores <- valores[!is.na(valores)]
  valores <- valores[!duplicated(.clave_bytes(valores))]
  .clave_bytes(.ordenar_por_bytes(valores))
}

.configuracion_dominios_perfil <- function(perfil) {
  if (!"dominios" %in% names(perfil$meta)) return(NULL)
  dominios <- perfil$meta[["dominios"]]
  # Las cuentas de la lectura de la escala de 0 a 1 son una medicion de los
  # datos, no una politica: cambian con los valores y no son configuracion.
  if (is.list(dominios)) {
    dominios[["escala_unitaria"]] <- NULL
    dominios[["lectura_escala_unitaria"]] <- NULL
  }
  dominios
}

.texto_dominios_deriva <- function(x) {
  if (is.null(x)) return("no_registrado")
  if (!is.list(x)) return(as.character(x))
  regla <- function(valor) {
    if (isFALSE(valor)) return("apagado")
    if (!is.list(valor)) return(as.character(valor))
    partes <- c(
      if (!is.null(valor$minimo)) paste0("minimo=", valor$minimo),
      if (!is.null(valor$maximo)) paste0("maximo=", valor$maximo),
      if (!is.null(valor$no_futuras)) paste0("no_futuras=", valor$no_futuras),
      if (length(valor$centinelas)) paste0(
        "centinelas=", paste(valor$centinelas, collapse = ",")
      ),
      if (!is.null(valor$tipo_dominio)) paste0("tipo=", valor$tipo_dominio),
      if (!is.null(valor$fuente)) paste0("fuente=", valor$fuente)
    )
    paste(partes, collapse = ",")
  }
  declarados <- x$declarados
  inferidos <- x$inferidos
  partes <- paste0("inferir=", isTRUE(x$inferir))
  if (length(declarados)) {
    partes <- c(partes, paste0(
      "declarado:", names(declarados), "=",
      vapply(declarados, regla, character(1L))
    ))
  }
  if (length(inferidos)) {
    partes <- c(partes, paste0(
      "inferido:", names(inferidos), "=",
      vapply(inferidos, regla, character(1L))
    ))
  }
  paste(partes, collapse = "; ")
}

# Una lista de la configuracion como la publican las filas `configuracion_*`:
# sus elementos separados por `; `, y "ninguna" si esta vacia. Una lista vacia
# es una politica declarada -`sentinelas_numericos = numeric(0)` apaga los
# centinelas-, y los centinelas la publicaban como texto vacio: la fila decia
# `modificado` sin decir a que. Las cuatro politicas que son listas la escriben
# con esta funcion.
.texto_lista_configuracion_deriva <- function(x) {
  if (!length(x)) return("ninguna")
  paste(unlist(x), collapse = "; ")
}

.configuracion_sentinelas_perfil <- function(perfil) {
  if (!"sentinelas_numericos" %in% names(perfil$meta)) return(NULL)
  # Un conjunto, no una secuencia: `c(999, -9)` y `c(-9, 999)` son la misma
  # politica y se declaraban como un cambio de vara con severidad `error`, que
  # es justo la fila que una serie de calidad lee como transicion de politica.
  # Los NA del enmascarado se conservan para que la guarda de politica oculta
  # los siga viendo.
  valores <- perfil$meta$sentinelas_numericos
  if (is.null(valores) || all(is.na(valores))) return(valores)
  .sort_por_bytes(unique(valores), na.last = TRUE)
}

# Un extremo exacto es un entero escrito en decimal y nada mas: es lo que el
# perfil conserva en `minimo_exacto` y `maximo_exacto` cuando el valor no entra
# en un doble. Se normaliza -sin `+` ni ceros a la izquierda- para que la
# igualdad sea la de los valores y no la de su escritura.
.extremo_exacto_deriva <- function(fila, campo) {
  if (!campo %in% names(fila)) return(NA_character_)
  valor <- fila[[campo]][[1L]]
  if (length(valor) != 1L || is.na(valor)) return(NA_character_)
  texto <- trimws(as.character(valor))
  if (!grepl("^[+-]?[0-9]+$", texto)) return(NA_character_)
  negativo <- startsWith(texto, "-")
  digitos <- sub("^0+(?=[0-9])", "", sub("^[+-]", "", texto), perl = TRUE)
  if (negativo && !identical(digitos, "0")) paste0("-", digitos) else digitos
}

# La diferencia EXACTA `x - y` entre dos enteros escritos en decimal, devuelta
# como doble. Hace falta para los extremos que no entran en un doble:
# `as.numeric()` los redondea a multiplos de 256 cerca de 2^60, y entre
# `1152921504606846996` y `1152921504606847976` la diferencia salia cero. Se
# restan las cifras, que no necesita `bit64` -esta en Suggests- y vale para
# cualquier largo; lo que se convierte a doble es la diferencia, que si entra.
.diferencia_entera_exacta <- function(x, y) {
  partes <- function(s) {
    list(
      signo = if (startsWith(s, "-")) -1L else 1L,
      cifras = rev(as.integer(strsplit(sub("^-", "", s), "", fixed = TRUE)[[1L]]))
    )
  }
  a <- partes(x)
  b <- partes(y)
  b$signo <- -b$signo
  largo <- max(length(a$cifras), length(b$cifras))
  ca <- c(a$cifras, integer(largo - length(a$cifras)))
  cb <- c(b$cifras, integer(largo - length(b$cifras)))
  if (a$signo == b$signo) {
    cifras <- ca + cb
    signo <- a$signo
  } else {
    distintas <- which(rev(ca) != rev(cb))
    if (!length(distintas)) return(0)
    primera <- distintas[[1L]]
    if (rev(ca)[[primera]] > rev(cb)[[primera]]) {
      cifras <- ca - cb
      signo <- a$signo
    } else {
      cifras <- cb - ca
      signo <- b$signo
    }
  }
  acarreo <- 0L
  for (i in seq_along(cifras)) {
    valor <- cifras[[i]] + acarreo
    acarreo <- valor %/% 10L
    cifras[[i]] <- valor %% 10L
  }
  if (acarreo > 0L) cifras <- c(cifras, acarreo)
  signo * as.numeric(paste(rev(cifras), collapse = ""))
}

# El rango de una columna, con sus extremos como VALORES. Tiene tres formas, y la
# segunda faltaba: con un `integer64` por encima de 2^53 -o un entero escrito
# como texto que no entra en un doble- el perfil publica `minimo` y `maximo` en
# NA y conserva los extremos exactos como texto, y esta funcion solo miraba los
# dobles. `2^60 + c(0, 10, 20)` contra `2^60 + c(0, 10, 1000)` -el ancho se
# multiplica por cuarenta y nueve- daba cero filas, mientras
# `comparar_equivalencia()` veia el `maximo_exacto` distinto.
.rango_perfil <- function(fila) {
  exacto_minimo <- .extremo_exacto_deriva(fila, "minimo_exacto")
  exacto_maximo <- .extremo_exacto_deriva(fila, "maximo_exacto")
  hay_exactos <- !is.na(exacto_minimo) && !is.na(exacto_maximo)
  if (!hay_exactos) {
    exacto_minimo <- NA_character_
    exacto_maximo <- NA_character_
  }
  if (is.finite(fila$minimo) && is.finite(fila$maximo)) {
    return(list(
      tipo = "numerico", minimo = fila$minimo, maximo = fila$maximo,
      minimo_exacto = exacto_minimo, maximo_exacto = exacto_maximo,
      texto = .texto_rango_deriva(
        .texto_numero_deriva(fila$minimo), .texto_numero_deriva(fila$maximo)
      )
    ))
  }
  if (hay_exactos) {
    return(list(
      tipo = "numerico",
      minimo = suppressWarnings(as.numeric(exacto_minimo)),
      maximo = suppressWarnings(as.numeric(exacto_maximo)),
      minimo_exacto = exacto_minimo, maximo_exacto = exacto_maximo,
      texto = .texto_rango_deriva(exacto_minimo, exacto_maximo)
    ))
  }
  if (!is.na(fila$minimo_fecha) && !is.na(fila$maximo_fecha)) {
    limites <- tryCatch(
      suppressWarnings(as.POSIXct(
        c(fila$minimo_fecha, fila$maximo_fecha), tz = "UTC"
      )),
      error = function(e) as.POSIXct(c(NA, NA), tz = "UTC")
    )
    if (length(limites) != 2L || anyNA(limites)) return(NULL)
    a <- as.numeric(limites[[1L]])
    b <- as.numeric(limites[[2L]])
    return(list(
      tipo = "fecha", minimo = a, maximo = b,
      minimo_exacto = NA_character_, maximo_exacto = NA_character_,
      texto = .texto_rango_deriva(fila$minimo_fecha, fila$maximo_fecha)
    ))
  }
  NULL
}

.rango_con_exactos <- function(rango) {
  !is.null(rango$minimo_exacto) && !is.na(rango$minimo_exacto) &&
    !is.null(rango$maximo_exacto) && !is.na(rango$maximo_exacto)
}

# Dos rangos son iguales si sus extremos son los mismos VALORES. Se comparaba su
# texto impreso, que redondea a ocho cifras y sigue a `scipen`:
# `1234567890000000 + c(0, 50000, 123456)` contra `+ c(0, 50000, 9999999)` -un
# ancho que se multiplica por ochenta- daba cero filas con `scipen = 0` y una fila
# `sospechoso` con `scipen = 100`, sobre los mismos perfiles; y `1.000000030`
# contra `1.000000044` no salia con ninguna. La magnitud se calculaba bien, pero
# nunca llegaba a calcularse si los dos textos coincidian. Los extremos son
# valores de la columna, no resultados de una cuenta, asi que la igualdad es
# exacta: un cambio chico sale como fila `ok`, que es lo que promete la ayuda.
.rangos_iguales_deriva <- function(anterior, actual) {
  if (!identical(anterior$tipo, actual$tipo)) return(FALSE)
  if (.rango_con_exactos(anterior) && .rango_con_exactos(actual)) {
    return(identical(anterior$minimo_exacto, actual$minimo_exacto) &&
             identical(anterior$maximo_exacto, actual$maximo_exacto))
  }
  isTRUE(anterior$minimo == actual$minimo) &&
    isTRUE(anterior$maximo == actual$maximo)
}

.magnitud_rango <- function(anterior, actual) {
  if (is.null(anterior) || is.null(actual) ||
      anterior$tipo != actual$tipo) return(Inf)
  if (.rango_con_exactos(anterior) && .rango_con_exactos(actual)) {
    ancho <- abs(.diferencia_entera_exacta(
      anterior$maximo_exacto, anterior$minimo_exacto
    ))
    cambio_minimo <- abs(.diferencia_entera_exacta(
      actual$minimo_exacto, anterior$minimo_exacto
    ))
    cambio_maximo <- abs(.diferencia_entera_exacta(
      actual$maximo_exacto, anterior$maximo_exacto
    ))
  } else {
    ancho <- abs(anterior$maximo - anterior$minimo)
    cambio_minimo <- abs(actual$minimo - anterior$minimo)
    cambio_maximo <- abs(actual$maximo - anterior$maximo)
  }
  escala <- if (is.finite(ancho) && ancho > 0) ancho else {
    max(abs(c(anterior$minimo, anterior$maximo)), 1)
  }
  max(cambio_minimo, cambio_maximo) / escala
}

# Si el rango de la columna esta tapado por la proteccion en este lado. Basta
# UNO de sus campos, con la misma regla que ya usa `comparar_equivalencia()` -la
# marca `dato_personal_protegido`, el marcador `[valor protegido]` o el detalle
# de proteccion de orden-, para que las dos hermanas no puedan contestar distinto
# sobre la misma columna.
.proteccion_conocida_deriva <- function(fila) {
  any(c("dato_personal_protegido", "detalle_proteccion_personal") %in%
        names(fila)) || !is.null(.rango_perfil(fila))
}

# Si un lado declara la columna con el entero -2^31 de DuckDB leido como
# faltante (`meta$entero_minimo_duckdb` del resumen, ver
# `.declarar_entero_minimo_duckdb_dbi()`): las cifras de su muestra no son de
# los datos y no se comparan.
.entero_minimo_duckdb_deriva <- function(lado, nombre) {
  declaradas <- lado$resumen$meta$entero_minimo_duckdb
  length(declaradas) > 0L && length(nombre) == 1L && !is.na(nombre) &&
    .nombres_para_operar(as.character(nombre)) %in%
      .nombres_para_operar(as.character(declaradas))
}

.rango_protegido_deriva <- function(fila) {
  campos <- intersect(
    c("minimo", "maximo", "minimo_fecha", "maximo_fecha",
      "minimo_exacto", "maximo_exacto"),
    names(fila)
  )
  any(vapply(campos, function(campo) {
    isTRUE(.campo_protegido_equivalencia(fila, campo, 1L))
  }, logical(1L)))
}

.patrones_perfil <- function(perfil, indice) {
  x <- perfil$patrones[[indice]]
  if (!inherits(x, "data.frame") || !all(c("patron", "proporcion") %in% names(x))) {
    return(data.frame(
      patron = character(), proporcion = numeric(), stringsAsFactors = FALSE
    ))
  }
  x[c("patron", "proporcion")]
}

# Un resumen de patrones guarda los `max_patrones` mas frecuentes. Si la columna
# tenia mas formas, las que no entraron siguen en los datos con una proporcion
# que no supera la menor del resumen. Devuelve esa cota, o NA si el resumen esta
# completo y un patron ausente de verdad no esta. El perfil publica cuantas
# formas habia en `n_patrones_distintos`; un perfil sin ese dato y con
# `max_patrones` filas se trata como lleno, que es la lectura que no afirma de
# mas.
.techo_fuera_del_resumen <- function(perfil, indice, tabla) {
  filas <- nrow(tabla)
  if (!filas) return(NA_real_)
  total <- attr(perfil$patrones[[indice]], "n_patrones_distintos", exact = TRUE)
  lleno <- if (is.numeric(total) && length(total) == 1L && !is.na(total)) {
    total > filas
  } else {
    maximo <- perfil$meta[["max_patrones", exact = TRUE]]
    is.numeric(maximo) && length(maximo) == 1L && !is.na(maximo) &&
      filas >= maximo
  }
  proporciones <- tabla$proporcion[!is.na(tabla$proporcion)]
  if (!lleno || !length(proporciones)) return(NA_real_)
  min(proporciones)
}

.clave_patron <- function(x) {
  valores <- ifelse(is.na(x), "<NA>", as.character(x))
  .clave_bytes(valores)
}

# Los diagnosticos que el perfil declino, como `columna tipo`, para poder
# distinguir un hallazgo resuelto de uno que no se volvio a evaluar.
# Un diagnostico tambien deja de evaluarse cuando desaparece la DECLARACION que
# lo habilitaba, y eso no queda en `cobertura_diagnosticos`: no es que el
# diagnostico se haya declinado sobre una columna, es que nunca se le pidio.
#
# Medido el 2026-09-05: la misma tabla perfilada con `clave = "id"` y despues sin
# `clave` informaba `clave_no_unica` como **resuelto, severidad ok**. La clave
# seguia estando duplicada; lo unico que cambio fue el argumento. El propio
# `man/comparar_perfiles.Rd` lo declara al reves de lo que pasaba: "dejar de
# mirar no es lo mismo que arreglar".
#
# Se mira `meta$declaracion_clave`, que se agrego para esto: `meta$clave` guarda el
# RESULTADO de comprobar la clave y queda `NULL` cuando sale limpia, asi que no
# distingue "no se declaro" de "se declaro y estaba bien".
#
# `clave` no es la unica: apagar
# `casi_duplicados_vocabulario` -lo que `?perfilar` recomienda para tablas
# grandes- o `ausencia_estructural` publicaba el hallazgo como **resuelto,
# severidad ok** con los mismos datos, y retirar `columnas_sin_ceros`,
# `columnas_no_negativas` o `columnas_personales`, igual.
# El dato estaba en `meta` y la comparacion no lo leia. Ahora la lista sale de
# `.ARGUMENTOS_PERFIL_DERIVA`, que clasifica TODOS los argumentos de
# `perfilar()`, y una prueba exige que no falte ninguno.
#
# Cada declaracion que habilita hallazgos tiene una forma:
# * `tabla`: habilita sobre lo declarado (`clave`). Retirarla o declararla sobre
#   otras columnas deja sin evaluar la anterior: con `clave = "id"` y despues
#   `clave = "ci"`, `clave_no_unica` de `id` salia `resuelto, ok` con `id`
#   todavia duplicado.
# * `interruptor`: un logico; habilita con `TRUE`.
# * `columnas`: un conjunto de columnas; habilita en las declaradas, asi que
#   retirarla de una columna deja sin evaluar los hallazgos de esa columna.
# * `duplicados`: `duplicados_aproximados` compara filas sobre un conjunto de
#   columnas, y sus hallazgos llevan ese conjunto como columna (`nombre,
#   ciudad`): si el perfil nuevo no lo corrio, o lo corrio sobre otras
#   columnas, los del anterior no se volvieron a evaluar.
# Un perfil de otra version que no registra el campo no se declina: ahi no se
# sabe.
.hallazgos_por_declaracion <- function() {
  habilitan <- Filter(
    function(x) "habilita" %in% x$clase, .ARGUMENTOS_PERFIL_DERIVA
  )
  stats::setNames(lapply(habilitan, function(x) {
    x[c("meta", "forma", "hallazgos")]
  }), names(habilitan))
}

# Lo que `duplicados_aproximados` evaluo en un perfil: si corrio y pudo correr,
# sobre que columnas y con que parametros. `NULL` si no corrio.
.duplicados_evaluados_perfil <- function(perfil) {
  x <- if (is.list(perfil)) perfil[["duplicados_aproximados", exact = TRUE]] else NULL
  if (!is.list(x) || !isTRUE(x[["disponible", exact = TRUE]])) return(NULL)
  columnas <- as.character(x[["columnas", exact = TRUE]])
  parametro <- function(nombre) {
    valor <- x[[nombre, exact = TRUE]]
    if (is.null(valor) || !length(valor)) "ninguno" else {
      paste(as.character(valor), collapse = "/")
    }
  }
  list(
    columnas = .clave_bytes(.ordenar_por_bytes(unique(.nombres_para_operar(columnas)))),
    texto_columnas = paste(.ordenar_por_bytes(unique(columnas)), collapse = "/"),
    parametros = c(
      metodo = parametro("metodo"), umbral = parametro("umbral"),
      p = parametro("p"), max_largo_valor = parametro("max_largo_valor")
    )
  )
}

# Diagnosticos que comparan valores ENTRE SI y que solo corren sobre texto.
#
# Cuando una columna pasa de texto a numero, los diagnosticos de texto dejan de
# correr sobre ella. Para la mayoria eso es una resolucion de verdad: un numero
# no puede tener espacios sobrantes, mayusculas inconsistentes ni controles
# invisibles, asi que el problema dejo de existir. Pero un diagnostico que
# mira la RELACION entre valores no desaparece con el tipo: `1200` y `1201`
# siguen ahi despues de convertirlos, solo que nadie los volvio a comparar.
#
# Medido el 2026-09-21: el plan recomendado convertia `"1200%"`/`"1201%"` a
# numero -ninguna accion atendia los casi duplicados- y la deriva informaba
# `casi_duplicados_vocabulario` como **resuelto, severidad ok**.
#
# La direccion opuesta no tiene este problema, y se midio: una columna que pasa
# de numero a texto se vuelve a inferir como numerica y `outliers` sigue
# corriendo.
# Tiene que coincidir con lo que `.hallazgos_por_diagnostico` cuelga de
# `proximidad_vocabulario`: son los hallazgos de la misma familia, y una lista
# que nombra a uno y deja al hermano afuera es una regla escrita dos veces. Una
# prueba exige que coincidan.
.diagnosticos_relacion_textual <- c(
  "casi_duplicados_vocabulario", "variantes_equifrecuentes_vocabulario"
)

# Los hallazgos de esos diagnosticos, en columnas que en el perfil nuevo ya no
# son texto, como `columna tipo`.
.declinados_por_cambio_de_tipo <- function(anterior, actual) {
  columnas_a <- anterior$columnas
  columnas_b <- actual$columnas
  if (!inherits(columnas_a, "data.frame") || !inherits(columnas_b, "data.frame") ||
      !all(c("columna", "tipo_declarado") %in% names(columnas_a)) ||
      !all(c("columna", "tipo_declarado") %in% names(columnas_b))) {
    return(character())
  }
  es_texto <- function(tipo) {
    .minusculas_ascii(as.character(tipo)) %in% c("texto", "character", "factor", "categoria")
  }
  nombres_a <- .nombres_para_operar(columnas_a$columna)
  nombres_b <- .nombres_para_operar(columnas_b$columna)
  comunes <- intersect(nombres_a, nombres_b)
  dejaron <- comunes[
    es_texto(columnas_a$tipo_declarado[match(comunes, nombres_a)]) &
      !es_texto(columnas_b$tipo_declarado[match(comunes, nombres_b)])
  ]
  if (!length(dejaron)) return(character())
  # La clave sale de `.clave_declinacion_deriva()`, con el nombre como lo trae
  # el perfil: la normalizacion no se aplica dos veces.
  originales <- as.character(columnas_a$columna[match(dejaron, nombres_a)])
  as.vector(outer(
    originales, .diagnosticos_relacion_textual, .clave_declinacion_deriva
  ))
}

# Las claves `columna tipo` que el perfil nuevo no evaluo porque se retiro o se
# apago la declaracion que las habilita. El nombre de cada clave es el argumento
# de `perfilar()`, que la descripcion de la fila nombra.
.declinados_por_declaracion_retirada <- function(anterior, actual) {
  declinados <- character()
  meta_a <- if (is.list(anterior$meta)) anterior$meta else list()
  meta_b <- if (is.list(actual$meta)) actual$meta else list()
  hallazgos_a <- anterior$hallazgos
  columnas_hallazgo <- if (inherits(hallazgos_a, "data.frame") &&
                           all(c("columna", "tipo_hallazgo") %in% names(hallazgos_a))) {
    as.character(hallazgos_a$columna)
  } else character()
  tipos_hallazgo <- if (length(columnas_hallazgo)) {
    as.character(hallazgos_a$tipo_hallazgo)
  } else character()
  declaraciones <- .hallazgos_por_declaracion()
  for (argumento in names(declaraciones)) {
    declaracion <- declaraciones[[argumento]]
    if (identical(declaracion$forma, "duplicados")) {
      evaluado_a <- .duplicados_evaluados_perfil(anterior)
      evaluado_b <- .duplicados_evaluados_perfil(actual)
      if (is.null(evaluado_a) ||
          (!is.null(evaluado_b) &&
             identical(evaluado_a$columnas, evaluado_b$columnas))) {
        next
      }
      columnas <- unique(columnas_hallazgo[tipos_hallazgo %in% declaracion$hallazgos])
      if (!length(columnas)) next
      claves <- as.vector(outer(
        columnas, declaracion$hallazgos, .clave_declinacion_deriva
      ))
      declinados <- c(
        declinados, stats::setNames(claves, rep(argumento, length(claves)))
      )
      next
    }
    campo <- declaracion$meta
    if (!campo %in% names(meta_a) || !campo %in% names(meta_b)) {
      # `declaracion_clave` es anterior a esta regla y su ausencia decia
      # "no se declaro": se conserva esa lectura.
      if (!identical(declaracion$forma, "tabla")) next
    }
    valor_a <- meta_a[[campo, exact = TRUE]]
    valor_b <- meta_b[[campo, exact = TRUE]]
    columnas <- switch(
      declaracion$forma,
      tabla = {
        declarada_a <- .clave_bytes(.ordenar_por_bytes(unique(
          .nombres_para_operar(as.character(valor_a))
        )))
        declarada_b <- .clave_bytes(.ordenar_por_bytes(unique(
          .nombres_para_operar(as.character(valor_b))
        )))
        if (length(declarada_a) > 0L && !identical(declarada_a, declarada_b)) {
          NA_character_
        } else character()
      },
      interruptor = if (isTRUE(as.logical(valor_a)[1L]) &&
                        identical(as.logical(valor_b)[1L], FALSE)) {
        unique(columnas_hallazgo[tipos_hallazgo %in% declaracion$hallazgos])
      } else character(),
      columnas = {
        retiradas <- setdiff(
          .nombres_para_operar(as.character(valor_a)),
          .nombres_para_operar(as.character(valor_b))
        )
        retiradas[!is.na(retiradas)]
      },
      character()
    )
    if (!length(columnas)) next
    claves <- as.vector(outer(
      columnas, declaracion$hallazgos, .clave_declinacion_deriva
    ))
    declinados <- c(declinados, stats::setNames(claves, rep(argumento, length(claves))))
  }
  declinados
}

# La clave `columna tipo` con que se decide si un hallazgo se declino. Un
# hallazgo de la tabla -`columna` NA- no es de ninguna columna y su clave no
# puede ser la de una, se llame como se llame: la de una columna lleva `C`
# delante y la de la tabla es `T`, la regla de `columna_llave` en
# `.resumir_hallazgos_deriva()`. Antes cada sitio escribia la tabla como la
# cadena `"<tabla>"`, y la cobertura de un diagnostico de la tabla -la busqueda
# de fechas partidas recortada, con `columna = NA`- daba `"NA ..."`: no casaba,
# y el hallazgo que el perfil nuevo no volvio a buscar salia `resuelto` con
# severidad `ok`.
.clave_declinacion_deriva <- function(columna, tipo) {
  columna <- .nombres_para_operar(columna)
  paste(
    ifelse(is.na(columna), "T", paste0("C", columna)), as.character(tipo)
  )
}

# Si el perfil nuevo declino el diagnostico de un hallazgo que desaparecio: lo
# declina su clave, la de alguna de las columnas que nombra -`componentes`, las
# de un hallazgo de varias- o la de la tabla. Una fila de cobertura sin columna
# no dice que el diagnostico se salteo en una parte: dice que no se evaluo en
# ninguna, y entonces tampoco en cada columna. Leida como "la tabla" y nada mas,
# un grupo de columnas iguales contra una entrega sin filas -cuya cobertura
# declina `columnas_duplicadas` con `columna = NA`, porque dos columnas vacias
# coinciden sin que eso sea evidencia- salia `resuelto` con severidad `ok`.
.hallazgo_declinado_deriva <- function(columna, componentes, tipo, declinados) {
  columnas <- c(as.character(columna), as.character(componentes), NA_character_)
  any(.clave_declinacion_deriva(columnas, tipo) %in% declinados)
}

# Si un hallazgo que desaparecio nombra una columna que el perfil nuevo ya no
# tiene: ahi no se presenta como resuelto, porque la columna misma se retiro.
# Un hallazgo de varias columnas las nombra juntas -`nombre, ciudad` en los
# duplicados entre columnas, `doble,monto` y `monto,doble,total` en las
# relaciones-, y ese texto no es ninguna columna: la guarda preguntaba si el
# texto era una columna del perfil nuevo, y lo descartaba siempre. Un par que se
# resolvio de verdad, con el diagnostico encendido en las dos corridas, o uno
# que no se volvio a evaluar, no publicaba ninguna fila: 100 pares de
# `duplicados_exactos_columnas` y una `relacion_aritmetica_columnas`
# desaparecian sin rastro. Ahora se descarta
# solo si el texto nombra una columna retirada, entera o como una de sus partes.
.hallazgo_nombra_columna_retirada <- function(columna, retiradas,
                                             columnas = NULL) {
  retiradas_originales <- as.character(retiradas)
  columna_original <- as.character(columna)
  if (length(columnas)) {
    return(any(.nombres_para_operar(columnas) %in%
               .nombres_para_operar(retiradas_originales)))
  }
  # Una coma puede ser parte del nombre real de una columna. La coincidencia
  # exacta se resuelve antes de interpretar el texto como una lista de columnas.
  if (length(columna_original) == 1L && !is.na(columna_original) &&
      columna_original %in% retiradas_originales) return(TRUE)
  retiradas <- .nombres_para_operar(retiradas_originales)
  retiradas <- retiradas[!is.na(retiradas)]
  if (!length(retiradas)) return(FALSE)
  texto <- .nombres_para_operar(columna_original)
  if (texto %in% retiradas) return(TRUE)
  # Las relaciones se publican con coma entre columnas, pero la coma tambien
  # puede pertenecer al nombre original. Antes de partir el texto, reconoce un
  # nombre retirado en los bordes del compuesto; asi `monto, usd,z` conserva la
  # informacion de que el primer elemento real era `monto, usd`.
  if (any(vapply(retiradas_originales, function(nombre) {
    nombre <- .nombres_para_operar(nombre)
    startsWith(texto, paste0(nombre, ",")) ||
      endsWith(texto, paste0(",", nombre)) ||
      grepl(paste0(",", nombre, ","), texto, fixed = TRUE)
  }, logical(1L)))) return(TRUE)
  partes_historicas <- .separar_nombres_columnas_historico(
    columna_original, sep = ","
  )
  any(.nombres_para_operar(partes_historicas) %in%
        .nombres_para_operar(retiradas_originales))
}


# Lee un campo numerico de la fila de una columna, tolerando que no exista -un
# perfil de otra version puede no traerlo-.
.valor_columna_deriva <- function(fila, campo) {
  if (is.null(fila) || !campo %in% names(fila)) return(NA_real_)
  suppressWarnings(as.numeric(fila[[campo]][[1L]]))
}

# Un perfil guardado por otra version de lupa puede no traer un campo que esta
# version compara. Medido antes de arreglarlo: sin `tasa_distintos`, sin
# `prop_faltantes_totales`, sin `minimo` o sin `maximo`, comparar_perfiles()
# abortaba con el mensaje interno de R -"valor ausente donde TRUE/FALSE es
# necesario"-, que no le dice a nadie que el problema es la version del perfil.
# En otros dos campos era peor que abortar: sin `tipo_inferido` publicaba una
# fila de cambio "modificado" atribuida a los datos, cuando lo que habia
# cambiado era la forma del perfil; sin `n_distintos` la evidencia salia con el
# valor anterior en blanco.
#
# Se compara la interseccion y lo ausente se declara, que es el mismo mecanismo
# que ya usan la politica de patrones, la de centinelas y la de aplicabilidad.
# Los nombres de los grupos son los `aspecto` que ya publica la comparacion, asi
# que la fila de no comparabilidad cae junto a las filas que reemplaza.
.campos_comparables_deriva <- function(anterior, actual) {
  requeridos <- list(
    tipo_declarado = "tipo_declarado",
    tipo_inferido = "tipo_inferido",
    faltantes = "prop_faltantes_totales",
    cardinalidad = c("tasa_distintos", "n_distintos"),
    rango = c("minimo", "maximo", "minimo_fecha", "maximo_fecha"),
    # La unidad es la otra mitad del arreglo de la unidad que no viajaba: el
    # campo en la tabla de columnas, sin un aspecto que lo compare, dejaba el
    # defecto en pie. Medido antes de escribirlo: con `unidad` puesto a mano en
    # las dos entregas -`m` contra `km`-, la deriva solo informaba el rango, que
    # es exactamente "una entrega donde cambio la unidad no muestra cambio".
    unidad = "unidad"
  )
  nombres_a <- names(anterior$columnas)
  nombres_b <- names(actual$columnas)
  ausentes <- lapply(requeridos, function(campos) {
    list(
      anterior = setdiff(campos, nombres_a),
      actual = setdiff(campos, nombres_b)
    )
  })
  # El vocabulario no esta en `columnas` sino en `general`, que un
  # perfil de una version anterior no trae: sin el, la deriva de vocabulario se
  # declara no comparable en vez de callarse.
  ausentes$vocabulario <- list(
    anterior = if (is.data.frame(anterior$general$vocabulario)) {
      character()
    } else "general$vocabulario",
    actual = if (is.data.frame(actual$general$vocabulario)) {
      character()
    } else "general$vocabulario"
  )
  falta_alguno <- vapply(
    ausentes,
    function(x) length(x$anterior) > 0L || length(x$actual) > 0L,
    logical(1)
  )
  list(
    comparables = names(ausentes)[!falta_alguno],
    ausentes = ausentes[falta_alguno]
  )
}

# Un perfil de muestra DBI no representa todas las filas aunque conserve el
# nombre de la tabla. La comparacion necesita distinguirlo de un perfil en
# memoria: las cifras de la muestra sirven para describir esa muestra, no para
# afirmar que el rango, la cardinalidad o un hallazgo cambio en la fuente.
.informacion_muestra_deriva <- function(perfil) {
  meta <- if (is.list(perfil$meta)) perfil$meta else list()
  origen <- meta$origen_dbi
  es_dbi <- is.list(origen) && identical(as.character(origen$tipo), "DBI")
  muestreo <- if (is.list(origen$muestreo)) origen$muestreo else NULL
  if (is.null(muestreo) && is.list(meta$muestreo)) muestreo <- meta$muestreo
  numero <- function(x) {
    if (is.null(x) || length(x) != 1L || is.na(x)) return(NA_real_)
    suppressWarnings(as.numeric(x[[1L]]))
  }
  total <- numero(meta$filas_totales_fuente)
  if (!is.finite(total) && is.list(muestreo)) {
    total <- numero(muestreo$filas_totales_fuente)
  }
  observado <- numero(meta$filas_analizadas)
  # Una lectura cuya cobertura no se pudo saber -sin el `COUNT(*)` de la fuente,
  # `tabla_completa = NA`- no cubre la tabla para la comparacion: medido, con el
  # presupuesto agotado antes del conteo, sus 100 filas se publicaban como las
  # filas de la tabla.
  cobertura_desconocida <- is.list(muestreo) &&
    length(muestreo$tabla_completa) == 1L && is.na(muestreo$tabla_completa) &&
    !is.finite(total)
  es_muestra <- es_dbi && (
    isTRUE(meta$muestreo) || cobertura_desconocida ||
      (is.list(muestreo) && identical(muestreo$tabla_completa, FALSE)) ||
      (is.list(meta$alcance) &&
       identical(meta$alcance$universo_id, "muestra_motor")) ||
      identical(meta$alcance, "tabla_muestreada")
  )
  # Como se leyo, para que la fila `muestra` diga si las dos lecturas eran la
  # misma: otro metodo o una lectura no reproducible son otra muestra aunque
  # tengan las mismas filas.
  texto <- function(x) {
    if (is.null(x) || length(x) != 1L || is.na(x)) NA_character_ else
      as.character(x)
  }
  reproducible <- if (is.list(muestreo)) muestreo$reproducible else NULL
  list(
    es_dbi = es_dbi, es_muestra = isTRUE(es_muestra),
    filas_totales_fuente = total, filas_observadas = observado,
    metodo = if (is.list(muestreo)) texto(muestreo$metodo) else NA_character_,
    reproducible = if (is.logical(reproducible) && length(reproducible) == 1L) {
      reproducible
    } else NA
  )
}

# El nombre con que la cobertura declina un diagnostico no siempre es el del
# hallazgo que ese diagnostico produce. La cobertura dice
# `proximidad_vocabulario` y el hallazgo se llama `casi_duplicados_vocabulario`,
# asi que la clave de declinacion nunca casaba: un diagnostico que el perfil
# nuevo declinaba POR ESCRITO -"no se evaluo la proximidad del vocabulario"- se
# informaba **resuelto, severidad ok**, con `Norte` y `norte` todavia en la
# columna. El primer motivo de `no_evaluado` no disparaba nunca para esta
# familia.
#
# Los nombres que ya coinciden no necesitan entrada, y los que no producen
# hallazgo propio tampoco. Una prueba recorre TODOS los nombres que la
# cobertura escribe y exige que cada uno caiga en alguno de los tres casos,
# para que un diagnostico nuevo no se desencuentre en silencio.
.hallazgos_por_diagnostico <- list(
  # Este diagnostico solo declara alcance: sus filas dependientes nombran los
  # chequeos que se omitieron, no un hallazgo propio.
  texto_largo_no_evaluado = character(),
  # La moda de un BLOB no se publica (`.cobertura_moda_blob()`): la fila
  # declara una cifra que el perfil no escribe, no un diagnostico que deje de
  # producir un hallazgo -los que miran la moda ya excluyen las listas-.
  moda = character(),
  relacion_orden_columnas = "relacion_orden_columnas",
  # La busqueda de dependencias recortada -por columnas, por presupuesto o por
  # la muestra- deja sin evaluar sus hallazgos sobre las columnas que nombra.
  dependencias_funcionales = "relacion_funcional_columnas",
  proximidad_vocabulario = c(
    "casi_duplicados_vocabulario", "variantes_equifrecuentes_vocabulario"
  ),
  ley_benford = "desviacion_benford",
  # La geometria se declina con `agregar_cobertura()`, un constructor que la
  # primera version de la guarda no miraba: `validez_geometria` contra
  # `geometria_invalida` salio "resuelto" aun con la validez sin evaluar.
  validez_geometria = "geometria_invalida",
  dominio_geometria = "coordenada_fuera_dominio",
  # Sin perfil geometrico no se evalua NINGUNO de los hallazgos de geometria.
  perfil_geometria = c(
    "coordenada_fuera_dominio", "crs_no_declarado", "geometria_invalida",
    "geometria_vacia", "tipos_geometria_mixtos"
  )
)

.diagnosticos_declinados_deriva <- function(perfil, hallazgos_retirados = NULL) {
  cobertura <- perfil$cobertura_diagnosticos
  if (!inherits(cobertura, "data.frame") || !nrow(cobertura) ||
        !all(c("columna", "diagnostico") %in% names(cobertura))) {
    return(character())
  }
  diagnosticos <- as.character(cobertura$diagnostico)
  columnas <- as.character(cobertura$columna)
  nombres_columnas <- as.character(perfil$columnas$columna)
  unlist(lapply(seq_along(diagnosticos), function(i) {
    if (identical(diagnosticos[[i]], "muestra_perfilado") &&
        identical(as.character(columnas[[i]]), "")) {
      hallazgos <- hallazgos_retirados %||% perfil$hallazgos
      if (is.data.frame(hallazgos) && nrow(hallazgos)) {
        columnas_h <- as.character(hallazgos$columna)
        return(.clave_declinacion_deriva(
          columnas_h, as.character(hallazgos$tipo_hallazgo)
        ))
      }
    }
    tipos <- .hallazgos_por_diagnostico[[diagnosticos[[i]]]]
    if (is.null(tipos)) tipos <- diagnosticos[[i]]
    # Una fila que declina un diagnostico sobre varias columnas las nombra como
    # una lista -`a,b,c`-: declina tambien cada una, para que un hallazgo de
    # varias columnas que nombra alguna no se publique resuelto.
    nombres <- .columnas_cobertura(cobertura, i, nombres_columnas)
    if (!length(nombres)) nombres <- columnas[[i]]
    if (length(nombres) > 1L) {
      nombres <- unique(c(columnas[[i]], nombres))
    }
    as.vector(outer(nombres, tipos, .clave_declinacion_deriva))
  }), use.names = FALSE)
}

# Los nombres de un hallazgo `columnas_duplicadas`: el grupo que guarda el
# perfil, que es tambien como se lee un perfil de una version anterior, con un
# hallazgo por par -sus pares caen en el mismo grupo y se comparan como uno-.
# Sin los grupos -un perfil resumido- quedan los nombres de la evidencia; y si
# tampoco estan, la columna sola.
.miembros_columna_duplicada_deriva <- function(perfil, fila, columna, grupos) {
  miembros <- .miembros_columnas_duplicadas(perfil, fila, grupos)
  if (!is.null(miembros)) return(miembros)
  partes <- .miembros_columnas_duplicadas_evidencia(fila$evidencia[[1L]])
  if (length(partes)) return(partes)
  columna
}

.clave_columna_duplicada_deriva <- function(miembros) {
  paste(.sort_por_bytes(.nombres_para_operar(miembros)), collapse = ",")
}

.hallazgo_cuenta_filas_tabla <- function(fila) {
  if (!all(c("columna", "unidad_conteo") %in% names(fila))) return(FALSE)
  unidad <- as.character(fila$unidad_conteo[[1L]])
  tabla <- is.na(fila$columna[[1L]])
  isTRUE(identical(unidad, "fila")) && isTRUE(tabla)
}

.resumir_hallazgos_deriva <- function(perfil, separar = character()) {
  x <- perfil$hallazgos
  if (!nrow(x)) {
    return(data.frame(
      clave = character(), columna = character(), tipo_hallazgo = character(),
      severidad = character(), evidencia = character(),
      unidad_conteo = character(), columna_clave = character(),
      n_afectados = numeric(), n_evaluados = numeric(),
      evaluados_contables = numeric(),
      stringsAsFactors = FALSE
    ))
  }
  columna <- as.character(x$columna)
  # Un hallazgo `columnas_duplicadas` se identifica por TODAS sus columnas, sin
  # importar el orden: la primera del grupo cambia si se reordenan las columnas
  # y el grupo sigue siendo el mismo. Los grupos se leen una vez; buscarlos por
  # hallazgo recorria todos los hallazgos en cada uno.
  # Un hallazgo de la tabla no tiene columna, y su clave tampoco: la usa solo la
  # guarda de columnas retiradas, que no mira los de la tabla.
  columna_clave <- columna
  columna_llave <- vapply(seq_along(columna), function(i) {
    if (is.na(columna[[i]])) "T" else paste0("C", .clave_bytes(columna[[i]]))
  }, character(1L))
  miembros_duplicadas <- list()
  duplicadas <- which(as.character(x$tipo_hallazgo) == "columnas_duplicadas")
  con_grupo_duplicadas <- logical(length(duplicadas))
  if (length(duplicadas)) {
    # La clave se arma una vez por grupo: un perfil de una version anterior
    # con 1.000 columnas iguales trae 499.500 hallazgos de un mismo grupo.
    grupos <- .grupos_columnas_duplicadas_perfil(perfil)
    claves_grupo <- vapply(
      grupos$grupos, .clave_columna_duplicada_deriva, character(1L)
    )
    grupo_fila <- if (length(grupos$grupos)) {
      grupos$grupo[match(
        .nombres_para_operar(as.character(x$columna[duplicadas])), grupos$claves
      )]
    } else rep(NA_integer_, length(duplicadas))
    miembros_duplicadas <- vector("list", length(duplicadas))
    con_grupo <- !is.na(grupo_fila)
    con_grupo_duplicadas <- con_grupo
    miembros_duplicadas[con_grupo] <- grupos$grupos[grupo_fila[con_grupo]]
    columna_clave[duplicadas[con_grupo]] <- claves_grupo[grupo_fila[con_grupo]]
    columna_llave[duplicadas[con_grupo]] <- paste0(
      "G", .clave_bytes(claves_grupo[grupo_fila[con_grupo]])
    )
    for (j in which(!con_grupo)) {
      i <- duplicadas[[j]]
      miembros_duplicadas[[j]] <- .miembros_columna_duplicada_deriva(
        perfil, x[i, , drop = FALSE], columna[[i]], grupos
      )
      columna_clave[[i]] <- .clave_columna_duplicada_deriva(
        miembros_duplicadas[[j]]
      )
      columna_llave[[i]] <- paste0("G", .clave_bytes(columna_clave[[i]]))
    }
  }
  clave_de <- function(filas) {
    .clave_bytes(paste(
      .clave_bytes(columna_llave[filas]), .clave_bytes(x$tipo_hallazgo[filas]),
      sep = "\034"
    ))
  }
  # Las filas de un mismo grupo de columnas iguales comparten la clave, que se
  # arma una vez por grupo: armarla por fila copiaba la lista entera del grupo
  # en cada uno de los 499.500 pares de un perfil viejo de 1.000 columnas.
  por_fila <- setdiff(seq_len(nrow(x)), duplicadas[con_grupo_duplicadas])
  clave <- character(nrow(x))
  clave[por_fila] <- clave_de(por_fila)
  if (any(con_grupo_duplicadas)) {
    filas_con_grupo <- duplicadas[con_grupo_duplicadas]
    grupos_presentes <- grupo_fila[con_grupo_duplicadas]
    primera_de_grupo <- filas_con_grupo[match(
      seq_along(claves_grupo), grupos_presentes
    )]
    clave_grupo <- rep(NA_character_, length(claves_grupo))
    usados <- !is.na(primera_de_grupo)
    clave_grupo[usados] <- clave_de(primera_de_grupo[usados])
    clave[filas_con_grupo] <- clave_grupo[grupos_presentes]
  }
  # Dos hallazgos del mismo tipo en la misma columna -por ejemplo un
  # `valor_fuera_dominio` por filas y otro de columna- son dos hallazgos, no
  # uno, cuando `separar` los nombra (ver `.hermanos_a_separar_deriva()`): cada
  # uno se identifica por su lectura -por filas o de columna- y publica su
  # propio conteo.
  # La lectura de la escala de 0 a 1 de una proporcion es otro hecho que los
  # hallazgos de [0, 100] de su columna, no uno de ellos con otra lectura: se
  # compara siempre con su par y no entra en el emparejamiento de los hermanos,
  # que sigue como si no estuviera.
  unitaria <- .filas_escala_unitaria(x)
  if (any(unitaria)) clave[unitaria] <- paste0(clave[unitaria], "|#escala_0_1")
  hermanos <- setdiff(
    which(.llave_hermano_deriva(x$columna, x$tipo_hallazgo) %in% separar &
            !unitaria),
    duplicadas
  )
  if (length(hermanos)) {
    clave[hermanos] <- paste0(
      clave[hermanos], "|#",
      .lectura_hallazgo_deriva(x$evidencia[hermanos])
    )
  }
  grupos <- .dividir_por_bytes(seq_len(nrow(x)), clave, drop = TRUE)
  miembros_por_fila <- vector("list", nrow(x))
  miembros_por_fila[duplicadas] <- miembros_duplicadas
  # Lo que `.otra_lectura_lo_habria_visto()` necesita de cada clave: la mayor
  # cantidad de filas o de valores que evaluo alguno de los hallazgos que la
  # clave agrupa.
  unidades <- if ("unidad_conteo" %in% names(x)) {
    as.character(x$unidad_conteo)
  } else rep(NA_character_, nrow(x))
  mayor_cuenta <- function(campo, filas) {
    if (!campo %in% names(x) || !length(filas)) return(NA_real_)
    valores <- suppressWarnings(as.numeric(x[[campo]][filas]))
    valores <- valores[is.finite(valores)]
    if (length(valores)) max(valores) else NA_real_
  }
  partes <- lapply(grupos, function(indices) {
    nivel <- match(as.character(x$severidad[indices]),
                   c("ok", "sospechoso", "error"))
    elegido <- indices[which.max(nivel)]
    evidencia <- x$evidencia[[elegido]]
    # Un perfil de una version anterior trae un hallazgo por par: la fila que
    # representa al grupo tiene la evidencia de un solo par, `A = B`, y
    # publicarla como resuelta diria que dejo de valer una igualdad que puede
    # seguir. Se nombra el grupo entero, con el resto de la evidencia.
    if (length(indices) > 1L && !is.null(miembros_por_fila[[elegido]])) {
      evidencia <- paste0(
        paste(miembros_por_fila[[elegido]], collapse = " = "),
        sub("^[^;]*", "", evidencia)
      )
    }
    data.frame(
      clave = clave[[elegido]], columna = columna[[elegido]],
      tipo_hallazgo = x$tipo_hallazgo[[elegido]],
      severidad = as.character(x$severidad[[elegido]]),
      evidencia = evidencia,
      unidad_conteo = if ("unidad_conteo" %in% names(x)) {
        as.character(x$unidad_conteo[[elegido]])
      } else NA_character_,
      columna_clave = columna_clave[[elegido]],
      # El conteo de un hallazgo que agrupa varias filas no es el de una: no se
      # compara.
      n_afectados = if (length(indices) == 1L && "n_afectados" %in% names(x)) {
        suppressWarnings(as.numeric(x$n_afectados[[elegido]]))
      } else NA_real_,
      n_evaluados = if (length(indices) == 1L && "n_evaluados" %in% names(x)) {
        suppressWarnings(as.numeric(x$n_evaluados[[elegido]]))
      } else NA_real_,
      evaluados_contables = mayor_cuenta(
        "n_evaluados", indices[unidades[indices] %in% .UNIDADES_POR_FILA_DERIVA]
      ),
      stringsAsFactors = FALSE
    )
  })
  resultado <- do.call(rbind, unname(partes))
  rownames(resultado) <- NULL
  # Las columnas de cada grupo, por clave: la comparacion decide con ellas si
  # un grupo que cambio de miembros perdio o gano una igualdad.
  if (length(duplicadas)) {
    claves_duplicadas <- clave[duplicadas]
    unicas <- !duplicated(claves_duplicadas)
    attr(resultado, "miembros_columnas_duplicadas") <- list(
      clave = claves_duplicadas[unicas],
      miembros = miembros_duplicadas[unicas]
    )
  }
  resultado
}

# La columna y el tipo de un hallazgo como un solo texto, para decir cuales se
# separan en `.resumir_hallazgos_deriva()`.
.llave_hermano_deriva <- function(columna, tipo) {
  columna <- as.character(columna)
  llave <- ifelse(is.na(columna), "T", paste0("C", .clave_bytes(columna)))
  paste(llave, .clave_bytes(as.character(tipo)), sep = "\034")
}

# La lectura de un hallazgo de dominio o de centinela: de columna o por filas.
# La decide el detector al emitirlo y deja la frase fija "Lectura de columna" en
# la evidencia (`R/dominios.R`); la severidad no sirve, porque cambia con los
# datos. La tabla no guarda el valor del centinela ni el limite del dominio.
.lectura_hallazgo_deriva <- function(evidencia) {
  ifelse(
    grepl(" Lectura de columna", .texto_o_vacio(evidencia), fixed = TRUE,
          useBytes = TRUE),
    "columna", "filas"
  )
}

# Que paso con la lectura de la escala de 0 a 1 de una columna que el perfil
# anterior publicaba y el nuevo no. La columna se identifica por su POSICION: la
# del aviso en el perfil anterior sale de sus cuentas
# (`meta$dominios$escala_unitaria`, la fila plausible con valores en (1, 100]),
# y se aparea con el perfil nuevo como la comparacion aparea las columnas
# (`.mapa_columnas_perfil()`: las homonimas, por su orden). Devuelve el estado:
# * "modificado": en la columna apareada siguen valores en (1, 100], con sus
#   cuentas;
# * "resuelto": el perfil nuevo evaluo la lectura en esa columna y no tiene
#   valores en (1, 100];
# * "no_comparable": no se sabe, con el motivo: no se ubica la columna del aviso
#   o no se aparea, o el perfil nuevo no dejo constancia de haber evaluado la
#   lectura en ella (`meta$dominios$lectura_escala_unitaria`: un perfil de una
#   version anterior, o con la regla declarada o apagada).
.lectura_escala_en_actual_deriva <- function(anterior, actual, columna, mapa_a,
                                            mapa_b) {
  no_comparable <- function(motivo) list(estado = "no_comparable", motivo = motivo)
  registro_a <- anterior$meta$dominios$escala_unitaria
  propia <- if (is.data.frame(registro_a) && nrow(registro_a) && !is.na(columna)) {
    registro_a[.nombres_para_operar(as.character(registro_a$columna)) %in%
                 .nombres_para_operar(columna) &
                 registro_a$n_arriba > 0 & registro_a$plausible, , drop = FALSE]
  } else NULL
  if (is.null(propia) || nrow(propia) != 1L) {
    return(no_comparable(paste0(
      "el perfil anterior no dice de cu\u00e1l de las columnas con ese ",
      "nombre era el aviso (", if (is.null(propia) || !nrow(propia)) {
        "no guarda sus cuentas"
      } else "hay varias hom\u00f3nimas con la lectura", ")"
    )))
  }
  clave <- mapa_a$clave[match(propia$posicion_columna, mapa_a$indice)]
  posicion <- mapa_b$indice[match(clave, mapa_b$clave)]
  if (length(posicion) != 1L || is.na(posicion)) {
    return(no_comparable("la columna del aviso no se aparea con una del perfil nuevo"))
  }
  evaluadas <- actual$meta$dominios$lectura_escala_unitaria$evaluadas
  if (!is.data.frame(evaluadas) || !posicion %in% evaluadas$posicion_columna) {
    return(no_comparable(paste0(
      "el perfil nuevo no evalu\u00f3 la lectura de la escala de 0 a 1 en esta ",
      "columna (es de una versi\u00f3n anterior del paquete, o la regla de la ",
      "columna est\u00e1 declarada o apagada), as\u00ed que no se sabe si los ",
      "valores que pasan de 1 siguen"
    )))
  }
  registro_b <- actual$meta$dominios$escala_unitaria
  fila <- if (is.data.frame(registro_b)) {
    registro_b[registro_b$posicion_columna %in% posicion &
                 registro_b$n_arriba > 0, , drop = FALSE]
  } else NULL
  if (is.null(fila) || !nrow(fila)) return(list(estado = "resuelto"))
  list(estado = "modificado", cuentas = fila[1L, , drop = FALSE])
}

# Los tipos de hallazgo cuyos hermanos se distinguen por su lectura. Los demas
# tipos repetidos se comparan juntos, como siempre.
.TIPOS_HERMANOS_POR_LECTURA_DERIVA <- c("valor_fuera_dominio", "fecha_centinela")

# Una lista declarada como conjunto: sin repetidos, en orden de bytes, y vacia
# si no se declaro nada. Es como `comparar_perfiles()` compara las listas
# `cadenas_ausencia` y `centinelas_fecha`.
.lista_declarada_deriva <- function(x) {
  if (is.null(x) || !length(x)) return(character())
  .sort_por_bytes(unique(as.character(x)))
}

# Las fechas declaradas como centinela, por su VALOR y no por su texto: dos
# centinelas son iguales si y solo si la regla que el paquete aplica los lee
# igual. La clave sale de la MISMA funcion que usa la regla,
# `.dominio_fecha_numero()`, sin otra lectura: `2002-1-1` y `2002-01-01` son la
# misma fecha. Esa regla lee la fecha y no mira lo que sigue (`strptime()`
# acepta texto de sobra), asi que dos textos con la misma fecha y otra hora son
# el mismo centinela para el paquete; la comparacion hace lo mismo. Un texto que
# la regla no lee conserva el suyo, marcado aparte: solo se iguala a si mismo.
# El conjunto queda sin repetidos y en orden.
.clave_centinelas_fecha_deriva <- function(x) {
  texto <- .lista_declarada_deriva(x)
  if (!length(texto)) return(character())
  claves <- vapply(texto, function(t) {
    valor <- tryCatch(
      suppressWarnings(.dominio_fecha_numero(t, "centinelas_fecha")),
      error = function(e) NA_real_
    )
    if (length(valor) == 1L && is.finite(valor)) {
      paste0("t:", sprintf("%.0f", valor))
    } else paste0("x:", t)
  }, character(1L), USE.NAMES = FALSE)
  .sort_por_bytes(unique(claves))
}

# Si cambio lo que el usuario declara sobre ausencias, dominios o centinelas
# entre las dos entregas: un hallazgo no se resuelve ni aparece porque se
# declaro, y esa diferencia ya la publica `comparar_perfiles()` en su fila
# `configuracion_*`.
.configuracion_ausencia_distinta_deriva <- function(anterior, actual) {
  una <- function(perfil) {
    meta <- perfil$meta
    list(
      dominios = list(meta$dominios$inferir, meta$dominios$declarados),
      centinelas_fecha = .clave_centinelas_fecha_deriva(meta$centinelas_fecha),
      cadenas_ausencia = .lista_declarada_deriva(meta$cadenas_ausencia),
      sentinelas_numericos = .configuracion_sentinelas_perfil(perfil)
    )
  }
  if (!identical(una(anterior), una(actual))) return(TRUE)
  # Y la declaracion por columna, que solo existe si alguna la uso.
  if (!is.list(anterior$meta[["ausencias_por_columna"]]) &&
      !is.list(actual$meta[["ausencias_por_columna"]])) {
    return(FALSE)
  }
  conjunto <- function(x) {
    if (is.null(x) || !length(x)) return(NULL)
    .sort_por_bytes(unique(x), na.last = TRUE)
  }
  columnas <- unique(c(
    as.character(anterior$columnas$columna), as.character(actual$columnas$columna)
  ))
  for (col in columnas) {
    pa <- .ausencias_de_columna(anterior$meta, col)
    pb <- .ausencias_de_columna(actual$meta, col)
    if (!identical(conjunto(pa$sentinelas), conjunto(pb$sentinelas)) ||
        !identical(.lista_declarada_deriva(pa$cadenas),
                   .lista_declarada_deriva(pb$cadenas))) {
      return(TRUE)
    }
  }
  FALSE
}

# Que hallazgos de una misma columna y tipo se comparan por separado. Se separan
# unicamente los grupos donde el emparejamiento no tiene duda; en cualquier otro
# se sigue juntando, que es no publicar cuenta ni aparecido ni resuelto. Hace
# falta que:
# * el tipo sea uno de `.TIPOS_HERMANOS_POR_LECTURA_DERIVA`: en los demas no hay
#   en el hallazgo nada estructurado que diga cual es cual;
# * la declaracion de dominios, centinelas y ausencias sea la misma en las dos
#   entregas;
# * en las DOS entregas el grupo este presente, con mas de uno en alguna; todos
#   cuenten filas (`unidad_conteo`; un perfil de una version anterior no la
#   declara); la columna no tenga nombre repetido -la tabla no dice de cual
#   homonima es cada uno-; cada evidencia nombre la cuenta de su hallazgo; y
#   haya a lo sumo uno de cada lectura;
# * las lecturas de las dos entregas sean las mismas (un hallazgo de columna
#   pasa a lectura por filas cuando la tabla crece: no es el mismo, ni uno
#   resuelto), y lo que dice cada
#   hallazgo antes de su fuente -el limite del dominio, los centinelas
#   observados- sea lo mismo: si cambio el valor, es otra causa.
# Los grupos de columnas iguales son un hallazgo por grupo y no se separan.
.hermanos_a_separar_deriva <- function(anterior, actual) {
  if (.configuracion_ausencia_distinta_deriva(anterior, actual)) {
    return(character())
  }
  resumen <- function(perfil) {
    x <- perfil$hallazgos
    vacio <- list(llave = character(), ok = logical(), lectura = character(),
                  causa = character())
    if (!is.data.frame(x) || !nrow(x) ||
        !all(c("columna", "tipo_hallazgo", "evidencia") %in%
             names(x))) {
      return(vacio)
    }
    llave <- .llave_hermano_deriva(x$columna, x$tipo_hallazgo)
    # La lectura de la escala de 0 a 1 tiene clave propia y no es hermana de
    # nadie (ver `.resumir_hallazgos_deriva()`).
    llave[!as.character(x$tipo_hallazgo) %in%
            .TIPOS_HERMANOS_POR_LECTURA_DERIVA |
            .filas_escala_unitaria(x)] <- NA_character_
    fila <- if ("unidad_conteo" %in% names(x)) {
      as.character(x$unidad_conteo) %in% "fila"
    } else rep(FALSE, nrow(x))
    nombres <- if (is.data.frame(perfil$columnas)) {
      .clave_bytes(as.character(perfil$columnas$columna))
    } else character()
    repetidos <- nombres[duplicated(nombres)]
    homonima <- !is.na(x$columna) & .clave_bytes(as.character(x$columna)) %in% repetidos
    # La evidencia nombra la cuenta del hallazgo, con o sin separador de miles.
    sin_miles <- .texto_o_vacio(x$evidencia)
    for (i in 1:2) {
      sin_miles <- gsub("([0-9])[.,]([0-9]{3})", "\\1\\2", sin_miles, useBytes = TRUE)
    }
    cuenta <- if ("n_afectados" %in% names(x)) {
      suppressWarnings(as.numeric(x$n_afectados))
    } else rep(NA_real_, nrow(x))
    coherente <- vapply(seq_len(nrow(x)), function(i) {
      isTRUE(is.finite(cuenta[[i]])) && cuenta[[i]] %in% suppressWarnings(
        as.numeric(regmatches(
          sin_miles[[i]], gregexpr("[0-9]+", sin_miles[[i]], useBytes = TRUE)
        )[[1L]])
      )
    }, logical(1L))
    list(llave = llave, lectura = .lectura_hallazgo_deriva(x$evidencia),
         causa = sub("; fuente: .*$", "", .texto_o_vacio(x$evidencia), useBytes = TRUE),
         ok = fila & !homonima & coherente)
  }
  a <- resumen(anterior)
  b <- resumen(actual)
  llaves <- unique(c(a$llave[duplicated(a$llave)], b$llave[duplicated(b$llave)]))
  llaves <- llaves[!is.na(llaves)]
  vale <- function(r, llave) {
    i <- which(r$llave %in% llave)
    if (!length(i) || !all(r$ok[i]) || anyDuplicated(r$lectura[i])) {
      return(NULL)
    }
    stats::setNames(r$causa[i], r$lectura[i])
  }
  llaves[vapply(llaves, function(llave) {
    x <- vale(a, llave)
    y <- vale(b, llave)
    if (is.null(x) || is.null(y)) return(FALSE)
    comunes <- intersect(names(x), names(y))
    length(comunes) > 0L &&
      setequal(names(x), names(y)) && all(x[comunes] == y[comunes])
  }, logical(1L))]
}

# Como se reparten en grupos de columnas iguales los nombres de un perfil: el
# grupo de cada nombre, o `NA` si no esta en ninguno.
.grupo_duplicadas_deriva <- function(resumen, nombres) {
  registro <- attr(resumen, "miembros_columnas_duplicadas", exact = TRUE)
  if (is.null(registro) || !length(registro$miembros)) {
    return(rep(NA_integer_, length(nombres)))
  }
  claves <- lapply(registro$miembros, .nombres_para_operar)
  todas <- unlist(claves, use.names = FALSE)
  grupo <- rep.int(seq_along(claves), lengths(claves))
  grupo[match(.nombres_para_operar(nombres), todas)]
}

.miembros_duplicadas_deriva <- function(resumen, clave) {
  registro <- attr(resumen, "miembros_columnas_duplicadas", exact = TRUE)
  if (is.null(registro)) return(character())
  i <- match(clave, registro$clave)
  if (is.na(i)) character() else registro$miembros[[i]]
}

# Un grupo de columnas iguales se compara por las igualdades que afirma, no
# por su lista entera: si el grupo nuevo tiene otros miembros, publicar el
# viejo `resuelto` y el nuevo `aparecido` diria que se resolvio una igualdad
# que sigue y que aparecio otra que ya estaba. Con `A = B = C` antes y `A = B`
# despues, lo que cambio es que C dejo de ser igual: el grupo viejo se publica
# `resuelto` y `A = B` no aparece. Con `A = B` antes y `A = B = F` despues, el
# grupo nuevo aparece y el viejo no se resuelve. Una columna retirada o nueva
# no cuenta como cambio de las demas: `A = B = C` sin `C` en el perfil nuevo
# no publica nada, como cuando el hallazgo era por par.
#
# `se_separo`: algun par del grupo anterior, con las dos columnas todavia
# presentes, ya no esta en un mismo grupo.
.grupo_duplicadas_se_separo <- function(miembros, presentes, resumen_actual) {
  if (!length(miembros)) return(TRUE)
  sigue <- miembros[.nombres_para_operar(miembros) %in% presentes]
  if (length(sigue) < 2L) return(FALSE)
  grupos <- .grupo_duplicadas_deriva(resumen_actual, sigue)
  anyNA(grupos) || length(unique(grupos)) > 1L
}

# La igualdad que publica `columnas_duplicadas` es la del detector, que solo
# iguala columnas del mismo tipo: `identical()` sobre lo que el perfil lee como
# contenido. Si un grupo se separa porque una de sus columnas cambio de tipo
# declarado -un entero que llega como doble, un logico como entero-, el
# detector no volvio a compararlas: con tipos distintos no hay igualdad que
# medir, y los valores pueden seguir siendo los mismos. Publicar `resuelto` era
# afirmar una mejora que no se midio. Es el mismo caso que el de un diagnostico
# de texto sobre una columna que dejo de ser texto: no se volvio a evaluar, y
# dejar de mirar no es lo mismo que arreglar.
#
# Se decide sobre las columnas del grupo que siguen en el otro perfil
# (`presentes`): la separacion es solo de tipo si, dentro de cada tipo
# declarado, siguen todas en un mismo grupo -o son una sola-, y hay mas de un
# tipo. Y si el otro perfil ya muestra valores distintos entre los tipos -otros
# faltantes, otra cantidad de distintos, otro minimo o maximo-, la igualdad se
# perdio de verdad y no hace falta comparar los valores para saberlo.
# Devuelve las columnas que cambiaron de tipo, o `character()` si la
# separacion no se explica solo por el tipo.
.duplicadas_separadas_por_tipo <- function(miembros, presentes, propio, otro,
                                           resumen_otro, exigir_todas = FALSE) {
  if (length(miembros) < 2L) return(character())
  sigue <- miembros[.nombres_para_operar(miembros) %in% presentes]
  if (length(sigue) < 2L || (exigir_todas && length(sigue) < length(miembros))) {
    return(character())
  }
  tipos <- .tipos_declarados_deriva(otro, sigue)
  if (anyNA(tipos) || length(unique(tipos)) < 2L) return(character())
  grupos <- .grupo_duplicadas_deriva(resumen_otro, sigue)
  por_tipo <- .dividir_por_bytes(seq_along(sigue), tipos, drop = TRUE)
  for (indices in por_tipo) {
    if (length(indices) < 2L) next
    g <- grupos[indices]
    if (anyNA(g) || length(unique(g)) > 1L) return(character())
  }
  representantes <- vapply(por_tipo, function(indices) indices[[1L]], integer(1L))
  if (.resumenes_distintos_deriva(otro, sigue[representantes])) {
    return(character())
  }
  antes <- .tipos_declarados_deriva(propio, sigue)
  sigue[is.na(antes) | antes != tipos]
}

.tipos_declarados_deriva <- function(perfil, nombres) {
  columnas <- perfil$columnas
  if (!is.data.frame(columnas) ||
      !all(c("columna", "tipo_declarado") %in% names(columnas))) {
    return(rep(NA_character_, length(nombres)))
  }
  as.character(columnas$tipo_declarado)[match(
    .nombres_para_operar(nombres),
    .nombres_para_operar(as.character(columnas$columna))
  )]
}

# Si el perfil ya distingue los valores de estas columnas por lo que resume de
# cada una. Solo lo que no depende del tipo -faltantes y distintos- y, si las
# dos lo tienen, el rango numerico, que un entero y un doble comparten.
.resumenes_distintos_deriva <- function(perfil, nombres) {
  columnas <- perfil$columnas
  if (!is.data.frame(columnas) || length(nombres) < 2L) return(FALSE)
  filas <- match(
    .nombres_para_operar(nombres),
    .nombres_para_operar(as.character(columnas$columna))
  )
  if (anyNA(filas)) return(FALSE)
  for (campo in intersect(c("n_faltantes", "n_distintos", "minimo", "maximo"),
                          names(columnas))) {
    valores <- suppressWarnings(as.numeric(columnas[[campo]][filas]))
    valores <- valores[is.finite(valores)]
    if (length(valores) == length(filas) && length(unique(valores)) > 1L) {
      return(TRUE)
    }
  }
  FALSE
}

.columnas_con_tipo_deriva <- function(columnas, anterior, actual) {
  antes <- .tipos_declarados_deriva(anterior, columnas)
  despues <- .tipos_declarados_deriva(actual, columnas)
  paste0(
    "`", columnas, "` (", antes, " a ", despues, ")", collapse = ", "
  )
}

# `se_unio`: algun par del grupo nuevo no estaba en un mismo grupo antes,
# porque una de sus columnas no existia o porque estaban en grupos distintos.
.grupo_duplicadas_se_unio <- function(miembros, existian, resumen_anterior) {
  if (!length(miembros)) return(TRUE)
  if (!all(.nombres_para_operar(miembros) %in% existian)) return(TRUE)
  grupos <- .grupo_duplicadas_deriva(resumen_anterior, miembros)
  anyNA(grupos) || length(unique(grupos)) > 1L
}

# La regla de "alcanza el umbral", escrita UNA vez. Estaba escrita de dos
# maneras en este mismo archivo: los faltantes y la cardinalidad comparaban con
# tolerancia y el rango y los patrones sin ella, asi que dos pares que publican
# la misma magnitud recibian veredictos distintos segun el aspecto. La
# documentacion publica un unico umbral para todos.
#
# Dos condiciones, y la primera importa tanto como la segunda:
#   - una magnitud por debajo del ruido de la coma flotante NO es un cambio,
#     por chico que sea el umbral. Sin esto, un umbral menor que la tolerancia
#     hacia que un delta CERO entrara por la rama de "significativo".
#   - y el umbral se compara con tolerancia, porque 0,70 - 0,65 da
#     0,049999999999999933 y 0,75 - 0,70 da 0,050000000000000044.
.alcanza_umbral_deriva <- function(magnitud, umbral) {
  # La tolerancia es RELATIVA al umbral: absorbe el error de la resta -0,70
  # menos 0,65 da 0,049999999999999933- sin mover el corte cuando el umbral es
  # chico o cero.
  # Escala con las MAGNITUDES en juego, no con un piso de 1: el error de la
  # resta es del orden de `eps * max(|a|, |b|)`, y un piso fijo se traga
  # cambios reales cuando el umbral es diminuto.
  tolerancia <- sqrt(.Machine$double.eps) * max(abs(magnitud), abs(umbral))
  if (length(magnitud) != 1L || is.na(magnitud)) return(FALSE)
  if (is.infinite(magnitud)) return(TRUE)
  # Una diferencia EXACTAMENTE nula no es un cambio, con ningun umbral. Eso es
  # lo unico que hay que excluir: la primera version usaba un piso ABSOLUTO
  # -`abs(magnitud) > sqrt(.Machine$double.eps)`- y con eso borraba cambios
  # legitimamente diminutos, como un 1e-10 con `umbral = 0`, que la API deja
  # pedir. La tolerancia esta para estabilizar la comparacion CONTRA EL CORTE,
  # no para redefinir como cero toda magnitud pequena.
  if (magnitud == 0) return(FALSE)
  abs(magnitud) >= umbral - tolerancia
}

# Los dos objetos llevan su medicion fechada y la comparacion publica esas
# fechas en cada fila. Con los argumentos cambiados, la direccion publicada es
# la contraria de la serie medida -un hallazgo que se agravo sale `atenuado`, un
# patron que aparecio sale `desaparecido`- y la afirmacion contradice a las
# fechas de su propia fila. No se puede adivinar cual quiso poner quien llama:
# se para temprano y se dice como arreglarlo. Si alguna fecha falta o las dos
# son iguales, no hay nada que verificar y sigue como siempre.
.exigir_orden_temporal <- function(fecha_anterior, fecha_actual, funcion,
                                   declaradas = TRUE) {
  # Solo cuando las dos fechas las declaro quien llama: la de omision es la hora
  # de la corrida, y con dos perfiles hechos en la misma sesion el orden de los
  # relojes no dice nada. Lo atrapo la suite, sobre pruebas que perfilan dos
  # veces seguidas sin declarar fecha.
  if (!isTRUE(declaradas)) return(invisible(NULL))
  validas <- function(x) length(x) == 1L && !is.na(x) && is.finite(as.numeric(x))
  if (!validas(fecha_anterior) || !validas(fecha_actual)) return(invisible(NULL))
  # Se compara a la resolucion que el paquete PUBLICA -el segundo-, no a la del
  # reloj: dos perfiles hechos en el mismo segundo no son una serie, y la guarda
  # los rechazaba con un mensaje que imprimia dos veces la misma fecha. Lo
  # atrapo la suite, sobre una prueba que perfila dos veces seguidas.
  anterior_seg <- trunc(as.numeric(fecha_anterior))
  actual_seg <- trunc(as.numeric(fecha_actual))
  if (anterior_seg <= actual_seg) return(invisible(NULL))
  .detener(
    "`anterior` est\u00e1 fechado despu\u00e9s que `actual` (",
    format(fecha_anterior, "%Y-%m-%d %H:%M:%S"), " contra ",
    format(fecha_actual, "%Y-%m-%d %H:%M:%S"), "), as\u00ed que ", funcion,
    " publicar\u00eda la direcci\u00f3n del cambio al rev\u00e9s. Invertir los argumentos.",
    call. = FALSE
  )
}

# ---- Las dos capas de un perfil de una base ----------------------------------
#
# Un objeto de `perfilar_dbi()` trae dos universos: el resumen SQL, que el motor
# calcula sobre la tabla, y el perfil de muestra, que R calcula sobre las filas
# leidas. Pedir solo la muestra -como pedia esta funcion- tenia dos defectos
# medidos. Con 3000 filas nuevas que traian la mitad de `monto` en NULL y una
# muestra de 500 ordenada por `id`, la comparacion de las dos muestras no
# publicaba nada de los faltantes -la muestra era la misma de enero- aunque el
# resumen SQL de los dos lados los tenia exactos. Y el MISMO contenido entregado
# dos veces en otro orden publicaba deriva de faltantes en 12 de 25 corridas con
# `muestra = 100`: la proporcion de dos muestras chicas contra un umbral de
# cinco puntos. Cada aspecto se toma ahora del universo mas amplio que lo mide.
#
# Y no se convierte el resumen SQL en un perfil: medido, marcar la muestra como
# tabla entera para reusar la comparacion callaba esos mismos faltantes y
# convertia el ruido del muestreo de patrones y hallazgos en deriva (19 de 25).

# Que describe cada aspecto: el esquema y el conteo de la tabla, o lo que se
# midio sobre las filas que el perfil vio.
# El tipo y la unidad no son del esquema: salen de la clase con que R leyo las
# filas, y RSQLite decide la de una columna `NUMERIC` por las primeras que
# trae. Un lado que no cubre la tabla los rotula `muestra`; el tipo declarado,
# salvo que lo respalde el tipo del motor (ver `.tipo_declarado_deriva()`). Las
# filas, sin el total de la fuente, tampoco son de la tabla: ver la fila
# `filas`.
.ASPECTOS_ESQUEMA_DERIVA <- c("columna", "filas")
.ASPECTOS_FILAS_DERIVA <- c(
  "tipo_declarado", "tipo_inferido", "unidad", "faltantes", "cardinalidad",
  "alcance_resumen", "rango", "proteccion", "patron", "vocabulario", "hallazgo",
  "severidad_hallazgo", "conteo_hallazgo", "deriva_media", "deriva_dispersion",
  "deriva_categorias"
)

# Los estados con que el resumen SQL declara que una cifra no tiene valor.
# `no_aplica` no esta: dice que la cifra no existe para esa columna -el maximo
# de un texto-, que es lo mismo que un `NA` de memoria y se trata como tal.
.ESTADOS_SQL_SIN_VALOR <- c(
  "no_disponible", "no_solicitado", "no_medido", "omitido_por_costo",
  "omitido_por_privacidad", "omitida", "sin_valores"
)

# Una cifra del resumen SQL con su estado y su alcance, leidos de
# `resumen_tabla$sql`. La fila que manda es la que ya elige la corroboracion
# -la ultima medida-; si no hay ninguna medida, la ultima, para poder decir por
# que no hay valor. `estado = NA` si el resumen no registra esa cifra.
.cifra_sql_dbi <- function(resumen, columna, metrica) {
  cifra <- list(valor = NA, estado = NA_character_, alcance = NA_character_)
  if (!is.list(resumen) || !is.data.frame(resumen$columnas) ||
      !metrica %in% names(resumen$columnas)) {
    return(cifra)
  }
  clave <- .nombres_para_operar(columna)
  indice <- match(clave, .nombres_para_operar(as.character(resumen$columnas$columna)))
  if (is.na(indice)) return(cifra)
  cifra$valor <- resumen$columnas[[metrica]][[indice]]
  sql <- resumen$sql
  if (!is.data.frame(sql) ||
      !all(c("columna", "metrica", "estado") %in% names(sql))) {
    return(cifra)
  }
  fila <- .estado_corroborable_dbi(sql, columna, metrica)
  if (is.null(fila)) {
    filas <- which(.nombres_para_operar(as.character(sql$columna)) %in% clave &
                     as.character(sql$metrica) == metrica)
    if (!length(filas)) return(cifra)
    fila <- filas[[length(filas)]]
  }
  cifra$estado <- as.character(sql$estado[[fila]])
  if ("alcance" %in% names(sql)) cifra$alcance <- as.character(sql$alcance[[fila]])
  if ("motivo" %in% names(sql)) cifra$motivo <- as.character(sql$motivo[[fila]])
  cifra$politica_ausencia <- .politica_ausencia_cifra_dbi(
    resumen, columna, metrica
  )
  cifra
}

# Las cifras de las que un centinela declarado sale, y las que cambia el
# universo declarado de una columna (`columnas_opcionales`, `aplicabilidad`).
.CIFRAS_SIN_CENTINELAS_DBI <- c(
  "minimo", "maximo", "media", "mediana", "desvio", "n_ceros", "n_negativos"
)
.CIFRAS_UNIVERSO_OPCIONAL_DBI <- c("n_faltantes", "prop_faltantes")
.CIFRAS_UNIVERSO_APLICABLE_DBI <- c(
  "n_validos", "n_faltantes", "prop_faltantes", "n_distintos",
  "tasa_distintos", "moda", "frecuencia_moda", .CIFRAS_SIN_CENTINELAS_DBI
)

# Que dice un resumen de tabla sobre la politica de ausencia declarada y una
# cifra suya. `"sin_aplicar"`: la politica se declaro y la cifra se calculo sin
# ella. `"aplicada"`: se calculo con ella, y la politica saco algo de la cuenta.
# `NA`: la politica no toca esa cifra.
#
# Un resumen que aplica la politica lo dice por columna en
# `meta$politica_ausencia`. Uno que no la aplicaba lo decia para la tabla
# entera, con una fila `degradado` por argumento en su cobertura; esa fila es
# lo que se lee de un objeto guardado, sin saber de versiones. Bajo
# `muestra_motor` la fila tambien estaba y no era cierta -ese resumen salia de
# `perfilar()` sobre la muestra, que si aplica la politica-: ahi no se lee.
.politica_ausencia_cifra_dbi <- function(resumen, columna, metrica) {
  if (!is.list(resumen)) return(NA_character_)
  meta <- if (is.list(resumen$meta)) resumen$meta else list()
  clave <- .nombres_para_operar(columna)
  politica <- meta[["politica_ausencia", exact = TRUE]]
  if (is.list(politica)) {
    de <- function(nombre) {
      .nombres_para_operar(as.character(politica[[nombre]]))
    }
    sin_aplicar <- politica[["sin_aplicar"]]
    pendiente <- function(nombre) {
      is.data.frame(sin_aplicar) && nrow(sin_aplicar) > 0L && any(
        as.character(sin_aplicar$politica) == nombre &
          .nombres_para_operar(as.character(sin_aplicar$columna)) %in% clave
      )
    }
    numero <- function(campo) {
      if (!is.data.frame(resumen$columnas) ||
          !campo %in% names(resumen$columnas)) return(NA_real_)
      indice <- match(
        clave, .nombres_para_operar(as.character(resumen$columnas$columna))
      )
      if (is.na(indice)) return(NA_real_)
      suppressWarnings(as.numeric(resumen$columnas[[campo]][[indice]]))
    }
    if (metrica %in% .CIFRAS_SIN_CENTINELAS_DBI) {
      if (pendiente("sentinelas_numericos")) return("sin_aplicar")
      if (clave %in% de("sentinelas_numericos") &&
          isTRUE(numero("n_valores_excluidos_resumen") > 0)) {
        return("aplicada")
      }
    }
    if (metrica %in% .CIFRAS_UNIVERSO_OPCIONAL_DBI) {
      if (pendiente("columnas_opcionales")) return("sin_aplicar")
      if (clave %in% de("columnas_opcionales") &&
          isTRUE(numero("n_aplicables") < numero("n"))) {
        return("aplicada")
      }
    }
    if (metrica %in% .CIFRAS_UNIVERSO_APLICABLE_DBI) {
      if (pendiente("aplicabilidad")) return("sin_aplicar")
      if (clave %in% de("aplicabilidad") &&
          isTRUE(numero("n_aplicables") < numero("n"))) {
        return("aplicada")
      }
    }
    return(NA_character_)
  }
  cobertura <- resumen$cobertura
  if (!is.data.frame(cobertura) ||
      !all(c("bloque", "elemento", "estado") %in% names(cobertura)) ||
      identical(as.character(meta$universo), "muestra_motor")) {
    return(NA_character_)
  }
  declaradas <- as.character(cobertura$elemento[
    as.character(cobertura$bloque) == "resumen_tabla" &
      as.character(cobertura$estado) == "degradado"
  ])
  if (("sentinelas_numericos" %in% declaradas &&
       metrica %in% .CIFRAS_SIN_CENTINELAS_DBI) ||
      ("columnas_opcionales" %in% declaradas &&
       metrica %in% .CIFRAS_UNIVERSO_OPCIONAL_DBI) ||
      ("aplicabilidad" %in% declaradas &&
       metrica %in% .CIFRAS_UNIVERSO_APLICABLE_DBI)) {
    return("sin_aplicar")
  }
  NA_character_
}

# La regla, en un solo lugar, de cuando dos cifras SQL se pueden comparar. La
# usan la deriva y `comparar_equivalencia()`. Devuelve `NA` si se pueden comparar
# y, si no, el motivo: `estado_sql:<anterior>_vs_<actual>` cuando alguna no tiene
# valor o no se midio igual -`calculado` contra `estimado_motor`- y
# `universo_distinto:<anterior>_vs_<actual>` cuando se midieron sobre filas
# distintas -la tabla entera contra la muestra de `muestra_motor`-. Con
# `exigir_tabla`, ademas, las dos tienen que estar calculadas sobre la tabla
# entera: la deriva afirma cambios de la tabla, y dos estimaciones -dos muestras
# del motor, dos HyperLogLog- no la describen. `comparar_equivalencia()` no lo
# exige: compara datos, y dos cifras medidas igual se comparan.
# `politica_ausencia:<anterior>_vs_<actual>` cuando un lado calculo la cifra
# sin la politica de ausencia declarada y el otro con ella (ver
# `.politica_ausencia_cifra_dbi()`): la tabla puede ser la misma, y la
# diferencia es de como se midio.
.motivo_cifras_sql_no_comparables <- function(anterior, actual,
                                              exigir_tabla = TRUE) {
  etiqueta <- function(x) if (length(x) != 1L || is.na(x)) "sin_estado" else x
  estado_a <- anterior$estado
  estado_b <- actual$estado
  # Sin la cifra en algun lado, decide el valor, como entre dos perfiles.
  if (identical(estado_a, "no_aplica") || identical(estado_b, "no_aplica")) {
    return(NA_character_)
  }
  motivo_estado <- paste0(
    "estado_sql:", etiqueta(estado_a), "_vs_", etiqueta(estado_b)
  )
  if (is.na(estado_a) || is.na(estado_b) ||
      any(c(estado_a, estado_b) %in% .ESTADOS_SQL_SIN_VALOR)) {
    return(motivo_estado)
  }
  if (!identical(anterior$alcance, actual$alcance)) {
    return(paste0(
      "universo_distinto:", etiqueta(anterior$alcance), "_vs_",
      etiqueta(actual$alcance)
    ))
  }
  # Dos cifras de muestra describen las mismas filas solo si son la MISMA
  # muestra: medido, dos `muestra_motor` de la misma tabla daban siete
  # `materialmente_distinto` en `comparar_equivalencia()`. Lo dice la identidad
  # que el objeto declara de su muestra (`muestra`); sin ella, son dos muestras.
  if (!identical(anterior$alcance, "tabla_completa")) {
    identidad_a <- anterior$muestra
    identidad_b <- actual$muestra
    if (length(identidad_a) != 1L || length(identidad_b) != 1L ||
        is.na(identidad_a) || !identical(identidad_a, identidad_b)) {
      return("universo_distinto:muestras_independientes")
    }
  }
  politicas <- c(
    anterior[["politica_ausencia", exact = TRUE]] %||% NA_character_,
    actual[["politica_ausencia", exact = TRUE]] %||% NA_character_
  )
  if (length(politicas) == 2L && !anyNA(politicas) &&
      !identical(politicas[[1L]], politicas[[2L]])) {
    return(paste0(
      "politica_ausencia:", politicas[[1L]], "_vs_", politicas[[2L]]
    ))
  }
  if (!identical(estado_a, estado_b)) return(motivo_estado)
  if (exigir_tabla && !(identical(estado_a, "calculado") &&
                        identical(anterior$alcance, "tabla_completa"))) {
    return(motivo_estado)
  }
  NA_character_
}

# Si los patrones de un perfil se buscaron en todas las filas de la tabla. Una
# `muestra` declarada mayor que la tabla -`1e5` de `perfilar()` contra `Inf` de
# `perfilar_dbi()`- no cambia nada de lo que se midio.
.patrones_cubren_tabla <- function(perfil, muestra = .informacion_muestra_deriva(perfil)) {
  numero <- function(x) {
    if (is.null(x) || length(x) != 1L || is.na(x)) return(NA_real_)
    suppressWarnings(as.numeric(x))
  }
  efectiva <- numero(perfil$meta$muestra_efectiva)
  filas <- numero(perfil$meta$filas_totales)
  !isTRUE(muestra$es_muestra) && isTRUE(efectiva >= filas)
}

# Lo que la deriva necesita saber de cada lado: su perfil, su resumen SQL si es
# un objeto de `perfilar_dbi()`, si sus filas son la tabla entera y con que
# controlador se leyo.
.lado_deriva <- function(x, nombre) {
  resumen <- NULL
  # Un analisis lleva su perfil adentro, y eso es lo que se compara: lo demas
  # -mediciones, evaluacion, tablero- tiene su propia serie en
  # `historico_calidad()`.
  if (inherits(x, "analisis") && !inherits(x, "perfil")) {
    x <- x$perfil
    nombre <- paste0(nombre, "$perfil")
  }
  if (inherits(x, "perfil_dbi")) {
    if (is.null(x$perfil_muestra)) {
      .detener(
        "`", nombre, "` es un objeto de `perfilar_dbi()` sin perfil de muestra ",
        "(`bloque_muestra = \"solo_agregados\"`, o la muestra no se pudo leer): ",
        "no trae los tipos de sus columnas ni lo que se mide sobre las filas. ",
        "Volver a perfilar con `bloque_muestra = \"con_muestra\"`.",
        call. = FALSE
      )
    }
    if (is.list(x$resumen_tabla) && is.data.frame(x$resumen_tabla$columnas)) {
      resumen <- x$resumen_tabla
    }
    x <- x$perfil_muestra
    nombre <- paste0(nombre, "$perfil_muestra")
  }
  perfil <- .validar_perfil_deriva(x, nombre)
  muestra <- .informacion_muestra_deriva(perfil)
  origen <- perfil$meta$origen_dbi
  conexion <- if (is.list(origen) && is.list(origen$conexion)) {
    as.character(origen$conexion$clase_conexion)
  } else character()
  list(
    perfil = perfil, resumen = resumen, muestra = muestra,
    cubre = !isTRUE(muestra$es_muestra),
    patrones_cubren = .patrones_cubren_tabla(perfil, muestra),
    conexion = if (length(conexion)) conexion[[1L]] else NA_character_
  )
}

# El universo de la cifra de un lado en una fila de la deriva. Lo que describe
# el esquema o el conteo de la tabla es de la tabla entera; lo que se mide sobre
# las filas, de las filas que el perfil vio. Los patrones y el tipo inferido se
# buscan ademas sobre la `muestra` de `perfilar()`, que puede ser menor que la
# tabla en memoria. Configuraciones y la fila `muestra`: `NA`.
.universo_fila_deriva <- function(aspecto, lado, indice = NA_integer_) {
  if (aspecto %in% .ASPECTOS_ESQUEMA_DERIVA) return("tabla_completa")
  if (!aspecto %in% .ASPECTOS_FILAS_DERIVA) return(NA_character_)
  if (!isTRUE(lado$cubre)) return("muestra")
  if (identical(aspecto, "patron") && !isTRUE(lado$patrones_cubren)) {
    return("muestra")
  }
  if (identical(aspecto, "tipo_inferido") && length(indice) == 1L &&
      !is.na(indice)) {
    muestreado <- lado$perfil$columnas[["muestreado_tipo_inferido"]]
    if (!is.null(muestreado) && isTRUE(as.logical(muestreado[[indice]]))) {
      return("muestra")
    }
  }
  "tabla_completa"
}

# La cifra de tabla entera de un lado: la del resumen SQL si el lado es de una
# base -aunque su muestra cubra la tabla, para que las dos entregas se cuenten
# con el mismo motor-, la del perfil si sus filas son la tabla entera, y `NULL`
# si no hay ninguna.
.cifra_tabla_lado_deriva <- function(lado, columna, metrica, fila) {
  if (!is.null(lado$resumen)) return(.cifra_sql_dbi(lado$resumen, columna, metrica))
  if (!isTRUE(lado$cubre)) return(NULL)
  valor <- if (metrica %in% names(fila)) fila[[metrica]][[1L]] else NA
  list(
    valor = valor,
    estado = if (length(valor) != 1L || is.na(valor)) "no_aplica" else "calculado",
    alcance = "tabla_completa"
  )
}

# La proporcion de faltantes de un lado, con la definicion de lupa: los `NULL`
# y los disfrazados. Si las filas del lado son la tabla entera, la del perfil.
# Si es una muestra de una base, los `NULL` los cuenta el motor sobre toda la
# tabla y, cuando la cuenta nueva no esta disponible, los disfrazados se
# estiman sobre la muestra. La fila SQL nueva se usa solo si sus dos partes y
# su denominador son comparables sobre la tabla completa; una declaracion de
# aplicabilidad lo achica en la muestra, y entonces queda la estimacion de la
# muestra entera.
.faltantes_lado_deriva <- function(lado, fila, columna) {
  propio <- fila[["prop_faltantes_totales"]]
  estimado <- list(
    valor = propio, universo = if (isTRUE(lado$cubre)) "tabla_completa" else "muestra",
    nulos = NA_real_, disfrazados = NA_real_
  )
  # La cifra nueva vive en el resumen SQL y conserva el universo de la tabla.
  # Solo se usa si las tres partes llegan calculadas sobre la tabla completa;
  # una muestra no puede convertirse en cifra de tabla por tener un resumen.
  if (!is.null(lado$resumen)) {
    disfrazados_sql <- .cifra_sql_dbi(
      lado$resumen, columna, "n_faltantes_disfrazados"
    )
    nulos_sql <- .cifra_sql_dbi(lado$resumen, columna, "n_faltantes")
    total_sql <- .cifra_sql_dbi(lado$resumen, columna, "n")
    estados <- lapply(list(disfrazados_sql, nulos_sql, total_sql), function(x) {
      .motivo_cifras_sql_no_comparables(x, x)
    })
    n_total <- suppressWarnings(as.numeric(total_sql$valor))
    nulos <- suppressWarnings(as.numeric(nulos_sql$valor))
    disfrazados <- suppressWarnings(as.numeric(disfrazados_sql$valor))
    if (all(vapply(estados, is.na, logical(1L))) &&
        identical(disfrazados_sql$alcance, "tabla_completa") &&
        length(n_total) == 1L && is.finite(n_total) && n_total > 0 &&
        length(nulos) == 1L && is.finite(nulos) &&
        length(disfrazados) == 1L && is.finite(disfrazados)) {
      meta_perfil <- if (is.list(lado$perfil)) lado$perfil$meta else NULL
      declaradas <- .nombres_para_operar(as.character(c(
        if (is.list(meta_perfil)) meta_perfil$declaracion_aplicabilidad,
        if (is.list(meta_perfil)) meta_perfil$columnas_opcionales
      )))
      if (!(.nombres_para_operar(columna) %in% declaradas)) {
        return(list(
          valor = (nulos + disfrazados) / n_total,
          universo = "tabla_completa",
          nulos = nulos / n_total,
          disfrazados = disfrazados / n_total
        ))
      }
    }
  }
  if (isTRUE(lado$cubre) || is.null(lado$resumen)) return(estimado)
  nulos <- .cifra_sql_dbi(lado$resumen, columna, "prop_faltantes")
  de_tabla <- is.na(.motivo_cifras_sql_no_comparables(nulos, nulos)) &&
    is.numeric(nulos$valor) && isTRUE(is.finite(nulos$valor))
  disfrazados <- .valor_columna_deriva(fila, "prop_faltantes_disfrazados")
  # El denominador tiene que ser el mismo en las dos partes, medido del lado
  # SQL: el resumen del motor no aplica `aplicabilidad` ni `columnas_opcionales`
  # (`?perfilar_dbi`), asi que con una regla declarada sus `NULL` cuentan filas
  # que la regla excluye. Medido: 2900 filas fuera del universo daban
  # `faltantes 0 -> 0,9667 / error` rotulado `mixto`. Que la muestra no tenga
  # filas excluidas no lo arregla: la tabla si las tiene.
  declaradas <- .nombres_para_operar(as.character(c(
    lado$perfil$meta$declaracion_aplicabilidad, lado$perfil$meta$columnas_opcionales
  )))
  mismo_denominador <- !(.nombres_para_operar(columna) %in% declaradas) && isTRUE(
    .valor_columna_deriva(fila, "n_aplicables") == .valor_columna_deriva(fila, "n")
  )
  if (!de_tabla || !is.finite(disfrazados) || !mismo_denominador) {
    return(estimado)
  }
  list(
    valor = nulos$valor + disfrazados, universo = "mixto",
    nulos = nulos$valor, disfrazados = disfrazados
  )
}

# Severidad, evidencia y descripcion de un cambio de faltantes o de
# cardinalidad, para las dos capas: la regla es una sola aunque la cifra venga
# del perfil o del resumen SQL.
.cambio_metrica_deriva <- function(aspecto, anterior, actual, umbral_cambio,
                                   umbral_error, distintos = list(NA, NA)) {
  delta <- actual - anterior
  # Con tolerancia, como `detectar_deriva_calidad()` en `historico.R` y
  # `tablero-calidad.R` con los pesos. Sin ella la resta en coma flotante
  # decide el veredicto: 0,65 -> 0,70 da 0,049999999999999933 y
  # 0,70 -> 0,75 da 0,050000000000000044, asi que dos pares que publican
  # el mismo `delta = 0,05` recibian veredictos distintos. El comentario
  # de `historico.R` ya decia que compararlo con tolerancia en un archivo
  # y sin ella en otro no es una decision sino una inconsistencia, y este
  # archivo era el otro.
  significativo <- .alcanza_umbral_deriva(delta, umbral_cambio)
  # Que bajen los faltantes es una mejora, y por eso queda `ok`. La
  # cardinalidad no tiene una direccion buena: la regla del signo valia
  # igual para las dos, y un `id_tramite` unico que pasaba a tener la mitad
  # repetida -tasa de 1 a 0,5, diez umbrales- salia `ok` con
  # `significativo = TRUE`, mientras el arreglo inverso salia
  # `sospechoso`. Un cambio significativo de cardinalidad es sospechoso en
  # los dos sentidos, como el del rango, que tampoco tiene direccion.
  severidad <- if (!significativo) {
    "ok"
  } else if (aspecto == "cardinalidad") {
    "sospechoso"
  } else if (delta < 0) {
    "ok"
  } else if (.alcanza_umbral_deriva(delta, umbral_error)) {
    "error"
  } else {
    "sospechoso"
  }
  evidencia <- if (aspecto == "cardinalidad") {
    paste0(
      "Valores distintos: ", distintos[[1L]], " -> ", distintos[[2L]],
      "; tasas: ", .formatear_decimal_publicado(anterior, 4L),
      " -> ", .formatear_decimal_publicado(actual, 4L)
    )
  } else {
    paste0(
      "Cambio de ", .formatear_decimal_publicado(delta, 4L, signo = TRUE),
      " en escala [0, 1]."
    )
  }
  descripcion <- if (aspecto == "faltantes") {
    "Cambi\u00f3 la proporci\u00f3n de faltantes de la columna."
  } else {
    "Cambi\u00f3 la tasa de valores distintos de la columna."
  }
  list(
    delta = delta, significativo = significativo, severidad = severidad,
    evidencia = evidencia, descripcion = descripcion
  )
}

# La fila de un cambio de rango, para las dos capas. `NULL` si no cambio.
.cambio_rango_deriva <- function(rango_a, rango_b, umbral_cambio) {
  if ((is.null(rango_a) && is.null(rango_b)) ||
      (!is.null(rango_a) && !is.null(rango_b) &&
       .rangos_iguales_deriva(rango_a, rango_b))) {
    return(NULL)
  }
  magnitud <- .magnitud_rango(rango_a, rango_b)
  significativo <- .alcanza_umbral_deriva(magnitud, umbral_cambio)
  list(
    severidad = if (significativo) "sospechoso" else "ok",
    anterior = if (is.null(rango_a)) NA_character_ else rango_a$texto,
    actual = if (is.null(rango_b)) NA_character_ else rango_b$texto,
    magnitud = magnitud, significativo = significativo
  )
}

# El rango numerico de tabla entera de un lado: del resumen SQL, o del perfil
# que cubre la tabla. Las fechas no: el resumen SQL no calcula sus extremos, y
# del otro lado quedarian comparadas contra nada.
.rango_tabla_lado_deriva <- function(lado, minimo, maximo, fila, fechas = FALSE) {
  if (is.null(lado$resumen)) {
    if (!fechas) {
      fila$minimo_fecha <- NA_character_
      fila$maximo_fecha <- NA_character_
    }
    return(.rango_perfil(fila))
  }
  if (fechas) {
    return(.rango_perfil(data.frame(
      minimo = NA_real_, maximo = NA_real_,
      minimo_fecha = as.character(minimo$valor),
      maximo_fecha = as.character(maximo$valor), stringsAsFactors = FALSE
    )))
  }
  .rango_perfil(data.frame(
    minimo = suppressWarnings(as.numeric(minimo$valor)),
    maximo = suppressWarnings(as.numeric(maximo$valor)),
    minimo_fecha = NA_character_, maximo_fecha = NA_character_,
    stringsAsFactors = FALSE
  ))
}

# El motivo de una cifra SQL no comparable, con lo que el motor dijo de ella y,
# si un lado no la pidio, la metrica de `perfilar_dbi()` que falta: medido, un
# lado sin `basicos` dejaba el cambio de rango en
# `estado_sql:no_solicitado_vs_calculado`, sin decir que faltaba pedir.
.motivo_tabla_deriva <- function(motivo, anterior, actual, cifras) {
  if (is.na(motivo)) return(motivo)
  extra <- character()
  lados <- list(anterior = anterior, actual = actual)
  for (lado in names(lados)) {
    cifra <- lados[[lado]]
    if (identical(cifra$estado, "no_solicitado")) {
      grupo <- names(.CAMPOS_METRICA_DBI)[vapply(
        .CAMPOS_METRICA_DBI, function(x) any(cifras %in% x), logical(1L)
      )]
      extra <- c(extra, paste0(
        "el lado ", lado, " no pidi\u00f3 ",
        paste(cifras, collapse = " ni "),
        if (length(grupo)) paste0(": falta la m\u00e9trica `", grupo[[1L]], "`") else ""
      ))
    } else if (length(cifra$motivo) == 1L && !is.na(cifra$motivo) &&
               isTRUE(cifra$estado %in% .ESTADOS_SQL_SIN_VALOR)) {
      extra <- c(extra, paste0(lado, ": ", cifra$motivo))
    }
  }
  if (!length(extra)) return(motivo)
  paste0(motivo, " (", paste(unique(extra), collapse = "; "), ")")
}

# Que es una columna para el vocabulario: la regla que usan el perfil, para
# decidir que guarda, y la deriva, para decidir que compara.
# Si la columna `indice` de un perfil es BLOB: lo que el perfil declara de ella,
# con el predicado de la entrada (`.es_columna_blob()`, por `.tipo_declarado()`).
.columna_perfil_blob <- function(columnas, indice) {
  "tipo_declarado" %in% names(columnas) &&
    identical(as.character(columnas[["tipo_declarado"]][[indice]]), "blob")
}

.clase_vocabulario <- function(columnas, indice, umbral_alta_cardinalidad) {
  fila <- columnas[indice, , drop = FALSE]
  distintos <- .valor_columna_deriva(fila, "n_distintos")
  # Un BLOB tiene vocabulario como un texto: sus valores se guardan con su
  # clave de bytes (`.vocabulario_perfil()`), que solo se compara con la de otro
  # BLOB (`.comparar_vocabulario_deriva()`).
  es_blob <- .columna_perfil_blob(columnas, indice)
  if (!(isTRUE(.almacenamiento_caracter_equivalencia(columnas, indice)) ||
        es_blob) || !isTRUE(distintos >= 1)) {
    return("no_aplica")
  }
  tasa <- .valor_columna_deriva(fila, "tasa_distintos")
  umbral <- suppressWarnings(as.numeric(umbral_alta_cardinalidad))
  alta <- length(umbral) == 1L && isTRUE(tasa > umbral) &&
    distintos >= .min_distintos_alta_cardinalidad
  if (alta || (distintos >= 2 && isTRUE(tasa >= 1))) return("identificador")
  # Un texto con valores largos no es una categoria -es texto libre-, y sus
  # valores son los que mas pesan: medido, 20 columnas de 20 valores de diez mil
  # caracteres llevaban el perfil de 1,7 a 5,7 MB, el 74 % en el vocabulario.
  largo <- .valor_columna_deriva(fila, "longitud_maxima")
  if (isTRUE(largo > .MAX_LARGO_VALOR_VOCABULARIO)) return("texto_largo")
  if (distintos > .MAX_VALORES_VOCABULARIO) return("abierto")
  "vocabulario"
}

# El vocabulario de una columna en un lado de la deriva, y si se puede comparar.
# Se compara el de las columnas de texto o factor que el perfil guardo y que no
# tienen la cardinalidad alta con que el perfil ya decide su hallazgo
# `alta_cardinalidad` -tasa de distintos sobre `umbral_alta_cardinalidad`, con
# al menos `.min_distintos_alta_cardinalidad` valores-, ni todos sus valores
# distintos: en una columna de casi todos valores distintos cada entrega trae
# valores nuevos por naturaleza, y compararlos seria una alarma por entrega.
# Medido: con trece filas y despues tres, `cedula` e `id_tramite` -tres valores,
# menos de diez- entraban como vocabulario. `estado` es `comparable`,
# `identificador` (cardinalidad alta o todos distintos), `abierto` (mas valores
# que los que se guardan, sin ser identificador), `protegido` (la proteccion o
# `incluir_valores = FALSE` no lo guardan) o `no_aplica` (no es texto, o no
# tiene valores).
.vocabulario_lado_deriva <- function(perfil, indice) {
  fila <- perfil$columnas[indice, , drop = FALSE]
  clase <- .clase_vocabulario(
    perfil$columnas, indice, perfil$meta$umbral_alta_cardinalidad
  )
  distintos <- .valor_columna_deriva(fila, "n_distintos")
  if (!identical(clase, "vocabulario")) {
    return(list(estado = clase, distintos = distintos))
  }
  protegido <- ("dato_personal_protegido" %in% names(fila) &&
    isTRUE(as.logical(fila[["dato_personal_protegido"]][[1L]]))) ||
    .nombres_para_operar(as.character(fila[["columna"]][[1L]])) %in%
      .nombres_para_operar(as.character(perfil$general$vocabulario_protegido))
  if (protegido || isFALSE(perfil$meta$incluir_valores)) {
    return(list(estado = "protegido", distintos = distintos))
  }
  vocabulario <- perfil$general$vocabulario
  tabla <- vocabulario[
    .nombres_para_operar(as.character(vocabulario$columna)) %in%
      .nombres_para_operar(as.character(fila[["columna"]][[1L]])), ,
    drop = FALSE
  ]
  # Con la columna guardada y sin filas, sus valores se agruparon en mas de los
  # que se guardan: es un dominio abierto.
  if (!nrow(tabla)) return(list(estado = "abierto", distintos = distintos))
  list(estado = "comparable", distintos = distintos, tabla = tabla)
}

# El cambio de vocabulario entre dos lados. Se gradua por la proporcion de las
# filas que llevan valores que el otro lado no tenia -la mayor de las dos
# direcciones-, no por el corrimiento de proporciones entre los valores que
# siguen: medido, la misma distribucion de cuatro categorias remuestreada en
# 200 filas corre la distancia de variacion total 0,06 de mediana de una
# entrega a la otra, y pasa `umbral_cambio` en 31 de 50: esa alarma seria del
# azar. `NULL` si no cambio el conjunto de valores.
#
# Tres reglas mas, cada una medida:
#
# * El denominador son TODAS las filas de cada entrega (`n_anterior`,
#   `n_actual`), con sus faltantes, como dice la ayuda. Sobre los valores
#   presentes, un valor cambiado en 1 de 1000 filas -las otras 999 faltantes-
#   salia `error` con `delta` 1.
# * Un valor que esta en un solo lado puede faltar del otro solo por azar si
#   es raro y el otro lado es chico. Con la probabilidad de azar sobre 0,01
#   -ver el calculo abajo- el valor no cuenta para la severidad y sigue
#   nombrado en la evidencia. Igual con los desaparecidos. Medido: una entrega
#   de 30 filas contra otra de 300 de la misma poblacion, con una categoria
#   del 5 %, daba `sospechoso` en el 14 % de las replicas.
# * Si los dos vocabularios son el mismo salvo espacios en los bordes y
#   mayusculas, cambio la forma y no los valores: la fila sale `ok` y lo dice.
#   Medido: aplicar `recortar_espacios`, que el propio plan recomienda,
#   publicaba un `error` de vocabulario con `delta` 1.
.cambio_vocabulario_deriva <- function(anterior, actual, n_anterior, n_actual,
                                       umbral_cambio, umbral_error) {
  clave_a <- .nombres_para_operar(anterior$valor)
  clave_b <- .nombres_para_operar(actual$valor)
  aparecidos <- !clave_b %in% clave_a
  desaparecidos <- !clave_a %in% clave_b
  if (!any(aparecidos) && !any(desaparecidos)) return(NULL)
  filas <- function(n, tabla) {
    n <- suppressWarnings(as.numeric(n))
    if (length(n) == 1L && is.finite(n) && n > 0) n else sum(tabla$frecuencia)
  }
  n_anterior <- filas(n_anterior, anterior)
  n_actual <- filas(n_actual, actual)
  proporcion_a <- anterior$frecuencia / n_anterior
  proporcion_b <- actual$frecuencia / n_actual
  # Un valor que esta en un solo lado puede faltar del otro por azar. Si las
  # dos entregas salen de la misma poblacion, cada una de sus `k` filas cae en
  # el lado donde aparecio con probabilidad `n_ese_lado / (n_anterior +
  # n_actual)`: que caigan todas ahi tiene probabilidad esa fraccion a la `k`.
  # Por encima de 0,01 el valor no cuenta para la severidad. Estimar `p` con
  # la proporcion del lado donde aparecio -`(1 - p)^n_otro`- la infla, porque
  # se lo mira justo por faltar del otro lado: con 40 filas por lado, 2 a 3 %
  # de las replicas de una misma poblacion daban alarma.
  total <- n_anterior + n_actual
  azar_b <- (n_actual / total)^actual$frecuencia > 0.01
  azar_a <- (n_anterior / total)^anterior$frecuencia > 0.01
  masa_aparecida <- sum(proporcion_b[aparecidos])
  masa_desaparecida <- sum(proporcion_a[desaparecidos])
  masa <- max(masa_aparecida, masa_desaparecida)
  forma <- .clave_forma_texto
  solo_forma <- setequal(forma(anterior$valor), forma(actual$valor))
  contada <- if (solo_forma) 0 else max(
    sum(proporcion_b[aparecidos & !azar_b]),
    sum(proporcion_a[desaparecidos & !azar_a])
  )
  claves <- unique(c(clave_a, clave_b))
  repartida <- function(proporcion, clave) {
    p <- proporcion[match(claves, clave)]
    p[is.na(p)] <- 0
    p
  }
  distancia <- sum(abs(repartida(proporcion_a, clave_a) -
                         repartida(proporcion_b, clave_b))) / 2
  significativo <- .alcanza_umbral_deriva(contada, umbral_cambio)
  severidad <- if (!significativo) {
    "ok"
  } else if (.alcanza_umbral_deriva(contada, umbral_error)) {
    "error"
  } else {
    "sospechoso"
  }
  fmt <- function(x) .formatear_decimal_publicado(x, 4L)
  valores <- function(tabla, proporcion, cuales, azar) {
    if (!any(cuales)) return("ninguno")
    paste0(
      tabla$valor[cuales], " (", fmt(proporcion[cuales]),
      ifelse(azar[cuales], ", puede faltar del otro lado por azar", ""), ")",
      collapse = " | "
    )
  }
  evidencia <- paste0(
    "Aparecieron: ", valores(actual, proporcion_b, aparecidos, azar_b),
    ". Desaparecieron: ", valores(anterior, proporcion_a, desaparecidos, azar_a),
    ". Proporci\u00f3n de filas con valores que la otra entrega no ten\u00eda: ",
    fmt(masa_aparecida), " en la actual y ", fmt(masa_desaparecida),
    " en la anterior; distancia de variaci\u00f3n total entre las dos ",
    "distribuciones: ", fmt(distancia), "."
  )
  if (solo_forma) {
    evidencia <- paste(
      "El vocabulario cambi\u00f3 solo de forma -espacios en los bordes o",
      "may\u00fasculas-: cada valor nuevo es uno anterior escrito de otra manera.",
      evidencia
    )
  } else if (any(aparecidos & azar_b) || any(desaparecidos & azar_a)) {
    evidencia <- paste(
      evidencia, "Los valores que pueden faltar por azar -raros, frente a una",
      "entrega chica- no cuentan para la severidad."
    )
  }
  list(
    severidad = severidad, significativo = significativo, masa = masa,
    anterior = paste(anterior$valor, collapse = " | "),
    actual = paste(actual$valor, collapse = " | "),
    evidencia = evidencia
  )
}

# El cotejamiento de una columna en un lado (`NA` si no se leyo).
.cotejamiento_lado_deriva <- function(lado, columna) {
  tabla <- if (is.list(lado$resumen)) lado$resumen$meta$cotejamientos else NULL
  if (!is.data.frame(tabla) || !nrow(tabla)) return(NA_character_)
  indice <- match(.nombres_para_operar(columna),
                  .nombres_para_operar(as.character(tabla$columna)))
  if (is.na(indice)) NA_character_ else as.character(tabla$cotejamiento[[indice]])
}

# El tipo de una columna como lo declara el motor de un lado (`NA` si el lado
# no es de una base o no lo guarda).
.tipo_motor_lado_deriva <- function(lado, columna) {
  tipos <- if (is.list(lado$resumen)) lado$resumen$meta$tipos_motor else NULL
  if (!is.data.frame(tipos) || !nrow(tipos)) return(NA_character_)
  indice <- match(.nombres_para_operar(columna),
                  .nombres_para_operar(as.character(tipos$columna)))
  if (is.na(indice)) NA_character_ else as.character(tipos$tipo[[indice]])
}

# Que dice un cambio de `tipo_declarado` y de que filas sale. Si los dos lados
# cubren la tabla, el tipo del perfil es el de la tabla, como siempre. Si no, el
# del perfil es el de las filas leidas: entre dos entregas del mismo
# controlador, el tipo que declara el motor decide -igual, no hay cambio de
# tipo; distinto, el cambio es de la tabla-; si no hay tipo del motor, la fila
# queda rotulada `muestra`.
.tipo_declarado_deriva <- function(lado_a, lado_b, nombre_a, nombre_b) {
  if (isTRUE(lado_a$cubre) && isTRUE(lado_b$cubre)) {
    return(list(omitir = FALSE, universo = NULL, evidencia = ""))
  }
  motor_a <- .tipo_motor_lado_deriva(lado_a, nombre_a)
  motor_b <- .tipo_motor_lado_deriva(lado_b, nombre_b)
  mismo <- !is.na(motor_a) && !is.na(motor_b) &&
    identical(lado_a$conexion, lado_b$conexion)
  if (mismo && identical(.minusculas_ascii(motor_a), .minusculas_ascii(motor_b))) {
    return(list(omitir = TRUE))
  }
  universo <- function(lado) {
    if (mismo || isTRUE(lado$cubre)) "tabla_completa" else "muestra"
  }
  list(
    omitir = FALSE, universo = c(universo(lado_a), universo(lado_b)),
    evidencia = if (mismo) {
      paste0("Tipo que declara el motor: ", motor_a, " -> ", motor_b, ".")
    } else ""
  )
}

# La familia de tipo de una columna, para no comparar extremos ni conteos de
# distintos entre representaciones distintas: un booleano contra un entero 0/1,
# un texto contra una fecha o un entero. Medido: DuckDB `BOOLEAN` contra
# SQLite `INTEGER` con los mismos valores publicaba `rango [0, 1] -> NA /
# sospechoso`, y un `INTEGER` que pasa a `TEXT` con las mismas cifras, lo mismo.
.familia_tipo_deriva <- function(tipo) {
  tipo <- if (length(tipo) == 1L) as.character(tipo) else NA_character_
  if (is.na(tipo)) return(NA_character_)
  if (tipo %in% c("entero", "doble", "integer64")) return("numero")
  if (tipo %in% c("texto", "factor", "factor-ordenado")) return("texto")
  if (tipo %in% c("fecha", "fecha-hora")) return("fecha")
  tipo
}

# Cuantas filas leyo un perfil en memoria y cuantas tiene su tabla.
# `perfilar()` lee entera la tabla que no supera `muestra` ni
# `max_celdas_muestra / columnas`; si no, elige filas por su huella, y los
# diagnosticos que muestrean -el dominio, los patrones, el tipo inferido, los
# formatos de fecha- solo miran esas. `NULL` si el perfil sale de una base -su
# muestra tiene su propio mecanismo- o si no declara las dos cifras (un perfil
# de otra version): ahi no se sabe, y la comparacion queda como estaba.
.lectura_memoria_deriva <- function(lado) {
  if (isTRUE(lado$muestra$es_dbi)) return(NULL)
  numero <- function(x) {
    if (is.null(x) || length(x) != 1L || is.na(x)) return(NA_real_)
    suppressWarnings(as.numeric(x))
  }
  meta <- lado$perfil$meta
  filas <- numero(meta$muestra_efectiva)
  total <- numero(meta$filas_totales)
  if (!is.finite(filas) || !is.finite(total)) return(NULL)
  list(filas = filas, total = total, cubre = filas >= total)
}

# La misma lectura para el lado de `perfilar_dbi()` cuando el otro es un perfil
# en memoria. Su perfil de muestra es un perfil en memoria de las filas que
# trajo de la base: leyo `muestra_efectiva` de las `filas_totales_fuente` de la
# tabla (el `COUNT(*)`). Sin esto la comparacion mixta no tenia regla: medido,
# una tabla de DuckDB leida entera contra la misma en memoria con `muestra =
# 100` publicaba `tipo_inferido texto -> doble / error`, el rango y el alcance
# del resumen como cambios y dos hallazgos `aparecido` que salian de la
# muestra en memoria. Entre dos objetos de una base no se usa: su muestra
# tiene su propio mecanismo. `NULL` si no declara las dos cifras.
.lectura_dbi_deriva <- function(lado) {
  numero <- function(x) {
    if (is.null(x) || length(x) != 1L || is.na(x)) return(NA_real_)
    suppressWarnings(as.numeric(x))
  }
  filas <- numero(lado$perfil$meta$muestra_efectiva)
  total <- numero(lado$muestra$filas_totales_fuente)
  if (!is.finite(filas) || !is.finite(total)) return(NULL)
  list(filas = filas, total = total, cubre = filas >= total)
}

# Dos perfiles en memoria que no leyeron la misma cantidad de filas, con al
# menos uno que leyo una muestra de su tabla. Queda declarado con la fila
# `muestra`, y lo que un perfil en memoria calcula sobre la muestra -los
# patrones y el tipo inferido- no se compara como cambio de la tabla. Con la
# misma cantidad de filas leidas no hay fila `muestra`. Los hallazgos no
# dependen de esto: los decide `.otra_lectura_lo_habria_visto()`, con cualquier
# cantidad de filas.
.lectura_memoria_distinta <- function(lectura_a, lectura_b) {
  if (is.null(lectura_a) || is.null(lectura_b)) return(FALSE)
  if (identical(lectura_a$filas, lectura_b$filas)) return(FALSE)
  !lectura_a$cubre || !lectura_b$cubre
}

# Unidades de `n_evaluados` que cuentan, a lo sumo, una por fila: evaluar mas
# de ellas que filas tiene la muestra prueba que el diagnostico leyo mas alla
# de la muestra. Un par de filas (`par`), una columna o un formato no lo
# prueban.
.UNIDADES_POR_FILA_DERIVA <- c(
  "fila", "valor", "valor_positivo", "valor_distinto"
)

# Sobre que filas calcula `perfilar()` cada tipo de hallazgo cuando la tabla no
# se lee entera. Cada tipo esta en una de las dos listas, y una prueba recorre
# todos los tipos que emite el paquete y falla si uno no esta en exactamente
# una: un diagnostico nuevo obliga a decidir.
#
# Los de columna entera estan MEDIDOS, no leidos del codigo: con una muestra de
# la cuarta parte de la tabla, el perfil publica el hallazgo -o deja de
# publicarlo- por filas que estan todas fuera de la muestra. Se midio de dos
# maneras: borrando de la tabla las filas alcanzadas que caian en la muestra, y
# cambiando una tabla solo en filas de fuera de la muestra, con las de la
# muestra identicas.
.TIPOS_HALLAZGO_COLUMNA_ENTERA_DERIVA <- c(
  "alta_cardinalidad", "casi_clave", "casi_constante",
  "casi_duplicados_vocabulario", "ceros_no_permitidos", "clave_con_ausentes",
  "clave_no_unica", "codificacion_invalida", "columnas_duplicadas",
  "constante", "controles_invisibles", "desviacion_benford", "entidades_html",
  "espacios_sobrantes", "faltantes", "faltantes_conjuntos",
  "faltantes_disfrazados", "fecha_invalida", "filas_duplicadas",
  "filas_vacias", "identificador_con_ausentes", "largo_codigo_inconsistente",
  "mayusculas_inconsistentes", "negativos_no_permitidos",
  "normalizacion_unicode", "outliers", "posible_ausencia_estructural",
  "posible_centinela_numerico", "posible_identificador",
  "serie_acumulada_retrocede", "valor_concentrado", "valores_no_finitos"
)

# Los que leen la muestra. Los ocho primeros estan medidos: con la misma
# prueba, el perfil no ve la fila de fuera de la muestra. El resto no se pudo
# medir y queda aca porque es lo seguro: un tipo que no esta en la lista de
# columna entera -tampoco uno que no este en ninguna- se trata como de muestra.
.TIPOS_HALLAZGO_MUESTRA_DERIVA <- c(
  "valor_fuera_dominio", "fecha_centinela", "fecha_futura", "patron_raro",
  "formatos_fecha_mixtos", "anio_de_dos_digitos", "formato_fecha_ambiguo",
  "tipo_declarado_distinto",
  "apilamiento", "ausencia_dependiente", "bloqueo_por_con_perdida",
  "celdas_multivaluadas", "codificacion_rota", "coordenada_fuera_dominio",
  "crs_no_declarado", "dato_personal_posible", "digito_verificador_invalido",
  "duplicados_aproximados", "duplicados_exactos_columnas",
  "duplicados_exactos_normalizados", "escala_mixta",
  "fecha_fallecimiento_fuera_rango", "fecha_nacimiento_fuera_rango",
  "fecha_partida_columnas", "geometria_invalida", "geometria_vacia",
  "hora_invalida", "integer64_fuera_precision_double", "monedas_mixtas",
  "nombres_columnas_problematicos", "numero_como_texto",
  "regla_silencia_ausencia", "relacion_aritmetica_columnas",
  "relacion_funcional_columnas", "relacion_orden_columnas",
  "separadores_en_campo", "texto_truncado", "tipo_compuesto_no_analizado",
  "tipos_geometria_mixtos", "unidades_mixtas", "valor_fuera_de_aplicabilidad",
  "valores_subnormales", "variantes_equifrecuentes_vocabulario",
  "zona_horaria_fecha_hora"
)

# Que tipos de hallazgo se calculan igual sea cual sea la compuerta de su
# columna (`.compuertas_deriva()`). Cada tipo esta en una de las dos listas, y
# una prueba recorre todos los que emite el paquete y falla si uno no esta en
# exactamente una.
#
# Los que no dependen de la compuerta estan MEDIDOS, no leidos del codigo, y
# variando todas las decisiones a la vez: en cuatro columnas de texto -numeros,
# numeros con coma decimal y fechas con centinela de fecha, las tres con el
# 80,5 % de validos, y fechas con unas pocas en formato compacto- se busca una
# muestra cuyo tipo inferido o cuyos formatos de fecha no sean los de la
# lectura de la tabla entera, y el hallazgo sale igual en los dos perfiles de
# la misma tabla: presente en los dos, con la misma severidad y las mismas
# cuentas. Un tipo esta aca solo si salio igual en las cuatro.
.TIPOS_HALLAZGO_SIN_COMPUERTA_DERIVA <- c(
  "espacios_sobrantes", "controles_invisibles", "entidades_html",
  "codificacion_invalida", "mayusculas_inconsistentes",
  "normalizacion_unicode", "columnas_duplicadas"
)

# Los que la compuerta habilita o condiciona. Los ocho primeros estan medidos:
# con la misma prueba, el hallazgo no sale igual en los dos perfiles (los
# faltantes disfrazados buscan el centinela de fecha solo si el tipo inferido
# es fecha, y arrastran a los faltantes y al vocabulario). El resto no se pudo
# medir y queda aca porque es lo seguro: un tipo que no esta en la lista de
# arriba -tampoco uno que no este en ninguna- se trata como condicionado.
.TIPOS_HALLAZGO_CON_COMPUERTA_DERIVA <- c(
  "outliers", "posible_centinela_numerico", "ceros_no_permitidos",
  "negativos_no_permitidos", "identificador_con_ausentes", "faltantes",
  "faltantes_disfrazados", "casi_duplicados_vocabulario",
  "alta_cardinalidad", "anio_de_dos_digitos", "apilamiento",
  "ausencia_dependiente", "bloqueo_por_con_perdida", "casi_clave",
  "casi_constante", "celdas_multivaluadas", "clave_con_ausentes",
  "clave_no_unica", "codificacion_rota", "constante",
  "coordenada_fuera_dominio", "crs_no_declarado", "dato_personal_posible",
  "desviacion_benford", "digito_verificador_invalido",
  "duplicados_aproximados", "duplicados_exactos_columnas",
  "duplicados_exactos_normalizados", "escala_mixta", "faltantes_conjuntos",
  "fecha_centinela", "fecha_fallecimiento_fuera_rango", "fecha_futura",
  "fecha_invalida", "fecha_nacimiento_fuera_rango",
  "fecha_partida_columnas", "filas_duplicadas", "filas_vacias",
  "formato_fecha_ambiguo", "formatos_fecha_mixtos", "geometria_invalida",
  "geometria_vacia", "hora_invalida", "integer64_fuera_precision_double",
  "largo_codigo_inconsistente", "monedas_mixtas",
  "nombres_columnas_problematicos", "numero_como_texto", "patron_raro",
  "posible_ausencia_estructural", "posible_identificador",
  "regla_silencia_ausencia", "relacion_aritmetica_columnas",
  "relacion_funcional_columnas", "relacion_orden_columnas",
  "separadores_en_campo", "serie_acumulada_retrocede", "texto_truncado",
  "tipo_compuesto_no_analizado", "tipo_declarado_distinto",
  "tipos_geometria_mixtos", "unidades_mixtas", "valor_concentrado",
  "valor_fuera_de_aplicabilidad", "valor_fuera_dominio",
  "valores_no_finitos", "valores_subnormales",
  "variantes_equifrecuentes_vocabulario", "zona_horaria_fecha_hora"
)

# La compuerta: toda decision de columna que `perfilar()` toma sobre la muestra
# y le pasa a un diagnostico o a una cifra. En una columna cuyo tipo se infiere
# de sus valores son dos, y las dos quedan publicadas en el perfil:
# * el tipo inferido (`columnas$tipo_inferido`, con su estado), que decide si
#   corren los diagnosticos numericos y temporales, si se busca el centinela
#   de fecha y si se calculan el rango, la media y lo demas del resumen;
# * los formatos de fecha detectados (`formatos_fecha`), con los que se leen
#   las fechas: una fecha imposible en un formato que la muestra no vio no se
#   encuentra. De cada formato cuenta ademas su estado: `.parsear_fechas()`
#   solo convierte con los `confirmado`, y un formato que una muestra deja en
#   `candidato` y otra confirma cambia el resumen, el rango y el dominio de
#   toda la columna con los mismos formatos detectados.
# Los patrones y las filas de la muestra que leen el dominio y el patron raro
# tambien salen de la muestra, y tienen su propia regla. La convencion decimal
# de los numeros en texto se decide sobre la columna entera.
# Lo que se calcula sobre la columna entera depende asi, de segunda mano, de
# la muestra. Medido: con el 80,6 % de una columna de texto en numeros, una
# muestra infiere `doble` y otra `texto`, y los atipicos que siguen en la
# tabla salian resueltos; y con el mismo tipo `fecha`, una muestra que no ve
# ninguna fecha compacta no encuentra las imposibles.
# Devuelve, como nombres para operar, las columnas comunes cuya compuerta sale
# de la muestra en algun lado (`de_muestra`: el lado muestreo y el tipo de la
# columna se infirio de sus valores) y, de esas, las que no tienen la misma
# compuerta en los dos perfiles (`distinta`). Si el tipo se infirio de los
# valores lo decide `perfilar()` con `.tipo_se_infiere_de_los_valores()`, y
# aca se lee de lo que esa decision deja publicado
# (`.fila_infirio_tipo_de_los_valores()`): no hay otra regla escrita. En las
# demas columnas el tipo es el de su clase, sobre la columna entera, y la
# compuerta no depende de la muestra.
.compuertas_deriva <- function(anterior, actual, mapa_a, mapa_b, lecturas) {
  sin <- list(de_muestra = character(), distinta = character())
  if (is.null(lecturas$a) || is.null(lecturas$b)) return(sin)
  if (lecturas$a$cubre && lecturas$b$cubre) return(sin)
  campos <- c("tipo_declarado", "tipo_inferido")
  if (!all(campos %in% names(anterior$columnas)) ||
      !all(campos %in% names(actual$columnas))) {
    return(sin)
  }
  de_los_valores <- function(perfil, indice) {
    .fila_infirio_tipo_de_los_valores(
      perfil$columnas[["tipo_declarado"]][[indice]],
      perfil$columnas[["tipo_inferido"]][[indice]]
    )
  }
  # Lo que el perfil publica de las decisiones tomadas sobre la muestra.
  compuerta <- function(perfil, indice) {
    campo <- function(nombre) {
      valor <- perfil$columnas[[nombre]]
      if (is.null(valor)) NA_character_ else as.character(valor[[indice]])
    }
    formatos <- if (is.list(perfil$formatos_fecha) &&
                    length(perfil$formatos_fecha) >= indice) {
      perfil$formatos_fecha[[indice]]
    } else NULL
    formatos <- if (is.data.frame(formatos) && nrow(formatos) &&
                    "formato" %in% names(formatos)) {
      # De cada formato entra todo lo que la tabla dice de el salvo sus
      # cuentas: el estado, la granularidad, el anio de dos cifras. Las cuentas
      # son de la muestra por definicion, y lo que deciden -el tipo inferido,
      # el estado de cada formato- ya esta en la compuerta. Se sacan por
      # nombre, asi que un campo nuevo de la tabla entra solo.
      datos <- .sort_por_bytes(
        setdiff(names(formatos), .CUENTAS_FORMATOS_FECHA_DERIVA)
      )
      filas <- do.call(paste, c(lapply(datos, function(nombre) {
        paste0(nombre, "=", as.character(formatos[[nombre]]))
      }), sep = " | "))
      .sort_por_bytes(unique(filas))
    } else character()
    list(
      tipo = campo("tipo_inferido"), estado = campo("estado_tipo_inferido"),
      formatos = formatos
    )
  }
  de_muestra <- character()
  distinta <- character()
  for (clave in intersect(mapa_a$clave, mapa_b$clave)) {
    lugar_a <- match(clave, mapa_a$clave)
    lugar_b <- match(clave, mapa_b$clave)
    indice_a <- mapa_a$indice[[lugar_a]]
    indice_b <- mapa_b$indice[[lugar_b]]
    sale_de_la_muestra <-
      (!lecturas$a$cubre && de_los_valores(anterior, indice_a)) ||
      (!lecturas$b$cubre && de_los_valores(actual, indice_b))
    if (!sale_de_la_muestra) next
    nombres <- .nombres_para_operar(c(
      mapa_a$original[[lugar_a]], mapa_b$original[[lugar_b]]
    ))
    de_muestra <- c(de_muestra, nombres)
    if (!identical(compuerta(anterior, indice_a), compuerta(actual, indice_b))) {
      distinta <- c(distinta, nombres)
    }
  }
  list(de_muestra = unique(de_muestra), distinta = unique(distinta))
}

# Las cuentas de la tabla de formatos de fecha de un perfil: cuantos valores
# de la muestra lee cada formato. No entran en la compuerta.
.CUENTAS_FORMATOS_FECHA_DERIVA <- c(
  "n", "proporcion", "n_inequivocos", "n_ambiguos"
)

# Si una fila de la comparacion -o un hallazgo- es de alguna de las columnas
# de `nombres`. Un hallazgo de varias columnas las trae separadas por comas.
.columna_entre_deriva <- function(columna, nombres) {
  if (!length(nombres) || !length(columna)) return(FALSE)
  columna <- as.character(columna[[1L]])
  if (is.na(columna)) return(FALSE)
  partes <- c(columna, trimws(strsplit(columna, ",", fixed = TRUE)[[1L]]))
  any(.nombres_para_operar(partes) %in% nombres)
}

# La regla unica para un hallazgo que esta en un perfil y no en el otro. Lo que
# una lectura vio existe en su tabla; lo que no vio, no se sabe, y una muestra
# nunca prueba una ausencia.
# Primero se mira la compuerta de la columna (`.compuertas_deriva()`). Si lo
# que el perfil decide sobre la muestra para esa columna no es lo mismo en los
# dos lados, lo que esa decision condiciona no se afirma, lea lo que lea la
# otra lectura:
# * si muestreo el lado que no trae el hallazgo, que su diagnostico lea la
#   columna entera no dice que haya corrido igual en esa lectura;
# * si muestreo el lado que lo trae, el hallazgo nace de lo que decidio su
#   muestra y puede no estar en su tabla entera, y que la otra lectura cubra
#   la suya no lo prueba. Medido: con el 79 % de una columna de texto en
#   numeros, la muestra infiere `doble` y trae `tipo_declarado_distinto` y
#   `patron_raro`, que la tabla entera -`texto`- no tiene; contra una lectura
#   entera salian `aparecido`, y al reves, `resuelto`.
# Salvo que el diagnostico se calcule igual con cualquier compuerta
# (`.TIPOS_HALLAZGO_SIN_COMPUERTA_DERIVA`).
# Con la misma compuerta, que el hallazgo falte en la otra lectura dice que se
# resolvio, o que antes no estaba, solo si esa lectura cubrio las filas sobre
# las que se calcula su diagnostico:
# 1. cubre su tabla; o
# 2. el diagnostico se calcula sobre la columna entera aunque el perfil
#    muestree: su tipo esta en `.TIPOS_HALLAZGO_COLUMNA_ENTERA_DERIVA`, o en el
#    perfil que trae el hallazgo evaluo mas filas o valores que filas tiene su
#    muestra.
# No hay atajo por probabilidad: que una muestra grande no traiga ninguna fila
# afectada prueba que la otra tabla no tiene el hallazgo en esa proporcion, no
# que no lo tenga. Medido: un valor fuera de dominio que pasaba de 40 de 1.000
# filas a 1 de 4.000 salia resuelto.
# `hallazgo` es una fila de `.resumir_hallazgos_deriva()`; `lectura_con` es la
# del perfil que lo trae y `lectura_sin` la del otro
# (`.lectura_memoria_deriva()`). Con un lado que no es un perfil en memoria o
# que no declara cuantas filas leyo no hay regla que aplicar, y se afirma como
# siempre. Devuelve `afirma` y, si no afirma, el motivo que va a la descripcion.
.otra_lectura_lo_habria_visto <- function(hallazgo, lectura_con, lectura_sin,
                                          nombre_sin,
                                          compuerta_distinta = FALSE) {
  afirma <- list(afirma = TRUE, motivo = NA_character_)
  if (is.null(lectura_con) || is.null(lectura_sin)) return(afirma)
  leyo <- function(lectura, nombre) {
    paste0(
      "la lectura ", nombre, " ley\u00f3 ",
      .texto_numero_deriva(lectura$filas), " de las ",
      .texto_numero_deriva(lectura$total), " filas de su tabla"
    )
  }
  tipo <- as.character(hallazgo[["tipo_hallazgo"]])
  tipo <- if (length(tipo) == 1L && !is.na(tipo)) tipo else ""
  # La compuerta, primero, y solo frena lo que habilita o condiciona: un
  # diagnostico que se midio igual con cualquier compuerta sigue la regla de
  # abajo. La compuerta sale de una muestra solo si algun lado muestreo.
  sin_cubre <- isTRUE(lectura_sin$cubre)
  if (isTRUE(compuerta_distinta) &&
      !tipo %in% .TIPOS_HALLAZGO_SIN_COMPUERTA_DERIVA &&
      !(sin_cubre && isTRUE(lectura_con$cubre))) {
    nombre_con <- if (identical(nombre_sin, "anterior")) "nueva" else "anterior"
    return(list(afirma = FALSE, motivo = paste0(
      if (sin_cubre) leyo(lectura_con, nombre_con) else {
        leyo(lectura_sin, nombre_sin)
      },
      " y lo que el perfil decide sobre la muestra para esta columna",
      " -el tipo inferido, los formatos de fecha y su estado-, que condiciona",
      " este diagn\u00f3stico, no es lo mismo en los dos perfiles: ",
      if (sin_cubre) {
        paste0(
          "un hallazgo que nace de lo que decidi\u00f3 una muestra puede",
          " no estar en su tabla entera"
        )
      } else "lo que una muestra no ley\u00f3 no se sabe"
    )))
  }
  if (sin_cubre) return(afirma)
  if (tipo %in% .TIPOS_HALLAZGO_COLUMNA_ENTERA_DERIVA) {
    return(afirma)
  }
  # La prueba por lo evaluado solo existe si el perfil que trae el hallazgo
  # muestreo: uno que cubre su tabla no evalua mas filas que las que leyo.
  evaluados <- hallazgo[["evaluados_contables"]]
  evaluados <- if (is.null(evaluados) || length(evaluados) != 1L) NA_real_ else {
    suppressWarnings(as.numeric(evaluados))
  }
  if (!isTRUE(lectura_con$cubre) && is.finite(evaluados) &&
      evaluados > lectura_con$filas) {
    return(afirma)
  }
  list(afirma = FALSE, motivo = paste0(
    leyo(lectura_sin, nombre_sin),
    " y este diagn\u00f3stico no est\u00e1 entre los que se calculan",
    " sobre la columna entera: lo que una muestra no ley\u00f3 no se sabe"
  ))
}

# Como se leyo cada lado, para la evidencia de la fila `muestra`.
.texto_lectura_deriva <- function(muestra) {
  if (!isTRUE(muestra$es_dbi)) return("perfil en memoria")
  metodo <- if (is.na(muestra$metodo)) "m\u00e9todo sin declarar" else muestra$metodo
  if (isTRUE(muestra$reproducible)) {
    paste0(metodo, " (reproducible)")
  } else if (isFALSE(muestra$reproducible)) {
    paste0(metodo, " (no reproducible)")
  } else {
    metodo
  }
}

#' Comparar dos perfiles y detectar deriva estructural
#'
#' Compara entregas sin exigir que tengan las mismas columnas. Devuelve cambios
#' de esquema, tipos, faltantes, cardinalidad, rango, patrones y hallazgos como
#' un objeto de datos filtrable.
#'
#' @param anterior,actual Objetos producidos por [perfilar()],
#'   [perfilar_dbi()] o [analizar()]. De un análisis se compara su perfil,
#'   `$perfil`: sus mediciones y su evaluación tienen su propia serie en
#'   [historico_calidad()]. Un objeto de `perfilar_dbi()` tiene que traer su
#'   perfil de muestra (`bloque_muestra = "con_muestra"`, el valor por omisión):
#'   sin él no hay tipos de columna ni nada medido sobre las filas, y se rechaza.
#' @param umbral_cambio Diferencia mínima para considerar significativo un
#'   cambio de proporción, cardinalidad o rango relativo. Cinco puntos
#'   porcentuales evita elevar variaciones pequeñas a hallazgo.
#' @param umbral_error Diferencia a partir de la cual un aumento de faltantes o
#'   un cambio de patrón —uno que aparece, desaparece o cambia de proporción— se
#'   clasifica como `error`.
#'
#' @return Data frame `deriva_perfil`. `severidad` usa el factor ordenado
#'   `ok < sospechoso < error`; los cambios menores permanecen como filas `ok`
#'   para que la serie sea exportable sin ocultar diferencias.
#'   El atributo `campos_protegidos` declara lo que no se comparó porque la
#'   protección de datos personales lo tapa: un data frame con `columna`,
#'   `campo` y `lado` —`anterior` o `actual`—, la misma forma que usa
#'   [comparar_equivalencia()]. Los campos que pueden figurar son `rango` y
#'   `vocabulario`. Está siempre, vacío si no hay nada que declarar, y `rbind()`
#'   une los de todas las derivas.
#'
#'   `universo_anterior` y `universo_actual` dicen de qué filas sale la cifra de
#'   cada lado: `"tabla_completa"` —un perfil en memoria, una muestra que cubre
#'   la tabla o un agregado SQL calculado sobre la tabla entera—, `"muestra"`
#'   —sólo las filas leídas, o los patrones y el tipo inferido que [perfilar()]
#'   buscó en una `muestra` menor que la tabla— o `"mixto"` —los faltantes de un
#'   objeto de [perfilar_dbi()] cuya muestra no cubre la tabla: los `NULL` que
#'   cuenta el motor más los faltantes disfrazados estimados sobre la muestra—.
#'   Las columnas presentes son las del esquema. El conteo de filas es de la
#'   tabla entera: el total de la fuente o el de un perfil que la cubre; sin
#'   ninguno de los dos —el presupuesto de consultas no alcanzó para el
#'   `COUNT(*)`— la fila `filas` sale `no_comparable`, porque lo que queda es el
#'   tamaño de la muestra. El tipo declarado y la unidad salen de la clase con
#'   que R leyó las filas: de un perfil que no cubre la tabla se rotulan
#'   `muestra`, salvo que el tipo que declara el motor respalde el cambio. Son
#'   `NA` en las filas de configuración, en la fila `muestra` y en las que
#'   declaran algo que no se comparó. La fila de una columna que no se afirma
#'   —`no_comparable`— los conserva: que el cambio no se afirme no quita de qué
#'   filas salió cada lado. Un hallazgo se rotula con las filas del perfil; el
#'   diagnóstico que trabaja sobre una submuestra lo declara en
#'   `cobertura_diagnosticos`. `rbind()` une una deriva guardada antes de que
#'   existieran estas columnas con ellas en `NA`.
#'
#' @details
#' Los patrones se comparan sobre el resumen acotado que conserva cada perfil,
#' no sobre los valores originales ni una distribución completa. Si las dos
#' corridas usaron configuraciones de patrones diferentes, se informa un error
#' de comparabilidad y esa parte de la comparación se omite; si lo que cambió
#' es `distinguir_mayusculas` o `expandir`, los hallazgos que salen de los
#' patrones —el patrón raro y el texto truncado— tampoco se afirman (ver abajo
#' lo que decide una política). Dos perfiles que
#' buscaron sus patrones en todas las filas de la tabla tienen la misma
#' configuración aunque declaren otra `muestra`: con 400 filas, el `1e5` de
#' [perfilar()] y el `Inf` que [perfilar_dbi()] le pasa a su muestra miden lo
#' mismo. La fila publica lo declarado.
#'
#' Un perfil DBI con `meta$origen_dbi$muestreo` o con
#' `meta$alcance$universo_id = "muestra_motor"` describe una muestra de la tabla
#' fuente. Si uno de los perfiles es de ese tipo, las filas se comparan con
#' `filas_totales_fuente` cuando está disponible, pero rangos, cardinalidades,
#' patrones y hallazgos de la muestra no se interpretan como cambios de la tabla
#' completa. La proporción de faltantes sí se estima sobre las filas observadas y
#' se compara, con `universo = "muestra"`. La salida agrega una fila `muestra /
#' no_comparable`, cuya evidencia dice cómo se leyó cada lado —el método y si la
#' lectura es reproducible—, y deja fuera esos aspectos; una muestra distinta no
#' se convierte en un cambio ni en un hallazgo resuelto. Con el objeto entero de
#' [perfilar_dbi()], esos aspectos se toman del resumen SQL: ver la sección
#' siguiente.
#'
#' [perfilar()] también muestrea: cuando la tabla supera `muestra` o
#' `max_celdas_muestra / columnas` filas (`meta$muestra_efectiva` contra
#' `meta$filas_totales`), una parte de sus diagnósticos —el dominio, los
#' patrones, los formatos de fecha, el tipo inferido— lee sólo las filas
#' elegidas, y el resto sigue leyendo la columna entera. Lo que una lectura no
#' vio no es algo que se fue ni algo que llegó, y una muestra nunca prueba una
#' ausencia. Lo que sigue vale entre dos perfiles en memoria y entre un objeto
#' de [perfilar_dbi()] y un perfil en memoria: el de la base entra con su
#' perfil de muestra, que leyó `meta$muestra_efectiva` de las
#' `filas_totales_fuente` de su tabla. Con dos perfiles en memoria, un hallazgo que está en uno solo sale
#' `resuelto` o `aparecido` sólo si la otra lectura cubrió las filas sobre las
#' que se calcula su diagnóstico: si cubre su tabla, o si el diagnóstico se
#' calcula sobre la columna entera —su tipo está entre los que se midieron
#' así, o en el perfil que trae el hallazgo evaluó más filas o valores que las
#' filas de su muestra—. Si no, la fila sale `no_comparable` con sus dos
#' valores, conserva de qué filas salió cada lado (`universo_anterior`,
#' `universo_actual`) y la descripción dice qué leyó la otra lectura: con
#' severidad `sospechoso` si el hallazgo era del perfil anterior, y con la del
#' hallazgo si es del nuevo —existe en la entrega nueva; lo que no se afirma es
#' que sea nuevo—. Un tipo de hallazgo cuyo diagnóstico no se midió leyendo la
#' columna entera se trata como de muestra. La regla es la misma con cualquier
#' cantidad de filas leídas: dos muestras del mismo tamaño no son las mismas
#' filas cuando la tabla cambió.
#'
#' En una columna cuyo tipo se infiere de sus valores —la que R guarda como
#' texto o como factor, con la clase que traiga encima (`glue`, `noquote`)—,
#' además, hay decisiones que el perfil toma sobre la muestra y que
#' condicionan lo que después se calcula sobre la columna entera: el tipo
#' inferido —decide si corren los diagnósticos numéricos y de fechas, si se
#' busca el centinela de fecha y si se calculan el rango, la media y lo demás
#' del resumen— y los formatos de fecha detectados, cada uno con su estado —las
#' fechas se leen sólo con los formatos `confirmado`, y una muestra que no ve
#' ninguna fecha inequívoca deja en `candidato` el formato que otra confirma—.
#' Todo queda publicado (`columnas$tipo_inferido` y `formatos_fecha`). Si
#' alguna lectura muestreó y esas decisiones no son las mismas en los dos
#' perfiles, lo que condicionan no se afirma aunque su diagnóstico lea la
#' columna entera, ni aunque la otra lectura cubra su tabla —un hallazgo que
#' nace de lo que decidió una muestra puede no estar en su tabla entera—: los
#' hallazgos de esa columna que están en un solo perfil
#' —atípicos, centinelas, fechas imposibles, faltantes disfrazados y todo tipo
#' de hallazgo que no se midió igual con cualquiera de ellas—, el cambio de
#' severidad o de cuenta de los que están en los dos, su rango, el alcance del
#' resumen, la deriva de la media y la dispersión y la proporción de faltantes
#' salen `no_comparable` con sus dos valores y su severidad, y el cambio de
#' tipo inferido también. Los hallazgos que se midieron iguales con cualquiera
#' de ellas —espacios, caracteres invisibles, codificación, mayúsculas, formas
#' Unicode, columnas duplicadas— se comparan como siempre. En las demás
#' columnas el tipo es el de su clase, que no depende de los valores, y se
#' compara como siempre.
#'
#' Si además las dos lecturas son de distinta cantidad de filas y alguna es una
#' muestra —otra `muestra`, otro `max_celdas_muestra`, otra cantidad de
#' columnas, o una tabla que cruzó el tope—, la salida agrega la fila `muestra
#' / no_comparable`, con las filas leídas y el total de cada tabla. Nada se
#' quita. Rangos, cardinalidades, faltantes, vocabulario, derivas y la
#' severidad y la cuenta de un hallazgo que sigue salen de la columna entera y
#' se comparan como siempre, con la salvedad de esas decisiones.
#'
#' Los patrones se buscan en las filas leídas, así que uno que está en un solo
#' perfil sale `aparecido` sólo si la lectura anterior cubría su tabla y
#' `desaparecido` sólo si la cubre la nueva; si no, sale `no_comparable` con
#' sus dos valores y la severidad que tenía —un formato que desaparece de toda
#' la columna sigue siendo un `error`, aunque no se afirme—. Vale también con
#' la misma cantidad de filas leídas, y entonces sin fila `muestra`: dos
#' muestras del mismo tamaño no son las mismas filas cuando la tabla cambió
#' —una fila vieja sale de la muestra desplazada por una nueva, y entra cuando
#' otras cambian o se van—.
#'
#' Los nombres de columnas y las configuraciones que contienen texto del usuario
#' se comparan por sus bytes, no por la marca de codificación ni por la
#' intercalación del locale.
#'
#' Eso alcanza mientras los bytes lleguen intactos, y hay un caso en que no
#' llegan y **no depende de este paquete**: el formato RDS 3 —el de [saveRDS()]
#' por omisión— anota la codificación nativa de quien escribe, y al leer
#' *traduce* desde ella el texto que no declara la suya. Un perfil guardado bajo
#' `LC_CTYPE=C` y releído bajo otro locale puede volver con el texto cambiado;
#' en Windows el cambio es silencioso, porque ahí la conversión no falla.
#'
#' Cuando eso pasa, el perfil releído **está** alterado, y conviene saber qué
#' alcanza a ver esta función. Compara las **propiedades medidas** de cada
#' columna, los hallazgos, el alcance del resumen y las configuraciones
#' declaradas —no los valores uno por uno—: la columna `aspecto` del resultado
#' nombra, fila por fila, qué se comparó, y es la enumeración viva. **Un cambio de texto que no
#' altera ninguna propiedad medida no aparece**: por ejemplo, si la moda de una
#' columna de texto libre pasa de `"Basico"` a `"Casico"` —mismo largo, misma
#' forma de patrón, mismos conteos—, la comparación devuelve cero filas. En una
#' columna categórica sí aparece, porque su vocabulario se compara (ver más
#' abajo), pero sólo ahí. Por eso el remedio ante una relectura sospechosa no es
#' confiar en la comparación para detectarla.
#'
#' El remedio es una línea, `saveRDS(perfil, archivo, version = 2)`, porque ese
#' formato no anota codificación nativa y por lo tanto no traduce nada. La
#' persistencia propia del paquete —[guardar_historico()] y
#' [guardar_analisis()]— ya lo usa.
#' Las claves internas que agrupan hallazgos también se normalizan por bytes;
#' por eso dos perfiles idénticos no emiten avisos espurios bajo C.
#'
#' Que la **moda** no se compare es una **decisión**, no un pendiente: la moda es
#' un valor, no una propiedad medida, y cambia con cualquier corrimiento normal de
#' los datos, así que compararla llenaría la deriva de filas que no son deterioro.
#' Quien necesite detectar una relectura corrompida tiene el remedio de una línea
#' que está dos párrafos más abajo, que la evita en lugar de detectarla.
#'
#' El **vocabulario** de una columna categórica sí se compara: el conjunto de sus
#' valores, que [perfilar()] guarda en `general$vocabulario` para las columnas de
#' texto o factor de hasta 20 valores distintos de hasta 64 caracteres. Un
#' faltante disfrazado —`"NA"` escrito, un centinela— no es un valor del
#' vocabulario: la comparación lo informa en los faltantes y no lo cuenta dos
#' veces. Una entrega que cambia todos sus
#' valores con la misma forma —`A`/`B` por `X`/`Y`, en las mismas proporciones—
#' no mueve la cardinalidad, los faltantes ni los patrones, y salía sin ninguna
#' fila. La fila `vocabulario / modificado` nombra los valores que aparecieron y
#' los que desaparecieron con su proporción, y `delta` es la proporción de filas
#' que llevan valores que la otra entrega no tenía, la mayor de las dos
#' direcciones, sobre **todas** las filas de la entrega, con sus faltantes: un
#' valor cambiado en 1 de 1000 filas pesa 0,001 aunque las otras 999 falten.
#' `sospechoso` desde `umbral_cambio`, `error` desde `umbral_error`,
#' y `ok` por debajo, sin dejar de publicarse.
#'
#' Un valor que está en una sola entrega **no cuenta para la severidad si puede
#' faltar de la otra por azar**: con `k` filas del valor, `n` filas en la
#' entrega donde aparece y `m` en la otra, si las dos salen de la misma
#' población las `k` caen todas del mismo lado con probabilidad
#' `(n / (n + m))^k`; por encima de 0,01 el valor se nombra en la evidencia
#' —«puede faltar del otro lado por azar»— y no gradúa la fila. Medido sobre
#' réplicas de una misma población —30 contra 300 filas con una categoría del
#' 5 %, 40 contra 40 con dos del 4 y el 6 %—, la fila pasa de `ok` en menos del
#' 1 % de ellas. El precio está entre entregas chicas: una categoría nueva real
#' del 10 % llega a `sospechoso` en menos de una de cada diez entregas de 40
#' filas por lado, y en todas desde 200. Si los dos vocabularios son el mismo
#' salvo espacios en los bordes y mayúsculas —lo que deja `recortar_espacios`—,
#' la fila sale `ok` y la evidencia dice que el vocabulario cambió sólo de
#' forma. Por **decisión**, el corrimiento
#' de proporciones entre valores que siguen en las dos entregas no gradúa la
#' fila —sólo se informa en la evidencia, como distancia de variación total—:
#' la misma distribución de cuatro categorías remuestreada en 200 filas lo mueve
#' 0,06 de mediana, y esa alarma sería del azar; por eso dos valores que
#' intercambian su peso sin que aparezca ni desaparezca ninguno no dan fila.
#' No se compara el vocabulario de una columna con cardinalidad alta —con el
#' mismo criterio que su hallazgo `alta_cardinalidad`— ni el de una cuyos valores
#' son todos distintos, que es un identificador y renueva sus valores en cada
#' entrega, ni el de una con valores de más de 64 caracteres, que es texto.
#' **Límite declarado**: el vocabulario se guarda hasta 20 valores distintos. Si
#' un lado tiene más de 20, la fila dice `no_comparable` con severidad `ok`; si
#' los dos tienen más de 20 no hay fila de vocabulario, así que una columna de
#' 21 valores que reemplaza uno solo de ellos, o todos por otros de la misma
#' forma, puede no dar ninguna fila. Un perfil sin `general$vocabulario` —de una versión
#' anterior— se declara con la fila de campos ausentes, y el de una columna
#' protegida o sin valores publicados (`incluir_valores = FALSE`) no se guarda y
#' se declara en `campos_protegidos`.
#'
#' ## Deriva de la distribución
#'
#' Una media que se corre 25 con desvío 15, o un reparto 50/50 que pasa a 80/20,
#' no mueven el rango, los faltantes ni la cardinalidad. Se miden con lo que el
#' perfil ya guarda —media, desvío, cantidad de valores y frecuencias del
#' vocabulario—, con una medida de **tamaño de efecto** y no con un p-valor: con
#' muchas filas cualquier diferencia es «significativa» (Lin, Lucas y Shmueli,
#' 2013), y la pregunta es si es grande. Pero con pocas filas el tamaño solo es
#' ruido, así que cada fila exige además que la diferencia supere el ruido de
#' muestreo con z = 3,29 (p = 0,001 bilateral). Las filas, con `cambio =
#' "modificado"`, `delta` en la medida y su valor, los umbrales y el ruido en
#' `evidencia`:
#'
#' * `deriva_media`: diferencia de medias estandarizada, `(media actual - media
#'   anterior) / sqrt((desvío anterior^2 + desvío actual^2) / 2)` (Cohen, 1988;
#'   Austin, 2009). `sospechoso` desde 0,2 y `error` desde 0,8, en cualquier
#'   sentido. Ruido: error típico de Welch. Si la grilla en la que caen los
#'   valores (el paso del redondeo, estimado por los decimales de los extremos y
#'   de la moda) cambia cuatro veces o más entre las entregas, o una no la tiene,
#'   y la de un lado es gruesa (valores repetidos y un paso mayor que su desvío),
#'   el corrimiento se evalúa descontando lo que el redondeo puede explicar, a lo
#'   sumo la mitad del paso en cada media, y la fila lo dice. Enteros dispersos
#'   en un rango ancho tienen la misma grilla que enteros juntos: no cuentan como
#'   un cambio.
#' * `deriva_dispersion`: razón entre los desvíos. `delta` es desvío actual sobre
#'   anterior; `sospechoso` desde 1,5 veces (o 1/1,5) y `error` desde 2. Mira el
#'   cambio de varianza sin cambio de media. El perfil no guarda la curtosis, y
#'   el ruido de un desvío depende de ella: se la acota con los extremos y el
#'   desvío del propio perfil (una cota, así que no subestima el ruido). No se
#'   compara con menos de 20 valores por lado; entre 20 y 49 el error típico usa
#'   la varianza de Bonett (2006) con un piso de 6 para la curtosis, y se pide
#'   que cada lado tenga al menos tres valores distintos. Tampoco si un solo
#'   valor explica más
#'   de la cuarta parte de la suma de cuadrados (una columna casi constante con
#'   un valor lejano: su desvío es ese valor). Si la grilla de los valores
#'   cambia cuatro veces o más entre las entregas (otra resolución o
#'   un redondeo distinto), la razón se evalúa descontando lo que el redondeo
#'   puede explicar, a lo sumo la mitad del paso en cada desvío (desigualdad de
#'   Minkowski), y la fila lo dice; si el paso medio entre valores distintos no se calcula en un lado,
#'   no se compara.
#'   Con menos de 50 valores o con otro paso, tampoco se compara si algún lado
#'   tiene al menos dos atípicos de Tukey y el 2 % o más de sus valores (un
#'   centinela o una cola pesada que cae en una muestra y no en la otra), y el
#'   paso sólo se descuenta en un lado con valores repetidos.
#' * `deriva_categorias`: PSI (índice de estabilidad poblacional; Siddiqi, 2006)
#'   del reparto entre los valores que están en las dos entregas, con los cortes
#'   convencionales 0,1 (`sospechoso`) y 0,25 (`error`). Los valores que
#'   aparecen o desaparecen los dice la fila `vocabulario`, y no se cuentan dos
#'   veces. Las clases que esperarían menos de cinco filas por lado se juntan
#'   (Cochran, 1954). El PSI equivale, a segundo orden, al chi-cuadrado de
#'   homogeneidad reescalado por `1/n1 + 1/n2` (Yurdakul, 2018), así que el
#'   ruido esperado es `qchisq(0,999, k - 1) * (1/n1 + 1/n2)`; la evidencia lo
#'   informa junto a la distancia de variación total.
#'   Cuando esa vía calla porque una entrega tiene pocas filas, cada categoría
#'   se prueba contra el resto con la prueba exacta de Fisher, con Bonferroni
#'   sobre las categorías para sostener el nivel 0,001 de la columna, y con el
#'   PSI de esa categoría contra el resto (mismos cortes) como tamaño del efecto.
#' * `conteo_hallazgo`: un hallazgo que sigue con la misma severidad pero afecta
#'   a más (o menos) filas, `agravado` o `atenuado`. Se compara la proporción de
#'   filas afectadas, y sólo si cambia al menos `umbral_cambio` y por encima del
#'   ruido de dos proporciones: de 1 fila en 100 a 2 en 100 no hay fila; de 50 %
#'   a 60 % de 2.000 filas sí. Sube: `sospechoso`, `error` desde `umbral_error`;
#'   baja: `ok`. No se comparan así los hallazgos que ya tienen su aspecto
#'   —`faltantes`, `faltantes_disfrazados`, `alta_cardinalidad`—, ni `outliers`,
#'   cuyos límites de Tukey se mueven con los datos de cada entrega, ni los que
#'   cuentan cómo están escritos los valores —`espacios_sobrantes`,
#'   `mayusculas_inconsistentes`, `normalizacion_unicode`—, ni los que cuentan
#'   coincidencias entre filas —`filas_duplicadas`, `casi_clave`,
#'   `valor_concentrado`: con la misma distribución, más filas son más
#'   coincidencias, y la proporción crece con el tamaño de la tabla—, ni `fecha_futura`
#'   cuando las dos corridas tienen fechas distintas (cuenta contra la fecha de
#'   la corrida). Tampoco se compara un conteo si cambió su universo: los
#'   faltantes de la columna (o de cualquiera, en un hallazgo de la tabla) o la
#'   resolución de una columna numérica, que cambia los repetidos.
#'
#' Nada de esto se publica si cambió el tipo declarado o la unidad de la
#' columna, si la comparación ya publica para esa columna una fila
#' `no_comparable`, si la columna está protegida, si un lado es una muestra de la
#' tabla (la fila `muestra` lo declara) o si un perfil no trae un campo que la
#' decisión necesita. La abstención es **por columna**: la política de centinelas
#' distinta o no registrada saca las columnas con faltantes numéricos
#' disfrazados; una aplicabilidad o columnas opcionales distintas, las columnas
#' que cambiaron de declaración; un perfil de una versión anterior sin `unidad`,
#' las columnas cuya unidad declara el otro (si ninguno la declara, se compara).
#' Una columna constante que pasa a otra constante se publica como
#' `deriva_media`, sin medida estandarizada (`delta` es `NA`). Los valores que
#' difieren sólo en espacios de los bordes o en mayúsculas son el mismo valor
#' para `deriva_categorias`, como en la fila `vocabulario`. La media dice lo
#' observado: si la columna no declara su unidad en los dos perfiles, la
#' descripción avisa que puede ser un cambio de unidad. La dispersión no se
#' compara si cambió la resolución de la columna (el paso medio entre sus valores
#' distintos cambia cuatro veces o más, o sólo uno de los lados tiene menos de
#' tres valores distintos: una entrega a 2 decimales y otra a 0), una
#' heurística con lo que el perfil guarda, no una medición de los decimales. **Límites**: el perfil no
#' guarda cuantiles ni histograma, así que no hay prueba de Kolmogórov-Smirnov
#' ni PSI numérico con cortes por deciles; un cambio de forma que deja iguales la
#' media y el desvío —un corrimiento de cola que se compensa— no se ve, y el
#' rango y los hallazgos son lo que queda. El umbral no es un argumento: son las
#' convenciones citadas. Quien no quiera estas filas las filtra por su `aspecto`:
#' `deriva_media`, `deriva_dispersion`, `deriva_categorias` y `conteo_hallazgo`.
#'
#' Referencias: Cohen, J. (1988), *Statistical Power Analysis for the Behavioral
#' Sciences*, Erlbaum; Austin, P. C. (2009), *Statistics in Medicine* 28(25);
#' Siddiqi, N. (2006), *Credit Risk Scorecards*, Wiley; Yurdakul, B. (2018),
#' *Statistical Properties of Population Stability Index*, Western Michigan
#' University; Lin, M., Lucas, H. C. y Shmueli, G. (2013), *Information Systems
#' Research* 24(4); Cochran, W. G. (1954), *Biometrics* 10(4); Bonett, D. G.
#' (2006), *Applied Psychological Measurement* 30(5).
#'
#' Las **marcas del plan de limpieza** —`.fila_duplicada`, `.grupo_duplicado`,
#' `.ausente_<columna>` y `.outlier_<columna>`— se reconocen por lo que deja
#' [aplicar()], no por el nombre: el atributo `marcas_limpieza` de sus datos
#' nombra cada marca que agregó, y [perfilar()] lo guarda en
#' `general$marcas_limpieza`. Una marca que aparece o desaparece se publica
#' con severidad `ok`, porque la tabla cambió de forma por la limpieza que se
#' pidió y no por la entrega, y un hallazgo sobre una marca —los `NA` de
#' `.grupo_duplicado` significan que la fila no está en ningún grupo— también,
#' con la razón en la descripción. Una columna del usuario con uno de esos
#' nombres es una columna del usuario: si desaparece, es `error`, como
#' cualquiera. Una marca cuya huella ya no coincide con la que guardó
#' [aplicar()] en alguna de las dos entregas —la tabla cambió después de
#' limpiar, por ejemplo al quedarse con algunas filas o al ordenarla— sigue
#' publicándose con `ok` al aparecer o desaparecer, y la evidencia lo dice.
#' Un cambio de `hallazgo` o `severidad_hallazgo` sobre una columna sale `ok`
#' solo si la columna es marca `coincide` en cada entrega donde
#' está, según el estado que publica `general$marcas_limpieza` por posición, y
#' su nombre no se repite en un perfil que publica la posición: en las dos, si
#' la columna está en las dos; en la que la tiene, si aparece o desaparece. Si
#' es marca en una sola de dos entregas que tienen la columna —la otra volvió
#' de un CSV, de `merge()`, `cbind()` o [perfilar_dbi()], o usa ese nombre para
#' una columna del usuario—, o es `desactualizada`, `no_coincide` o
#' `sin_huella` en alguna,
#' sus hallazgos se comparan como los de cualquier columna, con su severidad.
#' Una marca que está en las dos
#' entregas y cambió de estado —de `coincide` a `desactualizada` o a
#' `no_coincide`, o al revés— tiene su fila, `aspecto = "columna"` y
#' `cambio = "modificado"`, con los dos estados y severidad `sospechoso` si
#' dejó de coincidir. Un registro sin huella —el de una versión anterior, o
#' uno armado con la tabla `general$marcas_limpieza` de un perfil— no permite
#' confirmar la marca, y la comparación sigue lo que diagnosticó [perfilar()]
#' en cada entrega: los hallazgos de la columna se comparan con la severidad
#' que tienen en su perfil, como los de cualquier columna, y la descripción de
#' la fila dice que el registro no trae huella. Las filas que gradúa la
#' comparación y no el perfil —un hallazgo `resuelto`, `no_evaluado` o
#' `no_comparable`— lo dicen también, sin atribuirle la severidad a
#' [perfilar()] —salvo la del hallazgo que sólo trae el perfil nuevo y no se
#' afirma `aparecido` porque la lectura anterior fue una muestra, que conserva
#' la severidad de su perfil—; y si el nombre de la columna se repite en la
#' tabla, la fila
#' dice que no se sabe de cuál de las columnas es el hallazgo. Que la marca
#' aparezca o desaparezca sigue saliendo `ok`, como cuando la marca no
#' coincide, y la evidencia dice que no se pudo confirmar; una marca sin
#' huella no tiene estado que comparar y no publica la fila `modificado`. Para
#' que la comparación vuelva a reconocerla hay que rehacer la marca sobre los
#' datos de hoy: quitar las columnas de marca —`.fila_duplicada` y
#' `.grupo_duplicado` van juntas— y volver a planificar y aplicar la limpieza
#' las marca de nuevo, con huella.
#' El atributo sobrevive a quedarse con algunas filas
#' (`datos[filas, ]`, `head()`, ordenar), a `rbind()` y a cambiar o quitar una
#' columna con `$<-` o `[[<-`; lo pierden la selección de columnas con `[`
#' (`datos[, columnas]`, `datos[columnas]`), `cbind()`, `merge()`, `subset()`,
#' `transform()` y un viaje por CSV. Sin el atributo, las marcas se comparan
#' como columnas del usuario —ruido, no silencio—; por eso conviene perfilar
#' el objeto que devolvió `aplicar()`.
#'
#' Entre las propiedades comparadas está la **unidad** en la que la columna
#' publica sus cifras, con la misma severidad que un cambio de tipo: dos entregas
#' con los mismos valores y la unidad cambiada de `m` a `km` son un cambio real
#' —la cifra dejó de significar lo mismo— y la comparación lo informa en una
#' fila. Un perfil guardado por una versión anterior del paquete, que no
#' registra la unidad, no hace
#' mentir la comparación: esa parte se declara **no comparable**, como el resto
#' de los campos ausentes.
#'
#' El **rango** se compara por los valores de sus extremos, no por su texto
#' impreso: un cambio chico sale como fila `ok` y uno que alcanza
#' `umbral_cambio` —medido contra el ancho del rango anterior— como
#' `sospechoso`, sin que `options(scipen)` ni `digits` muevan el veredicto.
#' Cuando el perfil conserva los extremos exactos de un entero que no entra en
#' un doble —un `integer64` por encima de 2^53, o un entero escrito como
#' texto—, esos extremos se comparan con aritmética exacta. Los números se
#' publican con la escritura más corta que vuelve al valor, así que dos
#' extremos distintos nunca se imprimen iguales; la marca decimal sigue a
#' `OutDec`, y con coma decimal los extremos se separan con punto y coma
#' (`[1,5; 3]`).
#'
#' Una columna **protegida** no publica su rango, y la comparación tampoco lo
#' compara: lo declara en el atributo `campos_protegidos`, con la misma regla
#' que [comparar_equivalencia()]. Si la protección de una columna cambia entre
#' las corridas con la misma política —por ejemplo, porque la proporción de
#' documentos válidos cruzó el umbral de verificación—, el cambio se informa
#' con una fila propia, `aspecto = "proteccion"` y severidad `sospechoso`, en
#' lugar de un cambio de rango que no ocurrió en los datos. Si lo que cambió es
#' la política entera, ya lo dice la fila `configuracion_proteccion` y no se
#' repite por columna.
#'
#' Además de los patrones que aparecen y desaparecen, se informa el **cambio de
#' proporción** de un patrón que sigue en el resumen cuando alcanza
#' `umbral_cambio`: `sospechoso`, o `error` desde `umbral_error`, en las dos
#' direcciones. Que los cambios menores no generen fila es una **decisión**, a
#' diferencia de los faltantes: serían una fila por patrón en cada entrega. Si
#' el resumen de un lado estaba **lleno** —la columna tenía más formas que
#' `max_patrones`—, un patrón que falta en él pudo quedar por debajo del corte,
#' y no se afirma que apareció o desapareció: la fila dice `no_comparable`, con
#' severidad `ok`, salvo que el cambio que sí se puede garantizar —contra la
#' menor proporción que guardaba ese resumen— alcance el umbral; entonces dice
#' `modificado` y `delta` es esa cota.
#'
#' La **cardinalidad** no tiene una dirección buena: que caiga la tasa de
#' valores distintos de un identificador es un deterioro, y que suba la de una
#' columna de categorías también. Por **decisión**, un cambio significativo de
#' cardinalidad es `sospechoso` en los dos sentidos. Los faltantes sí la
#' tienen: que bajen es una mejora y queda `ok`.
#'
#' Las columnas que aparecen o desaparecen generan cambios estructurales de
#' severidad `error`, pero no impiden comparar las columnas compartidas. Un
#' hallazgo de una columna retirada no se presenta como resuelto.
#'
#' Un hallazgo que ya no aparece se informa como `resuelto` sólo si el
#' diagnóstico volvió a evaluarse. La lectura de la escala de 0 a 1 de una
#' proporción (ver `dominios` en [perfilar()]), además, sólo si la columna ya no
#' tiene valores en `(1, 100]`: si siguen —la escala de 0 a 1 dejó de ser
#' plausible o los nombra `escala_mixta`—, el cambio es `modificado`, con
#' severidad `sospechoso` y las cuentas del perfil nuevo, que el perfil guarda en
#' `meta$dominios$escala_unitaria` aunque no publique el aviso. La columna se
#' identifica por su posición, apareada como el resto de la comparación (las
#' homónimas, por su orden), y se leen las cuentas de esa columna. Si no se puede
#' ubicar o aparear, o si el perfil nuevo no dejó constancia de haber evaluado la
#' lectura en ella (`meta$dominios$lectura_escala_unitaria`: un perfil de una
#' versión anterior del paquete, o una regla declarada o apagada), el cambio es
#' `no_comparable`, con el motivo, y no `resuelto`. Si el perfil nuevo lo declinó —y lo dice en
#' su `cobertura_diagnosticos`—, el cambio se informa como `no_evaluado` con
#' severidad `sospechoso`, porque no se sabe si el hallazgo sigue: dejar de
#' mirar no es lo mismo que arreglar. Una fila de esa cobertura sin columna
#' declina el diagnóstico en toda la tabla, también en cada columna: un grupo de
#' columnas iguales comparado con una entrega sin filas sale `no_evaluado`, no
#' `resuelto`. Lo mismo si el perfil nuevo apagó el
#' diagnóstico con su argumento o retiró la declaración que lo habilita, cosa
#' que se lee en `meta`: `casi_duplicados_vocabulario = FALSE`,
#' `ausencia_estructural = FALSE`, `variantes_equifrecuentes_vocabulario =
#' FALSE`, `analizar_dependencias = FALSE`, una `clave` retirada o declarada
#' sobre otras columnas, una columna
#' retirada de `columnas_sin_ceros`, `columnas_no_negativas`,
#' `columnas_personales` o `aplicabilidad`, y `duplicados_aproximados` apagado o
#' corrido sobre otras columnas —lo que corrió queda en
#' `perfil$duplicados_aproximados`; si corrió sobre las mismas columnas con
#' otros parámetros, la fila `configuracion_duplicados_aproximados` lo
#' declara—; la descripción nombra el argumento. Al revés, un hallazgo que
#' aparece porque el perfil nuevo encendió o declaró lo que lo habilita sigue
#' saliendo `aparecido`, y su descripción dice que el anterior no lo evaluaba.
#' Un hallazgo de varias columnas —un grupo de columnas duplicadas, una
#' relación entre columnas— se compara por el contenido de sus columnas, no por
#' sus posiciones en la tabla: reordenar columnas no hace aparecer ni
#' desaparecer un grupo. Sólo no se presenta como resuelto si alguna de sus
#' columnas desapareció. Un grupo de columnas duplicadas que se separa sólo
#' porque una de sus columnas cambió de tipo declarado —un entero que llega
#' como doble— se publica `no_evaluado`, con severidad `sospechoso`: el
#' diagnóstico sólo iguala columnas del mismo tipo y no volvió a compararlas,
#' salvo que el perfil nuevo ya muestre valores distintos (otros faltantes,
#' otra cantidad de distintos, otro mínimo o máximo); y uno que aparece sólo
#' por un cambio de tipo sale `aparecido` con esa causa en la descripción. Si el tope de un diagnóstico deja un hallazgo fuera del alcance
#' nuevo, se publica `no_evaluado` con el motivo de cobertura. La proximidad de
#' vocabulario también puede dejar pares con frecuencias parejas bajo su piso de
#' asimetría sin emitir un hallazgo; esa cobertura parcial se conserva como
#' `no_evaluado` al comparar, aunque el diagnóstico haya recorrido todos sus
#' valores. Cada argumento de
#' [perfilar()] tiene su lugar en la comparación:
#' habilita un diagnóstico, es una vara —su cambio se declara en la fila
#' `configuracion_umbrales`, que incluye los umbrales de las
#' relaciones de orden y aritméticas entre columnas y de las dependencias
#' funcionales, los del vocabulario y
#' `datos_personales_permitidos`, `validadores_personales`,
#' `umbral_documento_verificado` y `muestra_validadores`—, tiene su propia fila
#' de configuración, acota el trabajo y lo declara en `cobertura_diagnosticos`,
#' o no cambia los hallazgos. Una vara que uno de los dos perfiles no registra
#' —un perfil de una versión anterior— no se compara.
#' Una política con fila propia decide qué hallazgos se emiten, y que su fila
#' avise no alcanza: si la fila se publica, un hallazgo que esa política decide
#' en una columna que alcanza y que está en un solo perfil, o cuya severidad o
#' cuenta cambió, sale `no_comparable` con sus dos valores —`sospechoso` si era
#' del perfil anterior, con su severidad si es del nuevo— y la descripción
#' nombra la fila. Con los mismos datos, `normalizar = FALSE` ya no resuelve los
#' casi duplicados que la normalización encuentra ni `distinguir_mayusculas =
#' FALSE` el patrón raro de unas mayúsculas. Qué decide cada una y dónde:
#' `distinguir_mayusculas` y `expandir`, el patrón raro y el texto truncado;
#' `normalizar`, el vocabulario y los duplicados aproximados —no los exactos,
#' que son los mismos con cualquier normalización— en las columnas donde cambió
#' la normalización que se usa, la general o la propia de la columna
#' (`normalizar = list(ciudad = FALSE)` también se declara, y la regla de una
#' columna vale para la columna que nombra: `list(ciudad = FALSE)` y
#' `list(Ciudad = FALSE)` son dos políticas distintas); `dominios`, los
#' hallazgos de dominio de las columnas cuya regla declarada cambió, también
#' por el nombre de su columna (una regla que se infiere de los datos es parte
#' de la lectura, y no frena nada); el umbral, el método y `p` de
#' `duplicados_aproximados`, sus pares aproximados, y su largo máximo, también
#' los exactos, salvo que el largo máximo de las dos lecturas no supere
#' ninguno de los dos topes; `columnas_opcionales`, en las columnas que entraron o
#' salieron de la declaración y tienen algún faltante, lo que se cuenta sobre
#' las filas —los faltantes y lo que los explica, la constancia, los faltantes
#' disfrazados, los espacios sobrantes—, no lo que se mide sobre los valores
#' —atípicos, mayúsculas, patrones, cardinalidad, Benford—, y la ausencia
#' conjunta de cualquier columna, porque la opcional sale del grupo;
#' `aplicabilidad`, todos los hallazgos de las columnas que entraron, salieron
#' o siguen con otra regla, y la ausencia conjunta; y `sentinelas_numericos`,
#' `cadenas_ausencia` y `centinelas_fecha`, todos los hallazgos de las
#' columnas donde puede estar uno de los valores que las dos listas tratan
#' distinto. Ese valor se busca entero y con el pliegue de la detección —sin
#' mayúsculas ni blancos en los bordes; `nana` no está en `banana`—: uno que el
#' perfil contó como faltante disfrazado o centinela está; uno que su lista
#' declara y no contó, no está; uno que no declara está si cae entre el mínimo
#' y el máximo, entre las fechas extremas o en el vocabulario de la columna; y
#' si el perfil no lo dice —el vocabulario no se guardó, la evidencia muestra
#' sólo los más frecuentes—, la columna se alcanza. Una cadena incorporada
#' (`N/D`) se cuenta con cualquier lista y no alcanza nada; un centinela que
#' está en las dos listas alcanza sólo si una lo declara y la otra es la lista
#' por omisión, que lo trata con otra reserva; y lo que está fuera del universo
#' aplicable no entra en ninguna cifra. Dos reglas de aplicabilidad son la
#' misma si lo son por su forma: sin paréntesis de sobra, con los lados de `==`
#' y `!=` y las partes de `&` y `|` en cualquier orden, y `x > 0` igual a
#' `0 < x`. Una regla que lee un valor de su entorno (`~ g <= k`) es la misma
#' sólo si ese valor es el mismo en el entorno que guardó cada perfil; el del
#' entorno global no viaja con el perfil, y no se sabe. Con las mismas columnas
#' y otra regla, la fila sale `no_comparable` con severidad `error`: casi
#' siempre es otro universo, pero el texto no lo prueba —dos reglas distintas
#' pueden elegir las mismas filas—.
#' Ninguna decide un hallazgo de la tabla —filas repetidas o vacías, una clave
#' repetida—, ni lo que pasa en columnas que no alcanza. `muestra` y sus topes
#' sólo deciden qué filas se leen: lo que una lectura que muestreó no puede
#' probar lo decide la regla de la lectura. La protección de datos personales y
#' `max_patrones` no cambian qué hallazgos se emiten. Una política que uno de
#' los dos perfiles no registra —un perfil de una versión que no guardaba ese
#' campo de `meta`— no se sabe si cambió: su fila sale `no_comparable`, con
#' `no_registrado` del lado que no la tiene, y lo que decide no se afirma.
#' [perfilar()] y [perfilar_dbi()] registran los dominios aunque ninguna
#' columna tenga uno: un perfil sin `meta$dominios` es de una versión anterior.
#' Lo que se encendió o se declaró sigue saliendo `aparecido` como se dice
#' arriba, y lo que se apagó, `no_evaluado`.
#' La ausencia declarada (`cadenas_ausencia`, `sentinelas_numericos`) se lee
#' hoy como `NA` en toda la tabla, y cada perfil lo registra en
#' `meta$lectura_ausencia`. Un perfil que no lo registra es de una versión que
#' la leía de otro modo, y sobre los mismos datos cuenta distinto. Si alguna
#' columna con una declaración guarda celdas declaradas
#' —`n_faltantes_disfrazados`— en alguno de los dos perfiles, la fila
#' `configuracion_lectura_ausencia` lo dice y lo que esas celdas deciden sale
#' `no_comparable`, una fila por columna y aspecto; las demás columnas se comparan
#' como siempre. Volver a perfilar los datos anteriores lo resuelve.
#' En lo demás, la comparación no sabe de versiones: un perfil guardado por una
#' versión que
#' todavía no emitía un tipo de hallazgo no lo trae, y comparado con uno nuevo
#' de los mismos datos ese hallazgo sale `aparecido`. Pasa con
#' `relacion_funcional_columnas` frente a un perfil anterior a ese hallazgo: una
#' fila `aparecido` por cada dependencia casi exacta, en cada sentido.
#'
#' Los hallazgos que cuentan filas de la tabla y no pertenecen a una columna
#' concreta tampoco se declaran resueltos si aparecieron o desaparecieron
#' columnas entre las corridas: cambio el universo que define esas filas. En
#' ese caso se publica `no_comparable`, con severidad `error`, y se nombran las
#' columnas cambiadas. Con las mismas columnas, el veredicto `resuelto` se
#' conserva.
#'
#' @section Perfiles de una base de datos:
#' Un objeto de [perfilar_dbi()] trae dos bloques con universos distintos: el
#' resumen SQL (`resumen_tabla`), que calcula el motor, y el perfil de muestra
#' (`perfil_muestra`), que calcula R sobre las filas leídas. Con `muestra = Inf`
#' —el valor por omisión— la muestra cubre la tabla y la comparación es la
#' misma que entre sus dos perfiles de muestra. Contra un perfil en memoria que
#' muestreó, el perfil de muestra del objeto de la base es una de las dos
#' lecturas: lo que la muestra en memoria no puede probar —el tipo inferido de
#' una columna de texto y lo que condiciona, los patrones, un hallazgo que sólo
#' vio una de las dos— sale `no_comparable` como entre dos perfiles en memoria,
#' con la fila `muestra`.
#'
#' Si la muestra de algún lado no cubre la tabla, cada aspecto se toma del
#' universo más amplio que lo mide. El rango de las columnas numéricas y la
#' cardinalidad salen del resumen SQL cuando la cifra tiene estado `calculado`
#' sobre la tabla completa en los dos lados; del lado de un perfil en memoria,
#' de ese perfil. Los faltantes conservan su definición —los `NULL` y los
#' disfrazados—: los primeros los cuenta el motor sobre la tabla y los segundos
#' se estiman sobre la muestra, porque el resumen SQL no reconoce centinelas ni
#' cadenas de ausencia; por eso **un faltante disfrazado que entra en filas que
#' la muestra no lee no aparece**, y la fila `muestra` lo dice. Las dos partes
#' se suman sólo si miden sobre el mismo denominador: con una declaración de
#' aplicabilidad o de columnas opcionales —que el resumen SQL no aplica— queda la
#' estimación de la muestra, rotulada `muestra`. Los patrones, los hallazgos y el
#' tipo inferido sólo los mide la muestra, y no se comparan como cambios de la
#' tabla. Los extremos de una fecha —también la que se guarda como texto— se
#' compararían si el resumen SQL los calculara en los dos lados; no los calcula,
#' y la fila `rango / no_comparable` lo dice con el motivo
#' `sin_cifra_sql:el_resumen_sql_no_calcula_minimo_fecha_ni_maximo_fecha`. El
#' vocabulario tampoco: el resumen SQL no guarda valores, y sus columnas se
#' declaran en una fila `vocabulario / no_comparable` con el motivo
#' `sin_cifra_sql:el_resumen_sql_no_guarda_valores`.
#'
#' Una cifra SQL que en algún lado no se calculó sobre la tabla completa
#' —`no_disponible`, `no_solicitado`, `omitido_por_costo`, `estimado_motor`
#' (también contra otra estimación del motor), las de
#' `universo = "muestra_motor"`— no se compara: una fila `no_comparable` por
#' aspecto, con `columna` en `NA`, nombra en `evidencia` cada columna con su
#' motivo, `estado_sql:<anterior>_vs_<actual>` o
#' `universo_distinto:<anterior>_vs_<actual>`, con lo que el motor dijo de la
#' cifra y, si un lado no la pidió, la métrica de `perfilar_dbi()` que falta
#' (por ejemplo `basicos` para el rango). La que la protección omitió se declara
#' en `campos_protegidos`.
#' Una columna `INTEGER` de DuckDB que un perfil declara con el entero `-2^31`
#' leído como faltante (`resumen_tabla$meta$entero_minimo_duckdb`) no publica
#' las cifras de su muestra: en cualquiera de los dos lados, su faltantes, su
#' cardinalidad y su rango no se comparan, y una fila `no_comparable` por
#' aspecto lo dice con el motivo `entero_minimo_duckdb`.
#'
#' El rango y la cardinalidad del resumen SQL se comparan sólo entre columnas de
#' la misma familia de tipo —número, texto, fecha, lógico—: un booleano contra un
#' entero `0/1`, o un entero que pasa a texto con las mismas cifras, no tienen un
#' rango que comparar, y el motivo es `tipo_distinto:<anterior>_vs_<actual>`; la
#' fila de `tipo_declarado` ya dice el cambio.
#'
#' La cardinalidad de una columna de texto sólo se compara entre dos objetos del
#' mismo controlador cuya columna tiene el mismo cotejamiento: el motor cuenta
#' valores distintos con el cotejamiento de la columna —que puede ignorar
#' mayúsculas o acentos— y R por bytes, y los mismos datos con `COLLATE NOCASE` y
#' con `COLLATE BINARY` darían una deriva falsa. [perfilar_dbi()] lee el
#' cotejamiento de cada columna en SQLite y en DuckDB (`meta$cotejamientos` del
#' resumen); en otro motor, o contra un perfil en memoria, la cardinalidad de
#' texto se declara `no_comparable` con el motivo
#' `cotejamiento_no_verificado:...`, y con cotejamientos distintos,
#' `cotejamiento_distinto:<anterior>_vs_<actual>`.
#'
#' Para comparar una entrega en la base con otra en un archivo, conviene leer el
#' archivo con los tipos de la base: un número entero en un CSV se relee como
#' entero, y el cambio de tipo se publica aunque los datos sean los mismos.
#'
#' @export
#' @seealso [perfilar()], [detectar_deriva_calidad()], [reportar()],
#'   [comparar_equivalencia()]
#'
#' @examples
#' anterior <- perfilar(data.frame(codigo = c("AA1", "AA2")),
#'                      fecha = as.POSIXct("2026-01-01", tz = "UTC"))
#' actual <- perfilar(data.frame(codigo = c("AA1", "B-2"), nueva = 1:2),
#'                    fecha = as.POSIXct("2026-02-01", tz = "UTC"))
#' comparar_perfiles(anterior, actual)
comparar_perfiles <- function(anterior, actual, umbral_cambio = 0.05,
                              umbral_error = 0.20) {
  lado_a <- .lado_deriva(anterior, "anterior")
  lado_b <- .lado_deriva(actual, "actual")
  lecturas <- list(
    a = .lectura_memoria_deriva(lado_a), b = .lectura_memoria_deriva(lado_b)
  )
  # Un objeto de una base contra un perfil en memoria: el de la base entra con
  # su perfil de muestra, para que lo que la muestra en memoria no puede probar
  # siga la misma regla que entre dos perfiles en memoria.
  if (xor(isTRUE(lado_a$muestra$es_dbi), isTRUE(lado_b$muestra$es_dbi))) {
    if (isTRUE(lado_a$muestra$es_dbi)) lecturas$a <- .lectura_dbi_deriva(lado_a)
    if (isTRUE(lado_b$muestra$es_dbi)) lecturas$b <- .lectura_dbi_deriva(lado_b)
  }
  lectura_distinta <- .lectura_memoria_distinta(lecturas$a, lecturas$b)
  anterior <- lado_a$perfil
  actual <- lado_b$perfil
  .exigir_orden_temporal(
    anterior$meta$fecha_hora, actual$meta$fecha_hora, "comparar_perfiles()",
    declaradas = isTRUE(anterior$meta$fecha_declarada) &&
      isTRUE(actual$meta$fecha_declarada)
  )
  if (!.son_numeros_escalares(list(umbral_cambio, umbral_error))) {
    .detener(
      "Los umbrales deben estar en [0, 1] y `umbral_error` no puede ser menor.",
      call. = FALSE
    )
  }
  umbrales <- c(umbral_cambio, umbral_error)
  if (!is.numeric(umbrales) || anyNA(umbrales) ||
      any(!is.finite(umbrales)) || any(umbrales < 0 | umbrales > 1) ||
      umbral_error < umbral_cambio) {
    .detener(
      "Los umbrales deben estar en [0, 1] y `umbral_error` no puede ser menor.",
      call. = FALSE
    )
  }
  fecha_anterior <- .fecha_utc(anterior$meta$fecha_hora)
  fecha_actual <- .fecha_utc(actual$meta$fecha_hora)
  mapa_a <- .mapa_columnas_perfil(anterior)
  mapa_b <- .mapa_columnas_perfil(actual)
  compuertas <- .compuertas_deriva(anterior, actual, mapa_a, mapa_b, lecturas)
  muestra_a <- lado_a$muestra
  muestra_b <- lado_b$muestra
  muestra_no_comparable <- isTRUE(muestra_a$es_muestra) ||
    isTRUE(muestra_b$es_muestra)
  # Con la muestra de algun lado que no cubre la tabla, lo que la muestra no
  # puede afirmar sale de las cifras de tabla entera, si los dos lados las
  # tienen: el resumen SQL de una base, o el perfil cuyas filas son la tabla.
  capa_tabla <- muestra_no_comparable &&
    (!is.null(lado_a$resumen) || lado_a$cubre) &&
    (!is.null(lado_b$resumen) || lado_b$cubre)
  no_comparables_tabla <- list(
    cardinalidad = character(), rango = character(), vocabulario = character()
  )
  acumulador <- .nuevo_acumulador_deriva(
    fecha_anterior, fecha_actual, lado_a, lado_b, mapa_a, mapa_b
  )
  agregar <- acumulador$agregar

  # El total de filas de cada lado para la evidencia de la fila `muestra`. Con
  # dos perfiles en memoria se conoce el de los dos, tambien el del que cubre
  # su tabla. Con un objeto de una base que muestreo, la fila es la de su
  # muestra -que tiene su propio mecanismo- y dice lo de siempre.
  lectura_distinta_fila <- lectura_distinta && !muestra_no_comparable
  total_fuente <- function(muestra, lectura) {
    if (lectura_distinta_fila && !is.null(lectura)) {
      lectura$total
    } else muestra$filas_totales_fuente
  }
  if (muestra_no_comparable || lectura_distinta) {
    agregar(
      NA_character_, "muestra", "no_comparable", "sospechoso",
      if (is.finite(muestra_a$filas_observadas)) muestra_a$filas_observadas else NA,
      if (is.finite(muestra_b$filas_observadas)) muestra_b$filas_observadas else NA,
      significativo = FALSE,
      descripcion = if (capa_tabla) {
        paste(
          "Al menos uno de los perfiles DBI fue calculado sobre una muestra;",
          "sus patrones, hallazgos, vocabularios, extremos de fechas y tipos",
          "inferidos no se comparan como cambios de la tabla fuente. El rango",
          "num\u00e9rico y la cardinalidad salen del resumen SQL de la tabla",
          "entera cuando sus cifras se pueden comparar -si no, una fila",
          "`no_comparable` dice por qu\u00e9-, y los",
          "faltantes suman los NULL que cuenta el motor y los disfrazados",
          "estimados sobre las filas le\u00eddas: un faltante disfrazado que entra",
          "en filas que la muestra no lee no aparece."
        )
      } else {
        if (lectura_distinta_fila) {
          paste(
            "Los perfiles no leyeron la misma cantidad de filas y al menos",
            "uno ley\u00f3 una muestra de su tabla (otra `muestra`, otro",
            "`max_celdas_muestra`, otra cantidad de columnas, o una tabla que",
            "cruz\u00f3 el tope). Lo que un perfil en memoria calcula sobre la",
            "muestra -los patrones, el tipo inferido de una columna de texto-",
            "y un hallazgo que est\u00e1 en un solo perfil se afirman s\u00f3lo",
            "donde la otra lectura cubri\u00f3 las filas sobre las que se",
            "calculan; y lo que ese tipo y los formatos de fecha condicionan,",
            "s\u00f3lo si son los mismos en los dos perfiles. Si no, salen",
            "`no_comparable` con sus dos valores. Lo dem\u00e1s sale de la columna",
            "entera y se compara."
          )
        } else paste(
          "Al menos uno de los perfiles DBI fue calculado sobre una muestra;",
          "sus rangos, cardinalidades, patrones y hallazgos no se comparan como",
          "cambios de la tabla fuente."
        )
      },
      evidencia = paste0(
        "Filas observadas: ", .texto_numero_deriva(muestra_a$filas_observadas),
        " -> ", .texto_numero_deriva(muestra_b$filas_observadas), "; total de",
        " la fuente: ", .texto_numero_deriva(total_fuente(muestra_a, lecturas$a)),
        " -> ", .texto_numero_deriva(total_fuente(muestra_b, lecturas$b)),
        "; lectura: ", .texto_lectura_deriva(muestra_a), " -> ",
        .texto_lectura_deriva(muestra_b), "."
      )
    )
  }

  campos <- .campos_comparables_deriva(anterior, actual)
  for (aspecto in names(campos$ausentes)) {
    lados <- campos$ausentes[[aspecto]]
    texto_lado <- function(x) {
      if (!length(x)) "los trae todos" else paste(x, collapse = ", ")
    }
    agregar(
      NA_character_, aspecto, "no_comparable", "error",
      texto_lado(lados$anterior), texto_lado(lados$actual),
      universo = c(NA_character_, NA_character_),
      descripcion = paste0(
        "Uno de los dos perfiles no trae los campos que esta versi\u00f3n necesita ",
        "para comparar ", gsub("_", " ", aspecto, fixed = TRUE),
        "; esa parte no se compara."
      ),
      evidencia = paste0(
        "Campos ausentes en el perfil anterior: ", texto_lado(lados$anterior),
        "; en el actual: ", texto_lado(lados$actual),
        ". Suele pasar al comparar contra un perfil guardado por otra ",
        "versi\u00f3n de lupa."
      )
    )
  }

  estructura <- .comparar_estructura_deriva(
    anterior, actual, mapa_a, mapa_b, agregar
  )
  aparecidas <- estructura$aparecidas
  desaparecidas <- estructura$desaparecidas
  comunes <- estructura$comunes
  marcas_a <- estructura$marcas_a
  marcas_b <- estructura$marcas_b
  # Las columnas cuyos hallazgos se dan por de diseno: marca `coincide` en cada
  # entrega donde esta la columna. Y las que figuran como marca en un registro
  # sin huella, cuyas filas de hallazgo dicen por que siguen al perfil. Ver
  # `.comparar_estructura_deriva()`.
  bajables <- estructura$bajables
  sin_confirmar <- estructura$sin_confirmar
  sin_atribuir <- estructura$sin_atribuir
  proteccion_a <- estructura$proteccion_a
  proteccion_b <- estructura$proteccion_b
  politica_proteccion_cambiada <- estructura$politica_proteccion_cambiada
  campos_protegidos <- estructura$campos_protegidos

  metricas <- .comparar_metricas_deriva(
    anterior, actual, lado_a, lado_b, mapa_a, mapa_b, campos, comunes,
    capa_tabla, muestra_no_comparable, umbral_cambio, umbral_error,
    politica_proteccion_cambiada, campos_protegidos, no_comparables_tabla,
    agregar
  )
  campos_protegidos <- metricas$campos_protegidos
  no_comparables_tabla <- metricas$no_comparables_tabla

  vocabulario <- .comparar_vocabulario_deriva(
    anterior, actual, mapa_a, mapa_b, campos, comunes, capa_tabla,
    muestra_no_comparable, umbral_cambio, umbral_error, campos_protegidos,
    no_comparables_tabla, agregar
  )
  campos_protegidos <- vocabulario$campos_protegidos
  no_comparables_tabla <- vocabulario$no_comparables_tabla

  .comparar_patrones_deriva(
    anterior, actual, lado_a, lado_b, mapa_a, mapa_b, comunes, umbral_cambio,
    umbral_error, agregar
  )

  ausencias <- .comparar_ausencias_deriva(anterior, actual, agregar)
  sentinelas_a <- ausencias$sentinelas_a
  sentinelas_b <- ausencias$sentinelas_b
  sentinelas_comparables <- ausencias$sentinelas_comparables

  .comparar_filas_proteccion_duplicados_deriva(
    anterior, actual, lado_a, lado_b, muestra_a, muestra_b, proteccion_a,
    proteccion_b, politica_proteccion_cambiada, agregar
  )

  configuraciones <- .comparar_configuraciones_deriva(anterior, actual, agregar)
  aplicabilidad_a <- configuraciones$aplicabilidad_a
  aplicabilidad_b <- configuraciones$aplicabilidad_b
  opcionales_a <- configuraciones$opcionales_a
  opcionales_b <- configuraciones$opcionales_b

  # Las filas ya publicadas, con las de configuracion incluidas, deciden que
  # columnas quedan fuera de la deriva de distribucion.
  cambios <- acumulador$obtener()
  distribucion <- .comparar_distribucion_deriva(
    anterior, actual, mapa_a, mapa_b, campos, cambios, muestra_no_comparable,
    aplicabilidad_a, aplicabilidad_b, opcionales_a, opcionales_b,
    sentinelas_a, sentinelas_b, sentinelas_comparables, umbral_cambio,
    agregar
  )
  sin_deriva_global <- distribucion$sin_deriva_global
  politicas <- c(
    .politicas_que_condicionan_deriva(acumulador$obtener(), anterior, actual),
    .frenos_lectura_ausencia_deriva(anterior, actual, agregar)
  )
  columnas_tocadas <- distribucion$columnas_tocadas
  columnas_resolucion_distinta <- distribucion$columnas_resolucion_distinta
  columnas_faltantes_distintos <- distribucion$columnas_faltantes_distintos

  .comparar_hallazgos_deriva(
    anterior, actual, mapa_a, mapa_b, aparecidas, desaparecidas,
    fecha_anterior, fecha_actual, columnas_tocadas,
    columnas_resolucion_distinta, columnas_faltantes_distintos,
    sin_deriva_global, umbral_cambio, umbral_error, agregar,
    lecturas = lecturas, compuerta_distinta = compuertas$distinta,
    politicas = politicas
  )
  cambios <- acumulador$obtener()
  .comparar_final_deriva(
    anterior, actual, mapa_a, mapa_b, capa_tabla, muestra_no_comparable,
    marcas_a, marcas_b, campos_protegidos, cambios, bajables = bajables,
    sin_confirmar = sin_confirmar, sin_atribuir = sin_atribuir,
    lecturas = lecturas, compuertas = compuertas, politicas = politicas
  )
}

# Las partes de `comparar_perfiles()`. Cada una recibe por argumento lo que lee,
# agrega sus filas con `agregar()` en el mismo orden en que la comparacion las
# publica y devuelve, en una lista con nombres, lo que usan las partes
# siguientes.

# Acumulador de las filas de la deriva: `agregar()` arma cada fila -con el
# universo de cada lado y el nombre original de la columna- y la guarda en
# orden; `obtener()` devuelve las filas guardadas hasta ese momento.
.nuevo_acumulador_deriva <- function(fecha_anterior, fecha_actual,
                                     lado_a, lado_b, mapa_a, mapa_b) {
  cambios <- list()
  k <- 0L
  agregar <- function(columna, aspecto, cambio, severidad, valor_anterior,
                      valor_actual, delta = NA_real_, cambio_relativo = NA_real_,
                      significativo = TRUE, descripcion, evidencia = "",
                      universo = NULL) {
    k <<- k + 1L
    if (is.null(universo)) {
      clave <- if (length(columna) && !is.na(columna)) columna else NA_character_
      universo <- c(
        .universo_fila_deriva(aspecto, lado_a, mapa_a$indice[match(clave, mapa_a$clave)]),
        .universo_fila_deriva(aspecto, lado_b, mapa_b$indice[match(clave, mapa_b$clave)])
      )
    }
    original <- if (length(columna) && !is.na(columna)) {
      indice <- match(columna, c(mapa_a$clave, mapa_b$clave))
      if (!is.na(indice)) {
        fuente <- c(mapa_a$original, mapa_b$original)
        fuente[[indice]]
      } else columna
    } else columna
    cambios[[k]] <<- data.frame(
      columna = original, aspecto = aspecto, cambio = cambio,
      severidad = severidad, valor_anterior = .texto_deriva(valor_anterior),
      valor_actual = .texto_deriva(valor_actual), delta = delta,
      cambio_relativo = cambio_relativo, significativo = significativo,
      fecha_anterior = fecha_anterior, fecha_actual = fecha_actual,
      descripcion = descripcion, evidencia = evidencia,
      universo_anterior = universo[[1L]], universo_actual = universo[[2L]],
      stringsAsFactors = FALSE
    )
  }
  list(agregar = agregar, obtener = function() cambios)
}

# Columnas que desaparecen o aparecen -las marcas de limpieza, con severidad
# `ok`- y la politica de proteccion de cada lado.
.comparar_estructura_deriva <- function(anterior, actual, mapa_a, mapa_b,
                                        agregar) {
  desaparecidas <- setdiff(mapa_a$clave, mapa_b$clave)
  aparecidas <- setdiff(mapa_b$clave, mapa_a$clave)
  # Las marcas que agrega `aplicar()` -`.fila_duplicada`, `.grupo_duplicado`,
  # `.ausente_<x>`, `.outlier_<x>`- se reconocen por lo que el perfil registro
  # de la tabla (`general$marcas_limpieza`, del atributo que deja `aplicar()`),
  # no por el nombre: una columna del usuario llamada `.fila_duplicada` que
  # desaparecia salia `ok`. Comparar antes y despues de limpiar publicaba cada
  # marca como "Aparecio una columna", severidad `error`: la alarma era la
  # limpieza que el usuario pidio. La fila queda -la tabla si cambio de forma-
  # con severidad `ok`.
  #
  # Se reconocen por el estado que publico cada perfil, por posicion
  # (`.estado_marcas_por_columna()`), y aca cuenta tambien la marca que ya no
  # coincide: quedarse con algunas filas de lo limpio cambia la huella y la
  # columna sigue siendo la marca que agrego la limpieza. La fila lo dice en la
  # evidencia.
  estados_a <- .estado_marcas_por_columna(anterior)
  estados_b <- .estado_marcas_por_columna(actual)
  marcas_perfil <- function(estados, mapa,
                            cuales = c("coincide", "desactualizada",
                                       "no_coincide", "sin_huella")) {
    mapa$clave[estados[mapa$indice] %in% cuales]
  }
  marcas_a <- marcas_perfil(estados_a, mapa_a)
  marcas_b <- marcas_perfil(estados_b, mapa_b)
  cambiadas_a <- marcas_perfil(estados_a, mapa_a, "no_coincide")
  cambiadas_b <- marcas_perfil(estados_b, mapa_b, "no_coincide")
  viejas_a <- marcas_perfil(estados_a, mapa_a, "desactualizada")
  viejas_b <- marcas_perfil(estados_b, mapa_b, "desactualizada")
  sin_huella_a <- marcas_perfil(estados_a, mapa_a, "sin_huella")
  sin_huella_b <- marcas_perfil(estados_b, mapa_b, "sin_huella")
  # Los hallazgos de una columna solo se dan por de diseno si es marca
  # `coincide` en CADA entrega donde esta la columna, leida por posicion. La
  # union por nombre de las marcas de las dos entregas
  # tapaba un empeoramiento: limpio contra lo que volvio de un CSV -sin el
  # atributo-, o contra una tabla que reasigno el nombre `.grupo_duplicado` a una
  # columna del usuario, publicaba `faltantes` `ok -> error` con severidad `ok`.
  # Medido. Una columna que esta en una sola entrega -la marca que aparece al
  # limpiar- se juzga por esa. Un hallazgo solo trae el nombre de su columna:
  # con un nombre repetido en un perfil que publica la posicion, no se sabe si
  # es de la marca.
  repetidas <- function(perfil, mapa) {
    marcas <- perfil$general$marcas_limpieza
    if (!is.data.frame(marcas) || !"posicion" %in% names(marcas)) {
      return(character())
    }
    claves <- .nombres_para_operar(mapa$original)
    mapa$original[duplicated(claves) | duplicated(claves, fromLast = TRUE)]
  }
  # Una marca sin huella no entra. Su registro -el de una version anterior, o
  # la tabla `general$marcas_limpieza` de un perfil pegada a los datos- no
  # permite confirmar que la columna sea la que escribio `aplicar()`, y
  # `perfilar()` la diagnostica como dato. Darla aca por marca desmentia al
  # perfil de la misma entrega: una columna del usuario con 25,7 % de ausentes
  # puesta en `.grupo_duplicado` publicaba `constante` y `faltantes`
  # `sospechoso` en el perfil, y la comparacion, `ok -> sospechoso` con
  # severidad `ok`. Medido. La fila sigue lo que diagnostico el perfil y dice
  # por que (`sin_confirmar`), como la de una marca que no coincide.
  propias <- "coincide"
  todas <- union(mapa_a$clave, mapa_b$clave)
  estado_en <- function(estados, mapa) {
    estados[mapa$indice[match(todas, mapa$clave)]]
  }
  en_a <- todas %in% mapa_a$clave
  en_b <- todas %in% mapa_b$clave
  bajable <- (!en_a | estado_en(estados_a, mapa_a) %in% propias) &
    (!en_b | estado_en(estados_b, mapa_b) %in% propias)
  originales <- ifelse(
    en_a, mapa_a$original[match(todas, mapa_a$clave)],
    mapa_b$original[match(todas, mapa_b$clave)]
  )
  bajables <- setdiff(
    unique(originales[bajable]),
    c(repetidas(anterior, mapa_a), repetidas(actual, mapa_b))
  )
  # Las columnas que alguna entrega trae como marca sin huella. Con un nombre
  # repetido no se sabe de cual de las homonimas es el hallazgo, y la fila dice
  # eso (`sin_atribuir`): callarlo dejaba una alarma sobre el nombre de una
  # marca sin ninguna razon.
  sin_huella_alguna <- unique(originales[
    (en_a & estado_en(estados_a, mapa_a) %in% "sin_huella") |
      (en_b & estado_en(estados_b, mapa_b) %in% "sin_huella")
  ])
  nombres_repetidos <- c(repetidas(anterior, mapa_a), repetidas(actual, mapa_b))
  sin_confirmar <- setdiff(sin_huella_alguna, nombres_repetidos)
  sin_atribuir <- intersect(sin_huella_alguna, nombres_repetidos)
  evidencia_marca <- paste(
    "Es una marca del plan de limpieza: la agrega `aplicar()` y no es una",
    "columna de la entrega. No se comparan sus m\u00e9tricas."
  )
  evidencia_cambiada <- paste(
    evidencia_marca,
    "Su contenido ya no coincide con el que escribi\u00f3 `aplicar()`: la",
    "tabla cambi\u00f3 despu\u00e9s de limpiar (filas agregadas, quitadas,",
    "reordenadas o editadas, o la columna reemplazada)."
  )
  evidencia_vieja <- paste(
    evidencia_marca,
    "Sus grupos ya no son las filas duplicadas de los datos: cambiaron valores",
    "despu\u00e9s de marcarlas."
  )
  # Aparecer o desaparecer sigue siendo `ok` para una marca registrada, tambien
  # sin huella; la evidencia dice que no se pudo confirmar.
  evidencia_sin_huella <- paste(
    "Figura como marca del plan de limpieza en un registro sin huella, que no",
    "permite confirmar que la columna sea la que escribi\u00f3 `aplicar()`. No",
    "se comparan sus m\u00e9tricas; sus hallazgos se comparan como los de",
    "cualquier columna."
  )
  evidencia_de <- function(columna, cambiadas, viejas, sin_huella) {
    if (columna %in% cambiadas) evidencia_cambiada else
      if (columna %in% viejas) evidencia_vieja else
        if (columna %in% sin_huella) evidencia_sin_huella else evidencia_marca
  }
  for (columna in desaparecidas) {
    marca <- columna %in% marcas_a
    agregar(
      columna, "columna", "desaparecida", if (marca) "ok" else "error",
      columna, NA_character_,
      descripcion = if (marca) {
        "Desapareci\u00f3 una marca que agrega el plan de limpieza."
      } else "La columna desapareci\u00f3 de la entrega actual.",
      evidencia = if (marca) {
        evidencia_de(columna, cambiadas_a, viejas_a, sin_huella_a)
      } else {
        "No se comparan sus m\u00e9tricas, patrones ni rango."
      }
    )
  }
  for (columna in aparecidas) {
    marca <- columna %in% marcas_b
    agregar(
      columna, "columna", "aparecida", if (marca) "ok" else "error",
      NA_character_, columna,
      descripcion = if (marca) {
        "Apareci\u00f3 una marca que agrega el plan de limpieza."
      } else "Apareci\u00f3 una columna que no estaba en la entrega anterior.",
      evidencia = if (marca) {
        evidencia_de(columna, cambiadas_b, viejas_b, sin_huella_b)
      } else {
        "No existe una base anterior para sus m\u00e9tricas."
      }
    )
  }

  comunes <- intersect(mapa_a$clave, mapa_b$clave)
  # Una marca que esta en las dos entregas y cambio de estado -de `coincide` a
  # `desactualizada` o a `no_coincide`, o al reves- es un cambio de la tabla,
  # aunque ningun hallazgo lo muestre: una marca de grupo sin ningun `NA` cuyos
  # grupos se rompieron no tiene `faltantes` que cambie. Medido: dos valores
  # intercambiados entre parejas daban una comparacion vacia. Una marca sin
  # huella no tiene estado que comparar.
  for (columna in comunes) {
    estado_a <- estados_a[mapa_a$indice[match(columna, mapa_a$clave)]]
    estado_b <- estados_b[mapa_b$indice[match(columna, mapa_b$clave)]]
    if (is.na(estado_a) || is.na(estado_b) ||
        "sin_huella" %in% c(estado_a, estado_b) ||
        identical(estado_a, estado_b)) {
      next
    }
    agregar(
      columna, "columna", "modificado",
      if (identical(estado_b, "coincide")) "ok" else "sospechoso",
      estado_a, estado_b,
      descripcion = "Cambi\u00f3 el estado de una marca de `aplicar()`.",
      evidencia = switch(
        estado_b,
        coincide = paste(
          "La marca vuelve a ser la que escribi\u00f3 `aplicar()` y sus grupos,",
          "los de los datos."
        ),
        desactualizada = paste(
          "Sus grupos ya no son las filas duplicadas de los datos: cambiaron",
          "valores despu\u00e9s de marcarlas."
        ),
        paste(
          "La columna ya no coincide con la que escribi\u00f3 `aplicar()`: la",
          "tabla cambi\u00f3 despu\u00e9s de limpiar."
        )
      )
    )
  }
  # La politica se mira antes de recorrer las columnas: si cambio la politica
  # entera, su fila `configuracion_proteccion` ya explica cada columna y la fila
  # por columna no se repite.
  proteccion_a <- .proteccion_declarada_perfil(anterior)
  proteccion_b <- .proteccion_declarada_perfil(actual)
  politica_proteccion_cambiada <- !is.na(proteccion_a) && !is.na(proteccion_b) &&
    !identical(proteccion_a, proteccion_b)
  campos_protegidos <- .campos_protegidos_equivalencia_vacios()
  list(
    aparecidas = aparecidas,
    desaparecidas = desaparecidas,
    comunes = comunes,
    marcas_a = marcas_a,
    marcas_b = marcas_b,
    bajables = bajables,
    sin_confirmar = sin_confirmar,
    sin_atribuir = sin_atribuir,
    proteccion_a = proteccion_a,
    proteccion_b = proteccion_b,
    politica_proteccion_cambiada = politica_proteccion_cambiada,
    campos_protegidos = campos_protegidos
  )
}

# Por columna comun: tipos y unidad, faltantes, cardinalidad, alcance del
# resumen, proteccion por columna y rango. Amplia los campos protegidos y lo que
# la capa SQL no puede comparar.
.comparar_metricas_deriva <- function(
    anterior, actual, lado_a, lado_b, mapa_a, mapa_b, campos, comunes,
    capa_tabla, muestra_no_comparable, umbral_cambio, umbral_error,
    politica_proteccion_cambiada, campos_protegidos, no_comparables_tabla,
    agregar) {
  for (columna in comunes) {
    indice_a <- mapa_a$indice[match(columna, mapa_a$clave)]
    indice_b <- mapa_b$indice[match(columna, mapa_b$clave)]
    a <- anterior$columnas[indice_a, , drop = FALSE]
    b <- actual$columnas[indice_b, , drop = FALSE]
    # `unidad` va con los tipos y no con los conteos: es texto y se compara por
    # igualdad, no por delta. Y va con severidad `error` por el mismo motivo que
    # `tipo_declarado` -es el precedente del aspecto hermano-: un cambio de unidad
    # hace que la misma cifra signifique otra cosa, que es exactamente lo que
    # `set_units(c(1,2,3), "m")` y `"km"` demostraban al publicar filas identicas.
    tipos_comparables <- intersect(
      c("tipo_declarado", "tipo_inferido", "unidad"), campos$comparables
    )
    for (campo in tipos_comparables) {
      if (!.distinto_deriva(a[[campo]], b[[campo]])) next
      universo_tipo <- NULL
      evidencia_tipo <- ""
      if (identical(campo, "tipo_declarado")) {
        tipo <- .tipo_declarado_deriva(
          lado_a, lado_b, mapa_a$original[match(columna, mapa_a$clave)],
          mapa_b$original[match(columna, mapa_b$clave)]
        )
        if (isTRUE(tipo$omitir)) next
        universo_tipo <- tipo$universo
        evidencia_tipo <- tipo$evidencia
      }
      # La unidad tiene DOS casos y no uno, y tratarlos igual publicaba una
      # afirmacion falsa. Con unidad en los dos lados -`m` contra `km`-, el mismo
      # numero significa otra cosa y eso es `error`. Con `NA` en uno de los dos,
      # lo que cambio es si la columna DECLARA su unidad, y ahi la frase "el
      # mismo numero significa otra cosa" puede ser falsa: si la entrega anterior
      # no publicaba ninguna cifra -como una columna que se abstenia del resumen-,
      # no hay ningun numero que haya cambiado de significado.
      unidad_en_los_dos <- identical(campo, "unidad") &&
        !is.na(a[[campo]][[1L]]) && !is.na(b[[campo]][[1L]])
      severidad <- if (identical(campo, "unidad") && !unidad_en_los_dos) {
        "sospechoso"
      } else {
        "error"
      }
      descripcion <- if (identical(campo, "unidad")) {
        if (unidad_en_los_dos) {
          paste0(
            "Cambi\u00f3 la unidad en la que la columna publica sus cifras: el ",
            "mismo n\u00famero significa otra cosa."
          )
        } else if (is.na(a[[campo]][[1L]])) {
          paste0(
            "La columna pas\u00f3 a declarar su unidad; antes no declaraba ninguna. ",
            "No es un cambio de las cifras sino de lo que la entrega declara ",
            "sobre ellas."
          )
        } else {
          paste0(
            "La columna dej\u00f3 de declarar su unidad. No es un cambio de las ",
            "cifras sino de lo que la entrega declara sobre ellas."
          )
        }
      } else {
        paste0(
          "Cambi\u00f3 el ", gsub("_", " ", campo, fixed = TRUE),
          " de la columna."
        )
      }
      agregar(
        columna, campo, "modificado", severidad, a[[campo]], b[[campo]],
        descripcion = descripcion, evidencia = evidencia_tipo,
        universo = universo_tipo
      )
    }
    nombre_a <- mapa_a$original[match(columna, mapa_a$clave)]
    nombre_b <- mapa_b$original[match(columna, mapa_b$clave)]
    # Una columna que un lado declara con el entero -2^31 leido como faltante no
    # publica las cifras de su muestra como calculadas: leerlas como un cambio
    # de los datos seria afirmar lo que el perfil ya dijo que no midio.
    sin_cifras_muestra <- .entero_minimo_duckdb_deriva(lado_a, nombre_a) ||
      .entero_minimo_duckdb_deriva(lado_b, nombre_b)
    motivo_sin_cifras <- paste0(
      nombre_a, ": entero_minimo_duckdb:cifras_de_la_muestra_no_publicadas"
    )
    for (especificacion in list(
      c(campo = "prop_faltantes_totales", aspecto = "faltantes"),
      c(campo = "tasa_distintos", aspecto = "cardinalidad")
    )) {
      campo <- especificacion[["campo"]]
      aspecto <- especificacion[["aspecto"]]
      if (!aspecto %in% campos$comparables) next
      if (sin_cifras_muestra) {
        no_comparables_tabla[[aspecto]] <- c(
          no_comparables_tabla[[aspecto]], motivo_sin_cifras
        )
        next
      }
      valor_a <- a[[campo]]
      valor_b <- b[[campo]]
      distintos <- list(a$n_distintos, b$n_distintos)
      universo <- NULL
      partes <- NULL
      usar_sql_faltantes <- identical(aspecto, "faltantes") && (
        muestra_no_comparable ||
          (!is.null(lado_a$resumen) && !is.null(lado_b$resumen))
      )
      if (usar_sql_faltantes) {
        faltantes_a <- .faltantes_lado_deriva(lado_a, a, nombre_a)
        faltantes_b <- .faltantes_lado_deriva(lado_b, b, nombre_b)
        valor_a <- faltantes_a$valor
        valor_b <- faltantes_b$valor
        universo <- c(faltantes_a$universo, faltantes_b$universo)
        if ("mixto" %in% universo) partes <- list(faltantes_a, faltantes_b)
      }
      if (capa_tabla && identical(aspecto, "cardinalidad")) {
        tasa_a <- .cifra_tabla_lado_deriva(lado_a, nombre_a, "tasa_distintos", a)
        tasa_b <- .cifra_tabla_lado_deriva(lado_b, nombre_b, "tasa_distintos", b)
        familia_a <- .familia_tipo_deriva(a$tipo_declarado)
        familia_b <- .familia_tipo_deriva(b$tipo_declarado)
        motivo <- if (!identical(familia_a, familia_b)) {
          paste0("tipo_distinto:", familia_a, "_vs_", familia_b)
        } else {
          .motivo_tabla_deriva(
            .motivo_cifras_sql_no_comparables(tasa_a, tasa_b), tasa_a, tasa_b,
            c("n_distintos", "tasa_distintos")
          )
        }
        # El motor cuenta los distintos de un texto con el cotejamiento de la
        # columna, que puede ignorar mayusculas o acentos, y R por bytes. Medido:
        # los mismos correos en una columna `COLLATE NOCASE` de SQLite daban
        # tasa 0,5 contra 1 de un CSV, y contra la misma tabla con `COLLATE
        # BINARY` en el mismo motor, tambien; nada en las cifras lo distingue de
        # un cambio real. Se compara solo entre dos entregas del mismo
        # controlador cuyo cotejamiento se leyo y es el mismo
        # (`meta$cotejamientos`); no publicarla nunca perdia, medido, 20 de 20
        # cambios reales en DuckDB.
        if (is.na(motivo) && identical(familia_a, "texto")) {
          cotejamiento_a <- .cotejamiento_lado_deriva(lado_a, nombre_a)
          cotejamiento_b <- .cotejamiento_lado_deriva(lado_b, nombre_b)
          motivo <- if (!identical(lado_a$conexion, lado_b$conexion)) {
            "cotejamiento_no_verificado:texto_contado_por_motores_distintos"
          } else if (is.na(cotejamiento_a) || is.na(cotejamiento_b)) {
            "cotejamiento_no_verificado:el_motor_no_declara_el_cotejamiento_de_la_columna"
          } else if (!identical(cotejamiento_a, cotejamiento_b)) {
            paste0("cotejamiento_distinto:", cotejamiento_a, "_vs_", cotejamiento_b)
          } else NA_character_
        }
        if (!is.na(motivo)) {
          no_comparables_tabla$cardinalidad <- c(
            no_comparables_tabla$cardinalidad, paste0(nombre_a, ": ", motivo)
          )
          next
        }
        valor_a <- tasa_a$valor
        valor_b <- tasa_b$valor
        distintos <- list(
          .cifra_tabla_lado_deriva(lado_a, nombre_a, "n_distintos", a)$valor,
          .cifra_tabla_lado_deriva(lado_b, nombre_b, "n_distintos", b)$valor
        )
        universo <- c("tabla_completa", "tabla_completa")
      }
      if (.distinto_deriva(valor_a, valor_b)) {
        cambio <- .cambio_metrica_deriva(
          aspecto, valor_a, valor_b, umbral_cambio, umbral_error, distintos
        )
        evidencia <- cambio$evidencia
        if (!is.null(partes)) {
          texto_parte <- function(x) {
            if (identical(x$universo, "mixto")) {
              paste0(
                "NULL del motor ", .formatear_decimal_publicado(x$nulos, 4L),
                " + disfrazados en la muestra ",
                .formatear_decimal_publicado(x$disfrazados, 4L)
              )
            } else {
              paste0(
                if (identical(x$universo, "muestra")) "muestra " else "tabla entera ",
                .formatear_decimal_publicado(x$valor, 4L)
              )
            }
          }
          evidencia <- paste0(
            evidencia, " Anterior: ", texto_parte(partes[[1L]]), "; actual: ",
            texto_parte(partes[[2L]]), "."
          )
        }
        agregar(
          columna, aspecto, "modificado", cambio$severidad, valor_a, valor_b,
          delta = cambio$delta, significativo = cambio$significativo,
          descripcion = cambio$descripcion,
          evidencia = evidencia, universo = universo
        )
      }
    }
    # Dos resumenes calculados sobre subconjuntos distintos no son comparables
    # sin decirlo. Medido: la misma columna, una vez numerica y otra como texto
    # con un valor que no convierte, producia una fila "Cambio el rango
    # observado de la columna" -[10, 100] contra [10, 90]- atribuida a los
    # datos, cuando el 100 seguia ahi y lo que cambio fue que quedo fuera del
    # resumen.
    #
    # Es el mismo mecanismo que ya declara la comparabilidad de la politica de
    # centinelas y de la de aplicabilidad, una escala mas abajo: por columna, y
    # no por corrida.
    excluidos_a <- .valor_columna_deriva(a, "n_valores_excluidos_resumen")
    excluidos_b <- .valor_columna_deriva(b, "n_valores_excluidos_resumen")
    if (isTRUE(is.finite(excluidos_a)) && isTRUE(is.finite(excluidos_b)) &&
        !identical(excluidos_a, excluidos_b)) {
      agregar(
        columna, "alcance_resumen", "modificado", "sospechoso",
        .texto_numero_deriva(excluidos_a), .texto_numero_deriva(excluidos_b),
        descripcion = paste(
          "Los dos res\u00famenes se calcularon sobre distinta cantidad de valores,",
          "as\u00ed que las diferencias de media, rango o cardinalidad pueden venir",
          "del alcance y no de los datos."
        ),
        evidencia = paste0(
          "Valores excluidos del resumen: ", .texto_numero_deriva(excluidos_a),
          " antes, ", .texto_numero_deriva(excluidos_b), " ahora."
        )
      )
    }
    if (sin_cifras_muestra && "rango" %in% campos$comparables) {
      no_comparables_tabla$rango <- c(
        no_comparables_tabla$rango, motivo_sin_cifras
      )
    } else if ("rango" %in% campos$comparables) {
      # Una columna protegida no publica su rango, y comparar un rango tapado
      # mentia de las dos maneras posibles. Protegida en los dos lados, los dos
      # rangos eran NULL y no salia nada: `telefono` pasaba de [20001066,
      # 20997537] a [90002001, 90997570] -setenta veces su ancho- y la
      # comparacion no decia ni eso ni que no lo habia mirado. Protegida en un
      # solo lado -la columna cruzo el umbral de verificacion de cedulas, con la
      # misma politica en las dos corridas-, el rango de un lado contra NULL daba
      # magnitud `Inf` y "Cambio el rango observado" con `significativo = TRUE`,
      # sobre dos entregas con los MISMOS extremos.
      #
      # Las dos respuestas ya estaban escritas en el paquete. `comparar_
      # equivalencia()` no compara un campo protegido: lo declara por columna,
      # campo y lado en `campos_protegidos`. Y un cambio de proteccion es un
      # cambio de lo que la entrega publica, no del dato, asi que lleva su propia
      # fila, como `configuracion_proteccion` una escala mas arriba.
      protegido_a <- .rango_protegido_deriva(a)
      protegido_b <- .rango_protegido_deriva(b)
      if (protegido_a || protegido_b) {
        lados <- c(if (protegido_a) "anterior", if (protegido_b) "actual")
        campos_protegidos <- rbind(campos_protegidos, data.frame(
          columna = rep(mapa_a$original[match(columna, mapa_a$clave)],
                        length(lados)),
          campo = "rango", lado = lados, stringsAsFactors = FALSE
        ))
        # La fila afirma "sin proteger" del otro lado, y eso hay que saberlo: un
        # perfil de otra version sin los campos de proteccion y con el rango en
        # NA puede haberlo tenido tapado. Ahi no se afirma nada; lo protegido
        # queda declarado igual.
        conocido <- if (protegido_a) b else a
        if (xor(protegido_a, protegido_b) && !politica_proteccion_cambiada &&
            .proteccion_conocida_deriva(conocido)) {
          agregar(
            columna, "proteccion", "modificado", "sospechoso",
            if (protegido_a) "protegido" else "sin proteger",
            if (protegido_b) "protegido" else "sin proteger",
            descripcion = paste(
              "Cambi\u00f3 la protecci\u00f3n de datos personales de la columna: un",
              "lado oculta lo que el otro publica, as\u00ed que su rango no se compara."
            ),
            evidencia = paste(
              "La pol\u00edtica de protecci\u00f3n es la misma en las dos corridas;",
              "lo que cambi\u00f3 es la clasificaci\u00f3n de la columna. El rango del",
              "lado protegido queda declarado en el atributo `campos_protegidos`."
            )
          )
        }
      } else {
        rango <- .cambio_rango_deriva(.rango_perfil(a), .rango_perfil(b), umbral_cambio)
        if (!is.null(rango)) {
          agregar(
            columna, "rango", "modificado", rango$severidad, rango$anterior,
            rango$actual, cambio_relativo = rango$magnitud,
            significativo = rango$significativo,
            descripcion = "Cambi\u00f3 el rango observado de la columna."
          )
        }
      }
      if (capa_tabla) {
        # El rango numerico de la tabla entera, de las cifras SQL. Lo que la
        # proteccion omitio se declara como el rango protegido de arriba.
        minimo_a <- .cifra_tabla_lado_deriva(lado_a, nombre_a, "minimo", a)
        maximo_a <- .cifra_tabla_lado_deriva(lado_a, nombre_a, "maximo", a)
        minimo_b <- .cifra_tabla_lado_deriva(lado_b, nombre_b, "minimo", b)
        maximo_b <- .cifra_tabla_lado_deriva(lado_b, nombre_b, "maximo", b)
        privado <- c(
          any(c(minimo_a$estado, maximo_a$estado) %in% "omitido_por_privacidad") ||
            (is.null(lado_a$resumen) && protegido_a),
          any(c(minimo_b$estado, maximo_b$estado) %in% "omitido_por_privacidad") ||
            (is.null(lado_b$resumen) && protegido_b)
        )
        familia_a <- .familia_tipo_deriva(a$tipo_declarado)
        familia_b <- .familia_tipo_deriva(b$tipo_declarado)
        # Una fecha guardada como texto tambien: el perfil la lee como fecha y
        # publica sus extremos, y el motor la cuenta como texto.
        con_fecha <- function(fila) {
          "minimo_fecha" %in% names(fila) && !is.na(fila[["minimo_fecha"]][[1L]])
        }
        fechas <- identical(familia_a, familia_b) &&
          (identical(familia_a, "fecha") || (con_fecha(a) && con_fecha(b)))
        if (fechas) {
          # Los extremos de una fecha son `minimo_fecha` y `maximo_fecha`. El
          # resumen SQL no los calcula -la columna sale `no_aplica`-, y sin esto
          # un cambio real del maximo de fecha pasaba callado: lo que no se
          # compara se declara.
          minimo_a <- .cifra_tabla_lado_deriva(lado_a, nombre_a, "minimo_fecha", a)
          maximo_a <- .cifra_tabla_lado_deriva(lado_a, nombre_a, "maximo_fecha", a)
          minimo_b <- .cifra_tabla_lado_deriva(lado_b, nombre_b, "minimo_fecha", b)
          maximo_b <- .cifra_tabla_lado_deriva(lado_b, nombre_b, "maximo_fecha", b)
        }
        motivo <- if (!identical(familia_a, familia_b)) {
          paste0("tipo_distinto:", familia_a, "_vs_", familia_b)
        } else if (fechas && (is.na(minimo_a$estado) || is.na(minimo_b$estado) ||
                              is.na(maximo_a$estado) || is.na(maximo_b$estado))) {
          "sin_cifra_sql:el_resumen_sql_no_calcula_minimo_fecha_ni_maximo_fecha"
        } else {
          motivo_minimo <- .motivo_tabla_deriva(
            .motivo_cifras_sql_no_comparables(minimo_a, minimo_b), minimo_a,
            minimo_b, if (fechas) "minimo_fecha" else c("minimo", "maximo")
          )
          if (is.na(motivo_minimo)) {
            .motivo_tabla_deriva(
              .motivo_cifras_sql_no_comparables(maximo_a, maximo_b), maximo_a,
              maximo_b, if (fechas) "maximo_fecha" else c("minimo", "maximo")
            )
          } else motivo_minimo
        }
        if (any(privado)) {
          campos_protegidos <- rbind(campos_protegidos, data.frame(
            columna = nombre_a, campo = "rango",
            lado = c("anterior", "actual")[privado], stringsAsFactors = FALSE
          ))
        } else if (!is.na(motivo)) {
          no_comparables_tabla$rango <- c(
            no_comparables_tabla$rango, paste0(nombre_a, ": ", motivo)
          )
        } else {
          rango <- .cambio_rango_deriva(
            .rango_tabla_lado_deriva(lado_a, minimo_a, maximo_a, a, fechas),
            .rango_tabla_lado_deriva(lado_b, minimo_b, maximo_b, b, fechas),
            umbral_cambio
          )
          if (!is.null(rango)) {
            agregar(
              columna, "rango", "modificado", rango$severidad, rango$anterior,
              rango$actual, cambio_relativo = rango$magnitud,
              significativo = rango$significativo,
              descripcion = "Cambi\u00f3 el rango observado de la columna.",
              universo = c("tabla_completa", "tabla_completa")
            )
          }
        }
      }
    }
  }
  list(
    campos_protegidos = campos_protegidos,
    no_comparables_tabla = no_comparables_tabla
  )
}

# Vocabulario de las columnas categoricas y una fila por cada aspecto que la
# capa SQL no puede comparar.
.comparar_vocabulario_deriva <- function(
    anterior, actual, mapa_a, mapa_b, campos, comunes, capa_tabla,
    muestra_no_comparable, umbral_cambio, umbral_error, campos_protegidos,
    no_comparables_tabla, agregar) {
  # El vocabulario de las columnas categoricas. Va despues de las columnas
  # porque su hueco en la capa SQL se declara con los de rango y cardinalidad.
  if ("vocabulario" %in% campos$comparables) {
    for (columna in comunes) {
      indice_a <- mapa_a$indice[match(columna, mapa_a$clave)]
      indice_b <- mapa_b$indice[match(columna, mapa_b$clave)]
      nombre_a <- mapa_a$original[match(columna, mapa_a$clave)]
      vocabulario_a <- .vocabulario_lado_deriva(anterior, indice_a)
      vocabulario_b <- .vocabulario_lado_deriva(actual, indice_b)
      estados <- c(vocabulario_a$estado, vocabulario_b$estado)
      # Una columna que no es texto en algun lado ya tiene su fila de tipo; un
      # identificador no tiene vocabulario, y su cambio lo dice la
      # cardinalidad; una de dominio abierto en los dos, tampoco.
      if (any(estados %in% c("no_aplica", "identificador", "texto_largo")) ||
          all(estados == "abierto")) next
      # Un BLOB y una columna que no lo es tampoco: no comparten ningun valor
      # -su fila de tipo dice el cambio-, y comparar sus vocabularios igualaba
      # el BLOB `01` con un texto que se escribe como su clave.
      if (.columna_perfil_blob(anterior$columnas, indice_a) !=
          .columna_perfil_blob(actual$columnas, indice_b)) next
      if ("protegido" %in% estados) {
        campos_protegidos <- rbind(campos_protegidos, data.frame(
          columna = nombre_a, campo = "vocabulario",
          lado = c("anterior", "actual")[estados == "protegido"],
          stringsAsFactors = FALSE
        ))
        next
      }
      # Un lado de muestra no describe el vocabulario de la tabla. Con la capa
      # SQL se declara, porque el resumen del motor no guarda valores; sin ella
      # lo declara la fila `muestra`.
      if (muestra_no_comparable) {
        if (capa_tabla) {
          no_comparables_tabla$vocabulario <- c(
            no_comparables_tabla$vocabulario,
            paste0(nombre_a, ": sin_cifra_sql:el_resumen_sql_no_guarda_valores")
          )
        }
        next
      }
      if (!all(estados == "comparable")) {
        agregar(
          columna, "vocabulario", "no_comparable", "ok", NA_character_,
          NA_character_, significativo = FALSE,
          descripcion = paste(
            "El vocabulario de la columna no se compara: en un lado tiene m\u00e1s",
            "de", .MAX_VALORES_VOCABULARIO, "valores distintos y el perfil no",
            "guarda sus valores."
          ),
          evidencia = paste0(
            "Valores distintos: ", .texto_numero_deriva(vocabulario_a$distintos),
            " -> ", .texto_numero_deriva(vocabulario_b$distintos), "."
          )
        )
        next
      }
      cambio <- .cambio_vocabulario_deriva(
        vocabulario_a$tabla, vocabulario_b$tabla,
        .valor_columna_deriva(anterior$columnas[indice_a, , drop = FALSE], "n"),
        .valor_columna_deriva(actual$columnas[indice_b, , drop = FALSE], "n"),
        umbral_cambio, umbral_error
      )
      if (is.null(cambio)) next
      agregar(
        columna, "vocabulario", "modificado", cambio$severidad,
        cambio$anterior, cambio$actual, delta = cambio$masa,
        significativo = cambio$significativo,
        descripcion = paste(
          "Cambi\u00f3 el vocabulario de la columna: aparecieron valores que la",
          "entrega anterior no ten\u00eda o desaparecieron valores que ten\u00eda."
        ),
        evidencia = cambio$evidencia
      )
    }
  }
  # Lo que el resumen SQL no permite comparar se declara, una fila por aspecto:
  # sin ella, una cifra `no_disponible` en un lado se leia como "no cambio".
  for (aspecto in names(no_comparables_tabla)) {
    if (!length(no_comparables_tabla[[aspecto]])) next
    agregar(
      NA_character_, aspecto, "no_comparable", "sospechoso", NA_character_,
      NA_character_, significativo = FALSE,
      descripcion = paste0(
        "En estas columnas la cifra de tabla entera no se puede comparar entre ",
        "los dos lados; esa parte no se compara. La evidencia dice por qu\u00e9."
      ),
      evidencia = paste(no_comparables_tabla[[aspecto]], collapse = "; "),
      universo = c(NA_character_, NA_character_)
    )
  }
  list(
    campos_protegidos = campos_protegidos,
    no_comparables_tabla = no_comparables_tabla
  )
}

# Configuracion de los patrones de formato, y patrones que aparecen,
# desaparecen o cambian de proporcion.
.comparar_patrones_deriva <- function(
    anterior, actual, lado_a, lado_b, mapa_a, mapa_b, comunes, umbral_cambio,
    umbral_error, agregar) {
  config_a <- .configuracion_patrones_perfil(anterior)
  config_b <- .configuracion_patrones_perfil(actual)
  # La `muestra` declarada no es lo que se midio: con 400 filas, `1e5` -la de
  # `perfilar()`- e `Inf` -la que `perfilar_dbi()` le pasa- buscan los patrones
  # en las mismas 400, y la fila declaraba las corridas no comparables, con
  # severidad `error`, sobre los mismos datos. Si las dos muestras cubren la
  # tabla, la cobertura es la misma. La fila publica lo declarado. Lo mismo con
  # los topes: en una tabla leida entera no recortaron nada.
  # Y cuando lo declarado difiere, lo que importa es que decidio cuantas filas
  # entraron de cada lado: la tabla entera, un tope de filas -el menor entre
  # `muestra` y lo que permite `max_celdas_muestra` con esas columnas- o el tope
  # de bytes, que recorta antes. Lo que no decidio no cambio las filas: subir
  # `max_celdas_muestra` de 1e6 a 2e6 donde manda `muestra`, un tope de celdas
  # distinto donde ya recortaban los bytes, dos topes de celdas que dejan las
  # mismas filas, o `muestra = 1e5` contra `Inf` con un tope de celdas que deja
  # 100.000, publicaban la fila y se perdia un patron que la 0.1.2 informaba.
  # Solo se mira cuando lo declarado difiere: con lo mismo declarado, un tope
  # que recorta en una entrega y no en otra es un cambio de los datos.
  efectiva <- function(config, lado, perfil) {
    limites <- c("muestra", "max_celdas_muestra", "max_bytes_muestra")
    opciones <- config[setdiff(names(config), limites)]
    if (isTRUE(lado$patrones_cubren)) {
      return(c(opciones, list(decide = "tabla_entera", valor = Inf)))
    }
    numero <- function(x) {
      if (is.null(x) || length(x) != 1L) return(NA_real_)
      suppressWarnings(as.numeric(x))
    }
    filas <- numero(perfil$meta$muestra_efectiva)
    total <- numero(perfil$meta$filas_totales)
    muestra <- numero(config$muestra)
    pedidas <- min(muestra, total)
    solicitadas <- numero(perfil$meta$celdas_solicitadas)
    celdas <- numero(config$max_celdas_muestra)
    if (!all(is.finite(c(filas, total, pedidas, solicitadas))) ||
        pedidas <= 0 || is.na(muestra) || is.na(celdas)) {
      return(config)
    }
    por_celdas <- if (is.finite(celdas)) {
      floor(celdas / (solicitadas / pedidas))
    } else {
      Inf
    }
    tope_filas <- min(muestra, por_celdas)
    if (filas < min(tope_filas, total)) {
      return(c(opciones, list(
        decide = "max_bytes_muestra", valor = numero(config$max_bytes_muestra)
      )))
    }
    c(opciones, list(decide = "filas", valor = tope_filas))
  }
  # Si los dos lados muestrean, importa ademas con que regla se eligieron las
  # filas: la 0.1.2 por posicion y esta version por la huella de las columnas
  # que entraron (todas, o las de `clave`). Con otra regla las dos muestras son
  # casi otras filas, y la deriva publicaba como patrones aparecidos y
  # desaparecidos lo que era otro sorteo: un perfil guardado por la 0.1.2 contra
  # uno nuevo de la misma tabla, una columna agregada, otra `clave`. Si un lado
  # leyo la tabla entera, la regla no cuenta, como no contaba `muestra`.
  seleccion <- function(perfil, lado) {
    if (isTRUE(lado$patrones_cubren)) return(NULL)
    huella <- perfil$meta$muestra_huella
    if (is.null(huella)) return("por posici\u00f3n")
    paste0(
      huella$metodo, " sobre ",
      paste(.sort_por_bytes(as.character(huella$columnas)), collapse = ", ")
    )
  }
  seleccion_a <- seleccion(anterior, lado_a)
  seleccion_b <- seleccion(actual, lado_b)
  seleccion_distinta <- !is.null(seleccion_a) && !is.null(seleccion_b) &&
    !identical(seleccion_a, seleccion_b)
  patrones_comparables <- !is.null(config_a) && !is.null(config_b) &&
    !seleccion_distinta &&
    (isTRUE(all.equal(config_a, config_b, check.attributes = FALSE)) ||
       isTRUE(all.equal(efectiva(config_a, lado_a, anterior),
                        efectiva(config_b, lado_b, actual),
                        check.attributes = FALSE)))
  if (!patrones_comparables && seleccion_distinta) {
    agregar(
      NA_character_, "configuracion_patrones", "no_comparable", "error",
      paste(unlist(config_a), collapse = "; "),
      paste(unlist(config_b), collapse = "; "),
      descripcion = paste0(
        "Las dos muestras eligieron sus filas con otra regla; ",
        "sus patrones no se comparan."
      ),
      evidencia = paste0(
        "Muestra del perfil anterior: ", seleccion_a, "; del actual: ",
        seleccion_b, "."
      )
    )
  } else if (!patrones_comparables) {
    agregar(
      NA_character_, "configuracion_patrones", "no_comparable", "error",
      paste(unlist(config_a), collapse = "; "),
      paste(unlist(config_b), collapse = "; "),
      descripcion = paste0(
        "Las corridas no declaran la misma configuraci\u00f3n de patrones; ",
        "sus patrones no se comparan."
      )
    )
  } else {
    for (columna in comunes) {
      indice_a <- mapa_a$indice[match(columna, mapa_a$clave)]
      indice_b <- mapa_b$indice[match(columna, mapa_b$clave)]
      pa <- .patrones_perfil(anterior, indice_a)
      pb <- .patrones_perfil(actual, indice_b)
      claves_a <- .clave_patron(pa$patron)
      claves_b <- .clave_patron(pb$patron)
      # Un patron que falta en un resumen LLENO no falta en los datos: pudo
      # quedar por debajo del corte. Con 22 formas y `max_patrones = 20`, mover
      # UN valor entre dos formas raras publicaba "Aparecio un patron de formato
      # nuevo" y "Desaparecio un patron de formato anterior", los dos
      # `sospechoso`, sobre patrones que seguian en las dos entregas. El techo
      # es la mayor proporcion que pudo tener alli; NA si el resumen esta
      # completo y la ausencia es cierta.
      techo_a <- .techo_fuera_del_resumen(anterior, indice_a, pa)
      techo_b <- .techo_fuera_del_resumen(actual, indice_b, pb)
      # La severidad de un patron que cambia se gradua igual que la de uno que
      # aparece o desaparece: desde `umbral_error`, `error`.
      grado <- function(cambio) {
        if (.alcanza_umbral_deriva(cambio, umbral_error)) "error" else "sospechoso"
      }
      fmt <- function(x) .formatear_decimal_publicado(x, 4L)
      # La clave APAREA; lo que se publica es el patron tal como lo publica el
      # perfil. Publicando la clave, la fila de deriva sacaba el patron con la
      # barra invertida duplicada -el escape que hace inyectiva a la clave- y
      # no coincidia con el mismo patron en `perfil$patrones`. Contar y mostrar
      # son dos preguntas distintas, tambien aca.
      publicable <- function(clave, claves, tabla) {
        posicion <- match(clave, claves)
        if (is.na(posicion)) return(clave)
        as.character(tabla$patron[[posicion]])
      }
      for (patron in setdiff(claves_b, claves_a)) {
        proporcion <- pb$proporcion[match(patron, claves_b)]
        patron <- publicable(patron, claves_b, pb)
        if (is.na(techo_a)) {
          agregar(
            columna, "patron", "aparecido",
            if (.alcanza_umbral_deriva(proporcion, umbral_error)) {
              "error"
            } else {
              "sospechoso"
            },
            NA_character_, patron, delta = proporcion, significativo = TRUE,
            descripcion = "Apareci\u00f3 un patr\u00f3n de formato nuevo.",
            evidencia = paste0(
              "Proporci\u00f3n actual: ",
              .formatear_decimal_publicado(proporcion, 4L)
            )
          )
          next
        }
        evidencia <- paste0(
          "Proporci\u00f3n actual: ", fmt(proporcion), "; en el perfil anterior, ",
          "cuyo resumen estaba lleno, a lo sumo ", fmt(techo_a), "."
        )
        cota <- proporcion - techo_a
        if (cota > 0 && .alcanza_umbral_deriva(cota, umbral_cambio)) {
          agregar(
            columna, "patron", "modificado", grado(cota), NA_character_, patron,
            delta = cota, significativo = TRUE,
            descripcion = paste(
              "Aument\u00f3 la proporci\u00f3n de un patr\u00f3n de formato, por lo menos",
              "en lo que dice `delta`: en el perfil anterior estaba por debajo del",
              "corte del resumen acotado."
            ),
            evidencia = evidencia
          )
        } else {
          agregar(
            columna, "patron", "no_comparable", "ok", NA_character_, patron,
            significativo = FALSE,
            descripcion = paste(
              "Un patr\u00f3n de formato entr\u00f3 al resumen acotado, pero no se sabe",
              "si es nuevo: el resumen anterior estaba lleno y pudo estar por",
              "debajo del corte."
            ),
            evidencia = evidencia
          )
        }
      }
      for (patron in setdiff(claves_a, claves_b)) {
        proporcion <- pa$proporcion[match(patron, claves_a)]
        patron <- publicable(patron, claves_a, pa)
        if (is.na(techo_b)) {
          agregar(
            columna, "patron", "desaparecido",
            if (.alcanza_umbral_deriva(proporcion, umbral_error)) {
              "error"
            } else {
              "sospechoso"
            },
            patron, NA_character_, delta = -proporcion, significativo = TRUE,
            descripcion = "Desapareci\u00f3 un patr\u00f3n de formato anterior.",
            evidencia = paste0(
              "Proporci\u00f3n anterior: ",
              .formatear_decimal_publicado(proporcion, 4L)
            )
          )
          next
        }
        evidencia <- paste0(
          "Proporci\u00f3n anterior: ", fmt(proporcion), "; en el perfil actual, ",
          "cuyo resumen estaba lleno, a lo sumo ", fmt(techo_b), "."
        )
        cota <- proporcion - techo_b
        if (cota > 0 && .alcanza_umbral_deriva(cota, umbral_cambio)) {
          agregar(
            columna, "patron", "modificado", grado(cota), patron, NA_character_,
            delta = -cota, significativo = TRUE,
            descripcion = paste(
              "Baj\u00f3 la proporci\u00f3n de un patr\u00f3n de formato, por lo menos en",
              "lo que dice `delta`: en el perfil actual qued\u00f3 por debajo del corte",
              "del resumen acotado."
            ),
            evidencia = evidencia
          )
        } else {
          agregar(
            columna, "patron", "no_comparable", "ok", patron, NA_character_,
            significativo = FALSE,
            descripcion = paste(
              "Un patr\u00f3n de formato sali\u00f3 del resumen acotado, pero no se sabe",
              "si desapareci\u00f3: el resumen actual estaba lleno y puede seguir por",
              "debajo del corte."
            ),
            evidencia = evidencia
          )
        }
      }
      # Un patron que sigue en los dos resumenes tiene su proporcion medida en
      # los dos, y no se miraba: `Montevideo` x95 y `MVD-01` x5 contra la
      # inversa -el formato dominante paso del nombre al codigo- daba cero filas.
      # Se informa cuando el cambio alcanza `umbral_cambio`; los menores no dan
      # fila, a diferencia de los faltantes, porque serian una fila por patron
      # en cada entrega. Es una decision, y esta escrita en la ayuda.
      for (patron in intersect(claves_a, claves_b)) {
        proporcion_a <- pa$proporcion[match(patron, claves_a)]
        proporcion_b <- pb$proporcion[match(patron, claves_b)]
        delta <- proporcion_b - proporcion_a
        if (!.alcanza_umbral_deriva(delta, umbral_cambio)) next
        patron <- publicable(patron, claves_b, pb)
        agregar(
          columna, "patron", "modificado", grado(delta), patron, patron,
          delta = delta, significativo = TRUE,
          descripcion = paste(
            "Cambi\u00f3 la proporci\u00f3n de un patr\u00f3n de formato que sigue",
            "presente."
          ),
          evidencia = paste0(
            "Proporci\u00f3n: ", fmt(proporcion_a), " -> ", fmt(proporcion_b), "."
          )
        )
      }
    }
  }
  invisible(NULL)
}

# La fila de una politica que uno de los dos perfiles no registra -un perfil
# de una version que no guardaba `meta$<campo>`-. No se sabe si cambio, y lo
# que no se sabe no se afirma: la fila lo declara `no_comparable`, y lo que la
# politica decide tampoco se afirma (`.politicas_que_condicionan_deriva()`).
# Antes la fila salia solo si los dos lo registraban, y sin ella un perfil sin
# `meta$sentinelas_numericos` contra uno con `-9` declarado publicaba
# `faltantes_disfrazados resuelto, ok` sobre los mismos datos. Es la regla que
# ya tenian los dominios.
.agregar_politica_no_registrada_deriva <- function(agregar, aspecto, campo,
                                                   valor_anterior,
                                                   valor_actual) {
  agregar(
    NA_character_, aspecto, "no_comparable", "sospechoso",
    valor_anterior, valor_actual,
    descripcion = paste0(
      "Uno de los perfiles no registra `meta$", campo, "`: no se sabe si la ",
      "pol\u00edtica cambi\u00f3, y lo que decide no se afirma."
    ),
    evidencia = paste0(
      "Para comparar la pol\u00edtica, generar los dos perfiles con una ",
      "versi\u00f3n que registre `meta$", campo, "`."
    )
  )
}

# Politicas de ausencia: centinelas numericos y cadenas de ausencia, de la
# corrida y por columna.
.comparar_ausencias_deriva <- function(anterior, actual, agregar) {
  sentinelas_a <- .configuracion_sentinelas_perfil(anterior)
  sentinelas_b <- .configuracion_sentinelas_perfil(actual)
  # Una lista enteramente ausente no es una politica distinta: es una politica
  # OCULTA. La proteccion de datos personales reemplaza `meta$sentinelas_
  # numericos` por NA cuando no puede decidir que centinela pertenece a que
  # columna, y comparar un perfil protegido contra uno sin proteger daba
  # "Cambio la politica de centinelas numericos" con severidad `error` sobre
  # dos corridas que usaban exactamente la misma politica por omision.
  # Basta UN centinela enmascarado: la proteccion tapa solo los que coinciden con
  # un valor protegido, y una politica tapada en parte se comparaba como
  # "modificada" con severidad `error`. Es la regla de las cadenas de ausencia.
  oculta <- function(x) !is.null(x) && length(x) && anyNA(x)
  sentinelas_comparables <- !is.null(sentinelas_a) &&
    !is.null(sentinelas_b) &&
    isTRUE(all.equal(sentinelas_a, sentinelas_b, check.attributes = FALSE))
  sentinelas_registrados <- !is.null(sentinelas_a) &&
    !is.null(sentinelas_b)
  # Dos listas enmascaradas del mismo modo comparan iguales y no hay nada que
  # declarar: la guarda es para cuando DIFIEREN y esa diferencia se explica por
  # el enmascarado, no por la politica.
  sentinelas_ocultos <- !sentinelas_comparables &&
    (oculta(sentinelas_a) || oculta(sentinelas_b))
  texto_configuracion <- function(x) {
    if (is.null(x)) return(NA_character_)
    if (oculta(x)) return("[pol\u00edtica protegida]")
    .texto_lista_configuracion_deriva(x)
  }
  if (sentinelas_ocultos) {
    agregar(
      NA_character_, "configuracion_sentinelas_numericos", "no_comparable",
      "sospechoso", texto_configuracion(sentinelas_a),
      texto_configuracion(sentinelas_b),
      descripcion = paste(
        "Una de las dos corridas public\u00f3 su pol\u00edtica de centinelas",
        "enmascarada por la protecci\u00f3n de datos personales: no se puede",
        "saber si la pol\u00edtica cambi\u00f3."
      ),
      evidencia = paste(
        "No se afirma que haya cambiado. Para comparar la pol\u00edtica,",
        "correr las dos con la misma configuraci\u00f3n de protecci\u00f3n."
      )
    )
  } else if (xor("sentinelas_numericos" %in% names(anterior$meta),
                 "sentinelas_numericos" %in% names(actual$meta))) {
    .agregar_politica_no_registrada_deriva(
      agregar, "configuracion_sentinelas_numericos", "sentinelas_numericos",
      if (is.null(sentinelas_a)) "no_registrado" else {
        texto_configuracion(sentinelas_a)
      },
      if (is.null(sentinelas_b)) "no_registrado" else {
        texto_configuracion(sentinelas_b)
      }
    )
  } else if (sentinelas_registrados && !sentinelas_comparables) {
    agregar(
      NA_character_, "configuracion_sentinelas_numericos", "modificado",
      "error", texto_configuracion(sentinelas_a),
      texto_configuracion(sentinelas_b),
      descripcion = paste(
        "Cambi\u00f3 la pol\u00edtica de centinelas num\u00e9ricos; se mantienen las",
        "comparaciones para que las corridas siguientes sigan detectando",
        "deriva con la pol\u00edtica vigente."
      ),
      evidencia = paste(
        "Las diferencias de m\u00e9tricas o hallazgos pueden atribuirse a esta",
        "pol\u00edtica en la transici\u00f3n; revisar la configuraci\u00f3n publicada."
      )
    )
  }

  # `cadenas_ausencia` es la gemela textual de los centinelas numericos: las dos
  # redefinen que cuenta como ausente. No se comparaba, y con los MISMOS datos y
  # la lista declarada en una sola corrida la deriva publicaba los faltantes
  # bajando de 0,305 a 0 y el hallazgo "resuelto" con severidad `ok` -una mejora
  # que no ocurrio-, o en la otra direccion un deterioro con severidad `error`.
  # Se declara con su propia fila, igual que la politica gemela.
  cadenas <- function(x) .lista_declarada_deriva(x$meta$cadenas_ausencia)
  cadenas_a <- cadenas(anterior)
  cadenas_b <- cadenas(actual)
  if (xor("cadenas_ausencia" %in% names(anterior$meta),
          "cadenas_ausencia" %in% names(actual$meta))) {
    .agregar_politica_no_registrada_deriva(
      agregar, "configuracion_cadenas_ausencia", "cadenas_ausencia",
      if ("cadenas_ausencia" %in% names(anterior$meta)) {
        .texto_lista_configuracion_deriva(cadenas_a)
      } else "no_registrado",
      if ("cadenas_ausencia" %in% names(actual$meta)) {
        .texto_lista_configuracion_deriva(cadenas_b)
      } else "no_registrado"
    )
  } else if (!identical(cadenas_a, cadenas_b)) {
    ocultas <- anyNA(cadenas_a) || anyNA(cadenas_b)
    agregar(
      NA_character_, "configuracion_cadenas_ausencia",
      if (ocultas) "no_comparable" else "modificado",
      if (ocultas) "sospechoso" else "error",
      .texto_lista_configuracion_deriva(cadenas_a),
      .texto_lista_configuracion_deriva(cadenas_b),
      descripcion = paste(
        "Cambi\u00f3 la lista de cadenas que se declaran como ausencia; se",
        "mantienen las comparaciones, pero las diferencias de faltantes y de",
        "hallazgos de ausencia pueden venir de esta pol\u00edtica y no de los datos."
      ),
      evidencia = paste(
        "Para comparar los datos, correr las dos con la misma",
        "`cadenas_ausencia`."
      )
    )
  }

  # La declaracion por columna se compara columna por columna: dos corridas con
  # la misma politica global y un `99` declarado solo en una columna de una de
  # ellas no tienen la misma vara en esa columna. Solo cuando alguna de las dos
  # declaro por columna: con vectores la salida es la de siempre.
  if (is.list(anterior$meta[["ausencias_por_columna"]]) ||
      is.list(actual$meta[["ausencias_por_columna"]])) {
    conjunto <- function(x) {
      if (is.null(x) || !length(x)) return(x)
      .sort_por_bytes(unique(x), na.last = TRUE)
    }
    comunes <- intersect(
      as.character(anterior$columnas$columna),
      as.character(actual$columnas$columna)
    )
    for (col in comunes) {
      pa <- .ausencias_de_columna(anterior$meta, col)
      pb <- .ausencias_de_columna(actual$meta, col)
      if (pa$propia_sentinelas || pb$propia_sentinelas) {
        sa <- conjunto(pa$sentinelas)
        sb <- conjunto(pb$sentinelas)
        if (!is.null(sa) && !is.null(sb) &&
            !isTRUE(all.equal(sa, sb, check.attributes = FALSE))) {
          ocultos <- oculta(sa) || oculta(sb)
          agregar(
            col, "configuracion_sentinelas_numericos",
            if (ocultos) "no_comparable" else "modificado",
            if (ocultos) "sospechoso" else "error",
            texto_configuracion(sa), texto_configuracion(sb),
            descripcion = paste(
              "Cambi\u00f3 la pol\u00edtica de centinelas num\u00e9ricos de esta",
              "columna; las diferencias de faltantes pueden venir de la",
              "declaraci\u00f3n y no de los datos."
            ),
            evidencia = paste(
              "Para comparar los datos, correr las dos con la misma",
              "declaraci\u00f3n de `sentinelas_numericos` para esta columna."
            )
          )
        }
      }
      if (pa$propia_cadenas || pb$propia_cadenas) {
        ca <- if (length(pa$cadenas)) .sort_por_bytes(unique(as.character(pa$cadenas))) else character()
        cb <- if (length(pb$cadenas)) .sort_por_bytes(unique(as.character(pb$cadenas))) else character()
        if (!identical(ca, cb)) {
          ocultas <- anyNA(ca) || anyNA(cb)
          agregar(
            col, "configuracion_cadenas_ausencia",
            if (ocultas) "no_comparable" else "modificado",
            if (ocultas) "sospechoso" else "error",
            .texto_lista_configuracion_deriva(ca),
            .texto_lista_configuracion_deriva(cb),
            descripcion = paste(
              "Cambi\u00f3 la lista de cadenas declaradas como ausencia en esta",
              "columna; las diferencias de faltantes pueden venir de la",
              "declaraci\u00f3n y no de los datos."
            ),
            evidencia = paste(
              "Para comparar los datos, correr las dos con la misma",
              "declaraci\u00f3n de `cadenas_ausencia` para esta columna."
            )
          )
        }
      }
    }
  }
  list(
    sentinelas_a = sentinelas_a,
    sentinelas_b = sentinelas_b,
    sentinelas_comparables = sentinelas_comparables
  )
}

# Centinelas de fecha, filas de la fuente, politica de proteccion y
# configuracion de duplicados aproximados.
.comparar_filas_proteccion_duplicados_deriva <- function(
    anterior, actual, lado_a, lado_b, muestra_a, muestra_b, proteccion_a,
    proteccion_b, politica_proteccion_cambiada, agregar) {
  # `centinelas_fecha` es la gemela de fechas: lo declarado se acusa como
  # `error` desde una aparicion. Con los mismos datos y la lista en una sola
  # corrida, los hallazgos `fecha_centinela` aparecerian o se resolverian sin
  # que cambie nada en la tabla; se declara con su propia fila.
  fechas_centinela <- function(x) .lista_declarada_deriva(x$meta$centinelas_fecha)
  fechas_a <- fechas_centinela(anterior)
  fechas_b <- fechas_centinela(actual)
  if (!identical(.clave_centinelas_fecha_deriva(fechas_a),
                 .clave_centinelas_fecha_deriva(fechas_b))) {
    agregar(
      NA_character_, "configuracion_centinelas_fecha", "modificado", "error",
      .texto_lista_configuracion_deriva(fechas_a),
      .texto_lista_configuracion_deriva(fechas_b),
      descripcion = paste(
        "Cambi\u00f3 la lista de fechas que se declaran como centinela; se",
        "mantienen las comparaciones, pero las diferencias de hallazgos de fechas",
        "centinela pueden venir de esta pol\u00edtica y no de los datos."
      ),
      evidencia = paste(
        "Para comparar los datos, correr las dos con la misma",
        "`centinelas_fecha`."
      )
    )
  }

  # Y el tamano de la tabla. La cardinalidad se compara por TASA, asi que una
  # tabla que duplica sus filas con valores nuevos deja la tasa igual y la deriva
  # no publicaba nada del crecimiento, aunque el perfil lo trae y la propia
  # evidencia de otras filas lo imprimia. Perder filas es sospechoso; ganarlas se
  # declara sin alarma.
  #
  # Sin el total de la fuente, las filas de un perfil de muestra son las de la
  # muestra, no las de la tabla: medido, con `max_consultas = 12` -alcanza para
  # la muestra y no para el `COUNT(*)`- se publicaba `filas 2000 -> 100 /
  # sospechoso` rotulado `tabla_completa`, y el 100 era el tamano de la muestra.
  filas_a <- if (is.finite(muestra_a$filas_totales_fuente)) {
    muestra_a$filas_totales_fuente
  } else if (isTRUE(lado_a$cubre)) anterior$meta$filas_totales else NA_real_
  filas_b <- if (is.finite(muestra_b$filas_totales_fuente)) {
    muestra_b$filas_totales_fuente
  } else if (isTRUE(lado_b$cubre)) actual$meta$filas_totales else NA_real_
  sin_total <- c(
    !isTRUE(lado_a$cubre) && !is.finite(muestra_a$filas_totales_fuente),
    !isTRUE(lado_b$cubre) && !is.finite(muestra_b$filas_totales_fuente)
  )
  if (any(sin_total)) {
    agregar(
      NA_character_, "filas", "no_comparable", "sospechoso",
      filas_a, filas_b, significativo = FALSE,
      universo = c(NA_character_, NA_character_),
      descripcion = paste(
        "El total de filas de la fuente no se midi\u00f3 en un lado: su perfil solo",
        "conoce las filas de su muestra, y no se comparan como filas de la tabla."
      ),
      evidencia = paste0(
        "Sin `COUNT(*)` de la fuente en el lado ",
        paste(c("anterior", "actual")[sin_total], collapse = " y el "),
        "; filas de su muestra: ",
        paste(c(
          if (sin_total[[1L]]) .texto_numero_deriva(muestra_a$filas_observadas),
          if (sin_total[[2L]]) .texto_numero_deriva(muestra_b$filas_observadas)
        ), collapse = " y "), "."
      )
    )
  } else if (is.numeric(filas_a) && is.numeric(filas_b) && length(filas_a) == 1L &&
      length(filas_b) == 1L && !is.na(filas_a) && !is.na(filas_b) &&
      filas_a != filas_b) {
    agregar(
      NA_character_, "filas", "modificado",
      if (filas_b < filas_a) "sospechoso" else "ok",
      filas_a, filas_b, delta = filas_b - filas_a,
      cambio_relativo = if (filas_a > 0) (filas_b - filas_a) / filas_a else NA_real_,
      significativo = TRUE,
      descripcion = if (filas_b < filas_a) {
        "La tabla tiene menos filas que en la corrida anterior."
      } else {
        "La tabla tiene m\u00e1s filas que en la corrida anterior."
      },
      evidencia = paste0("Filas: ", filas_a, " -> ", filas_b, ".")
    )
  }

  # Comparar un perfil protegido contra uno sin proteger publicaba los valores
  # que el lado protegido oculta, y la diferencia se leia como deriva del dato
  # cuando lo que cambio es la politica. No es una fuga -quien corre esa
  # comparacion ya tiene el perfil sin proteger- pero es la misma forma que ya
  # tienen `configuracion_umbrales` y `configuracion_normalizacion`: un cambio de
  # politica se declara con su propia fila en vez de disfrazarse de deriva.
  if (politica_proteccion_cambiada) {
    agregar(
      NA_character_, "configuracion_proteccion", "modificado", "error",
      if (proteccion_a) "protegido" else "sin proteger",
      if (proteccion_b) "protegido" else "sin proteger",
      descripcion = paste(
        "Un lado oculta los valores de las columnas personales y el otro no."
      ),
      evidencia = paste(
        "Los valores que aparecen de un solo lado pueden venir de esta",
        "diferencia de pol\u00edtica y no de los datos."
      )
    )
  }

  # `duplicados_aproximados` corrio en las dos corridas con otra configuracion:
  # sus pares no se comparan sobre lo mismo. Si corrio en una sola, sus
  # hallazgos lo dicen uno por uno (`no_evaluado`, o `aparecido` con la causa).
  duplicados_a <- .duplicados_evaluados_perfil(anterior)
  duplicados_b <- .duplicados_evaluados_perfil(actual)
  if (!is.null(duplicados_a) && !is.null(duplicados_b)) {
    configuracion_a <- c(columnas = duplicados_a$texto_columnas, duplicados_a$parametros)
    configuracion_b <- c(columnas = duplicados_b$texto_columnas, duplicados_b$parametros)
    parametros <- names(duplicados_a$parametros)
    difieren <- c(
      if (!identical(duplicados_a$columnas, duplicados_b$columnas)) "columnas",
      parametros[duplicados_a$parametros[parametros] !=
                   duplicados_b$parametros[parametros]]
    )
    if (length(difieren)) {
      texto_duplicados <- function(x) {
        paste(paste0(difieren, "=", x[difieren]), collapse = "; ")
      }
      agregar(
        NA_character_, "configuracion_duplicados_aproximados", "modificado",
        "error", texto_duplicados(configuracion_a),
        texto_duplicados(configuracion_b),
        descripcion = paste(
          "Cambi\u00f3 la configuraci\u00f3n de `duplicados_aproximados`: las",
          "columnas que compara o sus par\u00e1metros."
        ),
        evidencia = paste(
          "Un par de filas que aparece o desaparece entre las dos corridas",
          "puede venir de esta configuraci\u00f3n y no de los datos."
        )
      )
    }
  }
  invisible(NULL)
}

# Umbrales, normalizacion, dominios, aplicabilidad y columnas opcionales.
.comparar_configuraciones_deriva <- function(anterior, actual, agregar) {
  umbrales_a <- .configuracion_umbrales_perfil(anterior)
  umbrales_b <- .configuracion_umbrales_perfil(actual)
  # Solo las varas que los dos perfiles registran: un perfil de otra version
  # que no registraba una no la declaraba, y ahi no se sabe -como con
  # `aplicabilidad`-. Compararla contra su ausencia publicaba un cambio de vara
  # que no hubo.
  if (!is.null(umbrales_a) && !is.null(umbrales_b)) {
    comunes <- intersect(names(umbrales_a), names(umbrales_b))
    umbrales_a <- umbrales_a[comunes]
    umbrales_b <- umbrales_b[comunes]
  }
  if (!is.null(umbrales_a) && !is.null(umbrales_b) &&
      !identical(umbrales_a, umbrales_b)) {
    difieren <- names(umbrales_a)[
      !names(umbrales_a) %in% names(umbrales_b) |
        umbrales_a[names(umbrales_a)] !=
          umbrales_b[match(names(umbrales_a), names(umbrales_b))]
    ]
    difieren <- difieren[!is.na(difieren)]
    texto_umbral <- function(x, cuales) {
      paste(paste0(cuales, "=", x[cuales]), collapse = "; ")
    }
    agregar(
      NA_character_, "configuracion_umbrales", "modificado", "error",
      texto_umbral(umbrales_a, difieren), texto_umbral(umbrales_b, difieren),
      descripcion = paste(
        "Cambiaron los umbrales que deciden si un hallazgo se emite y con",
        "qu\u00e9 severidad."
      ),
      evidencia = paste(
        "Un hallazgo que aparece, desaparece o cambia de severidad entre las",
        "dos corridas puede venir de esta configuraci\u00f3n y no de los datos."
      )
    )
  }

  normalizacion_a <- .configuracion_normalizacion_perfil(anterior)
  normalizacion_b <- .configuracion_normalizacion_perfil(actual)
  activos_normalizacion <- function(x) {
    activos <- names(x)[vapply(x, function(z) isTRUE(z[[1L]]), logical(1))]
    if (!length(activos)) "ninguno" else paste(activos, collapse = "; ")
  }
  texto_normalizacion <- function(x) {
    if (is.null(x)) return("no_registrado")
    texto <- activos_normalizacion(x$general)
    if (length(x$por_columna)) {
      texto <- paste0(texto, "; por columna: ", paste0(
        names(x$por_columna), " = ",
        vapply(x$por_columna, activos_normalizacion, character(1L)),
        collapse = ", "
      ))
    }
    texto
  }
  if (xor(is.null(normalizacion_a), is.null(normalizacion_b))) {
    .agregar_politica_no_registrada_deriva(
      agregar, "configuracion_normalizacion", "normalizacion",
      texto_normalizacion(normalizacion_a), texto_normalizacion(normalizacion_b)
    )
  } else if (!is.null(normalizacion_a) && !is.null(normalizacion_b) &&
      !.misma_politica_deriva(normalizacion_a, normalizacion_b)) {
    agregar(
      NA_character_, "configuracion_normalizacion", "modificado", "error",
      texto_normalizacion(normalizacion_a),
      texto_normalizacion(normalizacion_b),
      descripcion = paste(
        "Cambi\u00f3 la normalizaci\u00f3n del texto, que decide qu\u00e9 valores se",
        "consideran el mismo."
      ),
      evidencia = paste(
        "Las diferencias de cardinalidad, variantes y duplicados pueden venir",
        "de esta pol\u00edtica y no de los datos; un hallazgo que desaparece al",
        "apagarla no es una mejora de la entrega."
      )
    )
  }

  dominios_a <- .configuracion_dominios_perfil(anterior)
  dominios_b <- .configuracion_dominios_perfil(actual)
  if (xor(is.null(dominios_a), is.null(dominios_b))) {
    agregar(
      NA_character_, "configuracion_dominios", "no_comparable", "sospechoso",
      .texto_dominios_deriva(dominios_a), .texto_dominios_deriva(dominios_b),
      descripcion = paste(
        "Uno de los perfiles no registra `meta$dominios`; no se puede",
        "atribuir la diferencia de hallazgos a los valores o a la politica."
      ),
      evidencia = paste(
        "Para comparar los dominios, generar ambos perfiles con la politica",
        "registrada en `meta$dominios`."
      )
    )
  } else if (!is.null(dominios_a) && !is.null(dominios_b) &&
      !.misma_politica_deriva(dominios_a, dominios_b)) {
    agregar(
      NA_character_, "configuracion_dominios", "modificado", "error",
      .texto_dominios_deriva(dominios_a),
      .texto_dominios_deriva(dominios_b),
      descripcion = paste(
        "Cambiaron las reglas de dominio; la diferencia de hallazgos puede",
        "venir de la politica declarada o inferida y no de los datos."
      ),
      evidencia = paste(
        "Se conserva la comparacion de los hallazgos para mostrar tambien el",
        "efecto observado de la configuracion vigente."
      )
    )
  }

  # La misma declaracion de comparabilidad que ya existia para los centinelas,
  # para la tercera politica que redefine lo que se mide.
  aplicabilidad_a <- .configuracion_aplicabilidad_perfil(anterior)
  aplicabilidad_b <- .configuracion_aplicabilidad_perfil(actual)
  # La regla, no solo la columna: otra regla en la misma columna redefine su
  # universo igual que declararla. Medido: `gasto = ~ tipo == "A"` contra
  # `~ tipo == "B"` sobre los mismos datos no publicaba la fila y afirmaba
  # cuatro hallazgos de `gasto`. El texto nombra la regla de las columnas que
  # siguen declaradas con otra.
  reglas_a <- .reglas_aplicabilidad_deriva(anterior)
  reglas_b <- .reglas_aplicabilidad_deriva(actual)
  reglas_distintas <- if (!is.null(reglas_a) && !is.null(reglas_b)) {
    .reglas_distintas_deriva(reglas_a, reglas_b)
  } else character()
  # `columnas` viene con la clave de `.clave_bytes()`; la regla de cada una se
  # busca por esa clave, y la comparacion de reglas da la de operar.
  texto_aplicabilidad <- function(columnas, reglas) {
    if (is.null(columnas)) return("no_registrado")
    if (!length(reglas_distintas)) {
      return(.texto_lista_configuracion_deriva(columnas))
    }
    lugar <- match(columnas, attr(reglas, "clave"))
    con_regla <- !is.na(lugar) & names(reglas)[lugar] %in% reglas_distintas
    columnas[con_regla] <- paste0(
      columnas[con_regla], " (", attr(reglas, "escrito")[lugar[con_regla]], ")"
    )
    .texto_lista_configuracion_deriva(columnas)
  }
  publicadas_distintas <- if (length(reglas_distintas)) {
    attr(reglas_a, "clave")[match(reglas_distintas, names(reglas_a))]
  } else character()
  if (xor(is.null(aplicabilidad_a), is.null(aplicabilidad_b))) {
    .agregar_politica_no_registrada_deriva(
      agregar, "configuracion_aplicabilidad", "declaracion_aplicabilidad",
      texto_aplicabilidad(aplicabilidad_a, reglas_a),
      texto_aplicabilidad(aplicabilidad_b, reglas_b)
    )
  } else if (!is.null(aplicabilidad_a) && !is.null(aplicabilidad_b) &&
      identical(aplicabilidad_a, aplicabilidad_b) && length(reglas_distintas)) {
    # Las mismas columnas con otra regla. La misma regla escrita de otro modo
    # trivial ya es la misma (`.regla_canonica_deriva()`); lo que queda es casi
    # siempre otra regla, pero el texto no lo prueba -dos reglas distintas
    # pueden elegir las mismas filas, y una que lee de su entorno puede ser
    # otra con el mismo texto-. No se afirma que cambio, y lo que decide en esas
    # columnas tampoco; la severidad dice que lo mas probable es otro universo.
    agregar(
      NA_character_, "configuracion_aplicabilidad", "no_comparable",
      "error", texto_aplicabilidad(aplicabilidad_a, reglas_a),
      texto_aplicabilidad(aplicabilidad_b, reglas_b),
      descripcion = paste0(
        "La regla de aplicabilidad de ",
        paste0("`", publicadas_distintas, "`", collapse = ", "),
        " no es la misma en los dos perfiles: es otra regla, o una que lee",
        " valores de su entorno, o una equivalente escrita de un modo que la",
        " comparaci\u00f3n no reconoce; lo m\u00e1s probable es que redefina",
        " otro universo aplicable."
      ),
      evidencia = paste(
        "Lo que la regla decide en esas columnas no se afirma. Para comparar",
        "los datos, declarar la misma regla en las dos corridas, con los",
        "valores escritos en ella."
      )
    )
  } else if (!is.null(aplicabilidad_a) && !is.null(aplicabilidad_b) &&
      (!identical(aplicabilidad_a, aplicabilidad_b) ||
         length(reglas_distintas))) {
    agregar(
      NA_character_, "configuracion_aplicabilidad", "modificado",
      "error", texto_aplicabilidad(aplicabilidad_a, reglas_a),
      texto_aplicabilidad(aplicabilidad_b, reglas_b),
      descripcion = paste(
        "Cambiaron las columnas con regla de aplicabilidad; esa regla redefine",
        "el universo aplicable, as\u00ed que las diferencias de faltantes,",
        "cardinalidad y rango pueden ser del m\u00e9todo y no de los datos."
      ),
      evidencia = paste(
        "Se mantienen las comparaciones para que las corridas siguientes sigan",
        "detectando deriva con la pol\u00edtica vigente."
      )
    )
  }

  # La misma fila para la otra declaracion que redefine un universo.
  opcionales_a <- .configuracion_opcionales_perfil(anterior)
  opcionales_b <- .configuracion_opcionales_perfil(actual)
  if (xor(is.null(opcionales_a), is.null(opcionales_b))) {
    .agregar_politica_no_registrada_deriva(
      agregar, "configuracion_columnas_opcionales", "columnas_opcionales",
      if (is.null(opcionales_a)) "no_registrado" else {
        .texto_lista_configuracion_deriva(opcionales_a)
      },
      if (is.null(opcionales_b)) "no_registrado" else {
        .texto_lista_configuracion_deriva(opcionales_b)
      }
    )
  } else if (!is.null(opcionales_a) && !is.null(opcionales_b) &&
      !identical(opcionales_a, opcionales_b)) {
    agregar(
      NA_character_, "configuracion_columnas_opcionales", "modificado",
      "error", .texto_lista_configuracion_deriva(opcionales_a),
      .texto_lista_configuracion_deriva(opcionales_b),
      descripcion = paste(
        "Cambiaron las columnas declaradas en `columnas_opcionales`; su",
        "universo de completitud son las celdas presentes, as\u00ed que las",
        "diferencias de faltantes pueden ser del m\u00e9todo y no de los datos."
      ),
      evidencia = paste(
        "Se mantienen las comparaciones para que las corridas siguientes sigan",
        "detectando deriva con la pol\u00edtica vigente."
      )
    )
  }
  list(
    aplicabilidad_a = aplicabilidad_a,
    aplicabilidad_b = aplicabilidad_b,
    opcionales_a = opcionales_a,
    opcionales_b = opcionales_b
  )
}

# Deriva de la distribucion numerica y categorica de las columnas comunes.
# Devuelve tambien las columnas que los hallazgos necesitan para decidir su
# conteo.
.comparar_distribucion_deriva <- function(
    anterior, actual, mapa_a, mapa_b, campos, cambios, muestra_no_comparable,
    aplicabilidad_a, aplicabilidad_b, opcionales_a, opcionales_b,
    sentinelas_a, sentinelas_b, sentinelas_comparables, umbral_cambio,
    agregar) {
  # La forma de la distribucion. Con una muestra de algun lado no hay deriva de
  # la tabla que afirmar (la fila `muestra` lo declara). Tampoco si la
  # comparacion no puede decidir que las dos cifras miden lo mismo: un perfil que
  # no trae la unidad o la politica de centinelas, o una configuracion que
  # redefine el universo -centinelas, aplicabilidad, columnas opcionales-, o una
  # fila `no_comparable` o de unidad de la misma columna. Las filas nuevas no
  # pueden contradecir a las que la comparacion ya publica.
  filas_publicadas <- if (length(cambios)) do.call(rbind, lapply(cambios, function(x) {
    x[, c("columna", "aspecto", "cambio")]
  })) else data.frame(
    columna = character(), aspecto = character(), cambio = character()
  )
  sin_deriva_global <- muestra_no_comparable
  columnas_sin_deriva <- .nombres_para_operar(as.character(unique(
    filas_publicadas$columna[
      !is.na(filas_publicadas$columna) &
        (filas_publicadas$cambio == "no_comparable" |
           filas_publicadas$aspecto %in% c("unidad", "tipo_declarado"))
    ]
  )))
  columnas_resolucion_distinta <- character()
  columnas_faltantes_distintos <- character()
  # Lo que redefine el universo o la medida de una columna la saca de la deriva,
  # pero solo a ella: la politica de centinelas toca las columnas que tienen
  # faltantes numericos disfrazados; la aplicabilidad y las columnas opcionales,
  # las que cambiaron de declaracion; la unidad, la columna donde el otro perfil
  # la declara y este no puede decirla (un perfil de una version anterior).
  # Una configuracion que un perfil no registra cuenta como vacia.
  diferencia_declarada <- function(x, y) {
    unique(c(setdiff(x, y), setdiff(y, x)))
  }
  declaradas_distintas <- unique(c(
    diferencia_declarada(
      if (is.null(aplicabilidad_a)) character() else aplicabilidad_a,
      if (is.null(aplicabilidad_b)) character() else aplicabilidad_b
    ),
    diferencia_declarada(
      if (is.null(opcionales_a)) character() else opcionales_a,
      if (is.null(opcionales_b)) character() else opcionales_b
    )
  ))
  politica_centinelas_distinta <- xor(is.null(sentinelas_a), is.null(sentinelas_b)) ||
    (!is.null(sentinelas_a) && !is.null(sentinelas_b) && !sentinelas_comparables)
  columna_tocada_por_configuracion <- function(a, b, nombre) {
    if (.clave_bytes(nombre) %in% declaradas_distintas) return(TRUE)
    if (politica_centinelas_distinta) {
      disfrazados <- c(
        .valor_columna_deriva(a, "n_faltantes_disfrazados_numericos"),
        .valor_columna_deriva(b, "n_faltantes_disfrazados_numericos")
      )
      if (anyNA(disfrazados) || any(disfrazados != 0)) return(TRUE)
    }
    tiene_a <- "unidad" %in% names(anterior$columnas)
    tiene_b <- "unidad" %in% names(actual$columnas)
    if (xor(tiene_a, tiene_b)) {
      declarada <- if (tiene_a) a[["unidad"]][[1L]] else b[["unidad"]][[1L]]
      if (!is.na(declarada)) return(TRUE)
    }
    FALSE
  }
  columnas_tocadas <- character()
  if (!sin_deriva_global) {
    for (columna in intersect(mapa_a$clave, mapa_b$clave)) {
      a <- anterior$columnas[mapa_a$indice[match(columna, mapa_a$clave)], , drop = FALSE]
      b <- actual$columnas[mapa_b$indice[match(columna, mapa_b$clave)], , drop = FALSE]
      if (columna_tocada_por_configuracion(
        a, b, mapa_a$original[match(columna, mapa_a$clave)]
      )) {
        columnas_tocadas <- c(columnas_tocadas, columna)
      }
      if (.resolucion_cambio_deriva(a, b)) {
        columnas_resolucion_distinta <- c(columnas_resolucion_distinta, columna)
      }
      delta_faltantes <- .valor_columna_deriva(b, "prop_faltantes_totales") -
        .valor_columna_deriva(a, "prop_faltantes_totales")
      if (isTRUE(.alcanza_umbral_deriva(abs(delta_faltantes), umbral_cambio))) {
        columnas_faltantes_distintos <- c(columnas_faltantes_distintos, columna)
      }
    }
  }
  if (!sin_deriva_global) {
    # `comunes` se reutiliza mas arriba para los umbrales: se recalcula.
    for (columna in intersect(mapa_a$clave, mapa_b$clave)) {
      indice_a <- mapa_a$indice[match(columna, mapa_a$clave)]
      indice_b <- mapa_b$indice[match(columna, mapa_b$clave)]
      a <- anterior$columnas[indice_a, , drop = FALSE]
      b <- actual$columnas[indice_b, , drop = FALSE]
      if (.nombres_para_operar(mapa_a$original[match(columna, mapa_a$clave)]) %in%
          columnas_sin_deriva || columna %in% columnas_tocadas) next
      # Un cambio de tipo o de unidad ya tiene su fila, y su media no es la misma
      # magnitud; una columna protegida no publica sus cifras.
      if (!("tipo_declarado" %in% campos$comparables) ||
          .distinto_deriva(a[["tipo_declarado"]], b[["tipo_declarado"]]) ||
          ("unidad" %in% names(a) && "unidad" %in% names(b) &&
           .distinto_deriva(a[["unidad"]], b[["unidad"]])) ||
          .rango_protegido_deriva(a) || .rango_protegido_deriva(b)) next
      filas <- .deriva_numerica_deriva(a, b)
      for (fila in filas) {
        agregar(
          columna, fila$aspecto, "modificado", fila$severidad,
          fila$valor_anterior, fila$valor_actual, delta = fila$medida,
          descripcion = fila$descripcion, evidencia = fila$evidencia
        )
      }
      if (!"vocabulario" %in% campos$comparables) next
      vocabulario_a <- .vocabulario_lado_deriva(anterior, indice_a)
      vocabulario_b <- .vocabulario_lado_deriva(actual, indice_b)
      if (!identical(vocabulario_a$estado, "comparable") ||
          !identical(vocabulario_b$estado, "comparable")) next
      categorias <- .deriva_categorica_deriva(
        vocabulario_a$tabla, vocabulario_b$tabla
      )
      if (is.null(categorias)) next
      agregar(
        columna, "deriva_categorias", "modificado", categorias$severidad,
        categorias$valor_anterior, categorias$valor_actual,
        delta = categorias$medida,
        descripcion = if (!is.null(categorias$descripcion)) {
          categorias$descripcion
        } else {
          paste(
            "Cambi\u00f3 el reparto de la columna entre los valores que siguen",
            "en las dos entregas: el PSI supera el umbral y el ruido de muestreo",
            "esperado al nivel 0,001."
          )
        },
        evidencia = categorias$evidencia
      )
    }
  }
  list(
    sin_deriva_global = sin_deriva_global,
    columnas_tocadas = columnas_tocadas,
    columnas_resolucion_distinta = columnas_resolucion_distinta,
    columnas_faltantes_distintos = columnas_faltantes_distintos
  )
}

# Las politicas de `perfilar()` que esta comparacion ya declaro distintas -su
# fila de configuracion esta publicada- y los hallazgos que deciden
# (`condiciona` en `.ARGUMENTOS_PERFIL_DERIVA`). Lo que una de esas politicas
# decide no se afirma entre los dos perfiles: un hallazgo que esta en uno solo
# pudo salir de la politica y no de los datos, y lo mismo un cambio de
# severidad o de cuenta. La decision de que la politica cambio es la de su
# fila: no hay una segunda regla que pueda contradecirla. Una fila que
# escriben varios argumentos -la de los patrones- cuenta solo los que cambiaron
# en `meta`; la de los duplicados aproximados, lo que decide cada parametro que
# cambio. Una politica que no alcanza ninguna columna no frena nada. Devuelve
# una lista con una entrada por fila publicada: los argumentos, la fila, los
# tipos (`"todos"` o los tipos) y las columnas que alcanza, como nombres para
# operar (`NULL`: todas). `alcance_sabido`: las columnas, para quien ya las sabe
# (`.frenos_lectura_ausencia_deriva()`).
.politicas_que_condicionan_deriva <- function(cambios, anterior, actual,
                                              alcance_sabido = NULL) {
  if (!length(cambios)) return(list())
  registro <- Filter(
    function(x) "politica" %in% x$clase && !is.null(x$condiciona),
    .ARGUMENTOS_PERFIL_DERIVA
  )
  filas_registro <- vapply(registro, function(x) x$fila, character(1L))
  cambio <- function(argumento) {
    campo <- registro[[argumento]]$meta
    if (is.null(campo)) campo <- argumento
    if (!campo %in% names(anterior$meta) || !campo %in% names(actual$meta)) {
      return(TRUE)
    }
    !.misma_politica_deriva(anterior$meta[[campo]], actual$meta[[campo]])
  }
  salida <- list()
  for (x in cambios) {
    aspecto <- as.character(x$aspecto[[1L]])
    if (!aspecto %in% filas_registro) next
    argumentos <- names(registro)[filas_registro == aspecto]
    if (length(argumentos) > 1L) {
      argumentos <- argumentos[vapply(argumentos, cambio, logical(1L))]
    }
    tipos <- unique(unlist(lapply(argumentos, function(argumento) {
      r <- registro[[argumento]]
      if (!is.null(r$condiciona_por_parametro)) {
        .tipos_por_parametro_deriva(r$condiciona_por_parametro, anterior, actual)
      } else r$condiciona
    })))
    if (!length(tipos)) next
    if ("todos" %in% tipos) tipos <- "todos"
    columna <- as.character(x$columna[[1L]])
    alcances <- unique(unlist(lapply(registro[argumentos], function(r) r$alcance)))
    alcanzadas <- if (!is.null(alcance_sabido)) {
      alcance_sabido
    } else if (length(alcances)) {
      todas <- lapply(alcances, .alcance_politica_deriva, anterior = anterior,
                      actual = actual)
      if (any(vapply(todas, is.null, logical(1L)))) NULL else {
        as.character(unique(unlist(todas)))
      }
    } else NULL
    # La fila de una columna -una lista de centinelas o de cadenas declarada
    # para ella- frena solo esa columna, y solo si su alcance la incluye.
    columnas <- if (!is.na(columna)) {
      propia <- .nombres_para_operar(columna)
      if (is.null(alcanzadas)) propia else intersect(propia, alcanzadas)
    } else alcanzadas
    if (!is.null(columnas) && !length(columnas)) next
    excepto <- Reduce(intersect, lapply(registro[argumentos], function(r) {
      if (is.null(r$excepto)) character() else r$excepto
    }))
    salida[[length(salida) + 1L]] <- list(
      argumentos = argumentos, fila = aspecto, tipos = tipos,
      columnas = columnas, excepto = excepto
    )
    en_la_tabla <- unique(unlist(lapply(registro[argumentos], function(r) {
      r$condiciona_en_la_tabla
    })))
    # La ausencia declarada frena los hallazgos de la tabla solo si alguna
    # columna que alcanza tiene celdas que se cuentan como faltantes
    # disfrazados en alguno de los dos perfiles: si la declaracion no encuentra
    # nada, no cambia ninguna fila de la tabla.
    if (length(en_la_tabla) && all(vapply(registro[argumentos], function(r) {
      isTRUE(r$en_la_tabla_con_disfrazados)
    }, logical(1L)))) {
      con_disfrazados <- function(perfil) {
        tabla <- perfil$columnas
        if (!is.data.frame(tabla) ||
            !"n_faltantes_disfrazados" %in% names(tabla)) return(TRUE)
        filas <- if (is.null(columnas)) {
          rep(TRUE, nrow(tabla))
        } else {
          .nombres_para_operar(as.character(tabla$columna)) %in% columnas
        }
        any(suppressWarnings(as.numeric(tabla$n_faltantes_disfrazados[filas])) > 0,
            na.rm = TRUE)
      }
      if (!con_disfrazados(anterior) && !con_disfrazados(actual)) {
        en_la_tabla <- character()
      }
    }
    # `"todos"`: los hallazgos de la tabla que la mascara puede haber cambiado
    # (`.hallazgos_tocados_por_mascara_deriva()`), y la ausencia conjunta, que
    # reparte sus grupos entre todas las columnas, en cualquiera.
    todos_en_la_tabla <- "todos" %in% en_la_tabla
    if (todos_en_la_tabla) {
      tocados <- .hallazgos_tocados_por_mascara_deriva(anterior, actual, columnas)
      if (length(tocados$tabla)) {
        salida[[length(salida) + 1L]] <- list(
          argumentos = argumentos, fila = aspecto, tipos = tocados$tabla,
          columnas = NULL, excepto = character(), tabla = TRUE,
          solo_sin_columna = TRUE
        )
      }
      # Los grupos de columnas iguales, uno por uno: el de su columna.
      if (length(tocados$grupos) || isTRUE(tocados$grupos_sin_columna)) {
        salida[[length(salida) + 1L]] <- list(
          argumentos = argumentos, fila = aspecto,
          tipos = "columnas_duplicadas",
          columnas = if (isTRUE(tocados$grupos_sin_columna)) NULL else {
            tocados$grupos
          },
          excepto = character()
        )
      }
      en_la_tabla <- "faltantes_conjuntos"
    }
    if (length(en_la_tabla)) {
      salida[[length(salida) + 1L]] <- list(
        argumentos = argumentos, fila = aspecto, tipos = en_la_tabla,
        columnas = NULL, excepto = character(), tabla = TRUE
      )
    }
    # Los aspectos de las columnas alcanzadas que leen sus valores: los frena
    # `.comparar_final_deriva()`.
    if (length(en_la_tabla) && all(vapply(registro[argumentos], function(r) {
      isTRUE(r$lee_la_mascara)
    }, logical(1L)))) {
      salida[[length(salida) + 1L]] <- list(
        argumentos = argumentos, fila = aspecto, tipos = character(),
        columnas = columnas, excepto = character(),
        aspectos = .ASPECTOS_LEEN_LA_MASCARA_DERIVA
      )
      # En una columna cuya regla lee una de ellas cambian las filas que se le
      # aplican, y con eso tambien lo que se cuenta con la celda guardada.
      gobernadas <- .gobernadas_por_deriva(columnas, list(anterior, actual))
      if (length(gobernadas)) {
        salida[[length(salida) + 1L]] <- list(
          argumentos = argumentos, fila = aspecto, tipos = character(),
          columnas = gobernadas, excepto = character(),
          aspectos = .ASPECTOS_DEL_UNIVERSO_DERIVA
        )
      }
    }
  }
  salida
}

# Con que regla leyo un perfil la ausencia declarada (`meta$lectura_ausencia`).
# Uno que no la registra es de una version en que cada familia la aplicaba por
# su cuenta.
.regla_lectura_ausencia <- function(perfil) {
  regla <- perfil$meta[["lectura_ausencia"]]
  if (is.character(regla) && length(regla) == 1L && !is.na(regla)) {
    regla
  } else "no_registrada"
}

# Las columnas que guardan alguna celda declarada ausencia en alguno de los dos
# perfiles (`.guarda_declaradas_deriva()`), y las que las leen en su regla de
# `aplicabilidad`. En las demas la regla con que se lee no cambia nada.
.columnas_con_celdas_declaradas_deriva <- function(anterior, actual) {
  perfiles <- list(anterior, actual)
  .con_las_que_leen_deriva(unlist(lapply(perfiles, function(perfil) {
    originales <- as.character(perfil$columnas$columna)
    nombres <- .nombres_para_operar(originales)
    nombres[vapply(seq_along(nombres), function(i) {
      .guarda_declaradas_deriva(perfil, i, originales[[i]], nombres[[i]])
    }, logical(1L))]
  })), perfiles)
}

# Si una columna del perfil guarda alguna celda que el declaro ausencia. Lo
# declarado se cuenta siempre como faltante disfrazado, y el perfil dice que
# marcas y que centinelas conto (`.disfrazados_columna_deriva()`): si la lista
# esta entera y no trae ninguno de los declarados, no hay. Lo que el perfil no
# dice -la evidencia recortada o protegida, celdas fuera de la regla de la
# columna, que no se cuentan- cuenta como que si.
.guarda_declaradas_deriva <- function(perfil, indice, original, nombre) {
  propias <- .ausencias_de_columna(perfil$meta, original)
  cadenas <- .lista_valores_columna_deriva(perfil, original, "cadenas")
  centinelas <- .sentinelas_numericos_declarados(propias$sentinelas)
  declarada <- if ("tipo_declarado" %in% names(perfil$columnas)) {
    .familia_tipo_deriva(perfil$columnas$tipo_declarado[[indice]])
  } else NA_character_
  con_cadenas <- (is.null(cadenas) || length(cadenas) > 0L) &&
    (is.na(declarada) || identical(declarada, "texto"))
  con_centinelas <- length(centinelas) > 0L && (
    is.na(declarada) || declarada %in% c("texto", "numero")
  )
  if (!con_cadenas && !con_centinelas) return(FALSE)
  fuera <- vapply(c("n_no_aplica", "n_aplicabilidad_indeterminada"),
                  function(campo) .cifra_columna_deriva(perfil, indice, campo),
                  numeric(1L))
  if (any(fuera > 0, na.rm = TRUE)) return(TRUE)
  disfrazados <- .disfrazados_columna_deriva(perfil, indice, nombre)
  (con_cadenas && (is.null(cadenas) || !disfrazados$marcas_enteras ||
                     any(cadenas %in% disfrazados$marcas))) ||
    (con_centinelas && (!disfrazados$contados_conocidos ||
                          any(centinelas %in% disfrazados$contados)))
}

# `alcanzadas` y las columnas cuya regla de `aplicabilidad`, en alguno de los
# perfiles, lee una de ellas: la regla no se puede determinar en una celda
# declarada ausencia, y con eso cambia el universo de la columna.
.con_las_que_leen_deriva <- function(alcanzadas, perfiles) {
  alcanzadas <- unique(as.character(alcanzadas))
  if (!length(alcanzadas)) return(alcanzadas)
  unique(c(alcanzadas, .gobernadas_por_deriva(alcanzadas, perfiles)))
}

# Solo esas: las columnas cuya regla lee una de `alcanzadas` (`NULL`: cualquiera).
.gobernadas_por_deriva <- function(alcanzadas, perfiles) {
  unique(as.character(unlist(lapply(perfiles, function(perfil) {
    reglas <- perfil$meta[["reglas_aplicabilidad"]]
    if (!is.list(reglas)) return(character())
    .nombres_para_operar(names(reglas))[vapply(reglas, function(regla) {
      is.language(regla) && (
        is.null(alcanzadas) ||
          any(.nombres_para_operar(all.vars(regla)) %in% alcanzadas)
      )
    }, logical(1L))]
  }))))
}

# Dos perfiles que leyeron la ausencia declarada con reglas distintas cuentan
# distinto sobre los mismos datos, como dos que la declararon distinta: una fila
# lo dice, y el mismo freno calla lo que esas celdas deciden.
.frenos_lectura_ausencia_deriva <- function(anterior, actual, agregar) {
  reglas <- c(.regla_lectura_ausencia(anterior), .regla_lectura_ausencia(actual))
  if (identical(reglas[[1L]], reglas[[2L]])) return(list())
  columnas <- .columnas_con_celdas_declaradas_deriva(anterior, actual)
  if (!length(columnas)) return(list())
  fila <- "configuracion_lectura_ausencia"
  agregar(
    NA_character_, fila, "no_comparable", "sospechoso", reglas[[1L]],
    reglas[[2L]],
    descripcion = paste(
      "Los dos perfiles leyeron la ausencia declarada con reglas distintas: lo",
      "que deciden las celdas declaradas no se compara."
    ),
    evidencia = paste(
      "Uno es de una versi\u00f3n del paquete que no le\u00eda esas celdas como",
      "ausentes en toda la tabla. Volver a perfilar los datos anteriores con la",
      "versi\u00f3n actual lo resuelve."
    )
  )
  lapply(.politicas_que_condicionan_deriva(
    list(list(aspecto = "configuracion_cadenas_ausencia",
              columna = NA_character_)),
    anterior, actual, alcance_sabido = columnas
  ), function(freno) {
    freno$fila <- fila
    freno$argumentos <- "lectura_ausencia"
    freno
  })
}

# Lo que frena la otra lectura de la ausencia, una fila por columna y aspecto (y
# una por aspecto de la tabla): nada de eso se sabe si cambio, y una fila por
# patron o por hallazgo lo contaba como muchas alarmas. La fila junta los valores
# de las demas y no pasa de `sospechoso`.
.juntar_frenos_lectura_ausencia_deriva <- function(cambios) {
  if (!length(cambios)) return(cambios)
  texto <- function(x, campo) as.character(x[[campo]][[1L]])
  frenadas <- vapply(cambios, function(x) {
    identical(texto(x, "cambio"), "no_comparable") && grepl(
      "`configuracion_lectura_ausencia`", texto(x, "descripcion"), fixed = TRUE,
      useBytes = TRUE
    )
  }, logical(1L))
  if (!any(frenadas)) return(cambios)
  grupos <- vapply(cambios, function(x) {
    paste(.clave_bytes(texto(x, "columna")), texto(x, "aspecto"))
  }, character(1L))
  quitar <- integer()
  for (grupo in unique(grupos[frenadas])) {
    filas <- which(frenadas & grupos == grupo)
    juntar <- function(campo) {
      valores <- unique(vapply(cambios[filas], texto, character(1L), campo = campo))
      valores <- valores[!is.na(valores)]
      if (length(valores)) paste(valores, collapse = ", ") else NA_character_
    }
    x <- cambios[[filas[[1L]]]]
    if (length(filas) > 1L) {
      x$valor_anterior <- juntar("valor_anterior")
      x$valor_actual <- juntar("valor_actual")
      x$delta <- NA_real_
      x$cambio_relativo <- NA_real_
    }
    if (!identical(texto(x, "severidad"), "ok")) x$severidad <- "sospechoso"
    de_tabla <- is.na(texto(x, "columna"))
    x$descripcion <- paste0(
      "No se sabe si cambi\u00f3 (`", texto(x, "aspecto"), "`): ",
      if (de_tabla) "la tabla" else "la columna",
      " guarda celdas declaradas ausentes y los dos perfiles las leyeron con",
      " reglas distintas (la fila `configuracion_lectura_ausencia`)."
    )
    x$evidencia <- paste0(
      length(filas), if (length(filas) == 1L) " diferencia" else " diferencias",
      " entre los dos perfiles que no se afirman."
    )
    cambios[[filas[[1L]]]] <- x
    quitar <- c(quitar, filas[-1L])
  }
  if (length(quitar)) cambios[-quitar] else cambios
}

# Los hallazgos de la tabla que la ausencia declarada puede haber cambiado,
# decidido por lo que cada uno lee: la mascara pone en `NA` celdas de las
# columnas alcanzadas (`alcanzadas`; `NULL`: todas), en las filas que trazan
# sus faltantes disfrazados en alguno de los dos perfiles.
# * Un hallazgo sin columna que traza filas (filas vacias, duplicadas, la
#   clave) lo cambio si alguna de sus filas es de la mascara; si no traza sus
#   filas enteras, o las de la mascara no se saben enteras, puede.
# * Uno sin columna que no traza filas no lee celdas (un nombre de columna).
# * Un grupo de columnas iguales lo cambio si la mascara pudo cambiar su
#   pertenencia: la mascara solo cambia si una columna alcanzada es igual a
#   otra, asi que un grupo lo cambio si tiene una columna alcanzada, en este
#   perfil o en el otro. "El mismo grupo" en el otro perfil es el que tiene las
#   mismas columnas no alcanzadas: la mascara puede sumarle o sacarle una
#   alcanzada y cambiar la columna que lo nombra. Un grupo cuyas columnas no
#   alcanzadas cambiaron es otro grupo, por un cambio de los datos, y se
#   compara como siempre aunque comparta una columna con un grupo alcanzado.
# Devuelve los tipos de los hallazgos sin columna (`tabla`) y las columnas que
# nombran los grupos cambiados (`grupos`, como `.nombres_para_operar()`);
# `grupos_sin_columna` si uno cambiado no nombra ninguna.
.hallazgos_tocados_por_mascara_deriva <- function(anterior, actual, alcanzadas) {
  filas_de <- function(traza) {
    if (!is.list(traza) || identical(traza$localizador, "ninguno")) {
      return(list(lee = FALSE, filas = integer()))
    }
    filas <- traza$indices_fila
    enteras <- is.numeric(filas) && !isTRUE(traza$truncado) &&
      identical(as.character(traza$estado), "disponible")
    list(lee = TRUE, filas = if (enteras) as.integer(filas) else NULL)
  }
  en_alcanzadas <- function(columnas) {
    if (is.null(alcanzadas)) return(TRUE)
    any(.nombres_para_operar(as.character(columnas)) %in% alcanzadas)
  }
  # Las filas de la mascara: las de los faltantes disfrazados de las columnas
  # alcanzadas, en los dos perfiles. `NULL` si alguna no se sabe entera.
  mascara <- integer()
  for (perfil in list(anterior, actual)) {
    h <- perfil$hallazgos
    columnas <- perfil$columnas
    if (is.data.frame(columnas) && "n_faltantes_disfrazados" %in% names(columnas)) {
      con <- suppressWarnings(as.numeric(columnas$n_faltantes_disfrazados)) > 0
      con[is.na(con)] <- TRUE
      for (nombre in as.character(columnas$columna)[con]) {
        if (!en_alcanzadas(nombre)) next
        fila <- if (is.data.frame(h) && nrow(h)) which(
          as.character(h$tipo_hallazgo) == "faltantes_disfrazados" &
            .nombres_para_operar(as.character(h$columna)) %in%
              .nombres_para_operar(nombre)
        ) else integer()
        traza <- if (length(fila) == 1L && "trazabilidad" %in% names(h)) {
          filas_de(h$trazabilidad[[fila]])
        } else list(filas = NULL)
        if (is.null(traza$filas) || is.null(mascara)) {
          mascara <- NULL
        } else {
          mascara <- union(mascara, traza$filas)
        }
      }
    }
  }
  tabla <- character()
  vistos <- list()
  perfiles <- list(anterior, actual)
  for (indice_perfil in seq_along(perfiles)) {
    perfil <- perfiles[[indice_perfil]]
    h <- perfil$hallazgos
    if (!is.data.frame(h) || !nrow(h)) next
    tipos <- as.character(h$tipo_hallazgo)
    for (i in seq_len(nrow(h))) {
      if (identical(tipos[[i]], "columnas_duplicadas")) {
        miembros <- tryCatch(
          .miembros_columnas_duplicadas(perfil, h[i, , drop = FALSE]),
          error = function(e) NULL
        )
        columna <- as.character(h$columna[[i]])
        if (is.null(miembros)) miembros <- columna
        miembros <- as.character(miembros[!is.na(miembros)])
        claves <- .nombres_para_operar(miembros)
        vistos[[length(vistos) + 1L]] <- list(
          columna = columna, miembros = miembros, perfil = indice_perfil,
          alcanzado = en_alcanzadas(miembros),
          nucleo = unique(if (is.null(alcanzadas)) {
            character()
          } else claves[!claves %in% alcanzadas])
        )
        next
      }
      if (!is.na(h$columna[[i]])) next
      traza <- if ("trazabilidad" %in% names(h)) {
        filas_de(h$trazabilidad[[i]])
      } else list(lee = TRUE, filas = NULL)
      if (!isTRUE(traza$lee)) next
      if (is.null(traza$filas) || is.null(mascara) ||
          length(intersect(traza$filas, mascara))) {
        tabla <- c(tabla, tipos[[i]])
      }
    }
  }
  mismo_alcanzado <- function(g) {
    any(vapply(vistos, function(otro) {
      otro$perfil != g$perfil && isTRUE(otro$alcanzado) &&
        setequal(otro$nucleo, g$nucleo)
    }, logical(1L)))
  }
  grupos <- character()
  sin_columna <- FALSE
  for (g in vistos) {
    if (!isTRUE(g$alcanzado) && !mismo_alcanzado(g)) next
    if (!length(g$columna) || is.na(g$columna[[1L]])) {
      sin_columna <- TRUE
    } else {
      grupos <- c(grupos, .nombres_para_operar(g$columna[[1L]]))
    }
  }
  list(
    tabla = unique(tabla), grupos = unique(grupos),
    grupos_sin_columna = sin_columna
  )
}

# Los aspectos por columna que leen los valores de la columna con la ausencia
# declarada en `NA`, o que la declaracion define: todos los de
# `.ASPECTOS_FILAS_DERIVA` salvo los que no leen valores (el tipo declarado, la
# unidad, la proteccion) y los de la lista corta que leen la celda guardada sin
# depender de la declaracion (el tipo inferido y la cardinalidad: los
# distintos se cuentan con la celda). Un aspecto nuevo entra frenado.
.ASPECTOS_SIN_MASCARA_DERIVA <- c(
  "tipo_declarado", "unidad", "proteccion", "tipo_inferido", "cardinalidad"
)
.ASPECTOS_LEEN_LA_MASCARA_DERIVA <- setdiff(
  .ASPECTOS_FILAS_DERIVA, .ASPECTOS_SIN_MASCARA_DERIVA
)
# De esos, los que se miden sobre las filas de la regla de la columna.
.ASPECTOS_DEL_UNIVERSO_DERIVA <- c("tipo_inferido", "cardinalidad")

# Las filas de aspectos de columna que una politica de ausencia que cambio
# decide (`politica$aspectos`, en las columnas que alcanza) pasan a
# `no_comparable`, con sus dos valores, su severidad y el motivo.
.frenar_aspectos_por_politica_deriva <- function(cambios, politicas) {
  con_aspectos <- Filter(function(p) length(p$aspectos) > 0L, politicas)
  if (!length(cambios) || !length(con_aspectos)) return(cambios)
  lapply(cambios, function(x) {
    if (identical(x$cambio[[1L]], "no_comparable")) return(x)
    aspecto <- as.character(x$aspecto[[1L]])
    columna <- as.character(x$columna[[1L]])
    if (is.na(columna)) return(x)
    for (politica in con_aspectos) {
      if (!aspecto %in% politica$aspectos) next
      if (!is.null(politica$columnas) &&
          !.columna_entre_deriva(columna, politica$columnas)) next
      x$cambio <- "no_comparable"
      x$descripcion <- paste0(
        "No se afirma el cambio: los dos perfiles no se calcularon con la",
        " misma configuraci\u00f3n (la fila `", politica$fila, "`, de ",
        paste0("`", politica$argumentos, "`", collapse = ", "),
        "), y esa configuraci\u00f3n decide esta cifra."
      )
      return(x)
    }
    x
  })
}

# Lo que deciden los parametros de los duplicados aproximados que cambiaron.
# Si cambiaron las columnas, la regla es la de una declaracion retirada, y
# aca cuentan todos sus hallazgos.
.tipos_por_parametro_deriva <- function(por_parametro, anterior, actual) {
  evaluado_a <- .duplicados_evaluados_perfil(anterior)
  evaluado_b <- .duplicados_evaluados_perfil(actual)
  todos <- unique(unlist(por_parametro))
  if (is.null(evaluado_a) || is.null(evaluado_b) ||
      !identical(evaluado_a$columnas, evaluado_b$columnas)) {
    return(todos)
  }
  parametros <- intersect(names(evaluado_a$parametros), names(por_parametro))
  cambiaron <- parametros[
    evaluado_a$parametros[parametros] != evaluado_b$parametros[parametros]
  ]
  otros <- setdiff(
    names(evaluado_a$parametros)[
      evaluado_a$parametros != evaluado_b$parametros[names(evaluado_a$parametros)]
    ],
    names(por_parametro)
  )
  if (length(otros)) return(todos)
  # El tope de largo solo decide si algun valor lo supera: con el largo maximo
  # de las dos lecturas por debajo de los dos topes, no excluyo nada. Medido:
  # pasar el tope de 100 a 200 sobre textos de diez caracteres frenaba un
  # `duplicados_aproximados` aparecido de verdad.
  if ("max_largo_valor" %in% cambiaron) {
    topes <- suppressWarnings(as.numeric(c(
      evaluado_a$parametros[["max_largo_valor"]],
      evaluado_b$parametros[["max_largo_valor"]]
    )))
    largo <- function(perfil) {
      alcance <- perfil[["duplicados_aproximados", exact = TRUE]][["alcance", exact = TRUE]]
      valor <- if (is.data.frame(alcance) && "largo_maximo" %in% names(alcance)) {
        suppressWarnings(as.numeric(alcance$largo_maximo))
      } else NA_real_
      if (length(valor) == 1L) valor else NA_real_
    }
    largos <- c(largo(anterior), largo(actual))
    if (!anyNA(topes) && !anyNA(largos) && max(largos) <= min(topes)) {
      cambiaron <- setdiff(cambiaron, "max_largo_valor")
    }
  }
  unique(unlist(por_parametro[cambiaron]))
}

# Las columnas que una politica puede tocar entre los dos perfiles, como
# nombres para operar; `NULL` si son todas. Lo que no se sabe cuenta como
# alcanzado: si un perfil no registra la politica, o la registra tapada por la
# proteccion de datos personales, o si no publica la cifra que dice si el valor
# esta en la columna, la columna se alcanza.
# * `opcionales`: las columnas que entraron o salieron de `columnas_opcionales`
#   y que tienen algun faltante en alguno de los dos perfiles. Declarar
#   opcional una columna completa no cambia nada (medido).
# * `aplicabilidad`: las columnas cuya regla entro, salio o cambio. La regla
#   tapa valores de la columna -tambien los atipicos (medido)-, y el perfil
#   sin ella no dice que filas habria tapado.
# * `sentinelas`, `cadenas`, `centinelas_fecha`: las columnas donde puede
#   estar, en alguno de los dos perfiles, un valor que las dos listas tratan
#   distinto (`.valores_alcanzan_columna_deriva()`). Lo deciden solo esos
#   valores, enteros y con el pliegue de la deteccion: medido, buscar la
#   cadena como parte de un texto (`na` en `banana`), alcanzar por cualquier
#   faltante disfrazado previo o por una cadena incorporada que la politica no
#   cambio frenaba mejoras verdaderas. Una columna sin ese valor se mide igual
#   con las dos listas.
# * `dominios`: las columnas cuya regla declarada cambio.
# * `normalizacion`: las columnas cuya normalizacion -la general, o la propia
#   de la columna- no es la misma.
.alcance_politica_deriva <- function(alcance, anterior, actual) {
  switch(
    alcance,
    opcionales = .alcance_opcionales_deriva(anterior, actual),
    aplicabilidad = .alcance_aplicabilidad_deriva(anterior, actual),
    sentinelas = .alcance_valores_deriva(anterior, actual, "sentinelas"),
    cadenas = .alcance_valores_deriva(anterior, actual, "cadenas"),
    centinelas_fecha = .alcance_valores_deriva(anterior, actual, "fechas"),
    dominios = .columnas_dominio_cambiado_deriva(anterior, actual),
    normalizacion = .alcance_normalizacion_deriva(anterior, actual),
    NULL
  )
}

# Una cifra de la fila `indice` de las columnas de un perfil, como numero; `NA`
# si el perfil no la publica.
.cifra_columna_deriva <- function(perfil, indice, campo) {
  columnas <- perfil$columnas
  if (!campo %in% names(columnas)) return(NA_real_)
  valor <- columnas[[campo]][[indice]]
  if (length(valor) != 1L) return(NA_real_)
  suppressWarnings(as.numeric(valor))
}

# Si la columna de la fila `indice` tiene algun faltante en el perfil, o algo
# fuera de su universo aplicable. `TRUE` si no se sabe.
.columna_con_ausentes_deriva <- function(perfil, indice) {
  cifras <- vapply(
    c("n_faltantes_totales", "n_faltantes", "n_no_aplica",
      "n_aplicabilidad_indeterminada"),
    function(campo) .cifra_columna_deriva(perfil, indice, campo), numeric(1L)
  )
  if (all(is.na(cifras))) return(TRUE)
  any(is.na(cifras[1:2])) || any(cifras > 0, na.rm = TRUE)
}

.alcance_opcionales_deriva <- function(anterior, actual) {
  campo <- "columnas_opcionales"
  conocido <- campo %in% names(anterior$meta) && campo %in% names(actual$meta)
  a <- .nombres_para_operar(as.character(anterior$meta[[campo]]))
  b <- .nombres_para_operar(as.character(actual$meta[[campo]]))
  cambiadas <- setdiff(union(a, b), intersect(a, b))
  alcanzadas <- character()
  for (perfil in list(anterior, actual)) {
    nombres <- .nombres_para_operar(as.character(perfil$columnas$columna))
    for (i in seq_along(nombres)) {
      if (conocido && !nombres[[i]] %in% cambiadas) next
      if (.columna_con_ausentes_deriva(perfil, i)) {
        alcanzadas <- c(alcanzadas, nombres[[i]])
      }
    }
  }
  unique(alcanzadas)
}

# La regla de aplicabilidad de cada columna declarada, como texto, en orden de
# bytes del nombre. Los nombres son la clave con que opera el paquete
# (`.nombres_para_operar()`), la misma que dan las columnas de la comparacion;
# el atributo `clave` trae la de `.clave_bytes()`, con que se publican. La
# regla se busca con `.indice_nombre()`, no con `[[`: con un nombre en
# codificacion `bytes`, `[[` aborta al traducirlo. `NULL` si el perfil no la
# registra.
.reglas_aplicabilidad_deriva <- function(perfil) {
  if (!"declaracion_aplicabilidad" %in% names(perfil$meta)) return(NULL)
  declaradas <- as.character(perfil$meta$declaracion_aplicabilidad)
  declaradas <- declaradas[!duplicated(.clave_bytes(declaradas))]
  reglas <- perfil$meta$reglas_aplicabilidad
  nombres_reglas <- if (is.list(reglas)) names(reglas) else NULL
  columnas <- if (is.data.frame(perfil$columnas)) {
    as.character(perfil$columnas$columna)
  } else character()
  leidas <- lapply(declaradas, function(columna) {
    lugar <- if (length(nombres_reglas)) {
      .indice_nombre(columna, nombres_reglas)
    } else NA_integer_
    if (is.na(lugar)) {
      return(list(texto = NA_character_, escrito = NA_character_,
                  libre = character(), regla = NULL))
    }
    c(.texto_regla_aplicabilidad_deriva(reglas[[lugar]], columnas),
      list(regla = reglas[[lugar]]))
  })
  texto <- vapply(leidas, function(x) x$texto, character(1L))
  escrito <- vapply(leidas, function(x) x$escrito, character(1L))
  libre <- lapply(leidas, function(x) x$libre)
  formulas <- lapply(leidas, function(x) x$regla)
  claves <- .clave_bytes(declaradas)
  orden <- .orden_por_bytes(claves)
  operar <- .nombres_para_operar(declaradas)[orden]
  salida <- stats::setNames(texto[orden], operar)
  attr(salida, "clave") <- claves[orden]
  attr(salida, "libre") <- stats::setNames(libre[orden], operar)
  attr(salida, "regla") <- stats::setNames(formulas[orden], operar)
  attr(salida, "escrito") <- escrito[orden]
  salida
}

# El texto con que se comparan dos reglas de aplicabilidad, en su forma
# canonica (`.regla_canonica_deriva()`): la misma regla escrita de otro modo
# trivial -`~ tipo == "A"` y `~ "A" == tipo`- tiene el mismo texto, y se
# compara lo que deciden en esa columna. `libre` son los nombres que la regla
# usa y no son columnas de la tabla ni de R base: los lee de su entorno, que el
# texto no muestra, y dos reglas con el mismo texto pueden ser otras (ver
# `.misma_regla_libre_deriva()`). Medido: `~ gasto <= k` con `k = 10` y con
# `k = 90` daba el mismo texto y la comparacion afirmaba dos hallazgos de
# `gasto` sobre los mismos datos.
.texto_regla_aplicabilidad_deriva <- function(regla, columnas = character()) {
  vacia <- list(texto = NA_character_, escrito = NA_character_,
                libre = character())
  if (is.null(regla)) return(vacia)
  forma <- tryCatch(.regla_canonica_deriva(regla), error = function(e) regla)
  # Con el envoltorio: `deparse()` escribe los numeros con `scipen`, y la
  # misma regla leida en otra sesion seria otro texto.
  escribir <- function(x) tryCatch(
    paste(.deparse_por_omision(x, width.cutoff = 500L), collapse = " "),
    error = function(e) NA_character_
  )
  texto <- escribir(forma)
  simbolos <- tryCatch(.simbolos_regla_deriva(regla), error = function(e) {
    "<no se pudo leer>"
  })
  simbolos <- unique(simbolos[nzchar(simbolos)])
  propios <- simbolos[!.nombres_para_operar(simbolos) %in%
                        .nombres_para_operar(columnas)]
  en_base <- vapply(propios, function(x) {
    exists(x, envir = baseenv(), inherits = FALSE)
  }, logical(1L))
  list(texto = texto, escrito = escribir(regla), libre = propios[!en_base])
}

# Los nombres que una regla lee al evaluarse. `paquete::funcion` no lee nada
# del entorno, y lo que sigue a `$` o `@` es el nombre de un campo.
.simbolos_regla_deriva <- function(e) {
  if (is.symbol(e)) return(as.character(e))
  if (!is.call(e)) return(character())
  funcion <- e[[1L]]
  if (is.symbol(funcion) && as.character(funcion) %in% c("::", ":::")) {
    return(character())
  }
  partes <- as.list(e)
  if (is.symbol(funcion) && as.character(funcion) %in% c("$", "@")) {
    partes <- partes[seq_len(min(2L, length(partes)))]
  }
  salida <- character()
  for (i in seq_along(partes)) {
    if (!identical(partes[[i]], quote(expr = ))) {
      salida <- c(salida, .simbolos_regla_deriva(partes[[i]]))
    }
  }
  salida
}

# La forma canonica de una regla: sin los parentesis de sobra, con los lados de
# `==` y `!=` y las partes de una cadena de `&` o de `|` en orden de bytes de
# su texto, y `>`/`>=` escritos como `<`/`<=` con los lados al reves. Son
# reescrituras que dan el mismo valor en cada fila, tambien con `NA`; `%in%`
# no entra (`NA %in% "A"` es `FALSE` y `NA == "A"` es `NA`), ni `&&` o `||`,
# que no evaluan el segundo lado.
.regla_canonica_deriva <- function(e) {
  if (!is.call(e)) return(e)
  funcion <- e[[1L]]
  nombre <- if (is.symbol(funcion)) as.character(funcion) else ""
  partes <- as.list(e)[-1L]
  for (i in seq_along(partes)) {
    # Un argumento vacio -`x[, 1]`- queda como esta.
    if (!identical(partes[[i]], quote(expr = ))) {
      partes[[i]] <- .regla_canonica_deriva(partes[[i]])
    }
  }
  texto <- function(x) {
    paste(.deparse_por_omision(x, width.cutoff = 500L), collapse = " ")
  }
  if (identical(nombre, "(") && length(partes) == 1L) return(partes[[1L]])
  if (nombre %in% c(">", ">=") && length(partes) == 2L) {
    funcion <- as.symbol(if (identical(nombre, ">")) "<" else "<=")
    partes <- rev(partes)
  } else if (nombre %in% c("==", "!=") && length(partes) == 2L) {
    partes <- partes[.orden_por_bytes(vapply(partes, texto, character(1L)))]
  } else if (nombre %in% c("&", "|") && length(partes) == 2L) {
    cadena <- function(x) {
      if (is.call(x) && identical(x[[1L]], funcion) && length(x) == 3L) {
        c(cadena(x[[2L]]), cadena(x[[3L]]))
      } else list(x)
    }
    piezas <- c(cadena(partes[[1L]]), cadena(partes[[2L]]))
    piezas <- piezas[.orden_por_bytes(vapply(piezas, texto, character(1L)))]
    salida <- piezas[[1L]]
    for (pieza in piezas[-1L]) salida <- as.call(list(funcion, salida, pieza))
    return(salida)
  }
  as.call(c(list(funcion), partes))
}

# Las columnas cuya regla de aplicabilidad no es la misma en los dos perfiles:
# las que entraron o salieron de la declaracion, y las que siguen con otra
# regla. Una regla que un perfil no guarda no se sabe si cambio.
.aplicabilidad_cambiada_deriva <- function(anterior, actual) {
  a <- .reglas_aplicabilidad_deriva(anterior)
  b <- .reglas_aplicabilidad_deriva(actual)
  if (is.null(a) || is.null(b)) return(NULL)
  ambas <- intersect(names(a), names(b))
  c(setdiff(union(names(a), names(b)), ambas), .reglas_distintas_deriva(a, b))
}

# Las columnas declaradas en los dos perfiles con otra regla. Sin la regla en
# un solo lado no se sabe, y cuenta como distinta; sin ella en los dos, como
# antes, se compara por la columna.
.reglas_distintas_deriva <- function(a, b) {
  ambas <- intersect(names(a), names(b))
  ra <- a[ambas]
  rb <- b[ambas]
  distinta <- ifelse(is.na(ra) & is.na(rb), FALSE,
                     is.na(ra) | is.na(rb) | ra != rb)
  for (i in which(!distinta)) {
    nombres <- union(attr(a, "libre")[[ambas[[i]]]], attr(b, "libre")[[ambas[[i]]]])
    if (length(nombres) && !.misma_regla_libre_deriva(
      attr(a, "regla")[[ambas[[i]]]], attr(b, "regla")[[ambas[[i]]]], nombres
    )) {
      distinta[[i]] <- TRUE
    }
  }
  ambas[distinta]
}

# Si dos reglas con el mismo texto, que leen `nombres` de su entorno, son la
# misma: cada nombre tiene el mismo valor en los entornos de las dos. Un
# entorno propio -el de una funcion, el de `local()`- viaja con el perfil
# guardado y conserva sus valores. El global no viaja: al leer el perfil es el
# de la sesion que lee, y no dice que valor tenia el nombre al perfilar; un
# nombre que se encuentra ahi, o que no se encuentra, no se sabe. Lo que esta
# mas alla del global -las funciones de los paquetes adjuntos- es de la sesion
# que lee para los dos lados.
.misma_regla_libre_deriva <- function(a, b, nombres) {
  if (is.null(a) || is.null(b)) return(FALSE)
  entorno_a <- environment(a)
  entorno_b <- environment(b)
  if (!is.environment(entorno_a) || !is.environment(entorno_b)) return(FALSE)
  valor <- function(nombre, entorno) {
    while (!identical(entorno, emptyenv())) {
      if (identical(entorno, globalenv())) return(NULL)
      if (exists(nombre, envir = entorno, inherits = FALSE)) {
        return(tryCatch(
          list(get(nombre, envir = entorno, inherits = FALSE)),
          error = function(e) NULL
        ))
      }
      entorno <- parent.env(entorno)
    }
    NULL
  }
  # Mas alla del global se busca desde el global, como lo haria la regla.
  valor_desde <- function(nombre, entorno) {
    propio <- valor(nombre, entorno)
    if (!is.null(propio)) return(propio)
    if (!.nombre_llega_al_global_deriva(nombre, entorno)) return(NULL)
    if (exists(nombre, envir = globalenv(), inherits = FALSE)) return(NULL)
    tryCatch(list(get(nombre, envir = parent.env(globalenv()))),
             error = function(e) NULL)
  }
  for (nombre in nombres) {
    va <- valor_desde(nombre, entorno_a)
    vb <- valor_desde(nombre, entorno_b)
    if (is.null(va) || is.null(vb) || !identical(va, vb)) return(FALSE)
  }
  TRUE
}

# Si buscar `nombre` desde `entorno` llega al global sin encontrarlo antes.
.nombre_llega_al_global_deriva <- function(nombre, entorno) {
  while (!identical(entorno, emptyenv())) {
    if (identical(entorno, globalenv())) return(TRUE)
    if (exists(nombre, envir = entorno, inherits = FALSE)) return(FALSE)
    entorno <- parent.env(entorno)
  }
  FALSE
}

.alcance_aplicabilidad_deriva <- function(anterior, actual) {
  .aplicabilidad_cambiada_deriva(anterior, actual)
}

# Las columnas donde una politica de valores -los centinelas numericos
# (`sentinelas`), las cadenas de ausencia (`cadenas`) o las fechas centinela
# (`fechas`)- puede haber medido distinto entre los dos perfiles. Ver
# `.alcance_politica_deriva()`.
.alcance_valores_deriva <- function(anterior, actual, cuales) {
  perfiles <- list(anterior, actual)
  alcanzadas <- character()
  for (lado in 1:2) {
    perfil <- perfiles[[lado]]
    columnas <- perfil$columnas
    if (!is.data.frame(columnas) || !"columna" %in% names(columnas)) next
    originales <- as.character(columnas$columna)
    nombres <- .nombres_para_operar(originales)
    for (i in seq_along(nombres)) {
      if (nombres[[i]] %in% alcanzadas) next
      if (.valores_alcanzan_columna_deriva(
        perfil, perfiles[[3L - lado]], i, originales[[i]], nombres[[i]], cuales
      )) {
        alcanzadas <- c(alcanzadas, nombres[[i]])
      }
    }
  }
  if (identical(cuales, "fechas")) return(alcanzadas)
  .con_las_que_leen_deriva(alcanzadas, perfiles)
}

# La lista de una politica de valores que rige en una columna, como la aplica
# el perfil: la propia de la columna si la declaro, la general si no
# (`.ausencias_de_columna()`), con el pliegue de la deteccion -las cadenas sin
# los blancos de los bordes ni mayusculas, las fechas por su valor-. `NULL` si
# el perfil no la registra o la tapo la proteccion de datos personales.
.lista_valores_columna_deriva <- function(perfil, columna, cuales) {
  meta <- perfil$meta
  if (!is.list(meta)) return(NULL)
  if (identical(cuales, "fechas")) {
    return(.clave_centinelas_fecha_deriva(meta[["centinelas_fecha"]]))
  }
  campo <- if (identical(cuales, "sentinelas")) {
    "sentinelas_numericos"
  } else "cadenas_ausencia"
  if (!campo %in% names(meta)) return(NULL)
  propia <- .ausencias_de_columna(meta, columna)
  valores <- if (identical(cuales, "sentinelas")) {
    propia$sentinelas
  } else propia$cadenas
  if (length(valores) && anyNA(valores)) return(NULL)
  if (identical(cuales, "sentinelas")) {
    numeros <- suppressWarnings(as.numeric(valores))
    if (anyNA(numeros)) return(NULL)
    return(unique(numeros))
  }
  unique(.minusculas_para_comparar(
    .texto_analizable(as.character(valores))$valores
  ))
}

# Lo que el perfil dice de los faltantes disfrazados de una columna: las marcas
# que conto, leidas de la evidencia con el pliegue de la deteccion
# (`.marcadores_de_ausencia()`), si esa lista esta entera -la evidencia muestra
# las seis mas frecuentes-, y los centinelas numericos que conto (la traza
# `sentinelas_contados`). Sin disfrazados, las dos listas estan vacias y
# enteras.
.disfrazados_columna_deriva <- function(perfil, indice, nombre) {
  total <- .cifra_columna_deriva(perfil, indice, "n_faltantes_disfrazados")
  if (isTRUE(total == 0)) {
    return(list(marcas = character(), marcas_enteras = TRUE,
                contados = numeric(), contados_conocidos = TRUE))
  }
  desconocido <- list(marcas = character(), marcas_enteras = FALSE,
                      contados = numeric(), contados_conocidos = FALSE)
  h <- perfil$hallazgos
  if (is.na(total) || !is.data.frame(h) || !nrow(h)) return(desconocido)
  fila <- which(
    as.character(h$tipo_hallazgo) == "faltantes_disfrazados" &
      .nombres_para_operar(as.character(h$columna)) %in% nombre
  )
  if (length(fila) != 1L) return(desconocido)
  marcas <- .marcadores_de_ausencia(
    NULL, as.character(h$evidencia[[fila]]), total
  )
  traza <- if ("trazabilidad" %in% names(h)) h$trazabilidad[[fila]] else NULL
  contados <- if (is.list(traza)) traza[["sentinelas_contados"]] else NULL
  conocidos <- is.numeric(contados) && !anyNA(contados)
  list(
    marcas = marcas$marcadores, marcas_enteras = isTRUE(marcas$completa),
    contados = if (conocidos) as.numeric(contados) else numeric(),
    contados_conocidos = conocidos
  )
}

# Los valores de la columna que el perfil guardo, con el pliegue de la
# deteccion de ausencias; `NULL` si no los guardo todos
# (`.vocabulario_lado_deriva()`). El vocabulario se cuenta sobre el universo
# aplicable y sin lo que el perfil conto como faltante disfrazado.
.vocabulario_plegado_deriva <- function(perfil, indice) {
  # Un perfil que no guarda el vocabulario -uno de la 0.1.2 sin valores- no lo
  # dice.
  if (!is.data.frame(perfil$general$vocabulario) ||
      !all(c("columna", "valor") %in% names(perfil$general$vocabulario))) {
    return(NULL)
  }
  lado <- .vocabulario_lado_deriva(perfil, indice)
  if (!identical(lado$estado, "comparable")) return(NULL)
  .minusculas_para_comparar(
    .texto_analizable(as.character(lado$tabla$valor))$valores
  )
}

# Las fechas declaradas en `centinelas_fecha` que el perfil acuso en la
# columna, por su clave; `NULL` si el perfil no lo dice. Lo declarado se acusa
# desde una aparicion, en un hallazgo `fecha_centinela` propio, cuando la
# columna tiene su regla inferida; la regla mira las filas que leyo, asi que
# hace falta que el perfil haya leido la tabla entera.
.centinelas_declarados_observados_deriva <- function(perfil, nombre) {
  lectura <- .lectura_memoria_deriva(list(
    perfil = perfil, muestra = .informacion_muestra_deriva(perfil)
  ))
  if (!isTRUE(lectura$cubre)) return(NULL)
  inferidos <- perfil$meta[["dominios"]][["inferidos"]]
  if (!length(inferidos) ||
      !nombre %in% .nombres_para_operar(names(inferidos))) {
    return(NULL)
  }
  h <- perfil$hallazgos
  if (!is.data.frame(h) || !nrow(h)) return(character())
  evidencia <- as.character(h$evidencia[
    as.character(h$tipo_hallazgo) == "fecha_centinela" &
      .nombres_para_operar(as.character(h$columna)) %in% nombre
  ])
  marca <- "; fuente: declarado (`centinelas_fecha`)"
  evidencia <- evidencia[!is.na(evidencia) &
                           grepl(marca, evidencia, fixed = TRUE, useBytes = TRUE)]
  if (!length(evidencia)) return(character())
  prefijo <- "Centinelas observados: "
  if (!all(startsWith(evidencia, prefijo))) return(NULL)
  fechas <- substr(evidencia, nchar(prefijo) + 1L, nchar(evidencia))
  fechas <- vapply(strsplit(fechas, marca, fixed = TRUE),
                   function(x) x[[1L]], character(1L))
  claves <- .clave_centinelas_fecha_deriva(
    unlist(strsplit(fechas, ", ", fixed = TRUE))
  )
  if (any(startsWith(claves, "x:"))) return(NULL)
  claves
}

# Si una politica de valores puede haber medido distinto la columna `indice`
# del perfil: si algun valor que las dos listas tratan distinto puede estar en
# ella. Lo deciden los valores, uno por uno:
# * Un valor que el perfil conto como faltante disfrazado esta en la columna; si
#   no lo conto y su lista lo declara, no esta (lo declarado se cuenta siempre).
#   La lista por omision tiene una reserva y lo que deja pasar es un valor de
#   la columna.
# * Un valor de la columna esta en su vocabulario, si el perfil lo guardo, o
#   -un numero- entre su minimo y su maximo, o -una fecha- entre sus extremos.
# * Lo que el perfil no dice -la evidencia recortada, un vocabulario que no se
#   guardo, un numero dentro del rango- cuenta como presente.
# Un centinela comun a las dos listas se trata distinto si una lo declara y la
# otra es la lista por omision: la declarada lo saca del resumen y sube la
# severidad (ver `.estadisticos_valor_concentrado()`); cuenta si esta. Una
# cadena incorporada se cuenta con cualquier lista, pero declararla la pone en
# `NA` para todo el perfil (`.mascara_ausencia_declarada_entrada()`): decide lo
# que leen los patrones, el vocabulario y los hallazgos, y cuenta si esta. Lo que
# esta fuera del universo aplicable no entra en ninguna cifra: medido, ningun
# campo ni hallazgo cambia con el valor solo en esas filas.
.valores_alcanzan_columna_deriva <- function(perfil, otro, indice, original,
                                             nombre, cuales) {
  tipo <- function(campo) {
    if (campo %in% names(perfil$columnas)) {
      .familia_tipo_deriva(perfil$columnas[[campo]][[indice]])
    } else NA_character_
  }
  declarada <- tipo("tipo_declarado")
  inferida <- tipo("tipo_inferido")
  afecta <- switch(
    cuales,
    sentinelas = is.na(declarada) ||
      !(declarada %in% c("fecha", "logico", "blob", "matriz") ||
          startsWith(declarada, "sfc")),
    cadenas = is.na(declarada) || identical(declarada, "texto"),
    fechas = is.na(declarada) || "fecha" %in% c(declarada, inferida)
  )
  if (!isTRUE(afecta)) return(FALSE)
  propia <- .lista_valores_columna_deriva(perfil, original, cuales)
  otra <- .lista_valores_columna_deriva(otro, original, cuales)
  if (is.null(propia) || is.null(otra)) return(TRUE)
  if (setequal(propia, otra)) return(FALSE)
  cifra <- function(campo) .cifra_columna_deriva(perfil, indice, campo)
  if (isTRUE(cifra("n_aplicabilidad_indeterminada") > 0)) return(TRUE)
  switch(
    cuales,
    sentinelas = {
      disfrazados <- .disfrazados_columna_deriva(perfil, indice, nombre)
      declara <- length(.sentinelas_numericos_declarados(propia)) > 0L
      declara_otra <- length(.sentinelas_numericos_declarados(otra)) > 0L
      # Un numero que no se conto, como valor de la columna: `NA` si el perfil
      # no lo dice.
      como_valor <- function(s) {
        if (identical(declarada, "numero")) {
          minimo <- cifra("minimo")
          maximo <- cifra("maximo")
          excluidos <- cifra("n_valores_excluidos_resumen")
          esperados <- if (declara) {
            cifra("n_faltantes_disfrazados_numericos")
          } else 0
          if (!is.finite(minimo) || !is.finite(maximo) || is.na(excluidos) ||
              is.na(esperados) || excluidos > esperados) {
            return(NA)
          }
          return(s >= minimo && s <= maximo)
        }
        if (identical(declarada, "texto")) {
          vocabulario <- .vocabulario_plegado_deriva(perfil, indice)
          if (is.null(vocabulario)) return(NA)
          convencion <- if ("numero_texto_convencion" %in% names(perfil$columnas)) {
            perfil$columnas$numero_texto_convencion[[indice]]
          } else NULL
          numeros <- .leer_numeros_texto_centinela(vocabulario, convencion)
          return(any(!is.na(numeros) & numeros == s))
        }
        NA
      }
      for (s in union(propia, otra)) {
        if (!disfrazados$contados_conocidos) {
          if (s %in% propia) return(TRUE)
        } else if (s %in% disfrazados$contados) {
          if (!(s %in% otra && declara && declara_otra)) return(TRUE)
          next
        } else if (s %in% propia && declara) {
          next
        }
        if (!s %in% otra) next
        if (!isFALSE(como_valor(s))) return(TRUE)
      }
      FALSE
    },
    cadenas = {
      ambiguas <- .minusculas_para_comparar(.cadenas_na_ambiguas)
      difieren <- setdiff(union(propia, otra), intersect(propia, otra))
      if (!length(difieren)) return(FALSE)
      disfrazados <- .disfrazados_columna_deriva(perfil, indice, nombre)
      vocabulario <- .vocabulario_plegado_deriva(perfil, indice)
      for (s in difieren) {
        if (s %in% disfrazados$marcas || s %in% vocabulario) return(TRUE)
        if ((s %in% propia || s %in% ambiguas) && !disfrazados$marcas_enteras) {
          return(TRUE)
        }
        if (!s %in% propia && is.null(vocabulario)) return(TRUE)
      }
      FALSE
    },
    fechas = {
      difieren <- setdiff(union(propia, otra), intersect(propia, otra))
      if (!length(difieren)) return(FALSE)
      if (any(!startsWith(difieren, "t:"))) return(TRUE)
      extremo <- function(campo) {
        valor <- if (campo %in% names(perfil$columnas)) {
          perfil$columnas[[campo]][[indice]]
        } else NA
        tryCatch(
          as.numeric(as.Date(substr(as.character(valor), 1L, 10L))),
          error = function(e) NA_real_
        )
      }
      minimo <- extremo("minimo_fecha")
      maximo <- extremo("maximo_fecha")
      excluidos <- cifra("n_valores_excluidos_resumen")
      textuales <- cifra("n_faltantes_disfrazados_textuales")
      granularidad <- cifra("n_fechas_excluidas_granularidad")
      excluidos_explicados <- if (is.na(excluidos)) {
        identical(declarada, "fecha")
      } else excluidos <= (if (is.na(textuales)) 0 else textuales)
      if (!is.finite(minimo) || !is.finite(maximo) || !excluidos_explicados ||
          isTRUE(granularidad > 0)) {
        return(TRUE)
      }
      dias <- suppressWarnings(as.numeric(sub("^t:", "", difieren)) / 86400)
      if (anyNA(dias)) return(TRUE)
      dentro <- dias >= minimo - 1 & dias <= maximo + 1
      if (!any(dentro)) return(FALSE)
      # Dentro de los extremos solo se sabe de una fecha que esta lista declara:
      # la regla la acusa si esta.
      if (!all(difieren[dentro] %in% propia)) return(TRUE)
      observadas <- .centinelas_declarados_observados_deriva(perfil, nombre)
      is.null(observadas) || any(difieren[dentro] %in% observadas)
    },
    TRUE
  )
}

# La normalizacion de cada columna -la propia si la declara, la general si
# no-, como la usan los diagnosticos (`.normalizacion_para_columna()`: el
# nombre se busca con `.indice_nombre()`). Las columnas cuya normalizacion no
# es la misma en los dos perfiles; `NULL` si un perfil no la registra.
.alcance_normalizacion_deriva <- function(anterior, actual) {
  if (!"normalizacion" %in% names(anterior$meta) ||
      !"normalizacion" %in% names(actual$meta)) {
    return(NULL)
  }
  propia <- function(perfil, original) {
    config <- perfil$meta$normalizacion
    por_columna <- config$por_columna
    if (is.list(por_columna) && length(por_columna) &&
        !is.null(names(por_columna))) {
      lugar <- .indice_nombre(original, names(por_columna))
      if (!is.na(lugar)) {
        return(.normalizacion_canonica_deriva(por_columna[[lugar]]))
      }
    }
    .normalizacion_canonica_deriva(config$general)
  }
  originales <- c(as.character(anterior$columnas$columna),
                  as.character(actual$columnas$columna))
  claves <- .nombres_para_operar(originales)
  originales <- originales[!duplicated(claves)]
  claves <- claves[!duplicated(claves)]
  claves[!vapply(originales, function(original) {
    .misma_politica_deriva(propia(anterior, original), propia(actual, original))
  }, logical(1L))]
}

# Las columnas cuya regla de dominio DECLARADA no es la misma en los dos
# perfiles. Una regla inferida que cambia la cambiaron los datos -una columna
# que deja de tener el 9999-12-31 deja de inferir ese centinela-, no la
# politica: es lectura, y lo que dicen los hallazgos de esa columna se compara.
# Medido: con la regla inferida en la politica, arreglar las fechas centinela
# de una columna dejaba de publicarse `resuelto` aunque las dos corridas
# declararan lo mismo. `NULL` si cambia algo que no es de una columna (la
# inferencia apagada en uno de los dos) o si un perfil no registra sus
# dominios.
.columnas_dominio_cambiado_deriva <- function(anterior, actual) {
  dominios_a <- .configuracion_dominios_perfil(anterior)
  dominios_b <- .configuracion_dominios_perfil(actual)
  if (!is.list(dominios_a) || !is.list(dominios_b)) return(NULL)
  por_columna <- "declarados"
  otros <- setdiff(union(names(dominios_a), names(dominios_b)),
                   c(por_columna, "inferidos"))
  for (campo in otros) {
    if (!.misma_politica_deriva(dominios_a[[campo]], dominios_b[[campo]])) {
      return(NULL)
    }
  }
  cambiadas <- character()
  # Las reglas se buscan por la clave del nombre, no con `[[`: con un nombre
  # en codificacion `bytes`, `[[` aborta al traducirlo.
  regla <- function(reglas, clave) {
    lugar <- match(clave, .nombres_para_operar(names(reglas)))
    if (is.na(lugar)) NULL else reglas[[lugar]]
  }
  for (parte in por_columna) {
    reglas_a <- dominios_a[[parte]]
    reglas_b <- dominios_b[[parte]]
    claves <- unique(.nombres_para_operar(c(names(reglas_a), names(reglas_b))))
    for (clave in claves) {
      if (!.misma_politica_deriva(regla(reglas_a, clave),
                                  regla(reglas_b, clave))) {
        cambiadas <- c(cambiadas, clave)
      }
    }
  }
  unique(cambiadas)
}

# La primera politica de `politicas` que decide el hallazgo `tipo` de
# `columna`, o `NULL`. Un hallazgo de la tabla -sin columna- no lo decide
# ninguna (ver `.ARGUMENTOS_PERFIL_DERIVA`): las filas repetidas, las vacias o
# una clave repetida son las mismas con cualquier politica. Frenarlos callaba
# un `filas_duplicadas aparecido / error` verdadero porque cambiaron los
# centinelas de una tabla sin numeros.
.politica_que_condiciona_deriva <- function(tipo, columna, politicas) {
  tipo <- as.character(tipo)
  columna <- as.character(columna)
  # Un hallazgo de la tabla entera (sin columna) lo frena solo una politica que
  # lo nombra para la tabla (`condiciona_en_la_tabla`).
  sin_columna <- !length(columna) || is.na(columna[[1L]])
  for (politica in politicas) {
    if (!identical(politica$tipos, "todos") && !tipo %in% politica$tipos) next
    if (tipo %in% politica$excepto) next
    if (sin_columna) {
      if ((isTRUE(politica$tabla) || is.null(politica$columnas)) &&
          !identical(politica$tipos, "todos")) {
        return(politica)
      }
      next
    }
    # La que frena todo hallazgo de la tabla entera no alcanza a los de una
    # columna: esos los frena la politica con su alcance.
    if (isTRUE(politica$solo_sin_columna)) next
    if (is.null(politica$columnas) ||
        .columna_entre_deriva(columna, politica$columnas)) {
      return(politica)
    }
  }
  NULL
}

# El motivo, para la descripcion, de no afirmar lo que decide una politica.
.motivo_politica_deriva <- function(politica) {
  paste0(
    "los dos perfiles no se calcularon con la misma configuraci\u00f3n (la fila `",
    politica$fila, "`, de ",
    paste0("`", politica$argumentos, "`", collapse = ", "),
    "), y esa configuraci\u00f3n decide este hallazgo"
  )
}

# Hallazgos que aparecen, se resuelven, cambian de severidad o de conteo.
.comparar_hallazgos_deriva <- function(
    anterior, actual, mapa_a, mapa_b, aparecidas, desaparecidas,
    fecha_anterior, fecha_actual, columnas_tocadas,
    columnas_resolucion_distinta, columnas_faltantes_distintos,
    sin_deriva_global, umbral_cambio, umbral_error, agregar,
    lecturas = list(a = NULL, b = NULL), compuerta_distinta = character(),
    politicas = list()) {
  separar <- .hermanos_a_separar_deriva(anterior, actual)
  hallazgos_a <- .resumir_hallazgos_deriva(anterior, separar)
  hallazgos_b <- .resumir_hallazgos_deriva(actual, separar)
  nuevos <- setdiff(hallazgos_b$clave, hallazgos_a$clave)
  resueltos <- setdiff(hallazgos_a$clave, hallazgos_b$clave)
  nombres_actuales <- .nombres_para_operar(unique(mapa_b$original))
  nombres_anteriores <- .nombres_para_operar(unique(mapa_a$original))
  # Al reves de la declinacion: un hallazgo que aparece porque el perfil nuevo
  # encendio el diagnostico o declaro lo que lo habilita no era un hallazgo que
  # faltara en los datos de antes. Sigue siendo `aparecido` -esta en el perfil
  # nuevo y no en el anterior-, pero la descripcion dice que el anterior no lo
  # evaluaba, como la de `no_evaluado`.
  habilitados_ahora <- .declinados_por_declaracion_retirada(actual, anterior)
  for (clave in nuevos) {
    x <- hallazgos_b[match(clave, hallazgos_b$clave), , drop = FALSE]
    unidas_por_tipo <- character()
    if (identical(as.character(x$tipo_hallazgo), "columnas_duplicadas")) {
      miembros_nuevos <- .miembros_duplicadas_deriva(hallazgos_b, clave)
      if (!.grupo_duplicadas_se_unio(
        miembros_nuevos, nombres_anteriores, hallazgos_a
      )) next
      unidas_por_tipo <- .duplicadas_separadas_por_tipo(
        miembros_nuevos, nombres_anteriores, actual, anterior, hallazgos_a,
        exigir_todas = TRUE
      )
    }
    clave_habilitada <- .clave_declinacion_deriva(
      x$columna, x$tipo_hallazgo
    )
    argumento_nuevo <- if (clave_habilitada %in% habilitados_ahora) {
      names(habilitados_ahora)[match(clave_habilitada, habilitados_ahora)]
    } else NA_character_
    # Que el perfil anterior no lo traiga solo dice que no estaba si su lectura
    # lo habria visto. Si no, la fila queda con los dos valores y sin afirmar
    # que aparecio. Su severidad es la del hallazgo: lo que la lectura nueva
    # vio existe en su tabla, y un `error` de la entrega nueva no baja por no
    # saberse si es nuevo. Sus universos son los de cualquier fila de hallazgo.
    vista <- .otra_lectura_lo_habria_visto(
      x, lecturas$b, lecturas$a, "anterior",
      compuerta_distinta = .columna_entre_deriva(x$columna, compuerta_distinta)
    )
    if (!vista$afirma) {
      agregar(
        x$columna,
        "hallazgo", "no_comparable", x$severidad, NA_character_,
        x$tipo_hallazgo,
        descripcion = paste0(
          "El perfil nuevo trae un hallazgo que el anterior no tiene, pero no",
          " se afirma que apareci\u00f3: ", vista$motivo, ".",
          if (!is.na(argumento_nuevo)) {
            paste0(
              " Adem\u00e1s, el perfil anterior no declaraba lo que lo habilita",
              " (`", argumento_nuevo, "`)."
            )
          } else ""
        ),
        evidencia = x$evidencia
      )
      next
    }
    # Con la lectura que lo habria visto, falta la configuracion: si una
    # politica que decide este hallazgo no es la misma en los dos perfiles, el
    # anterior no lo busco como el nuevo. Lo que se encendio o se declaro
    # sigue su propia regla (`argumento_nuevo`, abajo).
    politica <- if (is.na(argumento_nuevo) && !length(unidas_por_tipo)) {
      .politica_que_condiciona_deriva(x$tipo_hallazgo, x$columna, politicas)
    } else NULL
    if (!is.null(politica)) {
      agregar(
        x$columna,
        "hallazgo", "no_comparable", x$severidad, NA_character_,
        x$tipo_hallazgo,
        descripcion = paste0(
          "El perfil nuevo trae un hallazgo que el anterior no tiene, pero no",
          " se afirma que apareci\u00f3: ", .motivo_politica_deriva(politica), "."
        ),
        evidencia = x$evidencia
      )
      next
    }
    agregar(
      x$columna,
      "hallazgo", "aparecido", x$severidad, NA_character_, x$tipo_hallazgo,
      descripcion = if (length(unidas_por_tipo)) {
        paste0(
          "Apareci\u00f3 un hallazgo que el perfil anterior no pod\u00eda medir: ",
          "cambi\u00f3 el tipo declarado de ",
          .columnas_con_tipo_deriva(unidas_por_tipo, anterior, actual),
          ", y este diagn\u00f3stico s\u00f3lo iguala columnas del mismo tipo, as\u00ed ",
          "que no es necesariamente un cambio de los valores."
        )
      } else if (is.na(argumento_nuevo)) {
        "Apareci\u00f3 un hallazgo que no estaba en el perfil anterior."
      } else {
        paste0(
          "Apareci\u00f3 un hallazgo que el perfil anterior no evaluaba: no ",
          "declaraba lo que lo habilita (`", argumento_nuevo, "`), as\u00ed que ",
          "no es necesariamente un cambio de los datos."
        )
      },
      evidencia = x$evidencia
    )
  }
  # Un hallazgo que ya no esta puede haberse resuelto o puede no haberse
  # evaluado, y son cosas distintas: la primera es una mejora y la segunda es
  # una medicion que falta. Se distinguen mirando la cobertura del perfil nuevo,
  # que es donde el paquete declara lo que declino. Sin esta consulta se
  # informaba "resuelto" con severidad `ok` sobre un diagnostico que decia, en
  # esa misma tabla, "no se evaluaron los limites de Tukey".
  declinados_ahora <- c(
    .diagnosticos_declinados_deriva(
      actual, hallazgos_retirados = anterior$hallazgos
    ),
    .declinados_por_declaracion_retirada(anterior, actual),
    .declinados_por_cambio_de_tipo(anterior, actual)
  )
  nombres_columnas_cambiadas <- c(
    if (length(aparecidas)) {
      paste0("aparecieron: ", paste(
        mapa_b$original[match(aparecidas, mapa_b$clave)], collapse = ", "
      ))
    },
    if (length(desaparecidas)) {
      paste0("desaparecieron: ", paste(
        mapa_a$original[match(desaparecidas, mapa_a$clave)], collapse = ", "
      ))
    }
  )
  motivo_columnas_cambiadas <- if (length(nombres_columnas_cambiadas)) {
    paste(nombres_columnas_cambiadas, collapse = "; ")
  } else ""
  columnas_retiradas <- mapa_a$original[match(desaparecidas, mapa_a$clave)]
  for (clave in resueltos) {
    x <- hallazgos_a[match(clave, hallazgos_a$clave), , drop = FALSE]
    columna_hallazgo <- if ("columna_clave" %in% names(x)) {
      x$columna_clave
    } else {
      x$columna
    }
    columnas_hallazgo <- if (is.list(x$trazabilidad[[1L]]) &&
                             length(x$trazabilidad[[1L]]$columnas)) {
      x$trazabilidad[[1L]]$columnas
    } else NULL
    separadas_por_tipo <- character()
    if (identical(as.character(x$tipo_hallazgo), "columnas_duplicadas")) {
      miembros_viejos <- .miembros_duplicadas_deriva(hallazgos_a, clave)
      if (!.grupo_duplicadas_se_separo(
        miembros_viejos, nombres_actuales, hallazgos_b
      )) next
      separadas_por_tipo <- .duplicadas_separadas_por_tipo(
        miembros_viejos, nombres_actuales, anterior, actual, hallazgos_b
      )
    } else if (!is.na(x$columna) &&
        !.nombres_para_operar(x$columna) %in% nombres_actuales &&
        .hallazgo_nombra_columna_retirada(
          columna_hallazgo, columnas_retiradas, columnas_hallazgo
        )) next
    if (.hallazgo_cuenta_filas_tabla(x) &&
        nzchar(motivo_columnas_cambiadas)) {
      agregar(
        NA_character_, "hallazgo", "no_comparable", "error",
        x$tipo_hallazgo, NA_character_,
        descripcion = paste0(
          "El hallazgo cuenta filas de la tabla, pero no se puede decidir si",
          " se resolvi\u00f3 porque cambi\u00f3 el universo de columnas: ",
          motivo_columnas_cambiadas, "."
        ),
        evidencia = paste0(
          x$evidencia, " No se compara como resuelto: ",
          motivo_columnas_cambiadas, "."
        )
      )
      next
    }
    clave_declinacion <- .clave_declinacion_deriva(
      x$columna, x$tipo_hallazgo
    )
    # Un hallazgo de varias columnas tampoco se volvio a evaluar si la
    # cobertura del perfil nuevo declina su diagnostico sobre alguna de ellas:
    # las relaciones entre columnas declaran las que omitieron como una lista
    # (`a,b,c`), y la guarda las parte en `.diagnosticos_declinados_deriva()`.
    componentes <- if (!is.na(x$columna)) {
      if (is.list(x$trazabilidad[[1L]]) &&
          length(x$trazabilidad[[1L]]$columnas)) {
        as.character(x$trazabilidad[[1L]]$columnas)
      } else {
        .separar_nombres_columnas_historico(x$columna, sep = ",")
      }
    } else character()
    declinado <- .hallazgo_declinado_deriva(
      x$columna, componentes, x$tipo_hallazgo, declinados_ahora
    )
    # Los dos motivos de no evaluacion mandan a lugares distintos, y decir el
    # equivocado es peor que no decir ninguno: quien busque en
    # `cobertura_diagnosticos` un diagnostico que nunca se pidio no va a
    # encontrar nada y va a concluir que el aviso esta de mas.
    retiradas <- .declinados_por_declaracion_retirada(anterior, actual)
    por_declaracion <- clave_declinacion %in% retiradas
    argumento_retirado <- if (por_declaracion) {
      names(retiradas)[match(clave_declinacion, retiradas)]
    } else NA_character_
    por_tipo <- clave_declinacion %in%
      .declinados_por_cambio_de_tipo(anterior, actual)
    declinado <- declinado || length(separadas_por_tipo) > 0L
    # La lectura de la escala de 0 a 1 se va cuando deja de ser plausible (la
    # mayoria paso a (1, 100]) o cuando `escala_mixta` nombra sus valores, no
    # solo cuando esos valores se van. Si en la columna apareada siguen, no es
    # una mejora: cambiaron los datos, como cuando un hallazgo de dominio cambia
    # de lectura (abajo, `severidad_hallazgo`). Si no se sabe -la columna no
    # se aparea, o el perfil nuevo no evaluo la lectura en ella-, tampoco se
    # da por resuelto. Ver `.lectura_escala_en_actual_deriva()`.
    lectura <- if (!declinado && isTRUE(.filas_escala_unitaria(x))) {
      .lectura_escala_en_actual_deriva(anterior, actual, x$columna, mapa_a, mapa_b)
    } else NULL
    if (identical(lectura$estado, "no_comparable")) {
      agregar(
        x$columna, "hallazgo", "no_comparable", "sospechoso",
        x$tipo_hallazgo, NA_character_,
        descripcion = paste0(
          "La lectura de la escala de 0 a 1 ya no se publica, pero no se puede ",
          "decir que se resolvi\u00f3: ", lectura$motivo, "."
        ),
        evidencia = x$evidencia
      )
      next
    }
    if (identical(lectura$estado, "modificado")) {
      sigue <- lectura$cuentas
      agregar(
        x$columna, "hallazgo", "modificado", "sospechoso",
        x$tipo_hallazgo, x$tipo_hallazgo,
        descripcion = paste0(
          "La lectura de la escala de 0 a 1 ya no se publica, pero los valores ",
          "que pasan de 1 siguen: en el perfil nuevo hay ", sigue$n_arriba,
          " en (1, 100]",
          if (sigue$n_afuera > 0) {
            paste0(", ", sigue$n_interior, " en (0, 1) y ", sigue$n_afuera,
                   " fuera de [0, 100]")
          } else paste0(" y ", sigue$n_interior, " en (0, 1)"),
          ", de ", sigue$n_base, " valores distintos de 0 y de 1",
          if (!sigue$plausible) {
            ", y la escala de 0 a 1 dej\u00f3 de ser plausible (ya no es la mayor\u00eda la que est\u00e1 entre 0 y 1)"
          } else {
            ", y los nombra otro hallazgo de la columna (`escala_mixta`)"
          },
          ". No es una mejora: cambiaron los datos."
        ),
        evidencia = x$evidencia
      )
      next
    }
    # Que el perfil nuevo no lo traiga solo dice que se resolvio si su lectura
    # lo habria visto. Si no, la fila queda con los dos valores y sin afirmar
    # que se resolvio: `sospechoso`, como `no_evaluado`, porque no se sabe si
    # el hallazgo sigue.
    vista <- if (declinado) list(afirma = TRUE) else {
      .otra_lectura_lo_habria_visto(
        x, lecturas$a, lecturas$b, "nueva",
        compuerta_distinta = .columna_entre_deriva(x$columna, compuerta_distinta)
      )
    }
    if (!vista$afirma) {
      agregar(
        x$columna, "hallazgo", "no_comparable", "sospechoso",
        x$tipo_hallazgo, NA_character_,
        descripcion = paste0(
          "Un hallazgo del perfil anterior no est\u00e1 en el nuevo, pero no se",
          " afirma que se resolvi\u00f3: ", vista$motivo, "."
        ),
        evidencia = x$evidencia
      )
      next
    }
    # Lo mismo si lo decide una politica que no es la misma en los dos
    # perfiles: el nuevo no lo busco como el anterior. `sospechoso`, como lo
    # que la lectura no ve, porque no se sabe si el hallazgo sigue.
    politica <- if (!declinado) {
      .politica_que_condiciona_deriva(x$tipo_hallazgo, x$columna, politicas)
    } else NULL
    if (!is.null(politica)) {
      agregar(
        x$columna, "hallazgo", "no_comparable", "sospechoso",
        x$tipo_hallazgo, NA_character_,
        descripcion = paste0(
          "Un hallazgo del perfil anterior no est\u00e1 en el nuevo, pero no se",
          " afirma que se resolvi\u00f3: ", .motivo_politica_deriva(politica),
          ". Dejar de verlo no es lo mismo que arreglarlo."
        ),
        evidencia = x$evidencia
      )
      next
    }
    agregar(
      x$columna,
      "hallazgo",
      if (declinado) "no_evaluado" else "resuelto",
      if (declinado) "sospechoso" else "ok",
      x$tipo_hallazgo, NA_character_,
      descripcion = if (length(separadas_por_tipo)) {
        paste0(
          "Cambi\u00f3 el tipo declarado de ",
          .columnas_con_tipo_deriva(separadas_por_tipo, anterior, actual),
          ", y este diagn\u00f3stico s\u00f3lo iguala columnas del mismo tipo, as\u00ed ",
          "que no las volvi\u00f3 a comparar: sus valores pueden seguir siendo ",
          "los mismos. Dejar de mirar no es lo mismo que arreglar."
        )
      } else if (por_tipo) {
        paste(
          "La columna dej\u00f3 de ser texto y este diagn\u00f3stico compara valores",
          "de texto entre s\u00ed, as\u00ed que no se volvi\u00f3 a evaluar: los valores",
          "que lo dispararon pueden seguir ah\u00ed. Dejar de mirar no es lo mismo",
          "que arreglar."
        )
      } else if (por_declaracion) {
        paste0(
          "El diagn\u00f3stico no se evalu\u00f3 en el perfil nuevo porque se apag\u00f3, ",
          "se retir\u00f3 o se declar\u00f3 sobre otras columnas lo que lo habilita (`",
          argumento_retirado, "`), as\u00ed que no se sabe si el hallazgo sigue: ",
          "dejar de mirar no es lo mismo que arreglar."
        )
      } else if (declinado) {
        paste(
          "El diagn\u00f3stico no se evalu\u00f3 en el perfil nuevo, as\u00ed que no se sabe",
          "si el hallazgo sigue: el motivo est\u00e1 en `cobertura_diagnosticos`."
        )
      } else {
        "Un hallazgo del perfil anterior ya no est\u00e1 presente."
      },
      evidencia = x$evidencia
    )
  }
  compartidos <- intersect(hallazgos_a$clave, hallazgos_b$clave)
  for (clave in compartidos) {
    indice_a <- match(clave, hallazgos_a$clave)
    indice_b <- match(clave, hallazgos_b$clave)
    sa <- hallazgos_a$severidad[[indice_a]]
    sb <- hallazgos_b$severidad[[indice_b]]
    # Un hallazgo que esta en los dos perfiles tampoco se compara si la
    # compuerta de su columna no es la misma: su severidad y su cuenta salen de
    # dos lecturas distintas de la columna. Medido: con el 31 % de `NA` y el
    # 10 % de `0000-00-00`, la muestra que infiere `texto` publica `faltantes`
    # `sospechoso` y la que infiere `fecha`, `error`, sobre la misma tabla. La
    # fila queda con sus dos valores y su severidad, sin afirmar el cambio.
    # Salvo los diagnosticos que se miden igual con cualquier compuerta.
    frenado <- !as.character(hallazgos_b$tipo_hallazgo[[indice_b]]) %in%
      .TIPOS_HALLAZGO_SIN_COMPUERTA_DERIVA &&
      .columna_entre_deriva(hallazgos_b$columna[[indice_b]], compuerta_distinta)
    # Ni si su severidad o su cuenta la decide una politica que cambio.
    politica <- .politica_que_condiciona_deriva(
      hallazgos_b$tipo_hallazgo[[indice_b]], hallazgos_b$columna[[indice_b]],
      politicas
    )
    publicar <- function(columna, aspecto, cambio, severidad, valor_anterior,
                         valor_actual, descripcion, evidencia,
                         delta = NA_real_) {
      if (!frenado && !is.null(politica)) {
        return(agregar(
          columna, aspecto, "no_comparable", severidad, valor_anterior,
          valor_actual, delta = delta,
          descripcion = paste0(
            "El hallazgo est\u00e1 en los dos perfiles, pero no se afirma que",
            if (identical(aspecto, "conteo_hallazgo")) {
              " cambi\u00f3 su cuenta"
            } else " cambi\u00f3 su severidad",
            ": ", .motivo_politica_deriva(politica), "."
          ),
          evidencia = evidencia
        ))
      }
      if (!frenado) {
        return(agregar(
          columna, aspecto, cambio, severidad, valor_anterior, valor_actual,
          delta = delta, descripcion = descripcion, evidencia = evidencia
        ))
      }
      agregar(
        columna, aspecto, "no_comparable", severidad, valor_anterior,
        valor_actual, delta = delta,
        descripcion = paste0(
          "El hallazgo est\u00e1 en los dos perfiles, pero no se afirma que",
          if (identical(aspecto, "conteo_hallazgo")) {
            " cambi\u00f3 su cuenta"
          } else " cambi\u00f3 su severidad",
          ": lo que el perfil decide sobre la muestra para esta columna -el",
          " tipo inferido, los formatos de fecha y su estado-, que condiciona",
          " este diagn\u00f3stico, no es lo mismo en los dos perfiles."
        ),
        evidencia = evidencia
      )
    }
    if (sa != sb && as.character(hallazgos_b$tipo_hallazgo[[indice_b]]) %in%
        .TIPOS_HALLAZGO_DOMINIO &&
        "ok" %in% c(sa, sb)) {
      # El mismo valor fuera del dominio se lee por filas (`sospechoso`) o por
      # columna (`ok`) segun cuanto de la columna quede afuera. Pasar de una
      # lectura a la otra no es mejorar ni resolver: la columna cruzo el
      # tope de una minoria de valores sueltos, y eso es un cambio de los datos.
      columna <- hallazgos_b$columna[[indice_b]]
      publicar(
        columna,
        "severidad_hallazgo", "modificado", "sospechoso", sa, sb,
        descripcion = paste(
          "Cambi\u00f3 la lectura de un hallazgo de dominio: de valores",
          "sueltos a la columna entera, o al rev\u00e9s. La proporci\u00f3n de",
          "valores afuera cruz\u00f3 lo que una minor\u00eda explica."
        ),
        evidencia = hallazgos_b$evidencia[[indice_b]]
      )
    } else if (sa != sb) {
      columna <- hallazgos_b$columna[[indice_b]]
      publicar(
      columna,
        "severidad_hallazgo",
        if (match(sb, c("ok", "sospechoso", "error")) >
            match(sa, c("ok", "sospechoso", "error"))) "agravado" else "atenuado",
        sb, sa, sb,
        descripcion = "Cambi\u00f3 la severidad de un hallazgo persistente.",
        evidencia = hallazgos_b$tipo_hallazgo[[indice_b]]
      )
    } else if (!sin_deriva_global &&
               identical(hallazgos_a$unidad_conteo[[indice_a]], "fila") &&
               identical(hallazgos_b$unidad_conteo[[indice_b]], "fila") &&
               !as.character(hallazgos_b$tipo_hallazgo[[indice_b]]) %in%
                 .TIPOS_HALLAZGO_SIN_CONTEO_DERIVA &&
               !(as.character(hallazgos_b$tipo_hallazgo[[indice_b]]) %in%
                   .TIPOS_HALLAZGO_DE_LA_FECHA_DERIVA &&
                 !identical(fecha_anterior, fecha_actual)) &&
               !.universo_del_conteo_cambio_deriva(
                 hallazgos_b$columna[[indice_b]], mapa_a, mapa_b,
                 columnas_resolucion_distinta,
                 unique(c(columnas_faltantes_distintos, columnas_tocadas)),
                 as.character(hallazgos_b$tipo_hallazgo[[indice_b]])
               )) {
      # Con la misma severidad el hallazgo sigue, pero puede afectar a muchas
      # mas filas: de 1 de 100 a 2 de 100 es ruido, de 50 % a 60 % de 10.000 no.
      conteo <- .cambio_conteo_hallazgo_deriva(
        hallazgos_a$n_afectados[[indice_a]], hallazgos_a$n_evaluados[[indice_a]],
        hallazgos_b$n_afectados[[indice_b]], hallazgos_b$n_evaluados[[indice_b]],
        umbral_cambio, umbral_error
      )
      if (!is.null(conteo)) {
        publicar(
          hallazgos_b$columna[[indice_b]], "conteo_hallazgo", conteo$cambio,
          conteo$severidad, conteo$anterior, conteo$actual, delta = conteo$delta,
          descripcion = paste(
            "Cambi\u00f3 la proporci\u00f3n de filas que alcanza un hallazgo",
            "persistente, con la misma severidad."
          ),
          evidencia = paste0(
            hallazgos_b$tipo_hallazgo[[indice_b]], ": ", conteo$evidencia
          )
        )
      }
    }
  }
  invisible(NULL)
}

# Severidad `ok` para los hallazgos sobre marcas, poda de lo que la muestra no
# puede afirmar y armado del objeto `deriva_perfil`.
.comparar_final_deriva <- function(
    anterior, actual, mapa_a, mapa_b, capa_tabla, muestra_no_comparable,
    marcas_a, marcas_b, campos_protegidos, cambios, bajables = NULL,
    sin_confirmar = NULL, sin_atribuir = NULL,
    lecturas = list(a = NULL, b = NULL),
    compuertas = list(de_muestra = character(), distinta = character()),
    politicas = list()) {
  # Lo que decide una politica de ausencia que cambio y alcanza celdas: los
  # aspectos de las columnas alcanzadas que leen sus valores no se afirman. La
  # fila queda con sus dos valores y su severidad, como las demas que no se
  # afirman.
  cambios <- .juntar_frenos_lectura_ausencia_deriva(
    .frenar_aspectos_por_politica_deriva(cambios, politicas)
  )
  # Un hallazgo sobre una marca del plan no describe los datos: el `NA` de
  # `.grupo_duplicado` es "la fila no esta en ningun grupo", y despues de
  # `aplicar()` la deriva publicaba sus "faltantes" como hallazgo aparecido con
  # severidad `error`. Es el mismo motivo por el que el plan no propone acciones
  # sobre las marcas. La fila queda, con severidad `ok`. Solo la de una columna
  # que es marca `coincide` en cada entrega donde esta
  # (`bajables`, de `.comparar_estructura_deriva()`): editada a constante, la
  # marca publicaba su hallazgo nuevo `ok` como si fuera la de `aplicar()`, y una
  # marca en una sola de dos entregas tapaba el `error` de la otra.
  marcas <- if (is.null(bajables)) {
    c(
      mapa_a$original[match(marcas_a, mapa_a$clave)],
      mapa_b$original[match(marcas_b, mapa_b$clave)]
    )
  } else as.character(bajables)
  if (length(marcas) && length(cambios)) {
    claves_marca <- .nombres_para_operar(marcas)
    cambios <- lapply(cambios, function(x) {
      if (x$aspecto[[1L]] %in% c("hallazgo", "severidad_hallazgo") &&
          !is.na(x$columna[[1L]]) &&
          .nombres_para_operar(as.character(x$columna[[1L]])) %in% claves_marca) {
        x$severidad <- "ok"
        x$descripcion <- paste(
          x$descripcion, "La columna es una marca que agrega el plan de",
          "limpieza, no un dato de la entrega."
        )
      }
      x
    })
  }
  # La fila de una marca sin huella conserva la severidad que le dio el perfil
  # de su entrega, y lo dice: sin la razon, quien limpio con una version
  # anterior ve una alarma sobre su marca y no sabe de donde sale. La razon
  # depende de donde sale la severidad de la fila:
  # - un hallazgo `aparecido` y un cambio de severidad (`agravado`, `atenuado`)
  #   llevan la que el perfil de la entrega actual le dio al hallazgo. Tambien
  #   las dos filas que la regla de la lectura deja sin afirmar con esa misma
  #   severidad: el hallazgo que solo trae el perfil nuevo y el cambio de
  #   severidad de uno que sigue. Estan en el perfil nuevo, con esa severidad;
  # - las demas filas (`resuelto`, `no_evaluado`, `no_comparable`,
  #   `modificado`) las gradua la comparacion: decir que "se compara como lo
  #   publico perfilar()" mandaba a buscar en el perfil nuevo un hallazgo que
  #   no esta. Medido: una marca de texto pasada a numero publicaba
  #   `no_evaluado` `sospechoso` con esa frase, y el perfil no decia nada de
  #   la columna.
  # - con el nombre repetido en la tabla no se sabe de cual columna es.
  if ((length(sin_confirmar) || length(sin_atribuir)) && length(cambios)) {
    claves_sin_confirmar <- .nombres_para_operar(as.character(sin_confirmar))
    claves_sin_atribuir <- .nombres_para_operar(as.character(sin_atribuir))
    sin_huella <- paste(
      "La columna figura como marca de `aplicar()` en un registro sin huella,",
      "que no permite confirmarla:"
    )
    razon_perfil <- paste(
      sin_huella, "el hallazgo se compara como lo public\u00f3 `perfilar()`,",
      "igual que el de cualquier columna."
    )
    razon_comparacion <- paste(
      sin_huella, "la fila se compara como la de cualquier columna, y su",
      "severidad es la que le da la comparaci\u00f3n, no una que publique",
      "`perfilar()`."
    )
    razon_repetida <- paste(
      "La columna figura como marca de `aplicar()` en un registro sin huella",
      "y su nombre se repite en la tabla: un hallazgo solo trae el nombre,",
      "as\u00ed que no se sabe de cu\u00e1l de las columnas es. Se compara como",
      "el de cualquier columna."
    )
    cambios <- lapply(cambios, function(x) {
      aspecto <- as.character(x$aspecto[[1L]])
      if (!aspecto %in% c("hallazgo", "severidad_hallazgo") ||
          is.na(x$columna[[1L]])) {
        return(x)
      }
      clave <- .nombres_para_operar(as.character(x$columna[[1L]]))
      cambio <- as.character(x$cambio[[1L]])
      de_la_lectura <- cambio == "no_comparable" && (
        (aspecto == "hallazgo" && is.na(x$valor_anterior[[1L]]) &&
           !is.na(x$valor_actual[[1L]])) ||
          (aspecto == "severidad_hallazgo" &&
             identical(as.character(x$severidad[[1L]]),
                       as.character(x$valor_actual[[1L]])))
      )
      del_perfil <- de_la_lectura ||
        (aspecto == "hallazgo" && cambio == "aparecido") ||
        (aspecto == "severidad_hallazgo" && cambio %in% c("agravado", "atenuado"))
      razon <- if (clave %in% claves_sin_atribuir) {
        razon_repetida
      } else if (clave %in% claves_sin_confirmar) {
        if (del_perfil) razon_perfil else razon_comparacion
      } else NULL
      if (!is.null(razon)) x$descripcion <- paste(x$descripcion, razon)
      x
    })
  }

  if (muestra_no_comparable && length(cambios)) {
    # La fila `muestra` y los cambios estructurales/configuraciones siguen
    # siendo observables. Lo que depende de los valores vistos queda declarado
    # en vez de presentarse como una deriva de la tabla fuente.
    # El tipo inferido tambien: lo mide la muestra, y la ayuda lo dice. Medido:
    # dos muestras de la misma tabla en otro orden daban `tipo_inferido entero
    # -> texto / error`.
    aspectos_no_comparables <- c(
      "tipo_inferido", "cardinalidad", "alcance_resumen", "rango", "patron",
      "vocabulario", "hallazgo", "severidad_hallazgo", "conteo_hallazgo",
      "deriva_media", "deriva_dispersion", "deriva_categorias"
    )
    # Lo que salio del resumen SQL o de un perfil de tabla entera queda: no
    # describe la muestra.
    cambios <- cambios[!vapply(
      cambios, function(x) {
        x$aspecto[[1L]] %in% aspectos_no_comparables &&
          "muestra" %in% c(x$universo_anterior[[1L]], x$universo_actual[[1L]])
      },
      logical(1L)
    )]
  }

  # Dos perfiles en memoria y alguno leyo una muestra. Nada se quita: lo que un
  # perfil calcula sobre la muestra sigue la misma regla de visibilidad que los
  # hallazgos, y lo que no se puede afirmar queda `no_comparable` con sus dos
  # valores y la severidad que tenia. Tambien con los dos universos que tenia:
  # que no se afirme el cambio no quita de que filas salio cada lado, y en un
  # patron o en un tipo inferido que salieron de la muestra es justo eso lo
  # que explica la fila.
  # * Un patron que esta en un solo perfil: los patrones se buscan en las filas
  #   leidas, asi que desaparecio solo si la lectura nueva cubre su tabla, y
  #   aparecio solo si la anterior cubria la suya. Vale con cualquier cantidad
  #   de filas leidas: dos muestras del mismo tamanio no son las mismas filas
  #   cuando la tabla cambio. Una fila vieja sale de la muestra desplazada por
  #   una nueva, y entra cuando otras filas cambian o se van. Medido: dos
  #   tablas de 120.000 filas leidas de a 100.000, con un formato en el 16,7 %
  #   de la vieja -fuera de su muestra- y en el 20,8 % de la nueva, lo
  #   publicaban `aparecido / error`. La proporcion de un patron que esta en
  #   los dos se compara como siempre.
  # * El tipo inferido de una columna de texto sale de la muestra: su cambio no
  #   se afirma. El de una columna que no es de texto sale de su clase, sobre
  #   la columna entera, y se compara como siempre.
  # * Con la compuerta distinta (`.compuertas_deriva()`), las cifras de esa
  #   columna que la compuerta condiciona -el rango, el alcance del resumen,
  #   la media y la dispersion, y la proporcion de faltantes, que suma los
  #   disfrazados- tampoco se afirman. Medido leyendo la misma tabla entera y
  #   con una muestra de otra compuerta: esos son los campos que cambian; los
  #   distintos y el vocabulario no.
  if (!is.null(lecturas$a) && !is.null(lecturas$b) && length(cambios) &&
      (!lecturas$a$cubre || !lecturas$b$cubre)) {
    leyo <- function(lectura, nombre) {
      paste0(
        "la lectura ", nombre, " ley\u00f3 ",
        .texto_numero_deriva(lectura$filas), " de las ",
        .texto_numero_deriva(lectura$total), " filas de su tabla"
      )
    }
    # La fila conserva la severidad que tendria afirmada. Tambien la del
    # patron que falta: bajarla a `sospechoso` callaba un `error` verdadero.
    # Medido: una columna que cambio de formato en todas sus filas, leida de a
    # 100.000 de 120.000, publicaba `desaparecido / error` y pasaba a
    # `no_comparable / sospechoso`. Informar de mas cuesta menos que callar, y
    # la descripcion ya dice por que no se afirma.
    sin_afirmar <- function(x, descripcion) {
      x$cambio <- "no_comparable"
      x$descripcion <- descripcion
      x
    }
    de_compuerta <- c(
      "rango", "alcance_resumen", "deriva_media", "deriva_dispersion",
      "faltantes"
    )
    cambios <- lapply(cambios, function(x) {
      aspecto <- x$aspecto[[1L]]
      if (identical(x$cambio[[1L]], "no_comparable")) return(x)
      if (identical(aspecto, "patron")) {
        solo_nuevo <- is.na(x$valor_anterior[[1L]]) && !is.na(x$valor_actual[[1L]])
        solo_viejo <- !is.na(x$valor_anterior[[1L]]) && is.na(x$valor_actual[[1L]])
        if (solo_nuevo && !lecturas$a$cubre) {
          return(sin_afirmar(x, paste0(
            "El perfil nuevo trae un patr\u00f3n que el anterior no tiene, pero",
            " no se afirma que apareci\u00f3: ", leyo(lecturas$a, "anterior"),
            " y los patrones se buscan en las filas le\u00eddas."
          )))
        }
        if (solo_viejo && !lecturas$b$cubre) {
          return(sin_afirmar(x, paste0(
            "Un patr\u00f3n del perfil anterior no est\u00e1 en el nuevo, pero no",
            " se afirma que desapareci\u00f3: ", leyo(lecturas$b, "nueva"),
            " y los patrones se buscan en las filas le\u00eddas."
          )))
        }
        return(x)
      }
      if (identical(aspecto, "tipo_inferido") &&
          .columna_entre_deriva(x$columna, compuertas$de_muestra)) {
        return(sin_afirmar(x, paste0(
          "El tipo inferido de la columna no es el mismo en los dos perfiles,",
          " pero no se afirma que cambi\u00f3: el tipo de esta columna se",
          " infiere de sus valores, sobre las filas le\u00eddas, y ",
          if (!lecturas$a$cubre) leyo(lecturas$a, "anterior") else {
            leyo(lecturas$b, "nueva")
          }, "."
        )))
      }
      if (aspecto %in% de_compuerta &&
          .columna_entre_deriva(x$columna, compuertas$distinta)) {
        return(sin_afirmar(x, paste0(
          "No se afirma el cambio: lo que el perfil decide sobre la muestra",
          " para esta columna -el tipo inferido, los formatos de fecha y su",
          " estado-, que condiciona esta cifra, no es lo mismo en los dos",
          " perfiles."
        )))
      }
      x
    })
  }

  if (capa_tabla) {
    campos_protegidos <- campos_protegidos[
      !duplicated(campos_protegidos), , drop = FALSE
    ]
  }
  rownames(campos_protegidos) <- NULL
  if (!length(cambios)) {
    resultado <- .deriva_perfil_vacia()
    attr(resultado, "campos_protegidos") <- campos_protegidos
    return(resultado)
  }
  resultado <- do.call(rbind, cambios)
  resultado$severidad <- factor(
    resultado$severidad, levels = c("ok", "sospechoso", "error"),
    ordered = TRUE
  )
  rownames(resultado) <- NULL
  # Una comparacion de perfiles armados SIN proteccion publica sus valores -los
  # rangos de una cedula-; queda escrito para que `reportar()` no la publique en
  # claro dentro de un informe que protege.
  sin_proteger <- unique(c(
    if (is.list(anterior$meta) && isFALSE(anterior$meta$proteger_datos_personales)) {
      .columnas_personales_protegidas(anterior)
    },
    if (is.list(actual$meta) && isFALSE(actual$meta$proteger_datos_personales)) {
      .columnas_personales_protegidas(actual)
    }
  ))
  if (length(sin_proteger)) {
    attr(resultado, "datos_personales_sin_proteger") <- sin_proteger
  }
  attr(resultado, "campos_protegidos") <- campos_protegidos
  class(resultado) <- c("deriva_perfil", "data.frame")
  resultado
}

# Registro fijo de los campos que el comparador puede interpretar. La clase
# almacenada de una columna no decide el eje: memoria y DBI publican algunos
# conteos con clases distintas, y el mismo campo debe conservar la misma regla.
# Si aparece una métrica nueva, se agrega explícitamente acá antes de compararla.
# La fecha de la corrida de un perfil o de un `perfil_dbi`, en segundos; `NULL`
# si el objeto no la dice (un frame suelto, un resumen sin fecha sellada).
.fecha_corrida_equivalencia <- function(x) {
  fecha <- if (inherits(x, "perfil_dbi")) {
    x$resumen_tabla$meta$fecha_hora
  } else if (inherits(x, "perfil")) {
    x$meta$fecha_hora
  } else NULL
  if (is.null(fecha) || length(fecha) != 1L) return(NULL)
  valor <- suppressWarnings(as.numeric(fecha))
  if (is.na(valor)) NULL else valor
}

.registro_campos_equivalencia <- function() {
  list(
    flotante = c("media", "mediana", "desvio", "longitud_media"),
    exacto = c(
      "proporcion_tipo_inferido", "n_filas_analizadas_tipo", "n",
      "n_validos",
      "n_aplicables", "n_no_aplica", "n_aplicabilidad_indeterminada",
      "n_presentes_fuera_de_aplicabilidad", "n_faltantes",
      "prop_faltantes", "n_faltantes_disfrazados",
      "n_faltantes_disfrazados_textuales", "n_faltantes_disfrazados_numericos",
      "prop_faltantes_disfrazados", "n_faltantes_totales",
      "prop_faltantes_totales", "n_distintos", "tasa_distintos",
      "secuencia_entera_densa", "densidad_secuencia_entera",
      "n_posiciones_secuencia_entera", "n_huecos_secuencia_entera",
      "hueco_maximo_secuencia_entera", "salto_de_escala_secuencia_entera",
      "moda_sobresale_secuencia_entera",
      "umbral_densidad_secuencia_entera", "min_distintos_secuencia_entera",
      "frecuencia_moda", "longitud_minima", "longitud_maxima",
      "minimo", "maximo", "minimo_exacto", "maximo_exacto",
      "n_fechas_resumidas", "n_fechas_excluidas_granularidad",
      "n_valores_excluidos_resumen", "n_ceros",
      "n_negativos", "n_outliers", "centinela_repeticiones",
      "densidad_sin_centinela", "n_nan", "n_infinito_positivo",
      "n_infinito_negativo", "n_filas_fecha_civil_distinta_utc", "n_blancos",
      "n_espacios_borde", "n_variantes_mayusculas", "n_variantes_unicode",
      "n_codificacion_rota", "n_codificacion_reparable",
      "n_codificacion_reparable_parcialmente", "n_codificacion_irreparable",
      "n_codificacion_no_se_pudo", "n_codificacion_invalida",
      "n_controles_invisibles", "n_invisibles_eliminables",
      "n_espacios_invisibles", "n_invisibles_significativos",
      "n_entidades_html", "n_separadores_en_campo", "n_numeros_texto",
      "proporcion_numeros_texto",
      # El resumen de fechas (`resumen_fechas = TRUE`): las mismas cuentas en
      # memoria y en el motor.
      "n_fechas_centinela", "n_fechas_centinela_declaradas",
      "n_fechas_fin_abierto", "n_fechas_futuras"
    ),
    fecha = c(
      "minimo_fecha", "maximo_fecha", "media_fecha", "mediana_fecha",
      "ultimo_dato_fecha"
    ),
    valor = c("moda", "centinela_valor", "lectura_fechas_centinela",
              "lectura_fechas_futuras")
  )
}

.campos_magnitud_equivalencia <- function(registro) {
  # Estos son los campos cuyo numero representa una magnitud de la columna.
  # Los conteos y proporciones quedan fuera: que la columna haya pasado de
  # fecha a numero no cambia la unidad de contar filas o valores distintos.
  unique(intersect(
    c(registro$flotante, "minimo", "maximo", "centinela_valor"),
    unlist(registro, use.names = FALSE)
  ))
}

.tipo_declarado_equivalencia <- function(columnas, indice) {
  # Los guardas de tipo consultan `.tipo_columna_equivalencia()`, que prefiere
  # el tipo *inferido*. Si el texto contiene numeros o fechas, esa inferencia
  # borra justo la diferencia de almacenamiento que el guarda existe para ver.
  # Aca se lee el tipo declarado, el unico que dice como estan guardados los
  # valores. Devuelve NA cuando el vocabulario no es el de memoria -- un tipo
  # SQL, una clase `sfc` -- y entonces ningun guarda de almacenamiento afirma
  # nada. El vocabulario es el que produce `.tipo_declarado()`, y vive aca una
  # sola vez para que los dos clasificadores de abajo no puedan divergir.
  if (!"tipo_declarado" %in% names(columnas)) return(NA_character_)
  valor <- as.character(columnas[["tipo_declarado"]][[indice]])
  if (length(valor) != 1L || is.na(valor) || !nzchar(trimws(valor))) {
    return(NA_character_)
  }
  tipo <- .minusculas_ascii(trimws(valor))
  conocidos <- c(
    "texto", "factor", "factor-ordenado", "doble", "entero", "logico",
    "fecha", "fecha-hora", "integer64", "lista", "matriz"
  )
  if (!tipo %in% conocidos) return(NA_character_)
  tipo
}

.nombre_tipo_motivo <- function(declarado, inferido) {
  # El motivo describe un cambio de TIPO, y quien lo lee entiende el tipo
  # declarado. `.tipo_columna_equivalencia()` devuelve el INFERIDO, asi que un
  # texto de "1","2","3" se nombraba `entero`: la pareja texto contra doble se
  # publicaba como `tipo_cambiado:entero_vs_doble`, donde ningun lado es entero.
  # Se prefiere el declarado y se cae al inferido solo cuando no se conoce -por
  # ejemplo con un tipo SQL-, que es mejor que no decir nada.
  if (!is.na(declarado)) return(declarado)
  if (!is.na(inferido)) return(inferido)
  "desconocido"
}

.almacenamiento_caracter_equivalencia <- function(columnas, indice) {
  tipo <- .tipo_declarado_equivalencia(columnas, indice)
  if (is.na(tipo)) return(NA)
  tipo %in% c("texto", "factor", "factor-ordenado")
}

.almacenamiento_con_zona_equivalencia <- function(columnas, indice) {
  # Solo `fecha-hora` lleva zona horaria. `fecha` no la tiene, y una fecha
  # escrita como texto tampoco: por eso el desfasaje se pierde al guardarla.
  tipo <- .tipo_declarado_equivalencia(columnas, indice)
  if (is.na(tipo)) return(NA)
  identical(tipo, "fecha-hora")
}

.campos_representacion_equivalencia <- function(registro) {
  # Estos son los campos cuyo numero se calcula sobre la *representacion* de
  # los valores y no sobre los valores. Cambian con solo cambiar el
  # almacenamiento, aunque el dato sea identico: medidos sobre pares del mismo
  # dato guardado de las dos formas -- doble, entero, fecha, logico, negativos,
  # notacion cientifica, factor y fecha-hora -- son los unicos que difieren
  # siempre. Los conteos de codificacion y de invisibles quedan fuera a
  # proposito: ahi una diferencia habla del dato, no de como se guarda.
  unique(intersect(
    c("longitud_minima", "longitud_maxima", "longitud_media",
      "n_variantes_unicode", "n_numeros_texto", "proporcion_numeros_texto"),
    unlist(registro, use.names = FALSE)
  ))
}

.campos_zona_horaria_equivalencia <- function(registro) {
  # Campos que solo puede medir un almacenamiento que lleva zona horaria. Del
  # otro lado no dan un valor distinto: no dan ninguno, porque no hay zona que
  # comparar contra UTC. Los extremos de fecha quedan FUERA a proposito: ahi la
  # diferencia es real -- al guardarse como texto la columna pierde la zona y
  # los instantes que denota son otros -- y es el hallazgo mas importante de
  # ese escenario.
  unique(intersect(
    c("n_filas_fecha_civil_distinta_utc", "fecha_civil_distinta_utc"),
    unlist(registro, use.names = FALSE)
  ))
}

.tipo_columna_equivalencia <- function(columnas, indice) {
  nombres <- c(
    "tipo_inferido", "clase_temporal", "tipo_temporal", "clase",
    "tipo_declarado"
  )
  nombres <- intersect(nombres, names(columnas))
  for (nombre in nombres) {
    valor <- as.character(columnas[[nombre]][[indice]])
    if (length(valor) == 1L && !is.na(valor) && nzchar(trimws(valor))) {
      return(.minusculas_ascii(trimws(valor)))
    }
  }
  NA_character_
}

.es_temporal_equivalencia <- function(columnas, indice) {
  tipo <- .tipo_columna_equivalencia(columnas, indice)
  # Sin tipo no se sabe, y no saber no es "no temporal". El frame de
  # `perfilar_dbi()` no publica ningun campo de tipo, y devolver FALSE ahi hacia
  # que el `xor` afirmara `tipo_cambiado:temporal_vs_no_temporal` sobre columnas
  # que el motor devolvia como `Date` y `POSIXct`. Es la regla de la guarda
  # hermana de texto, `.almacenamiento_caracter_equivalencia()`: ante lo
  # desconocido, NA.
  if (is.na(tipo)) return(NA)
  tipo %in% c(
    "fecha", "fecha-hora", "fecha_hora", "date", "datetime", "timestamp",
    "posixct", "posixlt", "temporal"
  ) || grepl("^(fecha|date|datetime|timestamp|posix)", tipo)
}

.campos_protegidos_equivalencia_vacios <- function() {
  data.frame(
    columna = character(), campo = character(), lado = character(),
    stringsAsFactors = FALSE
  )
}

.detalle_proteccion_campo_equivalencia <- function(detalle, campo) {
  if (length(detalle) != 1L || is.na(detalle) || !nzchar(detalle)) {
    return(FALSE)
  }
  if (identical(campo, "moda") && grepl("moda", detalle, fixed = TRUE, useBytes = TRUE)) {
    return(TRUE)
  }
  if (campo %in% c("media", "media_fecha") &&
      grepl("momentos", detalle, fixed = TRUE, useBytes = TRUE)) {
    return(TRUE)
  }
  campos_orden <- c(
    "minimo", "maximo", "mediana", "minimo_exacto", "maximo_exacto",
    "minimo_fecha", "maximo_fecha", "mediana_fecha", "centinela_valor",
    "n_posiciones_secuencia_entera", "n_huecos_secuencia_entera",
    "hueco_maximo_secuencia_entera", "densidad_secuencia_entera",
    "densidad_sin_centinela"
  )
  campo %in% campos_orden && grepl("orden", detalle, fixed = TRUE, useBytes = TRUE)
}

.campo_protegido_equivalencia <- function(columnas, campo, indice) {
  protegido <- if ("dato_personal_protegido" %in% names(columnas)) {
    isTRUE(columnas$dato_personal_protegido[[indice]])
  } else {
    FALSE
  }
  valor <- .valor_equivalencia(columnas, campo, indice)
  if (protegido || (is.character(valor) && length(valor) == 1L &&
                    identical(valor, "[valor protegido]"))) {
    return(TRUE)
  }
  if (!.faltante_equivalencia(valor) ||
      !"detalle_proteccion_personal" %in% names(columnas)) {
    return(FALSE)
  }
  .detalle_proteccion_campo_equivalencia(
    columnas$detalle_proteccion_personal[[indice]], campo
  )
}

# El estado y el alcance de cada cifra de un lado, para la regla de
# `.motivo_cifras_sql_no_comparables()`. Un `perfil_dbi` los trae en
# `resumen_tabla$sql`; un perfil de memoria cuenta sobre sus filas, que son la
# tabla salvo que sea la muestra de una base. Un frame suelto no dice nada, y
# devuelve `NULL`: se compara como siempre.
.cifras_equivalencia <- function(x) {
  if (inherits(x, "perfil_dbi")) {
    resumen <- x$resumen_tabla
    muestra <- .identidad_muestra_equivalencia(x)
    # En `muestra_motor` todo el resumen sale de la muestra del motor, tambien
    # lo que no deja fila en `sql` -la mediana, el desvio y la moda que no se
    # pidieron como metricas se calculan sobre el spool-. Medido: dos muestras
    # de la misma tabla seguian dando cuatro `materialmente_distinto` por esas
    # cifras.
    de_muestra <- identical(as.character(resumen$meta$universo), "muestra_motor")
    return(function(columna, campo) {
      cifra <- .cifra_sql_dbi(resumen, columna, campo)
      if (is.na(cifra$estado) && de_muestra && campo %in% names(resumen$columnas)) {
        cifra$estado <- "observado_muestra"
        cifra$alcance <- "muestra"
      }
      cifra$muestra <- muestra
      if (is.na(cifra$estado)) NULL else cifra
    })
  }
  if (inherits(x, "perfil")) {
    alcance <- if (isTRUE(.informacion_muestra_deriva(x)$es_muestra)) {
      "muestra"
    } else "tabla_completa"
    muestra <- .identidad_muestra_equivalencia(x)
    return(function(columna, campo) {
      list(valor = NA, estado = "calculado", alcance = alcance, muestra = muestra)
    })
  }
  NULL
}

# Que muestra describen las cifras de un objeto, si el objeto lo declara: el
# `checksum` de la materializacion de `muestra_motor` -las mismas filas leidas-,
# o la consulta de una muestra reproducible -el mismo orden unico sobre la misma
# tabla-. `NA` si no lo declara: dos muestras sin identidad son independientes.
.identidad_muestra_equivalencia <- function(x) {
  texto <- function(v) {
    if (length(v) == 1L && !is.na(v) && nzchar(as.character(v))) as.character(v) else NA_character_
  }
  if (inherits(x, "perfil_dbi")) {
    muestreo <- x$resumen_tabla$meta$muestreo
    if (is.list(muestreo)) {
      identidad <- texto(muestreo$checksum)
      if (!is.na(identidad)) return(paste0("checksum:", identidad))
      if (isTRUE(muestreo$reproducible)) {
        return(texto(paste0("sql:", muestreo$sql)))
      }
    }
    return(NA_character_)
  }
  muestreo <- x$meta$origen_dbi$muestreo
  if (is.list(muestreo) && isTRUE(muestreo$reproducible)) {
    return(texto(paste0("sql:", muestreo$sql_muestra)))
  }
  NA_character_
}

.columnas_equivalencia <- function(x, nombre) {
  if (inherits(x, "perfil")) {
    columnas <- x$columnas
  } else if (inherits(x, "perfil_dbi")) {
    columnas <- x$resumen_tabla$columnas
  } else if (is.data.frame(x)) {
    columnas <- x
  } else {
    .detener(
      "`", nombre, "` debe ser un `perfil`, un `perfil_dbi` o un frame `columnas`.",
      call. = FALSE
    )
  }
  if (!is.data.frame(columnas) || !"columna" %in% names(columnas)) {
    .detener(
      "`", nombre, "` no contiene un frame `columnas` con el campo `columna`.",
      call. = FALSE
    )
  }
  nombres <- as.character(columnas$columna)
  if (anyNA(nombres) || anyDuplicated(.nombres_para_operar(nombres))) {
    .detener(
      "El frame `columnas` de `", nombre,
      "` debe tener nombres de columna presentes y sin duplicados.", call. = FALSE
    )
  }
  columnas
}

.valor_equivalencia <- function(columnas, campo, indice) {
  columnas[[campo]][[indice]]
}

# Si la columna esta declarada como fecha o instante, con el vocabulario de
# memoria o con el del motor (`DATE`, `timestamptz`). `NA` si el resumen no
# publica el tipo, como el de `perfilar_dbi()`.
.declarada_fecha_equivalencia <- function(columnas, indice) {
  if (!"tipo_declarado" %in% names(columnas)) return(NA)
  tipo <- as.character(columnas[["tipo_declarado"]][[indice]])
  if (length(tipo) != 1L || is.na(tipo)) return(NA)
  grepl("^(fecha|date|timestamp|smalldatetime)",
        .minusculas_ascii(trimws(tipo)), perl = TRUE)
}

# La moda infinita de una columna de fecha, con una sola escritura: el resumen
# del motor publica la celda (`infinity`) y lo leido en R es `Inf`. Solo si un
# lado dice que es una fecha y el otro no lo desmiente: `Inf` e `infinity` en una
# columna de texto son dos valores.
.infinito_fecha_equivalencia <- function(valor, es_fecha) {
  if (!isTRUE(es_fecha) || !is.character(valor) || length(valor) != 1L ||
      is.na(valor)) {
    return(valor)
  }
  leido <- .leer_instante_motor_dbi(sub(" UTC$", "", valor))$segundos
  if (is.infinite(leido)) as.character(leido) else valor
}

# La moda y el centinela pueden llegar como texto aunque la columna de origen
# sea numerica: el perfil conserva esos valores en una forma publicable. Para
# comparar hay que volver a leer solo los tipos numericos conocidos; una cadena
# de una columna de texto sigue siendo un valor de texto y no debe interpretarse
# como numero por accidente.
.valor_comparable_equivalencia <- function(columnas, campo, indice) {
  valor <- .valor_equivalencia(columnas, campo, indice)
  if (!campo %in% c("moda", "centinela_valor") ||
      !is.character(valor) || length(valor) != 1L || is.na(valor)) {
    return(valor)
  }
  tipo <- .tipo_declarado_equivalencia(columnas, indice)
  if (is.na(tipo) || !tipo %in% c("doble", "entero", "integer64")) {
    return(valor)
  }
  texto <- trimws(valor)
  if (!nzchar(texto) ||
      (grepl(",", texto, fixed = TRUE, useBytes = TRUE) &&
       grepl(".", texto, fixed = TRUE, useBytes = TRUE))) {
    return(valor)
  }
  if (identical(tipo, "integer64")) {
    if (!grepl("^[+-]?[0-9]+$", texto, perl = TRUE, useBytes = TRUE)) {
      return(valor)
    }
    negativo <- startsWith(texto, "-")
    digitos <- sub(
      "^0+(?=[0-9])", "", sub("^[+-]", "", texto), perl = TRUE
    )
    return(if (negativo && !identical(digitos, "0")) {
      paste0("-", digitos)
    } else digitos)
  }
  texto <- gsub(",", ".", texto, fixed = TRUE)
  numero <- suppressWarnings(as.numeric(texto))
  if (is.na(numero) && !is.na(valor)) valor else numero
}

.igualdad_equivalencia <- function(a, b) {
  resultado <- tryCatch(a == b, error = function(e) FALSE)
  isTRUE(resultado)
}

.faltante_equivalencia <- function(x) {
  resultado <- tryCatch(is.na(x), error = function(e) FALSE)
  isTRUE(resultado)
}

.infinito_equivalencia <- function(x) {
  if (length(x) != 1L || !is.numeric(x)) return(FALSE)
  isTRUE(is.infinite(x))
}

.comparar_valor_equivalencia <- function(a, b, tipo_eje, tolerancia) {
  if (length(a) != 1L || length(b) != 1L) {
    .detener(
      "Cada valor de un campo comparable debe ser escalar.", call. = FALSE
    )
  }
  faltante_a <- .faltante_equivalencia(a)
  faltante_b <- .faltante_equivalencia(b)
  if (faltante_a && faltante_b) {
    return(list(
      veredicto = "no_comparable",
      motivo = "sin_valor_medible_en_ambos",
      diferencia_normalizada = NA_real_
    ))
  }
  if (xor(faltante_a, faltante_b)) {
    return(list(
      veredicto = "no_comparable", motivo = "valor_medible_en_un_solo_lado",
      diferencia_normalizada = NA_real_
    ))
  }
  if (.infinito_equivalencia(a) || .infinito_equivalencia(b)) {
    igual <- .igualdad_equivalencia(a, b)
    return(list(
      veredicto = if (igual) "identico" else "materialmente_distinto",
      motivo = if (igual) "igualdad_exacta" else "infinito",
      diferencia_normalizada = NA_real_
    ))
  }

  igual <- .igualdad_equivalencia(a, b)
  if (tipo_eje != "flotante") {
    return(list(
      veredicto = if (igual) "identico" else "materialmente_distinto",
      motivo = if (igual) "igualdad_exacta" else paste0("eje_", tipo_eje),
      diferencia_normalizada = NA_real_
    ))
  }
  if (!is.numeric(a) || !is.numeric(b) ||
      !isTRUE(is.finite(a)) || !isTRUE(is.finite(b))) {
    .detener(
      "Los campos del eje `flotante` deben contener n\u00fameros finitos o faltantes.",
      call. = FALSE
    )
  }
  # La tolerancia es MIXTA -la misma que usa la deteccion de relaciones
  # aritmeticas-: la diferencia se divide por el mayor de 1, |a| y |b|. Por
  # debajo de magnitud 1 el divisor es 1 y la comparacion es ABSOLUTA, que es lo
  # correcto cerca de cero -dividir por casi nada convierte el ruido en un
  # cambio del 100%- y lo que hay que DECIR: una media de 0,001 que pasa a 0,4
  # queda dentro de una tolerancia de 0,5, y el veredicto `equivalente` viajaba
  # solo, con una columna llamada `diferencia_relativa` que ahi no era relativa.
  # Ahora la columna se llama por lo que es y el motivo declara la escala.
  escala <- pmax(1, abs(a), abs(b))
  escala_unidad <- isTRUE(escala == 1)
  diferencia_normalizada <- suppressWarnings(abs(a - b) / escala)
  if (igual) {
    return(list(
      veredicto = "identico", motivo = "igualdad_exacta",
      diferencia_normalizada = as.numeric(diferencia_normalizada)
    ))
  }
  # El veredicto sale de la MISMA cifra que se publica. Calculado como
  # `d <= tol * s` y publicado como `d / s`, en el borde la fila decia
  # `equivalente` al lado de una `diferencia_normalizada` mayor que la tolerancia
  # -y la aritmetica exacta confirma que estaba fuera-.
  dentro <- isTRUE(diferencia_normalizada <= tolerancia)
  motivo <- if (isTRUE(dentro)) "dentro_de_tolerancia" else "fuera_de_tolerancia"
  if (escala_unidad) motivo <- paste0(motivo, "_escala_unidad")
  list(
    veredicto = if (isTRUE(dentro)) "equivalente" else
      "materialmente_distinto",
    motivo = motivo,
    diferencia_normalizada = as.numeric(diferencia_normalizada)
  )
}

#' Comparar la equivalencia de dos resúmenes de perfiles
#'
#' Compara por intersección los campos registrados de dos perfiles y devuelve
#' una fila por cada par de columna y campo. Los campos que no tienen un eje
#' registrado no se comparan y quedan declarados en `campos_no_comparables`, y
#' lo mismo pasa con un campo registrado que uno de los dos lados no mide: se
#' declara ahi, con el motivo `campo_solo_en_anterior` o `campo_solo_en_actual`
#' en `detalle_campos_no_comparables` y una fila en `cobertura_diagnosticos`.
#' Los campos bajo protección tampoco se comparan: se declaran por columna,
#' campo y lado en `campos_protegidos`.
#'
#' Los campos del resumen de fechas (`resumen_fechas = TRUE` en [perfilar()] y
#' [perfilar_dbi()]) están registrados. Los que se cuentan contra la fecha de la
#' corrida —`n_fechas_futuras`, `lectura_fechas_futuras` y
#' `ultimo_dato_fecha`— sólo se comparan entre dos objetos con la misma fecha:
#' con fechas distintas se declaran con el motivo `fecha_de_corrida_distinta`.
#'
#' @param anterior,actual Un objeto `perfil` de [perfilar()], un objeto
#'   `perfil_dbi` de [perfilar_dbi()] o directamente un frame `columnas`.
#' @param tolerancia Número escalar no negativo y finito, declarado por quien
#'   llama. No tiene valor por omisión y se publica en cada fila.
#'
#'   **La tolerancia es mixta, no relativa.** La diferencia se divide por el
#'   mayor de `1`, `|anterior|` y `|actual|`, que es la misma regla que usa la
#'   detección de relaciones aritméticas: por debajo de magnitud 1 el divisor es
#'   1 y la comparación pasa a ser absoluta, porque dividir por casi cero
#'   convierte el ruido en un cambio del cien por ciento. Eso tiene una
#'   consecuencia que conviene tener presente: una media que pasa de `0,001` a
#'   `0,4` queda dentro de una tolerancia de `0,5`. Cuando la escala usada fue
#'   la unidad y no el valor, el `motivo` de esa fila lo dice
#'   (`dentro_de_tolerancia_escala_unidad`, `fuera_de_tolerancia_escala_unidad`)
#'   y la columna publicada se llama `diferencia_normalizada`, no «relativa».
#'
#' @return Un frame de clase `equivalencia_perfiles` con `columna`, `campo`,
#'   `valor_anterior`, `valor_actual`, `diferencia_normalizada`, `veredicto`,
#'   `motivo`, `tipo_eje` y `tolerancia`. `veredicto` es un factor ordenado con
#'   niveles `identico < equivalente < materialmente_distinto`. Los atributos
#'   `campos_no_comparables`, `detalle_campos_no_comparables`,
#'   `columnas_no_comparables`, `cobertura_diagnosticos`, `campos_protegidos`
#'   y `resumen` declaran, respectivamente, los campos omitidos, los motivos
#'   estructurales de esos campos, las columnas presentes en un solo lado o
#'   con tipos incompatibles, los diagnósticos que no se pudieron evaluar, los
#'   campos omitidos por protección y el conteo de cada veredicto.
#'   Un campo sin valor medible en ambos lados, o con valor en un solo lado,
#'   queda en la tabla con veredicto `no_comparable` y no suma como acuerdo.
#'   `campos_protegidos` es un data frame con las columnas `columna`, `campo` y
#'   `lado`; este último toma los valores `anterior` y `actual`.
#'
#' @details
#' El registro fijo asigna tolerancia sólo a `media`, `mediana`, `desvio` y
#' `longitud_media`. Los conteos, proporciones de conteos y extremos por
#' selección se comparan en el eje `exacto`; las fechas canónicas en `fecha` y
#' `moda` y `centinela_valor` en `valor`. Los ejes `exacto`, `fecha` y `valor`
#' son binarios por construcción.
#' En una columna numérica, `moda` y `centinela_valor` se comparan por el número
#' y no por cómo lo escribió cada sesión: la marca decimal de `options(OutDec)`
#' y la notación de `scipen` no cuentan como una diferencia.
#'
#' El comparador devuelve datos, no decisiones: no alimenta hallazgos,
#' severidades ni puntajes. La tolerancia es del llamador y jamás entra en una
#' regla del paquete; sólo se aplica al eje flotante finito y queda publicada
#' para que el llamador decida cómo usarla.
#'
#' Si una columna es temporal en exactamente uno de los perfiles, los campos
#' de magnitud numérica se omiten por el cambio de esquema y su motivo queda en
#' `detalle_campos_no_comparables` como
#' `tipo_cambiado:temporal_vs_no_temporal`. Así no se comparan duraciones en
#' segundos contra magnitudes numéricas sin unidad común. Cuando ambos lados
#' son temporales, `desvio` sí se compara en flotante porque ambas puertas lo
#' expresan en segundos.
#'
#' Si un lado es temporal y el otro **no publica su tipo** —el frame de
#' [perfilar_dbi()] no trae ningún campo de tipo—, no se afirma un cambio de
#' tipo: los mismos campos se omiten con el motivo
#' `tipo_desconocido:temporal_vs_sin_tipo`, porque tampoco se puede garantizar
#' una unidad común. Una fecha guardada como número en el motor tiene su
#' `desvio` en días de ese lado y en segundos del otro, y compararlos
#' publicaría como diferencia del dato una diferencia de unidad.
#'
#' Si una columna guarda caracteres en exactamente uno de los perfiles, los
#' campos calculados sobre la representación —longitudes, variantes unicode y
#' números escritos como texto— se omiten y su motivo queda en
#' `detalle_campos_no_comparables` como `tipo_cambiado:texto_vs_no_texto`. Esos
#' campos cambian con sólo cambiar el almacenamiento, aunque el dato sea el
#' mismo, de modo que compararlos publicaría el síntoma y callaría la causa.
#' `factor` cuenta como almacenamiento de caracteres. Este guarda lee el tipo
#' *declarado* y no el inferido: si el texto contiene números o fechas, la
#' inferencia borra justo la diferencia que hay que ver. Cuando el tipo
#' declarado viene de un vocabulario ajeno al de memoria —un tipo SQL, por
#' ejemplo— no se afirma nada y la comparación sigue como siempre.
#'
#' Por la misma razón, si una columna lleva zona horaria en exactamente uno de
#' los perfiles, los campos que sólo ese almacenamiento puede medir se omiten
#' con el motivo `tipo_cambiado:con_zona_vs_sin_zona`. Del otro lado no dan un
#' valor distinto: no dan ninguno, porque no hay zona que comparar contra UTC.
#' Los extremos de fecha **sí** se siguen comparando: al guardarse como texto
#' la columna pierde la zona y los instantes que denota son realmente otros,
#' que es lo más importante que hay para informar en ese caso.
#'
#' Si uno de los lados es un objeto de [perfilar_dbi()], cada cifra de su
#' resumen SQL lleva un estado y un alcance (`resumen_tabla$sql`), y una cifra
#' que no se puede comparar con la del otro lado no se compara: queda en la
#' tabla con veredicto `no_comparable`. El motivo es
#' `estado_sql:<anterior>_vs_<actual>` si alguna no tiene valor —el presupuesto
#' de consultas agotado la deja `no_disponible`— o se midió de otro modo
#' —`calculado` contra `estimado_motor`—, y
#' `universo_distinto:<anterior>_vs_<actual>` si se midieron sobre filas
#' distintas: la misma tabla en `universo = "tabla_completa"` y en
#' `"muestra_motor"` cuenta 3000 filas en `n` y 400 en `n_validos`, y esa
#' diferencia no es del dato. Un perfil en memoria cuenta sobre la tabla entera,
#' salvo que sea la muestra de una base. Dos cifras medidas igual —también dos
#' estimaciones del mismo motor— se comparan como siempre, salvo que sean de
#' muestras: dos muestras independientes —dos `muestra_motor` de la misma tabla,
#' o la muestra de una base contra otra— no describen las mismas filas, y salen
#' `no_comparable` con el motivo `universo_distinto:muestras_independientes`,
#' salvo que los dos objetos declaren la misma muestra (el mismo `checksum` de
#' la materialización, o la misma consulta de una muestra reproducible). La que
#' la protección omitió se declara en `campos_protegidos`. Entre perfiles en
#' memoria o frames `columnas` no hay estado que leer y nada de esto se aplica.
#'
#' @name comparar_equivalencia
#' @usage comparar_equivalencia(anterior, actual, tolerancia)
#' @export
#' @seealso [comparar_perfiles()], [perfilar()], [perfilar_dbi()]
#'
#' @examples
#' anterior <- data.frame(
#'   columna = "monto", media = 10, minimo = 1, moda = "a",
#'   stringsAsFactors = FALSE
#' )
#' actual <- data.frame(
#'   columna = "monto", media = 10.00000000001, minimo = 2, moda = "b",
#'   stringsAsFactors = FALSE
#' )
#' comparar_equivalencia(anterior, actual, tolerancia = 1e-9)
comparar_equivalencia <- function(anterior, actual, tolerancia) {
  if (!is.numeric(tolerancia) || length(tolerancia) != 1L ||
      is.na(tolerancia) || !is.finite(tolerancia) || tolerancia < 0) {
    .detener(
      "`tolerancia` debe ser un escalar num\u00e9rico finito, sin NA y mayor o igual a 0.",
      call. = FALSE
    )
  }
  tolerancia <- as.numeric(tolerancia)
  # Solo cuando entra un objeto de una base: entre dos perfiles de memoria o dos
  # frames no hay estado que leer, y la comparacion es la de siempre.
  regla_sql <- inherits(anterior, "perfil_dbi") || inherits(actual, "perfil_dbi")
  cifras_anterior <- if (regla_sql) .cifras_equivalencia(anterior)
  cifras_actual <- if (regla_sql) .cifras_equivalencia(actual)
  # Lo que se cuenta contra la fecha de la corrida solo se compara entre dos
  # corridas con la misma fecha: con los mismos datos cambia porque paso el
  # tiempo. Un frame suelto no la dice, y se compara como siempre.
  fecha_anterior <- .fecha_corrida_equivalencia(anterior)
  fecha_actual <- .fecha_corrida_equivalencia(actual)
  anterior <- .columnas_equivalencia(anterior, "anterior")
  actual <- .columnas_equivalencia(actual, "actual")
  mapa_anterior <- data.frame(
    clave = .nombres_unicos(.nombres_para_operar(anterior$columna)),
    original = as.character(anterior$columna),
    stringsAsFactors = FALSE
  )
  mapa_actual <- data.frame(
    clave = .nombres_unicos(.nombres_para_operar(actual$columna)),
    original = as.character(actual$columna),
    stringsAsFactors = FALSE
  )
  registro <- .registro_campos_equivalencia()
  campos_registrados <- unlist(registro, use.names = FALSE)
  campos_presentes <- unique(c(names(anterior), names(actual)))
  campos_no_comparables <- setdiff(
    setdiff(campos_presentes, "columna"), campos_registrados
  )
  campos <- intersect(
    setdiff(names(anterior), "columna"), setdiff(names(actual), "columna")
  )
  campos <- campos[campos %in% campos_registrados]
  fechas_distintas <- !is.null(fecha_anterior) && !is.null(fecha_actual) &&
    !identical(fecha_anterior, fecha_actual)
  de_la_fecha <- if (fechas_distintas) {
    intersect(campos, .CAMPOS_RESUMEN_FECHAS_DE_LA_FECHA)
  } else character()
  columnas <- intersect(mapa_anterior$clave, mapa_actual$clave)
  campos_magnitud <- .campos_magnitud_equivalencia(registro)
  campos_representacion <- .campos_representacion_equivalencia(registro)
  campos_zona <- .campos_zona_horaria_equivalencia(registro)
  columnas_no_comparables <- data.frame(
    columna = character(), lado = character(), motivo = character(),
    stringsAsFactors = FALSE
  )
  detalle_campos_no_comparables <- data.frame(
    columna = character(), campo = character(), motivo = character(),
    stringsAsFactors = FALSE
  )
  if (length(de_la_fecha)) {
    campos <- setdiff(campos, de_la_fecha)
    campos_no_comparables <- unique(c(campos_no_comparables, de_la_fecha))
    detalle_campos_no_comparables <- data.frame(
      columna = NA_character_, campo = de_la_fecha,
      motivo = "fecha_de_corrida_distinta", stringsAsFactors = FALSE
    )
  }
  cobertura_diagnosticos <- .cobertura_diagnosticos_vacia()
  registrar_no_comparable <- function(columna, lado, motivo, campo = NA_character_) {
    columnas_no_comparables <<- rbind(
      columnas_no_comparables,
      data.frame(columna = columna, lado = lado, motivo = motivo,
                 stringsAsFactors = FALSE)
    )
    detalle_campos_no_comparables <<- rbind(
      detalle_campos_no_comparables,
      data.frame(columna = columna, campo = campo, motivo = motivo,
                 stringsAsFactors = FALSE)
    )
    cobertura_diagnosticos <<- rbind(
      cobertura_diagnosticos,
      .nuevo_diagnostico_no_evaluado(
        "comparar_equivalencia", columna,
        paste0("no_comparable: ", motivo),
        "Asegurar que la columna exista en ambas corridas y conserve un tipo comparable."
      )
    )
  }
  solo_anterior <- setdiff(mapa_anterior$clave, mapa_actual$clave)
  solo_actual <- setdiff(mapa_actual$clave, mapa_anterior$clave)
  for (clave in solo_anterior) {
    columna <- mapa_anterior$original[match(clave, mapa_anterior$clave)]
    registrar_no_comparable(
      columna, "anterior", "columna_solo_en_anterior"
    )
  }
  for (clave in solo_actual) {
    columna <- mapa_actual$original[match(clave, mapa_actual$clave)]
    registrar_no_comparable(
      columna, "actual", "columna_solo_en_actual"
    )
  }
  # Lo mismo que las dos vueltas de arriba hacen con una columna presente en un
  # solo lado, pero para un CAMPO. Un campo registrado que existe en un lado y no
  # en el otro se caia de las dos listas: no entraba en `campos` -que es la
  # interseccion- ni en `campos_no_comparables` -que solo recogia los campos sin
  # eje registrado-, asi que no aparecia en ninguna parte de la salida y el
  # `resumen` contaba el universo comparado como si fuera el universo entero.
  # Es el invariante central: el silencio se declara.
  declarar_campo_de_un_lado <- function(campo, lado) {
    campos_no_comparables <<- unique(c(campos_no_comparables, campo))
    motivo <- paste0("campo_solo_en_", lado)
    # `columna = NA_character_` porque no falta en una columna: falta en el
    # resumen entero, y atribuirselo a una columna seria inventar un alcance.
    detalle_campos_no_comparables <<- rbind(
      detalle_campos_no_comparables,
      data.frame(columna = NA_character_, campo = campo, motivo = motivo,
                 stringsAsFactors = FALSE)
    )
    cobertura_diagnosticos <<- rbind(
      cobertura_diagnosticos,
      .nuevo_diagnostico_no_evaluado(
        "comparar_equivalencia", NA_character_,
        paste0("no_comparable: ", motivo, ": ", campo),
        paste0(
          "Medir el campo '", campo, "' en las dos corridas para que se pueda ",
          "comparar."
        )
      )
    )
  }
  campos_solo_anterior <- setdiff(
    setdiff(names(anterior), "columna"), names(actual)
  )
  campos_solo_actual <- setdiff(
    setdiff(names(actual), "columna"), names(anterior)
  )
  for (campo in intersect(campos_solo_anterior, campos_registrados)) {
    declarar_campo_de_un_lado(campo, "anterior")
  }
  for (campo in intersect(campos_solo_actual, campos_registrados)) {
    declarar_campo_de_un_lado(campo, "actual")
  }
  campos_protegidos <- .campos_protegidos_equivalencia_vacios()
  niveles <- c(
    "identico", "equivalente", "materialmente_distinto", "no_comparable"
  )
  salida <- list()
  k <- 0L
  for (clave in columnas) {
    indice_a <- match(clave, mapa_anterior$clave)
    indice_b <- match(clave, mapa_actual$clave)
    columna <- mapa_anterior$original[[indice_a]]
    temporal_a <- .es_temporal_equivalencia(anterior, indice_a)
    temporal_b <- .es_temporal_equivalencia(actual, indice_b)
    # Solo con los dos tipos conocidos se puede afirmar que cambio. Con un lado
    # temporal y el otro sin tipo tampoco se puede garantizar una unidad comun,
    # y abstenerse del todo -comparar como siempre- publicaba como diferencia
    # del dato una diferencia de unidad: la misma columna `Date` guardada como
    # REAL en SQLite tiene `desvio` en dias del lado DBI y en segundos del lado
    # de memoria. Se omiten los mismos campos, con un motivo que no afirma un
    # cambio que nadie midio.
    temporal_cambiado <- !is.na(temporal_a) && !is.na(temporal_b) &&
      xor(temporal_a, temporal_b)
    temporal_sin_tipo <- (isTRUE(temporal_a) && is.na(temporal_b)) ||
      (is.na(temporal_a) && isTRUE(temporal_b))
    tipo_a <- .tipo_columna_equivalencia(anterior, indice_a)
    tipo_b <- .tipo_columna_equivalencia(actual, indice_b)
    declarado_a <- .tipo_declarado_equivalencia(anterior, indice_a)
    declarado_b <- .tipo_declarado_equivalencia(actual, indice_b)
    caracter_a <- .almacenamiento_caracter_equivalencia(anterior, indice_a)
    caracter_b <- .almacenamiento_caracter_equivalencia(actual, indice_b)
    caracter_cambiado <- !is.na(caracter_a) && !is.na(caracter_b) &&
      xor(caracter_a, caracter_b)
    zona_a <- .almacenamiento_con_zona_equivalencia(anterior, indice_a)
    zona_b <- .almacenamiento_con_zona_equivalencia(actual, indice_b)
    zona_cambiada <- !is.na(zona_a) && !is.na(zona_b) && xor(zona_a, zona_b)
    tipo_cambiado <- !is.na(tipo_a) && !is.na(tipo_b) &&
      !identical(tipo_a, tipo_b)
    for (campo in campos) {
      protegido_a <- .campo_protegido_equivalencia(anterior, campo, indice_a)
      protegido_b <- .campo_protegido_equivalencia(actual, campo, indice_b)
      if (protegido_a || protegido_b) {
        registros <- list()
        if (protegido_a) {
          registros[[length(registros) + 1L]] <- data.frame(
            columna = columna, campo = campo, lado = "anterior",
            stringsAsFactors = FALSE
          )
        }
        if (protegido_b) {
          registros[[length(registros) + 1L]] <- data.frame(
            columna = columna, campo = campo, lado = "actual",
            stringsAsFactors = FALSE
          )
        }
        campos_protegidos <- rbind(campos_protegidos, do.call(rbind, registros))
        next
      }
      if ((temporal_cambiado || temporal_sin_tipo) &&
          campo %in% campos_magnitud) {
        campos_no_comparables <- unique(c(campos_no_comparables, campo))
        registrar_no_comparable(
          columna, "ambos",
          if (temporal_cambiado) {
            "tipo_cambiado:temporal_vs_no_temporal"
          } else {
            "tipo_desconocido:temporal_vs_sin_tipo"
          },
          campo
        )
        next
      }
      if (caracter_cambiado && campo %in% campos_representacion) {
        campos_no_comparables <- unique(c(campos_no_comparables, campo))
        registrar_no_comparable(
          columna, "ambos", "tipo_cambiado:texto_vs_no_texto", campo
        )
        next
      }
      if (zona_cambiada && campo %in% campos_zona) {
        campos_no_comparables <- unique(c(campos_no_comparables, campo))
        registrar_no_comparable(
          columna, "ambos", "tipo_cambiado:con_zona_vs_sin_zona", campo
        )
        next
      }
      tipo_eje <- names(registro)[vapply(
        registro, function(campos_eje) campo %in% campos_eje, logical(1L)
      )]
      a <- .valor_equivalencia(anterior, campo, indice_a)
      b <- .valor_equivalencia(actual, campo, indice_b)
      if (tipo_cambiado && campo %in% campos_magnitud &&
          .faltante_equivalencia(a) && .faltante_equivalencia(b)) {
        campos_no_comparables <- unique(c(campos_no_comparables, campo))
        registrar_no_comparable(
          columna, "ambos",
          paste0("tipo_cambiado:", .nombre_tipo_motivo(declarado_a, tipo_a),
                 "_vs_", .nombre_tipo_motivo(declarado_b, tipo_b)),
          campo
        )
        next
      }
      # Una cifra del resumen SQL que no tiene valor, o que se midio sobre otras
      # filas o de otro modo que la del otro lado, no se compara: medido, la
      # misma tabla en `tabla_completa` y en `muestra_motor` publicaba
      # `n_validos` 3000 contra 400 como `materialmente_distinto`, y con el
      # presupuesto de consultas agotado, todo `no_comparable` sin decir por que.
      cifra_a <- if (is.function(cifras_anterior)) {
        cifras_anterior(columna, campo)
      }
      cifra_b <- if (is.function(cifras_actual)) {
        cifras_actual(mapa_actual$original[[indice_b]], campo)
      }
      if (!is.null(cifra_a) && !is.null(cifra_b)) {
        privado <- c(
          identical(cifra_a$estado, "omitido_por_privacidad"),
          identical(cifra_b$estado, "omitido_por_privacidad")
        )
        if (any(privado)) {
          campos_protegidos <- rbind(campos_protegidos, data.frame(
            columna = columna, campo = campo,
            lado = c("anterior", "actual")[privado], stringsAsFactors = FALSE
          ))
          next
        }
        motivo_sql <- .motivo_cifras_sql_no_comparables(
          cifra_a, cifra_b, exigir_tabla = FALSE
        )
        if (!is.na(motivo_sql)) {
          k <- k + 1L
          salida[[k]] <- list(
            columna = columna, campo = campo,
            valor_anterior = a, valor_actual = b,
            diferencia_normalizada = NA_real_,
            veredicto = "no_comparable", motivo = motivo_sql,
            tipo_eje = tipo_eje[[1L]], tolerancia = tolerancia
          )
          next
        }
      }
      a_comparable <- .valor_comparable_equivalencia(
        anterior, campo, indice_a
      )
      b_comparable <- .valor_comparable_equivalencia(
        actual, campo, indice_b
      )
      if (identical(campo, "moda")) {
        fechas <- c(.declarada_fecha_equivalencia(anterior, indice_a),
                    .declarada_fecha_equivalencia(actual, indice_b))
        es_fecha <- any(fechas, na.rm = TRUE) && all(fechas, na.rm = TRUE)
        a_comparable <- .infinito_fecha_equivalencia(a_comparable, es_fecha)
        b_comparable <- .infinito_fecha_equivalencia(b_comparable, es_fecha)
      }
      comparacion <- .comparar_valor_equivalencia(
        a_comparable, b_comparable, tipo_eje[[1L]], tolerancia
      )
      k <- k + 1L
      salida[[k]] <- list(
        columna = columna, campo = campo,
        valor_anterior = a, valor_actual = b,
        diferencia_normalizada = comparacion$diferencia_normalizada,
        veredicto = comparacion$veredicto, motivo = comparacion$motivo,
        tipo_eje = tipo_eje[[1L]], tolerancia = tolerancia
      )
    }
  }
  if (length(salida)) {
    resultado <- data.frame(
      columna = vapply(salida, `[[`, character(1L), "columna"),
      campo = vapply(salida, `[[`, character(1L), "campo"),
      # Se rinden para publicar: un valor declarado `bytes` dentro de una
      # columna-lista hacia que `print()` del resultado abortara con "width is
      # not computable in bytes encoding". La comparacion corria bien y el
      # objeto no se podia mostrar ni exportar; bastaba con que UNO de los dos
      # lados llevara la marca, aunque los bytes fueran identicos.
      valor_anterior = I(lapply(
        lapply(salida, `[[`, "valor_anterior"), .texto_publicable
      )),
      valor_actual = I(lapply(
        lapply(salida, `[[`, "valor_actual"), .texto_publicable
      )),
      diferencia_normalizada = vapply(
        salida, `[[`, numeric(1L), "diferencia_normalizada"
      ),
      veredicto = vapply(salida, `[[`, character(1L), "veredicto"),
      motivo = vapply(salida, `[[`, character(1L), "motivo"),
      tipo_eje = vapply(salida, `[[`, character(1L), "tipo_eje"),
      tolerancia = vapply(salida, `[[`, numeric(1L), "tolerancia"),
      stringsAsFactors = FALSE
    )
  } else {
    resultado <- data.frame(
      columna = character(), campo = character(),
      valor_anterior = I(list()), valor_actual = I(list()),
      diferencia_normalizada = numeric(), veredicto = character(),
      motivo = character(), tipo_eje = character(), tolerancia = numeric(),
      stringsAsFactors = FALSE
    )
  }
  resultado$veredicto <- factor(
    resultado$veredicto, levels = niveles, ordered = TRUE
  )
  resumen <- stats::setNames(
    as.integer(table(factor(resultado$veredicto, levels = niveles))), niveles
  )
  attr(resultado, "campos_no_comparables") <- campos_no_comparables
  attr(resultado, "detalle_campos_no_comparables") <-
    detalle_campos_no_comparables
  columnas_no_comparables <- columnas_no_comparables[
    !duplicated(columnas_no_comparables), , drop = FALSE
  ]
  cobertura_diagnosticos <- cobertura_diagnosticos[
    !duplicated(cobertura_diagnosticos[c("diagnostico", "columna", "motivo")]),
    , drop = FALSE
  ]
  attr(resultado, "columnas_no_comparables") <- columnas_no_comparables
  attr(resultado, "cobertura_diagnosticos") <- cobertura_diagnosticos
  attr(resultado, "campos_protegidos") <- campos_protegidos
  attr(resultado, "resumen") <- resumen
  rownames(resultado) <- NULL
  class(resultado) <- c("equivalencia_perfiles", "data.frame")
  resultado
}
