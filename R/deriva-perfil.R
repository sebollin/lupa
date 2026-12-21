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
#   tipos que, medidos, no decide en esas columnas. `relacional` marca las que
#   deciden que es una ausencia: cambian tambien los hallazgos que relacionan
#   la ausencia de varias columnas, fuera de las que alcanzan
#   (`.politicas_relacionales_deriva()`). Fuera de esos, un hallazgo de la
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
# Los hallazgos de una columna cuya ausencia explica otra columna.
.TIPOS_AUSENCIA_EXPLICADA_DERIVA <- c(
  "posible_ausencia_estructural", "ausencia_dependiente"
)

# Las medidas de una columna que puede decidir una politica que decide todo en
# ella: su universo o lo que cuenta como ausencia. Cada politica exceptua las
# que no mueve, medido sobre 3.400 pares de perfiles de las mismas filas con dos
# declaraciones al azar, en once clases de columna.
.ASPECTOS_COLUMNA_POLITICA_DERIVA <- c(
  "tipo_inferido", "faltantes", "cardinalidad", "alcance_resumen", "rango",
  "patron", "vocabulario", "deriva_media", "deriva_dispersion", "deriva_categorias"
)

# Las medidas que no mueve declarar un valor como ausencia: el tipo y los valores
# distintos salen de la celda guardada. Las demas leen la celda como `NA`; el
# rango, segun donde caiga el valor (`.valores_mueven_rango_deriva()`).
.MEDIDAS_EXCEPTO_VALORES_DERIVA <- c("tipo_inferido", "cardinalidad")

# Lo que `columnas_opcionales` no decide en la columna que declara: se mide
# sobre los valores presentes, que la declaracion no cambia. Medido sobre
# dieciseis tablas, cada columna con faltantes declarada o no, y sobre treinta
# con dominios, ceros, negativos y fechas centinela o invalidas: ninguno cambio
# al declararla. `fecha_invalida` si: cambia cuantas celdas evalua.
.TIPOS_EXCEPTO_OPCIONALES_DERIVA <- c(
  "alta_cardinalidad", "casi_duplicados_vocabulario", "ceros_no_permitidos",
  "desviacion_benford", "fecha_centinela", "fecha_futura",
  "mayusculas_inconsistentes", "negativos_no_permitidos", "outliers",
  "patron_raro", "posible_identificador", "tipo_declarado_distinto",
  "valor_fuera_dominio",
  # De las medidas, solo los faltantes.
  setdiff(.ASPECTOS_COLUMNA_POLITICA_DERIVA, "faltantes")
)

# Lo que una fecha centinela no decide en la columna donde esta. Medido sobre
# cuarenta columnas de fechas, `Date` y texto, con la fecha entre el 2 % y el
# 30 % de las celdas, y sobre fechas extremas que el paquete no incorpora
# (`1800-01-01`, `2099-01-01`): solo cambio `fecha_centinela`.
.TIPOS_EXCEPTO_CENTINELAS_FECHA_DERIVA <- c(
  "alta_cardinalidad", "casi_duplicados_vocabulario", "fecha_futura",
  "fecha_invalida", "outliers", "tipo_declarado_distinto",
  # Ni ninguna medida: la fecha declarada se acusa y sigue en la columna.
  .ASPECTOS_COLUMNA_POLITICA_DERIVA
)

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
  # opcional sale del grupo (`relacional`).
  columnas_opcionales = list(
    clase = "politica", fila = "configuracion_columnas_opcionales",
    condiciona = "todos", alcance = "opcionales",
    excepto = .TIPOS_EXCEPTO_OPCIONALES_DERIVA,
    relacional = TRUE
  ),
  # Tambien habilita: un valor presente fuera del universo declarado es el
  # hallazgo `valor_fuera_de_aplicabilidad`, que sin la declaracion no se busca.
  aplicabilidad = list(
    clase = c("politica", "habilita"), fila = "configuracion_aplicabilidad",
    meta = "declaracion_aplicabilidad", forma = "columnas",
    hallazgos = "valor_fuera_de_aplicabilidad",
    condiciona = "todos", alcance = "aplicabilidad",
    relacional = TRUE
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
  # grupos de columnas iguales (`lee_la_mascara`, ver
  # `.politicas_de_la_mascara_deriva()`).
  sentinelas_numericos = list(
    clase = "politica", fila = "configuracion_sentinelas_numericos",
    condiciona = "todos", alcance = "sentinelas", relacional = TRUE,
    lee_la_mascara = TRUE, excepto = .MEDIDAS_EXCEPTO_VALORES_DERIVA
  ),
  cadenas_ausencia = list(
    clase = "politica", fila = "configuracion_cadenas_ausencia",
    condiciona = "todos", alcance = "cadenas", relacional = TRUE,
    lee_la_mascara = TRUE, excepto = .MEDIDAS_EXCEPTO_VALORES_DERIVA
  ),
  # Las fechas declaradas como centinela cambian que se acusa: su propia fila.
  # Los periodos y el resumen de fechas viven en sus tablas, no en `hallazgos`.
  centinelas_fecha = list(
    clase = "politica", fila = "configuracion_centinelas_fecha",
    condiciona = "todos", alcance = "centinelas_fecha", relacional = TRUE,
    excepto = .TIPOS_EXCEPTO_CENTINELAS_FECHA_DERIVA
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
      "duplicados_aproximados", "bloqueo_por_con_perdida"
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
  max_columnas_orden = list(clase = "limite"),
  umbral_solapamiento_orden = list(clase = "vara", meta = "umbral_solapamiento_orden"),
  umbral_aritmetica = list(clase = "vara", meta = "umbral_aritmetica"),
  min_filas_aritmetica = list(clase = "vara", meta = "min_filas_aritmetica"),
  tolerancia_aritmetica = list(clase = "vara", meta = "tolerancia_aritmetica"),
  max_columnas_aritmetica = list(clase = "limite"),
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

# Lo que frena cada campo de `meta` que un perfil puede no registrar -uno de
# una version anterior, o armado a mano-. Es el unico registro: si un perfil
# tiene el campo y el otro no, no se sabe que decia el que falta, la
# comparacion lo declara en `fila` con `no_registrado` y lo que el campo decide
# no se afirma (`.frenos_campos_no_registrados_deriva()`): los hallazgos de
# `frena` (`"todos"`: todos los de la columna, salvo `excepto`) en las columnas
# de `alcance` (`.alcance_politica_deriva()`, que cuenta lo que no se sabe
# como alcanzado; sin `alcance`, todas, y tambien los de la tabla que nombra
# `frena`). `relacional`: decide que es una ausencia, y frena tambien lo que
# relaciona la ausencia de varias columnas. Sale de `.ARGUMENTOS_PERFIL_DERIVA`
# -cada politica con lo que condiciona, cada argumento que habilita con sus
# hallazgos, en la fila `configuracion_declaraciones`- y de los campos que no
# son de un solo argumento. Una prueba recorre el registro entero: con el
# campo quitado de un lado, nada de lo que decide se afirma.
.campos_meta_deriva <- function() {
  registro <- list()
  for (argumento in names(.ARGUMENTOS_PERFIL_DERIVA)) {
    x <- .ARGUMENTOS_PERFIL_DERIVA[[argumento]]
    if ("politica" %in% x$clase && !identical(x$forma, "duplicados") &&
        startsWith(x$fila, "configuracion_")) {
      campo <- if (is.null(x$meta)) argumento else x$meta
      registro[[campo]] <- list(
        fila = x$fila, alcance = x$alcance,
        frena = if (is.null(x$condiciona)) character() else x$condiciona,
        excepto = x$excepto, relacional = isTRUE(x$relacional)
      )
    } else if ("habilita" %in% x$clase && !is.null(x$meta)) {
      registro[[x$meta]] <- list(
        fila = "configuracion_declaraciones", frena = x$hallazgos
      )
    }
  }
  aplicabilidad <- registro[["declaracion_aplicabilidad"]]
  reglas <- aplicabilidad
  reglas$alcance <- "declaradas"
  registro <- c(registro, list(
    # La declaracion por columna de centinelas y cadenas de ausencia: se
    # publica en las dos filas, y alcanza las columnas que declara el perfil
    # que la registra y las que el otro mide con faltantes disfrazados, que es
    # donde una lista por columna pudo actuar (`.alcance_por_columna_deriva()`).
    ausencias_por_columna = list(
      fila = c("configuracion_sentinelas_numericos", "configuracion_cadenas_ausencia"),
      alcance = "por_columna", frena = "todos", relacional = TRUE,
      excepto = .MEDIDAS_EXCEPTO_VALORES_DERIVA
    ),
    # Sin las reglas no se sabe cual era ninguna: alcanza todas las columnas
    # declaradas, aunque falten en los dos perfiles.
    reglas_aplicabilidad = reglas,
    huellas_aplicabilidad = aplicabilidad,
    # Con que regla se leyo la ausencia declarada. Un perfil sin el campo es de
    # una version que la leia de otro modo, y dos reglas cuentan distinto sobre
    # los mismos datos: frena lo mismo que una declaracion que cambio, en las
    # columnas que guardan alguna celda declarada.
    lectura_ausencia = list(
      fila = "configuracion_lectura_ausencia", alcance = "lectura",
      frena = "todos", relacional = TRUE, lee_la_mascara = TRUE,
      excepto = .MEDIDAS_EXCEPTO_VALORES_DERIVA, regla = .regla_lectura_ausencia
    ),
    # Una vara de la fila de los patrones (`.CAMPOS_PATRONES_DERIVA`).
    umbral_patron_raro = list(fila = "configuracion_patrones", frena = "patron_raro"),
    # `duplicados_aproximados` no esta en `meta`: el perfil lo guarda aparte, y
    # solo si se pidio (`.duplicados_evaluados_perfil()`). Guardado sin haber
    # comparado todo lo pedido -sin `stringdist`, o con un tope que corto el
    # insumo- dice que no corrio: no se sabe que pares habria encontrado, como
    # si no lo registrara.
    duplicados_aproximados = list(
      fila = "configuracion_duplicados_aproximados", lugar = "perfil",
      pudo_correr = .duplicados_corrio_entero_deriva,
      frena = .ARGUMENTOS_PERFIL_DERIVA$duplicados_aproximados$hallazgos
    )
  ))
  # Las varas: deciden si un hallazgo se emite y con que severidad, en
  # cualquier columna. Sin la vara no se sabe cual movio: frena todos los
  # hallazgos, no las medidas de las columnas (que no decide).
  for (x in .ARGUMENTOS_PERFIL_DERIVA) {
    if (!"vara" %in% x$clase || is.null(x$meta) || !is.null(registro[[x$meta]])) next
    registro[[x$meta]] <- list(fila = "configuracion_umbrales", frena = "todos",
                               solo_hallazgos = TRUE)
  }
  # Todas las versiones publicadas registran estos campos siempre: si falta en
  # un perfil, aunque falte tambien en el otro, no se sabe que decia. Los de
  # `.CAMPOS_META_RECIENTES_DERIVA`, que una version anterior no registraba,
  # se comparan si faltan en los dos.
  for (campo in names(registro)) {
    registro[[campo]]$siempre <- !campo %in% .CAMPOS_META_RECIENTES_DERIVA
  }
  registro
}

# Los campos del registro que ninguna version publicada guardaba siempre: los
# dominios, las fechas centinela y la declaracion por columna de ausencias solo
# si se declaraban; la huella de las reglas no existia.
.CAMPOS_META_RECIENTES_DERIVA <- c(
  "dominios", "centinelas_fecha", "ausencias_por_columna", "huellas_aplicabilidad",
  "duplicados_aproximados", "lectura_ausencia"
)

# Si un perfil registra un campo del registro. `duplicados_aproximados` se
# guarda solo si se pidio: falta sin que se sepa si el perfil trae sus
# hallazgos. Presente, pero diciendo que no pudo correr (`pudo_correr`), no
# registra lo que habria encontrado.
.campo_registrado_deriva <- function(perfil, campo, r) {
  if (identical(r$lugar, "perfil")) {
    if (.campo_sin_correr_deriva(perfil, campo, r)) return(FALSE)
    if (!is.null(perfil[[campo, exact = TRUE]])) return(TRUE)
    h <- perfil$hallazgos
    return(!(is.data.frame(h) && "tipo_hallazgo" %in% names(h) &&
               any(as.character(h$tipo_hallazgo) %in% r$frena)))
  }
  is.list(perfil$meta) && campo %in% names(perfil$meta)
}

# Si el perfil trae algun hallazgo de los tipos `tipos`.
.trae_hallazgos_deriva <- function(perfil, tipos) {
  h <- if (is.list(perfil)) perfil$hallazgos else NULL
  is.data.frame(h) && "tipo_hallazgo" %in% names(h) &&
    any(as.character(h$tipo_hallazgo) %in% tipos)
}

# Si el perfil guarda el campo y el campo dice que no corrio entero.
.campo_sin_correr_deriva <- function(perfil, campo, r) {
  if (is.null(r$pudo_correr) || !is.list(perfil)) return(FALSE)
  valor <- perfil[[campo, exact = TRUE]]
  is.list(valor) && !isTRUE(r$pudo_correr(valor))
}

# Si `duplicados_aproximados` comparo todo lo que se le pidio: con
# `stringdist`, con filas que comparar -sin una columna excluida porque un
# valor supera `max_largo_valor`, ni columnas sin elegir, que dejan
# `n_filas_validas` sin medir- y sin una muestra de filas, que es como corta el
# tope de pares. Las filas sin texto no son un corte: `n_pares_sin_comparar`
# las cuenta, y con ese numero cualquier columna con faltantes parecia no haber
# corrido. Tampoco lo es LSH, que mira todas las filas.
.duplicados_corrio_entero_deriva <- function(x) {
  if (!is.list(x) || !isTRUE(x[["disponible", exact = TRUE]])) return(FALSE)
  alcance <- x[["alcance", exact = TRUE]]
  if (!is.data.frame(alcance) || !nrow(alcance)) return(TRUE)
  valor <- function(campo) {
    if (campo %in% names(alcance)) alcance[[campo]][[1L]] else NULL
  }
  !isTRUE(is.na(valor("n_filas_validas"))) && !isTRUE(valor("muestreado")) &&
    !isTRUE(valor("n_columnas_excluidas_largo") > 0)
}

# Los campos del registro que no se sabe que decian en alguno de los dos
# perfiles: los que uno registra y el otro no, y los que todas las versiones
# publicadas registran y faltan en alguno.
.campos_no_registrados_deriva <- function(anterior, actual) {
  registro <- .campos_meta_deriva()
  campos <- names(registro)
  falta <- vapply(campos, function(campo) {
    r <- registro[[campo]]
    # Una regla registrada que no es la del otro decide lo mismo que una que
    # falta.
    if (!is.null(r$regla)) return(!identical(r$regla(anterior), r$regla(actual)))
    a <- .campo_registrado_deriva(anterior, campo, r)
    b <- .campo_registrado_deriva(actual, campo, r)
    # Uno que esta y dice que no corrio entero no se sabe que decia, este
    # como este el otro, si en alguno de los dos hay algo que decide: dos que
    # no corrieron entero y no trajeron nada no tienen nada que frenar.
    if (isTRUE(r$siempre)) !(a && b) else {
      xor(a, b) ||
        ((.campo_sin_correr_deriva(anterior, campo, r) ||
            .campo_sin_correr_deriva(actual, campo, r)) &&
           (.trae_hallazgos_deriva(anterior, r$frena) ||
              .trae_hallazgos_deriva(actual, r$frena)))
    }
  }, logical(1L))
  campos[falta]
}

# Lo que frenan los campos del registro que no se sabe que decian
# (`.campos_meta_deriva()`), en la forma de `.politicas_que_condicionan_deriva()`.
.frenos_campos_no_registrados_deriva <- function(anterior, actual) {
  salida <- list()
  registro <- .campos_meta_deriva()
  for (campo in .campos_no_registrados_deriva(anterior, actual)) {
    r <- registro[[campo]]
    if (!length(r$frena)) next
    columnas <- if (is.null(r$alcance)) NULL else {
      .alcance_politica_deriva(r$alcance, anterior, actual)
    }
    if (!is.null(columnas) && !length(columnas)) next
    tipos <- if ("todos" %in% r$frena) "todos" else r$frena
    # El que esta y no corrio entero dice por que no se afirma.
    sin_correr <- c(anterior = .campo_sin_correr_deriva(anterior, campo, r),
                    nuevo = .campo_sin_correr_deriva(actual, campo, r))
    motivo <- if (any(sin_correr)) {
      paste0(
        "`", campo, "` no compar\u00f3 todo lo pedido en el perfil ",
        paste(names(sin_correr)[sin_correr], collapse = " y en el "),
        " (la fila `", r$fila[[1L]], "` dice por qu\u00e9)"
      )
    }
    salida[[length(salida) + 1L]] <- list(
      motivo = motivo,
      argumentos = campo, fila = r$fila[[1L]], tipos = tipos,
      columnas = if (is.null(columnas)) NULL else as.character(unique(columnas)),
      excepto = if (is.null(r$excepto)) character() else r$excepto,
      tabla = is.null(r$alcance) && !"todos" %in% r$frena,
      solo_hallazgos = isTRUE(r$solo_hallazgos),
      universo = .alcance_de_universo_deriva(r$alcance)
    )
    del_campo <- salida[[length(salida)]]$columnas
    if (isTRUE(r$relacional)) {
      salida <- c(salida, .politicas_relacionales_deriva(
        campo, r$fila[[1L]], del_campo, anterior, actual
      ))
    }
    if (isTRUE(r$lee_la_mascara)) {
      salida <- c(salida, .politicas_de_la_mascara_deriva(
        campo, r$fila[[1L]], del_campo, anterior, actual
      ))
    }
  }
  salida
}

# Si la columna tiene valores en filas donde su regla no aplica. Un perfil que no
# los cuenta aparte dice cuantas filas son.
.con_valores_fuera_deriva <- function(perfil, indice) {
  fuera <- .cifra_columna_deriva(perfil, indice, "n_presentes_fuera_de_aplicabilidad")
  if (is.na(fuera)) fuera <- .cifra_columna_deriva(perfil, indice, "n_no_aplica")
  isTRUE(fuera > 0)
}

# Las columnas donde una lista de ausencias cambio y hay valores en filas donde
# su regla no aplica. Ninguna marca los cuenta, asi que no se sabe si alguno es el
# que se declaro: leido como `NA` deja de ser un valor fuera de lugar, y la fila
# puede quedar vacia o igual a otra. Las medidas de la columna no lo miran.
.columnas_declaradas_fuera_deriva <- function(anterior, actual, alcances) {
  perfiles <- list(anterior, actual)
  unique(unlist(lapply(1:2, function(lado) {
    originales <- as.character(perfiles[[lado]]$columnas$columna)
    cambio <- vapply(seq_along(originales), function(i) {
      .con_valores_fuera_deriva(perfiles[[lado]], i) &&
        any(vapply(intersect(alcances, c("sentinelas", "cadenas")), function(cuales) {
          listas <- lapply(perfiles, .lista_valores_columna_deriva, originales[[i]], cuales)
          any(vapply(listas, is.null, logical(1L))) ||
            !setequal(listas[[1L]], listas[[2L]])
        }, logical(1L)))
    }, logical(1L))
    .nombres_para_operar(originales)[cambio]
  })))
}

# Lo que decide una ausencia declarada que cambio -o que los dos perfiles leyeron
# con reglas distintas- fuera de sus columnas: los hallazgos de la tabla entera y
# los grupos de columnas iguales que la mascara pudo cambiar
# (`.hallazgos_tocados_por_mascara_deriva()`). Solo si alguna columna que alcanza
# tiene celdas que se cuentan como faltantes disfrazados en alguno de los dos
# perfiles: si la declaracion no encuentra nada, no cambia ninguna fila. Y la
# columna cuya regla de aplicabilidad lee una alcanzada tiene otro universo:
# cambian todas sus medidas, tambien el tipo, la cardinalidad y el rango. Las
# ausencias que otra columna explica pueden cambiar en toda la tabla.
.politicas_de_la_mascara_deriva <- function(argumentos, fila, columnas,
                                            anterior, actual) {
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
        na.rm = TRUE) ||
      any(vapply(which(filas), .con_valores_fuera_deriva, logical(1L), perfil = perfil))
  }
  if (!con_disfrazados(anterior) && !con_disfrazados(actual)) return(list())
  tocados <- .hallazgos_tocados_por_mascara_deriva(anterior, actual, columnas)
  gobernadas <- .gobernadas_por_deriva(columnas, list(anterior, actual))
  con_ausencias <- Reduce(intersect, lapply(list(anterior, actual), function(perfil) {
    tabla <- perfil$columnas
    faltan <- vapply(seq_len(nrow(tabla)), function(i) {
      !.cifra_columna_deriva(perfil, i, "n_faltantes") %in% 0
    }, logical(1L))
    .nombres_para_operar(as.character(tabla$columna))[faltan]
  }))
  c(
    if (length(gobernadas)) list(list(
      argumentos = argumentos, fila = fila, tipos = "todos",
      columnas = gobernadas, excepto = character()
    )),
    # La columna que cambia puede ser el determinante de cualquier otra, o dejar de
    # serlo, y con cada determinante cambia cuantas pruebas corrige Bonferroni. La
    # que en uno de los dos perfiles no tiene ausencias no podia tenerlo ahi.
    if (length(con_ausencias)) list(list(
      argumentos = argumentos, fila = fila, tipos = .TIPOS_AUSENCIA_EXPLICADA_DERIVA,
      columnas = con_ausencias, excepto = character()
    )),
    if (length(tocados$tabla)) list(list(
      argumentos = argumentos, fila = fila, tipos = tocados$tabla,
      columnas = NULL, excepto = character(), tabla = TRUE, solo_sin_columna = TRUE
    )),
    if (length(tocados$grupos) || isTRUE(tocados$grupos_sin_columna)) list(list(
      argumentos = argumentos, fila = fila, tipos = "columnas_duplicadas",
      columnas = if (!isTRUE(tocados$grupos_sin_columna)) tocados$grupos,
      excepto = character()
    ))
  )
}

# La fila de los campos que no se sabe que decian, donde no la publica otra
# parte de la comparacion: los que habilitan un diagnostico
# (`configuracion_declaraciones`), las varas (`configuracion_umbrales`) y los
# duplicados aproximados; y los de una politica que faltan en los dos perfiles
# (la de cada politica sale si falta en uno). Lo que deciden no se afirma
# (`.frenos_campos_no_registrados_deriva()`).
.comparar_declaraciones_no_registradas_deriva <- function(anterior, actual, agregar) {
  campos <- .campos_no_registrados_deriva(anterior, actual)
  if (!length(campos)) return(invisible(NULL))
  registro <- .campos_meta_deriva()
  propias <- c("configuracion_declaraciones", "configuracion_umbrales",
               "configuracion_duplicados_aproximados")
  falta_en <- function(perfil, campo) !.campo_registrado_deriva(perfil, campo, registro[[campo]])
  filas <- unique(unlist(lapply(campos, function(campo) registro[[campo]]$fila[[1L]])))
  for (fila in filas) {
    deesta <- campos[vapply(campos, function(campo) {
      identical(registro[[campo]]$fila[[1L]], fila)
    }, logical(1L))]
    if (!fila %in% propias) {
      deesta <- deesta[vapply(deesta, function(campo) {
        falta_en(anterior, campo) && falta_en(actual, campo)
      }, logical(1L))]
    }
    if (!length(deesta)) next
    sin_correr <- function(perfil) {
      deesta[vapply(deesta, function(campo) {
        .campo_sin_correr_deriva(perfil, campo, registro[[campo]])
      }, logical(1L))]
    }
    texto <- function(perfil) {
      faltan <- deesta[vapply(deesta, function(campo) falta_en(perfil, campo), logical(1L))]
      no_corrio <- sin_correr(perfil)
      faltan <- setdiff(faltan, no_corrio)
      if (!length(faltan) && !length(no_corrio)) return("registrado")
      paste(c(
        if (length(faltan)) paste0("no_registrado (", paste(faltan, collapse = ", "), ")"),
        if (length(no_corrio)) paste0("no_corrio (", paste(no_corrio, collapse = ", "), ")")
      ), collapse = "; ")
    }
    no_corrio <- unique(c(sin_correr(anterior), sin_correr(actual)))
    if (length(no_corrio)) {
      # Un campo que esta y dice que no pudo correr: su razon, no la de un
      # perfil de otra version.
      razones <- unique(unlist(lapply(list(anterior, actual), function(perfil) {
        vapply(intersect(no_corrio, sin_correr(perfil)), function(campo) {
          valor <- perfil[[campo, exact = TRUE]]
          razon <- valor[["razon", exact = TRUE]]
          alcance <- valor[["alcance", exact = TRUE]]
          sin_comparar <- if (is.data.frame(alcance) && nrow(alcance) &&
                              "n_pares_sin_comparar" %in% names(alcance)) {
            suppressWarnings(as.numeric(alcance$n_pares_sin_comparar[[1L]]))
          } else NA_real_
          if (is.character(razon) && length(razon) == 1L && !is.na(razon) &&
              nzchar(razon)) {
            sub("[.]$", "", razon)
          } else if (isTRUE(sin_comparar > 0)) {
            paste0(.formatear_numero_publicado(sin_comparar), " pares sin comparar")
          } else "sin raz\u00f3n registrada"
        }, character(1L))
      }), use.names = FALSE))
      agregar(
        NA_character_, fila, "no_comparable", "sospechoso",
        texto(anterior), texto(actual),
        descripcion = paste0(
          "Al menos uno de los perfiles pidi\u00f3 `", paste(no_corrio, collapse = "`, `"),
          "` y no lo corri\u00f3 entero (", paste(razones, collapse = "; "), "): no se ",
          "sabe qu\u00e9 habr\u00eda encontrado, y lo que decide no se afirma."
        ),
        evidencia = paste0(
          "Para comparar, generar los dos perfiles en un entorno donde `",
          paste(no_corrio, collapse = "`, `"), "` pueda correr."
        )
      )
      next
    }
    .agregar_politica_no_registrada_deriva(
      agregar, fila, paste(deesta, collapse = "`, `meta$"), texto(anterior), texto(actual)
    )
  }
  invisible(NULL)
}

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
.CAMPOS_PATRONES_DERIVA <- c(
  "muestra", "max_celdas_muestra", "max_bytes_muestra", "max_patrones",
  "distinguir_mayusculas", "expandir", "umbral_patron_raro"
)

.configuracion_patrones_perfil <- function(perfil) {
  campos <- .CAMPOS_PATRONES_DERIVA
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
  # Una vara que el perfil no trae no se compara aca: todas las versiones
  # publicadas las registran, y la que falta la declara y la frena el registro
  # de campos (`.campos_meta_deriva()`).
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
  # Exacta: una politica que difiere en la octava cifra -un `maximo` de 100
  # contra uno de 100 + 1e-7- es otra, y `all.equal()` con su tolerancia la
  # daba por la misma.
  isTRUE(all.equal(a, b, check.attributes = FALSE, tolerance = 0))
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
    # Los centinelas de una regla son un conjunto: el orden en que se escriben
    # no cambia que se acusa. Comparados por posicion, la misma regla con sus
    # dos fechas en otro orden publicaba la fila y frenaba la columna.
    for (parte in c("declarados", "inferidos")) {
      reglas <- dominios[[parte]]
      if (!is.list(reglas)) next
      for (i in seq_along(reglas)) {
        centinelas <- if (is.list(reglas[[i]])) reglas[[i]][["centinelas"]]
        if (length(centinelas) < 2L) next
        texto <- as.character(centinelas)
        centinelas <- centinelas[!duplicated(texto)]
        reglas[[i]][["centinelas"]] <- centinelas[
          .orden_por_bytes(as.character(centinelas))
        ]
      }
      dominios[[parte]] <- reglas
    }
  }
  dominios
}

# La politica de dominios, sin lo que el perfil infirio de los datos: si se
# infiere y las reglas declaradas. Una regla inferida que cambia la cambiaron
# los datos (ver `.columnas_dominio_cambiado_deriva()`).
.politica_dominios_deriva <- function(dominios) {
  if (is.list(dominios)) dominios[["inferidos"]] <- NULL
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

# Un extremo exacto es un numero escrito con todas sus cifras: es lo que el
# perfil conserva en `minimo_exacto` y `maximo_exacto` cuando el valor no entra
# en un doble. Se normaliza -sin `+`, ceros a la izquierda ni ceros al final de la
# fraccion- para que la igualdad sea la de los valores y no la de su escritura.
.extremo_exacto_deriva <- function(fila, campo) {
  if (!campo %in% names(fila)) return(NA_character_)
  valor <- fila[[campo]][[1L]]
  if (length(valor) != 1L || is.na(valor)) return(NA_character_)
  texto <- trimws(as.character(valor))
  if (!grepl("^[+-]?[0-9]+([.][0-9]+)?$", texto)) return(NA_character_)
  negativo <- startsWith(texto, "-")
  digitos <- sub("^0+(?=[0-9])", "", sub("^[+-]", "", texto), perl = TRUE)
  if (grepl(".", digitos, fixed = TRUE, useBytes = TRUE)) digitos <- sub("[.]?0+$", "", digitos)
  if (negativo && !identical(digitos, "0")) paste0("-", digitos) else digitos
}

# La diferencia EXACTA `x - y` entre dos numeros escritos con todas sus cifras,
# devuelta como doble. Hace falta para los extremos que no entran en un doble:
# `as.numeric()` los redondea a multiplos de 256 cerca de 2^60, y entre
# `1152921504606846996` y `1152921504606847976` la diferencia salia cero. Se
# restan las cifras, que no necesita `bit64` -esta en Suggests- y vale para
# cualquier largo; lo que se convierte a doble es la diferencia, que si entra.
.diferencia_entera_exacta <- function(x, y) {
  # Con fraccion, las dos con la misma cantidad de decimales y sin el punto.
  decimales <- function(s) nchar(sub("^[^.]*[.]?", "", s))
  escala <- max(decimales(x), decimales(y))
  if (escala > 0L) {
    sin_punto <- function(s) {
      paste0(sub(".", "", s, fixed = TRUE), strrep("0", escala - decimales(s)))
    }
    return(.diferencia_entera_exacta(sin_punto(x), sin_punto(y)) / 10^escala)
  }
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

# Si un lado guarda en la columna el entero -2^31 (`meta$entero_minimo` del resumen, ver
# `.publicar_entero_minimo_dbi()`) y el otro es de una version que lo contaba como
# faltante en la muestra: sus cifras no son de los mismos valores y no se comparan. Esa
# version no registraba tampoco como lee las listas.
.entero_minimo_deriva <- function(lado, otro, nombre) {
  declaradas <- lado$resumen$meta$entero_minimo
  length(declaradas) > 0L && is.null(otro$perfil$meta[["lectura_listas"]]) &&
    length(nombre) == 1L && !is.na(nombre) &&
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

# Lo mas que puede tener un patron del que el resumen no dice nada, si quedo
# lleno: 0 si no. No pasa la menor proporcion del resumen, y tampoco lo que suman
# los que no entraron y pasan `umbral_patron_raro`, que el perfil cuenta; de los
# demas, los seis mas frecuentes estan en `resumen_patrones`. Con los veinte
# patrones por omision nunca llega a 0,05: veintiuno que no entran en veinte son
# menos que eso.
.lo_que_no_dice_el_resumen_deriva <- function(perfil, indice, techo, evaluados) {
  if (is.na(techo) || techo <= 0 || !isTRUE(evaluados > 0)) return(0)
  patrones <- perfil$patrones[[indice]]
  tabla <- .patrones_perfil(perfil, indice)
  guardados <- tabla$proporcion
  raro <- perfil$meta[["umbral_patron_raro", exact = TRUE]]
  intermedios <- attr(patrones, "n_filas_patrones_no_dominantes_excluidos", exact = TRUE)
  mas_frecuentes <- attr(patrones, "resumen_patrones", exact = TRUE)
  if (!is.numeric(raro) || length(raro) != 1L || !is.numeric(intermedios) ||
      length(intermedios) != 1L || !is.data.frame(mas_frecuentes)) {
    return(min(techo, max(0, 1 - sum(guardados))))
  }
  sin_guardar <- mas_frecuentes$proporcion[
    !.clave_patron(mas_frecuentes$patron) %in% .clave_patron(tabla$patron)
  ]
  resto <- intermedios / evaluados - sum(guardados[-1L][guardados[-1L] > raro])
  # La suma de proporciones deja un resto de la coma flotante.
  if (resto * evaluados < 0.5) resto <- 0
  max(0, min(techo, resto), sin_guardar)
}

# Los patrones de los textos que el tope de largo dejo afuera de una columna
# (`.patrones_de_textos_largos()`); `NULL` si no saco ninguno o no se sabe, que
# frena la columna entera por la fila del corte.
.patrones_cortados_deriva <- function(perfil, columna) {
  cobertura <- perfil$cobertura_diagnosticos
  if (!is.data.frame(cobertura) ||
      !all(c("diagnostico", "columna") %in% names(cobertura))) return(NULL)
  fila <- which(as.character(cobertura$diagnostico) %in% "texto_largo_no_evaluado" &
                  .nombres_para_operar(as.character(cobertura$columna)) %in%
                    .nombres_para_operar(columna))
  if (length(fila) != 1L) return(NULL)
  .corte_de_cobertura(cobertura, fila)$patrones
}

# Las filas de la tabla que leyo un perfil, no las del perfil: el de la muestra
# de `perfilar_dbi()` tiene en `filas_totales` las de su muestra, y la tabla en
# `filas_totales_fuente`. Si una muestra no sabe cuantas tiene su tabla, `Inf`:
# no se prueba nada de ella.
.filas_de_la_tabla_deriva <- function(perfil) {
  muestra <- .informacion_muestra_deriva(perfil)
  if (is.finite(muestra$filas_totales_fuente)) return(muestra$filas_totales_fuente)
  if (muestra$es_muestra) return(Inf)
  as.numeric(perfil$meta$filas_totales)
}

# Los patrones de la columna entera: los de su resumen mas los de los textos que
# el tope de largo saco, con la proporcion sobre todas las filas. La del resumen
# es la de los valores que entraron, y compararla como si fuera de la columna
# daba el signo al reves: 10 de 100 cortos con 400 largos del mismo patron es el
# 82 %, no el 10 %.
#
# De cada patron, `minimo` y `maximo`: son lo mismo cuando se sabe su cuenta, que
# es casi siempre. No se sabe la parte de los cortos si solo esta entre los
# largos y el resumen esta lleno (`.techo_fuera_del_resumen()`), ni la de los
# largos si no se registro y pudo estar entre los que no se registran: los que
# pasan `.MAX_LARGO_PATRON_CORTADO` o la cantidad que se guarda. Un patron sin
# ninguna corrida -`A-9`- es el de un valor de su mismo largo, y no es el de un
# texto cortado si no llega al tope, a cuatro bytes por caracter.
# `bajo_el_resumen` y `sin_registrar` dicen por cual de las dos no se sabe.
# `fuera(patron)` da lo mismo para uno que el perfil no lista.
.patrones_columna_deriva <- function(perfil, indice, columna) {
  tabla <- .patrones_perfil(perfil, indice)
  techo <- .techo_fuera_del_resumen(perfil, indice, tabla)
  sin_guardar <- .lo_que_no_dice_el_resumen_deriva(
    perfil, indice, techo,
    as.numeric(attr(perfil$patrones[[indice]], "n_evaluados", exact = TRUE) %||% NA)
  )
  if (is.na(techo)) techo <- 0
  cortados <- .patrones_cortados_deriva(perfil, columna)
  sin_datos <- is.null(cortados)
  if (sin_datos) {
    cortados <- list(patron = character(), n = integer(), largos = 0L, otros = 0L,
                     total = 0L)
  }
  valores <- as.numeric(attr(perfil$patrones[[indice]], "n_evaluados", exact = TRUE) %||% 0)
  evaluados <- if (cortados$total) valores else 1
  total <- evaluados + cortados$total
  ocultos <- .ocultos_de_la_columna_deriva(cortados)
  tope <- perfil$meta[["max_largo_valor_vocabulario", exact = TRUE]]
  patrones <- c(
    as.character(tabla$patron),
    cortados$patron[!.clave_patron(cortados$patron) %in% .clave_patron(tabla$patron)]
  )
  # De un patron que no se escribe, con su huella y la de su comienzo: las filas
  # que se sabe que lo tienen y las que pueden tenerlo ademas.
  entre_ocultos <- function(entero, comienzo) {
    cual <- match(entero, ocultos$filas$entero, incomparables = NA)
    ademas <- vapply(comienzo, function(x) {
      sum(ocultos$filas$n[is.na(ocultos$filas$entero) &
                            (is.na(ocultos$filas$comienzo) |
                               ocultos$filas$comienzo %in% x)])
    }, numeric(1L), USE.NAMES = FALSE)
    list(
      sabidas = ifelse(is.na(cual), 0, ocultos$filas$n[cual]),
      ademas = ademas + ifelse(is.na(cual), ocultos$resto, 0)
    )
  }
  cota <- function(patron) {
    clave <- .clave_patron(patron)
    en_tabla <- match(clave, .clave_patron(tabla$patron))
    en_cortados <- match(clave, .clave_patron(cortados$patron))
    cortos <- ifelse(is.na(en_tabla), 0, tabla$proporcion[en_tabla]) * evaluados
    largos <- ifelse(is.na(en_cortados), 0, cortados$n[en_cortados])
    sin_registrar <- rep(0, length(patron))
    if (nrow(ocultos$filas)) {
      puede_ser_largo <- !is.na(en_cortados) |
        grepl("+", patron, fixed = TRUE, useBytes = TRUE) |
        !((4 * .nchar_texto_seguro(patron) <= (tope %||% 0)) %in% TRUE)
      lo_oculto <- entre_ocultos(
        .huella_patron(patron),
        .huella_patron(substr(patron, 1L, .SIMBOLOS_COMIENZO_PATRON))
      )
      escrito <- !is.na(en_cortados)
      largos <- largos + ifelse(puede_ser_largo, lo_oculto$sabidas, 0)
      sin_registrar <- ifelse(
        puede_ser_largo, lo_oculto$ademas - ifelse(escrito, ocultos$resto, 0), 0
      )
    }
    bajo_el_resumen <- ifelse(is.na(en_tabla), techo * evaluados, 0)
    # Sin textos cortados, la proporcion del resumen tal cual.
    data.frame(minimo = (cortos + largos) / total,
               maximo = (cortos + largos + bajo_el_resumen + sin_registrar) / total,
               bajo_el_resumen = bajo_el_resumen > 0,
               sin_registrar = sin_registrar > 0)
  }
  peso <- if (sin_datos) .peso_de_los_textos_largos_deriva(perfil, indice, columna) else 0
  # Lo mismo de uno que solo se conoce por su huella.
  cota_oculto <- function(entero, comienzo) {
    lo_oculto <- entre_ocultos(entero, comienzo)
    data.frame(
      minimo = lo_oculto$sabidas / total,
      maximo = pmin(
        1, peso + (lo_oculto$sabidas + lo_oculto$ademas + techo * evaluados) / total
      )
    )
  }
  list(
    tabla = cbind(
      data.frame(patron = patrones, stringsAsFactors = FALSE), cota(patrones)
    ),
    fuera = cota, ocultos = ocultos$filas, fuera_oculto = cota_oculto,
    sin_guardar = sin_guardar * evaluados / total,
    lectura = list(
      leidos = valores + cortados$total,
      sin_leer = max(0, .filas_de_la_tabla_deriva(perfil) - perfil$meta$muestra_efectiva)
    ),
    # Lo mas que puede tener un patron del que no se sabe ni la huella.
    sin_huella = max(
      peso, ocultos$resto / total, ocultos$filas$n[is.na(ocultos$filas$entero)] / total
    )
  )
}

# Los patrones de los textos cortados que el perfil no escribe. El de una version
# de desarrollo que no guardaba sus huellas dice cuantas filas son.
.ocultos_de_la_columna_deriva <- function(cortados) {
  if (is.data.frame(cortados$ocultos)) {
    return(list(filas = cortados$ocultos, resto = cortados$resto))
  }
  n <- cortados$largos + cortados$otros
  filas <- .ocultos_vacios()[c("comienzo", "entero", "n")]
  if (n > 0) filas[1L, ] <- list(NA_character_, NA_character_, n)
  list(filas = filas, resto = 0)
}

# Que parte de la columna son los textos que el tope de largo saco, de un perfil
# que no dice nada mas de ellos: el de una columna protegida, o el de una version
# que no lo guardaba. La fila del corte dice cuantos son; si no se lee, todos.
.peso_de_los_textos_largos_deriva <- function(perfil, indice, columna) {
  cobertura <- perfil$cobertura_diagnosticos
  if (!is.data.frame(cobertura) ||
      !all(c("diagnostico", "columna", "motivo") %in% names(cobertura))) return(0)
  fila <- which(as.character(cobertura$diagnostico) %in% "texto_largo_no_evaluado" &
                  .nombres_para_operar(as.character(cobertura$columna)) %in%
                    .nombres_para_operar(columna))
  if (!length(fila)) return(0)
  motivo <- as.character(cobertura$motivo[[fila[[1L]]]])
  dice <- grepl("^No se evaluaron [0-9]+ valor", motivo, useBytes = TRUE)
  cuantos <- if (dice) {
    as.numeric(sub("^No se evaluaron ([0-9]+) .*$", "\\1", motivo, useBytes = TRUE))
  } else NA_real_
  cifra <- function(campo) .cifra_columna_deriva(perfil, indice, campo)
  presentes <- cifra("n") - cifra("n_faltantes")
  if (is.na(cuantos) || is.na(presentes) || presentes <= 0) return(1)
  min(1, cuantos / presentes)
}

# Una proporcion de la que se sabe entre que valores esta.
.proporcion_entre_deriva <- function(x) {
  fmt <- function(valor) .formatear_decimal_publicado(valor, 4L)
  if (x$minimo == x$maximo) return(fmt(x$minimo))
  if (x$minimo == 0) return(paste("a lo sumo", fmt(x$maximo)))
  paste("entre", fmt(x$minimo), "y", fmt(x$maximo))
}

# Los cambios de los patrones que ninguno de los dos perfiles escribe: los de los
# textos que el tope de largo saco, cuando pasan de cien simbolos o son
# demasiados. La huella dice si son los mismos. `ya`, las de los patrones que si
# se escriben, que ya se compararon. Ningun cambio que alcance `umbral` se queda
# sin una fila: si no se sabe, la fila lo dice.
.comparar_patrones_ocultos_deriva <- function(columna, columna_a, columna_b, ya,
                                              umbral, grado, agregar) {
  lados <- list(columna_a, columna_b)
  filas <- do.call(rbind, lapply(lados, function(x) {
    x$ocultos[!is.na(x$ocultos$entero), c("entero", "comienzo"), drop = FALSE]
  }))
  filas <- filas[!duplicated(filas$entero) & !filas$entero %in% ya, , drop = FALSE]
  pudo <- max(columna_a$sin_huella, columna_b$sin_huella)
  if (nrow(filas)) {
    antes <- columna_a$fuera_oculto(filas$entero, filas$comienzo)
    ahora <- columna_b$fuera_oculto(filas$entero, filas$comienzo)
    cambio <- ifelse(ahora$minimo > antes$maximo, ahora$minimo - antes$maximo,
                     ifelse(antes$minimo > ahora$maximo, ahora$maximo - antes$minimo, 0))
    seguros <- vapply(cambio, .alcanza_umbral_deriva, logical(1L), umbral)
    clase <- ifelse(antes$maximo == 0, "aparecido",
                    ifelse(ahora$maximo == 0, "desaparecido", "modificado"))
    # Con una muestra, el cambio puede ser de las filas leidas y no de la tabla.
    pruebas <- lapply(seq_along(cambio), function(i) {
      if (!seguros[[i]] || clase[[i]] != "modificado") {
        return(list(probado = TRUE, motivo = NA_character_))
      }
      .cambio_de_la_tabla_deriva(antes[i, ], ahora[i, ], cambio[[i]],
                                 columna_a$lectura, columna_b$lectura)
    })
    clase[!vapply(pruebas, function(x) x$probado, logical(1L))] <- "no_comparable"
    minimo <- vapply(seq_along(cambio), function(i) {
      switch(clase[[i]],
             aparecido = .minimo_en_la_tabla_deriva(ahora[i, ], columna_b$lectura),
             desaparecido = .minimo_en_la_tabla_deriva(antes[i, ], columna_a$lectura),
             modificado = pruebas[[i]]$minimo %||% 0, abs(cambio[[i]]))
    }, numeric(1L))
    nombre <- "[patr\u00f3n que el perfil no escribe]"
    for (cual in intersect(
      c("aparecido", "desaparecido", "modificado", "no_comparable"), clase[seguros]
    )) {
      de_la_clase <- which(seguros & clase == cual)
      mayor <- de_la_clase[[which.max(abs(cambio[de_la_clase]))]]
      severidad <- grado(cambio[[mayor]], minimo[[mayor]])
      agregar(
        columna, "patron", cual, severidad$severidad,
        if (!identical(cual, "aparecido")) nombre else NA_character_,
        if (!identical(cual, "desaparecido")) nombre else NA_character_,
        delta = cambio[[mayor]], significativo = !identical(cual, "no_comparable"),
        sin_probar = identical(cual, "no_comparable"),
        descripcion = paste0(
          switch(cual, aparecido = "Apareci\u00f3", desaparecido = "Desapareci\u00f3",
                 modificado = "Cambi\u00f3 la proporci\u00f3n de",
                 "No se afirma que cambi\u00f3 la proporci\u00f3n de"),
          " un patr\u00f3n de formato de los textos que superan el tope de largo ",
          "(`max_largo_valor_vocabulario`). El perfil no lo escribe, por largo o ",
          "porque son demasiados.",
          if (identical(cual, "no_comparable")) {
            paste0(" No se afirma porque ", pruebas[[mayor]]$motivo, ".")
          }
        ),
        evidencia = paste0(
          "Proporci\u00f3n anterior: ", .proporcion_entre_deriva(antes[mayor, ]),
          "; actual: ", .proporcion_entre_deriva(ahora[mayor, ]), ".",
          severidad$aviso,
          if (length(de_la_clase) > 1L) {
            paste0(" Es el que m\u00e1s cambi\u00f3 de ", length(de_la_clase), ".")
          }
        )
      )
    }
    pudo <- max(pudo, (pmax(ahora$maximo - antes$minimo, antes$maximo - ahora$minimo))[!seguros])
  }
  if (!.alcanza_umbral_deriva(pudo, umbral)) return(invisible(NULL))
  agregar(
    columna, "patron", "no_comparable", "sospechoso", NA_character_, NA_character_,
    significativo = FALSE,
    descripcion = paste0(
      "No se sabe si cambiaron los patrones de formato de los textos que superan ",
      "el tope de largo (`max_largo_valor_vocabulario`): alguno de los dos ",
      "perfiles no guarda con qu\u00e9 compararlos."
    ),
    evidencia = paste0(
      "Pueden ser hasta ", .formatear_decimal_publicado(min(1, pudo), 4L),
      " de la columna."
    )
  )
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

# Con que busqueda eligio LSH los pares: la version que numera los trozos por su
# contenido (`.VERSION_BUSQUEDA_LSH`) y los parametros que deciden cuales se ven.
# Dos perfiles con la misma ven los mismos pares en cualquier tabla. `NA` si no
# uso LSH, o si es de una version que los numeraba por orden de aparicion, que no
# la registra: lo que uno de esos no ve depende de las demas filas.
.busqueda_lsh_deriva <- function(alcance) {
  campos <- c("lsh_version_busqueda", "lsh_bandas", "lsh_filas", "lsh_q")
  if (!is.data.frame(alcance) || nrow(alcance) != 1L ||
      !all(campos %in% names(alcance))) return(NA_character_)
  valores <- vapply(campos, function(campo) {
    as.character(alcance[[campo]][[1L]])
  }, character(1L))
  if (anyNA(valores)) NA_character_ else paste(valores, collapse = "/")
}

# Si los dos perfiles eligieron los pares con la misma busqueda LSH. `a` y `b`
# son las de `.busqueda_lsh_deriva()`.
.misma_busqueda_lsh_deriva <- function(a, b) {
  length(a) == 1L && length(b) == 1L && !is.na(a) && identical(a, b)
}

# Lo que `duplicados_aproximados` evaluo en un perfil: si corrio entero, sobre
# que columnas y con que parametros. `NULL` si no corrio, o si no comparo todo
# lo pedido (`.duplicados_corrio_entero_deriva()`: lo declara el registro de
# campos).
.duplicados_evaluados_perfil <- function(perfil) {
  x <- if (is.list(perfil)) perfil[["duplicados_aproximados", exact = TRUE]] else NULL
  if (!is.list(x) || !.duplicados_corrio_entero_deriva(x)) return(NULL)
  columnas <- as.character(x[["columnas", exact = TRUE]])
  parametro <- function(nombre) {
    valor <- x[[nombre, exact = TRUE]]
    if (is.null(valor) || !length(valor)) "ninguno" else {
      paste(as.character(valor), collapse = "/")
    }
  }
  alcance <- x[["alcance", exact = TRUE]]
  dato <- function(campo) {
    if (is.data.frame(alcance) && nrow(alcance) && campo %in% names(alcance)) {
      as.character(alcance[[campo]][[1L]])
    } else NA_character_
  }
  bloqueo <- dato("bloqueo_por")
  list(
    columnas = .clave_bytes(.ordenar_por_bytes(unique(.nombres_para_operar(columnas)))),
    texto_columnas = paste(.ordenar_por_bytes(unique(columnas)), collapse = "/"),
    orden = paste(columnas, collapse = "/"),
    bloqueo = if (is.na(bloqueo)) "ninguno" else bloqueo,
    lsh = identical(dato("estrategia"), "lsh_min_hash"),
    busqueda = .busqueda_lsh_deriva(alcance),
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
      # Pedido y sin poder correr en alguno no es una declaracion retirada ni
      # encendida: no se sabe que habria encontrado, y lo frena el registro
      # de campos (`.campo_sin_correr_deriva()`).
      registro <- .campos_meta_deriva()[[argumento]]
      if (.campo_sin_correr_deriva(anterior, argumento, registro) ||
          .campo_sin_correr_deriva(actual, argumento, registro)) {
        next
      }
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
    # Un perfil que no registra el campo no dice que declaraba: lo que el campo
    # habilita no se afirma (`.campos_meta_deriva()`), ni se declina ni se
    # habilita aca. Todas las versiones publicadas lo registran.
    if (!campo %in% names(meta_a) || !campo %in% names(meta_b)) next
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

# Los campos que las primeras versiones no guardaban, con la primera que los
# guarda. Que falten en un perfil de una anterior es de la version y no del
# perfil: le pasa a todo el que actualiza, en la primera comparacion de cada
# tabla y con los mismos datos.
.CAMPOS_DESDE_VERSION_DERIVA <- c(
  "general$vocabulario" = "0.1.2.9000", "meta$muestra_huella" = "0.1.2.9000"
)

# Si la version que guardo el perfil explica que falten todos esos campos. Sin
# una version legible no se sabe, y no.
.version_sin_campos_deriva <- function(perfil, campos) {
  if (!length(campos)) return(TRUE)
  version <- as.character(perfil$meta[["version", exact = TRUE]])
  if (length(version) != 1L) return(FALSE)
  version <- numeric_version(version, strict = FALSE)
  desde <- .CAMPOS_DESDE_VERSION_DERIVA[campos]
  !is.na(version) && !anyNA(desde) && all(version < numeric_version(desde))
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

# Las filas cuyo corte registra que hallazgos decide tienen ademas su propia
# regla (`.declinado_por_corte_deriva()`): salen solo con `filas`, que las pide
# por numero.
.diagnosticos_declinados_deriva <- function(perfil, hallazgos_retirados = NULL,
                                            filas = NULL) {
  cobertura <- perfil$cobertura_diagnosticos
  if (!inherits(cobertura, "data.frame") || !nrow(cobertura) ||
        !all(c("columna", "diagnostico") %in% names(cobertura))) {
    return(character())
  }
  diagnosticos <- as.character(cobertura$diagnostico)
  columnas <- as.character(cobertura$columna)
  nombres_columnas <- as.character(perfil$columnas$columna)
  unlist(lapply(filas %||% seq_along(diagnosticos), function(i) {
    if (is.null(filas) && !is.null(.corte_de_cobertura(cobertura, i)$decide)) {
      return(NULL)
    }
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

# Los topes que nombra la `dependencia` de una fila de cobertura, con el
# argumento que los declara: la marca del texto largo es la de
# `max_largo_valor_vocabulario`. `character()` si la dependencia no es un tope
# sino un paquete opcional. Un tope se llama `max_*`, o `lupa.max_*` si es una
# opcion, y una prueba exige que cada dependencia sea una cosa o la otra.
.topes_de_dependencia <- function(dependencia) {
  if (is.na(dependencia)) return(character())
  nombres <- strsplit(dependencia, ", ", fixed = TRUE)[[1L]]
  nombres[nombres == "texto_largo_no_evaluado"] <- "max_largo_valor_vocabulario"
  nombres[grepl("^(lupa[.])?max_", nombres)]
}

# Los motivos con que la 0.1.0, la 0.1.1, la 0.1.2 y las versiones de desarrollo
# siguientes escribian en la cobertura una fila sin nombrar el tope, de los
# diagnosticos que un tope puede cortar. `columnas` y `tabla`: la busqueda no
# llego al final, y lo que escondio esta en las columnas que nombra la fila o en
# cualquiera. `nota`: no aplicaba, o el diagnostico miro todo y explica lo que no
# publico.
# Esas versiones ya no cambian: la lista esta cerrada, sacada corriendo cada tope
# y cada nota en ellas. El texto va sin las letras con tilde, que la 0.1.0 no
# siempre escribia.
.MOTIVOS_SIN_NOMBRAR_TOPE_DERIVA <- list(
  # En la ausencia el hallazgo no nombra todas las columnas que lo deciden -el
  # determinante, las del bloque-.
  ausencia_dependiente = c(
    tabla = "se detiene en [0-9]|determinantes? de la ausencia|parejas de determinantes",
    nota = "dependencia de la ausencia: la tabla tiene"
  ),
  # El presupuesto corta pares de las que si entraron, y la fila nombra las que
  # no entraron o no se pudieron agrupar.
  dependencias_funcionales = c(
    columnas = "a las primeras [0-9]", tabla = "presupuesto de trabajo",
    nota = "No se buscaron dependencias en |parecer clave o constante"
  ),
  faltantes_conjuntos = c(
    tabla = "se detiene en [0-9]",
    nota = "conjuntos: la tabla tiene|que no es un vector|que no son vectores"
  ),
  fecha_partida_columnas = c(tabla = "fechas partidas compar"),
  perfil_geometria = c(
    columnas = "presupuesto geom|geometr[^ ]+ se limit",
    nota = "^La columna llega como "
  ),
  posible_ausencia_estructural = c(
    tabla = "se detiene en [0-9]|determinantes? de la ausencia",
    nota = "estructural: la tabla tiene|que no es vector|que no son vectores"
  ),
  proximidad_vocabulario = c(
    columnas = "excede el alcance|candidato mayor abarca",
    nota = paste(
      "valores cercanos no se inform", "formas cercanas no se form",
      "forman cadenas", "parte de una cadena", "^La columna es una geometr",
      sep = "|"
    )
  ),
  relacion_aritmetica_columnas = c(
    columnas = "a las primeras [0-9]",
    nota = paste(
      "^No se buscaron relaciones aritm", "^La columna declara la clase",
      "^La tolerancia relativa", sep = "|"
    )
  ),
  relacion_orden_columnas = c(columnas = "a las primeras [0-9]")
)

# A quien alcanza el corte de una fila que no nombra su tope: a la `tabla`, a
# sus `columnas` o, si es una nota, a nadie (`NA`). Un motivo que no se conoce
# alcanza a lo que nombra la fila.
.corte_del_motivo_deriva <- function(diagnostico, motivo) {
  motivos <- .MOTIVOS_SIN_NOMBRAR_TOPE_DERIVA[[diagnostico]]
  if (is.null(motivos)) return(NA_character_)
  for (cual in c("tabla", "columnas", "nota")) {
    if (cual %in% names(motivos) && !is.na(motivo) &&
        grepl(motivos[[cual]], motivo, perl = TRUE, useBytes = TRUE)) {
      return(if (identical(cual, "nota")) NA_character_ else cual)
    }
  }
  "columnas"
}

# Lo que pudo cambiar un corte que no se sabe que escondio, con el mismo alcance
# que el que registra un perfil de hoy. Lo que un diagnostico de la ausencia
# explica sale de los que siguen. En los demas, lo que el perfil encontro en sus
# columnas estaba en los datos, haya visto o no el resto: que ya no este se
# afirma.
.alcance_sin_nombrar_deriva <- function(diagnostico, columnas) {
  columnas <- if (length(columnas)) columnas
  switch(
    diagnostico,
    ausencia_dependiente = list(.alcance_corte("ausencia_dependiente")),
    posible_ausencia_estructural = list(.alcance_corte_ausencia()),
    faltantes_conjuntos = list(
      .alcance_corte("faltantes_conjuntos"), .alcance_corte_ausencia()
    ),
    perfil_geometria = list(
      .alcance_corte(
        setdiff(.hallazgos_por_diagnostico$perfil_geometria, "crs_no_declarado"),
        columnas, si = c("falta", "cambia")
      ),
      .alcance_corte("crs_no_declarado", columnas, si = c("sobra", "cambia"))
    ),
    list(.alcance_corte(
      .hallazgos_por_diagnostico[[diagnostico]] %||% diagnostico, columnas,
      si = c("falta", "cambia")
    ))
  )
}

# Si la cobertura de un perfil nombra en `dependencia` el tope que corto cada
# diagnostico. Las versiones que no registraban `meta$huellas_aplicabilidad`
# escribian la fila con la dependencia en `NA`, como la de un diagnostico que no
# aplica.
.nombra_sus_topes_deriva <- function(perfil) {
  "huellas_aplicabilidad" %in% names(perfil$meta)
}

# Las filas de cobertura de un perfil donde un diagnostico no recorrio todo su
# insumo: las que nombran en `dependencia` lo que falto, un paquete opcional
# (`stringdist`, `sf`, `stringi`) o un tope que lo corto. `decide`: los
# hallazgos que el corte puede cambiar (`.alcance_corte()`), como los registra
# la fila o, si no lo dice, los de su diagnostico en las columnas que nombra
# -una fila sin columna alcanza la tabla entera-. `clave`: solo si lo que falta
# es un paquete opcional; `NA` en los topes. En un perfil que no nombra sus
# topes, la fila que dice que corto, o cuyo motivo no se conoce, cuenta como un
# corte que no se sabe que escondio (`.MOTIVOS_SIN_NOMBRAR_TOPE_DERIVA`). Medido:
# la tabla cuyo vocabulario la 0.1.2 no habia agrupado publicaba
# `casi_duplicados_vocabulario` como aparecido contra el perfil nuevo.
.cortes_cobertura_deriva <- function(perfil) {
  cobertura <- if (is.list(perfil)) perfil$cobertura_diagnosticos else NULL
  if (!inherits(cobertura, "data.frame") || !nrow(cobertura) ||
      !all(c("columna", "diagnostico") %in% names(cobertura))) {
    return(list())
  }
  diagnosticos <- as.character(cobertura$diagnostico)
  dependencias <- if ("dependencia" %in% names(cobertura)) {
    as.character(cobertura$dependencia)
  } else rep(NA_character_, nrow(cobertura))
  # La fila del texto largo de una version anterior no nombra el tope.
  texto_largo <- diagnosticos %in% "texto_largo_no_evaluado"
  sin_nombrar <- texto_largo & is.na(dependencias)
  dependencias[sin_nombrar] <- "max_largo_valor_vocabulario"
  alcance_callado <- rep(NA_character_, nrow(cobertura))
  if (!.nombra_sus_topes_deriva(perfil)) {
    motivos <- if ("motivo" %in% names(cobertura)) {
      as.character(cobertura$motivo)
    } else rep(NA_character_, nrow(cobertura))
    for (i in which(is.na(dependencias))) {
      alcance_callado[[i]] <- .corte_del_motivo_deriva(diagnosticos[[i]], motivos[[i]])
    }
  }
  callado <- !is.na(alcance_callado)
  dependencias[callado] <- "sin nombrar"
  nombres_columnas <- as.character(perfil$columnas$columna)
  lapply(which(!is.na(dependencias) & nzchar(dependencias)), function(i) {
    corte <- .corte_de_cobertura(cobertura, i)
    nombradas <- .columnas_cobertura(cobertura, i, nombres_columnas)
    if (!length(nombradas)) {
      nombradas <- .separar_nombres_columnas_historico(
        as.character(cobertura$columna[[i]]), sep = ","
      )
    }
    nombradas <- unique(.nombres_para_operar(
      nombradas[!is.na(nombradas) & nzchar(nombradas)]
    ))
    # Los patrones se forman sin los valores largos, y de ellos salen el raro y
    # el texto truncado.
    tipos <- if (texto_largo[[i]]) {
      c("patron", .HALLAZGOS_DE_LOS_PATRONES_DERIVA)
    } else {
      .hallazgos_por_diagnostico[[diagnosticos[[i]]]] %||% diagnosticos[[i]]
    }
    es_tope <- callado[[i]] ||
      length(.topes_de_dependencia(dependencias[[i]])) > 0L
    list(
      dependencia = dependencias[[i]], texto_largo = texto_largo[[i]],
      callado = callado[[i]],
      decide = corte$decide %||% if (callado[[i]]) {
        .alcance_sin_nombrar_deriva(
          diagnosticos[[i]], if (identical(alcance_callado[[i]], "columnas")) nombradas
        )
      } else if (length(tipos)) {
        list(.alcance_corte(tipos, if (length(nombradas)) nombradas))
      },
      clave = if (es_tope) NA_character_ else {
        paste(c(diagnosticos[[i]], dependencias[[i]],
                .clave_bytes(.ordenar_por_bytes(nombradas))), collapse = "\036")
      }
    )
  })
}

# Esas filas, con las claves que declina cada una y lo que decide su corte.
.filas_con_alcance_deriva <- function(perfil) {
  cobertura <- perfil$cobertura_diagnosticos
  if (!inherits(cobertura, "data.frame") ||
      !all(c("columna", "diagnostico") %in% names(cobertura))) return(list())
  filas <- lapply(seq_len(nrow(cobertura)), function(i) {
    corte <- .corte_de_cobertura(cobertura, i)
    if (is.null(corte$decide)) return(NULL)
    list(claves = .diagnosticos_declinados_deriva(perfil, filas = i),
         decide = corte$decide, otras = as.character(corte$otras))
  })
  filas[!vapply(filas, is.null, logical(1L))]
}

# Lo que registra del corte una fila de cobertura (`.corte_cobertura()`).
.corte_de_cobertura <- function(cobertura, i) {
  internas <- cobertura[["columnas", exact = TRUE]]
  if (is.list(internas) && length(internas) >= i) {
    attr(internas[[i]], "corte", exact = TRUE)
  }
}

# Si un corte puede cambiar este hallazgo: es de los que decide, en la
# situacion en que los decide y en las columnas o el par que nombra. Sin saber
# de que columnas es el hallazgo, cuenta como que si.
.alcanza_corte_deriva <- function(alcance, tipo, columna, miembros = NULL,
                                  situacion = NULL) {
  if (!as.character(tipo) %in% alcance$hallazgos) return(FALSE)
  if (!is.null(alcance$si) && !is.null(situacion) &&
      !situacion %in% alcance$si) return(FALSE)
  if (is.null(alcance$columnas) && is.null(alcance$pares)) return(TRUE)
  .columna_entre_deriva(
    columna, .nombres_para_operar(as.character(alcance$columnas)), miembros
  ) || .par_entre_deriva(miembros, alcance$pares)
}

# Si las columnas de un hallazgo, en su orden, son uno de los `pares`.
.par_entre_deriva <- function(miembros, pares) {
  if (!length(pares$primera)) return(FALSE)
  if (!length(miembros) || is.na(miembros[[1L]])) return(TRUE)
  partes <- .nombres_para_operar(strsplit(
    as.character(miembros[[1L]]), .SEPARADOR_MIEMBROS_DERIVA, fixed = TRUE
  )[[1L]])
  length(partes) > 1L && any(
    .nombres_para_operar(pares$primera) %in% partes[[1L]] &
      (is.na(pares$segunda) |
         .nombres_para_operar(pares$segunda) %in% partes[[2L]])
  )
}

# Si el perfil nuevo no miro un hallazgo que ya no trae por una fila que
# registra que hallazgos decide su corte. La fila lo declina como cualquier
# otra -por su diagnostico y sus columnas- si ademas el corte lo alcanza, o si
# nombra una columna por una causa que no es el tope. Medido: con el
# presupuesto de pares agotado en el tercer determinante, una relacion
# `codigo -> sucursal` que se fue, del primero, salia `no_evaluado` porque
# `sucursal` no se habia probado como determinante.
.declinado_por_corte_deriva <- function(filas, columna, componentes, tipo,
                                        miembros = NULL) {
  any(vapply(filas, function(fila) {
    .hallazgo_declinado_deriva(columna, componentes, tipo, fila$claves) &&
      (.columna_entre_deriva(columna, .nombres_para_operar(fila$otras), miembros) ||
         any(vapply(fila$decide, .alcanza_corte_deriva, logical(1L), tipo = tipo,
                    columna = columna, miembros = miembros, situacion = "falta")))
  }, logical(1L)))
}

# Los cortes de cada perfil que frenan lo que deciden. Un hallazgo que falta en
# un perfil se afirma -aparecio, se resolvio- solo si ese perfil prueba que
# tampoco estaba en lo que no miro, y esa prueba es `decide`: la fila no nombra
# el hallazgo que lo cortado no puede tener. Que el corte sea el mismo en los dos
# no prueba nada: el mismo texto largo con `&amp;` en las dos entregas esconde la
# misma entidad en las dos, y una nueva en un valor corto salia `aparecido`.
#
# Sin un paquete opcional no hay tope que haya cortado nada: el diagnostico es
# otro, mas chico. Si a los dos les falta el mismo (`clave`), se compara lo que
# los dos buscaron. Dos columnas con el mismo nombre cuentan por separado.
.cortes_distintos_deriva <- function(anterior, actual) {
  cortes <- list(anterior = .cortes_cobertura_deriva(anterior),
                 nuevo = .cortes_cobertura_deriva(actual))
  claves <- lapply(cortes, function(x) {
    vapply(x, function(corte) corte$clave, character(1L))
  })
  veces <- function(clave, donde) sum(donde %in% clave)
  lados <- names(cortes)
  stats::setNames(lapply(lados, function(lado) {
    otro <- setdiff(lados, lado)
    Filter(function(corte) {
      is.na(corte$clave) ||
        veces(corte$clave, claves[[lado]]) != veces(corte$clave, claves[[otro]])
    }, cortes[[lado]])
  }), lados)
}

# Lo que ese corte decide (`.alcance_corte()`) no se afirma: ni un hallazgo que
# aparece, se resuelve o cambia, ni, con el texto largo, los patrones, que se
# forman sin esos valores. Lo demas del mismo diagnostico, si: el CRS de una
# columna de geometrias no depende de cuantas se analizaron. Una politica mas,
# en la forma de `.politicas_que_condicionan_deriva()`, con su motivo.
.politicas_cortes_deriva <- function(anterior, actual) {
  distintos <- .cortes_distintos_deriva(anterior, actual)
  salida <- list()
  for (lado in names(distintos)) {
    for (corte in distintos[[lado]]) {
      for (alcance in corte$decide) {
        if (!length(alcance$hallazgos)) next
        salida[[length(salida) + 1L]] <- list(
          argumentos = corte$dependencia, fila = NA_character_,
          tipos = alcance$hallazgos, corte = alcance, lado = lado,
          excepto = character(),
          tabla = is.null(alcance$columnas) && is.null(alcance$pares),
          motivo = paste0(
            "el perfil ", lado, " no recorri\u00f3 entero lo que ",
            if ("patron" %in% alcance$hallazgos) "forma los patrones" else
              "decide este diagn\u00f3stico",
            if (corte$callado) {
              " (es de una versi\u00f3n que no nombra el tope en "
            } else paste0(" (`", corte$dependencia, "`; ver su "),
            "`cobertura_diagnosticos`), y ",
            "puede estar en lo que no mir\u00f3"
          )
        )
      }
    }
  }
  salida
}

# Lo que `duplicados_aproximados` no miro aunque haya corrido entero, en la
# forma de `.politicas_cortes_deriva()`:
# * LSH elige los pares por sus trozos comunes y puede no ver uno que la
#   comparacion de todos ve -`casa` y `causa` no comparten ninguno de tres
#   letras-. Que no traiga un hallazgo aproximado no prueba nada contra la
#   comparacion de todos; lo que encuentra es real. Dos perfiles que buscaron
#   con la misma version y los mismos parametros ven los mismos pares
#   (`.busqueda_lsh_deriva()`): entre ellos, uno que falta no estaba. Hasta la
#   0.1.2 que se viera uno dependia del resto de la tabla (medido:
#   `perez`/`peres`, visto en una entrega y no en la otra en 19 de 40 pares).
#   Dos textos iguales colisionan siempre.
# * `bloquear_por` deja sin comparar las filas de bloques distintos. Con el
#   mismo en los dos, se compara lo que se pidio; si no, no se sabe que hay
#   fuera de los bloques del que lo declara.
# * El orden de `columnas` es el del texto que se compara, y el nombre con que
#   se publica el hallazgo.
.politicas_duplicados_deriva <- function(anterior, actual) {
  lados <- list(anterior = .duplicados_evaluados_perfil(anterior),
                nuevo = .duplicados_evaluados_perfil(actual))
  tipos <- .ARGUMENTOS_PERFIL_DERIVA$duplicados_aproximados$hallazgos
  salida <- list()
  sumar <- function(lado, alcance, motivo) {
    salida[[length(salida) + 1L]] <<- list(
      argumentos = "duplicados_aproximados", fila = NA_character_,
      tipos = alcance$hallazgos, corte = alcance, lado = lado,
      excepto = character(), tabla = TRUE, motivo = motivo
    )
  }
  misma <- .misma_busqueda_lsh_deriva(lados$anterior$busqueda, lados$nuevo$busqueda)
  for (lado in names(lados)) {
    if (isTRUE(lados[[lado]]$lsh) && !misma) {
      sumar(lado, .alcance_corte("duplicados_aproximados", si = "falta"), paste0(
        "el perfil ", lado, " eligi\u00f3 los pares con LSH ",
        "(`duplicados_aproximados$alcance`), que puede no ver un par cercano, y ",
        "el otro no busc\u00f3 igual"
      ))
    }
  }
  if (is.null(lados$anterior) || is.null(lados$nuevo)) return(salida)
  if (!identical(lados$anterior$bloqueo, lados$nuevo$bloqueo)) {
    for (lado in names(lados)) {
      if (identical(lados[[lado]]$bloqueo, "ninguno")) next
      motivo <- paste0(
        "el perfil ", lado, " compar\u00f3 s\u00f3lo dentro de los bloques de `",
        lados[[lado]]$bloqueo, "` (`bloquear_por`), y el otro no"
      )
      sumar(lado, .alcance_corte(setdiff(tipos, "bloqueo_por_con_perdida"),
                                 si = c("falta", "cambia")), motivo)
      sumar(lado, .alcance_corte("bloqueo_por_con_perdida"), motivo)
    }
  }
  if (identical(lados$anterior$columnas, lados$nuevo$columnas) &&
      !identical(lados$anterior$orden, lados$nuevo$orden)) {
    sumar("nuevo", .alcance_corte(tipos), paste0(
      "los dos perfiles comparan las mismas columnas en otro orden ",
      "(la fila `configuracion_duplicados_aproximados`), que es otro texto"
    ))
  }
  salida
}

# Los hallazgos de una columna que salen iguales si se guarda con otro tipo.
# Medido en 70 tablas con las mismas fechas, fechas con hora y logicos guardados
# como numeros: estos salieron con la misma severidad y las mismas cuentas;
# `fecha_futura`, `fecha_centinela`, `dato_personal_posible`,
# `valor_concentrado`, `posible_identificador` y `relacion_orden_columnas`, solo
# con uno de los dos tipos.
.TIPOS_HALLAZGO_IGUAL_CON_OTRO_GUARDADO_DERIVA <- c(
  "casi_constante", "constante", "faltantes", "outliers", "clave_con_ausentes",
  "clave_no_unica", "faltantes_conjuntos", "filas_duplicadas"
)

# Una columna que cambia de familia de tipo -una fecha que llega como los dias
# que la cuentan, un logico como 0 y 1- tiene otros diagnosticos, no otros datos:
# su fila de tipo dice el cambio, y lo que los diagnosticos de un tipo solo
# encuentran no aparecio ni se fue. Medido: la misma tabla leida de SQLite, que
# guarda un `Date` como numero, y en memoria publicaba `fecha_futura` aparecido.
# Una columna de texto no entra: pasarla a numero resuelve de verdad sus
# espacios o sus mayusculas, y lo que se dejo de mirar ya sale `no_evaluado`
# (`.declinados_por_cambio_de_tipo()`).
.politicas_otro_tipo_deriva <- function(anterior, actual, mapa_a, mapa_b, comunes) {
  salida <- list()
  if (!all(vapply(list(anterior, actual), function(x) {
    "tipo_declarado" %in% names(x$columnas)
  }, logical(1L)))) return(salida)
  lugares_a <- match(comunes, mapa_a$clave)
  lugares_b <- match(comunes, mapa_b$clave)
  familias <- function(perfil, indices) {
    vapply(as.character(perfil$columnas$tipo_declarado[indices]),
           .familia_tipo_deriva, character(1L), USE.NAMES = FALSE)
  }
  familias_a <- familias(anterior, mapa_a$indice[lugares_a])
  familias_b <- familias(actual, mapa_b$indice[lugares_b])
  for (i in which(familias_a != familias_b & familias_a != "texto" &
                  familias_b != "texto")) {
    lugar_a <- lugares_a[[i]]
    lugar_b <- lugares_b[[i]]
    a <- as.list(anterior$columnas[mapa_a$indice[[lugar_a]], ])
    b <- as.list(actual$columnas[mapa_b$indice[[lugar_b]], ])
    if (!.otra_familia_de_tipo_deriva(a, b)) next
    salida[[length(salida) + 1L]] <- list(
      argumentos = "tipo_declarado", fila = NA_character_, tipos = "todos",
      excepto = .TIPOS_HALLAZGO_IGUAL_CON_OTRO_GUARDADO_DERIVA,
      columnas = .nombres_para_operar(c(
        mapa_a$original[[lugar_a]], mapa_b$original[[lugar_b]]
      )),
      solo_hallazgos = TRUE,
      motivo = paste0(
        "cambi\u00f3 el tipo declarado de la columna (de `", a$tipo_declarado, "` a `",
        b$tipo_declarado, "`), y este diagn\u00f3stico no se calcula igual con los dos"
      )
    )
  }
  salida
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
      evaluados_contables = numeric(), miembros = character(),
      stringsAsFactors = FALSE
    ))
  }
  x <- .con_los_pares_sin_mostrar_deriva(x, perfil)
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
  # Las columnas de cada hallazgo, como lista y no como texto: el texto une
  # los nombres con comas, y partirlo de vuelta rompe un nombre con una coma o
  # con un blanco en el borde (`.miembros_hallazgo_deriva()`).
  nombres_perfil <- if (is.data.frame(perfil$columnas)) {
    as.character(perfil$columnas$columna)
  } else character()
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
      miembros = .miembros_hallazgo_deriva(
        perfil, x[elegido, , drop = FALSE], miembros_por_fila[[elegido]],
        nombres_perfil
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

# Si el resumen SQL conto una columna sobre el universo que su perfil declara, con
# `aplicabilidad` o con `columnas_opcionales`. Lo dice el resumen, por columna, en
# `meta$politica_ausencia`; uno que no la aplicaba no trae ese campo, y sus
# `NULL` cuentan filas que la regla excluye. Medido: 2.900 filas fuera del
# universo daban `faltantes 0 -> 0,9667 / error`. `NA` si no declara nada: el
# universo es toda la tabla.
.universo_declarado_en_sql_deriva <- function(lado, columna) {
  de <- function(x) .nombres_para_operar(as.character(x))
  clave <- .nombres_para_operar(columna)
  meta <- if (is.list(lado$perfil)) lado$perfil$meta
  declaradas <- Filter(function(campo) clave %in% de(meta[[campo, exact = TRUE]]), c(
    aplicabilidad = "declaracion_aplicabilidad",
    columnas_opcionales = "columnas_opcionales"
  ))
  if (!length(declaradas)) return(NA)
  politica <- lado$resumen$meta[["politica_ausencia", exact = TRUE]]
  aplicables <- .cifra_sql_dbi(lado$resumen, columna, "n_aplicables")$valor
  if (!is.list(politica) || clave %in% de(politica$sin_universo) ||
      !isTRUE(is.finite(suppressWarnings(as.numeric(aplicables))))) return(FALSE)
  pendientes <- politica$sin_aplicar
  all(vapply(names(declaradas), function(cual) {
    clave %in% de(politica[[cual, exact = TRUE]]) && !(
      is.data.frame(pendientes) &&
        any(pendientes$politica %in% cual & de(pendientes$columna) %in% clave)
    )
  }, logical(1L)))
}

# La proporcion de faltantes de un lado, con la definicion de lupa: los `NULL`
# y los disfrazados. Si las filas del lado son la tabla entera, la del perfil.
# Si es una muestra de una base, los `NULL` los cuenta el motor sobre toda la
# tabla y, cuando la cuenta nueva no esta disponible, los disfrazados se
# estiman sobre la muestra. La fila SQL nueva se usa solo si sus dos partes y
# su denominador son comparables sobre la tabla completa: con una declaracion de
# aplicabilidad, si el motor tambien conto las filas donde se cumple
# (`.universo_declarado_en_sql_deriva()`). Si no, queda la estimacion de la
# muestra entera.
.faltantes_lado_deriva <- function(lado, fila, columna) {
  propio <- fila[["prop_faltantes_totales"]]
  estimado <- list(
    valor = propio, universo = if (isTRUE(lado$cubre)) "tabla_completa" else "muestra",
    nulos = NA_real_, disfrazados = NA_real_,
    cotas = if (isTRUE(lado$cubre)) c(propio, propio) else {
      .proporcion_de_muestra_dbi_deriva(propio, lado)
    }
  )
  # La cifra nueva vive en el resumen SQL y conserva el universo de la tabla.
  # Solo se usa si las tres partes llegan calculadas sobre la tabla completa;
  # una muestra no puede convertirse en cifra de tabla por tener un resumen.
  if (!is.null(lado$resumen)) {
    disfrazados_sql <- .cifra_sql_dbi(
      lado$resumen, columna, "n_faltantes_disfrazados"
    )
    nulos_sql <- .cifra_sql_dbi(lado$resumen, columna, "n_faltantes")
    en_su_universo <- .universo_declarado_en_sql_deriva(lado, columna)
    total_sql <- .cifra_sql_dbi(lado$resumen, columna, "n")
    estados <- lapply(list(disfrazados_sql, nulos_sql, total_sql), function(x) {
      .motivo_cifras_sql_no_comparables(x, x)
    })
    n_total <- suppressWarnings(as.numeric(if (isTRUE(en_su_universo)) {
      .cifra_sql_dbi(lado$resumen, columna, "n_aplicables")$valor
    } else total_sql$valor))
    nulos <- suppressWarnings(as.numeric(nulos_sql$valor))
    disfrazados <- suppressWarnings(as.numeric(disfrazados_sql$valor))
    if (all(vapply(estados, is.na, logical(1L))) &&
        identical(disfrazados_sql$alcance, "tabla_completa") &&
        length(n_total) == 1L && is.finite(n_total) && n_total > 0 &&
        length(nulos) == 1L && is.finite(nulos) &&
        length(disfrazados) == 1L && is.finite(disfrazados) &&
        !isFALSE(en_su_universo)) {
      return(list(
        valor = (nulos + disfrazados) / n_total,
        universo = "tabla_completa", filas = n_total,
        nulos = nulos / n_total,
        disfrazados = disfrazados / n_total,
        cotas = rep((nulos + disfrazados) / n_total, 2L)
      ))
    }
  }
  if (isTRUE(lado$cubre) || is.null(lado$resumen)) return(estimado)
  nulos <- .cifra_sql_dbi(lado$resumen, columna, "prop_faltantes")
  de_tabla <- is.na(.motivo_cifras_sql_no_comparables(nulos, nulos)) &&
    is.numeric(nulos$valor) && isTRUE(is.finite(nulos$valor))
  disfrazados <- .valor_columna_deriva(fila, "prop_faltantes_disfrazados")
  # El denominador tiene que ser el mismo en las dos partes: con una politica
  # declarada, el universo que el motor tambien aplico; sin ella, todas las filas.
  # Que la muestra no tenga filas excluidas no alcanza: la tabla puede tenerlas.
  mismo_denominador <- if (is.na(en_su_universo)) isTRUE(
    .valor_columna_deriva(fila, "n_aplicables") == .valor_columna_deriva(fila, "n")
  ) else en_su_universo
  if (!de_tabla || !is.finite(disfrazados) || !mismo_denominador) {
    return(estimado)
  }
  cotas <- .faltantes_de_la_tabla_deriva(
    lado, fila, columna, if (is.na(en_su_universo)) "n" else "n_aplicables"
  )
  # Con una sola cuenta posible, es la de la tabla.
  if (cotas[[1L]] == cotas[[2L]]) {
    return(list(
      valor = cotas[[1L]], universo = "tabla_completa", nulos = nulos$valor,
      disfrazados = cotas[[1L]] - nulos$valor, cotas = cotas
    ))
  }
  list(
    valor = nulos$valor + disfrazados, universo = "mixto",
    nulos = nulos$valor, disfrazados = disfrazados, cotas = cotas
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

# Las familias cuyos valores son otros datos escritos de otra manera: un numero,
# una fecha, un logico, un texto. Los demas tipos -una geometria de puntos que
# pasa a mezclar lineas- cambian con los datos.
.FAMILIAS_DE_TIPO_DERIVA <- c("numero", "fecha", "logico", "texto")

# Si una columna cambio de familia de tipo entre dos perfiles. `a` y `b` son sus
# filas. Una columna sin ningun valor no tiene tipo: R guarda como logica la que
# llega vacia, y lo que aparece cuando trae datos es de los datos.
.otra_familia_de_tipo_deriva <- function(a, b) {
  familias <- c(.familia_tipo_deriva(a$tipo_declarado), .familia_tipo_deriva(b$tipo_declarado))
  vacia <- function(fila) {
    presentes <- suppressWarnings(as.numeric(c(fila[["n"]], fila[["n_faltantes"]])))
    length(presentes) == 2L && isTRUE(presentes[[1L]] - presentes[[2L]] <= 0)
  }
  all(familias %in% .FAMILIAS_DE_TIPO_DERIVA) && familias[[1L]] != familias[[2L]] &&
    !vacia(a) && !vacia(b)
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
  sin <- list(de_muestra = character(), distinta = character(), ajena = list())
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
  ajena <- list()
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
      next
    }
    # Dos muestras que deciden lo mismo pueden no decidir lo de la tabla.
    motivo <- c(
      if (de_los_valores(anterior, indice_a)) {
        .tipo_ajeno_a_la_columna_deriva(anterior, indice_a, lecturas$a)
      } else NA_character_,
      if (de_los_valores(actual, indice_b)) {
        .tipo_ajeno_a_la_columna_deriva(actual, indice_b, lecturas$b)
      } else NA_character_
    )
    if (all(is.na(motivo))) next
    ajena[unique(nombres)] <- list(list(
      motivo = paste(paste0(
        "en el perfil ", c("anterior", "nuevo"), ", ", motivo
      )[!is.na(motivo)], collapse = "; "),
      fecha = startsWith(compuerta(anterior, indice_a)$tipo, "fecha")
    ))
  }
  list(de_muestra = unique(de_muestra), distinta = unique(distinta), ajena = ajena)
}

# Por que no se afirma lo que condiciona la compuerta de una columna
# (`.compuertas_deriva()`): no es la misma en los dos perfiles o, con `ajeno`
# (`.tipo_ajeno_que_condiciona_deriva()`), es la misma y no es la de la columna
# entera. `que` es lo que condiciona.
.motivo_compuerta_deriva <- function(que, ajeno = NA_character_) {
  if (!is.na(ajeno)) {
    return(paste0(
      "el tipo inferido de la columna, que condiciona ", que, ", puede no ser el",
      " de la columna entera: ", ajeno
    ))
  }
  paste0(
    "lo que el perfil decide sobre la muestra para esta columna -el tipo",
    " inferido, los formatos de fecha y su estado-, que condiciona ", que,
    ", no es lo mismo en los dos perfiles"
  )
}

# Las cuentas de la tabla de formatos de fecha de un perfil: cuantos valores
# de la muestra lee cada formato. No entran en la compuerta.
.CUENTAS_FORMATOS_FECHA_DERIVA <- c(
  "n", "proporcion", "n_inequivocos", "n_ambiguos"
)

# Si una fila de la comparacion -o un hallazgo- es de alguna de las columnas
# de `nombres`. Un hallazgo de varias columnas las trae separadas por comas.
.columna_entre_deriva <- function(columna, nombres, miembros = NULL) {
  if (!length(nombres) || !length(columna)) return(FALSE)
  columna <- as.character(columna[[1L]])
  if (is.na(columna)) return(FALSE)
  # Con las columnas del hallazgo como lista (`.miembros_hallazgo_deriva()`),
  # se miran esas; si no se supo de que columnas es, cuenta como que esta.
  if (!is.null(miembros)) {
    miembros <- as.character(miembros[[1L]])
    if (is.na(miembros)) return(TRUE)
    partes <- c(columna, strsplit(miembros, .SEPARADOR_MIEMBROS_DERIVA,
                                  fixed = TRUE)[[1L]])
    return(any(.nombres_para_operar(partes) %in% nombres))
  }
  partes <- c(columna, trimws(strsplit(columna, ",", fixed = TRUE)[[1L]]))
  any(.nombres_para_operar(partes) %in% nombres)
}

# Separa las columnas de un hallazgo en `miembros`: un caracter de control que
# un nombre de columna no lleva.
.SEPARADOR_MIEMBROS_DERIVA <- "\036"

# Las columnas de un hallazgo, unidas con `.SEPARADOR_MIEMBROS_DERIVA`, o `NA`
# si no se sabe cuales son. Salen de la traza (`columnas`, para los de varias
# columnas), de las columnas de los duplicados aproximados, de los miembros de
# un grupo de columnas iguales, o del nombre si es una columna del perfil; un
# nombre que une varios solo se parte si cada parte es, entera, una columna.
.miembros_hallazgo_deriva <- function(perfil, fila, miembros_duplicadas,
                                      nombres_perfil) {
  columna <- as.character(fila$columna[[1L]])
  if (is.na(columna)) return(NA_character_)
  unir <- function(x) paste(as.character(x), collapse = .SEPARADOR_MIEMBROS_DERIVA)
  tipo <- as.character(fila$tipo_hallazgo[[1L]])
  traza <- if ("trazabilidad" %in% names(fila)) fila$trazabilidad[[1L]] else NULL
  if (is.list(traza) && is.character(traza$columnas) && length(traza$columnas)) {
    return(unir(traza$columnas))
  }
  if (tipo %in% c("duplicados_exactos_columnas", "duplicados_exactos_normalizados",
                  "duplicados_aproximados")) {
    columnas <- perfil[["duplicados_aproximados", exact = TRUE]][["columnas", exact = TRUE]]
    if (is.character(columnas) && length(columnas)) return(unir(columnas))
  }
  if (identical(tipo, "columnas_duplicadas") && length(miembros_duplicadas)) {
    return(unir(miembros_duplicadas))
  }
  claves <- .nombres_para_operar(nombres_perfil)
  if (.nombres_para_operar(columna) %in% claves) return(columna)
  for (separador in c(", ", ",")) {
    partes <- strsplit(columna, separador, fixed = TRUE)[[1L]]
    if (length(partes) > 1L && all(.nombres_para_operar(partes) %in% claves)) {
      return(unir(partes))
    }
  }
  NA_character_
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
                                          compuerta_distinta = FALSE,
                                          tipo_ajeno = NA_character_) {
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
  frena <- !is.na(tipo_ajeno) || (
    isTRUE(compuerta_distinta) && !tipo %in% .TIPOS_HALLAZGO_SIN_COMPUERTA_DERIVA
  )
  if (frena && !(sin_cubre && isTRUE(lectura_con$cubre))) {
    nombre_con <- if (identical(nombre_sin, "anterior")) "nueva" else "anterior"
    return(list(afirma = FALSE, motivo = paste0(
      if (sin_cubre) leyo(lectura_con, nombre_con) else {
        leyo(lectura_sin, nombre_sin)
      },
      " y ", .motivo_compuerta_deriva("este diagn\u00f3stico", tipo_ajeno), ": ",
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
#'   objeto de [perfilar_dbi()] cuya muestra no cubre la tabla y cuyo resumen no
#'   contó los disfrazados: los `NULL` que cuenta el motor más los disfrazados
#'   estimados sobre la muestra—.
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
#' vio no es algo que se fue ni algo que llegó.
#'
#' **Una muestra prueba que lo que leyó existe, nunca que algo falta, y de una
#' proporción —o de lo que el perfil decide con ella: una severidad, un tipo, que
#' un patrón sea raro— sólo lo que vale para todas las tablas de las que pudo
#' salir.** Lo que sigue vale entre dos perfiles en memoria y entre un objeto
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
#' Que los dos perfiles decidan lo mismo tampoco alcanza: con el 79 % de una
#' columna de texto en números, dos muestras pueden inferir `doble` y la tabla
#' entera es de texto. El perfil trae con qué saberlo, porque el resumen se
#' calcula sobre la columna entera y cuenta los valores que no cumplen el tipo
#' (`n_valores_excluidos_resumen`). Si lo cumple menos del 80 % que exige
#' [inferir_tipo()], o esas cuentas no lo deciden y la muestra tampoco lo
#' prueba, lo que sólo existe con ese tipo sale `no_comparable`: el rango, el
#' alcance del resumen, la media y la dispersión, los atípicos, las fechas y las
#' horas inválidas y los demás diagnósticos de números y de fechas —con un tipo
#' de fecha, también los faltantes, que suman los centinelas de fecha
#' escritos—. Los que salen igual con cualquier tipo, como la cardinalidad alta
#' o un número escrito como texto, se comparan como siempre.
#'
#' Si además las dos lecturas son de distinta cantidad de filas y alguna es una
#' muestra —otra `muestra`, otro `max_celdas_muestra`, otra cantidad de
#' columnas, o una tabla que cruzó el tope—, la salida agrega la fila `muestra
#' / no_comparable`, con las filas leídas y el total de cada tabla. Nada se
#' quita. Rangos, cardinalidades, faltantes, vocabulario y derivas salen de la
#' columna entera y se comparan como siempre, con la salvedad de esas
#' decisiones. También la severidad y la cuenta de un hallazgo que sigue, si su
#' diagnóstico lee la columna entera. Las de uno que lee la muestra —un valor
#' fuera de dominio, una fecha futura— salen de la proporción de lo leído, y su
#' cambio se afirma con la regla de las proporciones (abajo). Cinco valores son
#' los que hacen falta para decidir si una regla de dominio inferida falla en
#' valores sueltos o en la columna entera: de una muestra con menos no se
#' afirma el cambio de una lectura a la otra, ni si con las cotas de su
#' proporción la tabla puede quedar del otro lado del tope que las separa.
#'
#' Los patrones se buscan en las filas leídas, así que uno que está en un solo
#' perfil sale `aparecido` sólo si la lectura anterior cubría su tabla y
#' `desaparecido` sólo si la cubre la nueva. Si no, y las cotas de las dos
#' lecturas (abajo) prueban que su proporción cambió en las tablas, sale
#' `modificado` con el patrón en los dos valores: la tabla que no se leyó entera
#' puede tenerlo en las filas que no se leyeron. Si no lo prueban, o el cambio
#' no llega a `umbral_cambio`, sale `no_comparable` con sus dos valores, y no es
#' un `error`. Vale también con
#' la misma cantidad de filas leídas, y entonces sin fila `muestra`: dos
#' muestras del mismo tamaño no son las mismas filas cuando la tabla cambió
#' —una fila vieja sale de la muestra desplazada por una nueva, y entra cuando
#' otras cambian o se van—. La proporción de uno que está en los dos es la de
#' las filas leídas: con esa cuenta, la de la tabla puede estar entre dos cotas,
#' y el cambio se afirma si las de una entrega y las de la otra no se tocan (al
#' nivel 0,001, con la distribución hipergeométrica: cuenta cuántas filas
#' quedaron sin leer). Si se tocan, la diferencia cabe en lo que cambia una
#' muestra de las mismas filas a otra, y la fila sale `no_comparable` con su
#' `delta`, su severidad y las cotas. Con 100.000 filas leídas, la `muestra` por
#' omisión, las cotas están a menos de un punto; con 35, a más de veinte. La
#' severidad de un cambio afirmado es la del cambio que esas cotas prueban y no
#' la de `delta`: si la muestra ve 20,2 puntos y prueba 17,5, es `sospechoso`, y
#' `evidencia` lo dice.
#'
#' Que un patrón sea **raro** también es un juicio sobre esa proporción: el que es
#' el 4 % de una muestra puede ser el 6 % de la tabla, y no ser raro. Un
#' `patron_raro` de una muestra sale `aparecido` o `resuelto`, contra una
#' lectura que cubre su tabla, sólo si alguno de sus patrones es raro y el
#' dominante lo es con las cotas del 99 %; y el cambio de su cuenta, si las de
#' una entrega y las de la otra no se tocan.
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
#' que está más arriba, que la evita en lugar de detectarla.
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
#' intercambian su peso sin que aparezca ni desaparezca ninguno no dan fila de
#' vocabulario. El cambio de la distribución lo mide `deriva_categorias`, más
#' abajo.
#' No se compara el vocabulario de una columna con cardinalidad alta —con el
#' mismo criterio que su hallazgo `alta_cardinalidad`— ni el de una cuyos valores
#' son todos distintos, que es un identificador y renueva sus valores en cada
#' entrega, ni el de una con valores de más de 64 caracteres, que es texto.
#' **Límite declarado**: el vocabulario se guarda hasta 20 valores distintos. Si
#' un lado tiene más de 20, la fila dice `no_comparable` con severidad `ok`; si
#' los dos tienen más de 20 no hay fila de vocabulario, así que una columna de
#' 21 valores que reemplaza uno solo de ellos, o todos por otros de la misma
#' forma, puede no dar ninguna fila. Un perfil sin `general$vocabulario` se
#' declara con la fila de campos ausentes: `sospechoso` si es de la 0.1.2 o
#' anterior, que no lo guardaban, y `error` si su versión sí. El de una columna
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
#'   De los pares de `duplicados_aproximados` —cada uno es un hallazgo— se
#'   compara cuántos hay: los pares por fila, con los mismos umbrales, y sólo si
#'   el cambio también supera el que explica el tamaño de la tabla (los pares
#'   por par posible, que tienen que cambiar al menos 1,25 veces) y el que
#'   explica cómo se agrupan: una fila más en un grupo de cincuenta iguales son
#'   cincuenta pares más. Si un perfil de una versión anterior no dice cómo se
#'   agrupan, la fila sale `no_comparable`. Cuentan todos los que halló la búsqueda, no los que el
#'   perfil muestra (`max_resultados`): que los más cercanos dejen a los demás
#'   fuera de los que se muestran no los hace `resuelto`. Con LSH del lado que
#'   tiene menos, si el otro no buscó igual, la fila sale `no_comparable`.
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
#' `modificado` y `delta` es esa cota. De un patrón que no está en ninguno de los
#' dos resúmenes no se sabe nada: si alguno puede tener `umbral_cambio` de los
#' valores o más, una fila `no_comparable` de la columna, sin patrón, lo dice
#' con lo que puede tener a lo sumo. Con los veinte patrones por omisión no pasa.
#'
#' La **cardinalidad** no tiene una dirección buena: que caiga la tasa de
#' valores distintos de un identificador es un deterioro, y que suba la de una
#' columna de categorías también. Por **decisión**, un cambio significativo de
#' cardinalidad es `sospechoso` en los dos sentidos. Los faltantes sí la
#' tienen: que bajen es una mejora y queda `ok`.
#'
#' Una columna que cambia de **familia de tipo** —una fecha que llega como los
#' días que la cuentan, un lógico como 0 y 1— tiene su fila de tipo, con
#' severidad `error`. No tiene otro rango ni otros problemas: son otros los
#' diagnósticos que corren. El rango sale `no_comparable` con los dos valores,
#' porque días y fechas no se comparan, y también los hallazgos que sólo
#' encuentra uno de los dos tipos, como una fecha futura o un posible dato
#' personal. Los que salen iguales con cualquiera —faltantes, constantes,
#' atípicos, claves repetidas— se comparan como siempre. Pasa al comparar una
#' tabla de SQLite, que guarda fechas y lógicos como números, con la misma en
#' memoria o en otro motor. Una columna que llegó sin ningún valor no tiene tipo,
#' y se compara como siempre.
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
#' otros parámetros, también con otro `bloquear_por` o con las columnas en otro
#' orden, la fila `configuracion_duplicados_aproximados` lo declara y lo que
#' encontraron no se afirma—; la descripción nombra el argumento. Con la
#' estrategia LSH, la que usa `"auto"` con más de 10.000 filas, un par cercano
#' que no está puede ser uno que LSH no vio. Que vea un par depende sólo de sus
#' dos textos, así que entre dos perfiles que buscaron igual —la misma
#' `lsh_version_busqueda` y los mismos parámetros, en
#' `perfil$duplicados_aproximados$alcance`— se afirma que apareció o que se
#' resolvió, de los que esa búsqueda ve. Contra la comparación de todos los pares,
#' que es la de una tabla más chica, o contra un perfil de la 0.1.2 o anterior, no
#' se afirma. Al revés, un hallazgo que
#' aparece porque el perfil nuevo encendió o declaró lo que lo habilita sigue
#' saliendo `aparecido`, y su descripción dice que el anterior no lo evaluaba.
#' Lo que un diagnóstico decide en una columna donde la cobertura de alguno de
#' los dos perfiles dice que no recorrió todo su insumo —le faltaba un paquete
#' opcional, como `stringdist`, o un tope lo cortó: `max_largo_valor_vocabulario`,
#' que deja afuera los textos más largos y forma los patrones sin ellos,
#' `max_trabajo_vocabulario`, los topes de la búsqueda de dependencias
#' funcionales, de las relaciones de orden y aritméticas, de la ausencia
#' estructural y de la geometría (la lista, en `cobertura_diagnosticos` de
#' [perfilar()])— se afirma sólo si el perfil que no lo tiene prueba que
#' tampoco estaba en lo que no miró. Sin esa prueba, un hallazgo que aparece, se
#' resuelve o cambia, y los patrones de esa columna, salen `no_comparable` con
#' el motivo, y uno que ya no está, `no_evaluado`; la cobertura nombra lo que
#' faltó en `dependencia`. Que los dos perfiles hayan dejado afuera lo mismo no
#' es una prueba: el mismo documento con `&amp;` en las dos entregas esconde la
#' misma entidad en las dos.
#' De los textos más largos que `max_largo_valor_vocabulario` la prueba la da el
#' perfil: guarda, por diagnóstico, si alguno puede tener un carácter de
#' control, un salto de línea, una entidad HTML, texto mal decodificado, una
#' forma Unicode partida o una variante de mayúsculas —con la misma búsqueda
#' que usa el diagnóstico para descartar valores, que se equivoca sólo hacia
#' «puede»—, y los patrones que tienen, sin decir ningún valor. Un documento
#' limpio no frena nada. La proporción de un patrón es la de la columna entera,
#' con los textos que no entraron: es la que se compara, y por eso puede no ser
#' la que muestra el resumen del perfil; la cuenta de `patron_raro`, igual. Se
#' guardan los cincuenta patrones más frecuentes de esos textos, de hasta cien
#' caracteres, y de los demás una huella y cuántas filas los tienen: alcanza para
#' saber si uno apareció, se fue o cambió su proporción, y la fila lo dice sin
#' escribirlo (`[patrón que el perfil no escribe]`). Si uno que se compara
#' puede ser de los que no entraron en la lista o no se leyeron enteros, o quedó
#' por debajo de un resumen lleno, se afirma lo menos que cambió, si alcanza el
#' umbral, y si no sale `no_comparable`. Ningún cambio que alcance
#' `umbral_cambio` queda sin una fila: si uno de los perfiles no guarda con qué
#' comparar —una columna protegida, una versión anterior— y esos textos pesan lo
#' bastante, una fila lo dice. En una
#' columna protegida no se guarda nada que distinga un texto de otro: ni sus
#' patrones ni qué puede haber en ellos, y lo que el corte decide no se afirma.
#' No hay prueba de los duplicados aproximados en un texto largo, ni del
#' vocabulario recortado por `max_trabajo_vocabulario`, ni
#' de la geometría recortada por su presupuesto, ni en un perfil guardado por
#' una versión que no la registraba. La 0.1.2 y las anteriores escribían la fila de
#' cobertura sin nombrar el tope: si su motivo dice que la búsqueda no llegó al
#' final, frena ese diagnóstico en las columnas que nombra (los de la ausencia,
#' en toda la tabla); si explica que no aplicaba, o por qué no publicó algo que
#' sí miró, no frena nada. De los topes de la ausencia la prueba es
#' correr lo que quedó afuera sin su p-valor, que es lo que cuesta: un par de
#' columnas que no alcanza el efecto mínimo no puede dar el hallazgo, ni una
#' columna sin ausencias suficientes, ni cambia un bloque de faltantes conjuntos
#' una que no falta en sus filas. Si una columna que quedó afuera cambia lo que
#' un diagnóstico le deja al siguiente —la cubre un bloque, o la explica otra—,
#' se frenan las columnas donde eso cambia el hallazgo y no toda la tabla. En una
#' tabla muy grande no se prueba y no se afirma. Si a los dos perfiles les faltó el mismo paquete opcional, se compara
#' lo que los dos buscaron.
#' Un corte frena sólo lo que pudo esconder, inventar o contar mal. El
#' presupuesto de geometrías decide las inválidas y las que caen fuera del
#' dominio; el CRS sin declarar, los tipos mezclados y las vacías se leen de la
#' columna entera y se comparan, salvo que la columna llegue como texto o WKB,
#' donde deja valores sin leer. Un texto largo que aparece no frena el carácter
#' de control, la entidad HTML o la variante de mayúsculas que se encontró en
#' los otros valores. El presupuesto de pares de las dependencias frena los
#' pares que no comparó, en el sentido en que no los comparó. Y el tope de un
#' diagnóstico de la ausencia frena también los que corren después de él: una
#' columna que no entró en los faltantes conjuntos se publica como ausencia
#' estructural.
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
#' de configuración, acota el trabajo y lo declara en `cobertura_diagnosticos`
#' —su cambio, en la fila `configuracion_limites`, si cortó en alguno de los dos
#' perfiles—, o no cambia los hallazgos. Una vara que uno de los dos perfiles no registra
#' —todas las versiones publicadas las registran— no se compara en esa fila: se
#' declara en otra, `no_registrado`, y no se afirma ningún hallazgo (no se
#' sabe cuál movió).
#' Una política que decide todo en una columna decide también sus medidas, y
#' las que puede mover salen `no_comparable` con sus dos valores si su fila se
#' publica. La regla de aplicabilidad las mueve todas: el rango, la cardinalidad,
#' los faltantes, el vocabulario, los patrones, el tipo inferido y la deriva de
#' la distribución. Una lista de centinelas o de cadenas de ausencia, los
#' faltantes, el alcance del resumen, el vocabulario, los patrones y la
#' distribución; la cardinalidad y el tipo, no, porque se miden sobre la celda
#' guardada. El rango, sólo si mueve un extremo: si el valor declarado es el
#' mínimo o el máximo del perfil que no lo declara, o si cae fuera del rango del
#' que lo declara, que no lo muestra porque lo sacó. Uno de adentro no lo mueve,
#' esté o no en la columna. Una columna opcional mueve sólo los faltantes, y una
#' fecha centinela, ninguna medida. Sobre la misma tabla,
#' otra regla mueve la media y las categorías sin que cambien los datos. La
#' regla de aplicabilidad, y una columna opcional, deciden las medidas sólo por
#' las filas que eligen, y sin regla el universo es la tabla entera: en una
#' columna donde los dos perfiles registran que no hubo filas `no_aplica` ni
#' indeterminadas —con dos reglas, con una de un solo lado, o opcional en uno y
#' sin celdas vacías en ninguno—, los dos leyeron la tabla entera, y las medidas
#' y la deriva de su distribución se comparan; sus hallazgos siguen la política.
#' La misma cantidad de filas afuera no alcanza, porque pueden ser otras. Que
#' dos columnas sean iguales lo decide sólo una ausencia declarada que cambió en
#' una de ellas, porque esas celdas se leen como `NA`. Es un
#' límite que una lista de centinelas que cambia con un número dentro del rango
#' de una columna, y ausente de sus datos, frene sus hallazgos y la deriva de su
#' distribución: el perfil no dice qué valores hay entre el mínimo y el máximo, y
#' un `outliers` que se resolvió de verdad sale `no_comparable`. Lo mismo con una
#' fecha declarada y `fecha_centinela`.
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
#' por el nombre de su columna, con los centinelas de la regla en cualquier
#' orden; el umbral, el método y `p` de `duplicados_aproximados`, sus pares
#' aproximados, y su largo máximo, también los exactos, salvo que el largo
#' máximo de las dos lecturas no supere ninguno de los dos topes (con el tope
#' en `Inf` el perfil no mide ese largo, y se acota con el largo de cada
#' columna por lo más que su normalización alarga un carácter); `columnas_opcionales`, en las columnas que entraron o salieron de
#' la declaración y tienen algún faltante, lo que se cuenta sobre las filas
#' —los faltantes y lo que los explica, la constancia, los faltantes
#' disfrazados, los espacios sobrantes, las fechas inválidas—, no lo que se
#' mide sobre los valores —atípicos, mayúsculas, patrones, cardinalidad,
#' Benford, dominio, ceros, negativos, fechas centinela o futuras—;
#' `aplicabilidad`, todos los hallazgos de las columnas que entraron, salieron
#' o siguen con otra regla; y `sentinelas_numericos`, `cadenas_ausencia` y
#' `centinelas_fecha`, los hallazgos de las columnas donde puede estar uno de
#' los valores que las dos listas tratan distinto —todos para los centinelas;
#' para las cadenas, todos salvo los espacios sobrantes y los invisibles, que
#' se cuentan sobre el texto de cada celda; para las fechas, todos salvo los
#' atípicos, las fechas futuras o inválidas, la cardinalidad, los casi
#' duplicados y el tipo, que una fecha centinela no cambia—. Ese valor se
#' busca entero y con el pliegue de la detección —sin mayúsculas ni blancos en
#' los bordes; `nana` no está en `banana`—: uno que el perfil contó como faltante
#' disfrazado o centinela está; uno que su lista declara y no contó, no está;
#' uno que no declara está si cae entre el mínimo y el máximo, entre las fechas
#' extremas o en el vocabulario de la columna (un número de más de quince
#' cifras escrito como texto, sólo si se escribe exacto, como lo cuenta el
#' perfil); y si el perfil no lo dice —el vocabulario no se guardó, la evidencia
#' muestra sólo los más frecuentes—, la columna se alcanza. Una cadena
#' incorporada (`N/D`) se cuenta con cualquier lista y no alcanza nada; un
#' centinela que está en las dos listas alcanza sólo si una lo declara y la
#' otra es la lista por omisión, que lo trata con otra reserva; y lo que está
#' fuera del universo aplicable no entra en ninguna cifra. Dos listas de
#' cadenas que la detección pliega igual (`"baja"` y `"BAJA"`) son la misma
#' política y no publican la fila; fuera de eso, una política se compara exacta
#' —un `maximo` de 100 contra uno de 100 + 1e-7 es otra—. Las columnas de un
#' hallazgo de varias columnas se leen de su lista y no de su nombre, que las
#' une con comas: una columna `"a "` o `"a,b"` es la que es.
#' Las cinco políticas que deciden qué es una ausencia —columnas opcionales,
#' aplicabilidad, centinelas, cadenas y fechas centinela— cambian también lo
#' que relaciona la ausencia de varias columnas: contar `"baja"` como ausencia
#' en `estado` mueve un grupo de faltantes conjuntos y quita la explicación de
#' la ausencia de otra columna que dependía de `estado`. Fuera de las columnas
#' que alcanzan, frenan la ausencia explicada (`posible_ausencia_estructural`,
#' `ausencia_dependiente`) de una columna cuya evidencia nombra una alcanzada, y
#' todos los faltantes conjuntos si alguna de esas columnas puede entrar en la
#' cuenta de grupos —puede tener suficientes ausencias en alguno de los dos
#' perfiles, con su configuración o con la del otro—, y con ellos la ausencia
#' explicada de las columnas de un grupo, que deja de explicarse aparte al
#' entrar en él. Una columna opcional con una sola ausencia no frena ningún
#' grupo. Los grupos se cuentan por patrón de filas, y el perfil no guarda las
#' filas de lo que una política cuenta en el otro perfil: no se frena menos
#' sin afirmar de más.
#' Una regla de aplicabilidad sólo se da por la misma que otra si se puede
#' certificar, y [perfilar()] registra al perfilar, en
#' `meta$huellas_aplicabilidad`, su nivel y su forma: nivel a si lee sólo
#' columnas de un tipo de base y constantes atómicas y llama sólo operadores y
#' funciones de R base puras —primitivas o sin `UseMethod()`, cuyo resultado
#' depende sólo de sus argumentos y no del locale, de las opciones ni del azar:
#' comparaciones, `!`, `&`, `|`, aritmética, `%in%`, `match()`, `is.na()`,
#' `is.finite()`, `c()`, `:`, `seq_len()`, `length()`, `abs()`, `round()`,
#' `sqrt()`, `ifelse()`, `[`, `names()` y pocas más—;
#' nivel b si además toma de afuera nombres que al perfilar valían un valor
#' atómico sin clase, que se escriben en la forma como constantes; nivel c todo
#' lo demás —una función del usuario o de otro paquete, una fórmula o una
#' función escrita dentro de la regla, una asignación, `get()`, un método
#' propio, una columna de otra clase que no sea un vector atómico de base,
#' ordenar textos (depende del locale; una fecha contra un texto escrito no:
#' `Ops.Date` lo lee como fecha), un
#' texto contra un número no entero (el número se escribe como texto según
#' `scipen` y `OutDec`; un entero no), una fecha-hora contra un texto, una
#' columna de texto o un factor, o en `%in%` (depende de la zona horaria), una
#' fecha contra una columna de texto (`as.Date()` elige el formato con el
#' primer valor, así que depende del orden de las filas), un texto no ASCII
#' sin marca de codificación (R lo lee según la sesión), `nchar()` (depende de
#' la codificación), una fecha contra una fecha-hora bajo un método de un
#' paquete, también con una cuenta en un lado (`fe + 1 > h`, `trunc(fe) <= h`:
#' el de `lubridate` lleva la fecha a la zona de la fecha-hora, que sin zona es
#' la de la sesión)—. `%in%`, `match()` o `is.element()` sobre algo con clase
#' sin `mtfrm()` propio, salvo un factor —una `difftime`, también dentro de
#' `abs()`, una columna etiquetada de `haven`, una clase sobre enteros—
#' comparan los textos que escribe `as.character()`: su método para esa clase
#' entra por su identidad. La regla se evalúa como en R, con las opciones de la
#' sesión —al perfilar, en la muestra de [perfilar_dbi()], en la remediación y
#' al medir sus partes—, y lo que elige son sus valores: un lógico con clase se
#' lee sin ella; lo que [perfilar()] evalúa del usuario —una regla, un método
#' de la clase de una columna— no deja cambiadas las opciones de la sesión, ni
#' la zona horaria (`TZ`) ni el locale. Una opción que agrega se quita, salvo
#' que en el medio se haya cargado un paquete, que puede agregar las suyas al
#' cargarse y necesitarlas.
#' `scipen` y `OutDec` escriben los números como texto: [perfilar()] los
#' registra con cada regla certificada, y si con ellos la regla eligió sobre
#' sus datos otras filas que con los neutros (`scipen = 0`, `OutDec = "."`).
#' La identidad no sale de los datos: dos perfiles con las mismas opciones
#' tienen la misma regla, elija lo que elija cada entrega. Con otras opciones,
#' la fila declara la regla con otra identidad (`cambia: OutDec=,, scipen=999`)
#' sólo si en alguno de los dos perfiles cambiaron lo que eligió; si no, cada
#' uno eligió lo que habría elegido con los neutros, y se comparan. Saberlo
#' cuesta evaluar la regla una vez más con los neutros, sólo con otras opciones
#' en la sesión. La clase y el tipo de cada parte de la regla no se
#' deducen de cómo se escribe: al perfilar, cada parte se evalúa sobre las
#' primeras mil filas de los datos (sin `[`, que en una clase puede devolver
#' otra) y lo que se decide —los métodos, qué se reescribe, qué se compara
#' como texto— se decide con la clase que da; una parte que sobre ellas no se
#' puede evaluar (`x[[1200]]`) se evalúa sobre los datos enteros, y lo que
#' tampoco así deja la regla en nivel c. Una clase que depende de filas
#' posteriores a esas mil no se ve. Los métodos que la regla despacha sobre esas clases
#' —los de cada función que llama y su grupo, y `as.Date.character()` para
#' una fecha contra un texto escrito— entran en la forma por su identidad. Lo
#' que despacha cada función no se escribe a mano: se enumeró por construcción,
#' con una clase que define un método para cada genérica de R y conserva la
#' clase en lo que devuelve, para ver también lo que se despacha después
#' —`[` tras `rep()` en `ifelse()`, `!` tras `|` en `xor()`, `mtfrm()` y `[` en
#' `is.element()`, `as.Date()` en `c()`—; sola y sobre `Date`, `POSIXct`,
#' `difftime` y `factor`, con uno y con dos argumentos con clase, en R 4.2.0 a
#' 4.6.2. Una prueba lo rehace. Uno
#' de R base no se anota; uno de un paquete, con el paquete, su versión, la
#' huella de su código y la identidad de la instalación del paquete: el md5 de
#' los archivos de su carpeta instalada que su código puede ejecutar o leer
#' —su base de código R con `sysdata.rda`, el compilado, `data/` y lo que vino
#' de `inst/`, con sus archivos ocultos— y la misma identidad de cada paquete
#' de `Depends` e `Imports` de su `DESCRIPTION`, hasta el final de la cadena.
#' También las opciones de la sesión que el método lee con `getOption("x")` u
#' `options("x")`, en su código o en el de las funciones de su paquete que llama
#' —también con el nombre entre comillas, como en `do.call("f", ...)`—, con la
#' huella del valor que tenían al perfilar: `bit64`, por ejemplo, lee
#' `integer64_semantics`. Una opción o una función cuyo nombre se calcula al
#' correr no se ve.
#' Entran también `doc/`, `html/`, `INDEX`, las noticias y lo que el paquete
#' escribe en su carpeta después de instalado: el código puede leerlos, y si lo
#' escrito cambia, la fila declara (de las 422 carpetas instaladas de una
#' máquina de trabajo, 2 escriben adentro). No entra lo que cambia cada vez que
#' se instala el mismo fuente —medido instalándolo dos veces—: la ayuda
#' (`help/`, que guarda la carpeta temporal de la instalación),
#' `Meta/package.rds`, los campos del `DESCRIPTION` que dicen cuándo y cómo se
#' construyó o instaló (`Built`, `Packaged`, `Date/Publication`, `Repository`,
#' los `Remote*`) y el archivo `MD5`. Es un límite: un método que lea su ayuda o
#' esos campos puede cambiar sin que cambie la identidad. Un archivo de más en la raíz de la carpeta instalada cuenta como
#' lo que vino de `inst/`, porque no se distingue de él y el código lo puede
#' leer con `system.file()`. Sale sólo de
#' lo instalado: lo que esté cargado en la sesión, un método que otro paquete
#' registre para otra clase o el locale no la cambian; un método que otro
#' paquete registre para la clase que la regla usa, sí. Dos instalaciones que
#' se comportan distinto dan otra. Reinstalar el mismo fuente en la misma
#' biblioteca da la misma identidad a la base de código R; el compilado sale
#' igual si se compila en la misma carpeta, y distinto desde un paquete
#' comprimido (la carpeta temporal donde se compila queda en el compilado). El
#' mismo fuente instalado en otra biblioteca da otra base de código R, porque
#' guarda la carpeta donde se instaló. En los dos casos la fila declara. No
#' cubre el estado de la sesión que un método lee —una opción con un nombre
#' calculado, variables de entorno, la zona horaria, el idioma y el orden de los
#' textos, la semilla—,
#' lo que lea fuera de su carpeta y de las de sus dependencias declaradas —un
#' paquete sólo de `Suggests` o que no declara, un archivo del sistema—, un
#' método que otro paquete registre para una genérica que el método llama por
#' dentro, una función del paquete cambiada en la sesión (con
#' `assignInNamespace()`) que no sea el método mismo, un paquete reinstalado
#' mientras la sesión lo tiene cargado (la identidad sale de los archivos y lo
#' que corre, de lo cargado), ni R mismo
#' (`lubridate`, por ejemplo, registra `==.Date`); uno escrito fuera de un
#' paquete deja la regla en nivel c, porque su entorno puede cambiar sin que
#' cambie su código. Igual una función de la lista que un paquete adjunto tapa
#' (`bit64` tapa `%in%`, `match()`, `is.element()` y `:`; `terra`, `%in%`,
#' `match()`, `isTRUE()` e `isFALSE()` con genéricas S4): entra por su
#' identidad y por la del método que despacha para las clases de sus
#' argumentos; `base::match()` es siempre la de base. Y una columna con una clase de un paquete sobre un vector
#' atómico de base —`IDate` de `data.table`, una fecha sobre enteros; no un
#' objeto S4, cuyos métodos S4 no se revisan— se lee
#' como el tipo de base que hereda, con los métodos que la regla despacha para
#' su clase. La misma regla con otro método —otro paquete, otra versión o sin
#' él— es otra. Dos reglas certificadas son la misma si su forma canónica es
#' el mismo texto: sin paréntesis ni llaves de sobra, con los lados de `==` y
#' `!=` y las partes de `&` y `|` en cualquier orden, `x > 0` igual a `0 < x`,
#' `!(x <= 50)` igual a `50 < x`, y `x > 0L` igual a `x > 0` si `x` es
#' numérica. Una comparación se reescribe sólo si sus dos lados despachan las
#' comparaciones de R base: un método de un paquete puede decidir por la
#' operación (que `!=` no sea la contraria de `==`), así que con `lubridate`
#' cargado `fe > 20458` y `20458 < fe` son dos reglas. Cada constante entra como la huella de su valor, que distingue el
#' tipo, `NA` de `NaN`, los atributos, el signo del cero (`1/0` no es `1/-0`)
#' y la marca `bytes` de un texto, que R compara byte a byte; `latin1` y UTF-8
#' son el mismo texto, porque R los traduce al comparar. Una
#' regla de nivel c no se compara nunca, aunque se escriba igual: la fila sale
#' `no_comparable` con severidad `error` y dice que la regla usa algo que no se
#' puede comparar, y lo que decide en su columna no se afirma. Un perfil de una
#' versión anterior, sin la huella, sólo certifica el nivel a sobre columnas sin
#' clase: lo que la regla tomó de su entorno, y los métodos de un factor, una
#' fecha o una fecha-hora, no se pueden leer como eran al perfilar; si la regla
#' se escribe igual en los dos, la fila sale `no_comparable` con severidad
#' `sospechoso` y dice `huella: no_registrado` del lado que no la tiene, no que
#' la regla cambió. Escrita igual y con la misma forma, si sólo cambia lo que
#' lee —un método de un paquete con otra identidad u otra opción—, la fila sale
#' `no_comparable` con severidad `sospechoso`, dice que la regla es la misma y
#' pone en cada valor lo que cambió (`cambia:`): el método con su identidad
#' o, si su código es el mismo, el paquete de la cadena de sus dependencias
#' que cambió, con su versión. Con las mismas
#' columnas y otra regla certificada, la fila sale igual `no_comparable` con
#' severidad `error`: casi siempre es otro universo, pero el texto no lo prueba
#' —dos reglas distintas pueden elegir las mismas filas—.
#' Ninguna decide un hallazgo de la tabla —filas repetidas o vacías, una clave
#' repetida—, ni lo que pasa en columnas que no alcanza, salvo lo que relaciona
#' ausencias. `muestra` y sus topes sólo deciden qué filas se leen: lo que una
#' lectura que muestreó no puede probar lo decide la regla de la lectura. La
#' protección de datos personales y `max_patrones` no cambian qué hallazgos se
#' emiten. Una política que uno de los dos perfiles no registra —un perfil de
#' una versión que no guardaba ese campo de `meta`— no se sabe si cambió: su
#' fila sale `no_comparable`, con `no_registrado` del lado que no la tiene, y
#' lo que decide no se afirma. [perfilar()] y [perfilar_dbi()] registran los
#' dominios aunque ninguna columna tenga uno: un perfil sin `meta$dominios` es
#' de una versión anterior. La fila de dominios compara la política —si se
#' infieren y las reglas declaradas—; las reglas que se infirieron de los datos
#' son parte de la lectura y no la publican. [perfilar()] registra las fechas
#' centinela siempre, vacías si no se declara ninguna: un perfil sin el campo
#' es de una versión anterior —que sólo lo guardaba si se declaraba alguna— y
#' su fila sale `no_comparable` con `no_registrado`, como la de los dominios.
#' Lo mismo con la declaración por columna de `sentinelas_numericos` y
#' `cadenas_ausencia` (`meta$ausencias_por_columna`), que se registra vacía si
#' no se declaró nada por columna. Cada campo de `meta` que un perfil registra y
#' el otro no frena exactamente lo que decide: lo de su política en las
#' columnas que alcanza, y lo que habilitan `clave`, `columnas_sin_ceros`,
#' `columnas_no_negativas`, `ausencia_estructural`, `analizar_dependencias`,
#' `casi_duplicados_vocabulario`, `variantes_equifrecuentes_vocabulario` y
#' `columnas_personales`, que se declaran en la fila `configuracion_declaraciones`,
#' cada vara, en la fila `configuracion_umbrales`, y `duplicados_aproximados`,
#' que el perfil guarda sólo si se pidió (un perfil con sus hallazgos y sin el
#' registro no dice sobre qué columnas corrió). Guardado sin haber comparado
#' todo lo pedido —sin `stringdist`, con una columna excluida porque un valor
#' supera `max_largo_valor`, o sobre una muestra de filas, que es como corta el
#' tope de pares— tampoco dice qué habría encontrado: en cualquiera de los dos
#' perfiles, su fila dice `no_corrio` con la razón y sus hallazgos no se
#' afirman. Las filas sin texto no cuentan como un corte. Un campo que todas las
#' versiones publicadas registran —todos salvo los dominios, las fechas
#' centinela, la declaración por columna de ausencias y la huella de las
#' reglas— tampoco se sabe qué decía si falta en los dos perfiles. Sin la declaración por
#' columna, alcanza las columnas donde ese perfil contó un faltante disfrazado
#' que el otro no contaría con su lista; una entrada por columna que quitaba un
#' valor de la lista no deja rastro en lo que se midió y no se frena. Un perfil
#' de la 0.1.2 o anterior es otro caso: las fechas centinela y la declaración por
#' columna no existían, así que se sabe que no declaró ninguna, y lo que deciden se
#' compara. Lo que se encendió o se declaró sigue saliendo `aparecido` como se dice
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
#' El `NULL` de una columna de lista se cuenta hoy como un faltante, y cada perfil lo
#' registra en `meta$lectura_listas`. Contra un perfil que no lo registra, lo que
#' cambió en una columna que ése leyó como lista sale `no_comparable`.
#' Un centinela de la lista por omisión que un perfil no contó por ser un valor
#' más de su columna (ver `sentinelas_numericos` en [perfilar()]) queda en
#' `meta$centinelas_con_vecinos`. Contra un perfil que lo contaba —todos los de la
#' 0.1.2— se suma, para leer los dos con la misma regla: que los faltantes bajen
#' sólo por eso no es un cambio, y los hallazgos que esa cuenta decide salen
#' `no_comparable`.
#'
#' Cada perfil registra además, en `meta$hallazgos_buscados`, qué tipos de
#' hallazgo sabe buscar la versión que lo hizo. Uno que está en un perfil y que
#' la versión del otro no buscaba sale `no_comparable` y la descripción lo dice:
#' no se sabe si es nuevo en los datos. De un perfil que no lo registra se lee
#' `meta$version`: la 0.1.2 no buscaba dieciséis de los de hoy (entre ellos
#' `fecha_futura`, `valor_fuera_dominio`, `faltantes_conjuntos`,
#' `ausencia_dependiente` y `texto_truncado`), y las anteriores tampoco
#' `relacion_funcional_columnas`. Un hallazgo que las dos buscaban sigue saliendo
#' `aparecido` o `resuelto`. Dos de ellos, contra un perfil de la 0.1.2, pueden
#' salir por un cambio del paquete y no de los datos: `outliers` `aparecido` en
#' una columna de texto con enteros de más de 2^53, que antes no se miraba, y
#' `casi_duplicados_vocabulario` `resuelto` entre dos valores de una sola letra,
#' que ya no se agrupan. Y una `posible_ausencia_estructural` de la 0.1.2 sale
#' `no_comparable`, y no `resuelto`, si el perfil nuevo tiene bloques de
#' `faltantes_conjuntos`: una columna que un bloque cubre ya no se examina de a
#' una, y la condición que la decidía va en la evidencia del bloque.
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
#' disfrazados—, y los dos los cuenta el motor sobre la tabla entera: uno que
#' entra en filas que la muestra no lee también se ve. Con `aplicabilidad` o
#' `columnas_opcionales`, la proporción es sobre las filas donde la columna se
#' aplica. Si el resumen no trae los disfrazados de una columna —porque no los pudo
#' contar, o porque se leyó con `bloque_filas`—, se estiman sobre la muestra y se
#' suman a los `NULL` del motor (`mixto`). Si el resumen no
#' dice que aplicó la declaración (`resumen_tabla$meta$politica_ausencia`) —una
#' regla que el motor no traduce, o un objeto de una versión que no lo hacía—,
#' queda la proporción de la muestra, rotulada `muestra`, y **un faltante
#' disfrazado que entra en filas que la muestra no lee no aparece**; la fila
#' `muestra` lo dice.
#'
#' En esos dos casos el cambio se afirma sólo si es de las tablas enteras. Las
#' primeras filas de una tabla no son un sorteo: lo que se empezó a cargar como
#' `S/D` está al final. Cuántos disfrazados puede haber sale de lo que el motor sí
#' contó: un lógico y una fecha no tienen, un marcador no se repite más que la moda,
#' y si la muestra vio todos los valores distintos no hay otros. Si con eso el
#' cambio no llega a `umbral_cambio`, la fila sale `no_comparable` con las dos
#' proporciones, y dice cuánto cambiaron los `NULL`, que sí se contaron; si los `NULL` solos llegan, se afirma ese cambio, como máximo
#' `sospechoso`. Le pasa a un objeto guardado por la 0.1.2, que no contaba los
#' disfrazados: volver a perfilar esa entrega lo resuelve.
#'
#' Los patrones y los hallazgos sólo los mide la muestra, y no se comparan como
#' cambios de la tabla: lo dice la fila `muestra`. El tipo inferido de una columna
#' de texto también sale de la muestra: si no es el mismo, su fila queda
#' `no_comparable`, con los dos valores. Los extremos de una fecha —también la que se guarda como texto— se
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
#' Hasta la 0.1.2, `perfilar_dbi()` contaba como faltante el entero `-2^31`, que es
#' el faltante de los enteros de R. Contra un perfil de esas versiones, los
#' faltantes, la cardinalidad y el rango de una columna que lo guarda
#' (`resumen_tabla$meta$entero_minimo`) no se comparan, y una fila
#' `no_comparable` por aspecto lo dice con el motivo `entero_minimo`.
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
  lado_a$perfil <- .con_declaraciones_vacias_deriva(lado_a$perfil)
  lado_b$perfil <- .con_declaraciones_vacias_deriva(lado_b$perfil)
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
          "sus patrones, hallazgos, vocabularios y extremos de fechas no se",
          "comparan como cambios de la tabla fuente, y el tipo inferido de una",
          "columna de texto, si no es el mismo, sale `no_comparable` con sus",
          "dos valores. El rango",
          "num\u00e9rico y la cardinalidad salen del resumen SQL de la tabla",
          "entera cuando sus cifras se pueden comparar -si no, una fila",
          "`no_comparable` dice por qu\u00e9-, y los",
          "faltantes, de los NULL y los disfrazados que cuenta el motor. Donde el",
          "resumen no cont\u00f3 los disfrazados, o no aplic\u00f3 lo que declaran",
          "`aplicabilidad` o `columnas_opcionales`, salen de las filas",
          "le\u00eddas: ah\u00ed, uno que entra en filas que la muestra no lee no",
          "aparece."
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
    # Un perfil que deberia traer el campo y no lo trae es un `error`; si su
    # version no lo guardaba, falta en todos los de esa version.
    de_la_version <- .version_sin_campos_deriva(anterior, lados$anterior) &&
      .version_sin_campos_deriva(actual, lados$actual)
    agregar(
      NA_character_, aspecto, "no_comparable",
      if (de_la_version) "sospechoso" else "error",
      texto_lado(lados$anterior), texto_lado(lados$actual),
      universo = c(NA_character_, NA_character_),
      descripcion = paste0(
        "Uno de los dos perfiles no trae los campos que esta versi\u00f3n necesita ",
        "para comparar ", gsub("_", " ", aspecto, fixed = TRUE),
        "; esa parte no se compara.",
        if (de_la_version) {
          " Lo guard\u00f3 una versi\u00f3n que no los registraba: no es de los datos."
        }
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

  # Las politicas que esta comparacion ya declaro distintas y lo que deciden.
  # Una que decide todo en una columna -su universo, lo que cuenta como
  # ausencia- decide tambien sus medidas: las que ya se publicaron no se
  # afirman, y la deriva de su distribucion no se calcula.
  politicas <- c(
    # Lo que la version del otro perfil no sabia buscar va primero: no hay otra
    # razon que agregar.
    .politicas_hallazgos_buscados_deriva(anterior, actual),
    .politicas_que_condicionan_deriva(acumulador$obtener(), anterior, actual),
    .politicas_cortes_deriva(anterior, actual),
    .politicas_duplicados_deriva(anterior, actual),
    .politicas_otro_tipo_deriva(anterior, actual, mapa_a, mapa_b, comunes),
    .politicas_vecinos_deriva(anterior, actual, mapa_a, mapa_b, comunes)
  )
  # La otra lectura de la ausencia va primero: lo que ella decide tiene una sola
  # razon, que junta sus filas (`.juntar_frenos_lectura_ausencia_deriva()`).
  de_la_lectura <- vapply(politicas, function(p) {
    identical(p$fila, "configuracion_lectura_ausencia")
  }, logical(1L))
  politicas <- c(politicas[de_la_lectura], politicas[!de_la_lectura])
  politicas_medidas <- .politicas_medidas_deriva(politicas, anterior, actual)
  acumulador$modificar(function(cambios) {
    .frenar_medidas_columna_deriva(cambios, politicas_medidas)
  })
  # Las filas ya publicadas, con las de configuracion incluidas, deciden que
  # columnas quedan fuera de la deriva de distribucion.
  cambios <- acumulador$obtener()
  distribucion <- .comparar_distribucion_deriva(
    anterior, actual, mapa_a, mapa_b, campos, cambios, muestra_no_comparable,
    aplicabilidad_a, aplicabilidad_b, opcionales_a, opcionales_b,
    sentinelas_a, sentinelas_b, sentinelas_comparables, umbral_cambio,
    agregar, politicas = politicas_medidas
  )
  sin_deriva_global <- distribucion$sin_deriva_global
  columnas_tocadas <- distribucion$columnas_tocadas
  columnas_resolucion_distinta <- distribucion$columnas_resolucion_distinta
  columnas_faltantes_distintos <- distribucion$columnas_faltantes_distintos

  .comparar_hallazgos_deriva(
    anterior, actual, mapa_a, mapa_b, aparecidas, desaparecidas,
    fecha_anterior, fecha_actual, columnas_tocadas,
    columnas_resolucion_distinta, columnas_faltantes_distintos,
    sin_deriva_global, umbral_cambio, umbral_error, agregar,
    lecturas = lecturas, compuerta_distinta = compuertas$distinta,
    politicas = politicas, compuerta_ajena = compuertas$ajena
  )
  cambios <- acumulador$obtener()
  .comparar_final_deriva(
    anterior, actual, mapa_a, mapa_b, capa_tabla, muestra_no_comparable,
    marcas_a, marcas_b, campos_protegidos, cambios, bajables = bajables,
    sin_confirmar = sin_confirmar, sin_atribuir = sin_atribuir,
    lecturas = lecturas, compuertas = compuertas,
    muestras = list(a = muestra_a, b = muestra_b)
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
                      universo = NULL, sin_probar = FALSE) {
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
    # Una fila que no se afirma porque la muestra no la prueba
    # (`.cambio_de_la_tabla_deriva()`) o porque el resumen de patrones estaba
    # lleno: no dice nada de lo que sale de la columna entera.
    if (sin_probar) attr(cambios[[k]], "sin_probar") <<- TRUE
  }
  # `modificar()` reescribe las filas ya guardadas: lo que una politica decide
  # en una columna se sabe despues de comparar sus medidas.
  list(agregar = agregar, obtener = function() cambios,
       modificar = function(f) cambios <<- f(cambios))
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
    # El entero -2^31, que un lado lee y el otro contaba como faltante: no es un
    # cambio de los datos.
    sin_cifras_muestra <- .entero_minimo_deriva(lado_a, lado_b, nombre_a) ||
      .entero_minimo_deriva(lado_b, lado_a, nombre_b)
    motivo_sin_cifras <- paste0(
      nombre_a, ": entero_minimo:el_otro_perfil_lo_contaba_como_faltante"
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
      prueba <- NULL
      misma <- NULL
      usar_sql_faltantes <- identical(aspecto, "faltantes") && (
        muestra_no_comparable ||
          (!is.null(lado_a$resumen) && !is.null(lado_b$resumen))
      )
      if (usar_sql_faltantes) {
        faltantes_a <- .faltantes_lado_deriva(lado_a, a, nombre_a)
        faltantes_b <- .faltantes_lado_deriva(lado_b, b, nombre_b)
        universo <- c(faltantes_a$universo, faltantes_b$universo)
        misma <- .misma_regla_de_vecinos_deriva(
          faltantes_a, faltantes_b, lado_a, lado_b, nombre_a, nombre_b, a, b
        )
        faltantes_a <- misma$a
        faltantes_b <- misma$b
        valor_a <- faltantes_a$valor
        valor_b <- faltantes_b$valor
        if ("mixto" %in% universo) partes <- list(faltantes_a, faltantes_b)
        prueba <- .cambio_de_faltantes_deriva(faltantes_a, faltantes_b, umbral_cambio)
        # Los `NULL` los cuenta el motor en las dos entregas, y ese cambio es de
        # la tabla aunque no se sepa cuantos disfrazados habia.
        if (isTRUE(prueba$solo_nulos)) {
          valor_a <- faltantes_a$nulos
          valor_b <- faltantes_b$nulos
          universo <- c("tabla_completa", "tabla_completa")
        }
      }
      if (identical(aspecto, "faltantes") && !usar_sql_faltantes) {
        misma <- .misma_regla_de_vecinos_deriva(
          list(valor = valor_a), list(valor = valor_b), lado_a, lado_b,
          nombre_a, nombre_b, a, b
        )
        valor_a <- misma$a$valor
        valor_b <- misma$b$valor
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
        afirma <- is.null(prueba) || isTRUE(prueba$probado)
        if (!is.null(prueba)) {
          if (prueba$solo_nulos && identical(cambio$severidad, "error")) {
            cambio$severidad <- "sospechoso"
          } else if (afirma && identical(cambio$severidad, "error")) {
            grado <- .grado_probado_deriva(cambio$delta, prueba$minimo, umbral_error)
            cambio$severidad <- grado$severidad
            evidencia <- paste0(evidencia, grado$aviso)
          }
          if (nzchar(prueba$aviso)) {
            cambio$descripcion <- if (afirma) paste(cambio$descripcion, prueba$aviso) else {
              paste0("No se afirma que cambi\u00f3 la proporci\u00f3n de faltantes: ",
                     prueba$aviso)
            }
          }
        }
        if (!is.null(misma$aviso)) evidencia <- paste(evidencia, misma$aviso)
        agregar(
          columna, aspecto, if (afirma) "modificado" else "no_comparable",
          cambio$severidad, valor_a, valor_b,
          delta = cambio$delta, significativo = cambio$significativo && afirma,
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
        rango_a <- .rango_perfil(a)
        rango_b <- .rango_perfil(b)
        rango <- .cambio_rango_deriva(rango_a, rango_b, umbral_cambio)
        # Los dias que cuentan una fecha y la fecha, o un logico y un 0 o un 1, no
        # son otro rango: es otro tipo, y ya tiene su fila. Con la capa de la
        # tabla se declara igual (`tipo_distinto`). Dos rangos de lo mismo se
        # comparan, aunque una entrega guarde las fechas como texto.
        otro_tipo <- if (is.null(rango_a) || is.null(rango_b)) {
          .otra_familia_de_tipo_deriva(a, b)
        } else !identical(rango_a$tipo, rango_b$tipo)
        if (!is.null(rango)) {
          agregar(
            columna, "rango", if (otro_tipo) "no_comparable" else "modificado",
            rango$severidad, rango$anterior, rango$actual,
            cambio_relativo = if (otro_tipo) NA_real_ else rango$magnitud,
            significativo = !otro_tipo && rango$significativo,
            descripcion = if (otro_tipo) {
              paste0(
                "No se afirma que cambi\u00f3 el rango: el de cada perfil sale de otro",
                " tipo de valores (`", a$tipo_inferido, "` antes, `",
                b$tipo_inferido, "` ahora), y uno no se compara con el otro."
              )
            } else "Cambi\u00f3 el rango observado de la columna."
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
        rango_a <- .rango_tabla_lado_deriva(lado_a, minimo_a, maximo_a, a, fechas)
        rango_b <- .rango_tabla_lado_deriva(lado_b, minimo_b, maximo_b, b, fechas)
        # El motor no calcula el rango de un numero guardado como texto, ni el de
        # enteros que no entran en un doble, y lo dice con un estado sin cifra.
        # Que el otro lado lo tenga no es un cambio: es una cifra que falta.
        if (is.na(motivo) && !fechas) {
          sin_cifra <- function(lado, rango, fila, otro) {
            !is.null(lado$resumen) && is.null(rango) &&
              !(is.null(otro) && is.null(.rango_perfil(fila)))
          }
          if (sin_cifra(lado_a, rango_a, a, rango_b) ||
              sin_cifra(lado_b, rango_b, b, rango_a)) {
            motivo <- "sin_cifra_sql:el_resumen_sql_no_da_el_rango_de_la_columna"
          }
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
          rango <- .cambio_rango_deriva(rango_a, rango_b, umbral_cambio)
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
  # que entraron (todas, o las de `clave`). La del motor nombra ademas su regla
  # (`meta$muestra_huella$regla`): la de SQLite cambio, y un perfil que no la
  # registra elegia otras filas. Con otra regla las dos muestras son
  # casi otras filas, y la deriva publicaba como patrones aparecidos y
  # desaparecidos lo que era otro sorteo: un perfil guardado por la 0.1.2 contra
  # uno nuevo de la misma tabla, una columna agregada, otra `clave`. Si un lado
  # leyo la tabla entera, la regla no cuenta, como no contaba `muestra`.
  seleccion <- function(perfil, lado) {
    if (isTRUE(lado$patrones_cubren)) return(NULL)
    huella <- perfil$meta$muestra_huella
    if (is.null(huella)) return("por posici\u00f3n")
    codificacion <- huella$codificacion_huella
    regla <- huella$regla %||% if (identical(codificacion, "huella_sql_sqlite")) {
      "sin registrar"
    } else codificacion
    paste0(
      huella$metodo,
      if (length(regla) == 1L && !is.na(regla)) paste0(" (", regla, ")"),
      " sobre ",
      paste(.sort_por_bytes(as.character(huella$columnas)), collapse = ", ")
    )
  }
  seleccion_a <- seleccion(anterior, lado_a)
  seleccion_b <- seleccion(actual, lado_b)
  seleccion_distinta <- !is.null(seleccion_a) && !is.null(seleccion_b) &&
    !identical(seleccion_a, seleccion_b)
  # Un campo que un perfil no registra -uno armado o recortado a mano, o de una
  # version que no lo guardaba- no se sabe si cambio: la fila lo dice
  # `no_registrado`, nombrando el argumento, como las demas politicas, y los
  # patrones no se comparan.
  faltan_a <- setdiff(.CAMPOS_PATRONES_DERIVA, names(anterior$meta))
  faltan_b <- setdiff(.CAMPOS_PATRONES_DERIVA, names(actual$meta))
  if (length(faltan_a) || length(faltan_b)) {
    texto <- function(config, faltan) {
      if (length(faltan)) {
        paste0("no_registrado (", paste(faltan, collapse = ", "), ")")
      } else paste(unlist(config), collapse = "; ")
    }
    faltan <- .CAMPOS_PATRONES_DERIVA[.CAMPOS_PATRONES_DERIVA %in% c(faltan_a, faltan_b)]
    .agregar_politica_no_registrada_deriva(
      agregar, "configuracion_patrones", paste(faltan, collapse = "`, `meta$"),
      texto(config_a, faltan_a), texto(config_b, faltan_b)
    )
    return(invisible(NULL))
  }
  patrones_comparables <- !is.null(config_a) && !is.null(config_b) &&
    !seleccion_distinta &&
    (isTRUE(all.equal(config_a, config_b, check.attributes = FALSE,
                      tolerance = 0)) ||
       isTRUE(all.equal(efectiva(config_a, lado_a, anterior),
                        efectiva(config_b, lado_b, actual),
                        check.attributes = FALSE, tolerance = 0)))
  if (!patrones_comparables && seleccion_distinta) {
    # La 0.1.2 elegia las filas de otro modo: contra un perfil suyo la fila sale
    # con los mismos datos y los mismos argumentos.
    de_la_version <- any(vapply(list(anterior, actual), function(perfil) {
      is.null(perfil$meta$muestra_huella) &&
        .version_sin_campos_deriva(perfil, "meta$muestra_huella")
    }, logical(1L)))
    agregar(
      NA_character_, "configuracion_patrones", "no_comparable",
      if (de_la_version) "sospechoso" else "error",
      paste(unlist(config_a), collapse = "; "),
      paste(unlist(config_b), collapse = "; "),
      descripcion = paste0(
        "Las dos muestras eligieron sus filas con otra regla; ",
        "sus patrones no se comparan.",
        if (de_la_version) " Una es de una versi\u00f3n que las eleg\u00eda por posici\u00f3n."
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
    por_huella <- all(c(
      isTRUE(lado_a$patrones_cubren) || !is.null(anterior$meta$muestra_huella),
      isTRUE(lado_b$patrones_cubren) || !is.null(actual$meta$muestra_huella)
    ))
    for (columna in comunes) {
      indice_a <- mapa_a$indice[match(columna, mapa_a$clave)]
      indice_b <- mapa_b$indice[match(columna, mapa_b$clave)]
      columna_a <- .patrones_columna_deriva(
        anterior, indice_a, mapa_a$original[match(columna, mapa_a$clave)]
      )
      columna_b <- .patrones_columna_deriva(
        actual, indice_b, mapa_b$original[match(columna, mapa_b$clave)]
      )
      pa <- columna_a$tabla
      pb <- columna_b$tabla
      claves_a <- .clave_patron(pa$patron)
      claves_b <- .clave_patron(pb$patron)
      # La severidad de un patron que cambia se gradua igual que la de uno que
      # aparece o desaparece: desde `umbral_error`, `error`. Con una muestra, por
      # lo que las filas leidas prueban de la tabla.
      grado <- function(cambio, minimo = abs(cambio)) {
        .grado_probado_deriva(cambio, minimo, umbral_error)
      }
      fmt <- function(x) .formatear_decimal_publicado(x, 4L)
      # Un patron que esta en una sola lectura cambio en las tablas si sus cotas no
      # se tocan, como uno que esta en las dos (`.cambio_de_la_tabla_deriva()`).
      # Las cotas suponen filas elegidas por su huella: una muestra por posicion
      # puede dejar afuera un formato entero.
      de_un_lado <- function(antes, ahora, delta) {
        if (!por_huella) return(list(probado = FALSE, minimo = 0))
        .cambio_de_la_tabla_deriva(
          antes, ahora, delta, columna_a$lectura, columna_b$lectura
        )
      }
      # Los que estan solo en el nuevo, solo en el anterior y en los dos. La clave
      # APAREA; lo que se publica es el patron tal como lo publica el perfil.
      # Publicando la clave, la fila de deriva sacaba el patron con la barra
      # invertida duplicada -el escape que hace inyectiva a la clave- y no
      # coincidia con el mismo patron en `perfil$patrones`. Contar y mostrar son
      # dos preguntas distintas, tambien aca.
      for (clave in c(setdiff(claves_b, claves_a), setdiff(claves_a, claves_b),
                      intersect(claves_a, claves_b))) {
        en_a <- match(clave, claves_a)
        en_b <- match(clave, claves_b)
        patron <- if (is.na(en_b)) pa$patron[[en_a]] else pb$patron[[en_b]]
        antes <- if (is.na(en_a)) columna_a$fuera(patron) else pa[en_a, ]
        ahora <- if (is.na(en_b)) columna_b$fuera(patron) else pb[en_b, ]
        valor_a <- if (is.na(en_a)) NA_character_ else patron
        valor_b <- if (is.na(en_b)) NA_character_ else patron
        if (antes$minimo == antes$maximo && ahora$minimo == ahora$maximo) {
          if (antes$maximo == 0 || ahora$maximo == 0) {
            sube <- antes$maximo == 0
            delta <- if (sube) ahora$minimo else -antes$minimo
            # Que falte en una lectura prueba que falta en su tabla solo si la leyo
            # entera. Si no, lo que las cotas prueban es que la proporcion cambio:
            # se afirma como `modificado`, y puede quedar en las filas que no leyo.
            # Medido: un formato que pasaba del 30 % de un millon de filas a 1, 3 o
            # 10, leidas de a 100.000, salia `desaparecido`.
            # Como el de un patron que esta en los dos, se informa si alcanza
            # `umbral_cambio`.
            sin_leer <- if (sube) columna_a$lectura$sin_leer else columna_b$lectura$sin_leer
            prueba <- if (sin_leer > 0 && .alcanza_umbral_deriva(delta, umbral_cambio)) {
              de_un_lado(antes, ahora, delta)
            } else list(probado = FALSE)
            if (prueba$probado) {
              severidad <- grado(delta, prueba$minimo)
              agregar(
                columna, "patron", "modificado", severidad$severidad, patron, patron,
                delta = delta, significativo = TRUE,
                descripcion = paste0(
                  if (sube) "Aument\u00f3" else "Baj\u00f3",
                  " la proporci\u00f3n de un patr\u00f3n de formato: la lectura ",
                  if (sube) "anterior" else "nueva", " no lo vio en las filas que ",
                  "ley\u00f3, y su tabla puede tenerlo en las que no ley\u00f3."
                ),
                evidencia = paste0(
                  "Proporci\u00f3n: ", fmt(antes$minimo), " -> ", fmt(ahora$minimo),
                  ".", severidad$aviso
                )
              )
              next
            }
            severidad <- if (sube) {
              grado(ahora$minimo, .minimo_en_la_tabla_deriva(ahora, columna_b$lectura))
            } else {
              grado(antes$minimo, .minimo_en_la_tabla_deriva(antes, columna_a$lectura))
            }
            agregar(
              columna, "patron", if (sube) "aparecido" else "desaparecido",
              severidad$severidad, if (sube) NA_character_ else patron,
              if (sube) patron else NA_character_, delta = delta,
              significativo = TRUE,
              descripcion = if (sube) {
                "Apareci\u00f3 un patr\u00f3n de formato nuevo."
              } else "Desapareci\u00f3 un patr\u00f3n de formato anterior.",
              evidencia = paste0(
                if (sube) "Proporci\u00f3n actual: " else "Proporci\u00f3n anterior: ",
                fmt(if (sube) ahora$minimo else antes$minimo),
                if (nzchar(severidad$aviso)) paste0(".", severidad$aviso)
              )
            )
            next
          }
          # Un patron que sigue en los dos tiene su proporcion medida en los dos,
          # y no se miraba: `Montevideo` x95 y `MVD-01` x5 contra la inversa -el
          # formato dominante paso del nombre al codigo- daba cero filas. Se
          # informa cuando el cambio alcanza `umbral_cambio`; los menores no dan
          # fila, a diferencia de los faltantes, porque serian una fila por patron
          # en cada entrega. Es una decision, y esta escrita en la ayuda.
          delta <- ahora$minimo - antes$minimo
          if (!.alcanza_umbral_deriva(delta, umbral_cambio)) next
          prueba <- .cambio_de_la_tabla_deriva(
            antes, ahora, delta, columna_a$lectura, columna_b$lectura
          )
          # Lo que no se afirma no es un `error`.
          severidad <- grado(delta, if (prueba$probado) prueba$minimo else 0)
          agregar(
            columna, "patron", if (prueba$probado) "modificado" else "no_comparable",
            severidad$severidad, patron, patron,
            delta = delta, significativo = prueba$probado,
            sin_probar = !prueba$probado,
            descripcion = if (prueba$probado) {
              paste(
                "Cambi\u00f3 la proporci\u00f3n de un patr\u00f3n de formato que sigue",
                "presente."
              )
            } else {
              paste0(
                "No se afirma que cambi\u00f3 la proporci\u00f3n de un patr\u00f3n de",
                " formato: ", prueba$motivo, "."
              )
            },
            evidencia = paste0(
              "Proporci\u00f3n: ", fmt(antes$minimo), " -> ", fmt(ahora$minimo), ".",
              severidad$aviso
            )
          )
          next
        }
        # Un patron que falta en un resumen LLENO no falta en los datos: pudo
        # quedar por debajo del corte. Con 22 formas y `max_patrones = 20`, mover
        # UN valor entre dos formas raras publicaba "Aparecio un patron de formato
        # nuevo" y "Desaparecio un patron de formato anterior", los dos
        # `sospechoso`, sobre patrones que seguian en las dos entregas. Se afirma
        # lo menos que pudo cambiar, si alcanza.
        del_corte <- antes$sin_registrar || ahora$sin_registrar
        por_que <- paste(c(
          if (antes$bajo_el_resumen) "el resumen anterior estaba lleno",
          if (ahora$bajo_el_resumen) "el resumen actual estaba lleno",
          if (del_corte) {
            paste0("de los textos que super\u00f3 el tope de largo ",
                   "(`max_largo_valor_vocabulario`) no se sabe cu\u00e1ntos lo tienen")
          }
        ), collapse = " y ")
        evidencia <- paste0(
          "Proporci\u00f3n anterior: ", .proporcion_entre_deriva(antes),
          "; actual: ", .proporcion_entre_deriva(ahora), "."
        )
        sube <- ahora$minimo - antes$maximo
        baja <- antes$minimo - ahora$maximo
        cota <- max(sube, baja)
        if (cota > 0 && .alcanza_umbral_deriva(cota, umbral_cambio)) {
          delta <- if (sube > baja) sube else -baja
          prueba <- .cambio_de_la_tabla_deriva(
            antes, ahora, delta, columna_a$lectura, columna_b$lectura
          )
          severidad <- grado(cota, if (prueba$probado) prueba$minimo else 0)
          agregar(
            columna, "patron", if (prueba$probado) "modificado" else "no_comparable",
            severidad$severidad, valor_a, valor_b,
            delta = delta, significativo = prueba$probado,
            sin_probar = !prueba$probado,
            descripcion = if (prueba$probado) {
              paste0(
                if (sube > baja) "Aument\u00f3" else "Baj\u00f3",
                " la proporci\u00f3n de un patr\u00f3n de formato, por lo menos en lo que ",
                "dice `delta`: ", por_que, "."
              )
            } else {
              paste0(
                "No se afirma que cambi\u00f3 la proporci\u00f3n de un patr\u00f3n de",
                " formato: ", por_que, ", y ", prueba$motivo, "."
              )
            },
            evidencia = paste0(evidencia, severidad$aviso)
          )
          next
        }
        pudo <- .alcanza_umbral_deriva(
          max(ahora$maximo - antes$minimo, antes$maximo - ahora$minimo), umbral_cambio
        )
        # El que esta en los dos resumenes y no pudo cambiar lo que pide el umbral
        # no da fila, como cuando se sabe.
        if (!pudo && !is.na(en_a) && !is.na(en_b)) next
        agregar(
          columna, "patron", "no_comparable", if (del_corte && pudo) "sospechoso" else "ok",
          valor_a, valor_b, significativo = FALSE,
          descripcion = paste0(
            if (is.na(en_a)) {
              "Un patr\u00f3n de formato entr\u00f3 al resumen acotado, pero no se sabe si es nuevo"
            } else if (is.na(en_b)) {
              "Un patr\u00f3n de formato sali\u00f3 del resumen acotado, pero no se sabe si desapareci\u00f3"
            } else {
              "No se sabe si cambi\u00f3 la proporci\u00f3n de un patr\u00f3n de formato"
            },
            ": ", por_que, "."
          ),
          evidencia = evidencia
        )
      }
      # Un patron que ninguno de los dos resumenes guarda no tiene fila arriba.
      sin_guardar <- c(columna_a$sin_guardar, columna_b$sin_guardar)
      if (.alcanza_umbral_deriva(max(sin_guardar), umbral_cambio)) {
        agregar(
          columna, "patron", "no_comparable", "ok", NA_character_, NA_character_,
          significativo = FALSE, sin_probar = TRUE,
          descripcion = paste0(
            "No se sabe si cambi\u00f3 alg\u00fan patr\u00f3n de formato que los",
            " res\u00famenes no guardan: ",
            if (all(sin_guardar > 0)) "los dos estaban llenos" else if (sin_guardar[[1L]] > 0) {
              "el anterior estaba lleno"
            } else "el actual estaba lleno",
            " (`max_patrones`)."
          ),
          evidencia = paste0(
            "Uno que no est\u00e1 en el resumen puede tener, a lo sumo, ",
            fmt(sin_guardar[[1L]]), " de los valores en el perfil anterior y ",
            fmt(sin_guardar[[2L]]), " en el actual."
          )
        )
      }
      if (nrow(columna_a$ocultos) || nrow(columna_b$ocultos) ||
          columna_a$sin_huella > 0 || columna_b$sin_huella > 0) {
        .comparar_patrones_ocultos_deriva(
          columna, columna_a, columna_b,
          ya = .huella_patron(unique(c(pa$patron, pb$patron))),
          umbral = umbral_cambio, grado = grado, agregar = agregar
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
    isTRUE(all.equal(sentinelas_a, sentinelas_b, check.attributes = FALSE,
                     tolerance = 0))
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
  # Dos listas que la deteccion pliega igual -`"baja"` y `"BAJA"`, o con un
  # blanco en el borde- son la misma politica: cuentan las mismas celdas.
  misma_lista <- function(a, b) {
    if (anyNA(a) || anyNA(b)) return(identical(a, b))
    plegar <- function(x) {
      if (!length(x)) return(character())
      .sort_por_bytes(unique(.minusculas_para_comparar(as.character(x))))
    }
    identical(plegar(a), plegar(b))
  }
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
  } else if (!misma_lista(cadenas_a, cadenas_b)) {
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

  # `perfilar()` registra la declaracion por columna siempre, vacia si no se
  # declaro nada por columna. Un perfil sin el campo no la registra -una version
  # anterior la guardaba solo si se declaraba algo, o se le quito- y no se sabe
  # que declaraba por columna: las filas de las dos politicas salen
  # `no_comparable` con `no_registrado`, como las de las demas politicas. Lo que
  # frenan son las columnas donde la vara de un perfil difiere de la del otro
  # leida con lo que cada uno registra.
  registra_por_columna_a <- "ausencias_por_columna" %in% names(anterior$meta)
  registra_por_columna_b <- "ausencias_por_columna" %in% names(actual$meta)
  if (xor(registra_por_columna_a, registra_por_columna_b)) {
    texto_por_columna <- function(meta, registra, politica) {
      if (!registra) return("no_registrado")
      columnas <- names(meta[["ausencias_por_columna"]][[politica]])
      if (!length(columnas)) "ninguna" else .texto_lista_configuracion_deriva(columnas)
    }
    for (politica in c("sentinelas_numericos", "cadenas_ausencia")) {
      .agregar_politica_no_registrada_deriva(
        agregar, paste0("configuracion_", politica), "ausencias_por_columna",
        texto_por_columna(anterior$meta, registra_por_columna_a, politica),
        texto_por_columna(actual$meta, registra_por_columna_b, politica)
      )
    }
  }

  # La declaracion por columna se compara columna por columna: dos corridas con
  # la misma politica global y un `99` declarado solo en una columna de una de
  # ellas no tienen la misma vara en esa columna. Solo cuando las dos la
  # registran y alguna declaro por columna.
  if (!xor(registra_por_columna_a, registra_por_columna_b) &&
      (length(unlist(anterior$meta[["ausencias_por_columna"]], use.names = FALSE)) ||
         length(unlist(actual$meta[["ausencias_por_columna"]], use.names = FALSE)))) {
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
            !isTRUE(all.equal(sa, sb, check.attributes = FALSE,
                              tolerance = 0))) {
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
        if (!misma_lista(ca, cb)) {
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
  # Un perfil sin el campo no lo registra: no se sabe que fechas declaro. Es la
  # regla de las demas politicas, y la de los dominios, que las versiones
  # anteriores tambien omitian cuando no habia nada que guardar.
  registra_a <- "centinelas_fecha" %in% names(anterior$meta)
  registra_b <- "centinelas_fecha" %in% names(actual$meta)
  if (xor(registra_a, registra_b)) {
    .agregar_politica_no_registrada_deriva(
      agregar, "configuracion_centinelas_fecha", "centinelas_fecha",
      if (registra_a) .texto_lista_configuracion_deriva(fechas_a) else "no_registrado",
      if (registra_b) .texto_lista_configuracion_deriva(fechas_b) else "no_registrado"
    )
  } else if (!identical(.clave_centinelas_fecha_deriva(fechas_a),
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
    # El orden de las columnas decide el texto que se compara, y el bloqueo, que
    # pares se miran. Las mismas columnas en otro orden es el mismo conjunto.
    if (identical(duplicados_a$columnas, duplicados_b$columnas)) {
      otro_orden <- !identical(duplicados_a$orden, duplicados_b$orden)
      if (otro_orden) {
        configuracion_a[["columnas"]] <- duplicados_a$orden
        configuracion_b[["columnas"]] <- duplicados_b$orden
        difieren <- c("columnas", difieren)
      }
    }
    configuracion_a[["bloquear_por"]] <- duplicados_a$bloqueo
    configuracion_b[["bloquear_por"]] <- duplicados_b$bloqueo
    if (!identical(duplicados_a$bloqueo, duplicados_b$bloqueo)) {
      difieren <- c(difieren, "bloquear_por")
    }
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

# Los topes que acotan el trabajo (clase `limite` en `.ARGUMENTOS_PERFIL_DERIVA`)
# que los dos perfiles registran, no son los mismos y cortaron en alguno. Lo
# que un tope corto lo dice la cobertura de cada perfil, y no se afirma
# (`.politicas_cortes_deriva()`); que cambio se declara en esta fila. Uno que
# no corto en ninguno no cambio nada: la fila seria una alarma sin causa.
.comparar_limites_deriva <- function(anterior, actual, agregar) {
  limites <- names(Filter(function(x) "limite" %in% x$clase, .ARGUMENTOS_PERFIL_DERIVA))
  meta_a <- if (is.list(anterior$meta)) anterior$meta else list()
  meta_b <- if (is.list(actual$meta)) actual$meta else list()
  cortaron <- unlist(lapply(
    c(.cortes_cobertura_deriva(anterior), .cortes_cobertura_deriva(actual)),
    function(corte) .topes_de_dependencia(corte$dependencia)
  ), use.names = FALSE)
  comunes <- limites[limites %in% names(meta_a) & limites %in% names(meta_b) &
                       limites %in% cortaron]
  numero <- function(v) {
    v <- suppressWarnings(as.numeric(unlist(v, use.names = FALSE)))
    if (length(v) == 1L) v else NA_real_
  }
  difieren <- comunes[!vapply(comunes, function(campo) {
    identical(numero(meta_a[[campo]]), numero(meta_b[[campo]]))
  }, logical(1L))]
  if (!length(difieren)) return(invisible(NULL))
  texto <- function(meta) {
    paste(paste0(difieren, "=", vapply(difieren, function(campo) {
      .formatear_numero_publicado(numero(meta[[campo]]))
    }, character(1L))), collapse = "; ")
  }
  agregar(
    NA_character_, "configuracion_limites", "modificado", "sospechoso",
    texto(meta_a), texto(meta_b),
    descripcion = paste(
      "Cambi\u00f3 un tope que cort\u00f3 el trabajo de un diagn\u00f3stico en alguno de",
      "los dos perfiles."
    ),
    evidencia = paste(
      "Lo que un tope dej\u00f3 sin recorrer en alguno de los dos perfiles lo",
      "dice su `cobertura_diagnosticos`, y ese diagn\u00f3stico no se afirma ah\u00ed."
    )
  )
  invisible(NULL)
}

# Umbrales, normalizacion, dominios, aplicabilidad y columnas opcionales.
.comparar_configuraciones_deriva <- function(anterior, actual, agregar) {
  .comparar_declaraciones_no_registradas_deriva(anterior, actual, agregar)
  .comparar_lectura_ausencia_deriva(anterior, actual, agregar)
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

  .comparar_limites_deriva(anterior, actual, agregar)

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
      !.misma_politica_deriva(.politica_dominios_deriva(dominios_a),
                              .politica_dominios_deriva(dominios_b))) {
    # La fila compara la politica, no lo que se infirio: dos perfiles con la
    # misma politica y reglas inferidas distintas difieren en los datos. Con lo
    # inferido en la fila, un perfil de `perfilar_dbi()` contra uno en memoria
    # con la misma configuracion publicaba `modificado / error`.
    agregar(
      NA_character_, "configuracion_dominios", "modificado", "error",
      .texto_dominios_deriva(.politica_dominios_deriva(dominios_a)),
      .texto_dominios_deriva(.politica_dominios_deriva(dominios_b)),
      descripcion = paste(
        "Cambi\u00f3 la pol\u00edtica de dominios -si se infieren o las reglas",
        "declaradas-; la diferencia de hallazgos de dominio puede venir de",
        "ella y no de los datos."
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
  par <- .reglas_aplicabilidad_par_deriva(anterior, actual)
  reglas_a <- par$a
  reglas_b <- par$b
  reglas_distintas <- if (!is.null(reglas_a) && !is.null(reglas_b)) {
    .reglas_distintas_deriva(reglas_a, reglas_b)
  } else character()
  # Las que no se pudieron comparar porque un perfil no registra la huella de
  # una regla escrita igual en los dos: sin la huella no se certifica que lea
  # lo mismo, pero no es otra regla.
  sin_huella <- if (length(reglas_distintas)) {
    incomparables_todas <- attr(reglas_distintas, "incomparables")
    Filter(function(columna) {
      ea <- attr(reglas_a, "escrito")[match(columna, names(reglas_a))]
      eb <- attr(reglas_b, "escrito")[match(columna, names(reglas_b))]
      ra <- attr(reglas_a, "registrada")[match(columna, names(reglas_a))]
      rb <- attr(reglas_b, "registrada")[match(columna, names(reglas_b))]
      !is.na(ea) && !is.na(eb) && identical(ea, eb) && !(isTRUE(ra) && isTRUE(rb))
    }, incomparables_todas)
  } else character()
  # Las que se escriben igual, con la huella en los dos y la misma forma, y
  # cambia lo que leen: un metodo o una funcion de un paquete con otra
  # identidad (otra version, otra instalacion, o sin el) u otra opcion de la
  # sesion. Es la misma regla; no se certifica que elija las mismas filas. Lo
  # que cambio va en cada valor (`.partes_huella_distintas_deriva()`).
  otra_identidad <- if (length(reglas_distintas)) {
    Filter(function(columna) {
      ia <- match(columna, names(reglas_a))
      ib <- match(columna, names(reglas_b))
      ea <- attr(reglas_a, "escrito")[ia]
      eb <- attr(reglas_b, "escrito")[ib]
      na <- attr(reglas_a, "nivel")[ia]
      nb <- attr(reglas_b, "nivel")[ib]
      ha <- unname(reglas_a[ia])
      hb <- unname(reglas_b[ib])
      !is.na(ea) && !is.na(eb) && identical(ea, eb) &&
        isTRUE(attr(reglas_a, "registrada")[ia]) && isTRUE(attr(reglas_b, "registrada")[ib]) &&
        !is.na(na) && !is.na(nb) && na != "c" && nb != "c" && !is.na(ha) && !is.na(hb) &&
        !identical(ha, hb) &&
        identical(.partes_huella_deriva(ha)$forma, .partes_huella_deriva(hb)$forma)
    }, setdiff(reglas_distintas, attr(reglas_distintas, "incomparables")))
  } else character()
  # `columnas` viene con la clave de `.clave_bytes()`; la regla de cada una se
  # busca por esa clave, y la comparacion de reglas da la de operar.
  texto_aplicabilidad <- function(columnas, reglas, otras) {
    if (is.null(columnas)) return("no_registrado")
    if (!length(reglas_distintas)) {
      return(.texto_lista_configuracion_deriva(columnas))
    }
    lugar <- match(columnas, attr(reglas, "clave"))
    con_regla <- !is.na(lugar) & names(reglas)[lugar] %in% reglas_distintas
    # Una columna declarada cuya regla el perfil no guarda: no se sabe cual era.
    escrito <- attr(reglas, "escrito")[lugar[con_regla]]
    escrito[is.na(escrito)] <- "no_registrado"
    # Una regla escrita igual que no se certifica porque el perfil no registra
    # su huella: lo dice.
    sin_huella_aca <- names(reglas)[lugar[con_regla]] %in% sin_huella &
      !attr(reglas, "registrada")[lugar[con_regla]]
    escrito[sin_huella_aca] <- paste0(escrito[sin_huella_aca], "; huella: no_registrado")
    # La misma regla con otra identidad: lo que cambio, de este lado.
    nombres_aca <- names(reglas)[lugar[con_regla]]
    for (k in which(nombres_aca %in% otra_identidad)) {
      propia <- unname(reglas[match(nombres_aca[[k]], names(reglas))])
      ajena <- unname(otras[match(nombres_aca[[k]], names(otras))])
      escrito[[k]] <- paste0(escrito[[k]], "; cambia: ",
                             .partes_huella_distintas_deriva(propia, ajena, reglas, otras))
    }
    columnas[con_regla] <- paste0(columnas[con_regla], " (", escrito, ")")
    .texto_lista_configuracion_deriva(columnas)
  }
  publicadas_distintas <- if (length(reglas_distintas)) {
    attr(reglas_a, "clave")[match(reglas_distintas, names(reglas_a))]
  } else character()
  if (xor(is.null(aplicabilidad_a), is.null(aplicabilidad_b))) {
    .agregar_politica_no_registrada_deriva(
      agregar, "configuracion_aplicabilidad", "declaracion_aplicabilidad",
      texto_aplicabilidad(aplicabilidad_a, reglas_a, reglas_b),
      texto_aplicabilidad(aplicabilidad_b, reglas_b, reglas_a)
    )
  } else if (!is.null(aplicabilidad_a) && !is.null(aplicabilidad_b) &&
      identical(aplicabilidad_a, aplicabilidad_b) && length(reglas_distintas)) {
    # Las mismas columnas con una regla que no se da por la misma. Una que no
    # se puede certificar (nivel c, `.huella_regla_aplicabilidad()`) no se
    # compara, aunque se escriba igual: puede leer algo que cambio. Una
    # certificada con otra forma es casi siempre otra regla, pero el texto no
    # lo prueba -dos reglas distintas pueden elegir las mismas filas-. En los
    # dos casos no se afirma que cambio, ni lo que decide en esas columnas; la
    # severidad dice que lo mas probable es otro universo.
    incomparables <- setdiff(attr(reglas_distintas, "incomparables"), sin_huella)
    publicadas_incomparables <- attr(reglas_a, "clave")[
      match(incomparables, names(reglas_a))
    ]
    publicadas_sin_huella <- attr(reglas_a, "clave")[match(sin_huella, names(reglas_a))]
    publicadas_identidad <- attr(reglas_a, "clave")[match(otra_identidad, names(reglas_a))]
    publicadas_otras <- setdiff(publicadas_distintas,
                                c(publicadas_incomparables, publicadas_sin_huella,
                                  publicadas_identidad))
    lista <- function(x) paste0("`", x, "`", collapse = ", ")
    declara <- length(publicadas_incomparables) || length(publicadas_otras)
    descripcion <- paste0(
      if (length(publicadas_identidad)) paste0(
        "La regla de aplicabilidad de ", lista(publicadas_identidad), " es la misma",
        " en los dos perfiles -se escribe igual y tiene la misma forma-, pero cambi\u00f3",
        " lo que lee: un m\u00e9todo o una funci\u00f3n de un paquete, o un paquete de",
        " la cadena de sus dependencias, con otra identidad (otra versi\u00f3n, otra",
        " instalaci\u00f3n, o sin \u00e9l), o una opci\u00f3n de la sesi\u00f3n que cambia",
        " lo que elige; lo que cambi\u00f3 va en cada valor. No se puede",
        " certificar que elija las mismas filas."
      ),
      if (length(publicadas_identidad) &&
          (length(publicadas_sin_huella) || declara)) " ",
      if (length(publicadas_sin_huella)) paste0(
        "Uno de los perfiles no registra la huella de la regla de aplicabilidad de ",
        lista(publicadas_sin_huella), " -una versi\u00f3n anterior no la guardaba-: la",
        " regla se escribe igual en los dos, pero lee una columna con clase o un",
        " valor de afuera, que sin la huella no se pueden leer como eran al",
        " perfilar; no se puede certificar que sea la misma."
      ),
      if (length(publicadas_sin_huella) &&
          (length(publicadas_incomparables) || length(publicadas_otras))) " ",
      if (length(publicadas_incomparables)) paste0(
        "La regla de aplicabilidad de ", lista(publicadas_incomparables),
        " usa algo que no se puede comparar entre los dos perfiles -una",
        " funci\u00f3n que no es de R base, un valor que no es at\u00f3mico, una",
        " f\u00f3rmula o una asignaci\u00f3n dentro de la regla, una columna de otra",
        " clase-: no se da por la misma aunque se escriba igual."
      ),
      if (length(publicadas_incomparables) && length(publicadas_otras)) " ",
      if (length(publicadas_otras)) paste0(
        "La regla de aplicabilidad de ", lista(publicadas_otras),
        " no es la misma en los dos perfiles: es otra regla, o una equivalente",
        " escrita de un modo que la comparaci\u00f3n no reconoce."
      ),
      if (declara) {
        " Lo m\u00e1s probable es que redefina otro universo aplicable."
      }
    )
    agregar(
      NA_character_, "configuracion_aplicabilidad", "no_comparable",
      if (declara) "error" else "sospechoso",
      texto_aplicabilidad(aplicabilidad_a, reglas_a, reglas_b),
      texto_aplicabilidad(aplicabilidad_b, reglas_b, reglas_a),
      descripcion = descripcion,
      evidencia = paste(c(
        "Lo que la regla decide en esas columnas no se afirma.",
        if (declara || length(publicadas_sin_huella)) paste(
          "Para comparar los datos, declarar la misma regla en las dos corridas,",
          "escrita con columnas, constantes y operadores de R base."
        ),
        if (length(publicadas_identidad)) paste(
          "Para comparar los datos con esa regla, perfilar las dos corridas con",
          "la misma instalaci\u00f3n de esos paquetes."
        )
      ), collapse = " ")
    )
  } else if (!is.null(aplicabilidad_a) && !is.null(aplicabilidad_b) &&
      (!identical(aplicabilidad_a, aplicabilidad_b) ||
         length(reglas_distintas))) {
    agregar(
      NA_character_, "configuracion_aplicabilidad", "modificado",
      "error", texto_aplicabilidad(aplicabilidad_a, reglas_a, reglas_b),
      texto_aplicabilidad(aplicabilidad_b, reglas_b, reglas_a),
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
    agregar, politicas = list()) {
  # La forma de la distribucion. Con una muestra de algun lado no hay deriva de
  # la tabla que afirmar (la fila `muestra` lo declara). Tampoco si la
  # comparacion no puede decidir que las dos cifras miden lo mismo: un perfil que
  # no trae la unidad o la politica de centinelas, o una configuracion que
  # redefine el universo -centinelas, aplicabilidad, columnas opcionales-, o una
  # fila `no_comparable` o de unidad de la misma columna. Las filas nuevas no
  # pueden contradecir a las que la comparacion ya publica. La proporcion de un
  # patron que la muestra no prueba no cuenta: el reparto de las categorias sale
  # de la columna entera. Medido: al dejar de afirmarla se callaban 82 derivas de
  # categorias ciertas en 1.141 pares de tablas.
  cambios <- cambios[!vapply(
    cambios, function(x) isTRUE(attr(x, "sin_probar")), logical(1L)
  )]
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
  # Una configuracion que un perfil no registra cuenta como vacia. Sin regla el
  # universo es la tabla entera: una declaracion que cambio no saca la columna
  # si los dos perfiles prueban que su universo fue la tabla entera, la misma
  # prueba que decide sus medidas (`.universo_entero_en_los_dos_deriva()`).
  enteras <- .universo_entero_en_los_dos_deriva(anterior, actual)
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
    if (.clave_bytes(nombre) %in% declaradas_distintas &&
        !.nombres_para_operar(nombre) %in% enteras) {
      return(TRUE)
    }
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
      # Una politica distinta que decide todo en la columna decide su
      # distribucion (`.frenar_medidas_columna_deriva()`).
      if (!is.null(.politica_que_condiciona_deriva(
        "deriva_media", mapa_a$original[match(columna, mapa_a$clave)], politicas
      ))) next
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
# operar (`NULL`: todas).
.politicas_que_condicionan_deriva <- function(cambios, anterior, actual) {
  if (!length(cambios)) return(.frenos_campos_no_registrados_deriva(anterior, actual))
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
    alcanzadas <- if (length(alcances)) {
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
    lee_la_mascara <- any(vapply(registro[argumentos], function(r) {
      isTRUE(r$lee_la_mascara)
    }, logical(1L)))
    if (lee_la_mascara) {
      fuera <- .columnas_declaradas_fuera_deriva(anterior, actual, alcances)
      if (!is.na(columna)) fuera <- intersect(fuera, .nombres_para_operar(columna))
      if (length(fuera)) {
        salida[[length(salida) + 1L]] <- list(
          argumentos = argumentos, fila = aspecto, tipos = "valor_fuera_de_aplicabilidad",
          columnas = fuera, excepto = character()
        )
      }
      tocadas <- if (!is.null(columnas)) union(columnas, fuera)
      if (is.null(tocadas) || length(tocadas)) {
        salida <- c(salida, .politicas_de_la_mascara_deriva(
          argumentos, aspecto, tocadas, anterior, actual
        ))
      }
    }
    if (!is.null(columnas) && !length(columnas)) next
    excepto <- Reduce(intersect, lapply(registro[argumentos], function(r) {
      if (is.null(r$excepto)) character() else r$excepto
    }))
    salida[[length(salida) + 1L]] <- list(
      argumentos = argumentos, fila = aspecto, tipos = tipos,
      columnas = columnas, excepto = excepto,
      rango = .alcance_rango_deriva(anterior, actual, alcances, columnas),
      universo = .alcance_de_universo_deriva(alcances)
    )
    if (any(vapply(registro[argumentos], function(r) isTRUE(r$relacional),
                   logical(1L)))) {
      salida <- c(salida, .politicas_relacionales_deriva(
        argumentos, aspecto, columnas, anterior, actual
      ))
    }
  }
  # Y lo que deciden los campos que un perfil registra y el otro no. Los de un
  # campo que no corrio entero van primero: su motivo es el que vale, aunque
  # su fila tambien dispare la politica de arriba.
  frenos <- .frenos_campos_no_registrados_deriva(anterior, actual)
  con_motivo <- vapply(frenos, function(f) !is.null(f$motivo), logical(1L))
  c(frenos[con_motivo], salida, frenos[!con_motivo])
}

# Los hallazgos que relacionan la ausencia de varias columnas, para una
# politica que decide que es una ausencia y alcanza `columnas` (`NULL`:
# todas). Contar un texto, un numero o una fecha como ausencia, o sacar una
# columna de la cuenta, cambia esos hallazgos tambien en columnas que la
# politica no toca. Medido sobre los mismos datos: con `"baja"` contada como
# ausencia en `est`, el grupo de `v,w` paso a `est,v,w` y `a` dejo de tener su
# ausencia explicada por `est`, y la comparacion afirmaba un
# `faltantes_conjuntos` y una `posible_ausencia_estructural` resueltos.
# * La ausencia explicada (`.TIPOS_AUSENCIA_EXPLICADA_DERIVA`) de una columna
#   cambia si su determinante es una columna alcanzada: se frena en las
#   alcanzadas y en las que, en alguno de los dos perfiles, nombran una
#   alcanzada en su evidencia.
# * Los faltantes conjuntos se cuentan por patron de filas entre las columnas
#   candidatas, y una columna que entra, sale o cambia sus ausencias reparte
#   las filas de todos los patrones: se frenan todos si alguna de esas columnas
#   puede ser candidata en alguno de los dos perfiles
#   (`.puede_ser_candidata_conjuntos_deriva()`). Una columna con una sola
#   ausencia declarada opcional no cambia ningun grupo.
# * Y una columna que entra en un grupo deja de tener su ausencia explicada
#   por separado: si los grupos se frenan, tambien la ausencia explicada de
#   las columnas de un grupo de alguno de los dos perfiles. Medido: con
#   `"baja"` contada en `est`, `a` -cuya ausencia explicaba `id`- paso al
#   grupo `est,a`, y su `posible_ausencia_estructural` salia `resuelto`.
.politicas_relacionales_deriva <- function(argumentos, fila, columnas,
                                           anterior, actual) {
  if (is.null(columnas)) {
    return(list(list(
      argumentos = argumentos, fila = fila,
      tipos = c(.TIPOS_AUSENCIA_EXPLICADA_DERIVA, "faltantes_conjuntos"),
      columnas = NULL, excepto = character()
    )))
  }
  tocadas <- unique(c(columnas, .nombran_columnas_deriva(
    anterior, actual, .TIPOS_AUSENCIA_EXPLICADA_DERIVA, columnas
  )))
  cuales <- c(sentinelas_numericos = "sentinelas", cadenas_ausencia = "cadenas",
              centinelas_fecha = "fechas")[argumentos]
  cuales <- if (length(cuales) == 1L && !is.na(cuales)) unname(cuales) else NULL
  candidatas <- vapply(tocadas, function(columna) {
    valores <- if (columna %in% columnas) cuales else NULL
    .puede_ser_candidata_conjuntos_deriva(anterior, columna, valores, actual) ||
      .puede_ser_candidata_conjuntos_deriva(actual, columna, valores, anterior)
  }, logical(1L))
  salida <- list()
  if (any(candidatas)) {
    tocadas <- unique(c(tocadas, .columnas_en_grupos_deriva(anterior),
                        .columnas_en_grupos_deriva(actual)))
    salida[[1L]] <- list(
      argumentos = argumentos, fila = fila, tipos = "faltantes_conjuntos",
      columnas = NULL, excepto = character()
    )
  }
  c(salida, list(list(
    argumentos = argumentos, fila = fila,
    tipos = .TIPOS_AUSENCIA_EXPLICADA_DERIVA, columnas = tocadas,
    excepto = character()
  )))
}

# Las columnas de los grupos de faltantes conjuntos de un perfil, como nombres
# para operar: de la traza, que las trae aparte -un nombre puede llevar comas-,
# o del nombre del grupo.
.columnas_en_grupos_deriva <- function(perfil) {
  h <- perfil$hallazgos
  if (!is.data.frame(h) || !nrow(h)) return(character())
  filas <- which(as.character(h$tipo_hallazgo) == "faltantes_conjuntos" &
                   !is.na(h$columna))
  salida <- character()
  for (i in filas) {
    traza <- if ("trazabilidad" %in% names(h)) h$trazabilidad[[i]] else NULL
    miembros <- if (is.list(traza) && is.character(traza$columnas)) {
      traza$columnas
    } else trimws(strsplit(as.character(h$columna[[i]]), ",", fixed = TRUE)[[1L]])
    salida <- c(salida, .nombres_para_operar(miembros))
  }
  unique(salida)
}

# Las columnas con un hallazgo de `tipos` que, en alguno de los dos perfiles,
# nombra en su evidencia -entre comillas invertidas, como las nombra el
# paquete- alguna de `columnas` (nombres para operar).
.nombran_columnas_deriva <- function(anterior, actual, tipos, columnas) {
  salida <- character()
  todas <- .nombres_para_operar(as.character(c(anterior$columnas$columna,
                                               actual$columnas$columna)))
  for (perfil in list(anterior, actual)) {
    h <- perfil$hallazgos
    if (!is.data.frame(h) || !nrow(h)) next
    filas <- which(as.character(h$tipo_hallazgo) %in% tipos &
                     !is.na(h$columna))
    for (i in filas) {
      evidencia <- as.character(h$evidencia[[i]])
      if (is.na(evidencia)) next
      # Una evidencia que no se puede leer como texto, o que nombra algo que
      # no es una columna de los perfiles -un nombre escrito de otro modo-, no
      # dice a quien nombra: cuenta como que nombra una alcanzada.
      nombra <- tryCatch({
        nombrados <- regmatches(evidencia, gregexpr("`[^`]+`", evidencia))[[1L]]
        claves <- .nombres_para_operar(sub("^`(.*)`$", "\\1", nombrados))
        any(claves %in% columnas) || !all(claves %in% todas)
      }, error = function(e) TRUE)
      if (isTRUE(nombra)) {
        salida <- c(salida, .nombres_para_operar(as.character(h$columna[[i]])))
      }
    }
  }
  unique(salida)
}

# Si la columna puede entrar en la cuenta de faltantes conjuntos de un perfil,
# con su configuracion o con la del otro: si sus ausencias -faltantes y
# disfrazados- pueden estar entre los minimos y el maximo con que se eligen las
# candidatas (`.diagnosticar_patrones_ausencia()`). Con la otra configuracion
# una columna declarada con universo propio deja de estarlo, y cuenta tambien
# lo que hoy esta fuera de su universo (`n_no_aplica`); y con una politica de
# valores (`valores`: `"sentinelas"`, `"cadenas"` o `"fechas"`) se suman las
# celdas con un valor que las dos listas tratan distinto y este perfil no
# conto, que solo se saben por el vocabulario de una columna de texto: si no,
# pueden ser todas. Contar solo las ausencias del perfil daba por no candidata
# una columna que con la otra lista lo era. `TRUE` si no se sabe.
.puede_ser_candidata_conjuntos_deriva <- function(perfil, columna,
                                                 valores = NULL, otro = NULL) {
  columnas <- perfil$columnas
  if (!is.data.frame(columnas) || !"columna" %in% names(columnas)) return(TRUE)
  originales <- as.character(columnas$columna)
  indice <- match(columna, .nombres_para_operar(originales))
  if (is.na(indice)) return(FALSE)
  cifra <- function(campo) .cifra_columna_deriva(perfil, indice, campo)
  filas <- suppressWarnings(as.numeric(perfil$meta$filas_totales))
  totales <- cifra("n_faltantes_totales")
  if (length(filas) != 1L || is.na(filas) || is.na(totales)) return(TRUE)
  fuera <- cifra("n_no_aplica")
  reales <- cifra("n_faltantes")
  extra <- if (is.null(valores)) 0 else {
    .ocurrencias_no_contadas_deriva(perfil, otro, indice, originales[[indice]],
                                    valores, filas)
  }
  alto <- totales + (if (is.na(fuera)) filas else fuera) + extra
  bajo <- if (is.na(reales)) 0 else reales
  alto >= max(.min_ausentes_conjuntos, filas * .min_prop_ausencia_conjuntos) &&
    bajo <= filas * .max_prop_ausencia_conjuntos
}

# Cuantas celdas de la columna tienen un valor que las dos listas tratan
# distinto y que este perfil no conto como ausencia. Solo se sabe por el
# vocabulario guardado de una columna de texto, para las cadenas; si no, son
# todas las filas.
.ocurrencias_no_contadas_deriva <- function(perfil, otro, indice, original,
                                            valores, filas) {
  if (!identical(valores, "cadenas") || is.null(otro)) return(filas)
  propia <- .lista_valores_columna_deriva(perfil, original, "cadenas")
  ajena <- .lista_valores_columna_deriva(otro, original, "cadenas")
  if (is.null(propia) || is.null(ajena)) return(filas)
  difieren <- setdiff(ajena, propia)
  if (!length(difieren)) return(0)
  # Un perfil que no guarda el vocabulario -uno de la 0.1.2 sin valores- no
  # dice cuantas celdas tiene cada valor.
  if (!is.data.frame(perfil$general$vocabulario) ||
      !all(c("columna", "valor") %in% names(perfil$general$vocabulario))) {
    return(filas)
  }
  lado <- .vocabulario_lado_deriva(perfil, indice)
  if (!identical(lado$estado, "comparable") ||
      !all(c("valor", "frecuencia") %in% names(lado$tabla))) {
    return(filas)
  }
  plegados <- .minusculas_para_comparar(
    .texto_analizable(as.character(lado$tabla$valor))$valores
  )
  frecuencias <- suppressWarnings(as.numeric(lado$tabla$frecuencia))
  if (anyNA(frecuencias)) return(filas)
  sum(frecuencias[plegados %in% difieren])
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

# La fila de dos perfiles que leyeron la ausencia declarada con reglas distintas,
# que cuentan distinto sobre los mismos datos, como dos que la declararon
# distinta. Sale si alguna columna guarda celdas declaradas; lo que esas celdas
# deciden lo frena el registro (`.campos_meta_deriva()`).
.comparar_lectura_ausencia_deriva <- function(anterior, actual, agregar) {
  reglas <- c(.regla_lectura_ausencia(anterior), .regla_lectura_ausencia(actual))
  if (identical(reglas[[1L]], reglas[[2L]]) ||
      !length(.columnas_con_celdas_declaradas_deriva(anterior, actual))) {
    return(invisible(NULL))
  }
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
  invisible(NULL)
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
    # Las celdas pueden ser de otra columna: un bloque de faltantes, una ausencia
    # que otra explica.
    x$descripcion <- paste0(
      "No se sabe si cambi\u00f3 (`", texto(x, "aspecto"), "`): lo deciden celdas ",
      "declaradas ausentes que los dos perfiles leyeron con reglas distintas ",
      "(la fila `configuracion_lectura_ausencia`)."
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

# Uno de los dos perfiles es de una version que contaba como un valor el `NULL` de una
# columna de lista, y que leia como lista un BLOB sin la clase `blob`: sobre los mismos
# datos salian otros faltantes, otros distintos, otro tipo y otros hallazgos. Lo que
# cambio en una columna que ese perfil leyo como lista no se afirma, una fila por
# columna y aspecto. Si ninguno lo registra, los dos la leyeron igual.
.frenar_lectura_listas_deriva <- function(cambios, anterior, actual) {
  registra <- vapply(list(anterior, actual), function(perfil) {
    identical(perfil$meta[["lectura_listas"]], .LECTURA_LISTAS_PERFIL)
  }, logical(1L))
  if (!length(cambios) || registra[[1L]] == registra[[2L]]) return(cambios)
  viejo <- if (registra[[1L]]) actual else anterior
  if (!all(c("columna", "tipo_declarado") %in% names(viejo$columnas))) return(cambios)
  listas <- .nombres_para_operar(as.character(
    viejo$columnas$columna[viejo$columnas$tipo_declarado %in% "lista"]
  ))
  if (!length(listas)) return(cambios)
  texto <- function(x, campo) as.character(x[[campo]][[1L]])
  # Y los hallazgos sin columna que leen faltantes o comparan filas: dos filas que solo
  # difieren en un `NULL` y un `NA` son iguales con una lectura y distintas con la otra.
  de_la_tabla <- c(
    "filas_vacias", "filas_duplicadas", "faltantes_conjuntos", "ausencia_dependiente",
    "clave_no_unica", "clave_con_ausentes", "posible_ausencia_estructural"
  )
  frenadas <- vapply(cambios, function(x) {
    if (texto(x, "cambio") %in% "no_comparable") return(FALSE)
    if (is.na(texto(x, "columna"))) {
      # El tipo va en los valores, o al principio de la evidencia si cambio su cuenta.
      return(any(c(
        texto(x, "valor_anterior"), texto(x, "valor_actual"),
        sub(":.*$", "", texto(x, "evidencia"))
      ) %in% de_la_tabla))
    }
    .nombres_para_operar(texto(x, "columna")) %in% listas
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
    x$cambio <- "no_comparable"
    x$severidad <- "sospechoso"
    x$descripcion <- paste0(
      "No se sabe si cambi\u00f3 (`", texto(x, "aspecto"), "`): uno de los perfiles es ",
      "de una versi\u00f3n del paquete que contaba como un valor el `NULL` de una ",
      "columna de lista, y el otro lo cuenta como un faltante."
    )
    x$evidencia <- paste(
      "Volver a perfilar los datos anteriores con la versi\u00f3n actual lo resuelve."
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
    # De un valor fuera del universo aplicable no se sabe en que filas esta.
    if (is.data.frame(columnas) && any(vapply(seq_len(nrow(columnas)), function(i) {
      en_alcanzadas(columnas$columna[[i]]) && .con_valores_fuera_deriva(perfil, i)
    }, logical(1L)))) mascara <- NULL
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
  # `duplicados_aproximados` aparecido de verdad. Con el tope en `Inf` el
  # perfil no mide el largo (`largo_maximo` es `NA`), y se acota con el largo
  # de cada columna (`.largo_combinado_maximo_deriva()`).
  if ("max_largo_valor" %in% cambiaron) {
    topes <- suppressWarnings(as.numeric(c(
      evaluado_a$parametros[["max_largo_valor"]],
      evaluado_b$parametros[["max_largo_valor"]]
    )))
    largos <- c(.largo_combinado_maximo_deriva(anterior, evaluado_a$columnas),
                .largo_combinado_maximo_deriva(actual, evaluado_b$columnas))
    if (!anyNA(topes) && !anyNA(largos) && max(largos) <= min(topes)) {
      cambiaron <- setdiff(cambiaron, "max_largo_valor")
    }
  }
  unique(unlist(por_parametro[cambiaron]))
}

# El largo mas grande de una fila de las columnas de los duplicados
# aproximados, como entra a la comparacion: normalizado, con las columnas
# unidas por su separador. El que midio el perfil (`largo_maximo`), o, si no
# lo midio -con el tope en `Inf`-, una cota: el largo maximo de cada columna
# por lo mas que la normalizacion de esa columna alarga un caracter
# (`.factor_largo_normalizacion_deriva()`), mas los separadores. Para la cota,
# el perfil tiene que haber leido la tabla entera: el largo de una columna es
# el de las filas que leyo. `NA` si no se sabe.
.largo_combinado_maximo_deriva <- function(perfil, columnas) {
  alcance <- perfil[["duplicados_aproximados", exact = TRUE]][["alcance", exact = TRUE]]
  medido <- if (is.data.frame(alcance) && "largo_maximo" %in% names(alcance)) {
    suppressWarnings(as.numeric(alcance$largo_maximo))
  } else NA_real_
  if (length(medido) == 1L && !is.na(medido)) return(medido)
  tabla <- perfil$columnas
  if (!length(columnas) || !is.data.frame(tabla) ||
      !all(c("columna", "longitud_maxima") %in% names(tabla))) {
    return(NA_real_)
  }
  lectura <- .lectura_memoria_deriva(list(
    perfil = perfil, muestra = .informacion_muestra_deriva(perfil)
  ))
  if (!isTRUE(lectura$cubre)) return(NA_real_)
  lugar <- match(columnas, .clave_bytes(as.character(tabla$columna)))
  if (anyNA(lugar)) return(NA_real_)
  largos <- suppressWarnings(as.numeric(tabla$longitud_maxima[lugar]))
  if (anyNA(largos)) return(NA_real_)
  factores <- vapply(as.character(tabla$columna[lugar]), function(columna) {
    .factor_largo_normalizacion_deriva(perfil, columna)
  }, numeric(1L))
  sum(factores * largos) + .SEPARADOR_FILA_DUPLICADOS * (length(columnas) - 1L)
}

# Lo mas que la normalizacion de una columna alarga un caracter. La
# descomposicion de las letras con marcas va siempre y deja una letra con dos
# marcas en tres caracteres, y una ligadura como `ffi` da tres: tres, salvo que
# la normalizacion quite las marcas (`acentos`) y no expanda las ligaduras, que
# es la de omision. Ningun otro paso alarga: los blancos se juntan, la
# puntuacion y las comillas se quitan, el ancho completo y la caja van uno a
# uno (`R/normalizacion.R`). Sin normalizacion, o si no se sabe cual, tres.
.factor_largo_normalizacion_deriva <- function(perfil, columna) {
  config <- perfil$meta$normalizacion
  if (!is.list(config)) return(3)
  regla <- config$general
  por_columna <- config$por_columna
  if (is.list(por_columna) && length(por_columna) && !is.null(names(por_columna))) {
    lugar <- .indice_nombre(columna, names(por_columna))
    if (!is.na(lugar)) regla <- por_columna[[lugar]]
  }
  if (is.list(regla) && isTRUE(regla$acentos) && isFALSE(regla$ligaduras)) 1 else 3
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
    por_columna = .alcance_por_columna_deriva(anterior, actual),
    declaradas = .alcance_declaradas_deriva(anterior, actual),
    lectura = .columnas_con_celdas_declaradas_deriva(anterior, actual),
    NULL
  )
}

# Las columnas que declara una regla de aplicabilidad en alguno de los dos
# perfiles: sin las reglas registradas, la de cualquiera puede ser otra.
.alcance_declaradas_deriva <- function(anterior, actual) {
  declaradas <- unlist(lapply(list(anterior, actual), function(perfil) {
    as.character(perfil$meta$declaracion_aplicabilidad)
  }), use.names = FALSE)
  unique(.nombres_para_operar(declaradas[!is.na(declaradas)]))
}

# Las columnas donde la declaracion por columna de centinelas o cadenas de
# ausencia que un perfil no registra pudo actuar. Las que declara el otro ya
# las alcanza la fila de cada politica, que compara lo que cada perfil cuenta
# en cada columna (`.alcance_valores_deriva()`). Del que no la registra se
# sabe lo que conto: una entrada por columna que agrega un valor presente lo
# cuenta, asi que la alcanzan las columnas donde conto algo que el otro no
# contaria con su lista -o no se sabe que conto-. Una entrada que quitaba de
# una columna un valor de la lista no deja rastro en lo que se midio: si el
# valor estaba, el perfil lo midio como un valor mas (un limite de la ayuda).
.alcance_por_columna_deriva <- function(anterior, actual) {
  alcanzadas <- character()
  perfiles <- list(anterior, actual)
  incorporadas <- setdiff(.cadenas_na(), .minusculas_para_comparar(.cadenas_na_ambiguas))
  for (lado in 1:2) {
    perfil <- perfiles[[lado]]
    otro <- perfiles[[3L - lado]]
    if ("ausencias_por_columna" %in% names(perfil$meta)) next
    columnas <- perfil$columnas
    if (!is.data.frame(columnas) || !"columna" %in% names(columnas)) next
    originales <- as.character(columnas$columna)
    nombres <- .nombres_para_operar(originales)
    for (i in seq_along(nombres)) {
      cifra <- function(campo) .cifra_columna_deriva(perfil, i, campo)
      total <- cifra("n_faltantes_disfrazados")
      if (isTRUE(total == 0)) next
      numericos <- cifra("n_faltantes_disfrazados_numericos")
      textuales <- cifra("n_faltantes_disfrazados_textuales")
      disfrazados <- .disfrazados_columna_deriva(perfil, i, nombres[[i]])
      lista_s <- .lista_valores_columna_deriva(otro, originales[[i]], "sentinelas")
      lista_c <- .lista_valores_columna_deriva(otro, originales[[i]], "cadenas")
      sin_explicar_s <- !isTRUE(numericos == 0) &&
        (!disfrazados$contados_conocidos || is.null(lista_s) ||
           !all(disfrazados$contados %in% lista_s))
      sin_explicar_c <- !isTRUE(textuales == 0) &&
        (!disfrazados$marcas_enteras || is.null(lista_c) ||
           !all(disfrazados$marcas %in% c(lista_c, incorporadas)))
      if (is.na(total) || sin_explicar_s || sin_explicar_c) {
        alcanzadas <- c(alcanzadas, nombres[[i]])
      }
    }
  }
  unique(alcanzadas[!is.na(alcanzadas)])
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

# La regla de aplicabilidad de cada columna declarada, en orden de bytes del
# nombre, con su nivel de certificacion y su forma canonica
# (`.certificar_regla_deriva()`). Los nombres son la clave con que opera el
# paquete (`.nombres_para_operar()`), la misma que dan las columnas de la
# comparacion; el atributo `clave` trae la de `.clave_bytes()`, con que se
# publican, y `escrito`, la regla como se escribio. La regla se busca con
# `.indice_nombre()`, no con `[[`: con un nombre en codificacion `bytes`, `[[`
# aborta al traducirlo. Con la huella que registro el perfil al perfilar
# (`.huellas_aplicabilidad()`) se usa esa; sin ella, se certifica la regla al
# comparar, y solo el nivel a sobre columnas sin clase: lo que la regla tomo de
# su entorno, y los metodos de una columna con clase, no se pueden leer como
# eran al perfilar. `NULL` si el perfil no registra la declaracion.
.reglas_aplicabilidad_deriva <- function(perfil) {
  if (!"declaracion_aplicabilidad" %in% names(perfil$meta)) return(NULL)
  declaradas <- as.character(perfil$meta$declaracion_aplicabilidad)
  declaradas <- declaradas[!duplicated(.clave_bytes(declaradas))]
  reglas <- perfil$meta$reglas_aplicabilidad
  nombres_reglas <- if (is.list(reglas)) names(reglas) else NULL
  huellas <- perfil$meta$huellas_aplicabilidad
  huellas <- if (is.list(huellas) && identical(huellas$version, 2L) &&
                 is.list(huellas$reglas)) huellas$reglas else NULL
  nombres_huellas <- if (length(huellas)) names(huellas) else NULL
  tipos <- if (is.data.frame(perfil$columnas) &&
               all(c("columna", "tipo_declarado") %in% names(perfil$columnas))) {
    stats::setNames(as.character(perfil$columnas$tipo_declarado),
                    as.character(perfil$columnas$columna))
  } else character()
  leidas <- lapply(declaradas, function(columna) {
    lugar <- if (length(nombres_reglas)) {
      .indice_nombre(columna, nombres_reglas)
    } else NA_integer_
    if (is.na(lugar)) {
      return(list(nivel = NA_character_, texto = NA_character_,
                  escrito = NA_character_))
    }
    regla <- reglas[[lugar]]
    # Con el envoltorio: `deparse()` escribe los numeros con `scipen`.
    escrito <- tryCatch(
      paste(.deparse_por_omision(regla, width.cutoff = 500L), collapse = " "),
      error = function(e) NA_character_
    )
    lugar_huella <- if (length(nombres_huellas)) {
      .indice_nombre(columna, nombres_huellas)
    } else NA_integer_
    huella <- if (!is.na(lugar_huella)) huellas[[lugar_huella]] else {
      entorno <- environment(regla)
      leida <- .huella_regla_aplicabilidad(regla, tipos, function(nombre, funcion) {
        .valor_regla_deriva(nombre, entorno, funcion)
      }, con_clase = FALSE)
      if (identical(leida$nivel, "b")) {
        list(nivel = "c", texto = NA_character_)
      } else leida
    }
    list(nivel = as.character(huella$nivel)[[1L]],
         texto = as.character(huella$texto)[[1L]], escrito = escrito,
         registrada = !is.na(lugar_huella),
         opciones = if (is.character(huella$opciones) && length(huella$opciones) == 1L) {
           huella$opciones
         } else NA_character_,
         opciones_cambian = isTRUE(huella$opciones_cambian))
  })
  nivel <- vapply(leidas, function(x) x$nivel, character(1L))
  texto <- vapply(leidas, function(x) x$texto, character(1L))
  escrito <- vapply(leidas, function(x) x$escrito, character(1L))
  registrada <- vapply(leidas, function(x) isTRUE(x$registrada), logical(1L))
  opciones <- vapply(leidas, function(x) {
    if (is.null(x$opciones)) NA_character_ else x$opciones
  }, character(1L))
  opciones_cambian <- vapply(leidas, function(x) isTRUE(x$opciones_cambian), logical(1L))
  claves <- .clave_bytes(declaradas)
  orden <- .orden_por_bytes(claves)
  operar <- .nombres_para_operar(declaradas)[orden]
  salida <- stats::setNames(texto[orden], operar)
  attr(salida, "nivel") <- stats::setNames(nivel[orden], operar)
  attr(salida, "clave") <- claves[orden]
  attr(salida, "escrito") <- escrito[orden]
  attr(salida, "registrada") <- registrada[orden]
  attr(salida, "opciones") <- stats::setNames(opciones[orden], operar)
  attr(salida, "opciones_cambian") <- stats::setNames(opciones_cambian[orden], operar)
  if (is.list(perfil$meta$huellas_aplicabilidad)) {
    attr(salida, "paquetes") <- perfil$meta$huellas_aplicabilidad$paquetes
    attr(salida, "dependencias") <- perfil$meta$huellas_aplicabilidad$dependencias
  }
  salida
}

# Como se escribe la forma canonica de una regla: los numeros con todas sus
# cifras.
.CONTROL_REGLA_DERIVA <- c("keepNA", "keepInteger", "niceNames",
                           "showAttributes", "digits17")

# Lo que una regla de nivel a puede llamar. El criterio: una funcion de `base`
# que es primitiva o que no despacha con `UseMethod()` -una que despacha busca
# un metodo tambien para un vector sin clase-, cuyo resultado depende solo de
# sus argumentos: no del locale, de las opciones ni de un generador aleatorio.
# Fuera quedan `tolower()`/`toupper()` y `grepl()` (locale), `format()` y
# `as.character()` sobre numeros (opciones), `Sys.*`, el azar, `rev()` (despacha
# con `UseMethod()`), las que buscan un nombre (`get()`), asignan o evaluan, y
# todas las de otros paquetes, salvo la de un paquete que tapa a una de la lista
# (`.dueno_enmascarada_deriva()`), que entra por su identidad. `nchar()`
# tampoco: con caracteres depende de la codificacion de la sesion, y con bytes,
# de la del texto, que la huella no
# distingue (`latin1` y UTF-8 son el mismo valor para ella) y que una columna
# puede cambiar sin cambiar la regla. Lo que depende de la sesion por los
# tipos -ordenar textos, un texto contra un numero, una fecha-hora contra un
# texto- se revisa aparte.
.FUNCIONES_REGLA_CERTIFICADAS_DERIVA <- c(
  "(", "{", "!", "&", "|", "xor", "==", "!=", "<", "<=", ">", ">=", "+", "-", "*",
  "/", "^", "%%", "%/%", "%in%", "match", "is.na", "c", "abs", "is.element",
  "ifelse", "isTRUE", "isFALSE", "round", "as.numeric", "as.integer", "[", "[[",
  "names", ":", "seq_len", "seq_along", "is.finite", "is.infinite", "is.nan",
  "length", "sign", "sqrt", "floor", "ceiling", "trunc", "exp", "log"
)

# Los operadores de la lista: se escriben sin nombres de argumentos.
.OPERADORES_REGLA_DERIVA <- c(
  "(", "{", "!", "&", "|", "==", "!=", "<", "<=", ">", ">=", "+", "-", "*", "/",
  "^", "%%", "%/%", ":", "[", "[["
)

# Los tipos de columna (los de `.tipo_columna_regla_deriva()`) que una regla
# certificada puede leer: vectores de base y las clases de base cuyos metodos
# son los de R base.
.TIPOS_REGLA_SIMPLES_DERIVA <- c(
  "entero", "doble", "texto", "factor", "factor-ordenado", "logico", "fecha",
  "fecha-hora", "difftime"
)

# Los tipos de columna sin clase: sus operaciones no despachan metodos S3, asi
# que una regla sobre ellos da lo mismo con cualquier registro de metodos. Son
# los unicos que se certifican sin huella, al comparar: los metodos que se ven
# entonces no son los de cuando se perfilo.
.TIPOS_REGLA_SIN_CLASE_DERIVA <- c("entero", "doble", "texto", "logico")

# Donde `10L` y `10` comparan igual: contra un numero. Contra un texto o un
# factor no, porque el numero se escribe como texto y `100000` es `"1e+05"`.
.TIPOS_REGLA_NUMERICOS_DERIVA <- c(
  "entero", "doble", "logico", "fecha", "fecha-hora", "difftime"
)

# Donde ordenar (`<`, `<=`, `>`, `>=`) no depende del locale: numeros, fechas,
# logicos y factores ordenados. Ordenar textos depende de la intercalacion de
# la sesion.
.TIPOS_REGLA_ORDENABLES_DERIVA <- c(
  "entero", "doble", "logico", "fecha", "fecha-hora", "difftime",
  "factor-ordenado"
)

# Las clases de base que una columna puede tener en una regla certificada.
.CLASES_REGLA_SIMPLES_DERIVA <- list(
  "factor", c("ordered", "factor"), "Date", c("POSIXct", "POSIXt"), "difftime"
)

# El tipo de una columna para certificar una regla: el de `.tipo_declarado()`
# si es un vector de base o de una clase de `.CLASES_REGLA_SIMPLES_DERIVA`. Con
# otra clase sobre un vector atomico de base -`IDate` de `data.table`, que es
# `c("IDate", "Date")` sobre enteros-, el tipo de base que hereda y su clase
# entera (`.tipo_clase_regla_deriva()`): la regla se lee como sobre ese tipo, y
# los metodos que despacha para la clase entran en la huella por su identidad.
# Si no, su clase, que no se certifica; tambien la de un objeto S4, aunque su
# clase sea de base: un metodo S4 se despacha sin la tabla de metodos S3 que se
# revisa.
.tipo_columna_regla_deriva <- function(x) {
  if (isS4(x)) return(paste0("clase:", class(x)[[1L]]))
  if (is.object(x) && !any(vapply(.CLASES_REGLA_SIMPLES_DERIVA, identical,
                                  logical(1L), class(x)))) {
    heredado <- .tipo_heredado_regla_deriva(x)
    if (!is.na(heredado)) return(.tipo_clase_regla_deriva(heredado, class(x)))
    return(paste0("clase:", class(x)[[1L]]))
  }
  tryCatch(as.character(.tipo_declarado(x))[[1L]],
           error = function(e) NA_character_)
}

# El tipo de base que una columna con clase hereda: el de la clase de base que
# extiende (fecha, fecha-hora, duracion, factor) o, si no extiende ninguna, el
# de su vector. `NA` si no es un vector atomico de base, o si es un objeto S4:
# un metodo S4 se despacha sin la tabla de metodos S3 que se revisa.
.tipo_heredado_regla_deriva <- function(x) {
  if (isS4(x) || !typeof(x) %in% c("logical", "integer", "double", "character") ||
      !is.null(dim(x))) {
    return(NA_character_)
  }
  if (inherits(x, "POSIXct")) return("fecha-hora")
  if (inherits(x, "Date")) return("fecha")
  if (inherits(x, "difftime")) return("difftime")
  if (inherits(x, "factor")) {
    return(if (inherits(x, "ordered")) "factor-ordenado" else "factor")
  }
  switch(typeof(x), logical = "logico", integer = "entero", double = "doble",
         character = "texto")
}

# El tipo de una columna con una clase que no es de base: el tipo heredado y la
# clase, separados por un caracter que un nombre de clase no lleva.
.SEPARADOR_TIPO_CLASE_DERIVA <- "\u001f"

.tipo_clase_regla_deriva <- function(heredado, clase) {
  paste(c("clase", heredado, clase), collapse = .SEPARADOR_TIPO_CLASE_DERIVA)
}

.partes_tipo_clase_deriva <- function(tipo) {
  if (length(tipo) != 1L || is.na(tipo) ||
      !startsWith(tipo, paste0("clase", .SEPARADOR_TIPO_CLASE_DERIVA))) {
    return(NULL)
  }
  partes <- strsplit(tipo, .SEPARADOR_TIPO_CLASE_DERIVA, fixed = TRUE)[[1L]]
  if (length(partes) < 3L) return(NULL)
  list(heredado = partes[[2L]], clase = partes[-(1:2)])
}

# Como se lee una columna en la regla: su tipo de base, el heredado si tiene una
# clase de paquete.
.tipo_semantico_regla_deriva <- function(tipo) {
  partes <- .partes_tipo_clase_deriva(tipo)
  if (is.null(partes)) tipo else partes$heredado
}

# La clase con que una columna despacha metodos: la de su tipo de base, o la
# suya entera si es de un paquete; vacia sin clase.
.clases_tipo_regla_deriva <- function(tipo) {
  partes <- .partes_tipo_clase_deriva(tipo)
  if (!is.null(partes)) return(partes$clase)
  if (length(tipo) != 1L || is.na(tipo)) return(character())
  switch(tipo, factor = "factor", "factor-ordenado" = c("ordered", "factor"),
         fecha = "Date", "fecha-hora" = c("POSIXct", "POSIXt"),
         difftime = "difftime", character())
}

# El valor de `nombre` como lo resuelve una regla con entorno `entorno`, como
# lo busca R: una funcion llamada por su nombre salta lo que no es una
# funcion. `list(valor)`, o `NULL` si no se encuentra. Al perfilar es el valor
# que la regla uso.
.valor_regla_deriva <- function(nombre, entorno, funcion = FALSE) {
  modo <- if (funcion) "function" else "any"
  if (!is.environment(entorno) ||
      !exists(nombre, envir = entorno, mode = modo, inherits = TRUE)) {
    return(NULL)
  }
  tryCatch(list(get(nombre, envir = entorno, mode = modo, inherits = TRUE)),
           error = function(e) NULL)
}

# Si `valor`, llamada como `nombre`, es la funcion de R base de ese nombre, o
# la que el paquete define con el mismo nombre y el mismo efecto (bajo
# `load_all()` se ve antes que la de base).
.funcion_certificada_deriva <- function(nombre, valor) {
  nombre %in% .FUNCIONES_REGLA_CERTIFICADAS_DERIVA &&
    exists(nombre, envir = baseenv(), inherits = FALSE) &&
    (identical(valor, get(nombre, envir = baseenv(), inherits = FALSE)) ||
       identical(valor, get0(nombre, envir = asNamespace("lupa"),
                             inherits = FALSE)))
}

# El paquete de `valor` si, llamada como `nombre` desde una regla con entorno
# `entorno`, es la funcion de un paquete que tapa a la de base de la lista:
# `bit64` adjunto tapa `%in%`, `match()`, `is.element()` y `:` con funciones de
# su espacio de nombres; `terra`, `%in%`, `match()`, `isTRUE()` e `isFALSE()`
# con genericas S4 derivadas de las de base, cuyo paquete es el del lugar donde
# la regla las ve. Se certifica como un metodo, por su identidad
# (`.identidad_funcion_deriva()`), y por lo que despacha para las clases de sus
# argumentos (`.despacho_enmascarada_deriva()`). `NULL` si no es eso: una
# escrita fuera de un paquete no se certifica, porque su entorno puede cambiar
# sin que cambie su codigo.
.dueno_enmascarada_deriva <- function(nombre, valor, entorno) {
  if (!nombre %in% .FUNCIONES_REGLA_CERTIFICADAS_DERIVA ||
      !exists(nombre, envir = baseenv(), inherits = FALSE) ||
      !is.function(valor) || is.primitive(valor)) {
    return(NULL)
  }
  if (.generica_s4_de_base_deriva(nombre, valor)) {
    return(.dueno_por_lugar_deriva(nombre, valor, entorno))
  }
  ambiente <- environment(valor)
  if (is.environment(ambiente) && isNamespace(ambiente) &&
      !identical(ambiente, .BaseNamespaceEnv)) {
    return(ambiente)
  }
  NULL
}

# Si `valor` es una generica S4 estandar derivada de la funcion de base
# `nombre` (la de `setGeneric("match")`).
.generica_s4_de_base_deriva <- function(nombre, valor) {
  isS4(valor) && inherits(valor, "standardGeneric") &&
    identical(tryCatch(as.vector(valor@generic), error = function(e) NULL), nombre) &&
    identical(tryCatch(as.vector(valor@package), error = function(e) NULL), "base")
}

# El espacio de nombres del lugar donde una regla con entorno `entorno` ve
# `nombre` como `valor`: un espacio de nombres, o el `package:` adjunto de uno
# cargado que tiene el mismo objeto. `NULL` si lo ve en otro lugar (el global,
# un entorno propio).
.dueno_por_lugar_deriva <- function(nombre, valor, entorno) {
  e <- if (is.environment(entorno)) entorno else globalenv()
  while (!identical(e, emptyenv())) {
    visto <- get0(nombre, envir = e, mode = "function", inherits = FALSE)
    if (!is.null(visto)) {
      if (!identical(visto, valor)) return(NULL)
      if (isNamespace(e)) {
        return(if (identical(e, .BaseNamespaceEnv)) NULL else e)
      }
      lugar <- attr(e, "name")
      if (is.character(lugar) && length(lugar) == 1L &&
          startsWith(lugar, "package:")) {
        paquete <- substring(lugar, 9L)
        if (isNamespaceLoaded(paquete) &&
            identical(get0(nombre, envir = asNamespace(paquete), inherits = FALSE),
                      valor)) {
          return(asNamespace(paquete))
        }
      }
      return(NULL)
    }
    e <- parent.env(e)
  }
  NULL
}

# El metodo S4 que la generica `f` elige para las clases de los argumentos de
# la llamada: las de su clase (la primera) o las de un vector sin ella, y
# `missing` para los que no se pasan. Se elige con `methods::selectMethod()`,
# que esta cargado si hay una generica S4. `list(funcion, firma)`, o `NULL` si
# no se sabe.
.despacho_s4_deriva <- function(nombre, f, partes, medidas) {
  if (!isNamespaceLoaded("methods")) return(NULL)
  seleccionar <- get0("selectMethod", envir = asNamespace("methods"),
                      mode = "function", inherits = FALSE)
  if (is.null(seleccionar)) return(NULL)
  argumentos <- tryCatch(as.character(f@signature), error = function(e) character())
  if (!length(argumentos)) return(NULL)
  nombres <- names(partes)
  firma <- vapply(seq_along(argumentos), function(i) {
    lugar <- if (!is.null(nombres)) match(argumentos[[i]], nombres) else NA_integer_
    if (is.na(lugar) && (is.null(nombres) || !any(nzchar(nombres))) &&
        i <= length(partes)) {
      lugar <- i
    }
    if (is.na(lugar)) return("missing")
    medida <- medidas[[lugar]]
    if (is.null(medida)) return(NA_character_)
    if (length(medida$clase)) return(medida$clase[[1L]])
    switch(medida$tipo, character = "character", integer = "integer",
           double = "numeric", logical = "logical", "NULL" = "NULL", NA_character_)
  }, character(1L))
  if (anyNA(firma)) return(NULL)
  metodo <- tryCatch(seleccionar(nombre, signature = firma, optional = TRUE, fdef = f),
                     error = function(e) NULL)
  if (is.null(metodo)) return(NULL)
  funcion <- tryCatch(metodo@.Data, error = function(e) NULL)
  if (!is.function(funcion)) return(NULL)
  list(funcion = funcion, firma = firma)
}

# La generica S3 que una funcion despacha con `UseMethod()`, o `NULL` si no
# despacha.
.generica_que_despacha_deriva <- function(f) {
  buscar <- function(e) {
    if (!is.call(e)) return(NULL)
    if (identical(e[[1L]], as.name("UseMethod")) && length(e) >= 2L &&
        is.character(e[[2L]]) && length(e[[2L]]) == 1L) {
      return(e[[2L]])
    }
    for (parte in as.list(e)[-1L]) {
      encontrada <- buscar(parte)
      if (!is.null(encontrada)) return(encontrada)
    }
    NULL
  }
  buscar(body(f))
}

# Las identidades de una funcion enmascarada llamada como `nombre`, de paquete
# `dueno`: la suya y la del metodo que elige. Una generica S4, el que elige
# `selectMethod()` para las clases de sus argumentos (`.despacho_s4_deriva()`;
# su metodo por omision derivado de la funcion de base no se anota). Una que
# despacha con `UseMethod()`, el que elige para las clases de su primer
# argumento -las de su clase, o las implicitas de un vector sin ella-, buscado
# como lo busca `UseMethod()`: desde la regla, en la tabla de metodos del
# paquete de la generica, y mas alla. `NA` si alguna no se puede certificar o
# no se sabe que despacha.
.despacho_enmascarada_deriva <- function(nombre, f, dueno, partes, medidas, entorno) {
  propia <- .identidad_funcion_deriva(nombre, f, dueno)
  if (is.na(propia) || !nzchar(propia)) return(NA_character_)
  identidades <- paste0(nombre, "=", propia)
  if (.generica_s4_de_base_deriva(nombre, f)) {
    elegido <- .despacho_s4_deriva(nombre, f, partes, medidas)
    if (is.null(elegido)) return(NA_character_)
    suya <- .identidad_funcion_deriva(nombre, elegido$funcion)
    if (is.na(suya)) return(NA_character_)
    if (!nzchar(suya)) return(identidades)
    return(c(identidades, paste0(nombre, "[", paste(elegido$firma, collapse = ","),
                                 "]=", suya)))
  }
  generica <- .generica_que_despacha_deriva(f)
  if (is.null(generica)) return(identidades)
  primera <- if (length(medidas)) medidas[[1L]]
  clases <- if (!is.null(primera)) {
    if (length(primera$clase)) primera$clase else {
      switch(primera$tipo, character = "character", integer = c("integer", "numeric"),
             double = c("double", "numeric"), logical = "logical", NA_character_)
    }
  }
  if (!length(clases) || anyNA(clases)) return(NA_character_)
  tabla <- get0(".__S3MethodsTable__.", envir = environment(f), inherits = FALSE)
  for (clase in c(clases, "default")) {
    metodo <- paste0(generica, ".", clase)
    elegido <- .metodo_efectivo_deriva(metodo, entorno, tabla)
    if (!is.null(elegido)) {
      return(c(identidades, .identidad_metodo_deriva(metodo, elegido)))
    }
  }
  NA_character_
}

# Certifica una regla de aplicabilidad (los niveles se dicen en
# `.huella_regla_aplicabilidad()`) y la lleva a su forma canonica. `tipos` son
# los tipos de las columnas, con su nombre; `resolver(nombre, funcion)` da el
# valor de un nombre que la regla toma de afuera. Devuelve `list(nivel,
# forma)`; con nivel c, `forma` es `NULL`.
.certificar_regla_deriva <- function(regla, tipos, resolver, con_clase = TRUE,
                                     prototipo = NULL, datos = NULL) {
  no <- list(nivel = "c", forma = NULL)
  rm(list = ls(.OPCIONES_DE_LA_REGLA_DERIVA, all.names = TRUE),
     envir = .OPCIONES_DE_LA_REGLA_DERIVA)
  if (!inherits(regla, "formula") || length(regla) != 2L) return(no)
  claves <- .nombres_para_operar(names(tipos))
  tipo_de <- function(nombre) {
    lugar <- match(.nombres_para_operar(nombre), claves)
    if (is.na(lugar)) NA_character_ else unname(tipos[[lugar]])
  }
  tipo_crudo <- tipo_de
  tipo_de <- function(nombre) .tipo_semantico_regla_deriva(tipo_crudo(nombre))
  clases_columna <- function(nombre) .clases_tipo_regla_deriva(tipo_crudo(nombre))
  entorno <- environment(regla)
  nivel <- "a"
  falla <- FALSE
  columnas_leidas <- character()
  enmascaradas <- list()
  duenos <- list()
  desde_base <- character()
  # Lo que la regla resuelve como funcion tiene que ser de base y estar en la
  # lista; un nombre de columna es esa columna, y uno de afuera tiene que valer
  # un valor atomico sin clase.
  recorrer <- function(x) {
    if (falla) return(x)
    if (is.symbol(x)) {
      nombre <- as.character(x)
      if (!nzchar(nombre)) { falla <<- TRUE; return(x) }
      tipo <- tipo_de(nombre)
      if (!is.na(tipo)) {
        permitidos <- if (con_clase) {
          .TIPOS_REGLA_SIMPLES_DERIVA
        } else .TIPOS_REGLA_SIN_CLASE_DERIVA
        # Una clase de un paquete, solo con la huella: sus metodos al comparar
        # no son los de cuando se perfilo.
        con_clase_de_paquete <- !is.null(.partes_tipo_clase_deriva(tipo_crudo(nombre)))
        if (!tipo %in% permitidos || (con_clase_de_paquete && !con_clase)) {
          falla <<- TRUE
        }
        columnas_leidas <<- c(columnas_leidas, nombre)
        return(x)
      }
      valor <- resolver(nombre, FALSE)
      if (is.null(valor) || !.valor_certificable_deriva(valor[[1L]])) {
        falla <<- TRUE
        return(x)
      }
      nivel <<- "b"
      return(valor[[1L]])
    }
    if (is.atomic(x) && length(x) && !is.object(x)) {
      if (.texto_segun_locale_deriva(x)) falla <<- TRUE
      return(x)
    }
    if (!is.call(x)) { falla <<- TRUE; return(x) }
    cabeza <- x[[1L]]
    # `base::T` es el valor de base, sin buscarlo: una constante.
    if (is.symbol(cabeza) && as.character(cabeza) %in% c("::", ":::") &&
        length(x) == 3L && identical(as.character(x[[2L]]), "base")) {
      valor <- get0(as.character(x[[3L]]), envir = baseenv(), inherits = FALSE)
      if (is.null(valor) || !.valor_certificable_deriva(valor)) {
        falla <<- TRUE
        return(x)
      }
      nivel <<- "b"
      return(valor)
    }
    de_base <- FALSE
    if (is.call(cabeza) && is.symbol(cabeza[[1L]]) &&
        as.character(cabeza[[1L]]) %in% c("::", ":::") && length(cabeza) == 3L &&
        identical(as.character(cabeza[[2L]]), "base")) {
      cabeza <- as.symbol(as.character(cabeza[[3L]]))
      x[[1L]] <- cabeza
      de_base <- TRUE
      desde_base <<- unique(c(desde_base, as.character(cabeza)))
    }
    if (!is.symbol(cabeza)) { falla <<- TRUE; return(x) }
    nombre <- as.character(cabeza)
    # `base::f` es la de base aunque un paquete adjunto la tape.
    valor <- if (de_base) {
      if (exists(nombre, envir = baseenv(), inherits = FALSE)) {
        list(get(nombre, envir = baseenv(), inherits = FALSE))
      }
    } else resolver(nombre, TRUE)
    if (is.null(valor)) { falla <<- TRUE; return(x) }
    if (!.funcion_certificada_deriva(nombre, valor[[1L]])) {
      # La de un paquete que tapa a la de base se certifica por su identidad.
      # El mismo nombre resuelto a dos funciones distintas en la misma regla no
      # se escribe.
      previa <- enmascaradas[[nombre]]
      dueno <- .dueno_enmascarada_deriva(nombre, valor[[1L]], entorno)
      if (is.null(dueno) || (!is.null(previa) && !identical(previa, valor[[1L]]))) {
        falla <<- TRUE
        return(x)
      }
      enmascaradas[[nombre]] <<- valor[[1L]]
      duenos[[nombre]] <<- dueno
    }
    partes <- as.list(x)
    for (i in seq_along(partes)[-1L]) {
      if (identical(partes[[i]], quote(expr = ))) { falla <<- TRUE; return(x) }
      partes[[i]] <- recorrer(partes[[i]])
    }
    llamada <- as.call(partes)
    # Los argumentos, ligados como los liga R: `round(x, 2)` y
    # `round(x, digits = 2)` son la misma llamada. Una primitiva se liga con
    # sus argumentos de `args()`. Un operador queda como se escribio: sus
    # lados no llevan nombre, y la forma canonica los ordena.
    definicion <- get(nombre, envir = baseenv(), inherits = FALSE)
    if (is.primitive(definicion)) definicion <- args(definicion)
    if (is.function(definicion) && !nombre %in% .OPERADORES_REGLA_DERIVA) {
      llamada <- tryCatch(match.call(definicion, llamada), error = function(e) NULL)
      if (is.null(llamada)) { falla <<- TRUE; return(x) }
    }
    llamada
  }
  expr <- recorrer(regla[[2L]])
  if (falla) return(no)
  # La clase y el tipo de cada parte de la regla se miden: al perfilar, cada
  # parte se evalua sobre un prototipo de los datos (`.medidor_regla_deriva()`)
  # o, si sobre el no se puede -`y[[1200]]` con mil filas-, sobre los datos
  # enteros, y lo que no se puede evaluar deja la regla en nivel c. Sin datos -al
  # comparar un perfil sin huella, que solo admite columnas sin clase- se leen
  # de la sintaxis. El mismo nombre como `base::f` y como una funcion de un
  # paquete que la tapa no se puede evaluar parte por parte.
  if (length(intersect(desde_base, names(enmascaradas)))) return(no)
  medir <- if (is.null(prototipo)) {
    .medidor_sintactico_deriva(tipo_de, clases_columna)
  } else {
    evaluar_en <- new.env(parent = if (is.environment(entorno)) entorno else globalenv())
    for (nombre in desde_base) {
      assign(nombre, get(nombre, envir = baseenv(), inherits = FALSE), envir = evaluar_en)
    }
    .medidor_regla_deriva(prototipo, evaluar_en, datos)
  }
  # Los metodos que la regla despacha sobre las clases de lo que lee y calcula:
  # los de un paquete entran en la forma por su identidad, y uno escrito fuera
  # de un paquete -en el global, en un `local()`- no se puede comparar.
  despacho <- .metodos_despachados_deriva(expr, tipo_de, entorno, medir,
                                         enmascaradas, duenos)
  if (is.null(despacho)) return(no)
  metodos <- despacho$identidades
  # Ordenar textos depende del locale, y un numero que se compara con un texto
  # se escribe como texto con `scipen` y `OutDec`: con las clases medidas
  # (`despacho`), y ademas por la sintaxis, que distingue un texto escrito de
  # una columna de texto contra una fecha. Sin datos, el orden de textos se lee
  # de la sintaxis.
  if (if (is.null(prototipo)) .ordena_textos_deriva(expr, tipo_de) else despacho$ordena_textos) {
    return(no)
  }
  if (.mezcla_texto_numero_deriva(expr, tipo_de)$mezcla || isTRUE(despacho$mezcla)) return(no)
  # Una fecha contra una fecha-hora bajo un metodo de un paquete -por la clase
  # medida de cada lado: `fe + 1`, `trunc(fe)`, `h - 0`-: el de `lubridate`
  # lleva la fecha a la zona de la fecha-hora, y sin zona es la de la sesion.
  if (despacho$fecha_y_hora && despacho$fecha_con_metodo) return(no)
  # `%in%`, `match()` o `is.element()` sobre algo con clase sin `mtfrm()`
  # propio, salvo un factor, comparan textos: los que escribe `as.character()`
  # -su metodo para esa clase entra en `metodos` por su identidad-. `scipen` y
  # `OutDec`, que escriben los numeros, son los de la sesion, como en cualquier
  # otra evaluacion de la regla; entran en la huella solo si cambian lo que
  # elige (`.opciones_que_cambian_regla_deriva()`).
  # Las reescrituras de la forma canonica -`!(x == y)` como `x != y`, `x > 0`
  # como `0 < x`, `0L` como `0`- suponen que los metodos de los operadores que
  # cambian son complementarios: los de R base, o uno de un paquete que es la
  # misma funcion para las seis comparaciones (los de `lubridate`). Un paquete
  # que registra `==.Date` sin su `!=` deja esa comparacion como se escribio.
  forma <- tryCatch(.regla_canonica_deriva(expr, tipo_de, despacho$reescribir),
                    error = function(e) NULL)
  if (is.null(forma)) return(no)
  list(nivel = nivel, forma = forma, metodos = metodos,
       opciones = if (length(metodos)) .opciones_de_la_regla_deriva())
}

# Cuantas filas tiene el prototipo de los datos sobre el que se miden las partes
# de una regla.
.FILAS_PROTOTIPO_REGLA_DERIVA <- 1000L

# El prototipo de los datos para medir las partes de una regla: las primeras
# filas de cada columna, con sus atributos. No se toman con `[`: el de una
# clase puede devolver otra (`[.foo` que da `bar`), y la clase que se mide
# tiene que ser la de la columna. Una columna S4, una lista o una matriz van
# enteras.
.prototipo_regla_deriva <- function(datos) {
  n <- .FILAS_PROTOTIPO_REGLA_DERIVA
  lapply(datos, function(columna) {
    if (isS4(columna) || !is.atomic(columna) || !is.null(dim(columna)) ||
        length(columna) <= n) {
      return(columna)
    }
    atributos <- attributes(columna)
    parte <- unclass(columna)[seq_len(n)]
    conservar <- atributos[setdiff(names(atributos), c("names", "dim", "dimnames"))]
    attributes(parte) <- c(attributes(parte), conservar)
    parte
  })
}

# Lo que mide la clase y el tipo de una parte de una regla, evaluandola sobre
# el prototipo `prototipo` en el entorno `entorno` y, si sobre el no se puede,
# sobre los datos enteros `datos`. Devuelve `list(clase, tipo)` -`clase` es la
# de `oldClass()`, vacia sin clase-, o `NULL` si no se puede evaluar. Cada
# parte se evalua una vez. Una clase que depende de filas que el prototipo no
# tiene no se ve: es un limite (la ayuda de `comparar_perfiles()`).
.medidor_regla_deriva <- function(prototipo, entorno, datos = NULL) {
  memoria <- new.env(parent = emptyenv())
  fallo <- new.env(parent = emptyenv())
  function(e) {
    clave <- paste(.deparse_por_omision(e, width.cutoff = 500L,
                                        control = .CONTROL_REGLA_DERIVA),
                   collapse = " ")
    guardada <- get0(clave, envir = memoria, inherits = FALSE)
    if (!is.null(guardada)) return(if (isFALSE(guardada)) NULL else guardada)
    previas <- .foto_opciones_sesion()
    on.exit(.restaurar_opciones_sesion(previas), add = TRUE)
    valor <- tryCatch(suppressWarnings(eval(e, prototipo, entorno)),
                      error = function(err) fallo)
    if (identical(valor, fallo) && !is.null(datos)) {
      valor <- tryCatch(suppressWarnings(eval(e, datos, entorno)),
                        error = function(err) fallo)
    }
    medida <- if (identical(valor, fallo)) NULL else {
      list(clase = as.character(oldClass(valor)), tipo = typeof(valor))
    }
    assign(clave, if (is.null(medida)) FALSE else medida, envir = memoria)
    medida
  }
}

# Lo mismo sin datos: la clase de una columna, o la que conserva lo que se
# calcula con ella (`.clases_expresion_deriva()`), y el tipo que se lee de la
# sintaxis. Solo para reglas sobre columnas sin clase.
.medidor_sintactico_deriva <- function(tipo_de, clases_columna) {
  function(e) {
    tipo <- switch(.mezcla_texto_numero_deriva(e, tipo_de)$clase,
                   texto = , textocol = "character", entero = "integer",
                   doble = , fecha = , fechahora = "double", logico = "logical",
                   NA_character_)
    list(clase = .clases_expresion_deriva(e, clases_columna), tipo = tipo)
  }
}

# Un valor que una regla de nivel b puede tomar de afuera: atomico, sin clase y
# de uno de los cuatro tipos con que se compara.
.valor_certificable_deriva <- function(x) {
  is.atomic(x) && length(x) > 0L && !is.object(x) &&
    typeof(x) %in% c("logical", "integer", "double", "character") &&
    !.texto_segun_locale_deriva(x)
}

# Si un texto, o sus nombres, tiene un valor no ASCII sin marca de
# codificacion (`unknown`, el de `read.csv()` o `rawToChar()`): R lo lee con la
# codificacion de la sesion (`LC_CTYPE`), asi que la misma regla compara
# distinto en otra sesion. `perfilar()` marca las columnas de texto al entrar
# (`.marcar_utf8_tabla()`), pero una constante de la regla no se toca: marcarla
# cambiaria como se evalua.
.texto_segun_locale_deriva <- function(x) {
  una <- function(v) {
    if (!is.character(v) || !length(v)) return(FALSE)
    v <- v[!is.na(v) & Encoding(v) == "unknown"]
    length(v) > 0L &&
      any(vapply(v, function(e) any(charToRaw(e) > as.raw(127L)), logical(1L)))
  }
  una(x) || una(names(x))
}

# Las genericas S3 que despacha cada funcion de la lista sobre sus argumentos,
# enumeradas por construccion: una clase de prueba define un metodo para cada
# generica de R -las internas, las de grupo y las de base que llaman a
# `UseMethod()`- que anota su nombre, sigue con `NextMethod()` y devuelve el
# resultado con la clase de su argumento, para que se vea tambien lo que se
# despacha despues sobre ese resultado (`rep()` y despues `[` en `ifelse()`,
# `|` y despues `!` en `xor()`). La clase va sola y sobre las de base que la
# conservan (`Date`, `POSIXct`, `difftime`, `factor`), con uno y con dos
# argumentos con clase, y la tabla es la union en R 4.2.0 a 4.6.2. Una prueba
# lo rehace en la R que corre y exige que lo que se despacha este aca. Las de
# un grupo llevan tambien el grupo (`Ops`, `Math`), que despacha si la clase no
# define la propia.
.GENERICAS_FUNCIONES_REGLA_DERIVA <- list(
  "!" = "!", "&" = "&", "|" = "|", xor = c("!", "&", "|"),
  "+" = "+", "-" = c("-", "as.Date", "as.POSIXct"), "*" = "*", "/" = "/", "^" = "^",
  "%%" = "%%", "%/%" = "%/%",
  "%in%" = c("as.POSIXlt", "as.character", "as.vector", "length", "mtfrm"),
  match = c("as.POSIXlt", "as.character", "as.vector", "length", "mtfrm"),
  is.element = c("[", "as.POSIXlt", "as.character", "as.vector", "dim", "length",
                 "levels", "mtfrm"),
  is.na = "is.na", c = c("as.Date", "as.POSIXct", "as.character", "c", "levels"),
  abs = "abs", round = "round",
  ifelse = c("!", "[", "[<-", "length", "levels", "rep"),
  isTRUE = c("is.na", "length"), isFALSE = c("!", "is.na", "length"),
  as.numeric = c("as.double", "as.numeric", "as.vector"), as.integer = "as.integer",
  "[" = "[", "[[" = "[[", names = "names", seq_along = "length",
  is.finite = "is.finite", is.infinite = "is.infinite", is.nan = "is.nan",
  length = "length", sign = "sign", sqrt = "sqrt", floor = "floor",
  ceiling = "ceiling", trunc = c("-", "as.Date", "as.POSIXlt", "round", "trunc"),
  exp = "exp", log = "log"
)

.genericas_de_funcion_deriva <- function(nombre) {
  # Una comparacion, con las seis: la forma canonica escribe `x > 0` como
  # `0 < x` y `!(x <= 50)` como `50 < x`, y las dos escrituras tienen que dar
  # los mismos metodos.
  if (nombre %in% c("==", "!=", "<", "<=", ">", ">=", "!")) {
    return(c("==", "!=", "<", "<=", ">", ">=", "!", "Ops"))
  }
  propias <- .GENERICAS_FUNCIONES_REGLA_DERIVA[[nombre]]
  if (is.null(propias)) return(character())
  grupos <- c(
    if (any(propias %in% c("!", "&", "|", "+", "-", "*", "/", "^", "%%", "%/%",
                           "==", "!=", "<", "<=", ">", ">="))) "Ops",
    if (any(propias %in% c("abs", "round", "sign", "sqrt", "floor", "ceiling",
                           "trunc", "exp", "log"))) "Math"
  )
  unique(c(propias, grupos))
}

# El metodo que R despacha con el nombre `metodo` desde una regla con entorno
# `entorno`: el que se ve desde la regla hasta su entorno de nivel superior; si
# no, el registrado en la tabla de metodos de base (donde van los de un paquete
# para una generica de base); si no, el que se ve mas alla. `NULL` si no hay.
.metodo_efectivo_deriva <- function(metodo, entorno, tabla) {
  if (!is.environment(entorno)) entorno <- globalenv()
  tope <- topenv(entorno)
  e <- entorno
  repeat {
    f <- get0(metodo, envir = e, mode = "function", inherits = FALSE)
    if (!is.null(f)) return(f)
    if (identical(e, tope) || identical(e, emptyenv())) break
    e <- parent.env(e)
  }
  registrado <- if (is.environment(tabla)) get0(metodo, envir = tabla, inherits = FALSE)
  if (!is.null(registrado)) return(registrado)
  if (identical(tope, emptyenv())) return(NULL)
  get0(metodo, envir = parent.env(tope), mode = "function", inherits = TRUE)
}

# La identidad de un metodo despachado: `""` si es el de R base (o no hay
# ninguno), el paquete con su version y la huella de su codigo si viene de un
# paquete, y `NA` si se escribio fuera de un paquete: su entorno puede cambiar
# sin que cambie su codigo.
.identidad_metodo_deriva <- function(metodo, f) {
  identidad <- .identidad_funcion_deriva(metodo, f)
  if (is.na(identidad) || !nzchar(identidad)) return(identidad)
  paste0(metodo, "=", identidad)
}

# La identidad de una funcion que se ve con el nombre `nombre`: `""` si es la de
# R base de ese nombre (o no hay ninguna), el paquete con su version y la huella
# de su codigo si viene de un paquete, y `NA` si se escribio fuera de uno. La
# misma funcion registrada con dos nombres tiene la misma identidad.
.identidad_funcion_deriva <- function(nombre, f, ambiente = environment(f)) {
  propio <- get0(nombre, envir = .BaseNamespaceEnv, mode = "function", inherits = FALSE)
  if (is.null(f) || identical(f, propio)) return("")
  if (is.primitive(f) || !is.environment(ambiente) || !isNamespace(ambiente)) {
    return(NA_character_)
  }
  version <- tryCatch(as.character(getNamespaceVersion(ambiente)),
                      error = function(e) "")
  codigo <- paste(.deparse_por_omision(f), collapse = "\n")
  paquete <- .codigo_paquete_deriva(ambiente)
  if (is.na(paquete)) return(NA_character_)
  identidad <- paste0(getNamespaceName(ambiente), "@", version, ":", .md5_textos(codigo),
                      ":", paquete)
  .anotar_opciones_leidas_deriva(identidad, f, ambiente)
  identidad
}

# Las opciones de la sesion que leen los metodos de una regla: el mismo codigo
# con otra opcion elige otras filas. Medido: un metodo de un paquete que devuelve
# `TRUE` si una opcion lo dice, y la opcion que cambia entre los dos perfiles,
# daban la misma regla y cinco cambios que no hubo. `bit64`, por ejemplo, lee
# `integer64_semantics` y `bit64.promoteInteger64ToCharacter`. Los nombres se
# leen del codigo del metodo y del de las funciones de su paquete que nombra,
# entre comillas o no: los de `getOption("x")` y `options("x")`. Uno calculado no
# se sabe. La lectura de
# cada funcion se guarda en la sesion, por su identidad, que cambia con los
# archivos del paquete.
.OPCIONES_LEIDAS_DERIVA <- new.env(parent = emptyenv())
.OPCIONES_DE_LA_REGLA_DERIVA <- new.env(parent = emptyenv())

.anotar_opciones_leidas_deriva <- function(identidad, f, ambiente) {
  opciones <- get0(identidad, envir = .OPCIONES_LEIDAS_DERIVA, inherits = FALSE)
  if (is.null(opciones)) {
    opciones <- tryCatch(.opciones_que_lee_deriva(f, ambiente),
                         error = function(e) character())
    assign(identidad, opciones, envir = .OPCIONES_LEIDAS_DERIVA)
  }
  for (opcion in opciones) assign(opcion, TRUE, envir = .OPCIONES_DE_LA_REGLA_DERIVA)
  invisible(opciones)
}

# Las funciones de R base que llaman o traen otra por su nombre entre comillas.
.LLAMAN_POR_NOMBRE_DERIVA <- c(
  "do.call", "get", "get0", "mget", "match.fun", "lapply", "sapply", "vapply",
  "mapply", "Map", "Reduce", "Filter", "apply", "tapply", "outer"
)

.opciones_que_lee_deriva <- function(f, ambiente) {
  encontradas <- character()
  llamadas <- character()
  mirar <- function(x) {
    if (is.call(x)) {
      cabeza <- x[[1L]]
      # `base::getOption("x")` tambien.
      nombre <- if (is.symbol(cabeza)) as.character(cabeza) else if (
        is.call(cabeza) && length(cabeza) == 3L && is.symbol(cabeza[[3L]])
      ) as.character(cabeza[[3L]]) else ""
      if (nombre %in% c("getOption", "options") && length(x) > 1L &&
          is.character(x[[2L]]) && length(x[[2L]]) == 1L &&
          (nombre == "getOption" || is.null(names(x)) || !nzchar(names(x)[[2L]]))) {
        encontradas <<- c(encontradas, x[[2L]])
      }
      if (nombre %in% .LLAMAN_POR_NOMBRE_DERIVA) {
        for (parte in as.list(x)[-1L]) {
          if (is.character(parte)) llamadas <<- c(llamadas, parte)
        }
      }
      if (nzchar(nombre)) llamadas <<- c(llamadas, nombre)
    }
    if (is.symbol(x)) llamadas <<- c(llamadas, as.character(x))
    if (is.call(x) || is.pairlist(x) || is.expression(x)) {
      # Un argumento vacio (`x[, 1]`, el de una funcion sin valor por omision) no
      # se puede nombrar sin evaluarlo.
      for (parte in as.list(x)[!vapply(as.list(x), identical, logical(1L), quote(expr = ))]) {
        mirar(parte)
      }
    }
  }
  vistas <- character()
  pendientes <- list(f)
  while (length(pendientes)) {
    actual <- pendientes[[1L]]
    pendientes <- pendientes[-1L]
    if (is.primitive(actual)) next
    llamadas <- character()
    mirar(formals(actual))
    mirar(body(actual))
    nuevas <- setdiff(llamadas, c(vistas, ""))
    vistas <- c(vistas, nuevas)
    for (nombre in nuevas) {
      otra <- get0(nombre, envir = ambiente, mode = "function", inherits = FALSE)
      if (!is.null(otra)) pendientes <- c(pendientes, list(otra))
    }
  }
  unique(encontradas)
}

# Las opciones anotadas para una regla, como se escriben en su huella: el nombre
# y la huella de su valor al perfilar, o `sin_valor`.
.opciones_de_la_regla_deriva <- function() {
  nombres <- .sort_por_bytes(ls(.OPCIONES_DE_LA_REGLA_DERIVA, all.names = TRUE))
  vapply(nombres, function(nombre) {
    valor <- getOption(nombre)
    escrito <- if (grepl("^[A-Za-z0-9._-]+$", nombre, useBytes = TRUE)) nombre else {
      .md5_textos(nombre)
    }
    paste0(escrito, "=", if (is.null(valor)) "sin_valor" else if (is.atomic(valor)) {
      .huella_constante_regla_deriva(valor)
    } else .huella_objeto_deriva(valor))
  }, character(1L), USE.NAMES = FALSE)
}

# La identidad de un paquete sale solo de lo instalado, nunca del estado de la
# sesion, y solo de lo que su codigo puede ejecutar o leer: el md5 de esos
# archivos de su carpeta (`.archivos_paquete_deriva()`) y la misma identidad de
# cada paquete de `Depends` e `Imports` de su `DESCRIPTION` instalado, hasta el
# final de la cadena (`.identidad_instalada_deriva()`). Los de R mismo
# (prioridad `base`) no, como R. Lo que este cargado, las tablas de metodos que
# otros paquetes llenan, el locale y los objetos que un paquete cambia mientras
# corre no entran: dos sesiones con la misma instalacion dan la misma. Dos
# instalaciones que se comportan distinto dan otra; reinstalar el mismo fuente
# da la misma salvo el codigo compilado, si el compilador no lo reproduce (la
# fila declara). Quedan afuera el estado de la sesion que un metodo lee -sus
# opciones van aparte, `.opciones_de_la_regla_deriva()`-, lo que
# lee fuera de su carpeta y de las de sus dependencias declaradas -un paquete
# solo de `Suggests` o que no declara, un archivo del sistema-, un metodo que
# otro paquete registra para una generica que el metodo llama por dentro, una
# funcion del paquete cambiada en la sesion, un paquete reinstalado mientras
# la sesion lo tiene cargado y R mismo. Un espacio de nombres sin carpeta
# (armado en la sesion) se identifica por su contenido
# (`.contenido_paquete_deriva()`). Las identidades se calculan una vez por
# perfil (`.olvidar_codigo_paquetes_deriva()`), y lo de cada paquete de la
# cadena queda anotado (`.CADENA_PAQUETES_DERIVA`) para que la comparacion diga
# cual cambio. El md5 de los archivos se guarda en la sesion mientras no
# cambien sus nombres, fechas -la de modificacion y la de cambio, que
# `Sys.setFileTime()` no fija- ni tamanos.
.CODIGO_PAQUETES_DERIVA <- new.env(parent = emptyenv())
.ARCHIVOS_PAQUETES_DERIVA <- new.env(parent = emptyenv())
.CADENA_PAQUETES_DERIVA <- new.env(parent = emptyenv())

.codigo_paquete_deriva <- function(ambiente) {
  nombre <- tryCatch(unname(getNamespaceName(ambiente)), error = function(e) NA_character_)
  if (length(nombre) != 1L || is.na(nombre)) return(NA_character_)
  ruta <- tryCatch(getNamespaceInfo(ambiente, "path"), error = function(e) NULL)
  if (is.character(ruta) && length(ruta) == 1L && !is.na(ruta) && dir.exists(ruta)) {
    return(.identidad_instalada_deriva(nombre, ruta))
  }
  clave <- paste0("sin_carpeta:", nombre)
  guardada <- get0(clave, envir = .CODIGO_PAQUETES_DERIVA, inherits = FALSE)
  if (!is.null(guardada)) return(guardada)
  huella <- tryCatch(.md5_textos(paste(.contenido_paquete_deriva(ambiente), collapse = "\n")),
                     error = function(e) NA_character_)
  if (length(huella) != 1L) huella <- NA_character_
  assign(clave, huella, envir = .CODIGO_PAQUETES_DERIVA)
  if (is.null(get0(nombre, envir = .CADENA_PAQUETES_DERIVA, inherits = FALSE))) {
    version <- tryCatch(as.character(getNamespaceVersion(ambiente)), error = function(e) "")
    assign(nombre, list(version = version, propia = huella, dependencias = character()),
           envir = .CADENA_PAQUETES_DERIVA)
  }
  huella
}

# La identidad del paquete `nombre` instalado en la carpeta `ruta`: sus
# archivos y la identidad de cada paquete de `Depends` e `Imports`, buscado
# donde R lo cargaria (`find.package()`: el cargado, o el primero de
# `.libPaths()`); uno que no esta instalado entra como tal. `camino` corta un
# ciclo, que R no admite.
.identidad_instalada_deriva <- function(nombre, ruta, camino = character()) {
  carpeta <- normalizePath(ruta, winslash = "/", mustWork = FALSE)
  clave <- paste0("instalado:", carpeta)
  guardada <- get0(clave, envir = .CODIGO_PAQUETES_DERIVA, inherits = FALSE)
  if (!is.null(guardada)) return(guardada)
  if (carpeta %in% camino) return(paste0("ciclo:", nombre))
  dependencias <- .dependencias_instaladas_deriva(carpeta, nombre)
  textos <- vapply(names(dependencias), function(otro) {
    lugar <- dependencias[[otro]]
    paste0(otro, "=", if (is.na(lugar)) "no_instalado" else {
      .identidad_instalada_deriva(otro, lugar, c(camino, carpeta))
    })
  }, character(1L))
  propios <- .archivos_paquete_deriva(carpeta)
  huella <- tryCatch(.md5_textos(paste(c(propios, textos), collapse = "\n")),
                     error = function(e) NA_character_)
  if (length(huella) != 1L) huella <- NA_character_
  assign(clave, huella, envir = .CODIGO_PAQUETES_DERIVA)
  if (is.null(get0(nombre, envir = .CADENA_PAQUETES_DERIVA, inherits = FALSE))) {
    version <- tryCatch(
      unname(read.dcf(file.path(carpeta, "DESCRIPTION"), fields = "Version")[1L, 1L]),
      error = function(e) NA_character_
    )
    propia <- tryCatch(.md5_textos(paste(propios, collapse = "\n")),
                       error = function(e) NA_character_)
    assign(nombre, list(version = if (is.na(version)) "" else version, propia = propia,
                        dependencias = names(dependencias)),
           envir = .CADENA_PAQUETES_DERIVA)
  }
  huella
}

# Lo anotado de los paquetes de las cadenas de un perfil: `paquetes`, con
# `<version>:<md5 de sus archivos>` por nombre, y `dependencias`, los de
# `Depends` e `Imports` de cada uno.
.cadena_registrada_deriva <- function() {
  nombres <- .sort_por_bytes(ls(.CADENA_PAQUETES_DERIVA, all.names = TRUE))
  datos <- lapply(nombres, function(n) get(n, envir = .CADENA_PAQUETES_DERIVA, inherits = FALSE))
  list(
    paquetes = stats::setNames(vapply(datos, function(x) paste0(x$version, ":", x$propia),
                                      character(1L)), nombres),
    dependencias = stats::setNames(lapply(datos, function(x) as.character(x$dependencias)),
                                   nombres)
  )
}

# Los archivos de la carpeta de un paquete que su codigo puede ejecutar o leer
# (`.archivos_legibles_paquete_deriva()`), cada uno con su md5 y su ruta
# relativa; el `DESCRIPTION` sin los campos que dicen cuando y como se
# construyo o instalo (`.texto_descripcion_deriva()`). Lo que el paquete
# escribe en su carpeta despues de instalado tambien entra: si lo lee, cambia
# lo que hace, y la fila declara (medido: de las 422 carpetas instaladas de una
# maquina de trabajo, 2 tenian archivos escritos adentro despues de
# instalarse). Se guarda mientras no cambien los nombres, las fechas -la de
# modificacion y la de cambio- ni los tamanos.
.archivos_paquete_deriva <- function(carpeta) {
  archivos <- .archivos_legibles_paquete_deriva(carpeta)
  completos <- file.path(carpeta, archivos)
  datos <- file.info(completos, extra_cols = FALSE)
  firma <- paste(archivos, as.numeric(datos$mtime), as.numeric(datos$ctime), datos$size,
                 sep = "|", collapse = "\n")
  guardada <- get0(carpeta, envir = .ARCHIVOS_PAQUETES_DERIVA, inherits = FALSE)
  if (!is.null(guardada) && identical(guardada$firma, firma)) return(guardada$textos)
  md5 <- if (length(completos)) unname(tools::md5sum(completos)) else character()
  descripcion <- archivos == "DESCRIPTION"
  if (any(descripcion)) md5[descripcion] <- .texto_descripcion_deriva(completos[descripcion])
  textos <- paste0(archivos, "=", md5)
  assign(carpeta, list(firma = firma, textos = textos), envir = .ARCHIVOS_PAQUETES_DERIVA)
  textos
}

# Los archivos de la carpeta de un paquete que su codigo puede ejecutar o leer,
# con su ruta relativa y en orden de bytes. En una carpeta instalada (con
# `Meta/package.rds`), todos, los ocultos tambien, menos lo que cambia cada vez
# que se instala el mismo fuente (medido instalandolo dos veces en la misma
# biblioteca, desde la carpeta y desde el paquete comprimido): la ayuda
# (`help/`, que guarda la carpeta temporal de la instalacion), `Meta/package.rds`
# (la fecha de construccion) y el `MD5` de un binario. `doc/`, `html/`,
# `INDEX`, las noticias y el resto de `Meta/` salen iguales y entran. En una
# carpeta de fuente (la de `pkgload::load_all()`), `R/`, `src/`, `data/` y
# `inst/` -este con sus ocultos- y, arriba, `DESCRIPTION` y `NAMESPACE`: no la
# historia de git ni la ayuda.
.archivos_legibles_paquete_deriva <- function(carpeta) {
  if (file.exists(file.path(carpeta, "Meta", "package.rds"))) {
    todos <- list.files(carpeta, recursive = TRUE, all.files = TRUE, no.. = TRUE)
    arriba <- sub("/.*$", "", todos)
    fuera <- arriba == "help" | todos %in% c("Meta/package.rds", "MD5")
    return(.sort_por_bytes(todos[!fuera]))
  }
  partes <- lapply(c("R", "src", "data", "inst"), function(sub) {
    lugar <- file.path(carpeta, sub)
    if (!dir.exists(lugar)) return(character())
    file.path(sub, list.files(lugar, recursive = TRUE, all.files = identical(sub, "inst"),
                              no.. = TRUE))
  })
  arriba <- c("DESCRIPTION", "NAMESPACE")
  .sort_por_bytes(c(unlist(partes), arriba[file.exists(file.path(carpeta, arriba))]))
}

# El md5 de un `DESCRIPTION` sin los campos que dicen cuando y como se
# construyo o instalo -`Built`, `Packaged`, `Date/Publication`, `Repository`,
# los `Remote*` de una instalacion desde git-: reinstalar el mismo fuente, o
# instalarlo desde otro repositorio, no lo cambia. Se lee por bytes, linea a
# linea; una linea que empieza con espacio sigue al campo anterior.
.texto_descripcion_deriva <- function(archivo) {
  crudo <- tryCatch(readBin(archivo, "raw", n = file.info(archivo)$size),
                    error = function(e) raw())
  if (!length(crudo)) return(NA_character_)
  lineas <- strsplit(rawToChar(crudo[crudo != as.raw(0L)]), "\n", fixed = TRUE,
                     useBytes = TRUE)[[1L]]
  lineas <- sub("\r$", "", lineas, useBytes = TRUE)
  continua <- grepl("^[ \t]", lineas, useBytes = TRUE)
  campo <- ifelse(continua, NA_character_, sub(":.*$", "", lineas, useBytes = TRUE))
  # Cada linea de continuacion es del ultimo campo que empezo antes.
  indice <- cumsum(!continua)
  indice[indice == 0L] <- NA_integer_
  campos <- campo[!continua][indice]
  fuera <- !is.na(campos) & (campos %in% c("Built", "Packaged", "Date/Publication",
                                            "Repository") | startsWith(campos, "Remote"))
  .md5_textos(paste(lineas[!fuera], collapse = "\n"))
}

# Los paquetes de `Depends` e `Imports` del `DESCRIPTION` de la carpeta de un
# paquete, con la carpeta donde R los cargaria (`NA` si no esta instalado), en
# orden de bytes; sin R, sin el mismo y sin los de R mismo (prioridad `base`).
.dependencias_instaladas_deriva <- function(carpeta, nombre) {
  archivo <- file.path(carpeta, "DESCRIPTION")
  campos <- if (file.exists(archivo)) {
    tryCatch(read.dcf(archivo, fields = c("Depends", "Imports")), error = function(e) NULL)
  }
  if (is.null(campos)) return(character())
  texto <- paste(campos[!is.na(campos)], collapse = ",")
  paquetes <- trimws(sub("\\(.*$", "", strsplit(texto, ",", fixed = TRUE)[[1L]]))
  paquetes <- .sort_por_bytes(unique(paquetes[nzchar(paquetes) &
                                                !paquetes %in% c("R", nombre)]))
  lugares <- vapply(paquetes, function(otro) {
    lugar <- tryCatch(find.package(otro, quiet = TRUE), error = function(e) character())
    if (length(lugar)) lugar[[1L]] else NA_character_
  }, character(1L))
  de_r <- vapply(lugares, function(lugar) {
    if (is.na(lugar)) return(FALSE)
    prioridad <- tryCatch(read.dcf(file.path(lugar, "DESCRIPTION"), fields = "Priority")[1L, 1L],
                          error = function(e) NA_character_)
    identical(unname(prioridad), "base")
  }, logical(1L))
  lugares[!de_r]
}

# El contenido de un espacio de nombres sin carpeta, como texto: el de sus
# funciones y la huella de sus objetos que no son funciones
# (`.huella_objeto_deriva()`). Sin sus tablas de metodos, que otros paquetes
# llenan.
.contenido_paquete_deriva <- function(ambiente) {
  objetos <- .sort_por_bytes(ls(ambiente, all.names = TRUE))
  textos <- vapply(objetos, function(objeto) {
    if (startsWith(objeto, ".__")) return("")
    valor <- tryCatch(get0(objeto, envir = ambiente, inherits = FALSE),
                      error = function(e) NULL)
    if (is.function(valor)) {
      if (is.primitive(valor)) return("")
      return(paste(c(objeto, .deparse_por_omision(valor)), collapse = "\n"))
    }
    if (is.environment(valor) || is.null(valor)) return("")
    paste0(objeto, "=", .huella_objeto_deriva(valor))
  }, character(1L))
  textos[nzchar(textos)]
}

# La huella de un objeto que no es una funcion: el md5 de su serializacion con
# las funciones de adentro escritas como texto y los entornos y punteros como
# su tipo (`.objeto_normalizado_deriva()`), para que no dependa de lo que la
# sesion compilo ni de direcciones de memoria.
.huella_objeto_deriva <- function(x) {
  normal <- tryCatch(.objeto_normalizado_deriva(x), error = function(e) "<objeto>")
  crudo <- tryCatch(serialize(normal, NULL, version = 2L), error = function(e) NULL)
  if (is.null(crudo)) return("<objeto>")
  .md5_crudos(list(crudo))
}

.objeto_normalizado_deriva <- function(x, profundidad = 0L) {
  if (profundidad > 30L) return("<profundo>")
  if (is.function(x)) {
    return(paste(c("<funcion>", .deparse_por_omision(x)), collapse = "\n"))
  }
  tipo <- typeof(x)
  if (tipo %in% c("environment", "externalptr", "weakref", "bytecode", "promise",
                  "...", "any", "char")) {
    return(paste0("<", tipo, ">"))
  }
  if (tipo %in% c("symbol", "language", "expression")) {
    return(paste(c("<lenguaje>", .deparse_por_omision(x)), collapse = "\n"))
  }
  atributos <- attributes(x)
  normales <- if (length(atributos)) {
    lapply(atributos, .objeto_normalizado_deriva, profundidad = profundidad + 1L)
  }
  if (isS4(x) || tipo == "S4") {
    return(list("<S4>", normales))
  }
  if (tipo == "list") {
    valores <- lapply(unclass(x), .objeto_normalizado_deriva,
                      profundidad = profundidad + 1L)
    return(list("<lista>", unname(valores), normales))
  }
  valores <- as.vector(unclass(x))
  if (is.null(normales)) valores else list("<vector>", valores, normales)
}

.olvidar_codigo_paquetes_deriva <- function() {
  rm(list = ls(.CODIGO_PAQUETES_DERIVA, all.names = TRUE),
     envir = .CODIGO_PAQUETES_DERIVA)
  rm(list = ls(.CADENA_PAQUETES_DERIVA, all.names = TRUE),
     envir = .CADENA_PAQUETES_DERIVA)
}

# Los metodos que una regla despacha sobre las clases de las columnas que lee
# (`clases_columna(nombre)`). Para cada llamada, las genericas de su funcion
# (`.genericas_de_funcion_deriva()`) con cada clase de sus argumentos: la de
# una columna, o la que conserva lo que se calcula con ella (`x[1]`, `c(x)`,
# `x + 1` con una fecha); `as.numeric(x) > 0` compara un numero y no despacha
# nada de la clase de `x`. Para una fecha contra un texto escrito,
# `as.Date.character()`, con que `Ops.Date` lo lee. Y para una funcion de un
# paquete que tapa a la de base (`enmascaradas`), su identidad y la del metodo
# que despacha (`.despacho_enmascarada_deriva()`). Solo esos: que otro paquete
# registre un metodo para otra clase o para otra funcion no cambia la regla.
# Devuelve `NULL` si alguno se escribio fuera de un paquete; si no, una lista:
# * `identidades`: las de los que no son de R base
#   (`.identidad_metodo_deriva()`), en orden;
# * `reescribir`: que reescrituras de la forma canonica valen
#   (`.regla_canonica_deriva()`). Las de las comparaciones, si para cada clase
#   comparada las seis comparaciones despachan la misma funcion -las de R base,
#   o la misma de un paquete- y ningun paquete tapa una comparacion ni `!`; las
#   de `&` y `|`, si despachan las de R base; el entero de `%in%`, si `%in%` es
#   el de base, no despacha un `mtfrm()` de un paquete y no compara texto;
# * `fecha_con_metodo`: si una fecha o una fecha-hora despacha un metodo de un
#   paquete.
.metodos_despachados_deriva <- function(expr, tipo_de, entorno, medir,
                                        enmascaradas = list(), duenos = list()) {
  comparaciones <- c("==", "!=", "<", "<=", ">", ">=")
  es_fecha <- function(clases) "Date" %in% clases
  es_hora <- function(clases) any(c("POSIXct", "POSIXt") %in% clases)
  tabla <- get0(".__S3MethodsTable__.", envir = .BaseNamespaceEnv, inherits = FALSE)
  fecha_y_hora <- FALSE
  en_texto <- FALSE
  ordena_textos <- FALSE
  mezcla <- FALSE
  # Como se compara lo que da una parte, por su clase y su tipo medidos.
  como_se_compara <- function(medida) {
    if (is.null(medida)) return("otro")
    clases <- medida$clase
    if ("factor" %in% clases) return(if ("ordered" %in% clases) "ordenado" else "texto")
    if (es_fecha(clases)) return("fecha")
    if (es_hora(clases)) return("fechahora")
    switch(medida$tipo, character = "texto", double = "doble", integer = "entero",
           logical = "logico", "otro")
  }
  metodos <- character()
  propias <- character()
  hay_texto <- FALSE
  todas <- character()
  comparadas <- list()
  logicas <- list()
  de_fecha <- character()
  falla <- FALSE
  # Devuelve la clase medida de lo que da `e`, y anota los metodos de sus
  # llamadas con las clases medidas de sus argumentos.
  clases_de <- function(e) {
    if (falla) return(character())
    if (is.character(e)) hay_texto <<- TRUE
    medida <- medir(e)
    if (is.null(medida)) {
      falla <<- TRUE
      return(character())
    }
    propia <- medida$clase
    if (es_fecha(propia) || es_hora(propia)) de_fecha <<- unique(c(de_fecha, propia))
    if (!is.call(e) || !is.symbol(e[[1L]])) return(propia)
    nombre <- as.character(e[[1L]])
    partes <- as.list(e)[-1L]
    hijas <- lapply(partes, clases_de)
    if (falla) return(character())
    clases <- unique(unlist(hijas))
    todas <<- unique(c(todas, clases))
    genericas <- .genericas_de_funcion_deriva(nombre)
    if (nombre %in% c(comparaciones, "!")) {
      for (h in hijas) if (length(h)) comparadas[[length(comparadas) + 1L]] <<- h
    }
    if (nombre %in% c("&", "|")) {
      for (h in hijas) if (length(h)) logicas[[length(logicas) + 1L]] <<- h
    }
    # Ordenar textos depende del locale -salvo contra una fecha, que lee el
    # texto como fecha, o un factor ordenado-, y un texto junto a un doble o a
    # una fecha-hora los escribe como texto (`scipen`, la zona), por lo que se
    # mide de cada lado.
    if (nombre %in% c(comparaciones, "%in%", "match", "is.element", "c", "ifelse")) {
      lados <- if (identical(nombre, "ifelse")) partes[-1L] else partes
      como <- vapply(lapply(lados, medir), como_se_compara, character(1L))
      if (nombre %in% c("<", "<=", ">", ">=") &&
          (("texto" %in% como && !any(c("fecha", "ordenado") %in% como)) ||
             "otro" %in% como)) {
        ordena_textos <<- TRUE
      }
      if ("texto" %in% como && any(c("doble", "fechahora") %in% como)) mezcla <<- TRUE
    }
    # Una fecha y una fecha-hora en la misma comparacion o en `c()`, por la
    # clase medida de cada lado.
    if (nombre %in% c(comparaciones, "c") &&
        any(vapply(hijas, es_fecha, logical(1L))) &&
        any(vapply(hijas, es_hora, logical(1L)))) {
      fecha_y_hora <<- TRUE
    }
    # Algo con clase en `%in%`, `match()` o `is.element()` sin un `mtfrm()`
    # propio se escribe como texto (`mtfrm.default()` llama a `as.character()`,
    # que despacha por su clase), salvo un factor, que es su texto. Un objeto
    # S4 no: sus metodos S4 no se revisan.
    if (nombre %in% c("%in%", "match", "is.element")) {
      for (i in seq_along(hijas)) {
        h <- hijas[[i]]
        if (!length(h) || "factor" %in% h) next
        propio <- any(vapply(h, function(clase) {
          !is.null(.metodo_efectivo_deriva(paste0("mtfrm.", clase), entorno, tabla))
        }, logical(1L)))
        if (propio) next
        en_texto <<- TRUE
        medida <- medir(partes[[i]])
        if (is.null(medida) || identical(medida$tipo, "S4")) {
          falla <<- TRUE
          return(character())
        }
        metodos <<- c(metodos, paste0("as.character.", h))
      }
    }
    if (length(clases) && length(genericas)) {
      if ("Ops" %in% genericas && any(c("factor", "ordered") %in% clases)) {
        genericas <- c(genericas, "levels")
      }
      metodos <<- c(metodos, as.vector(outer(genericas, clases, paste, sep = ".")))
    }
    f <- if (nombre %in% names(enmascaradas)) enmascaradas[[nombre]]
    if (!is.null(f)) {
      identidades <- .despacho_enmascarada_deriva(nombre, f, duenos[[nombre]], partes,
                                                  lapply(partes, medir), entorno)
      if (anyNA(identidades)) falla <<- TRUE
      propias <<- c(propias, identidades)
    }
    propia
  }
  clases_de(expr)
  if (falla) return(NULL)
  if ("Date" %in% todas && hay_texto) metodos <- c(metodos, "as.Date.character")
  identidades <- vapply(unique(metodos), function(metodo) {
    .identidad_metodo_deriva(metodo, .metodo_efectivo_deriva(metodo, entorno, tabla))
  }, character(1L))
  identidades <- c(identidades, propias)
  if (anyNA(identidades)) return(NULL)
  # La funcion que despacha `op` para un lado de clase `clases`: el primer
  # `op.clase` u `Ops.clase`, en el orden de la clase.
  efectiva <- function(op, clases) {
    for (clase in clases) {
      for (metodo in c(paste0(op, ".", clase), paste0("Ops.", clase))) {
        f <- .metodo_efectivo_deriva(metodo, entorno, tabla)
        if (!is.null(f)) return(.identidad_funcion_deriva(metodo, f))
      }
    }
    ""
  }
  de_base <- function(ops, clases) {
    ids <- vapply(ops, efectiva, character(1L), clases = clases)
    !anyNA(ids) && all(!nzchar(ids))
  }
  # Las clases comparadas cuyas seis comparaciones despachan las de R base.
  comparadas_base <- Filter(function(clases) de_base(comparaciones, clases),
                            unique(comparadas))
  identidades <- unname(identidades[nzchar(identidades)])
  # El nombre del metodo o de la funcion de cada identidad
  # (`<nombre>=<paquete>@<version>:<huella>`).
  nombres <- sub("=[A-Za-z0-9.]+@[^@=]*$", "", identidades)
  tapadas <- names(enmascaradas)
  comparaciones_tapadas <- any(c(comparaciones, "!") %in% tapadas)
  # Una comparacion se reescribe si los dos lados, medidos, son sin clase o de
  # una clase cuyas seis comparaciones despachan las de R base: que un paquete
  # despache la misma funcion para las seis no prueba que `!=` sea la contraria
  # de `==` (un `Ops` que decide por `.Generic`).
  de_comparacion_base <- function(clases) {
    any(vapply(comparadas_base, identical, logical(1L), clases))
  }
  comparacion <- function(lados) {
    !comparaciones_tapadas && all(vapply(lados, function(lado) {
      medida <- medir(lado)
      !is.null(medida) && (!length(medida$clase) || de_comparacion_base(medida$clase))
    }, logical(1L)))
  }
  # Donde `10L` y `10` comparan igual: contra un numero sin clase, o contra una
  # fecha, una fecha-hora o una duracion que despachan las comparaciones de
  # base (comparan numeros). Contra otra clase, no: una clase sobre enteros en
  # `%in%` se escribe como texto, y `1e+05` no es `100000`.
  numerica <- function(lado) {
    medida <- medir(lado)
    if (is.null(medida) || !medida$tipo %in% c("integer", "double")) return(FALSE)
    if (!length(medida$clase)) return(TRUE)
    any(vapply(list("Date", c("POSIXct", "POSIXt"), "difftime"), identical,
               logical(1L), medida$clase)) &&
      de_comparacion_base(medida$clase)
  }
  reescribir <- list(
    comparaciones = comparacion,
    numerica = numerica,
    logicas = !any(c("&", "|") %in% tapadas) &&
      all(vapply(unique(logicas), function(clases) de_base(c("&", "|"), clases),
                 logical(1L))),
    entero_en = !en_texto && !"%in%" %in% tapadas && !any(startsWith(nombres, "mtfrm."))
  )
  fecha_con_metodo <- length(de_fecha) > 0L &&
    any(vapply(nombres, function(metodo) any(endsWith(metodo, paste0(".", de_fecha))),
               logical(1L)))
  list(identidades = .sort_por_bytes(unique(identidades)),
       reescribir = reescribir, fecha_con_metodo = fecha_con_metodo,
       fecha_y_hora = fecha_y_hora, en_texto = en_texto,
       ordena_textos = ordena_textos, mezcla = mezcla)
}

# Lo que conserva la clase de sus argumentos: `x[1]`, `c(x)`, `x + 1` con una
# fecha, `round(x)`.
.CONSERVAN_CLASE_DERIVA <- c("(", "{", "[", "[[", "c", "+", "-", "round", "trunc",
                             "floor", "ceiling", "rep")

# La clase de lo que da una expresion de una regla: la de una columna, o la que
# conserva lo que se calcula con ella (`.CONSERVAN_CLASE_DERIVA`); vacia si no
# tiene.
.clases_expresion_deriva <- function(e, clases_columna) {
  if (is.symbol(e)) return(clases_columna(as.character(e)))
  if (!is.call(e) || !is.symbol(e[[1L]]) ||
      !as.character(e[[1L]]) %in% .CONSERVAN_CLASE_DERIVA) {
    return(character())
  }
  unique(unlist(lapply(as.list(e)[-1L], .clases_expresion_deriva,
                       clases_columna = clases_columna)))
}

# Si la regla ordena textos: `<`, `<=`, `>` o `>=` con un lado que es una
# columna de un tipo que no se ordena sin locale, o un texto. Un texto contra
# un factor ordenado no: se compara por el orden de sus niveles. Ni contra una
# fecha: `Ops.Date` lo lee como fecha (`as.Date.character()`, que entra en la
# huella por su identidad) y compara numeros.
.ordena_textos_deriva <- function(e, tipo_de) {
  if (!is.call(e)) return(FALSE)
  nombre <- if (is.symbol(e[[1L]])) as.character(e[[1L]]) else ""
  if (nombre %in% c("<", "<=", ">", ">=")) {
    lados <- as.list(e)[-1L]
    ordenado <- any(vapply(lados, function(lado) {
      is.symbol(lado) &&
        isTRUE(tipo_de(as.character(lado)) %in% c("factor-ordenado", "fecha"))
    }, logical(1L)))
    for (lado in lados) {
      if (is.character(lado) && !ordenado) return(TRUE)
      if (is.symbol(lado)) {
        tipo <- tipo_de(as.character(lado))
        if (!is.na(tipo) && !tipo %in% .TIPOS_REGLA_ORDENABLES_DERIVA) return(TRUE)
      }
      if (is.call(lado) && !.lado_numerico_deriva(lado, tipo_de)) return(TRUE)
    }
  }
  any(vapply(as.list(e)[-1L], .ordena_textos_deriva, logical(1L),
             tipo_de = tipo_de))
}

# Si un lado calculado de una comparacion de orden da un numero: `match()`,
# `as.numeric()`, `as.integer()`, `length()`, `seq_len()`, `seq_along()` o `:`, o aritmetica y funciones numericas de la lista sobre
# columnas ordenables y constantes no textuales.
.lado_numerico_deriva <- function(e, tipo_de) {
  if (is.symbol(e)) {
    tipo <- tipo_de(as.character(e))
    return(!is.na(tipo) && tipo %in% .TIPOS_REGLA_ORDENABLES_DERIVA)
  }
  if (is.atomic(e)) return(!is.character(e))
  if (!is.call(e) || !is.symbol(e[[1L]])) return(FALSE)
  nombre <- as.character(e[[1L]])
  # Dan un numero sea cual sea lo que reciben.
  if (nombre %in% c("match", "as.numeric", "as.integer", "length",
                    "seq_len", "seq_along", ":")) {
    return(TRUE)
  }
  nombre %in% c("(", "+", "-", "*", "/", "^", "%%", "%/%", "abs", "round",
                "sign", "sqrt", "floor", "ceiling", "trunc", "exp", "log") &&
    all(vapply(as.list(e)[-1L], .lado_numerico_deriva, logical(1L),
               tipo_de = tipo_de))
}

# Si la regla mezcla un texto con un numero no entero, o con una fecha-hora,
# donde R convierte uno en el otro -una comparacion, `%in%`, `match()`,
# `is.element()`, `c()`, `ifelse()`-, o redondea una fecha-hora o la pone en
# `%in%` o `match()`: el texto de un doble depende de `scipen`
# y de `OutDec` (`100000` es `"1e+05"` o `"100000"`), y una fecha-hora lee el
# texto en la zona horaria de la sesion. El texto de un entero no depende de
# nada (`100000L` es siempre `"100000"`). Una fecha (`Date`) lee el texto con
# formatos numericos y sin zona, pero elige el formato con el primer valor no
# ausente: contra una constante es uno solo, contra una columna depende del
# orden de las filas. Un factor cuenta como texto. Devuelve `list(clase,
# mezcla)`, con la clase de lo que da la expresion: "texto" (escrito en la
# regla), "textocol" (de una columna), "entero", "doble", "logico", "fecha",
# "fechahora" u "otro".
.mezcla_texto_numero_deriva <- function(e, tipo_de) {
  clase_columna <- function(tipo) {
    if (is.na(tipo)) return("otro")
    if (tipo %in% c("texto", "factor", "factor-ordenado")) return("textocol")
    if (identical(tipo, "entero")) return("entero")
    if (tipo %in% c("doble", "difftime")) return("doble")
    if (identical(tipo, "logico")) return("logico")
    if (identical(tipo, "fecha")) return("fecha")
    if (identical(tipo, "fecha-hora")) return("fechahora")
    "otro"
  }
  if (is.symbol(e)) return(list(clase = clase_columna(tipo_de(as.character(e))), mezcla = FALSE))
  if (is.atomic(e)) {
    clase <- if (is.character(e)) "texto" else if (is.logical(e)) "logico" else
      if (is.integer(e)) "entero" else "doble"
    return(list(clase = clase, mezcla = FALSE))
  }
  if (!is.call(e) || !is.symbol(e[[1L]])) return(list(clase = "otro", mezcla = FALSE))
  nombre <- as.character(e[[1L]])
  partes <- as.list(e)[-1L]
  hijos <- lapply(partes, .mezcla_texto_numero_deriva, tipo_de = tipo_de)
  if (any(vapply(hijos, function(h) h$mezcla, logical(1L)))) {
    return(list(clase = "otro", mezcla = TRUE))
  }
  clases <- vapply(hijos, function(h) h$clase, character(1L))
  # Una fecha-hora redondeada, o en `%in%` o `match()` -que la comparan escrita
  # como texto-, depende de la zona horaria de la sesion.
  if ("fechahora" %in% clases &&
      nombre %in% c("round", "trunc", "%in%", "match", "is.element")) {
    return(list(clase = "otro", mezcla = TRUE))
  }
  mezcla <- function(x) {
    (any(c("texto", "textocol") %in% x) && any(c("doble", "fechahora") %in% x)) ||
      ("textocol" %in% x && "fecha" %in% x)
  }
  combinada <- function(x) {
    for (clase in c("textocol", "texto", "fechahora", "doble", "entero", "logico",
                    "fecha")) {
      if (clase %in% x) return(clase)
    }
    "otro"
  }
  if (nombre %in% c("==", "!=", "<", "<=", ">", ">=", "%in%", "match", "is.element")) {
    return(list(clase = if (identical(nombre, "match")) "entero" else "logico",
                mezcla = mezcla(clases[seq_len(min(2L, length(clases)))])))
  }
  if (identical(nombre, "c")) return(list(clase = combinada(clases), mezcla = mezcla(clases)))
  if (identical(nombre, "ifelse")) {
    ramas <- clases[-1L]
    return(list(clase = combinada(ramas), mezcla = mezcla(ramas)))
  }
  if (identical(nombre, ":")) {
    entero <- vapply(seq_along(partes), function(i) {
      identical(clases[[i]], "entero") ||
        (is.double(partes[[i]]) && length(partes[[i]]) == 1L && !is.na(partes[[i]]) &&
           partes[[i]] == round(partes[[i]]) && abs(partes[[i]]) < .Machine$integer.max)
    }, logical(1L))
    return(list(clase = if (all(entero)) "entero" else "doble", mezcla = FALSE))
  }
  if (nombre %in% c("length", "seq_len", "seq_along", "as.integer")) {
    return(list(clase = "entero", mezcla = FALSE))
  }
  if (nombre %in% c("[", "[[")) {
    return(list(clase = if (length(clases)) clases[[1L]] else "otro", mezcla = FALSE))
  }
  if (identical(nombre, "names")) return(list(clase = "texto", mezcla = FALSE))
  if (nombre %in% c("(", "{")) {
    return(list(clase = if (length(clases)) clases[[length(clases)]] else "otro", mezcla = FALSE))
  }
  if (nombre %in% c("!", "&", "|", "xor", "is.na", "is.finite", "is.infinite",
                    "is.nan", "isTRUE", "isFALSE")) {
    return(list(clase = "logico", mezcla = FALSE))
  }
  list(clase = "doble", mezcla = FALSE)
}

# La forma canonica de una regla certificada. Son reescrituras que dan el mismo
# valor en cada fila, tambien con `NA`, y valen porque todo lo que la regla
# llama es de R base y todo lo que lee es una columna de un tipo de base o una
# constante:
# * sin los parentesis de sobra ni las llaves de una sola expresion;
# * un entero escrito con `L` como numero, si es un lado de una comparacion o
#   de `%in%` y el otro lado es una columna numerica;
# * `!` de una comparacion, como la comparacion contraria (`!(x <= 50)` es
#   `50 < x`);
# * `>`/`>=` escritos como `<`/`<=` con los lados al reves, y los lados de `==`
#   y `!=` y las partes de una cadena de `&` o de `|` en orden de bytes de su
#   texto.
# No entran `%in%` contra `==` (`NA %in% "A"` es `FALSE` y `NA == "A"` es
# `NA`) ni una suma o un producto con los lados al reves: el `NA` o el `NaN`
# que dan no es siempre el mismo. `reescribir` dice cuales de las demas valen
# con los metodos que la regla despacha (`.metodos_despachados_deriva()`): las
# de las comparaciones (`comparaciones`: `TRUE`, `FALSE` o una funcion de los
# lados de cada una), el orden de `&` y `|` (`logicas`) y el entero de `%in%`
# (`entero_en`); los parentesis se quitan siempre.
.regla_canonica_deriva <- function(e, tipo_de = function(nombre) NA_character_,
                                   reescribir = list(comparaciones = TRUE,
                                                     logicas = TRUE,
                                                     entero_en = TRUE)) {
  if (!is.call(e)) return(e)
  funcion <- e[[1L]]
  nombre <- as.character(funcion)
  partes <- as.list(e)[-1L]
  for (i in seq_along(partes)) {
    partes[[i]] <- .regla_canonica_deriva(partes[[i]], tipo_de, reescribir)
  }
  compara <- function(lados) {
    regla <- reescribir$comparaciones
    if (is.function(regla)) isTRUE(regla(lados)) else isTRUE(regla)
  }
  texto <- function(x) {
    paste(.deparse_por_omision(x, width.cutoff = 500L,
                               control = .CONTROL_REGLA_DERIVA),
          collapse = " ")
  }
  if (nombre %in% c("(", "{") && length(partes) == 1L) return(partes[[1L]])
  comparaciones <- c("==", "!=", "<", "<=", ">", ">=")
  if (identical(nombre, "!") && length(partes) == 1L && is.call(partes[[1L]]) &&
      length(partes[[1L]]) == 3L &&
      as.character(partes[[1L]][[1L]]) %in% comparaciones &&
      compara(as.list(partes[[1L]])[-1L])) {
    interna <- partes[[1L]]
    contraria <- c("==" = "!=", "!=" = "==", "<" = ">=", "<=" = ">",
                   ">" = "<=", ">=" = "<")[[as.character(interna[[1L]])]]
    return(.regla_canonica_deriva(as.call(list(as.symbol(contraria), interna[[2L]],
                                               interna[[3L]])), tipo_de, reescribir))
  }
  entero <- (nombre %in% comparaciones && length(partes) == 2L && compara(partes)) ||
    (identical(nombre, "%in%") && isTRUE(reescribir$entero_en))
  if (entero && length(partes) == 2L) {
    numerica <- function(x) {
      regla <- reescribir$numerica
      if (is.function(regla)) return(isTRUE(regla(x)))
      is.symbol(x) &&
        isTRUE(tipo_de(as.character(x)) %in% .TIPOS_REGLA_NUMERICOS_DERIVA)
    }
    for (i in 1:2) {
      lado <- partes[[i]]
      if (is.integer(lado) && length(lado) == 1L && is.null(attributes(lado)) &&
          numerica(partes[[3L - i]])) {
        partes[[i]] <- as.double(lado)
      }
    }
  }
  if (nombre %in% c(">", ">=") && length(partes) == 2L && compara(partes)) {
    funcion <- as.symbol(if (identical(nombre, ">")) "<" else "<=")
    partes <- rev(partes)
  } else if (nombre %in% c("==", "!=") && length(partes) == 2L && compara(partes)) {
    partes <- partes[.orden_por_bytes(vapply(partes, texto, character(1L)))]
  } else if (isTRUE(reescribir$logicas) && nombre %in% c("&", "|") &&
             length(partes) == 2L) {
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

# La huella de las reglas de aplicabilidad de un perfil, para `meta`: por cada
# regla, su nivel de certificacion y su forma canonica
# (`.huella_regla_aplicabilidad()`). La comparacion compara estas huellas y no
# vuelve a leer los entornos, que pueden haber cambiado despues: el valor que
# decide una regla es el que tenia al perfilar.
.huellas_aplicabilidad <- function(aplicabilidad, datos, mascaras = list(),
                                   nombres = character()) {
  # La identidad de los paquetes se calcula una vez en cada perfil.
  .olvidar_codigo_paquetes_deriva()
  reglas <- if (length(aplicabilidad)) {
    tipos <- vapply(datos, .tipo_columna_regla_deriva, character(1L))
    names(tipos) <- names(datos)
    prototipo <- .prototipo_regla_deriva(datos)
    # Por posicion: con un nombre en codificacion `bytes`, `[[` por nombre
    # aborta al traducirlo.
    lapply(seq_along(aplicabilidad), function(k) {
      regla <- aplicabilidad[[k]]
      columna <- names(aplicabilidad)[[k]]
      entorno <- environment(regla)
      lugar <- if (length(nombres)) .indice_nombre(columna, nombres) else NA_integer_
      sesion <- if (!is.na(lugar) && length(mascaras) >= lugar) mascaras[[lugar]] else NULL
      .huella_regla_aplicabilidad(regla, tipos, function(nombre, funcion) {
        .valor_regla_deriva(nombre, entorno, funcion)
      }, prototipo = prototipo, datos = datos,
      opciones_cambian = .opciones_que_cambian_regla_deriva(regla, datos, columna, sesion))
    })
  } else list()
  if (length(reglas)) names(reglas) <- names(aplicabilidad)
  # Lo de cada paquete de las cadenas de los metodos: con que la comparacion
  # dice cual cambio cuando la identidad de un metodo es otra.
  cadena <- .cadena_registrada_deriva()
  list(version = 2L, reglas = reglas, paquetes = cadena$paquetes,
       dependencias = cadena$dependencias)
}

# La huella de una regla dice solo lo que se puede certificar:
# * nivel a: la regla lee columnas de un tipo de base y constantes atomicas, y
#   llama solo operadores y funciones de `.FUNCIONES_REGLA_CERTIFICADAS_DERIVA`
#   que son los de R base;
# * nivel b: ademas, nombres de afuera que valen un valor atomico sin clase, que
#   se escriben en la forma como constantes;
# * nivel c, todo lo demas: una funcion del usuario o de otro paquete, una
#   formula o una funcion escrita dentro de la regla, una asignacion, `get()`,
#   `eval()`, un metodo propio, el azar, un entorno, un puntero. Dos reglas de
#   nivel c no se dan nunca por la misma, aunque se escriban igual.
# Los metodos de un paquete que la regla despacha, y la funcion de un paquete
# que tapa a una de base, no bajan el nivel: entran en el texto por su
# identidad.
# `texto` es la forma canonica con cada constante escrita como la huella de su
# valor (`.huella_constante_regla_deriva()`), `NA` con nivel c.
.huella_regla_aplicabilidad <- function(regla, tipos, resolver, con_clase = TRUE,
                                       prototipo = NULL, datos = NULL,
                                       opciones_cambian = FALSE) {
  certificada <- tryCatch(.certificar_regla_deriva(regla, tipos, resolver, con_clase,
                                                   prototipo, datos),
                          error = function(e) list(nivel = "c", forma = NULL))
  if (identical(certificada$nivel, "c")) {
    return(list(nivel = "c", texto = NA_character_))
  }
  texto <- tryCatch(
    paste(.deparse_por_omision(.constantes_como_huella_deriva(certificada$forma),
                               width.cutoff = 500L, control = .CONTROL_REGLA_DERIVA),
          collapse = " "),
    error = function(e) NA_character_
  )
  if (is.na(texto)) return(list(nivel = "c", texto = NA_character_))
  # Los metodos de un paquete que la regla despacha, por su identidad: la misma
  # regla con otro metodo -otro paquete, otra version, o sin el- es otra.
  if (length(certificada$metodos)) {
    texto <- paste0(texto, " | metodos: ", paste(certificada$metodos, collapse = "; "))
  }
  # Y las opciones de la sesion que esos metodos leen, con el valor que tenian:
  # con otro, el mismo codigo puede elegir otras filas.
  if (length(certificada$opciones)) {
    texto <- paste0(texto, " | opciones: ", paste(certificada$opciones, collapse = "; "))
  }
  # Las opciones de la sesion que escriben los numeros, siempre, y si con ellas
  # la regla eligio sobre los datos de este perfil otras filas que con las
  # neutras (`.opciones_que_cambian_regla_deriva()`). No entran en el texto: la
  # identidad no sale de los datos. Al comparar, dos perfiles con las mismas
  # opciones tienen la misma regla; con otras, solo si en alguno de los dos
  # las opciones cambiaron lo que eligio (`.reglas_aplicabilidad_par_deriva()`).
  list(nivel = certificada$nivel, texto = texto, opciones = .texto_opciones_numero_deriva(),
       opciones_cambian = isTRUE(opciones_cambian))
}

# `scipen` y `OutDec` de la sesion, como se escriben en la fila: la marca
# decimal tal cual si es un caracter imprimible, si no la huella de su valor.
.texto_opciones_numero_deriva <- function() {
  scipen <- getOption("scipen", 0)
  decimal <- getOption("OutDec", ".")
  texto_decimal <- if (is.character(decimal) && length(decimal) == 1L && !is.na(decimal) &&
                       grepl("^[!-~]$", decimal, useBytes = TRUE)) {
    decimal
  } else .huella_constante_regla_deriva(decimal)
  paste0("OutDec=", texto_decimal, "; scipen=",
         suppressWarnings(sprintf("%.0f", as.numeric(scipen)[1L])))
}

# La regla se evalua como la escribio el usuario, con las opciones de su sesion.
# `scipen` y `OutDec` escriben los numeros como texto (`100000` es `"1e+05"` o
# `"100000"`, `1.5` es `"1,5"`). Si con las de la sesion la regla eligio sobre
# los datos de este perfil otras filas que con las neutras (`scipen = 0`,
# `OutDec = "."`). Con las neutras en la sesion, `FALSE` sin evaluar.
.opciones_que_cambian_regla_deriva <- function(regla, datos, columna, sesion = NULL) {
  scipen <- getOption("scipen", 0)
  decimal <- getOption("OutDec", ".")
  if (isTRUE(as.numeric(scipen) == 0) && identical(decimal, ".")) return(FALSE)
  evaluar <- function() {
    tryCatch(suppressWarnings(.evaluar_predicado_aplicabilidad(datos, columna, regla)),
             error = function(e) e)
  }
  # Lo que eligio el perfil con las opciones de la sesion es su mascara, si se
  # la pasa: una sola evaluacion de mas, con las neutras.
  con_sesion <- if (is.logical(sesion)) {
    indeterminadas <- attr(sesion, "indeterminados_por_fila")
    valor <- as.vector(sesion)
    attributes(valor) <- NULL
    if (length(indeterminadas) == length(valor)) valor[indeterminadas] <- NA
    valor
  } else evaluar()
  neutras <- options(scipen = 0, OutDec = ".")
  con_neutras <- tryCatch(evaluar(), finally = options(neutras))
  if (inherits(con_sesion, "condition") || inherits(con_neutras, "condition")) {
    return(!identical(class(con_sesion), class(con_neutras)) ||
             !identical(conditionMessage(con_sesion), conditionMessage(con_neutras)))
  }
  !identical(con_sesion, con_neutras)
}

# La forma de una regla con cada constante escrita como la huella de su valor.
.constantes_como_huella_deriva <- function(e) {
  if (is.atomic(e) && length(e)) {
    return(as.name(paste0(".lupa_k:", .huella_constante_regla_deriva(e))))
  }
  if (is.call(e)) {
    partes <- as.list(e)
    for (i in seq_along(partes)[-1L]) {
      partes[[i]] <- .constantes_como_huella_deriva(partes[[i]])
    }
    return(as.call(partes))
  }
  e
}

# La huella de un valor atomico, que distingue todo lo que una regla puede
# distinguir: el tipo, los `NA` y `NaN`, los atributos y el signo del cero
# (`0 == -0`, pero `1/0` es `Inf` y `1/-0` es `-Inf`). Un texto se lee por sus
# bytes en UTF-8, para que el mismo texto en `latin1` sea el mismo valor (R lo
# traduce al comparar), y con la marca `bytes`, que R no traduce: compara sus
# bytes tal cual, y `"caf\xe9"` en `bytes` no es `"cafe"` con tilde en UTF-8.
.huella_constante_regla_deriva <- function(x) {
  normal <- function(v) {
    if (!is.character(v)) return(v)
    marcas <- Encoding(v)
    v[marcas == "latin1"] <- enc2utf8(v[marcas == "latin1"])
    list(crudos = lapply(v, function(e) if (is.na(e)) NULL else charToRaw(e)),
         bytes = marcas == "bytes")
  }
  atributos <- attributes(x)
  if (!is.null(atributos$names)) atributos$names <- normal(atributos$names)
  crudo <- serialize(list(tipo = typeof(x), valores = normal(as.vector(x)),
                          atributos = atributos), NULL, version = 2L)
  .md5_crudos(list(crudo))
}

# Las columnas cuya regla de aplicabilidad no es la misma en los dos perfiles:
# las que entraron o salieron de la declaracion, y las que siguen con otra
# regla o con una que no se puede certificar. Una regla que un perfil no guarda
# no se sabe si cambio.
.aplicabilidad_cambiada_deriva <- function(anterior, actual) {
  par <- .reglas_aplicabilidad_par_deriva(anterior, actual)
  a <- par$a
  b <- par$b
  if (is.null(a) || is.null(b)) return(NULL)
  ambas <- intersect(names(a), names(b))
  c(setdiff(union(names(a), names(b)), ambas), .reglas_distintas_deriva(a, b))
}

# Las reglas de los dos perfiles (`.reglas_aplicabilidad_deriva()`), con las
# opciones de la sesion de cada uno en su texto (`| opciones: OutDec=,;
# scipen=999`) solo donde importan: las dos registran opciones, son otras, y en
# alguno de los dos perfiles cambiaron lo que la regla eligio sobre sus datos.
# Con las mismas opciones la regla es la misma, elija lo que elija cada
# entrega: la identidad no sale de los datos. Con otras opciones y sin cambio
# en ninguno de los dos, cada perfil eligio lo que habria elegido con las
# neutras, y las dos se comparan.
.reglas_aplicabilidad_par_deriva <- function(anterior, actual) {
  a <- .reglas_aplicabilidad_deriva(anterior)
  b <- .reglas_aplicabilidad_deriva(actual)
  if (is.null(a) || is.null(b)) return(list(a = a, b = b))
  ambas <- intersect(names(a), names(b))
  oa <- attr(a, "opciones")[ambas]
  ob <- attr(b, "opciones")[ambas]
  ca <- attr(a, "opciones_cambian")[ambas]
  cb <- attr(b, "opciones_cambian")[ambas]
  importan <- !is.na(oa) & !is.na(ob) & oa != ob & (ca | cb) &
    !is.na(a[ambas]) & !is.na(b[ambas])
  # Por posicion: con un nombre en codificacion `bytes`, `[[` por nombre aborta.
  for (k in which(importan)) {
    ia <- .indice_nombre(ambas[[k]], names(a))
    ib <- .indice_nombre(ambas[[k]], names(b))
    a[ia] <- paste0(a[ia], " | opciones: ", oa[[k]])
    b[ib] <- paste0(b[ib], " | opciones: ", ob[[k]])
  }
  list(a = a, b = b)
}

# Las columnas declaradas en los dos perfiles cuya regla no se da por la
# misma: con nivel c en alguno -no se puede comparar- o certificadas con otra
# forma. Sin la regla en un solo lado no se sabe, y cuenta como distinta; sin
# ella en los dos, como antes, se compara por la columna. El atributo
# `incomparables` dice cuales no se pudieron comparar.
.reglas_distintas_deriva <- function(a, b) {
  ambas <- intersect(names(a), names(b))
  nivel_a <- attr(a, "nivel")[ambas]
  nivel_b <- attr(b, "nivel")[ambas]
  incomparable <- !is.na(nivel_a) & !is.na(nivel_b) &
    (nivel_a == "c" | nivel_b == "c")
  ra <- a[ambas]
  rb <- b[ambas]
  distinta <- ifelse(is.na(nivel_a) & is.na(nivel_b), FALSE,
                     is.na(nivel_a) | is.na(nivel_b) | incomparable |
                       is.na(ra) | is.na(rb) | ra != rb)
  distinta[is.na(distinta)] <- TRUE
  salida <- ambas[distinta]
  attr(salida, "incomparables") <- ambas[incomparable]
  salida
}

# Las partes de la huella de una regla (`.huella_regla_aplicabilidad()`): su
# forma canonica (`forma`) y lo que lee aparte -las identidades de `metodos`
# y las `opciones`-, cada una con su nombre (`nombres`: el metodo o la opcion).
.partes_huella_deriva <- function(huella) {
  trozos <- strsplit(huella, " | ", fixed = TRUE)[[1L]]
  forma <- trozos[[1L]]
  lecturas <- character()
  opcion <- logical()
  for (trozo in trozos[-1L]) {
    etiqueta <- sub(": .*$", "", trozo)
    if (!etiqueta %in% c("metodos", "opciones")) {
      forma <- paste(forma, trozo, sep = " | ")
      next
    }
    nuevas <- strsplit(sub("^[a-z]+: ", "", trozo), "; ", fixed = TRUE)[[1L]]
    lecturas <- c(lecturas, nuevas)
    opcion <- c(opcion, rep(identical(etiqueta, "opciones"), length(nuevas)))
  }
  nombres <- sub("=[A-Za-z0-9.]+@[^@=]*$", "", lecturas)
  nombres[opcion] <- sub("=.*$", "", lecturas[opcion])
  list(forma = forma, lecturas = lecturas, nombres = nombres, opcion = opcion)
}

# Lo que lee la regla de huella `propia` y no la de huella `ajena`, con su
# nombre: la identidad de este lado, o `<nombre> de R base` (un metodo que este
# lado no despacha de un paquete) u `<opcion> sin efecto` (de este lado la regla
# elige lo mismo con la opcion de la sesion que con la neutra). Un metodo con el mismo
# codigo cuya cadena cambio no se nombra a si mismo: se nombran los paquetes de
# su cadena que cambiaron, con su version y la huella de sus archivos de este
# lado, si los dos perfiles anotan la cadena (atributos `paquetes` y
# `dependencias` de `reglas_propias` y `reglas_ajenas`, de
# `.reglas_aplicabilidad_deriva()`).
.partes_huella_distintas_deriva <- function(propia, ajena, reglas_propias = NULL,
                                            reglas_ajenas = NULL) {
  a <- .partes_huella_deriva(propia)
  b <- .partes_huella_deriva(ajena)
  nombres <- .sort_por_bytes(unique(c(a$nombres[!a$lecturas %in% b$lecturas],
                                     b$nombres[!b$lecturas %in% a$lecturas])))
  if (!length(nombres)) return("nada")
  paquetes_a <- attr(reglas_propias, "paquetes")
  paquetes_b <- attr(reglas_ajenas, "paquetes")
  dependencias <- c(attr(reglas_propias, "dependencias"), attr(reglas_ajenas, "dependencias"))
  con_cadena <- length(paquetes_a) && length(paquetes_b)
  # La cadena de un paquete, por lo que anotaron los dos perfiles.
  cadena <- function(paquete) {
    vistos <- character()
    pendientes <- paquete
    while (length(pendientes)) {
      uno <- pendientes[[1L]]
      pendientes <- pendientes[-1L]
      if (uno %in% vistos) next
      vistos <- c(vistos, uno)
      pendientes <- c(pendientes, unlist(dependencias[names(dependencias) == uno],
                                         use.names = FALSE))
    }
    vistos
  }
  partes <- character()
  cambiados <- character()
  for (nombre in nombres) {
    lugar <- match(nombre, a$nombres)
    otro <- match(nombre, b$nombres)
    if (!is.na(lugar) && !is.na(otro) && con_cadena && !a$opcion[[lugar]]) {
      # `<metodo>=<paquete>@<version>:<md5 de la funcion>:<identidad>`
      ia <- strsplit(sub("^.*=([A-Za-z0-9.]+@[^@=]*)$", "\\1", a$lecturas[[lugar]]), ":",
                     fixed = TRUE)[[1L]]
      ib <- strsplit(sub("^.*=([A-Za-z0-9.]+@[^@=]*)$", "\\1", b$lecturas[[otro]]), ":",
                     fixed = TRUE)[[1L]]
      if (length(ia) == 3L && length(ib) == 3L && identical(ia[1:2], ib[1:2])) {
        paquete <- sub("@.*$", "", ia[[1L]])
        miembros <- cadena(paquete)
        distintos <- miembros[!vapply(miembros, function(m) {
          identical(unname(paquetes_a[m]), unname(paquetes_b[m]))
        }, logical(1L))]
        if (length(distintos)) {
          cambiados <- c(cambiados, distintos)
          next
        }
      }
    }
    partes <- c(partes, if (!is.na(lugar)) a$lecturas[[lugar]] else {
      paste(nombre, if (nombre %in% b$nombres[b$opcion]) "sin efecto" else "de R base")
    })
  }
  cambiados <- .sort_por_bytes(unique(cambiados))
  paquetes <- vapply(cambiados, function(m) {
    valor <- unname(paquetes_a[m])
    if (is.na(valor) || !nzchar(valor)) return(paste(m, "sin registro"))
    version <- sub(":.*$", "", valor)
    paste0(m, "@", version, ":", substr(sub("^[^:]*:", "", valor), 1L, 8L))
  }, character(1L), USE.NAMES = FALSE)
  paste(c(partes, if (length(paquetes)) {
    paste0("paquete de la cadena ", paste(paquetes, collapse = ", "))
  }), collapse = ", ")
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

# De las columnas que alcanza una politica de valores, aquellas donde puede
# mover el rango; `NULL` si la politica no es de valores y mueve el de todas.
.alcance_rango_deriva <- function(anterior, actual, alcances, columnas) {
  if (is.null(columnas) || !length(alcances) ||
      !all(alcances %in% c("sentinelas", "cadenas"))) return(NULL)
  perfiles <- list(anterior, actual)
  mueve <- vapply(columnas, function(columna) {
    any(vapply(1:2, function(lado) {
      originales <- as.character(perfiles[[lado]]$columnas$columna)
      any(vapply(which(.nombres_para_operar(originales) %in% columna), function(i) {
        any(vapply(alcances, function(cuales) .valores_mueven_rango_deriva(
          perfiles[[lado]], perfiles[[3L - lado]], i, originales[[i]], columna, cuales
        ), logical(1L)))
      }, logical(1L)))
    }, logical(1L)))
  }, logical(1L))
  columnas[mueve]
}

# Si una cadena declarada puede ser un extremo de una columna de fechas escritas
# como texto. La que no tiene forma de fecha no mueve nada; una fecha ISO, solo si
# es un extremo del perfil que no la declara o cae afuera del rango del que la
# declara; otra escritura no se sabe que fecha es.
.cadenas_mueven_fechas_deriva <- function(dejadas, sacadas, rango) {
  con_forma <- function(x) {
    x <- as.character(x)
    x[grepl("[0-9][^0-9]+[0-9]|[0-9]{6}", x, useBytes = TRUE)]
  }
  dia <- function(x) {
    x[!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x, useBytes = TRUE)] <- NA_character_
    as.numeric(as.Date(x, format = "%Y-%m-%d")) * 86400
  }
  dejadas <- dia(con_forma(dejadas))
  sacadas <- dia(con_forma(sacadas))
  anyNA(dejadas) || anyNA(sacadas) ||
    any(dejadas <= rango$minimo | dejadas + 86400 > rango$maximo) ||
    any(sacadas < rango$minimo | sacadas > rango$maximo)
}

# Si con la lista del otro perfil el rango de la columna `indice` seria otro.
# Un valor declarado sale del minimo y del maximo; uno de la lista por omision
# se cuenta como faltante disfrazado y sigue en ellos. Entonces:
# * Lo que este perfil dejo en la columna y el otro sacaria mueve un extremo solo
#   si es el extremo.
# * Lo que este perfil saco y el otro dejaria lo mueve solo si cae fuera del
#   rango que este publica, que no lo muestra porque lo saco; y solo si estaba,
#   si el perfil dice cuales conto.
# Que un valor de adentro este o no en la columna da lo mismo. Medido: un
# centinela 15 declarado en un solo perfil, que no estaba en la columna, hacia
# `no_comparable` un rango que paso de [10, 700] a [10, 20]. Las fechas no
# salen del rango por ninguna lista (medido). `TRUE` si no se sabe.
.valores_mueven_rango_deriva <- function(perfil, otro, indice, original,
                                         nombre, cuales) {
  propia <- .lista_valores_columna_deriva(perfil, original, cuales)
  otra <- .lista_valores_columna_deriva(otro, original, cuales)
  if (is.null(propia) || is.null(otra)) return(TRUE)
  if (isTRUE(.cifra_columna_deriva(
    perfil, indice, "n_aplicabilidad_indeterminada") > 0)) return(TRUE)
  # La muestra de una base no dice que valores tiene el resto de la tabla, y el
  # rango puede ser el de la tabla.
  muestra <- .informacion_muestra_deriva(perfil)
  if (muestra$es_dbi && !isTRUE(.lectura_dbi_deriva(list(
    perfil = perfil, muestra = muestra))$cubre)) return(TRUE)
  rango <- .rango_perfil(perfil$columnas[indice, , drop = FALSE])
  if (is.null(rango)) return(TRUE)
  disfrazados <- .disfrazados_columna_deriva(perfil, indice, nombre)
  if (identical(cuales, "sentinelas")) {
    propia <- .sentinelas_numericos_declarados(propia)
    otra <- .sentinelas_numericos_declarados(otra)
    sacados <- setdiff(propia, otra)
    if (disfrazados$contados_conocidos) {
      sacados <- intersect(sacados, disfrazados$contados)
    }
    dejados <- setdiff(otra, propia)
    if (identical(rango$tipo, "fecha")) {
      escritos <- function(x) format(x, scientific = FALSE, trim = TRUE)
      return(.cadenas_mueven_fechas_deriva(escritos(dejados), escritos(sacados), rango))
    }
  } else {
    sacados <- setdiff(propia, otra)
    if (disfrazados$marcas_enteras) sacados <- intersect(sacados, disfrazados$marcas)
    if (identical(rango$tipo, "fecha")) {
      return(.cadenas_mueven_fechas_deriva(setdiff(otra, propia), sacados, rango))
    }
    # Una cadena mueve el rango si la columna la lee como numero, con cualquiera
    # de las convenciones.
    leer <- function(x) {
      leidos <- unlist(lapply(list(NULL, "decimal_coma", "decimal_punto"),
                              function(convencion) .leer_numeros_texto(x, convencion)))
      unique(leidos[is.finite(leidos)])
    }
    dejados <- leer(setdiff(otra, propia))
    sacados <- leer(sacados)
  }
  margen <- function(x) 4 * .Machine$double.eps * pmax(1, abs(x))
  any(abs(dejados - rango$minimo) <= margen(dejados) |
        abs(dejados - rango$maximo) <= margen(dejados)) ||
    any(sacados < rango$minimo | sacados > rango$maximo)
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
    # Sin el campo, el perfil no lo registra: no se sabe que fechas contaba.
    if (!"centinelas_fecha" %in% names(meta)) return(NULL)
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
  # La declaracion se pliega como la pliega la deteccion
  # (`.cadenas_ausencia_columna()`): sin pasar por `.texto_analizable()`, que
  # vuelve `NA` unos bytes que no son texto valido y la deteccion escribe con
  # escapes.
  unique(.minusculas_para_comparar(as.character(valores)))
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
  # Las marcas que el perfil decidio estan en la traza, enteras y escritas
  # como las compara la deteccion; la evidencia las muestra recortadas y con
  # los invisibles escritos como `<U+00A0>`, y queda para un perfil sin traza.
  decididas <- if ("trazabilidad" %in% names(h)) {
    .marcadores_decididos_de_traza(
      h[fila, , drop = FALSE],
      .cifra_columna_deriva(perfil, indice, "n_faltantes_disfrazados_textuales")
    )
  } else NULL
  marcas <- if (!is.null(decididas)) {
    list(marcadores = decididas$marcadores, completa = TRUE)
  } else {
    .marcadores_de_ausencia(NULL, as.character(h$evidencia[[fila]]), total)
  }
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
        if (declarada %in% c("numero", "difftime")) {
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
          # La misma identidad que cuenta el centinela en un texto: un numero
          # de mas de quince cifras solo si se escribe exacto.
          return(any(!is.na(.identidades_sentinelas_texto(
            vocabulario, s, convencion
          ))))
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

# Lo que no decide una politica por decidir todo en una columna: dos columnas
# iguales lo son por sus valores, y lo unico que los cambia es declarar una
# ausencia, que los lee como `NA` (`.politicas_de_la_mascara_deriva()` nombra los
# grupos que pudo cambiar). Frenarlo por la columna opcional de un miembro
# callaba un grupo que se resolvio de verdad.
.TIPOS_SIN_POLITICA_DERIVA <- "columnas_duplicadas"

# La primera politica de `politicas` que decide el hallazgo `tipo` de
# `columna`, o `NULL`. Un hallazgo de la tabla -sin columna- no lo decide
# ninguna (ver `.ARGUMENTOS_PERFIL_DERIVA`): las filas repetidas, las vacias o
# una clave repetida son las mismas con cualquier politica. Frenarlos callaba
# un `filas_duplicadas aparecido / error` verdadero porque cambiaron los
# centinelas de una tabla sin numeros.
.politica_que_condiciona_deriva <- function(tipo, columna, politicas,
                                            miembros = NULL, situacion = NULL) {
  tipo <- as.character(tipo)
  columna <- as.character(columna)
  # Salvo los que nombra un campo que un perfil no registra -la clave que se
  # declaro o no (`.frenos_campos_no_registrados_deriva()`)- y los que la
  # ausencia declarada pudo cambiar (`.politicas_de_la_mascara_deriva()`).
  # Un corte decide en las columnas que registra y segun en que perfil esta el
  # hallazgo (`.alcance_corte()`).
  alcanza <- function(politica) {
    .alcanza_corte_deriva(
      politica$corte, tipo, columna, miembros,
      if (!is.null(situacion)) situacion[[politica$lado]]
    )
  }
  if (!length(columna) || is.na(columna[[1L]])) {
    for (politica in politicas) {
      if (isTRUE(politica$tabla) && tipo %in% politica$tipos &&
          (is.null(politica$corte) || alcanza(politica))) return(politica)
    }
    return(NULL)
  }
  # Solo lo frena quien lo nombra, no quien decide todo en la columna.
  if (tipo %in% .TIPOS_SIN_POLITICA_DERIVA) {
    politicas <- Filter(function(p) tipo %in% p$tipos, politicas)
  }
  for (politica in politicas) {
    if (!is.null(politica$corte)) {
      if (alcanza(politica)) return(politica)
      next
    }
    if (!identical(politica$tipos, "todos") && !tipo %in% politica$tipos) next
    if (tipo %in% politica$excepto) next
    if (isTRUE(politica$solo_sin_columna)) next
    if (identical(tipo, "rango") && !is.null(politica$rango) &&
        !.columna_entre_deriva(columna, politica$rango)) next
    if (is.null(politica$columnas) ||
        .columna_entre_deriva(columna, politica$columnas, miembros)) {
      return(politica)
    }
  }
  NULL
}

# Si una politica decide las medidas de una columna solo por el universo que
# elige: una regla de aplicabilidad, la registrada (`aplicabilidad`) o la que un
# perfil no registra (`declaradas`), y las columnas opcionales, cuyo universo
# son las celdas con valor (`opcionales`).
.alcance_de_universo_deriva <- function(alcances) {
  length(alcances) > 0L &&
    all(alcances %in% c("aplicabilidad", "declaradas", "opcionales"))
}

# Las columnas donde los dos perfiles prueban que el universo aplicable fue la
# tabla entera: ninguna fila `no_aplica` ni indeterminada en ninguno, con las
# dos cuentas registradas. Una columna homonima cuenta si lo prueban todas.
#
# Las celdas vacias de una columna opcional son `no_aplica`, y las de una que no
# lo es, faltantes: la cuenta en cero del perfil que no la declara no dice que
# no las haya. Si la declaracion de opcional difiere entre los dos -o uno no la
# registra-, hace falta ademas que no haya vacias en ninguno. Medido: opcional
# y sin vacias contra no declarada y con 20 de 100, la comparacion afirmaba
# `faltantes` de 0 a 0,2, que con la declaracion en los dos no cambia.
.universo_entero_en_los_dos_deriva <- function(anterior, actual) {
  nombres_perfil <- function(perfil) {
    .nombres_para_operar(as.character(perfil$columnas$columna))
  }
  con_vacias <- function(perfil) {
    columnas <- perfil$columnas
    vacias <- rep(FALSE, length(nombres_perfil(perfil)))
    for (campo in c("n_faltantes", "n_faltantes_totales")) {
      cuenta <- if (campo %in% names(columnas)) {
        suppressWarnings(as.numeric(columnas[[campo]]))
      } else NA_real_
      vacias <- vacias | !cuenta %in% 0
    }
    nombres_perfil(perfil)[vacias]
  }
  opcionales <- lapply(list(anterior, actual), function(perfil) {
    campo <- "columnas_opcionales"
    if (!campo %in% names(perfil$meta)) return(NULL)
    .nombres_para_operar(as.character(perfil$meta[[campo]]))
  })
  otra_declaracion <- if (any(vapply(opcionales, is.null, logical(1L)))) {
    union(nombres_perfil(anterior), nombres_perfil(actual))
  } else {
    union(setdiff(opcionales[[1L]], opcionales[[2L]]),
          setdiff(opcionales[[2L]], opcionales[[1L]]))
  }
  enteras <- function(perfil) {
    columnas <- perfil$columnas
    if (!is.data.frame(columnas) ||
        !all(c("columna", "n_no_aplica", "n_aplicabilidad_indeterminada") %in%
               names(columnas))) {
      return(character())
    }
    cuenta <- function(campo) suppressWarnings(as.numeric(columnas[[campo]]))
    entera <- cuenta("n_no_aplica") %in% 0 &
      cuenta("n_aplicabilidad_indeterminada") %in% 0
    nombres <- .nombres_para_operar(as.character(columnas$columna))
    setdiff(unique(nombres[entera]), nombres[!entera])
  }
  candidatas <- intersect(enteras(anterior), enteras(actual))
  if (!any(candidatas %in% otra_declaracion)) return(candidatas)
  setdiff(candidatas, intersect(
    otra_declaracion, union(con_vacias(anterior), con_vacias(actual))
  ))
}

# Las politicas que deciden las medidas de una columna, para
# `.frenar_medidas_columna_deriva()` y la deriva de su distribucion: las que no
# deciden solo hallazgos. Una regla de aplicabilidad decide las medidas por las
# filas que elige, y nada mas: donde los dos perfiles prueban que eligio la
# tabla entera (`.universo_entero_en_los_dos_deriva()`), las medidas leyeron
# las mismas filas con las dos reglas, y se comparan. Los mismos conteos no
# alcanzan -otras filas con la misma cuenta son otro universo-; ninguna fila
# afuera en los dos, si. Los hallazgos de la columna siguen la politica.
.politicas_medidas_deriva <- function(politicas, anterior, actual) {
  politicas <- Filter(function(p) !isTRUE(p$solo_hallazgos), politicas)
  if (!any(vapply(politicas, function(p) isTRUE(p$universo), logical(1L)))) {
    return(politicas)
  }
  enteras <- .universo_entero_en_los_dos_deriva(anterior, actual)
  if (!length(enteras)) return(politicas)
  todas <- unique(unlist(lapply(list(anterior, actual), function(perfil) {
    .nombres_para_operar(as.character(perfil$columnas$columna))
  }), use.names = FALSE))
  lapply(politicas, function(p) {
    if (!isTRUE(p$universo)) return(p)
    p$columnas <- setdiff(if (is.null(p$columnas)) todas else p$columnas, enteras)
    p
  })
}

# Las filas de esas medidas, en las columnas que alcanza una politica distinta
# que decide todo en ellas, salen `no_comparable` con sus dos valores: sobre la
# misma tabla, otra regla de aplicabilidad u otra lista de centinelas mueven la
# media, el rango y las categorias sin que cambien los datos. `politicas` son
# las de `.politicas_medidas_deriva()`.
.frenar_medidas_columna_deriva <- function(cambios, politicas) {
  if (!length(politicas) || !length(cambios)) return(cambios)
  lapply(cambios, function(x) {
    aspecto <- as.character(x$aspecto[[1L]])
    columna <- as.character(x$columna[[1L]])
    if (!aspecto %in% .ASPECTOS_COLUMNA_POLITICA_DERIVA || is.na(columna) ||
        as.character(x$cambio[[1L]]) %in% c("no_comparable", "no_evaluado")) {
      return(x)
    }
    politica <- .politica_que_condiciona_deriva(aspecto, columna, politicas)
    if (is.null(politica)) return(x)
    x$cambio <- "no_comparable"
    x$severidad <- "sospechoso"
    x$descripcion <- paste0(
      "La medida es otra en los dos perfiles, pero no se afirma que cambi\u00f3: ",
      .motivo_politica_deriva(politica, "esta medida de la columna"), "."
    )
    x
  })
}

# El motivo, para la descripcion, de no afirmar lo que decide una politica.
.motivo_politica_deriva <- function(politica, que = "este hallazgo") {
  # Una politica de un corte (`.politicas_cortes_deriva()`) trae el suyo.
  if (!is.null(politica$motivo)) return(politica$motivo)
  paste0(
    "los dos perfiles no se calcularon con la misma configuraci\u00f3n (la fila `",
    politica$fila, "`, de ",
    paste0("`", politica$argumentos, "`", collapse = ", "),
    "), y esa configuraci\u00f3n decide ", que
  )
}

# Hallazgos que aparecen, se resuelven, cambian de severidad o de conteo.
# Sobre cuantas filas de la columna se cuenta un hallazgo: las que evaluo, mas
# las que un corte dejo fuera del denominador y que no pueden tenerlo (`fuera`,
# en la fila de ese corte; si pudieran, la cuenta no se afirma). 150 de los 500
# valores cortos, con 500 largos limpios, son 150 de 1.000.
.evaluados_columna_deriva <- function(perfil, hallazgos, indice) {
  evaluados <- hallazgos$n_evaluados[[indice]]
  cobertura <- perfil$cobertura_diagnosticos
  if (!is.data.frame(cobertura) ||
      !all(c("diagnostico", "columna") %in% names(cobertura))) return(evaluados)
  filas <- which(
    as.character(cobertura$diagnostico) %in% as.character(hallazgos$tipo_hallazgo[[indice]]) &
      .nombres_para_operar(as.character(cobertura$columna)) %in%
        .nombres_para_operar(as.character(hallazgos$columna[[indice]]))
  )
  fuera <- unlist(lapply(filas, function(i) .corte_de_cobertura(cobertura, i)$fuera))
  evaluados + sum(as.numeric(fuera))
}

.comparar_hallazgos_deriva <- function(
    anterior, actual, mapa_a, mapa_b, aparecidas, desaparecidas,
    fecha_anterior, fecha_actual, columnas_tocadas,
    columnas_resolucion_distinta, columnas_faltantes_distintos,
    sin_deriva_global, umbral_cambio, umbral_error, agregar,
    lecturas = list(a = NULL, b = NULL), compuerta_distinta = character(),
    politicas = list(), compuerta_ajena = list()) {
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
  # El lugar de una columna en el perfil, o `NA` si su nombre se repite: un
  # hallazgo solo trae el nombre.
  posicion <- function(columna, mapa) {
    cual <- which(.nombres_para_operar(mapa$original) %in%
                    .nombres_para_operar(as.character(columna)))
    if (length(cual) == 1L) mapa$indice[[cual]] else NA_integer_
  }
  buscaba_el_anterior <- .hallazgos_buscados_por(anterior)
  for (clave in nuevos) {
    x <- hallazgos_b[match(clave, hallazgos_b$clave), , drop = FALSE]
    # Que la version del anterior no lo buscara no es un `error` de la entrega:
    # le pasa a toda tabla con ese hallazgo en la primera comparacion despues de
    # actualizar, con los mismos datos.
    severidad_sin_afirmar <- if (identical(as.character(x$severidad), "error") &&
        !as.character(x$tipo_hallazgo) %in% buscaba_el_anterior) {
      "sospechoso"
    } else x$severidad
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
    # Un tipo de par que el perfil nuevo hallo y no muestra
    # (`.con_los_pares_sin_mostrar_deriva()`) no aparece porque se haya prendido
    # la busqueda.
    if (!is.na(argumento_nuevo) && !as.character(x$tipo_hallazgo) %in%
        as.character(actual$hallazgos$tipo_hallazgo)) next
    # Que el perfil anterior no lo traiga solo dice que no estaba si su lectura
    # lo habria visto. Si no, la fila queda con los dos valores y sin afirmar
    # que aparecio. Su severidad es la del hallazgo: lo que la lectura nueva
    # vio existe en su tabla, y un `error` de la entrega nueva no baja por no
    # saberse si es nuevo. Sus universos son los de cualquier fila de hallazgo.
    vista <- .otra_lectura_lo_habria_visto(
      x, lecturas$b, lecturas$a, "anterior",
      compuerta_distinta = .columna_entre_deriva(x$columna, compuerta_distinta,
                                                 x$miembros),
      tipo_ajeno = .tipo_ajeno_que_condiciona_deriva(
        x$tipo_hallazgo, x$columna, compuerta_ajena, x$miembros
      )
    )
    if (vista$afirma) {
      vista <- .raro_tambien_en_la_tabla_deriva(
        x, actual, posicion(x$columna, mapa_b), lecturas$b
      )
    }
    if (!vista$afirma) {
      agregar(
        x$columna,
        "hallazgo", "no_comparable", severidad_sin_afirmar, NA_character_,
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
      .politica_que_condiciona_deriva(x$tipo_hallazgo, x$columna, politicas,
                                      x$miembros,
                                      c(anterior = "falta", nuevo = "sobra"))
    } else NULL
    if (!is.null(politica)) {
      agregar(
        x$columna,
        "hallazgo", "no_comparable", severidad_sin_afirmar, NA_character_,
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
  con_alcance <- .filas_con_alcance_deriva(actual)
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
    ) || .declinado_por_corte_deriva(
      con_alcance, x$columna, componentes, x$tipo_hallazgo, x$miembros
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
        compuerta_distinta = .columna_entre_deriva(x$columna, compuerta_distinta,
                                                   x$miembros),
        tipo_ajeno = .tipo_ajeno_que_condiciona_deriva(
          x$tipo_hallazgo, x$columna, compuerta_ajena, x$miembros
        )
      )
    }
    if (!declinado && vista$afirma) {
      vista <- .raro_tambien_en_la_tabla_deriva(
        x, anterior, posicion(x$columna, mapa_a), lecturas$a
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
      .politica_que_condiciona_deriva(x$tipo_hallazgo, x$columna, politicas,
                                      x$miembros,
                                      c(anterior = "sobra", nuevo = "falta"))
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
    tipo_ajeno <- .tipo_ajeno_que_condiciona_deriva(
      hallazgos_b$tipo_hallazgo[[indice_b]], hallazgos_b$columna[[indice_b]],
      compuerta_ajena, hallazgos_b$miembros[[indice_b]]
    )
    frenado <- !is.na(tipo_ajeno) || (
      !as.character(hallazgos_b$tipo_hallazgo[[indice_b]]) %in%
        .TIPOS_HALLAZGO_SIN_COMPUERTA_DERIVA &&
        .columna_entre_deriva(hallazgos_b$columna[[indice_b]], compuerta_distinta,
                              hallazgos_b$miembros[[indice_b]])
    )
    # Ni si su severidad o su cuenta la decide una politica que cambio.
    politica <- .politica_que_condiciona_deriva(
      hallazgos_b$tipo_hallazgo[[indice_b]], hallazgos_b$columna[[indice_b]],
      politicas, hallazgos_b$miembros[[indice_b]],
      c(anterior = "cambia", nuevo = "cambia")
    )
    # Ni si la proporcion de donde salen es de las filas leidas y no prueba la
    # de la tabla. Se mira solo si hay un cambio que publicar.
    evaluados <- function() {
      c(.evaluados_columna_deriva(anterior, hallazgos_a, indice_a),
        .evaluados_columna_deriva(actual, hallazgos_b, indice_b))
    }
    de_la_tabla <- function() {
      .hallazgo_cambio_en_la_tabla_deriva(
        hallazgos_a[indice_a, ], hallazgos_b[indice_b, ], evaluados(),
        list(anterior, actual), lecturas,
        c(posicion(hallazgos_a$columna[[indice_a]], mapa_a),
          posicion(hallazgos_b$columna[[indice_b]], mapa_b))
      )
    }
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
      prueba <- if (!frenado) de_la_tabla()
      if (!frenado && prueba$probado) {
        if (identical(aspecto, "conteo_hallazgo") && identical(severidad, "error") &&
            !is.null(prueba$minimo)) {
          grado <- .grado_probado_deriva(delta, prueba$minimo, umbral_error)
          severidad <- grado$severidad
          evidencia <- paste0(evidencia, grado$aviso)
        }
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
          ": ", if (frenado) {
            .motivo_compuerta_deriva("este diagn\u00f3stico", tipo_ajeno)
          } else prueba$motivo, "."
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
      universo <- evaluados()
      conteo <- .cambio_conteo_hallazgo_deriva(
        hallazgos_a$n_afectados[[indice_a]], universo[[1L]],
        hallazgos_b$n_afectados[[indice_b]], universo[[2L]],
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
    } else if (as.character(hallazgos_b$tipo_hallazgo[[indice_b]]) %in%
                 names(.CUENTAS_DE_PARES_DERIVA)) {
      tipo <- as.character(hallazgos_b$tipo_hallazgo[[indice_b]])
      pares <- .cambio_pares_deriva(
        .pares_del_perfil_deriva(anterior, tipo), .pares_del_perfil_deriva(actual, tipo),
        umbral_cambio, umbral_error, tipo
      )
      if (!is.null(pares)) {
        publicar(
          hallazgos_b$columna[[indice_b]], "conteo_hallazgo", pares$cambio,
          pares$severidad, pares$anterior, pares$actual, delta = pares$delta,
          descripcion = pares$descripcion,
          evidencia = paste0(tipo, ": ", pares$evidencia)
        )
      }
    }
  }
  invisible(NULL)
}

# Por que no se afirma que cambio el tipo inferido de una columna de texto.
.texto_tipo_sin_afirmar_deriva <- function(lectura) {
  paste0(
    "El tipo inferido de la columna no es el mismo en los dos perfiles,",
    " pero no se afirma que cambi\u00f3: el tipo de esta columna se",
    " infiere de sus valores, sobre las filas le\u00eddas, y ", lectura, "."
  )
}

# La fila `tipo_inferido` de una comparacion con algun objeto de una base que
# leyo una muestra: `no_comparable`, con sus dos valores y la severidad que
# tenia, si en ese lado el tipo se infirio de los valores leidos. Una columna
# que no es de texto sale como entro: su tipo es el de la clase que entrega el
# controlador, que en un `NUMERIC` de SQLite depende de las filas traidas.
.tipo_inferido_sin_afirmar_deriva <- function(x, anterior, actual, mapa_a,
                                              mapa_b, muestras) {
  if (!identical(x$aspecto[[1L]], "tipo_inferido") ||
      identical(x$cambio[[1L]], "no_comparable")) return(x)
  de_la_muestra <- function(perfil, mapa, universo, inferido) {
    if (!identical(universo, "muestra")) return(FALSE)
    lugar <- match(
      .nombres_para_operar(as.character(x$columna[[1L]])),
      .nombres_para_operar(mapa$original)
    )
    declarado <- perfil$columnas[["tipo_declarado"]]
    if (is.na(lugar) || is.null(declarado)) return(TRUE)
    .fila_infirio_tipo_de_los_valores(
      declarado[[mapa$indice[[lugar]]]], inferido
    )
  }
  en_a <- de_la_muestra(
    anterior, mapa_a, x$universo_anterior[[1L]], x$valor_anterior[[1L]]
  )
  en_b <- de_la_muestra(
    actual, mapa_b, x$universo_actual[[1L]], x$valor_actual[[1L]]
  )
  if (!en_a && !en_b) return(x)
  muestra <- if (en_a) muestras$a else muestras$b
  leidas <- suppressWarnings(as.numeric(muestra$filas_observadas))
  total <- suppressWarnings(as.numeric(muestra$filas_totales_fuente))
  x$cambio <- "no_comparable"
  x$descripcion <- .texto_tipo_sin_afirmar_deriva(paste0(
    "la lectura ", if (en_a) "anterior" else "nueva", " ley\u00f3 ",
    if (isTRUE(is.finite(leidas)) && isTRUE(is.finite(total))) paste0(
      .texto_numero_deriva(leidas), " de las ", .texto_numero_deriva(total),
      " filas de su tabla"
    ) else "una muestra de su tabla"
  ))
  x
}

# Severidad `ok` para los hallazgos sobre marcas, poda de lo que la muestra no
# puede afirmar y armado del objeto `deriva_perfil`.
.comparar_final_deriva <- function(
    anterior, actual, mapa_a, mapa_b, capa_tabla, muestra_no_comparable,
    marcas_a, marcas_b, campos_protegidos, cambios, bajables = NULL,
    sin_confirmar = NULL, sin_atribuir = NULL,
    lecturas = list(a = NULL, b = NULL),
    compuertas = list(de_muestra = character(), distinta = character()),
    muestras = list(a = NULL, b = NULL)) {
  cambios <- .juntar_frenos_lectura_ausencia_deriva(lapply(cambios, function(x) {
    attr(x, "sin_probar") <- NULL
    x
  }))
  cambios <- .frenar_lectura_listas_deriva(cambios, anterior, actual)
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
    # El de una columna de texto no se calla: sale `no_comparable` con sus dos
    # valores, como entre dos perfiles en memoria. Medido: una columna que paso
    # de todos numeros a tres de cada diez no dejaba ninguna fila.
    cambios <- lapply(
      cambios, .tipo_inferido_sin_afirmar_deriva, anterior, actual, mapa_a,
      mapa_b, muestras
    )
    # Lo que salio del resumen SQL o de un perfil de tabla entera queda: no
    # describe la muestra.
    cambios <- cambios[!vapply(
      cambios, function(x) {
        x$aspecto[[1L]] %in% aspectos_no_comparables &&
          !(identical(x$aspecto[[1L]], "tipo_inferido") &&
              identical(x$cambio[[1L]], "no_comparable")) &&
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
    # La fila conserva la severidad que tendria afirmada, salvo la de un patron
    # que esta en una sola lectura y cuyo cambio no prueban las dos
    # (`.comparar_patrones_deriva()` publica `modificado` si lo prueban): esa no es
    # un `error`.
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
        if ((solo_nuevo && !lecturas$a$cubre) || (solo_viejo && !lecturas$b$cubre)) {
          if (identical(as.character(x$severidad[[1L]]), "error")) {
            x$severidad <- "sospechoso"
          }
        }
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
        return(sin_afirmar(x, .texto_tipo_sin_afirmar_deriva(
          if (!lecturas$a$cubre) leyo(lecturas$a, "anterior") else {
            leyo(lecturas$b, "nueva")
          }
        )))
      }
      tipo_ajeno <- if (aspecto %in% de_compuerta) {
        .tipo_ajeno_que_condiciona_deriva(aspecto, x$columna, compuertas$ajena)
      } else NA_character_
      if (!is.na(tipo_ajeno) || aspecto %in% de_compuerta &&
          .columna_entre_deriva(x$columna, compuertas$distinta)) {
        return(sin_afirmar(x, paste0(
          "No se afirma el cambio: ",
          .motivo_compuerta_deriva("esta cifra", tipo_ajeno), "."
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
