.es_texto_escalar <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
}

.declaracion_metrica <- function(x) {
  attr(x, "declaracion", exact = TRUE)
}

# Una medicion necesita llevar la politica que la produjo para que una serie
# no confunda un cambio de datos con un cambio de modelo. Se conserva una
# descripcion canonica y acotada: alcanza para comparar sin retener cierres,
# padrones ni datos de entrada dentro de cada fila medida.
.texto_configuracion_calidad <- function(x) {
  if (is.null(x)) return("NULL")
  if (is.function(x) || inherits(x, "formula")) {
    return(paste(.deparse_por_omision(x), collapse = " "))
  }
  # Un instante con todas sus cifras y sin `digits.secs`: con la opcion en 6 la
  # misma `fecha_acceso` se leia como un cambio de modelo, y con el valor por
  # omision dos que difieren en medio segundo se escribian igual.
  # La forma compacta es la que se guardaba: lo guardado sin fraccion aparea.
  if (inherits(x, "POSIXt")) {
    return(paste0(
      "POSIXt:",
      paste(.texto_instante_utc(x, compacta = TRUE), collapse = ",")
    ))
  }
  if (inherits(x, "Date")) {
    return(paste0(
      "Date:", paste(.texto_fecha(x), collapse = ",")
    ))
  }
  # Un doble con la escritura que vuelve a SU valor: 15 cifras cuando alcanzan
  # -lo que ya se guardaba- y 16 o 17 cuando no, que es donde la escritura de
  # siempre juntaba dos valores distintos.
  if (is.atomic(x)) {
    valores <- .etiqueta_numero_reversible(x)
    faltantes <- is.na(valores)
    valores[faltantes] <- "<NA>"
    valores[!faltantes] <- .clave_bytes(valores[!faltantes])
    return(paste0(typeof(x), "[", paste(valores, collapse = ","), "]"))
  }
  # Un contrato de vigencia se serializa igual que cualquier lista -mismo
  # envoltorio `list{...}`, mismo orden, para que un historico guardado antes de
  # este cambio siga comparando identico-, salvo en los campos que quien llama NO
  # declaro: ahi va una marca en lugar del valor. Sin esto, el `Sys.time()` por
  # omision de `fecha_acceso` hacia que dos corridas del mismo modelo se leyeran
  # como un cambio de modelo.
  sin_declarar <- if (inherits(x, "vigencia_datos")) {
    attr(x, "campos_sin_declarar", exact = TRUE)
  } else {
    NULL
  }
  if (is.list(x)) {
    nombres <- names(x)
    if (is.null(nombres)) nombres <- rep("", length(x))
    partes <- vapply(seq_along(x), function(i) {
      if (nombres[[i]] %in% sin_declarar) {
        return(paste0(nombres[[i]], "=<sin declarar>"))
      }
      paste0(nombres[[i]], "=", .texto_configuracion_calidad(x[[i]]))
    }, character(1L))
    return(paste0("list{", paste(partes, collapse = ";"), "}"))
  }
  paste0(class(x)[[1L]], ":", as.character(x))
}

.configuracion_marco_calidad <- function(marco) {
  if (!inherits(marco, "marco_calidad")) return(NULL)
  factores <- .seleccionar_columnas(marco$factores, c("dimension", "factor"))
  # Los pares dimension/factor son un CONJUNTO declarado: el orden en que se
  # escriben es un artefacto de la declaracion. Se ordenan aca, en la DESCRIPCION
  # del modelo, y no en el marco, que conserva su orden para presentar la
  # cobertura. Sin esto, declarar los mismos dos pares al reves daba otra
  # `configuracion_modelo` y la deriva publicaba un cambio de modelo sobre un
  # resultado identico.
  orden <- .orden_por_bytes(
    .clave_par_identificador(factores$dimension, factores$factor),
    method = "radix"
  )
  factores <- factores[orden, , drop = FALSE]
  row.names(factores) <- NULL
  list(nombre = marco$nombre, factores = factores)
}

.configuracion_modelo_calidad <- function(modelo) {
  if (!inherits(modelo, "modelo_calidad")) return(NULL)
  metricas <- vapply(modelo$metricas, function(instancia) {
    descripcion <- list(
      nombre = instancia$nombre,
      metrica = instancia$declaracion$nombre,
      metrica_especifica = instancia$nombre_especifico,
      entidad = instancia$entidad,
      atributos = instancia$atributos,
      configuracion = instancia$configuracion
    )
    # El metodo de medicion entra SOLO si lo declaro quien llama, y ese criterio
    # no es una comodidad: medir con otro metodo es medir otra cosa, y sin esto
    # dos corridas con metodos distintos daban `configuracion_modelo identica` y
    # la serie publicaba el cambio como `aspecto = resultado` -un deterioro de los
    # DATOS-. El metodo por omision de la metrica queda afuera porque es del
    # paquete: serializar su texto haria que cada version nueva de lupa acusara un
    # cambio de modelo en toda serie existente, y su identidad ya viaja en el
    # nombre de la metrica. La ausencia del campo es la declaracion de que no se
    # declaro; `metodo = NULL` no es una opcion que quien llama pueda elegir.
    #
    # Limite conocido y escrito, en las dos direcciones: se compara el arbol
    # sintactico de la funcion, asi que dos metodos con el mismo cuerpo y
    # entornos distintos se leen IGUALES, y el mismo metodo escrito
    # `function(x) x > 0` o `function(x) { x > 0 }` se lee DISTINTO, porque las
    # llaves son parte del arbol. R no puede decidir equivalencia de funciones,
    # asi que no hay tercera opcion; y es la conducta que el paquete ya tenia
    # para las reglas de un `perfil_evaluacion`, no una decision nueva de aca.
    if (isTRUE(instancia$metodo_declarado)) {
      descripcion$metodo <- instancia$metodo
    }
    .texto_configuracion_calidad(descripcion)
  }, character(1L))
  names(metricas) <- vapply(modelo$metricas, `[[`, character(1L), "nombre")
  entidades <- unlist(lapply(modelo$metricas, `[[`, "entidad"),
                      use.names = FALSE)
  entidades <- .identificadores_unicos(entidades)
  entidades <- .identificadores_ordenados(entidades)
  tipos_resultado <- vapply(
    modelo$metricas,
    function(instancia) instancia$declaracion$tipo_resultado,
    character(1L)
  )
  names(tipos_resultado) <- vapply(
    modelo$metricas, `[[`, character(1L), "nombre"
  )
  # Un modelo es un CONJUNTO de metricas: el orden en que se declaran es un
  # artefacto de la declaracion, la misma regla que el paquete ya fija para las
  # politicas de `normalizacion(proteger=)` y para los pesos de `agregar()`.
  # Medido: los mismos dos instrumentos declarados al reves dan el resultado
  # identico -delta 0- y daban dos configuraciones distintas, asi que la deriva
  # publicaba `configuracion_modelo / no_comparable` con severidad error sobre un
  # modelo que no habia cambiado.
  #
  # Los `atributos` de cada instancia NO se ordenan, y la diferencia esta medida,
  # no supuesta: la regla recibe las columnas EN EL ORDEN de `atributos` -ver
  # `.metodo_regla_intra()`-, de modo que reordenarlos cambia el resultado
  # (0,0,0 contra 1,0,0 en el control de la prueba). Ahi el orden no es un
  # artefacto de como se escribio: es parte del modelo, y la descripcion tiene
  # que distinguirlo.
  orden <- .orden_por_bytes(.clave_bytes(names(metricas)), method = "radix")
  metricas <- metricas[orden]
  tipos_resultado <- tipos_resultado[
    .orden_por_bytes(.clave_bytes(names(tipos_resultado)), method = "radix")
  ]
  list(
    version = 2L,
    entidades = entidades,
    marco = .configuracion_marco_calidad(modelo$marco),
    metricas = metricas,
    tipos_resultado = tipos_resultado
  )
}

.indices_filas_modelo <- function(tabla) {
  indices <- attr(tabla, "lupa_indices_fila_originales", exact = TRUE)
  if (is.null(indices)) seq_len(nrow(tabla)) else as.integer(indices)
}

.validar_tipo_resultado <- function(tipo_resultado) {
  opciones <- c("booleano", "real", "numero_real", "entero", "duracion")
  if (!.es_texto_escalar(tipo_resultado) || !tipo_resultado %in% opciones) {
    .detener(
      "`tipo_resultado` debe ser 'booleano', 'real', 'numero_real', ",
      "'entero' o 'duracion'.", call. = FALSE
    )
  }
  tipo_resultado
}

.orientaciones_metricas <- c("conformidad", "defecto", "no_aplica")

.unidad_metrica_acotada <- function(unidad) {
  if (is.na(unidad) || !nzchar(trimws(unidad))) return(NA)
  .minusculas_para_comparar(unidad) %in% c("proporcion", "proportion")
}

.medidas_no_acotadas_01 <- function(x) {
  n <- nrow(x)
  if (!n || !"tipo_resultado" %in% names(x)) {
    return(rep(FALSE, n))
  }
  tipo <- as.character(x$tipo_resultado)
  no_acotado_por_tipo <- !is.na(tipo) & !tipo %in% c("booleano", "real")
  no_acotado_por_unidad <- rep(FALSE, n)
  if ("unidad" %in% names(x)) {
    unidad <- as.character(x$unidad)
    declarada <- !is.na(unidad) & nzchar(trimws(unidad))
    acotada <- vapply(unidad, .unidad_metrica_acotada, logical(1L))
    no_acotado_por_unidad <- declarada & !acotada
  }
  fuera_de_rango <- rep(FALSE, n)
  if ("resultado" %in% names(x) && is.numeric(x$resultado)) {
    resultado <- as.numeric(x$resultado)
    observado <- !is.na(resultado)
    fuera_de_rango <- observado &
      (!is.finite(resultado) | resultado < 0 | resultado > 1)
  }
  no_acotado_por_tipo | no_acotado_por_unidad | fuera_de_rango
}

.validar_orientacion <- function(orientacion, tipo_resultado) {
  if (!.es_texto_escalar(orientacion) ||
      !orientacion %in% .orientaciones_metricas) {
    .detener(
      "`orientacion` debe ser 'conformidad', 'defecto' o 'no_aplica'.",
      call. = FALSE
    )
  }
  if (tipo_resultado == "booleano" && orientacion == "no_aplica") {
    .detener(
      "Una m\u00e9trica booleana debe declarar orientaci\u00f3n 'conformidad' o 'defecto'.",
      call. = FALSE
    )
  }
  if (!tipo_resultado %in% c("booleano", "real") &&
      orientacion != "no_aplica") {
    .detener(
      "Una m\u00e9trica no acotada debe declarar orientaci\u00f3n 'no_aplica'.",
      call. = FALSE
    )
  }
  orientacion
}

.orientacion_declarada_medidas <- function(x) {
  if (!"orientacion" %in% names(x)) return(rep(NA_character_, nrow(x)))
  orientacion <- as.character(x$orientacion)
  invalidas <- !is.na(orientacion) &
    !orientacion %in% .orientaciones_metricas
  if (any(invalidas)) {
    .detener("La medici\u00f3n contiene orientaciones no reconocidas.", call. = FALSE)
  }
  orientacion
}

.orientacion_medidas <- function(x) {
  orientacion <- .orientacion_declarada_medidas(x)
  # La orientacion declarada no alcanza para decidir si un umbral de madurez
  # en [0, 1] tiene sentido. Se conserva la declaracion original en la tabla,
  # pero toda lectura operativa reconoce tambien el tipo, la unidad y los
  # valores observados que no forman una proporcion.
  no_acotadas <- .medidas_no_acotadas_01(x)
  orientacion[no_acotadas] <- "no_aplica"
  orientacion
}

.resultados_validos_tipo <- function(resultado, tipo) {
  if (!is.numeric(resultado) || length(resultado) != length(tipo) ||
      anyNA(resultado) || any(!is.finite(resultado))) return(FALSE)
  acotados <- tipo %in% c("booleano", "real")
  if (any(acotados & (resultado < 0 | resultado > 1))) return(FALSE)
  booleanos <- tipo == "booleano"
  if (any(booleanos & !resultado %in% c(0, 1))) return(FALSE)
  enteros <- tipo == "entero"
  if (any(enteros & (resultado < 0 | resultado != floor(resultado)))) {
    return(FALSE)
  }
  duraciones <- tipo == "duracion"
  if (any(duraciones & resultado < 0)) return(FALSE)
  tipos_validos <- c("booleano", "real", "numero_real", "entero", "duracion")
  all(tipo %in% tipos_validos)
}

.validar_propiedades_base <- function(configuracion, propiedades) {
  if (length(configuracion) &&
      (is.null(names(configuracion)) || any(!nzchar(names(configuracion))))) {
    .detener("Todas las propiedades de configuraci\u00f3n deben tener nombre.", call. = FALSE)
  }
  desconocidas <- .identificadores_setdiff(names(configuracion), propiedades)
  if (length(desconocidas)) {
    .detener(
      "Propiedades no declaradas: ", paste(desconocidas, collapse = ", "), ".",
      call. = FALSE
    )
  }
  faltantes <- .identificadores_setdiff(propiedades, names(configuracion))
  if (length(faltantes)) {
    .detener(
      "Faltan propiedades de configuraci\u00f3n: ",
      paste(faltantes, collapse = ", "), ".",
      call. = FALSE
    )
  }
  configuracion
}

.validar_propiedades_devueltas <- function(configuracion, propiedades) {
  if (length(configuracion) &&
      (is.null(names(configuracion)) || anyNA(names(configuracion)) ||
       any(!nzchar(names(configuracion))) ||
       anyDuplicated(.nombres_para_operar(names(configuracion))))) {
    .detener(
      "El validador de propiedades debe devolver una lista con nombres \u00fanicos.",
      call. = FALSE
    )
  }
  desconocidas <- .identificadores_setdiff(names(configuracion), propiedades)
  if (length(desconocidas)) {
    .detener(
      "El validador devolvi\u00f3 propiedades no declaradas: ",
      paste(desconocidas, collapse = ", "), ".", call. = FALSE
    )
  }
  configuracion
}

.crear_fabrica_especializacion <- function(declaracion, metodo, validador) {
  fabrica <- NULL
  propiedades <- declaracion$propiedades
  argumentos_lista <- stats::setNames(lapply(propiedades, as.name), propiedades)
  llamada_lista <- as.call(c(list(as.name("list")), argumentos_lista))
  cuerpo <- substitute({
    extras <- list(...)
    if (length(extras)) {
      nombres_extras <- names(extras)
      if (!is.null(nombres_extras) && any(nombres_extras %in% c(
        "entidad", "atributos", "nombre_instancia", "referencial"
      ))) {
        .detener(
          "La f\u00e1brica gen\u00e9rica debe especializarse primero; usar ",
          "metrica()(entidad = ..., atributos = ...).", call. = FALSE
        )
      }
      .detener("La m\u00e9trica recibi\u00f3 argumentos de configuraci\u00f3n no declarados.",
           call. = FALSE)
    }
    configuracion <- LLAMADA_LISTA
    configuracion <- configuracion[
      !vapply(configuracion, is.null, logical(1L))
    ]
    do.call(
      especializar,
      c(
        list(metrica = fabrica, nombre_especifico = nombre_especifico),
        configuracion
      )
    )
  }, list(LLAMADA_LISTA = llamada_lista))
  formales <- c(
    list(nombre_especifico = NULL),
    stats::setNames(rep(list(NULL), length(propiedades)), propiedades),
    alist(... = )
  )
  cierre <- eval(call("function", as.pairlist(formales), cuerpo), environment())
  attr(cierre, "declaracion") <- declaracion
  attr(cierre, "metodo_predeterminado") <- metodo
  attr(cierre, "validador_propiedades") <- validador
  class(cierre) <- c("metrica_generica", "function")
  fabrica <- cierre
  cierre
}

.crear_fabrica_instancia <- function(declaracion, nombre_especifico,
                                     configuracion, metodo) {
  fabrica <- NULL
  cierre <- function(entidad, atributos = character(), nombre_instancia = NULL,
                     metodo = NULL, referencial = NULL) {
    instanciar(
      fabrica, entidad = entidad, atributos = atributos,
      nombre_instancia = nombre_instancia, metodo = metodo,
      referencial = referencial
    )
  }
  attr(cierre, "declaracion") <- declaracion
  attr(cierre, "nombre_especifico") <- nombre_especifico
  attr(cierre, "configuracion") <- configuracion
  attr(cierre, "metodo_predeterminado") <- metodo
  class(cierre) <- c("metrica_especifica", "function")
  fabrica <- cierre
  cierre
}

#' Construir métricas y modelos de calidad
#'
#' `metrica()` declara una métrica genérica y devuelve una fábrica de closures.
#' `especializar()` fija sus propiedades de configuración; la closure específica
#' resultante puede instanciarse sobre distintas columnas o tablas.
#' `instanciar()` liga la métrica a objetos concretos y materializa el método de
#' medición. `modelo()` reúne métricas instanciadas sin calcular un índice global.
#'
#' `metricas_nucleo()` devuelve veintidós métricas automatizables una vez
#' declaradas sus propiedades; [escala()] y [vigencia()] hacen explícitos los
#' insumos expertos que algunas necesitan. [metricas_referencial()] aporta por
#' separado las tres métricas que consumen un padrón tabular. Consulte
#' [catalogo_agesic()] para la correspondencia completa.
#'
#' @param nombre Nombre estable y legible.
#' @param semantica Descripción de lo que mide la métrica.
#' @param granularidad Uno de los niveles de ontología devueltos por
#'   `granularidades()` o su alias en la columna `relacional`. Los aliases se
#'   normalizan al nombre de ontología antes de guardarse en la métrica.
#' @param tipo_resultado `"booleano"`, `"real"` en `[0, 1]`, `"numero_real"`,
#'   `"entero"` no negativo o `"duracion"` no negativa. Los tres últimos
#'   conservan resultados no acotados del catálogo y no admiten las cuatro
#'   agregaciones normalizadas.
#' @param propiedades Nombres de las propiedades que fija `especializar()`.
#' @param dimension,factor Metadatos taxonómicos; no se usan para calcular
#'   puntuaciones. Cada uno es una cadena no vacía o `NA`.
#' @param orientacion Sentido de lectura del resultado: `"conformidad"` indica
#'   que un valor mayor es mejor; `"defecto"`, que un valor menor es mejor; y
#'   `"no_aplica"`, que la métrica no es una proporción interpretable en esos
#'   términos. Es un vocabulario cerrado. Las métricas booleanas deben usar una
#'   de las dos primeras y los resultados no acotados deben usar la última.
#' @param metodo Método predeterminado opcional. Es una función de `tablas` e
#'   `instancia` que cumple el contrato descrito en **Contrato de `metodo`**.
#' @param validar_propiedades Función opcional que recibe la lista con nombre
#'   enviada a [especializar()] y debe devolver otra lista con nombre formada
#'   sólo por propiedades declaradas. Puede validar alternativas, completar
#'   valores predeterminados y normalizar la configuración. Si es `NULL`, todas
#'   las propiedades declaradas son obligatorias y no se admiten otras.
#' @param metrica Objeto de clase `metrica_generica`.
#' @param ... En `especializar()`, propiedades con nombre de las declaradas en
#'   `metrica(propiedades = )`; consúltelas con [propiedades_metrica()]. En
#'   `modelo()`, métricas instanciadas o una única lista que las contenga.
#' @param entidad Nombres de las tablas ligadas, en el orden que espera el
#'   método.
#' @param atributos Nombres de las columnas ligadas, en el mismo orden. Son
#'   los nombres que tiene la tabla: una columna llamada `""` o `NA` se liga
#'   con ese nombre, que es el que publica [perfilar()]. Un nombre que la tabla
#'   no tiene no se rechaza al instanciar; [medir()] declara la métrica
#'   `no_medible` con el atributo que no encontró.
#' @param referencial Objeto opcional creado por [referencial()]. Se conserva en
#'   la instancia sin modificarlo: `instanciar()` no supone que toda métrica lo
#'   use. El `metodo` debe leerlo y validar el contrato que necesite; las
#'   métricas de [metricas_referencial()] hacen esa validación al medir.
#' @param marco Objeto opcional creado por [marco_calidad()]. Cuando se provee,
#'   todas las métricas instanciadas deben pertenecer a uno de sus pares
#'   dimensión-factor.
#'
#' @return `metrica()` y `especializar()` devuelven closures S3;
#'   `instanciar()` devuelve una `metrica_instanciada`; `modelo()` devuelve un
#'   `modelo_calidad`; `metricas_nucleo()` devuelve una lista de métricas
#'   genéricas. `propiedades_metrica()` devuelve un data frame con las
#'   propiedades declaradas y si ya fueron configuradas.
#'
#' @section Contrato de `metodo`:
#' El método tiene la firma `function(tablas, instancia)`. `tablas` es una lista
#' con nombre de data frames, incluso cuando [medir()] recibió una sola tabla.
#' `instancia` expone `entidad`, `atributos`, `configuracion`, `referencial` y
#' `declaracion`; el método decide cómo interpretar esos vínculos.
#'
#' Debe devolver un data frame con exactamente una observación por objeto
#' medido y, como mínimo, estas columnas:
#'
#' * `resultado`: valor medido. Debe respetar `tipo_resultado`: lógicos sin `NA`
#'   para `"booleano"`; números finitos en `[0, 1]` para `"real"`; números
#'   finitos para `"numero_real"`; enteros o duraciones no negativos para los
#'   tipos homónimos;
#' * `entidad`: nombre de la tabla a la que corresponde la medida;
#' * `atributo`: nombre de la columna o `NA_character_` cuando no corresponde;
#' * `fila`: posición de la fila o `NA_integer_` para resultados agregados;
#' * `objeto`: etiqueta legible y estable del objeto medido.
#'
#' [medir()] hace cumplir el contrato: una salida sin esas columnas, con un
#' `resultado` fuera de su tipo, con más de una observación para el mismo
#' objeto, con una `entidad` que no está ligada a la instancia, con un
#' `atributo` que no es una columna de las tablas que recibió el método —o
#' varias unidas con `+`—, con una `fila` que no es una posición entera o que
#' falta en una métrica por celda o por fila, o con una `fila` fuera del
#' universo que la métrica declara con su propiedad `aplicable` —una métrica con
#' `aplicable` mide sólo ese universo, y `alcance_medidas` cuenta sobre él—,
#' deja la métrica `no_medible` en
#' `cobertura_metricas`, igual que un método que **aborta**: `medir()` avisa y
#' las demás métricas se miden igual.
#'
#' `fila` es la posición en la tabla que **recibe** el método. Con
#' `aplicabilidad`, [medir()] le pasa la tabla recortada al universo aplicable, y
#' traduce las `fila` de un método propio a la posición en la tabla original; la
#' etiqueta `objeto` queda como la escribió el método.
#'
#' Las columnas adicionales se descartan. Un `metodo` pasado a [instanciar()]
#' reemplaza el predeterminado sólo para esa instancia. El ejemplo ejecutable
#' muestra la cadena genérica → específica → instanciada completa.
#'
#' @section Contrato de propiedades:
#' `propiedades` declara los nombres que puede recibir [especializar()]. Sin
#' `validar_propiedades`, todas son obligatorias. Con un validador propio, éste
#' recibe la lista `configuracion`, debe rechazar combinaciones inválidas y puede
#' devolver sólo el subconjunto activo o añadir valores predeterminados, pero no
#' propiedades ajenas a la declaración. [propiedades_metrica()] permite consultar
#' los nombres aceptados sin inspeccionar atributos internos de las closures.
#'
#' @details
#'
#' En `ReglaIntegridadInterEntidad`, `entidad` y `atributos` se ligan como
#' `c(referencia, dependiente)` y `c(clave_primaria, clave_foranea)`.
#' Esta implementación calcula cobertura PK/FK como resultado real y sólo cubre
#' una parte de la genérica del marco, que declara granularidad
#' `conjuntoEntidades`, resultado booleano y admite además una expresión
#' condicional. [catalogo_agesic()] deja visible esa cobertura parcial.
#' Pese a su nombre, `ErrorEstandar` sigue literalmente la semántica de la
#' tabla 16.5 del marco y devuelve la desviación estándar muestral sin
#' normalizar; exige al menos dos valores numéricos válidos y ninguno infinito
#' —con uno, la métrica se declara no medible, como `Escala`—. Por eso declara
#' `tipo_resultado = "numero_real"` y no admite [agregar()].
#'
#' `Formato` acepta exactamente una de las propiedades `expresion_regular`,
#' `diccionario` o `validador`. Esta última permite conectar validadores
#' externos sin incorporarlos como dependencias.
#' La `expresion_regular` de `Formato` (y la de `DesactualizacionPorFormato`)
#' se aplica a un número como a un texto escrito siempre igual, sin mirar
#' ninguna opción de R (`scipen`, `digits`, `OutDec`): punto decimal, sin
#' notación científica y con las cifras que hacen falta para recuperar su valor
#' exacto. Un doble que vale un entero se escribe con todos sus dígitos
#' (`3e9` es `3000000000`, `1e20` es `100000000000000000000`), `2.5` es `2.5`
#' aunque la sesión use coma decimal, y `2.9999999999999996` es
#' `2.9999999999999996`, no `3`. Una expresión escrita para otra convención
#' —coma decimal, notación científica— no reconoce esos textos.
#' Tanto `Formato` como `ValoresPosiblesPorExtension` omiten los valores `NA`:
#' un ausente no genera una medida en esas métricas y, por lo tanto, tampoco
#' integra el denominador de sus agregaciones. Sus dominios y los
#' `valores_nulos` de `NoNulo` se comparan por valor; entre un lógico y un
#' número sin clase `TRUE` es `1` y `FALSE` es `0`, como `%in%` de R base (una
#' columna `BOOLEAN` que el controlador lee entera tiene sus `1` en el dominio
#' `TRUE`). Un texto no se convierte en lógico ni en número: `"1"` no es
#' `TRUE`; un dominio o un centinela lógico sobre una columna de texto se
#' compara como texto (`"TRUE"` cuenta, y en `NoNulo` también `"true"` y
#' `"True"`, porque el centinela de texto no distingue mayúsculas). Un dominio
#' puede ser una columna BLOB —la clase `blob` o una lista de `raw`, un valor
#' por elemento—: un BLOB sólo coincide con un BLOB de los mismos bytes, y
#' nunca con un texto o un número, aunque el texto escriba sus bytes; un
#' vector `raw` es un byte por posición, el dominio de una columna `raw`. Lo
#' que lee texto o magnitudes no se aplica a un BLOB y la métrica se declara no
#' medible, con el motivo: una `expresion_regular` de `Formato` o de
#' `DesactualizacionPorFormato`, el rango de `ValoresPosiblesPorComprension` y la
#' proximidad de `EntidadContradictoria`. Un `validador` o un `predicado`
#' reciben los bytes, y las métricas de duplicación comparan un BLOB por sus
#' bytes, también entre los demás valores de `EntidadDuplicada`. La completitud se mide por
#' separado con `NoNulo`; así un mismo ausente no se penaliza en dos factores.
#' `NoNulo` acepta el vector opcional `valores_nulos` para aplicar de forma
#' deliberada el diccionario de nulos que contempla el marco; sin configurarlo,
#' sólo considera los `NA` reales. Con `opcional = TRUE` mide sobre las celdas
#' presentes: la ausencia no es defecto y sólo cuentan como faltantes los
#' `valores_nulos`. Es como [proponer_modelo()] propone la `NoNulo` de una
#' columna declarada en `columnas_opcionales` de [perfilar()], para medir sobre
#' el mismo universo que el perfil: con un `NA` y tres `-999` en cuarenta
#' celdas, 36/39 = 0,923 y no 36/40.
#' Cuando `valores_nulos` contiene texto, su comparación usa la misma
#' normalización textual que [perfilar()]: ignora los blancos de los bordes y
#' no distingue mayúsculas. Así, `""`, `"   "` y un tabulador describen la
#' misma ausencia cuando se declara `valores_nulos = ""`. Los marcadores que
#' [perfilar()] reconoce por su cuenta como faltantes disfrazados (`"NA"`,
#' `"null"`, `-999`) sólo cuentan para `NoNulo` si se declaran en
#' `valores_nulos`: la métrica mide lo que el modelo declara.
#' `ValoresPosiblesPorComprension` sigue la misma convención y acepta un
#' `predicado` o un rango definido por `minimo`, `maximo` e `inclusivo`.
#'
#' Las métricas de duplicación marcan **todas** las apariciones que participan
#' en un grupo repetido, no sólo la segunda y siguientes. `AtributoDuplicado`
#' omite ausentes. `ConjuntoAtributosDuplicado` compara las columnas ligadas y
#' `EntidadDuplicada` compara la fila completa cuando se instancia sin
#' atributos. Si se ligan atributos de clave, sigue la semántica del marco:
#' marca filas con la misma clave cuyos demás valores son iguales o ausentes en
#' alguna de las dos. En las comparaciones exactas, los `NA` forman parte de la
#' combinación comparada.
#'
#' `EntidadContradictoria` compara los valores distintos de un atributo con la
#' misma normalización y medida de similitud que
#' [detectar_duplicados_aproximados()]. Marca las filas cuyo valor tiene un
#' vecino por debajo de `umbral`, pero no modifica datos ni propone una limpieza.
#' Su alcance se conserva en el atributo `alcance_metricas` del resultado de
#' [medir()]: informa los valores distintos comparados, los pares evaluados y
#' los que quedaron bajo el umbral. `max_valores` permite acotar el vocabulario;
#' cuando se alcanza, el alcance declara el prefijo evaluado y los valores que
#' quedaron fuera.
#'
#' `DesactualizacionPorFormato` devuelve `TRUE` cuando el valor **no** cumple el
#' formato vigente. Conforme a las tablas 16.29 y 16.30 del marco,
#' `OportunidadAtributoPorFecha` indica si la fecha es anterior o igual a
#' `fecha_limite`, y `OportunidadAtributoPorIntervalo` si pertenece al intervalo
#' cerrado `[inicio_vigencia, fin_vigencia]`; ambas son booleanas.
#'
#' `GradoOportunidadAtributoPorFecha` y
#' `GradoOportunidadAtributoPorIntervalo` son extensiones propias basadas en el
#' curso CPAP, no entradas adicionales del catálogo AGESIC. Conservan la fórmula
#' continua `max(0, min(1, 1 - (t1 - t2) / (t3 - t2)))` para expresar cuánto
#' margen de utilidad queda. Exigen que `t3` sea posterior a `t2`; un intervalo
#' de duración cero se rechaza porque no define el cociente. Todas estas
#' métricas omiten los valores `NA`: su ausencia corresponde a completitud y no
#' genera una segunda medida de incumplimiento.
#'
#' **Toda métrica que compara la columna con un valor temporal declarado avisa
#' cuando las dos puntas no son de la misma clase.** Un `Date` se ancla a la
#' medianoche UTC y un `POSIXct` vale por su instante, así que mezclarlos cambia
#' el número sin que se vea: la fila que cae exactamente en un límite cambia de
#' veredicto con el huso de la sesión, y en las comparaciones por conjunto
#' —`valores_nulos` de `NoNulo`, `diccionario` de `Formato`, el dominio de
#' `ValoresPosiblesPorExtension`, el rango de `ValoresPosiblesPorComprension` y la
#' clave de un [referencial()]— ningún valor coincide con ninguno: la métrica
#' publicaría un incumplimiento que no existe, o —peor, en `NoNulo`— una
#' completitud perfecta sobre una columna llena de ausencias disfrazadas.
#' Declarar las dos puntas en la misma clase deja el número estable.
#'
#' **Desviación documentada del marco:** en `DensidadPonderada`, un atributo
#' más crítico recibe un coeficiente mayor y, si falta, produce una penalización
#' mayor. El texto del marco indica acercar a cero el coeficiente de mayor
#' gravedad, lo que penalizaría menos el ausente crítico y contradice el sentido
#' de la ponderación. Los coeficientes deben estar en `[0, 1]` y sumar 1.
#'
#' `tipo_resultado` es el contrato canónico que consultan las agregaciones. Las
#' unidades no forman parte de este núcleo porque el marco presenta ambas
#' nociones de forma inconsistente y sólo el tipo permite validar las fórmulas.
#' El argumento referencial se conserva sin transformación dentro de la
#' instancia; [metricas_referencial()] declara y valida el contrato específico
#' de correctitud semántica y cobertura.
#'
#' @references [AGESIC (2020)](https://www.gub.uy/agencia-gobierno-electronico-sociedad-informacion-conocimiento/).
#'   *Marco de trabajo para la Gestión de la Calidad
#'   de Datos en Gobierno Digital*, versión 1.6, Presidencia de la República,
#'   Uruguay.
#'
#'   Curso CPAP, material *Evaluación de Calidad*: fórmula continua de
#'   oportunidad implementada bajo los nombres `GradoOportunidadAtributo*`.
#'
#' `ReglaIntegridadIntraEntidad` acepta en `regla` tanto una función
#' `function(d)` como una fórmula de un solo lado (por ejemplo
#' `~ is.na(inicio) | is.na(fin) | inicio <= fin`). La fórmula admite sólo los
#' atributos ligados, literales escritos en ella y una lista cerrada de
#' operadores: no busca nombres en su entorno ni ejecuta código. Mantiene el
#' contrato de `NA` de la función: si produce algún `NA`, la métrica queda
#' `no_medible`.
#'
#' @examples
#' nucleo <- metricas_nucleo()
#' no_nulo <- especializar(
#'   nucleo$NoNulo, nombre_especifico = "NoNuloEdad"
#' )
#' instancia <- instanciar(no_nulo, entidad = "personas", atributos = "edad")
#' modelo_calidad <- modelo(instancia)
#' medir(modelo_calidad, data.frame(edad = c(20, NA, 35)))
#'
#' # Las fábricas también se pueden encadenar: genérica() -> específica().
#' instancia_directa <- nucleo$NoNulo()(
#'   entidad = "personas", atributos = "edad"
#' )
#' propiedades_metrica(nucleo$Formato)
#'
#' # Métrica propia: las dos llamadas encadenadas son especializar e instanciar.
#' metodo_origen <- function(tablas, instancia) {
#'   x <- tablas[[instancia$entidad]][[instancia$atributos]]
#'   filas <- seq_along(x)
#'   data.frame(
#'     resultado = !is.na(x) & nzchar(x),
#'     entidad = instancia$entidad,
#'     atributo = instancia$atributos,
#'     fila = filas,
#'     objeto = paste0(instancia$entidad, "$", instancia$atributos,
#'                     "[", filas, "]")
#'   )
#' }
#' OrigenDeclarado <- metrica(
#'   "OrigenDeclarado", "Indica si se declar\u00f3 el origen del registro.",
#'   "instanciaAtributo", "booleano", orientacion = "conformidad",
#'   dimension = "Trazabilidad", factor = "Origen documentado",
#'   metodo = metodo_origen
#' )
#' origen <- OrigenDeclarado()(
#'   entidad = "entrega", atributos = "origen"
#' )
#' medir(
#'   modelo(origen),
#'   data.frame(origen = c("sistema_a", "", NA), stringsAsFactors = FALSE)
#' )
#'
#' # Especialización oficial de teléfono fijo según el formato vigente del PNN.
#' telefono_pnn <- especializar(
#'   nucleo$DesactualizacionPorFormato,
#'   nombre_especifico = "TelefonoFijoPNN",
#'   expresion_regular = "^[0-9]{8}$"
#' )
#'
#' # La métrica oficial es booleana y recibe la fecha límite Tf.
#' a_tiempo <- especializar(
#'   nucleo$OportunidadAtributoPorFecha,
#'   nombre_especifico = "EntregaATiempo",
#'   fecha_limite = as.Date("2026-06-30")
#' )
#' medir(
#'   modelo(instanciar(a_tiempo, "entregas", "fecha")),
#'   data.frame(fecha = as.Date(c("2026-06-29", "2026-07-01")))
#' )
#'
#' # La extensión continua conserva cuánto margen de utilidad queda.
#' grado <- especializar(
#'   nucleo$GradoOportunidadAtributoPorFecha,
#'   fecha_solicitud = as.Date("2026-06-01"),
#'   fecha_fin_utilidad = as.Date("2026-07-01")
#' )
#'
#' # Formato(NumeroDocumento, DNIC) se obtiene conectando el validador incluido:
#' cedula_dnic <- especializar(
#'   nucleo$Formato, nombre_especifico = "NumeroDocumentoDNIC",
#'   validador = validar_ci_uy
#' )
#' @name modelo_calidad
#' @seealso [referencial()], [agregar()], [medir()], [proponer_modelo()]
NULL

#' @rdname modelo_calidad
#' @export
metrica <- function(nombre, semantica, granularidad, tipo_resultado,
                    propiedades = character(), dimension = NA_character_,
                    factor = NA_character_, metodo = NULL,
                    validar_propiedades = NULL,
                    orientacion = if (tipo_resultado %in% c(
                      "booleano", "real"
                    )) "conformidad" else "no_aplica") {
  if (!.es_texto_escalar(nombre)) {
    .detener("`nombre` debe ser una cadena no vac\u00eda.", call. = FALSE)
  }
  if (!.es_texto_escalar(semantica)) {
    .detener("`semantica` debe ser una cadena no vac\u00eda.", call. = FALSE)
  }
  granularidad <- .validar_granularidad(
    granularidad, aceptar_relacional = TRUE
  )
  tipo_resultado <- .validar_tipo_resultado(tipo_resultado)
  orientacion <- .validar_orientacion(orientacion, tipo_resultado)
  if (!is.character(propiedades) || anyNA(propiedades) ||
      any(!nzchar(propiedades)) ||
      anyDuplicated(.nombres_para_operar(propiedades))) {
    .detener("`propiedades` debe contener nombres \u00fanicos no vac\u00edos.", call. = FALSE)
  }
  if (any(.nombres_make_names(propiedades) !=
          .nombres_para_operar(propiedades)) ||
      .identificadores_en("nombre_especifico", propiedades)) {
    .detener("Las propiedades deben ser nombres sint\u00e1cticos no reservados.",
         call. = FALSE)
  }
  if (!is.null(metodo) && !is.function(metodo)) {
    .detener("`metodo` debe ser una funci\u00f3n o NULL.", call. = FALSE)
  }
  if (!is.null(validar_propiedades) && !is.function(validar_propiedades)) {
    .detener("`validar_propiedades` debe ser una funci\u00f3n o NULL.", call. = FALSE)
  }
  # `as.character(x)[[1L]]` abortaba con "subindice fuera de los limites" sobre
  # `NULL` o `character(0)`, y tomaba en silencio el primero de dos.
  for (argumento in c("dimension", "factor")) {
    valor <- get(argumento)
    if (!(length(valor) == 1L && is.atomic(valor) &&
          (is.na(valor) || .es_texto_escalar(valor)))) {
      .detener("`", argumento, "` debe ser una cadena no vac\u00eda o NA.",
           call. = FALSE)
    }
  }
  declaracion <- list(
    nombre = nombre,
    semantica = semantica,
    granularidad = granularidad,
    tipo_resultado = tipo_resultado,
    propiedades = propiedades,
    dimension = as.character(dimension)[[1L]],
    factor = as.character(factor)[[1L]],
    orientacion = orientacion
  )
  .crear_fabrica_especializacion(
    declaracion, metodo = metodo, validador = validar_propiedades
  )
}

#' @rdname modelo_calidad
#' @param nombre_especifico Nombre de la especialización. Si se omite, conserva
#'   el nombre genérico.
#' @export
especializar <- function(metrica, nombre_especifico = NULL, ...) {
  if (!inherits(metrica, "metrica_generica")) {
    .detener("`metrica` debe ser una m\u00e9trica gen\u00e9rica.", call. = FALSE)
  }
  declaracion <- .declaracion_metrica(metrica)
  if (is.null(nombre_especifico)) {
    nombre_especifico <- declaracion$nombre
  }
  if (!.es_texto_escalar(nombre_especifico)) {
    .detener("`nombre_especifico` debe ser una cadena no vac\u00eda.", call. = FALSE)
  }
  configuracion <- list(...)
  validador <- attr(metrica, "validador_propiedades", exact = TRUE)
  if (is.null(validador)) {
    configuracion <- .validar_propiedades_base(
      configuracion, declaracion$propiedades
    )
  } else {
    configuracion <- validador(configuracion)
    if (!is.list(configuracion)) {
      .detener("El validador de propiedades debe devolver una lista.", call. = FALSE)
    }
    configuracion <- .validar_propiedades_devueltas(
      configuracion, declaracion$propiedades
    )
  }
  .crear_fabrica_instancia(
    declaracion = declaracion,
    nombre_especifico = nombre_especifico,
    configuracion = configuracion,
    metodo = attr(metrica, "metodo_predeterminado", exact = TRUE)
  )
}

#' @rdname modelo_calidad
#' @param metrica_especifica Objeto de clase `metrica_especifica`.
#' @param nombre_instancia Nombre de la instancia. Si se omite, se deriva de la
#'   especialización y los objetos ligados.
#' @export
instanciar <- function(metrica_especifica, entidad, atributos = character(),
                       nombre_instancia = NULL, metodo = NULL,
                       referencial = NULL) {
  if (!inherits(metrica_especifica, "metrica_especifica")) {
    .detener("`metrica_especifica` debe provenir de especializar().", call. = FALSE)
  }
  if (!is.character(entidad) || !length(entidad) || anyNA(entidad) ||
      any(!nzchar(entidad))) {
    .detener("`entidad` debe contener nombres de tabla no vac\u00edos.", call. = FALSE)
  }
  # Un nombre de columna es el que tiene la tabla, y una tabla de R puede tener
  # una columna llamada "" o `NA` -la deja un `read.csv(check.names = FALSE)`
  # con un encabezado vacio-. `perfilar()` la perfila con ese nombre y
  # `proponer_modelo()` la propone con ese nombre; exigir aca un nombre no vacio
  # hacia abortar `analizar()` entero con un mensaje sobre un argumento que
  # nadie paso (medido). Un nombre que la tabla no tiene no se
  # rechaza aca: `medir()` declara la metrica `no_medible` con el atributo que
  # no encontro, igual que con cualquier otro nombre.
  if (!is.character(atributos)) {
    .detener("`atributos` debe ser un vector de nombres de columna.", call. = FALSE)
  }
  declaracion <- .declaracion_metrica(metrica_especifica)
  if (!.granularidad_implementada(declaracion$granularidad)) {
    .detener(
      "La granularidad '", declaracion$granularidad,
      "' est\u00e1 declarada pero todav\u00eda no se puede instanciar.", call. = FALSE
    )
  }
  # Se pregunta por la LLAMADA antes de reemplazar: una vez puesto el valor por
  # omision, `metodo` ya no distingue quien lo puso. `NULL` significa "no lo
  # declaro quien llama" en las dos vias -llamada directa y fabrica especifica,
  # que reenvia `metodo = NULL`-.
  metodo_declarado <- !is.null(metodo)
  if (is.null(metodo)) {
    metodo <- attr(metrica_especifica, "metodo_predeterminado", exact = TRUE)
  }
  # `metodo` aca es la FUNCION que mide. `EntidadContradictoria` declara ademas
  # una PROPIEDAD `metodo` -la medida de distancia, "jw" o "lv"-, y quien pasaba
  # `metodo = "lv"` al instanciar recibia "la instancia requiere un metodo de
  # medicion": un mensaje sobre otra cosa. Las propiedades se fijan al
  # especializar; se dice eso, con el nombre de la metrica.
  if (metodo_declarado && !is.function(metodo) &&
      .identificadores_en("metodo", declaracion$propiedades)) {
    .detener(
      "En `instanciar()`, `metodo` es la funci\u00f3n que mide. `",
      declaracion$nombre, "` tiene adem\u00e1s una propiedad `metodo`, y las ",
      "propiedades se fijan al especializar: `especializar(m\u00e9trica, metodo = ",
      "...)`.", call. = FALSE
    )
  }
  if (!is.function(metodo)) {
    .detener("La instancia requiere un `metodo` de medici\u00f3n.", call. = FALSE)
  }
  if (is.null(nombre_instancia)) {
    vinculo <- c(entidad, atributos)
    nombre_instancia <- paste0(
      attr(metrica_especifica, "nombre_especifico", exact = TRUE),
      "@", paste(vinculo, collapse = ".")
    )
  }
  if (!.es_texto_escalar(nombre_instancia)) {
    .detener("`nombre_instancia` debe ser una cadena no vac\u00eda.", call. = FALSE)
  }
  estructura <- list(
    nombre = nombre_instancia,
    nombre_especifico = attr(
      metrica_especifica, "nombre_especifico", exact = TRUE
    ),
    declaracion = declaracion,
    configuracion = attr(metrica_especifica, "configuracion", exact = TRUE),
    entidad = entidad,
    atributos = atributos,
    referencial = referencial,
    metodo = metodo,
    metodo_declarado = metodo_declarado
  )
  class(estructura) <- "metrica_instanciada"
  estructura
}

#' @rdname modelo_calidad
#' @param x Métrica genérica, específica o instanciada.
#' @export
propiedades_metrica <- function(x) {
  clases <- c("metrica_generica", "metrica_especifica", "metrica_instanciada")
  if (!any(vapply(clases, function(clase) inherits(x, clase), logical(1L)))) {
    .detener(
      "`x` debe ser una m\u00e9trica gen\u00e9rica, espec\u00edfica o instanciada.",
      call. = FALSE
    )
  }
  declaracion <- if (inherits(x, "metrica_instanciada")) {
    x$declaracion
  } else {
    .declaracion_metrica(x)
  }
  configuracion <- if (inherits(x, "metrica_instanciada")) {
    x$configuracion
  } else if (inherits(x, "metrica_especifica")) {
    attr(x, "configuracion", exact = TRUE)
  } else {
    list()
  }
  data.frame(
    propiedad = declaracion$propiedades,
    configurada = .identificadores_en(
      declaracion$propiedades, names(configuracion)
    ),
    stringsAsFactors = FALSE
  )
}

# Tres propiedades se usan como PERTENENCIA -`x %in% valores_nulos`-, asi que
# su orden no cambia lo que se mide: `c("", "NA")` y `c("NA", "")` miden lo
# mismo y la guarda de instrumentos repetidos los dejaba pasar, duplicando cada
# celda. Solo esas tres: en `coeficientes`, `inclusivo` y las fechas por fila el
# orden SI importa, y tratarlas como conjunto rechazaria un modelo legitimo. La
# misma regla decide la huella de la definicion de una metrica (`?medir`): por
# eso vive aca y no adentro de la guarda.
.configuracion_como_conjunto <- function(configuracion) {
  for (propiedad in intersect(
    names(configuracion), c("diccionario", "valores", "valores_nulos")
  )) {
    v <- configuracion[[propiedad]]
    if (is.atomic(v) && length(v)) {
      v <- v[!duplicated(v)]
      configuracion[[propiedad]] <- v[.orden_por_bytes(
        .clave_bytes(as.character(v)), method = "radix"
      )]
    }
  }
  configuracion
}

# Un modelo es un CONJUNTO de instrumentos, y la guarda de arriba lo hacia
# cumplir por el nombre: dos instancias del MISMO instrumento pasaban si quien
# llama le ponia otro nombre a una, y la medicion publicaba cada celda dos veces
# sin decirlo. La identidad es lo que se mide y como: la metrica, su
# configuracion, las entidades, los atributos, el referencial y el metodo si se
# declaro. El nombre -de la instancia o de la especializacion- es una etiqueta.
#
# Se compara con `identical()` sobre los objetos y NO sobre su descripcion en
# texto. La descripcion lee iguales dos reglas con el mismo cuerpo y entornos
# distintos -`function(x) x > u` con `u = 1` y con `u = 2`-, y aca eso no seria
# una comparacion laxa sino un rechazo falso de un modelo legitimo.
.rechazar_instrumentos_repetidos <- function(metricas) {
  if (length(metricas) < 2L) return(invisible(NULL))
  clave <- vapply(metricas, function(x) {
    .clave_bytes(paste(
      .clave_bytes(as.character(x$declaracion$nombre)),
      .clave_bytes(paste(x$entidad, collapse = "\r")),
      .clave_bytes(paste(x$atributos, collapse = "\r")),
      sep = "\034"
    ))
  }, character(1L))
  mismo <- function(a, b) {
    identical(.configuracion_como_conjunto(a$configuracion),
              .configuracion_como_conjunto(b$configuracion),
              ignore.srcref = TRUE) &&
      identical(a$referencial, b$referencial) &&
      identical(isTRUE(a$metodo_declarado), isTRUE(b$metodo_declarado)) &&
      (!isTRUE(a$metodo_declarado) ||
         identical(a$metodo, b$metodo, ignore.srcref = TRUE))
  }
  for (indices in .dividir_por_bytes(seq_along(metricas), clave)) {
    if (length(indices) < 2L) next
    for (k in seq_along(indices)[-1L]) {
      for (m in seq_len(k - 1L)) {
        a <- metricas[[indices[[m]]]]
        b <- metricas[[indices[[k]]]]
        if (mismo(a, b)) {
          .detener(
            "`", a$nombre, "` y `", b$nombre, "` son el mismo instrumento: la ",
            "misma m\u00e9trica con la misma configuraci\u00f3n sobre la misma ",
            "entidad y los mismos atributos. Un modelo es un conjunto, y la ",
            "medici\u00f3n publicar\u00eda cada objeto dos veces. Declarar una sola.",
            call. = FALSE
          )
        }
      }
    }
  }
  invisible(NULL)
}

#' @rdname modelo_calidad
#' @export
modelo <- function(..., marco = NULL) {
  metricas <- list(...)
  if (length(metricas) == 1L && is.list(metricas[[1L]]) &&
      !inherits(metricas[[1L]], "metrica_instanciada")) {
    metricas <- metricas[[1L]]
  }
  if (!length(metricas) ||
      !all(vapply(metricas, inherits, logical(1L), "metrica_instanciada"))) {
    .detener("`modelo()` requiere una o m\u00e1s m\u00e9tricas instanciadas.", call. = FALSE)
  }
  nombres <- vapply(metricas, `[[`, character(1L), "nombre")
  if (anyDuplicated(.nombres_para_operar(nombres))) {
    .detener("Los nombres de las m\u00e9tricas instanciadas deben ser \u00fanicos.", call. = FALSE)
  }
  .rechazar_instrumentos_repetidos(metricas)
  if (!is.null(marco)) {
    if (!inherits(marco, "marco_calidad")) {
      .detener("`marco` debe provenir de marco_calidad().", call. = FALSE)
    }
    declaradas <- .clave_par_identificador(
      marco$factores$dimension, marco$factores$factor
    )
    claves <- vapply(metricas, function(x) {
      .clave_par_identificador(
        x$declaracion$dimension, x$declaracion$factor
      )
    }, character(1L))
    fuera <- !.identificadores_en(claves, declaradas)
    if (any(fuera)) {
      .detener(
        "El marco no declara estos pares dimensi\u00f3n-factor: ",
        paste(unique(claves[fuera]), collapse = ", "), ".", call. = FALSE
      )
    }
  }
  names(metricas) <- nombres
  estructura <- list(metricas = metricas, marco = marco)
  class(estructura) <- "modelo_calidad"
  estructura
}

.validar_config_formato <- function(configuracion) {
  permitidas <- c("expresion_regular", "diccionario", "validador")
  desconocidas <- setdiff(names(configuracion), permitidas)
  activas <- intersect(names(configuracion), permitidas)
  activas <- activas[!vapply(configuracion[activas], is.null, logical(1L))]
  if (length(desconocidas) || length(activas) != 1L) {
    .detener(
      "Formato exige exactamente una de `expresion_regular`, `diccionario` o `validador`.",
      call. = FALSE
    )
  }
  if (activas == "expresion_regular" &&
      !.es_texto_escalar(configuracion$expresion_regular)) {
    .detener("`expresion_regular` debe ser una cadena no vac\u00eda.", call. = FALSE)
  }
  if (activas == "diccionario") {
    .validar_dominio_blob(configuracion$diccionario, "diccionario")
  }
  if (activas == "validador" && !is.function(configuracion$validador)) {
    .detener("`validador` debe ser una funci\u00f3n.", call. = FALSE)
  }
  configuracion
}

.validar_config_no_nulo <- function(configuracion) {
  desconocidas <- setdiff(
    names(configuracion), c("valores_nulos", "aplicable", "opcional")
  )
  if (length(desconocidas)) {
    .detener(
      "NoNulo s\u00f3lo acepta `valores_nulos`, `aplicable` y `opcional`.",
      call. = FALSE
    )
  }
  if (!is.null(configuracion$opcional) &&
      (!is.logical(configuracion$opcional) ||
       length(configuracion$opcional) != 1L || is.na(configuracion$opcional))) {
    .detener("`opcional` debe ser TRUE o FALSE.", call. = FALSE)
  }
  if (!is.null(configuracion$aplicable) &&
      !(inherits(configuracion$aplicable, "formula") &&
        length(configuracion$aplicable) == 2L)) {
    .detener(
      "`aplicable` debe ser una f\u00f3rmula de un solo lado, como ",
      "`~ tiene_auto == \"Si\"`.", call. = FALSE
    )
  }
  if (is.null(configuracion$valores_nulos)) {
    return(list(
      valores_nulos = NULL, aplicable = configuracion$aplicable,
      opcional = configuracion$opcional
    ))
  }
  .validar_dominio_blob(configuracion$valores_nulos, "valores_nulos")
  configuracion
}

.validar_config_valores <- function(configuracion) {
  configuracion <- .validar_propiedades_base(configuracion, "valores")
  .validar_dominio_blob(configuracion$valores, "valores")
  configuracion
}

# Un dominio es un vector atomico o una columna BLOB (la clase `blob` o una
# lista de `raw`, un valor por elemento). Un vector `raw` atomico es lo que era:
# un byte por posicion, el dominio de una columna `raw`, y no un BLOB -contra
# una columna BLOB no coincide ningun valor (`.comparar_valores()`)-.
.validar_dominio_blob <- function(x, argumento) {
  if (!is.atomic(x) && !.es_columna_blob(x)) {
    .detener(
      "`", argumento, "` debe ser un vector at\u00f3mico o una columna BLOB.",
      call. = FALSE
    )
  }
  invisible(x)
}

.validar_config_regla <- function(configuracion) {
  configuracion <- .validar_propiedades_base(configuracion, "regla")
  regla <- configuracion$regla
  if (!is.function(regla) &&
      !(inherits(regla, "formula") && length(regla) == 2L)) {
    .detener(
      "`regla` debe ser una funci\u00f3n o una f\u00f3rmula de un solo lado.",
      call. = FALSE
    )
  }
  configuracion
}

.validar_config_inter <- function(configuracion) {
  desconocidas <- setdiff(names(configuracion), "muestra")
  if (length(desconocidas)) {
    .detener("ReglaIntegridadInterEntidad s\u00f3lo acepta `muestra`.", call. = FALSE)
  }
  if (is.null(configuracion$muestra)) {
    configuracion$muestra <- Inf
  }
  .validar_muestra(configuracion$muestra)
  # `muestra` se acepta y no se usa: la cobertura se mide sobre la tabla entera
  # (medido: las mismas cuentas con `muestra = 3` y sin ella). Un argumento que
  # no hace nada y no lo dice es un defecto; hasta que se implemente, avisa.
  if (is.finite(configuracion$muestra)) {
    .avisar(
      "`muestra` no tiene efecto en ReglaIntegridadInterEntidad: la cobertura ",
      "referencial se mide sobre la tabla entera.",
      call. = FALSE
    )
  }
  configuracion
}

.obtener_tabla_modelo <- function(tablas, nombre) {
  indice <- .indice_identificador(nombre, names(tablas))
  if (is.na(indice)) {
    .detener("No se encontr\u00f3 la entidad ligada: ", nombre, ".", call. = FALSE)
  }
  .tabla_base(tablas[[indice]])
}

.obtener_columna_modelo <- function(tabla, nombre, entidad) {
  indice <- .indice_nombre(nombre, names(tabla))
  if (is.na(indice)) {
    .detener(
      "No se encontr\u00f3 el atributo ligado: ", entidad, "$", nombre, ".",
      call. = FALSE
    )
  }
  tabla[[indice]]
}

.validar_vinculo <- function(instancia, n_entidades, n_atributos) {
  if (length(instancia$entidad) != n_entidades ||
      length(instancia$atributos) != n_atributos) {
    .detener(
      "La m\u00e9trica ", instancia$declaracion$nombre, " requiere ",
      n_entidades, if (n_entidades == 1L) " entidad y " else " entidades y ",
      n_atributos, if (n_atributos == 1L) " atributo." else " atributos.",
      call. = FALSE
    )
  }
}

# Pertenencia de numeros por su VALOR, con la misma regla que el camino
# referencial (`.texto_identidad()`): `%in%` pasa un `integer64` por su texto
# ("100000") y un doble por la coercion interna ("1e+05"), asi que el centinela
# `1e5` no se encontraba en una columna `integer64` y NoNulo publicaba como
# presentes las ausencias disfrazadas; y una columna `haven_labelled` igualaba
# `0.1 + 0.2` con `0.3`. Medido.
#
# Entre un logico y un numero, `TRUE` es `1` y `FALSE` es `0`, como `%in%` de R
# base (`.logico_contra_numero()`): una columna `BOOLEAN`/`TINYINT(1)` que el
# controlador lee entera tiene sus `1` en el dominio `TRUE`, como la cuenta el
# motor. Nunca contra texto: `"1"` y `"TRUE"` escritos no son `TRUE`.
.en_conjunto_por_valor <- function(x, conjunto) {
  par <- .logico_contra_numero(x, conjunto)
  .texto_identidad(.valores_relacion(par$x)) %in%
    .texto_identidad(.valores_relacion(par$conjunto))
}

# La regla de la pertenencia por valor entre un logico y un numero, para la
# memoria, los bloques y la traduccion a SQL (`.literal_sql_medicion()`): si
# un lado es logico y el otro es un numero -entero o doble sin clase, o
# `integer64`-, el logico pasa a entero. Un numero con clase propia (`units`,
# `difftime`, una fecha, un factor) tiene su propio `%in%` o `Ops` y no se toca,
# ni el texto. Si no, los dos quedan como vienen.
.logico_contra_numero <- function(x, conjunto) {
  if (.es_logico_pertenencia(conjunto) && .es_numero_pertenencia(x)) {
    conjunto <- as.integer(conjunto)
  } else if (.es_logico_pertenencia(x) && .es_numero_pertenencia(conjunto)) {
    x <- as.integer(x)
  }
  list(x = x, conjunto = conjunto)
}

# Los dos lados que la regla iguala: un logico sin clase y un numero sin clase
# (entero o doble) o `integer64`. Los usa tambien el sello para saber que
# metricas dependen de la regla (`.usa_pertenencia_por_valor()`).
.es_numero_pertenencia <- function(v) {
  inherits(v, "integer64") || (is.numeric(v) && !is.object(v))
}
.es_logico_pertenencia <- function(v) is.logical(v) && !is.object(v)

.salida_metodo <- function(resultado, entidad, atributo, fila, objeto) {
  n <- length(resultado)
  reciclar <- function(x) {
    if (length(x) == 1L) rep(x, n) else x
  }
  .data_frame_simple(
    resultado = resultado,
    entidad = reciclar(entidad),
    atributo = reciclar(atributo),
    fila = reciclar(fila),
    objeto = reciclar(objeto),
    stringsAsFactors = FALSE
  )
}

# Las filas del universo que la METRICA declara con su propiedad `aplicable`. Una
# sola funcion para las dos preguntas que dependen de ese universo: que mide
# `NoNulo` y cuantos objetos habia para medir. Cuando la segunda lo resolvia por
# su cuenta con `nrow()`, `alcance_medidas` publicaba "midio 3 de 4 en el
# universo aplicable" sobre una metrica que midio su universo entero -3 de 3-, y
# el mismo universo declarado por `aplicabilidad` en `medir()` no publicaba nada.
#
# `opcional = TRUE` -la declaracion de `columnas_opcionales` que
# `proponer_modelo()` le pasa a `NoNulo`- recorta ademas a las celdas presentes
# de los atributos: es el universo de completitud que el perfil usa para esa
# columna. Va aca, y no en el metodo, para que las dos
# preguntas sigan contestandose con el mismo universo.
.mascara_aplicable_instancia <- function(tabla, instancia,
                                         entidad = instancia$entidad[[1L]],
                                         mascara = NULL) {
  if (!is.null(mascara)) return(mascara)
  n <- nrow(tabla)
  presentes <- rep(TRUE, n)
  if (isTRUE(instancia$configuracion$opcional)) {
    for (atributo in as.character(unlist(instancia[["atributos"]]))) {
      presentes <- presentes &
        !is.na(.obtener_columna_modelo(tabla, atributo, entidad))
    }
  }
  aplicable <- instancia$configuracion$aplicable
  if (is.null(aplicable)) return(presentes)
  crudo <- eval(aplicable[[2L]], envir = tabla, enclos = environment(aplicable))
  if (!is.logical(crudo)) {
    .detener(
      "`aplicable` debe dar un valor l\u00f3gico y dio ", class(crudo)[[1L]], ".",
      call. = FALSE
    )
  }
  if (length(crudo) == 1L) crudo <- rep(crudo, n)
  if (length(crudo) != n) {
    .detener(
      "`aplicable` dio ", length(crudo),
      if (length(crudo) == 1L) " valor y la entidad `" else " valores y la entidad `",
      entidad, "` tiene ", n, if (n == 1L) " fila." else " filas.", call. = FALSE
    )
  }
  presentes & !is.na(crudo) & crudo
}

.metodo_no_nulo <- function(tablas, instancia) {
  .metodo_especificado(tablas, instancia)
}

.resultado_validador <- function(resultado, n, nombre) {
  if (!is.logical(resultado) || length(resultado) != n || anyNA(resultado)) {
    .detener(
      "El validador de ", nombre,
      " debe devolver un vector l\u00f3gico sin NA de longitud ", n, ".",
      call. = FALSE
    )
  }
  resultado
}

.metodo_formato <- function(tablas, instancia) {
  if (!is.null(instancia$configuracion$diccionario)) {
    return(.metodo_especificado(tablas, instancia))
  }
  .validar_vinculo(instancia, 1L, 1L)
  entidad <- instancia$entidad[[1L]]
  atributo <- instancia$atributos[[1L]]
  tabla <- .obtener_tabla_modelo(tablas, entidad)
  x <- .obtener_columna_modelo(tabla, atributo, entidad)
  config <- instancia$configuracion
  # Una expresion regular describe texto, y un BLOB son bytes: se evaluaba sobre
  # `as.character()` -`<raw>` para toda la clase `blob`, el `deparse` de una
  # lista-, y `^<raw>$` declaraba conforme cualquier BLOB. No se mide.
  if (!is.null(config$expresion_regular)) {
    .rechazar_sobre_blob(
      x, atributo, "Una expresi\u00f3n regular",
      "Declarar un `diccionario` BLOB o un `validador` que lea sus bytes."
    )
  }
  texto <- is.character(x) || is.factor(x)
  if (texto) x <- .texto_analizable(x)$valores
  filas <- which(!is.na(x))
  valores <- x[!is.na(x)]
  if (!is.null(config$expresion_regular)) {
    resultado <- grepl(
      config$expresion_regular, .texto_para_regla(valores), perl = TRUE
    )
  } else {
    resultado <- .resultado_validador(
      config$validador(valores), length(valores), "Formato"
    )
  }
  .salida_metodo(
    resultado, entidad, atributo, filas,
    .pegar_texto0(entidad, "$", atributo, "[", filas, "]")
  )
}

.metodo_valores_posibles <- function(tablas, instancia) {
  .metodo_especificado(tablas, instancia)
}

.metodo_regla_intra <- function(tablas, instancia) {
  if (inherits(instancia$configuracion$regla, "formula")) {
    return(.metodo_especificado(tablas, instancia))
  }
  if (length(instancia$entidad) != 1L || !length(instancia$atributos)) {
    .detener(
      "ReglaIntegridadIntraEntidad requiere una entidad y al menos un atributo.",
      call. = FALSE
    )
  }
  entidad <- instancia$entidad[[1L]]
  tabla <- .obtener_tabla_modelo(tablas, entidad)
  indices_atributos <- .indice_nombre(instancia$atributos, names(tabla))
  faltantes <- instancia$atributos[is.na(indices_atributos)]
  if (length(faltantes)) {
    .detener("No se encontraron atributos ligados: ", paste(faltantes, collapse = ", "), ".",
         call. = FALSE)
  }
  datos_regla <- .seleccionar_columnas(tabla, instancia$atributos)
  resultado <- .resultado_validador(
    instancia$configuracion$regla(datos_regla), nrow(tabla),
    "ReglaIntegridadIntraEntidad"
  )
  filas <- seq_len(nrow(tabla))
  .salida_metodo(
    resultado, entidad, NA_character_, filas,
    paste0(entidad, "[", filas, ",]")
  )
}

.metodo_regla_inter <- function(tablas, instancia) {
  .metodo_especificado(tablas, instancia)
}

.metodo_error_estandar <- function(tablas, instancia) {
  .validar_vinculo(instancia, 1L, 1L)
  entidad <- instancia$entidad[[1L]]
  atributo <- instancia$atributos[[1L]]
  tabla <- .obtener_tabla_modelo(tablas, entidad)
  x <- .obtener_columna_modelo(tabla, atributo, entidad)
  if (!is.numeric(x) || inherits(x, c("Date", "POSIXt"))) {
    .detener("ErrorEstandar requiere un atributo num\u00e9rico.", call. = FALSE)
  }
  # Un valor infinito no se descarta en silencio: `sd()` de lo que queda es la
  # dispersion de otra columna, y Escala, sobre la misma columna y en la misma
  # corrida, ya se declaraba no medible por lo mismo. Medido: se
  # publicaba 0,7071 -la de 1 y 2- sobre 1, 2 e `Inf`.
  valores <- x[!is.na(x)]
  if (any(!is.finite(valores))) {
    .detener("ErrorEstandar no puede medir valores no finitos.", call. = FALSE)
  }
  if (length(valores) < 2L) {
    .detener("ErrorEstandar requiere al menos dos valores num\u00e9ricos v\u00e1lidos.",
         call. = FALSE)
  }
  resultado <- stats::sd(valores)
  .salida_metodo(
    resultado, entidad, atributo, NA_integer_,
    .pegar_texto0(entidad, "$", atributo)
  )
}

#' @rdname modelo_calidad
#' @export
metricas_nucleo <- function() {
  c(list(
    NoNulo = metrica(
      "NoNulo", "Indica si una instancia de atributo no es nula.",
      "instanciaAtributo", "booleano",
      propiedades = c("valores_nulos", "aplicable", "opcional"),
      dimension = "Completitud", factor = "Densidad", metodo = .metodo_no_nulo,
      validar_propiedades = .validar_config_no_nulo,
      orientacion = "conformidad"
    ),
    Formato = metrica(
      "Formato", "Indica si un valor cumple un formato o diccionario.",
      "instanciaAtributo", "booleano",
      propiedades = c("expresion_regular", "diccionario", "validador"),
      dimension = "Exactitud", factor = "Correctitud sint\u00e1ctica",
      metodo = .metodo_formato,
      validar_propiedades = .validar_config_formato,
      orientacion = "conformidad"
    ),
    ValoresPosiblesPorExtension = metrica(
      "ValoresPosiblesPorExtension",
      "Indica si un valor pertenece al dominio enumerado.",
      "instanciaAtributo", "booleano", propiedades = "valores",
      dimension = "Consistencia", factor = "Integridad de dominio",
      metodo = .metodo_valores_posibles,
      validar_propiedades = .validar_config_valores,
      orientacion = "conformidad"
    ),
    ReglaIntegridadIntraEntidad = metrica(
      "ReglaIntegridadIntraEntidad",
      "Indica si una instancia de entidad cumple una regla interna.",
      "instanciaEntidad", "booleano", propiedades = "regla",
      dimension = "Consistencia", factor = "Integridad intra-entidad",
      metodo = .metodo_regla_intra,
      validar_propiedades = .validar_config_regla,
      orientacion = "conformidad"
    ),
    ReglaIntegridadInterEntidad = metrica(
      "ReglaIntegridadInterEntidad",
      "Mide la cobertura de una clave for\u00e1nea respecto de su referencia.",
      "entidad", "real", propiedades = "muestra",
      dimension = "Consistencia", factor = "Integridad inter-entidad",
      metodo = .metodo_regla_inter,
      validar_propiedades = .validar_config_inter,
      orientacion = "conformidad"
    ),
    ErrorEstandar = metrica(
      "ErrorEstandar",
      "Mide la desviaci\u00f3n est\u00e1ndar muestral del atributo.",
      "atributo", "numero_real", dimension = "Exactitud", factor = "Precisi\u00f3n",
      metodo = .metodo_error_estandar, orientacion = "no_aplica"
    )
  ), .metricas_adicionales())
}

.normalizar_tablas_modelo <- function(datos, modelo) {
  if (inherits(datos, "data.frame")) {
    entidades <- unique(unlist(lapply(
      modelo$metricas, `[[`, "entidad"
    ), use.names = FALSE))
    if (length(entidades) != 1L) {
      .detener(
        "Para un modelo con varias entidades, `datos` debe ser una lista con nombre.",
        call. = FALSE
      )
    }
    return(stats::setNames(
      list(.normalizar_columnas_texto(datos)), entidades
    ))
  }
  if (!is.list(datos) || is.null(names(datos)) || any(!nzchar(names(datos))) ||
      anyDuplicated(.nombres_para_operar(names(datos))) ||
      !all(vapply(datos, inherits, logical(1L), "data.frame"))) {
    .detener(
      "`datos` debe ser un data.frame o una lista con nombre de data frames.",
      call. = FALSE
    )
  }
  # La rama de un solo data frame exige, arriba, que el modelo tenga una sola
  # entidad. La de lista comprobaba la forma -nombrada, sin repetidos, todo data
  # frames- pero no que estuvieran las entidades que el modelo necesita, asi que
  # el faltante aparecia mucho despues, al ligar cada metrica.
  #
  # Y aparecia **de a una**: con tres entidades ausentes el mensaje nombraba la
  # primera, el usuario la agregaba, y volvia a chocar con la siguiente. Tres
  # vueltas para un mismo problema. Nombrarlas todas de una convierte eso en una.
  #
  # No es igualdad exacta a proposito: una tabla que el modelo no pide se ignora
  # y eso es legitimo -medido: cuatro metricas siguen dando cuatro medidas con
  # una tabla extra presente-. Exigir igualdad seria apagar un uso valido.
  requeridas <- unique(unlist(
    lapply(modelo$metricas, `[[`, "entidad"), use.names = FALSE
  ))
  faltantes <- .identificadores_setdiff(requeridas, names(datos))
  if (length(faltantes)) {
    .detener(
      "Faltan tablas para las entidades del modelo: ",
      paste(faltantes, collapse = ", "),
      ". `datos` tiene: ",
      if (length(names(datos))) paste(names(datos), collapse = ", ") else "ninguna",
      ".",
      call. = FALSE
    )
  }
  lapply(datos, .normalizar_columnas_texto)
}

# Un atributo publicado es una columna recibida, o varias unidas con `+` -la forma
# de `CorrectitudSemDebil`-. Como un nombre de columna puede LLEVAR un `+`, partir
# por cada `+` y exigir que cada pedazo sea columna rechazaba `a+b+c` con una
# columna que se llama `a+b`. Se busca si el valor se puede cortar en tramos
# consecutivos que sean, cada uno, una columna.
.atributo_de_columnas <- function(valor, columnas) {
  if (!is.na(.indice_nombre(valor, columnas))) return(TRUE)
  # El centinela conserva los pedazos vacios del final, que `strsplit()` tira.
  partes <- strsplit(paste0(valor, "\001"), "+", fixed = TRUE)[[1L]]
  partes[[length(partes)]] <- sub("\001$", "", partes[[length(partes)]])
  k <- length(partes)
  if (k < 2L) return(FALSE)
  alcanzable <- c(TRUE, rep(FALSE, k))
  for (fin in seq_len(k)) {
    for (inicio in seq_len(fin)) {
      if (alcanzable[[inicio]] && !is.na(.indice_nombre(
        paste(partes[inicio:fin], collapse = "+"), columnas
      ))) {
        alcanzable[[fin + 1L]] <- TRUE
        break
      }
    }
  }
  alcanzable[[k + 1L]]
}

# Todo metodo -del paquete o del usuario- escribe `fila` como posicion en la
# tabla que RECIBIO, y `medir()` la traduce a la tabla original. Antes los del
# paquete se daban por traducidos, y solo cuatro de once lo estaban: con
# `aplicabilidad`, ocho metricas publicaban la fila del recorte -"t$x[3]" donde
# habian medido la 6- y el plan de desenlaces mandaba suprimir otra celda.
# Medido.
.metodo_del_paquete <- function(metodo) {
  is.function(metodo) &&
    identical(topenv(environment(metodo)), asNamespace("lupa"))
}

# Une las salidas crudas de las metricas sin materializar una tabla completa por
# instancia. Las cinco columnas crudas se conservan hasta conocer el total de
# filas; las columnas repetidas de la medicion se crean una sola vez y las
# columnas crudas se concatenan directamente en su destino final. Asi la salida
# intermedia no duplica metadatos ni queda viva mientras `rbind()` copia todo.
.unir_salidas_medicion <- function(salidas, instancias, id_medicion, fecha) {
  cantidades <- vapply(salidas, nrow, integer(1L))
  total <- sum(cantidades)
  concatenar <- function(nombre, convertir) {
    piezas <- lapply(salidas, function(salida) convertir(salida[[nombre]]))
    unido <- if (length(piezas)) {
      do.call(c, unname(piezas))
    } else {
      convertir(character())
    }
    piezas <- NULL
    # Cada columna ya quedo en la salida final. Soltarla de las salidas crudas
    # evita que la misma columna siga viva durante la construccion de las otras.
    for (i in seq_along(salidas)) salidas[[i]][[nombre]] <- NULL
    unido
  }
  repetir_instancia <- function(obtener) {
    unlist(lapply(seq_along(instancias), function(i) {
      rep(obtener(instancias[[i]]), cantidades[[i]])
    }), use.names = FALSE)
  }
  resultado <- .data_frame_simple(
    id_medicion = rep(id_medicion, total),
    fecha = rep(fecha, total),
    metrica = repetir_instancia(function(x) x$declaracion$nombre),
    metrica_especifica = repetir_instancia(function(x) x$nombre_especifico),
    metrica_instanciada = repetir_instancia(function(x) x$nombre),
    dimension = repetir_instancia(function(x) x$declaracion$dimension),
    factor = repetir_instancia(function(x) x$declaracion$factor),
    orientacion = repetir_instancia(function(x) x$declaracion$orientacion),
    granularidad = repetir_instancia(function(x) x$declaracion$granularidad),
    tipo_resultado = repetir_instancia(function(x) x$declaracion$tipo_resultado),
    entidad = concatenar("entidad", as.character),
    atributo = concatenar("atributo", as.character),
    fila = concatenar("fila", as.integer),
    objeto_medible = concatenar("objeto", as.character),
    resultado = concatenar("resultado", as.numeric),
    agregacion = rep(NA_character_, total),
    stringsAsFactors = FALSE
  )
  rownames(resultado) <- NULL
  resultado
}

# Con `aplicabilidad`, `medir()` le pasa al metodo la tabla RECORTADA, y un metodo
# del usuario que escribe `fila` con `which()` publicaba posiciones del recorte:
# la medicion decia fila 6 cuando habia medido la 9. Se traducen a la tabla del
# usuario con los indices que el recorte dejo anotados.
# Una metrica que declara su universo con `aplicable` mide solo ese universo: es
# lo que hacen los metodos del paquete, y es lo que `alcance_medidas` afirma al
# contar "midio 4 de 5 en el universo aplicable". Un metodo propio que medía
# tambien filas de afuera publicaba esas medidas, las metia en el agregado y el
# alcance las contaba como de adentro: medido, "4 de 5" cuando
# adentro se habian medido 3. Es una salida que no cumple el contrato, igual que
# una `fila` que no existe, y deja la metrica `no_medible` con el motivo. Se
# verifica en la tabla que RECIBIO el metodo, antes de traducir las posiciones a
# la original; las que caen fuera de esa tabla las rechaza la traduccion.
.verificar_filas_aplicables <- function(salida, tablas, instancia) {
  if (is.null(instancia$configuracion$aplicable) &&
      !isTRUE(instancia$configuracion$opcional)) {
    return(invisible(NULL))
  }
  granularidad <- as.character(instancia$declaracion$granularidad)[1L]
  if (!granularidad %in% c("instanciaAtributo", "instanciaEntidad")) {
    return(invisible(NULL))
  }
  entidad <- instancia$entidad[[1L]]
  indice <- .indice_identificador(entidad, names(tablas))
  if (is.na(indice) || !inherits(tablas[[indice]], "data.frame")) {
    return(invisible(NULL))
  }
  dentro <- tryCatch(
    .mascara_aplicable_instancia(tablas[[indice]], instancia, entidad),
    error = function(e) NULL
  )
  if (is.null(dentro) || all(dentro)) return(invisible(NULL))
  fila <- salida$fila
  propias <- .identificadores_en(as.character(salida$entidad), entidad) &
    !is.na(fila) & fila >= 1 & fila <= length(dentro)
  fuera <- .sort_por_bytes(unique(fila[propias][!dentro[fila[propias]]]))
  if (length(fuera)) {
    # Se citan en la tabla del usuario, que es como se publican las demas.
    originales <- attr(tablas[[indice]], "lupa_indices_fila_originales",
                       exact = TRUE)
    if (length(originales)) fuera <- originales[fuera]
    .detener(
      "El m\u00e9todo de ", instancia$nombre, " devolvi\u00f3 medidas de ",
      length(fuera), if (length(fuera) == 1L) " fila" else " filas",
      " fuera del universo que la m\u00e9trica declara con `aplicable` -",
      "`fila` ", paste(utils::head(fuera, 5L), collapse = ", "),
      if (length(fuera) > 5L) ", ..." else "",
      "-. Una m\u00e9trica con `aplicable` mide s\u00f3lo ese universo.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

.filas_a_la_tabla_original <- function(salida, tablas, instancia,
                                       reetiquetar = FALSE) {
  for (entidad in unique(as.character(salida$entidad))) {
    indice <- .indice_identificador(entidad, names(tablas))
    if (is.na(indice)) next
    originales <- attr(tablas[[indice]], "lupa_indices_fila_originales",
                       exact = TRUE)
    if (is.null(originales)) next
    filas <- which(as.character(salida$entidad) == entidad & !is.na(salida$fila))
    if (any(salida$fila[filas] > length(originales))) {
      .detener(
        "El m\u00e9todo de ", instancia$nombre, " devolvi\u00f3 una `fila` mayor que ",
        "las ", length(originales),
        if (length(originales) == 1L) " fila que recibi\u00f3 de `" else " filas que recibi\u00f3 de `", entidad,
        "`: `fila` es la posici\u00f3n en la tabla que recibe el m\u00e9todo.",
        call. = FALSE
      )
    }
    locales <- salida$fila[filas]
    salida$fila[filas] <- originales[locales]
    # La etiqueta de un metodo del paquete lleva la fila -`t$x[3]`, `t[3,]`,
    # `t[3,legajo]`- y se reescribe con la original. La de un metodo propio es
    # texto de su autor y no se toca.
    if (reetiquetar && length(filas)) {
      objeto <- as.character(salida$objeto[filas])
      atributo <- as.character(salida$atributo[filas])
      nombre <- as.character(salida$entidad[filas])
      hecho <- rep(FALSE, length(filas))
      prefijos <- list(
        ifelse(is.na(atributo), NA_character_, .pegar_texto0(nombre, "$", atributo, "[")),
        .pegar_texto0(nombre, "[")
      )
      for (prefijo in prefijos) {
        cabeza <- paste0(prefijo, locales)
        resto <- substring(objeto, nchar(cabeza) + 1L)
        cambiar <- !hecho & !is.na(prefijo) & !is.na(objeto) &
          startsWith(objeto, cabeza) & !grepl("^[0-9]", resto)
        cambiar[is.na(cambiar)] <- FALSE
        objeto[cambiar] <- paste0(
          prefijo[cambiar], originales[locales[cambiar]], resto[cambiar]
        )
        hecho <- hecho | cambiar
      }
      salida$objeto[filas] <- objeto
    }
  }
  salida
}

# La etiqueta `objeto` de un metodo PROPIO es texto que escribe su autor, y
# `medir()` la publicaba tal cual: un metodo que citaba el documento de la fila
# que reviso lo publicaba en la medicion, el historico y el informe, aunque la
# columna estuviera declarada personal. Barrerla contra los valores protegidos
# no escala -millones de valores por millones de etiquetas-, asi que con la
# proteccion activa y alguna columna personal en las tablas recibidas se
# reemplaza por la etiqueta canonica del paquete, que nunca lleva un valor. Los
# metodos del paquete no escriben valores en `objeto`, y los referenciales ya
# tienen su propia proteccion.
.objeto_canonico <- function(salida) {
  entidad <- as.character(salida$entidad)
  atributo <- as.character(salida$atributo)
  fila <- salida$fila
  con_atributo <- !is.na(atributo) & nzchar(atributo)
  ifelse(
    !is.na(fila),
    ifelse(con_atributo, .pegar_texto0(entidad, "$", atributo, "[", fila, "]"),
           .pegar_texto0(entidad, "[", fila, ",]")),
    ifelse(con_atributo, .pegar_texto0(entidad, "$", atributo), entidad)
  )
}

.tablas_con_columnas_personales <- function(tablas, declaradas, validadores) {
  any(vapply(tablas, function(tabla) {
    if (!inherits(tabla, "data.frame") || !nrow(tabla)) return(FALSE)
    length(tryCatch(
      .columnas_personales_rapidas(
        tabla, declaradas = declaradas, validadores = validadores
      ),
      error = function(e) character()
    )) > 0L
  }, logical(1L)))
}

# El motivo de `no_medible` trae el mensaje del METODO, que puede incluir un valor
# de la tabla -`stop(sprintf("valor invalido: %s", x))` es practica comun-. Ese
# mensaje no se queda en la consola de quien corre: es un dato publicado
# -atributo, impresion, historico, informe- y tiene que pasar por
# la misma proteccion que todo lo demas.
.proteger_motivo_no_medible <- function(motivo, tablas, declaradas, validadores) {
  valores <- character()
  for (tabla in tablas) {
    if (!inherits(tabla, "data.frame") || !nrow(tabla)) next
    personales <- tryCatch(
      .columnas_personales_rapidas(
        tabla, declaradas = declaradas, validadores = validadores
      ),
      error = function(e) character()
    )
    indices <- .indice_nombre(personales, names(tabla))
    for (i in indices[!is.na(indices)]) {
      valores <- c(valores, unique(as.character(tabla[[i]])))
    }
  }
  identificantes <- .valores_identificantes(valores)
  if (!length(identificantes)) return(motivo)
  .proteger_textos_salida(motivo, identificantes)
}

.validar_salida_medicion <- function(salida, instancia, tablas = NULL) {
  requeridas <- c("resultado", "entidad", "atributo", "fila", "objeto")
  if (!inherits(salida, "data.frame") || !all(requeridas %in% names(salida))) {
    .detener(
      "El m\u00e9todo de ", instancia$nombre,
      " debe devolver un data frame con: ", paste(requeridas, collapse = ", "), ".",
      call. = FALSE
    )
  }
  salida <- .tabla_base(salida)
  resultado <- salida$resultado
  tipo <- instancia$declaracion$tipo_resultado
  if (tipo == "booleano" &&
      (!is.logical(resultado) || anyNA(resultado))) {
    .detener("Una m\u00e9trica booleana debe devolver l\u00f3gicos sin NA.", call. = FALSE)
  }
  if (tipo == "real" &&
      (!is.numeric(resultado) || anyNA(resultado) ||
       any(!is.finite(resultado)) || any(resultado < 0 | resultado > 1))) {
    .detener("Una m\u00e9trica real debe devolver valores finitos en [0, 1].",
         call. = FALSE)
  }
  if (tipo == "numero_real" &&
      (!is.numeric(resultado) || anyNA(resultado) ||
       any(!is.finite(resultado)))) {
      .detener("Una m\u00e9trica numero_real debe devolver n\u00fameros finitos.",
         call. = FALSE)
  }
  if (tipo == "entero" &&
      (!is.numeric(resultado) || anyNA(resultado) ||
       any(!is.finite(resultado)) || any(resultado < 0) ||
       any(resultado != floor(resultado)))) {
    .detener("Una m\u00e9trica entera debe devolver enteros no negativos.",
         call. = FALSE)
  }
  if (tipo == "duracion" &&
      (!is.numeric(resultado) || anyNA(resultado) ||
       any(!is.finite(resultado)) || any(resultado < 0))) {
    .detener("Una m\u00e9trica de duraci\u00f3n debe devolver valores finitos no negativos.",
         call. = FALSE)
  }
  # La parte SEMANTICA del contrato de `metodo` (`?modelo_calidad`), que hasta
  # aca solo se declaraba: un metodo que devolvia dos filas por celda publicaba
  # seis medidas para tres celdas, y `agregar(, "ratio")` daba 0,5 donde la
  # respuesta es 0,667, sin ninguna senal. Se hacen cumplir las cuatro clausulas,
  # y un recorrido de la suite -650 llamadas, 44 metricas- mostro que ningun
  # metodo del paquete viola ninguna: la entidad es una de las ligadas, el
  # atributo es una columna de lo que recibio, una medida por celda o por fila
  # dice que fila mide, y hay una sola observacion por objeto.
  if (nrow(salida)) {
    # `fila` es una POSICION: un entero desde 1, o NA donde la medida no es de una
    # fila. Se verifica antes de que `medir()` la convierta con `as.integer()`: un
    # factor pasaba y se publicaban sus CODIGOS -el metodo decia 10, 20, 30 y la
    # medicion 1, 2, 3- y un texto no numerico pasaba y salia NA, la clausula
    # exacta que esta funcion dice hacer cumplir.
    fila <- salida$fila
    fila_valida <- (is.numeric(fila) && !is.factor(fila)) ||
      (is.logical(fila) && all(is.na(fila)))
    if (!fila_valida) {
      .detener(
        "El m\u00e9todo de ", instancia$nombre, " devolvi\u00f3 `fila` de clase `",
        class(fila)[[1L]], "`: tiene que ser la posici\u00f3n entera de la fila.",
        call. = FALSE
      )
    }
    presentes <- fila[!is.na(fila)]
    if (length(presentes) &&
        (any(!is.finite(presentes)) || any(presentes < 1) ||
         any(presentes != floor(presentes)))) {
      .detener(
        "El m\u00e9todo de ", instancia$nombre, " devolvi\u00f3 una `fila` que no ",
        "es una posici\u00f3n entera desde 1.", call. = FALSE
      )
    }
    # Y la posicion tiene que EXISTIR. Sin tope, `fila = 99` sobre cuatro filas se
    # publicaba como medida -y viajaba al historico- cuando no habia recorte, y
    # `fila = 3e9` pasaba y `as.integer()` la volvia NA despues de esta guarda. El
    # tope es la tabla original: los metodos del paquete escriben posiciones
    # originales aun sobre una tabla recortada; los propios se verifican contra el
    # recorte al traducirlos.
    if (!is.null(tablas) && length(presentes)) {
      for (entidad in unique(as.character(salida$entidad))) {
        indice <- .indice_identificador(entidad, names(tablas))
        if (is.na(indice) || !inherits(tablas[[indice]], "data.frame")) next
        originales <- attr(tablas[[indice]], "lupa_indices_fila_originales",
                           exact = TRUE)
        tope <- if (length(originales)) max(originales) else nrow(tablas[[indice]])
        filas_entidad <- fila[as.character(salida$entidad) == entidad]
        if (any(filas_entidad[!is.na(filas_entidad)] > tope)) {
          .detener(
            "El m\u00e9todo de ", instancia$nombre, " devolvi\u00f3 una `fila` mayor ",
            "que las ", tope, if (tope == 1L) " fila de `" else " filas de `", entidad,
            "`: la posici\u00f3n no existe.",
            call. = FALSE
          )
        }
      }
    }
    entidades <- as.character(salida$entidad)
    ajenas <- is.na(entidades) | !.identificadores_en(entidades, instancia$entidad)
    if (any(ajenas)) {
      .detener(
        "El m\u00e9todo de ", instancia$nombre, " devolvi\u00f3 medidas de una ",
        "entidad que no est\u00e1 ligada a la instancia: `",
        entidades[ajenas][[1L]], "`.", call. = FALSE
      )
    }
    granularidad <- as.character(instancia$declaracion$granularidad)[1L]
    if (granularidad %in% c("instanciaAtributo", "instanciaEntidad") &&
        anyNA(salida$fila)) {
      .detener(
        "El m\u00e9todo de ", instancia$nombre, " devolvi\u00f3 medidas por ",
        if (identical(granularidad, "instanciaAtributo")) "celda" else "fila",
        " sin `fila`: cada una tiene que decir qu\u00e9 fila mide.",
        call. = FALSE
      )
    }
    # La cuarta clausula, el atributo. NO se compara contra `instancia$atributos`:
    # las metricas de vigencia publican con razon la columna del contrato, que no
    # esta ligada, y `CorrectitudSemDebil` publica `dni+nombre`. Se compara contra
    # las COLUMNAS de las tablas que recibio el metodo, que es la pregunta que el
    # contrato hace -"nombre de la columna"-: el metodo no puede haber medido una
    # columna que no le llego. El valor entero se busca primero, porque un nombre
    # de columna puede llevar un `+`.
    if (!is.null(tablas)) {
      columnas <- unlist(lapply(tablas, names), use.names = FALSE)
      atributos <- unique(as.character(salida$atributo))
      atributos <- atributos[!is.na(atributos)]
      ajenos <- atributos[!vapply(atributos, .atributo_de_columnas, logical(1L),
                                  columnas = columnas)]
      if (length(ajenos)) {
        .detener(
          "El m\u00e9todo de ", instancia$nombre, " devolvi\u00f3 medidas de un ",
          "atributo que no es una columna de las tablas que recibi\u00f3: `",
          ajenos[[1L]], "`.", call. = FALSE
        )
      }
    }
    # Cada componente lleva delante su LARGO en bytes, y asi la union no es
    # ambigua aunque un nombre traiga el separador: con `\034` dentro de un nombre
    # -`a` + `b\034c` contra `a\034b` + `c`- dos objetos distintos daban la misma
    # clave y una salida legitima se rechazaba como repetida.
    componente <- function(x) {
      x <- .clave_bytes(as.character(x))
      paste0(nchar(x, type = "bytes"), ":", x)
    }
    clave <- paste(
      componente(entidades), componente(salida$atributo),
      componente(salida$fila), componente(salida$objeto), sep = "\034"
    )
    if (anyDuplicated(clave)) {
      .detener(
        "El m\u00e9todo de ", instancia$nombre, " devolvi\u00f3 m\u00e1s de una ",
        "observaci\u00f3n para el mismo objeto medido (`",
        as.character(salida$objeto)[duplicated(clave)][[1L]], "`). El contrato ",
        "pide exactamente una por objeto: repetida, pesa doble en todo agregado.",
        call. = FALSE
      )
    }
  }
  salida_validada <- .seleccionar_columnas(salida, requeridas)
  attr(salida_validada, "alcance") <- attr(salida, "alcance", exact = TRUE)
  salida_validada
}

# El aviso de `medir()` sobre las metricas cuyo metodo fallo, en un solo lugar:
# `analizar()` mide metrica por metrica para no materializar el detalle entero, y
# tiene que emitir el MISMO aviso, una sola vez, sobre el modelo completo.
.avisar_no_medibles <- function(cobertura, n_metricas) {
  if (!inherits(cobertura, "data.frame") || !nrow(cobertura)) {
    return(invisible(NULL))
  }
  fallidas <- !is.na(cobertura$estado) & cobertura$estado == "no_medible"
  if (!any(fallidas)) return(invisible(NULL))
  n <- sum(fallidas)
  # "porque su metodo fallo" solo de las que fallaron: una que el motor no mide
  # o cuyo referencial vive en otra parte no tiene un metodo que fallara.
  por_metodo <- sum(!.no_medible_por_limite(cobertura[fallidas, , drop = FALSE]))
  # "las demas siguieron" solo si HAY otras: con una metrica sola la frase
  # afirmaria algo que no paso.
  otras <- n_metricas > n
  # Con su clase: quien mide por partes calla el de cada parte y avisa una vez
  # por todas; reconocerlo por su texto dejaba pasar el que no dice "fallo".
  aviso <- simpleWarning(.mensaje_condicion(
    n,
    if (n == 1L) " m\u00e9trica no se midi\u00f3" else " m\u00e9tricas no se midieron",
    if (por_metodo == n) {
      " porque su m\u00e9todo fall\u00f3"
    } else if (por_metodo) {
      paste0(" (", por_metodo, " porque su m\u00e9todo fall\u00f3)")
    } else "",
    if (otras) "; la corrida sigui\u00f3 con las dem\u00e1s del modelo" else "",
    ". ",
    paste(.frases_no_medibles(cobertura$motivo[fallidas]), collapse = " "),
    " El detalle est\u00e1 en `attr(medicion, \"cobertura_metricas\")`."
  ))
  class(aviso) <- c("lupa_aviso_no_medibles", class(aviso))
  .avisar(aviso)
  invisible(NULL)
}

# Las no medibles por un limite de donde estan los datos y no por su metodo: la
# base no la mide (`.no_medible_dbi(en_base = TRUE)`: no se traduce, la guarda
# del pliegue la aparta, el motor dio error) o el referencial vive en una tabla
# del motor que `medir()` no copia (`.abstencion_referencial_motor()`). Se
# reconocen por el comienzo con que esas dos funciones escriben su motivo.
.no_medible_por_limite <- function(cobertura) {
  motivo <- as.character(cobertura$motivo)
  en_base <- startsWith(motivo, paste0(
    "La m\u00e9trica `", as.character(cobertura$metrica_instanciada),
    "` no se midi\u00f3 en la base"
  ))
  en_motor <- startsWith(motivo, "El referencial `") &
    grepl("` del motor y no se copia a R.", motivo, fixed = TRUE, useBytes = TRUE)
  en_base %in% TRUE | en_motor %in% TRUE
}

# Los motivos del aviso: una vez cada uno -el de un referencial del motor es el
# mismo para todas sus metricas- y cada uno con su punto, aunque el mensaje de un
# metodo no lo traiga. El punto va antes de quitar los repetidos: `x` y `x.`
# son el mismo motivo.
.frases_no_medibles <- function(motivos) {
  motivos <- as.character(motivos)
  motivos <- motivos[!is.na(motivos)]
  sin_punto <- !grepl("[.!?][[:space:]]*$", motivos, useBytes = TRUE)
  motivos[sin_punto] <- paste0(motivos[sin_punto], ".")
  motivos[!duplicated(.clave_bytes(motivos))]
}

# Una metrica que necesita un campo del contrato y no lo tiene SE ABSTIENE. La
# documentacion lo promete con esas palabras -"cada metrica valida los campos que
# necesita y se abstiene si faltan"- y las cuatro metricas ligadas a `vigencia()`
# llamaban `stop()`: `medir()` abortaba entero y no devolvia nada, ni filas, ni
# ceros, ni cobertura. Medido sobre un modelo de dos metricas -una de frescura sin
# su campo y `NoNulo`-, la corrida moria y la segunda tampoco se medía.
#
# Abstenerse es devolver cero filas CON su motivo: `medir()` ya sabe convertir una
# salida vacia en una fila de `cobertura_metricas`, y esto le agrega la razon
# exacta en vez del motivo genérico.
.abstener_metodo <- function(instancia, motivo, como_resolverlo,
                             estado = "contrato_incompleto") {
  tipo <- as.character(instancia$declaracion$tipo_resultado)[1L]
  vacio <- if (identical(tipo, "booleano")) logical(0) else numeric(0)
  salida <- data.frame(
    resultado = vacio, entidad = character(), atributo = character(),
    fila = integer(), objeto = character(), stringsAsFactors = FALSE
  )
  # El estado viaja con la abstencion porque no todas son la misma afirmacion:
  # `contrato_incompleto` dice que al contrato de la metrica le falta un campo, y
  # `no_medible` que el contrato esta completo y son los DATOS los que no admiten
  # la metrica. Publicar `contrato_incompleto` para el segundo caso habria sido
  # falso.
  attr(salida, "abstencion") <- list(
    motivo = motivo, como_resolverlo = como_resolverlo, estado = estado
  )
  salida
}

.cobertura_metrica_abstenida <- function(instancia, id_medicion, fecha,
                                         abstencion) {
  data.frame(
    id_medicion = as.character(id_medicion), fecha = as.POSIXct(fecha),
    metrica = instancia$declaracion$nombre,
    metrica_especifica = instancia$nombre_especifico,
    metrica_instanciada = instancia$nombre,
    entidad = paste(instancia$entidad, collapse = "+"),
    atributo = paste(instancia$atributos, collapse = "+"),
    estado = if (is.null(abstencion$estado)) {
      "contrato_incompleto"
    } else {
      as.character(abstencion$estado)
    },
    motivo = as.character(abstencion$motivo),
    como_resolverlo = as.character(abstencion$como_resolverlo),
    stringsAsFactors = FALSE
  )
}

.filas_originales_entidad <- function(tablas, entidad) {
  if (is.null(tablas)) return(0L)
  indice <- .indice_identificador(entidad, names(tablas))
  if (is.na(indice) || !inherits(tablas[[indice]], "data.frame")) return(0L)
  nrow(tablas[[indice]])
}

.cobertura_metrica_desde_conteos <- function(instancia, id_medicion, fecha,
                                             conteos) {
  entidad <- instancia$entidad[[1L]]
  nombre <- instancia$nombre
  sujeto <- paste0("la m\u00e9trica `", nombre, "`")
  sin_medidas <- FALSE
  if (!is.null(conteos$entidad_dependiente_vacia)) {
    motivo <- paste0(
      sujeto, " no se pudo medir: la entidad dependiente `",
      conteos$entidad_dependiente_vacia, "` tiene cero filas. No hay nada que medir;",
      " no es un alcance vac\u00edo."
    )
  } else if (isTRUE(conteos$entidad_presente) && conteos$n_recortada == 0 &&
             conteos$n_original > 0) {
    motivo <- paste0(
      sujeto, " no se pudo medir: el universo aplicable de la entidad `", entidad,
      "` qued\u00f3 vac\u00edo -ninguna de sus ", conteos$n_original,
      if (conteos$n_original == 1) {
        " fila cumple la regla de `aplicabilidad`-. No hay nada que medir; no es "
      } else " filas cumplen la regla de `aplicabilidad`-. No hay nada que medir; no es ",
      "un fallo, es un alcance vac\u00edo."
    )
  } else if (!isTRUE(conteos$entidad_presente) || conteos$n_recortada == 0) {
    motivo <- paste0(
      sujeto, " no se pudo medir: la entidad `", entidad,
      "` tiene cero filas. No hay nada que medir; no es un fallo, es un",
      " alcance vac\u00edo."
    )
  } else if (!is.null(instancia$configuracion$aplicable) &&
             isTRUE(conteos$aplicable_vacio)) {
    motivo <- paste0(
      sujeto, " no se pudo medir: el universo que la m\u00e9trica declara con ",
      "`aplicable` qued\u00f3 vac\u00edo -ninguna de las ", conteos$n_recortada,
      if (conteos$n_recortada == 1) {
        " fila lo cumple-. No hay nada que medir; no es un fallo, es un alcance "
      } else " filas lo cumplen-. No hay nada que medir; no es un fallo, es un alcance ",
      "vac\u00edo."
    )
  } else if (length(instancia$atributos) && isTRUE(conteos$sin_valores_atributos)) {
    motivo <- paste0(
      sujeto, " no se pudo medir: los atributos ligados quedaron sin valores",
      " no nulos en el universo aplicable. No hay nada que medir; no es un",
      " fallo, es un alcance vac\u00edo."
    )
  } else {
    sin_medidas <- TRUE
    motivo <- paste0(
      sujeto, " no se pudo medir: su m\u00e9todo no devolvi\u00f3 ninguna medida",
      " para el universo recibido."
    )
  }
  if (sin_medidas) {
    return(data.frame(
      id_medicion = as.character(id_medicion), fecha = as.POSIXct(fecha),
      metrica = instancia$declaracion$nombre,
      metrica_especifica = instancia$nombre_especifico,
      metrica_instanciada = instancia$nombre,
      entidad = paste(instancia$entidad, collapse = "+"),
      atributo = paste(instancia$atributos, collapse = "+"),
      estado = "no_medible", motivo = motivo,
      como_resolverlo = paste(
        "Revisar el m\u00e9todo: el universo tiene valores y no devolvi\u00f3",
        "ninguna medida. Una m\u00e9trica que no se midi\u00f3 no se interpreta",
        "como cero."
      ), stringsAsFactors = FALSE
    ))
  }
  data.frame(
    id_medicion = as.character(id_medicion), fecha = as.POSIXct(fecha),
    metrica = instancia$declaracion$nombre,
    metrica_especifica = instancia$nombre_especifico,
    metrica_instanciada = instancia$nombre,
    entidad = paste(instancia$entidad, collapse = "+"),
    atributo = paste(instancia$atributos, collapse = "+"),
    estado = "sin_valores", motivo = motivo,
    como_resolverlo = paste(
      "Aportar valores no nulos en el universo aplicable o revisar la regla",
      "de aplicabilidad. Una m\u00e9trica sin valores queda sin evaluar y no se",
      "interpreta como cero."
    ), stringsAsFactors = FALSE
  )
}

.cobertura_metrica_no_evaluada <- function(tablas, instancia, id_medicion,
                                           fecha, tablas_originales = NULL) {
  entidad <- instancia$entidad[[1L]]
  entidades_ligadas <- .identificadores_intersect(instancia$entidad[-1L], names(tablas))
  indices_entidades <- .indice_identificador(entidades_ligadas, names(tablas))
  entidades_vacias <- entidades_ligadas[vapply(
    tablas[indices_entidades], function(tabla) !nrow(tabla), logical(1L)
  )]
  indice_entidad <- .indice_identificador(entidad, names(tablas))
  tabla <- if (is.na(indice_entidad)) NULL else tablas[[indice_entidad]]
  aplicable_vacio <- FALSE
  sin_valores_atributos <- FALSE
  if (!is.null(tabla) && nrow(tabla)) {
    if (!is.null(instancia$configuracion$aplicable)) {
      aplicable_vacio <- !any(tryCatch(
        .mascara_aplicable_instancia(tabla, instancia),
        error = function(e) TRUE
      ))
    }
    if (!aplicable_vacio && length(instancia$atributos)) {
      indices_atributos <- .indice_nombre(instancia$atributos, names(tabla))
      columnas <- names(tabla)[indices_atributos[!is.na(indices_atributos)]]
      comparables <- if (length(columnas)) {
        .seleccionar_columnas(tabla, columnas)
      } else NULL
      sin_valores_atributos <- !is.null(comparables) &&
        (!nrow(comparables) || !any(.filas_completas(comparables)))
    }
  }
  .cobertura_metrica_desde_conteos(instancia, id_medicion, fecha, list(
    entidad_dependiente_vacia = if (length(entidades_vacias)) entidades_vacias[[1L]] else NULL,
    entidad_presente = !is.null(tabla),
    n_recortada = if (is.null(tabla)) 0L else nrow(tabla),
    n_original = .filas_originales_entidad(tablas_originales, entidad),
    aplicable_vacio = aplicable_vacio,
    sin_valores_atributos = sin_valores_atributos
  ))
}

# `format(%OS6)` escribe la fraccion con la marca de `LC_NUMERIC`: con coma el
# id decia `T100005,250000`. Se escribe con punto en cualquier
# sesion, como la configuracion.
.nuevo_id_medicion <- function(fecha) {
  paste0(
    "medicion-", .marca_decimal_c(format(fecha, "%Y%m%dT%H%M%OS6")), "-",
    Sys.getpid()
  )
}

# El `id_medida` lleva escrita su metrica instanciada y se numera DENTRO de ella.
# Se numeraba en la llamada -`M-000001`, `M-000002`-, y una corrida armada por
# partes con el mismo `id_medicion`, que `rbind()` une, repetia
# los identificadores: `evaluar()` y `historico_calidad()` la rechazaban como una
# medicion unida consigo misma. La misma metrica medida dos veces en la corrida
# sigue repitiendo, que es lo que esas guardas buscan. Medido.
.ids_medida <- function(id_medicion, metrica_instanciada, prefijo = "") {
  if (!length(metrica_instanciada)) return(character())
  clave <- as.character(metrica_instanciada)
  clave[is.na(clave)] <- "NA"
  numero <- stats::ave(seq_along(clave), clave, FUN = seq_along)
  paste0(id_medicion, "-", prefijo, clave, "-", sprintf("%06d", numero))
}

# Una metrica por celda o por fila mide SOLO las celdas con valor: una columna
# con un ausente publica una medida menos, el promedio se calcula sobre las que
# midio y nada dice cuantas quedaron afuera. El extremo si esta cubierto -si no
# hay ningun valor, la metrica va a `cobertura_metricas` con `sin_valores`-, y el
# caso parcial pasaba en silencio. Medido: `Formato` sobre cuatro celdas con una
# ausente publica tres medidas y `cobertura_metricas` vacio; el tablero publica
# el promedio de tres con `universo = "celdas"`.
#
# Se declara en un atributo -no en una columna nueva ni en `cobertura_metricas`-
# porque las dos cosas tienen consumidores que leen "no se pudo medir" donde esto
# dice "se midio una parte", y son afirmaciones distintas.
.alcance_medidas_desde_conteos <- function(instancia, esperadas, n_medidas,
                                           sin_valor) {
  granularidad <- as.character(instancia$declaracion$granularidad)[1L]
  if (!granularidad %in% c("instanciaAtributo", "instanciaEntidad")) {
    return(NULL)
  }
  if (!is.finite(esperadas) || esperadas <= 0 || n_medidas >= esperadas) {
    return(NULL)
  }
  no_medidas <- esperadas - n_medidas
  causa <- if (!is.na(sin_valor) && sin_valor == no_medidas) {
    paste0(
      ": las que no tienen valor no producen medida y no cuentan como ",
      "incumplimiento."
    )
  } else {
    paste0(
      if (no_medidas == 1L) "; la otra " else "; las otras ",
      .formatear_numero_publicado(no_medidas),
      if (no_medidas == 1L) " no produjo medida y no cuenta como " else
        " no produjeron medida y no cuentan como ",
      "incumplimiento",
      if (!is.na(sin_valor) && sin_valor <= no_medidas) {
        paste0(" (", .formatear_numero_publicado(sin_valor),
               if (sin_valor == 1L) " de ella sin valor)" else " de ellas sin valor)")
      } else "",
      "."
    )
  }
  atributos <- instancia$atributos
  data.frame(
    metrica_instanciada = instancia$nombre,
    entidad = instancia$entidad,
    atributo = if (length(atributos)) {
      paste(atributos, collapse = ", ")
    } else NA_character_,
    unidad = .unidad_universo_instancia(instancia),
    en_el_universo = as.numeric(esperadas),
    medidas = as.numeric(n_medidas),
    motivo = paste0(
      "La m\u00e9trica midi\u00f3 ", .formatear_numero_publicado(n_medidas), " de ",
      .formatear_numero_publicado(esperadas),
      " en el universo aplicable", causa, " El agregado se calcula sobre las ",
      "medidas publicadas."
    ),
    stringsAsFactors = FALSE
  )
}

.alcance_medidas_instancia <- function(tablas_instancia, instancia, n_medidas,
                                       mascara_aplicable = NULL) {
  granularidad <- as.character(instancia$declaracion$granularidad)[1L]
  if (!granularidad %in% c("instanciaAtributo", "instanciaEntidad")) {
    return(NULL)
  }
  tabla <- tablas_instancia[[instancia$entidad]]
  if (!inherits(tabla, "data.frame")) return(NULL)
  atributos <- instancia$atributos
  dentro <- tryCatch(
    .mascara_aplicable_instancia(
      tabla, instancia, mascara = mascara_aplicable
    ),
    error = function(e) NULL
  )
  if (is.null(dentro)) return(NULL)
  filas_universo <- sum(dentro)
  # La unidad y las columnas de valor, las mismas que usa el resumen: el alcance
  # de la medicion completa y el del resumen tienen que decir lo mismo.
  unidad <- .unidad_universo_instancia(instancia)
  esperadas <- if (identical(unidad, "celda")) {
    if (!length(atributos)) return(NULL)
    filas_universo * length(atributos)
  } else {
    filas_universo
  }
  if (!is.finite(esperadas) || esperadas <= 0 || n_medidas >= esperadas) {
    return(NULL)
  }
  sin_valor <- .sin_valor_instancia(tabla, instancia, dentro, unidad)
  .alcance_medidas_desde_conteos(instancia, esperadas, n_medidas, sin_valor)
}

# Resuelve el universo aplicable de cada tabla una sola vez, para no repetir el
# trabajo por cada metrica que toque la misma columna.
.mascaras_aplicabilidad_medicion <- function(tablas, aplicabilidad) {
  if (is.null(aplicabilidad) || !length(aplicabilidad)) return(NULL)
  .validar_forma_aplicabilidad(aplicabilidad)
  lapply(tablas, function(tabla) {
    indices <- .indice_nombre(names(aplicabilidad), names(tabla))
    presentes <- !is.na(indices)
    if (!any(presentes)) return(NULL)
    reglas <- aplicabilidad[presentes]
    names(reglas) <- names(tabla)[indices[presentes]]
    resuelto <- .resolver_aplicabilidad(
      tabla, names(tabla), character(), reglas
    )
    stats::setNames(resuelto$mascaras, names(tabla))
  })
}

# Recorta la tabla a las filas donde la columna que la metrica mide corresponde.
# Se recorta por el ATRIBUTO de la instancia: una metrica sobre `marca_auto` se
# mide en las filas donde esa columna aplica, y una sobre otra columna no se
# toca aunque compartan tabla.
.recortar_tablas_aplicables <- function(tablas, aplicables, instancia) {
  if (is.null(aplicables)) return(tablas)
  # TODOS los atributos de la instancia, con `[[` exacto. `instancia$atributo`
  # casaba por coincidencia parcial con `atributos` y tomaba solo el primero: en
  # una metrica de varias columnas el universo dependia del orden -DensidadPonderada
  # con c("a", "b") media 5 filas y con c("b", "a"), 2-. Medido. La
  # medida de varias columnas se toma donde corresponden todas.
  atributos <- as.character(unlist(instancia[["atributos"]]))
  atributos <- atributos[!is.na(atributos) & nzchar(atributos)]
  if (!length(atributos)) return(tablas)
  for (nombre in names(tablas)) {
    mascaras <- aplicables[[nombre]]
    indices <- .indice_nombre(atributos, names(mascaras))
    indices <- indices[!is.na(indices)]
    # Una columna sin regla trae NULL, y `mascara & NULL` es un vector vacio
    # que `all()` da por cierto: se descartan antes de combinar.
    con_regla <- Filter(Negate(is.null), mascaras[indices])
    if (!length(con_regla)) next
    mascara <- Reduce(`&`, con_regla)
    if (all(mascara)) next
    filas <- which(mascara)
    tabla <- tablas[[nombre]]
    indices_originales <- .indices_filas_modelo(tabla)
    tabla <- tabla[filas, , drop = FALSE]
    attr(tabla, "lupa_indices_fila_originales") <- indices_originales[filas]
    tablas[[nombre]] <- tabla
  }
  tablas
}

# NULL cuando no hay forma de saber que columnas hay: la declaracion se valida
# entonces por su forma y no por su existencia.
.nombres_declarables_medicion <- function(datos) {
  if (is.data.frame(datos)) return(names(datos))
  if (is.list(datos)) {
    tablas <- Filter(is.data.frame, datos)
    if (length(tablas) == length(datos) && length(tablas)) {
      nombres <- unlist(lapply(tablas, names), use.names = FALSE)
      return(nombres[!duplicated(.nombres_para_operar(nombres))])
    }
  }
  NULL
}

#' Medir un modelo de calidad
#'
#' Ejecuta todas las métricas instanciadas de un `modelo_calidad`. Cada fila es
#' una medida reutilizable y conserva el identificador y la fecha de la corrida.
#'
#' @param modelo **Primer argumento.** Objeto operativo creado por `modelo()`;
#'   reúne las métricas instanciadas que se van a ejecutar. No es el objeto
#'   `perfil` que devuelve [perfilar()] ni el marco conceptual de
#'   [marco_calidad()].
#' @param datos **Segundo argumento.** Data frame para una sola entidad o lista
#'   con nombre de data frames para varias entidades. Es la tabla que se mide,
#'   no un perfil ni un modelo. `medir()` mide los valores como llegaron: una
#'   columna `BIT` de MySQL leída con RMySQL llega en `0` aunque el bit esté
#'   encendido ([medir_dbi()] no mide sus valores).
#'
#'   Con una lista, tienen que estar las tablas de **todas** las entidades que el
#'   modelo mide; si falta alguna se rechaza antes de medir, nombrando todas las
#'   que faltan y cuáles se recibieron. Una tabla que el modelo no pide **se
#'   ignora**: no hace falta que la lista coincida exactamente con las entidades,
#'   sólo que no falte ninguna.
#' @param id_medicion Identificador de corrida. Si se omite, se genera uno. Cada
#'   medida lleva un `id_medida` que lo antepone a su métrica instanciada y la
#'   numera dentro de ella —`M-NoNulo@t.x-000001`—: una corrida armada por partes
#'   con el mismo `id_medicion` y unida con `rbind()` no repite identificadores,
#'   y la misma métrica medida dos veces en la corrida sí, que es lo que
#'   [evaluar()] y [historico_calidad()] rechazan.
#' @param fecha Fecha y hora de la corrida. Se guarda en UTC; un texto
#'   —`"2026-03-01"` o `"2026-03-01 09:30:00"`— se lee en UTC, no en el huso de
#'   la sesión, así que la misma llamada registra el mismo instante en cualquier
#'   máquina. Un desplazamiento escrito en el texto —`"2026-03-01 09:30:00-03:00"`,
#'   `Z`, `+0100`— se respeta, y un texto que no se puede leer entero se rechaza.
#' @param aplicabilidad Lista con nombre por columna, donde cada elemento es
#'   una fórmula que dice en qué filas esa columna corresponde —por ejemplo
#'   `list(marca_auto = ~ tiene_auto == "Si")`—. Las filas fuera de ese universo
#'   salen de la medición en vez de contarse como ausencia. Una métrica de
#'   varias columnas se mide donde corresponden todas. Las medidas citan la fila
#'   de la tabla original —`fila` y `objeto_medible`—, no su posición en el
#'   universo.
#'
#'   Es la misma declaración que recibe [perfilar()], y hace falta porque una
#'   métrica de completitud sobre una columna condicionada mide lo que no
#'   corresponde: con universo de 300 filas sobre 1.000 y 30 vacías de verdad,
#'   sin declararlo da `0,270` y declarándolo `0,900`. El histórico y la deriva
#'   consumen mediciones, así que heredan el número que salga de acá.
#'
#'   Sin declaración toda la tabla aplica y el resultado es el de siempre.
#'
#'   Estas fórmulas —y la propiedad `aplicable` de una métrica como `NoNulo`—
#'   se evalúan con R tal como están escritas: `orden_texto` no las toca. Una
#'   comparación de texto ahí sigue el orden del locale de la sesión, una
#'   expresión regular sus clases de caracteres, un número comparado con un
#'   texto `scipen` y `OutDec`, y un instante comparado con un texto el huso. El
#'   sello registra ese entorno, y comparar dos corridas medidas en otro lo
#'   avisa.
#' @param columnas_personales Columnas que traen datos personales, declaradas
#'   con la misma forma que acepta [perfilar()]: nombres de columna, o un
#'   vector con nombre donde el nombre es la columna y el valor es el tipo. Se
#'   protegen aunque el léxico por omisión no las reconozca —un nombre propio
#'   de la organización, un identificador interno—. Sólo tiene efecto con
#'   `proteger_datos_personales = TRUE`.
#' @param validadores_personales Pack o lista nombrada de funciones de
#'   validación, con la misma forma que acepta [perfilar()]. Sin esto, la
#'   medición usa el léxico por omisión.
#' @param proteger_datos_personales Si se enmascaran los candidatos de
#'   proximidad que corresponden a columnas personales. Por omisión `FALSE`.
#'   También gobierna lo que escribe un método propio: si alguna tabla recibida
#'   tiene columnas personales, su etiqueta `objeto` se reemplaza por la
#'   canónica del paquete (`tabla$columna[fila]`), y los valores de esas
#'   columnas se enmascaran en el motivo de una métrica `no_medible`. La
#'   protección alcanza a lo que `medir()` recibe: un valor que un método trae
#'   de otro lado —una tabla que no se le pasó a `medir()`— no se puede
#'   reconocer, y publicarlo es responsabilidad de quien escribe el método.
#'
#' @param orden_texto Cómo se ordena el texto en las reglas que el paquete
#'   interpreta con un operador de orden: el rango (`minimo` y `maximo`) de
#'   `ValoresPosiblesPorComprension` y las comparaciones `<`, `<=`, `>` y `>=`
#'   de la fórmula de `ReglaIntegridadIntraEntidad`. Con `"idioma"` (por
#'   omisión) es el orden del locale de la sesión (`LC_COLLATE`), como siempre,
#'   y la misma regla puede dar otro número en otra máquina: en `es_UY.UTF-8`,
#'   `"A"` cae entre `"a"` y `"b"`; en `C`, no. Con `"bytes"` se compara por los
#'   bytes del UTF-8, que es el orden por punto de código y es el mismo en toda
#'   sesión: `"Z"` va antes que `"a"`, y `"ñ"` después de `"z"`. Sólo cambian
#'   las comparaciones donde R compara texto; un número o una fecha se comparan
#'   igual con los dos. Una función escrita por quien llama (`regla =
#'   function(d) ...`, `predicado`), `aplicable` y `aplicabilidad` se evalúan
#'   como están escritas, y `orden_texto` no las toca: aun con `"bytes"`, una
#'   comparación de texto ahí (`s < "b"`, `min(s)`, `sort(s)`) sigue el orden
#'   del locale de la sesión. El sello registra ese locale (ver «Sello de cada
#'   métrica»), y comparar dos corridas medidas con otro lo avisa.
#'   [medir_dbi()] mide esas reglas sobre texto sólo con `"bytes"`.
#' @param detalle Nivel de detalle de la salida: `"completo"` (por omisión,
#'   una fila por objeto medido, clase `medicion`) o `"resumen"` (una fila
#'   por métrica instanciada y objeto de destino con `numerador`,
#'   `denominador`, `n_universo`, `n_no_evaluados`, `motivo_no_evaluados` y
#'   `unidad_conteo`, clase propia `medicion_resumen` sin herencia de
#'   `medicion`). El resumen produce el mismo [tablero_calidad()],
#'   [indice_calidad()] y [cobertura_analisis()] que la medición completa;
#'   [evaluar()], [agregar()], [historico_calidad()] y [reportar()] lo
#'   rechazan indicando qué hacer.
#'
#'   **Las cuentas de cada cifra.** El resumen publica además `n_sin_valor`
#'   (celdas o filas del universo con alguna columna de valor vacía según
#'   `is.na()`, `NaN` incluido), `n_filas_leidas` (filas de la tabla que vio la
#'   lectura que produjo la cifra, antes del recorte por aplicabilidad),
#'   `entidad_referida` y `n_filas_leidas_referida` (en una referencial, la
#'   tabla referida y sus filas en la misma lectura; con un referencial en R, su
#'   nombre —o `referencial <nombre>` si es también el de una entidad— y sus
#'   filas), y `estado_cuentas`,
#'   `motivo_cuentas` y `diferencia_cuentas`. `estado_cuentas` es `cierran`,
#'   `no_cierran` (la métrica dio más medidas que su universo; lo no evaluado no
#'   son los vacíos que la métrica declara no evaluar; o dos lecturas de la misma
#'   tabla en la corrida vieron otra tabla), `parcial` (la cifra se calculó sobre
#'   una parte declarada: un vocabulario truncado por `max_valores`) o
#'   `sin_cuentas`. Cada métrica del catálogo declara su universo: `NoNulo`
#'   evalúa también los vacíos —es lo que mide—; una de validez evalúa los
#'   valores presentes. Lo escribe quien produce la cifra y avisa cuando alguna
#'   no cierra; [tablero_calidad()] lo publica en su atributo `cuentas`,
#'   [indice_calidad()] no combina esas cifras y [semaforo_calidad()] no las
#'   pinta. `attr(x, "lecturas")` registra cada lectura de cada tabla, con su
#'   huella de datos en memoria; dos partes de una corrida sobre la misma tabla
#'   se reconocen por esa huella. Un referencial en R se registra también, en
#'   [medir_dbi()] con `estrategia_no_sql = "bloques"` igual que en `medir()`,
#'   y lo identifican su nombre y la huella de sus datos, que van en la columna
#'   `tabla` de su lectura: dos referenciales distintos con el mismo nombre —el
#'   nombre por omisión de `referencial(<expresión>)` es siempre
#'   `referencial`— son dos referenciales y no uno que cambió, cada cifra cierra
#'   con la lectura del suyo, y eso no depende de si van en una llamada o en
#'   varias partes. En el motor, la columna `tabla` de las lecturas es la
#'   tabla que el motor resolvió —su catálogo, su esquema y su nombre como los
#'   guarda el catálogo, buscada en el orden del motor para un nombre sin
#'   esquema (en SQLite `temp`, `main` y las adjuntas; en DuckDB `temp` y
#'   después `search_path`) y comparando los nombres como el motor, cada parte
#'   citada—: dos rótulos de la misma tabla (`Sucursales` y `sucursales`,
#'   `MAIN` y `main`) se comparan como una. Si la base es un archivo, la tabla
#'   lleva la ruta del archivo en lugar del nombre con que se adjuntó: el mismo
#'   archivo con dos alias es una sola base. Una
#'   lectura del motor cuya tabla no se resolvió (`tabla` `NA`: el catálogo no
#'   la encuentra, o el motor no es SQLite, DuckDB, PostgreSQL, MySQL, MariaDB ni
#'   SQL Server) no prueba nada: el control de sus cifras es `desconocido`. `write.csv()` exporta las columnas, no los
#'   atributos: lecturas, sello, cobertura y consolidación no viajan en un CSV.
#'
#'   **Partes de una corrida.** `rbind()` une resúmenes de una misma corrida
#'   —mismo `id_medicion` y misma `fecha`— que no repiten métrica y objeto, y
#'   vuelve a mirar las cuentas de la unión: dos partes que leyeron versiones
#'   distintas de una tabla quedan `no_cierran`. También si una parte la leyó
#'   en memoria y otra en el motor, o si las lecturas de una no traen la tabla
#'   que resolvió el motor: sin una identidad que comparar, se comparan por el
#'   nombre de la entidad, y con otro número de filas no cierran; con el mismo,
#'   cierran y el control de lecturas es `desconocido`. Una métrica con cifra en una
#'   parte y sin medir en otra se rechaza. Con `prioridad`
#'   (`rbind(motor = a, memoria = b, prioridad = c("motor", "memoria"))`) la
#'   misma celda en varias partes se resuelve por la parte de mayor prioridad,
#'   que queda en la columna `fuente`, y lo no elegido en `attr(x, "descartadas")`
#'   con si coincide con lo elegido. Sólo junta lo comparable: una corrida, el
#'   sello de cada parte con certificación `completa` y la misma huella y
#'   versión de lupa para cada métrica compartida, la misma aplicabilidad y el
#'   mismo marco, y **la misma instantánea de los datos** de cada tabla leída por
#'   más de una parte —la huella de los datos en memoria o el contador de
#'   modificaciones del motor—. La igualdad de filas no alcanza: si no hay cómo
#'   probar la instantánea, no se junta y se dice por qué. Una consolidación no
#'   se vuelve a unir. Las partes van enteras: una recortada a algunas columnas,
#'   con columnas que otra no trae o con filas vacías (las que agrega `x[cond, ]`
#'   cuando `cond` tiene `NA`) se rechaza con clase `lupa_resumen_incompleto`.
#' @param ... En `rbind()`, los resúmenes que se unen; con `prioridad`, con
#'   nombre: el nombre de cada parte es su `fuente`.
#' @param prioridad En `rbind()` sobre resúmenes, los nombres de todas las
#'   partes, de mayor a menor. Ver «Partes de una corrida».
#' @param deparse.level Se ignora; existe por el genérico `rbind()`.
#' @return Data frame S3 de clase `medicion`, con una fila por objeto medido.
#'   Los booleanos se almacenan como `0` y `1` en la columna común `resultado`.
#'   `orientacion` conserva si un valor alto expresa conformidad, si un valor
#'   alto expresa defecto o si esa lectura no aplica. Algunas métricas
#'   que trabajan con un vocabulario o un alcance parcial agregan un atributo
#'   `alcance_metricas` con sus conteos y límites. Si una métrica no puede
#'   medirse, no crea filas ni ceros: deja el motivo y cómo resolverlo en el
#'   atributo `cobertura_metricas`, con un estado que distingue tres causas:
#'   `sin_valores` cuando su universo no tiene valores, `contrato_incompleto`
#'   cuando su contrato no trae un campo que necesita, y `no_medible` cuando su
#'   método falló sobre estos datos —una columna sin dos valores para
#'   `ErrorEstandar`, un atributo que la tabla no trae, una regla que devuelve
#'   `NA`—, devolvió una salida que no cumple el contrato de `metodo`, o no
#'   devolvió ninguna medida sobre un universo que sí tiene valores. Cuando el
#'   método falló, el motivo conserva su mensaje, con los valores de las
#'   columnas personales enmascarados si `proteger_datos_personales = TRUE`, y
#'   `medir()` **avisa**: la falla no se lleva la medición de las demás
#'   métricas, pero tampoco queda muda. Y cuando **sí** pudo medirse
#'   pero sobre **menos** elementos de los que hay en su universo aplicable —una
#'   métrica por celda no mide la celda vacía, que no produce medida ni cuenta
#'   como incumplimiento—, el atributo `alcance_medidas` publica cuántos midió de
#'   cuántos, con su unidad: sin ese número, el agregado de tres celdas de cuatro
#'   no se distingue del de cuatro. Viaja al tablero, se imprime con la medición y
#'   se publica en el informe. También conserva
#'   `configuracion_modelo` y `configuracion_aplicabilidad`, descripciones de la
#'   política usada para que una deriva posterior pueda distinguir modelo de
#'   datos. Si el modelo declara un marco, la medición conserva tambien
#'   `marco_calidad`; la configuracion del modelo registra su nombre, sus pares
#'   dimension-factor y el `tipo_resultado` de cada metrica.
#'
#'   Esa descripcion es **insensible al orden de la declaracion**: declarar las
#'   mismas metricas, o los mismos pares del marco, en otro orden no cambia el
#'   modelo, porque un modelo es un conjunto de instrumentos y un marco un
#'   conjunto de pares. El orden de los `atributos` de una instancia **sí** es
#'   parte del modelo, porque el metodo recibe las columnas en ese orden. Y el
#'   `metodo` de medicion entra en la descripcion solo si lo declaro quien
#'   llama: el metodo por omision de una metrica es del paquete y su identidad ya
#'   viaja en el nombre de la metrica, de modo que un cambio interno de lupa no
#'   se lee como un cambio del modelo del usuario.
#'
#'   Con `detalle = "resumen"`, devuelve un `data.frame` S3 de clase
#'   `medicion_resumen` (sin heredar de `medicion`) con una fila por métrica
#'   instanciada y objeto de destino. Las métricas no acotadas por celda
#'   (`duracion`, `entero`, `numero_real` por celda) no se promedian y quedan
#'   en `cobertura_metricas` con estado `no_resumible`.
#'
#'   **Sello de cada métrica.** El atributo `sello_metricas` tiene una fila por
#'   métrica instanciada del modelo —también las que no se pudieron medir— con
#'   `id_medicion`, `metrica_instanciada`, `metrica_especifica`, `version_lupa`
#'   (la versión de lupa que midió), `huella_definicion` —el md5 de una
#'   descripción canónica de su definición—, `certificacion` —cuánto de la
#'   definición ve esa huella— y `motivo_huella`. Entran los campos de la
#'   métrica que deciden qué se mide y cómo se lee (`nombre`, `granularidad`,
#'   `tipo_resultado`, `orientacion`, `propiedades`, `dimension` y `factor`; no
#'   la `semantica`, que es su descripción en prosa), los parámetros con que se
#'   especializó, la entidad y los atributos en su orden, el referencial (su
#'   clave, sus valores y sus filas, no su nombre), el método cuando no es el
#'   del paquete, las reglas de `aplicabilidad` de sus atributos y
#'   `orden_texto = "bytes"` si la métrica ordena texto en esta medición —un
#'   rango o una comparación `<`, `<=`, `>`, `>=` con algún operando de texto—.
#'   El método por omisión de una métrica del paquete no entra: lo que haga en
#'   cada versión lo dice `version_lupa`.
#'
#'   `certificacion` tiene tres niveles:
#'
#'   - `"completa"`: la definición es toda dato, y la huella la ve entera. Son
#'     las métricas del paquete con sus parámetros —valores, vectores, tablas,
#'     fechas, factores, con sus nombres y sus atributos—, la fórmula de
#'     `ReglaIntegridadIntraEntidad` (que no lee su entorno), el referencial, una
#'     fórmula de `aplicabilidad` o de `aplicable` que sólo compara columnas y
#'     valores con funciones que no leen nada más que sus argumentos (`==`,
#'     `%in%`, `is.na()`, `nchar()`, `grepl()`, `ifelse()` y otras así), y
#'     `orden_texto`. «No leen nada más» quiere decir: nada más que sus
#'     argumentos y el entorno de la sesión que el sello registra (abajo); por
#'     eso entran `paste()`, `gsub()`, `sort()`, `mean()`, `weekdays()` y
#'     otras de base, y quedan afuera `format()` (lee `digits`, que no se
#'     registra), `Sys.time()`, `Sys.Date()` y lo que aplica otra función
#'     (`sapply()`). Todo valor que entra —un parámetro, una columna del
#'     referencial, un literal de una fórmula— tiene que ser de una clase que el
#'     paquete lee como dato: sin clase, `factor`, `Date`, `POSIXct`,
#'     `POSIXlt`, `difftime`, `integer64`, un `data.frame` con columnas de esas
#'     clases, o un objeto del paquete (un referencial, una normalización). Si
#'     la huella no cambió, la definición no cambió.
#'   - `"parcial"`: la definición incluye una función de quien llama —una regla
#'     escrita como función, un método declarado en [instanciar()], el de una
#'     métrica escrita con [metrica()]—, una función de un paquete que no es de
#'     R ni lupa, o una fórmula que llama a otra función. La huella ve su texto,
#'     sus atributos y el valor de cada variable libre que nombra y que no es de
#'     R ni de un paquete (`function(d) d$x > u` con `u = 1` y con `u = 2` tienen
#'     huellas distintas); de una función de un paquete, su versión y su cuerpo.
#'     Lo que no ve es lo que un código de R puede leer sin nombrarlo: un
#'     atributo pedido con `body("f")`, una función armada como texto, lo que
#'     `local()` o `assign()` cambian, `...elt()`. También es parcial lo que la
#'     huella ve a medias: el argumento sin evaluar de una fábrica de funciones
#'     —`crear(umbral)`; entra su código, no su valor—, una cadena de más de ocho
#'     funciones que se llaman entre sí, o un valor de más de un millón de
#'     elementos (diez millones en el referencial), que se describe por su tipo,
#'     su largo y su clase sin leerlo. Y un valor de cualquier otra clase, en
#'     cualquier nivel —«valor con clase propia: su método puede cambiar lo que
#'     mide»—, o de una clase de dato o del paquete para la que quien llama
#'     escribió un método (un `$.referencial` o un `format.Date` en el entorno
#'     global, o uno registrado para una clase del paquete): la métrica lo lee
#'     con esos métodos, y la huella ve el valor, no el método. Si la huella cambió, la definición cambió; si no cambió, no se
#'     afirma que siga igual.
#'   - `"no_certificable"`: la definición lee algo que la huella no puede
#'     describir, y `huella_definicion` es `"no_certificable"`. Un entorno, un
#'     puntero externo, una conexión, un objeto S4, un enlace activo, `..1` de
#'     una fábrica, o una lectura que no se ve en el texto: `get()`, `mget()`,
#'     `dynGet()`, `exists()`, `eval()`, `parse()`, `source()`, `getOption()`,
#'     `options()`, `Sys.getenv()`, un entorno (`.GlobalEnv`, `globalenv()`,
#'     `environment()`, `ls()`), el marco de quien llama (`sys.function()`,
#'     `parent.frame()`), el despacho (`UseMethod()`) o una de esas funciones
#'     con otro nombre o pasada a otra (`f <- get`, `sapply(x, "get")`).
#'
#'   **El entorno de la sesión.** Lo que puede cambiar lo medido sin cambiar
#'   la definición va aparte de la huella, en `attr(sello_metricas,
#'   "entorno")`: por corrida, `scipen` y `OutDec` (un número comparado con un
#'   texto pasa por `as.character()`), `LC_COLLATE` (el orden del texto),
#'   `LC_CTYPE` (las clases de caracteres), `LC_TIME` (los nombres de meses y
#'   días), el huso (`TZ`) y la versión de R. Con `scipen = 0` y
#'   `scipen = 100`, `NoNulo(valores_nulos = 100000)` sobre el texto `"100000"`
#'   da otro resultado con la misma definición. Comparar dos corridas con la
#'   misma huella y otro entorno avisa «misma definición, otro entorno» con lo
#'   que cambió —no las declara `no_comparable`: la definición es la misma—, y
#'   el histórico (`cobertura_sello`) y la deriva (`cobertura_diagnosticos`) lo
#'   declaran. Un sello que no registra su entorno, de una versión anterior, se
#'   lee como «entorno desconocido».
#'
#'   `motivo_huella` dice por qué una huella es parcial o no certificable.
#'   Para una huella completa, escribir la regla como fórmula y pasar sus
#'   valores como parámetros de [especializar()]. Una función de un paquete
#'   cargado con `pkgload` lo anota: su versión no fija su código.
#'
#'   Sellar no ejecuta código de quien llama y nunca hace fallar ni demora una
#'   medición: no evalúa una promesa, no dispara un enlace activo, no despacha
#'   métodos —un objeto con clase se describe sin su clase, con la clase como
#'   dato, así que un `length()`, `[[` o `format()` propios no corren— y no lee
#'   lo que pasa del tope —`1:1e9` en el entorno de una regla ocupa 680 bytes, y
#'   leerlo pediría 8 GB—. Si describir una métrica fallara igual, esa métrica
#'   queda `"no_certificable"` con el error en `motivo_huella` y la medición
#'   sigue. Límites: en el entorno global R no deja ver una promesa sin
#'   evaluarla, y una creada ahí con `delayedAssign()` se evalúa al sellar; un
#'   vector ALTREP de una clase escrita en C no se distingue de uno común sin
#'   `.Internal()`: hasta un millón de elementos se copia una vez para
#'   describirlo, y esa copia corre una vez el código de lectura de su clase;
#'   un método escrito por quien llama para una clase implícita
#'   (`format.numeric`) no se busca, ni uno de una clase de base registrado en
#'   la tabla de métodos de un paquete; una variable que la regla modifica con `<<-`
#'   entra con su valor del momento, y un contador que cambia en cada corrida
#'   cambia la huella aunque la regla mida lo mismo.
#'
#'   La huella es la misma en otra sesión, en otro proceso y en otra máquina, y
#'   no cambia con lo que no cambia el significado: el orden de los argumentos
#'   de [especializar()], el de los valores de una propiedad que se usa como
#'   conjunto (`valores`, `diccionario`, `valores_nulos`) o de `proteger` en
#'   [normalizacion()], un paréntesis de más, un entero contra el doble del mismo
#'   valor (`0L` y `0`; el cero con signo, `-0`, sí se distingue), el orden de
#'   los atributos que nombra la fórmula de `ReglaIntegridadIntraEntidad`, o una
#'   columna del referencial como factor en vez de texto. Con
#'   `orden_texto = "idioma"` la huella no registra el locale de la sesión: para
#'   seguir una regla sobre texto entre máquinas, `"bytes"`.
#'
#'   Comparar dos mediciones lee el sello: `rbind()`, [historico_calidad()],
#'   [acumular_historico()] y [comparar_evaluaciones()] avisan cuando una
#'   métrica cambió de definición de una corrida a la siguiente, y
#'   [detectar_deriva_calidad()] lo declara en su fila `definicion_metrica`.
#'   Cuando la huella no cambió pero es parcial, no se avisa: el histórico lo
#'   declara en `attr(historico, "cobertura_sello")` y la deriva en
#'   `cobertura_diagnosticos` («huella parcial»). `rbind()` rechaza dos sellos
#'   distintos de la misma métrica con el mismo `id_medicion`: son dos
#'   entregas, no una corrida armada por partes. Una medición guardada por una
#'   versión anterior no trae sello: se compara como antes y se avisa que no lo
#'   trae.
#' @seealso [medir_dbi()], [plan_medicion_dbi()], [tablero_calidad()],
#'   [indice_calidad()], [semaforo_calidad()], [evaluar()], [agregar()]
#' @export
#'
#' @examples
#' nucleo <- metricas_nucleo()
#' especifica <- especializar(nucleo$NoNulo, nombre_especifico = "NoNuloEdad")
#' instancia <- instanciar(especifica, "personas", "edad")
#' medir(modelo(instancia), data.frame(edad = c(20, NA, 35)))
medir <- function(modelo, datos, id_medicion = NULL, fecha = Sys.time(),
                  aplicabilidad = NULL, proteger_datos_personales = FALSE,
                  columnas_personales = character(),
                  validadores_personales = NULL,
                  detalle = c("completo", "resumen"),
                  orden_texto = c("idioma", "bytes")) {
  detalle <- .elegir_opcion(detalle)
  orden_texto <- .elegir_opcion(orden_texto)
  if (identical(detalle, "resumen")) {
    return(.medir_resumen(
      modelo = modelo, datos = datos, id_medicion = id_medicion,
      fecha = fecha, fecha_declarada = !missing(fecha),
      aplicabilidad = aplicabilidad,
      proteger_datos_personales = proteger_datos_personales,
      columnas_personales = columnas_personales,
      validadores_personales = validadores_personales,
      orden_texto = orden_texto
    ))
  }
  if (!inherits(modelo, "modelo_calidad")) {
    .detener("`modelo` debe provenir de modelo().", call. = FALSE)
  }
  fecha_declarada <- !missing(fecha)
  # Por `.fecha_utc()`, como el historico: una fecha de TEXTO se leia en el huso
  # de la sesion, y la misma llamada medía a las 03:00 UTC en una maquina y a las
  # 00:00 en otra. Medido.
  fecha <- .fecha_argumento_utc(fecha)
  .validar_bandera_proteccion(proteger_datos_personales)
  # El lexico por omision no puede conocer lo que solo el usuario sabe. Se
  # normalizan aca, una vez, con las mismas funciones que usa perfilar().
  # Se valida con las mismas funciones que perfilar(), para que la misma
  # declaracion valga en las dos puertas. La existencia se comprueba contra los
  # nombres que el usuario ve en `datos` -no contra las tablas normalizadas,
  # que medir() recorta a las columnas del modelo y dejarian afuera una
  # declaracion legitima-. Cuando la entrada no es una tabla, se valida la
  # forma y no la existencia.
  columnas_personales <- .normalizar_columnas_personales(
    columnas_personales, .nombres_declarables_medicion(datos)
  )
  validadores_personales <- .normalizar_validadores_personales(
    validadores_personales
  )
  if (is.null(id_medicion)) {
    id_medicion <- .nuevo_id_medicion(fecha)
  }
  if (!.es_texto_escalar(id_medicion)) {
    .detener("`id_medicion` debe ser una cadena no vac\u00eda.", call. = FALSE)
  }
  tablas <- .normalizar_tablas_modelo(datos, modelo)
  # El universo aplicable gobernaba el perfilado y se cortaba aca: quien medía
  # una columna condicionada contra un marco obtenia la completitud sobre la
  # tabla entera. Medido: una columna con universo de 300 filas sobre 1.000, con
  # 30 vacias de verdad, daba 0,270 cuando la respuesta es 0,900. Y el historico
  # y la deriva -que consumen mediciones, no perfiles- arrastraban ese numero.
  #
  # La regla recorta las filas antes de medir, columna por columna, con el mismo
  # resolvedor que usa `perfilar()`. Sin declaracion no cambia nada.
  aplicables <- .mascaras_aplicabilidad_medicion(tablas, aplicabilidad)
  coberturas <- list()
  alcances_medidas <- list()
  partes <- lapply(modelo$metricas, function(instancia) {
    instancia <- .con_orden_texto(instancia, orden_texto)
    tablas_instancia <- .recortar_tablas_aplicables(
      tablas, aplicables, instancia
    )
    # La abstencion viaja en un atributo de la salida CRUDA: `.tabla_base()` la
    # normaliza y podria perderlo, asi que se lee antes de validar.
    # El metodo se llama DENTRO de un `tryCatch`. Sin el, cualquier `stop()` de un
    # metodo mataba la corrida ENTERA -ni filas, ni coberturas, ni la medicion de
    # las demas metricas del modelo-, y `?medir` promete lo contrario: una metrica
    # que no puede medirse deja su motivo en `cobertura_metricas`. Medido: un
    # modelo con `NoNulo` y `ErrorEstandar` sobre una columna de un solo valor
    # moria con "ErrorEstandar requiere al menos dos valores numericos validos" y
    # se llevaba la medicion de `NoNulo`. Lo mismo `Escala`, las dos
    # `OportunidadAtributoPor*`, un atributo mal escrito al instanciar y una
    # expresion regular invalida al especializar.
    #
    # Se envuelve la LLAMADA y no se reescriben los cinco metodos: es la propiedad
    # -"un metodo que falla no puede tumbar a los demas"- y cubre tambien las
    # metricas que el usuario escribe con `metrica(metodo = ...)`, que tenian la
    # misma puerta. El mensaje del metodo es el motivo, y ya dice que falta.
    no_medible <- function(causa, mensaje) {
      motivo <- paste0(
        "La m\u00e9trica `", instancia$nombre, "` no se midi\u00f3", causa, ": ",
        mensaje
      )
      if (isTRUE(proteger_datos_personales)) {
        motivo <- .proteger_motivo_no_medible(
          motivo, tablas_instancia, columnas_personales, validadores_personales
        )
      }
      .abstener_metodo(
        instancia, motivo = motivo,
        como_resolverlo = paste(
          "Revisar que el atributo ligado exista y tenga el tipo y la cantidad",
          "de valores que la m\u00e9trica requiere, y si el m\u00e9todo es propio,",
          "que cumpla el contrato de `metodo` (?modelo_calidad). Una m\u00e9trica",
          "que no se midi\u00f3 no se interpreta como cero."
        ),
        estado = "no_medible"
      )
    }
    cruda <- tryCatch(
      instancia$metodo(tablas_instancia, instancia),
      error = function(e) no_medible(" sobre estos datos", conditionMessage(e))
    )
    abstencion <- attr(cruda, "abstencion", exact = TRUE)
    # La validacion tambien va adentro: una salida que no cumple el contrato es un
    # metodo que fallo, y abortar `medir()` entero por eso se llevaba la medicion
    # de las demas metricas -lo mismo que la llamada envuelta ya evitaba-. Medido:
    # un atributo legitimo que la validacion no reconocia mataba la corrida.
    salida <- tryCatch({
      validada <- .validar_salida_medicion(cruda, instancia, tablas_instancia)
      if (nrow(validada)) {
        del_paquete <- .metodo_del_paquete(instancia$metodo)
        if (!del_paquete) {
          .verificar_filas_aplicables(validada, tablas_instancia, instancia)
        }
        validada <- .filas_a_la_tabla_original(
          validada, tablas_instancia, instancia, reetiquetar = del_paquete
        )
      }
      validada
    }, error = function(e) {
      vacia <- no_medible(
        ": su m\u00e9todo devolvi\u00f3 una salida que no cumple el contrato",
        conditionMessage(e)
      )
      abstencion <<- attr(vacia, "abstencion", exact = TRUE)
      .validar_salida_medicion(vacia, instancia)
    })
    if (!nrow(salida)) {
      coberturas[[length(coberturas) + 1L]] <<- if (!is.null(abstencion)) {
        .cobertura_metrica_abstenida(
          instancia, id_medicion, fecha, abstencion
        )
      } else {
        .cobertura_metrica_no_evaluada(
          tablas_instancia, instancia, id_medicion, fecha,
          tablas_originales = tablas
        )
      }
    } else if (isTRUE(proteger_datos_personales)) {
      if (!.metodo_del_paquete(instancia$metodo) &&
          .tablas_con_columnas_personales(
            tablas_instancia, columnas_personales, validadores_personales
          )) {
        salida$objeto <- .objeto_canonico(salida)
      }
      salida <- .proteger_salida_referencial(
        salida, tablas_instancia, instancia,
        declaradas = columnas_personales,
        validadores = validadores_personales
      )
    }
    n <- nrow(salida)
    if (n) {
      parcial <- .alcance_medidas_instancia(tablas_instancia, instancia, n)
      if (!is.null(parcial)) {
        alcances_medidas[[length(alcances_medidas) + 1L]] <<- parcial
      }
    }
    list(
      salida = salida,
      alcance = attr(salida, "alcance", exact = TRUE)
    )
  })
  alcances <- lapply(partes, `[[`, "alcance")
  partes <- lapply(partes, `[[`, "salida")
  resultado <- .unir_salidas_medicion(
    partes, modelo$metricas, id_medicion, fecha
  )
  resultado$id_medida <- .ids_medida(id_medicion, resultado$metrica_instanciada)
  resultado <- resultado[c(
    "id_medida", "id_medicion", "fecha", "metrica", "metrica_especifica",
    "metrica_instanciada", "dimension", "factor", "orientacion", "granularidad",
    "tipo_resultado", "entidad", "atributo", "fila", "objeto_medible",
    "resultado", "agregacion"
  )]
  if (any(vapply(alcances, Negate(is.null), logical(1L)))) {
    names(alcances) <- vapply(
      modelo$metricas, `[[`, character(1L), "nombre"
    )
    attr(resultado, "alcance_metricas") <- alcances[
      vapply(alcances, Negate(is.null), logical(1L))
    ]
  }
  if (length(coberturas)) {
    attr(resultado, "cobertura_metricas") <- do.call(
      rbind, lapply(coberturas, .ubicar_cobertura_metricas, modelo)
    )
    # Un metodo que fallo antes abortaba `medir()` con su error, y el error era la
    # unica senal. Ahora la corrida sigue, y sin este aviso el mismo defecto de
    # configuracion -un atributo mal escrito, un referencial sin declarar completo-
    # quedaria en un atributo que nadie esta obligado a mirar: la medicion saldria
    # con menos filas y en silencio. `sin_valores` y `contrato_incompleto` no avisan
    # porque son estados del universo o del contrato que el usuario declaro; este
    # es un error, y se dice. Aviso de R base y no de cli: el mensaje trae texto del
    # metodo, y cli lo evaluaria como plantilla.
    .avisar_no_medibles(
      attr(resultado, "cobertura_metricas", exact = TRUE),
      length(modelo$metricas)
    )
  }
  if (length(alcances_medidas)) {
    alcance_parcial <- do.call(rbind, alcances_medidas)
    rownames(alcance_parcial) <- NULL
    attr(resultado, "alcance_medidas") <- alcance_parcial
  }
  # Igual que en `perfilar()`: la fecha por omision es la hora de la corrida, y
  # dos mediciones de la misma sesion no son una serie. Se registra si la
  # declaro quien llama, para que la comparacion pueda exigir el orden solo
  # cuando las dos fechas significan algo.
  attr(resultado, "fecha_declarada") <- fecha_declarada
  attr(resultado, "configuracion_modelo") <- .configuracion_modelo_calidad(modelo)
  if (inherits(modelo$marco, "marco_calidad")) {
    attr(resultado, "marco_calidad") <- modelo$marco
  }
  attr(resultado, "configuracion_aplicabilidad") <-
    .texto_configuracion_calidad(aplicabilidad)
  attr(resultado, "sello_metricas") <- .sello_metricas(
    modelo, id_medicion, aplicabilidad, orden_texto,
    .lector_tablas(tablas)
  )
  # Medida con la proteccion apagada sobre tablas con columnas personales: se
  # deja escrito, para que `reportar()`, que protege por omision, no la publique
  # en claro sin decirlo.
  if (!isTRUE(proteger_datos_personales) && nrow(resultado)) {
    personales <- unique(unlist(lapply(tablas, function(tabla) {
      if (!inherits(tabla, "data.frame") || !nrow(tabla)) return(character())
      tryCatch(
        .columnas_personales_rapidas(
          tabla, declaradas = columnas_personales,
          validadores = validadores_personales
        ),
        error = function(e) character()
      )
    }), use.names = FALSE))
    if (length(personales)) {
      attr(resultado, "datos_personales_sin_proteger") <- personales
    }
  }
  class(resultado) <- c("medicion", "data.frame")
  resultado
}
