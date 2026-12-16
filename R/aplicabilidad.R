# El universo aplicable de una columna.
#
# `lupa` contaba toda celda vacia como ausencia, y eso confunde dos cosas que no
# son la misma: la celda que deberia tener un valor y no lo tiene, y la celda que
# no corresponde que lo tenga. Un historial con vigencia abierta, una encuesta
# con salto de patron, un modelo entidad-atributo-valor y una tabla con columnas
# excluyentes por subtipo llenan de vacios legitimos una tabla sana, y el
# diagnostico los informaba como defecto.
#
# La decision es que lo declara quien conoce el dato. `lupa` no adivina el
# modelo: si nadie declara nada, toda la columna aplica y el comportamiento es
# el de siempre.
#
# Dos formas, de menor a mayor alcance:
#
#   columnas_opcionales = "valido_hasta"
#     la ausencia nunca es defecto en esa columna.
#
#   aplicabilidad = list(marca_auto = ~ tiene_auto == "Si")
#     la columna solo corresponde en las filas donde el predicado es verdadero.
#
# El predicado puede ser indeterminado, porque la columna que discrimina tambien
# puede faltar. Esas filas no se cuentan como aplicables ni como no aplicables:
# se declaran aparte, que es la unica lectura honesta.

.formula_a_texto <- function(f) {
  paste(.deparse_por_omision(f), collapse = " ")
}

.funciones_aplicabilidad_no_fila <- c(
  "all", "any", "length", "max", "mean", "median", "min", "nrow",
  "quantile", "range", "sd", "sort", "sum", "table", "unique", "var"
)

.aplicabilidad_es_predicado_fila <- function(expr) {
  nombres <- tryCatch(
    all.names(expr, functions = TRUE),
    error = function(e) character()
  )
  !any(nombres %in% .funciones_aplicabilidad_no_fila)
}

# La forma de `aplicabilidad`, que no depende de las tablas: una lista con un
# nombre por regla. Sin nombre no hay columna a la que atar la regla, y la
# medicion en memoria y la de bases de datos tienen que rechazarla igual, antes
# de leer nada.
.validar_forma_aplicabilidad <- function(aplicabilidad) {
  if (!is.list(aplicabilidad) || is.null(names(aplicabilidad)) ||
      any(!nzchar(names(aplicabilidad)))) {
    .detener("`aplicabilidad` debe ser una lista con nombre por columna.",
         call. = FALSE)
  }
  invisible(NULL)
}

# La forma de la declaracion del universo, sin mirar la tabla: lo que se puede
# rechazar antes de leer nada (la via DBI, haya o no nombres leidos).
.validar_forma_universo_declarado <- function(columnas_opcionales,
                                              aplicabilidad) {
  if (!is.null(columnas_opcionales) && !is.character(columnas_opcionales)) {
    .detener("`columnas_opcionales` debe ser un vector de nombres de columnas.",
         call. = FALSE)
  }
  if (is.null(aplicabilidad)) return(invisible(NULL))
  .validar_forma_aplicabilidad(aplicabilidad)
  no_formulas <- names(aplicabilidad)[
    !vapply(aplicabilidad, function(f) inherits(f, "formula") && length(f) == 2L,
            logical(1L))
  ]
  if (length(no_formulas)) {
    .detener(
      "Cada elemento de `aplicabilidad` debe ser una f\u00f3rmula de un solo lado, ",
      "como `~ tiene_auto == \"Si\"`. No lo son: ",
      paste(no_formulas, collapse = ", "), ".", call. = FALSE
    )
  }
  # El mismo nombre en las dos declaraciones no depende de la tabla. Con los
  # nombres de la tabla, `.validar_aplicabilidad()` lo compara ademas con la
  # grafia de cada columna.
  ambas <- intersect(as.character(columnas_opcionales), names(aplicabilidad))
  if (length(ambas)) {
    .detener(
      "Estas columnas est\u00e1n declaradas en `columnas_opcionales` y en ",
      "`aplicabilidad` a la vez: ", paste(ambas, collapse = ", "),
      ". Corresponde una sola de las dos.", call. = FALSE
    )
  }
  invisible(NULL)
}

.validar_aplicabilidad <- function(nombres, columnas_opcionales, aplicabilidad) {
  if (!is.character(columnas_opcionales)) {
    .detener("`columnas_opcionales` debe ser un vector de nombres de columnas.",
         call. = FALSE)
  }
  indices_opcionales <- .indice_nombre(columnas_opcionales, nombres)
  desconocidas <- columnas_opcionales[is.na(indices_opcionales)]
  if (length(desconocidas)) {
    .detener("`columnas_opcionales` nombra columnas inexistentes: ",
         paste(desconocidas, collapse = ", "), ".", call. = FALSE)
  }
  if (is.null(aplicabilidad)) return(invisible(NULL))
  .validar_forma_aplicabilidad(aplicabilidad)
  indices_aplicabilidad <- .indice_nombre(names(aplicabilidad), nombres)
  desconocidas <- names(aplicabilidad)[is.na(indices_aplicabilidad)]
  if (length(desconocidas)) {
    .detener("`aplicabilidad` nombra columnas inexistentes: ",
         paste(desconocidas, collapse = ", "), ".", call. = FALSE)
  }
  no_formulas <- names(aplicabilidad)[
    !vapply(aplicabilidad, function(f) inherits(f, "formula") && length(f) == 2L,
            logical(1L))
  ]
  if (length(no_formulas)) {
    .detener(
      "Cada elemento de `aplicabilidad` debe ser una f\u00f3rmula de un solo lado, ",
      "como `~ tiene_auto == \"Si\"`. No lo son: ",
      paste(no_formulas, collapse = ", "), ".", call. = FALSE
    )
  }
  ambas <- nombres[intersect(
    indices_opcionales[!is.na(indices_opcionales)],
    indices_aplicabilidad[!is.na(indices_aplicabilidad)]
  )]
  if (length(ambas)) {
    .detener(
      "Estas columnas est\u00e1n declaradas en `columnas_opcionales` y en ",
      "`aplicabilidad` a la vez: ", paste(ambas, collapse = ", "),
      ". Corresponde una sola de las dos.", call. = FALSE
    )
  }
  invisible(NULL)
}

# Si una llamada de la regla pregunta por la escritura de sus argumentos y no por su
# valor: la compara con un texto (`x != "N/A"`), mira si esta (`is.na(x)`) o mira
# sus letras.
.llamada_sobre_texto <- function(llamada) {
  nombre <- as.character(llamada[[1L]])[[1L]]
  if (nombre %in% c("is.na", "nchar", "nzchar", "grepl", "startsWith", "endsWith",
                    "is.character")) return(TRUE)
  con_texto <- function(x) {
    is.character(x) ||
      (is.call(x) && any(vapply(as.list(x)[-1L], con_texto, logical(1L))))
  }
  nombre %in% c("==", "!=", "<", "<=", ">", ">=", "%in%", "is.element") &&
    any(vapply(as.list(llamada)[-1L], con_texto, logical(1L)))
}

.entorno_aplicabilidad <- function(datos, expr, padre) {
  entorno <- new.env(parent = padre)
  simbolos <- unique(all.names(expr, functions = FALSE))
  nombres <- names(datos)
  indices <- .indice_nombre(simbolos, nombres)
  indices <- indices[!is.na(indices)]
  if (!length(indices)) {
    return(list(entorno = entorno, expresion = expr))
  }
  indices <- unique(indices)
  alias <- paste0(".lupa_aplicabilidad_", indices)
  # Un numero de una base que quedo como texto (`.fijar_numeros_como_texto_dbi()`)
  # entra de las dos formas: como numero, y por su escritura donde la regla pregunta
  # por ella.
  numericas <- rep(FALSE, length(indices))
  for (i in seq_along(indices)) {
    valores <- datos[[indices[[i]]]]
    assign(alias[[i]], valores, envir = entorno)
    numericas[[i]] <- is.character(valores) && .nombres_presentes(
      nombres[[indices[[i]]]], .CONTEXTO_MOTOR$numeros_como_texto %||% character()
    )
    if (numericas[[i]]) {
      assign(paste0(alias[[i]], "_numero"), suppressWarnings(as.numeric(
        .recortar_borde_texto(.texto_legible_dbi(valores))
      )), envir = entorno)
    }
  }
  reemplazar <- function(x, sobre_texto = FALSE) {
    if (is.symbol(x)) {
      posicion <- match(.indice_nombre(as.character(x), nombres), indices)
      if (is.na(posicion)) return(x)
      return(as.name(if (numericas[[posicion]] && !sobre_texto) {
        paste0(alias[[posicion]], "_numero")
      } else alias[[posicion]]))
    }
    if (is.call(x)) {
      texto <- .llamada_sobre_texto(x)
      return(as.call(lapply(as.list(x), reemplazar, sobre_texto = texto)))
    }
    x
  }
  list(entorno = entorno, expresion = reemplazar(expr))
}

# Los simbolos que una regla toma de afuera: los que no liga ella misma. El
# argumento de una funcion escrita en la regla (`function(v) v == 1`), una
# variable que la regla asigna o recorre, el paquete de `pkg::f()` y el campo de
# `x$campo` no se buscan afuera. Lo que va dentro de `quote()` o de otra
# formula no se evalua.
.simbolos_libres_regla <- function(expr) {
  libres <- character()
  asignados <- character()
  partes <- function(x) {
    hijos <- as.list(x)
    hijos[!vapply(hijos, function(h) identical(h, quote(expr = )), logical(1L))]
  }
  recorrer <- function(x, ligados) {
    if (is.symbol(x)) {
      nombre <- as.character(x)
      if (nzchar(nombre) && !nombre %in% ligados) libres <<- c(libres, nombre)
      return(invisible(NULL))
    }
    if (is.pairlist(x)) {
      for (hijo in partes(x)) recorrer(hijo, ligados)
      return(invisible(NULL))
    }
    if (!is.call(x)) return(invisible(NULL))
    cabeza <- x[[1L]]
    nombre <- if (is.symbol(cabeza)) as.character(cabeza) else ""
    if (nombre %in% c("::", ":::", "quote", "~")) return(invisible(NULL))
    if (nombre %in% c("$", "@") && length(x) >= 2L) {
      recorrer(x[[2L]], ligados)
      return(invisible(NULL))
    }
    if (identical(nombre, "function") && length(x) >= 3L) {
      propios <- c(ligados, names(x[[2L]]))
      recorrer(x[[2L]], propios)
      recorrer(x[[3L]], propios)
      return(invisible(NULL))
    }
    if (nombre %in% c("<-", "<<-", "=", "for") && length(x) >= 3L &&
        is.symbol(x[[2L]])) {
      asignados <<- c(asignados, as.character(x[[2L]]))
      for (hijo in partes(x)[-(1:2)]) recorrer(hijo, ligados)
      return(invisible(NULL))
    }
    hijos <- partes(x)
    if (is.symbol(cabeza)) hijos <- hijos[-1L]
    for (hijo in hijos) recorrer(hijo, ligados)
    invisible(NULL)
  }
  recorrer(expr, character())
  unique(setdiff(libres, asignados))
}

# La declaracion del universo contra los nombres de una tabla que todavia no
# se leyo, con lo que `perfilar()` rechazaria sobre cualquier dato: un nombre
# que la tabla no tiene, las dos declaraciones sobre la misma columna
# (`.validar_aplicabilidad()`), una regla que no es por fila y una regla que
# nombra algo que no es ni una columna ni un objeto de donde se escribio.
# `prototipo`, si se tiene, es la tabla sin filas con el tipo de cada columna.
#
# No rechaza lo que `perfilar()` acepta: un nombre solo cuenta como de afuera si
# la regla no lo liga (`.simbolos_libres_regla()`), y solo se rechaza si,
# ademas de no existir donde se escribio la regla, la regla no se puede evaluar
# sobre la tabla sin filas -una funcion que evalua sus argumentos a su manera
# puede nombrar algo que no es un objeto-.
.validar_universo_declarado <- function(nombres, columnas_opcionales,
                                        aplicabilidad, prototipo = NULL) {
  .validar_aplicabilidad(
    nombres, if (is.null(columnas_opcionales)) character() else
      columnas_opcionales, aplicabilidad
  )
  sin_filas <- structure(
    stats::setNames(rep(list(logical()), length(nombres)), nombres),
    class = "data.frame", row.names = integer()
  )
  if (is.data.frame(prototipo) &&
      !anyNA(.indice_nombre(nombres, names(prototipo)))) {
    sin_filas <- prototipo[0L, .indice_nombre(nombres, names(prototipo)),
                           drop = FALSE]
    names(sin_filas) <- nombres
  }
  for (columna in names(aplicabilidad)) {
    f <- aplicabilidad[[columna]]
    # Una regla que calcula un estadistico de toda la columna no es una
    # condicion por fila. La rechaza, con su texto, quien evalua la regla, y
    # lo hace antes de mirar ningun dato: por eso alcanza la tabla sin filas.
    if (!.aplicabilidad_es_predicado_fila(f[[2L]])) {
      .valor_predicado_aplicabilidad(sin_filas, columna, f)
    }
    simbolos <- tryCatch(
      .simbolos_libres_regla(f[[2L]]), error = function(e) character()
    )
    ajenos <- simbolos[is.na(.indice_nombre(simbolos, nombres))]
    entorno <- environment(f)
    if (!is.environment(entorno)) entorno <- baseenv()
    se_evalua <- NULL
    for (simbolo in ajenos) {
      # El mismo error, con el mismo texto, que da evaluar la regla.
      falla <- tryCatch({
        eval(as.name(simbolo), envir = entorno)
        NULL
      }, error = function(e) e)
      if (!is.null(falla) && is.null(se_evalua)) {
        se_evalua <- !inherits(tryCatch(
          suppressWarnings(.valor_predicado_aplicabilidad(sin_filas, columna, f)),
          error = function(e) e
        ), "error")
      }
      if (!is.null(falla) && !isTRUE(se_evalua)) {
        .detener(
          "No se pudo evaluar la regla de aplicabilidad de `", columna, "`: ",
          conditionMessage(falla), call. = FALSE
        )
      }
    }
  }
  invisible(NULL)
}

# El estado de la sesion antes de evaluar lo que escribio el usuario -una
# regla, un metodo que despacha-, y la vuelta a el: las opciones, la zona
# horaria (`TZ`) y el locale. Una regla que toca `digits`, agrega una opcion,
# cambia `TZ` o `LC_TIME` no deja la sesion cambiada para lo que se evalua o se
# perfila despues. Las opciones que aparecieron se quitan, salvo que en el
# medio se haya cargado un paquete: el que se carga (`stringdist`) agrega las
# suyas y las necesita, y no se sabe cuales son suyas.
.CATEGORIAS_LOCALE_SESION <- c(
  "LC_COLLATE", "LC_CTYPE", "LC_MONETARY", "LC_NUMERIC", "LC_TIME",
  "LC_MESSAGES", "LC_PAPER", "LC_MEASUREMENT"
)

.foto_opciones_sesion <- function() {
  list(
    opciones = options(),
    paquetes = loadedNamespaces(),
    tz = Sys.getenv("TZ", unset = NA),
    locale = vapply(.CATEGORIAS_LOCALE_SESION, Sys.getlocale, character(1L))
  )
}

.restaurar_opciones_sesion <- function(previas) {
  antes <- previas$opciones
  ahora <- options()
  cambiadas <- names(antes)[!vapply(names(antes), function(n) {
    identical(antes[[n]], ahora[[n]])
  }, logical(1L))]
  if (length(cambiadas)) try(options(antes[cambiadas]), silent = TRUE)
  agregadas <- setdiff(names(ahora), names(antes))
  if (length(agregadas) && all(loadedNamespaces() %in% previas$paquetes)) {
    try(options(stats::setNames(vector("list", length(agregadas)), agregadas)),
        silent = TRUE)
  }
  tz <- Sys.getenv("TZ", unset = NA)
  if (!identical(tz, previas$tz)) {
    if (is.na(previas$tz)) Sys.unsetenv("TZ") else Sys.setenv(TZ = previas$tz)
  }
  for (categoria in names(previas$locale)) {
    valor <- previas$locale[[categoria]]
    if (nzchar(valor) && !identical(Sys.getlocale(categoria), valor)) {
      try(suppressWarnings(Sys.setlocale(categoria, valor)), silent = TRUE)
    }
  }
  invisible(NULL)
}

# El valor de la regla sobre la tabla, tal como lo da la expresion: todavia sin
# exigirle que sea logico. Lo usan `.evaluar_predicado_aplicabilidad()`, que lo
# exige, y la via DBI, que pregunta si la regla da un valor logico antes de
# aplicarla (`.reglas_aplicabilidad_no_logicas()`).
.valor_predicado_aplicabilidad <- function(datos, columna, f) {
  # Mira otras filas y no estan todas: no se sabe en cual se cumple
  # (`.reglas_que_miran_otras_filas()`).
  if (isTRUE(attr(f, .MARCA_REGLA_SIN_DECIDIR, exact = TRUE))) {
    return(rep(NA, nrow(datos)))
  }
  if (!.aplicabilidad_es_predicado_fila(f[[2L]])) {
    .detener(
      "aplicabilidad_no_fila:", .formula_a_texto(f),
      ". La regla debe evaluar una condici\u00f3n por fila; no puede calcular un ",
      "estad\u00edstico global.", call. = FALSE
    )
  }
  # `eval(..., envir = data.frame)` y `list2env(as.list(datos))` intentan
  # traducir los nombres de la tabla a la codificacion nativa. Bajo
  # `LC_CTYPE = "C"` eso vuelve a advertir con un nombre UTF-8 valido,
  # aunque la regla no lo mencione. Un entorno poblado con `assign()` conserva
  # los nombres byte a byte y permite que una formula que si los referencia
  # (con backticks) siga funcionando.
  preparado <- .entorno_aplicabilidad(datos, f[[2L]], environment(f))
  # Con el estado de la sesion, y de vuelta a el: una regla que cambia una
  # opcion, `TZ` o el locale no lo deja cambiado para lo que se evalua despues.
  previas <- .foto_opciones_sesion()
  on.exit(.restaurar_opciones_sesion(previas), add = TRUE)
  valor <- tryCatch(
    eval(preparado$expresion, envir = preparado$entorno,
         enclos = environment(f)),
    error = function(e) e
  )
  if (inherits(valor, "condition")) {
    .detener(
      "No se pudo evaluar la regla de aplicabilidad de `", columna, "`: ",
      conditionMessage(valor), call. = FALSE
    )
  }
  # Lo que la regla elige son sus valores: un logico con clase -el que devuelve
  # `ifelse()` sobre una condicion con clase- se lee sin ella, para que un
  # metodo de esa clase (`is.na()`, `length()`, `!`) no cambie lo que se lee
  # despues. Lo que la clase despacha dentro de la regla entra en su huella.
  if (is.logical(valor) && !is.null(attributes(valor))) attributes(valor) <- NULL
  valor
}

.evaluar_predicado_aplicabilidad <- function(datos, columna, f) {
  n <- nrow(datos)
  valor <- .valor_predicado_aplicabilidad(datos, columna, f)
  if (!is.logical(valor)) {
    .detener(
      "La regla de aplicabilidad de `", columna,
      "` debe dar un valor l\u00f3gico y dio ", class(valor)[[1L]], ".", call. = FALSE
    )
  }
  if (length(valor) == 1L) valor <- rep(valor, n)
  if (length(valor) != n) {
    .detener(
      "La regla de aplicabilidad de `", columna, "` dio ", length(valor),
      if (length(valor) == 1L) " valor y la tabla tiene " else
        " valores y la tabla tiene ",
      n, if (n == 1L) " fila." else " filas.", call. = FALSE
    )
  }
  valor
}

# Las reglas de `aplicabilidad` que sobre estas columnas no dan un valor
# logico, una fila por regla: la columna, la regla como se escribio, la clase
# de lo que da y, si se sabe, como escribirla. Evaluarlas aca no toca `datos`.
# Con `por_tipo`, `datos` es la tabla sin filas -el tipo de cada columna- y
# solo cuenta lo que no depende de cuantas filas haya: un vector de otra
# clase. Una funcion que arma su resultado elemento por elemento (`sapply()`)
# da sin filas una lista, que no dice que daria con datos: esa regla se decide
# al leer. Una regla que no se puede evaluar no entra aca: su error lo da
# quien la aplica.
# `sentinelas_numericos` y `cadenas_ausencia`: la regla se prueba sobre la
# tabla con la ausencia declarada de las columnas que lee en `NA`, que es la
# que va a evaluar (`.resolver_aplicabilidad()`): una regla que solo deja de
# dar un valor logico sobre la celda declarada no se descarta.
.reglas_aplicabilidad_no_logicas <- function(datos, aplicabilidad,
                                             por_tipo = FALSE,
                                             sentinelas_numericos = NULL,
                                             cadenas_ausencia = NULL) {
  vacia <- data.frame(
    columna = character(), regla = character(), clase = character(),
    ejemplo = character(), stringsAsFactors = FALSE
  )
  if (!is.data.frame(datos) || !is.list(aplicabilidad) ||
      !length(aplicabilidad) || is.null(names(aplicabilidad))) {
    return(vacia)
  }
  if (!is.null(sentinelas_numericos) || !is.null(cadenas_ausencia)) {
    datos <- tryCatch(
      .datos_sin_ausencia_declarada(datos, .ausencias_declaradas_reglas(
        datos, names(datos), aplicabilidad, sentinelas_numericos,
        cadenas_ausencia
      )),
      error = function(e) datos
    )
  }
  filas <- lapply(seq_along(aplicabilidad), function(k) {
    f <- aplicabilidad[[k]]
    columna <- names(aplicabilidad)[[k]]
    if (!inherits(f, "formula") || length(f) != 2L) return(NULL)
    valor <- tryCatch(
      suppressWarnings(.valor_predicado_aplicabilidad(datos, columna, f)),
      error = function(e) NULL
    )
    if (is.null(valor) || is.logical(valor)) return(NULL)
    if (isTRUE(por_tipo) && !is.atomic(valor)) return(NULL)
    # Si la regla es una columna sola que llega como numero, el ejemplo la
    # compara con 1: es como se escribe una columna que el motor guarda como 0
    # y 1. De otra regla no se sabe que comparacion quiso decir.
    ejemplo <- if (is.symbol(f[[2L]]) && is.numeric(valor)) {
      paste0(
        "~ ", paste(.deparse_por_omision(f[[2L]], backtick = TRUE), collapse = ""),
        " == 1"
      )
    } else NA_character_
    data.frame(
      columna = columna, regla = .formula_a_texto(f),
      clase = class(valor)[[1L]], ejemplo = ejemplo,
      stringsAsFactors = FALSE
    )
  })
  filas <- Filter(Negate(is.null), filas)
  if (!length(filas)) return(vacia)
  salida <- do.call(rbind, filas)
  rownames(salida) <- NULL
  salida
}

# Cuantas filas compara cada prueba de `.regla_mira_otras_filas()`, y hasta cuantas
# repite para las que imitan el largo de la tabla: mas alla de 100.000 solo si la
# regla compara con un numero que las pasa (`rank(x) <= 200000`).
.FILAS_PRUEBA_REGLA <- 1000L
.FILAS_PRUEBA_REGLA_LARGA <- c(100000L, 1000000L)

.largo_prueba_regla <- function(expr, filas_tabla) {
  mayor <- 0
  recorrer <- function(x) {
    if (is.numeric(x)) mayor <<- max(mayor, abs(x), na.rm = TRUE)
    if (is.call(x)) for (parte in as.list(x)[-1L]) recorrer(parte)
  }
  tryCatch(recorrer(expr), error = function(e) NULL)
  topes <- .FILAS_PRUEBA_REGLA_LARGA
  min(filas_tabla, topes[[if (mayor > topes[[1L]]) 2L else 1L]], na.rm = TRUE)
}

# Los conjuntos de filas con que se prueba una regla de `aplicabilidad`, sobre `n`
# filas: al reves, cada una repetida, salteadas, partes y algunas solas. Sin azar:
# la misma tabla da siempre la misma respuesta.
.conjuntos_prueba_regla <- function(n) {
  todas <- seq_len(n)
  paso <- max(1, floor(n * 0.618))
  mcd <- function(a, b) if (b == 0) a else mcd(b, a %% b)
  while (mcd(n, paso) != 1) paso <- paso + 1
  salteadas <- (as.numeric(todas - 1L) * paso) %% n + 1
  mitad <- ceiling(n / 2)
  conjuntos <- c(
    list(rev(todas), rep(todas, each = 2L), salteadas, todas[todas <= mitad],
         todas[todas > mitad]),
    as.list(unique(round(seq(1, n, length.out = 5L))))
  )
  conjuntos[lengths(conjuntos) > 0L]
}

# Filas inventadas para acompanar a las leidas en una prueba: las mismas con los
# numeros y las fechas enormes (`signo = 1`) o muy chicos (`-1`) y los textos
# corridos al final o al principio del orden, o ausentes (`0`). De la misma clase
# que cada columna: lo que no se sabe correr, como un factor, va al reves. Solo
# cambian las `columnas` pedidas: lo que una regla calcula por grupo se nota si
# los grupos son los mismos.
.compania_prueba_regla <- function(datos, signo, columnas) {
  datos[columnas] <- lapply(datos[columnas], function(x) {
    if (!signo) {
      x[] <- NA
      return(x)
    }
    if (is.factor(x) || is.list(x)) return(rev(x))
    if (is.character(x)) {
      return(ifelse(is.na(x), x, paste0(if (signo > 0) "~" else "!", x)))
    }
    if (is.logical(x)) return(!x)
    if (inherits(x, "Date")) return(x + signo * 40000)
    if (inherits(x, "POSIXt")) return(x + signo * 40000 * 86400)
    if (is.integer(x) || inherits(x, "integer64")) return(x + signo * 1000000000L)
    if (is.numeric(x)) return(x + signo * (abs(x) + 1) * 1e6)
    rev(x)
  })
  datos
}

# Si una regla de `aplicabilidad` mira otras filas para decidir una: lo que da en
# una fila cambia segun con cuales se la evalua. Una regla por fila da lo mismo en
# cualquier orden, con una parte, con las filas repetidas y al lado de otras
# cualesquiera; `order(x)`, `!duplicated(g)`, `cumsum(x)` o una funcion del usuario
# que los llame, no. Es una propiedad de la regla y no una lista de funciones: se
# comprueba sobre las filas leidas, sin consultas.
#
# Repetir las filas descubre lo que ningun recorte ve -sin repetidas,
# `!duplicated(g)` da `TRUE` en cualquier parte-, y las filas inventadas
# (`.compania_prueba_regla()`), lo que no se nota entre filas parecidas, como las
# de un bloque de una tabla ordenada. Repetirlas hasta el largo de la tabla
# (`filas_tabla`) descubre lo que compara con una cantidad (`rank(x) <= 5000`); va
# de a pasos, para que una regla que recorre la tabla por cada fila se descubra
# antes de que cueste.
#
# Un conjunto donde la regla falla no dice nada: si falla tambien al aplicarla,
# su error lo da quien la aplica. `datos` ya viene sin la ausencia declarada. Con
# `solo_orden`, las filas estan todas y solo importa si las lee en otro orden.
.regla_mira_otras_filas <- function(datos, columna, f, filas_tabla = NA_real_,
                                    solo_orden = FALSE) {
  if (!NROW(datos)) return(FALSE)
  leidas <- .indice_nombre(all.names(f[[2L]], functions = FALSE), names(datos))
  leidas <- unique(leidas[!is.na(leidas)])
  # Sin columnas, la regla es una constante o un objeto de afuera.
  if (!length(leidas)) return(FALSE)
  datos <- .seleccionar_columnas(datos, leidas, unique(round(seq(
    1, nrow(datos), length.out = min(nrow(datos), .FILAS_PRUEBA_REGLA)
  ))))
  evaluar <- function(tabla) {
    tryCatch(
      suppressMessages(suppressWarnings(
        .evaluar_predicado_aplicabilidad(tabla, columna, f)
      )),
      error = function(e) NULL
    )
  }
  n <- nrow(datos)
  base <- evaluar(datos)
  if (is.null(base)) return(FALSE)
  distinta <- function(filas) {
    tabla <- lapply(datos, function(x) x[filas])
    attr(tabla, "row.names") <- .set_row_names(length(filas))
    class(tabla) <- "data.frame"
    valor <- evaluar(tabla)
    !is.null(valor) && !identical(valor, base[filas])
  }
  conjuntos <- .conjuntos_prueba_regla(n)
  if (solo_orden) conjuntos <- conjuntos[c(1L, 3L)]
  for (filas in conjuntos) if (distinta(filas)) return(TRUE)
  if (solo_orden) return(FALSE)
  cuales <- seq_along(datos)
  for (columnas in c(list(cuales), if (length(cuales) > 1L) as.list(cuales))) {
    for (signo in c(1, -1, 0)) for (antes in c(TRUE, FALSE)) {
      valor <- tryCatch({
        compania <- suppressWarnings(.compania_prueba_regla(datos, signo, columnas))
        evaluar(if (antes) rbind(compania, datos) else rbind(datos, compania))
      }, error = function(e) NULL)
      if (!is.null(valor) &&
          !identical(valor[seq_len(n) + if (antes) n else 0L], base)) return(TRUE)
    }
  }
  tope <- .largo_prueba_regla(f[[2L]], filas_tabla)
  largo <- n
  while (largo < tope) {
    largo <- min(largo * 4, tope)
    if (distinta(rep(seq_len(n), length.out = largo))) return(TRUE)
  }
  FALSE
}

# La marca de una regla que no se puede decidir sobre estas filas: todas quedan
# indeterminadas. Viaja con la regla y no se publica (`.reglas_sin_marca()`).
.MARCA_REGLA_SIN_DECIDIR <- "lupa_sin_decidir"

.reglas_sin_marca <- function(aplicabilidad) {
  lapply(aplicabilidad, function(f) {
    attr(f, .MARCA_REGLA_SIN_DECIDIR) <- NULL
    f
  })
}

# Las que la llevan, como las devuelve `.reglas_que_miran_otras_filas()`.
.reglas_marcadas <- function(aplicabilidad) {
  marcadas <- vapply(aplicabilidad, function(f) {
    isTRUE(attr(f, .MARCA_REGLA_SIN_DECIDIR, exact = TRUE))
  }, logical(1L))
  data.frame(
    columna = as.character(names(aplicabilidad)[marcadas]),
    regla = vapply(.reglas_sin_marca(aplicabilidad[marcadas]),
                   .formula_a_texto, character(1L)),
    stringsAsFactors = FALSE, row.names = NULL
  )
}

.MOTIVO_REGLA_OTRAS_FILAS <- paste(
  "la regla mira otras filas, da otro resultado seg\u00fan con cu\u00e1les se la",
  "eval\u00faa, y esta lectura no las tiene todas juntas"
)
.REMEDIO_REGLA_OTRAS_FILAS <- paste(
  "Leer la tabla entera de una vez (`muestra = Inf`, sin `bloque_filas` ni",
  "`universo = \"muestra_motor\"`), o guardar el resultado de la regla en una",
  "columna de la tabla o de una vista y declarar la regla sobre ella."
)

# Las reglas de `aplicabilidad` que sobre una lectura por partes darian otra cosa
# que sobre la tabla, una fila por regla (`.regla_mira_otras_filas()`). En memoria,
# o con la tabla leida entera, esas reglas valen y nadie pregunta.
.reglas_que_miran_otras_filas <- function(datos, aplicabilidad,
                                          filas_tabla = NA_real_,
                                          solo_orden = FALSE) {
  miran <- vapply(seq_along(aplicabilidad), function(k) {
    f <- aplicabilidad[[k]]
    inherits(f, "formula") && length(f) == 2L &&
      !isTRUE(attr(f, .MARCA_REGLA_SIN_DECIDIR, exact = TRUE)) &&
      isTRUE(tryCatch(
        .regla_mira_otras_filas(
          datos, names(aplicabilidad)[[k]], f, filas_tabla, solo_orden
        ),
        error = function(e) FALSE
      ))
  }, logical(1L))
  data.frame(
    columna = as.character(names(aplicabilidad)[miran]),
    regla = vapply(aplicabilidad[miran], .formula_a_texto, character(1L)),
    stringsAsFactors = FALSE, row.names = NULL
  )
}

# La misma pregunta mientras la tabla se lee por bloques: una funcion que recibe
# cada bloque y devuelve las reglas que recien se descubren. El primero puede ser
# la tabla entera: se guardan filas suyas y se pregunta en el segundo, el cuarto,
# el octavo..., con filas de los anteriores, porque en los primeros de una tabla
# ordenada todas se parecen.
.vigia_reglas_por_bloques <- function() {
  estado <- new.env(parent = emptyenv())
  estado$bloque <- 0
  estado$guardadas <- NULL
  repartidas <- function(tabla, n) {
    .seleccionar_columnas(tabla, seq_along(tabla), unique(round(seq(
      1, nrow(tabla), length.out = min(nrow(tabla), n)
    ))))
  }
  function(datos, aplicabilidad) {
    vacia <- .reglas_que_miran_otras_filas(NULL, NULL)
    if (!length(aplicabilidad)) return(vacia)
    estado$bloque <- estado$bloque + 1
    # Antes de mirar `datos`, que llega sin evaluar.
    if (log2(estado$bloque) %% 1 != 0 || !NROW(datos)) return(vacia)
    leidas <- unlist(lapply(aplicabilidad, function(f) {
      all.names(f[[length(f)]], functions = FALSE)
    }), use.names = FALSE)
    leidas <- intersect(seq_along(datos), .indice_nombre(leidas, names(datos)))
    if (!length(leidas)) return(vacia)
    mitad <- .FILAS_PRUEBA_REGLA %/% 2L
    nuevas <- repartidas(.seleccionar_columnas(datos, leidas), mitad)
    juntas <- if (is.null(estado$guardadas)) nuevas else tryCatch(
      rbind(estado$guardadas, nuevas), error = function(e) nuevas
    )
    primero <- is.null(estado$guardadas)
    estado$guardadas <- repartidas(juntas, mitad)
    if (primero) return(vacia)
    .reglas_que_miran_otras_filas(juntas, aplicabilidad)
  }
}

# `datos` es la tabla tal como llego. La ausencia declarada (`ausencias`, las
# mascaras de `.ausencias_declaradas_tabla()`, o la declaracion misma en
# `sentinelas_numericos` y `cadenas_ausencia`) la lee solo el predicado de una
# regla: `~ edad >= 18` con `edad = -999` declarado no dice que la fila no
# aplica, dice que no se sabe, y la fila queda indeterminada. Una columna
# declarada opcional, en cambio, aplica donde la celda esta guardada: su celda
# declarada es un faltante disfrazado del universo, no una fila fuera de el.
.resolver_aplicabilidad <- function(datos, nombres, columnas_opcionales = character(),
                                    aplicabilidad = NULL, ausencias = NULL,
                                    sentinelas_numericos = NULL,
                                    cadenas_ausencia = NULL) {
  .validar_aplicabilidad(nombres, columnas_opcionales, aplicabilidad)
  columnas_opcionales <- .nombres_resueltos(columnas_opcionales, nombres)
  if (!is.null(aplicabilidad)) {
    indices <- .indice_nombre(names(aplicabilidad), nombres)
    names(aplicabilidad) <- nombres[indices]
  }
  datos_predicado <- datos
  if (!is.null(aplicabilidad) && length(aplicabilidad)) {
    if (is.null(ausencias)) {
      ausencias <- .ausencias_declaradas_reglas(
        datos, nombres, aplicabilidad, sentinelas_numericos, cadenas_ausencia
      )
    }
    datos_predicado <- .datos_sin_ausencia_declarada(datos, ausencias)
  }
  n_columnas <- length(nombres)
  mascaras <- vector("list", n_columnas)
  reglas <- list()

  for (i in seq_len(n_columnas)) {
    columna <- nombres[[i]]
    if (.nombres_para_operar(columna) %in%
        .nombres_para_operar(columnas_opcionales)) {
      # Declarada opcional: aplica donde hay valor, y la ausencia no es defecto.
      mascara <- !is.na(datos[[i]])
      indeterminados <- 0L
      origen <- "columnas_opcionales"
      regla <- "la ausencia no es defecto en esta columna"
    } else if (!is.null(aplicabilidad) &&
               !is.na(.indice_nombre(columna, names(aplicabilidad)))) {
      indice_aplicabilidad <- .indice_nombre(columna, names(aplicabilidad))
      crudo <- .evaluar_predicado_aplicabilidad(
        datos_predicado, columna, aplicabilidad[[indice_aplicabilidad]]
      )
      indeterminados <- sum(is.na(crudo))
      mascara <- !is.na(crudo) & crudo
      origen <- "aplicabilidad"
      regla <- .formula_a_texto(aplicabilidad[[indice_aplicabilidad]])
    } else {
      next
    }
    # El conteo de indeterminados viaja con la mascara para que la fila del
    # perfil no los confunda con filas donde la columna no corresponde: no
    # saber no es lo mismo que no aplicar.
    attr(mascara, "n_indeterminados") <- indeterminados
    # Y la mascara POR FILA tambien, porque el conteo solo no alcanza: quien
    # cuenta "valores presentes fuera del universo" necesita saber CUALES filas
    # son indeterminadas para no tragarselas. Sin esto, las filas donde el
    # predicado no se pudo decidir se contaban dos veces -como indeterminadas,
    # bien, y como presentes fuera del universo, mal- y disparaban un hallazgo
    # que dice "la regla declarada dice que no corresponde", que sobre una fila
    # indeterminada es falso.
    attr(mascara, "indeterminados_por_fila") <- if (indeterminados > 0L) {
      is.na(crudo)
    } else {
      rep(FALSE, length(mascara))
    }
    mascaras[[i]] <- mascara
    reglas[[length(reglas) + 1L]] <- data.frame(
      columna = columna, origen = origen, regla = regla,
      n_aplicables = sum(mascara),
      n_no_aplica = sum(!mascara) - indeterminados,
      n_indeterminados = indeterminados,
      stringsAsFactors = FALSE
    )
  }

  list(
    mascaras = mascaras,
    reglas = if (length(reglas)) {
      do.call(rbind, reglas)
    } else {
      .data_frame_simple(
        columna = character(), origen = character(), regla = character(),
        n_aplicables = integer(), n_no_aplica = integer(),
        n_indeterminados = integer(), stringsAsFactors = FALSE
      )
    }
  )
}

# Las reglas declaradas van a `cobertura_diagnosticos`, que es donde el usuario
# busca lo que no se midio y por que. Un universo recortado sin constancia seria
# el mismo defecto al reves.
.cobertura_aplicabilidad <- function(reglas) {
  if (!nrow(reglas)) return(NULL)
  motivo <- ifelse(
    reglas$origen == "columnas_opcionales",
    paste0(
      "La completitud se midi\u00f3 sobre ", reglas$n_aplicables,
      ifelse(reglas$n_aplicables == 1L, " celda presente: la columna se declar\u00f3 opcional, as\u00ed que la ausencia ",
             " celdas presentes: la columna se declar\u00f3 opcional, as\u00ed que la ausencia "),
      "no se cuenta como defecto."
    ),
    paste0(
      "La completitud se midi\u00f3 sobre ", reglas$n_aplicables,
      ifelse(reglas$n_aplicables == 1L, " fila aplicable de ", " filas aplicables de "),
      reglas$n_aplicables + reglas$n_no_aplica + reglas$n_indeterminados,
      ifelse(reglas$n_aplicables + reglas$n_no_aplica + reglas$n_indeterminados == 1L,
             " fila", " filas"),
      "; la regla declarada es `", reglas$regla, "`",
      ifelse(
        reglas$n_indeterminados > 0L,
        paste0(" y en ", reglas$n_indeterminados,
               ifelse(reglas$n_indeterminados == 1L, " fila", " filas"),
               " la regla no se pudo determinar."),
        "."
      )
    )
  )
  data.frame(
    diagnostico = "faltantes",
    columna = reglas$columna,
    motivo = motivo,
    como_resolverlo = paste(
      "Revisar la regla declarada si el universo no es el esperado; sin",
      "declaraci\u00f3n, la columna se mide sobre todas las filas."
    ),
    dependencia = NA_character_,
    columnas = I(lapply(as.character(reglas$columna), function(x) x)),
    stringsAsFactors = FALSE
  )
}
