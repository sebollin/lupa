#' @export
print.perfil <- function(x, ...) {
  .validar_objeto_lupa(x, "perfil", "general", "perfilar()")
  original <- x
  x <- .marcar_objeto_para_exhibir(x)
  errores <- sum(x$hallazgos$severidad == "error")
  sospechosos <- sum(x$hallazgos$severidad == "sospechoso")
  resumen_decisiones <- .resumen_estados_decision(original)
  if (!is.null(resumen_decisiones)) {
    # Lo decidido no cuenta como pendiente: se declara aparte, mas abajo.
    errores <- resumen_decisiones$n_error_pendiente
    sospechosos <- resumen_decisiones$n_sospechoso_pendiente
  }
  correctos <- sum(x$hallazgos$severidad == "ok")
  # El aviso de columna de dominio no es una conformidad: se cuenta aparte.
  avisos <- sum(x$hallazgos$severidad == "ok" &
                  as.character(x$hallazgos$tipo_hallazgo) %in%
                  .TIPOS_HALLAZGO_DOMINIO, na.rm = TRUE)
  # El aviso de URL en un largo fijo tampoco: dice lo observado y no concluye.
  avisos_largo <- sum(x$hallazgos$severidad == "ok" &
                        as.character(x$hallazgos$tipo_hallazgo) ==
                          "texto_truncado", na.rm = TRUE)
  correctos <- correctos - avisos - avisos_largo
  no_evaluados <- if (inherits(x$cobertura_diagnosticos, "data.frame")) {
    nrow(x$cobertura_diagnosticos)
  } else 0L

  cli::cli_h1(.cli_literal(paste("Perfil de datos:", x$meta$nombre)))
  cli::cli_alert_danger(.cli_literal(paste(errores, if (errores == 1L) "hallazgo con severidad error" else "hallazgos con severidad error")))
  cli::cli_alert_warning(.cli_literal(paste(sospechosos, if (sospechosos == 1L) "hallazgo sospechoso" else "hallazgos sospechosos")))
  cli::cli_alert_success(.cli_literal(paste(correctos, if (correctos == 1L) "hallazgo informativo ok" else "hallazgos informativos ok")))
  if (avisos > 0L) {
    cli::cli_alert_info(.cli_literal(paste(
      avisos, if (avisos == 1L) "aviso de columna fuera de su dominio inferido (ver hallazgos())" else "avisos de columna fuera de su dominio inferido (ver hallazgos())"
    )))
  }
  if (avisos_largo > 0L) {
    cli::cli_alert_info(.cli_literal(paste(
      avisos_largo, if (avisos_largo == 1L) "aviso de columna sobre un largo de texto que puede ser un tope (ver hallazgos())" else "avisos de columna sobre un largo de texto que puede ser un tope (ver hallazgos())"
    )))
  }
  cli::cli_alert_info(.cli_literal(paste(no_evaluados, if (no_evaluados == 1L) "diagn\u00f3stico no evaluado" else "diagn\u00f3sticos no evaluados")))
  # Una marca de `aplicar()` que ya no describe los datos puede no tener ningun
  # hallazgo que lo diga: una marca de grupo sin ningun `NA` cuyos grupos se
  # rompieron no tiene `faltantes`. Su estado se dice aca, donde se lee el
  # veredicto. Ver `.marcas_limpieza_con_estado()`.
  marcas <- original$general$marcas_limpieza
  if (is.data.frame(marcas) && "estado" %in% names(marcas)) {
    viejas <- as.character(marcas$estado) %in% c("desactualizada", "no_coincide")
    if (any(viejas)) {
      cli::cli_alert_warning(.cli_literal(paste0(
        if (sum(viejas) == 1L) {
          "1 marca de aplicar() ya no describe los datos: "
        } else {
          paste0(sum(viejas), " marcas de aplicar() ya no describen los datos: ")
        },
        paste0(as.character(marcas$marca[viejas]), " (",
               as.character(marcas$estado[viejas]), ")", collapse = ", "),
        " (ver general$marcas_limpieza)"
      )))
    }
  }
  # Lo que se midio sobre la muestra se dice aca, donde se lee el veredicto: un
  # "0 hallazgos sospechosos" sobre 10 de 10.000 filas no es lo mismo que sobre
  # la tabla, y la consola no lo mencionaba en ninguna parte.
  analizadas <- original$meta$filas_analizadas
  if (isTRUE(original$meta$muestreo) && length(analizadas) == 1L &&
      is.finite(analizadas) && analizadas < original$general$filas) {
    cli::cli_alert_info(.cli_literal(paste0(
      "Patrones, tipos y formatos de fecha sobre una muestra de ",
      format(analizadas, big.mark = ".", decimal.mark = ",", scientific = FALSE),
      " de ",
      format(original$general$filas, big.mark = ".", decimal.mark = ",",
             scientific = FALSE),
      if (original$general$filas == 1L) " fila: sus conteos son de la muestra" else
        " filas: sus conteos son de la muestra",
      .nota_consola_dependencias(original$dependencias)
    )))
  }

  cli::cli_h2("Resumen general")
  cli::cli_dl(.cli_literal(c(
    "Filas" = format(
      x$general$filas, big.mark = ".", decimal.mark = ",", scientific = FALSE
    ),
    "Columnas" = x$general$columnas,
    "Celdas" = format(
      x$general$celdas, big.mark = ".", decimal.mark = ",", scientific = FALSE
    ),
    "Filas completas" = x$general$filas_completas,
    "Filas duplicadas" = x$general$filas_duplicadas,
    "Memoria" = format(
      structure(x$general$memoria_bytes, class = "object_size"), units = "auto"
    )
  )))

  cli::cli_h2("Resumen por columna")
  vista <- x$columnas[c(
    "columna", "tipo_inferido", "prop_faltantes_totales", "n_distintos",
    "n_outliers"
  )]
  if ("estado_tipo_inferido" %in% names(x$columnas)) {
    candidatos <- which(
      !is.na(x$columnas$estado_tipo_inferido) &
        x$columnas$estado_tipo_inferido == "candidato"
    )
    declarados <- as.character(x$columnas$tipo_declarado)
    inferidos <- as.character(x$columnas$tipo_inferido)
    vista$tipo_inferido[candidatos] <- paste0(
      declarados[candidatos], " ", intToUtf8(8594L), " ",
      inferidos[candidatos], " (candidato)"
    )
  }
  .print_data_frame_bytes(vista, row.names = FALSE)
  .imprimir_decisiones(original)
  # El mismo paquete declara cada recorte en sus informes -"Se muestran 2 de 6
  # filas"- y esta impresion mostraba cinco campos de ciento catorce sin decir
  # nada. Una tabla recortada que no dice que lo es se lee como la tabla
  # entera, y aca se lee mal justo donde el perfil es mas ancho.
  .avisar_campos_no_mostrados(vista, x$columnas, "columnas()")
  invisible(original)
}

# Un solo lugar para el aviso, porque lo usan varias impresiones y el texto
# tiene que ser el mismo en todas.
.avisar_campos_no_mostrados <- function(vista, completo, accesor) {
  if (!inherits(completo, "data.frame") || !inherits(vista, "data.frame")) {
    return(invisible(NULL))
  }
  faltan <- setdiff(names(completo), names(vista))
  if (!length(faltan)) return(invisible(NULL))
  cli::cli_alert_info(.cli_literal(paste0(
    "Se muestran ", ncol(vista), " de ", ncol(completo),
    " campos; los dem\u00e1s est\u00e1n en `", accesor, "`."
  )))
  invisible(NULL)
}

#' @export
summary.perfil <- function(object, ...) {
  salida <- object$columnas
  # Con decisiones aplicadas, el resumen dice tambien cuanto queda pendiente y
  # cuanto esta decidido; sin ellas, es la tabla de siempre.
  conteo <- .tabla_conteo_estados(object)
  if (!is.null(conteo)) attr(salida, "decisiones") <- conteo
  salida
}

#' @export
as.data.frame.perfil <- function(x, row.names = NULL, optional = FALSE, ...) {
  as.data.frame(x$columnas, row.names = row.names, optional = optional, ...)
}

#' Convertir un perfil a tibble
#'
#' Método opcional para [tibble::as_tibble()]. Requiere que `tibble` esté
#' instalado.
#'
#' @param x Objeto de clase `perfil`.
#' @param ... Argumentos enviados a [tibble::as_tibble()].
#'
#' @return Un `tibble` con una fila por columna del perfil y las mismas
#'   variables que `x$columnas`: es la tabla de columnas del perfil, no el
#'   perfil entero -los hallazgos, la cobertura y los metadatos no viajan-.
#' @keywords internal
#' @exportS3Method tibble::as_tibble
#'
#' @examples
#' perfil <- perfilar(datos_administrativos, analizar_dependencias = FALSE)
#' if (requireNamespace("tibble", quietly = TRUE)) {
#'   tibble::as_tibble(perfil)
#' }
as_tibble.perfil <- function(x, ...) {
  if (!requireNamespace("tibble", quietly = TRUE)) {
    .detener("Para esta conversi\u00f3n se necesita instalar el paquete 'tibble'.", call. = FALSE)
  }
  tibble::as_tibble(x$columnas, ...)
}

# Las tres formas de salida del paquete -`perfil`, `perfil_dbi` y
# `perfil_coleccion`- guardan lo mismo en lugares distintos, y eso convirtio la
# lectura en un acertijo: `perfil$general$filas` funciona en la primera y
# devuelve `NULL` en la segunda, donde el conteo vive en
# `resumen_tabla$meta$filas`. Un `NULL` silencioso en un guion de medicion es la
# peor forma de fallar: no avisa, y lo que sigue calcula sobre nada.
#
# Estos accesores no agregan informacion; le ponen un solo nombre a la que ya
# esta. La forma concreta de cada objeto sigue disponible y documentada para
# quien la necesite.

.fuente_hallazgos <- function(x) {
  if (inherits(x, "perfil")) return(x$hallazgos)
  if (inherits(x, "analisis")) return(x$perfil$hallazgos)
  if (inherits(x, "perfil_dbi")) {
    return(if (is.null(x$perfil_muestra)) NULL else x$perfil_muestra$hallazgos)
  }
  if (inherits(x, "perfil_coleccion")) return(.hallazgos_coleccion(x))
  NULL
}

# Una coleccion no tiene hallazgos propios: son los de cada tabla, y viven en
# los perfiles conservados. La tabla vacia y callada se leia como "ninguna tabla
# tiene hallazgos" aunque los perfiles conservados tuvieran decenas. Se unen los
# de cada perfil con la identidad de la tabla adelante -como `sql_perfil()`- y
# lo que no esta se dice: sin perfiles conservados, y las tablas sin muestra.
# `avisar = FALSE` lo usa `reportar()`, que dice lo mismo dentro del informe.
.hallazgos_coleccion <- function(x, avisar = TRUE) {
  identidad <- c("tabla", "esquema", "identificador")
  con_identidad <- function(h, fila) {
    marca <- attr(h, "datos_personales_sin_proteger", exact = TRUE)
    n <- nrow(h)
    valores <- lapply(identidad, function(campo) {
      rep(as.character(fila[[campo]][[1L]]), n)
    })
    names(valores) <- identidad
    salida <- cbind(as.data.frame(valores, stringsAsFactors = FALSE), h)
    if (length(marca)) attr(salida, "datos_personales_sin_proteger") <- marca
    salida
  }
  vacia <- function() {
    fila <- stats::setNames(rep(list(NA_character_), 3L), identidad)
    con_identidad(.hallazgos_sin_filas(), fila)
  }
  perfiles <- x$perfiles
  if (!length(perfiles)) {
    if (avisar) .avisar(
      "Esta colecci\u00f3n no conserv\u00f3 los perfiles de sus tablas, as\u00ed que no hay ",
      "hallazgos por fila. Se conservan con perfilar_coleccion(..., ",
      "conservar_perfiles = TRUE); el resumen por tabla sigue en columnas() y ",
      "lo no evaluado, en cobertura().", call. = FALSE
    )
    return(vacia())
  }
  resumen <- x$resumen_coleccion
  sin_muestra <- character()
  partes <- list()
  for (id in names(perfiles)) {
    h <- .fuente_hallazgos(perfiles[[id]])
    if (is.null(h)) {
      sin_muestra <- c(sin_muestra, id)
      next
    }
    fila <- resumen[resumen$identificador %in% id, , drop = FALSE]
    if (!nrow(fila)) fila <- list(tabla = id, esquema = NA, identificador = id)
    partes[[length(partes) + 1L]] <- con_identidad(h, fila)
  }
  if (avisar && length(sin_muestra)) {
    .avisar(
      "Sin muestra le\u00edda no hay hallazgos por fila de ",
      if (length(sin_muestra) == 1L) "la tabla " else "las tablas ",
      paste(sin_muestra, collapse = ", "),
      "; el motivo est\u00e1 en cobertura().", call. = FALSE
    )
  }
  if (!length(partes)) return(vacia())
  salida <- do.call(.unir_con_marca_sin_proteger, partes)
  rownames(salida) <- NULL
  salida
}

.estado_bloque_muestra_dbi <- function(x) {
  if (!inherits(x, "perfil_dbi")) return(NA_character_)
  cobertura <- tryCatch(x$resumen_tabla$cobertura, error = function(e) NULL)
  if (is.data.frame(cobertura) && nrow(cobertura) &&
      all(c("bloque", "estado") %in% names(cobertura))) {
    fila <- cobertura[cobertura$bloque == "perfil_muestra", , drop = FALSE]
    if (nrow(fila)) return(as.character(fila$estado[[1L]]))
  }
  if (is.null(x$perfil_muestra)) "no_disponible" else "disponible"
}

.fuente_columnas <- function(x) {
  if (inherits(x, "perfil")) return(x$columnas)
  if (inherits(x, "analisis")) return(x$perfil$columnas)
  if (inherits(x, "perfil_dbi")) return(x$resumen_tabla$columnas)
  if (inherits(x, "perfil_coleccion")) return(x$resumen_coleccion)
  NULL
}

.fuente_cobertura <- function(x) {
  if (inherits(x, "perfil")) return(x$cobertura_diagnosticos)
  if (inherits(x, "analisis")) return(x$perfil$cobertura_diagnosticos)
  if (inherits(x, "perfil_dbi")) return(x$resumen_tabla$cobertura)
  if (inherits(x, "perfil_coleccion")) return(x$cobertura_coleccion)
  NULL
}

# La forma vacia sale de la misma fabrica que las filas reales y se recorta a
# cero. Construirla a mano invitaba a que se desincronizara con el dia en que se
# agregue una columna al hallazgo.
.hallazgos_sin_filas <- function() {
  .nuevo_hallazgo("", "", "ok", "", "", "")[0L, , drop = FALSE]
}

.exigir_forma_conocida <- function(x, que) {
  formas <- c("perfil", "analisis", "perfil_dbi", "perfil_coleccion")
  if (!inherits(x, formas)) {
    .detener(
      "`x` debe ser un objeto de perfilar(), analizar(), perfilar_dbi() o ",
      "perfilar_coleccion(); recibi un objeto de clase '",
      paste(class(x), collapse = "/"), "'.", call. = FALSE
    )
  }
  invisible(que)
}

#' Leer un perfil sin depender de su forma
#'
#' `perfilar()`, `perfilar_dbi()` y `perfilar_coleccion()` devuelven objetos con
#' formas distintas, y eso convertía la lectura en un acertijo:
#' `perfil$general$filas` funciona sobre la salida en memoria y devuelve `NULL`
#' sobre la salida DBI, donde el conteo vive en `resumen_tabla$meta$filas`. Un
#' `NULL` silencioso en un guion de medición es la peor forma de fallar: no
#' avisa, y lo que sigue calcula sobre nada.
#'
#' Estos accesores no agregan información: le ponen un solo nombre a la que ya
#' está. La forma concreta de cada objeto sigue disponible y documentada.
#'
#' **Lo que no hay, no se inventa.** Un `perfilar_dbi()` sin muestra leída no
#' tiene hallazgos por fila, y `hallazgos()` devuelve una tabla vacía **con su
#' aviso**, no una tabla que aparente que se midió y no había nada.
#'
#' @param x Objeto de [perfilar()], [analizar()], [perfilar_dbi()] o
#'   [perfilar_coleccion()]. `hallazgos()` acepta además el resultado de
#'   [perfilar_por()], que ya es la tabla de hallazgos por grupo.
#' @param ... Sin uso, para compatibilidad de métodos.
#'
#' @return `hallazgos()` devuelve un `data.frame` con una fila por hallazgo
#'   —sobre una colección, los de cada perfil conservado con la identidad de su
#'   tabla adelante (`tabla`, `esquema`, `identificador`), como `sql_perfil()`;
#'   la columna-lista `trazabilidad` conserva, en hallazgos que involucran varias
#'   columnas, el vector original `columnas`; `columna` sigue siendo el texto
#'   legible que se muestra y se puede guardar.
#'   si la colección no conservó los perfiles, una tabla vacía con su aviso—;
#'   `columnas()`, un `data.frame` con una fila por columna de la tabla
#'   perfilada y sus métricas y diagnósticos; `cobertura()` devuelve la tabla de
#'   diagnósticos no evaluados —y, sobre un `perfil_dbi`, la de **métricas
#'   SQL**, que es la cobertura de ese objeto: sus diagnósticos no evaluados
#'   viajan en `x$perfil_muestra$cobertura_diagnosticos`, con el esquema de
#'   [perfilar()], y la impresión del perfil los declara—; `n_filas()` devuelve el conteo de filas del
#'   alcance, o un vector nombrado con un conteo por tabla para una colección
#'   —los nombres son los de `resumen_coleccion$tabla`, en el orden de la tabla—.
#'   Devuelve
#'   `NA` con su motivo cuando el objeto no conoce el conteo. Las tablas de
#'   `hallazgos()` y `cobertura()` llevan la clase `tabla_lupa` delante de
#'   `data.frame`, que sólo cambia cómo se imprimen: como la propuesta de
#'   [proponer_modelo()], la impresión no aborta con un nombre de columna que no
#'   es UTF-8 válido, que va adentro de sus columnas-lista (`trazabilidad`,
#'   `columnas`); los subconjuntos la conservan y `as.data.frame()` la quita.
#'   La traen también los campos de donde salen —`perfil$hallazgos` y
#'   `perfil$cobertura_diagnosticos`, y los de `perfil_muestra` en un
#'   `perfil_dbi`— y el atributo `cobertura_diagnosticos` del plan de
#'   [planificar_limpieza()], así que imprimirlos directo tampoco aborta.
#'   El significado de
#'   cada campo de `columnas()` se explica por familias en los detalles de
#'   [perfilar()]. `sql_perfil()` devuelve la tabla de consultas emitidas;
#'   sobre una colección incluye la identidad de la tabla y conserva las
#'   consultas aunque no se retengan los perfiles completos.
#' @export
#' @name accesores_perfil
#' @seealso [perfilar()], [perfilar_dbi()], [perfilar_coleccion()],
#'   [identificar_hallazgos()], [aplicar_decisiones()]
#'
#' @examples
#' perfil <- perfilar(datos_administrativos, analizar_dependencias = FALSE)
#' nrow(hallazgos(perfil))
#' n_filas(perfil)
#' nrow(cobertura(perfil))
hallazgos <- function(x, ...) {
  # El resultado de `perfilar_por()` ES la tabla de hallazgos (una fila por
  # grupo, con `grupo` y `n_filas_grupo` delante): se devuelve con la misma
  # forma de tabla que la de un perfil, y con las columnas de decision si trae.
  if (inherits(x, "hallazgos_por_grupo")) {
    .advertir_incoherencias_trazabilidad(x)
    # La misma forma de tabla que la de un perfil: sin la clase ni los atributos
    # propios de `perfilar_por()` (la cobertura por grupo vive en el objeto).
    marca <- attr(x, "datos_personales_sin_proteger", exact = TRUE)
    tabla <- x
    attributes(tabla) <- attributes(x)[c("names", "row.names")]
    class(tabla) <- "data.frame"
    if (length(marca)) attr(tabla, "datos_personales_sin_proteger") <- marca
    return(.tabla_lupa(tabla))
  }
  .exigir_forma_conocida(x, "hallazgos")
  salida <- .fuente_hallazgos(x)
  if (is.null(salida)) {
    if (inherits(x, "perfil_dbi")) {
      if (identical(.estado_bloque_muestra_dbi(x), "no_solicitado")) {
        .avisar(
          "Este perfil DBI no solicit\u00f3 la muestra, as\u00ed que no hay hallazgos por ",
          "fila. El resumen por columna sigue disponible en columnas(); el ",
          "detalle, en cobertura().", call. = FALSE
        )
      } else {
        .avisar(
          "Este perfil DBI no trae muestra le\u00edda, as\u00ed que no hay hallazgos por ",
          "fila. El resumen por columna sigue disponible en columnas(); el ",
          "motivo, en cobertura().", call. = FALSE
        )
      }
      return(.tabla_lupa(.hallazgos_sin_filas()))
    }
    return(.tabla_lupa(.hallazgos_sin_filas()))
  }
  # La guarda de coherencia corre cuando los hallazgos se construyen, y no
  # volvia a correr cuando se PUBLICAN. Un objeto editado a mano despues de
  # perfilar -`n_afectados <- 0` sobre un hallazgo cuya trazabilidad sigue
  # nombrando dos filas- salia por esta puerta y por el informe sin que nada
  # dijera que la cifra y su respaldo no coinciden. El mensaje de la guarda ya
  # contempla ese caso: dice que, si se modifico el objeto a mano, esa es la
  # causa mas probable.
  .advertir_incoherencias_trazabilidad(salida)
  .hallazgos_con_estado(.tabla_lupa(salida), x)
}

#' @rdname accesores_perfil
#' @export
columnas <- function(x, ...) {
  .exigir_forma_conocida(x, "columnas")
  .fuente_columnas(x)
}

#' @rdname accesores_perfil
#' @export
cobertura <- function(x, ...) {
  .exigir_forma_conocida(x, "cobertura")
  salida <- .fuente_cobertura(x)
  .tabla_lupa(if (is.null(salida)) .cobertura_diagnosticos_vacia() else salida)
}

# Las tablas que devuelven `hallazgos()` y `cobertura()` llevan columnas-lista
# con datos del usuario: `trazabilidad` guarda las claves de la fila como un
# `data.frame` con el nombre de la columna clave, y `columnas`, los nombres de
# las columnas. Con un nombre sin marca que no es UTF-8 valido -lo que deja
# `data.table::fread()` sobre un CSV en latin-1-, `print.data.frame()` de base
# abortaba en una sesion UTF-8 (`format.AsIs()` y `deparse()` no pueden con esa
# cadena), y esas tablas son lo que se imprime al escribir `hallazgos(p)` en la
# consola. La clase las manda por el camino de los `print.*` del paquete,
# `.print_data_frame_bytes()`, como `print.propuesta_modelo()`. No cambia ningun
# valor: los bytes del usuario quedan como estan, solo la copia que se exhibe
# se declara o se escapa. `[.data.frame` conserva la clase en los subconjuntos
# -una columna-lista sola sigue imprimiendose- y `as.data.frame()` la quita.
.tabla_lupa <- function(x) {
  if (is.data.frame(x) && !inherits(x, "tabla_lupa")) {
    class(x) <- c("tabla_lupa", class(x))
  }
  x
}

# La clase la ponian solo los accesores, y quien imprimia el campo directo
# -`p$hallazgos`, `p$cobertura_diagnosticos`, o `attr(plan,
# "cobertura_diagnosticos")`, que es adonde manda la impresion del plan- seguia
# recibiendo un `data.frame` y la consola abortaba con el mismo nombre. La
# tabla se guarda ya con la clase, en las salidas: aca para el perfil -la de
# `perfilar()`, que tambien es `perfil_muestra` en `perfilar_dbi()`- y en el
# plan, que la copia del perfil. Solo cambia la clase: los valores, la marca y
# los bytes de cada celda son los mismos, y los accesores la siguen poniendo
# para un perfil guardado antes de esto.
.publicar_tablas_perfil <- function(perfil) {
  if (!is.list(perfil)) return(perfil)
  for (campo in c("hallazgos", "cobertura_diagnosticos")) {
    if (is.data.frame(perfil[[campo]])) {
      perfil[[campo]] <- .tabla_lupa(perfil[[campo]])
    }
  }
  perfil
}

#' @export
print.tabla_lupa <- function(x, ...) {
  .print_data_frame_bytes(x, ...)
  invisible(x)
}

#' @rdname accesores_perfil
#' @export
n_filas <- function(x, ...) {
  .exigir_forma_conocida(x, "n_filas")
  if (inherits(x, "analisis")) x <- x$perfil
  if (inherits(x, "perfil")) return(x$general$filas)
  if (inherits(x, "perfil_dbi")) return(x$resumen_tabla$meta$filas)
  if (inherits(x, "perfil_coleccion")) {
    # Una coleccion tiene un conteo por tabla, no un total de una relacion
    # unica. Devolver el vector conserva el dato sin inventar una suma.
    resumen <- x$resumen_coleccion
    return(stats::setNames(
      as.numeric(resumen$n_filas), as.character(resumen$tabla)
    ))
  }
  NA_real_
}

#' @rdname accesores_perfil
#' @export
sql_perfil <- function(x, ...) {
  .exigir_forma_conocida(x, "sql_perfil")
  if (inherits(x, "perfil_dbi")) return(x$resumen_tabla$sql)
  if (inherits(x, "perfil_coleccion")) return(x$meta$lecturas)
  # Un perfil en memoria no emitio SQL, y decirlo con una tabla vacia seria
  # sugerir que emitio y no encontro.
  NULL
}

# Las dependencias se buscan en la muestra y las publicadas se recalculan sobre la
# tabla (`detectar_dependencias()`): sus cifras ya no son de la muestra. Un perfil
# guardado antes del recalculo no trae el atributo y sus cifras si lo son.
.nota_consola_dependencias <- function(dependencias) {
  verificadas <- attr(dependencias, "verificadas_tabla_completa", exact = TRUE)
  if (is.null(verificadas)) {
    return(if (isTRUE(attr(dependencias, "muestreado", exact = TRUE))) {
      "; las dependencias, tambi\u00e9n"
    } else "")
  }
  sin_verificar <- sum(!verificadas)
  paste0(
    "; las dependencias se buscaron en ella y las publicadas se recalcularon ",
    "sobre la tabla entera",
    if (sin_verificar) paste0(", salvo ", sin_verificar) else ""
  )
}
