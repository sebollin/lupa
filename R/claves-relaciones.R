# `integer64` guarda cada entero en los bits de un doble, y dos operaciones de
# base no lo saben: bit64 no registra `anyDuplicated()`, y
# `stats::complete.cases()` no despacha. Las dos leen los dobles crudos, y el
# patron de bits de todo entero de -1 a -4503599627370495 -y de los de
# 9218868437227405313 para arriba- es un NaN: `complete.cases()` lo lee ausente
# y `anyDuplicated()` iguala dos cualesquiera. Medido:
# `detectar_claves()` no proponia `id = -1, -2, -3` -y `sugerir_clave()` si-,
# `referencial()` lo rechazaba por "valores ausentes", la correctitud borraba
# en silencio la fila que FALLABA, y `perfilar()` publicaba `filas_completas =
# 0` y dos columnas distintas como identicas.
#
# Se compara su texto, que es exacto: es lo que ya hacen `.texto_identidad()` y
# `.codigos_filas_exactos()` de la remediacion. `is.na()` y `anyNA()` si
# despachan, y el texto conserva el ausente.
.integer64_como_texto <- function(datos) {
  for (i in seq_along(datos)) {
    if (inherits(datos[[i]], "integer64")) {
      datos[[i]] <- .texto_identidad(datos[[i]])
    }
  }
  datos
}

# La completitud de una fila lee la ausencia como el perfil: un nivel `NA` de
# un factor es un faltante -ver `.normalizar_columnas_entrada()`-. Con
# `complete.cases()` sobre el factor crudo el nivel contaba presente, y
# `referencial()` aceptaba como clave sin ausentes la columna que `perfilar()`
# cuenta con un faltante. Medido.
.celda_lista_completa <- function(valor) {
  if (is.null(valor)) return(FALSE)
  # Un entorno, una funcion o un objeto S4 son un valor: `anyNA()` no los acepta.
  if (!is.atomic(valor) && !is.list(valor)) return(TRUE)
  if (!length(valor)) return(TRUE)
  !anyNA(valor)
}

# Una celda de una columna lista: `NULL` es ausencia, un elemento vacio
# -`raw(0)`, `character(0)`- es un valor, y un elemento con `NA` adentro cuenta
# ausente. `complete.cases()` no acepta listas ("invalid 'type' (list)"), y con
# una columna binaria -lo que un motor devuelve para `bytea`- `medir()` abortaba
# entero. Una tabla anidada como columna se resuelve fila por fila con la misma
# regla; `complete.cases()` tampoco la acepta.
.filas_completas <- function(datos) {
  datos <- .integer64_como_texto(.normalizar_columnas_entrada(datos))
  if (!inherits(datos, "data.frame")) return(stats::complete.cases(datos))
  if (!ncol(datos)) return(rep(TRUE, nrow(datos)))
  anidadas <- vapply(datos, is.data.frame, logical(1L))
  listas <- vapply(datos, is.list, logical(1L)) & !anidadas
  atomicas <- !listas & !anidadas
  completas <- if (any(atomicas)) {
    stats::complete.cases(.seleccionar_columnas(datos, which(atomicas)))
  } else {
    rep(TRUE, nrow(datos))
  }
  for (indice in which(listas)) {
    columna <- datos[[indice]]
    celdas <- vapply(columna, .celda_lista_completa, logical(1L),
                     USE.NAMES = FALSE)
    # Una matriz de listas trae una celda por fila y columna: la fila esta
    # completa si lo estan todas sus celdas. Recorrerla como lista daba un
    # valor por celda, y el perfil publicaba mas filas completas que filas.
    if (is.matrix(columna)) {
      celdas <- rowSums(!matrix(celdas, nrow = nrow(columna))) == 0L
    }
    completas <- completas & celdas
  }
  for (indice in which(anidadas)) {
    completas <- completas & .filas_completas(datos[[indice]])
  }
  completas
}

.es_clave <- function(datos, indices) {
  columnas <- lapply(indices, function(i) datos[[i]])
  if (any(vapply(columnas, .es_columna_compuesta, logical(1L)))) {
    return(FALSE)
  }
  if (any(vapply(columnas, anyNA, logical(1L)))) {
    return(FALSE)
  }
  columnas <- .integer64_como_texto(columnas)
  if (length(indices) == 1L) {
    return(anyDuplicated(columnas[[1L]]) == 0L)
  }
  # Sin los nombres: `as.data.frame()` de una lista los pasa por `do.call()`
  # como nombres de argumento, que son simbolos en la codificacion nativa, y
  # bajo `C` un nombre UTF-8 avisaba "unable to translate" -con `warn = 2`,
  # `detectar_claves()` abortaba-. Para buscar filas repetidas
  # el nombre no importa.
  combinado <- as.data.frame(unname(columnas), optional = TRUE,
                             stringsAsFactors = FALSE)
  anyDuplicated(combinado) == 0L
}

# La casi-clave de `detectar_claves()` con la MISMA mascara de faltantes
# disfrazados que `perfilar()` usa por omision -sus sentinelas numericos y sin
# cadenas declaradas-, calculada por la misma funcion. Ver
# `.faltantes_disfrazados_columna()`. Devuelve tambien el tipo inferido, que
# `.resumen_casi_clave()` calculaba por su cuenta. `politica`, si viene, es la
# de la columna ya resuelta -`sentinelas` y `cadenas`-: la pasa
# `perfilar_dbi()` cuando reconstruye una columna de texto con sus cuentas.
.contexto_casi_clave <- function(x, perfil = NULL, columna = NULL,
                                 politica = NULL) {
  preparacion <- .texto_analizable(x)
  x_analisis <- preparacion$valores
  n <- length(x_analisis)
  if (!n) return(list(tipo = NULL, disfrazados = NULL))
  muestra <- min(n, 1e5)
  inferencia <- .inferir_tipo_interno(
    preparacion$valores_identidad, muestra = muestra, conservar_cache = TRUE
  )
  # La convencion decimal, como la calcula `perfilar()` antes de leer la columna
  # como numero: sin ella, `"-999,00"` en una columna `decimal_coma` contaba como
  # disfrazado en el perfil y no en esta mascara, que es la que arma los
  # `valores_nulos` de la `NoNulo`.
  if (is.character(x_analisis) || is.factor(x_analisis)) {
    inferencia$convencion_numero_texto <-
      .analizar_numeros_texto(x_analisis)$convencion
  }
  formatos <- inferencia$formatos_fecha
  if (is.null(formatos)) {
    formatos <- detectar_formatos_fecha(x_analisis, muestra = muestra)
  }
  # Con un perfil, la politica que ese perfil declaro; sin el, la de
  # `perfilar()` por omision.
  # La de ESTA columna si el perfil declaro por columna.
  sentinelas <- .numeros_na_locales
  cadenas <- NULL
  if (is.list(politica)) {
    sentinelas <- politica$sentinelas %||% numeric()
    cadenas <- politica$cadenas
  } else if (inherits(perfil, "perfil") && is.list(perfil$meta)) {
    politica <- .ausencias_de_columna(perfil$meta, columna)
    if (!is.null(politica$sentinelas)) {
      sentinelas <- politica$sentinelas
    }
    cadenas <- politica$cadenas
  }
  regla <- .regla_ausencia(
    columna = columna %||% "", clase = .clase_comparacion_ausencia(
      prototipo = x, inferencia = inferencia
    ), cadenas_ausencia = cadenas,
    sentinelas_numericos = sentinelas,
    fecha_texto = as.character(inferencia$tipo) %in%
      c("fecha", "fecha-hora"),
    numero_texto = as.character(inferencia$tipo) %in% c("entero", "doble"),
    convencion = inferencia$convencion_numero_texto
  )
  # La secuencia sin la ausencia declarada, como en `.perfilar_columna()`: la
  # guarda de la numeracion decide igual aca y en el perfil.
  secuencia <- .resumen_secuencia_entera(
    x_analisis, inferencia, formatos,
    ausencia = .mascara_ausencia_declarada(x, regla)
  )
  disfrazados <- .faltantes_disfrazados_columna(
    x_analisis, inferencia, formatos, secuencia, sentinelas,
    .sentinelas_numericos_declarados(sentinelas), cadenas, rep(TRUE, n),
    regla = regla
  )
  list(
    tipo = inferencia$tipo, disfrazados = disfrazados$mascara,
    con_vecinos = disfrazados$con_vecinos,
    regla_ausencia = regla
  )
}

.umbral_unicidad_casi_clave <- 0.9
.umbral_concentracion_casi_clave <- 0.5
.min_filas_casi_clave <- 100L

.resumen_tipo_candidato_clave <- function(x) {
  if (.es_columna_compuesta(x)) {
    return(list(
      tipo_almacenamiento = typeof(x),
      n_valores_fraccionarios_finitos = NA_integer_,
      es_candidato = FALSE
    ))
  }
  es_doble_fraccionable <- is.double(x) && !inherits(x, "integer64")
  n_fraccionarios_finitos <- if (es_doble_fraccionable) {
    valores_dobles <- tryCatch(as.double(x), error = function(e) NULL)
    if (is.null(valores_dobles)) NA_integer_ else {
      as.integer(sum(
        is.finite(valores_dobles) & valores_dobles != trunc(valores_dobles)
      ))
    }
  } else 0L
  list(
    tipo_almacenamiento = typeof(x),
    n_valores_fraccionarios_finitos = n_fraccionarios_finitos,
    es_candidato = !is.na(n_fraccionarios_finitos) &&
      n_fraccionarios_finitos == 0L
  )
}

# `disfrazados` es la mascara de los valores que dicen ausencia sin ser `NA`.
# Sin ella, una clave sana con treinta filas en `"SIN DATO"` se informaba como
# clave rota: esas treinta colisionan entre si, la concentracion da 1 y el
# hallazgo dice que la columna no sirve como identificador. La lectura correcta
# es la contraria -la clave esta bien y faltan treinta documentos-, y el error
# va en los dos sentidos, porque una clave con colisiones **reales** mas unos
# `"SIN DATO"` ve su concentracion diluida por debajo del umbral y se calla.
#
# La mascara ya estaba calculada seis lineas antes de esta llamada, y el propio
# paquete la usa para lo mismo en el detector de vocabulario.
.resumen_casi_clave <- function(
    x, umbral_unicidad = .umbral_unicidad_casi_clave,
    umbral_concentracion = .umbral_concentracion_casi_clave,
    min_filas = .min_filas_casi_clave, rol = NULL,
    tipo_implicito = NULL, disfrazados = NULL) {
  if (!is.null(disfrazados) && length(disfrazados) == length(x) &&
      is.logical(disfrazados) && any(disfrazados, na.rm = TRUE)) {
    x <- x[!(!is.na(disfrazados) & disfrazados)]
  }
  tipo_candidato <- .resumen_tipo_candidato_clave(x)
  if (is.null(tipo_implicito)) {
    tipo_implicito <- if (is.character(x) || is.factor(x)) {
      inferir_tipo(x)$tipo
    } else {
      .tipo_declarado(x)
    }
  }
  if (is.null(rol)) {
    rol <- .propuesta_escala(x, tipo_implicito)$rol
  }
  rol <- as.character(rol[[1L]])
  vacio <- list(
    es_casi_clave = FALSE,
    n_filas = if (.es_columna_compuesta(x)) NROW(x) else length(x),
    n_distintos = NA_integer_,
    tasa_distintos = NA_real_, n_valores_colisionados = NA_integer_,
    n_filas_en_colision = NA_integer_, n_duplicados_excedentes = NA_integer_,
    concentracion_colisiones = NA_real_, valores = character(),
    frecuencias = integer(), indices = integer(),
    tipo_almacenamiento = tipo_candidato$tipo_almacenamiento,
    n_valores_fraccionarios_finitos =
      tipo_candidato$n_valores_fraccionarios_finitos,
    rol = rol, tipo_implicito = tipo_implicito,
    min_filas = min_filas,
    umbral_unicidad = umbral_unicidad,
    umbral_concentracion = umbral_concentracion
  )
  if (.es_columna_compuesta(x) || is.list(x) || !length(x)) return(vacio)
  if (!isTRUE(tipo_candidato$es_candidato)) return(vacio)
  ausentes <- tryCatch(is.na(x), error = function(e) NULL)
  if (is.null(ausentes) || length(ausentes) != length(x) || any(ausentes)) {
    return(vacio)
  }
  indices_valor <- tryCatch(match(x, unique(x)), error = function(e) NULL)
  if (is.null(indices_valor) || anyNA(indices_valor)) return(vacio)
  frecuencias <- tabulate(indices_valor)
  n_distintos <- length(frecuencias)
  colisionados <- which(frecuencias > 1L)
  n_excedentes <- sum(frecuencias[colisionados] - 1L)
  concentracion <- if (n_excedentes > 0L) {
    max(frecuencias[colisionados] - 1L) / n_excedentes
  } else NA_real_
  tasa <- n_distintos / length(x)
  orden <- if (length(colisionados)) {
    .orden_por_bytes(-frecuencias[colisionados], colisionados)
  } else integer()
  colisionados <- colisionados[orden]
  valores_unicos <- unique(x)
  valores <- tryCatch(
    suppressWarnings(as.character(valores_unicos[colisionados])),
    error = function(e) rep(NA_character_, length(colisionados))
  )
  indices <- if (length(colisionados)) {
    which(indices_valor %in% colisionados)
  } else integer()
  list(
    es_casi_clave = length(x) >= min_filas &&
      !rol %in% c("fecha", "fecha-hora") &&
      n_excedentes > 0L && tasa >= umbral_unicidad &&
      concentracion >= umbral_concentracion,
    n_filas = length(x), n_distintos = n_distintos,
    tasa_distintos = tasa,
    n_valores_colisionados = length(colisionados),
    n_filas_en_colision = sum(frecuencias[colisionados]),
    n_duplicados_excedentes = n_excedentes,
    concentracion_colisiones = concentracion,
    valores = valores,
    frecuencias = as.integer(frecuencias[colisionados]),
    indices = as.integer(indices),
    tipo_almacenamiento = tipo_candidato$tipo_almacenamiento,
    n_valores_fraccionarios_finitos =
      tipo_candidato$n_valores_fraccionarios_finitos,
    rol = rol, tipo_implicito = tipo_implicito,
    min_filas = min_filas,
    umbral_unicidad = umbral_unicidad,
    umbral_concentracion = umbral_concentracion
  )
}

.evidencia_colisiones_casi_clave <- function(resumen, max_valores = 20L) {
  if (!length(resumen$valores)) return("")
  indices <- seq_len(min(length(resumen$valores), max_valores))
  evidencia <- paste(vapply(indices, function(i) {
    valor <- resumen$valores[[i]]
    if (is.na(valor)) valor <- "<no representable>"
    paste0(.escapar_texto_visible(valor), " (", resumen$frecuencias[[i]], ")")
  }, character(1L)), collapse = "; ")
  if (length(resumen$valores) > max_valores) {
    evidencia <- paste0(
      evidencia, "; ... ", length(resumen$valores) - max_valores,
      if (length(resumen$valores) - max_valores == 1L) {
        " valor no mostrado"
      } else " valores no mostrados"
    )
  }
  evidencia
}

# Una clave compuesta se pega con un separador que ningun valor puede producir.
# `.clave_bytes()` deja pasar U+001F tal cual, asi que un valor que lo traia
# fingia un separador: con `c1 = "a<US>b", c2 = "c"` y `c1 = "a", c2 = "b<US>c"`,
# cuatro filas distintas se contaban tres. Se escapa como `\x1f`, que no se
# confunde con un valor porque `.clave_bytes()` ya duplico las barras invertidas.
# Es la receta de `duplicados-aproximados.R`, escrita una vez para los dos sitios
# de esta funcion.
.pegar_clave_compuesta <- function(valores) {
  .clave_bytes(do.call(paste, c(
    unname(lapply(valores, function(x) {
      gsub("\u001f", "\\x1f", .clave_bytes(x), fixed = TRUE)
    })),
    sep = "\u001f"
  )))
}

.resumen_clave_normalizada <- function(datos, indices, nombres, normalizacion) {
  valores <- lapply(indices, function(i) {
    columna <- datos[[i]]
    # Dos textos con bytes invalidos DISTINTOS -lo que deja un `read.csv()` de un
    # archivo latin1 sin declarar- se volvian `NA` y despues `""`: se contaban
    # como uno solo, e igual a un vacio. Se escapan antes, como en
    # `duplicados-aproximados.R`.
    # La misma clave con que `perfilar()` arma su informe de fusiones:
    # `.clave_para_normalizar()`.
    x <- .clave_para_normalizar(columna)
    x[is.na(x)] <- ""
    .normalizacion_aplicar(
      x, .normalizacion_para_columna(normalizacion, nombres[[i]])
    )
  })
  if (!length(valores)) return(list(unicidad = NA, distintos = NA_integer_))
  completos <- Reduce(`&`, lapply(indices, function(i) !is.na(datos[[i]])),
                      init = rep(TRUE, nrow(datos)))
  if (!any(completos)) return(list(unicidad = FALSE, distintos = 0L))
  # `unname()`: `lapply` conserva los nombres, y un nombre de columna que
  # coincida con un formal de `paste` -`sep`, `recycle0`- aborta la corrida.
  combinado <- .pegar_clave_compuesta(lapply(valores, function(x) x[completos]))
  list(
    unicidad = anyDuplicated(combinado) == 0L,
    distintos = length(unique(combinado))
  )
}

.pares_redundantes <- function(datos, indices_clave, nombres) {
  .pares_de_columnas_identicas(datos, indices_clave, nombres)
}

#' Detectar claves candidatas
#'
#' Busca primero claves simples y luego combinaciones mínimas de dos o tres
#' columnas. No prueba una combinación si ya contiene una clave candidata más
#' pequeña. Una clave exige ausencia de `NA` y unicidad en todas las filas.
#' Además informa columnas simples casi-clave cuando tienen al menos 100 filas,
#' al menos el 90 % de sus valores son distintos y un único valor concentra al
#' menos la mitad de los duplicados excedentes. La concentración evita confundir
#' texto libre de alta cardinalidad, con muchas colisiones dispersas, con una
#' clave dañada. Las variables con rol propuesto `fecha`, incluidas fecha-hora,
#' no se consideran casi-claves.
#' Los faltantes disfrazados —`"SIN DATO"`, `-999`— no cuentan como colisiones:
#' se reconocen con la misma máscara que [perfilar()], con su política por
#' omisión o con la del `perfil` que se pase, y la casi-clave se mide sin ellos
#' —sus distintos, exactos y normalizados, y sus colisiones—. Una clave sana con
#' treinta documentos en `"SIN DATO"` no es una clave rota: le faltan treinta
#' documentos. `n_filas` sigue siendo el de la tabla.
#' La unicidad normalizada compara cada valor de texto por su clave de bytes,
#' la misma con que [perfilar()] cuenta `n_distintos_normalizados`: un valor
#' con marca `bytes` entra con cada byte alto escrito `\xHH` y no se pliega con
#' el mismo texto marcado UTF-8; `latin1` y UTF-8 del mismo texto entran igual.
#' Los vectores `double` sólo son candidatos si ninguno de sus valores finitos
#' tiene parte fraccionaria. Esto conserva identificadores enteros importados
#' desde archivos de texto y excluye importes, coordenadas y otras medidas. Los
#' vectores `integer64` se tratan como enteros semánticos.
#'
#' Dos claves simples se marcan como redundantes cuando sus contenidos son
#' idénticos —incluidas clase, atributos, ausencias y representación exacta—,
#' aunque tengan nombres distintos. Las columnas compuestas —matrices o
#' arreglos de más de una dimensión— y las listas que no son BLOB no se
#' interpretan como claves. Una columna BLOB —la clase `blob` o una lista de
#' `raw`, con `NULL` por faltante— sí: se compara por sus bytes, sus dos
#' formas son la misma columna y nunca es redundante con una de texto o de
#' números. Los pares también quedan en el atributo `claves_redundantes`.
#'
#' Una columna cuyo nombre se repite en la tabla no se analiza: una clave se
#' publica por el nombre de sus columnas, y ese nombre no diría cuál de las dos
#' identifica. Se avisa, y los nombres quedan en el atributo
#' `columnas_nombre_repetido`.
#'
#' @param datos Objeto que hereda de `data.frame`.
#' @param max_combinacion Máximo de columnas por combinación, entre 1 y 3.
#' @param normalizar Perfil de comparación. `NULL` hereda el perfil de
#'   `perfil`, pero las claves se siguen descubriendo por identidad exacta.
#' @param perfil Perfil producido por [perfilar()] para heredar la comparación
#'   y la política de faltantes disfrazados —`sentinelas_numericos` y
#'   `cadenas_ausencia`—. La tabla se lee con esa ausencia declarada en `NA`,
#'   como la lee el perfil: una columna con una celda declarada tiene una
#'   ausencia y no es clave exacta.
#'
#' @return Data frame de claves candidatas y casi-claves con las columnas
#'   combinadas, cantidad de columnas, marcas de redundancia, `casi_clave`,
#'   `unicidad_exacta` y `unicidad_normalizada`. Las columnas de colisiones
#'   publican sus valores, frecuencias y la concentración observada. Las claves
#'   exactas conservan `casi_clave = FALSE`; una fila con `casi_clave = TRUE`
#'   es un diagnóstico que requiere corregir o confirmar, no una clave válida.
#' @export
#' @seealso [detectar_dependencias()], [detectar_relaciones()]
#'
#' @examples
#' detectar_claves(data.frame(id = 1:4, grupo = c("a", "a", "b", "b")))
detectar_claves <- function(datos, max_combinacion = 3, normalizar = NULL,
                            perfil = NULL) {
  .validar_datos_tabla(datos)
  datos <- .tabla_del_perfil(datos, perfil)
  # La misma entrada que el perfil: un nivel `NA` de un factor es un faltante y
  # un `POSIXlt` es el instante de su `POSIXct`. Sin esto, un codigo unico
  # salvo una fila en el nivel `NA` salia clave exacta con 40 distintos, y
  # `perfilar(clave = )` la refutaba con 1 faltante y 39 distintos.
  # Ver `.normalizar_columnas_entrada()`.
  # Un BLOB se busca como clave por sus bytes (`.blob_como_clave()`), pero la
  # redundancia entre dos columnas se decide sobre la tabla original: escrito
  # como clave, el BLOB `01` era identico a un texto `b:01`.
  entrada <- .normalizar_columnas_entrada(datos)
  datos <- .blob_como_clave(entrada)
  normalizacion_resuelta <- .resolver_normalizacion(normalizar, perfil)
  if (length(max_combinacion) != 1L || is.na(max_combinacion) ||
      max_combinacion < 1L || max_combinacion > 3L) {
    .detener("`max_combinacion` debe ser un entero entre 1 y 3.", call. = FALSE)
  }
  # Los nombres publicados son los de la tabla. La forma unica queda reservada
  # para nombres de listas internas; agregar el sufijo de `make.unique()` a una
  # clave publica puede inventar una columna que no existe.
  nombres <- names(datos)
  encontradas <- list()
  casi_encontradas <- list()
  k <- 0L
  # Una columna cuyo nombre se repite no entra: la clave se publica por nombre, y
  # ese nombre no dice cual de las dos identifica. Se declara y se avisa.
  repetidos <- .nombres_repetidos(nombres)
  analizables <- which(!repetidos & !vapply(datos, function(x) {
    is.list(x) || .es_columna_compuesta(x) ||
      !isTRUE(.resumen_tipo_candidato_clave(x)$es_candidato)
  }, logical(1L)))
  limite <- min(floor(max_combinacion), length(analizables))

  if (nrow(datos) > 0L && limite > 0L) {
    for (tamano in seq_len(limite)) {
      # Una combinacion que contiene una clave simple no es minima, y no se
      # prueba: se arma sin esas columnas en vez de armarla entera y
      # descartarla. Con 100 copias de un identificador se armaban 161.700
      # ternas, cada una comparada contra las 100 claves -36 s-, y con 1.000
      # copias `combn()` no entraba en memoria. Las combinaciones que quedan
      # salen en el mismo orden relativo, asi que la salida es la misma.
      simples_encontradas <- unlist(
        encontradas[lengths(encontradas) == 1L], use.names = FALSE
      )
      candidatas <- if (tamano == 1L) analizables else {
        setdiff(analizables, simples_encontradas)
      }
      compuestas <- encontradas[lengths(encontradas) > 1L]
      # `combn()` sobre un solo numero `k` combina `seq_len(k)`: con una sola
      # columna analizable en la posicion 3, probaba como clave las columnas 1 y
      # 2, que el filtro habia excluido -un importe con decimales, una lista-, y
      # la respuesta dependia del orden de las columnas.
      combinaciones <- if (length(candidatas) < tamano) {
        list()
      } else if (length(candidatas) == 1L) {
        list(candidatas)
      } else {
        utils::combn(candidatas, tamano, simplify = FALSE)
      }
      for (combinacion in combinaciones) {
        contiene_clave <- any(vapply(compuestas, function(clave) {
          all(clave %in% combinacion)
        }, logical(1L)))
        if (!contiene_clave && .es_clave(datos, combinacion)) {
          k <- k + 1L
          encontradas[[k]] <- combinacion
        }
      }
    }
    simples <- unlist(encontradas[lengths(encontradas) == 1L])
    casi_encontradas <- lapply(analizables, function(i) {
      # La mascara cuesta una inferencia de tipo: no se paga donde la
      # casi-clave no puede salir -una clave exacta no tiene colisiones, y con
      # menos de `.min_filas_casi_clave` filas no se evalua-.
      columna <- if (i %in% simples || NROW(datos[[i]]) < .min_filas_casi_clave) {
        list(tipo = NULL, disfrazados = NULL)
      } else {
        .contexto_casi_clave(datos[[i]], perfil, columna = names(datos)[[i]])
      }
      resumen <- .resumen_casi_clave(
        datos[[i]], tipo_implicito = columna$tipo,
        disfrazados = columna$disfrazados
      )
      if (isTRUE(resumen$es_casi_clave)) {
        list(indices = i, resumen = resumen, disfrazados = columna$disfrazados)
      } else NULL
    })
    casi_encontradas <- Filter(Negate(is.null), casi_encontradas)
  }

  indices_simples <- unlist(encontradas[lengths(encontradas) == 1L], use.names = FALSE)
  redundantes <- .pares_redundantes(entrada, indices_simples, nombres)
  # Las equivalentes de cada clave simple, buscadas una vez: con k copias hay
  # k (k - 1) / 2 pares, y normalizarlos y recorrerlos para cada clave costaba
  # del orden de k^3. Las filas de cada extremo quedan en el orden de los pares.
  clave_par_1 <- .nombres_para_operar(redundantes$columna_1)
  clave_par_2 <- .nombres_para_operar(redundantes$columna_2)
  unicas_par_1 <- unique(clave_par_1)
  unicas_par_2 <- unique(clave_par_2)
  filas_par_1 <- split(seq_along(clave_par_1), match(clave_par_1, unicas_par_1))
  filas_par_2 <- split(seq_along(clave_par_2), match(clave_par_2, unicas_par_2))
  equivalentes_de <- function(nombre) {
    clave <- .nombres_para_operar(nombre)
    j1 <- match(clave, unicas_par_1)
    j2 <- match(clave, unicas_par_2)
    c(
      if (!is.na(j1)) redundantes$columna_2[filas_par_1[[j1]]],
      if (!is.na(j2)) redundantes$columna_1[filas_par_2[[j2]]]
    )
  }
  entradas <- c(
    lapply(encontradas, function(indices) {
      list(indices = indices, casi_clave = FALSE, resumen = NULL)
    }),
    lapply(casi_encontradas, function(x) {
      list(
        indices = x$indices, casi_clave = TRUE, resumen = x$resumen,
        disfrazados = x$disfrazados
      )
    })
  )
  if (!length(entradas)) {
    resultado <- data.frame(
      columnas = character(), n_columnas = integer(), n_filas = integer(),
      redundante = logical(), equivalente_a = character(),
      casi_clave = logical(),
      unicidad_exacta = logical(), unicidad_normalizada = logical(),
      n_distintos_exactos = integer(), n_distintos_normalizados = integer(),
      n_valores_colisionados = integer(), n_filas_en_colision = integer(),
      n_duplicados_excedentes = integer(),
      concentracion_colisiones = numeric(), colisiones = character(),
      stringsAsFactors = FALSE
    )
  } else {
    resultado <- do.call(rbind, lapply(entradas, function(entrada) {
      indices <- entrada$indices
      es_casi_clave <- entrada$casi_clave
      resumen <- entrada$resumen
      nombres_clave <- nombres[indices]
      relacionadas <- character()
      if (!es_casi_clave && length(indices) == 1L && nrow(redundantes)) {
        relacionadas <- as.character(equivalentes_de(nombres_clave))
      }
      # Una casi-clave se mide sin sus faltantes disfrazados, y la unicidad
      # normalizada de la misma fila tambien: contada sobre la columna entera
      # daba mas distintos normalizados que exactos.
      filas_medidas <- if (es_casi_clave && length(entrada$disfrazados)) {
        !(!is.na(entrada$disfrazados) & entrada$disfrazados)
      } else rep(TRUE, nrow(datos))
      normalizada <- .resumen_clave_normalizada(
        datos[filas_medidas, , drop = FALSE], indices, nombres,
        normalizacion_resuelta
      )
      exactos <- if (es_casi_clave) {
        resumen$n_distintos
      } else if (nrow(datos)) {
        seleccion <- .seleccionar_columnas(datos, indices)
        completos <- !apply(.matriz_ausentes(seleccion), 1L, any)
        if (length(indices) == 1L) {
          length(unique(datos[[indices[[1L]]]][completos]))
        } else {
          combinado <- .pegar_clave_compuesta(
            lapply(seleccion, function(x) x[completos])
          )
          length(unique(combinado))
        }
      } else 0L
      data.frame(
        columnas = .pegar_nombres(nombres_clave),
        n_columnas = length(indices),
        n_filas = nrow(datos),
        redundante = length(relacionadas) > 0L,
        equivalente_a = paste(relacionadas, collapse = ", "),
        casi_clave = es_casi_clave,
        unicidad_exacta = !es_casi_clave,
        unicidad_normalizada = normalizada$unicidad,
        n_distintos_exactos = exactos,
        n_distintos_normalizados = normalizada$distintos,
        n_valores_colisionados = if (es_casi_clave) {
          resumen$n_valores_colisionados
        } else 0L,
        n_filas_en_colision = if (es_casi_clave) {
          resumen$n_filas_en_colision
        } else 0L,
        n_duplicados_excedentes = if (es_casi_clave) {
          resumen$n_duplicados_excedentes
        } else 0L,
        concentracion_colisiones = if (es_casi_clave) {
          resumen$concentracion_colisiones
        } else NA_real_,
        colisiones = if (es_casi_clave) {
          .evidencia_colisiones_casi_clave(resumen)
        } else "",
        stringsAsFactors = FALSE
      )
    }))
    rownames(resultado) <- NULL
  }
  class(resultado) <- c("claves_candidatas", "data.frame")
  attr(resultado, "claves_redundantes") <- redundantes
  attr(resultado, "normalizacion") <- .normalizacion_resumen(normalizacion_resuelta)
  sin_analizar <- nombres[repetidos]
  sin_analizar <- sin_analizar[!duplicated(.nombres_para_operar(sin_analizar))]
  attr(resultado, "columnas_nombre_repetido") <- sin_analizar
  if (length(sin_analizar)) {
    .avisar(
      "No se buscaron claves en ", length(sin_analizar), " nombre",
      if (length(sin_analizar) > 1L) "s" else "", " de columna repetido",
      if (length(sin_analizar) > 1L) "s" else "", " (",
      paste0("`", .marcar_para_exhibir(sin_analizar), "`", collapse = ", "),
      "): una clave se nombra por sus columnas, y ese nombre no dice cu\u00e1l es. ",
      "Renombrarlas -por ejemplo con `make.unique()`- y volver a buscar.",
      call. = FALSE
    )
  }
  resultado
}

.valores_relacion <- function(x) {
  # Un BLOB se compara por sus bytes: `as.character()` lo escribe como
  # `blob[1 B]`, asi que dos BLOB sin ningun valor comun daban el mismo texto.
  # Su clave (`.claves_blob()`) solo se compara con la de otro BLOB: un BLOB y
  # una columna que no lo es no se comparan (`.mismo_lado_blob()`).
  if (.es_columna_blob(x)) return(.claves_blob(x))
  if (inherits(x, "POSIXt")) {
    # `format(tz = "UTC")` no convierte un `POSIXlt`: lo escribe en la zona en
    # que se descompuso, asi que el mismo instante en `POSIXlt` local y en
    # `POSIXct` UTC daba dos claves. Medido. Se pasa por el
    # instante antes de escribir.
    x <- as.POSIXct(x)
    return(.completar_texto_temporal(.escritura_exacta_temporal(
      format(x, "%Y-%m-%d %H:%M:%S", tz = "UTC"), as.numeric(x)
    ), as.numeric(x), "segundos desde 1970"))
  }
  if (inherits(x, "Date")) {
    return(.completar_texto_temporal(
      .escritura_exacta_temporal(format(x, "%Y-%m-%d"), as.numeric(x)),
      as.numeric(x), "d\u00edas desde 1970"
    ))
  }
  # Una duracion se compara por su valor, como el doble que es. Con la clase,
  # `match()` y `%in%` la pasan por `as.character()` -15 cifras-, y
  # `distribucion_valores()` juntaba `0.1 + 0.2` con `0.3` en un solo grupo y
  # agregaba una fila `NA` con frecuencia 0. La unidad es una sola
  # por columna: no distingue valores dentro de ella.
  if (inherits(x, "difftime")) x <- as.double(unclass(x))
  analisis <- .texto_analizable(x)
  valores <- analisis$valores
  if (!is.character(valores)) return(valores)
  claves <- .nombres_para_operar(valores)
  # Un texto con bytes invalidos SIN declarar -lo que deja un `read.csv()` de un
  # archivo latin1- sale de `.texto_analizable()` como `NA`, y aca se compara:
  # la relacion lo sacaba del denominador, el referencial hacia del `NA` un
  # nivel -todo invalido del objetivo casaba con cualquier invalido del padron-
  # y las dependencias juntaban los invalidos en un solo grupo. Medido: el
  # padron {Ana, Mar<ed>a} declaraba conforme a `Jos<e9>`, y dos
  # tablas con una sola fila en comun publicaban coberturas 1 y 1.
  #
  # Es el mismo arreglo que `.resumen_clave_normalizada()`: lo que no se puede
  # leer como texto se compara por sus bytes, que es lo que hacen `%in%` y
  # `unique()` de R. `.nombres_para_operar()` ya tiene esa clave -inyectiva y
  # reservada, `<lupa-byte:...>`- y se le pasa el valor ORIGINAL.
  invalidos <- which(analisis$invalidos)
  if (length(invalidos)) {
    claves[invalidos] <- .nombres_para_operar(as.character(x)[invalidos])
  }
  claves
}

# Un instante se escribia al segundo y una fecha al dia: dos instantes del mismo
# segundo eran el mismo valor. Y la poda por rangos disjuntos usa el numero sin
# truncar, asi que la respuesta dependia de los vecinos: medido,
# `a = t0 + 0.2` contra `b = t0 + 0.7` salia `sin_coincidencias` por la poda, y
# agregando `t0 + 0.9` a `a` -el mismo valor de `b`- salia `m:1` con cobertura
# 1. Las dependencias agrupaban los dos instantes de cada segundo y no omitian
# una columna que es clave, y el referencial declaraba conforme un instante que
# el padron no tenia.
#
# Se conserva la escritura al segundo -o al dia- cuando no hay fraccion, que es
# como un texto puede coincidir con una fecha, y si la hay se le agrega la
# fraccion EXACTA: `x - floor(x)` no redondea, y `format()` escribe el piso, asi
# que el segundo mas su fraccion vuelve al valor. `%OS6` no alcanza: funde dos
# instantes a un microsegundo -medido, `t0` y `t0 + 1e-6` dan la misma cadena-.
.escritura_exacta_temporal <- function(texto, numero) {
  fraccion <- numero - floor(numero)
  con_fraccion <- !is.na(texto) & is.finite(numero) & fraccion != 0
  if (any(con_fraccion)) {
    etiqueta <- .etiqueta_numero_reversible(fraccion[con_fraccion])
    # Una fraccion chica sale con exponente -`9.5367431640625e-07`-; se escribe
    # en decimal corriendo la coma, sin redondear ninguna cifra.
    con_exponente <- grepl("e", etiqueta, fixed = TRUE, useBytes = TRUE)
    if (any(con_exponente)) {
      etiqueta[con_exponente] <- vapply(
        strsplit(etiqueta[con_exponente], "e", fixed = TRUE),
        function(partes) {
          cifras <- sub(".", "", partes[[1L]], fixed = TRUE)
          ceros <- -as.integer(partes[[2L]]) - 1L
          paste0("0.", strrep("0", max(ceros, 0L)), cifras)
        }, character(1L)
      )
    }
    texto[con_fraccion] <- paste0(
      texto[con_fraccion], sub("^0[.]", ".", etiqueta)
    )
  }
  texto
}

.familia_relacion <- function(x) {
  if (inherits(x, "POSIXt")) return("fecha-hora")
  if (inherits(x, "Date")) return("fecha")
  if (inherits(x, "integer64") || is.integer(x) || is.double(x)) {
    return("numerica")
  }
  if (is.factor(x) || is.character(x)) return("texto")
  if (is.logical(x)) return("logica")
  .tipo_declarado(x)
}

.rango_relacion <- function(x, familia) {
  if (!familia %in% c("numerica", "fecha", "fecha-hora")) {
    return(c(minimo = NA_real_, maximo = NA_real_))
  }
  valores <- tryCatch(as.numeric(x[!is.na(x)]), error = function(e) NULL)
  if (is.null(valores) || !length(valores) || any(!is.finite(valores))) {
    return(c(minimo = NA_real_, maximo = NA_real_))
  }
  c(minimo = min(valores), maximo = max(valores))
}

.rango_relacion_sin_evidencia <- function() {
  c(minimo = NA_real_, maximo = NA_real_)
}

# Una columna que no tiene UN valor comparable por fila no entra a un
# diagnostico que compara valores entre columnas: se declara, con su motivo, y
# el diagnostico sigue. Es la regla de las relaciones entre tablas y de las
# senales redundantes, escrita una sola vez.
#
#   - Una columna compuesta -matriz, tabla anidada, valores que no se escriben
#     como texto- no tiene un valor por fila. La matriz se comparaba por sus
#     ELEMENTOS -seis valores para tres filas- y publicaba una relacion `1:1`
#     con cobertura 0,5; la `vctrs_rcrd` abortaba.
#   - Una lista que las etapas de texto no evaluan -de vectores, de geometrias,
#     de `NULL`- tampoco: la relacion la contaba sin coincidencias, que es una
#     respuesta, y la senal abortaba con un error crudo de R.
#   - Una magnitud con unidad (`units`) no se compara por su numero: el mismo
#     numero en otra unidad es otro valor. Su aritmetica abortaba al mezclarla
#     con un numero sin unidad (`abs(x) < 2^63`) o con otra unidad -medido:
#     `detectar_relaciones()` abortaba aunque la columna no fuera
#     candidata-. Es la decision de los validadores: se pregunta por
#     la clase antes de operar con la magnitud.
.columna_no_comparable <- function(x) {
  # Un BLOB tiene un valor por fila -sus bytes-, de cualquier largo.
  if (.es_columna_blob(x)) return(NULL)
  if (.es_columna_compuesta(x)) {
    return(list(
      motivo = "columna_no_comparable",
      detalle = paste0(
        "la columna (", .tipo_declarado(x), ") no tiene un valor por fila: ",
        "guarda varios componentes o valores que no se escriben como texto; ",
        "separarlos en columnas y volver a comparar"
      )
    ))
  }
  if (is.list(x) && !.analizable_como_texto(x)) {
    return(list(
      motivo = "columna_no_comparable",
      detalle = paste0(
        "la columna es una lista de objetos (", .tipo_declarado(x), ") y no ",
        "tiene un valor escalar por fila"
      )
    ))
  }
  if (inherits(x, "units")) {
    return(list(
      motivo = "columna_no_comparable",
      detalle = paste0(
        "la columna es una magnitud con unidad (", .unidad_declarada(x),
        "): el mismo n\u00famero en otra unidad es otro valor; convertirla a un ",
        "n\u00famero en una unidad expl\u00edcita y volver a comparar"
      )
    ))
  }
  NULL
}

# La identidad con que una columna se compara con otra, una por fila: el valor
# escrito de modo que dos iguales coincidan aunque los guarden clases distintas.
# La usan el resumen de la columna -de donde salen la cobertura y los conteos de
# huerfanos- y la traza que nombra las filas huerfanas. Tiene que ser la misma
# en los dos: con otra, la traza nombraria filas que el conteo no conto.
.identidad_relacion <- function(x) {
  .texto_identidad(.valores_relacion(x))
}

.resumir_columna_relacion <- function(x, rango = NULL, origen_rango = NULL) {
  no_comparable <- .columna_no_comparable(x)
  if (!is.null(no_comparable)) {
    return(list(
      unicos = character(), frecuencias = integer(), n_filas = 0L,
      unico = FALSE, n_distintos = NA_integer_, familia = "no_comparable",
      rango = .rango_relacion_sin_evidencia(),
      origen_rango = "no_disponible", no_comparable = no_comparable
    ))
  }
  # Por su valor, como el camino referencial: el mismo numero guardado como
  # `integer64` en una tabla y como doble en la otra -100000 y 1e5- no se
  # encontraba, y la cobertura de una clave foranea daba 0 sobre 2 de 3.
  # Medido.
  valores <- .identidad_relacion(x)
  valores_completos <- valores[!is.na(valores)]
  familia <- .familia_relacion(x)
  if (is.null(origen_rango)) {
    # En memoria `x` es la columna completa; en una coleccion el rango llega
    # separado y declara si proviene del universo o si no pudo medirse.
    rango <- .rango_relacion(x, familia)
    origen_rango <- "columna_completa"
  }
  # `unique()` se calculaba dos veces sobre la columna entera, una por cada
  # campo, y esta funcion corre una vez por columna de cada una de las dos
  # tablas, asi que el sobrecosto se multiplica por el ancho. Medido sobre
  # 500.000 filas con 200.000 distintos: 0,028 s contra 0,014 s por columna.
  unicos <- unique(valores_completos)
  # **La cobertura se estimaba con una muestra sistematica y la muestra podia
  # alinearse con los datos.** Medido: `tabla1` con 200.000 `id` y `tabla2` con
  # los 100.000 que la muestra iba a tomar publicaba cobertura 1 contra 0,5
  # real, en la misma fila que decia `1:1` y `n_valores_comunes = 100000`
  # -tres campos que obligan a 0,5-. La cardinalidad y los valores comunes ya
  # se calculaban sobre las columnas completas, y con las frecuencias de cada
  # valor distinto la cobertura por filas tambien sale exacta: una pasada mas
  # por columna -entre una decima y un cuarto de lo que cuesta este resumen,
  # medido sobre un millon de filas- y, por par, menos que `intersect()`. No
  # hay nada que estimar.
  frecuencias <- tabulate(match(valores_completos, unicos),
                          nbins = length(unicos))
  list(
    unicos = unicos,
    frecuencias = frecuencias,
    n_filas = length(valores_completos),
    unico = anyDuplicated(valores_completos) == 0L,
    n_distintos = length(unicos),
    familia = familia,
    rango = rango,
    origen_rango = origen_rango
  )
}

# La proporcion de filas no ausentes de `x` cuyo valor existe en `y`, exacta:
# las frecuencias de los valores de `x` que tambien estan en `y`. `presentes`
# es la mascara de esos valores: quien ya la tiene la pasa, porque de ella salen
# tambien los huerfanos y calcularla es lo caro del par.
.conteo_cobertura_relacion <- function(x, y, presentes = x$unicos %in% y$unicos) {
  denominador <- as.numeric(x$n_filas)
  if (!denominador) {
    return(list(numerador = 0, denominador = 0, cobertura = NA_real_))
  }
  numerador <- as.numeric(sum(x$frecuencias[presentes]))
  list(
    numerador = numerador,
    denominador = denominador,
    cobertura = numerador / denominador
  )
}

.cobertura_relacion <- function(x, y, presentes = x$unicos %in% y$unicos) {
  .conteo_cobertura_relacion(x, y, presentes)$cobertura
}

# Cobertura referencial de una clave foranea contra su referencia, usando el
# mismo resumen y conteo que `detectar_relaciones()`.
.cobertura_referencial_par <- function(pk, fk, muestra = Inf) {
  .validar_muestra(muestra)
  x <- .resumir_columna_relacion(pk)
  y <- .resumir_columna_relacion(fk)
  if (setequal(c(x$familia, y$familia), c("fecha", "fecha-hora")) ||
      !is.null(x$no_comparable) || !is.null(y$no_comparable)) {
    return(list(
      cobertura = NA_real_, numerador = NA_real_,
      denominador = as.numeric(y$n_filas)
    ))
  }
  .conteo_cobertura_relacion(y, x)
}

# Lo que la cobertura deja afuera: los valores de `x` que no estan en la otra
# columna y las filas que ocupan. Es el complemento exacto de la cobertura
# -misma mascara, mismas frecuencias-, asi que un ausente no es huerfano: no
# entra en el denominador de la cobertura y tampoco se cuenta aca.
.huerfanos_relacion <- function(x, presentes) {
  list(
    valores = x$unicos[!presentes],
    n_valores = sum(!presentes),
    n_filas = sum(x$frecuencias[!presentes])
  )
}

# Las filas huerfanas de un lado, con la forma de la trazabilidad de un
# hallazgo: indices en la tabla que se recibio, en su orden, hasta `limite`.
#
# Ubicarlas cuesta una pasada mas por la columna -el resumen no guarda ningun
# vector del largo de la tabla-, y en un par de columnas sin relacion casi
# todas las filas son huerfanas. Por eso solo se ubican en el lado casi
# cubierto, con cobertura de `umbral_cobertura` a menos de 1: es donde una fila
# huerfana es una excepcion que alguien va a ir a mirar. Por debajo del umbral
# la traza declara por que no las trae y conserva el total, que ya esta contado.
#
# Esta funcion decide lo que se sabe sin mirar la columna. Cuando hay que
# ubicar filas devuelve la traza con los indices en cero -del mismo tamano que
# la verdadera, que depende solo del conteo y del tope- y `ubicar = TRUE`: las
# ubica despues `.ubicar_huerfanas_relacion()`, una pasada por columna y no
# por par. Recalcular la identidad en cada par costaba, medido sobre 200.000
# filas y tres columnas por tabla con `umbral_cobertura = 0`, 17 pasadas donde
# alcanzan 6, y casi triplicaba el tiempo de la funcion.
#
# No lleva valores, a proposito: un indice no dice nada de la celda, y el valor
# de una columna que se compara con otra suele ser un identificador.
.traza_huerfanas_relacion <- function(huerfanos, cobertura, umbral_cobertura,
                                      limite) {
  if (!huerfanos$n_filas) {
    return(list(
      traza = .trazabilidad_indices(integer(), "completo", limite),
      ubicar = FALSE
    ))
  }
  if (cobertura < umbral_cobertura) {
    return(list(
      traza = .trazabilidad_vacia(
        total = huerfanos$n_filas, alcance = "cobertura_bajo_umbral",
        limite = limite
      ),
      ubicar = FALSE
    ))
  }
  list(
    traza = .trazabilidad_indices(integer(huerfanos$n_filas), "completo", limite),
    ubicar = TRUE
  )
}

# Las filas cuya identidad es uno de los valores huerfanos. `identidad` es la de
# `.identidad_relacion()` sobre la misma columna que resumio el par; los
# valores no traen ausentes -el resumen los saca antes-, asi que una fila
# ausente no coincide con ninguno.
.ubicar_huerfanas_relacion <- function(identidad, huerfanos, limite) {
  .trazabilidad_indices(
    which(identidad %in% huerfanos$valores), "completo", limite
  )
}

# La traza de un lado que no se comparo: no hay conteo ni filas que nombrar.
.traza_huerfanas_sin_comparar <- function(limite) {
  .trazabilidad_vacia(limite = limite)
}

# Las columnas de conteo de huerfanos de una fila del resultado, en un solo
# lugar: las arman igual el par comparado, el que se resuelve sin comparar y el
# que no se compara.
.columnas_huerfanos_relacion <- function(huerfanos_1 = NULL,
                                         huerfanos_2 = NULL) {
  conteo <- function(huerfanos, campo) {
    if (is.null(huerfanos)) NA_integer_ else huerfanos[[campo]]
  }
  list(
    n_filas_huerfanas_tabla1 = conteo(huerfanos_1, "n_filas"),
    n_filas_huerfanas_tabla2 = conteo(huerfanos_2, "n_filas"),
    n_valores_huerfanos_tabla1 = conteo(huerfanos_1, "n_valores"),
    n_valores_huerfanos_tabla2 = conteo(huerfanos_2, "n_valores")
  )
}

# Las mismas columnas sin filas, para los esquemas vacios de
# `detectar_relaciones()` y de `relaciones_coleccion()`: mismos nombres y misma
# clase que en una tabla con filas.
.columnas_huerfanos_relacion_vacias <- function() {
  lapply(.columnas_huerfanos_relacion(), function(columna) integer())
}

.normalizar_relleno_final_relacion <- function(x) {
  if (!is.character(x)) return(x)
  sub(" +$", "", x, perl = TRUE)
}

.rehacer_resumen_relleno_relacion <- function(x, resumen) {
  normalizado <- .normalizar_relleno_final_relacion(x)
  if (identical(normalizado, x)) return(resumen)
  .resumir_columna_relacion(
    normalizado, resumen$rango, resumen$origen_rango
  )
}

.validar_columnas_candidatas_relacion <- function(datos, columnas, lado) {
  nombres <- if (is.character(datos)) datos else names(datos)
  if (is.null(columnas)) return(nombres)
  if (!is.character(columnas) || !length(columnas) || anyNA(columnas) ||
      any(!nzchar(columnas))) {
    .detener(
      "`columnas_candidatas` para ", lado,
      " debe ser un vector de nombres no vac\u00edos.", call. = FALSE
    )
  }
  indices <- .indice_nombre(columnas, nombres)
  desconocidas <- columnas[is.na(indices)]
  if (length(desconocidas)) {
    .detener(
      "`columnas_candidatas` nombra columnas inexistentes en ", lado, ": ",
      paste(desconocidas, collapse = ", "), ".", call. = FALSE
    )
  }
  nombres[unique(indices)]
}

.resolver_columnas_candidatas_relacion <- function(columnas, n1, n2) {
  if (is.null(columnas)) return(list(tabla1 = n1, tabla2 = n2))
  if (!is.list(columnas) || length(columnas) != 2L) {
    .detener(
      "`columnas_candidatas` debe ser una lista con una entrada para cada tabla,",
      " en el orden `tabla1`, `tabla2`.", call. = FALSE
    )
  }
  nombres <- names(columnas)
  if (!is.null(nombres) && all(c("tabla1", "tabla2") %in% nombres)) {
    columnas <- columnas[c("tabla1", "tabla2")]
  }
  list(
    tabla1 = .validar_columnas_candidatas_relacion(
      n1, columnas[[1L]], "tabla1"
    ),
    tabla2 = .validar_columnas_candidatas_relacion(
      n2, columnas[[2L]], "tabla2"
    )
  )
}

# Hay dos clases de poda y no se pueden tratar igual.
#
# Una es **cierta**: dos columnas de la misma familia, con rangos numericos
# disjuntos y medidos sobre el mismo universo, no comparten ningun valor, y eso
# se sabe sin comparar. La respuesta es la misma que daria la comparacion
# -cero comunes, cobertura cero-, asi que saltearla es puro ahorro y la fila
# sale igual que siempre.
#
# La otra **no lo es**. Familias distintas parece decisivo y no lo es: una
# columna de texto puede guardar `"2020-01-05"` y coincidir con una de fecha, y
# una logica coincide con `"TRUE"` guardado como texto. Y la cardinalidad
# imposible no dice que no haya coincidencias: dice que no alcanzan el umbral,
# que es otra cosa. Podar por esas dos cambia lo que el objeto informa, asi que
# no se hace por omision, y cuando se pide, la fila sale como no comparada con
# su motivo en vez de desaparecer.
.poda_cierta_relacion <- function(x, y) {
  if (!identical(x$familia, y$familia)) return(NULL)
  if (!all(c(x$origen_rango, y$origen_rango) %in%
           c("columna_completa", "universo_db"))) {
    return(NULL)
  }
  rango_x <- x$rango
  rango_y <- y$rango
  if (!all(is.finite(c(rango_x, rango_y)))) return(NULL)
  if (rango_x[["maximo"]] >= rango_y[["minimo"]] &&
      rango_y[["maximo"]] >= rango_x[["minimo"]]) {
    return(NULL)
  }
  list(
    motivo = "rangos_disjuntos",
    detalle = .detalle_rangos_disjuntos(rango_x, rango_y)
  )
}

# El motivo de una poda es una EXPLICACION, y hasta el 2026-09-07 la explicacion
# publicaba los cuatro extremos crudos. Sobre una columna de documentos eso es
# una fuga: `perfilar()` y `perfilar_dbi()` enmascaran el minimo y el maximo de
# esa misma columna -salen `NA`- y por esta puerta salian literales, en texto,
# dentro del objeto devuelto. El minimo de una columna de documentos es el
# documento de una persona real, y el par minimo-maximo acota a los demas.
#
# Se aplica EL PISO, que es la definicion que el paquete ya tiene en un solo
# lugar: un valor de seis caracteres o mas no se publica. Es deliberadamente mas
# ancho que la regla completa -que ademas exige que la columna este clasificada
# como personal-, y la razon es que aca no hay clasificacion disponible:
# `relaciones_coleccion()` trabaja sobre un registro de tablas que no perfila, y
# clasificar por columna dentro de este bucle costaria mas que la poda que
# ahorra. El costo de ser mas ancho lo paga un monto de seis o mas caracteres,
# que sale como protegido en un texto explicativo; el par real sigue publicado
# en `cobertura_pares`. Enmascarar de mas en una explicacion es barato;
# publicar un documento de menos no lo es.
.detalle_rangos_disjuntos <- function(rango_x, rango_y) {
  # Se protege el RANGO entero, no cada extremo por separado. Enmascarar uno
  # solo publica el otro, y el par acota igual; ademas
  # `[[valor protegido], [valor protegido]]` no se lee.
  # Cada extremo con sus propias cifras y sin `scipen` ni `digits`, y con coma
  # decimal los extremos se separan con punto y coma, como en
  # `comparar_perfiles()`: con `OutDec = ","` salia `[0,10, 0,75]`.
  # Los dos rangos con el mismo separador: con `LC_NUMERIC` en coma solo los
  # extremos con fraccion la traen.
  extremos <- function(rango) {
    vapply(c(rango[["minimo"]], rango[["maximo"]]),
           .formatear_numero_publicado, character(1L))
  }
  textos_x <- extremos(rango_x)
  textos_y <- extremos(rango_y)
  separador <- .separador_rango_deriva(c(textos_x, textos_y))
  lado <- function(textos) {
    if (length(.valores_identificantes(textos))) {
      "[valor protegido]"
    } else {
      .texto_rango_deriva(textos[[1L]], textos[[2L]], separador = separador)
    }
  }
  paste0(lado(textos_x), " y ", lado(textos_y))
}

.poda_relacion <- function(x, y, umbral_cobertura) {
  if (!identical(x$familia, y$familia) &&
      !all(c(x$familia, y$familia) %in% "numerica")) {
    # El motivo dice lo que se midio -que las familias son distintas- y no lo
    # que no se midio. Se llamaba `tipos_incompatibles`, y esa etiqueta afirma
    # una incompatibilidad que el propio `.Rd` niega: "Familias distintas
    # parece decisivo y no lo es: una columna de texto puede guardar
    # '2020-01-05' y coincidir con una de fecha". Medido: ese mismo par da
    # `1:1` con un valor comun por el camino por omision, y con `podar = TRUE`
    # salia declarado incompatible. La poda es correcta y esta documentada; lo
    # que sobraba era la afirmacion del nombre.
    return(list(
      motivo = "familias_distintas",
      detalle = paste0("familias ", x$familia, " y ", y$familia)
    ))
  }
  # Misma cautela que en la poda de dependencias: la cobertura maxima posible
  # es `x$n_distintos / y$n_distintos`, y se compara dividiendo. Escrita como
  # `y * umbral > x`, con 25 distintos contra 7 y umbral 0,28, el producto da
  # 7.0000000000000009 y declara imposible un par cuya cobertura maxima vale
  # exactamente el umbral -o sea alcanzable-.
  #
  # Pero esa cota es de VALORES DISTINTOS, y la cobertura que se compara con el
  # umbral es por FILAS: ver `.cobertura_relacion()`. Un solo valor comun
  # puede cubrir casi todas las filas. Medido: `a = {1}` contra
  # `b` con 91 filas en 1 y nueve valores mas daba cobertura 0,91 y la poda la
  # declaraba "imposible" con umbral 0,9 -la FK se perdia con un motivo falso-.
  #
  # La cota por filas: de `y` pueden estar en `x` a lo sumo `x$n_distintos`
  # valores, asi que las filas cubiertas no superan las de sus
  # `x$n_distintos` valores MAS FRECUENTES. La cota de distintos queda como
  # filtro previo -es condicion necesaria: los k mas frecuentes de d valores
  # cubren al menos k/d de las filas- y la de filas, que cuesta una tabla de
  # frecuencias, solo se calcula cuando aquella dispara.
  if (umbral_cobertura > 0 && x$n_distintos > 0L && y$n_distintos > 0L &&
      y$n_filas &&
      x$n_distintos / y$n_distintos < umbral_cobertura) {
    frecuencias <- .sort_por_bytes(y$frecuencias, decreasing = TRUE)
    k <- min(x$n_distintos, length(frecuencias))
    cota <- sum(frecuencias[seq_len(k)]) / y$n_filas
    if (cota < umbral_cobertura) {
      return(list(
        motivo = "cardinalidades_imposibles",
        detalle = paste0(
          "con ", x$n_distintos,
          if (x$n_distintos == 1L) " distinto en tabla1, el valor m\u00e1s " else
            " distintos en tabla1, los valores m\u00e1s ",
          "frecuentes de tabla2 cubren a lo sumo ",
          .formatear_numero_publicado(signif(cota, 4)),
          " de sus filas, por debajo del umbral ",
          .formatear_numero_publicado(umbral_cobertura)
        )
      ))
    }
  }
  NULL
}

.podas_relacion_vacias <- function() {
  data.frame(
    columna_tabla1 = character(), columna_tabla2 = character(),
    motivo = character(), detalle = character(), stringsAsFactors = FALSE
  )
}

#' Detectar relaciones entre dos tablas
#'
#' Examina los pares de columnas declarados y describe su cardinalidad a partir
#' de la unicidad completa de cada lado. La cobertura `tabla1_en_tabla2` es la
#' proporción de valores no ausentes de la primera columna que existe en la
#' segunda; la cobertura inversa se informa de forma simétrica. Así se puede
#' escoger la dirección PK/FK sin imponerla de antemano.
#'
#' Los valores se comparan por su identidad. Los números, por su valor; los
#' instantes y las fechas también, con su fracción: dos instantes del mismo
#' segundo no coinciden, y un instante sin fracción se escribe al segundo
#' —`2020-01-01 10:00:00`— para que un texto con esa escritura lo encuentre.
#' Un texto con bytes que no son UTF-8 válido se compara por sus bytes, como
#' `%in%`: no es un ausente, y dos valores así distintos no coinciden.
#'
#' `columnas_candidatas` permite evitar la exploración de columnas que el usuario
#' sabe que no pueden participar. El costo crece con el producto de anchos: dos
#' tablas de treinta columnas son novecientas combinaciones por par de tablas, y
#' declarar cuáles pueden participar es lo que lo vuelve manejable.
#'
#' **Hay dos clases de poda y el paquete no las trata igual.** Dos columnas de
#' la misma familia con rangos numéricos disjuntos, medidos sobre la columna
#' completa o sobre el universo DBI, no comparten ningún valor, y eso se sabe sin
#' comparar: la fila sale como siempre —`sin_coincidencias`, con cobertura
#' cero— y la comparación se ahorra. Esa poda está siempre activa porque no
#' cambia lo que el objeto informa.
#'
#' Las otras dos sí lo cambiarían. Familias distintas parece decisivo y no lo
#' es: una columna de texto puede guardar `"2020-01-05"` y coincidir con una de
#' fecha. Y una cardinalidad imposible no dice que no haya coincidencias, dice
#' que no alcanzan `umbral_cobertura`, que es otra cosa. La cota es por filas,
#' como la cobertura: con `k` valores distintos en `tabla1`, las filas cubiertas
#' de `tabla2` no superan las de sus `k` valores más frecuentes. Por eso van detrás de
#' `podar = TRUE`, y cuando se aplican **el par no desaparece**: sale con
#' `cardinalidad = "sin_comparar"`, coberturas `NA` y su motivo en `motivo_poda`.
#' Un par que no se evaluó no es un par sin relación.
#'
#' Dos pares no se comparan nunca, con `podar` o sin él, porque la comparación
#' no daría una respuesta sino una falsa. Si una tabla tiene dos columnas con el
#' mismo nombre, el nombre no dice cuál de las dos es: sus pares salen
#' `sin_comparar` con `motivo_poda = "nombre_repetido"`. Y una fecha contra una
#' fecha-hora no comparte escritura —`2020-01-01` contra `2020-01-01 00:00:00`—, así
#' que ningún valor coincidiría aunque fueran los mismos días: el par sale con
#' `motivo_poda = "fecha_contra_instante"`. Convertir una de las dos a la clase de
#' la otra, con `tz` explícito, y volver a comparar.
#' Tampoco entra una columna que no tiene un valor comparable por fila: una
#' compuesta —matriz, tabla anidada, valores que no se escriben como texto,
#' como una `vctrs_rcrd`—, una lista de objetos —de vectores, de geometrías—
#' que no es BLOB o una magnitud con unidad (`units`), cuyo número sin la unidad
#' no es su valor. Sus pares salen `sin_comparar` con
#' `motivo_poda = "columna_no_comparable"`, y el detalle en `podas` dice cuál
#' de las tres es; la función sigue con las demás columnas.
#' Una columna BLOB —la clase `blob` o una lista de `raw`, con `NULL` por
#' faltante— se compara por sus bytes, y sus dos formas dan lo mismo. Contra
#' una columna que no es BLOB no comparte ningún valor, como en el motor,
#' aunque un texto escriba sus bytes: el par sale `sin_coincidencias` sin
#' compararse, y `podas` lo declara con `motivo = "blob_contra_otra_clase"`.
#'
#' Todas las podas, de las dos clases, quedan además en el atributo `podas` con
#' su motivo y su detalle.
#'
#' La cardinalidad, la cantidad de valores comunes y las dos coberturas se
#' calculan con ambas columnas completas: la cobertura cuenta las filas de cada
#' valor distinto, así que sale exacta por el costo de una pasada más por
#' columna, sin una muestra que pueda alinearse con los datos.
#'
#' **Las filas huérfanas.** Cada par comparado dice cuántas filas y cuántos
#' valores distintos de cada tabla no están en la otra:
#' `n_filas_huerfanas_tabla1`, `n_filas_huerfanas_tabla2`,
#' `n_valores_huerfanos_tabla1` y `n_valores_huerfanos_tabla2`. Es lo que la
#' cobertura deja afuera, contado sobre las mismas filas y con la misma
#' identidad: otra caja o un espacio al borde son otro valor. **Un ausente no
#' es huérfano**: no entra en el denominador de la cobertura y tampoco en estos
#' conteos, así que la cobertura de un lado es uno menos sus filas huérfanas
#' sobre sus filas no ausentes.
#'
#' `huerfanas_tabla1` y `huerfanas_tabla2` dicen además **cuáles** son, con la
#' forma de la trazabilidad de un hallazgo de [perfilar()]: una lista por par
#' con `indices_fila` —posiciones en la tabla que se recibió, en su orden—,
#' `total`, `mostrados`, `truncado`, `limite`, `estado` y `alcance`. Ubicarlas
#' cuesta una pasada más por la columna, y en dos columnas sin relación casi
#' todas las filas son huérfanas, así que sólo se ubican en el lado casi
#' cubierto: con cobertura de `umbral_cobertura` a menos de 1. Por debajo del
#' umbral la traza sale `no_disponible` con
#' `alcance = "cobertura_bajo_umbral"` y conserva el `total`. Sin filas
#' huérfanas no hay nada que ubicar: la traza sale vacía —`no_disponible`, con
#' `total` `NA`— junto a un conteo de cero. En un par `sin_comparar` los cuatro
#' conteos son `NA` y las trazas, `no_disponible` con `alcance = "no_evaluado"`.
#'
#' **Los valores huérfanos no se publican**, sólo sus filas. Un índice no dice
#' nada de la celda; el valor de una columna que se compara con otra suele ser
#' un identificador, y esta función no sabe si es un dato personal. Con las
#' filas el valor está a una línea, para quien tiene la tabla:
#' `tabla2$columna[indices]`.
#'
#' Se compara una columna contra una columna. Una clave compuesta se compara
#' componente por componente, y una combinación que no existe pero cuyos
#' componentes existen por separado no sale huérfana: para verla hay que pegar
#' los componentes en una columna de cada tabla y comparar ésa.
#'
#' @param tabla1,tabla2 Objetos que heredan de `data.frame`.
#' @param muestra Se conserva por compatibilidad y se valida como antes, pero ya
#'   no limita nada: las coberturas se calculan sobre todas las filas.
#' @param columnas_candidatas Lista de dos vectores de nombres, para `tabla1` y
#'   `tabla2`, que declara las columnas que pueden participar. `NULL` conserva
#'   la exploración completa por compatibilidad.
#' @param umbral_cobertura Umbral usado por la poda de cardinalidades
#'   imposibles, y cobertura mínima de un lado para ubicar sus filas huérfanas:
#'   por debajo se cuentan pero no se nombran.
#' @param podar Si se aplican las podas que cambiarían lo informado —tipos
#'   incompatibles y cardinalidades imposibles—. `FALSE` por omisión: sólo se
#'   aplica la poda cierta, que no cambia ninguna fila.
#' @param tope_memoria_mb Presupuesto de memoria para las filas comparadas, en
#'   megabytes. Las combinaciones pendientes se declaran como podas cuando se
#'   alcanza; `Inf` no limita el procesamiento. Los conteos y las trazas de
#'   filas huérfanas son parte de cada fila comparada y cuentan en el
#'   presupuesto.
#' @param max_filas_huerfanas Tope de índices de fila que conserva cada traza
#'   de filas huérfanas, como `max_filas_hallazgo` en [perfilar()]. Por defecto
#'   es `1000`; cuando se supera, el `estado` de la traza queda `truncada` y el
#'   `total` se conserva. `Inf` desactiva el tope.
#' @param .rangos Uso interno de [relaciones_coleccion()]. Lista nombrada por
#'   `tabla1` y `tabla2`, con rangos y su origen para cada columna. La poda por
#'   rangos solo acepta rangos de la columna completa o del universo DBI. Una
#'   columna cuya lectura no permite comparar exacto lo declara en
#'   `no_comparable`, y sus pares salen `sin_comparar` con ese motivo.
#' @param .rellenos_finales Uso interno de [relaciones_coleccion()]. Declara
#'   las columnas cuyo controlador compara ignorando espacios finales. Se aplica
#'   solo al par que tiene una columna declarada, para conservar la semantica de
#'   comparacion del motor sin convertir todas las columnas de texto.
#' @param .claves_almacenamiento Uso interno de [relaciones_coleccion()]. Lista
#'   nombrada por `tabla1` y `tabla2` con las columnas que llegan escritas con
#'   su clase de almacenamiento (una columna de SQLite que mezcla BLOB con otros
#'   tipos). En cada par que tiene una, la otra columna se escribe igual, y un
#'   BLOB solo aparea con un BLOB de los mismos bytes.
#' @param .trazar_huerfanas Uso interno. `FALSE` omite las columnas
#'   `huerfanas_tabla1` y `huerfanas_tabla2`, y la pasada por columna que
#'   cuestan; los cuatro conteos se calculan siempre.
#'
#' @return Data frame con `columna_tabla1`, `columna_tabla2`, `cardinalidad`
#'   —`1:1`, `1:m`, `m:1`, `m:m`, `sin_coincidencias` o `sin_comparar`—,
#'   `n_valores_comunes`,
#'   coberturas de integridad referencial en ambas direcciones y `motivo_poda`,
#'   que sólo tiene valor en los pares no comparados. Después, las filas
#'   huérfanas de cada lado: los conteos `n_filas_huerfanas_tabla1`,
#'   `n_filas_huerfanas_tabla2`, `n_valores_huerfanos_tabla1` y
#'   `n_valores_huerfanos_tabla2`, y las columnas-lista `huerfanas_tabla1` y
#'   `huerfanas_tabla2`, con una traza por par
#'   (`resultado$huerfanas_tabla2[[i]]$indices_fila`). Los atributos
#'   `filas_totales`, `filas_analizadas` y `muestreado` documentan el alcance:
#'   `filas_analizadas` son todas las filas y `muestreado` vale `FALSE`;
#'   `podas`, `n_pares_totales`, `n_pares_comparados` y `n_pares_podados`
#'   documentan qué se comparó y qué no.
#' @export
#' @seealso [detectar_claves()], [referencial()], [proponer_modelo()]
#'
#' @examples
#' personas <- data.frame(id = 1:3)
#' tramites <- data.frame(persona_id = c(1, 1, 3, 4))
#' detectar_relaciones(personas, tramites)
#'
#' # Con casi todos los trámites cubiertos, la traza nombra el que no lo está.
#' tramites <- data.frame(persona_id = c(rep(1:3, 6), 4))
#' relacion <- detectar_relaciones(personas, tramites)
#' relacion$n_filas_huerfanas_tabla2
#' relacion$huerfanas_tabla2[[1]]$indices_fila
detectar_relaciones <- function(tabla1, tabla2, muestra = 1e5,
                                columnas_candidatas = NULL,
                                umbral_cobertura = 0.9,
                                podar = FALSE,
                                tope_memoria_mb = Inf,
                                max_filas_huerfanas = 1000L, .rangos = NULL,
                                .rellenos_finales = NULL,
                                .trazar_huerfanas = TRUE,
                                .claves_almacenamiento = NULL) {
  if (!inherits(tabla1, "data.frame") || !inherits(tabla2, "data.frame")) {
    .detener("`tabla1` y `tabla2` deben heredar de data.frame.", call. = FALSE)
  }
  tabla1 <- .tabla_base(tabla1)
  tabla2 <- .tabla_base(tabla2)
  if (!is.logical(podar) || length(podar) != 1L || is.na(podar)) {
    .detener("`podar` debe ser TRUE o FALSE.", call. = FALSE)
  }
  if (!is.numeric(umbral_cobertura) || length(umbral_cobertura) != 1L ||
      is.na(umbral_cobertura) || umbral_cobertura < 0 ||
      umbral_cobertura > 1) {
    .detener("`umbral_cobertura` debe estar entre 0 y 1.", call. = FALSE)
  }
  if (!is.numeric(tope_memoria_mb) || length(tope_memoria_mb) != 1L ||
      is.na(tope_memoria_mb) || tope_memoria_mb < 0) {
    .detener("`tope_memoria_mb` debe ser un n\u00famero no negativo.", call. = FALSE)
  }
  # El tope de la traza es el de `max_filas_hallazgo` de `perfilar()`: un entero
  # positivo o `Inf`.
  max_filas_huerfanas <- .validar_limite_duplicados(
    max_filas_huerfanas, "max_filas_huerfanas"
  )
  trazar <- isTRUE(.trazar_huerfanas)
  .validar_muestra(muestra)
  nombres_1 <- names(tabla1)
  nombres_2 <- names(tabla2)
  candidatas <- .resolver_columnas_candidatas_relacion(
    columnas_candidatas, nombres_1, nombres_2
  )
  # Un nombre que la tabla repite aparece una sola vez entre las candidatas: sus
  # pares no se comparan -ver abajo- y dos filas iguales no dirian mas.
  candidatas <- lapply(candidatas, function(nombres) {
    nombres[!duplicated(.nombres_para_operar(nombres))]
  })
  if (!is.null(.rangos) && (!is.list(.rangos) ||
      !all(c("tabla1", "tabla2") %in% names(.rangos)))) {
    .detener(
      "`.rangos` debe declarar entradas `tabla1` y `tabla2`.",
      call. = FALSE
    )
  }
  relleno_de <- function(lado, nombre) {
    if (is.null(.rellenos_finales) ||
        (!is.list(.rellenos_finales[[lado]]) &&
         !is.character(.rellenos_finales[[lado]]) &&
         !is.logical(.rellenos_finales[[lado]]))) return(FALSE)
    marcadas <- .rellenos_finales[[lado]]
    if (is.logical(marcadas) && !is.null(names(marcadas))) {
      return(isTRUE(marcadas[[nombre]]))
    }
    nombre %in% as.character(marcadas)
  }
  # Las columnas que la lectura escribio con su clase de almacenamiento: ver
  # `.clave_almacenamiento_dbi()`.
  clave_de <- function(lado, nombre) {
    marcadas <- .claves_almacenamiento[[lado]]
    length(marcadas) > 0L && any(.nombres_presentes(nombre, marcadas))
  }
  todo_texto <- isTRUE(.rellenos_finales$todo_texto)
  motor_relleno <- if (!is.null(.rellenos_finales$motor)) {
    as.character(.rellenos_finales$motor[[1L]])
  } else NA_character_
  tipo_de_relleno <- function(lado, nombre) {
    tipos <- .rellenos_finales$tipos[[lado]]
    if (is.null(tipos) || !length(tipos)) return(NA_character_)
    indice <- .indice_nombre(nombre, names(tipos))
    if (is.na(indice)) return(NA_character_)
    .minusculas_ascii(trimws(as.character(tipos[[indice]])))
  }
  normalizar_relleno_de <- function(lado, nombre) {
    if (isTRUE(todo_texto)) return(TRUE)
    if (identical(motor_relleno, "postgresql")) {
      tipo <- tipo_de_relleno(lado, nombre)
      tipo <- sub("\\(.*", "", tipo)
      return(tipo %in% c(
        "bpchar", "char", "character", "varchar", "character varying"
      ))
    }
    relleno_de(lado, nombre)
  }
  rango_de <- function(lado, nombre) {
    if (is.null(.rangos)) return(NULL)
    disponibles <- .rangos[[lado]]
    especificacion <- if (is.list(disponibles)) {
      disponibles[[nombre]]
    } else NULL
    if (is.list(especificacion) &&
        !is.null(especificacion$rango) &&
        !is.null(especificacion$origen)) {
      return(especificacion)
    }
    list(
      rango = .rango_relacion_sin_evidencia(),
      origen = "no_disponible"
    )
  }
  indices_1 <- .indice_nombre(candidatas$tabla1, nombres_1)
  indices_2 <- .indice_nombre(candidatas$tabla2, nombres_2)
  columnas_1 <- lapply(indices_1, function(i) {
    especificacion <- rango_de("tabla1", nombres_1[[i]])
    if (is.null(especificacion)) {
      .resumir_columna_relacion(tabla1[[i]])
    } else {
      .resumir_columna_relacion(
        tabla1[[i]], especificacion$rango,
        especificacion$origen
      )
    }
  })
  columnas_2 <- lapply(indices_2, function(i) {
    especificacion <- rango_de("tabla2", nombres_2[[i]])
    if (is.null(especificacion)) {
      .resumir_columna_relacion(tabla2[[i]])
    } else {
      .resumir_columna_relacion(
        tabla2[[i]], especificacion$rango,
        especificacion$origen
      )
    }
  })
  filas <- list()
  podas <- list()
  memoria_mb <- 0
  comparadas <- 0L
  presupuesto_agotado <- FALSE
  # Las trazas de las filas huerfanas van aparte de `filas`, una por par y por
  # lado, y se pegan al final como columnas-lista: `rbind()` de las filas no
  # tiene que cargar con ellas.
  trazas_1 <- list()
  trazas_2 <- list()
  sin_traza <- .traza_huerfanas_sin_comparar(max_filas_huerfanas)
  # Las trazas cuyas filas hay que ubicar, por lado: se ubican despues del
  # recorrido, agrupadas por columna, con una sola pasada de identidad por
  # columna -ver `.traza_huerfanas_relacion()`-.
  por_ubicar_1 <- list()
  por_ubicar_2 <- list()
  # La traza de un lado de la fila `fila`. Devuelve la traza que va al
  # resultado -con los indices en cero si falta ubicarlos- y anota lo que falta.
  # `sin_relleno` dice si el par comparo la columna sin el relleno final: la
  # traza tiene que salir de la misma columna que el resumen.
  trazar_lado <- function(lado, fila, indice, sin_relleno, huerfanos,
                          cobertura, escapar = FALSE) {
    decidida <- .traza_huerfanas_relacion(
      huerfanos, cobertura, umbral_cobertura, max_filas_huerfanas
    )
    if (decidida$ubicar) {
      pendiente <- list(
        fila = fila, indice = indice, sin_relleno = sin_relleno,
        escapar = escapar, huerfanos = huerfanos
      )
      if (lado == 1L) {
        por_ubicar_1[[length(por_ubicar_1) + 1L]] <<- pendiente
      } else {
        por_ubicar_2[[length(por_ubicar_2) + 1L]] <<- pendiente
      }
    }
    decidida$traza
  }
  # Ubica las filas de las trazas anotadas de un lado: la identidad de cada
  # columna se calcula una vez y se descarta antes de pasar a la siguiente.
  ubicar_lado <- function(trazas, por_ubicar, tabla) {
    if (!length(por_ubicar)) return(trazas)
    # Un grupo por columna y por variante: la misma columna con y sin el relleno
    # final son dos identidades distintas.
    grupo <- vapply(por_ubicar, function(p) {
      4 * as.numeric(p$indice) + 2 * as.numeric(p$sin_relleno) +
        as.numeric(p$escapar)
    }, numeric(1L))
    for (clave in unique(grupo)) {
      del_grupo <- which(grupo == clave)
      primero <- por_ubicar[[del_grupo[[1L]]]]
      columna <- tabla[[primero$indice]]
      if (primero$sin_relleno) {
        columna <- .normalizar_relleno_final_relacion(columna)
      }
      # La columna que se comparo contra un BLOB se resumio escrita con su
      # clase de almacenamiento: la traza la busca igual escrita.
      if (primero$escapar) columna <- .clave_almacenamiento_dbi(columna)
      identidad <- .identidad_relacion(columna)
      for (k in del_grupo) {
        trazas[[por_ubicar[[k]]$fila]] <- .ubicar_huerfanas_relacion(
          identidad, por_ubicar[[k]]$huerfanos, max_filas_huerfanas
        )
      }
    }
    trazas
  }

  repetido_1 <- .nombres_repetidos(nombres_1)[indices_1]
  repetido_2 <- .nombres_repetidos(nombres_2)[indices_2]
  # Lo que la LECTURA no permite comparar exacto lo declara quien leyo
  # -`relaciones_coleccion()`, en `.rangos`-: un BIGINT que el driver entrego
  # como doble por encima de 2^53 ya no distingue dos enteros consecutivos.
  lectura_de <- function(lado, nombre) {
    if (is.null(.rangos) || !is.list(.rangos[[lado]])) return(NULL)
    especificacion <- .rangos[[lado]][[nombre]]
    if (is.list(especificacion) && is.list(especificacion$no_comparable)) {
      especificacion$no_comparable
    } else NULL
  }
  lectura_1 <- lapply(nombres_1[indices_1], function(n) lectura_de("tabla1", n))
  lectura_2 <- lapply(nombres_2[indices_2], function(n) lectura_de("tabla2", n))
  escapadas_1 <- vector("list", length(indices_1))
  escapadas_2 <- vector("list", length(indices_2))
  for (i in seq_along(indices_1)) {
    for (j in seq_along(indices_2)) {
      x <- columnas_1[[i]]
      y <- columnas_2[[j]]
      nombre_1 <- candidatas$tabla1[[i]]
      nombre_2 <- candidatas$tabla2[[j]]
      # PostgreSQL `char` y SQL Server comparan sin los espacios finales. La
      # expresion de lectura ya recorta `char`, pero el valor opuesto puede ser
      # `varchar` y conservar el relleno. Se recalcula solo este par; recortar
      # toda la tabla cambiaria la semantica de `varchar` contra `varchar` en
      # PostgreSQL.
      sin_relleno_1 <- FALSE
      sin_relleno_2 <- FALSE
      if ((relleno_de("tabla1", nombre_1) ||
           relleno_de("tabla2", nombre_2) || todo_texto) &&
          (is.character(tabla1[[indices_1[[i]]]]) ||
           is.character(tabla2[[indices_2[[j]]]]))) {
        if (normalizar_relleno_de("tabla1", nombre_1)) {
          x <- .rehacer_resumen_relleno_relacion(
            tabla1[[indices_1[[i]]]], x
          )
          sin_relleno_1 <- TRUE
        }
        if (normalizar_relleno_de("tabla2", nombre_2)) {
          y <- .rehacer_resumen_relleno_relacion(
            tabla2[[indices_2[[j]]]], y
          )
          sin_relleno_2 <- TRUE
        }
      }
      # Si un lado llega escrito con su clase de almacenamiento -la columna de
      # SQLite que mezcla BLOB y texto-, el otro se escribe igual, solo para
      # este par: cada clave lleva su clase, y un BLOB de la otra tabla se
      # escribe con la misma clave de bytes.
      clave_1 <- clave_de("tabla1", nombre_1)
      clave_2 <- clave_de("tabla2", nombre_2)
      escapar_1 <- FALSE
      escapar_2 <- FALSE
      if (clave_1 && !clave_2) {
        # El resumen escapado de una columna se arma una vez: se reutiliza en
        # cada par contra un BLOB.
        if (is.null(escapadas_2[[j]])) {
          escapadas_2[[j]] <- .resumir_columna_relacion(
            .clave_almacenamiento_dbi(tabla2[[indices_2[[j]]]])
          )
        }
        y <- escapadas_2[[j]]
        escapar_2 <- TRUE
        sin_relleno_2 <- FALSE
      }
      if (clave_2 && !clave_1) {
        if (is.null(escapadas_1[[i]])) {
          escapadas_1[[i]] <- .resumir_columna_relacion(
            .clave_almacenamiento_dbi(tabla1[[indices_1[[i]]]])
          )
        }
        x <- escapadas_1[[i]]
        escapar_1 <- TRUE
        sin_relleno_1 <- FALSE
      }
      # Dos pares que no se pueden comparar, con `podar` o sin el, porque la
      # respuesta de la comparacion seria falsa y no solo cara:
      #
      # - un nombre que su tabla repite: la columna se buscaba por nombre y
      #   siempre salia la primera, asi que la fila de la segunda publicaba la
      #   relacion de la primera -`1:1` con un valor comun donde el cruce real
      #   es vacio-;
      # - una fecha contra una fecha-hora: `Date` se compara como `2020-01-01` y
      #   `POSIXct` como `2020-01-01 00:00:00`, ningun valor coincide nunca, y la
      #   fila decia `sin_coincidencias` con cobertura 0 sobre los mismos dias.
      #   `CorrectitudSemFuerte` ya avisa esta mezcla; aca se declara en la fila.
      no_comparable <- if (repetido_1[[i]] || repetido_2[[j]]) {
        list(
          motivo = "nombre_repetido",
          detalle = paste0(
            "la tabla tiene m\u00e1s de una columna con ese nombre y no se puede ",
            "decir cu\u00e1l se compara; renombrarlas con `make.unique()`"
          )
        )
      } else if (setequal(c(x$familia, y$familia), c("fecha", "fecha-hora"))) {
        list(
          motivo = "fecha_contra_instante",
          detalle = paste0(
            "una fecha de calendario y un instante no comparten escritura; ",
            "convertir una de las dos a la clase de la otra, con `tz` ",
            "expl\u00edcito, y volver a comparar"
          )
        )
      } else if (!is.null(x$no_comparable)) {
        x$no_comparable
      } else if (!is.null(y$no_comparable)) {
        y$no_comparable
      } else if (!is.null(lectura_1[[i]])) {
        lectura_1[[i]]
      } else if (!is.null(lectura_2[[j]])) {
        lectura_2[[j]]
      } else NULL
      if (!is.null(no_comparable)) {
        podas[[length(podas) + 1L]] <- data.frame(
          columna_tabla1 = nombre_1, columna_tabla2 = nombre_2,
          motivo = no_comparable$motivo, detalle = no_comparable$detalle,
          stringsAsFactors = FALSE
        )
        filas[[length(filas) + 1L]] <- data.frame(
          columna_tabla1 = nombre_1, columna_tabla2 = nombre_2,
          cardinalidad = "sin_comparar", n_valores_comunes = NA_integer_,
          cobertura_tabla1_en_tabla2 = NA_real_,
          cobertura_tabla2_en_tabla1 = NA_real_,
          motivo_poda = no_comparable$motivo,
          .columnas_huerfanos_relacion(), stringsAsFactors = FALSE
        )
        if (trazar) {
          trazas_1[[length(filas)]] <- sin_traza
          trazas_2[[length(filas)]] <- sin_traza
        }
        next
      }
      # Un BLOB y una columna que no lo es no tienen ningun valor en comun: la
      # respuesta se conoce sin comparar, como la de los rangos disjuntos, y
      # es la del motor (SQLite nunca iguala un BLOB con un texto, DuckDB
      # rechaza la comparacion).
      cierta <- if (!clave_1 && !clave_2 && !.mismo_lado_blob(
        tabla1[[indices_1[[i]]]], tabla2[[indices_2[[j]]]]
      )) {
        list(
          motivo = "blob_contra_otra_clase",
          detalle = paste(
            "un BLOB solo es igual a un BLOB de los mismos bytes, nunca a un",
            "texto o a un n\u00famero"
          )
        )
      } else NULL
      poda <- if (is.null(cierta) && isTRUE(podar)) {
        .poda_relacion(x, y, umbral_cobertura)
      } else NULL
      if (!is.null(poda)) {
        podas[[length(podas) + 1L]] <- data.frame(
          columna_tabla1 = nombre_1, columna_tabla2 = nombre_2,
          motivo = poda$motivo, detalle = poda$detalle,
          stringsAsFactors = FALSE
        )
        # El par no desaparece: sale declarado como no comparado. Un par que no
        # se evaluo no es un par sin relacion.
        filas[[length(filas) + 1L]] <- data.frame(
          columna_tabla1 = nombre_1, columna_tabla2 = nombre_2,
          cardinalidad = "sin_comparar", n_valores_comunes = NA_integer_,
          cobertura_tabla1_en_tabla2 = NA_real_,
          cobertura_tabla2_en_tabla1 = NA_real_,
          motivo_poda = poda$motivo,
          .columnas_huerfanos_relacion(), stringsAsFactors = FALSE
        )
        if (trazar) {
          trazas_1[[length(filas)]] <- sin_traza
          trazas_2[[length(filas)]] <- sin_traza
        }
        next
      }
      if (is.null(cierta)) cierta <- .poda_cierta_relacion(x, y)
      if (!is.null(cierta)) {
        podas[[length(podas) + 1L]] <- data.frame(
          columna_tabla1 = nombre_1, columna_tabla2 = nombre_2,
          motivo = cierta$motivo, detalle = cierta$detalle,
          stringsAsFactors = FALSE
        )
        # Rangos disjuntos de la misma familia y del mismo universo: la
        # respuesta se conoce sin comparar, y es la misma. Tambien la de los
        # huerfanos: ningun valor de un lado esta en el otro.
        huerfanos_1 <- .huerfanos_relacion(x, logical(length(x$unicos)))
        huerfanos_2 <- .huerfanos_relacion(y, logical(length(y$unicos)))
        fila <- data.frame(
          columna_tabla1 = nombre_1, columna_tabla2 = nombre_2,
          cardinalidad = "sin_coincidencias", n_valores_comunes = 0L,
          cobertura_tabla1_en_tabla2 = if (x$n_filas) 0 else NA_real_,
          cobertura_tabla2_en_tabla1 = if (y$n_filas) 0 else NA_real_,
          motivo_poda = NA_character_,
          .columnas_huerfanos_relacion(huerfanos_1, huerfanos_2),
          stringsAsFactors = FALSE
        )
        filas[[length(filas) + 1L]] <- fila
        if (trazar) {
          trazas_1[[length(filas)]] <- trazar_lado(
            1L, length(filas), indices_1[[i]], sin_relleno_1, huerfanos_1,
            fila$cobertura_tabla1_en_tabla2, escapar_1
          )
          trazas_2[[length(filas)]] <- trazar_lado(
            2L, length(filas), indices_2[[j]], sin_relleno_2, huerfanos_2,
            fila$cobertura_tabla2_en_tabla1, escapar_2
          )
        }
        comparadas <- comparadas + 1L
        next
      }
      if (is.finite(tope_memoria_mb) && memoria_mb >= tope_memoria_mb) {
        presupuesto_agotado <- TRUE
        podas[[length(podas) + 1L]] <- data.frame(
          columna_tabla1 = nombre_1, columna_tabla2 = nombre_2,
          motivo = "presupuesto_memoria_agotado",
          detalle = paste0("tope_memoria_mb = ", tope_memoria_mb),
          stringsAsFactors = FALSE
        )
        # El par sale declarado como no comparado, igual que en las podas de
        # arriba. Hasta el 2026-09-08 esta rama guardaba el par SOLO en el
        # atributo `podas`, asi que con el presupuesto agotado la funcion
        # devolvia una tabla de CERO filas: quien la imprime veia encabezados y
        # nada. Una tabla vacia afirma —se lee como "no hay relaciones"— y lo que
        # paso fue "no se comparo ninguna". La forma correcta ya estaba dos
        # ramas mas arriba; esta era la unica que se salia de la convencion.
        filas[[length(filas) + 1L]] <- data.frame(
          columna_tabla1 = nombre_1, columna_tabla2 = nombre_2,
          cardinalidad = "sin_comparar", n_valores_comunes = NA_integer_,
          cobertura_tabla1_en_tabla2 = NA_real_,
          cobertura_tabla2_en_tabla1 = NA_real_,
          motivo_poda = "presupuesto_memoria_agotado",
          .columnas_huerfanos_relacion(), stringsAsFactors = FALSE
        )
        if (trazar) {
          trazas_1[[length(filas)]] <- sin_traza
          trazas_2[[length(filas)]] <- sin_traza
        }
        next
      }
      n_valores_comunes <- length(intersect(x$unicos, y$unicos))
      unico_x <- x$unico
      unico_y <- y$unico
      cardinalidad <- if (!n_valores_comunes) {
        "sin_coincidencias"
      } else if (unico_x && unico_y) {
        "1:1"
      } else if (unico_x && !unico_y) {
        "1:m"
      } else if (!unico_x && unico_y) {
        "m:1"
      } else {
        "m:m"
      }
      # Que valores de cada lado estan en el otro. De esa mascara salen la
      # cobertura y su complemento, los huerfanos: se calcula una vez por lado.
      presentes_1 <- x$unicos %in% y$unicos
      presentes_2 <- y$unicos %in% x$unicos
      huerfanos_1 <- .huerfanos_relacion(x, presentes_1)
      huerfanos_2 <- .huerfanos_relacion(y, presentes_2)
      fila <- data.frame(
        columna_tabla1 = nombre_1,
        columna_tabla2 = nombre_2,
        cardinalidad = cardinalidad,
        n_valores_comunes = n_valores_comunes,
        cobertura_tabla1_en_tabla2 = .cobertura_relacion(x, y, presentes_1),
        cobertura_tabla2_en_tabla1 = .cobertura_relacion(y, x, presentes_2),
        motivo_poda = NA_character_,
        .columnas_huerfanos_relacion(huerfanos_1, huerfanos_2),
        stringsAsFactors = FALSE
      )
      filas[[length(filas) + 1L]] <- fila
      comparadas <- comparadas + 1L
      memoria_mb <- memoria_mb + as.numeric(utils::object.size(fila)) / 1024^2
      if (trazar) {
        traza_1 <- trazar_lado(
          1L, length(filas), indices_1[[i]], sin_relleno_1, huerfanos_1,
          fila$cobertura_tabla1_en_tabla2, escapar_1
        )
        traza_2 <- trazar_lado(
          2L, length(filas), indices_2[[j]], sin_relleno_2, huerfanos_2,
          fila$cobertura_tabla2_en_tabla1, escapar_2
        )
        trazas_1[[length(filas)]] <- traza_1
        trazas_2[[length(filas)]] <- traza_2
        # Las trazas son parte del resultado y cuentan en su presupuesto. Una
        # que falta ubicar ya tiene el tamano final: lo que se descuenta aca es
        # lo que se publica.
        memoria_mb <- memoria_mb + (
          as.numeric(utils::object.size(traza_1)) +
            as.numeric(utils::object.size(traza_2))
        ) / 1024^2
      }
    }
  }

  if (length(filas)) {
    resultado <- do.call(rbind, filas)
    rownames(resultado) <- NULL
  } else {
    resultado <- data.frame(
      columna_tabla1 = character(), columna_tabla2 = character(),
      cardinalidad = character(), n_valores_comunes = integer(),
      cobertura_tabla1_en_tabla2 = numeric(),
      cobertura_tabla2_en_tabla1 = numeric(), motivo_poda = character(),
      .columnas_huerfanos_relacion_vacias(), stringsAsFactors = FALSE
    )
  }
  if (trazar) {
    trazas_1 <- ubicar_lado(trazas_1, por_ubicar_1, tabla1)
    trazas_2 <- ubicar_lado(trazas_2, por_ubicar_2, tabla2)
    # Columnas-lista, como `trazabilidad` en `hallazgos()`: una traza por par.
    resultado$huerfanas_tabla1 <- I(trazas_1)
    resultado$huerfanas_tabla2 <- I(trazas_2)
  }
  class(resultado) <- c("relaciones_detectadas", "data.frame")
  attr(resultado, "filas_totales") <- c(
    tabla1 = nrow(tabla1), tabla2 = nrow(tabla2)
  )
  # Las coberturas se calculan sobre las columnas completas: ver
  # `.resumir_columna_relacion()`. `muestra` se sigue validando para no romper
  # a quien la pasa, y los dos atributos dicen lo que se analizo.
  attr(resultado, "filas_analizadas") <- c(
    tabla1 = as.numeric(nrow(tabla1)), tabla2 = as.numeric(nrow(tabla2))
  )
  attr(resultado, "muestreado") <- c(tabla1 = FALSE, tabla2 = FALSE)
  attr(resultado, "podas") <- if (length(podas)) {
    do.call(rbind, podas)
  } else {
    .podas_relacion_vacias()
  }
  attr(resultado, "n_pares_totales") <- length(indices_1) * length(indices_2)
  attr(resultado, "n_pares_comparados") <- comparadas
  attr(resultado, "n_pares_podados") <- length(podas)
  attr(resultado, "presupuesto_memoria_agotado") <- presupuesto_agotado
  attr(resultado, "memoria_resultado_mb") <- memoria_mb
  resultado
}
