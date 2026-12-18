# Spool externo de sesion cliente para `universo = "muestra_motor"`.
#
# El archivo no es un RDS unico: es una secuencia de registros serializados.
# Eso permite escribir y leer por chunks, cerrar siempre con un trailer y
# verificarlo sin volver a pedir filas al motor. El motor solo ve la consulta
# de seleccion; el resto de las pasadas lee este archivo.

.VERSION_SPOOL_MUESTRA_DBI <- "1"
.MAGIC_SPOOL_MUESTRA_DBI <- "lupa-spool-muestra-dbi"
.MAGIC_FIN_SPOOL_MUESTRA_DBI <- "lupa-spool-muestra-dbi-fin"
.BACKEND_SPOOL_MUESTRA_DBI <- "spool_sesion_cliente"
.MODULO_CHECKSUM_SPOOL_DBI <- 1000003
.RESERVA_TRAILER_SPOOL_DBI <- 4096

# Lo que dice el resumen cuando no hay un perfil de la materializacion pedida.
# Tiene dos puertas -el spool no se pudo leer y queda el perfil aislado, o se
# leyo y el perfil de todas sus filas fallo- y un solo texto.
.MOTIVO_RESUMEN_SIN_MATERIALIZACION_DBI <- paste(
  "La materializaci\u00f3n completa fall\u00f3; el perfil aislado es s\u00f3lo",
  "diagn\u00f3stico y no representa la materializaci\u00f3n solicitada.",
  "Las m\u00e9tricas del resumen quedan no_disponible."
)

.validar_presupuesto_bytes_dbi <- function(x, nombre) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || x < 1 ||
      (!is.infinite(x) && x != floor(x))) {
    .detener_dbi(
      "lupa_error_argumento_dbi",
      paste0("`", nombre, "` debe ser un entero positivo o Inf.")
    )
  }
  if (is.infinite(x)) Inf else as.numeric(x)
}

.checksum_spool_vacio_dbi <- function() {
  list(bytes = 0, suma = 0, ponderada = 0, posicion = 0)
}

# Se usan dos sumas modulares sobre los bytes serializados. La segunda lleva la
# posicion relativa para detectar tambien permutaciones; las operaciones quedan
# por debajo de 2^53 dentro de cada chunk y no dependen de paquetes opcionales.
.checksum_spool_actualizar_dbi <- function(estado, raw) {
  if (!length(raw)) return(estado)
  valores <- as.double(as.integer(raw))
  posiciones <- (seq_along(valores) + estado$posicion) %%
    .MODULO_CHECKSUM_SPOOL_DBI
  estado$suma <- (estado$suma + sum(valores)) %%
    .MODULO_CHECKSUM_SPOOL_DBI
  estado$ponderada <- (estado$ponderada + sum(posiciones * valores)) %%
    .MODULO_CHECKSUM_SPOOL_DBI
  estado$bytes <- estado$bytes + length(raw)
  estado$posicion <- (estado$posicion + length(raw)) %%
    .MODULO_CHECKSUM_SPOOL_DBI
  estado
}

.checksum_spool_texto_dbi <- function(estado) {
  paste0(
    "lupa16:", estado$bytes, ":", format(estado$suma, scientific = FALSE,
                                           trim = TRUE), ":",
    format(estado$ponderada, scientific = FALSE, trim = TRUE)
  )
}

.eventos_spool_vacios_dbi <- function() {
  data.frame(
    tipo_evento = character(), motivo = character(), bloque_id = integer(),
    bytes_retenidos = numeric(), bytes_resultado = numeric(),
    stringsAsFactors = FALSE
  )
}

.evento_spool_dbi <- function(tipo, motivo, bloque_id = NA_integer_,
                              bytes_retenidos = NA_real_,
                              bytes_resultado = NA_real_) {
  data.frame(
    tipo_evento = as.character(tipo), motivo = as.character(motivo),
    bloque_id = as.integer(bloque_id),
    bytes_retenidos = as.numeric(bytes_retenidos),
    bytes_resultado = as.numeric(bytes_resultado),
    stringsAsFactors = FALSE
  )
}

.serializar_spool_dbi <- function(objeto) {
  serialize(objeto, NULL, version = 2)
}

.abrir_spool_muestra_dbi <- function(path, campos, muestra_id, snapshot_id,
                                     orden_id, max_bytes, backend,
                                     sql = NA_character_) {
  con <- file(path, open = "wb")
  header <- list(
    tipo = "header", magic = .MAGIC_SPOOL_MUESTRA_DBI,
    version = .VERSION_SPOOL_MUESTRA_DBI,
    campos = as.character(campos), muestra_id = as.character(muestra_id),
    snapshot_id = as.character(snapshot_id), orden_id = as.character(orden_id),
    presupuesto = as.numeric(max_bytes), backend = as.character(backend),
    sql = as.character(sql)
  )
  raw <- .serializar_spool_dbi(header)
  ok <- tryCatch({
    writeBin(raw, con)
    TRUE
  }, error = function(e) FALSE)
  if (!ok) {
    try(close(con), silent = TRUE)
    return(list(ok = FALSE, conexion = NULL,
                estado = .checksum_spool_vacio_dbi(), n_filas = 0,
                bloque_id = 0L, motivo = "spool_incompleto:escritura_fallida",
                eventos = .evento_spool_dbi(
                  "spool_escritura_fallida", "spool_incompleto:escritura_fallida"
                )))
  }
  list(
    ok = TRUE, conexion = con,
    estado = .checksum_spool_actualizar_dbi(
      .checksum_spool_vacio_dbi(), raw
    ), n_filas = 0, bloque_id = 0L, n_chunks = 0L,
    bytes_bloques = numeric(),
    campos = as.character(campos), muestra_id = as.character(muestra_id),
    snapshot_id = as.character(snapshot_id), orden_id = as.character(orden_id),
    max_bytes = max_bytes, eventos = .eventos_spool_vacios_dbi(),
    trailer_reserva = .RESERVA_TRAILER_SPOOL_DBI, truncada = FALSE,
    motivo = NULL, filas_bloques = integer()
  )
}

.escribir_chunk_spool_muestra_dbi <- function(escritor, datos) {
  if (!is.data.frame(datos)) {
    escritor$motivo <- "muestra_inestable:chunk_no_data_frame"
    return(escritor)
  }
  n <- nrow(datos)
  if (!n) return(escritor)
  ordinal_inicio <- escritor$n_filas + 1
  registro <- list(
    tipo = "chunk", ordinal_inicio = ordinal_inicio,
    ordinal_fin = ordinal_inicio + n - 1,
    n_filas = n, payload = datos
  )
  raw <- .serializar_spool_dbi(registro)
  bytes_antes <- escritor$estado$bytes
  if (is.finite(escritor$max_bytes) &&
      bytes_antes + length(raw) + escritor$trailer_reserva >
        escritor$max_bytes) {
    motivo <- "muestra_inestable:presupuesto_materializacion"
    capacidad <- escritor$max_bytes - bytes_antes - escritor$trailer_reserva
    aceptadas <- 0L
    if (capacidad > 0) {
      # Los bloques que llegan desde el motor ya estan acotados por la cota de
      # fila. Si la serializacion aun excede el saldo, se conserva un prefijo
      # recorriendo ese bloque chico; nunca se vuelve a serializar un bloque de
      # gigabytes en una busqueda binaria.
      for (i in seq_len(n)) {
        parcial <- datos[seq_len(i), , drop = FALSE]
        bruto <- .serializar_spool_dbi(list(
          tipo = "chunk", ordinal_inicio = ordinal_inicio,
          ordinal_fin = ordinal_inicio + i - 1L, n_filas = i,
          payload = parcial
        ))
        if (length(bruto) > capacidad) break
        aceptadas <- i
        raw <- bruto
      }
    }
    if (aceptadas > 0L) {
      datos <- datos[seq_len(aceptadas), , drop = FALSE]
      n <- aceptadas
      registro <- list(
        tipo = "chunk", ordinal_inicio = ordinal_inicio,
        ordinal_fin = ordinal_inicio + n - 1L, n_filas = n, payload = datos
      )
      raw <- .serializar_spool_dbi(registro)
      escritor$truncada <- TRUE
    } else {
      # Un chunk posterior puede no entrar aunque el prefijo ya sea un spool
      # valido. En ese caso se cierra como materializacion recortada y se
      # conserva lo que entro; solo la primera fila que no cabe deja la
      # materializacion sin resultado util y conserva el fallo historico.
      if (escritor$n_filas > 0L) {
        escritor$truncada <- TRUE
      } else {
        escritor$motivo <- motivo
      }
    }
    escritor$eventos <- rbind(
      escritor$eventos,
      .evento_spool_dbi(
        "spool_presupuesto_excedido", motivo,
        bloque_id = escritor$bloque_id + 1L,
        bytes_retenidos = bytes_antes, bytes_resultado = length(raw)
      )
    )
    if (!is.null(escritor$motivo) ||
        (isTRUE(escritor$truncada) && aceptadas == 0L)) {
      return(escritor)
    }
  }
  escrito <- tryCatch({
    writeBin(raw, escritor$conexion)
    TRUE
  }, error = function(e) FALSE)
  if (!escrito) {
    escritor$motivo <- "spool_incompleto:escritura_fallida"
    escritor$eventos <- rbind(
      escritor$eventos,
      .evento_spool_dbi(
        "spool_escritura_fallida", escritor$motivo,
        bloque_id = escritor$bloque_id + 1L,
        bytes_retenidos = bytes_antes, bytes_resultado = length(raw)
      )
    )
    return(escritor)
  }
  escritor$estado <- .checksum_spool_actualizar_dbi(escritor$estado, raw)
  escritor$n_filas <- escritor$n_filas + n
  escritor$bloque_id <- escritor$bloque_id + 1L
  escritor$n_chunks <- escritor$n_chunks + 1L
  escritor$bytes_bloques <- c(escritor$bytes_bloques, as.numeric(length(raw)))
  escritor$filas_bloques <- c(escritor$filas_bloques, as.integer(n))
  escritor
}

.cerrar_spool_muestra_dbi <- function(escritor) {
  if (!is.null(escritor$conexion)) {
    try(close(escritor$conexion), silent = TRUE)
  }
  if (!is.null(escritor$motivo)) {
    return(list(
      ok = FALSE, motivo = escritor$motivo, n_filas = escritor$n_filas,
      bytes = NA_real_, checksum = NA_character_,
      n_chunks = escritor$n_chunks, bytes_bloques = escritor$bytes_bloques,
      eventos = escritor$eventos, truncada = isTRUE(escritor$truncada)
    ))
  }
  trailer <- list(
    tipo = "trailer", magic = .MAGIC_SPOOL_MUESTRA_DBI,
    magic_fin = .MAGIC_FIN_SPOOL_MUESTRA_DBI,
    version = .VERSION_SPOOL_MUESTRA_DBI,
    muestra_id = escritor$muestra_id, snapshot_id = escritor$snapshot_id,
    orden_id = escritor$orden_id, n_filas = escritor$n_filas,
    bytes = escritor$estado$bytes,
    checksum = .checksum_spool_texto_dbi(escritor$estado),
    n_chunks = escritor$n_chunks,
    bytes_payload = escritor$estado$bytes,
    checksum_payload = .checksum_spool_texto_dbi(escritor$estado)
  )
  raw <- .serializar_spool_dbi(trailer)
  con <- tryCatch(file(escritor$path, open = "ab"), error = function(e) NULL)
  if (is.null(con)) {
    return(list(
      ok = FALSE, motivo = "spool_incompleto:escritura_fallida",
      n_filas = escritor$n_filas, bytes = NA_real_, checksum = NA_character_,
      n_chunks = escritor$n_chunks, bytes_bloques = escritor$bytes_bloques,
      eventos = rbind(escritor$eventos, .evento_spool_dbi(
        "spool_escritura_fallida", "spool_incompleto:escritura_fallida"
      )), truncada = isTRUE(escritor$truncada)
    ))
  }
  escrito <- tryCatch({
    writeBin(raw, con)
    TRUE
  }, error = function(e) FALSE)
  try(close(con), silent = TRUE)
  if (!escrito) {
    return(list(
      ok = FALSE, motivo = "spool_incompleto:escritura_fallida",
      n_filas = escritor$n_filas, bytes = NA_real_, checksum = NA_character_,
      n_chunks = escritor$n_chunks, bytes_bloques = escritor$bytes_bloques,
      eventos = rbind(escritor$eventos, .evento_spool_dbi(
        "spool_escritura_fallida", "spool_incompleto:escritura_fallida"
      )), truncada = isTRUE(escritor$truncada)
    ))
  }
  info <- file.info(escritor$path)
  list(
    ok = TRUE, motivo = NA_character_, n_filas = escritor$n_filas,
    bytes = as.numeric(info$size[[1L]]),
    checksum = trailer$checksum, n_chunks = escritor$n_chunks,
    bytes_bloques = escritor$bytes_bloques, eventos = escritor$eventos,
    truncada = isTRUE(escritor$truncada),
    motivo = if (isTRUE(escritor$truncada)) {
      "muestra_inestable:presupuesto_materializacion"
    } else NA_character_
  )
}

.leer_spool_muestra_dbi <- function(path, devolver_chunks = TRUE) {
  if (!file.exists(path)) {
    return(list(ok = FALSE, motivo = "spool_incompleto:trailer_ausente"))
  }
  con <- tryCatch(file(path, open = "rb"), error = function(e) NULL)
  if (is.null(con)) {
    return(list(ok = FALSE, motivo = "spool_incompleto:trailer_ausente"))
  }
  on.exit(try(close(con), silent = TRUE), add = TRUE)
  estado <- .checksum_spool_vacio_dbi()
  leer <- function() tryCatch(unserialize(con), error = function(e) e)
  header <- leer()
  if (inherits(header, "condition") || !identical(header$tipo, "header") ||
      !identical(header$magic, .MAGIC_SPOOL_MUESTRA_DBI) ||
      !identical(as.character(header$version), .VERSION_SPOOL_MUESTRA_DBI)) {
    return(list(ok = FALSE, motivo = "spool_checksum_invalido"))
  }
  estado <- .checksum_spool_actualizar_dbi(
    estado, .serializar_spool_dbi(header)
  )
  chunks <- list()
  filas <- 0
  ordinal <- 1
  trailer <- NULL
  n_chunks <- 0L
  repeat {
    registro <- leer()
    if (inherits(registro, "condition")) {
      return(list(ok = FALSE, motivo = "spool_incompleto:trailer_ausente"))
    }
    if (identical(registro$tipo, "chunk")) {
      if (!is.data.frame(registro$payload) ||
          !identical(as.numeric(registro$n_filas), as.numeric(nrow(registro$payload))) ||
          !identical(as.numeric(registro$ordinal_inicio), as.numeric(ordinal))) {
        return(list(ok = FALSE, motivo = "spool_checksum_invalido"))
      }
      raw <- .serializar_spool_dbi(registro)
      estado <- .checksum_spool_actualizar_dbi(estado, raw)
      chunks[[length(chunks) + 1L]] <- registro$payload
      n_chunks <- n_chunks + 1L
      n <- nrow(registro$payload)
      filas <- filas + n
      ordinal <- ordinal + n
      next
    }
    if (identical(registro$tipo, "trailer")) {
      trailer <- registro
      break
    }
    return(list(ok = FALSE, motivo = "spool_checksum_invalido"))
  }
  checksum <- .checksum_spool_texto_dbi(estado)
  if (!identical(trailer$magic, .MAGIC_SPOOL_MUESTRA_DBI) ||
      !identical(trailer$magic_fin, .MAGIC_FIN_SPOOL_MUESTRA_DBI) ||
      !identical(as.character(trailer$version), .VERSION_SPOOL_MUESTRA_DBI) ||
      !identical(as.character(trailer$muestra_id),
                 as.character(header$muestra_id)) ||
      !identical(as.character(trailer$snapshot_id),
                 as.character(header$snapshot_id)) ||
      !identical(as.character(trailer$orden_id), as.character(header$orden_id)) ||
      !identical(as.numeric(trailer$n_filas), as.numeric(filas)) ||
      !identical(as.numeric(trailer$n_chunks), as.numeric(n_chunks)) ||
      !identical(as.numeric(trailer$bytes), as.numeric(estado$bytes)) ||
      !identical(as.numeric(trailer$bytes_payload), as.numeric(estado$bytes)) ||
      !identical(as.character(trailer$checksum), checksum) ||
      !identical(as.character(trailer$checksum_payload), checksum)) {
    return(list(ok = FALSE, motivo = "spool_checksum_invalido"))
  }
  datos <- if (isTRUE(devolver_chunks)) {
    if (length(chunks)) do.call(rbind, chunks) else {
      campos <- as.character(header$campos)
      as.data.frame(stats::setNames(replicate(length(campos), logical(), simplify = FALSE),
                             campos), stringsAsFactors = FALSE)
    }
  } else NULL
  list(
    ok = TRUE, motivo = NA_character_, datos = datos, chunks = chunks,
    header = header, trailer = trailer, n_filas = filas,
    n_chunks = n_chunks,
    bytes = as.numeric(file.info(path)$size[[1L]]), checksum = checksum
  )
}

.verificar_spool_muestra_dbi <- function(path) {
  .leer_spool_muestra_dbi(path, devolver_chunks = FALSE)
}

.materializacion_spool_vacia_dbi <- function(backend, max_bytes,
                                             muestra_id, snapshot_id, orden_id,
                                             estado = "no_disponible",
                                             motivo = NA_character_) {
  list(
    backend = as.character(backend), version = .VERSION_SPOOL_MUESTRA_DBI,
    muestra_id = as.character(muestra_id), snapshot_id = as.character(snapshot_id),
    orden_id = as.character(orden_id), checksum = NA_character_, bytes = NA_real_,
    n_filas = NA_real_, presupuesto = as.numeric(max_bytes),
    estado = estado, motivo = if (is.null(motivo)) NA_character_ else
      as.character(motivo),
    externo = TRUE, objetos_temporales_motor = FALSE,
    validado_relectura = FALSE
  )
}

# La consulta de catalogo que estima los bytes por fila y las filas de la
# tabla, o `NULL` si el motor no tiene una o el nombre no se puede escribir como
# literal. Vive aparte para que el plan sepa, con la misma pregunta, si la
# corrida la va a mandar (ver `.consultas_catalogo_aviso_dbi()`).
.sql_catalogo_bytes_fila_dbi <- function(conexion, tabla, campos = NULL,
                                         tipos_motor = NULL) {
  senas <- .senas_conexion_dbi(conexion)
  nombre <- .texto_tabla_dbi(tabla)
  literal <- tryCatch(
    as.character(.citar_texto_dbi(conexion, nombre)),
    error = function(e) NA_character_
  )
  if (length(literal) != 1L || is.na(literal) || !nzchar(literal)) {
    return(NULL)
  }
  partes <- strsplit(gsub('"', "", nombre, fixed = TRUE), ".", fixed = TRUE)[[1L]]
  tabla_nombre <- partes[[length(partes)]]
  esquema_nombre <- if (length(partes) > 1L) {
    partes[[length(partes) - 1L]]
  } else NA_character_
  quote_texto <- function(x) {
    tryCatch(as.character(.citar_texto_dbi(conexion, x)),
             error = function(e) NA_character_)
  }
  if (grepl("postgres|pqconnection", senas, perl = TRUE)) {
    esquema <- if (is.na(esquema_nombre)) "current_schema()" else
      quote_texto(esquema_nombre)
    tabla_citada <- quote_texto(tabla_nombre)
    if (is.na(tabla_citada) || is.na(esquema)) return(NULL)
    nombres_proyeccion <- character()
    binarios <- logical()
    if (length(campos) && length(tipos_motor) == length(campos)) {
      nombres_proyeccion <- vapply(as.character(campos), quote_texto, character(1L))
      binarios <- vapply(seq_along(campos), function(i) {
        .es_tipo_binario_muestra_dbi(
          .atributo_columna_dbi(tipos_motor, campos[[i]], i) %||%
            NA_character_, senas
        )
      }, logical(1L))
      if (any(is.na(nombres_proyeccion))) {
        nombres_proyeccion <- character()
        binarios <- logical()
      }
    }
    expresion_proyeccion <- if (length(nombres_proyeccion)) {
      paste0(
        "(SELECT CASE WHEN COUNT(CASE WHEN a.attname NOT IN (",
        paste(nombres_proyeccion[binarios], collapse = ","),
        ") THEN s.attname END) = COUNT(CASE WHEN a.attname NOT IN (",
        paste(nombres_proyeccion[binarios], collapse = ","),
        ") THEN 1 END) THEN ",
        "SUM(CASE WHEN a.attname IN (",
        paste(nombres_proyeccion[binarios], collapse = ","),
        ") THEN 64 ELSE COALESCE(s.avg_width, 0) END) ELSE NULL END ",
        "FROM pg_attribute a LEFT JOIN pg_stats s ON s.schemaname = n.nspname ",
        "AND s.tablename = c.relname AND s.attname = a.attname ",
        "WHERE a.attrelid = c.oid AND a.attnum > 0 AND NOT a.attisdropped)"
      )
    } else "NULL"
    if (length(nombres_proyeccion) && !any(binarios)) {
      expresion_proyeccion <- paste0(
        "(SELECT CASE WHEN COUNT(s.attname) = COUNT(a.attname) THEN ",
        "SUM(COALESCE(s.avg_width, 0)) ELSE NULL END ",
        "FROM pg_attribute a LEFT JOIN pg_stats s ON s.schemaname = n.nspname ",
        "AND s.tablename = c.relname AND s.attname = a.attname ",
        "WHERE a.attrelid = c.oid AND a.attnum > 0 AND NOT a.attisdropped)"
      )
    }
    estimacion <- paste0(
      "COALESCE(", expresion_proyeccion,
      ", pg_table_size(c.oid) / NULLIF(c.reltuples, 0))"
    )
    sql <- paste0(
      "SELECT CASE WHEN c.reltuples > 0 THEN ", estimacion,
      " ELSE NULL END AS lupa_bytes_fila, c.reltuples AS lupa_filas_catalogo ",
      "FROM pg_class c JOIN pg_namespace n ON n.oid = c.relnamespace ",
      "WHERE n.nspname = ", esquema, " AND c.relname = ", tabla_citada
    )
    return(list(
      motor = "postgres", sql = sql,
      proyeccion = length(nombres_proyeccion) > 0L
    ))
  }
  if (grepl("sql server|microsoft sql|sqlserver|mssql", senas, perl = TRUE)) {
    sql <- paste0(
      "WITH lupa_filas AS (SELECT SUM(p.rows) AS row_count FROM ",
      "sys.partitions AS p WHERE p.object_id = OBJECT_ID(", literal,
      ") AND p.index_id IN (0, 1)), lupa_paginas AS (SELECT ",
      "SUM(au.total_pages) AS total_pages FROM sys.partitions AS p ",
      "JOIN sys.allocation_units AS au ON (au.type IN (1, 3) AND ",
      "au.container_id = p.hobt_id) OR (au.type = 2 AND ",
      "au.container_id = p.partition_id) WHERE p.object_id = OBJECT_ID(",
      literal, ") AND p.index_id IN (0, 1)) SELECT ",
      "lupa_paginas.total_pages * 8192.0 / NULLIF(lupa_filas.row_count, 0) ",
      "AS lupa_bytes_fila, lupa_filas.row_count AS lupa_filas_catalogo, ",
      "CONVERT(int, SERVERPROPERTY('ProductMajorVersion')) AS ",
      "lupa_version_mayor FROM lupa_filas CROSS JOIN lupa_paginas"
    )
    return(list(motor = "sqlserver", sql = sql, proyeccion = FALSE))
  }
  NULL
}

# `contar_en` es el presupuesto que corresponde a la consulta del aviso de
# costo. Antes se incrementaba con `.contar_dbi()` y luego se mandaba con
# `presupuesto = NULL`: quedaba anunciada pero viajaba fuera del saldo.
# Tambien este aviso reserva antes de enviar y, si no hay saldo, no se manda.
.estimar_bytes_fila_muestra_dbi <- function(
    conexion, tabla, presupuesto, campos = NULL, tipos_motor = NULL,
    contar_en = NULL) {
  vacia <- list(
    disponible = FALSE, bytes_por_fila = NA_real_, filas_catalogo = NA_real_,
    fuente = NA_character_, motivo = "sin_estimacion_catalogo",
    version_sqlserver = NA_real_,
    consulta = .medicion_consulta_vacia_dbi("catalogo_bytes_muestra")
  )
  consulta <- .sql_catalogo_bytes_fila_dbi(conexion, tabla, campos, tipos_motor)
  if (is.null(consulta)) return(vacia)
  presupuesto_consulta <- contar_en %||% presupuesto
  resultado <- .consultar_dbi(
    conexion, consulta$sql, presupuesto_consulta,
    etapa = "catalogo_bytes_muestra"
  )
  if (!isTRUE(resultado$ok) || !is.data.frame(resultado$datos) ||
      !nrow(resultado$datos)) return(vacia)
  bytes <- suppressWarnings(as.numeric(resultado$datos[[1L]][[1L]]))
  filas <- if (ncol(resultado$datos) > 1L) {
    suppressWarnings(as.numeric(resultado$datos[[2L]][[1L]]))
  } else NA_real_
  if (identical(consulta$motor, "postgres")) {
    if (!is.finite(bytes) || bytes <= 0) return(vacia)
    return(list(
      disponible = TRUE, bytes_por_fila = bytes, filas_catalogo = filas,
      fuente = if (isTRUE(consulta$proyeccion)) {
        "pg_stats.avg_width sobre la proyecci\u00f3n; pg_table_size / reltuples como respaldo"
      } else "pg_table_size / pg_class.reltuples",
      motivo = NA_character_, version_sqlserver = NA_real_,
      consulta = resultado
    ))
  }
  version <- if (ncol(resultado$datos) > 2L) {
    suppressWarnings(as.numeric(resultado$datos[[3L]][[1L]]))
  } else NA_real_
  if (!is.finite(bytes) || bytes <= 0) return(vacia)
  list(
    disponible = TRUE, bytes_por_fila = bytes, filas_catalogo = filas,
    fuente = paste(
      "sys.partitions + sys.allocation_units total_pages * 8192 / row_count"
    ),
    motivo = NA_character_, version_sqlserver = version,
    consulta = resultado
  )
}

.alternativa_muestreo_reintento_dbi <- function(
    candidatos, metodo_inicial, senas, n_total, objetivo,
    medianas_pendientes = 1L) {
  if (!length(candidatos) || !length(metodo_inicial) ||
      is.na(metodo_inicial)) {
    return(list(candidato = NULL, guardia = NULL, motivo = NA_character_))
  }
  inicial <- candidatos[[as.character(metodo_inicial)]]
  por_bloques <- if (!is.null(inicial) && identical(inicial$tipo, "tablesample")) {
    inicial
  } else {
    bloques <- candidatos[vapply(
      candidatos, function(x) identical(x$tipo, "tablesample"), logical(1L)
    )]
    if (length(bloques)) bloques[[1L]] else NULL
  }
  alternativa <- NULL
  motivo <- NA_character_
  if (grepl("postgres|pqconnection", senas, perl = TRUE) &&
      "tablesample_bernoulli" %in% names(candidatos)) {
    alternativa <- candidatos[["tablesample_bernoulli"]]
    motivo <- "Se prefiri\u00f3 BERNOULLI para recuperar filas sin ordenar la tabla."
  } else if (!is.null(por_bloques)) {
    alternativa <- por_bloques
    motivo <- paste(
      "Se mantuvo el m\u00e9todo por bloques y se aument\u00f3 la fracci\u00f3n para evitar",
      "un ordenamiento de la tabla completa."
    )
  } else if ("random_limit" %in% names(candidatos)) {
    alternativa <- candidatos[["random_limit"]]
    funcion <- if (length(alternativa$funciones)) {
      alternativa$funciones[[1L]]$nombre
    } else "random"
    guardia <- .evaluar_guardia_aleatorio_dbi(
      n_total, objetivo, funcion, medianas_pendientes
    )
    if (!isTRUE(guardia$aceptado)) {
      return(list(
        candidato = NULL, guardia = guardia,
        motivo = paste(
          "El fallback aleatorio no se ejecut\u00f3 porque la guarda de costo lo",
          "rechaz\u00f3 y no hay un m\u00e9todo por bloques utilizable."
        )
      ))
    }
    motivo <- paste0(
      "Se us\u00f3 `", funcion,
      "` porque el dialecto no ofreci\u00f3 un m\u00e9todo por bloques y la guarda de",
      " costo lo acept\u00f3."
    )
    return(list(candidato = alternativa, guardia = guardia, motivo = motivo))
  }
  list(candidato = alternativa, guardia = NULL, motivo = motivo)
}

.mejor_spool_muestra_dbi <- function(primero, segundo) {
  if (!isTRUE(primero$ok)) return(segundo)
  if (!isTRUE(segundo$ok)) return(primero)
  n_primero <- suppressWarnings(as.numeric(primero$n_filas))
  n_segundo <- suppressWarnings(as.numeric(segundo$n_filas))
  if (is.finite(n_segundo) && (!is.finite(n_primero) || n_segundo > n_primero)) {
    segundo
  } else {
    primero
  }
}

.materializar_muestra_spool_dbi <- function(conexion, sql, campos, muestra_id,
                                           snapshot_id, orden_id, presupuesto,
                                           bloque_filas = 10000,
                                           max_bytes = Inf, backend = NULL,
                                           max_filas = Inf,
                                           bytes_por_fila_max = NA_real_,
                                           medir_bytes = FALSE) {
  max_bytes <- .validar_presupuesto_bytes_dbi(
    max_bytes, "max_bytes_materializacion"
  )
  bloque_filas <- .validar_bloque_filas_dbi(bloque_filas)
  if (!is.numeric(max_filas) || length(max_filas) != 1L ||
      is.na(max_filas) || max_filas < 0 ||
      (is.finite(max_filas) && max_filas != floor(max_filas))) {
    .detener_dbi(
      "lupa_error_argumento_dbi",
      "`max_filas` debe ser un entero no negativo o Inf."
    )
  }
  max_filas <- as.numeric(max_filas)
  backend <- backend %||% .BACKEND_SPOOL_MUESTRA_DBI
  path <- tempfile("lupa-spool-muestra-", fileext = ".bin")
  resultado <- NULL
  escritor <- NULL
  materializacion_exitosa <- FALSE
  limpiar_salida_error <- function() {
    if (!is.null(resultado)) {
      try(.limpiar_consulta_dbi(resultado, conexion), silent = TRUE)
    }
    if (!is.null(escritor) && !is.null(escritor$conexion)) {
      try(close(escritor$conexion), silent = TRUE)
    }
    if (!isTRUE(materializacion_exitosa)) {
      try(unlink(path, force = TRUE), silent = TRUE)
    }
  }
  on.exit(limpiar_salida_error(), add = TRUE)
  escritor <- .abrir_spool_muestra_dbi(
    path, campos, muestra_id, snapshot_id, orden_id, max_bytes, backend, sql
  )
  if (!isTRUE(escritor$ok)) {
    return(list(
      ok = FALSE, path = path, consulta = NULL, n_filas = 0,
      bytes = NA_real_, checksum = NA_character_,
      fetches = 0L, bytes_bloques = numeric(),
      motivo = escritor$motivo, eventos = escritor$eventos, truncada = FALSE
    ))
  }
  escritor$path <- path
  medicion <- NULL
  if (!.gastar_dbi(presupuesto, etapa = "materializacion_muestra")) {
    escritor$motivo <- .motivo_presupuesto_dbi(presupuesto)
    cerrado <- .cerrar_spool_muestra_dbi(escritor)
    return(list(
      ok = FALSE, path = path, consulta = NULL, n_filas = NA_real_,
      bytes = NA_real_, checksum = NA_character_, fetches = 0L,
      bytes_bloques = cerrado$bytes_bloques, motivo = escritor$motivo,
      eventos = cerrado$eventos, truncada = isTRUE(cerrado$truncada)
    ))
  }
  medicion <- .iniciar_consulta_dbi(presupuesto, "materializacion_muestra")
  error_lectura <- NULL
  # Lo que el reconocedor dijo del error de lectura: el texto del motivo no
  # decide si la consulta se cancelo.
  error_reconocido <- NA_character_
  fetches <- 0L
  bytes_traidos_r <- 0
  bytes_por_fila_medido <- NA_real_
  resultado <- tryCatch(
    .enviar_consulta_dbi(conexion, sql),
    error = function(e) {
      .repropagar_transaccion_dbi(e)
      error_lectura <<- .mensaje_motor(e)
      error_reconocido <<- .reconocer_falla_dbi(conexion, e)
      NULL
    }
  )
  if (is.null(resultado)) {
    # `dbSendQuery()` no pudo abrir el result set: el archivo queda sin trailer
    # y la salida nunca puede mezclarlo con una lectura alternativa.
    if (is.null(error_lectura)) {
      error_lectura <- "muestra_inestable:error_lectura_spool"
    }
  }
  n_filas <- 0
  fecha_cero_spool <- character()
  fecha_cero_texto <- character()
  fecha_incompleta_texto <- character()
  repeat {
    if (is.null(resultado)) break
    restantes <- if (is.finite(max_filas)) max_filas - n_filas else Inf
    if (restantes <= 0) break
    n_pedir <- if (is.finite(restantes)) min(bloque_filas, restantes) else {
      bloque_filas
    }
    if (is.finite(max_bytes)) {
      saldo <- max_bytes - escritor$estado$bytes - escritor$trailer_reserva
      # La cota de tipos solo decide que se puede pedir al menos una fila en la
      # via adaptativa. Una vez que llega, la capacidad se mide con la fila
      # real; pedir un bloque calculado con la cota conservadora era lo que
      # convertia una tabla de filas chicas en una muestra vacia. Una fila por
      # fetch mantiene tambien el tope de memoria si la fila siguiente es mas
      # grande que la primera.
      if (saldo < 1) {
        escritor$truncada <- TRUE
        escritor$eventos <- rbind(
          escritor$eventos,
          .evento_spool_dbi(
            "spool_presupuesto_excedido",
            "muestra_inestable:presupuesto_materializacion",
            bloque_id = escritor$bloque_id + 1L,
            bytes_retenidos = escritor$estado$bytes,
            bytes_resultado = NA_real_
          )
        )
        break
      }
      if (isTRUE(medir_bytes)) {
        # La primera fila se pide sola y se mide; las siguientes, en bloques
        # con el doble de margen sobre la fila mas grande medida hasta ahi. Fila
        # por fila costaba unos 12 ms cada una: 3.196 filas de 3 KB bajo un
        # tope de 10 MB tardaban 39 s. El escritor sigue sin pasar el tope
        # aunque una fila posterior sea mas grande que las medidas.
        n_pedir <- if (is.finite(bytes_por_fila_medido) &&
                       bytes_por_fila_medido > 0) {
          max(1L, min(n_pedir, as.integer(floor(
            saldo / (2 * bytes_por_fila_medido)
          ))))
        } else 1L
      } else {
        capacidad <- if (is.finite(bytes_por_fila_max) &&
                         bytes_por_fila_max > 0) {
          floor(saldo / bytes_por_fila_max)
        } else NA_real_
        if (is.finite(capacidad) && capacidad < 1) {
          escritor$truncada <- TRUE
          escritor$eventos <- rbind(
            escritor$eventos,
            .evento_spool_dbi(
              "spool_presupuesto_excedido",
              "muestra_inestable:presupuesto_materializacion",
              bloque_id = escritor$bloque_id + 1L,
              bytes_retenidos = escritor$estado$bytes,
              bytes_resultado = NA_real_
            )
          )
          break
        }
        n_pedir <- if (is.finite(capacidad)) min(n_pedir, capacidad) else {
          min(n_pedir, 100L)
        }
      }
    } else if (!is.finite(bytes_por_fila_max)) {
      # Sin una cota del motor se sondea un bloque pequeno y la escritura
      # adapta el prefijo que entra; la proyeccion de tipos extensos evita esta
      # via en los motores que pueden resumirlos antes del fetch.
      n_pedir <- min(n_pedir, 100L)
    }
    if (n_pedir < 1) break
    datos <- tryCatch(
      {
        leido <- .vigilar_fecha_cero_dbi(
          .marcar_utf8_tabla(.traer_filas_dbi(
            resultado, n = as.integer(n_pedir), conexion
          )),
          conexion
        )
        # RMariaDB lee la fecha cero como una fecha del ano -1 (ver
        # `.columnas_fecha_cero_dbi()`), y la tanda ya leida no se puede
        # releer como texto sobre este result set: la materializacion se
        # declara fallida y la muestra se lee de nuevo con la lectura que si
        # lo hace, como con cualquier otro error de lectura.
        if (length(leido$fecha_cero)) {
          fecha_cero_spool <- leido$fecha_cero
          error_lectura <- .motivo_lectura_dbi(leido, "tanda de filas")
          NULL
        } else leido$valor
      },
      error = function(e) {
        .repropagar_transaccion_dbi(e)
        error_lectura <<- .mensaje_motor(e)
        error_reconocido <<- .reconocer_falla_dbi(conexion, e)
        NULL
      }
    )
    fetches <- fetches + 1L
    if (!is.null(error_lectura)) break
    if (is.null(datos) || !nrow(datos)) break
    # Solo las columnas de la tabla: detras pueden venir las que trae la
    # muestra para la moda (`.campos_sql_muestra_dbi()`).
    fecha_cero_texto <- unique(c(
      fecha_cero_texto, .columnas_fecha_cero_texto_dbi(
        conexion, .seleccionar_columnas(
          datos, seq_len(min(length(campos), ncol(datos)))
        )
      )
    ))
    fecha_incompleta_texto <- unique(c(
      fecha_incompleta_texto, .columnas_fecha_incompleta_texto_dbi(datos)
    ))
    bytes_bloque_r <- as.numeric(utils::object.size(datos))
    bytes_traidos_r <- bytes_traidos_r + bytes_bloque_r
    escritor <- .escribir_chunk_spool_muestra_dbi(escritor, datos)
    n_filas <- escritor$n_filas
    if (!is.null(escritor$motivo)) break
    bytes_chunk <- utils::tail(escritor$bytes_bloques, 1L)
    if (length(bytes_chunk) && nrow(datos) > 0L) {
      bytes_por_fila_medido <- max(
        bytes_por_fila_medido,
        bytes_bloque_r / nrow(datos),
        as.numeric(bytes_chunk) / nrow(datos), na.rm = TRUE
      )
    }
    if (isTRUE(escritor$truncada)) break
    completado <- tryCatch(
      .dbi("dbHasCompleted", conexion, DBI::dbHasCompleted(resultado)),
      error = function(e) NA
    )
    if (isTRUE(completado)) break
  }
  if (!is.null(resultado)) {
    .limpiar_consulta_dbi(resultado, conexion)
    resultado <- NULL
  }
  if (!is.null(error_lectura)) {
    escritor$motivo <- paste0(
      "muestra_inestable:error_lectura_spool: ", error_lectura
    )
    escritor$eventos <- rbind(
      escritor$eventos,
      .evento_spool_dbi("spool_lectura_fallida", escritor$motivo,
                        bloque_id = escritor$bloque_id + 1L)
    )
  }
  medicion_final <- .terminar_consulta_dbi(medicion, NULL)
  medicion_final$n_filas_resultado <- as.numeric(n_filas)
  medicion_final$bytes_resultado_r <- bytes_traidos_r
  cerrado <- .cerrar_spool_muestra_dbi(escritor)
  if (!isTRUE(cerrado$ok)) {
    return(list(
      ok = FALSE, path = path, consulta = medicion_final,
      n_filas = NA_real_, bytes = NA_real_, checksum = NA_character_,
      fetches = fetches, bytes_bloques = cerrado$bytes_bloques,
      motivo = if (!is.null(escritor$motivo)) escritor$motivo else cerrado$motivo,
      reconocido = error_reconocido, fecha_cero = fecha_cero_spool,
      eventos = cerrado$eventos, max_filas = max_filas,
      truncada = isTRUE(cerrado$truncada)
    ))
  }
  verificada <- .verificar_spool_muestra_dbi(path)
  if (!isTRUE(verificada$ok)) {
    return(list(
      ok = FALSE, path = path, consulta = medicion_final,
      n_filas = NA_real_, bytes = NA_real_, checksum = NA_character_,
      fetches = fetches, bytes_bloques = cerrado$bytes_bloques,
      motivo = verificada$motivo,
      eventos = rbind(cerrado$eventos, .evento_spool_dbi(
        "spool_verificacion_fallida", verificada$motivo
      )), max_filas = max_filas
    ))
  }
  materializacion_exitosa <- TRUE
  list(
    ok = TRUE, path = path, consulta = medicion_final,
    n_filas = verificada$n_filas, bytes = verificada$bytes,
    checksum = verificada$checksum, motivo = cerrado$motivo,
    fetches = fetches, bytes_bloques = cerrado$bytes_bloques,
    eventos = cerrado$eventos, header = verificada$header,
    trailer = verificada$trailer, max_filas = max_filas,
    truncada = isTRUE(cerrado$truncada), fecha_cero_texto = fecha_cero_texto,
    fecha_incompleta_texto = fecha_incompleta_texto,
    bytes_por_fila_max = bytes_por_fila_max,
    bytes_por_fila_medido = bytes_por_fila_medido
  )
}

.muestra_id_spool_dbi <- function() {
  # `consulta_id` identifica una sentencia, no la relacion que esta
  # materializa. Un token nuevo por spool evita que dos selecciones distintas
  # compartan rotulo cuando DBI reutiliza el contador o las corridas coinciden
  # dentro del mismo tick del reloj.
  paste0("muestra_motor-", basename(tempfile("lupa-muestra-")))
}

# La lista SELECT de la muestra: las columnas con su marca y, detras, la escritura
# del motor de los instantes para la moda, dentro de lo que admite el motor.
.lista_muestra_dbi <- function(conexion, proyeccion, marcadas) {
  .lista_select_dbi(
    conexion, proyeccion$campos_sql, marcadas, names(proyeccion$columnas_moda)
  )
}

.plan_materializacion_spool_dbi <- function(conexion, preparacion,
                                            max_bytes_materializacion) {
  candidato <- preparacion$muestreo$candidato
  proyeccion_muestra <- .campos_sql_muestra_dbi(
    conexion, preparacion$campos, preparacion$campos_sql_proyeccion,
    preparacion$prototipo, preparacion$tipos, preparacion$dialecto,
    tipos_motor = preparacion$esquema$tipos_motor,
    tipo_mixto = preparacion$tipo_mixto,
    con_moda = TRUE, fechas_marcadas = preparacion$fechas_marcadas,
    bits = preparacion$bits
  )
  fuente <- if (!is.null(candidato)) {
    captura <- .capturar_fuente_muestreada_dbi(
      preparacion$tabla_sql, .lista_muestra_dbi(
        conexion, proyeccion_muestra, preparacion$fechas_marcadas
      ),
      preparacion$muestra_motor, preparacion$n_total,
      preparacion$dialecto, preparacion$muestreo
    )
    captura$fuente
  } else NULL
  motivo_fuente <- if (!is.null(candidato) && is.null(fuente)) {
    if (exists("captura", inherits = FALSE) &&
        length(captura$motivo) == 1L && !is.na(captura$motivo)) {
      captura$motivo
    } else "capacidad_no_aceptada:fuente_muestreada"
  } else NA_character_
  list(
    pagado = FALSE, seleccion_unica = 1L,
    backend = .BACKEND_SPOOL_MUESTRA_DBI,
    version = .VERSION_SPOOL_MUESTRA_DBI,
    muestra_id = NA_character_, snapshot_id = NA_character_,
    orden_id = "spool-ordinal-1", checksum_esperado = NA_character_,
    bytes_esperados = NA_real_, presupuesto = max_bytes_materializacion,
    estado = "planificado", externo = TRUE,
    objetos_temporales_motor = FALSE,
    sql_seleccion = if (is.null(fuente)) NA_character_ else fuente$sql,
    motivo_fuente = motivo_fuente,
    metodo = if (is.null(fuente)) NA_character_ else fuente$metodo,
    costo = list(sql = 1L, resultsets = 1L, fetches = NA_real_,
                 filas = preparacion$muestra_motor, bytes = NA_real_),
    pasadas = list(valor = "spool", indice = "spool", lsh = "spool",
                   materializacion = "una selecci\u00f3n materializada antes de la primera pasada")
  )
}

.cobertura_orden_inestable_spool_dbi <- function(perfil) {
  familias <- c("trazabilidad", "ejemplos", "muestra")
  cobertura <- perfil$cobertura_diagnosticos
  if (!is.data.frame(cobertura)) cobertura <- .cobertura_diagnosticos_vacia()
  nuevas <- lapply(familias, function(familia) {
    .nuevo_diagnostico_no_evaluado(
      familia, NA_character_,
      paste0(
        "El orden de la muestra del motor no fue demostrado como estable; la",
        " familia `", familia, "` no se publica como exhaustiva."
      ),
      "Declarar y verificar un orden \u00fanico, o consumir s\u00f3lo los diagn\u00f3sticos disponibles."
    )
  })
  perfil$cobertura_diagnosticos <- do.call(rbind, c(list(cobertura), nuevas))
  rownames(perfil$cobertura_diagnosticos) <- NULL
  # `perfilar()` puede haber encontrado faltantes y adjuntado a cada hallazgo
  # los indices de sus filas. Esos indices son ciertos para este archivo, pero
  # no son una identidad estable de la seleccion del motor: no se publican
  # como si fueran trazabilidad reproducible. Se conserva la columna para no
  # romper el contrato de forma de `hallazgos`, dejando sus valores ausentes y
  # la explicacion completa en `cobertura_diagnosticos`.
  #
  # Retirar los indices no es retirar la traza. Antes cada traza se reemplazaba
  # por `NULL`, que no es ninguno de los cuatro estados que la ayuda promete
  # -`disponible`, `truncada`, `no_aplica`, `no_disponible`- y que la ayuda de
  # `perfilar_dbi()` descarta con todas las letras ("no reemplaza la ausencia
  # con `NULL` silencioso"): quien leia `traza$estado` recibia `NULL`. Ahora es
  # una traza `no_disponible` con alcance `orden_muestra_no_estable`, sin
  # indices ni claves, que conserva el total y los conteos que no nombran filas.
  if (is.data.frame(perfil$hallazgos) &&
      "trazabilidad" %in% names(perfil$hallazgos)) {
    perfil$hallazgos$trazabilidad <- I(lapply(
      perfil$hallazgos$trazabilidad, .traza_retenida_orden_inestable
    ))
  }
  # Los NOMBRES de los patrones raros se retiran por la misma razon que los
  # indices -con ellos la traza se rearma-, pero su CANTIDAD no: se forzaba a
  # cero, y `descubrir_patrones()` documenta que ese atributo registra cuantos
  # patrones raros habia antes de su limite. Medido: un patron raro conocido
  # se publicaba como cero en el mismo perfil que emitia el hallazgo.
  if (is.list(perfil$patrones)) {
    for (i in seq_along(perfil$patrones)) {
      patrones <- perfil$patrones[[i]]
      if (is.data.frame(patrones) &&
          "patrones_raros_trazabilidad" %in%
            names(attributes(patrones))) {
        attr(patrones, "patrones_raros_trazabilidad") <- character()
        perfil$patrones[[i]] <- patrones
      }
    }
  }
  perfil
}

.ALCANCE_TRAZA_ORDEN_INESTABLE <- "orden_muestra_no_estable"

.traza_retenida_orden_inestable <- function(traza) {
  # Una traza `no_aplica` no nombra filas: no hay nada que retener, y su estado
  # es el que corresponde a la unidad del hallazgo.
  if (is.list(traza) && identical(traza$estado, "no_aplica")) return(traza)
  limite <- if (is.list(traza) && length(traza$limite) == 1L &&
                !is.na(traza$limite)) traza$limite else 1000L
  total <- if (is.list(traza) && length(traza$total) == 1L) {
    suppressWarnings(as.numeric(traza$total))
  } else NA_real_
  retenida <- .trazabilidad_vacia(
    estado = "no_disponible", total = total,
    alcance = .ALCANCE_TRAZA_ORDEN_INESTABLE, limite = limite
  )
  if (is.list(traza)) {
    # `sentinelas_contados` tampoco nombra filas: dice que centinelas conto el
    # detector en la columna, y el plan de limpieza lo lee. Sin el, el plan de
    # una muestra de orden inestable volvia a la lista entera del catalogo.
    # Los marcadores textuales contados, por lo mismo: sin ellos el plan no
    # sabe que textos decidio el perfil y deja la conversion para activar a
    # mano.
    conteos <- c(
      "n_patrones_raros", "limite_patrones_raros_trazabilidad",
      "n_filas_formas_variantes", "n_filas_formas_dominantes",
      "sentinelas_contados", "marcadores_contados",
      "centinelas_fecha_contados"
    )
    for (campo in intersect(conteos, names(traza))) {
      retenida[[campo]] <- traza[[campo]]
    }
    orden <- attr(traza, "orden_marcadores_plan", exact = TRUE)
    if (!is.null(orden)) attr(retenida, "orden_marcadores_plan") <- orden
    # Y la decision que la proteccion aparto de la traza visible: ver
    # `.ocultar_marcadores_contados()`.
    oculta <- attr(traza, .ATRIBUTO_AUSENCIAS_DECIDIDAS, exact = TRUE)
    if (!is.null(oculta)) attr(retenida, .ATRIBUTO_AUSENCIAS_DECIDIDAS) <- oculta
  }
  retenida
}

# Lo que la muestra materializada publica de su fuente: el metodo de muestreo y
# la identidad de esta materializacion.
.publicar_fuente_spool_dbi <- function(preparacion, fuente, n_total,
                                       id_consulta_n, muestra_id, snapshot_id,
                                       orden_id) {
  publico <- .publicar_muestreo_dbi(preparacion$muestreo, fuente, n_total)
  publico$id_consulta_n <- id_consulta_n
  publico$muestra_id <- muestra_id
  publico$snapshot_id <- snapshot_id
  publico$orden_id <- orden_id
  publico$reproducible <- FALSE
  publico$motivo_reproducibilidad <- paste(
    "El orden interno del result set no fue demostrado como \u00fanico y",
    "reproducible entre corridas; el ordinal del spool s\u00f3lo identifica esta",
    "materializacion."
  )
  publico
}

.perfil_muestra_spool_dbi <- function(conexion, tabla, preparacion,
                                      incluir_valores, bloque_filas,
                                      max_bytes_procesamiento,
                                      max_bytes_materializacion, argumentos,
                                      trazador = NULL,
                                      max_celdas_muestra = .MAX_CELDAS_MUESTRA,
                                      max_bytes_muestra = .MAX_BYTES_MUESTRA) {
  presupuesto <- preparacion$presupuesto
  campos <- as.character(preparacion$campos)
  max_bytes_lectura <- min(
    if (is.finite(max_bytes_materializacion)) max_bytes_materializacion else Inf,
    if (is.finite(max_bytes_muestra)) max_bytes_muestra else Inf
  )
  estimacion_bytes <- .estimar_bytes_fila_muestra_dbi(
    conexion, tabla, presupuesto, campos = preparacion$campos,
    tipos_motor = preparacion$esquema$tipos_motor
  )
  proyeccion_muestra <- .campos_sql_muestra_dbi(
    conexion, preparacion$campos, preparacion$campos_sql_proyeccion,
    preparacion$prototipo, preparacion$tipos, preparacion$dialecto,
    tipos_motor = preparacion$esquema$tipos_motor,
    version_sqlserver = estimacion_bytes$version_sqlserver,
    max_largo_valor_vocabulario = argumentos[[
      "max_largo_valor_vocabulario"
    ]] %||% .MAX_LARGO_VALOR_CASI_DUPLICADOS,
    tipo_mixto = preparacion$tipo_mixto,
    con_moda = TRUE, fechas_marcadas = preparacion$fechas_marcadas,
    bits = preparacion$bits
  )
  estimacion_bytes$bytes_por_fila_max <- proyeccion_muestra$bytes_por_fila_max
  estimacion_bytes$columnas_texto_largo <- proyeccion_muestra$columnas_texto_largo
  estimacion_bytes$max_largo_valor_vocabulario <-
    proyeccion_muestra$max_largo_valor_vocabulario
  columnas_castadas <- proyeccion_muestra$columnas_castadas
  info_conexion <- .info_conexion_dbi(conexion)
  backend <- .BACKEND_SPOOL_MUESTRA_DBI
  consulta_n <- if (!is.null(preparacion$conteo)) {
    preparacion$conteo
  } else NULL
  n_total <- .numero_dbi(preparacion$n_total)
  if (length(n_total) != 1L || is.na(n_total) || !is.finite(n_total)) {
    consulta_n <- .escalar_dbi(
      conexion, preparacion$sql_conteo, "lupa_n_total", presupuesto,
      etapa = "conteo_filas"
    )
    n_total <- if (isTRUE(consulta_n$ok)) .conteo_dbi(consulta_n$valor) else NA_real_
  }
  alcance <- .tope_muestra_dbi(
    preparacion$muestra_motor, n_total, length(campos),
    max_celdas_muestra, max_bytes_muestra
  )
  # La cota de tipos no se convierte en una cantidad final de filas: con
  # `text`, `bytea` y otros tipos sin largo declarado puede ser varios ordenes
  # mayor que la fila real. La lectura se inicia con una fila y el materializador
  # mide cada fila que conserva.
  filas_por_catalogo <- Inf
  filas_por_bytes_cota <- Inf
  if (is.finite(max_bytes_materializacion) || is.finite(max_bytes_muestra)) {
    presupuesto_filas_bytes <- min(
      if (is.finite(max_bytes_materializacion)) max_bytes_materializacion else Inf,
      if (is.finite(max_bytes_muestra)) max_bytes_muestra else Inf
    )
    fila_maxima <- estimacion_bytes$bytes_por_fila_max
    filas_por_bytes_cota <- if (is.finite(fila_maxima) && fila_maxima > 0) {
      floor(presupuesto_filas_bytes / fila_maxima)
    } else Inf
  }
  filas_efectivas <- min(alcance$filas_efectivas, filas_por_catalogo)
  alcance$filas_por_bytes <- NA_real_
  alcance$filas_efectivas <- filas_efectivas
  alcance$celdas_efectivas <- filas_efectivas * length(campos)
  medir_bytes <- is.finite(max_bytes_lectura) &&
    max_bytes_lectura < .MAX_BYTES_MUESTRA && (
    !is.finite(filas_por_bytes_cota) || filas_por_bytes_cota <= 100
  )
  filas_pedidas_motor <- filas_efectivas
  id_consulta_n <- if (!is.null(consulta_n)) {
    suppressWarnings(as.integer(consulta_n$consulta_id))
  } else NA_integer_
  muestra_id <- .muestra_id_spool_dbi()
  snapshot_id <- paste0("spool-snapshot-", muestra_id)
  orden_id <- paste0("spool-ordinal-", .VERSION_SPOOL_MUESTRA_DBI)
  publico <- NULL
  fuente <- NULL
  motivo <- NULL
  if (is.null(preparacion$muestreo) ||
      !isTRUE(preparacion$muestreo$disponible)) {
    motivo <- if (is.null(preparacion$muestreo)) {
      "capacidad_no_aceptada:sonda_muestreo"
    } else preparacion$muestreo$motivo
    if (length(motivo) != 1L || is.na(motivo) || !nzchar(motivo)) {
      motivo <- "capacidad_no_aceptada:sonda_muestreo"
    }
  } else {
    captura_fuente <- .capturar_fuente_muestreada_dbi(
      preparacion$tabla_sql, .lista_muestra_dbi(
        conexion, proyeccion_muestra, preparacion$fechas_marcadas
      ),
      filas_pedidas_motor, n_total, preparacion$dialecto,
      preparacion$muestreo
    )
    fuente <- captura_fuente$fuente
    if (is.null(fuente)) {
      motivo <- captura_fuente$motivo
      if (length(motivo) != 1L || is.na(motivo) || !nzchar(motivo)) {
        motivo <- "capacidad_no_aceptada:fuente_muestreada"
      }
    } else {
      publico <- .publicar_fuente_spool_dbi(
        preparacion, fuente, n_total, id_consulta_n, muestra_id, snapshot_id,
        orden_id
      )
    }
  }
  sql_muestra <- if (is.null(fuente)) NA_character_ else fuente$sql
  bloque_filas <- bloque_filas %||% max(1, min(10000, filas_pedidas_motor))
  if (is.finite(max_bytes_lectura)) {
    # Con `medir_bytes`, el tamano de cada lectura lo decide la medicion dentro
    # del bucle del materializador: la primera fila va sola.
    if (!isTRUE(medir_bytes) &&
        is.finite(estimacion_bytes$bytes_por_fila_max) &&
               estimacion_bytes$bytes_por_fila_max > 0) {
      propuesta <- floor(
        max_bytes_lectura / estimacion_bytes$bytes_por_fila_max
      )
      bloque_filas <- min(bloque_filas, max(1L, as.integer(propuesta)))
    } else {
      bloque_filas <- min(bloque_filas, 100L)
    }
  }
  materializacion <- .materializacion_spool_vacia_dbi(
    backend, max_bytes_lectura, muestra_id, snapshot_id, orden_id,
    motivo = motivo
  )
  spool <- NULL
  perfil_aislado <- NULL
  cobertura_aislada <- .cobertura_dbi_vacia()
  if (is.null(motivo)) {
    inicio_materializacion <- if (!is.null(trazador) &&
                                  isTRUE(trazador$activo)) .ahora_dbi() else NULL
    cpu_materializacion <- if (!is.null(trazador) &&
                               isTRUE(trazador$activo)) .ahora_cpu_dbi() else NULL
    spool <- .materializar_muestra_spool_dbi(
      conexion, sql_muestra, campos, muestra_id, snapshot_id, orden_id,
      presupuesto, bloque_filas = bloque_filas,
      max_bytes = max_bytes_lectura, backend = backend,
      max_filas = filas_efectivas,
      bytes_por_fila_max = estimacion_bytes$bytes_por_fila_max,
      medir_bytes = medir_bytes
    )
    .registrar_etapa_dbi(
      trazador, "materializacion_muestra", inicio_materializacion,
      .ahora_dbi(), cpu_inicio = cpu_materializacion,
      cpu_fin = .ahora_cpu_dbi(), estado = if (isTRUE(spool$ok)) NULL else
        "no_disponible"
    )
    # RMariaDB lee la fecha cero como una fecha del ano -1 (ver
    # `.columnas_fecha_cero_dbi()`). Se vuelve a materializar con esas columnas
    # leidas como texto, que conserva cada valor.
    if (!isTRUE(spool$ok) && length(spool$fecha_cero) && !is.null(fuente)) {
      texto_spool <- .releer_fecha_cero_dbi(
        conexion, campos, preparacion$campos_sql_proyeccion,
        proyeccion_muestra$campos_sql, spool$fecha_cero,
        marcadas = preparacion$fechas_marcadas
      )
      captura_texto <- if (length(texto_spool$leidas)) {
        .capturar_fuente_muestreada_dbi(
          preparacion$tabla_sql, texto_spool$campos_sql_muestra,
          filas_pedidas_motor, n_total, preparacion$dialecto,
          preparacion$muestreo
        )
      } else list(fuente = NULL)
      if (!is.null(captura_texto$fuente)) {
        try(unlink(spool$path, force = TRUE), silent = TRUE)
        proyeccion_muestra$campos_sql <- texto_spool$campos_sql_muestra
        fuente <- captura_texto$fuente
        publico <- .publicar_fuente_spool_dbi(
          preparacion, fuente, n_total, id_consulta_n, muestra_id,
          snapshot_id, orden_id
        )
        sql_muestra <- fuente$sql
        inicio_materializacion <- if (!is.null(trazador) &&
                                      isTRUE(trazador$activo)) .ahora_dbi() else NULL
        cpu_materializacion <- if (!is.null(trazador) &&
                                   isTRUE(trazador$activo)) .ahora_cpu_dbi() else NULL
        spool <- .materializar_muestra_spool_dbi(
          conexion, sql_muestra, campos, muestra_id, snapshot_id, orden_id,
          presupuesto, bloque_filas = bloque_filas,
          max_bytes = max_bytes_lectura, backend = backend,
          max_filas = filas_efectivas,
          bytes_por_fila_max = estimacion_bytes$bytes_por_fila_max,
          medir_bytes = medir_bytes
        )
        .registrar_etapa_dbi(
          trazador, "materializacion_muestra", inicio_materializacion,
          .ahora_dbi(), cpu_inicio = cpu_materializacion,
          cpu_fin = .ahora_cpu_dbi(), estado = if (isTRUE(spool$ok)) NULL else
            "no_disponible"
        )
      }
    }
    if (!isTRUE(spool$ok)) {
      motivo <- spool$motivo
      presupuesto$fallas_consultas[[length(presupuesto$fallas_consultas) + 1L]] <-
        list(
          etapa = "materializacion_muestra",
          consulta_id = if (is.null(spool$consulta)) NA_integer_ else
            as.integer(spool$consulta$consulta_id),
          motivo = as.character(spool$motivo), sqlstate = NA_character_,
          tipo = .clasificar_falla_consulta_dbi(
            NA_character_, spool$motivo, spool$reconocido %||% NA_character_
          )
        )
    }
    materializacion <- .materializacion_spool_vacia_dbi(
      backend, max_bytes_lectura, muestra_id, snapshot_id, orden_id,
      estado = if (!isTRUE(spool$ok) ||
                   (isTRUE(spool$truncada) &&
                    identical(as.numeric(spool$n_filas), 0))) "no_disponible" else
        "cerrada_verificada",
      motivo = if (isTRUE(spool$truncada)) spool$motivo else motivo
    )
    materializacion$estimacion_bytes <- estimacion_bytes
    materializacion$filas_solicitadas <- preparacion$muestra_motor
    materializacion$filas_efectivas <- filas_efectivas
    materializacion$filas_por_celdas <- alcance$filas_por_celdas
    materializacion$filas_por_bytes <- alcance$filas_por_bytes
    materializacion$max_celdas_muestra <- max_celdas_muestra
    materializacion$max_bytes_muestra <- max_bytes_muestra
    materializacion$checksum <- spool$checksum
    materializacion$bytes <- spool$bytes
    materializacion$n_filas <- spool$n_filas
    materializacion$validado_relectura <- isTRUE(spool$ok) && !(
      isTRUE(spool$truncada) && identical(as.numeric(spool$n_filas), 0)
    )
    materializacion$recortada <- isTRUE(spool$truncada)
    materializacion$bytes_medidos <- spool$bytes
    if (!isTRUE(spool$ok) && grepl(
      "error_lectura_spool", as.character(spool$motivo), fixed = TRUE,
      useBytes = TRUE
    )) {
      aislado <- tryCatch(
        .bloque_muestra_dbi(
          conexion, tabla, preparacion$tabla_sql, preparacion$campos,
          preparacion$campos_sql_proyeccion, preparacion$muestra,
          preparacion$muestra_motor, preparacion$orden_muestra,
          preparacion$orden_sql, preparacion$dialecto, n_total, presupuesto,
          info_conexion, argumentos, muestreo = preparacion$muestreo,
          prototipo = preparacion$prototipo, tipos_declarados = preparacion$tipos,
          tipos_motor = preparacion$esquema$tipos_motor,
          max_celdas_muestra = Inf, max_bytes_muestra = Inf,
          enmascaradas = preparacion$enmascaradas,
          tipo_mixto = preparacion$tipo_mixto,
          fechas_marcadas = preparacion$fechas_marcadas,
          bits = preparacion$bits,
          almacenamiento_sqlite = preparacion$almacenamiento_sqlite
        ),
        error = function(e) {
          .repropagar_transaccion_dbi(e)
          NULL
        }
      )
      if (!is.null(aislado)) {
        perfil_aislado <- aislado$perfil
        cobertura_aislada <- aislado$cobertura
      }
    }
  }
  reintentos_muestreo <- 0L
  metodo_inicial <- if (is.null(publico)) NA_character_ else publico$metodo
  metodo_reintento <- NA_character_
  motivo_reintento <- NA_character_
  guardia_reintento <- NULL
  if (is.null(motivo) && !is.null(spool) && isTRUE(spool$ok) &&
      !isTRUE(spool$truncada) &&
      is.finite(filas_efectivas) && filas_efectivas > 0 &&
      !is.null(publico) && grepl("^tablesample_", publico$metodo) &&
      isTRUE(spool$n_filas < filas_efectivas / 2)) {
    candidatos <- .candidatos_muestreo_dbi(
      conexion, preparacion$dialecto,
      tipo_objeto = preparacion$tipo_objeto
    )
    objetivo_reintento <- min(
      preparacion$muestra_motor * 2, if (is.finite(n_total)) n_total else
        preparacion$muestra_motor * 2
    )
    pendientes_mediana <- if (
      "mediana" %in% preparacion$metricas_ejecucion &&
      isTRUE(incluir_valores)
    ) sum(preparacion$es_numerico) else 1L
    decision_reintento <- .alternativa_muestreo_reintento_dbi(
      candidatos, metodo_inicial, .senas_conexion_dbi(conexion), n_total,
      objetivo_reintento, pendientes_mediana
    )
    alternativa <- decision_reintento$candidato
    guardia_reintento <- decision_reintento$guardia
    motivo_reintento <- decision_reintento$motivo
    if (!is.null(alternativa)) {
      metodo_reintento <- alternativa$nombre
      resolucion_reintento <- preparacion$muestreo
      resolucion_reintento$candidato <- alternativa
      captura_reintento <- .capturar_fuente_muestreada_dbi(
        preparacion$tabla_sql, .lista_muestra_dbi(
          conexion, proyeccion_muestra, preparacion$fechas_marcadas
        ),
        objetivo_reintento, n_total, preparacion$dialecto,
        resolucion_reintento
      )
      fuente_reintento <- captura_reintento$fuente
      if (is.null(fuente_reintento) &&
          length(captura_reintento$motivo) == 1L &&
          !is.na(captura_reintento$motivo)) {
        motivo_reintento <- captura_reintento$motivo
      }
      if (!is.null(fuente_reintento)) {
        reintentos_muestreo <- 1L
        publico_reintento <- .publicar_muestreo_dbi(
          resolucion_reintento, fuente_reintento, n_total
        )
        publico_reintento$id_consulta_n <- id_consulta_n
        publico_reintento$muestra_id <- muestra_id
        publico_reintento$snapshot_id <- snapshot_id
        publico_reintento$orden_id <- orden_id
        inicio_materializacion <- if (!is.null(trazador) &&
                                      isTRUE(trazador$activo)) .ahora_dbi() else NULL
        cpu_materializacion <- if (!is.null(trazador) &&
                                   isTRUE(trazador$activo)) .ahora_cpu_dbi() else NULL
        spool_reintento <- .materializar_muestra_spool_dbi(
          conexion, fuente_reintento$sql, campos, muestra_id, snapshot_id,
          orden_id,
          presupuesto, bloque_filas = bloque_filas,
          max_bytes = max_bytes_lectura, backend = backend,
          max_filas = filas_efectivas,
          bytes_por_fila_max = estimacion_bytes$bytes_por_fila_max,
          medir_bytes = medir_bytes
        )
        .registrar_etapa_dbi(
          trazador, "materializacion_muestra", inicio_materializacion,
          .ahora_dbi(), cpu_inicio = cpu_materializacion,
          cpu_fin = .ahora_cpu_dbi(), estado = if (isTRUE(spool_reintento$ok)) NULL else
            "no_disponible"
        )
        mejor <- .mejor_spool_muestra_dbi(spool, spool_reintento)
        uso_reintento <- identical(mejor, spool_reintento)
        if (uso_reintento) {
          try(unlink(spool$path, force = TRUE), silent = TRUE)
          spool <- spool_reintento
          publico <- publico_reintento
          sql_muestra <- fuente_reintento$sql
          materializacion <- .materializacion_spool_vacia_dbi(
            backend, max_bytes_lectura, muestra_id, snapshot_id, orden_id,
            estado = "cerrada_verificada",
            motivo = if (isTRUE(spool$truncada)) spool$motivo else motivo
          )
          materializacion$estimacion_bytes <- estimacion_bytes
          materializacion$filas_solicitadas <- preparacion$muestra_motor
          materializacion$filas_efectivas <- filas_efectivas
          materializacion$filas_por_celdas <- alcance$filas_por_celdas
          materializacion$filas_por_bytes <- alcance$filas_por_bytes
          materializacion$max_celdas_muestra <- max_celdas_muestra
          materializacion$max_bytes_muestra <- max_bytes_muestra
          materializacion$checksum <- spool$checksum
          materializacion$bytes <- spool$bytes
          materializacion$n_filas <- spool$n_filas
          materializacion$validado_relectura <- TRUE
          materializacion$recortada <- isTRUE(spool$truncada)
          materializacion$bytes_medidos <- spool$bytes
        } else {
          try(unlink(spool_reintento$path, force = TRUE), silent = TRUE)
          motivo_nuevo <- paste(
            "La primera muestra se conserv\u00f3 porque el reintent\u00f3 no trajo m\u00e1s filas."
          )
          motivo_reintento <- if (is.na(motivo_reintento)) motivo_nuevo else
            paste(motivo_reintento, motivo_nuevo)
        }
        if (!isTRUE(spool_reintento$ok)) {
          motivo_nuevo <- paste(
            "El reintent\u00f3 fall\u00f3 y la primera muestra v\u00e1lida se conserv\u00f3."
          )
          motivo_reintento <- if (is.na(motivo_reintento)) motivo_nuevo else
            paste(motivo_reintento, motivo_nuevo)
        }
      }
    }
  }
  if (is.null(publico)) {
    publico <- list(
      disponible = FALSE, metodo = NA_character_, metodo_muestreo = NA_character_,
      funcion_muestreo = NA_character_, descripcion = NA_character_,
      fraccion = NA_real_, tamano_muestra = filas_efectivas,
      filas_solicitadas = preparacion$muestra_motor,
      filas_pedidas = filas_efectivas, filas_obtenidas = NA_real_,
      universo = n_total, muestra_id = muestra_id, snapshot_id = snapshot_id,
      orden_id = orden_id, reproducible = FALSE, id_consulta_n = id_consulta_n,
      motivo_filas_obtenidas = NA_character_
    )
  }
  materializacion$estimacion_bytes <- estimacion_bytes
  materializacion$filas_solicitadas <- preparacion$muestra_motor
  materializacion$filas_efectivas <- filas_efectivas
  materializacion$filas_por_celdas <- alcance$filas_por_celdas
  materializacion$filas_por_bytes <- alcance$filas_por_bytes
  materializacion$max_celdas_muestra <- max_celdas_muestra
  materializacion$max_bytes_muestra <- max_bytes_muestra
  materializacion$max_bytes_materializacion <- max_bytes_materializacion
  materializacion$presupuesto_efectivo <- max_bytes_lectura
  publico$filas_solicitadas_sin_topes <- preparacion$muestra_motor
  publico$filas_solicitadas <- preparacion$muestra_motor
  publico$filas_pedidas <- filas_efectivas
  publico$max_celdas_muestra <- max_celdas_muestra
  publico$max_bytes_muestra <- max_bytes_muestra
  publico$filas_por_celdas <- alcance$filas_por_celdas
  publico$filas_por_bytes <- alcance$filas_por_bytes
  publico$bytes_por_fila_estimados <- estimacion_bytes$bytes_por_fila
  publico$estimacion_bytes <- estimacion_bytes
  # Una materializacion truncada y verificada puede contener cero filas. Se
  # conserva ese cero aunque la lectura de chunks se marque inutil para el
  # perfil: `NA` significaria que no se pudo saber cuantas filas llegaron.
  # Solo el cero: si la lectura falla con filas materializadas, al perfil no
  # llego ninguna y publicar su numero seria afirmar una muestra que no hay.
  spool_n_filas_verificado <- if (!is.null(spool) && isTRUE(spool$ok) &&
                                  length(spool$n_filas) == 1L &&
                                  identical(as.numeric(spool$n_filas), 0)) {
    0
  } else NA_real_
  if (!is.null(spool) && isTRUE(spool$ok)) {
    inicio_lectura_spool <- if (!is.null(trazador) &&
                                isTRUE(trazador$activo)) .ahora_dbi() else NULL
    cpu_lectura_spool <- if (!is.null(trazador) &&
                             isTRUE(trazador$activo)) .ahora_cpu_dbi() else NULL
    leido <- .leer_spool_muestra_dbi(spool$path, devolver_chunks = TRUE)
    .registrar_etapa_dbi(
      trazador, "lectura_spool", inicio_lectura_spool, .ahora_dbi(),
      cpu_inicio = cpu_lectura_spool, cpu_fin = .ahora_cpu_dbi(),
      estado = if (isTRUE(leido$ok)) NULL else "no_disponible"
    )
    if (!isTRUE(leido$ok)) {
      motivo <- leido$motivo
      spool$ok <- FALSE
    }
    spool_inutil <- !is.null(spool) && isTRUE(spool$truncada) &&
      identical(as.numeric(spool$n_filas), 0)
    if (spool_inutil) {
      motivo <- spool$motivo
      if (is.null(motivo) || is.na(motivo)) {
        motivo <- "muestra_inestable:presupuesto_materializacion"
      }
      leido$ok <- FALSE
    }
  } else {
    leido <- list(ok = FALSE, motivo = motivo)
  }
  spool_valido <- isTRUE(leido$ok)
  n_filas_spool <- if (spool_valido) as.numeric(leido$n_filas) else
    spool_n_filas_verificado
  n_chunks_spool <- if (spool_valido) as.integer(leido$n_chunks) else 0L
  fetches_spool <- if (!is.null(spool)) as.integer(spool$fetches %||% 0L) else 0L
  filas_por_bytes_medidas <- if (is.finite(max_bytes_lectura) &&
                                 spool_valido) n_filas_spool else NA_real_
  fuente_filas_por_bytes <- if (!is.finite(max_bytes_lectura)) {
    "no_aplica"
  } else if (spool_valido) {
    "medicion_materializacion"
  } else {
    "no_disponible"
  }
  bytes_por_fila_medido <- if (!is.null(spool) && spool_valido &&
                               n_filas_spool > 0) {
    as.numeric(spool$bytes_por_fila_medido %||% NA_real_)
  } else NA_real_
  alcance$filas_por_bytes <- filas_por_bytes_medidas
  publico$reintentos <- reintentos_muestreo
  publico$metodo_inicial <- metodo_inicial
  publico$metodo_reintento <- metodo_reintento
  publico$motivo_reintento <- motivo_reintento
  publico$politica_aleatoria_reintento <- guardia_reintento
  publico$filas_obtenidas <- if (is.finite(n_filas_spool)) {
    n_filas_spool
  } else NA_real_
  publico$motivo_filas_obtenidas <- if (is.finite(n_filas_spool)) {
    NA_character_
  } else if (length(motivo) == 1L && !is.na(motivo) && nzchar(as.character(motivo))) {
    as.character(motivo)
  } else {
    "No se pudo conocer cu\u00e1ntas filas devolvi\u00f3 la muestra."
  }
  if (spool_valido) {
    publico$fraccion_solicitada <- .fraccion_solicitada_muestreo_dbi(
      preparacion$muestra_motor, n_total
    )
    publico$fraccion <- .fraccion_muestreo_dbi(n_filas_spool, n_total)
  }
  if (grepl("^tablesample_", as.character(publico$metodo)) ||
      reintentos_muestreo > 0L) {
    publico$coincide_con_lo_pedido <- spool_valido &&
      identical(as.numeric(n_filas_spool), as.numeric(filas_efectivas))
  }
  filas_base <- min(
    as.numeric(preparacion$muestra_motor),
    if (is.finite(n_total)) n_total else preparacion$muestra_motor
  )
  recorte_celdas <- is.finite(alcance$filas_por_celdas) &&
    alcance$filas_por_celdas < filas_base
  recorte_bytes <- isTRUE(spool$truncada)
  recorte_procesamiento <- FALSE
  recorte_topes <- recorte_celdas || recorte_bytes
  materializacion$fraccion_materializada <- if (
    spool_valido && is.finite(n_total)
  ) .fraccion_muestreo_dbi(n_filas_spool, n_total) else NA_real_
  materializacion$tope_que_mando <- if (recorte_bytes) "bytes" else if (
    recorte_celdas
  ) "celdas" else NA_character_
  materializacion$bytes_por_fila_max <- estimacion_bytes$bytes_por_fila_max
  materializacion$filas_por_bytes_cota <- filas_por_bytes_cota
  materializacion$filas_por_bytes_fuente <- fuente_filas_por_bytes
  materializacion$filas_por_bytes <- filas_por_bytes_medidas
  materializacion$bytes_por_fila_medido <- bytes_por_fila_medido
  materializacion$recortada <- recorte_bytes
  if (recorte_bytes && (is.null(materializacion$motivo) ||
                        is.na(materializacion$motivo))) {
    materializacion$motivo <- "muestra_inestable:presupuesto_materializacion"
  }
  muestreo_corto <- spool_valido && filas_efectivas > 0 &&
    n_filas_spool < filas_efectivas / 2
  bloques <- list(
    solicitados = if (spool_valido && n_filas_spool > 0) {
      as.integer(ceiling(n_filas_spool / bloque_filas))
    } else 0L,
    recorridos = n_chunks_spool, filas_vistas = if (spool_valido) {
      n_filas_spool
    } else 0,
    fetches = fetches_spool,
    consultas_sql = if (!is.null(spool) && !is.null(spool$consulta)) 1L else 0L,
    sin_solapamiento = if (spool_valido) TRUE else NA,
    primer_ordinal = if (spool_valido && n_filas_spool > 0) 1 else NA_real_,
    ultimo_ordinal = if (spool_valido && n_filas_spool > 0) n_filas_spool else
      NA_real_
  )
  pasadas <- list(
    primera = "spool", valor = "spool", indice = "spool", lsh = "spool",
    materializacion = "una selecci\u00f3n materializada antes de la primera pasada"
  )
  if (isTRUE(leido$ok)) {
    publico$filas_obtenidas <- leido$n_filas
    publico$motivo_filas_obtenidas <- NA_character_
    publico$tamano_muestra <- min(
      as.numeric(publico$tamano_muestra), as.numeric(leido$n_filas)
    )
    publico$bytes_spool <- leido$bytes
    publico$checksum <- leido$checksum
    publico$backend <- backend
    publico$version <- .VERSION_SPOOL_MUESTRA_DBI
    if (!is.finite(publico$fraccion) || is.na(publico$fraccion)) {
      publico$fraccion <- .fraccion_muestreo_dbi(leido$n_filas, n_total)
    }
  }
  publico$filas_por_bytes <- filas_por_bytes_medidas
  publico$filas_por_bytes_fuente <- fuente_filas_por_bytes
  publico$filas_por_bytes_cota <- filas_por_bytes_cota
  publico$bytes_por_fila_medido <- bytes_por_fila_medido
  datos_materializados <- if (isTRUE(leido$ok)) {
    if (length(leido$chunks)) do.call(rbind, leido$chunks) else {
      # Una tabla vacia conserva la clase de cada columna con el prototipo que
      # ya armo la preparacion: una `DATE` sigue siendo fecha y el periodo se
      # calcula igual que en la via normal y en la memoria.
      prototipo <- preparacion$prototipo
      if (is.data.frame(prototipo)) {
        for (campo in setdiff(campos, names(prototipo))) {
          prototipo[[campo]] <- logical()
        }
        prototipo[0L, campos, drop = FALSE]
      } else {
        as.data.frame(stats::setNames(lapply(seq_along(campos), function(i) {
          columna <- .atributo_columna_dbi(prototipo, campos[[i]], i)
          if (is.null(columna)) logical() else columna[0L]
        }), campos), stringsAsFactors = FALSE)
      }
    }
  } else NULL
  # Lo que la muestra trae para la moda no son columnas de la tabla: se aparta
  # antes de perfilar (`.alinear_moda_spool_dbi()`).
  instantes_escritos <- NULL
  para_moda <- proyeccion_muestra$columnas_moda
  aparte <- which(names(datos_materializados) %in% names(para_moda))
  if (length(aparte)) {
    de_columna <- unname(para_moda[names(datos_materializados)[aparte]])
    traidas <- as.list(.seleccionar_columnas(datos_materializados, aparte))
    instantes_escritos <- stats::setNames(traidas, de_columna)
    datos_materializados <- .seleccionar_columnas(datos_materializados, -aparte)
  }
  datos_materializados <- .marcar_blob_declarado_dbi(
    datos_materializados, preparacion$tipos, preparacion$esquema$tipos_motor
  )
  conversion_muestra <- .convertir_enteros_ancho_muestra_dbi(
    datos_materializados, columnas_castadas, preparacion$tipos
  )
  # La politica de ausencia que vale sobre estas filas: sin la regla de
  # `aplicabilidad` que sobre ellas no da un valor logico, que `perfilar()` no
  # recibe (ver `.aplicabilidad_sobre_datos_dbi()`, que la declara mas abajo).
  # Y una regla que mira otras filas no se decide sobre una parte de la tabla, ni
  # sobre la tabla en el orden en que el motor la eligio.
  parcial <- function(datos) {
    if (is.finite(n_total) && nrow(datos) == n_total) "orden" else TRUE
  }
  argumentos_ausencia <- .argumentos_ausencia_sobre_datos_dbi(
    conversion_muestra$datos, argumentos, parcial(conversion_muestra$datos), n_total
  )
  # La media, la mediana y el desvio de un decimal que llego como texto y
  # quedo en doble se publican del texto, no de los dobles.
  decimales_texto <- .media_mediana_decimales_muestra_dbi(
    datos_materializados, conversion_muestra$datos, columnas_castadas,
    preparacion$tipos, politica = argumentos_ausencia
  )
  datos_completos <- .ajustar_sentinelas_real_dbi(
    conversion_muestra$datos, campos, preparacion$tipos,
    argumentos[["sentinelas_numericos"]],
    tipos_motor = preparacion$esquema$tipos_motor,
    senas = .senas_conexion_dbi(conexion)
  )
  # Las columnas de los periodos, en la clase de fecha con que las lee el
  # resumen. Solo convierte las numericas que el resumen declara fecha; el
  # texto y el periodo ilegible los decide `perfilar()` sobre las filas de
  # cada llamada (la muestra recortada y la materializacion completa), con su
  # `aplicabilidad` ya resuelta. Asi el recorte no hereda la decision de otras
  # filas.
  datos_completos <- .convertir_periodos_muestra_dbi(
    datos_completos, campos, preparacion$prototipo, preparacion$tipos,
    argumentos$periodos
  )
  datos <- datos_completos
  if (!is.null(datos) && is.finite(preparacion$muestra) &&
      nrow(datos) > preparacion$muestra) {
    # El recorte diagnostico es una lectura local del mismo spool; no vuelve a
    # emitir la seleccion ni elige otra muestra.
    n_diagnosticos <- as.integer(preparacion$muestra)
    datos <- if (n_diagnosticos > 0L) datos[seq_len(n_diagnosticos), , drop = FALSE] else
      datos[0L, , drop = FALSE]
  }
  perfil <- perfil_aislado
  # Las metricas del resumen se afirman solo sobre la materializacion que
  # `muestra_motor` pidio. Hay dos puertas por las que no la hay, y las dos
  # cierran igual -`no_disponible`, sin tamano ni fraccion de la muestra-:
  # el spool no se pudo leer y lo que queda es el perfil aislado, otra lectura
  # sin la columna rota (aca); o el spool se leyo y el perfil de todas sus
  # filas fallo (mas abajo). Lo que cambia es que puede mostrar
  # `resumen_tabla$columnas`. El aislado es una muestra entera de las columnas
  # sanas, y una columna rota no les saca sus cuentas: se publican las de las
  # filas que se perfilaron, con `n` igual a esas filas (ver donde se arma
  # `columnas`). En la otra puerta lo unico perfilado es un recorte de un
  # spool mas grande, y `n` queda sin dato.
  resumen_sin_materializacion <- !is.null(perfil_aislado)
  perfil_completo_fallido <- FALSE
  perfil_resumen <- perfil
  motivo_metricas <- if (resumen_sin_materializacion) {
    .MOTIVO_RESUMEN_SIN_MATERIALIZACION_DBI
  } else if (is.null(motivo)) {
    paste(
      "Medido sobre la \u00fanica selecci\u00f3n materializada en el spool de sesi\u00f3n",
      "cliente; las pasadas de esta salida leen el mismo `muestra_id`."
    )
  } else as.character(motivo)
  estado_metricas <- if (resumen_sin_materializacion || is.null(perfil)) {
    "no_disponible"
  } else "observado_muestra"
  tamano_muestra_metricas <- if (resumen_sin_materializacion) {
    NA_real_
  } else publico$filas_obtenidas
  fraccion_muestra_metricas <- if (!is.null(perfil_aislado)) {
    NA_real_
  } else publico$fraccion
  cobertura <- cobertura_aislada
  if (isTRUE(spool$ok) && length(spool$fecha_cero_texto)) {
    cobertura <- rbind(cobertura, .cobertura_fecha_cero_dbi(
      tabla, spool$fecha_cero_texto, sql_muestra
    ))
  }
  if (isTRUE(spool$ok) && length(spool$fecha_incompleta_texto)) {
    cobertura <- rbind(cobertura, .cobertura_fecha_incompleta_dbi(
      tabla, spool$fecha_incompleta_texto, sql_muestra
    ))
  }
  if (reintentos_muestreo > 0L || muestreo_corto) {
    estado_muestreo <- if (muestreo_corto) "degradado" else "medido"
    motivo_muestreo <- if (muestreo_corto) {
      paste0(
        "La muestra final contiene ", .entero_sql_dbi(n_filas_spool),
        " de ", .entero_sql_dbi(filas_efectivas),
        if (filas_efectivas == 1L) " fila pedida." else " filas pedidas."
      )
    } else {
      paste0(
        "La muestra inicial fue corta y el reintent\u00f3 con `",
        as.character(publico$metodo), "` alcanz\u00f3 el tama\u00f1o pedido."
      )
    }
    cobertura <- rbind(cobertura, .registro_cobertura_dbi(
      "resumen_tabla", .texto_tabla_dbi(tabla), estado_muestreo,
      motivo_muestreo,
      "Revisar `meta$muestreo` para los m\u00e9todos y filas de cada intento.",
      publico$sql
    ))
  }
  if (!is.null(perfil_aislado)) {
    cobertura <- rbind(
      cobertura,
      .registro_cobertura_dbi(
        "resumen_tabla", paste(campos, collapse = ", "), "no_disponible",
        motivo_metricas,
        "Corregir la vista o repetir la materializaci\u00f3n completa antes de usar el resumen."
      )
    )
  }
  # Lo leido entero, tambien las columnas enmascaradas que no se perfilan: su
  # completitud sale de aca (ver abajo).
  datos_todos <- datos_completos
  if (isTRUE(leido$ok) && (nrow(datos) > 0L ||
                          (is.finite(n_total) && n_total == 0))) {
    if (is.finite(max_bytes_procesamiento) &&
        as.numeric(utils::object.size(datos_completos)) > max_bytes_procesamiento) {
      motivo <- "muestra_inestable:presupuesto_procesamiento"
      recorte_procesamiento <- TRUE
      leido$ok <- FALSE
    } else {
      args <- argumentos
      if (is.null(args$nombre)) {
        args$nombre <- paste0("muestra DBI de ", .texto_tabla_dbi(tabla))
      }
      args$muestra <- Inf
      args$max_celdas_muestra <- Inf
      args$max_bytes_muestra <- Inf
      # Las columnas enmascaradas (DDM) no se perfilan en la muestra: sus
      # valores son la mascara. Ver `.bloque_muestra_dbi()`.
      sacar <- .nombres_presentes(names(datos), preparacion$enmascaradas)
      for (columna in names(datos)[sacar]) {
        cobertura <- rbind(cobertura, .registro_cobertura_dbi(
          "perfil_muestra", columna, "alcance_distinto",
          .motivo_columna_enmascarada_dbi(), .remedio_columna_enmascarada_dbi()
        ))
      }
      if (any(sacar)) datos <- .seleccionar_columnas(datos, which(!sacar))
      # La regla de `aplicabilidad` que sobre estas filas no da un valor logico
      # no se aplica y se declara (ver `.aplicabilidad_sobre_datos_dbi()`).
      resuelto <- .aplicabilidad_sobre_datos_dbi(datos, args, parcial(datos), n_total)
      args <- resuelto$argumentos
      if (nrow(resuelto$otras_filas)) {
        cobertura <- rbind(
          cobertura, .cobertura_otras_filas_dbi(resuelto$otras_filas)
        )
        .avisar_otras_filas_dbi(resuelto$otras_filas)
      }
      if (nrow(resuelto$reglas)) {
        cobertura <- rbind(
          cobertura, .cobertura_aplicabilidad_no_logica_dbi(resuelto$reglas)
        )
        .avisar_muestra_motor_dbi(.aviso_aplicabilidad_no_logica_dbi(resuelto$reglas))
      }
      # `perfilar()` decide los periodos sobre estas filas y esta
      # `aplicabilidad`: el periodo ilegible se omite y vuelve para la
      # cobertura de la muestra, sin heredar la decision de otras filas. Solo
      # con periodos pedidos: el atributo entra en el tamano de la muestra.
      if (length(args$periodos)) {
        attr(datos, "lupa_omitir_periodos_ilegibles_dbi") <- TRUE
      }
      datos <- .con_nan_apartados_dbi(datos, conversion_muestra$nan)
      perfil <- tryCatch(
        .medir_etapa_dbi(
          trazador, "perfilado_muestra",
          do.call(perfilar, c(list(datos = datos), args))
        ),
        error = function(e) e
      )
      if (inherits(perfil, "condition")) {
        motivo <- paste0(
          "muestra_inestable:perfilado_spool: ",
          .motivo_perfilado_muestra_dbi(perfil, datos, args)
        )
        perfil <- NULL
      }
      periodos_omitidos <- if (is.null(perfil)) NULL else {
        omitidos <- attr(perfil, "lupa_periodos_omitidos_dbi", exact = TRUE)
        attr(perfil, "lupa_periodos_omitidos_dbi") <- NULL
        omitidos
      }
      if (is.data.frame(periodos_omitidos) && nrow(periodos_omitidos)) {
        cobertura <- rbind(cobertura, .registro_cobertura_dbi(
          "perfil_muestra", .texto_tabla_dbi(tabla), "degradado",
          .motivo_periodos_muestra_dbi(periodos_omitidos),
          paste(
            "Revisar el tipo de esas columnas o declarar los formatos en el",
            "origen; el resto del perfil de la muestra se calcula igual."
          ),
          sql_muestra
        ))
      }
      if (!is.null(perfil)) {
        perfil <- .ajustar_longitudes_binarias_dbi(
          perfil, datos, proyeccion_muestra$columnas_binarias,
          proyeccion_muestra$columnas_binarias_prefijo
        )
        perfil <- .contar_ausentes_fecha_texto_dbi(
          perfil, datos,
          .columnas_texto_guardado_dbi(preparacion$tipo_mixto), args
        )
        perfil <- .moda_numeros_como_texto_dbi(
          perfil, datos, c(
            columnas_castadas,
            .columnas_texto_guardado_dbi(preparacion$tipo_mixto)
          ), args
        )
      }
      if (!is.null(datos_completos) && nrow(datos_completos) != nrow(datos)) {
        if (length(args$periodos)) {
          attr(datos_completos, "lupa_omitir_periodos_ilegibles_dbi") <- TRUE
        }
        datos_completos <- .con_nan_apartados_dbi(
          datos_completos, conversion_muestra$nan
        )
        # La regla de `aplicabilidad` se resuelve tambien sobre la
        # materializacion completa: la muestra recortada puede no tener las
        # filas que hacen que la regla deje de ser logica.
        resuelto_completo <- .aplicabilidad_sobre_datos_dbi(
          datos_completos, argumentos, parcial(datos_completos), n_total
        )
        args_completos <- args
        args_completos["aplicabilidad"] <-
          resuelto_completo$argumentos["aplicabilidad"]
        # Una regla se declara una vez: la que ya no daba un valor logico en la
        # muestra recortada ya tiene su fila de cobertura y su aviso.
        nuevas_reglas <- resuelto_completo$reglas
        if (nrow(nuevas_reglas) && nrow(resuelto$reglas)) {
          nuevas_reglas <- nuevas_reglas[
            !.nombres_para_operar(as.character(nuevas_reglas$columna)) %in%
              .nombres_para_operar(as.character(resuelto$reglas$columna)),
            , drop = FALSE
          ]
        }
        if (nrow(nuevas_reglas)) {
          cobertura <- rbind(
            cobertura,
            .cobertura_aplicabilidad_no_logica_dbi(nuevas_reglas)
          )
          .avisar_muestra_motor_dbi(.aviso_aplicabilidad_no_logica_dbi(
            nuevas_reglas
          ))
        }
        perfil_resumen <- tryCatch(
          do.call(perfilar, c(list(datos = datos_completos), args_completos)),
          error = function(e) NULL
        )
        perfil_completo_fallido <- is.null(perfil_resumen)
        resumen_sin_materializacion <- perfil_completo_fallido
      } else {
        perfil_resumen <- perfil
      }
      if (!is.null(perfil)) {
        perfil <- .ajustar_textos_largos_dbi(
          perfil, proyeccion_muestra$columnas_texto_largo
        )
      }
      if (!is.null(perfil_resumen) &&
          !identical(perfil_resumen, perfil) &&
          is.data.frame(datos_completos)) {
        perfil_resumen <- .ajustar_textos_largos_dbi(
          perfil_resumen, proyeccion_muestra$columnas_texto_largo
        )
      }
      # `perfilar()` decidio los rellenos de las columnas protegidas sobre la
      # muestra del motor, y con `universo = "muestra_motor"` no hay conteo de
      # la tabla entera que los confirme: vuelven al piso, como los no
      # confirmados de la via SQL (`.rellenos_confirmados_tabla_dbi()`). Sin
      # esto la cedula valida de un cliente frecuente -600 de 20.600
      # movimientos- era "relleno" en la muestra y salia en la moda, los
      # ejemplos y la evidencia de `obs`. Medido.
      proteger_spool <- .protege_argumentos(args)
      if (!is.null(perfil) && proteger_spool) {
        # Los valores protegidos de la muestra, para el mensaje del motor de las
        # demas tablas de una coleccion: ver `.activar_valores_motor()`.
        tryCatch({
          protegidas <- .columnas_personales_protegidas(perfil$datos_personales)
          .sumar_valores_motor(
            .valores_publicables_protegidos(datos, protegidas),
            .fechas_que_identifican(datos, protegidas)
          )
        }, error = function(e) NULL)
        candidatos <- tryCatch(.rellenos_de_columnas(
          datos, .columnas_personales_protegidas(perfil$datos_personales)
        ), error = function(e) character())
        if (length(candidatos)) {
          perfil <- .proteger_con_valores_dbi(
            perfil, candidatos, as.character(perfil$columnas$columna)
          )
          if (!is.null(perfil_resumen) && !identical(perfil_resumen, perfil)) {
            # El resumen de `muestra_motor` usa la materializacion completa,
            # pero los rellenos se deciden sobre la muestra diagnostica. La
            # proteccion que esa muestra justifico tambien debe alcanzar el
            # perfil completo, o sus ejemplos vuelven a publicar el valor.
            perfil_resumen <- .proteger_con_valores_dbi(
              perfil_resumen, candidatos,
              as.character(perfil_resumen$columnas$columna)
            )
          }
        }
      }
    }
  } else if (isTRUE(leido$ok) && !(is.finite(n_total) && n_total == 0)) {
    metodo_vacio <- if (is.null(publico$metodo) ||
                        is.na(publico$metodo) || !nzchar(publico$metodo)) {
      "muestreo_sin_metodo"
    } else as.character(publico$metodo)
    motivo <- paste0("muestra_vacia:", metodo_vacio, "_sin_filas")
  }
  # Una tabla sin filas se perfila igual -el perfil de la muestra lleva las
  # columnas y sus tipos-, pero la muestra no tiene filas, y el resumen dice lo
  # que dice una muestra vacia de una tabla con filas y la via de solo
  # agregados: `muestra_vacia:<metodo>`, sin ceros ni estados observados. Antes
  # publicaba `n_validos`, `n_faltantes` y `n_distintos` en cero como
  # `observado_muestra`, y lo demas con `muestra_inestable:sin_valores_validos`.
  motivo_muestra_sin_filas <- NULL
  if (isTRUE(leido$ok) && is.null(motivo) && !is.null(perfil) &&
      NROW(datos_completos) == 0L) {
    metodo_vacio <- if (is.null(publico$metodo) ||
                        is.na(publico$metodo) || !nzchar(publico$metodo)) {
      "muestreo_sin_metodo"
    } else as.character(publico$metodo)
    motivo_muestra_sin_filas <- paste0("muestra_vacia:", metodo_vacio, "_sin_filas")
  }
  recorte_topes <- recorte_celdas || recorte_bytes || recorte_procesamiento
  tope_que_mando <- if (recorte_procesamiento) {
    "procesamiento"
  } else if (recorte_bytes) {
    "bytes"
  } else if (recorte_celdas) {
    "celdas"
  } else NA_character_
  materializacion$tope_que_mando <- tope_que_mando
  materializacion$recortada <- recorte_bytes
  if (recorte_procesamiento) {
    materializacion$motivo <- "muestra_inestable:presupuesto_procesamiento"
  }
  if (recorte_bytes) {
    cobertura <- rbind(cobertura, .registro_cobertura_dbi(
      "resumen_tabla", .texto_tabla_dbi(tabla), "alcance_distinto",
      paste(
        "El resumen describe las filas que entraron al spool; la",
        "materializaci\u00f3n qued\u00f3 recortada por el presupuesto de bytes."
      ),
      "Revisar `meta$materializacion` para el total pedido y el tope aplicado."
    ))
  }
  # Un reintento que recupera la muestra no avisa: lo que se pidio llego y la
  # escasez transitoria queda en `meta$muestreo` (`reintentos`,
  # `metodo_inicial`), como en la via de solo agregados. Si hay otro motivo de
  # aviso, el mensaje tambien nombra el reintento.
  if (recorte_topes || muestreo_corto) {
    motivos_aviso <- character()
    if (recorte_bytes) motivos_aviso <- c(
      motivos_aviso,
      paste0(
        "la materializaci\u00f3n se acot\u00f3 a ",
        .entero_sql_dbi(n_filas_spool), if (n_filas_spool == 1L) " fila por el presupuesto de bytes" else " filas por el presupuesto de bytes"
      )
    )
    if (recorte_celdas) motivos_aviso <- c(
      motivos_aviso,
      paste0(
        "la muestra se acot\u00f3 a ", .entero_sql_dbi(filas_efectivas),
        if (filas_efectivas == 1L) " fila por el presupuesto de celdas" else " filas por el presupuesto de celdas"
      )
    )
    if (recorte_procesamiento) motivos_aviso <- c(
      motivos_aviso,
      "el perfil local se descart\u00f3 porque super\u00f3 el presupuesto de procesamiento"
    )
    if (muestreo_corto) motivos_aviso <- c(
      motivos_aviso,
      paste0(
        "el motor devolvi\u00f3 ", .entero_sql_dbi(n_filas_spool),
        " de ", .entero_sql_dbi(filas_efectivas),
        if (filas_efectivas == 1L) " fila pedida" else " filas pedidas"
      )
    )
    if (reintentos_muestreo > 0L && !muestreo_corto) motivos_aviso <- c(
      motivos_aviso,
      paste0(
        "la primera muestra fue corta y se reintent\u00f3 con `",
        as.character(publico$metodo), "`"
      )
    )
    .avisar_muestra_motor_dbi(
      paste0("La muestra_motor tuvo alcance degradado: ",
             paste(motivos_aviso, collapse = "; "), "."),
      datos = list(
        tope_que_mando = tope_que_mando,
        recorte_bytes = recorte_bytes,
        recorte_celdas = recorte_celdas,
        recorte_procesamiento = recorte_procesamiento,
        muestreo_corto = muestreo_corto
      )
    )
  }
  # El perfil se puede construir despues de leer el spool. Recalcular el
  # estado aqui evita publicar `no_disponible` solo porque al entrar todavia no
  # existia el perfil local; si la materializacion completa fallo, en cambio,
  # la marca queda cerrada aunque el perfil aislado haya llegado.
  motivo_metricas <- if (isTRUE(resumen_sin_materializacion)) {
    .MOTIVO_RESUMEN_SIN_MATERIALIZACION_DBI
  } else if (is.null(motivo)) {
    paste(
      "Medido sobre la \u00fanica selecci\u00f3n materializada en el spool de sesi\u00f3n",
      "cliente; las pasadas de esta salida leen el mismo `muestra_id`."
    )
  } else as.character(motivo)
  estado_metricas <- if (isTRUE(resumen_sin_materializacion)) {
    "no_disponible"
  } else if (is.null(perfil)) {
    "no_disponible"
  } else "observado_muestra"
  tamano_muestra_metricas <- if (isTRUE(resumen_sin_materializacion)) {
    NA_real_
  } else publico$filas_obtenidas
  fraccion_muestra_metricas <- if (!is.null(perfil_aislado)) {
    NA_real_
  } else publico$fraccion
  if (!is.null(perfil)) {
    if (nrow(conversion_muestra$cobertura)) {
      perfil$cobertura_diagnosticos <- rbind(
        perfil$cobertura_diagnosticos, conversion_muestra$cobertura
      )
      rownames(perfil$cobertura_diagnosticos) <- NULL
    }
    perfil$meta$filas_analizadas <- as.numeric(nrow(datos))
    perfil$meta$filas_totales_fuente <- .numero_dbi(n_total)
    perfil$meta$alcance <- list(
      universo_id = "muestra_motor",
      fuente_id = paste0("dbi:", .texto_tabla_dbi(tabla)),
      orden = orden_id, snapshot_id = snapshot_id, muestra_id = muestra_id
    )
    perfil$meta$bloques <- bloques
    perfil$meta$pasadas <- pasadas
    perfil$meta$materializacion <- materializacion
    perfil$meta$muestra <- preparacion$muestra_motor
    perfil$meta$muestra_efectiva <- filas_efectivas
    perfil$meta$celdas_solicitadas <- alcance$celdas_solicitadas
    perfil$meta$celdas_efectivas <- alcance$celdas_efectivas
    perfil$meta$max_celdas_muestra <- max_celdas_muestra
    perfil$meta$max_bytes_muestra <- max_bytes_muestra
    perfil$meta$bytes_sonda <- NA_real_
    perfil$meta$bytes_muestra <- if (spool_valido) spool$bytes else NA_real_
    perfil$meta$tope_que_mando <- tope_que_mando
    perfil$meta$tope_que_mando_texto <- if (recorte_topes) {
      if (recorte_procesamiento) {
        "El perfil local se descart\u00f3 al superar el presupuesto de procesamiento."
      } else if (recorte_bytes) {
        paste0(
          "La materializaci\u00f3n se acot\u00f3 a ",
          .entero_sql_dbi(n_filas_spool),
          if (n_filas_spool == 1L) " fila por el presupuesto de bytes." else
            " filas por el presupuesto de bytes."
        )
      } else {
        paste0(
          "La muestra del motor qued\u00f3 acotada a ",
          .entero_sql_dbi(filas_efectivas),
          if (filas_efectivas == 1L) " fila antes de leerla." else
            " filas antes de leerla."
        )
      }
    } else NA_character_
    perfil$meta$origen_dbi <- list(
      tipo = "DBI", conexion = info_conexion,
      tabla = .texto_tabla_dbi(tabla), muestreo = publico,
      materializacion = materializacion, solo_lectura = TRUE,
      objetos_temporales = FALSE
    )
    perfil <- .cobertura_orden_inestable_spool_dbi(perfil)
  }
  columnas <- lapply(campos, function(campo) .fila_resumen_dbi(campo, n_total))
  columnas <- if (length(columnas)) {
    as.data.frame(do.call(rbind, lapply(columnas, as.data.frame)),
                  stringsAsFactors = FALSE)
  } else .columnas_dbi_vacias()
  perfil_columnas <- if (!is.null(perfil_resumen) &&
                         is.data.frame(perfil_resumen$columnas)) {
    perfil_resumen$columnas
  } else if (!perfil_completo_fallido && !is.null(perfil) &&
             is.data.frame(perfil$columnas)) {
    perfil$columnas
  } else NULL
  if (!is.null(perfil_columnas) && is.data.frame(perfil_columnas)) {
    # Por nombre y no por posicion: una columna enmascarada no entra en el
    # perfil, y copiar por posicion reciclaba las de las demas
    # columnas sobre la tabla entera.
    posicion <- .indice_nombre(
      as.character(columnas$columna), as.character(perfil_columnas$columna)
    )
    comunes <- intersect(names(columnas), names(perfil_columnas))
    for (nombre in setdiff(comunes, c("n", "columna"))) {
      columnas[[nombre]] <- perfil_columnas[[nombre]][posicion]
    }
    if (all(c("n", "n_faltantes") %in% names(perfil_columnas))) {
      # Los validos son los del universo de la columna: con `aplicabilidad` o
      # `columnas_opcionales` declaradas, `n - n_faltantes` contaba las filas
      # que no aplican (cinco validos con tres celdas no nulas). Sin
      # declaracion `n_aplicables` es `n` y la cuenta es la de siempre.
      universo_columna <- if ("n_aplicables" %in% names(perfil_columnas)) {
        as.numeric(perfil_columnas$n_aplicables)[posicion]
      } else as.numeric(perfil_columnas$n)[posicion]
      columnas$n_validos <- universo_columna -
        as.numeric(perfil_columnas$n_faltantes)[posicion]
    }
    # La completitud de la que no se perfilo, sobre las mismas filas: DDM
    # conserva el nulo, y es lo unico de la columna que describe el dato.
    for (k in which(is.na(posicion))) {
      j <- .indice_nombre(as.character(columnas$columna[[k]]), names(datos_todos))
      if (is.na(j) || !nrow(datos_todos)) next
      faltan <- sum(is.na(datos_todos[[j]]))
      columnas$n_faltantes[[k]] <- faltan
      columnas$n_validos[[k]] <- nrow(datos_todos) - faltan
      columnas$prop_faltantes[[k]] <- faltan / nrow(datos_todos)
    }
    # `n` es el total de la tabla, como en la via de solo agregados y como
    # dice la ayuda: las demas cuentas son de la muestra y se leen contra el.
    # Eso supone que lo perfilado es la muestra que se pidio. Cuando no lo es
    # -el spool quedo recortado por el presupuesto de bytes, o no se pudo leer
    # y lo que hay es el perfil aislado-, el total de la tabla al lado de los
    # validos de unas pocas filas se leia como una columna casi vacia: ahi `n`
    # es la cantidad de filas perfiladas.
    n_perfil <- suppressWarnings(as.numeric(perfil_columnas$n))
    n_perfil <- n_perfil[is.finite(n_perfil)]
    if (!length(n_perfil) && is.data.frame(datos)) {
      n_perfil <- as.numeric(nrow(datos))
    }
    perfilado_parcial <- isTRUE(recorte_bytes) || !is.null(perfil_aislado)
    columnas$n <- if (perfilado_parcial && length(n_perfil)) {
      n_perfil[[1L]]
    } else .conteo_dbi(n_total)
  }
  if (isTRUE(perfil_completo_fallido)) {
    # El perfil corto sigue disponible como diagnostico, pero no midio el
    # tamano de la materializacion completa que el resumen debia describir.
    columnas$n <- NA_real_
  }
  faltantes_disfrazados <- rep(NA_real_, nrow(columnas))
  if (!is.null(perfil_columnas) &&
      "n_faltantes_disfrazados" %in% names(perfil_columnas)) {
    posicion_faltantes <- .indice_nombre(
      as.character(columnas$columna), as.character(perfil_columnas$columna)
    )
    faltantes_disfrazados <- suppressWarnings(as.numeric(
      perfil_columnas$n_faltantes_disfrazados[posicion_faltantes]
    ))
  }
  columnas$n_faltantes_disfrazados <- faltantes_disfrazados
  # Con una politica de ausencia declarada el resumen publica ademas sobre que
  # se midio, como el resumen SQL (`.columnas_ausencia_resumen_dbi()`): aca sale
  # del perfil de la materializacion, que ya la aplico.
  politica_ausencia_spool <- .politica_ausencia_spool_dbi(
    argumentos_ausencia, campos
  )
  if (is.null(politica_ausencia_spool) && !identical(
    argumentos_ausencia[["aplicabilidad"]], argumentos[["aplicabilidad"]]
  )) {
    # Lo unico declarado era una regla que sobre estas filas no da un valor
    # logico: no quedo nada que aplicar y la regla se declara aparte. El
    # resumen lo dice, para que la cobertura no declare sin aplicar -y aplicada
    # por `perfil_muestra`- una politica que nadie aplico.
    politica_ausencia_spool <- list(
      campos = character(),
      meta = list(
        sentinelas_numericos = character(), columnas_opcionales = character(),
        aplicabilidad = character(),
        sin_aplicar = data.frame(
          politica = character(), columna = character(), motivo = character(),
          stringsAsFactors = FALSE
        )
      )
    )
  }
  # Los excluidos de las magnitudes, con o sin una politica declarada.
  if (!is.null(perfil_columnas)) {
    posicion_ausencia <- .indice_nombre(
      as.character(columnas$columna), as.character(perfil_columnas$columna)
    )
    for (nombre in intersect(
      c("n_valores_excluidos_resumen", politica_ausencia_spool$campos),
      names(perfil_columnas)
    )) {
      columnas[[nombre]] <- suppressWarnings(as.numeric(
        perfil_columnas[[nombre]][posicion_ausencia]
      ))
    }
  }
  if (!is.null(motivo_muestra_sin_filas)) {
    for (nombre in setdiff(names(columnas), c("columna", "n"))) {
      columnas[[nombre]][] <- NA
    }
  }
  metricas <- preparacion$metricas_ejecucion
  # Si no hubo muestra, `metricas_ejecucion` puede quedar vacio porque la
  # capacidad de muestreo se rechazo durante la preparacion. Igual hay que
  # publicar cada metrica solicitada como no calculada: quitar las filas haria
  # parecer que nunca se pidieron. Cuando hay perfil, se conserva la lista de
  # ejecucion para no publicar estrategias que el plan retiro.
  metricas_registro <- if (is.null(perfil)) {
    preparacion$metricas
  } else metricas
  n_conocido <- length(n_total) == 1L && is.finite(n_total)
  motivo_n <- if (n_conocido) {
    NA_character_
  } else if (!is.null(consulta_n) && length(consulta_n$motivo) == 1L &&
             !is.na(consulta_n$motivo) && nzchar(as.character(consulta_n$motivo))) {
    as.character(consulta_n$motivo)
  } else if (length(motivo) == 1L && !is.na(motivo) && nzchar(as.character(motivo))) {
    as.character(motivo)
  } else {
    "No se pudo conocer `n` dentro del presupuesto de consultas."
  }
  estado_n <- if (n_conocido) "calculado" else "no_disponible"
  metadatos_muestra <- .metadatos_sql_dbi(
    alcance = "muestra", universo = n_total,
    tamano_muestra = tamano_muestra_metricas,
    fraccion = fraccion_muestra_metricas, metodo = "spool_sesion_cliente",
    error_esperado = NA_character_, id_consulta = if (is.null(spool)) {
      NA_integer_
    } else spool$consulta$consulta_id
  )
  metadatos_muestra$muestreo_regla <- if (is.null(spool)) {
    list(disponible = FALSE)
  } else if (is.null(preparacion$muestreo)) {
    list(disponible = FALSE)
  } else preparacion$muestreo
  metadatos_muestra$fraccion_regla <- fraccion_muestra_metricas
  metadatos_faltantes <- metadatos_muestra
  metadatos_faltantes$error_esperado <- "muestra"
  campos_metricas_publicas <- unlist(
    .CAMPOS_METRICA_DBI[metricas_registro], use.names = FALSE
  )
  motivos_metricas_publicas <- if (is.null(perfil_aislado) &&
                                   !is.null(perfil)) {
    vapply(campos_metricas_publicas, function(nombre) {
      .clasificar_metrica_muestreo_dbi(
        nombre, metadatos_muestra$muestreo_regla,
        metadatos_muestra$fraccion_regla
      )$motivo
    }, character(1L))
  } else {
    rep_len(motivo_metricas, length(campos_metricas_publicas))
  }
  if (!is.null(motivo_muestra_sin_filas)) {
    estado_metricas <- "no_disponible"
    motivos_metricas_publicas <- rep_len(
      motivo_muestra_sin_filas, length(campos_metricas_publicas)
    )
  }
  registros <- list(.registro_sql_dbi(
    campos, rep("n", length(campos)), estado_n, motivo_n,
    preparacion$sql_conteo,
    metadatos = .metadatos_sql_dbi(
      alcance = "tabla_completa", universo = n_total,
      tamano_muestra = tamano_muestra_metricas,
      fraccion = fraccion_muestra_metricas, metodo = "conteo_universo",
      error_esperado = "no_aplica", id_consulta = id_consulta_n
    ),
    medicion = if (is.null(consulta_n)) NULL else consulta_n,
    etapa = "conteo_filas"
  ))
  for (i in seq_along(campos)) {
    campos_metrica <- unlist(
      .CAMPOS_METRICA_DBI[metricas_registro], use.names = FALSE
    )
    if (length(campos_metrica)) {
      registros[[length(registros) + 1L]] <- .registro_sql_dbi(
        campos[[i]], campos_metrica,
        estado_metricas,
        motivos_metricas_publicas, sql_muestra,
        metadatos = metadatos_muestra,
        medicion = if (is.null(spool)) NULL else spool$consulta,
        etapa = "lectura_spool_muestra"
      )
    }
    faltante <- columnas$n_faltantes_disfrazados[[i]]
    registros[[length(registros) + 1L]] <- .registro_sql_dbi(
      campos[[i]], "n_faltantes_disfrazados",
      if (is.finite(faltante)) "calculado" else "no_disponible",
      if (is.finite(faltante)) NA_character_ else
        "No se pudo contar los faltantes disfrazados en la muestra.",
      sql_muestra, metadatos = metadatos_faltantes,
      medicion = if (is.null(spool)) NULL else spool$consulta,
      etapa = "faltantes_disfrazados"
    )
  }
  # Las columnas que el esquema no pudo leer -sin permiso segun el catalogo,
  # rechazadas por el motor, o con un nombre que la sesion no puede escribir- se
  # declaran como en la via SQL y en la de bloques: esta via las dejaba fuera de
  # `columnas`, de `sql` y de la cobertura, y la tabla salia con menos columnas
  # sin decirlo. No hay completitud que publicar:
  # no se leyeron.
  ilegibles <- preparacion$esquema$ilegibles
  if (length(ilegibles)) {
    filas_ilegibles <- lapply(ilegibles, function(campo) {
      fila <- as.data.frame(
        .fila_resumen_dbi(campo, n_total), stringsAsFactors = FALSE
      )
      fila$n_faltantes_disfrazados <- NA_real_
      fila
    })
    filas_ilegibles <- do.call(rbind, filas_ilegibles)
    # Con una politica de ausencia las demas traen sus cuentas, que estas no
    # tienen: sin esas columnas `rbind()` abortaba la corrida entera.
    for (nombre in setdiff(names(columnas), names(filas_ilegibles))) {
      filas_ilegibles[[nombre]] <- rep(
        columnas[[nombre]][NA_integer_], nrow(filas_ilegibles)
      )
    }
    columnas <- rbind(columnas, filas_ilegibles[names(columnas)])
    rownames(columnas) <- NULL
    campos_metrica <- unlist(.CAMPOS_METRICA_DBI[metricas_registro], use.names = FALSE)
    for (campo in ilegibles) {
      if (!length(campos_metrica)) next
      registros[[length(registros) + 1L]] <- .registro_sql_dbi(
        campo, campos_metrica, "no_disponible",
        preparacion$esquema$motivos[[campo]], NA_character_,
        metadatos = .metadatos_sql_dbi(),
        medicion = list(consulta_id = NA_integer_, etapa = "esquema")
      )
      registros[[length(registros) + 1L]] <- .registro_sql_dbi(
        campo, "n_faltantes_disfrazados", "no_disponible",
        "No se pudo leer la columna para contar faltantes disfrazados.",
        NA_character_, metadatos = metadatos_faltantes,
        medicion = list(consulta_id = NA_integer_, etapa = "esquema"),
        etapa = "faltantes_disfrazados"
      )
    }
  }
  sql <- if (length(registros)) do.call(rbind, registros) else {
    .registro_sql_dbi(character(), character(), character(), character(), character())
  }
  # La lectura exacta de un DECIMAL ancho puede dejar el perfil local en
  # `omitidos_precision`: hay extremos y conteos, pero no una media, mediana o
  # desvio representables como doble. Si esas filas quedan con el motivo
  # generico de ausencia, se pierde la causa que ya conoce el perfil.
  if (is.data.frame(sql) && nrow(sql) && is.data.frame(perfil$columnas) &&
      "estado_resumen_cuantitativo" %in% names(perfil$columnas)) {
    for (campo in campos) {
      posicion_campo <- .indice_nombre(
        as.character(campo), as.character(perfil$columnas$columna)
      )
      tipo <- .atributo_columna_dbi(
        preparacion$tipos, campo, match(campo, campos)
      ) %||% NA_character_
      if (is.na(posicion_campo) ||
          !identical(as.character(perfil$columnas$estado_resumen_cuantitativo[[
            posicion_campo
          ]]), "omitidos_precision") ||
          !.tipo_declarado_decimal_dbi(tipo)) next
      tocar <- as.character(sql$columna) == campo &
        as.character(sql$metrica) %in% c(
          "minimo", "media", "mediana", "desvio"
        ) & (is.na(sql$motivo) |
               startsWith(as.character(sql$motivo), "La consulta termin"))
      sql$motivo[tocar] <- .MOTIVO_DECIMAL_ANCHO_SPOOL_DBI
    }
  }
  alineada <- .alinear_moda_spool_dbi(
    columnas, sql, datos_completos, campos,
    tipos = preparacion$esquema$tipos_motor %||% preparacion$tipos,
    conexion = conexion, prototipo = preparacion$prototipo,
    textos = datos_materializados, instantes = instantes_escritos,
    politica = argumentos_ausencia,
    texto_guardado = .columnas_texto_guardado_dbi(preparacion$tipo_mixto)
  )
  alineada <- .alinear_distintos_spool_dbi(
    alineada$columnas, alineada$sql, datos_completos, campos,
    tipos = preparacion$esquema$tipos_motor %||% preparacion$tipos,
    conexion = conexion, textos = datos_materializados,
    instantes = instantes_escritos, politica = argumentos_ausencia
  )
  columnas <- alineada$columnas
  sql <- alineada$sql
  if (isTRUE(as.numeric(perfil$general$filas) == nrow(datos_completos))) {
    perfil <- .reconciliar_duplicados_muestra_dbi(
      perfil, datos_materializados, datos_completos, campos,
      preparacion$tipos, preparacion$esquema$tipos_motor, columnas_castadas,
      sentinelas_numericos = argumentos[["sentinelas_numericos"]],
      cadenas_ausencia = argumentos[["cadenas_ausencia"]],
      escritos = instantes_escritos
    )
  }
  perfil <- .perfil_con_nanosegundos_dbi(
    perfil, datos_completos, instantes_escritos, function(campo) {
      .atributo_columna_dbi(
        preparacion$esquema$tipos_motor %||% preparacion$tipos, campo, NA_integer_
      ) %||% NA_character_
    }, conexion, argumentos_ausencia
  )
  sql <- .marcar_nivel_sql_dbi(sql)
  if (!is.null(motivo)) {
    cobertura <- rbind(cobertura, .registro_cobertura_dbi(
      "perfil_muestra", .texto_tabla_dbi(tabla), "no_disponible", motivo,
      paste(
        "No se publica una muestra parcial: corregir el presupuesto, la",
        "capacidad o el error declarado y repetir la materializaci\u00f3n."
      ), sql_muestra
    ))
  }
  meta <- list(
    universo = "muestra_motor", alcance = list(
      universo_id = "muestra_motor",
      fuente_id = paste0("dbi:", .texto_tabla_dbi(tabla)),
      orden = orden_id, snapshot_id = snapshot_id, muestra_id = muestra_id
    ), alcance_texto = "tabla_muestreada",
    tabla = .texto_tabla_dbi(tabla), filas = n_total,
    filas_obtenidas_muestra = publico$filas_obtenidas,
    motor = info_conexion, sql_conteo_filas = preparacion$sql_conteo,
    muestreo = publico, origen_dbi = list(
      tipo = "DBI", tabla = .texto_tabla_dbi(tabla), muestreo = publico,
      materializacion = materializacion, solo_lectura = TRUE,
      objetos_temporales = FALSE
    ),
    materializacion = materializacion,
    solo_lectura = TRUE, objetos_temporales = FALSE, snapshot = FALSE,
    nota_snapshot = paste(
      "`snapshot_id` identifica la fotograf\u00eda del spool cliente y no demuestra",
      "una instant\u00e1nea transaccional del motor. S\u00f3lo se publica evidencia",
      "positiva de snapshot cuando el adaptador la demuestra."
    ),
    estabilidad = .evaluar_estabilidad_dbi(
      tabla,
      motivo_no_verificada = paste(
        "Con `universo = \"muestra_motor\"` no se reescanea la tabla completa",
        "al cierre; el resumen y la muestra comparten la misma materializaci\u00f3n local."
      )
    ),
    clave = preparacion$catalogo_cardinalidad,
    catalogo = preparacion$catalogo_garantias,
    estrategia_mediana = .publicar_estrategia_mediana_dbi(preparacion),
    metricas = preparacion$metricas, metricas_ejecucion = metricas,
    politica_costo = preparacion$politica_costo,
    estrategia_distintos = .publicar_estrategia_distintos_dbi(
      preparacion$estrategia_distintos
    ),
    estimacion_derrame = preparacion$estimacion_derrame,
    estimacion_derrame_moda = preparacion$estimacion_derrame_moda,
    estimacion_derrame_mediana = preparacion$estimacion_derrame_mediana,
    max_bytes_procesamiento = max_bytes_procesamiento,
    max_bytes_materializacion = max_bytes_materializacion,
    bloques = bloques, pasadas = pasadas,
    consultas = list(
      emitidas = presupuesto$usadas, presupuesto = presupuesto$max,
      agotado = isTRUE(presupuesto$agotado),
      fallas = .publicar_fallas_consultas_dbi(presupuesto),
      sondas_fallidas = .publicar_fallas_sondas_dbi(presupuesto)
    ),
    plan = NULL,
    proteccion_personal = list(
      aplicada = FALSE, base = "se resuelve en el perfil de muestra",
      columnas = character()
    )
  )
  # La medicion de la muestra y todas sus pasadas quedan con un solo alcance.
  # El RSS del proceso no se adivina desde R: queda NA salvo que el juez de
  # banco lo mida desde fuera.
  meta$bytes <- list(
    max_bloque = if (is.null(spool) || !length(spool$bytes_bloques)) {
      if (spool_valido) 0 else NA_real_
    } else max(spool$bytes_bloques),
    entrada = if (is.null(spool)) NA_real_ else spool$bytes,
    texto = NA_real_, retenidos = NA_real_, rss_maximo = NA_real_
  )
  meta$bytes_muestra <- if (is.null(spool)) NA_real_ else spool$bytes
  meta$max_celdas_muestra <- max_celdas_muestra
  meta$max_bytes_muestra <- max_bytes_muestra
  meta$tope_que_mando <- tope_que_mando
  meta$muestra_solicitada <- preparacion$muestra_motor
  meta$muestra_efectiva <- filas_efectivas
  meta$tiempos <- .resumen_tiempos_dbi(trazador)
  meta$vigilante <- list(eventos = if (is.null(spool)) {
    .eventos_spool_vacios_dbi()
  } else spool$eventos)
  if (!is.null(perfil)) {
    perfil$meta$bytes <- meta$bytes
    perfil$meta$vigilante <- meta$vigilante
    perfil$meta$tiempos <- meta$tiempos
  }
  if (!is.null(perfil)) {
    args_proteger <- .protege_argumentos(argumentos)
    if (args_proteger) {
      columnas_personales <- .columnas_personales_protegidas(
        perfil$datos_personales
      )
      if (length(columnas_personales)) {
        columnas[.nombres_para_operar(columnas$columna) %in%
                   .nombres_para_operar(columnas_personales), "moda"] <- NA_character_
      }
      meta$proteccion_personal <- list(
        aplicada = TRUE, base = "perfil_muestra",
        columnas = columnas_personales
      )
    } else {
      meta$proteccion_personal <- list(
        aplicada = FALSE, base = "desactivada por el usuario",
        columnas = character()
      )
    }
  }
  if (length(ilegibles)) {
    cobertura <- rbind(cobertura, .cobertura_ilegibles_dbi(preparacion$esquema))
  }
  fallas_consultas <- .publicar_fallas_consultas_dbi(presupuesto)
  if (is.data.frame(fallas_consultas) && nrow(fallas_consultas)) {
    cobertura <- rbind(cobertura, .registro_cobertura_dbi(
      "resumen_tabla", .texto_tabla_dbi(tabla), "degradado",
      paste0(
        "Fallaron ", nrow(fallas_consultas),
        " consultas solicitadas; revisar",
        " `resumen_tabla$meta$consultas$fallas`."
      ),
      "Revisar el motivo del motor, reducir el alcance o repetir con otra muestra.",
      NA_character_
    ))
  }
  # Lo que el resumen aplico de la politica declarada: aca, todo lo que aplico
  # `perfilar()` sobre la materializacion. Sin esto la cobertura declaraba
  # `degradado` unas cifras que ya salen con la politica aplicada.
  if (is.list(politica_ausencia_spool) && !is.null(perfil_columnas)) {
    meta$politica_ausencia <- politica_ausencia_spool$meta
  }
  resumen <- list(
    columnas = columnas, sql = sql, cobertura = cobertura,
    literales = character(), meta = meta, tiempos = meta$tiempos,
    # Lo usa y lo quita `.declarar_afirmados_sin_valor_dbi()`.
    hechos_columnas = .hechos_perfil_muestra_dbi(
      columnas, perfil_columnas, datos = datos_completos,
      argumentos = argumentos
    )
  )
  if (is.data.frame(fallas_consultas) && nrow(fallas_consultas)) {
    .avisar_muestra_motor_dbi(
      paste0(
        "Una o m\u00e1s consultas solicitadas no estuvieron disponibles (",
        nrow(fallas_consultas), "). El detalle queda en",
        " `resumen_tabla$meta$consultas$fallas`."
      ),
      datos = list(fallas = fallas_consultas)
    )
  }
  resumen <- .resumen_sin_otras_filas_dbi(
    resumen, .reglas_marcadas(argumentos_ausencia[["aplicabilidad"]])
  )
  columnas_decimal <- .columnas_decimal_doble_muestra_dbi(
    datos_completos, campos, preparacion$tipos, politica = argumentos_ausencia
  )
  estructura <- list(
    resumen_tabla = resumen,
    perfil_muestra = perfil
  )
  estructura <- .publicar_media_mediana_decimal_muestra_dbi(
    estructura, decimales_texto
  )
  estructura <- .tapar_desvio_decimal_doble_muestra_dbi(
    estructura, datos_completos, campos, preparacion$tipos, conexion,
    desvio_exacto = names(Filter(function(x) {
      isTRUE(is.finite(x$desvio))
    }, decimales_texto)), politica = argumentos_ausencia
  )
  estructura <- .aplicar_guardas_salida_muestra_dbi(
    estructura, incluir_valores = incluir_valores,
    columnas_decimal = columnas_decimal,
    motivos_decimal = if (length(columnas_decimal)) {
      stats::setNames(
        rep(.motivo_decimal_doble_dbi(), length(columnas_decimal)),
        columnas_decimal
      )
    } else NULL
  )
  if (!is.null(spool$path)) unlink(spool$path, force = TRUE)
  estructura <- .sellar_perfil_dbi(estructura)
  estructura
}

# La media, la mediana y el desvio de cada decimal que la muestra trajo como
# texto -para no perder sus cifras- y la conversion dejo en doble: las de
# `perfilar()` salen de esos dobles, y la media y la mediana de los dobles no
# son las del decimal (la de 0,0001 y 0,0002 daba 0,00015000000000000001), y su
# desvio se aparta del del decimal cuando la magnitud es mucho mayor que el
# desvio (un `numeric(18,2)` de 5e14 con centavos: una parte en 300). Salen del
# texto (`.media_mediana_decimal_texto_dbi()`). Un decimal entero que la
# conversion llevo a `integer64` o a `integer` ya es exacto y no entra.
.media_mediana_decimales_muestra_dbi <- function(textos, datos, columnas,
                                                tipos, politica = NULL) {
  salida <- list()
  if (!is.data.frame(textos) || !is.data.frame(datos) || !length(columnas) ||
      nrow(textos) != nrow(datos)) {
    return(salida)
  }
  # Las celdas que no entran en las magnitudes segun la politica de ausencia
  # declarada. Estas cifras reemplazan a las de `perfilar()` en el resumen, y
  # `perfilar()` ya las calculo sin ellas: sumar el texto de todas las celdas
  # publicaba el minimo sin el centinela al lado de la media con el (medido:
  # 1,25 y -2,79 sobre la misma columna).
  fuera_de_magnitudes <- .mascaras_ausencia_muestra_dbi(datos, politica)
  for (columna in intersect(columnas, names(datos))) {
    posicion <- match(columna, names(datos))
    tipo <- .atributo_columna_dbi(tipos, columna, posicion) %||% NA_character_
    x <- datos[[columna]]
    texto <- if (columna %in% names(textos)) textos[[columna]] else
      textos[[posicion]]
    if (!.tipo_decimal_o_moneda_dbi(tipo) || !is.double(x) ||
        inherits(x, "integer64") || !is.character(texto)) {
      next
    }
    fuera <- fuera_de_magnitudes(columna, x)
    salida[[columna]] <- .media_mediana_decimal_texto_dbi(
      if (any(fuera)) texto[!fuera] else texto,
      if (any(fuera)) x[!fuera] else x
    )
  }
  salida
}

# Pone en el resumen del spool la media, la mediana y el desvio del texto de
# cada decimal (`.media_mediana_decimales_muestra_dbi()`), donde el resumen los
# publico: las guardas que vienen despues -la del decimal desde 2^53, la
# privacidad- siguen mandando, y la del desvio de los dobles ya no corre sobre
# el resumen de esas columnas (ver `.tapar_desvio_decimal_doble_muestra_dbi()`).
# `perfil_muestra` es `perfilar()` sobre lo leido y conserva los suyos.
.publicar_media_mediana_decimal_muestra_dbi <- function(resultado, exactas) {
  columnas <- resultado$resumen_tabla$columnas
  if (!length(exactas) || !is.data.frame(columnas)) return(resultado)
  for (columna in names(exactas)) {
    filas <- .nombres_presentes(columnas$columna, columna)
    metricas <- intersect(c("media", "mediana", "desvio"), names(columnas))
    for (metrica in metricas) {
      valor <- exactas[[columna]][[metrica]]
      publicado <- filas & is.finite(suppressWarnings(
        as.numeric(columnas[[metrica]])
      ))
      if (length(valor) == 1L && is.finite(valor) && any(publicado)) {
        columnas[[metrica]][publicado] <- valor
      }
    }
  }
  resultado$resumen_tabla$columnas <- columnas
  resultado
}

# La moda que la muestra leida en R publica, con la regla de la via SQL
# (`.moda_resumen_columna_dbi()`): la de un BLOB o una columna compuesta no se
# publica, con su motivo, y su frecuencia se cuenta; la de un instante y la de
# un decimal son la celda que guarda el motor, o no se publican. El perfil local
# no la sabia: dejaba la moda y la frecuencia de un compuesto en `NA` y el
# motivo era el generico ("la consulta termino sin un valor"), escribia el
# instante con todas las cifras del doble y contaba juntas las celdas que el
# doble no separa. La frecuencia de un compuesto se cuenta sobre las celdas que
# llegaron como lista (una lista, un mapa, un BLOB); una estructura o un arreglo
# de largo fijo llegan como tabla o matriz, donde una celda nula y una con todos
# sus campos nulos se leen igual, y ahi no se cuenta.
.MOTIVO_FRECUENCIA_COMPUESTA_LECTURA_R_DBI <- paste(
  "La frecuencia de la moda de una estructura o de un arreglo de largo fijo",
  "no se cuenta en la muestra le\u00edda en R: la lectura no distingue una",
  "celda nula de una con todos sus campos nulos. La cuenta el motor con",
  "`bloque_muestra = \"solo_agregados\"`."
)

.alinear_moda_spool_dbi <- function(columnas, sql, datos, campos, tipos,
                                    conexion, prototipo = NULL, textos = NULL,
                                    instantes = NULL, politica = NULL,
                                    texto_guardado = character()) {
  sin_cambios <- list(columnas = columnas, sql = sql)
  if (!is.data.frame(datos) || !is.data.frame(sql) || !nrow(sql) ||
      !is.data.frame(columnas) ||
      !all(c("moda", "frecuencia_moda") %in% names(columnas))) {
    return(sin_cambios)
  }
  columna_sql <- .nombres_para_operar(as.character(sql$columna))
  # La moda cuenta las celdas validas de las filas a las que la columna aplica,
  # centinelas incluidos: lo que cuentan la via SQL y `perfilar()`.
  no_aplica <- .mascaras_ausencia_muestra_dbi(
    datos, politica, centinelas = FALSE
  )
  for (i in seq_along(campos)) {
    campo <- campos[[i]]
    posicion_datos <- .indice_nombre(campo, names(datos))
    j <- .indice_nombre(campo, as.character(columnas$columna))
    if (is.na(posicion_datos) || is.na(j)) next
    propia <- columna_sql %in% .nombres_para_operar(campo)
    fila_moda <- which(propia & sql$metrica == "moda")
    fila_frecuencia <- which(propia & sql$metrica == "frecuencia_moda")
    # Sin `"moda"` en `metricas` no hay registro, y el resumen de la muestra la
    # trae igual: sigue la misma regla.
    if (length(fila_moda) &&
        !any(sql$estado[fila_moda] %in% .ESTADOS_QUE_AFIRMAN_VALOR_DBI)) next
    v <- datos[[posicion_datos]]
    tipo <- .atributo_columna_dbi(tipos, campo, i) %||% NA_character_
    # Un instante con nanosegundos llega a R con microsegundos, como en la via
    # SQL (`.tipo_instante_nanosegundos_dbi()`): sin la escritura del motor la moda
    # no es una celda y la frecuencia junta celdas distintas que R lee iguales.
    if (inherits(v, "POSIXt") && .tipo_instante_nanosegundos_dbi(tipo) &&
        is.null(instantes[[campo]])) {
      columnas$moda[[j]] <- NA_character_
      sql$estado[fila_moda] <- "no_disponible"
      sql$motivo[fila_moda] <- .MOTIVO_MODA_NANOSEGUNDOS
      if (length(fila_frecuencia)) {
        columnas$frecuencia_moda[[j]] <- NA_real_
        sql$estado[fila_frecuencia] <- "no_disponible"
        sql$motivo[fila_frecuencia] <- .MOTIVO_FRECUENCIA_INSTANTE_LECTURA_R_DBI
      }
      next
    }
    # Sin un valor contado por `perfilar()` no hay moda que alinear: la columna
    # vacia y la que no se perfilo siguen su regla.
    contada <- isTRUE(as.numeric(columnas$frecuencia_moda[[j]]) >= 1)
    cuentan <- function() !is.na(v) & !no_aplica(campo, v)
    moda <- if (!contada) {
      NULL
    } else if (inherits(v, "POSIXt") ||
               (inherits(v, "Date") && !is.null(instantes[[campo]]))) {
      .moda_instante_muestra_dbi(
        v[cuentan()], instantes[[campo]][cuentan()], tipo, conexion
      )
    } else {
      posicion_texto <- .indice_nombre(campo, names(textos))
      if (is.na(posicion_texto) || !is.character(textos[[posicion_texto]]) ||
          !(.nombres_presentes(campo, texto_guardado) ||
              .moda_la_escribe_el_motor_dbi(
                conexion, tipo, .atributo_columna_dbi(prototipo, campo, i), v,
                c(columnas$minimo[[j]], columnas$maximo[[j]])
              ))) NULL else {
        .moda_numero_escrito_dbi(textos[[posicion_texto]][cuentan()])
      }
    }
    if (!is.null(moda)) {
      columnas$moda[[j]] <- moda$moda
      columnas$frecuencia_moda[[j]] <- moda$frecuencia
      if (!is.null(moda$motivo)) {
        sql$estado[fila_moda] <- "no_disponible"
        sql$motivo[fila_moda] <- moda$motivo
      }
      if (is.na(moda$frecuencia)) {
        sql$estado[fila_frecuencia] <- "no_disponible"
        sql$motivo[fila_frecuencia] <- .MOTIVO_FRECUENCIA_INSTANTE_LECTURA_R_DBI
      }
      next
    }
    blob <- .es_columna_blob(v)
    # `perfilar()` la callo: es un texto que el motor mando sin contenido.
    if (is.na(columnas$moda[[j]]) && is.character(v) &&
        isTRUE(columnas$frecuencia_moda[[j]] > 1) &&
        any(.extraer_textos_largos_dbi(unique(v))$es_largo)) {
      sql$estado[fila_moda] <- "no_disponible"
      sql$motivo[fila_moda] <- .MOTIVO_MODA_TEXTO_SIN_LEER
      next
    }
    if (!blob && !.valor_compuesto_dbi(v)) next
    en_lista <- is.list(v) && !is.data.frame(v) && is.null(dim(v))
    celdas <- if (en_lista) unclass(v) else NULL
    if (en_lista) {
      celdas <- celdas[!vapply(celdas, is.null, logical(1L)) & !is.na(celdas)]
      # Sin celdas no hay moda que callar: sigue la regla de la columna vacia.
      if (!length(celdas)) next
    }
    columnas$moda[[j]] <- NA_character_
    sql$estado[fila_moda] <- "no_disponible"
    sql$motivo[fila_moda] <- if (blob) .MOTIVO_MODA_BLOB else
      .MOTIVO_MODA_COMPUESTA
    if (!length(fila_frecuencia)) next
    if (en_lista) {
      columnas$frecuencia_moda[[j]] <- max(tabulate(match(celdas, unique(celdas))))
    } else {
      columnas$frecuencia_moda[[j]] <- NA_real_
      sql$estado[fila_frecuencia] <- "no_disponible"
      sql$motivo[fila_frecuencia] <- .MOTIVO_FRECUENCIA_COMPUESTA_LECTURA_R_DBI
    }
  }
  list(columnas = columnas, sql = sql)
}

# Los distintos de la muestra leida en R, por celda. `perfilar()` los cuenta sobre
# los dobles, que juntan un decimal de muchas cifras o un instante lejano con su
# vecino (`.celdas_exactas_dbi()`): tres decimales daban uno, con frecuencia uno.
# Donde la muestra trae la escritura del motor decide ella; sin ella, no se
# publican. Tampoco el desvio de esos instantes, si sale del redondeo.
.alinear_distintos_spool_dbi <- function(columnas, sql, datos, campos, tipos,
                                         conexion, textos = NULL,
                                         instantes = NULL, politica = NULL) {
  salida <- list(columnas = columnas, sql = sql)
  if (!is.data.frame(datos) || !is.data.frame(sql) || !nrow(sql) ||
      !is.data.frame(columnas) || !"n_distintos" %in% names(columnas)) {
    return(salida)
  }
  no_aplica <- .mascaras_ausencia_muestra_dbi(
    datos, politica, centinelas = FALSE
  )
  columna_sql <- .nombres_para_operar(as.character(sql$columna))
  retirar <- function(campo, j, metricas,
                      motivo = .MOTIVO_CELDAS_LEIDAS_JUNTAS_DBI) {
    for (metrica in intersect(metricas, names(columnas))) {
      columnas[[metrica]][[j]] <<- NA
    }
    filas <- columna_sql %in% .nombres_para_operar(campo) &
      as.character(sql$metrica) %in% metricas &
      as.character(sql$estado) %in% .ESTADOS_QUE_AFIRMAN_VALOR_DBI
    sql$estado[filas] <<- "no_disponible"
    sql$motivo[filas] <<- motivo
  }
  for (i in seq_along(campos)) {
    campo <- campos[[i]]
    posicion <- .indice_nombre(campo, names(datos))
    j <- .indice_nombre(campo, as.character(columnas$columna))
    if (is.na(posicion) || is.na(j)) next
    v <- datos[[posicion]]
    if (!is.double(v) || !is.null(dim(v))) next
    cuentan <- which(!is.na(v) & !no_aplica(campo, v))
    x <- v[cuentan]
    tipo <- .atributo_columna_dbi(tipos, campo, i) %||% NA_character_
    # Horas sin la fraccion que declara su tipo: lo que se cuente sobre ellas es de
    # otros valores (`.hora_sin_fraccion_dbi()`).
    if (.hora_sin_fraccion_dbi(x, tipo, conexion)) {
      retirar(
        campo, j,
        c("n_distintos", "tasa_distintos", "moda", "frecuencia_moda", "minimo", "maximo",
          "media", "mediana", "desvio"),
        .MOTIVO_HORA_SIN_FRACCION_MUESTRA_DBI
      )
      next
    }
    exactas <- .celdas_exactas_dbi(
      x, .tipo_con_escritura_dbi(tipo, instantes[[campo]]), conexion
    )
    # Las celdas con nanosegundos son las que el motor escribio.
    if (.tipo_instante_nanosegundos_dbi(tipo) && !is.null(instantes[[campo]])) {
      exactas[!is.na(instantes[[campo]][cuentan])] <- FALSE
    }
    if (all(exactas %in% TRUE)) next
    instante <- inherits(v, "POSIXt")
    escrito <- if (instante) instantes[[campo]] else {
      k <- .indice_nombre(campo, names(textos))
      if (!is.na(k) && is.character(textos[[k]])) {
        # `1.50` y `1.5` son el mismo numero.
        .numero_escrito_canonico(.recortar_borde_texto(textos[[k]]))
      }
    }
    escrito <- if (length(escrito) == length(v)) {
      as.character(escrito)[cuentan]
    } else rep(NA_character_, length(x))
    con_texto <- !is.na(escrito)
    if (any(!con_texto & exactas %in% FALSE)) {
      retirar(campo, j, c("n_distintos", "tasa_distintos"))
    } else {
      dobles <- as.numeric(x)
      leidos <- length(unique(dobles))
      n <- length(unique(escrito[con_texto])) +
        length(unique(dobles[!con_texto]))
      previos <- as.numeric(columnas$n_distintos[[j]])
      if (n != leidos && isTRUE(previos > 0)) {
        columnas$n_distintos[[j]] <- previos + n - leidos
        if ("tasa_distintos" %in% names(columnas)) {
          columnas$tasa_distintos[[j]] <-
            columnas$tasa_distintos[[j]] * (previos + n - leidos) / previos
        }
      }
    }
    desvio <- if ("desvio" %in% names(columnas)) columnas$desvio[[j]] else NA
    if (instante && length(x) > 1L && is.finite(desvio) && (
      desvio == 0 || .desvio_mal_condicionado_dbi(desvio, range(as.numeric(x)))
    )) {
      retirar(campo, j, "desvio")
    }
  }
  list(columnas = columnas, sql = sql)
}

.MOTIVO_HORA_SIN_FRACCION_MUESTRA_DBI <- paste(
  "El controlador entreg\u00f3 las horas de esta columna sin la fracci\u00f3n de segundo",
  "que declara su tipo: valores distintos llegan iguales. La cifra la cuenta el motor",
  "con `bloque_muestra = \"solo_agregados\"`."
)

.MOTIVO_CELDAS_LEIDAS_JUNTAS_DBI <- paste(
  "La muestra se lee en R, con un doble que no distingue todas las cifras que",
  "guarda el motor: valores distintos se contar\u00edan como uno. La cifra la",
  "cuenta el motor con `bloque_muestra = \"solo_agregados\"`."
)

.MOTIVO_FRECUENCIA_INSTANTE_LECTURA_R_DBI <- paste(
  "La frecuencia de la moda de este instante no se cuenta en la muestra le\u00edda",
  "en R: R lo lee con un doble que no distingue toda la fracci\u00f3n que guarda",
  "el motor, y celdas distintas se contar\u00edan como una. La cuenta el motor con",
  "`bloque_muestra = \"solo_agregados\"`."
)

# La moda de un instante de la muestra leida en R, con la regla de la via SQL:
# la celda mas repetida y, entre las empatadas, la primera en el tiempo. Donde la
# muestra trae la escritura del motor (`.instante_escrito_muestra_dbi()`) decide
# ella: dos celdas que R lee iguales se cuentan aparte, y un `9999-12-31 23:59:59`
# -el "sin fecha de fin" de tantas tablas- se publica. En las demas decide el
# doble, si distingue la celda (`.doble_distingue_instante_dbi()`); si no la
# distingue, la moda y su frecuencia quedan sin publicar, con
# su motivo. En SQLite la celda es el numero que guarda, y el doble es ese
# numero (`.texto_instante_doble_dbi()`).
.moda_instante_muestra_dbi <- function(v, escrito, tipo, conexion) {
  presentes <- !is.na(v)
  escrito <- if (length(escrito) == length(v)) {
    as.character(escrito)[presentes]
  } else rep(NA_character_, sum(presentes))
  v <- v[presentes]
  x <- as.numeric(v)
  if (!length(x)) return(NULL)
  es_fecha <- inherits(v, "Date")
  sqlite <- grepl("sqlite", .senas_conexion_dbi(conexion), fixed = TRUE,
                  useBytes = TRUE)
  lejos <- !sqlite & !es_fecha & !.doble_distingue_instante_dbi(
    x, .rejilla_instante_dbi(tipo, conexion)
  )
  por_texto <- !sqlite & !is.na(escrito)
  # La primera celda igual a cada una, por lo que la distingue.
  primera <- integer(length(x))
  iguales <- function(cuales, clave) cuales[match(clave[cuales], clave[cuales])]
  primera[por_texto] <- iguales(which(por_texto), escrito)
  primera[!por_texto] <- iguales(which(!por_texto), x)
  cuentas <- tabulate(primera, nbins = length(x))
  maximo <- max(cuentas)
  if (maximo < 2L && length(x) > 1L) {
    return(list(moda = NA_character_, frecuencia = maximo))
  }
  # El orden del tiempo es el de lo escrito: `-infinity` va antes que todo, y lo
  # que leyo R en su lugar puede ser cualquier fecha.
  empatadas <- which(cuentas == maximo)
  cuando <- if (es_fecha) x[empatadas] * 86400 else x[empatadas]
  escritas <- por_texto[empatadas]
  if (length(empatadas) > 1L && any(escritas)) {
    segundos <- .leer_instante_motor_dbi(escrito[empatadas][escritas])$segundos
    legibles <- !is.na(segundos)
    cuando[which(escritas)[legibles]] <- segundos[legibles]
  }
  gana <- empatadas[[.orden_por_bytes(cuando, escrito[empatadas])[[1L]]]]
  if (por_texto[[gana]]) {
    if (.tipo_instante_nanosegundos_dbi(tipo) &&
        !.instante_sin_nanosegundos_dbi(escrito[[gana]])) {
      return(list(moda = NA_character_, frecuencia = maximo,
                  motivo = .MOTIVO_MODA_NANOSEGUNDOS))
    }
    return(list(moda = .texto_instante_motor_dbi(escrito[[gana]]),
                frecuencia = maximo))
  }
  if (lejos[[gana]]) {
    return(list(moda = NA_character_, frecuencia = NA_real_,
                motivo = .MOTIVO_MODA_INSTANTE_INEXACTO))
  }
  list(
    moda = if (es_fecha) .texto_valor(v[gana]) else
      .texto_instante_doble_dbi(x[[gana]], tipo, conexion),
    frecuencia = maximo
  )
}

# El perfil de la muestra de una columna con nanosegundos (`TIMESTAMP_NS`), que R lee
# con microsegundos: dos celdas distintas eran una, y `perfil_muestra` daba menos
# distintos, una moda que no es ninguna celda y una constante que no lo es. Se cuenta
# por la celda que escribio el motor (`escritos`, solo las que R no lee enteras). Sin
# ninguna de esas, el perfil queda como esta. Las filas duplicadas las cuenta
# `.reconciliar_duplicados_muestra_dbi()`.
.perfil_con_nanosegundos_dbi <- function(perfil, datos, escritos, tipo_de,
                                         conexion, politica) {
  if (!is.list(perfil) || !is.data.frame(perfil$columnas) ||
      !is.data.frame(datos) || !length(escritos)) return(perfil)
  # El perfil puede ser de las primeras filas de las que se leyeron.
  filas <- as.numeric(perfil$general$filas)
  if (!isTRUE(filas > 0 && filas <= nrow(datos))) return(perfil)
  if (filas < nrow(datos)) {
    escritos <- lapply(escritos, function(x) {
      if (length(x) == nrow(datos)) x[seq_len(filas)] else x
    })
    datos <- datos[seq_len(filas), , drop = FALSE]
  }
  campos <- names(escritos)[vapply(names(escritos), function(campo) {
    .es_tipo_submicro_dbi(tipo_de(campo)) &&
      inherits(datos[[campo]], "POSIXt") &&
      length(escritos[[campo]]) == nrow(datos) && any(!is.na(escritos[[campo]]))
  }, logical(1L))]
  if (!length(campos)) return(perfil)
  no_aplica <- .mascaras_ausencia_muestra_dbi(datos, politica, centinelas = FALSE)
  celdas <- datos
  for (campo in campos) {
    celdas[[campo]] <- .celdas_de_instante_dbi(datos[[campo]], escritos[[campo]])
  }
  motivo <- paste(
    "R lee la columna con menos cifras del segundo de las que guarda el motor: en",
    "la muestra, celdas distintas parec\u00edan iguales."
  )
  retirados <- list()
  columnas <- perfil$columnas
  hallazgos <- perfil$hallazgos
  quitar <- rep(FALSE, NROW(hallazgos))
  es_hallazgo <- function(tipos, campo = NULL) {
    si <- as.character(hallazgos$tipo_hallazgo) %in% tipos
    if (is.null(campo)) si else {
      si & .nombres_presentes(as.character(hallazgos$columna), campo)
    }
  }
  for (campo in campos) {
    x <- datos[[campo]]
    j <- .indice_nombre(campo, as.character(columnas$columna))
    cuentan <- !is.na(x) & !no_aplica(campo, x)
    if (is.na(j) || !any(cuentan)) next
    moda <- .moda_instante_muestra_dbi(
      x[cuentan], as.character(escritos[[campo]])[cuentan], tipo_de(campo), conexion
    )
    leidos <- as.numeric(columnas$n_distintos[[j]])
    n <- length(unique(celdas[[campo]][cuentan]))
    if (isTRUE(leidos > 0) && n != leidos) {
      columnas$n_distintos[[j]] <- if (is.integer(columnas$n_distintos)) {
        as.integer(n)
      } else n
      if ("tasa_distintos" %in% names(columnas)) {
        columnas$tasa_distintos[[j]] <- columnas$tasa_distintos[[j]] * n / leidos
      }
      de_cuenta <- es_hallazgo(c("constante", "casi_constante"), campo)
      retirados <- c(retirados, lapply(which(de_cuenta), function(i) list(
        tipo = as.character(hallazgos$tipo_hallazgo[[i]]), campo = campo
      )))
      quitar <- quitar | de_cuenta
    }
    if (!isTRUE(columnas$dato_personal_protegido[[j]]) && "moda" %in% names(columnas)) {
      # Un infinito, como lo escribe `perfilar()`.
      columnas$moda[[j]] <- sub("^(-?)infinity$", "\\1Inf", moda$moda, perl = TRUE)
      if (!is.null(moda$motivo)) retirados <- c(retirados, list(list(
        tipo = "moda", campo = campo, motivo = moda$motivo,
        remedio = .REMEDIO_MODA_NANOSEGUNDOS
      )))
    }
    if ("frecuencia_moda" %in% names(columnas) &&
        is.finite(as.numeric(columnas$frecuencia_moda[[j]]))) {
      columnas$frecuencia_moda[[j]] <- if (is.integer(columnas$frecuencia_moda)) {
        as.integer(moda$frecuencia)
      } else moda$frecuencia
    }
  }
  perfil$columnas <- columnas
  # Dos columnas que R leyo iguales y no lo son.
  pares <- perfil$general$columnas_duplicadas
  if (is.data.frame(pares) && nrow(pares)) {
    distintas <- vapply(seq_len(nrow(pares)), function(i) {
      dos <- as.character(unlist(pares[i, c("columna_1", "columna_2")]))
      if (!any(dos %in% campos)) return(FALSE)
      !identical(celdas[[dos[[1L]]]], celdas[[dos[[2L]]]])
    }, logical(1L))
    if (any(distintas)) {
      perfil$general$columnas_duplicadas <- pares[!distintas, , drop = FALSE]
      de_columnas <- es_hallazgo(
        "columnas_duplicadas", as.character(pares$columna_1[distintas])
      )
      retirados <- c(retirados, lapply(which(de_columnas), function(i) list(
        tipo = "columnas_duplicadas", campo = as.character(hallazgos$columna[[i]])
      )))
      quitar <- quitar | de_columnas
    }
  }
  if (is.data.frame(hallazgos)) {
    perfil$hallazgos <- hallazgos[!quitar, , drop = FALSE]
    rownames(perfil$hallazgos) <- NULL
  }
  if (length(retirados)) {
    nuevas <- do.call(rbind, lapply(retirados, function(x) {
      .nuevo_diagnostico_no_evaluado(
        x$tipo, x$campo, x$motivo %||% motivo, x$remedio %||% paste(
          "El resumen del motor (`resumen_tabla`) cuenta las celdas que guarda."
        )
      )
    }))
    cobertura <- perfil$cobertura_diagnosticos
    perfil$cobertura_diagnosticos <- if (is.null(cobertura) || !nrow(cobertura)) {
      nuevas
    } else rbind(cobertura, nuevas)
    rownames(perfil$cobertura_diagnosticos) <- NULL
  }
  perfil
}

# Si la via SQL publica la moda de un numero como la escribe el motor, preguntado
# a la misma funcion que arma su sentencia. Donde publica el numero que lee R -el
# entero que entra, el real, el decimal de SQLite- la moda de `perfilar()` es la
# misma. Un entero que no entro en ningun entero de R quedo en la muestra como
# texto.
.moda_la_escribe_el_motor_dbi <- function(conexion, tipo, prototipo, v,
                                          extremos) {
  if (!.tipo_declarado_decimal_dbi(tipo)) {
    return(is.character(v) && .tipo_declarado_entero_ancho_dbi(tipo))
  }
  extremos <- suppressWarnings(as.numeric(extremos))
  valor <- .expresion_decimal_moda_dbi(
    conexion, "numero", tipo, entero_doble = .entero_doble_ancho_moda_dbi(
      prototipo, tipo, if (all(is.finite(extremos))) extremos
    )
  )
  !identical(valor, "numero")
}

# La moda de una columna de numeros, contada sobre lo que escribio el motor. No
# hace falta preguntar si el doble alcanza para cada celda: `DECIMAL(38,4)` con
# 700000000000000000000000000 tiene una sola cifra significativa y el doble guarda
# 699999999999999981813497856.
#
# Una columna numerica de SQLite puede guardar ademas textos (`N/A`, `diez`), y
# entonces llega entera como texto. Entre las empatadas gana la que pone primero el
# motor: los numeros, por su valor, y despues los textos, por sus bytes. Decidido
# letra por letra, de nueves y dieces empatados ganaba "10" con solo haber un `N/A`
# en otra fila. Un texto con bytes invalidos no se puede publicar y no compite.
#
# `frecuencias`, cuantas filas tiene cada texto; sin ellas, una. `moda = NA` si
# ninguna celda se repite, y `NULL` si no queda ninguna.
.moda_numero_escrito_dbi <- function(texto, frecuencias = NULL) {
  texto <- as.character(texto)
  pesos <- if (is.null(frecuencias)) rep(1, length(texto)) else
    as.numeric(frecuencias)
  quedan <- !is.na(texto) & !.texto_analizable(texto)$invalidos
  recortado <- .recortar_borde_texto(texto[quedan])
  texto <- texto[quedan]
  pesos <- pesos[quedan]
  distintos <- unique(recortado)
  escritos <- .numero_escrito_canonico(distintos)[match(recortado, distintos)]
  es_numero <- !is.na(escritos)
  texto[es_numero] <- escritos[es_numero]
  con_texto <- nzchar(recortado)
  texto <- texto[con_texto]
  if (!length(texto)) return(NULL)
  pesos <- pesos[con_texto]
  es_numero <- es_numero[con_texto]
  celdas <- unique(texto)
  cuentas <- as.vector(rowsum(pesos, match(texto, celdas), reorder = TRUE))
  maximo <- max(cuentas)
  if (is.null(frecuencias)) maximo <- as.integer(maximo)
  if (maximo < 2 && sum(pesos) > 1) {
    return(list(moda = NA_character_, frecuencia = maximo))
  }
  empatadas <- celdas[cuentas == maximo]
  numeros <- empatadas[es_numero[match(empatadas, texto)]]
  gana <- if (length(numeros)) .menor_numero_escrito(numeros) else {
    .sort_por_bytes(empatadas)[[1L]]
  }
  list(moda = .infinito_como_r(gana), frecuencia = maximo)
}

# Un numero escrito sin ceros a la derecha de la fraccion, como lo escribe la via
# SQL (`9.0` es `9`), y con todas sus cifras si trae exponente; `NA` si el texto no
# es un numero.
.numero_escrito_canonico <- function(textos) {
  salida <- rep(NA_character_, length(textos))
  llano <- grepl("^[+-]?([0-9]+([.][0-9]*)?|[.][0-9]+)$", textos, perl = TRUE)
  con_punto <- llano & grepl(".", textos, fixed = TRUE, useBytes = TRUE)
  salida[llano] <- textos[llano]
  salida[con_punto] <- sub("[.]$", "", sub("0+$", "", salida[con_punto]))
  especial <- .minusculas_ascii(textos) %in% c("infinity", "-infinity", "nan")
  salida[especial] <- textos[especial]
  for (k in which(grepl("^[+-]?[0-9.]+[eE][+-]?[0-9]+$", textos, perl = TRUE))) {
    valor <- suppressWarnings(as.numeric(textos[[k]]))
    if (is.finite(valor)) salida[[k]] <- .texto_moda(valor)
  }
  salida
}

# En la muestra, la moda de una columna de numeros que quedo como texto: un entero
# desde 2^63 no entra en `integer64`, y `perfilar()` desempata un texto letra por
# letra. De 9223372036854775808 y 18446744073709551615, con la misma frecuencia,
# tomaba el segundo, y el resumen el primero. Solo cambia cual de las empatadas
# se publica.
.moda_numeros_como_texto_dbi <- function(perfil, datos, columnas,
                                         politica = NULL) {
  if (!is.list(perfil) || !is.data.frame(perfil$columnas) ||
      !is.data.frame(datos) ||
      !all(c("moda", "frecuencia_moda") %in% names(perfil$columnas))) {
    return(perfil)
  }
  politica[["sentinelas_numericos"]] <- NULL
  no_aplica <- NULL
  for (columna in intersect(as.character(columnas), names(datos))) {
    valores <- datos[[match(columna, names(datos))]]
    j <- .indice_nombre(columna, as.character(perfil$columnas$columna))
    if (!is.character(valores) || is.na(j) ||
        is.na(perfil$columnas$moda[[j]])) next
    if (is.null(no_aplica)) {
      no_aplica <- .mascaras_ausencia_muestra_dbi(datos, politica)
    }
    moda <- .moda_numero_escrito_dbi(
      valores[!is.na(valores) & !no_aplica(columna, valores)]
    )
    if (!is.null(moda) && !is.na(moda$moda) &&
        isTRUE(moda$frecuencia == perfil$columnas$frecuencia_moda[[j]])) {
      perfil$columnas$moda[[j]] <- moda$moda
    }
  }
  perfil
}

# El menor de unos numeros escritos sin exponente, por su valor exacto y no por
# el doble. Como en el motor, `-Infinity` va antes que todos, y despues de todos
# van `Infinity` y `NaN`.
.menor_numero_escrito <- function(textos) {
  if (length(textos) == 1L) return(textos)
  especial <- match(.minusculas_ascii(textos), c("-infinity", "infinity", "nan"))
  if (any(especial %in% 1L)) return(textos[[match(1L, especial)]])
  numeros <- textos[is.na(especial)]
  if (!length(numeros)) return(textos[[which.min(especial)]])
  if (!all(grepl("^[+-]?([0-9]+([.][0-9]*)?|[.][0-9]+)$", numeros,
                 perl = TRUE))) return(NULL)
  entera <- sub("^0+", "", sub("[.].*$", "", sub("^[+-]", "", numeros)))
  fraccion <- sub("0+$", "", sub("^[^.]*[.]?", "", numeros))
  negativos <- startsWith(numeros, "-") & nzchar(paste0(entera, fraccion))
  cuales <- if (any(negativos)) which(negativos) else seq_along(numeros)
  orden <- .orden_por_bytes(
    nchar(entera[cuales]), entera[cuales], fraccion[cuales],
    decreasing = any(negativos)
  )
  numeros[[cuales[[orden[[1L]]]]]]
}
