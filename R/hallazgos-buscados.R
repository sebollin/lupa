# Que hallazgos sabe buscar cada version del paquete. Un hallazgo que esta en un
# perfil y no en el otro se afirma -aparecio, se resolvio- solo si el otro sabia
# buscarlo: sobre los mismos datos, un perfil guardado por la 0.1.2 contra uno
# nuevo daba una fila `aparecido` por cada diagnostico agregado despues.

# Todos los que emite este paquete. Una prueba exige que las dos listas los
# tengan todos.
.hallazgos_que_busca <- function() {
  .sort_por_bytes(c(.TIPOS_HALLAZGO_COLUMNA_ENTERA_DERIVA,
                    .TIPOS_HALLAZGO_MUESTRA_DERIVA))
}

# Los que buscaban las versiones que no lo registraban en
# `meta$hallazgos_buscados`, por la version que los agrego. Medido con una tabla
# por tipo, perfilada con la 0.1.2 y con esta. No se agrega nada: la version que
# registra el campo no se lee de aca.
.HALLAZGOS_POR_VERSION <- list(
  "0.1.0" = c(
    "alta_cardinalidad", "anio_de_dos_digitos", "bloqueo_por_con_perdida",
    "casi_clave", "casi_duplicados_vocabulario", "celdas_multivaluadas",
    "ceros_no_permitidos", "clave_con_ausentes", "clave_no_unica",
    "codificacion_invalida", "codificacion_rota", "columnas_duplicadas",
    "constante", "controles_invisibles", "coordenada_fuera_dominio",
    "crs_no_declarado", "dato_personal_posible", "desviacion_benford",
    "duplicados_aproximados", "duplicados_exactos_columnas",
    "duplicados_exactos_normalizados", "entidades_html", "espacios_sobrantes",
    "faltantes", "faltantes_disfrazados", "fecha_fallecimiento_fuera_rango",
    "fecha_nacimiento_fuera_rango", "fecha_partida_columnas",
    "filas_duplicadas", "formato_fecha_ambiguo", "formatos_fecha_mixtos",
    "geometria_invalida", "geometria_vacia", "integer64_fuera_precision_double",
    "mayusculas_inconsistentes", "monedas_mixtas", "negativos_no_permitidos",
    "nombres_columnas_problematicos", "normalizacion_unicode",
    "numero_como_texto", "outliers", "patron_raro",
    "posible_ausencia_estructural", "posible_centinela_numerico",
    "posible_identificador", "regla_silencia_ausencia",
    "relacion_aritmetica_columnas", "relacion_orden_columnas",
    "separadores_en_campo", "tipo_compuesto_no_analizado",
    "tipo_declarado_distinto", "tipos_geometria_mixtos", "unidades_mixtas",
    "valor_concentrado", "valor_fuera_de_aplicabilidad", "valores_no_finitos",
    "valores_subnormales", "variantes_equifrecuentes_vocabulario",
    "zona_horaria_fecha_hora"
  ),
  "0.1.2" = "relacion_funcional_columnas",
  "0.1.2.9000" = c(
    "apilamiento", "ausencia_dependiente", "casi_constante",
    "digito_verificador_invalido", "escala_mixta", "faltantes_conjuntos",
    "fecha_centinela", "fecha_futura", "fecha_invalida", "filas_vacias",
    "hora_invalida", "identificador_con_ausentes", "largo_codigo_inconsistente",
    "serie_acumulada_retrocede", "texto_truncado", "valor_fuera_dominio"
  )
)

# Los que buscaba la version que hizo el perfil: los que registra o, si no los
# registra, los de la tabla. Sin version legible, los de la ultima que no los
# registraba.
.hallazgos_buscados_por <- function(perfil) {
  propios <- perfil$meta[["hallazgos_buscados", exact = TRUE]]
  if (is.character(propios)) return(propios)
  version <- as.character(perfil$meta[["version", exact = TRUE]])
  version <- if (length(version) == 1L) {
    numeric_version(version, strict = FALSE)
  } else numeric_version(NA_character_, strict = FALSE)
  hasta <- if (is.na(version)) TRUE else {
    numeric_version(names(.HALLAZGOS_POR_VERSION)) <= version
  }
  unlist(.HALLAZGOS_POR_VERSION[hasta], use.names = FALSE)
}

# Lo que ninguno de los dos perfiles puede decir que aparecio o se resolvio
# porque la version del otro no lo buscaba, en la forma de
# `.politicas_cortes_deriva()`.
.politicas_hallazgos_buscados_deriva <- function(anterior, actual) {
  lados <- list(anterior = anterior, nuevo = actual)
  todos <- unique(c(.hallazgos_que_busca(), .hallazgos_buscados_por(anterior),
                    .hallazgos_buscados_por(actual)))
  salida <- lapply(names(lados), function(lado) {
    nuevos <- setdiff(todos, .hallazgos_buscados_por(lados[[lado]]))
    if (!length(nuevos)) return(NULL)
    version <- as.character(lados[[lado]]$meta[["version", exact = TRUE]])
    list(
      argumentos = "version", fila = NA_character_, tipos = nuevos,
      corte = .alcance_corte(nuevos, si = "falta"), lado = lado,
      excepto = character(), tabla = TRUE,
      motivo = paste0(
        "el perfil ", lado, " es de una versi\u00f3n del paquete que no buscaba ",
        "este hallazgo",
        if (length(version) == 1L && !is.na(version)) paste0(" (", version, ")")
      )
    )
  })
  salida <- salida[!vapply(salida, is.null, logical(1L))]
  # Una version que no buscaba faltantes conjuntos examinaba como ausencia
  # estructural tambien las columnas que hoy cubre un bloque, y que hoy no se
  # examinan (`.alcance_corte_ausencia()`): sobre los mismos datos, la regla de
  # una columna de la 0.1.2 salia `resuelto` contra un perfil nuevo que la
  # publica en el bloque. Sin bloques en el otro perfil no se saco ninguna.
  for (lado in names(lados)) {
    otro <- lados[[setdiff(names(lados), lado)]]$hallazgos
    if ("faltantes_conjuntos" %in% .hallazgos_buscados_por(lados[[lado]]) ||
        !is.data.frame(otro) ||
        !any(as.character(otro$tipo_hallazgo) %in% "faltantes_conjuntos")) next
    version <- as.character(lados[[lado]]$meta[["version", exact = TRUE]])
    # Solo las columnas de algun bloque: la regla de una columna que ningun bloque
    # toca se sigue comparando, y si se resolvio, se dice.
    en_bloques <- unique(unlist(strsplit(as.character(
      otro$columna[as.character(otro$tipo_hallazgo) %in% "faltantes_conjuntos"]
    ), ",", fixed = TRUE)))
    salida[[length(salida) + 1L]] <- list(
      argumentos = "version", fila = NA_character_,
      tipos = "posible_ausencia_estructural",
      corte = .alcance_corte("posible_ausencia_estructural", columnas = en_bloques),
      lado = lado, excepto = character(), tabla = FALSE,
      motivo = paste0(
        "el perfil ", lado, " es de una versi\u00f3n del paquete que no buscaba ",
        "faltantes conjuntos",
        if (length(version) == 1L && !is.na(version)) paste0(" (", version, ")"),
        ", y una columna cuya ausencia cubre un bloque ya no se examina como ",
        "ausencia estructural"
      )
    )
  }
  salida
}

# Un perfil de una version que guardaba las fechas centinela y la declaracion por
# columna solo si se declaraban, como lo escribe la de hoy. La 0.1.2 no las
# admitia y la de desarrollo siguiente no guardaba el campo vacio: que falte dice
# que no se declaro ninguna. En un perfil que registra lo que busca el campo esta
# siempre, y si falta no se sabe.
.con_declaraciones_vacias_deriva <- function(perfil) {
  meta <- perfil$meta
  version <- as.character(meta[["version", exact = TRUE]])
  if (!is.list(meta) || "hallazgos_buscados" %in% names(meta) ||
      length(version) != 1L ||
      is.na(numeric_version(version, strict = FALSE))) return(perfil)
  if (!"centinelas_fecha" %in% names(meta)) {
    perfil$meta$centinelas_fecha <- character()
  }
  if (!"ausencias_por_columna" %in% names(meta)) {
    perfil$meta$ausencias_por_columna <- .ausencias_por_columna_vacias()
  }
  perfil
}

.ausencias_por_columna_vacias <- function() {
  list(
    sentinelas_numericos = stats::setNames(list(), character()),
    cadenas_ausencia = stats::setNames(list(), character())
  )
}
