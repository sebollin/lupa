# ---- Columnas de SQLite que guardan valores de tipos distintos ------------
#
# SQLite deja guardar en una columna valores de cualquier tipo, y RSQLite decide
# la clase de lo que lee por el primer valor no nulo que llega y convierte el
# resto (medido con RSQLite 3.53.3): un `'ND'` despues de un numero se lee como
# `0` y el mismo `'ND'` primero hace leer todo como texto; un entero de 64 bits
# primero hace leer `2.5` como `2`, y un real primero redondea el entero a un
# doble. Con un `ORDER BY RANDOM()`, con la tabla en otro orden o con otra tanda
# de filas, la misma columna daba cifras distintas, siempre como calculadas.
#
# El aviso del controlador ("mixed type") no alcanza para decidir: depende de
# las filas que lleguen juntas, no reconoce todos los nombres de columna y no
# llega cuando la mezcla cae en tandas distintas. La mezcla se mide en el motor,
# una sentencia por tabla para todas las columnas que la necesitan, y de esa
# medicion sale la unica forma de leer cada columna mezclada, la misma para la
# muestra, la muestra del motor, la lectura por bloques, `medir_dbi()` y las
# colecciones:
#
# * solo numeros (entero y real): como doble (`CAST(x AS REAL)`); si algun
#   entero no cabe exacto en un doble, se declara como un entero ancho;
# * numeros y texto: como texto, con cada numero escrito en R por su valor
#   (ver `.texto_real_sqlite_dbi()`) y cada texto tal cual;
# * con algun BLOB: `CAST(x AS BLOB)` en todas las filas, que no corta bytes.
#
# Una columna de afinidad numerica que guarda texto -solo texto, o texto y
# numeros- tiene otra verdad: la conversion a texto del propio SQLite,
# `CAST(x AS TEXT)`, que es la que entrega el controlador cuando lee la columna
# como texto (`1.0e+20`, `-9.0`, `1.0`) y no depende del orden de las filas. Se
# lee con `.expresion_texto_guardado_dbi()`, una sola columna sin auxiliares, en
# toda via: la muestra, la muestra del motor, los bloques, `medir_dbi()`, la
# cuenta de faltantes disfrazados del resumen y las colecciones.
#
# Las columnas con tipo declarado entran en la misma medicion: la afinidad de su
# tipo (`.afinidad_sqlite_dbi()`) solo dice que valores convierte SQLite al
# guardarlos, no que guarde un solo tipo -un texto que no se convierte a numero
# queda como texto en una columna `INTEGER`, `NUMERIC` o `BOOLEAN`, y una columna
# generada guarda lo que su expresion devuelva-, y su controlador las lee por el
# tipo declarado, con lo que ese texto llegaba como `0` o como faltante. Lo que
# decide la lectura es lo que el motor guarda de verdad (`typeof()`): una
# columna tipada que guarda un solo tipo de almacenamiento no cambia de lectura.
# Solo cuenta como mezcla lo que la afinidad no resuelve: numeros con texto,
# numeros con BLOB o texto con BLOB; los enteros y los reales de una columna
# tipada los une el controlador en un doble, como siempre.

# El primer entero que un doble no representa con exactitud: la frontera de
# toda la via DBI (`.MAX_ENTERO_EXACTO_DBI`), escrita como literal de SQLite.
.SQL_ENTERO_EXACTO_SQLITE_DBI <- "9007199254740992"

# El primer entero que no entra en un `integer` de R (2^31): el controlador lo
# lee como `integer64` y trunca el real que llegue despues.
.SQL_ENTERO_32_SQLITE_DBI <- "2147483648"

# Los nombres de las columnas auxiliares con que se leen aparte el real y el
# BLOB de una columna mezclada. Cada nombre se elige en la medicion para que no
# coincida con ninguna columna de la tabla (`.nombres_auxiliares_tipo_mixto_dbi()`),
# y el armado solo consume las auxiliares de esa lista
# (`.armar_tipo_mixto_sqlite_dbi()`): una columna del usuario que se llame asi
# se lee como cualquier otra.
.PREFIJO_REAL_TIPO_MIXTO_DBI <- "__lupa_tipo_mixto_real_"
.PREFIJO_BLOB_TIPO_MIXTO_DBI <- "__lupa_tipo_mixto_blob_"

# Las afinidades con que SQLite convierte a numero lo que puede al guardarlo y
# conserva como texto lo que no puede.
.AFINIDADES_NUMERICAS_SQLITE_DBI <- c("entera", "numerica", "real")

# La unica condicion de la lectura de texto: una columna de afinidad numerica
# (`afinidad`, ver `.afinidad_sqlite_dbi()`) que el controlador no entrega como
# fecha, hora o instante (`temporal`: su prototipo es `Date`, `POSIXct`,
# `difftime` o `hms`, lo que da RSQLite con `extended_types = TRUE`). Esa
# columna, si guarda texto, se lee con `.expresion_texto_guardado_dbi()`; la
# temporal sigue con la lectura del controlador. La usan la deteccion
# (`.detectar_tipo_mixto_sqlite_dbi()`), y por ella el perfil, la muestra, los
# bloques y la coleccion, y la medicion (`.candidatas_texto_guardado_dbi()`).
.lee_texto_sqlite_dbi <- function(afinidad, temporal = FALSE) {
  as.character(afinidad) %in% .AFINIDADES_NUMERICAS_SQLITE_DBI &
    !(temporal %in% TRUE)
}

# Las columnas numericas que guardan textos y llegan enteras como texto.
.columnas_texto_guardado_dbi <- function(tipo_mixto) {
  as.character(tipo_mixto$columna[tipo_mixto$lee_texto %in% TRUE])
}

# Las de `campos` de `tabla_sql` que el controlador entrega como tiempo, para
# quien no tiene su prototipo (la coleccion). Solo con `extended_types = TRUE`
# RSQLite entrega una columna como tiempo: ahi se pregunta con una sentencia sin
# filas; sin esa opcion no se manda nada.
.temporales_sin_prototipo_sqlite_dbi <- function(conexion, tabla_sql, campos,
                                                 consultar) {
  extendidos <- tryCatch(
    isTRUE(conexion@extended_types),
    error = function(e) FALSE
  )
  if (!extendidos || !length(campos)) return(character())
  citados <- vapply(campos, function(x) .citar_identificador_dbi(conexion, x),
                    character(1L), USE.NAMES = FALSE)
  prototipo <- consultar(paste0(
    "SELECT ", paste(citados, collapse = ", "), " FROM ", tabla_sql,
    " WHERE 1 = 0"
  ))
  if (!is.data.frame(prototipo)) return(character())
  .columnas_temporales_dbi(prototipo, campos)
}

# Las de `campos` que el controlador entrega como tiempo, por su prototipo (un
# `data.frame` sin filas, o una lista de columnas).
.columnas_temporales_dbi <- function(prototipo, campos = names(prototipo)) {
  if (is.null(prototipo) || !length(campos)) return(character())
  campos <- as.character(campos)
  posicion <- match(
    .nombres_para_operar(campos), .nombres_para_operar(names(prototipo))
  )
  temporal <- vapply(seq_along(campos), function(i) {
    !is.na(posicion[[i]]) && inherits(
      prototipo[[posicion[[i]]]], c("Date", "POSIXt", "difftime", "hms")
    )
  }, logical(1L))
  campos[temporal]
}

.es_sqlite_tipo_mixto_dbi <- function(conexion) {
  grepl("sqlite", .senas_conexion_dbi(conexion), fixed = TRUE, useBytes = TRUE)
}

# La afinidad de un tipo declarado de SQLite, por las cinco reglas de su
# documentacion y en su orden: contiene `INT` -> entera; `CHAR`, `CLOB` o `TEXT`
# -> texto; `BLOB` o sin tipo -> ninguna; `REAL`, `FLOA` o `DOUB` -> real; el
# resto -> numerica. Devuelve `NA` para el tipo que no se conoce.
.afinidad_sqlite_dbi <- function(declarado) {
  declarado <- .mayusculas_ascii(trimws(as.character(declarado)))
  tiene <- function(partes) {
    Reduce(`|`, lapply(partes, function(p) {
      grepl(p, declarado, fixed = TRUE, useBytes = TRUE)
    }))
  }
  salida <- rep("numerica", length(declarado))
  salida[tiene(c("REAL", "FLOA", "DOUB"))] <- "real"
  salida[!nzchar(declarado) | tiene("BLOB")] <- "ninguna"
  salida[tiene(c("CHAR", "CLOB", "TEXT"))] <- "texto"
  salida[tiene("INT")] <- "entera"
  # `ANY` guarda el valor tal cual en una tabla `STRICT` y tiene afinidad
  # numerica en una que no lo es. Saber si la tabla es `STRICT` exigiria pasar
  # la identidad de la tabla a cada quien mide y leer su `CREATE TABLE`: la
  # afinidad queda `desconocida`, que se mide como la sin afinidad -cada tipo
  # cuenta aparte- y no se afirma en la cobertura.
  salida[declarado %in% "ANY"] <- "desconocida"
  salida[is.na(declarado)] <- NA_character_
  salida
}

# La afinidad de cada una de `campos`, que decide cuales se miden: todas las que
# la tabla devuelve, porque ninguna afinidad impide que SQLite guarde otro tipo
# -`NA` para la que no se puede conocer, que no se mide-. `tipos_pragma` trae el
# tipo declarado de cada columna, con `""` para la que no lo tiene. `PRAGMA
# table_info` no lista las columnas generadas (`x AS (...)`), que la consulta si
# devuelve: para una columna que la tabla devuelve y el catalogo no nombra decide
# lo que el controlador dice de ella sin filas (`prototipo`), que sigue su tipo
# declarado: sin tipo declarado llega `logical`, con `BLOB`, `blob`, y con un
# tipo con afinidad, su clase.
.afinidades_sqlite_dbi <- function(tipos_pragma, campos, prototipo = NULL) {
  salida <- rep(NA_character_, length(campos))
  if (is.null(tipos_pragma) || !length(tipos_pragma) ||
      is.null(names(tipos_pragma)) || !length(campos)) {
    return(salida)
  }
  posicion <- match(
    .nombres_para_operar(as.character(campos)),
    .nombres_para_operar(names(tipos_pragma))
  )
  declarado <- trimws(as.character(tipos_pragma))[posicion]
  salida <- .afinidad_sqlite_dbi(declarado)
  fuera_del_catalogo <- is.na(posicion)
  if (any(fuera_del_catalogo) && is.data.frame(prototipo)) {
    en_prototipo <- match(
      .nombres_para_operar(as.character(campos)),
      .nombres_para_operar(names(prototipo))
    )
    salida[fuera_del_catalogo] <- vapply(
      which(fuera_del_catalogo), function(i) {
        j <- en_prototipo[[i]]
        if (is.na(j)) return(NA_character_)
        .afinidad_prototipo_sqlite_dbi(prototipo[[j]])
      }, character(1L)
    )
  }
  salida
}

# La afinidad que sigue de lo que el controlador dice de una columna sin filas,
# que sigue su tipo declarado: sin tipo llega `logical`, con `BLOB`, `blob`, y
# con un tipo con afinidad, su clase.
.afinidad_prototipo_sqlite_dbi <- function(valor) {
  if (is.logical(valor) || .es_columna_blob(valor)) return("ninguna")
  if (is.character(valor)) return("texto")
  if (is.integer(valor) || inherits(valor, "integer64")) return("entera")
  "numerica"
}

# La sentencia que mide la mezcla. Por columna, una suma de los codigos distintos de los tipos que guarda: cada tipo
# tiene una potencia de dos -entero 1 (32 si su valor absoluto es de al menos
# 2^31, que no entra en un `integer` de R, 64 si es exactamente -2^31, que R usa
# como faltante, y 16 si es mayor que 2^53, que un doble no representa), real 2, texto 4, BLOB 8; el nulo no cuenta-,
# asi que la suma es el conjunto de tipos, y la columna esta mezclada si guarda
# mas de uno: `COUNT(DISTINCT typeof(x)) > 1`. Un recorrido de la tabla, sin
# ordenar ni traer filas, y una columna de resultado por columna medida: una
# tabla de SQLite no tiene mas columnas de las que una sentencia puede devolver
# (2000), asi que una sentencia mide la tabla entera. Medido en SQLite con
# 100.000 filas y cinco columnas:
# 29 ms, contra 97 ms de contar los tipos distintos con tres banderas aparte y
# 59 ms de leer la tabla (`SELECT *`).
#
# Con `tipo_declarado_sql` -una expresion por columna que da su tipo declarado,
# ver `.sql_tipo_declarado_sqlite_dbi()`- la misma sentencia trae tambien el
# tipo de cada columna, para quien no lo conoce antes de medir.
.sql_deteccion_tipo_mixto_dbi <- function(tabla_sql, columnas_sql,
                                          tipo_declarado_sql = NULL) {
  limite <- .SQL_ENTERO_EXACTO_SQLITE_DBI
  partes <- vapply(seq_along(columnas_sql), function(i) {
    x <- columnas_sql[[i]]
    paste0(
      "SUM(DISTINCT CASE typeof(", x, ") WHEN 'integer' THEN CASE WHEN ", x,
      " > ", limite, " OR ", x, " < -", limite, " THEN 16 WHEN ", x,
      " = -", .SQL_ENTERO_32_SQLITE_DBI, " THEN 64 WHEN ", x,
      " >= ", .SQL_ENTERO_32_SQLITE_DBI, " OR ", x, " <= -",
      .SQL_ENTERO_32_SQLITE_DBI, " THEN 32 ELSE 1 END ",
      "WHEN 'real' THEN 2 WHEN 'text' THEN 4 WHEN 'blob' THEN 8 END) AS ",
      "lupa_tm_tipos_", i,
      if (length(tipo_declarado_sql) == length(columnas_sql)) {
        paste0(", ", tipo_declarado_sql[[i]], " AS lupa_tm_decl_", i)
      } else ""
    )
  }, character(1L))
  paste0("SELECT ", paste(partes, collapse = ", "), " FROM ", tabla_sql)
}

# El tipo declarado de cada una de `columnas` de la tabla `referencia`, como
# una subconsulta escalar sobre `pragma_table_xinfo()` -que lista tambien las
# columnas generadas-, para ir dentro de la sentencia que mide la mezcla: quien
# no tiene el catalogo de la tabla -`relaciones_coleccion()`- lo lee sin una
# sentencia mas. `NULL` si el nombre de la tabla no se puede escribir.
.sql_tipo_declarado_sqlite_dbi <- function(conexion, referencia, columnas) {
  piezas <- tryCatch(
    .piezas_tabla_sqlite_dbi(referencia), error = function(e) NULL
  )
  if (is.null(piezas) || length(piezas$tabla) != 1L || is.na(piezas$tabla)) {
    return(NULL)
  }
  literal <- function(x) as.character(.citar_texto_dbi(conexion, x))
  argumentos <- paste0(
    literal(piezas$tabla),
    if (length(piezas$esquema) == 1L && !is.na(piezas$esquema)) {
      paste0(", ", literal(piezas$esquema))
    } else ""
  )
  vapply(columnas, function(columna) {
    paste0(
      "(SELECT type FROM pragma_table_xinfo(", argumentos, ") WHERE name = ",
      literal(columna), " COLLATE NOCASE)"
    )
  }, character(1L), USE.NAMES = FALSE)
}

# El prototipo de la lectura efectiva: una columna que la muestra lee como
# texto por guardar valores de tipos distintos (`tipo_mixto`, clase `"texto"`)
# es texto, aunque el prototipo del motor sea un numero. Lo usan quienes
# deciden como lee la muestra lo declarado ausente en esa columna.
.prototipo_lectura_tipo_mixto_dbi <- function(prototipo, campos, tipo_mixto) {
  if (!NROW(tipo_mixto) || is.null(prototipo) || !length(prototipo)) {
    return(prototipo)
  }
  for (k in seq_len(NROW(tipo_mixto))) {
    if (!identical(as.character(tipo_mixto$clase[[k]]), "texto")) next
    columna <- as.character(tipo_mixto$columna[[k]])
    indice <- if (length(names(prototipo))) {
      .indice_nombre(columna, names(prototipo))
    } else .indice_nombre(columna, campos)
    if (length(indice) != 1L || is.na(indice) || indice > length(prototipo)) {
      next
    }
    prototipo[[indice]] <- as.character(prototipo[[indice]])
  }
  prototipo
}

# Con que lectura se decide la ausencia declarada de cada columna: el prototipo
# de la lectura efectiva, y lo que guarda cada columna de SQLite
# (`almacenamiento`, de `.preparar_dbi()`), con el que se arma la lista cerrada
# de `.ausencia_sin_leer_sqlite_dbi()`. Es lo unico que acepta
# `.envolturas_ausencia_declarada_columnas_dbi()`: con el prototipo crudo del
# controlador, una columna sin tipo llega como logica y una `INTEGER` que guarda
# texto como numero, y lo declarado en ellas quedaba leido como un valor.
# `medida = FALSE` es la de quien decide sin haber medido la tabla (el plan).
# `numeros`: las columnas de afinidad numerica que se leen como texto y guardan
# tambien numeros. Un centinela guardado como numero se reconoce por su valor:
# en una `REAL`, `999` se escribe `999.0`.
# `escrituras`: por columna de texto, las que la corrida ya leyo enteras
# (`.escrituras_ausencia_dbi()`).
.lectura_ausencia_dbi <- function(prototipo, campos, tipo_mixto,
                                  almacenamiento, medida = TRUE,
                                  escrituras = NULL) {
  structure(
    list(
      prototipo = .prototipo_lectura_tipo_mixto_dbi(
        prototipo, campos, tipo_mixto
      ),
      prototipo_numeros = prototipo,
      numeros = .columnas_texto_guardado_perfil_dbi(tipo_mixto),
      tipo_mixto = tipo_mixto, almacenamiento = almacenamiento,
      medida = isTRUE(medida), escrituras = escrituras
    ),
    class = "lupa_lectura_ausencia_dbi"
  )
}

# Lo que guarda cada columna de una tabla de SQLite, con su afinidad: `medido`
# es el atributo `almacenamiento` de `.detectar_tipo_mixto_sqlite_dbi()`, y la
# mascara queda en `NA` donde no se midio (el plan, o una deteccion que no
# corrio). `NULL` en otro motor.
.almacenamiento_sqlite_dbi <- function(conexion, campos, tipos_pragma,
                                       prototipo, medido = NULL) {
  if (!.es_sqlite_tipo_mixto_dbi(conexion) || !length(campos)) return(NULL)
  mascara <- rep(NA_integer_, length(campos))
  if (is.data.frame(medido)) {
    mascara <- as.integer(medido$mascara[match(
      .nombres_para_operar(as.character(campos)),
      .nombres_para_operar(as.character(medido$columna))
    )])
  }
  data.frame(
    columna = as.character(campos),
    afinidad = .afinidades_sqlite_dbi(tipos_pragma, campos, prototipo),
    mascara = mascara, stringsAsFactors = FALSE
  )
}

# Las columnas de SQLite cuya ausencia declarada el motor no lee como NULL por
# como se leen, con la causa. Una lista cerrada: la columna sin afinidad (sin
# tipo declarado, `BLOB` o `ANY`) se lee por lo que guarda cada fila, y eso se
# sabe en la corrida, no en la preparacion ni en el plan; ahi lo declarado no
# se envuelve ni se afirma. Tampoco en la que mezcla un BLOB, que se lee como
# BLOB. La declaracion alcanza a la columna si declara una cadena o un
# centinela para ella y la columna guarda texto o BLOB, o un centinela y
# guarda numeros; lo que no se midio (la deteccion no corrio) alcanza siempre.
# `almacenamiento`: columna, afinidad y la suma de los tipos que guarda (`NA`
# si no se midio), de `.preparar_dbi()`. Devuelve la causa por columna de
# `columnas`, con sus nombres.
.ausencia_sin_leer_sqlite_dbi <- function(columnas, almacenamiento, tipo_mixto,
                                          sentinelas_numericos,
                                          cadenas_ausencia) {
  salida <- character()
  if (!length(columnas) || !is.data.frame(almacenamiento) ||
      !nrow(almacenamiento) ||
      (!.hay_sentinelas_declarados(sentinelas_numericos) &&
         !length(cadenas_ausencia))) {
    return(salida)
  }
  claves <- .nombres_para_operar(as.character(almacenamiento$columna))
  mezcla_blob <- if (NROW(tipo_mixto) && "clase" %in% names(tipo_mixto)) {
    .nombres_para_operar(as.character(
      tipo_mixto$columna[as.character(tipo_mixto$clase) %in% "blob"]
    ))
  } else character()
  for (columna in unique(as.character(columnas))) {
    k <- match(.nombres_para_operar(columna), claves)
    if (is.na(k)) next
    declarados <- tryCatch(
      .sentinelas_numericos_declarados(
        .sentinelas_de_columna(sentinelas_numericos, columna)
      ),
      error = function(e) numeric()
    )
    cadenas <- tryCatch(
      .cadenas_de_columna(cadenas_ausencia, columna), error = function(e) NULL
    )
    if (!length(declarados) && !length(cadenas)) next
    afinidad <- as.character(almacenamiento$afinidad[[k]])
    mascara <- suppressWarnings(as.integer(almacenamiento$mascara[[k]]))
    tiene <- function(bit) !is.na(mascara) && bitwAnd(mascara, bit) > 0L
    numeros <- tiene(1L) || tiene(2L) || tiene(16L) || tiene(32L) ||
      tiene(64L)
    causa <- if (.nombres_para_operar(columna) %in% mezcla_blob) {
      "guarda valores de tipos distintos con un BLOB, y se lee como BLOB"
    } else if (afinidad %in% c("ninguna", "desconocida")) {
      if (is.na(mascara)) {
        paste(
          "no declara tipo en SQLite y no se midio que guarda: se lee por lo",
          "que guarda cada fila"
        )
      } else if (tiene(4L) || tiene(8L) || (numeros && length(declarados))) {
        paste(
          "no declara tipo en SQLite: se lee por lo que guarda cada fila, y",
          "eso no se conoce antes de leerla"
        )
      } else NA_character_
    } else NA_character_
    if (!is.na(causa)) salida[[columna]] <- causa
  }
  salida
}

.lectura_tipo_mixto_vacia_dbi <- function() {
  data.frame(
    columna = character(), clase = character(), ancho = logical(),
    solo_texto = logical(), lee_texto = logical(),
    lectura = character(), fuente = character(), afinidad = character(),
    auxiliar_real = character(), auxiliar_blob = character(),
    stringsAsFactors = FALSE
  )
}

# Los nombres de las auxiliares de cada fila de `tipo_mixto`: uno para el real
# y otro para el BLOB, que no coinciden con ninguna columna de la tabla
# (`nombres_tabla`) ni entre si.
.auxiliares_tipo_mixto_dbi <- function(tipo_mixto, nombres_tabla) {
  if (!NROW(tipo_mixto)) return(tipo_mixto)
  atributos <- attributes(tipo_mixto)[
    c("ok", "sql", "medidas", "entero_minimo")
  ]
  tipo_mixto$auxiliar_real <- .nombres_auxiliares_tipo_mixto_dbi(
    .PREFIJO_REAL_TIPO_MIXTO_DBI, nrow(tipo_mixto), nombres_tabla
  )
  tipo_mixto$auxiliar_blob <- .nombres_auxiliares_tipo_mixto_dbi(
    .PREFIJO_BLOB_TIPO_MIXTO_DBI, nrow(tipo_mixto),
    c(nombres_tabla, tipo_mixto$auxiliar_real)
  )
  for (nombre in names(atributos)) {
    if (!is.null(atributos[[nombre]])) attr(tipo_mixto, nombre) <- atributos[[nombre]]
  }
  tipo_mixto
}

# Un nombre por columna mezclada para una auxiliar, que no coincide con ninguna
# columna de la tabla (`nombres_tabla`) ni con otra auxiliar, sin distinguir
# mayusculas: SQLite no las distingue.
.nombres_auxiliares_tipo_mixto_dbi <- function(prefijo, n, nombres_tabla) {
  ocupados <- .minusculas_ascii(as.character(nombres_tabla))
  salida <- character(n)
  for (k in seq_len(n)) {
    nombre <- paste0(prefijo, k)
    while (.minusculas_ascii(nombre) %in% ocupados) nombre <- paste0(nombre, "_")
    ocupados <- c(ocupados, .minusculas_ascii(nombre))
    salida[[k]] <- nombre
  }
  salida
}

# Que clase de mezcla guarda una columna, segun el conjunto de tipos que mide
# la sentencia (`mascara`, ver `.sql_deteccion_tipo_mixto_dbi()`) y la afinidad
# de su tipo declarado: `NULL` si no es una mezcla. Sin afinidad -sin tipo
# declarado o `BLOB`- cada tipo cuenta aparte (entero, real, texto, BLOB); con
# afinidad, los numeros son uno solo, que el controlador junta en un doble, y
# la mezcla es de numeros con texto, de numeros con BLOB o de texto con BLOB.
# `clase` es `numeros`, `texto` o `blob`, y `ancho` dice si guarda un entero
# que un doble no representa.
#
# Una columna de afinidad numerica que guarda texto sin BLOB es de clase
# `texto` aunque guarde solo texto (`solo_texto`): el controlador la leia por su
# tipo declarado, y ese texto llegaba como `0` o como faltante.
.clase_mezcla_tipo_mixto_dbi <- function(mascara, afinidad,
                                         lee_texto = .lee_texto_sqlite_dbi(afinidad)) {
  tiene <- function(bit) bitwAnd(mascara, bit) > 0L
  entero <- tiene(1L) || tiene(16L) || tiene(32L) || tiene(64L)
  if (isTRUE(lee_texto) && tiene(4L) && !tiene(8L)) {
    return(list(
      clase = "texto", ancho = FALSE, solo_texto = !entero && !tiene(2L)
    ))
  }
  tipos <- if (afinidad %in% c("ninguna", "desconocida")) {
    entero + tiene(2L) + tiene(4L) + tiene(8L)
  } else {
    # Los numeros son uno solo, salvo un entero que no entra en 32 bits junto
    # a un real: el controlador lee `integer64` y trunca el real.
    (entero || tiene(2L)) + (tiene(2L) && (tiene(16L) || tiene(32L))) +
      tiene(4L) + tiene(8L)
  }
  # `-2^31` es el faltante de los enteros de R: el controlador lo entrega como
  # `NA`, aunque sea el unico tipo que guarda la columna.
  if (tipos < 2L && !tiene(64L)) return(NULL)
  clase <- if (tiene(8L)) "blob" else if (tiene(4L)) "texto" else "numeros"
  list(
    clase = clase, ancho = identical(clase, "numeros") && tiene(16L),
    solo_texto = FALSE
  )
}

# Mide la mezcla de `campos` (con sus expresiones `campos_sql`) en `tabla_sql`
# y devuelve una fila por columna mezclada: `clase` es `numeros`, `texto` o
# `blob`, `ancho` dice si guarda un entero que un doble no representa,
# `lectura` es la expresion con que se lee, `fuente` la columna de
# `campos_sql` que la lectura reemplaza y `afinidad` la de su tipo declarado
# (ver `.afinidad_sqlite_dbi()`); `auxiliar_real` y `auxiliar_blob` son los
# nombres de sus columnas auxiliares, que no coinciden con ninguna de
# `nombres_tabla`. `consultar(sql)` manda la sentencia
# con la cuenta de quien llama -el presupuesto de `perfilar_dbi()`, el contador
# de `medir_dbi()`- y devuelve sus filas o `NULL`. Sin columnas que medir no
# manda nada; si la sentencia no se pudo leer, la lectura queda como estaba y
# `attr(, "ok")` es `FALSE`.
#
# `afinidad` trae la afinidad de cada columna (`.afinidades_sqlite_dbi()`), con
# `NA` para la que no se mide. Sin ella, quien la manda es la sentencia: con
# `tipo_declarado_sql` trae el tipo de cada columna y la afinidad sale de ahi,
# y una columna sin tipo legible no se mide.
.detectar_tipo_mixto_sqlite_dbi <- function(conexion, tabla_sql, campos,
                                            campos_sql, afinidad, consultar,
                                            nombres_tabla = campos,
                                            tipo_declarado_sql = NULL,
                                            temporales = character(),
                                            con_almacenamiento = FALSE) {
  salida <- .lectura_tipo_mixto_vacia_dbi()
  attr(salida, "ok") <- TRUE
  # `con_almacenamiento`: tambien lo que guarda cada columna medida, mezclada o
  # no (`attr(, "almacenamiento")`: columna, afinidad y la suma de tipos), para
  # quien decide como se lee la ausencia declarada de una columna sin afinidad.
  almacen <- data.frame(
    columna = character(), afinidad = character(), mascara = integer(),
    stringsAsFactors = FALSE
  )
  medir <- if (is.null(afinidad)) rep(TRUE, length(campos)) else {
    !is.na(as.character(afinidad))
  }
  if (!.es_sqlite_tipo_mixto_dbi(conexion) || !length(campos) ||
      length(medir) != length(campos) || !any(medir) ||
      length(tabla_sql) != 1L || is.na(tabla_sql)) {
    return(salida)
  }
  indices <- which(medir)
  declarado_sql <- if (length(tipo_declarado_sql) == length(campos)) {
    tipo_declarado_sql[indices]
  } else NULL
  sql <- .sql_deteccion_tipo_mixto_dbi(
    tabla_sql, campos_sql[indices], declarado_sql
  )
  attr(salida, "sql") <- sql
  fila <- consultar(sql)
  if (!is.data.frame(fila) || nrow(fila) != 1L) {
    attr(salida, "ok") <- FALSE
    return(salida)
  }
  entero_minimo <- character()
  for (k in seq_along(indices)) {
    celda <- fila[[paste0("lupa_tm_tipos_", k)]]
    mascara <- if (is.null(celda) || !length(celda)) NA_integer_ else {
      suppressWarnings(as.integer(as.character(celda[[1L]])))
    }
    if (is.na(mascara)) next
    i <- indices[[k]]
    afinidad_i <- if (!is.null(afinidad)) as.character(afinidad[[i]]) else {
      # El tipo viene en la misma sentencia; sin tipo legible, no se mide.
      declarado <- fila[[paste0("lupa_tm_decl_", k)]]
      if (is.null(declarado) || !length(declarado) || is.na(declarado[[1L]])) {
        NA_character_
      } else .afinidad_sqlite_dbi(as.character(declarado[[1L]]))
    }
    if (is.na(afinidad_i)) next
    almacen[nrow(almacen) + 1L, ] <- list(
      as.character(campos[[i]]), afinidad_i, mascara
    )
    # La condicion de la lectura de texto, una vez por columna
    # (`.lee_texto_sqlite_dbi()`), queda en la fila: la leen todos.
    lee_texto_i <- .lee_texto_sqlite_dbi(
      afinidad_i, .nombres_para_operar(as.character(campos[[i]])) %in%
        .nombres_para_operar(as.character(temporales))
    )
    mezcla <- .clase_mezcla_tipo_mixto_dbi(mascara, afinidad_i, lee_texto_i)
    if (is.null(mezcla)) next
    lee_texto_i <- lee_texto_i && identical(mezcla$clase, "texto")
    # El entero -2^31 que no comparte la columna con uno ancho: sus agregados
    # lo leen como doble (ver `.lectura_entero_minimo_sqlite_dbi()`).
    if (identical(mezcla$clase, "numeros") && !mezcla$ancho &&
        bitwAnd(mascara, 64L) > 0L) {
      entero_minimo <- c(entero_minimo, as.character(campos[[i]]))
    }
    salida <- rbind(salida, data.frame(
      columna = as.character(campos[[i]]), clase = mezcla$clase,
      ancho = mezcla$ancho, solo_texto = mezcla$solo_texto,
      lee_texto = lee_texto_i,
      lectura = .expresion_tipo_mixto_dbi(
        campos_sql[[i]], mezcla$clase, lee_texto = lee_texto_i
      ),
      fuente = as.character(campos_sql[[i]]), afinidad = afinidad_i,
      auxiliar_real = NA_character_, auxiliar_blob = NA_character_,
      stringsAsFactors = FALSE
    ))
  }
  salida <- .auxiliares_tipo_mixto_dbi(salida, nombres_tabla)
  attr(salida, "ok") <- TRUE
  attr(salida, "sql") <- sql
  attr(salida, "entero_minimo") <- entero_minimo
  if (isTRUE(con_almacenamiento)) attr(salida, "almacenamiento") <- almacen
  salida
}

# El entero -2^31 es el faltante de los enteros de R: RSQLite lo entrega como
# `NA` en una columna de enteros y, en un agregado (`MIN`, `MAX`, la moda), una
# columna que lo guarda publicaba un extremo faltante donde el motor tiene un
# valor. Las columnas de solo numeros que lo guardan, sin un entero ancho que un
# doble no representa, se miden como doble (`CAST(x AS REAL)`, la misma lectura
# que la muestra): todo entero de valor absoluto menor que 2^53 es exacto. Es la
# unica decision: los agregados toman la expresion de `.fuente_lectura_dbi()`.
.columnas_entero_minimo_sqlite_dbi <- function(tipo_mixto, campos) {
  salida <- rep(FALSE, length(campos))
  columnas <- attr(tipo_mixto, "entero_minimo", exact = TRUE)
  if (!length(columnas) || !length(campos)) return(salida)
  .nombres_para_operar(as.character(campos)) %in%
    .nombres_para_operar(as.character(columnas))
}

.lectura_entero_minimo_sqlite_dbi <- function(expresiones) {
  paste0("CAST(", expresiones, " AS REAL)")
}

# La lista SELECT con que se lee una columna mezclada, sin el alias de la
# columna. La de numeros y texto son dos columnas: el texto -los enteros con
# sus digitos, que `CAST` conserva exactos, y el texto tal cual- y el real
# como real, que R escribe (`.armar_tipo_mixto_sqlite_dbi()`).
#
# Para comparar valores entre tablas (`comparar`, la de `relaciones_coleccion()`)
# la que guarda algun BLOB se lee en tres columnas -el texto, el real y el
# BLOB-, y el armado escribe cada valor con su clase de almacenamiento
# (`.clave_almacenamiento_dbi()`): R no compara BLOB por sus bytes, y el motor
# no iguala un BLOB con un texto.
#
# La de texto de una columna de afinidad numerica es otra: la de
# `.expresion_texto_guardado_dbi()` (`lee_texto`, ver `.lee_texto_sqlite_dbi()`).
.expresion_tipo_mixto_dbi <- function(x, clase, comparar = FALSE,
                                      lee_texto = FALSE) {
  if (identical(clase, "texto") && isTRUE(lee_texto)) {
    return(.expresion_texto_guardado_dbi(x))
  }
  if (identical(clase, "blob") && isTRUE(comparar)) clase <- "texto"
  switch(
    clase,
    numeros = paste0("CAST(", x, " AS REAL)"),
    blob = paste0("CAST(", x, " AS BLOB)"),
    texto = paste0(
      "CASE typeof(", x, ") WHEN 'integer' THEN CAST(", x, " AS TEXT) ",
      "WHEN 'text' THEN ", x, " END"
    )
  )
}

# La lectura de una columna de afinidad numerica que guarda texto: el texto de
# SQLite para cada valor -`CAST(x AS TEXT)`: los enteros con sus digitos, los
# reales como los escribe SQLite (`1.0`, `-9.0`, `1.0e+20`) y el texto tal
# cual-, la verdad de la columna, que no depende del orden de las filas. Se
# escribe con `CASE` y no con el `CAST` suelto porque el `CAST` de una columna
# conserva su intercalacion (una columna `NOCASE` junta `na` y `NA`), y la de un
# `CASE` es la binaria, la que compara R.
.expresion_texto_guardado_dbi <- function(x) {
  paste0(
    "CASE typeof(", x, ") WHEN 'text' THEN ", x, " ELSE CAST(", x,
    " AS TEXT) END"
  )
}

# Si la fila `k` de la deteccion se lee con `.expresion_texto_guardado_dbi()`:
# lo decidio `.lee_texto_sqlite_dbi()` al detectar.
.fila_lee_texto_dbi <- function(tipo_mixto, k) {
  "lee_texto" %in% names(tipo_mixto) && isTRUE(tipo_mixto$lee_texto[[k]]) &&
    identical(as.character(tipo_mixto$clase[[k]]), "texto")
}

# La proyeccion de lectura con las columnas mezcladas leidas por su forma.
# `expresiones` es la proyeccion de cada columna; solo se reemplaza la que es
# la misma columna que se midio -una con otra conversion ya tiene su propia
# lectura-. El nombre de la columna no cambia, y la de numeros y texto lleva
# detras su auxiliar del real (y, al comparar, la del BLOB), con los nombres de
# la medicion. `comparar`: ver `.expresion_tipo_mixto_dbi()`.
.proyeccion_tipo_mixto_dbi <- function(conexion, campos, expresiones,
                                       tipo_mixto, comparar = FALSE) {
  if (!NROW(tipo_mixto) || !length(campos) ||
      length(expresiones) != length(campos)) {
    return(expresiones)
  }
  posiciones <- match(
    .nombres_para_operar(as.character(tipo_mixto$columna)),
    .nombres_para_operar(as.character(campos))
  )
  for (k in seq_along(posiciones)) {
    i <- posiciones[[k]]
    if (is.na(i)) next
    x <- as.character(tipo_mixto$fuente[[k]])
    if (!identical(as.character(expresiones[[i]]), x)) next
    clase <- as.character(tipo_mixto$clase[[k]])
    lee_texto <- .fila_lee_texto_dbi(tipo_mixto, k)
    con_blob <- identical(clase, "blob") && isTRUE(comparar)
    con_real <- (identical(clase, "texto") && !lee_texto) || con_blob
    expresiones[[i]] <- paste0(
      .expresion_tipo_mixto_dbi(
        x, clase, comparar = comparar, lee_texto = lee_texto
      ), " AS ", x,
      if (con_real) paste0(
        ", CASE WHEN typeof(", x, ") = 'real' THEN ", x, " END AS ",
        .citar_identificador_dbi(conexion, tipo_mixto$auxiliar_real[[k]])
      ) else "",
      if (con_blob) paste0(
        ", CASE WHEN typeof(", x, ") = 'blob' THEN ", x, " END AS ",
        .citar_identificador_dbi(conexion, tipo_mixto$auxiliar_blob[[k]])
      ) else ""
    )
  }
  expresiones
}

# Como escribe R un real leido de una columna de numeros y texto: un real
# entero con sus digitos -`1`, `1.0` y `1e15` real coinciden con el entero que
# vale lo mismo-, `0` para el cero con signo y, el resto, `as.character()`. R
# escribe con 15 cifras significativas: `as.character(0.1 + 0.2)` es `"0.3"`,
# igual que el de `0.3`. Si ese texto no vuelve al mismo doble se escriben 17,
# que siempre vuelven: dos reales distintos no quedan como uno.
.texto_real_sqlite_dbi <- function(x) {
  x <- as.numeric(x)
  salida <- rep(NA_character_, length(x))
  presentes <- !is.na(x)
  if (!any(presentes)) return(salida)
  v <- x[presentes]
  v[v == 0] <- 0
  entero <- is.finite(v) & v == trunc(v) & abs(v) < 2^63
  texto <- character(length(v))
  texto[entero] <- sprintf("%.0f", v[entero])
  otros <- which(!entero)
  if (length(otros)) {
    corto <- as.character(v[otros])
    vuelve <- !is.finite(v[otros]) |
      suppressWarnings(as.numeric(corto)) == v[otros]
    corto[!vuelve] <- sprintf("%.17g", v[otros][!vuelve])
    texto[otros] <- corto
  }
  salida[presentes] <- texto
  salida
}

# La lectura mezclada vigente: la tabla de `.detectar_tipo_mixto_sqlite_dbi()`
# de la tabla que se esta leyendo, y si se lee para comparar. La fija quien
# arma la proyeccion, mientras lee esa tabla, y devuelve la anterior.
.fijar_lectura_tipo_mixto_dbi <- function(tipo_mixto, comparar = FALSE) {
  previa <- .CONTEXTO_MOTOR$lectura_tipo_mixto
  .CONTEXTO_MOTOR$lectura_tipo_mixto <- if (NROW(tipo_mixto)) {
    list(tipo_mixto = tipo_mixto, comparar = isTRUE(comparar))
  } else NULL
  invisible(previa)
}

.restaurar_lectura_tipo_mixto_dbi <- function(previa) {
  .CONTEXTO_MOTOR$lectura_tipo_mixto <- previa
  invisible(NULL)
}

# Junta en su columna lo que la lectura de una columna mezclada trae aparte: el
# real, que escribe R, y al comparar el BLOB, con su clase de almacenamiento.
# Cada valor que llega del motor pasa por aca (`.traer_filas_dbi()`,
# `.traer_consulta_dbi()`). Solo consume las auxiliares de la lectura vigente
# (`.fijar_lectura_tipo_mixto_dbi()`), por su nombre exacto y pegadas detras de
# su columna: una columna del usuario no se toca.
.armar_tipo_mixto_sqlite_dbi <- function(conexion, datos) {
  vigente <- .CONTEXTO_MOTOR$lectura_tipo_mixto
  if (is.null(vigente) || !is.data.frame(datos) || ncol(datos) < 2L ||
      !.es_sqlite_tipo_mixto_dbi(conexion)) {
    return(datos)
  }
  tipo_mixto <- vigente$tipo_mixto
  quitar <- integer()
  nombres <- as.character(names(datos))
  for (k in seq_len(nrow(tipo_mixto))) {
    principal <- which(.nombres_para_operar(nombres) %in%
                         .nombres_para_operar(tipo_mixto$columna[[k]]))
    if (length(principal) != 1L) next
    p_real <- principal + 1L
    if (p_real > length(nombres) ||
        !identical(nombres[[p_real]], tipo_mixto$auxiliar_real[[k]])) next
    p_blob <- principal + 2L
    con_blob <- isTRUE(vigente$comparar) &&
      identical(as.character(tipo_mixto$clase[[k]]), "blob") &&
      p_blob <= length(nombres) &&
      identical(nombres[[p_blob]], tipo_mixto$auxiliar_blob[[k]])
    texto <- datos[[principal]]
    salida <- if (is.character(texto)) texto else {
      rep(NA_character_, nrow(datos))
    }
    real <- datos[[p_real]]
    es_real <- !is.na(real)
    if (any(es_real)) {
      salida[es_real] <- .texto_real_sqlite_dbi(real[es_real])
    }
    if (con_blob) {
      salida <- .clave_almacenamiento_dbi(salida)
      blob <- datos[[p_blob]]
      if (is.list(blob)) {
        es_blob <- !vapply(blob, is.null, logical(1L))
        if (any(es_blob)) {
          salida[es_blob] <- .clave_almacenamiento_dbi(blob)[es_blob]
        }
      }
      quitar <- c(quitar, p_blob)
    }
    datos[[principal]] <- salida
    quitar <- c(quitar, p_real)
  }
  if (!length(quitar)) return(datos)
  tipos <- attr(datos, "lupa_tipos_odbc", exact = TRUE)
  datos <- datos[-quitar]
  if (!is.null(tipos)) attr(datos, "lupa_tipos_odbc") <- tipos
  datos
}

# La clave con que se compara un valor cuando la clase de almacenamiento
# cuenta: un BLOB (`b:` y sus bytes en hexadecimal) solo es igual a un BLOB de
# los mismos bytes, y todo lo demas (`v:` y su valor) se compara por valor
# como siempre -un numero con un numero o con un texto que se escribe igual-.
# Toda clave lleva su clase, asi que ningun texto del usuario puede escribirse
# como un BLOB. Acepta un vector de texto, numerico, de fechas, o una lista de
# BLOB (`blob`, o una lista de `raw` y otros valores); `NA` para el nulo.
.clave_almacenamiento_dbi <- function(x) {
  if (is.list(x) && !is.data.frame(x)) {
    return(vapply(x, function(v) {
      if (is.null(v)) return(NA_character_)
      if (is.raw(v)) return(paste0("b:", paste(as.character(v), collapse = "")))
      if (length(v) != 1L || is.na(v)) return(NA_character_)
      .clave_almacenamiento_dbi(v)
    }, character(1L), USE.NAMES = FALSE))
  }
  valores <- if (is.double(x) && !inherits(x, c("integer64", "Date",
                                                  "POSIXt", "difftime"))) {
    .texto_real_sqlite_dbi(x)
  } else {
    v <- .valores_relacion(x)
    if (is.character(v)) v else as.character(v)
  }
  salida <- paste0("v:", valores)
  salida[is.na(valores)] <- NA_character_
  salida
}

# La lectura de las columnas de una tabla de SQLite que `perfilar_dbi()` va a leer: la mide con el presupuesto de la
# corrida, en la preparacion -el plan, que prepara igual, la anuncia en
# `presupuesto$tipos_anunciados`, que suma a los portones, sin ejecutarla (`ejecutar = FALSE`)- y devuelve la tabla de `.detectar_tipo_mixto_sqlite_dbi()`.
.lectura_tipo_mixto_perfil_dbi <- function(conexion, tabla_sql, campos,
                                           campos_sql, tipos_pragma,
                                           presupuesto = NULL,
                                           prototipo = NULL,
                                           ejecutar = TRUE) {
  afinidad <- .afinidades_sqlite_dbi(tipos_pragma, campos, prototipo)
  if (!isTRUE(ejecutar)) {
    # El plan anuncia la sentencia -la cuenta entre las que la corrida va a
    # mandar, en las mismas condiciones en que
    # `.detectar_tipo_mixto_sqlite_dbi()` la manda- sin ejecutarla: recorre la
    # tabla entera, y un plan no lee filas. La lectura que depende de su
    # resultado se decide en la corrida; el plan queda con la de siempre.
    salida <- .lectura_tipo_mixto_vacia_dbi()
    attr(salida, "ok") <- TRUE
    if (.es_sqlite_tipo_mixto_dbi(conexion) && length(campos) &&
        any(!is.na(afinidad)) && length(tabla_sql) == 1L &&
        !is.na(tabla_sql)) {
      # Aparte de `usadas`: lo que la corrida cuenta como emitido es lo que se
      # manda, y esta sentencia el plan no la manda (ver
      # `plan_perfilado_dbi()`).
      if (!is.null(presupuesto)) presupuesto$tipos_anunciados <- 1
      attr(salida, "sql") <- .sql_deteccion_tipo_mixto_dbi(
        tabla_sql, campos_sql[!is.na(afinidad)]
      )
      attr(salida, "anunciada") <- TRUE
    }
    return(salida)
  }
  .detectar_tipo_mixto_sqlite_dbi(
    conexion, tabla_sql, campos, campos_sql,
    afinidad = afinidad,
    temporales = .columnas_temporales_dbi(prototipo, campos),
    con_almacenamiento = TRUE,
    consultar = function(sql) {
      respuesta <- .consultar_dbi(
        conexion, sql, presupuesto, etapa = "tipos_mezclados"
      )
      if (isTRUE(respuesta$ok)) respuesta$datos else NULL
    }
  )
}

# Lo que se declara de cada columna mezclada: que se midio en el motor, como
# se lee, de donde salen sus cifras y como quedan los valores que se escriben
# igual. Una fila por columna, en el bloque `bloque`.
.cobertura_tipo_mixto_dbi <- function(tipo_mixto, bloque = "perfil_muestra",
                                      sql = NA_character_,
                                      resumen_leido = FALSE,
                                      exactas = character()) {
  # La columna de afinidad numerica que guarda solo texto no es una mezcla: se
  # lee como texto, que es lo que guarda, y no hay nada que declarar.
  tipo_mixto <- .sin_solo_texto_tipo_mixto_dbi(tipo_mixto)
  if (!NROW(tipo_mixto)) return(.cobertura_dbi_vacia())
  filas <- lapply(seq_len(nrow(tipo_mixto)), function(k) {
    columna <- as.character(tipo_mixto$columna[[k]])
    clase <- as.character(tipo_mixto$clase[[k]])
    ancho <- isTRUE(tipo_mixto$ancho[[k]])
    nombre <- paste0("`", .comillas_sin_locale(columna), "`")
    afinidad <- if ("afinidad" %in% names(tipo_mixto)) {
      as.character(tipo_mixto$afinidad[[k]])
    } else "ninguna"
    # Con tipo declarado, SQLite convierte al guardar lo que puede, y el
    # controlador lee por ese tipo lo que quedo guardado como otro.
    tipada <- !is.na(afinidad) && !afinidad %in% c("ninguna", "desconocida")
    medida <- if (tipada) paste0(
      " (medido en el motor con `typeof()`), y su controlador la lee por ",
      "su tipo declarado: lo que no es de ese tipo llegaba convertido, un ",
      "texto como `0` o como faltante seg\u00fan la v\u00eda. "
    ) else paste0(
      " (medido en el motor con `typeof()`), y su controlador tipa lo que ",
      "lee por la primera fila que llega: la misma columna daba cifras ",
      "distintas seg\u00fan el orden de las filas. "
    )
    guarda <- function(que) {
      if (tipada) paste0(
        "SQLite guarda en ", nombre, ", de afinidad ", afinidad,
        " por su tipo declarado, ", que
      ) else NULL
    }
    motivo <- switch(
      clase,
      numeros = paste0(
        guarda(paste0(
          "enteros que no entran en 32 bits junto a reales, o el entero ",
          "-2^31, que R usa como faltante,"
        )) %||% paste0(
          "SQLite guarda enteros y reales mezclados en ", nombre,
          " (o el entero -2^31, que R usa como faltante)"
        ),
        medida,
        "Se lee como doble (`CAST(", nombre, " AS REAL)`), igual en cualquier ",
        "orden, y sus cifras son las de esos dobles.",
        if (ancho && columna %in% exactas) paste0(
          " Guarda alg\u00fan entero de valor absoluto mayor que 2^53, que ",
          "un doble no representa con exactitud, y ninguno est\u00e1 entre los ",
          "valores de las cifras de magnitud: son de filas donde la regla de ",
          "la columna no se cumple, o que la muestra no ley\u00f3."
        ) else if (ancho) paste0(
          " Guarda alg\u00fan entero de valor absoluto mayor que 2^53, que ",
          "un doble no representa con exactitud: como en un ",
          .FRAGMENTO_ENTERO_ANCHO_DBI, ", m\u00ednimo, m\u00e1ximo, media, ",
          "n_ceros, n_negativos, mediana y desv\u00edo no se publican como ",
          "calculados, y `n_distintos` y la moda se cuentan sobre los dobles, ",
          "que pueden unir dos enteros distintos."
        ) else " Cada entero cabe exacto en un doble: no se pierde ning\u00fan valor."
      ),
      texto = if (.fila_lee_texto_dbi(tipo_mixto, k)) paste0(
        guarda("n\u00fameros y texto a la vez"), medida,
        "Se lee como texto con la conversi\u00f3n propia de SQLite (`CAST(",
        nombre, " AS TEXT)`), igual en cualquier orden: cada entero con sus ",
        "d\u00edgitos, cada real como lo escribe SQLite (`1.0`, `-9.0`, ",
        "`1.0e+20`) y cada texto tal cual. La columna se perfila como texto, ",
        "igual que en `perfilar()` sobre esa lectura: un texto como `'NA'` ",
        "cuenta como faltante disfrazado, y una regla de `medir_dbi()` que ",
        "compara n\u00fameros no se mide sobre ella."
      ) else paste0(
        guarda("n\u00fameros y texto a la vez") %||%
          paste0("SQLite guarda n\u00fameros y texto mezclados en ", nombre),
        medida, "Se lee como texto, igual en cualquier orden: cada entero con sus ",
        "d\u00edgitos, cada real escrito por R (`as.character()`, con 17 cifras ",
        "si las 15 no alcanzan, y sin decimales si es entero: `1`, `1.0` y ",
        "`1e15` real valen lo mismo que el entero) y cada texto tal cual. Un ",
        "texto que se escribe igual que un n\u00famero (`'2'` y `2`, `'Inf'` y ",
        "el real `Inf`) cuenta como ese mismo valor, y uno que se escribe ",
        "distinto (`'2.0'` y `2`, `'1e3'` y `1000`) como otro. La columna se ",
        "perfila como texto, igual que en `perfilar()`: sus cifras de ",
        "magnitud, si se publican, salen de ese texto le\u00eddo como ",
        "n\u00famero, y un texto como `'NaN'` o `'NA'` cuenta como faltante ",
        "disfrazado."
      ),
      blob = paste0(
        guarda("BLOB junto con valores de otros tipos") %||%
          paste0("SQLite guarda BLOB mezclados con otros tipos en ", nombre),
        medida, "Se lee como BLOB (`CAST(", nombre, " AS BLOB)`), igual en cualquier ",
        "orden y sin cortar ning\u00fan byte: un n\u00famero pasa a los bytes ",
        "del texto con que SQLite lo escribe y un texto a sus bytes, as\u00ed ",
        "que un texto y un BLOB con los mismos bytes cuentan como el mismo ",
        "valor. La columna se perfila como BLOB."
      )
    )
    if (isTRUE(resumen_leido)) {
      motivo <- paste(
        motivo, "El resumen de la tabla sale de esta misma lectura."
      )
    }
    .registro_cobertura_dbi(
      bloque, columna,
      if (identical(clase, "numeros") && !ancho) "advertido" else "degradado",
      motivo,
      paste(
        "Para perfilar cada valor con su tipo, separar los tipos en el origen",
        "o leer la columna desde una vista que la convierta."
      ),
      sql
    )
  })
  do.call(rbind, filas)
}

# Las expresiones con que se miden en el motor los extremos (`MIN`/`MAX`) de
# las columnas mezcladas, por nombre: la columna de solo numeros, sobre su
# lectura como doble; la que guarda texto o BLOB no tiene extremo numerico
# -SQLite ordena todo texto despues de todo numero y todo BLOB despues de todo
# texto, asi que su `MAX` es un texto o un BLOB aunque la columna guarde
# numeros- y queda en `NA`, como la que guarda un entero ancho, que un doble no
# representa. Quien mide un rango no lo mide donde aca hay `NA`.
.expresion_rango_tipo_mixto_dbi <- function(tipo_mixto) {
  if (!NROW(tipo_mixto)) return(stats::setNames(character(), character()))
  numeros <- as.character(tipo_mixto$clase) == "numeros" &
    !(tipo_mixto$ancho %in% TRUE)
  stats::setNames(
    ifelse(numeros, as.character(tipo_mixto$lectura), NA_character_),
    as.character(tipo_mixto$columna)
  )
}

.MOTIVO_RANGO_TIPO_MIXTO_DBI <- paste(
  "MIN/MAX: SQLite guarda en la columna texto o BLOB, solos o junto a",
  "n\u00fameros, o enteros que un doble no representa (medido en el motor con",
  "`typeof()`), y su extremo no es el de un rango num\u00e9rico: todo texto",
  "ordena despu\u00e9s de todo n\u00famero."
)

# Las filas de la deteccion que son una mezcla: sin las columnas de afinidad
# numerica que guardan solo texto, que se leen como texto y no se declaran.
.sin_solo_texto_tipo_mixto_dbi <- function(tipo_mixto) {
  if (!NROW(tipo_mixto) || !"solo_texto" %in% names(tipo_mixto)) {
    return(tipo_mixto)
  }
  tipo_mixto[!(tipo_mixto$solo_texto %in% TRUE), , drop = FALSE]
}

# Las columnas mezcladas que una comparacion de `relaciones_coleccion()` no
# puede usar: las de solo numeros con un entero ancho, que leidas como doble
# pueden unir dos enteros distintos. Las de texto y las de BLOB se comparan
# sobre su lectura unica, que no convierte ningun texto en numero.
.podar_tipo_mixto_dbi <- function(tipo_mixto) {
  if (!NROW(tipo_mixto)) return(stats::setNames(character(), character()))
  ancho <- tipo_mixto$ancho %in% TRUE
  stats::setNames(
    as.character(tipo_mixto$clase[ancho]), as.character(tipo_mixto$columna[ancho])
  )
}

# El motivo con que una columna mezclada queda fuera de una comparacion de
# `relaciones_coleccion()` (ver `.podar_tipo_mixto_dbi()`).
.motivo_poda_tipo_mixto_dbi <- function() {
  paste(
    "SQLite guarda enteros y reales mezclados en la columna, con alg\u00fan",
    "entero de valor absoluto mayor que 2^53 (medido en el motor con",
    "`typeof()`): se lee como doble, que no lo representa con exactitud, y dos",
    "enteros distintos pueden quedar como uno, as\u00ed que una relaci\u00f3n",
    "sobre esos valores no describir\u00eda lo guardado."
  )
}

# La fila de `cobertura_pares` de un par de tablas que compara columnas
# mezcladas (`columnas_1`, `columnas_2`: las de cada tabla). La comparacion es
# por valor sobre la lectura unica -un real `2.0` y el texto `'2'` cuentan como
# el mismo valor, como en `detectar_relaciones()` y entre columnas con tipo
# declarado-, mientras que el motor, sin una afinidad que los convierta, no
# iguala un REAL con un TEXT. Un BLOB solo aparea con un BLOB de los mismos
# bytes.
.fila_par_tipo_mixto_dbi <- function(tabla_1, tabla_2, columnas_1,
                                     columnas_2) {
  nombrar <- function(columnas, tabla) {
    if (!length(columnas)) return(character())
    paste0(
      paste0("`", .comillas_sin_locale(columnas), "`", collapse = ", "),
      " (de `", .comillas_sin_locale(tabla), "`)"
    )
  }
  data.frame(
    tabla_1 = tabla_1, tabla_2 = tabla_2,
    motivo = paste0(
      "Se compar\u00f3 por valor con la lectura \u00fanica de las columnas ",
      "que guardan valores de tipos distintos en SQLite (medido en el motor con ",
      "`typeof()`): ", paste(c(nombrar(columnas_1, tabla_1),
                               nombrar(columnas_2, tabla_2)), collapse = " y "),
      ". Un n\u00famero y un texto que se escriben igual (`2.0` y `'2'`) ",
      "cuentan como el mismo valor, aunque en el motor, sin una afinidad que ",
      "los convierta, un REAL y un TEXT no son iguales; un BLOB solo aparea con un ",
      "BLOB de los mismos bytes."
    ),
    como_resolverlo = paste(
      "Para comparar con la regla del motor, declarar el tipo de las columnas",
      "o comparar en SQL (`IN (SELECT ...)`)."
    ),
    stringsAsFactors = FALSE
  )
}

# Si cada valor que midio la fila de `campo` llego exacto a un doble: lo dicen los
# extremos que publica. El redondeo es monotono, y si quedan por debajo de 2^53
# ninguno lo paso. Con un centinela de 2^53 o mas no se sabe, porque pudo llevarse
# un valor vecino. `NA` si la fila no tiene ninguna magnitud. `sentinelas`: los
# que rigen en la columna, declarados para la tabla o para ella.
.extremos_bajo_2_53_dbi <- function(columnas, campo, sentinelas) {
  fila <- columnas[.nombres_presentes(columnas$columna, campo), , drop = FALSE]
  if (!all(c("minimo", "maximo") %in% names(fila))) return(NA)
  cifras <- unlist(lapply(
    fila[intersect(.CAMPOS_MAGNITUD_MUESTRA_DBI, names(fila))],
    function(x) suppressWarnings(as.numeric(x))
  ))
  if (!any(!is.na(cifras))) return(NA)
  centinelas <- suppressWarnings(as.numeric(sentinelas))
  extremos <- suppressWarnings(as.numeric(c(fila$minimo, fila$maximo)))
  !any(abs(centinelas) >= .MAX_ENTERO_EXACTO_DBI, na.rm = TRUE) &&
    all(is.finite(extremos) & abs(extremos) < .MAX_ENTERO_EXACTO_DBI)
}

# De las columnas de numeros que guardan un entero ancho, las que no lo midieron:
# esta en filas donde su regla no se cumple, o que la muestra no leyo.
.anchas_sin_medir_tipo_mixto_dbi <- function(resultado, tipo_mixto,
                                             sentinelas_numericos,
                                             resumen_leido = FALSE) {
  columnas <- as.character(tipo_mixto$columna[
    as.character(tipo_mixto$clase) == "numeros" & tipo_mixto$ancho %in% TRUE
  ])
  partes <- Filter(is.data.frame, list(
    resultado$perfil_muestra$columnas,
    if (isTRUE(resumen_leido)) resultado$resumen_tabla$columnas
  ))
  columnas[vapply(columnas, function(campo) {
    exacta <- vapply(
      partes, .extremos_bajo_2_53_dbi, NA, campo = campo,
      sentinelas = .sentinelas_de_columna(sentinelas_numericos, campo)
    )
    any(exacta %in% TRUE) && !any(exacta %in% FALSE)
  }, logical(1L))]
}

# Las columnas de numeros que guardan un entero ancho, salvo las de `exactas`
# (`.anchas_sin_medir_tipo_mixto_dbi()`): sus magnitudes no se
# publican como calculadas en lo que se calcula en R sobre lo leido
# -`perfil_muestra` y, con `resumen_leido`, el resumen de la muestra del motor y
# de la lectura por bloques-, como las de un entero ancho entregado como doble.
.tapar_entero_ancho_tipo_mixto_dbi <- function(resultado, tipo_mixto,
                                               resumen_leido = FALSE,
                                               exactas = character()) {
  if (!NROW(tipo_mixto) || !is.list(resultado)) return(resultado)
  columnas <- as.character(tipo_mixto$columna[
    as.character(tipo_mixto$clase) == "numeros" & tipo_mixto$ancho %in% TRUE
  ])
  columnas <- setdiff(columnas, exactas)
  if (!length(columnas)) return(resultado)
  perfil <- resultado$perfil_muestra
  if (is.list(perfil) && is.data.frame(perfil$columnas)) {
    perfil$columnas <- .enmascarar_campos_muestra_dbi(perfil$columnas, columnas)
    resultado$perfil_muestra <- perfil
  }
  resumen <- resultado$resumen_tabla
  if (isTRUE(resumen_leido) && is.list(resumen)) {
    if (is.data.frame(resumen$columnas)) {
      resumen$columnas <- .enmascarar_campos_muestra_dbi(
        resumen$columnas, columnas
      )
    }
    sql <- resumen$sql
    if (is.data.frame(sql) && nrow(sql) &&
        all(c("columna", "metrica", "estado", "motivo") %in% names(sql))) {
      tocar <- .nombres_presentes(sql$columna, columnas) &
        as.character(sql$metrica) %in% .CAMPOS_MAGNITUD_MUESTRA_DBI &
        as.character(sql$estado) %in% .ESTADOS_QUE_AFIRMAN_VALOR_DBI
      sql$estado[tocar] <- "no_disponible"
      sql$motivo[tocar] <- paste(
        "La columna mezcla enteros y reales y se lee como doble, y guarda un",
        .FRAGMENTO_ENTERO_ANCHO_DBI, "de valor absoluto mayor que 2^53 que",
        "un doble no representa: no se publica como calculada."
      )
      resumen$sql <- sql
    }
    resultado$resumen_tabla <- resumen
  }
  resultado
}

# Las columnas de afinidad numerica que guardan algun BLOB, solo o con otros tipos,
# por lo que midio `typeof()` (el atributo `almacenamiento` de
# `.detectar_tipo_mixto_sqlite_dbi()`).
.numericas_con_blob_sqlite_dbi <- function(almacenamiento) {
  .numericas_que_guardan_sqlite_dbi(almacenamiento, 8L)
}

# Las de afinidad numerica que guardan algun valor de una clase: 4 texto, 8 BLOB.
.numericas_que_guardan_sqlite_dbi <- function(almacenamiento, clase) {
  if (!is.data.frame(almacenamiento)) return(character())
  intersect(.columnas_que_guardan_sqlite_dbi(almacenamiento, clase), as.character(
    almacenamiento$columna[
      almacenamiento$afinidad %in% .AFINIDADES_NUMERICAS_SQLITE_DBI
    ]
  ))
}

# Las que guardan algun valor de una clase, cualquiera sea su tipo declarado.
.columnas_que_guardan_sqlite_dbi <- function(almacenamiento, clase) {
  if (!is.data.frame(almacenamiento)) return(character())
  mascara <- as.integer(almacenamiento$mascara)
  mascara[is.na(mascara)] <- 0L
  as.character(almacenamiento$columna[bitwAnd(mascara, clase) > 0L])
}

# Las magnitudes que calcula el motor sobre una columna numerica de SQLite que guarda
# otra cosa no son las de sus numeros. Un BLOB lo suma como 0, lo cuenta en la media y
# lo ordena despues de todos, y su primer byte salia como maximo -255 sobre 1 a 5 y
# tres BLOB-. Un texto lo suma por las cifras con que empieza, o como 0: con
# `incluir_valores = FALSE`, que no pide el maximo y no lo ve, 10, 20, 30, 'S/D' y
# '1,5' daban una media de 12,2. La muestra y los bloques leen esas columnas como lo
# que guardan; esto es para el resumen del motor. Cual guarda que se midio al preparar
# (`.almacenamiento_sqlite_dbi()`), y no el tipo declarado: una `ANY` no tiene una
# afinidad conocida y el motor la promediaba igual. Las que salen de los textos leidos
# en R (metodo `texto_numerico`) no son del motor y quedan.
.sin_magnitudes_de_no_numeros_dbi <- function(resumen, almacenamiento) {
  resumen <- .retirar_magnitudes_dbi(
    resumen, .columnas_que_guardan_sqlite_dbi(almacenamiento, 8L), paste(
      "La columna es num\u00e9rica y guarda valores BLOB (medido en el motor con",
      "`typeof()`), que no son n\u00fameros: SQLite los suma como 0 y los ordena",
      "despu\u00e9s de todos. No se publica como calculada."
    )
  )
  .retirar_magnitudes_dbi(
    resumen, .columnas_que_guardan_sqlite_dbi(almacenamiento, 4L), paste(
      "La columna es num\u00e9rica y guarda textos (medido en el motor con",
      "`typeof()`): SQLite suma cada uno como 0, o por las cifras con que empieza.",
      "No se publica como calculada."
    )
  )
}

.retirar_magnitudes_dbi <- function(resumen, columnas, motivo) {
  if (!is.list(resumen) || !length(columnas)) return(resumen)
  de_textos <- if (is.data.frame(resumen$sql)) {
    unique(as.character(resumen$sql$columna)[
      as.character(resumen$sql$metodo) %in% "texto_numerico"
    ])
  }
  columnas <- columnas[!.nombres_presentes(columnas, as.character(de_textos))]
  if (!length(columnas)) return(resumen)
  resumen$columnas <- .enmascarar_campos_muestra_dbi(resumen$columnas, columnas)
  sql <- resumen$sql
  if (is.data.frame(sql) && nrow(sql)) {
    tocar <- .nombres_presentes(sql$columna, columnas) &
      as.character(sql$metrica) %in% .CAMPOS_MAGNITUD_MUESTRA_DBI &
      as.character(sql$estado) %in% .ESTADOS_QUE_AFIRMAN_VALOR_DBI
    sql$estado[tocar] <- "no_disponible"
    sql$motivo[tocar] <- motivo
    resumen$sql <- sql
  }
  resumen
}

# ---- La columna de afinidad numerica que guarda texto, en la medicion ------
#
# Una sola decision, que usan `medir_dbi()`, `plan_medicion_dbi()` y los
# referenciales del motor. La columna de SQLite con tipo de afinidad numerica
# que guarda texto se mide como una columna de texto leida con
# `.expresion_texto_guardado_dbi()`, que es la verdad de la columna; la que no
# guarda texto se mide como siempre. Lo que lo decide es una sentencia por tabla
# (`.sql_deteccion_tipo_mixto_dbi()`), que solo se paga si alguna regla que mira
# el valor toca una columna candidata (`.columnas_texto_guardado_medicion_dbi()`).

# La afinidad con que se mide la mezcla de cada una de `columnas` de `esq` (el
# de `.esquema_medicion_dbi()`): la del tipo de `PRAGMA table_info`, y para una
# columna que el catalogo no lista -una generada- la que sigue del prototipo
# del controlador, solo si es numerica (el controlador la entrega por su tipo
# declarado: `NUMERIC` como doble, `INTEGER` como entero). Las demas columnas
# fuera del catalogo quedan sin medir, como antes.
.afinidades_medicion_sqlite_dbi <- function(esq, columnas) {
  if (!length(columnas)) return(character())
  salida <- .afinidades_sqlite_dbi(esq$tipos, columnas, esq$prototipo)
  tipos <- esq$tipos
  catalogadas <- if (length(tipos)) tipos[!is.na(tipos)] else tipos
  fuera <- is.na(salida) & !(.nombres_para_operar(as.character(columnas)) %in%
                               .nombres_para_operar(names(catalogadas)))
  # Una generada que ya se sabe que guarda texto conserva su afinidad, aunque
  # su prototipo pase a ser texto (`.esquema_texto_guardado_dbi()`).
  guardadas <- fuera & as.character(columnas) %in% esq$texto_guardado
  salida[guardadas] <- "numerica"
  fuera <- fuera & !guardadas
  if (any(fuera) && is.data.frame(esq$prototipo)) {
    posicion <- match(
      .nombres_para_operar(as.character(columnas)),
      .nombres_para_operar(names(esq$prototipo))
    )
    for (i in which(fuera & !is.na(posicion))) {
      afinidad <- .afinidad_prototipo_sqlite_dbi(esq$prototipo[[posicion[[i]]]])
      if (afinidad %in% .AFINIDADES_NUMERICAS_SQLITE_DBI) salida[[i]] <- afinidad
    }
  }
  salida
}

# Las columnas de `esq` que pueden guardar texto con afinidad numerica: las de
# afinidad `entera`, `numerica` o `real` que el controlador entrega como numero.
# Una que entrega como fecha (`extended_types = TRUE`) sigue con su lectura.
.candidatas_texto_guardado_dbi <- function(esq, motor) {
  if (!identical(motor, "sqlite") || !is.list(esq) || !length(esq$campos)) {
    return(character())
  }
  campos <- as.character(esq$campos)
  afinidad <- .afinidades_medicion_sqlite_dbi(esq, campos)
  campos[.lee_texto_sqlite_dbi(
    afinidad, campos %in% .columnas_temporales_dbi(esq$prototipo, campos)
  )]
}

# El esquema con `columnas` leidas como texto: la clase de lectura es `texto`,
# la expresion es la de `.expresion_texto_guardado_dbi()`
# (`.columna_sql_medicion()`), su intercalacion es la binaria del `CASE`, y el
# prototipo es texto, que es lo que lee la memoria sobre esa columna.
.esquema_texto_guardado_dbi <- function(esq, columnas) {
  if (!is.list(esq)) return(esq)
  columnas <- intersect(as.character(columnas), as.character(esq$campos))
  if (!length(columnas)) return(esq)
  esq$clases[columnas] <- "texto"
  if (!is.null(esq$cotejamientos)) esq$cotejamientos[columnas] <- "binary"
  if (is.data.frame(esq$prototipo)) {
    for (columna in columnas) {
      if (columna %in% names(esq$prototipo)) {
        esq$prototipo[[columna]] <- character()
      }
    }
  }
  esq$texto_guardado <- unique(c(esq$texto_guardado, columnas))
  esq
}

# El esquema con lo que se sabe de `columnas`: `deteccion` es la de
# `.texto_guardado_medicion_dbi()`. Las que guardan texto se leen como texto;
# las que guardan un BLOB, solo o con numeros, quedan en `texto_blob`; si la sentencia no
# se pudo leer, todas quedan en `texto_desconocido`, con su motivo.
.esquema_con_deteccion_dbi <- function(esq, deteccion) {
  if (!is.list(esq) || !is.list(deteccion) || !length(deteccion$candidatas)) {
    return(esq)
  }
  if (!isTRUE(deteccion$ok)) {
    esq$texto_desconocido <- deteccion$candidatas
    esq$motivo_texto_desconocido <- deteccion$motivo
    return(esq)
  }
  esq$texto_blob <- intersect(deteccion$blob, deteccion$candidatas)
  .esquema_texto_guardado_dbi(
    esq, intersect(deteccion$texto, deteccion$candidatas)
  )
}

# La sentencia que dice que columnas de `esq` guardan texto (la de
# `.sql_deteccion_tipo_mixto_dbi()`), sobre `columnas`: las `candidatas` que
# alguna regla necesita y, si se pidio, las que leera la via por bloques, que
# reusa la misma lectura. Con `ejecutar` la manda con la cuenta de `contador`
# -dentro de `max_consultas`- y devuelve que columnas guardan texto; sin
# `ejecutar` (el plan) solo la escribe.
.texto_guardado_medicion_dbi <- function(conexion, esq, candidatas,
                                         columnas = candidatas,
                                         contador = NULL, ejecutar = TRUE) {
  columnas <- intersect(unique(c(candidatas, columnas)), esq$campos)
  afinidad <- .afinidades_medicion_sqlite_dbi(esq, columnas)
  columnas <- columnas[!is.na(afinidad)]
  afinidad <- afinidad[!is.na(afinidad)]
  candidatas <- intersect(candidatas, columnas)
  columnas_sql <- vapply(
    columnas, function(x) .citar_col_dbi(conexion, x), character(1L)
  )
  salida <- list(
    candidatas = candidatas, columnas = columnas,
    sql = if (length(columnas)) {
      .sql_deteccion_tipo_mixto_dbi(esq$sql, columnas_sql)
    } else NA_character_,
    ok = NA, motivo = NULL, texto = character(), blob = character(),
    tipo_mixto = NULL
  )
  if (!length(candidatas) || !isTRUE(ejecutar)) return(salida)
  motivo <- NULL
  tipo_mixto <- .detectar_tipo_mixto_sqlite_dbi(
    conexion, esq$sql, columnas, columnas_sql, afinidad = afinidad,
    temporales = .columnas_temporales_dbi(esq$prototipo, columnas),
    consultar = function(sql) tryCatch(
      if (is.null(contador)) {
        .traer_consulta_dbi(conexion, sql)
      } else {
        .consultar_medicion_dbi(conexion, sql, contador)
      },
      lupa_presupuesto_medicion_dbi = function(e) {
        motivo <<- conditionMessage(e)
        NULL
      },
      error = function(e) {
        if (.es_interrupcion_dbi(e)) .detener(e)
        motivo <<- .mensaje_motor(e)
        NULL
      }
    ),
    nombres_tabla = esq$campos, con_almacenamiento = TRUE
  )
  salida$ok <- isTRUE(attr(tipo_mixto, "ok", exact = TRUE))
  if (!salida$ok) {
    salida$motivo <- paste0(
      "no se pudo leer en el motor si ",
      if (length(candidatas) == 1L) "la columna " else "las columnas ",
      paste0("`", candidatas, "`", collapse = ", "),
      ", de afinidad num\u00e9rica en SQLite, guarda", if (length(candidatas) > 1L) "n",
      " texto: ", motivo %||% "la sentencia no devolvi\u00f3 su fila"
    )
    return(salida)
  }
  almacen <- attr(tipo_mixto, "almacenamiento", exact = TRUE)
  attr(tipo_mixto, "almacenamiento") <- NULL
  con_blob <- .numericas_con_blob_sqlite_dbi(almacen)
  salida$texto <- as.character(tipo_mixto$columna[
    tipo_mixto$lee_texto %in% TRUE
  ])
  salida$blob <- setdiff(
    con_blob, .columnas_temporales_dbi(esq$prototipo, con_blob)
  )
  # Una generada entra en la sentencia solo para saber si guarda texto: si no
  # guarda, se lee como siempre (la via por bloques no la media).
  generadas <- is.na(.afinidades_sqlite_dbi(
    esq$tipos, tipo_mixto$columna, esq$prototipo
  ))
  tipo_mixto <- tipo_mixto[
    !generadas | as.character(tipo_mixto$columna) %in% salida$texto, ,
    drop = FALSE
  ]
  attr(tipo_mixto, "ok") <- TRUE
  salida$tipo_mixto <- tipo_mixto
  salida
}

# Las columnas candidatas que cada regla del modelo lee por su valor, por
# entidad y por metrica. Una regla que no mira el valor (`NoNulo` sin
# `valores_nulos` ni `aplicable`, una fecha, una abstencion) no las necesita, y
# una sin especificacion se mide por bloques, que leen la columna con su propia
# lectura. `referenciales` son las columnas de la tabla de cada referencial del
# motor, por la clave de su tabla.
.columnas_texto_guardado_medicion_dbi <- function(modelo, esquemas, motor,
                                                  aplicabilidad, conexion,
                                                  orden_texto = "idioma") {
  vacio <- stats::setNames(
    rep(list(character()), length(esquemas)), names(esquemas)
  )
  salida <- list(
    entidades = vacio, referenciales = list(),
    metricas = vector("list", length(modelo$metricas))
  )
  if (!identical(motor, "sqlite")) return(salida)
  candidatas <- lapply(esquemas, .candidatas_texto_guardado_dbi, motor = motor)
  de_aplicabilidad <- function(atributos) {
    if (is.null(aplicabilidad) || !length(atributos)) return(character())
    # Las columnas que la regla de aplicabilidad compara; la que nombra es la
    # de la metrica, que no se lee por eso.
    reglas <- aplicabilidad[names(aplicabilidad) %in% atributos]
    if (!length(reglas)) return(character())
    unique(unlist(lapply(reglas, function(f) {
      tryCatch(all.vars(f), error = function(e) character())
    }), use.names = FALSE))
  }
  variables <- function(f) {
    if (is.null(f)) return(character())
    tryCatch(all.vars(f), error = function(e) character())
  }
  for (j in seq_along(modelo$metricas)) {
    instancia <- .con_orden_texto(modelo$metricas[[j]], orden_texto)
    spec <- .especificacion_metrica(instancia)
    necesita <- list()
    agregar <- function(entidad, columnas) {
      if (!.es_texto_escalar(entidad) || is.null(esquemas[[entidad]])) {
        return(invisible(NULL))
      }
      columnas <- intersect(as.character(columnas), candidatas[[entidad]])
      if (!length(columnas)) return(invisible(NULL))
      necesita[[entidad]] <<- unique(c(necesita[[entidad]], columnas))
      invisible(NULL)
    }
    referencial <- NULL
    if (.es_metrica_referencial_dbi(instancia)) {
      entidad <- instancia$entidad[[1L]]
      agregar(entidad, c(instancia$atributos,
                         de_aplicabilidad(instancia$atributos)))
      nombre <- as.character(instancia$declaracion$nombre)[[1L]]
      referencia <- tryCatch(.exigir_referencial(
        instancia, valores = identical(nombre, "CorrectitudSemDebil"),
        completo = identical(nombre, "RatioCobertura")
      ), error = function(e) NULL)
      if (!is.null(referencia) && .referencial_en_motor(referencia)) {
        columnas_ref <- if (identical(nombre, "CorrectitudSemDebil")) {
          c(referencia$clave, referencia$valor)
        } else referencia$clave
        clave <- .texto_tabla_dbi(.fisica_referencial_dbi(referencia, conexion))
        referencial <- list(clave = clave, columnas = as.character(columnas_ref))
      }
    } else if (!is.null(spec) && !spec$nodo %in% c("abstencion",
                                                     "fecha_en_rango")) {
      entidad <- spec$entidad
      if (identical(spec$nodo, "cobertura_referencial")) {
        agregar(spec$entidad_ref, spec$pk)
        agregar(spec$entidad_dep, c(spec$fk, de_aplicabilidad(spec$fk)))
      } else {
        propias <- switch(
          spec$nodo,
          no_ausente = if (length(spec$valores_nulos)) spec$columna,
          duplicado = spec$columnas,
          predicado_fila = instancia$atributos,
          spec$columna
        )
        agregar(entidad, c(
          propias, variables(spec$aplicable),
          de_aplicabilidad(instancia$atributos)
        ))
      }
    }
    salida$metricas[[j]] <- list(entidades = necesita, referencial = referencial)
    for (entidad in names(necesita)) {
      salida$entidades[[entidad]] <- unique(c(
        salida$entidades[[entidad]], necesita[[entidad]]
      ))
    }
    if (!is.null(referencial)) {
      salida$referenciales[[referencial$clave]] <- unique(c(
        salida$referenciales[[referencial$clave]], referencial$columnas
      ))
    }
  }
  salida
}

# Que hacer con una regla que se declara sobre esa columna: la via por bloques
# lee el mismo texto y tampoco la mide.
.COMO_RESOLVER_TEXTO_GUARDADO_DBI <- paste(
  "Guardar en la columna solo n\u00fameros, o medir la regla sobre una vista",
  "que convierta el texto como se decida; con `estrategia_no_sql = \"bloques\"`",
  "la lectura es el mismo texto. Una m\u00e9trica que no se midi\u00f3 no se",
  "interpreta como cero."
)

# El motivo con que se declara una regla que necesita numeros sobre una
# columna de afinidad numerica que guarda texto.
.motivo_texto_guardado_dbi <- function(columnas, que) {
  columnas <- unique(as.character(columnas))
  paste0(
    if (length(columnas) == 1L) "la columna " else "las columnas ",
    paste0("`", .comillas_sin_locale(columnas), "`", collapse = ", "),
    if (length(columnas) == 1L) " es" else " son",
    " de afinidad num\u00e9rica en SQLite pero guarda",
    if (length(columnas) > 1L) "n", " texto (medido en el motor con ",
    "`typeof()`): se lee como texto, con la conversi\u00f3n propia de SQLite ",
    "(`CAST(... AS TEXT)`), y ", que, "; no se mide sobre ese texto"
  )
}

# El de una que guarda BLOB: no es un numero ni un texto.
.motivo_blob_guardado_dbi <- function(columnas) {
  columnas <- unique(as.character(columnas))
  varias <- length(columnas) > 1L
  paste0(
    if (varias) "las columnas " else "la columna ",
    paste0("`", .comillas_sin_locale(columnas), "`", collapse = ", "),
    if (varias) " son" else " es", " de afinidad num\u00e9rica en SQLite pero guarda",
    if (varias) "n", " BLOB (medido en el motor con `typeof()`), que no se compara ",
    "con n\u00fameros ni como texto"
  )
}

# Hasta cuantas columnas candidatas de una regla compila el plan cada rama
# parcial (2^k - 2 ramas). Con mas, la anuncia como `no_medible`.
.MAXIMO_COLUMNAS_RAMAS_DBI <- 6L

# Una regla que lee varias columnas candidatas (`todas`) de las que solo
# algunas guardan texto (`guardan`) compararia el texto de unas con el numero
# de otras: se declara, y el plan lo anuncia como su tercera rama. `NULL` si
# guardan texto todas o ninguna.
.mezcla_texto_guardado_dbi <- function(todas, guardan) {
  todas <- unique(as.character(todas))
  guardan <- intersect(unique(as.character(guardan)), todas)
  if (!length(guardan) || length(guardan) == length(todas)) return(NULL)
  .motivo_texto_guardado_dbi(guardan, paste0(
    "la regla las compara con ",
    if (length(todas) - length(guardan) == 1L) "la columna " else "las columnas ",
    paste0("`", .comillas_sin_locale(setdiff(todas, guardan)), "`",
           collapse = ", "),
    ", tambi\u00e9n de afinidad num\u00e9rica, que solo guarda",
    if (length(todas) - length(guardan) > 1L) "n", " n\u00fameros"
  ))
}

# Si una formula usa alguna de `columnas` (las que guardan texto) como numero:
# la compara con un numero o con una columna que no es de texto (`clases`, la
# clase con que se lee cada una), la mete en una cuenta o la busca en un
# conjunto de numeros.
.formula_numerica_texto_guardado_dbi <- function(formula, columnas, clases) {
  if (is.null(formula)) return(FALSE)
  expr <- if (inherits(formula, "formula")) formula[[length(formula)]] else formula
  usa <- function(e) any(all.names(e, functions = FALSE) %in% columnas)
  columnas_de <- function(e) intersect(all.names(e, functions = FALSE), names(clases))
  # Sin evaluar nada de la formula: un texto escrito (o `c()` de textos) es
  # texto; una columna, lo que dice su clase; cualquier otra cosa -un numero,
  # un simbolo de afuera- cuenta como no texto, y la regla se declara.
  no_es_texto <- function(e) {
    if (is.character(e)) return(FALSE)
    if (is.call(e) && identical(as.character(e[[1L]])[[1L]], "c") &&
        length(e) > 1L && all(vapply(as.list(e)[-1L], is.character, logical(1L)))) {
      return(FALSE)
    }
    cols <- columnas_de(e)
    if (length(cols)) return(any(clases[cols] != "texto"))
    TRUE
  }
  aritmetica <- c("+", "-", "*", "/", "^", "%%", "%/%", "abs", "round",
                  "floor", "ceiling", "trunc", "sqrt", "log", "exp", "sign",
                  "sum", "mean", "min", "max", "as.numeric", "as.integer")
  recorrer <- function(e) {
    if (!is.call(e)) return(FALSE)
    f <- as.character(e[[1L]])[[1L]]
    args <- as.list(e)[-1L]
    if (f %in% aritmetica && any(vapply(args, usa, logical(1L)))) return(TRUE)
    if (f %in% c("==", "!=", "<", "<=", ">", ">=") && length(args) == 2L) {
      for (k in 1:2) {
        lado <- args[[k]]
        if (is.symbol(lado) && as.character(lado) %in% columnas &&
            no_es_texto(args[[3L - k]])) return(TRUE)
      }
    }
    if (identical(f, "%in%") && length(args) == 2L && is.symbol(args[[1L]]) &&
        as.character(args[[1L]]) %in% columnas && no_es_texto(args[[2L]])) {
      return(TRUE)
    }
    any(vapply(args, recorrer, logical(1L)))
  }
  isTRUE(tryCatch(recorrer(expr), error = function(e) TRUE))
}

# Si una regla se mide sobre la lectura de texto de `columnas` (las que guardan
# texto entre las que la regla lee): `NULL` si su resultado sobre esa lectura
# puede ser el de `medir()` sobre la misma lectura -la regla compara texto, y se
# traduce como sobre cualquier columna de texto-, o el motivo si necesita
# numeros: centinelas numericos en `NoNulo`, un dominio de numeros, un rango,
# una fecha, o una formula -la regla, su `aplicable` o la `aplicabilidad`- que
# usa la columna como numero. En la duda, se declara. `clases` es la clase con
# que se lee cada columna de la tabla y `formulas` las de `aplicabilidad` que
# rigen la regla.
.regla_texto_guardado_dbi <- function(spec, columnas, clases = character(),
                                      formulas = list()) {
  if (!length(columnas) || is.null(spec)) return(NULL)
  numerica <- function(f) {
    .formula_numerica_texto_guardado_dbi(f, columnas, clases)
  }
  usadas <- c(
    if (identical(spec$nodo, "predicado_fila")) list(spec$formula),
    if (!is.null(spec$aplicable)) list(spec$aplicable), formulas
  )
  numericas <- vapply(usadas, numerica, logical(1L))
  if (any(numericas)) {
    return(.motivo_texto_guardado_dbi(
      columnas, "la regla la usa como n\u00famero (la compara con un n\u00famero o la mete en una cuenta)"
    ))
  }
  propia <- !is.null(spec$columna) && length(spec$columna) == 1L &&
    .nombres_para_operar(spec$columna) %in% .nombres_para_operar(columnas)
  texto <- function(v) is.character(v) || is.factor(v)
  switch(
    spec$nodo,
    no_ausente = if (propia && length(spec$valores_nulos) &&
                       !texto(spec$valores_nulos)) {
      .motivo_texto_guardado_dbi(
        spec$columna, "la regla compara centinelas num\u00e9ricos de `valores_nulos`"
      )
    },
    en_conjunto = if (propia && !texto(spec$conjunto)) {
      .motivo_texto_guardado_dbi(
        spec$columna, "la regla compara un dominio de n\u00fameros"
      )
    },
    en_rango = if (propia) {
      .motivo_texto_guardado_dbi(spec$columna, "la regla mide un rango")
    },
    fecha_en_rango = if (propia) {
      .motivo_texto_guardado_dbi(spec$columna, "la regla compara fechas")
    },
    NULL
  )
}

# ---- La columna de afinidad numerica que guarda texto, en el perfil --------

# Las columnas de la lectura de `perfilar_dbi()` (`tipo_mixto`, de
# `.lectura_tipo_mixto_perfil_dbi()`) que son de afinidad numerica y guardan
# texto: su cuenta de faltantes disfrazados es la de una columna de texto sobre
# `.expresion_texto_guardado_dbi()`. Vacio si la deteccion no se ejecuto (el
# plan).
.columnas_texto_guardado_perfil_dbi <- function(tipo_mixto) {
  if (!NROW(tipo_mixto) || !all(c("clase", "afinidad") %in% names(tipo_mixto))) {
    return(character())
  }
  lee <- vapply(seq_len(nrow(tipo_mixto)), function(k) {
    .fila_lee_texto_dbi(tipo_mixto, k)
  }, logical(1L))
  as.character(tipo_mixto$columna[lee])
}

# Las consultas de crudos que el plan de `perfilar_dbi()` deja en el techo de
# los conteos de faltantes disfrazados: una por columna de afinidad numerica
# que, si guarda texto, se cuenta como texto -con cadenas de ausencia que
# contar- y que su politica numerica no deja ya en el techo. El plan no lee la
# tabla; la corrida emite esa consulta solo si la columna guarda texto. Y una por
# texto con ausencia declarada que lee una regla y que nadie mas lee
# (`textos_de_reglas`): la corrida la emite si la muestra no lee la tabla entera.
.faltantes_texto_guardado_max_dbi <- function(conexion, politicas, preparacion,
                                              cadenas_ausencia) {
  de_reglas <- length(preparacion$textos_de_reglas)
  if (!length(politicas) || !.es_sqlite_tipo_mixto_dbi(conexion) ||
      !.faltantes_dbi_motor_texto(.senas_conexion_dbi(conexion))) {
    return(de_reglas)
  }
  campos <- as.character(preparacion$campos)
  afinidad <- .afinidades_sqlite_dbi(
    preparacion$tipos_pragma, campos, preparacion$prototipo
  )
  candidatas <- campos[.lee_texto_sqlite_dbi(
    afinidad,
    campos %in% .columnas_temporales_dbi(preparacion$prototipo, campos)
  )]
  de_reglas + sum(vapply(candidatas, function(campo) {
    policy <- politicas[[campo]]
    is.list(policy) && identical(policy$clase, "numerica") &&
      !(isTRUE(policy$exacta) && !isTRUE(policy$declarados)) &&
      length(.cadenas_de_columna(cadenas_ausencia, campo)) > 0L
  }, logical(1L)))
}

# Las fechas ISO 8601 guardadas como texto en una columna de afinidad numerica
# (una `DATE` o `DATETIME` de SQLite, que guarda `'2026-01-01'` como texto): R
# compara ese texto con el locale de la sesion y el motor por bytes, y los dos
# ordenes coinciden sobre las formas canonicas -`AAAA-MM-DD`, con hora
# `HH:MM`, `HH:MM:SS` o `HH:MM:SS.fff` separada por espacio o `T`-: las
# posiciones de los separadores coinciden, y entre una fecha y la misma con
# hora manda el prefijo. Un orden entre dos columnas que guardan texto, o entre
# una y un literal de esa forma, se traduce por bytes con una guarda: si alguna
# fila tiene otro texto en esas columnas, la metrica no se publica.
.FORMAS_FECHA_ISO_SQLITE_DBI <- local({
  d <- "[0-9][0-9][0-9][0-9]-[0-9][0-9]-[0-9][0-9]"
  h <- "[0-9][0-9]:[0-9][0-9]"
  c(d, unlist(lapply(c(" ", "T"), function(sep) {
    paste0(d, sep, h, c("", ":[0-9][0-9]", ":[0-9][0-9].[0-9][0-9][0-9]"))
  })))
})

.es_fecha_iso_texto_dbi <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && grepl(
    "^[0-9]{4}-[0-9]{2}-[0-9]{2}([ T][0-9]{2}:[0-9]{2}(:[0-9]{2}([.][0-9]{3})?)?)?$",
    x, perl = TRUE, useBytes = TRUE
  )
}

# `a` y `b` son los lados traducidos de una comparacion de orden. `NULL` si no
# es un orden entre fechas ISO guardadas como texto; si lo es, las guardas y su
# motivo.
.orden_fechas_texto_guardado_dbi <- function(esq, a, b, motor) {
  if (!identical(motor, "sqlite") || !length(esq$texto_guardado)) return(NULL)
  guardada <- function(lado) {
    !is.null(lado$columna) && lado$columna %in% esq$texto_guardado &&
      !isTRUE(lado$es_predicado)
  }
  if (!guardada(a)) return(NULL)
  lados <- list(a)
  if (!is.null(b$sql)) {
    if (!guardada(b)) return(NULL)
    lados <- c(lados, list(b))
  } else if (!.es_fecha_iso_texto_dbi(b$valor)) {
    return(NULL)
  }
  guardas <- vapply(lados, function(lado) {
    paste0(
      "(", lado$sql, " IS NOT NULL AND NOT (",
      paste0(lado$sql, " GLOB '", .FORMAS_FECHA_ISO_SQLITE_DBI, "'",
             collapse = " OR "), "))"
    )
  }, character(1L))
  columnas <- vapply(lados, `[[`, character(1L), "columna")
  list(
    guardas = unique(guardas),
    motivo = .motivo_texto_guardado_dbi(
      columnas, paste0(
        "la regla las ordena: R ordena ese texto con el locale de la sesi\u00f3n ",
        "y el motor por bytes, que solo coinciden sobre fechas ISO 8601 ",
        "(`AAAA-MM-DD`, con hora opcional), y alguna fila guarda otro texto"
      )
    )
  )
}

# La clave entera que se compara como texto contra una clave de texto (ver
# `.igualdad_referencial_dbi()`): el motor la escribe con `CAST(... AS TEXT)`
# y R con lo que lee el controlador. Coinciden en todo entero salvo el
# -2^31, que R lee como faltante, y salvo un real guardado en una columna de
# afinidad entera (`1e20` queda real: SQLite escribe `1.0e+20` y R `1e+20`). La
# guarda cuenta esas filas; con alguna, la regla no se publica por SQL.
.sql_entero_leido_distinto_r_dbi <- function(expr) {
  paste0(
    "(", expr, " IS NOT NULL AND (typeof(", expr, ") <> 'integer' OR ", expr,
    " = -", .SQL_ENTERO_32_SQLITE_DBI, "))"
  )
}

.MOTIVO_ENTERO_LEIDO_DISTINTO_DBI <- paste(
  "la clave entera guarda un real o el entero -2^31, que R no lee como lo",
  "escribe el motor (el -2^31 es un faltante para R), y se compara como texto",
  "contra una clave de texto: no se garantiza la cifra de R"
)

