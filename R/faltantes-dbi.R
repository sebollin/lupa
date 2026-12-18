.faltantes_dbi_tipo_binario <- function(tipo) {
  length(tipo) == 1L && !is.na(tipo) && grepl(
    "binary|blob|bytea|raw", .minusculas_ascii(as.character(tipo)),
    useBytes = TRUE
  )
}

.faltantes_dbi_tipo_texto <- function(prototipo, tipo) {
  if (inherits(prototipo, c("character", "factor"))) {
    base <- if (length(tipo) == 1L && !is.na(tipo)) {
      .minusculas_ascii(as.character(tipo))
    } else ""
    if (grepl("date|time|timestamp", base, useBytes = TRUE)) {
      return(FALSE)
    }
    if (grepl("blob/text", base, fixed = TRUE, useBytes = TRUE)) {
      return(TRUE)
    }
    return(!.faltantes_dbi_tipo_binario(tipo))
  }
  if (.faltantes_dbi_tipo_binario(tipo)) return(FALSE)
  if (length(tipo) != 1L || is.na(tipo)) return(FALSE)
  base <- .minusculas_ascii(as.character(tipo))
  grepl("char|text|clob|string|varchar", base, useBytes = TRUE) &&
    !grepl("binary|blob|date|time", base, useBytes = TRUE)
}

.faltantes_dbi_literal_numerico <- function(
    valor, senas = "", conexion = NULL, exacto = FALSE) {
  if (is.infinite(valor)) {
    positivo <- valor > 0
    if (isTRUE(exacto) && grepl(
      "postgres|pqconnection", senas, useBytes = TRUE
    )) {
      return(paste0(
        "CAST('", if (positivo) "1e309" else "-1e309",
        "' AS NUMERIC)"
      ))
    }
    if (grepl("postgres|pqconnection", senas, useBytes = TRUE)) {
      return(paste0(
        "CAST('", if (positivo) "Infinity" else "-Infinity",
        "' AS DOUBLE PRECISION)"
      ))
    }
    if (grepl("duckdb", senas, useBytes = TRUE)) {
      return(paste0(
        "CAST('", if (positivo) "Infinity" else "-Infinity", "' AS DOUBLE)"
      ))
    }
    if (grepl("sqlite", senas, useBytes = TRUE)) {
      return(if (positivo) "9e999" else "-9e999")
    }
  }
  if (isTRUE(exacto) && is.finite(valor) && valor != trunc(valor)) {
    # La lectura exacta de PostgreSQL compara `numeric` contra `numeric`: el
    # literal tiene que ser el desarrollo decimal exacto del double (`0.1` es
    # `0.1000000000000000055511...`). Contra una columna double el mismo
    # literal vuelve al mismo double.
    cifras <- min(1074L, max(0L, 52L - as.integer(floor(log2(abs(valor))))))
    if (cifras > 1000L) {
      return(format(valor, scientific = TRUE, trim = TRUE, digits = 17))
    }
    exacto <- sprintf(paste0("%.", cifras, "f"), valor)
    return(sub("[.]$", "", sub("0+$", "", exacto)))
  }
  # Un literal fijo con cientos de ceros o cifras enteras se redondea o se
  # interpreta como DECIMAL fuera del rango del doble en algunos motores. La
  # notacion cientifica conserva la cifra que compara el double.
  if (is.finite(valor) && valor != 0 &&
      (abs(valor) < 1e-6 || abs(valor) >= 1e15)) {
    return(format(valor, scientific = TRUE, trim = TRUE, digits = 17))
  }
  format(valor, scientific = FALSE, trim = TRUE, digits = 17)
}

.suma_condicion_faltantes_dbi <- function(condicion, senas) {
  if (grepl("sql server|microsoft sql|sqlserver|mssql", senas,
            useBytes = TRUE)) {
    return(paste0("SUM(IIF(", condicion, ", 1, 0))"))
  }
  # `SUM((condicion)::integer)` de PostgreSQL da NULL si la condicion es NULL
  # en todas las filas (texto sin ningun numero, columna toda NULL) y la cuenta
  # quedaba sin publicar. El CASE suma cero en esas filas.
  paste0("SUM(CASE WHEN ", condicion, " THEN 1 ELSE 0 END)")
}

.normalizador_texto_faltantes_dbi <- function(conexion, columna) {
  senas <- .senas_conexion_dbi(conexion)
  if (grepl("duckdb|postgres|pqconnection", senas, useBytes = TRUE)) {
    caracter <- "CHR"
  } else if (grepl(
    "sqlite|sql server|microsoft sql|sqlserver|mssql|mysql|mariadb",
    senas, useBytes = TRUE
  )) {
    caracter <- "CHAR"
  } else {
    return(NULL)
  }
  reemplazada <- paste0(
    "REPLACE(REPLACE(REPLACE(", columna, ", ", caracter,
    "(9), ' '), ", caracter, "(10), ' '), ", caracter, "(13), ' ')"
  )
  recortada <- if (grepl("sql server|microsoft sql|sqlserver|mssql",
                          senas, useBytes = TRUE)) {
    paste0("LTRIM(RTRIM(", reemplazada, "))")
  } else if (grepl("mysql|mariadb", senas, useBytes = TRUE)) {
    paste0("TRIM(BOTH ' ' FROM ", reemplazada, ")")
  } else {
    # El argumento explicito evita que DuckDB quite espacios no separables,
    # que `trimws()` de R conserva.
    paste0("TRIM(", reemplazada, ", ' ')")
  }
  paste0("LOWER(", recortada, ")")
}

.tipo_numerico_texto_faltantes_dbi <- function(senas) {
  # PostgreSQL llama `DOUBLE PRECISION` a este tipo; los demas dialectos
  # cubiertos por la expresion aceptan la forma que ya usa el paquete.
  if (grepl("postgres|pqconnection", senas, useBytes = TRUE)) {
    return("DOUBLE PRECISION")
  }
  .tipo_flotante_escala_desvio_dbi(senas)
}

.PATRON_NUMERICO_TEXTO_FALTANTES_DBI <-
  "^[+-]?([0-9]+([.][0-9]*)?|[.][0-9]+)([eE][+-]?[0-9]+)?$"

.expresion_numerica_texto_faltantes_dbi <- function(conexion, texto) {
  senas <- .senas_conexion_dbi(conexion)
  tipo <- .tipo_numerico_texto_faltantes_dbi(senas)
  reemplazada <- paste0("REPLACE(", texto, ", ',', '.')")
  expresion <- paste0(
    "CASE WHEN ", texto, " LIKE '%e%' AND ", texto,
    " LIKE '%,%' THEN ", texto,
    " WHEN ", texto, " LIKE '%,' THEN ", texto,
    " ELSE ", reemplazada, " END"
  )
  patron <- as.character(.citar_texto_dbi(
    conexion, .PATRON_NUMERICO_TEXTO_FALTANTES_DBI
  ))
  if (grepl("duckdb", senas, useBytes = TRUE)) {
    return(paste0(
      "CASE WHEN regexp_matches(", expresion, ", ", patron,
      ") THEN TRY_CAST(", expresion, " AS ", tipo, ") END"
    ))
  }
  if (grepl("sql server|microsoft sql|sqlserver|mssql", senas,
            useBytes = TRUE)) {
    return(paste0("TRY_CONVERT(", tipo, ", ", expresion, ")"))
  }
  if (grepl("postgres|pqconnection", senas, useBytes = TRUE)) {
    return(paste0(
      "CASE WHEN ", expresion, " ~ ", patron,
      " THEN CAST(", expresion, " AS ", tipo, ") END"
    ))
  }
  if (.es_mysql_dbi(senas)) {
    return(paste0(
      "CASE WHEN ", expresion, " REGEXP ", patron,
      " THEN CAST(", expresion, " AS ", tipo, ") END"
    ))
  }
  if (grepl("sqlite", senas, useBytes = TRUE)) {
    # SQLite no trae regexp. Se valida la mantisa y, si existe, el exponente
    # por separado para evitar que CAST convierta formas invalidas en cero.
    # La expresion llega normalizada y en minusculas: es un alias de la
    # normalizacion textual o la misma expresion que la contiene.
    posicion_exponente <- paste0("INSTR(", expresion, ", 'e')")
    mantisa <- paste0(
      "CASE WHEN ", posicion_exponente, " > 0 THEN SUBSTR(", expresion,
      ", 1, ", posicion_exponente, " - 1) ELSE ", expresion, " END"
    )
    exponente <- paste0(
      "CASE WHEN ", posicion_exponente, " > 0 THEN SUBSTR(", expresion,
      ", ", posicion_exponente, " + 1) ELSE '' END"
    )
    guarda <- paste0(
      "(", expresion, " NOT GLOB '*[^0-9eE+.-]*' AND ",
      expresion, " GLOB '*[0-9]*' AND ",
      mantisa, " NOT GLOB '*.*.*' AND ",
      mantisa, " GLOB '*[0-9]*' AND ",
      "(", posicion_exponente, " = 0 OR (",
      exponente, " NOT GLOB '*[^0-9+-]*' AND ",
      exponente, " NOT GLOB '*.*' AND ",
      exponente, " GLOB '*[0-9]*' AND ",
      exponente, " NOT GLOB '*[0-9][+-]*' AND ",
      exponente, " NOT GLOB '*[+-]*[+-]*')) AND ",
      "(", mantisa, " NOT GLOB '*[0-9.][+-]*' AND ",
      mantisa, " NOT GLOB '*[+-]*[+-]*')",
      ")"
    )
    return(paste0(
      "CASE WHEN ", guarda,
      " THEN CAST(", expresion, " AS ", tipo, ") END"
    ))
  }
  paste0("CAST(", expresion, " AS ", tipo, ")")
}

.condicion_ambigua_numerica_texto_dbi <- function(conexion, texto) {
  senas <- .senas_conexion_dbi(conexion)
  patron_coma <- as.character(.citar_texto_dbi(
    conexion, "[0-9],[0-9]{3}([^0-9]|$)"
  ))
  patron_miles <- as.character(.citar_texto_dbi(
    conexion, "[.][0-9]{3}"
  ))
  if (grepl("duckdb", senas, useBytes = TRUE)) {
    return(paste0(
      "(regexp_matches(", texto, ", ", patron_coma,
      ") AND NOT regexp_matches(", texto, ", '[eE]') OR ",
      "regexp_matches(", texto, ", ", patron_miles, "))"
    ))
  }
  if (grepl("postgres|pqconnection", senas, useBytes = TRUE)) {
    return(paste0(
      "(", texto, " ~ ", patron_coma, " AND ",
      texto, " !~ '[eE]' OR ", texto, " ~ ", patron_miles, ")"
    ))
  }
  if (.es_mysql_dbi(senas)) {
    return(paste0(
      "((", texto, " REGEXP ", patron_coma, " AND ",
      texto, " NOT REGEXP '[eE]') OR ", texto, " REGEXP ",
      patron_miles, ")"
    ))
  }
  if (grepl("sqlite", senas, useBytes = TRUE)) {
    return(paste0(
      "((", texto, " GLOB '*[0-9],[0-9][0-9][0-9]*' AND NOT ",
      texto, " GLOB '*[eE]*') OR ",
      texto, " GLOB '*.[0-9][0-9][0-9]*')"
    ))
  }
  if (grepl("sql server|microsoft sql|sqlserver|mssql", senas,
            useBytes = TRUE)) {
    return(paste0(
      "((", texto, " LIKE '%[0-9],[0-9][0-9][0-9]%' AND NOT ",
      texto, " LIKE '%e%' AND NOT ", texto, " LIKE '%E%') OR ",
      texto, " LIKE '%.[0-9][0-9][0-9]%')"
    ))
  }
  "FALSE"
}

.condicion_no_ascii_inexacta_texto_dbi <- function(
    conexion, texto, texto_original = texto) {
  senas <- .senas_conexion_dbi(conexion)
  if (!grepl("sqlite", senas, useBytes = TRUE)) return("FALSE")
  sin_lower <- sub("^LOWER\\((.*)\\)$", "\\1", texto_original)
  # SQLite deja intactas las mayusculas acentuadas del latin-1, mientras que el
  # plegado de `perfilar()` las convierte en sus formas minusculas. Solo se
  # marcan esos puntos: los acentos ya minusculos no alteran la cardinalidad y
  # no deben retirar una cuenta textual reproducible.
  mayusculas_acentuadas <- c(
    192:197, 199L, 200:207, 209L, 210:214, 216L, 217:220
  )
  no_plegada <- paste0(
    "INSTR(", sin_lower, ", CHAR(", mayusculas_acentuadas, ")) > 0",
    collapse = " OR "
  )
  paste0(
    "(", no_plegada, ")"
  )
}

.faltantes_dbi_motor_texto <- function(senas) {
  grepl("sqlite|duckdb|postgres|pqconnection|sql server|microsoft sql|mysql|mariadb",
        senas, useBytes = TRUE)
}

.COTA_CARDINALIDAD_AUSENCIA_DBI <- 100000L

# Las filas que `perfilar()` lee enteras para inferir el tipo (su `muestra` por
# omision): hasta ahi, la columna reconstruida con las cuentas da su misma
# inferencia.
.MAX_FILAS_REGLA_COLUMNA_AUSENCIA_DBI <- 1e5

# Hasta cuantas filas `perfilar()`, con sus valores por omision, infiere el tipo
# sobre la tabla entera: su `muestra` y su tope de celdas repartido entre las
# columnas de la tabla. Medido: con 100.000 filas y 11 columnas la inferencia
# lee 90.909, y una columna con el 79,995 % de fechas validas se leia como
# fecha en la memoria y como texto en la columna reconstruida entera: tres
# marcas `0000-00-00` contaban 3 en la memoria y 0 en el motor (y al reves en
# el otro lado del umbral). Por encima de estas filas la memoria muestrea, y su
# muestra no se reproduce en el motor: la cuenta se declara.
.filas_regla_columna_ausencia_dbi <- function(n_columnas) {
  n_columnas <- suppressWarnings(as.numeric(n_columnas))
  if (length(n_columnas) != 1L || is.na(n_columnas) || n_columnas < 1) {
    n_columnas <- 1
  }
  min(.MAX_FILAS_REGLA_COLUMNA_AUSENCIA_DBI,
      floor(as.numeric(.MAX_CELDAS_MUESTRA) / n_columnas))
}

# Si la cuenta de los valores distintos puede no ser la de `perfilar()` porque
# la regla mira el tipo inferido de la columna. Las marcas de fecha cuentan solo
# repetidas, y la repeticion se mide con las cuentas. La guarda de la
# numeracion solo descarta centinelas que no se declararon, solo si alguno esta
# en la columna, y solo en una columna que se lee como entero o doble: la
# inferencia exige que el 80 % de los valores presentes se lea como numero, y
# si ni contando todos los que se leen se llega, no puede ser numerica.
.regla_ausencia_necesita_columna_dbi <- function(textos, pesos, deteccion,
                                                 sentinelas, convencion) {
  if (any(.centinelas_fecha_texto(textos, pesos = pesos))) return(TRUE)
  if (length(.sentinelas_numericos_declarados(sentinelas)) ||
      !any(deteccion$mascara_numerica)) {
    return(FALSE)
  }
  formas <- .recortar_borde_texto(textos)
  # Los presentes de la inferencia, que no cuenta un blanco: con mas de un 20 %
  # de celdas de solo un espacio duro la columna se daba por no numerica.
  presentes <- .presentes_para_convertir(textos)
  if (!any(presentes)) return(FALSE)
  numero <- grepl("^[+-]?[0-9]+$", formas, perl = TRUE) |
    is.finite(.leer_numeros_texto(formas, convencion))
  sum(pesos[presentes & numero]) / sum(pesos[presentes]) >= 0.8
}

.motor_faltantes_dbi <- function(senas) {
  if (grepl("sqlite", senas, useBytes = TRUE)) return("sqlite")
  if (grepl("duckdb", senas, useBytes = TRUE)) return("duckdb")
  if (grepl("postgres|pqconnection", senas, useBytes = TRUE)) {
    return("postgresql")
  }
  if (grepl("mariadb", senas, useBytes = TRUE)) return("mariadb")
  if (grepl("mysql", senas, useBytes = TRUE)) return("mysql")
  if (grepl("sql server|microsoft sql|sqlserver|mssql", senas,
            useBytes = TRUE)) return("sqlserver")
  NA_character_
}

.sql_texto_binario_faltantes_dbi <- function(expr, motor, tipo = NULL) {
  tipo_valido <- length(tipo) == 1L && !is.na(tipo) &&
    nzchar(trimws(as.character(tipo)))
  tipo_texto_directo <- tipo_valido && grepl(
    "char|text|clob|string|varchar",
    .minusculas_ascii(trimws(as.character(tipo))), useBytes = TRUE
  ) && !grepl(
    "binary|blob|bytea|raw|date|time|timestamp",
    .minusculas_ascii(trimws(as.character(tipo))), useBytes = TRUE
  )
  if (motor %in% c("sqlite", "duckdb")) {
    return(.sql_texto_igualdad_bytes_dbi(expr, motor))
  }
  expr_texto <- switch(
    motor,
    postgresql = if (tipo_texto_directo) expr else {
      paste0("CAST(", expr, " AS TEXT)")
    },
    sqlserver = if (tipo_texto_directo) expr else {
      paste0("CAST(", expr, " AS NVARCHAR(MAX))")
    },
    expr
  )
  switch(
    motor,
    postgresql = paste0("(", expr_texto, " COLLATE \"C\")"),
    mysql = paste0(
      "(CONVERT(", expr, " USING utf8mb4) COLLATE utf8mb4_bin)"
    ),
    mariadb = paste0(
      "(CONVERT(", expr, " USING utf8mb4) COLLATE utf8mb4_bin)"
    ),
    sqlserver = paste0(
      "(", expr_texto, " COLLATE Latin1_General_100_BIN2)"
    ),
    expr
  )
}

.limitar_distintos_faltantes_dbi <- function(sql, motor, limite) {
  if (identical(motor, "sqlserver")) {
    sub("^SELECT ", paste0("SELECT TOP (", as.integer(limite), ") "), sql)
  } else {
    paste0(sql, " LIMIT ", as.integer(limite))
  }
}

# Con mas escrituras declaradas que esta cota la lista no se manda en un `IN`:
# la misma que pone `medir_dbi()` a sus listas (`max_valores_in`).
.COTA_ESCRITURAS_AUSENCIA_DBI <- 500L

# Las escrituras guardadas de una columna de texto que son ausencia declarada,
# entre los valores distintos que leyo `.faltantes_dbi_texto_crudos()`, con la
# mascara de `perfilar()`: todas las formas de una cadena (` s/d `, `S/D`) y de
# un centinela (`999.0`, `9.99e2`). Solo lo declarado: lo que el paquete
# reconoce por su lista se cuenta, pero no se lee como ausente. `NULL` si no se
# leyeron enteros o no se pueden mandar al motor: un texto con bytes invalidos,
# o demasiadas.
.escrituras_de_crudos_dbi <- function(lectura, policy) {
  if (isTRUE(lectura$sin_valores)) return(character())
  crudos <- lectura$crudos
  # Los pares sin convencion son los de una lectura cortada por la cota.
  if (!is.list(crudos) || is.null(crudos$convencion)) return(NULL)
  raw <- crudos$valores[!is.na(crudos$valores)]
  escrituras <- raw[.mascara_ausencia_declarada_entrada(
    raw, policy$numericos, policy$cadenas, convencion = crudos$convencion
  )]
  .escrituras_para_el_motor_dbi(escrituras)
}

# `NULL` si no se pueden mandar: son demasiadas, o un texto tiene bytes
# invalidos.
.escrituras_para_el_motor_dbi <- function(escrituras) {
  if (length(escrituras) > .COTA_ESCRITURAS_AUSENCIA_DBI) return(NULL)
  escrituras <- enc2utf8(escrituras)
  if (!all(validUTF8(escrituras))) return(NULL)
  escrituras
}

# Lo que hace falta para reconocer en el SQL las `escrituras` de una columna:
# `condicion(ref)` compara `expresion(ref)`, la misma expresion binaria con que
# se leyeron los valores distintos, asi que la colacion no junta ni separa nada
# que la lectura no haya juntado. `NULL` si no hay lista.
.escrituras_ausencia_dbi <- function(conexion, escrituras, expresion) {
  if (is.null(escrituras)) return(NULL)
  force(expresion)
  motor <- .motor_faltantes_dbi(.senas_conexion_dbi(conexion))
  lista <- if (length(escrituras)) {
    paste0(" IN (", paste(vapply(escrituras, function(texto) {
      .citar_texto_centinela_dbi(conexion, motor, texto)
    }, character(1L), USE.NAMES = FALSE), collapse = ", "), ")")
  } else NA_character_
  # Son valores guardados: con `incluir_valores = FALSE` no se publican.
  .sumar_escrituras_motor(lista)
  list(
    n = length(escrituras),
    condicion = function(ref) {
      if (is.na(lista)) NULL else paste0(expresion(ref), lista)
    }
  )
}

# Como se escribe cada centinela declarado en la envoltura de un texto
# (`.envoltura_ausencia_declarada_dbi()`).
.formas_centinelas_texto <- function(declarados) {
  exactitud <- .exactos_sentinelas(declarados)
  formas <- .texto_identidad(as.numeric(declarados))
  formas[!is.na(exactitud$exactos)] <-
    exactitud$exactos[!is.na(exactitud$exactos)]
  unique(formas)
}

# Las escrituras corrientes de una cadena de ausencia: como se declaro, en
# minusculas, en mayusculas y con la inicial en mayuscula, sin los blancos del
# borde. `perfilar()` la reconoce escrita de cualquier otra forma, y eso lo
# comprueba `.centinelas_canonicos_dbi()`.
.formas_cadenas_texto <- function(cadenas) {
  cadenas <- .texto_analizable(as.character(cadenas))$valores
  cadenas <- trimws(cadenas[!is.na(cadenas)])
  if (!length(cadenas)) return(character())
  bajas <- .minusculas_para_comparar(cadenas)
  inicial <- paste0(.mayusculas_ascii(substr(bajas, 1L, 1L)), substring(bajas, 2L))
  unique(c(cadenas, bajas, .mayusculas_ascii(bajas), inicial))
}

# Si la forma canonica con que una regla de `aplicabilidad` reconocio los
# centinelas y las cadenas de un texto era la de todas las celdas declaradas, y
# solo la de ellas. La regla entra en el SQL antes de leer los valores; la lectura de los
# valores distintos, que viene despues, la comprueba contra la mascara de
# `perfilar()`. `NULL` si no se leyeron enteros. Una columna numerica que guarda
# tambien texto tiene sus numeros guardados como numeros, y la regla los
# compara por su valor.
.centinelas_canonicos_dbi <- function(lectura, policy) {
  if (isTRUE(lectura$sin_valores)) return(TRUE)
  crudos <- lectura$crudos
  if (!is.list(crudos) || is.null(crudos$convencion)) return(NULL)
  raw <- crudos$valores[!is.na(crudos$valores)]
  declarados <- .sentinelas_numericos_declarados(policy$numericos)
  if (!length(declarados) && !length(policy$cadenas)) return(TRUE)
  # Un texto con bytes invalidos no es ningun centinela, y `trimws()` aborta.
  reconocidas <- trimws(.texto_analizable(raw)$valores) %in% c(
    if (length(declarados)) .formas_centinelas_texto(declarados),
    .formas_cadenas_texto(policy$cadenas)
  )
  if (isTRUE(policy$texto_guardado)) {
    numero <- grepl(
      "^[+-]?([0-9]+([.][0-9]*)?|[.][0-9]+)([eE][+-]?[0-9]+)?$", raw,
      perl = TRUE, useBytes = TRUE
    )
    reconocidas[numero] <- suppressWarnings(as.numeric(raw[numero])) %in%
      as.numeric(declarados)
  }
  identical(reconocidas, .mascara_ausencia_declarada_entrada(
    raw, policy$numericos, policy$cadenas, convencion = crudos$convencion
  ))
}

# ---- Confirmar las escrituras sin leer celdas -----------------------------
#
# Con `bloque_muestra = "solo_agregados"` la corrida no saca celdas de la base:
# no hay muestra ni valores distintos que digan si un texto escribe su ausencia
# declarada de una forma que el SQL no reconoce. No hace falta saber cual: el
# motor cuenta, en el lote de agregados que ya se manda, las celdas que PODRIAN
# serlo y no reconocio. Si son cero, las formas corrientes son todas.
#
# El predicado tiene que contener todo lo que R lee como la ausencia declarada:
# que sobre una celda deja la cifra sin publicar, que falte una publica una falsa.
# Y tiene que dejar afuera lo corriente: con `"NA"` declarado, `Mariana` no puede
# callar la columna. Se apoya en lo que el pliegue y la lectura no pueden hacer.
#
# Una cadena: `.minusculas_para_comparar()` recorta los blancos del borde y baja la
# caja. Ningun caracter ASCII visible desaparece ni pasa a otro que no sea su
# minuscula, y de los que no son ASCII solo uno da uno visible (U+0130, que da
# `i`). Entonces los ASCII visibles de la celda, en minusculas, son los de la
# cadena: en el mismo orden, la misma cantidad de cada uno -de menos, solo `i`- y
# ninguno de mas.
#
# Devuelve el patron de `LIKE` (los fijos en orden; `!` escapa a `%`, `_` y a si
# mismo), los visibles distintos y cuantas veces va cada uno.
.partes_cadena_ausencia_dbi <- function(cadena) {
  plegada <- .minusculas_para_comparar(
    .texto_analizable(as.character(cadena))$valores
  )
  if (length(plegada) != 1L || is.na(plegada)) return(NULL)
  letras <- strsplit(plegada, "", fixed = TRUE)[[1L]]
  fijas <- grepl("^[ -~]$", letras, perl = TRUE) & letras != "i"
  visibles <- letras[grepl("^[!-~]$", letras, perl = TRUE)]
  escapadas <- ifelse(
    letras %in% c("%", "_", "!"), paste0("!", letras), letras
  )[fijas]
  distintas <- unique(visibles)
  list(
    patron = paste0("%", paste0(escapadas, rep("%", length(escapadas)),
                                collapse = "")),
    visibles = distintas, veces = tabulate(match(visibles, distintas)),
    opcional = distintas == "i"
  )
}

# Las formas decimales exactas de un centinela que un texto puede escribir: la de
# hasta quince cifras que se lee como ese doble, y la de su valor exacto (o la de
# un `integer64`). Es lo que acepta `.identidades_sentinelas_texto()`. Cada una
# con sus cifras sin ceros al borde (`cifras`) y su valor absoluto sin ceros
# adelante (`entera`, y `decimal` con su fraccion).
.formas_numero_centinela_dbi <- function(declarados) {
  exactos <- .exactos_sentinelas(declarados)$exactos
  formas <- list()
  for (k in seq_along(declarados)) {
    valor <- as.numeric(declarados[[k]])
    corta <- sprintf("%.15g", valor)
    piezas <- list(
      if (!is.na(exactos[[k]])) .piezas_decimal_texto(exactos[[k]]) else
        .piezas_decimal_doble(valor),
      if (identical(as.numeric(corta), valor)) .piezas_decimal_texto(corta)
    )
    for (pieza in piezas) {
      if (is.null(pieza)) next
      escala <- as.integer(pieza$escala)
      digitos <- paste0(pieza$digitos, strrep("0", max(0L, -escala)))
      escala <- max(0L, escala)
      digitos <- paste0(strrep("0", max(0L, escala - nchar(digitos))), digitos)
      corte <- nchar(digitos) - escala
      entera <- sub("^0+", "", substr(digitos, 1L, corte))
      fraccion <- sub("0+$", "", substring(digitos, corte + 1L))
      formas[[length(formas) + 1L]] <- list(
        negativo = valor < 0, entera = if (nzchar(fraccion)) NA else entera,
        decimal = paste0(entera, if (nzchar(fraccion)) paste0(".", fraccion)),
        cifras = gsub("^0+|0+$", "", paste0(entera, fraccion))
      )
    }
  }
  unique(formas)
}

# Lo poco que el predicado de abajo necesita de cada motor, sobre el texto leido
# caracter por caracter -sin la intercalacion de la columna, que puede igualar
# mayusculas y acentos- y en minusculas:
#
#   - `texto`. `lower()` de DuckDB, MySQL y MariaDB baja el signo Kelvin (U+212A) a
#     una `k`, y R no: sale antes, como cualquier caracter que no es ASCII. Un
#     `varchar` de SQL Server se compara como `nvarchar`, que es como se lee;
#   - `largo`, en caracteres. `LEN()` de SQL Server no cuenta los espacios del
#     final, y `DATALENGTH()` si;
#   - `tiene`: si hay un caracter de `clase`, una expresion entre corchetes o varias
#     seguidas, que todas las sintaxis leen igual;
#   - `como`: `LIKE` con `!` de escape. En SQL Server un `[` abre una clase;
#   - `sin_ceros`, a un lado. SQL Server no recorta otra cosa que espacios: los
#     ceros pasan por uno;
#   - `cortado`: si guarda un byte nulo. Algun controlador entrega el texto hasta
#     ahi, y lo que sigue no dice nada de lo que se leyo.
.primitivas_texto_dbi <- function(conexion, motor, ref) {
  cita <- function(x) as.character(.citar_texto_dbi(conexion, x))
  binario <- function(x) .sql_texto_binario_faltantes_dbi(x, motor)
  es_mysql <- motor %in% c("mysql", "mariadb")
  texto <- switch(
    motor,
    duckdb = paste0("lower(replace(CAST(", ref, " AS VARCHAR), chr(8490), ''))"),
    sqlite = paste0("lower(CAST(", ref, " AS TEXT))"),
    postgresql = paste0("lower(CAST(", ref, " AS TEXT) COLLATE \"C\")"),
    mysql = ,
    mariadb = paste0(
      "LOWER(REPLACE(", binario(ref), ", CONVERT(0xE284AA USING utf8mb4), ''))"
    ),
    sqlserver = paste0("LOWER(", binario(ref), ")")
  )
  if (is.null(texto)) return(NULL)
  recorta <- function(funcion) function(x) {
    if (motor == "sqlserver") {
      paste0("REPLACE(", funcion, "(REPLACE(", x, ", '0', ' ')), ' ', '0')")
    } else if (es_mysql) {
      paste0("TRIM(", if (funcion == "LTRIM") "LEADING" else "TRAILING",
             " '0' FROM ", x, ")")
    } else paste0(.minusculas_ascii(funcion), "(", x, ", '0')")
  }
  list(
    texto = texto, cita = cita,
    largo = function(x) {
      if (motor == "sqlserver") paste0("(DATALENGTH(", x, ") / 2)") else
        if (es_mysql) paste0("CHAR_LENGTH(", x, ")") else
          paste0("length(", x, ")")
    },
    tiene = function(x, clase) switch(
      motor,
      duckdb = paste0("regexp_matches(", x, ", '", clase, "')"),
      sqlite = paste0(x, " GLOB '*", clase, "*'"),
      postgresql = paste0(x, " ~ '", clase, "'"),
      sqlserver = paste0(x, " LIKE '%", clase, "%'"),
      paste0(x, " REGEXP '", clase, "'")
    ),
    como = function(x, patron) {
      if (motor == "sqlserver") patron <- gsub("[", "![", patron, fixed = TRUE)
      paste0(x, " LIKE ", cita(patron), " ESCAPE '!'")
    },
    sin = function(x, caracteres) {
      for (caracter in caracteres) {
        x <- paste0("replace(", x, ", ", cita(caracter), ", '')")
      }
      x
    },
    recortado = function(x) paste0("LTRIM(RTRIM(", x, "))"),
    sin_ceros_adelante = recorta("LTRIM"), sin_ceros_atras = recorta("RTRIM"),
    # PostgreSQL no lo guarda, y DuckDB no lo entrega.
    cortado = if (motor == "sqlite") paste0(
      "instr(CAST(", ref, " AS BLOB), x'00') > 0"
    ) else if (es_mysql) paste0(
      "LOCATE(CHAR(0 USING utf8mb4), ", binario(ref), ") > 0"
    ) else if (motor == "sqlserver") paste0(
      "CHARINDEX(NCHAR(0), ", binario(ref), ") > 0"
    )
  )
}

# La condicion "puede ser una de estas declaradas" sobre la columna guardada
# `ref`, o `NULL` en un motor donde no se escribe.
#
# Un numero: un texto que R lee como el centinela solo tiene cifras, signo, coma,
# punto y exponente (`.piezas_decimal_texto()`), con blancos al borde, y sus cifras
# significativas son las del centinela. Escrito con cifras y signo solos, su valor
# no depende de nada: es igual o no es. Con un separador se lee como decimal, o
# como miles si agrupa de a tres, segun la columna: cuentan las dos lecturas. Con
# exponente, o con un caracter que no es ASCII imprimible -un espacio duro, una
# tabulacion-, alcanza con que tenga las cifras seguidas.
.candidata_ausencia_dbi <- function(conexion, ref, cadenas, declarados) {
  motor <- .motor_faltantes_dbi(.senas_conexion_dbi(conexion))
  m <- if (!is.na(motor)) .primitivas_texto_dbi(conexion, motor, ref)
  if (is.null(m)) return(NULL)
  texto <- m$texto
  de_cadena <- function(cadena) {
    partes <- .partes_cadena_ausencia_dbi(cadena)
    if (is.null(partes)) return("1 = 1")
    paste0("(", paste(c(
      m$como(texto, partes$patron),
      sprintf(
        "%s - %s %s %d", m$largo(texto),
        vapply(partes$visibles, function(v) m$largo(m$sin(texto, v)),
               character(1L)),
        ifelse(partes$opcional, "<=", "="), partes$veces
      )[seq_along(partes$visibles)],
      paste("NOT", m$tiene(m$sin(texto, partes$visibles), "[!-~]"))
    ), collapse = " AND "), ")")
  }
  partes <- vapply(unique(as.character(cadenas)), de_cadena, character(1L),
                   USE.NAMES = FALSE)
  if (length(declarados)) {
    partes <- c(partes, if (!all(is.finite(as.numeric(declarados)))) "1 = 1" else {
      recortado <- m$recortado(texto)
      # Un signo va solo adelante: sacarlos todos no pierde ninguna escritura.
      sin_signo <- m$sin(recortado, c("+", "-"))
      cifras <- m$sin(sin_signo, c(".", ","))
      con_punto <- m$sin_ceros_atras(m$sin_ceros_adelante(
        paste0("replace(", sin_signo, ", ',', '.')")
      ))
      raro <- paste0("(", m$tiene(texto, "[^ -~]"), " OR ", m$tiene(texto, "[e]"),
                     ")")
      de_forma <- function(forma) {
        signo <- if (forma$decimal == "") NULL else if (forma$negativo) {
          m$como(texto, "%-%")
        } else paste0("NOT ", m$como(recortado, "-%"))
        entera <- if (!is.na(forma$entera)) m$cita(forma$entera)
        llana <- if (length(entera)) paste0(
          m$sin_ceros_adelante(sin_signo), " = ", entera
        )
        decimal <- paste0(
          "(", m$tiene(texto, "[.,]"), " AND ", con_punto, " IN (",
          m$cita(forma$decimal), if (length(entera)) {
            paste0(", ", m$cita(paste0(forma$decimal, ".")))
          }, "))"
        )
        miles <- paste0(
          "(", m$tiene(texto, "[.,][0-9][0-9][0-9]"), " AND (",
          if (length(entera)) paste0(cifras, " = ", entera, " OR "),
          "(", m$como(texto, "%.%"), " AND ", m$como(texto, "%,%"), " AND ",
          m$sin_ceros_atras(m$sin_ceros_adelante(cifras)), " = ",
          m$cita(forma$cifras), ")))"
        )
        paste0("(", paste(c(signo, paste0(
          "((", raro, " AND ", m$como(m$sin(texto, c(".", ",")),
                                      paste0("%", forma$cifras, "%")),
          ") OR (NOT ", raro, " AND (",
          paste(c(llana, decimal, miles), collapse = " OR "), ")))"
        )), collapse = " AND "), ")")
      }
      paste0(
        "(", m$tiene(texto, "[0-9]"), " AND NOT ",
        m$tiene(texto, "[!-*/:-df-~]"), " AND (", paste(vapply(
          .formas_numero_centinela_dbi(declarados), de_forma, character(1L)
        ), collapse = " OR "), "))"
      )
    })
  }
  if (length(partes)) paste(c(partes, m$cortado), collapse = " OR ")
}

# Las cuentas de celdas dudosas (`n_dudosas`) de los textos `columnas`: lo que
# puede ser su ausencia declarada y las formas corrientes no reconocen. Una que
# no se puede escribir no esta, y queda sin confirmar.
.dudosas_ausencia_dbi <- function(conexion, campos, columnas, lectura,
                                  tipos_declarados, tipos_motor,
                                  sentinelas_numericos, cadenas_ausencia) {
  columnas <- intersect(campos, unlist(columnas, use.names = FALSE))
  if (!length(columnas)) return(list())
  reconocidas <- .envolturas_ausencia_declarada_columnas_dbi(
    conexion, columnas, campos, lectura, tipos_declarados, tipos_motor,
    sentinelas_numericos, cadenas_ausencia
  )$condiciones_canonicas
  salida <- list()
  for (campo in intersect(columnas, names(reconocidas))) {
    ref <- .citar_identificador_dbi(conexion, campo)
    candidata <- .candidata_ausencia_dbi(
      conexion, ref, .cadenas_de_columna(cadenas_ausencia, campo),
      .sentinelas_numericos_declarados(
        .sentinelas_de_columna(sentinelas_numericos, campo)
      )
    )
    if (is.null(candidata)) next
    salida[[campo]] <- .suma_condicion_faltantes_dbi(paste0(
      "(", candidata, ") AND NOT (", reconocidas[[campo]](ref), ")"
    ), .senas_conexion_dbi(conexion))
  }
  salida
}

# `canonicos` con los textos que confirmo esa cuenta: `TRUE` si es cero,
# `"dudosas"` si no.
.canonicos_contados_dbi <- function(canonicos, agregados, columnas) {
  for (campo in columnas) {
    cuenta <- agregados$extras[[campo]][["n_dudosas"]]
    if (!is.list(cuenta) || !isTRUE(cuenta$ok)) next
    n <- suppressWarnings(as.numeric(.numero_dbi(cuenta$valor)))
    # `SUM()` sobre cero filas es `NULL`.
    canonicos[[campo]] <- if (length(n) != 1L || is.na(n) || n == 0) TRUE else
      "dudosas"
  }
  canonicos
}

.CAUSA_ESCRITURAS_DUDOSAS_DBI <- paste(
  "tiene ausencia declarada en un texto y guarda celdas que podr\u00edan ser esa",
  "ausencia escrita de otra forma, y sin leer celdas no se sabe"
)

# Lo que se dice de una regla que lee un texto cuyos valores la corrida no leyo
# enteros, y de una que si: en ese texto la ausencia esta escrita de otra forma.
.CAUSA_ESCRITURAS_SIN_LEER_DBI <- paste(
  "tiene ausencia declarada en un texto, y la corrida no ley\u00f3 enteros sus",
  "valores para saber si est\u00e1 escrita de otra forma"
)
.CAUSA_ESCRITURA_AJENA_DBI <- paste(
  "guarda una ausencia declarada escrita de una forma que el SQL no reconoce"
)
.motivo_regla_lee_dbi <- function(leida, causa) {
  paste0("la regla lee `", leida, "`, que ", causa)
}

# Las reglas que leyeron un texto con la forma canonica de sus centinelas,
# comprobadas con `canonicos` (`.centinelas_canonicos_dbi()`, por columna
# leida). La que no se confirma deja a su columna sin universo: sus cifras
# salen de `perfil_muestra` si lee la tabla entera, o no se publican
# (`.completar_desde_perfil_dbi()`).
.reglas_comprobadas_dbi <- function(ausencia, canonicos) {
  for (campo in names(ausencia$por_comprobar)) {
    leidas <- ausencia$por_comprobar[[campo]]
    fallan <- leidas[!vapply(leidas, function(nombre) {
      isTRUE(canonicos[[nombre]])
    }, logical(1L))]
    if (!length(fallan)) next
    motivo <- .motivo_regla_lee_dbi(
      fallan[[1L]], if (isFALSE(canonicos[[fallan[[1L]]]])) {
        .CAUSA_ESCRITURA_AJENA_DBI
      } else if (identical(canonicos[[fallan[[1L]]]], "dudosas")) {
        .CAUSA_ESCRITURAS_DUDOSAS_DBI
      } else .CAUSA_ESCRITURAS_SIN_LEER_DBI
    )
    ausencia$aplicadas <- setdiff(ausencia$aplicadas, campo)
    ausencia$sin_universo <- union(ausencia$sin_universo, campo)
    ausencia$sin_aplicar[nrow(ausencia$sin_aplicar) + 1L, ] <- list(
      "aplicabilidad", campo, motivo
    )
  }
  ausencia
}

# La expresion binaria de `.faltantes_dbi_texto_crudos()` para cualquier
# referencia a la columna (`lupa_orden.k`). `leida` es la columna como la lee el
# resumen: si no es su identificador (un `char(n)` de PostgreSQL se lee sin el
# relleno), solo se puede escribir como se leyo, sin calificar.
.expresion_crudos_dbi <- function(conexion, campo, leida, policy) {
  motor <- .motor_faltantes_dbi(.senas_conexion_dbi(conexion))
  cita <- .citar_identificador_dbi(conexion, campo)
  directa <- isTRUE(policy$texto_guardado) ||
    identical(as.character(leida), as.character(cita))
  force(policy)
  function(ref) {
    base <- if (isTRUE(policy$texto_guardado)) {
      .expresion_texto_guardado_dbi(ref)
    } else if (directa) ref else leida
    .sql_texto_binario_faltantes_dbi(base, motor, tipo = policy$tipo_motor)
  }
}

.plegar_distintos_faltantes_dbi <- function(datos, policy, universo,
                                            sql, motor, cota) {
  vacio <- list(
    exacta = FALSE, parcial = FALSE, n = NA_real_, universo = universo,
    motivo = "No se pudo plegar en R la lista de valores crudos devuelta por el motor."
  )
  if (!is.data.frame(datos) || !nrow(datos) || ncol(datos) < 2L) {
    if (is.data.frame(datos) && !nrow(datos)) {
      vacio$motivo <- paste0(
        "La tabla no contiene filas sobre las que decidir la guarda de ",
        "faltantes disfrazados."
      )
    }
    return(list(
      ok = isTRUE(vacio$exacta), decision = vacio, sql = sql,
      sin_valores = is.data.frame(datos) && !nrow(datos),
      metadatos = list(n_distintos_crudos = 0L, cota = cota, motor = motor)
    ))
  }
  raw_todos <- as.character(datos[[1L]])
  pesos_todos <- suppressWarnings(as.numeric(datos[[2L]]))
  presentes <- !is.na(raw_todos)
  if (!any(presentes)) {
    vacio$motivo <- paste0(
      "La tabla no contiene filas sobre las que decidir la guarda de ",
      "faltantes disfrazados."
    )
    return(list(
      ok = FALSE, decision = vacio, sql = sql, sin_valores = TRUE,
      metadatos = list(n_distintos_crudos = 0L, cota = cota, motor = motor)
    ))
  }
  raw <- raw_todos[presentes]
  pesos <- pesos_todos[presentes]
  if (length(raw) > cota || length(raw_todos) > cota + 1L) {
    decision <- vacio
    decision$motivo <- .motivo_cota_crudos_dbi(cota)
    return(list(
      ok = FALSE, decision = decision, sql = sql,
      # Los pares leidos alcanzan para reconocer evidencia de numero y
      # declarar el estado con el motivo de la cota, sin otra consulta.
      crudos = list(valores = raw_todos, cuentas = pesos_todos),
      metadatos = list(
        n_distintos_crudos = length(raw), cota = cota, motor = motor
      )
    ))
  }
  if (anyNA(pesos_todos) || any(!is.finite(pesos_todos))) {
    return(list(
      ok = FALSE, decision = vacio, sql = sql,
      metadatos = list(
        n_distintos_crudos = length(raw), cota = cota, motor = motor
      )
    ))
  }
  # Cada valor distinto se decide con el detector de `perfilar()`, no con una
  # copia suya: la lista incorporada con su guarda de abreviaturas, las cadenas
  # declaradas para la columna y los centinelas numericos escritos como texto.
  # Una copia de la rama textual buscaba lo declarado en un campo que la
  # politica no tenia y contaba cero en toda columna con `cadenas_ausencia`.
  # La cuenta del grupo es el peso del valor.
  #
  # La convencion decimal que lee esos centinelas es la de la columna entera,
  # como en el perfil: el umbral de valores que empiezan como numero se mide en
  # filas, asi que se pondera con las mismas cuentas.
  textos <- .texto_analizable(raw)$valores
  convencion <- .analizar_numeros_texto_directo(
    textos, pesos = pesos
  )$convencion
  deteccion <- .detectar_faltantes_disfrazados(
    raw, sentinelas_numericos = policy$numericos,
    cadenas_ausencia = policy$cadenas, convencion = convencion
  )
  cuenta <- sum(pesos[deteccion$mascara])
  con_vecinos <- NULL
  # Dos partes de la regla las decide `perfilar()` con la inferencia de tipo
  # de la columna, que cuenta filas: las marcas de fecha en texto (`00-00-00`)
  # solo valen en una columna que se lee como fecha, y la guarda de la
  # numeracion descarta centinelas de la lista por omision solo en una columna
  # que se lee como numero. Donde alguna puede cambiar la cuenta, la columna se
  # reconstruye con las cuentas y se decide con la funcion de la memoria; con
  # mas filas de las que la inferencia lee enteras, no se reproduce y se
  # declara. Medido antes de esto: MySQL, MariaDB y SQL Server publicaban una
  # cifra distinta de la memoria donde antes declaraban.
  if (.regla_ausencia_necesita_columna_dbi(
    textos, pesos, deteccion, policy$numericos, convencion
  )) {
    filas <- sum(pesos_todos)
    limite <- .filas_regla_columna_ausencia_dbi(policy$columnas_tabla)
    if (filas > limite) {
      decision <- vacio
      decision$motivo <- paste0(
        "La columna tiene marcas de fecha o centinelas que la guarda de la ",
        "numeracion puede descartar: `perfilar()` los decide con la ",
        "inferencia de tipo de la columna, que hace sobre la tabla entera ",
        "hasta ", format(limite, scientific = FALSE), " filas con ",
        format(policy$columnas_tabla %||% 1L, scientific = FALSE),
        " columnas (`muestra` y `max_celdas_muestra` de `perfilar()`) y ",
        "sobre una muestra por encima; esta tiene ",
        format(filas, scientific = FALSE),
        ". No se publica una cifra de faltantes disfrazados."
      )
      return(list(
        ok = FALSE, decision = decision, sql = sql,
        # El `GROUP BY` ya devolvio todos los pares (valor, cuenta): la regla
        # de ausencia no se pudo reproducir entera, pero las magnitudes de un
        # texto numerico si pueden decidir con ellos. Se adjuntan para que la
        # evidencia se use sin otra consulta.
        crudos = list(valores = raw_todos, cuentas = pesos_todos,
                      convencion = convencion),
        metadatos = list(
          n_distintos_crudos = length(raw), cota = cota, motor = motor
        )
      ))
    }
    columna <- rep(raw_todos, pesos_todos)
    en_memoria <- .contexto_casi_clave(
      columna,
      politica = list(sentinelas = policy$numericos, cadenas = policy$cadenas)
    )
    cuenta <- sum(en_memoria$disfrazados)
    con_vecinos <- en_memoria$con_vecinos
  }
  decision <- list(
    exacta = TRUE, parcial = FALSE, n = cuenta, universo = universo,
    motivo = NA_character_, sql = sql, con_vecinos = con_vecinos
  )
  list(
    ok = TRUE, decision = decision, sql = sql,
    # Los pares (valor, cuenta) quedan disponibles para reconstruir la columna
    # sin otra consulta: el resumen SQL los usa para decidir las magnitudes de
    # un texto numerico con la misma maquinaria de la memoria.
    crudos = list(valores = raw_todos, cuentas = pesos_todos,
                  convencion = convencion),
    metadatos = list(
      n_distintos_crudos = length(raw), cota = cota, motor = motor,
      n_faltantes_r = cuenta
    )
  )
}

.motivo_cota_crudos_dbi <- function(cota) paste0(
  "La cardinalidad de valores crudos supera la cota de ", cota,
  "; no se publica una cifra de faltantes disfrazados."
)

# Los distintos que el resumen ya conto de cada columna, exactos, con la consulta que
# los conto: los usa `.lista_sobre_la_cota_dbi()`.
.distintos_sabidos_dbi <- function(resumen) {
  sql <- resumen$sql
  columnas <- resumen$columnas
  if (!is.data.frame(sql) || !"n_distintos" %in% names(columnas)) return(list())
  filas <- which(as.character(sql$metrica) == "n_distintos" &
                   as.character(sql$estado) %in% c("calculado", "garantizado"))
  i <- .indice_nombre(as.character(sql$columna[filas]), as.character(columnas$columna))
  stats::setNames(lapply(seq_along(filas), function(k) list(
    n = .numero_dbi(columnas$n_distintos[[i[[k]]]]),
    sql = as.character(sql$sql[[filas[[k]]]])
  )), as.character(sql$columna[filas]))
}

# Lo que devuelve `.faltantes_dbi_texto_crudos()` de una columna con mas valores que la
# cota, sin pedirlos: si el resumen ya conto mas distintos que esos, la lista vendria
# cortada y no se usaria. Con cadenas declaradas si se usa, y se pide. `NULL` si hay que
# pedirla. El motor cuenta los distintos con la comparacion de la columna, que junta lo
# mismo o mas que la de la lista; en MySQL y MariaDB no siempre -la de la lista no mira
# los espacios del final, y la de una columna puede mirarlos-, y ahi se pide.
.lista_sobre_la_cota_dbi <- function(sabidos, policy, motor, universo) {
  cota <- .COTA_CARDINALIDAD_AUSENCIA_DBI
  if (!is.list(sabidos) || !isTRUE(sabidos$n > cota) || length(policy$cadenas) ||
      isTRUE(policy$texto_guardado) || isTRUE(policy$parte_de_la_columna) ||
      !identical(universo, "tabla_completa") ||
      !motor %in% c("postgresql", "sqlserver", "duckdb", "sqlite")) {
    return(NULL)
  }
  list(
    ok = FALSE, sql = sabidos$sql,
    decision = list(
      exacta = FALSE, parcial = FALSE, n = NA_real_, universo = universo,
      motivo = .motivo_cota_crudos_dbi(cota)
    ),
    crudos = list(valores = character(), cuentas = numeric()),
    metadatos = list(n_distintos_crudos = cota + 1L, cota = cota, motor = motor)
  )
}

.faltantes_dbi_texto_crudos <- function(conexion, tabla_sql, columna_sql,
                                        policy, presupuesto, etapa,
                                        universo, alias, pocos = FALSE) {
  senas <- .senas_conexion_dbi(conexion)
  motor <- .motor_faltantes_dbi(senas)
  if (is.na(motor)) {
    return(list(
      ok = FALSE, decision = list(
        exacta = FALSE, parcial = FALSE, n = NA_real_, universo = universo,
        motivo = "El motor no tiene una comparacion binaria textual disponible."
      ), sql = NA_character_, metadatos = list()
    ))
  }
  binaria <- .sql_texto_binario_faltantes_dbi(
    columna_sql, motor, tipo = policy$tipo_motor
  )
  raw_alias <- alias("lupa_fd_raw")
  peso_alias <- alias("lupa_fd_n")
  cota <- .COTA_CARDINALIDAD_AUSENCIA_DBI
  # El grupo del NULL viaja con los demas: su cuenta completa las filas de la
  # columna, que deciden si la regla entera se puede reproducir en R (ver
  # `.plegar_distintos_faltantes_dbi()`). Por eso el limite deja lugar para el
  # NULL ademas de la cota y un valor de mas.
  #
  # `pocos`: ya se sabe que los distintos entran en la cota. Si no, y el servidor los
  # juntaria en memoria, se agrupa la columna ya ordenada: ahi no arma el resumen.
  fuente <- tabla_sql
  if (!isTRUE(pocos) && .agrupa_en_memoria_dbi(conexion)) {
    fuente <- paste0(
      "(SELECT ", binaria, " AS ", raw_alias, " FROM ", tabla_sql, " ORDER BY 1) ",
      alias("lupa_fd_orden")
    )
    binaria <- raw_alias
  }
  sql <- paste0(
    "SELECT ", binaria, " AS ", raw_alias, ", COUNT(*) AS ", peso_alias,
    " FROM ", fuente, " GROUP BY ", binaria
  )
  # Con `cadenas_ausencia` declaradas para la columna, los pares tambien
  # deciden las magnitudes de un texto numerico
  # (`.magnitudes_texto_numerico_dbi()`). Si la columna tiene mas valores
  # distintos que la cota, sin un orden el motor devuelve los que le quedan a
  # mano -los primeros por bytes en SQLite, MariaDB y MySQL, otros en los
  # demas- y la decision cambiaba de sentido segun el motor. Ordenados por
  # cuenta (y por el valor, para desempatar) son los mas frecuentes, el mismo
  # subconjunto en todos. El `NULL` va primero: cada motor lo ordena en otro
  # lugar entre los empates, y quedaba adentro o afuera segun el motor. Se lo
  # reconoce con un agregado -el grupo del `NULL` es el unico sin valores que
  # contar-: MySQL, con `only_full_group_by`, rechaza una columna sin agregar
  # en el `ORDER BY` aunque sea la del `GROUP BY` dentro de una expresion. Sin
  # cadenas declaradas la consulta no cambia.
  if (length(policy$cadenas)) {
    sql <- paste0(
      sql, " ORDER BY CASE WHEN COUNT(", binaria, ") = 0 THEN 0 ELSE 1 END, ",
      peso_alias, " DESC, ", raw_alias
    )
  }
  sql_limitado <- .limitar_distintos_faltantes_dbi(sql, motor, cota + 2L)
  consulta <- .consultar_dbi(
    conexion, sql_limitado, presupuesto, etapa = etapa
  )
  if (!isTRUE(consulta$ok)) {
    decision <- list(
      exacta = FALSE, parcial = FALSE, n = NA_real_, universo = universo,
      motivo = consulta$motivo %||% "La consulta de valores crudos fallo."
    )
    return(list(
      ok = FALSE, decision = decision, sql = sql_limitado,
      metadatos = list(motor = motor, cota = cota), medicion = consulta
    ))
  }
  salida <- .plegar_distintos_faltantes_dbi(
    consulta$datos, policy, universo, sql_limitado, motor, cota
  )
  salida$metadatos$consulta_id <- consulta$consulta_id %||% NA_integer_
  # La medicion de la consulta -su id, su etapa, su duracion, las filas y los
  # bytes que devolvio- viaja con la cuenta, como la de cualquier otra metrica:
  # la fila de `resumen_tabla$sql` la publica. Los valores ya se plegaron.
  consulta$datos <- NULL
  salida$medicion <- consulta
  salida
}

# Una fila de `resumen_tabla$sql` para una magnitud de una columna de texto
# numerico. Se arma con el mismo registro que las magnitudes de una columna
# numerica: la sentencia y la medicion de la consulta de crudos que la respalda,
# y los metadatos de alcance, que son los que clasifican el estado bajo
# `muestra_motor` (`estimado` u `observado_muestra`). El `metodo` queda
# `texto_numerico` y la ayuda lo documenta.
.fila_magnitud_texto_dbi <- function(resultado, campo, metrica, estado, motivo,
                                     metadatos, base) {
  nuevo <- .registro_sql_dbi(
    campo, metrica, estado, motivo,
    sql = if (is.list(base) && length(base$sql)) base$sql else NA_character_,
    metadatos = metadatos,
    medicion = if (is.list(base)) base$total else NULL
  )
  sql <- resultado$sql
  if (!is.data.frame(sql) || !nrow(sql)) {
    resultado$sql <- nuevo
    return(resultado)
  }
  filas <- as.character(sql$columna) == campo &
    as.character(sql$metrica) == metrica
  if (!any(filas)) {
    # La fila puede faltar si el resumen no la creo; se agrega con las mismas
    # columnas que la tabla, sin cambiar el esquema de `sql`.
    columnas <- union(names(sql), names(nuevo))
    for (nombre in setdiff(columnas, names(sql))) sql[[nombre]] <- NA
    for (nombre in setdiff(columnas, names(nuevo))) nuevo[[nombre]] <- NA
    resultado$sql <- rbind(sql[columnas], nuevo[columnas])
    return(resultado)
  }
  for (nombre in intersect(names(sql), names(nuevo))) {
    sql[filas, nombre] <- nuevo[[nombre]][1L]
  }
  faltan <- setdiff(names(nuevo), names(sql))
  for (nombre in faltan) {
    sql[[nombre]] <- NA
    sql[filas, nombre] <- nuevo[[nombre]][1L]
  }
  resultado$sql <- sql
  resultado
}

# Deja una magnitud de texto en el estado pedido, sin tocar las demas.
.estado_magnitud_texto_dbi <- function(resultado, campo, metrica, estado,
                                       motivo, metadatos, base,
                                       n_resumidos = NA_real_,
                                       es_muestreado = FALSE,
                                       n_total = NA_real_) {
  resultado <- .fila_magnitud_texto_dbi(
    resultado, campo, metrica, estado, motivo, metadatos, base
  )
  sql <- resultado$sql
  if (is.data.frame(sql) && nrow(sql)) {
    filas <- as.character(sql$columna) == campo &
      as.character(sql$metrica) == metrica
    decidido <- .estado_por_cuenta_dbi(
      sql, filas, metrica, n_resumidos, es_muestreado, n_total
    )
    if (!is.null(decidido)) resultado$sql <- decidido
  }
  resultado
}

# ---------------------------------------------------------------------------
# Texto numerico por encima del limite de filas: la decision de tipo y las
# magnitudes salen de los pares (valor, cuenta) que ya leyo la consulta de
# crudos, sin reconstruir la columna.
#
# Tres reglas fijas:
# - El tipo lo decide la cadena de la inferencia de `perfilar()`
#   (`.inferir_tipo_interno()`, con la convencion decimal de la columna
#   entera, como `.perfilar_columna()`) sobre una muestra uniforme de filas sin
#   reposicion, del tamano con que `perfilar()` infiere. No hay umbrales
#   propios: las clases de cada valor son las de `.formas_inferencia_tipo()`.
# - Solo se publica lo que no depende de que filas caen en la muestra: con las
#   cuentas se calcula, condicion por condicion de la inferencia, si su
#   resultado queda lejos del umbral para ese tamano de muestra. Si alguna
#   combinacion posible cambia el tipo, se declara `no_disponible`.
# - Cada valor distinto se lee con las funciones de la memoria
#   (`.valores_cuantitativos()`, con la guarda de precision) y se agrega como
#   `.resumen_cuantitativo()`: la media y el desvio son el doble mas cercano de
#   los exactos (`.momentos_ponderados_bloques()`) y la mediana promedia las dos
#   centrales con `mean()`, como `median()`.

# La probabilidad que se toma por despreciable, la de la cola de una normal a
# cinco desvios (`pnorm(-5)`): una condicion queda decidida si la otra
# direccion tiene probabilidad menor, y un valor que aparece en `k` filas cae
# seguro en la muestra si la de que no caiga ninguna es menor.
.PROBABILIDAD_DECISION_TIPO_DBI <- 2.866515718791939e-07

# `tamano` posiciones distintas entre 1 y `total`, uniformes y sin reposicion,
# las mismas en cada corrida: salen del hash de `.hash_lsh()`, que no usa el
# generador de numeros aleatorios de R ni su estado. Se descartan las
# repetidas y se completa hasta `tamano`, que es una muestra uniforme de
# posiciones; si la muestra pasa de la mitad, se sortean las que quedan
# afuera. Nunca materializa `seq_len(total)` salvo en ese caso, donde `total`
# es a lo sumo el doble de `tamano`.
.posiciones_uniformes_dbi <- function(total, tamano) {
  total <- as.numeric(total)
  tamano <- as.numeric(tamano)
  if (!isTRUE(total >= 1) || !isTRUE(tamano >= 1)) return(numeric())
  if (tamano >= total) return(as.numeric(seq_len(total)))
  if (tamano > total / 2) {
    fuera <- .posiciones_uniformes_dbi(total, total - tamano)
    return(setdiff(as.numeric(seq_len(total)), fuera))
  }
  elegidas <- numeric()
  siguiente <- 1
  while (length(elegidas) < tamano) {
    lote <- ceiling((tamano - length(elegidas)) * 1.1) + 16
    ids <- seq.int(siguiente, length.out = lote)
    siguiente <- siguiente + lote
    # Los 32 bits altos no pueden ser un solo hash: cada hash es una
    # permutacion de los ids, y con 2^33 posiciones la muestra nunca tomaba
    # dos del mismo bloque de dos. La suma de dos hashes ya no lo es.
    alto <- (.hash_lsh(ids, 1009L) + .hash_lsh(ids, 3001L)) %% 2^32
    bajo <- .hash_lsh(ids, 2003L)
    u <- (alto * 2^21 + floor(bajo / 2^11)) / 2^53
    elegidas <- unique(c(elegidas, floor(u * total) + 1))
  }
  elegidas[seq_len(tamano)]
}

# Los pares en un orden que no depende del motor -por los bytes del valor, el
# `NULL` al final- y el texto que analiza la memoria (`.texto_analizable()`):
# un byte que no es UTF-8 valido queda fuera del analisis, como en
# `perfilar()`, y no llega a `trimws()`.
.pares_texto_canonicos_dbi <- function(valores, cuentas) {
  orden <- .orden_por_bytes(valores)
  valores <- valores[orden]
  cuentas <- as.numeric(cuentas[orden])
  list(
    valores = valores, cuentas = cuentas,
    analizables = .texto_analizable(valores)$valores
  )
}

# La convencion decimal de la columna entera, ponderada por las filas, con la
# misma funcion que la regla de ausencia (`.plegar_distintos_faltantes_dbi()`).
.convencion_pares_texto_dbi <- function(pares) {
  presentes <- !is.na(pares$analizables)
  if (!any(presentes)) return("")
  convencion <- tryCatch(
    .analizar_numeros_texto_directo(
      pares$analizables[presentes], pesos = pares$cuentas[presentes]
    )$convencion,
    error = function(e) ""
  )
  if (length(convencion) != 1L || is.na(convencion)) "" else convencion
}

# Una muestra uniforme de filas de la columna, sin reconstruirla: el par en el
# que cae cada posicion sorteada.
.muestra_pares_texto_dbi <- function(cuentas, tamano) {
  posiciones <- .posiciones_uniformes_dbi(sum(cuentas), tamano)
  findInterval(posiciones, c(0, cumsum(cuentas)), left.open = TRUE)
}

# Las formas que mira la inferencia -el texto analizable recortado, sin
# ausentes ni blancos- con las filas de cada una en la columna entera, y la
# forma de cada par (`NA` para el `NULL` y los blancos). El blanco es el de la
# inferencia (`.presentes_para_convertir()`): con el de ASCII, una celda de solo
# un espacio duro bajaba aca la proporcion de numeros y en la memoria no.
.formas_pares_texto_dbi <- function(analizables, cuentas) {
  texto <- .recortar_borde_texto(analizables)
  presentes <- .presentes_para_convertir(analizables)
  indice <- rep(NA_integer_, length(texto))
  if (!any(presentes)) {
    return(list(formas = character(), pesos = numeric(), indice = indice))
  }
  formas <- unique(texto[presentes])
  indice[presentes] <- match(texto[presentes], formas)
  pesos <- as.numeric(rowsum(
    cuentas[presentes], indice[presentes], reorder = FALSE
  ))
  list(formas = formas, pesos = pesos, indice = indice)
}

# Las fechas que la deteccion de formatos de la memoria reconoce entre las
# formas con sus filas (`.detectar_formatos_fecha_interno(pesos_formas =)`),
# como sobre la columna entera, y si alguna lectura trae hora. Las cuentas van
# en doble: una columna puede tener mas filas que un `integer`. `NULL` si la
# deteccion falla.
.fechas_formas_dbi <- function(formas, pesos) {
  if (!length(formas)) return(list(compatibles = 0, tipo = "fecha"))
  formatos <- tryCatch(
    .detectar_formatos_fecha_interno(
      formas, muestra = Inf, pesos_formas = pesos
    ),
    error = function(e) NULL
  )
  if (is.null(formatos)) return(NULL)
  compatibles <- suppressWarnings(as.numeric(attr(formatos, "compatibles")))
  if (length(compatibles) != 1L || !is.finite(compatibles)) compatibles <- 0
  hora <- nrow(formatos) &&
    any(grepl("%H", formatos$formato, fixed = TRUE, useBytes = TRUE))
  list(compatibles = compatibles,
       tipo = if (isTRUE(hora)) "fecha-hora" else "fecha")
}

# La probabilidad de que la proporcion de una clase entre los valores
# presentes de la muestra quede por debajo de `umbral` y la de que lo alcance,
# con la distribucion exacta del muestreo sin reposicion: la cantidad de
# presentes que caen es hipergeometrica y, dada esa cantidad, tambien la de la
# clase. `k`, las filas de la clase; `presentes`, las filas presentes; `filas`,
# las de la columna; `limite`, el tamano de la muestra. La muestra sin ningun
# presente no cuenta (es la condicion `presentes`). El umbral se compara como
# lo hace la inferencia, `conteo / n >= umbral`.
.probabilidad_umbral_dbi <- function(k, presentes, filas, limite, umbral) {
  ausentes <- filas - presentes
  # Una muestra no tiene mas filas que la columna: con `limite >= filas` es la
  # columna entera, y la hipergeometrica con mas extracciones que filas da
  # `NaN` y abortaba la comparacion de abajo.
  limite <- min(as.numeric(limite), filas)
  bajo <- max(1, stats::qhyper(1e-15, presentes, ausentes, limite))
  alto <- stats::qhyper(1e-15, presentes, ausentes, limite, lower.tail = FALSE)
  if (alto < bajo) return(c(debajo = 0, alcanza = 0))
  n <- seq.int(bajo, alto)
  peso <- stats::dhyper(n, presentes, ausentes, limite)
  minimo <- ceiling(umbral * n)
  minimo <- minimo - ((minimo - 1) / n >= umbral)
  minimo <- minimo + (minimo / n < umbral)
  debajo <- stats::phyper(minimo - 1, k, presentes - k, n)
  alcanza <- stats::phyper(minimo - 1, k, presentes - k, n, lower.tail = FALSE)
  total <- sum(peso)
  c(debajo = sum(peso * debajo) / total, alcanza = sum(peso * alcanza) / total)
}

# Cotas de la probabilidad de que la proporcion de valores distintos entre
# los presentes de la muestra quede por debajo del 90 % (`debajo`) y de que lo
# alcance (`alcanza`), como la compara la inferencia (`distintos / n >= 0,9`,
# es decir `10 * distintos >= 9 * n`). `pesos`, las filas de cada forma;
# `n_filas`, las de la columna; `limite`, el tamano de la muestra.
#
# Las formas con una fila suman un distinto por fila que cae; las repetidas,
# uno por forma tocada. `S`, las filas de formas repetidas que caen, es
# hipergeometrica, y se recorre exacta. Dada `S = s`, las `s` filas son una
# muestra de las repetidas y el resto una de las demas, independientes: `T`,
# las unicas que caen, es hipergeometrica, y `U`, las formas repetidas
# tocadas, una suma de indicadoras negativamente asociadas. La muestra trae
# `distintos = U + T` sobre `n = s + T`. Para cada `s` vale la menor de dos
# cotas:
# - Por reparto: `U` esta entre el menor numero de formas que alcanzan para
#   `s` filas (las mas grandes primero) y `min(s, formas)`; con eso la
#   condicion es una cola exacta de `T`.
# - Por concentracion: la cota de Chernoff de `10 U + T` contra `9 s`, con el
#   producto de las marginales de las indicadoras (asociacion negativa) y la
#   binomial que domina a la hipergeometrica de `T` (Hoeffding).
# Las probabilidades excluyen la muestra sin presentes (es la condicion
# `presentes`).
.probabilidad_distintos_dbi <- function(pesos, n_filas, limite) {
  pesos <- as.numeric(pesos)
  n_filas <- as.numeric(n_filas)
  m <- min(as.numeric(limite), n_filas)
  repetidas <- pesos[pesos >= 2]
  repetidas <- repetidas[rev(.orden_seguro(repetidas))]
  n_rep <- length(repetidas)
  if (!n_rep) return(c(debajo = 0, alcanza = 1))
  k_rep <- sum(repetidas)
  k_uni <- sum(pesos == 1)
  otras <- n_filas - k_rep - k_uni
  con_presentes <- 1 - stats::dhyper(0, k_rep + k_uni, otras, m)
  if (!(con_presentes > 0)) return(c(debajo = 1, alcanza = 1))
  epsilon <- .PROBABILIDAD_DECISION_TIPO_DBI
  bajo <- stats::qhyper(epsilon / 100, k_rep, n_filas - k_rep, m)
  alto <- stats::qhyper(epsilon / 100, k_rep, n_filas - k_rep, m,
                        lower.tail = FALSE)
  s <- seq.int(bajo, alto)
  ps <- stats::dhyper(s, k_rep, n_filas - k_rep, m)
  fuera <- max(0, 1 - sum(ps))
  quedan <- m - s
  vacia <- s == 0
  # Por reparto: con `r` filas repetidas de mas, alcanza si `T >= 10 r - s`.
  acumuladas <- cumsum(repetidas)
  u_min <- ifelse(s >= 1, findInterval(s - 1, acumuladas) + 1, 0)
  t_debajo <- 10 * (s - u_min) - s
  t_alcanza <- 10 * pmax(0, s - n_rep) - s
  debajo_reparto <- ifelse(
    t_debajo <= 0, 0,
    stats::phyper(t_debajo - 1, k_uni, otras, quedan)
  )
  alcanza_reparto <- ifelse(
    t_alcanza <= 0, 1,
    stats::phyper(t_alcanza - 1, k_uni, otras, quedan, lower.tail = FALSE)
  )
  # Sin filas repetidas en la muestra no hay repeticiones: alcanza con al
  # menos un presente.
  debajo_reparto[vacia] <- 0
  alcanza_reparto[vacia] <- 1
  # Si el reparto ya decide un lado, el otro no cambia la decision y las cotas
  # por concentracion no hacen falta: 1 sigue siendo una cota.
  cerrar <- function(debajo, alcanza) {
    c(debajo = min(1, debajo / con_presentes),
      alcanza = min(1, alcanza / con_presentes))
  }
  debajo_r <- sum(ps * debajo_reparto) + fuera
  if (debajo_r / con_presentes < epsilon) return(cerrar(debajo_r, 1))
  alcanza_vacia <- alcanza_reparto
  alcanza_vacia[vacia] <- 1 - stats::dhyper(0, k_uni, otras, quedan[vacia])
  alcanza_r <- sum(ps * alcanza_vacia) + fuera
  if (alcanza_r / con_presentes < epsilon) return(cerrar(1, alcanza_r))
  # Por concentracion, sobre una grilla de `lambda` (cualquiera es cota).
  grupos <- rle(repetidas)
  c_v <- grupos$values
  n_c <- as.numeric(grupos$lengths)
  # `falla`, la probabilidad de que una forma repetida no se toque; se usa
  # ella y no su complemento, que redondea a 1 en las formas grandes.
  falla <- outer(c_v, s, function(c, s) {
    stats::dhyper(0, c, k_rep - c, s)
  })
  p_uni <- if (k_uni + otras > 0) k_uni / (k_uni + otras) else 0
  # log(1 - q + q e^{-x}) = -x + log1p((1 - q) expm1(x)), estable con q = 1.
  chernoff <- function(lambdas, signo) {
    mejor <- rep(Inf, length(s))
    for (l in lambdas) {
      if (signo < 0) {
        u <- colSums(n_c * (-10 * l + log1p(falla * expm1(10 * l))))
        t <- quedan * (-l + log1p((1 - p_uni) * expm1(l)))
        cota <- l * (9 * s - 1) + u + t
      } else {
        u <- colSums(n_c * log1p((1 - falla) * expm1(10 * l)))
        t <- quedan * log1p(p_uni * expm1(l))
        cota <- -l * 9 * s + u + t
      }
      mejor <- pmin(mejor, cota)
    }
    pmin(1, exp(mejor))
  }
  debajo_chernoff <- chernoff(10^seq(-6, 1, length.out = 50), -1)
  alcanza_chernoff <- chernoff(10^seq(-6, log10(3), length.out = 50), 1)
  # La misma cola por las repeticiones `R = s - U = sum((X_v - 1)^+)`, que con
  # `s` fija varian mucho menos que `U`: por debajo si `10 R - T >= s + 1`.
  # Cada `(X_v - 1)^+` es creciente en `X_v` (asociacion negativa). Su funcion
  # generadora sale exacta de la hipergeometrica en las formas chicas; en las
  # grandes, de la binomial, que la domina porque la exponencial es convexa.
  chicas <- c_v <= 100
  exactas <- lapply(which(chicas), function(g) {
    x <- 0:c_v[[g]]
    outer(x, s, function(x, s) {
      stats::dhyper(x, c_v[[g]], k_rep - c_v[[g]], s, log = TRUE)
    })
  })
  p_v <- outer(c_v, s, function(c, s) 0 * s + c / k_rep)
  s_v <- matrix(s, nrow = length(c_v), ncol = length(s), byrow = TRUE)
  log_p0 <- s_v * log1p(-p_v)
  repeticiones <- rep(Inf, length(s))
  for (l in 10^seq(-6, 1, length.out = 50)) {
    log_m <- s_v * log1p(p_v * expm1(10 * l))
    # log(P0 (1 - e^{-10 l}) + e^{-10 l} M), en escala logaritmica.
    a <- log_p0 + log(-expm1(-10 * l))
    b <- log_m - 10 * l
    mayor <- pmax(a, b)
    log_y <- mayor + log1p(exp(-abs(a - b)))
    for (k in seq_along(exactas)) {
      g <- which(chicas)[[k]]
      termino <- exactas[[k]] + 10 * l * pmax(0, 0:c_v[[g]] - 1)
      tope <- termino[cbind(max.col(t(termino), "first"), seq_along(s))]
      log_y[g, ] <- tope + log(colSums(exp(termino - rep(tope, each = nrow(termino)))))
    }
    t <- quedan * (-l + log1p((1 - p_uni) * expm1(l)))
    cota <- -l * (s + 1) + colSums(n_c * log_y) + t
    repeticiones <- pmin(repeticiones, cota)
  }
  debajo_chernoff <- pmin(debajo_chernoff, pmin(1, exp(repeticiones)))
  # Y alcanza si `10 R - T <= s`: la cola baja de `R`, con las funciones
  # generadoras exactas de las formas chicas (las grandes, que solo suman
  # repeticiones, se acotan por 1).
  pocas <- rep(Inf, length(s))
  if (any(chicas)) {
    for (l in 10^seq(-6, log10(3), length.out = 50)) {
      log_z <- matrix(0, nrow = length(c_v), ncol = length(s))
      for (k in seq_along(exactas)) {
        g <- which(chicas)[[k]]
        termino <- exactas[[k]] - 10 * l * pmax(0, 0:c_v[[g]] - 1)
        tope <- termino[cbind(max.col(t(termino), "first"), seq_along(s))]
        log_z[g, ] <- tope + log(colSums(exp(termino - rep(tope, each = nrow(termino)))))
      }
      t <- quedan * log1p(p_uni * expm1(l))
      pocas <- pmin(pocas, l * s + colSums(n_c * log_z) + t)
    }
  }
  alcanza_chernoff <- pmin(alcanza_chernoff, pmin(1, exp(pocas)))
  debajo_s <- pmin(debajo_reparto, debajo_chernoff)
  alcanza_s <- pmin(alcanza_reparto, alcanza_chernoff)
  debajo_s[vacia] <- 0
  alcanza_s[vacia] <- 1 - stats::dhyper(0, k_uni, otras, quedan[vacia])
  c(
    debajo = min(1, (sum(ps * debajo_s) + fuera) / con_presentes),
    alcanza = min(1, (sum(ps * alcanza_s) + fuera) / con_presentes)
  )
}

# El tipo que la inferencia de `.inferir_tipo_interno()` decide sobre la
# muestra de filas `pares_muestra`, contada por forma: las clases de cada
# forma ya estan (`.formas_inferencia_tipo()`), y la muestra solo cambia
# cuantas filas tiene cada una. Las letras sueltas se vuelven a clasificar con
# las formas de la muestra (su par puede no haber caido), y las fechas se
# detectan sobre las formas de la muestra con sus filas. Es la misma cadena
# (`.tipo_por_condiciones()`) sobre las mismas cuentas que veria la memoria
# con la muestra expandida, sin expandirla ni clasificar otra vez cada valor.
.tipo_muestra_pares_dbi <- function(formas, clases, pares_muestra,
                                    convencion, sueltas) {
  forma <- formas$indice[pares_muestra]
  cuentas <- tabulate(forma[!is.na(forma)], nbins = length(formas$formas))
  n <- sum(cuentas)
  if (!n) return("desconocido")
  vistas <- cuentas > 0
  if (any(sueltas)) {
    clases_vistas <- .formas_inferencia_tipo(
      formas$formas[vistas], convencion
    )
    clases <- lapply(clases, function(v) {
      v[] <- FALSE
      v
    })
    for (nombre in names(clases)) {
      clases[[nombre]][vistas] <- clases_vistas[[nombre]]
    }
  } else if (!any(clases$alfabeticos[vistas])) {
    clases$logicos[] <- FALSE
  } else {
    clases$logicos <- clases$logicos_base
  }
  cuenta <- function(mascara) sum(cuentas[mascara])
  fechas <- .fechas_formas_dbi(formas$formas[vistas], cuentas[vistas])
  n_fechas <- if (is.null(fechas)) 0 else fechas$compatibles
  .tipo_por_condiciones(
    logico = cuenta(clases$logicos) / n >= 0.8,
    fecha = n_fechas / n >= 0.8,
    hora = cuenta(clases$horas) / n >= 0.8,
    identificador = sum(vistas) / n >= 0.9 &&
      cuenta(clases$estructura_id) / n >= 0.8,
    doble_decimal = cuenta(clases$dobles) / n >= 0.8 &&
      any(vistas & clases$dobles & !clases$enteros),
    entero = cuenta(clases$enteros) / n >= 0.8,
    doble = cuenta(clases$dobles) / n >= 0.8,
    tipo_fecha = if (is.null(fechas)) "fecha" else fechas$tipo
  )
}

# El tipo que `perfilar()` infiere sobre una muestra de `limite` filas de la
# columna dada por sus pares, y los tipos que podria inferir con otra muestra.
#
# Cada condicion de la cadena de `.inferir_tipo_interno()` se evalua con las
# cuentas de la columna entera: las clases de cada forma
# (`.formas_inferencia_tipo()`) y las fechas que reconoce la deteccion de
# formatos con las filas de cada forma (`.fechas_formas_dbi()`). Una
# proporcion contra su umbral con la probabilidad exacta del muestreo
# (`.probabilidad_umbral_dbi()`): queda `TRUE` o `FALSE` si la otra direccion
# tiene probabilidad despreciable (`.PROBABILIDAD_DECISION_TIPO_DBI`). Un valor
# raro -un literal logico, un decimal- cuenta si la probabilidad de que la
# muestra no lo toque es despreciable; una letra suelta solo es un literal
# logico si su par cae seguro en la muestra. La proporcion de valores
# distintos es `TRUE` si cada forma aparece una vez (siempre es 1), y si no se
# acota la diferencia `distintos - 0,9 presentes` con su esperanza y su
# varianza. Lo que queda cerca se prueba en las dos direcciones: `tipos` junta
# lo que puede salir y `causas` nombra las condiciones que lo cambian.
#
# Si todas las condiciones quedan lejos de su umbral la inferencia sobre la
# muestra no puede dar otra cosa y no se sortea. Si alguna queda cerca, se
# sortea la muestra uniforme de filas sin reposicion y se decide con la cadena
# de la memoria contada por forma (`.tipo_muestra_pares_dbi()`): ese tipo
# tambien entra en `tipos`.
# Las funciones simetricas elementales de `cuentas` hasta `grado`: el
# coeficiente `j` (desde 0) es la suma, sobre cada eleccion de `j` elementos
# distintos, del producto de sus cuentas.
.simetricas_elementales_dbi <- function(cuentas, grado) {
  e <- c(1, rep(0, grado))
  if (grado < 1L) return(e)
  arriba <- seq.int(grado + 1L, 2L)
  for (cuenta in as.numeric(cuentas)) {
    e[arriba] <- e[arriba] + cuenta * e[arriba - 1L]
  }
  e
}

.decision_tipo_pares_dbi <- function(analizables, cuentas, limite, convencion) {
  n_filas <- sum(cuentas)
  formas <- .formas_pares_texto_dbi(analizables, cuentas)
  presentes <- sum(formas$pesos)
  salida <- list(
    tipos = "desconocido", tipo_muestra = NA_character_, causas = character(),
    n_filas = n_filas, limite = limite, detalle = list()
  )
  if (!presentes) return(salida)
  clases <- .formas_inferencia_tipo(formas$formas, convencion)
  epsilon <- .PROBABILIDAD_DECISION_TIPO_DBI
  ausente <- function(k) {
    stats::dhyper(0, k, n_filas - k, min(limite, n_filas))
  }
  por_presencia <- function(k) {
    if (k <= 0) FALSE else if (ausente(k) < epsilon) TRUE else NA
  }
  filas_de <- function(mascara) sum(formas$pesos[mascara])
  por_umbral <- function(k_minimo, k_maximo = k_minimo, umbral = 0.8) {
    abajo <- .probabilidad_umbral_dbi(
      k_minimo, presentes, n_filas, limite, umbral
    )[["debajo"]]
    if (abajo < epsilon) return(TRUE)
    arriba <- .probabilidad_umbral_dbi(
      k_maximo, presentes, n_filas, limite, umbral
    )[["alcanza"]]
    if (arriba < epsilon) FALSE else NA
  }
  salida$detalle <- list(
    p_numero = max(filas_de(clases$enteros), filas_de(clases$dobles)) /
      presentes,
    k_decimal = filas_de(clases$dobles & !clases$enteros),
    k_alfabetico = filas_de(clases$alfabeticos), presentes = presentes
  )
  entero <- por_umbral(filas_de(clases$enteros))
  doble <- por_umbral(filas_de(clases$dobles))
  # Sin ninguna proporcion de numero que pueda llegar al umbral, la columna no
  # es numerica con ninguna muestra: lo demas de la cadena no cambia eso, y no
  # se calcula cual de los tipos no numericos seria.
  if (isFALSE(entero) && isFALSE(doble)) {
    salida$tipos <- "no_numerico"
    salida$tipo_muestra <- "no_numerico"
    return(salida)
  }
  minusculas <- clases$minusculas
  # Una letra suelta es un literal logico solo con su par en la misma muestra.
  pares_de <- list(
    t = c("f", "false"), f = c("t", "true"),
    s = c("n", "no"), n = c("s", "si", "s\u00ed")
  )
  sueltas <- clases$logicos_base & minusculas %in% names(pares_de)
  par_seguro <- rep(TRUE, length(minusculas))
  for (i in which(sueltas)) {
    k <- filas_de(minusculas %in% pares_de[[minusculas[[i]]]])
    par_seguro[[i]] <- k > 0 && ausente(k) < epsilon
  }
  logicos_seguros <- clases$logicos_base & (!sueltas | par_seguro)
  largos <- clases$alfabeticos & !sueltas
  sueltas_seguras <- clases$alfabeticos & sueltas & par_seguro
  k_alfabetico <- filas_de(clases$alfabeticos)
  # La muestra trae un literal alfabetico valido si toca cualquiera de las
  # formas que lo son: las largas y las letras con su par seguro, todas juntas
  # (`S` y `s` son la misma letra para la inferencia).
  alfabetico <- if (k_alfabetico <= 0) FALSE else if (
    ausente(filas_de(largos | sueltas_seguras)) < epsilon
  ) TRUE else NA
  # Los distintos que veria la muestra contra el 90 % de sus presentes, con
  # cotas de su probabilidad (`.probabilidad_distintos_dbi()`).
  distintos <- if (max(formas$pesos) <= 1) TRUE else {
    p <- .probabilidad_distintos_dbi(formas$pesos, n_filas, limite)
    if (p[["debajo"]] < epsilon) TRUE else
      if (p[["alcanza"]] < epsilon) FALSE else NA
  }
  fechas <- .fechas_formas_dbi(formas$formas, formas$pesos)
  k_fechas <- if (is.null(fechas)) NA_real_ else fechas$compatibles
  tipo_fecha <- if (is.null(fechas)) "fecha" else fechas$tipo
  k_decimal <- salida$detalle$k_decimal
  eventos <- list(
    presentes = por_presencia(presentes),
    alfabetico = alfabetico,
    logico = por_umbral(filas_de(logicos_seguros),
                        filas_de(clases$logicos_base)),
    fecha = if (is.na(k_fechas)) NA else por_umbral(k_fechas),
    hora = por_umbral(filas_de(clases$horas)),
    distintos = distintos,
    identificador = por_umbral(filas_de(clases$estructura_id)),
    decimal = por_presencia(k_decimal),
    entero = entero,
    doble = doble
  )
  # Las dos condiciones de identificador solo se leen juntas (`tipo_de()`), y
  # juntas se acotan: la muestra es un identificador si de sus `n` presentes
  # `k` tienen estructura de identificador (`k / n >= 0,8`) y sus distintos
  # son el 90 %. Los distintos no pasan de las formas de identificador mas las
  # filas sin esa estructura, asi que ademas `k <= formas_id + 0,1 n`, y con
  # eso `7 n <= 10 formas_id`. Se suma, para cada `n` posible, la probabilidad
  # de `n` presentes por la de un `k` en ese tramo, que dados los `n` es
  # hipergeometrica sobre los presentes. Si es despreciable, la conjuncion no
  # se cumple aunque cada condicion sola quede cerca de su umbral.
  if (is.na(eventos$distintos) || is.na(eventos$identificador)) {
    formas_id <- sum(clases$estructura_id)
    k_id <- filas_de(clases$estructura_id)
    tope <- min(presentes, floor(10 * formas_id / 7))
    m <- min(limite, n_filas)
    p_identificador <- 0
    if (tope >= 1) {
      n <- seq_len(tope)
      p_n <- stats::dhyper(n, presentes, n_filas - presentes, m)
      # El menor `k` con `k / n >= 0,8` como lo compara la memoria.
      k_min <- ceiling(0.8 * n)
      k_min <- ifelse((k_min - 1) / n >= 0.8, k_min - 1, k_min)
      k_max <- pmin(n, floor(formas_id + 0.1 * n + 1e-9))
      p_k <- ifelse(
        k_max >= k_min,
        stats::phyper(k_max, k_id, presentes - k_id, n) -
          stats::phyper(k_min - 1, k_id, presentes - k_id, n),
        0
      )
      # Con nueve presentes o menos, el 90 % de distintos exige que todos lo
      # sean: la probabilidad es exacta. Elegir `k` formas de identificador y
      # `n - k` de las otras, una fila de cada una, son los coeficientes de
      # `prod(1 + c t)` sobre las cuentas `c` de cada forma.
      chicos <- which(n <= 9)
      if (length(chicos)) {
        grado <- max(n[chicos])
        coef_id <- .simetricas_elementales_dbi(
          formas$pesos[clases$estructura_id], grado
        )
        coef_otras <- .simetricas_elementales_dbi(
          formas$pesos[!clases$estructura_id], grado
        )
        for (i in chicos) {
          t <- n[[i]]
          ks <- seq.int(k_min[[i]], t)
          p_k[[i]] <- sum(coef_id[ks + 1L] * coef_otras[t - ks + 1L]) /
            choose(presentes, t)
        }
      }
      p_identificador <- sum(p_n * pmax(0, p_k))
    }
    if (p_identificador < epsilon) {
      eventos$distintos <- FALSE
      eventos$identificador <- FALSE
    }
  }
  tipo_de <- function(ev) {
    if (!isTRUE(ev$presentes)) return("desconocido")
    .tipo_por_condiciones(
      logico = ev$alfabetico && ev$logico, fecha = ev$fecha, hora = ev$hora,
      identificador = ev$distintos && ev$identificador,
      doble_decimal = ev$doble && ev$decimal, entero = ev$entero,
      doble = ev$doble, tipo_fecha = tipo_fecha
    )
  }
  inciertos <- names(eventos)[vapply(eventos, is.na, logical(1L))]
  if (!length(inciertos)) {
    tipo <- tipo_de(eventos)
    salida$tipos <- tipo
    salida$tipo_muestra <- tipo
    return(salida)
  }
  combinaciones <- expand.grid(
    stats::setNames(rep(list(c(FALSE, TRUE)), length(inciertos)), inciertos),
    KEEP.OUT.ATTRS = FALSE
  )
  tipos <- vapply(seq_len(nrow(combinaciones)), function(r) {
    ev <- eventos
    for (nombre in inciertos) ev[[nombre]] <- combinaciones[[nombre]][[r]]
    tipo_de(ev)
  }, character(1L))
  causas <- character()
  for (nombre in inciertos) {
    con <- .sort_por_bytes(unique(tipos[combinaciones[[nombre]]]))
    sin <- .sort_por_bytes(unique(tipos[!combinaciones[[nombre]]]))
    if (!identical(con, sin)) causas <- c(causas, nombre)
  }
  tipo_muestra <- tryCatch(
    .tipo_muestra_pares_dbi(
      formas, clases, .muestra_pares_texto_dbi(cuentas, limite), convencion,
      sueltas
    ),
    error = function(e) NA_character_
  )
  if (!is.na(tipo_muestra) && !tipo_muestra %in% tipos) {
    causas <- c(causas, "muestra")
  }
  salida$tipos <- unique(c(tipos, stats::na.omit(tipo_muestra)))
  salida$tipo_muestra <- tipo_muestra
  salida$causas <- causas
  salida
}

# Sin las cadenas declaradas, la memoria infiere el tipo solo si su muestra trae
# por lo menos cinco valores (`.alcanzan_para_el_tipo()`); con menos, decide la
# columna guardada. Con mas filas que la muestra, cuantos de esos valores caen en
# ella es hipergeometrico: si seguro son cinco o mas, vale la decision sin las
# declaradas; si seguro son menos, la de la columna guardada; si puede ser
# cualquiera, los tipos de las dos, y la causa.
.decision_con_pocos_valores_dbi <- function(decision, pares, pares_tipo, limite,
                                            convencion) {
  if (is.null(decision) || identical(pares_tipo$analizables, pares$analizables)) {
    return(decision)
  }
  quedan <- decision$detalle$presentes %||% 0
  n_filas <- sum(pares$cuentas)
  p_pocos <- stats::phyper(
    .MIN_VALORES_TIPO_SIN_DECLARADAS - 1L, quedan, n_filas - quedan,
    min(limite, n_filas)
  )
  epsilon <- .PROBABILIDAD_DECISION_TIPO_DBI
  if (p_pocos < epsilon) return(decision)
  guardada <- .decision_tipo_pares_dbi(
    pares$analizables, pares$cuentas, limite, convencion
  )
  if (is.null(guardada) || 1 - p_pocos < epsilon) return(guardada)
  decision$tipos <- unique(c(setdiff(decision$tipos, "desconocido"), guardada$tipos))
  decision$causas <- union(setdiff(decision$causas, "presentes"), "pocos")
  decision
}

# El motivo de una decision que depende de que filas caen en la muestra, con
# las condiciones que la cambian.
.motivo_decision_muestra_texto_dbi <- function(decision, extra = NULL) {
  miles <- .miles_trabajo
  detalle <- decision$detalle
  frases <- c(
    if (any(c("entero", "doble") %in% decision$causas)) paste0(
      "el ", format(round(100 * detalle$p_numero, 2), nsmall = 2,
                    decimal.mark = ","),
      " % de los valores presentes se lee como n\u00famero, cerca del umbral ",
      "del 80 %"
    ),
    if (any(c("alfabetico", "logico") %in% decision$causas)) paste0(
      miles(detalle$k_alfabetico), " filas traen un literal l\u00f3gico ",
      "(`s\u00ed`, `no`, `true`, o una letra cuyo par puede no caer) que ",
      "la muestra puede tocar o no"
    ),
    if (any(c("distintos", "identificador") %in% decision$causas)) paste(
      "la proporci\u00f3n de valores distintos que ve la muestra queda cerca",
      "del umbral de un identificador"
    ),
    if ("decimal" %in% decision$causas) paste0(
      miles(detalle$k_decimal), " filas traen un decimal que la muestra ",
      "puede tocar o no"
    ),
    if ("fecha" %in% decision$causas) paste(
      "la proporci\u00f3n de fechas queda cerca del umbral"
    ),
    if ("hora" %in% decision$causas) paste(
      "la proporci\u00f3n de horas queda cerca del umbral"
    ),
    if ("presentes" %in% decision$causas) paste0(
      "la columna tiene ", miles(detalle$presentes), " valores presentes ",
      "y la muestra puede no tocar ninguno"
    ),
    if ("pocos" %in% decision$causas) paste0(
      "la columna tiene ", miles(detalle$presentes), " valores fuera de las ",
      "cadenas declaradas y la muestra puede tocar menos de cinco: con menos, ",
      "el tipo es el de la columna con las cadenas"
    ),
    if ("muestra" %in% decision$causas) paste0(
      "sobre la muestra sorteada la inferencia decide `",
      decision$tipo_muestra, "`"
    ),
    extra
  )
  paste0(
    "La columna tiene ", miles(decision$n_filas), " filas y `perfilar()` ",
    "infiere el tipo sobre una muestra de ", miles(decision$limite),
    ": con las cuentas de cada valor, la decisi\u00f3n depende de qu\u00e9 filas ",
    "caen en la muestra",
    if (length(frases)) paste0(" (", paste(frases, collapse = "; "), ")"),
    ". Las magnitudes no se publican."
  )
}

# Los pares (valor, cuenta) de una columna de texto con las cadenas declaradas
# ausentes fuera de lo que decide el tipo: su texto pasa a `NA`, y su cuenta
# queda. Un centinela numerico declarado es un numero y vota, como en la memoria
# (`.celdas_que_votan_el_tipo()`). Las filas que quedan se cuentan como en la
# memoria: si no alcanzan para el tipo (`.alcanzan_para_el_tipo()`), decide la
# columna guardada.
.pares_sin_declaradas_dbi <- function(pares, sentinelas, cadenas) {
  if (!length(pares$analizables)) return(pares)
  declaradas <- .mascara_ausencia_declarada_entrada(
    pares$analizables, NULL, cadenas
  )
  if (!any(declaradas) || length(declaradas) != length(pares$analizables)) {
    return(pares)
  }
  textos <- .recortar_borde_texto(pares$analizables)
  quedan <- !declaradas & !is.na(textos) & nzchar(textos)
  if (.alcanzan_para_el_tipo(sum(pares$cuentas[quedan]))) {
    pares$analizables[declaradas] <- NA
  }
  pares
}

# Con mas valores distintos que la cota, la consulta lee los pares mas
# frecuentes (`ORDER BY COUNT(*) DESC`, el mismo subconjunto en todos los
# motores). La decision se toma solo si vale para cualquier resto: aun si
# todas las filas no leidas fueran numeros, y con cualquier convencion decimal
# que esas filas pudieran imponer a la columna entera (una sola `1,5` no leida
# vuelve numero a todos los `1.500` leidos), ninguna proporcion de numero
# llega al umbral. Entonces la columna no es numerica y conserva su estado. Si
# no, las magnitudes dependen de valores que no se leyeron y se declara
# `no_disponible` con la causa. Sin el total de filas de la columna -el de la
# muestra del motor no se conoce aca- no se puede acotar el resto.
.decision_truncada_texto_dbi <- function(pares, n_columna, limite, convencion,
                                         cota) {
  miles <- .miles_trabajo
  leidas <- sum(pares$cuentas)
  n_columna <- suppressWarnings(as.numeric(n_columna))
  motivo_base <- paste0(
    "La columna tiene m\u00e1s de ", miles(cota), " valores distintos y la ",
    "consulta ley\u00f3 solo los m\u00e1s frecuentes"
  )
  if (length(n_columna) != 1L || !is.finite(n_columna) ||
      n_columna < leidas) {
    return(list(accion = "no_disponible", motivo = paste0(
      motivo_base, ": no se sabe cu\u00e1ntas filas quedaron sin leer, y la ",
      "decisi\u00f3n de tipo y las magnitudes dependen de ellas. Las magnitudes ",
      "no se publican."
    )))
  }
  resto <- n_columna - leidas
  formas <- .formas_pares_texto_dbi(pares$analizables, pares$cuentas)
  presentes <- sum(formas$pesos) + resto
  if (presentes > 0) {
    m <- min(limite, n_columna)
    convenciones <- unique(c(
      convencion, "", "decimal_punto", "decimal_coma", "mixta", "ambigua"
    ))
    clases <- lapply(convenciones, function(conv) {
      .formas_inferencia_tipo(formas$formas, conv)
    })
    k_entero <- sum(formas$pesos[clases[[1L]]$enteros]) + resto
    k_doble <- max(vapply(clases, function(cl) {
      sum(formas$pesos[cl$dobles])
    }, numeric(1L))) + resto
    alcanza <- function(k) {
      .probabilidad_umbral_dbi(k, presentes, n_columna, m, 0.8)[["alcanza"]]
    }
    if (alcanza(k_entero) < .PROBABILIDAD_DECISION_TIPO_DBI &&
        alcanza(k_doble) < .PROBABILIDAD_DECISION_TIPO_DBI) {
      return(list(accion = "base", motivo = NA_character_))
    }
  }
  list(accion = "no_disponible", motivo = paste0(
    motivo_base, " (", miles(length(pares$valores)), " valores, ",
    miles(leidas), " de ", miles(n_columna), " filas): si las ",
    miles(resto), " filas restantes fueran n\u00fameros, o impusieran otra ",
    "convenci\u00f3n decimal, la columna podr\u00eda leerse como n\u00famero, y sus ",
    "magnitudes dependen de esos valores. Las magnitudes no se publican."
  ))
}

# Que hay entre los valores no nulos de una columna de texto que no entran en
# las magnitudes, cada uno en una sola clase y con esta precedencia: una
# ausencia declarada (centinela, cadena declarada) o un blanco; si no, un valor
# que se lee como `NaN` o infinito (un entero escrito que el doble lee como
# infinito es un valor, no un no finito); si no, un texto que no se lee como
# numero. Con `cuentas`, cada valor distinto pesa sus filas. Los nombres son los
# hechos que lee el motivo (`.motivo_sin_utilizables_dbi()`).
.desglose_sin_utilizables_texto_dbi <- function(valores, cuentas = NULL,
                                                cadenas = NULL,
                                                sentinelas = NULL,
                                                convencion = "") {
  if (!(is.character(valores) || is.factor(valores))) return(NULL)
  x <- .texto_analizable(as.character(valores))$valores
  w <- if (is.null(cuentas)) rep(1, length(x)) else as.numeric(cuentas)
  if (length(convencion) != 1L || is.na(convencion)) convencion <- ""
  inferencia <- list(tipo = "doble", convencion_numero_texto = convencion)
  regla <- .regla_ausencia(
    columna = "", clase = .clase_comparacion_ausencia(
      prototipo = x, inferencia = inferencia
    ), cadenas_ausencia = cadenas, sentinelas_numericos = sentinelas,
    fecha_texto = FALSE, numero_texto = TRUE, convencion = convencion
  )
  cuantitativos <- .valores_cuantitativos(
    x, inferencia, NULL,
    sentinelas_numericos = .sentinelas_numericos_declarados(sentinelas),
    regla = regla, pesos = w
  )
  leidos <- cuantitativos$valores
  # Los no nulos son los del motor: un texto con bytes invalidos ya es `NA`
  # como texto analizable, y es un texto que no se lee como numero.
  presentes <- !is.na(valores)
  normalizados <- .minusculas_para_comparar(x)
  declaradas <- regla[["cadenas"]][["declaradas"]]
  mascara <- cuantitativos$mascara_sentinelas_texto
  if (!is.logical(mascara) || length(mascara) != length(x)) {
    mascara <- rep(FALSE, length(x))
  }
  disfrazados <- presentes & (
    mascara %in% TRUE |
      (!is.na(normalizados) & normalizados %in% declaradas) |
      (!is.na(x) & !.presentes_para_convertir(x))
  )
  desbordados <- cuantitativos$desbordados %in% TRUE
  no_finitos <- presentes & !disfrazados & !desbordados &
    (is.nan(leidos) | (!is.na(leidos) & !is.finite(leidos)))
  ilegibles <- presentes & !disfrazados & !no_finitos & is.na(leidos)
  c(
    n_excl_disfrazados = sum(w[disfrazados]),
    n_excl_no_finitos = sum(w[no_finitos]),
    n_excl_ilegibles = sum(w[ilegibles])
  )
}

# Las magnitudes de una columna de texto numerico dada por sus pares, con la
# lectura y la agregacion de `perfilar()`. `analizables` son los valores
# distintos tal como los analiza la memoria (`.texto_analizable()`), con el
# `NULL` en `NA`, y `cuentas` sus filas. Se lee cada valor una vez con
# `.valores_cuantitativos()` -la misma lectura del numero, los centinelas
# declarados, las cadenas numericas declaradas y la guarda de los enteros que
# el doble no sostiene, con las filas como pesos- y se agrega como el camino
# numerico de `.resumen_cuantitativo()`: lo excluido se cuenta en filas, el
# minimo y el maximo son los de los valores, la media y el desvio los de
# `.momentos_ponderados_bloques()` y la mediana promedia con `mean()` las dos
# centrales del orden por valor, como `median()`.
.resumen_ponderado_texto_dbi <- function(analizables, cuentas, tipo,
                                         convencion, sentinelas, cadenas) {
  w <- as.numeric(cuentas)
  x <- analizables
  inferencia <- list(tipo = tipo, convencion_numero_texto = convencion)
  regla <- .regla_ausencia(
    columna = "", clase = .clase_comparacion_ausencia(
      prototipo = x, inferencia = inferencia
    ), cadenas_ausencia = cadenas, sentinelas_numericos = sentinelas,
    fecha_texto = FALSE, numero_texto = TRUE, convencion = convencion
  )
  declarados <- .sentinelas_numericos_declarados(sentinelas)
  cuantitativos <- .valores_cuantitativos(
    x, inferencia, NULL, sentinelas_numericos = declarados, regla = regla,
    pesos = w
  )
  valores_originales <- cuantitativos$valores
  ilegibles <- !is.na(x) & is.na(valores_originales) &
    !is.nan(valores_originales)
  n_previos <- sum(w[ilegibles])
  vacio <- list(
    minimo = NA_real_, maximo = NA_real_, media = NA_real_,
    mediana = NA_real_, desvio = NA_real_, n_ceros = NA_integer_,
    n_negativos = NA_integer_, n_resumidos = 0,
    n_valores_excluidos_resumen = NA_real_,
    estado_resumen_cuantitativo = "sin_valores"
  )
  fuera <- cuantitativos$fuera_de_precision
  if (!is.null(fuera)) {
    # Como la memoria: las medidas que el doble no sostiene quedan sin cifra,
    # la mediana sale de sus centrales si las sostiene, y los conteos y lo
    # excluido se publican. Los enteros fuera de precision son valores de la
    # columna, no excluidos.
    salida <- vacio
    salida$mediana <- .mediana_centrales_exactas(fuera$centrales)
    # Los conteos en la clase de la memoria, que en esta rama los da `integer`;
    # con las cuentas como pesos salen en doble, y quedan en doble solo si no
    # caben en un `integer`, una tabla que la memoria no puede tener.
    entero_si_cabe <- function(v) {
      if (length(v) == 1L && is.finite(v) && v <= .Machine$integer.max) {
        as.integer(v)
      } else v
    }
    salida$n_ceros <- entero_si_cabe(fuera$n_ceros)
    salida$n_negativos <- entero_si_cabe(fuera$n_negativos)
    salida$n_valores_excluidos_resumen <- n_previos + fuera$n_sentinelas +
      (fuera$n_no_finitos %||% 0)
    salida$n_resumidos <- sum(w[!is.na(x)]) - n_previos - fuera$n_sentinelas -
      (fuera$n_no_finitos %||% 0)
    salida$estado_resumen_cuantitativo <- "omitidos_precision"
    return(salida)
  }
  n_presentes_resumen <- sum(w[!is.na(valores_originales)])
  mascara <- cuantitativos$mascara_sentinelas_texto
  if (length(mascara) != length(x)) mascara <- rep(FALSE, length(x))
  cadenas_numericas <- .mascara_cadenas_numericas_declaradas(
    x, inferencia, regla
  )
  if (length(cadenas_numericas) == length(mascara)) {
    mascara <- mascara | cadenas_numericas
  }
  if (!.efecto_ausencia(
    regla, "centinela_declarado", "n_valores_excluidos_resumen"
  )) {
    mascara[] <- FALSE
  }
  n_excluidos <- n_previos + sum(w[mascara])
  valores <- valores_originales[!mascara]
  pesos <- w[!mascara]
  no_finitos <- !is.na(valores) & !is.finite(valores) | is.nan(valores)
  n_excluidos <- n_excluidos + sum(pesos[no_finitos])
  estado <- if (n_excluidos > 0) "calculados_sobre_valores" else "calculados"
  finitos <- is.finite(valores)
  valores <- valores[finitos]
  pesos <- pesos[finitos]
  vacio$n_valores_excluidos_resumen <- n_excluidos
  if (!length(valores)) {
    vacio$estado_resumen_cuantitativo <- if (n_presentes_resumen > 0) {
      "sin_valores_utilizables"
    } else "sin_valores"
    return(vacio)
  }
  momentos <- .momentos_ponderados_bloques(valores, pesos)
  desvio <- momentos$desvio
  if (length(desvio) == 1L && is.infinite(desvio)) desvio <- NA_real_
  orden <- .orden_por_bytes(valores)
  ordenados <- valores[orden]
  acumuladas <- cumsum(pesos[orden])
  n <- sum(pesos)
  posicion <- function(k) which(acumuladas >= k)[[1L]]
  mediana <- if (n %% 2 == 1) {
    ordenados[[posicion((n + 1) / 2)]]
  } else {
    mean(c(ordenados[[posicion(n / 2)]], ordenados[[posicion(n / 2 + 1)]]))
  }
  list(
    minimo = min(valores), maximo = max(valores), media = momentos$media,
    mediana = mediana, desvio = desvio,
    n_ceros = sum(pesos[valores == 0]),
    n_negativos = sum(pesos[valores < 0]),
    n_resumidos = n, n_valores_excluidos_resumen = n_excluidos,
    estado_resumen_cuantitativo = estado
  )
}

# Las magnitudes de una columna que el motor entrega como texto. La regla de
# ausencia ya mando la consulta de crudos (valor, cuenta) de la misma columna:
# con esos pares se decide el tipo y se calculan las magnitudes, sin otra
# consulta.
#
# - Hasta el limite de filas que `perfilar()` infiere enteras, la columna se
#   reconstruye con las cuentas y la resume la memoria
#   (`.contexto_decisiones_columna()`).
# - Por encima, el tipo sale de `.decision_tipo_pares_dbi()` y las magnitudes
#   de `.resumen_ponderado_texto_dbi()`; si el tipo depende de que filas caen
#   en la muestra, `no_disponible` con la causa.
# - Con mas valores distintos que la cota, `.decision_truncada_texto_dbi()`, si
#   la columna declara `cadenas_ausencia`; si no, queda como estaba.
#
# Una columna que la memoria no lee como numero conserva el estado de la base
# (`no_aplica` y sus motivos). El estado de cada magnitud publicada lo arma
# `.registro_sql_dbi()` -que bajo `muestra_motor` la clasifica como
# `estimado` u `observado_muestra`- y la cuenta de valores resumidos decide
# con `.estado_por_cuenta_dbi()` el `sin_valores`, el `no_disponible` de la
# muestra vacia y el `no_aplica` del desvio con menos de dos valores. La
# precedencia con `columnas_codigo` la aplica despues
# `.declarar_afirmados_sin_valor_dbi()`, la misma en las tres vias.
#
# Devuelve los resultados y los campos con magnitudes: para esos la cuenta de
# excluidos la decide `.columnas_ausencia_resumen_dbi()` con la regla de la
# columna numerica, con la cifra que cuenta la memoria.
.magnitudes_texto_numerico_dbi <- function(
    campos, resultados, agregados, politicas,
    sentinelas_numericos, cadenas_ausencia, motivo_de, incluir_valores,
    metricas, universo, muestreo, fraccion_muestra, n_total, tamano_muestra,
    estrategia_distintos) {
  con_magnitudes <- character()
  # Lo que la via sabe de cada columna, para la funcion de estados
  # (`.hechos_columnas_dbi()`): `clase` es `numerica` si las magnitudes se
  # publican con un tipo decidido, `NA` si el tipo no se pudo decidir.
  hechos <- list()
  campos_de_metrica <- c(
    minimo = "basicos", maximo = "basicos", media = "basicos",
    n_ceros = "basicos", n_negativos = "basicos", mediana = "mediana",
    desvio = "desvio"
  )
  pedidas <- names(campos_de_metrica)[campos_de_metrica %in% metricas]
  if (!length(pedidas)) {
    return(list(resultados = resultados, con_magnitudes = con_magnitudes,
                hechos = hechos))
  }
  limite <- .filas_regla_columna_ausencia_dbi(length(campos))
  es_muestreado <- identical(universo, "muestra_motor")
  metadatos <- .metadatos_resumen_columna_dbi(
    es_muestreado, metricas, muestreo, fraccion_muestra, n_total,
    tamano_muestra, estrategia_distintos
  )
  metadatos$metodo <- "texto_numerico"
  motivo_privacidad <- paste(
    "El valor no se informa por `incluir_valores = FALSE`;",
    "la consulta no se emitio."
  )
  privadas <- if (isTRUE(incluir_valores)) {
    character()
  } else c("minimo", "maximo", "mediana")
  for (campo in names(agregados$faltantes)) {
    i <- .indice_nombre(campo, campos)
    if (is.na(i)) next
    base <- agregados$faltantes[[campo]]
    if (!is.list(base) || !isTRUE(base$desde_r_distintos)) next
    policy <- if (is.list(politicas)) politicas[[campo]] else NULL
    if (!is.list(policy) || !identical(policy$clase, "textual")) next
    # Los pares llegan igual, con cadenas declaradas o sin ellas. Pasada la cota no
    # estan todos, y solo con una declarada se piden en un orden que no depende del
    # motor: sin ella no hay con que decidir, y la columna queda como estaba.
    cadenas_campo <- .cadenas_de_columna(cadenas_ausencia, campo)
    if (!length(cadenas_campo) && (
      !isTRUE(base$ok) || isTRUE(
        base$metadatos$n_distintos_crudos >
          (base$metadatos$cota %||% .COTA_CARDINALIDAD_AUSENCIA_DBI)
      )
    )) next
    if (!is.na(motivo_de(campo))) next
    resultado <- resultados[[i]]
    if (!is.list(resultado)) next
    # Sin crudos no hay evidencia para cambiar el estado: la columna queda como
    # la dejo el resumen, como en la base.
    crudos <- base$crudos
    if (is.null(crudos) || !length(crudos$valores)) next
    valores <- as.character(crudos$valores)
    cuentas <- suppressWarnings(as.numeric(crudos$cuentas))
    if (length(valores) != length(cuentas) || anyNA(cuentas) ||
        any(!is.finite(cuentas)) || any(cuentas <= 0)) {
      next
    }
    # Cada columna lleva sus propios metadatos: el `id_consulta` de la consulta
    # de crudos no se muta fuera del bucle, y las filas privadas no lo heredan.
    metadatos_campo <- metadatos
    metadatos_campo$id_consulta <- if (length(base$metadatos$consulta_id)) {
      as.integer(base$metadatos$consulta_id)
    } else NA_integer_
    metadatos_privados <- metadatos_campo
    metadatos_privados$id_consulta <- NA_integer_
    declarar <- function(resultado, motivo) {
      for (nombre in pedidas) {
        if (nombre %in% names(resultado$fila)) {
          resultado$fila[[nombre]] <- NA_real_
        }
        if (nombre %in% privadas) {
          resultado <- .fila_magnitud_texto_dbi(
            resultado, campo, nombre, "omitido_por_privacidad",
            motivo_privacidad, metadatos_privados, base = NULL
          )
          next
        }
        resultado <- .fila_magnitud_texto_dbi(
          resultado, campo, nombre, "no_disponible", motivo,
          metadatos_campo, base = base
        )
      }
      resultado
    }
    pares <- .pares_texto_canonicos_dbi(valores, cuentas)
    presentes_campo <- sum(pares$cuentas[!is.na(pares$analizables)])
    hecho <- function(clase, n_usables = NA_real_, desglose = NULL) {
      hechos[[campo]] <<- c(list(
        clase = clase, n_validos = presentes_campo, n_usables = n_usables
      ), as.list(desglose))
    }
    # La convencion decimal la calculo la regla de ausencia sobre los mismos
    # pares, con la misma funcion; si no la adjunto (cota), se calcula aca.
    convencion <- crudos$convencion
    if (length(convencion) != 1L || is.na(convencion)) {
      convencion <- .convencion_pares_texto_dbi(pares)
    }
    sentinelas_campo <- .sentinelas_de_columna(sentinelas_numericos, campo)
    # El tipo y la convencion decimal se deciden sin las celdas declaradas, como
    # en la memoria, que los decide sobre la columna con esas celdas vacias; las
    # magnitudes las leen con su regla.
    pares_tipo <- .pares_sin_declaradas_dbi(pares, sentinelas_campo, cadenas_campo)
    if (!identical(pares_tipo$analizables, pares$analizables)) {
      convencion <- .convencion_pares_texto_dbi(pares_tipo)
    }
    cota <- base$metadatos$cota %||% .COTA_CARDINALIDAD_AUSENCIA_DBI
    truncado <- isTRUE(base$metadatos$n_distintos_crudos > cota) ||
      (!isTRUE(base$ok) && length(base$decision$motivo) == 1L &&
         grepl(
           "La cardinalidad de valores crudos supera la cota",
           as.character(base$decision$motivo), fixed = TRUE, useBytes = TRUE
         ))
    # Si la consulta leyo todas las filas de la columna, los pares estan
    # completos aunque sean mas que la cota.
    n_columna <- suppressWarnings(as.numeric(.numero_dbi(n_total)))
    if (truncado && identical(universo, "tabla_completa") &&
        length(n_columna) == 1L && isTRUE(sum(pares$cuentas) == n_columna)) {
      truncado <- FALSE
    }
    if (truncado) {
      decision <- .decision_truncada_texto_dbi(
        pares_tipo, if (identical(universo, "tabla_completa")) n_total else NA,
        limite, convencion, cota
      )
      if (identical(decision$accion, "base")) next
      hecho(NA_character_)
      resultados[[i]] <- declarar(resultado, decision$motivo)
      next
    }
    filas <- sum(pares$cuentas)
    if (filas <= limite) {
      # Hasta el limite, `perfilar()` lee la columna entera: se reconstruye
      # con las cuentas (a lo sumo `limite` filas) y la resume la memoria.
      contexto <- tryCatch(
        .contexto_decisiones_columna(
          rep(pares$valores, pares$cuentas), sentinelas_campo,
          muestra = Inf, cadenas_ausencia = cadenas_campo
        ),
        error = function(e) NULL
      )
      cuantitativo <- if (is.list(contexto)) contexto$cuantitativo else NULL
      tipo <- if (is.list(contexto) && is.list(contexto$fila)) {
        as.character(contexto$fila$tipo_inferido)
      } else NA_character_
      if (!is.list(cuantitativo) || !tipo %in% c("entero", "doble")) next
    } else {
      decision <- .decision_tipo_pares_dbi(
        pares_tipo$analizables, pares_tipo$cuentas, limite, convencion
      )
      decision <- .decision_con_pocos_valores_dbi(
        decision, pares, pares_tipo, limite, convencion
      )
      if (is.null(decision)) next
      numericos <- intersect(decision$tipos, c("entero", "doble"))
      if (!length(numericos)) next
      if (length(numericos) < length(decision$tipos)) {
        hecho(NA_character_)
        resultados[[i]] <- declarar(
          resultado, .motivo_decision_muestra_texto_dbi(decision)
        )
        next
      }
      resumenes <- lapply(numericos, function(tipo) {
        tryCatch(
          .resumen_ponderado_texto_dbi(
            pares$analizables, pares$cuentas, tipo, convencion,
            sentinelas_campo, cadenas_campo
          ),
          error = function(e) NULL
        )
      })
      if (any(vapply(resumenes, is.null, logical(1L)))) next
      if (length(resumenes) > 1L &&
          !identical(resumenes[[1L]], resumenes[[2L]])) {
        # `entero` y `doble` son los dos posibles y no dan las mismas cifras
        # (la lectura de cada valor depende del tipo).
        decision$causas <- union(decision$causas, "decimal")
        hecho(NA_character_)
        resultados[[i]] <- declarar(
          resultado, .motivo_decision_muestra_texto_dbi(decision)
        )
        next
      }
      cuantitativo <- resumenes[[1L]]
    }
    estado_memoria <- as.character(
      cuantitativo$estado_resumen_cuantitativo %||% NA_character_
    )
    n_resumidos <- suppressWarnings(as.numeric(cuantitativo$n_resumidos))
    if (length(n_resumidos) != 1L || !is.finite(n_resumidos)) {
      # La rama sin valores utiles del resumen de la memoria no publica
      # `n_resumidos`: cero valores entraron a las magnitudes.
      n_resumidos <- if (estado_memoria %in% c(
        "sin_valores", "sin_valores_utilizables"
      )) 0 else NA_real_
    }
    if (identical(estado_memoria, "omitidos_precision")) {
      # Los enteros que el doble no sostiene son valores de la columna: la
      # cuenta que decide `sin_valores` y el desvio es la de los presentes que
      # no son centinelas ni ilegibles.
      presentes <- sum(pares$cuentas[!is.na(pares$analizables)])
      excluidos <- suppressWarnings(as.numeric(
        cuantitativo$n_valores_excluidos_resumen
      ))
      if (length(excluidos) == 1L && is.finite(excluidos)) {
        n_resumidos <- presentes - excluidos
      }
    }
    valores_m <- list(
      minimo = cuantitativo$minimo, maximo = cuantitativo$maximo,
      media = cuantitativo$media, mediana = cuantitativo$mediana,
      desvio = cuantitativo$desvio, n_ceros = cuantitativo$n_ceros,
      n_negativos = cuantitativo$n_negativos
    )
    for (nombre in pedidas) {
      if (!nombre %in% names(resultado$fila)) next
      if (nombre %in% privadas) {
        resultado$fila[[nombre]] <- NA_real_
        # La consulta de la magnitud privada no se emitio: `sql` y
        # `consulta_id` van vacios, como en la columna numerica hermana.
        resultado <- .fila_magnitud_texto_dbi(
          resultado, campo, nombre, "omitido_por_privacidad",
          motivo_privacidad, metadatos_privados, base = NULL
        )
        next
      }
      valor <- valores_m[[nombre]]
      finito <- !is.null(valor) && length(valor) == 1L && !is.na(valor) &&
        is.finite(suppressWarnings(as.numeric(valor)))
      if (finito) {
        # Un conteo `integer` de la memoria conserva su clase.
        resultado$fila[[nombre]] <- if (is.integer(valor)) valor else
          as.numeric(valor)
        resultado <- .estado_magnitud_texto_dbi(
          resultado, campo, nombre, "calculado", NA_character_,
          metadatos_campo, base, n_resumidos, es_muestreado, n_total
        )
      } else {
        resultado$sin_cifra_memoria <- c(resultado$sin_cifra_memoria, nombre)
        resultado$fila[[nombre]] <- NA_real_
        resultado <- .estado_magnitud_texto_dbi(
          resultado, campo, nombre, "no_disponible", paste0(
            "La memoria no publica `", nombre, "` para esta columna (estado `",
            estado_memoria, "`); no se publica una cifra distinta."
          ),
          metadatos_campo, base, n_resumidos, es_muestreado, n_total
        )
      }
    }
    # Lo que lee la cuenta de excluidos (`.columnas_ausencia_resumen_dbi()`):
    # los valores que entraron en las magnitudes, contados exactos sobre los
    # pares, y la cifra de la memoria. Se leyeron todos los valores, asi que la
    # cuenta queda establecida aunque las magnitudes pedidas sean privadas.
    resultado$n_medibles <- n_resumidos
    resultado$finitud_vista <- TRUE
    resultado$excluidos_texto <- suppressWarnings(as.numeric(
      cuantitativo$n_valores_excluidos_resumen
    ))
    # Sin ningun valor que entre en las magnitudes, que hay entre los no
    # nulos, en clases disjuntas: lo dice el motivo.
    desglose <- if (isTRUE(n_resumidos == 0)) {
      .desglose_sin_utilizables_texto_dbi(
        pares$valores, pares$cuentas, cadenas_campo, sentinelas_campo,
        convencion
      )
    } else NULL
    hecho("numerica", n_resumidos, desglose)
    hechos[[campo]]$estado_memoria <- estado_memoria
    resultados[[i]] <- resultado
    con_magnitudes <- c(con_magnitudes, campo)
  }
  list(resultados = resultados, con_magnitudes = con_magnitudes,
       hechos = hechos)
}

.politicas_faltantes_dbi <- function(
    conexion, campos, prototipo, tipos_declarados, tipos_motor,
    es_numerico, sentinelas_numericos, cadenas_ausencia,
    sin_universo = character(), con_regla = character(),
    para_exclusion = FALSE, texto_guardado = character()) {
  senas <- .senas_conexion_dbi(conexion)
  # `texto_guardado`: las columnas de SQLite de afinidad numerica que guardan
  # texto (`.columnas_texto_guardado_perfil_dbi()`). Su cuenta es la de una
  # columna de texto sobre el texto de SQLite, como `perfilar()` sobre esa
  # lectura: la politica es la textual y la consulta agrupa
  # `.expresion_texto_guardado_dbi()`.
  # `para_exclusion`: la politica que saca los centinelas declarados de las
  # magnitudes del resumen (ver `.condicion_centinelas_declarados_dbi()`). Es la
  # misma regla que la cuenta, salvo que una regla de `aplicabilidad` que el
  # motor no cuenta (`sin_universo`) no la declina: la exclusion vale dentro de
  # ella.
  # La forma por columna se selecciona dentro del bucle: cada campo con la suya.
  declaracion_sentinelas <- sentinelas_numericos
  declaracion_cadenas <- cadenas_ausencia
  politica_de <- function(campo) {
    s <- .sentinelas_de_columna(declaracion_sentinelas, campo)
    c_ <- .cadenas_de_columna(declaracion_cadenas, campo)
    list(
      sentinelas = .numeros_na(s),
      declarados = .sentinelas_numericos_declarados(s),
      cadenas = c_,
      declarados_texto = .minusculas_para_comparar(c_)
    )
  }
  if (!.es_ausencias_por_columna(declaracion_sentinelas) &&
      !.es_ausencias_por_columna(declaracion_cadenas)) {
    fija <- politica_de(NA_character_)
    politica_de <- function(campo) fija
  }
  nombres <- stats::setNames(seq_along(campos), campos)
  salida <- stats::setNames(vector("list", length(campos)), campos)
  for (campo in campos) {
    politica <- politica_de(campo)
    sentinelas <- politica$sentinelas
    declarados <- politica$declarados
    cadenas_ausencia <- politica$cadenas
    declarados_texto <- politica$declarados_texto
    posicion <- nombres[[campo]]
    prototipo_campo <- .atributo_columna_dbi(prototipo, campo, posicion)
    tipo_declarado <- .atributo_columna_dbi(
      tipos_declarados, campo, posicion
    )
    tipo_motor <- .atributo_columna_dbi(tipos_motor, campo, posicion)
    tipo <- if (length(tipo_declarado) == 1L && !is.na(tipo_declarado)) {
      tipo_declarado
    } else if (length(tipo_motor) == 1L && !is.na(tipo_motor)) {
      tipo_motor
    } else {
      NA_character_
    }
    if (!isTRUE(para_exclusion) && campo %in% sin_universo) {
      salida[[campo]] <- list(
        exacta = FALSE, parcial = FALSE, clase = NA_character_,
        candidatos = numeric(), textuales = character(), numericos = numeric(),
        motivo = "La aplicabilidad de la columna se decide sobre la muestra."
      )
      next
    }
    # Un controlador puede traer una columna binaria como texto (RMySQL declara
    # `VAR_STRING` para un `VARBINARY`): el tipo del motor manda, porque las
    # funciones de texto del motor no aceptan esa columna.
    guarda_texto <- !isTRUE(para_exclusion) && campo %in% texto_guardado
    es_texto <- (.faltantes_dbi_tipo_texto(prototipo_campo, tipo) ||
                   guarda_texto) &&
      !.faltantes_dbi_tipo_binario(tipo_motor)
    es_fecha <- inherits(prototipo_campo, c("Date", "POSIXt")) ||
      (length(tipo) == 1L && !is.na(tipo) && grepl(
        "date|time|timestamp", .minusculas_ascii(as.character(tipo)),
        useBytes = TRUE
      ))
    clase_ausencia <- .clase_comparacion_ausencia(
      prototipo_campo, tipo_motor, senas
    )
    integer64 <- inherits(prototipo_campo, "integer64") ||
      (length(tipo) == 1L && !is.na(tipo) && grepl(
        "bigint|int64", .minusculas_ascii(as.character(tipo)),
        useBytes = TRUE
      ) && !grepl("postgres|pqconnection", senas, useBytes = TRUE))
    if (es_texto) {
      todos <- .cadenas_ausencia_columna(character(), cadenas_ausencia)
      candidatos <- todos
      soportado <- .faltantes_dbi_motor_texto(senas)
      salida[[campo]] <- list(
        exacta = soportado && length(candidatos) > 0L,
        parcial = FALSE, no_ascii = FALSE,
        clase = "textual", clase_ausencia = clase_ausencia,
        candidatos = c(candidatos, sentinelas),
        textuales = candidatos, numericos = sentinelas,
        # Lo declarado tal como lo recibe `perfilar()`: el pliegue en R lo
        # pasa al mismo detector, que lo normaliza igual que a la columna.
        cadenas = cadenas_ausencia,
        # Las columnas de la tabla: con ellas se sabe si `perfilar()` infiere
        # el tipo sobre la tabla entera (ver
        # `.filas_regla_columna_ausencia_dbi()`).
        columnas_tabla = length(campos),
        declarados_texto = declarados_texto,
        normalizador = NULL,
        convencion = NA_character_,
        tipo_motor = tipo_motor,
        texto_guardado = guarda_texto,
        motivo = if (!soportado) {
          "El motor no tiene una comparacion binaria textual disponible."
        } else {
          NA_character_
        }
      )
      next
    }
    es_numero <- isTRUE(es_numerico[[posicion]]) || is.numeric(prototipo_campo)
    # Un centinela desde 2^53 no se puede comparar pasando la columna a doble:
    # `9007199254740993` redondea a `9007199254740992` y contaba como centinela
    # (medido en SQLite: 4 celdas donde `perfilar()` cuenta 1). Ahi la
    # comparacion es entre enteros, sin conversion; en un entero de 64 bits,
    # siempre. SQLite compara un entero con
    # un real sin perder cifras, asi que vale para toda columna numerica suya.
    # El entero de 64 bits se reconoce tambien por su tipo: MySQL y MariaDB lo
    # leen como texto en esta via y su prototipo no lo dice (medido: con `2^53`
    # declarado salia tambien su vecino).
    de_64_bits <- function(x) {
      length(x) == 1L && !is.na(x) && grepl(
        "bigint|int64|integer64", .minusculas_ascii(as.character(x)),
        useBytes = TRUE
      )
    }
    # Un entero de mas de 64 bits y un decimal tampoco pasan por el doble: el
    # vecino del centinela es otro numero.
    mas_ancho <- function(x) {
      length(x) == 1L && !is.na(x) && grepl(
        "^u?hugeint|^u?int128|^ubigint|^uint64", .minusculas_ascii(as.character(x)),
        perl = TRUE
      )
    }
    decimal <- .tipo_decimal_o_moneda_dbi(tipo_motor) ||
      .tipo_decimal_o_moneda_dbi(tipo)
    entera <- length(sentinelas) && (isTRUE(integer64) || (
      any(abs(sentinelas) >= 2^53) && (
        grepl("sqlite", senas, useBytes = TRUE) ||
          mas_ancho(tipo) || mas_ancho(tipo_motor) || decimal ||
          (.es_mysql_dbi(senas) && (de_64_bits(tipo) || de_64_bits(tipo_motor)))
      )
    ) || .decimal_sin_doble_dbi(senas, tipo_motor, sentinelas))
    # Un tipo de 4 bytes con centinelas declarados se compara con el `float32`
    # del centinela: la celda guarda ese numero (`-9.9` es
    # `-9.8999996185302734`), y contra el doble declarado no coincide. Es la
    # regla con que la muestra alinea esas celdas
    # (`.ajustar_sentinelas_real_dbi()`). Vale donde el motor entrega la celda
    # ensanchada a doble: DuckDB, MySQL, MariaDB y SQL Server. PostgreSQL lee su
    # `real` por la forma decimal corta y compara por ahi.
    real <- !isTRUE(entera) && length(declarados) > 0L && (
      grepl("duckdb", senas, fixed = TRUE, useBytes = TRUE) ||
        .es_mysql_dbi(senas) || .es_transact_sql_dbi(senas)
    ) && (.tipo_real_dbi(tipo_motor, senas) || .tipo_real_dbi(tipo, senas))
    if (!es_numero || es_fecha || !length(sentinelas)) {
      motivo <- if (es_fecha) {
        "Date y POSIXt no cuentan centinelas numericos en R."
      } else if (!es_numero && !es_texto) {
        es_difftime <- inherits(prototipo_campo, "difftime") ||
          (length(tipo) == 1L && !is.na(tipo) && grepl(
            "interval", .minusculas_ascii(as.character(tipo)),
            useBytes = TRUE
          ))
        if (es_difftime) {
          "El tipo de la columna no estuvo disponible para decidir una politica exacta."
        } else {
          .motivo_sin_agregados_cuantitativos_dbi(
            conexion, prototipo_campo, tipo
          )
        }
      } else {
        "No hay centinelas numericos aplicables a esta columna."
      }
      salida[[campo]] <- list(
        exacta = FALSE, parcial = FALSE,
        clase = if (es_texto) "textual" else "numerica",
        candidatos = numeric(), textuales = character(), numericos = numeric(),
        # Nada que contar, y no algo que no se pudo: una columna numerica sin
        # ningun centinela aplicable, una logica o una que llega como fecha, que
        # no tienen centinelas. SQLite no tiene tipo logico: un prototipo logico
        # sin filas es una columna sin tipo. En MySQL y MariaDB una fecha con
        # `0000-00-00` llega como texto, y esa cadena se puede declarar.
        sin_candidatas = (inherits(prototipo_campo, c("Date", "POSIXt")) &&
                            !.es_mysql_dbi(senas)) ||
          !es_fecha && (
          (es_numero && !length(sentinelas)) ||
            (is.logical(prototipo_campo) &&
               !grepl("sqlite", senas, fixed = TRUE, useBytes = TRUE) &&
               length(tipo) == 1L && !is.na(tipo) &&
               grepl("^(bool|bit|logical|-7$)", .minusculas_ascii(
                 trimws(as.character(tipo))
               ), perl = TRUE))
        ),
        motivo = motivo
      )
      next
    }
    salida[[campo]] <- list(
      exacta = TRUE, parcial = FALSE, clase = "numerica",
        clase_ausencia = clase_ausencia,
      candidatos = sentinelas, textuales = character(), numericos = sentinelas,
      declarados = length(declarados) > 0L,
      tipo = tipo,
      decimal = decimal,
      comparacion = if (isTRUE(entera)) "entera" else if (isTRUE(real)) {
        "real"
      } else "doble",
      literales = vapply(sentinelas, .faltantes_dbi_literal_numerico,
                         character(1L), senas = senas, USE.NAMES = FALSE),
      motivo = NA_character_, normalizador = NULL
    )
  }
  for (campo in names(salida)) {
    policy <- salida[[campo]]
    if (!is.list(policy)) next
    posicion <- nombres[[campo]]
    prototipo_campo <- .atributo_columna_dbi(prototipo, campo, posicion)
    tipo_motor <- .atributo_columna_dbi(tipos_motor, campo, posicion)
    tipo_declarado <- .atributo_columna_dbi(
      tipos_declarados, campo, posicion
    )
    tipo <- if (length(tipo_declarado) == 1L && !is.na(tipo_declarado)) {
      tipo_declarado
    } else if (length(tipo_motor) == 1L && !is.na(tipo_motor)) {
      tipo_motor
    } else {
      NA_character_
    }
    regla <- .regla_ausencia(
      columna = campo,
      clase = .clase_comparacion_ausencia(
        prototipo = prototipo_campo, tipo_motor = tipo, senas = senas
      ),
      cadenas_ausencia = .cadenas_de_columna(
        declaracion_cadenas, campo
      ),
      sentinelas_numericos = .sentinelas_de_columna(
        declaracion_sentinelas, campo
      )
    )
    policy$regla <- regla
    # `con_regla`: las columnas cuya expresion lleva adentro una regla de
    # `aplicabilidad`. La consulta que agrupa sus valores ve solo las filas donde
    # se cumple: alcanza para contar, pero no dice como esta escrita la ausencia
    # en las demas, que es lo que necesitan los duplicados.
    policy$parte_de_la_columna <- campo %in% con_regla
    salida[[campo]] <- policy
  }
  salida
}

# Las dos cuentas de vecinos de los candidatos `indices`: los distintos y las filas.
.nombres_vecinos_dbi <- function(indices) {
  paste0(c("vecinos_distintos", "vecinos_filas"), rep(indices, each = 2L))
}

.aliases_faltantes_dbi <- function(policy, alias, numero, posicion,
                                   conexion = NULL, incluir_guardas = TRUE,
                                   incluir_distintos = TRUE) {
  if (!is.list(policy) || !isTRUE(policy$exacta)) return(NULL)
  salida <- list(
    total = .alias_agregado_dbi(alias, numero, posicion, "fd_total"),
    validos = .alias_agregado_dbi(alias, numero, posicion, "fd_validos")
  )
  if (isTRUE(incluir_distintos)) {
    salida$distintos <- .alias_agregado_dbi(
      alias, numero, posicion, "fd_distintos"
    )
  }
  if (identical(policy$clase, "numerica") && isTRUE(incluir_guardas)) {
    salida$minimo <- .alias_agregado_dbi(alias, numero, posicion, "fd_min")
    salida$maximo <- .alias_agregado_dbi(alias, numero, posicion, "fd_max")
    salida$minimo_sin <- .alias_agregado_dbi(
      alias, numero, posicion, "fd_min_sin"
    )
    salida$maximo_sin <- .alias_agregado_dbi(
      alias, numero, posicion, "fd_max_sin"
    )
    salida$frecuencia_moda <- .alias_agregado_dbi(
      alias, numero, posicion, "fd_frecuencia_moda"
    )
    salida$frecuencia_segunda <- .alias_agregado_dbi(
      alias, numero, posicion, "fd_frecuencia_segunda"
    )
    salida$n_frecuencias_moda <- .alias_agregado_dbi(
      alias, numero, posicion, "fd_n_frecuencias_moda"
    )
    salida$n_valores <- .alias_agregado_dbi(
      alias, numero, posicion, "fd_n_valores"
    )
    salida$n_no_enteras <- .alias_agregado_dbi(
      alias, numero, posicion, "fd_n_no_enteras"
    )
    top <- lapply(seq_len(.TOPE_SALTO_FRECUENCIAS + 1L), function(i) {
      .alias_agregado_dbi(alias, numero, posicion, paste0("fd_top", i))
    })
    names(top) <- paste0("top", seq_along(top))
    salida$top <- top
    # Los vecinos de cada candidato, dos cuentas por cada uno:
    # `.vecinos_de_centinelas()` con los datos en el motor.
    n_candidatos <- length(policy$candidatos)
    salida$vecinos <- stats::setNames(lapply(
      paste0("fd_v", c("d", "f"), rep(seq_len(n_candidatos), each = 2L)),
      function(nombre) .alias_agregado_dbi(alias, numero, posicion, nombre)
    ), .nombres_vecinos_dbi(seq_len(n_candidatos)))
  }
  if (identical(policy$clase, "textual") && length(policy$numericos)) {
    salida$ambiguos <- .alias_agregado_dbi(
      alias, numero, posicion, "fd_ambiguos"
    )
    if (isTRUE(policy$no_ascii)) {
      salida$no_ascii <- .alias_agregado_dbi(
        alias, numero, posicion, "fd_no_ascii"
      )
    }
  }
  indices_candidatos <- if (identical(policy$clase, "textual")) {
    # El total se cuenta como una union. Solo hacen falta las abreviaturas que
    # pueden abrir la guarda de vocabulario; el resto no participa en una
    # decision posterior.
    which(policy$candidatos %in% .cadenas_na_ambiguas &
      !(policy$candidatos %in% policy$declarados_texto))
  } else if (isTRUE(policy$declarados)) {
    integer()
  } else {
    seq_along(policy$candidatos)
  }
  candidatos <- lapply(seq_along(policy$candidatos), function(i) {
    .alias_agregado_dbi(alias, numero, posicion, paste0("fd_c", i))
  })
  names(candidatos) <- as.character(seq_along(candidatos))
  salida$candidatos <- candidatos
  salida$indices_candidatos <- indices_candidatos
  salida
}

.resultado_faltantes_lote_dbi <- function(consulta, sql, aliases, metadatos) {
  leer <- function(alias) {
    .resultado_lote_dbi(consulta, sql, alias, metadatos)
  }
  indices_candidatos <- aliases$indices_candidatos %||%
    seq_along(aliases$candidatos)
  candidatos <- lapply(
    aliases$candidatos[as.character(indices_candidatos)], leer
  )
  names(candidatos) <- as.character(indices_candidatos)
  salida <- list(
    total = leer(aliases$total), candidatos = candidatos,
    validos = leer(aliases$validos),
    sql = sql, metadatos = metadatos
  )
  if (!is.null(aliases$distintos)) {
    salida$distintos <- leer(aliases$distintos)
  }
  if (!is.null(aliases$ambiguos)) salida$ambiguos <- leer(aliases$ambiguos)
  if (!is.null(aliases$no_ascii)) salida$no_ascii <- leer(aliases$no_ascii)
  if (!is.null(aliases$minimo)) {
    for (nombre in c(
      "minimo", "maximo", "minimo_sin", "maximo_sin",
      "frecuencia_moda", "n_valores", "n_no_enteras"
    )) {
      salida[[nombre]] <- leer(aliases[[nombre]])
    }
    if (is.list(aliases$top)) {
      salida$top <- lapply(aliases$top, leer)
    }
  }
  requeridos <- c(list(salida$total), salida$candidatos,
                  list(salida$validos))
  if (!is.null(salida$distintos)) {
    requeridos <- c(requeridos, list(salida$distintos))
  }
  if (!is.null(aliases$ambiguos)) requeridos <- c(
    requeridos, list(salida$ambiguos)
  )
  if (!is.null(aliases$no_ascii)) requeridos <- c(
    requeridos, list(salida$no_ascii)
  )
  if (!is.null(aliases$minimo)) {
    requeridos <- c(
      requeridos,
      salida[c(
        "minimo", "maximo", "minimo_sin", "maximo_sin",
        "frecuencia_moda", "n_valores", "n_no_enteras"
      )]
    )
    if (is.list(aliases$top)) requeridos <- c(
      requeridos, salida$top
    )
  }
  # Una fila puede llegar con los primeros alias y fallar al leer los demas.
  # No alcanza con que el total y los candidatos parezcan validos: todos los
  # campos que pidio la consulta deben estar presentes para publicar la cuenta.
  salida$ok <- all(vapply(
    requeridos, function(x) isTRUE(x$ok), logical(1L)
  ))
  salida
}

.resultado_faltantes_desde_resultado_dbi <- function(resultado, aliases,
                                                    metadatos = list()) {
  if (is.null(aliases)) return(NULL)
  consulta <- list(
    ok = isTRUE(resultado$ok),
    datos = if (isTRUE(resultado$ok)) resultado$datos else NULL,
    motivo = resultado$motivo %||% "La consulta de agregados no se emitio.",
    consulta_id = resultado$consulta_id %||% NA_integer_
  )
  .resultado_faltantes_lote_dbi(
    consulta, resultado$sql %||% NA_character_, aliases, metadatos
  )
}

# Si un decimal de PostgreSQL se compara con sus centinelas sin pasarlo a doble. Convertir
# cada celda costaba mas que todo lo demas: la condicion va en cada agregado de la
# columna, y con cuatro sobre 4,5 millones de filas llevaba el resumen de 7 a 25
# segundos. Con hasta quince cifras declaradas, dos decimales distintos son dos dobles
# distintos, y la celda es igual al centinela si y solo si su doble lo es, siempre que el
# centinela se escriba con esas cifras.
.decimal_sin_doble_dbi <- function(senas, tipo_motor, sentinelas) {
  if (!grepl("postgres|pqconnection", senas, useBytes = TRUE) ||
      length(tipo_motor) != 1L || is.na(tipo_motor)) return(FALSE)
  precision <- sub("^(numeric|decimal)\\(([0-9]+)(,[0-9]+)?\\)$", "\\2",
                   .minusculas_ascii(gsub(" ", "", tipo_motor, fixed = TRUE)), perl = TRUE)
  precision <- if (grepl("^[0-9]+$", precision)) as.numeric(precision) else Inf
  valores <- as.numeric(sentinelas)
  precision <= 15 && all(is.finite(valores)) &&
    all(as.numeric(format(valores, digits = 15, scientific = FALSE, trim = TRUE)) == valores)
}

.compilar_primitivas_ausencia_sql <- function(
    conexion, policy, columna, aliases, tabla_fuente,
    solo_guardas = FALSE, columna_original = columna,
    columna_normalizada = NULL, columna_numerica = NULL,
    comparar_double_original = FALSE, peso = NULL,
    solo_condicion = FALSE) {
  # `solo_condicion`: devuelve la condicion "la celda es un centinela numerico"
  # y nada mas. Es la que cuenta y la que excluye: una regla, dos usos.
  if ((is.null(aliases) && !isTRUE(solo_condicion)) ||
      !isTRUE(policy$exacta)) return(character())
  senas <- .senas_conexion_dbi(conexion)
  es_texto <- identical(policy$clase, "textual")
  normalizador <- if (es_texto) {
    if (is.null(columna_normalizada)) {
      gsub("\\{columna\\}", columna, policy$normalizador)
    } else columna_normalizada
  } else columna
  normalizador_original <- if (es_texto && !is.null(columna_normalizada)) {
    gsub("\\{columna\\}", columna_original, policy$normalizador)
  } else normalizador
  numerico_texto <- if (es_texto) {
    columna_numerica %||%
      .expresion_numerica_texto_faltantes_dbi(conexion, normalizador)
  } else {
    tipo <- policy$tipo %||% NA_character_
    postgres <- grepl("postgres|pqconnection", senas, useBytes = TRUE)
    exacta <- postgres && (
      isTRUE(comparar_double_original) ||
        .es_lectura_double_exacta_dbi(columna)
    )
    doble <- .tipo_declarado_float8_dbi(tipo, conexion)
    if (exacta || isTRUE(doble) || identical(policy$comparacion, "entera")) {
      if (isTRUE(comparar_double_original)) columna_original else columna
    } else {
      paste0("CAST(", columna, " AS ",
             .tipo_numerico_texto_faltantes_dbi(senas), ")")
    }
  }
  literal_de <- function(valor, exacto_txt = NA_character_,
                         representable = TRUE) {
    # Un centinela declarado como `integer64` es sus cifras exactas: contra un
    # entero, ese es el literal; contra un doble, solo si el doble lo escribe
    # exacto, y si no, ninguna celda lo es.
    if (!is.na(exacto_txt)) {
      if (identical(policy$comparacion, "entera")) {
        return(list(
          valor = valor, literal = exacto_txt, exacto = FALSE, doble = FALSE
        ))
      }
      if (!isTRUE(representable)) {
        return(list(
          valor = valor, literal = NA_character_, exacto = FALSE, doble = FALSE
        ))
      }
    }
    if (identical(policy$comparacion, "entera")) {
      # Entero contra entero: el literal son las cifras exactas del centinela.
      # Uno con fraccion, o fuera del entero de 64 bits, no coincide con ningun
      # entero; SQLite ademas puede guardar reales en la misma columna y ahi
      # el literal de siempre compara exacto. En un decimal la fraccion se
      # compara con las cifras con que se escribe: `-9.1` y no su doble.
      # Uno mas ancho -2^63 en un `HUGEINT` o un `DECIMAL(38, 0)`- tambien va con
      # sus cifras, salvo en SQLite, que lo lee como un real.
      tope <- if (grepl("sqlite", senas, useBytes = TRUE)) 2^63 else 1e38
      entero <- is.finite(valor) && valor == trunc(valor) && abs(valor) < tope
      literal <- if (entero) {
        sprintf("%.0f", valor)
      } else if (grepl("sqlite", senas, useBytes = TRUE)) {
        .faltantes_dbi_literal_numerico(
          valor, senas = senas, conexion = conexion
        )
      } else if (isTRUE(policy$decimal) && is.finite(valor)) {
        format(valor, digits = 15, scientific = FALSE, trim = TRUE)
      } else NA_character_
      return(list(
        valor = valor, literal = literal, exacto = FALSE, doble = FALSE
      ))
    }
    if (identical(policy$comparacion, "real")) {
      # La columna va ensanchada a doble, como la entrega el motor, y el
      # literal es el `float32` del centinela, tambien ensanchado: los dos son
      # dobles exactos y la igualdad no depende de como redondea el motor al
      # convertir. Un centinela fuera del rango de 4 bytes no coincide con
      # ninguna celda.
      guardado <- if (is.finite(valor)) .real_dbi_a_doble(valor) else NA_real_
      literal <- if (length(guardado) == 1L && is.finite(guardado)) {
        .faltantes_dbi_literal_numerico(
          guardado, senas = senas, conexion = conexion
        )
      } else NA_character_
      return(list(
        valor = valor, literal = literal, exacto = FALSE, doble = FALSE
      ))
    }
    postgres <- grepl("postgres|pqconnection", senas, useBytes = TRUE)
    # En la consulta consolidada la lectura exacta llega como una columna de
    # una tabla derivada (`"x"`, sin `float8send()` a la vista), asi que no se
    # puede decidir por la expresion. El desarrollo decimal exacto de un double
    # finito sirve contra las dos lecturas: contra `numeric` compara exacto y
    # contra `double precision` vuelve al mismo double.
    finito <- postgres && is.finite(valor)
    cifras <- if (finito && valor != 0 && valor != trunc(valor)) {
      min(1074L, max(0L, 52L - as.integer(floor(log2(abs(valor))))))
    } else 0L
    infinito_exacto <- postgres && is.infinite(valor) &&
      (isTRUE(comparar_double_original) ||
       .es_lectura_double_exacta_dbi(columna))
    exacto <- (finito && cifras <= 1000L) || infinito_exacto
    if (isTRUE(comparar_double_original)) exacto <- FALSE
    literal <- .faltantes_dbi_literal_numerico(
      valor, senas = senas, conexion = conexion, exacto = exacto
    )
    list(
      valor = valor, literal = literal, exacto = exacto,
      doble = finito && cifras > 1000L
    )
  }
  exactitud <- .exactos_sentinelas(policy$numericos)
  literales_info <- lapply(seq_along(policy$numericos), function(j) {
    literal_de(
      as.numeric(policy$numericos[[j]]), exactitud$exactos[[j]],
      exactitud$representable[[j]]
    )
  })
  literales <- vapply(literales_info, `[[`, character(1L), "literal")
  if (length(literales_info) && any(vapply(
    literales_info, `[[`, logical(1L), "doble"
  ))) {
    # La representacion numerica exacta de PostgreSQL puede superar las mil
    # cifras decimales. El doble original es la comparacion de memoria; se
    # acota antes del CAST para que los infinitos numericos de la lectura exacta
    # no intenten convertirse a DOUBLE.
    columna_doble <- paste0(
      "CASE WHEN ", columna, " BETWEEN -1e308 AND 1e308 THEN CAST(",
      columna, " AS ", .tipo_numerico_texto_faltantes_dbi(senas), ") END"
    )
  } else {
    columna_doble <- numerico_texto
  }
  condiciones_textuales <- if (es_texto && length(policy$textuales)) {
    paste0(
      normalizador, " IN (",
      paste(vapply(
        policy$textuales,
        function(valor) as.character(.citar_texto_dbi(conexion, valor)),
        character(1L), USE.NAMES = FALSE
      ), collapse = ", "), ")"
    )
  } else character()
  # Un literal `NA` es un centinela que no puede coincidir con el tipo de la
  # columna: no entra en la lista.
  condiciones_numericas <- if (length(literales[!is.na(literales)])) {
    paste0(
      if (any(vapply(literales_info, `[[`, logical(1L), "doble"))) {
        columna_doble
      } else numerico_texto,
      " IN (", paste(literales[!is.na(literales)], collapse = ", "), ")"
    )
  } else character()
  if (isTRUE(solo_condicion)) return(condiciones_numericas)
  condiciones <- c(condiciones_textuales, condiciones_numericas)
  suma <- function(condicion) {
    if (is.null(peso)) {
      return(.suma_condicion_faltantes_dbi(condicion, senas))
    }
    if (grepl("sql server|microsoft sql|sqlserver|mssql", senas,
              useBytes = TRUE)) {
      return(paste0("SUM(IIF(", condicion, ", ", peso, ", 0))"))
    }
    paste0(
      "SUM(CASE WHEN ", condicion, " THEN ", peso, " ELSE 0 END)"
    )
  }
  if (isTRUE(solo_guardas)) {
    if (!identical(policy$clase, "numerica")) return(character())
    valor_columna <- if (isTRUE(comparar_double_original)) {
      columna_original
    } else columna
    sin_candidatos <- if (length(literales[!is.na(literales)])) paste0(
      valor_columna, " NOT IN (",
      paste(literales[!is.na(literales)], collapse = ", "), ")"
    ) else "TRUE"
    grupos <- paste0(
      "(SELECT ", valor_columna, " AS lupa_fd_valor, COUNT(*) AS lupa_fd_n",
      " FROM ", tabla_fuente, " WHERE ", columna,
      " IS NOT NULL GROUP BY ", valor_columna, ") lupa_fd_grupos"
    )
    tipo_policy <- if (length(policy$tipo) && !is.na(policy$tipo[[1L]])) {
      .minusculas_ascii(as.character(policy$tipo[[1L]]))
    } else ""
    como_numeric <- grepl(
      "postgres|pqconnection", senas, useBytes = TRUE
    ) && (grepl("numeric|decimal", tipo_policy, useBytes = TRUE) ||
      isTRUE(any(is.infinite(policy$numericos), na.rm = TRUE)))
    puede_no_finito <- grepl(
      "double|float|real", tipo_policy, useBytes = TRUE
    ) || como_numeric
    infinitos <- if (puede_no_finito) {
      .literales_infinito_dbi(conexion, como_numeric = como_numeric)
    } else NULL
    nan <- if (puede_no_finito) {
      .literal_nan_dbi(conexion, como_numeric = como_numeric)
    } else NULL
    no_entera <- paste0(
      valor_columna, " IS NOT NULL AND (",
      valor_columna, " <> FLOOR(", valor_columna, ")",
      if (length(infinitos)) paste0(
        " OR ", valor_columna, " IN (", paste(infinitos, collapse = ", "), ")"
      ) else "",
      if (!is.null(nan)) paste0(" OR ", valor_columna, " = ", nan) else "",
      ")"
    )
    top_sql <- function(posicion) {
      base <- paste0(
        "(SELECT lupa_fd_n FROM ", grupos,
        " ORDER BY lupa_fd_n DESC"
      )
      limite <- if (grepl(
        "sql server|microsoft sql|sqlserver|mssql", senas,
        useBytes = TRUE
      )) {
        paste0(
          " OFFSET ", .entero_sql_dbi(posicion - 1L),
          " ROWS FETCH NEXT 1 ROWS ONLY"
        )
      } else {
        paste0(" LIMIT 1 OFFSET ", .entero_sql_dbi(posicion - 1L))
      }
      paste0(base, limite, ")")
    }
    top <- vapply(seq_len(.TOPE_SALTO_FRECUENCIAS + 1L), function(i) {
      top_sql(i)
    }, character(1L), USE.NAMES = FALSE)
    top_con_alias <- vapply(seq_along(top), function(i) {
      paste0(top[[i]], " AS ", aliases$top[[paste0("top", i)]])
    }, character(1L), USE.NAMES = FALSE)
    guardas <- c(
      distintos = paste0(
        .conteo_sql_dbi(
          paste0("COUNT(DISTINCT ", valor_columna, ")"), senas
        ), " AS ", aliases$distintos
      ),
      minimo = paste0("MIN(", valor_columna, ") AS ", aliases$minimo),
      maximo = paste0("MAX(", valor_columna, ") AS ", aliases$maximo),
      minimo_sin = paste0("MIN(CASE WHEN ", sin_candidatos, " THEN ",
                          valor_columna, " ELSE NULL END) AS ",
                          aliases$minimo_sin),
      maximo_sin = paste0("MAX(CASE WHEN ", sin_candidatos, " THEN ",
                          valor_columna, " ELSE NULL END) AS ",
                          aliases$maximo_sin),
      n_valores = paste0(
        .contar_no_nulos_sql_dbi(valor_columna, senas), " AS ",
        aliases$n_valores
      ),
      n_no_enteras = paste0(
        .suma_condicion_faltantes_dbi(no_entera, senas), " AS ",
        aliases$n_no_enteras
      ),
      frecuencia_moda = paste0(top[[1L]], " AS ", aliases$frecuencia_moda),
      stats::setNames(top_con_alias, names(aliases$top)),
      .vecinos_centinelas_sql_dbi(
        policy$candidatos, valor_columna, sin_candidatos, senas, aliases$vecinos,
        con_bits = .cuenta_vecinos_con_bits_dbi(conexion)
      )
    )
    pedidos <- attr(aliases, "guardas_pedidas", exact = TRUE)
    if (is.null(pedidos)) pedidos <- names(guardas)
    return(unname(guardas[intersect(pedidos, names(guardas))]))
  }
  cuenta <- function(condicion, alias) paste0(
    suma(condicion), " AS ", alias
  )
  total <- if (length(condiciones)) {
    cuenta(paste0("(", paste(condiciones, collapse = ") OR ("), ")"),
           aliases$total)
  } else {
    paste0("0 AS ", aliases$total)
  }
  indices_candidatos <- aliases$indices_candidatos %||%
    seq_along(policy$candidatos)
  condiciones_candidatos <- if (length(indices_candidatos)) {
    vapply(indices_candidatos, function(i) {
      if (es_texto && i <= length(policy$textuales)) {
        paste0(
          normalizador, " = ", as.character(.citar_texto_dbi(
            conexion, policy$candidatos[[i]]
          ))
        )
      } else {
        info <- literales_info[[i - length(policy$textuales)]]
        if (is.na(info$literal)) "1 = 0" else paste0(
          if (isTRUE(info$doble)) columna_doble else numerico_texto,
          " = ", info$literal
        )
      }
    }, character(1L), USE.NAMES = FALSE)
  } else character()
  cuentas <- if (length(condiciones_candidatos)) {
    vapply(seq_along(condiciones_candidatos), function(i) {
      indice <- indices_candidatos[[i]]
      cuenta(
        condiciones_candidatos[[i]],
        aliases$candidatos[[as.character(indice)]]
      )
    }, character(1L), USE.NAMES = FALSE)
  } else character()
  expr_distintos <- if (es_texto) normalizador else {
    if (isTRUE(comparar_double_original)) columna_original else columna
  }
  expr_validos <- if (is.null(peso)) {
    .contar_no_nulos_sql_dbi(expr_distintos, senas)
  } else {
    suma(paste0(expr_distintos, " IS NOT NULL"))
  }
  expresiones <- c(total, cuentas)
  if (!is.null(aliases$distintos)) {
    expresiones <- c(
      expresiones,
      paste0(.conteo_sql_dbi(
        paste0("COUNT(DISTINCT ", expr_distintos, ")"), senas
      ), " AS ", aliases$distintos)
    )
  }
  expresiones <- c(expresiones, paste0(expr_validos, " AS ", aliases$validos))
  if (es_texto && !is.null(aliases$ambiguos)) {
    ambiguo <- .condicion_ambigua_numerica_texto_dbi(conexion, normalizador)
    expresiones <- c(
      expresiones,
      paste0(suma(ambiguo),
             " AS ", aliases$ambiguos)
    )
    if (!is.null(aliases$no_ascii)) {
      no_ascii <- .condicion_no_ascii_inexacta_texto_dbi(
        conexion, normalizador, normalizador_original
      )
      expresiones <- c(
        expresiones,
        paste0(suma(no_ascii),
               " AS ", aliases$no_ascii)
      )
    }
  }
  if (identical(policy$clase, "numerica") && !isTRUE(solo_guardas) &&
      !is.null(aliases$minimo)) {
    valor_columna <- if (isTRUE(comparar_double_original)) {
      columna_original
    } else columna
    sin_candidatos <- if (length(literales[!is.na(literales)])) paste0(
      valor_columna, " NOT IN (",
      paste(literales[!is.na(literales)], collapse = ", "), ")"
    ) else "1 = 1"
    grupos <- paste0(
      "(SELECT ", valor_columna, " AS lupa_fd_valor, COUNT(*) AS lupa_fd_n",
      " FROM ", tabla_fuente, " WHERE ", valor_columna,
      " IS NOT NULL GROUP BY ", valor_columna, ") lupa_fd_grupos"
    )
    tipo_policy <- if (length(policy$tipo) && !is.na(policy$tipo[[1L]])) {
      .minusculas_ascii(as.character(policy$tipo[[1L]]))
    } else ""
    como_numeric <- grepl(
      "postgres|pqconnection", senas, useBytes = TRUE
    ) && (grepl("numeric|decimal", tipo_policy, useBytes = TRUE) ||
      isTRUE(any(is.infinite(policy$numericos), na.rm = TRUE)))
    puede_no_finito <- grepl(
      "double|float|real", tipo_policy, useBytes = TRUE
    ) || como_numeric
    infinitos <- if (puede_no_finito) {
      .literales_infinito_dbi(conexion, como_numeric = como_numeric)
    } else NULL
    nan <- if (puede_no_finito) {
      .literal_nan_dbi(conexion, como_numeric = como_numeric)
    } else NULL
    no_entera <- paste0(
      valor_columna, " IS NOT NULL AND (",
      valor_columna, " <> FLOOR(", valor_columna, ")",
      if (length(infinitos)) paste0(
        " OR ", valor_columna, " IN (", paste(infinitos, collapse = ", "), ")"
      ) else "",
      if (!is.null(nan)) paste0(" OR ", valor_columna, " = ", nan) else "",
      ")"
    )
    top_sql <- function(posicion) {
      base <- paste0(
        "(SELECT lupa_fd_n FROM ", grupos,
        " ORDER BY lupa_fd_n DESC"
      )
      limite <- if (grepl(
        "sql server|microsoft sql|sqlserver|mssql", senas,
        useBytes = TRUE
      )) {
        paste0(
          " OFFSET ", .entero_sql_dbi(posicion - 1L),
          " ROWS FETCH NEXT 1 ROWS ONLY"
        )
      } else {
        paste0(" LIMIT 1 OFFSET ", .entero_sql_dbi(posicion - 1L))
      }
      paste0(base, limite, ")")
    }
    top <- vapply(seq_len(.TOPE_SALTO_FRECUENCIAS + 1L), function(i) {
      top_sql(i)
    }, character(1L), USE.NAMES = FALSE)
    top_con_alias <- vapply(seq_along(top), function(i) {
      paste0(top[[i]], " AS ", aliases$top[[paste0("top", i)]])
    }, character(1L), USE.NAMES = FALSE)
    expresiones <- c(
      expresiones,
      paste0("MIN(", valor_columna, ") AS ", aliases$minimo),
      paste0("MAX(", valor_columna, ") AS ", aliases$maximo),
      paste0("MIN(CASE WHEN ", sin_candidatos, " THEN ", valor_columna,
             " ELSE NULL END) AS ", aliases$minimo_sin),
      paste0("MAX(CASE WHEN ", sin_candidatos, " THEN ", valor_columna,
             " ELSE NULL END) AS ", aliases$maximo_sin),
      paste0(
        .contar_no_nulos_sql_dbi(valor_columna, senas), " AS ",
        aliases$n_valores
      ),
      paste0(
        .suma_condicion_faltantes_dbi(no_entera, senas), " AS ",
        aliases$n_no_enteras
      ),
      paste0(top[[1L]], " AS ", aliases$frecuencia_moda),
      stats::setNames(top_con_alias, names(aliases$top))
    )
  }
  expresiones
}

# `.vecinos_de_centinelas()` en SQL: los mismos vecinos -la misma ventana, sin los
# redondos ni los otros centinelas-, contados con dos agregados por candidato en la
# consulta de la guarda, que ya se emitia. La ventana va en un `CASE` de afuera porque un
# `DECIMAL(38, 0)` de SQL Server desborda al dividir un valor grande.
#
# `con_bits`: los distintos sin un `COUNT(DISTINCT)`, que le impide a PostgreSQL repartir
# la consulta entre procesos: con cuatro columnas de 4,5 millones de filas la triplicaba.
# La ventana tiene 401 enteros como maximo, y cada vecino prende el suyo. Solo se lee si
# la columna guarda nada mas que enteros (`n_no_enteras`), y ahi es la misma cuenta.
.vecinos_centinelas_sql_dbi <- function(candidatos, columna, sin_candidatos,
                                        senas, aliases, con_bits = FALSE) {
  redondeo <- .entero_sql_dbi(.REDONDEO_VECINOS_CENTINELA)
  partes <- lapply(seq_along(candidatos), function(i) {
    ventana <- vapply(
      .ventana_vecinos_centinela(candidatos[[i]]), .entero_sql_dbi, character(1L)
    )
    vecino <- function(valor) paste0(
      "CASE WHEN ", columna, " >= ", ventana[[1L]], " AND ", columna, " <= ",
      ventana[[2L]], " THEN CASE WHEN ", columna, " <> ", redondeo, " * FLOOR(",
      columna, " / ", redondeo, ") AND ", sin_candidatos, " THEN ", valor, " END END"
    )
    distintos <- if (isTRUE(con_bits)) {
      ancho <- diff(.ventana_vecinos_centinela(candidatos[[i]])) + 1
      paste0(
        "COALESCE(LENGTH(REPLACE(CAST(BIT_OR(", vecino(paste0(
          "CAST(B'1' AS bit(", .entero_sql_dbi(ancho), ")) >> CAST(", columna, " - (",
          ventana[[1L]], ") AS integer)"
        )), ") AS text), '0', '')), 0)"
      )
    } else paste0("COUNT(DISTINCT ", vecino(columna), ")")
    c(
      .conteo_sql_dbi(distintos, senas),
      .conteo_sql_dbi(paste0("COUNT(", vecino("1"), ")"), senas)
    )
  })
  stats::setNames(paste0(unlist(partes), " AS ", unlist(aliases)), names(aliases))
}

# Si los vecinos se cuentan con bits: en PostgreSQL desde la 9.6, la primera que reparte
# una consulta. Un servidor que solo habla su protocolo puede no tener `bit(n)`.
.cuenta_vecinos_con_bits_dbi <- function(conexion) {
  .es_postgresql_desde_dbi(conexion, 90600L)
}

# Si agrupar puede ocupar memoria del servidor sin tope. Hasta PostgreSQL 12, el resumen
# por hash no baja a disco, y el planificador lo elige por las filas que estima: en una
# tabla sin estadisticas cree que son pocas. Ordenar respeta `work_mem` y usa el disco. Si
# no se sabe la version, se supone que puede.
.agrupa_en_memoria_dbi <- function(conexion) {
  identical(.motor_faltantes_dbi(.senas_conexion_dbi(conexion)), "postgresql") &&
    !isTRUE(.version_servidor_postgresql_dbi(conexion) >= 130000L)
}

# Si el servidor es PostgreSQL y de esa version en adelante. Los que solo hablan su
# protocolo no cuentan, ni uno del que no se sabe la version.
.es_postgresql_desde_dbi <- function(conexion, version) {
  inherits(conexion, "PqConnection") &&
    !grepl("redshift|cockroach|yugabyte", .senas_conexion_dbi(conexion), perl = TRUE) &&
    isTRUE(.version_servidor_postgresql_dbi(conexion) >= version)
}

# La regla es la unica entrada publica del compilador. La politica conserva
# los detalles de dialecto y de tipo que ya resolvio el esquema; el compilador
# usa la tabla de efectos para decidir si esta parte de la regla participa en
# el campo solicitado y delega la escritura de las primitivas a una sola
# funcion.
.compilar_regla_ausencia_sql <- function(
    regla, columna_sql, conexion, esquema = NULL, policy = NULL,
    aliases = NULL, tabla_fuente = NULL, solo_guardas = FALSE,
    columna_original = columna_sql, columna_normalizada = NULL,
    columna_numerica = NULL, comparar_double_original = FALSE,
    peso = NULL, solo_condicion = FALSE) {
  if (!is.list(policy)) return(character())
  if (!is.list(regla)) {
    return(.compilar_primitivas_ausencia_sql(
      conexion, policy, columna_sql, aliases, tabla_fuente,
      solo_guardas = solo_guardas, columna_original = columna_original,
      columna_normalizada = columna_normalizada,
      columna_numerica = columna_numerica,
      comparar_double_original = comparar_double_original, peso = peso,
      solo_condicion = solo_condicion
    ))
  }
  campo <- "n_faltantes_disfrazados"
  if (!.regla_cuenta_disfrazados_ausencia(regla) &&
      !isTRUE(solo_condicion)) {
    return(character())
  }
  if (!.efecto_ausencia(
    regla, "centinela_declarado", campo, predeterminado = TRUE
  ) && !length(policy$numericos) && !length(policy$textuales)) {
    return(character())
  }
  .compilar_primitivas_ausencia_sql(
    conexion, policy, columna_sql, aliases, tabla_fuente,
    solo_guardas = solo_guardas, columna_original = columna_original,
    columna_normalizada = columna_normalizada,
    columna_numerica = columna_numerica,
    comparar_double_original = comparar_double_original, peso = peso,
    solo_condicion = solo_condicion
  )
}

.expresiones_faltantes_dbi <- function(
    conexion, policy, columna, aliases, tabla_fuente,
    solo_guardas = FALSE, columna_original = columna,
    columna_normalizada = NULL, columna_numerica = NULL,
    comparar_double_original = FALSE, peso = NULL,
    solo_condicion = FALSE) {
  regla <- if (is.list(policy)) policy$regla else NULL
  .compilar_regla_ausencia_sql(
    regla, columna, conexion, policy = policy, aliases = aliases,
    tabla_fuente = tabla_fuente, solo_guardas = solo_guardas,
    columna_original = columna_original,
    columna_normalizada = columna_normalizada,
    columna_numerica = columna_numerica,
    comparar_double_original = comparar_double_original, peso = peso,
    solo_condicion = solo_condicion
  )
}

.completar_guardas_faltantes_dbi <- function(
    conexion, tabla_fuente, campos, nombres_sql, politicas, agregados,
    resultados, presupuesto = NULL, alias = identity,
    nombres_sql_originales = nombres_sql,
    columnas_double_originales = character()) {
  if (!is.list(politicas) || !length(politicas) ||
      !is.list(agregados$faltantes)) return(agregados)
  for (campo in intersect(names(politicas), campos)) {
    policy <- politicas[[campo]]
    if (!isTRUE(policy$exacta) || !identical(policy$clase, "numerica") ||
        isTRUE(policy$declarados)) next
    base <- agregados$faltantes[[campo]]
    if (!is.list(base) || !isTRUE(base$ok) || !length(base$candidatos)) next
    cuentas <- vapply(base$candidatos, .numero_faltante_dbi, numeric(1L))
    if (anyNA(cuentas) || !any(cuentas > 0)) next
    indice <- match(campo, campos)
    aliases <- .aliases_faltantes_dbi(
      policy, alias, 9999L, indice, conexion, incluir_guardas = TRUE,
      incluir_distintos = TRUE
    )
    aliases$columna_original <- nombres_sql_originales[[campo]] %||%
      nombres_sql[[campo]]
    aliases$comparar_double_original <- campo %in%
      as.character(columnas_double_originales)
    fila <- if (length(resultados) && is.list(resultados[[campo]])) {
      resultados[[campo]]$fila
    } else NULL
    reutilizables <- c("minimo", "maximo", "frecuencia_moda")
    guardados <- list()
    if (is.list(fila)) {
      for (nombre in reutilizables) {
        valor <- fila[[nombre]]
        if (length(valor) == 1L && !is.na(valor)) {
          guardados[[nombre]] <- list(
            ok = TRUE, valor = valor, motivo = NA_character_,
            sql = NA_character_, metadatos = list()
          )
        }
      }
    }
    pedidos <- setdiff(
      c("distintos", "minimo", "maximo", "minimo_sin", "maximo_sin",
        "frecuencia_moda", "n_valores", "n_no_enteras",
        names(aliases$top)), names(guardados)
    )
    # Solo los vecinos de los candidatos que estan en la columna.
    vecinos <- .nombres_vecinos_dbi(names(cuentas)[cuentas > 0])
    pedidos <- c(pedidos, vecinos)
    attr(aliases, "guardas_pedidas") <- pedidos
    expresiones <- .expresiones_faltantes_dbi(
      conexion, policy, nombres_sql[[campo]], aliases, tabla_fuente,
      solo_guardas = TRUE,
      columna_original = aliases$columna_original,
      comparar_double_original = isTRUE(aliases$comparar_double_original)
    )
    if (length(expresiones)) {
      sql <- paste0(
        "SELECT ", paste(expresiones, collapse = ", "),
        " FROM ", tabla_fuente
      )
      usadas_antes <- if (is.null(presupuesto)) 0 else presupuesto$usadas
      consulta <- .consultar_dbi(
        conexion, sql, presupuesto, etapa = "conteos"
      )
      if (!is.null(presupuesto) && presupuesto$usadas > usadas_antes) {
        presupuesto$guardas_faltantes_emitidas <-
          (presupuesto$guardas_faltantes_emitidas %||% 0L) + 1L
      } else if (!isTRUE(consulta$ok) && !is.null(presupuesto) &&
                 identical(as.character(consulta$motivo),
                           .motivo_presupuesto_dbi(presupuesto))) {
        presupuesto$guardas_faltantes_bloqueadas <-
          (presupuesto$guardas_faltantes_bloqueadas %||% 0L) + 1L
      }
      top_guardados <- list()
      for (nombre in pedidos) {
        alias_guardado <- if (nombre %in% names(aliases$top)) {
          aliases$top[[nombre]]
        } else if (nombre %in% vecinos) {
          aliases$vecinos[[nombre]]
        } else aliases[[nombre]]
        resultado_guardado <- .resultado_lote_dbi(
          consulta, sql, alias_guardado, list()
        )
        if (nombre %in% names(aliases$top)) {
          top_guardados[[nombre]] <- resultado_guardado
        } else {
          guardados[[nombre]] <- resultado_guardado
        }
      }
      if (length(top_guardados)) guardados$top <- top_guardados
      base$metadatos <- .mezclar_metadatos_dbi(
        base$metadatos, list(sql_guardas = sql)
      )
    }
    for (nombre in names(guardados)) base[[nombre]] <- guardados[[nombre]]
    requeridos <- c(
      "distintos", "minimo", "maximo", "minimo_sin", "maximo_sin",
      "frecuencia_moda", "n_valores", "n_no_enteras", vecinos
    )
    base$ok <- all(vapply(
      c(base[requeridos], unname(base$top)),
      function(x) is.list(x) && isTRUE(x$ok), logical(1L)
    ))
    if (!base$ok && is.null(base$motivo)) {
      fallas <- base[requeridos][!vapply(
        base[requeridos], function(x) is.list(x) && isTRUE(x$ok), logical(1L)
      )]
      motivos <- vapply(fallas, function(x) {
        if (is.list(x) && length(x$motivo)) as.character(x$motivo) else NA_character_
      }, character(1L))
      motivos <- motivos[!is.na(motivos) & nzchar(motivos)]
      base$motivo <- if (length(motivos)) motivos[[1L]] else
        "No se pudo obtener la guarda de faltantes disfrazados."
    }
    agregados$faltantes[[campo]] <- base
  }
  agregados
}

.motivo_faltantes_dbi <- function(policy, base = NULL) {
  resultados <- if (is.list(base)) {
    c(
      if (length(base$motivo)) list(list(motivo = base$motivo)) else NULL,
      if (is.list(base$total)) list(base$total) else NULL,
      if (length(base$candidatos)) base$candidatos else NULL,
      if (is.list(base$distintos)) list(base$distintos) else NULL,
      if (is.list(base$validos)) list(base$validos) else NULL,
      if (is.list(base$minimo)) list(base$minimo) else NULL,
      if (is.list(base$maximo)) list(base$maximo) else NULL,
      if (is.list(base$minimo_sin)) list(base$minimo_sin) else NULL,
      if (is.list(base$maximo_sin)) list(base$maximo_sin) else NULL,
      if (is.list(base$frecuencia_moda)) list(base$frecuencia_moda) else NULL,
      if (is.list(base$frecuencia_segunda)) {
        list(base$frecuencia_segunda)
      } else NULL,
      if (is.list(base$n_frecuencias_moda)) {
        list(base$n_frecuencias_moda)
      } else NULL
    )
  } else list()
  motivos <- c(
    if (length(resultados)) vapply(resultados, function(x) {
      if (is.list(x)) x$motivo else NA_character_
    }, character(1L)) else NULL,
    if (is.list(policy)) policy$motivo else NULL
  )
  utilizables <- vapply(motivos, function(x) {
    length(x) == 1L && !is.na(x) && nzchar(as.character(x))
  }, logical(1L))
  if (any(utilizables)) {
    return(as.character(motivos[[which(utilizables)[[1L]]]]))
  }
  "No se pudo obtener la cuenta de faltantes disfrazados en SQL."
}

.numero_faltante_dbi <- function(resultado) {
  if (!is.list(resultado) || !isTRUE(resultado$ok)) return(NA_real_)
  .conteo_dbi(resultado$valor)
}

.faltantes_dbi_mapa <- function(agregados, resultados, politicas, universo) {
  salida <- stats::setNames(vector("list", length(politicas)), names(politicas))
  for (campo in names(politicas)) {
    policy <- politicas[[campo]]
    base <- agregados$faltantes[[campo]]
    conteos <- agregados$conteos[[campo]]
    if (is.list(base) && isTRUE(base$desde_r_distintos) &&
        is.list(base$decision)) {
      salida[[campo]] <- base$decision
      next
    }
    distintos_perfil <- if (is.list(conteos)) conteos$distintos else NULL
    if (is.list(base) && is.list(distintos_perfil) &&
        (!is.list(base$distintos) || !isTRUE(base$distintos$ok))) {
      base$distintos <- distintos_perfil
    }
    vacio <- list(
      exacta = FALSE, parcial = isTRUE(policy$parcial), n = NA_real_,
      universo = universo, clase = policy$clase,
      motivo = .motivo_faltantes_dbi(policy, base)
    )
    inferir_cero <- function() {
      if (!identical(policy$clase, "numerica") ||
          isTRUE(policy$declarados) ||
          !(length(policy$numericos) || isTRUE(policy$sin_candidatas))) {
        return(NULL)
      }
      resultado <- resultados[[campo]]
      basicos <- agregados$basicos[[campo]]
      conteos <- agregados$conteos[[campo]]
      fila <- if (is.list(resultado)) resultado$fila else NULL
      datos <- if (is.list(basicos)) basicos$datos else NULL
      minimo <- if (is.data.frame(datos)) {
        .numero_dbi(.valor_campo_dbi(datos, "minimo")$valor)
      } else NA_real_
      maximo <- if (is.data.frame(datos)) {
        .numero_dbi(.valor_campo_dbi(datos, "maximo")$valor)
      } else NA_real_
      if (!is.finite(minimo) && is.list(fila)) {
        minimo <- suppressWarnings(as.numeric(fila$minimo))
      }
      if (!is.finite(maximo) && is.list(fila)) {
        maximo <- suppressWarnings(as.numeric(fila$maximo))
      }
      validos <- if (is.list(conteos)) {
        .numero_faltante_dbi(conteos$validos)
      } else NA_real_
      if (!is.finite(validos) && is.list(fila)) {
        validos <- suppressWarnings(as.numeric(fila$n_validos))
      }
      # En una tabla sin filas no se afirma ninguna cuenta, tampoco esta.
      probado <- isTRUE(policy$sin_candidatas) &&
        isTRUE(.conteo_dbi(agregados$n_total) > 0) ||
        length(policy$numericos) &&
        length(validos) == 1L && isTRUE(validos == 0) ||
        length(policy$numericos) &&
        length(minimo) == 1L && length(maximo) == 1L &&
        is.finite(minimo) && is.finite(maximo) &&
        all(policy$numericos < minimo | policy$numericos > maximo)
      if (!isTRUE(probado)) return(NULL)
      medicion <- NULL
      medicion <- basicos %||%
        if (is.list(conteos)) conteos$validos else NULL
      if (is.null(medicion) && is.list(resultado)) {
        medicion <- resultado$basicos %||% resultado$validos %||%
          resultado$desvio
      }
      if (!is.list(medicion)) {
        medicion <- list(
          ok = TRUE, sql = NA_character_, consulta_id = NA_integer_,
          n_filas_resultado = 1L, metadatos = list()
        )
      }
      medicion$ok <- TRUE
      medicion$valor <- 0
      medicion$motivo <- NA_character_
      list(
        exacta = TRUE, parcial = isTRUE(policy$parcial), n = 0,
        universo = universo, motivo = NA_character_, inferida = TRUE,
        medicion = medicion, sql = medicion$sql %||% NA_character_
      )
    }
    cero <- inferir_cero()
    if (!is.null(cero)) {
      salida[[campo]] <- cero
      next
    }
    if (!isTRUE(policy$exacta) || is.null(base) || !isTRUE(base$ok)) {
      salida[[campo]] <- vacio
      next
    }
    filas <- .conteo_dbi(agregados$n_total)
    if (is.finite(filas) && filas == 0) {
      vacio$motivo <- paste(
        "La tabla no contiene filas sobre las que decidir la guarda de",
        "faltantes disfrazados."
      )
      salida[[campo]] <- vacio
      next
    }
    indices_candidatos <- names(base$candidatos)
    cuentas <- if (length(indices_candidatos)) {
      vapply(base$candidatos, .numero_faltante_dbi, numeric(1L))
    } else numeric()
    if (any(!is.finite(cuentas))) {
      salida[[campo]] <- vacio
      next
    }
    if (identical(policy$clase, "numerica") &&
        !isTRUE(policy$declarados) && !length(indices_candidatos)) {
      vacio$motivo <- paste(
        "La consulta no devolvio las cuentas por candidato necesarias para",
        "decidir la guarda de la secuencia numerica; no se publica un cero",
        "sin la cuenta completa."
      )
      salida[[campo]] <- vacio
      next
    }
    if (identical(policy$clase, "numerica") &&
        !isTRUE(policy$declarados) && !any(cuentas > 0)) {
      # Ningun candidato aparece en la tabla (que tiene filas: el caso de la
      # tabla vacia sale antes). La cuenta es cero, tambien en una columna toda
      # NULL, como en memoria; la guarda no tiene nada que decidir.
      salida[[campo]] <- list(
        exacta = TRUE, parcial = isTRUE(policy$parcial), n = 0,
        universo = universo, motivo = policy$motivo %||% NA_character_
      )
      next
    }
    if (identical(policy$clase, "textual")) {
      if (!is.finite(.numero_faltante_dbi(base$distintos))) {
        vacio$motivo <- paste(
          "La guarda de abreviaturas ambiguas requiere la cardinalidad",
          "distinta; la estrategia de cardinalidad no produjo una medida",
          "utilizable en esta corrida."
        )
        salida[[campo]] <- vacio
        next
      }
      no_ascii <- .numero_faltante_dbi(base$no_ascii)
      if (is.finite(no_ascii) && no_ascii > 0) {
        salida[[campo]] <- list(
          exacta = TRUE, parcial = TRUE, n = NA_real_,
          universo = universo,
          motivo = paste(
            "SQLite no puede reproducir LOWER() para las cadenas no ASCII",
            "presentes en la columna."
          )
        )
        next
      }
      ambiguos <- .numero_faltante_dbi(base$ambiguos)
      if (is.finite(ambiguos) && ambiguos > 0) {
        salida[[campo]] <- list(
          exacta = TRUE, parcial = TRUE, n = NA_real_,
          universo = universo,
          motivo = paste(
            "La columna contiene texto numerico con coma o agrupacion de",
            "miles; no se puede reproducir su convencion en SQL."
          )
        )
        next
      }
      distintos <- .numero_faltante_dbi(base$distintos)
      if (!is.finite(distintos)) {
        salida[[campo]] <- vacio
        next
      }
      ambiguas <- .cadenas_na_ambiguas
      incluir <- rep(TRUE, length(policy$candidatos))
      posiciones_texto <- seq_along(policy$textuales)
      if (distintos >= .min_distintos_alta_cardinalidad &&
          length(posiciones_texto)) {
        incluir[posiciones_texto] <- !(policy$textuales %in% ambiguas &
          !(policy$textuales %in% policy$declarados_texto))
      }
      total <- .numero_faltante_dbi(base$total)
      if (!is.finite(total)) {
        salida[[campo]] <- vacio
        next
      }
      # The SQL total is the exact union. Only excluded ambiguous candidates
      # need their own counts to subtract from that union.
      if (any(!incluir)) {
        excluidos <- which(!incluir)
        disponibles <- match(as.character(excluidos), indices_candidatos)
        if (anyNA(disponibles) || any(!is.finite(cuentas[disponibles]))) {
          vacio$motivo <- paste(
            "La consulta no devolvio las cuentas necesarias para aplicar la",
            "guarda de las abreviaturas ambiguas."
          )
          salida[[campo]] <- vacio
          next
        }
        total <- total - sum(cuentas[disponibles])
      }
      salida[[campo]] <- list(
        exacta = TRUE, parcial = isTRUE(policy$parcial), n = total,
        universo = universo, motivo = policy$motivo %||% NA_character_
      )
      next
    }
    if (isTRUE(policy$declarados)) {
      salida[[campo]] <- list(
        exacta = TRUE, parcial = isTRUE(policy$parcial),
        n = .numero_faltante_dbi(base$total), universo = universo,
        motivo = policy$motivo %||% NA_character_
      )
      next
    }
    stats <- lapply(
      base[c("distintos", "validos", "n_valores", "n_no_enteras",
             "minimo", "maximo", "minimo_sin", "maximo_sin",
             "frecuencia_moda")], .numero_faltante_dbi
    )
    top <- if (is.list(base$top)) {
      vapply(base$top, .numero_faltante_dbi, numeric(1L))
    } else numeric()
    n_top <- min(length(top), stats$distintos)
    if (any(!is.finite(unlist(stats))) || n_top < 1L ||
        any(!is.finite(top[seq_len(n_top)]))) {
      salida[[campo]] <- vacio
      next
    }
    candidatos <- policy$candidatos[as.integer(indices_candidatos)]
    candidatos_presentes <- candidatos[cuentas > 0]
    frecuencias_presentes <- cuentas[cuentas > 0]
    vecinos <- vapply(
      base[.nombres_vecinos_dbi(indices_candidatos[cuentas > 0])],
      .numero_faltante_dbi, numeric(1L), USE.NAMES = FALSE
    )
    if (any(!is.finite(vecinos))) {
      salida[[campo]] <- vacio
      next
    }
    vecinos <- if (stats$n_no_enteras == 0) {
      vecinos <- matrix(vecinos, nrow = 2L)
      list(distintos = vecinos[1L, ], filas = vecinos[2L, ])
    }
    rango <- c(stats$minimo, stats$maximo)
    rango_sin <- c(stats$minimo_sin, stats$maximo_sin)
    n_posiciones <- rango[[2L]] - rango[[1L]] + 1
    densidad <- if (is.finite(n_posiciones) && n_posiciones > 0) {
      stats$distintos / n_posiciones
    } else NA_real_
    densa <- is.finite(densidad) &&
      stats$n_no_enteras == 0 &&
      stats$distintos >= .MIN_DISTINTOS_SECUENCIA_ENTERA &&
      densidad >= .UMBRAL_DENSIDAD_SECUENCIA_ENTERA &&
      .numeracion_sin_repetir_conteos(
        stats$distintos, stats$n_valores, stats$frecuencia_moda
      )
    razones <- if (length(top) >= 2L) {
      top[-length(top)] / pmax(1, top[-1L])
    } else numeric()
    razones <- razones[seq_len(min(length(razones), .TOPE_SALTO_FRECUENCIAS))]
    moda_sobresale <- stats$distintos >= 3L && length(razones) > 0L &&
      max(razones) >= .FACTOR_VALOR_CONCENTRADO
    if (isTRUE(densa)) {
      efectivos <- .sentinelas_que_abren_guarda_conteos(
        candidatos_presentes, rango_sin, frecuencias_presentes,
        stats$frecuencia_moda, moda_sobresale
      )
    } else {
      efectivos <- .sentinelas_sin_apariciones_unicas_conteos(
        candidatos_presentes, frecuencias_presentes, rango_sin,
        policy$candidatos, vecinos
      )
    }
    indices <- match(efectivos, policy$candidatos)
    indices <- indices[!is.na(indices)]
    cuenta_final <- sum(cuentas[indices])
    salida[[campo]] <- list(
      exacta = TRUE, parcial = isTRUE(policy$parcial), n = cuenta_final,
      universo = universo, motivo = policy$motivo %||% NA_character_,
      con_vecinos = if (!isTRUE(densa)) .contados_sin_vecinos(
        candidatos_presentes, frecuencias_presentes, efectivos
      )
    )
  }
  salida
}

.cobertura_faltantes_dbi <- function(mapa, tabla) {
  salida <- .cobertura_dbi_vacia()
  if (!length(mapa)) return(salida)
  filas <- lapply(names(mapa), function(campo) {
    item <- mapa[[campo]]
    calculada <- isTRUE(item$exacta)
    alcance <- if (identical(item$universo, "muestra_motor")) {
      "la relacion muestreada"
    } else "la tabla completa"
    estado <- if (calculada && !isTRUE(item$parcial)) {
      "calculado"
    } else "degradado"
    motivo <- if (calculada && !isTRUE(item$parcial)) {
      paste0(
        "Los faltantes disfrazados se contaron en ", alcance,
        "; universo = `", item$universo, "`."
      )
    } else {
      item$motivo %||% "No se pudo reproducir la politica en SQL."
    }
    .registro_cobertura_dbi(
      "resumen_tabla", paste0(.texto_tabla_dbi(tabla), ".", campo),
      estado, motivo,
      "Revisar la cobertura y perfilar la muestra si la regla no se puede traducir.",
      NA_character_
    )
  })
  do.call(rbind, filas)
}

# La condicion SQL "la celda es un centinela DECLARADO" de una columna numerica,
# o `NULL` si no hay nada que excluir. Es la misma cadena que cuenta los
# faltantes disfrazados (`.expresiones_faltantes_dbi()`), pedida sola: lo que el
# resumen cuenta como centinela y lo que saca de sus magnitudes no pueden
# divergir. Solo lo declarado: la lista por omision y `sentinelas_naniar` se
# senalan y no se excluyen, igual que en `perfilar()`.
.condicion_centinelas_declarados_dbi <- function(
    conexion, policy, columna, columna_original = columna,
    comparar_double_original = FALSE) {
  if (!is.list(policy) || !isTRUE(policy$exacta) ||
      !identical(policy$clase, "numerica") || !isTRUE(policy$declarados)) {
    return(NULL)
  }
  condicion <- .expresiones_faltantes_dbi(
    conexion, policy, columna, aliases = NULL, tabla_fuente = NULL,
    columna_original = columna_original,
    comparar_double_original = comparar_double_original,
    solo_condicion = TRUE
  )
  if (!length(condicion)) NULL else condicion[[1L]]
}

# Una columna de fecha no tiene cadenas de ausencia, salvo en MariaDB: si guarda
# una fecha cero o incompleta (`0000-00-00`, `2024-05-00`), la muestra la lee
# como texto (`.fecha_cero_a_texto_dbi()`), y ahi una cadena con forma de fecha
# declara celdas. Que la guarde se sabe al leerla.
.fecha_que_puede_ser_texto_dbi <- function(conexion, nombre, prototipo_campo,
                                           cadenas_ausencia) {
  if (!inherits(conexion, "MariaDBConnection") ||
      !inherits(prototipo_campo, c("Date", "POSIXt"))) return(FALSE)
  cadenas <- tryCatch(
    .cadenas_de_columna(cadenas_ausencia, nombre), error = function(e) NULL
  )
  any(grepl("^[[:space:]]*[0-9]{4}-[0-9]{2}-[0-9]{2}", cadenas, useBytes = TRUE))
}

# Como lee una regla de `aplicabilidad` una columna con ausencia declarada, en
# el SQL del motor: `perfilar()` evalua la regla sobre la tabla con esas celdas
# en `NA`, y `~ edad >= 18` con `edad = -999` declarado deja la fila
# indeterminada. Devuelve `list(envoltura = function(ref))` con la expresion
# que lee la columna con lo declarado en `NULL`, `list()` si no hay nada que
# envolver, o `list(motivo = )` si no se puede leer asi:
# * una columna numerica con centinelas declarados se lee como
#   `CASE WHEN <es centinela declarado> THEN NULL ELSE ref END`, con la misma
#   condicion que excluye esos centinelas de las magnitudes;
# * una de texto con centinelas numericos, por la escritura de cada uno (las
#   cifras exactas de un `integer64`), recortada de los blancos que recorta R
#   (espacio, tabulacion, salto de linea y retorno de carro);
# * una de texto con cadenas declaradas, por sus escrituras corrientes
#   (`.formas_cadenas_texto()`): el pliegue de R no tiene equivalente exacto en
#   el motor, y que alcancen se comprueba al leer los valores
#   (`.centinelas_canonicos_dbi()`).
# La envoltura recibe la columna como la lee la regla (`ref`) y la columna
# guardada (`cruda`): lo declarado se reconoce sobre la guardada, como en las
# magnitudes, y no sobre una conversion. En DuckDB un `BIGINT` se lee como
# `CAST(... AS DOUBLE)`, y el centinela exacto 2^53 + 1 comparado despues de la
# conversion tambien era su vecino 2^53. `politica_numeros`: la politica de los
# centinelas de una columna de SQLite que se lee como texto y guarda tambien
# numeros, que se comparan por su valor. Un `motivo` trae su `causa`
# (`"cadenas"`, `"centinelas_texto"` o `"centinelas"`), para quien lo cuenta
# con otras palabras.
.envoltura_ausencia_declarada_dbi <- function(
    conexion, nombre, prototipo_campo, politica, sentinelas_numericos,
    cadenas_ausencia, politica_numeros = NULL) {
  # Las funciones que devuelve la leen cuando quien llama ya paso a otra columna.
  force(politica_numeros)
  if (.fecha_que_puede_ser_texto_dbi(
    conexion, nombre, prototipo_campo, cadenas_ausencia
  )) {
    return(list(causa = "fecha_texto", motivo = paste0(
      "la regla lee `", nombre, "`, una fecha con cadenas de ausencia ",
      "declaradas que valen solo si guarda fechas cero o incompletas, y el ",
      "resumen no lo sabe antes de leerla"
    )))
  }
  if (inherits(prototipo_campo, c("Date", "POSIXt")) ||
      is.logical(prototipo_campo)) {
    return(list())
  }
  declarados <- tryCatch(
    .sentinelas_numericos_declarados(
      .sentinelas_de_columna(sentinelas_numericos, nombre)
    ),
    error = function(e) numeric()
  )
  cadenas <- tryCatch(
    .cadenas_de_columna(cadenas_ausencia, nombre), error = function(e) NULL
  )
  texto <- is.character(prototipo_campo) || is.factor(prototipo_campo)
  if (!length(declarados) && !(texto && length(cadenas))) return(list())
  if (texto) {
    motor <- .senas_conexion_dbi(conexion)
    recorte <- .recorte_blancos_r_dbi
    sin_celdas <- NULL
    sin_recorte <- is.null(recorte("x", motor))
    motivo_cadenas <- paste0(
      "la regla lee `", nombre, "`, que tiene cadenas de ausencia ",
      "declaradas, y el resumen no las lee como NA dentro de la regla"
    )
    formas <- c(
      if (length(declarados)) .formas_centinelas_texto(declarados),
      .formas_cadenas_texto(cadenas)
    )
    if (sin_recorte) {
      sin_celdas <- .condicion_formas_sin_celdas_dbi(conexion, formas)
      recorte <- .recorte_blancos_por_tramo_dbi
      if (is.null(recorte("x", motor)) || !length(formas)) {
        return(list(
          causa = if (length(cadenas)) "cadenas" else "centinelas_texto",
          motivo = if (length(cadenas)) motivo_cadenas else paste0(
            "la columna `", nombre, "` tiene centinelas declarados escritos ",
            "como texto, y este motor no recorta los blancos como R"
          ),
          condicion_sin_celdas = sin_celdas
        ))
      }
    }
    if (!length(formas)) {
      return(list(causa = "cadenas", motivo = motivo_cadenas))
    }
    # Se citan al escribir la condicion: quien solo pregunta que columnas la
    # tienen no necesita que la conexion sepa citar.
    citadas <- function() paste(vapply(formas, function(forma) {
      .citar_texto_centinela_dbi(conexion, .motor_faltantes_dbi(motor), forma)
    }, character(1L)), collapse = ", ")
    condicion <- function(ref) {
      # Byte a byte: una intercalacion que ignore los acentos igualaria un valor
      # que nadie declaro, y la comprobacion no lo veria.
      escrita <- paste0(.sql_texto_binario_faltantes_dbi(
        recorte(ref, motor), .motor_faltantes_dbi(motor)
      ), " IN (", citadas(), ")")
      guardada <- .condicion_centinelas_declarados_dbi(
        conexion, politica_numeros, ref
      )
      # Solo la celda guardada como numero: SQLite convierte un texto a numero
      # por su comienzo, y `hola` valia 0 y `999 kg`, 999.
      if (is.null(guardada)) escrita else {
        paste0("(", escrita, " OR (typeof(", ref,
               ") IN ('integer', 'real') AND ", guardada, "))")
      }
    }
    return(list(
      causa = if (length(cadenas)) "cadenas" else if (sin_recorte) {
        "centinelas_texto"
      } else "centinelas_escritura",
      motivo_canonica = if (length(cadenas)) motivo_cadenas,
      condicion_sin_celdas = sin_celdas,
      condicion = condicion,
      envoltura = function(ref, cruda = ref) {
        paste0("CASE WHEN ", condicion(cruda), " THEN NULL ELSE ", ref, " END")
      }
    ))
  }
  if (!is.list(politica) || !isTRUE(politica$exacta)) {
    return(list(causa = "centinelas", motivo = paste0(
      "la regla lee `", nombre, "`, que tiene centinelas declarados, y el ",
      "resumen no los puede leer como NA dentro de la regla"
    )))
  }
  prueba <- .condicion_centinelas_declarados_dbi(conexion, politica, "x")
  # Sin condicion, ningun centinela declarado puede coincidir con el tipo de la
  # columna: no hay nada que envolver.
  if (is.null(prueba)) return(list())
  list(
    condicion = function(ref) {
      .condicion_centinelas_declarados_dbi(conexion, politica, ref)
    },
    envoltura = function(ref, cruda = ref) {
      .columna_medible_dbi(
        ref, .condicion_centinelas_declarados_dbi(conexion, politica, cruda)
      )
    }
  )
}

# Las formas corrientes de un texto en un motor que solo recorta espacios. No dice
# de una tabulacion o de un espacio duro lo que dice R, asi que no sirve para
# afirmar nada sola: la usa `bloque_muestra = "solo_agregados"`, que cuenta aparte
# las celdas que podrian ser la ausencia y que esta condicion no reconoce
# (`.dudosas_ausencia_dbi()`). `NULL` en un motor donde no se escribe.
.condicion_formas_sin_celdas_dbi <- function(conexion, formas) {
  motor <- .motor_faltantes_dbi(.senas_conexion_dbi(conexion))
  if (!length(formas) || !motor %in% c("sqlserver", "mysql", "mariadb")) {
    return(NULL)
  }
  function(ref) {
    lista <- paste(vapply(formas, function(forma) {
      .citar_texto_centinela_dbi(conexion, motor, forma)
    }, character(1L), USE.NAMES = FALSE), collapse = ", ")
    paste0("LTRIM(RTRIM(", .sql_texto_binario_faltantes_dbi(ref, motor),
           ")) IN (", lista, ")")
  }
}

# El agrupamiento de filas duplicadas del motor con la ausencia declarada en
# `NULL`, como las cuenta `perfilar()`: la expresion de cada columna con celdas
# declaradas pasa a `CASE WHEN <es declarada> THEN NULL ELSE <expresion> END`,
# con la condicion de `.envolturas_ausencia_declarada_columnas_dbi()` sobre la
# columna guardada.
#
# Un texto con ausencia declarada solo se puede leer asi con sus escrituras
# guardadas, que la corrida conoce si leyo enteros sus valores distintos
# (`con_lista`: las columnas de las que los lee). Si son las unicas pendientes el
# modo es `"lista"`: la consulta es condicional, queda fuera del minimo del plan
# (`depende_lectura`) y la resuelve `.duplicados_con_lista_dbi()`. Si alguna columna no se puede leer asi -una de
# SQLite sin afinidad, un texto sin lista-, el motor no las cuenta. Con
# `con_muestra` el modo es `"perfil_muestra"`: la cifra sale de la muestra de la
# misma corrida si lee la tabla entera, que es lo que pasa por omision
# (`.completar_desde_perfil_dbi()`). Sin muestra queda `"no_disponible"`.
# `tras_muestra`: la corrida lee una muestra en R y puede mandar una consulta
# despues. Entonces, si solo faltan textos, el modo es `"lista_muestra"`: la
# cuenta la hace el motor, con las escrituras que trae la muestra si lee la tabla
# entera (`.duplicados_tras_muestra_dbi()`). La muestra dice que celdas
# son ausencia y no cuenta las filas: el controlador puede entregar un valor
# recortado -`TIME(3)` al segundo, un `FLOAT` con seis cifras- y dos filas
# distintas se leen iguales. Si la muestra queda en una parte, por el argumento
# que sea -`muestra`, `max_celdas_muestra`, `max_bytes_muestra`-, los valores
# distintos de esos textos se leen aparte (`.confirmar_textos_dbi()`).
# `muestra_entera`: se pidio sin cota, y el plan espera que los traiga ella.
#
# El plan no lee la tabla (`lectura$medida = FALSE`). Si lo que decide es lo que
# guarda una columna sin tipo, la consulta queda en el techo
# (`n_consultas_max`); si es una columna de otro tipo, que casi nunca guarda
# texto, queda anunciada y `.cotas_datos_plan_dbi()` la saca del minimo
# (`depende_lectura`).
.duplicados_sin_ausencia_declarada_dbi <- function(
    conexion, plan, campos, columna_sql, lectura, tipos_declarados,
    tipos_motor, sentinelas_numericos, cadenas_ausencia, con_muestra,
    con_lista = character(), tras_muestra = FALSE, muestra_entera = FALSE,
    sin_celdas = FALSE) {
  if (!is.list(plan) || !identical(plan$modo, "consulta") ||
      length(plan$expresiones) != length(campos)) {
    return(plan)
  }
  ausencia <- .envolturas_ausencia_declarada_columnas_dbi(
    conexion, campos, campos, lectura, tipos_declarados, tipos_motor,
    sentinelas_numericos, cadenas_ausencia
  )
  por_lista <- intersect(ausencia$texto, con_lista)
  sin_leer <- setdiff(names(ausencia$motivos), por_lista)
  sin_envolver <- plan
  envueltas <- FALSE
  for (i in seq_along(campos)) {
    condicion_de <- ausencia$condiciones[[campos[[i]]]]
    cruda <- columna_sql(campos[[i]])
    if (!is.function(condicion_de) || is.na(cruda)) next
    condicion <- condicion_de(cruda)
    if (is.null(condicion) || !length(condicion) || is.na(condicion)) next
    plan$expresiones[[i]] <- paste0(
      "CASE WHEN ", condicion, " THEN NULL ELSE ", plan$expresiones[[i]], " END"
    )
    envueltas <- TRUE
  }
  if (isTRUE(envueltas)) {
    plan$criterio <- paste(
      plan$criterio,
      "Una celda declarada en `sentinelas_numericos` se agrupa como `NULL`, como en `perfilar()`."
    )
  }
  if (length(sin_leer)) {
    campo <- campos[campos %in% sin_leer][[1L]]
    envuelto <- plan
    plan <- .duplicados_sin_motor_dbi(
      sin_envolver, campo, ausencia$causas[[campo]], con_muestra
    )
    # Lo que no se midio puede resultar legible: la corrida la manda.
    if (all(sin_leer %in% ausencia$por_medir)) plan$n_consultas_max <- 1L
    if (isTRUE(con_muestra) && isTRUE(tras_muestra) &&
        all(sin_leer %in% ausencia$texto)) {
      plan$modo <- "lista_muestra"
      plan$expresiones <- envuelto$expresiones
      plan$criterio <- envuelto$criterio
      plan$por_lista <- plan$depende_lectura <- ausencia$texto
      plan$n_consultas_max <- 1L + length(ausencia$texto)
      plan$n_consultas <- if (isTRUE(muestra_entera)) 1L else
        plan$n_consultas_max
      plan$motivo <- paste0(
        plan$motivo_motor, " La consulta se manda despu\u00e9s de leer la muestra, ",
        "con las escrituras que guarda cada texto: las trae ella si lee la tabla ",
        "entera; si es una parte, se leen los valores distintos de ",
        paste0("`", ausencia$texto, "`", collapse = ", "), "."
      )
    }
    # Sin muestra, las formas corrientes de cada texto, si el motor no cuenta
    # ninguna celda dudosa (`.dudosas_ausencia_dbi()`).
    if (!isTRUE(con_muestra) && isTRUE(sin_celdas) &&
        all(sin_leer %in% names(ausencia$condiciones_canonicas))) {
      for (texto in sin_leer) {
        i <- match(texto, campos)
        envuelto$expresiones[[i]] <- paste0(
          "CASE WHEN ", ausencia$condiciones_canonicas[[texto]](
            .citar_identificador_dbi(conexion, texto)
          ), " THEN NULL ELSE ", envuelto$expresiones[[i]], " END"
        )
      }
      plan$modo <- "confirmada"
      plan$expresiones <- envuelto$expresiones
      plan$criterio <- paste(
        envuelto$criterio, "Una celda de texto declarada ausente se agrupa como",
        "`NULL`, como en `perfilar()`."
      )
      plan$por_lista <- plan$depende_lectura <- sin_leer
      plan$n_consultas <- plan$n_consultas_max <- 1L
      plan$motivo <- paste(
        plan$motivo_motor, "Se cuentan si los agregados dicen que ninguna celda",
        "escribe esa ausencia de otra forma."
      )
    }
    return(plan)
  }
  if (length(por_lista)) {
    plan$modo <- "lista"
    plan$por_lista <- por_lista
    plan$con_muestra <- isTRUE(con_muestra)
    plan$depende_lectura <- union(por_lista, ausencia$por_medir)
    plan$motivo <- paste0(
      "La consulta se manda si la corrida lee enteros los valores distintos de ",
      paste0("`", por_lista, "`", collapse = ", "),
      ", que tienen ausencia declarada en un texto; si no, la cifra sale de ",
      "`perfil_muestra` si la muestra lee la tabla entera."
    )
    return(plan)
  }
  if (length(ausencia$por_medir)) plan$depende_lectura <- ausencia$por_medir
  plan
}

.duplicados_sin_motor_dbi <- function(plan, campo, causa, con_muestra) {
  plan$modo <- if (isTRUE(con_muestra)) "perfil_muestra" else "no_disponible"
  plan$n_consultas <- 0L
  plan$n_consultas_max <- 0L
  plan$expresiones <- character()
  plan$motivo_motor <- paste0(
    "No se cuentan filas duplicadas exactas en el motor porque la columna `",
    campo, "` ", causa,
    ": el agrupamiento no lee esas celdas como NULL como `perfilar()`."
  )
  plan$motivo <- paste(plan$motivo_motor, if (isTRUE(con_muestra)) {
    "La cifra sale de `perfil_muestra` si la muestra lee la tabla entera."
  })
  plan
}

# El plan en modo `"lista"`, resuelto despues de leer los valores distintos:
# cada texto se agrupa con sus escrituras declaradas en `NULL`, y pasa a
# `"consulta"`. Una sola columna sin su lista entera deja la cuenta a la
# muestra: con una lista parcial no se publica una cifra.
.duplicados_con_lista_dbi <- function(conexion, plan, campos, escrituras) {
  if (!is.list(plan) || !identical(plan$modo, "lista")) return(plan)
  for (campo in plan$por_lista) {
    if (!is.list(escrituras[[campo]])) {
      return(.duplicados_sin_motor_dbi(
        plan, campo, paste(
          "es de texto, tiene ausencia declarada y no se leyeron enteros sus",
          "valores distintos"
        ), plan$con_muestra
      ))
    }
  }
  .duplicados_con_escrituras_dbi(conexion, plan, campos, escrituras)
}

# El plan en modo `"confirmada"`, resuelto con la cuenta de celdas dudosas de cada
# texto (`.canonicos_contados_dbi()`).
.duplicados_confirmados_dbi <- function(plan, canonicos) {
  if (!is.list(plan) || !identical(plan$modo, "confirmada")) return(plan)
  for (campo in plan$por_lista) if (!isTRUE(canonicos[[campo]])) {
    return(.duplicados_sin_motor_dbi(
      plan, campo, .CAUSA_ESCRITURAS_DUDOSAS_DBI, con_muestra = FALSE
    ))
  }
  plan$modo <- "consulta"
  plan$motivo <- NA_character_
  plan
}

.duplicados_con_escrituras_dbi <- function(conexion, plan, campos, escrituras) {
  for (campo in plan$por_lista) {
    condicion <- escrituras[[campo]]$condicion(
      .citar_identificador_dbi(conexion, campo)
    )
    if (is.null(condicion)) next
    i <- match(campo, campos)
    plan$expresiones[[i]] <- paste0(
      "CASE WHEN ", condicion, " THEN NULL ELSE ", plan$expresiones[[i]], " END"
    )
  }
  plan$modo <- "consulta"
  plan$criterio <- paste(
    plan$criterio,
    "Una celda de texto declarada ausente se agrupa como `NULL`, como en",
    "`perfilar()`: las escrituras son las que la corrida ley\u00f3 en la columna."
  )
  plan$motivo <- NA_character_
  plan
}

# Lo declarado que el motor no lee como `NULL`, dicho de la columna, segun la
# `causa` de `.envoltura_ausencia_declarada_dbi()`.
.causa_ausencia_declarada_dbi <- function(causa) {
  switch(
    as.character(causa %||% "")[1L],
    fecha_texto = paste(
      "es una fecha con cadenas de ausencia declaradas, que valen solo si",
      "guarda fechas cero o incompletas"
    ),
    centinelas_texto = paste(
      "tiene centinelas num\u00e9ricos declarados escritos como texto, y este",
      "motor no recorta los blancos como R"
    ),
    centinelas = paste(
      "tiene centinelas num\u00e9ricos declarados que el motor no compara",
      "exactos"
    ),
    centinelas_escritura = paste(
      "es de texto y tiene centinelas num\u00e9ricos declarados, que pueden",
      "estar escritos de m\u00e1s de una forma"
    ),
    "tiene cadenas de ausencia declaradas"
  )
}

# Las columnas `columnas` como las lee la tabla de `perfilar()`, con su
# ausencia declarada en `NULL`. Es la unica puerta para decidirlo: todo el que
# lee en SQL una columna con ausencia declarada -los duplicados, una regla de
# `aplicabilidad`, el orden y la huella de la muestra- pasa por aca, con la
# lectura efectiva de `.lectura_ausencia_dbi()` y no con el prototipo del
# controlador. Por columna:
# * `envolturas`, `function(ref, cruda)`, y `condiciones`, `function(ref)`, de
#   `.envoltura_ausencia_declarada_dbi()`;
#   Una columna de texto solo se envuelve con sus escrituras leidas
#   (`lectura$escrituras`): el SQL no sabe que `S/D` es ` s/d `, ni que `9.99e2`
#   es 999;
# * `texto`: las de texto que la declaracion alcanza;
# * `canonicas`: por columna de texto sin escrituras leidas, la envoltura que
#   reconoce la forma canonica de cada centinela (`999`) y las corrientes de
#   cada cadena (`.formas_cadenas_texto()`).
#   No alcanza para afirmar una cifra: la usa la regla de `aplicabilidad`, que
#   entra en el SQL antes de leer los valores, y los duplicados cuando no hay
#   muestra; `condiciones_canonicas`, la condicion de cada una, y la de un motor
#   que no recorta como R, que solo vale con la cuenta de dudosas
#   (`.condicion_formas_sin_celdas_dbi()`);
# * el motivo de la que el motor no puede leer asi (`motivos`), su causa sin el
#   nombre de la columna (`causas`) y el de una regla que la lee
#   (`motivos_regla`). Entran las de la lista cerrada de
#   `.ausencia_sin_leer_sqlite_dbi()`, que nunca se envuelven;
# * `por_medir`: en una lectura sin medir (el plan), las que lo que guarda la
#   columna puede cambiar.
.envolturas_ausencia_declarada_columnas_dbi <- function(
    conexion, columnas, campos, lectura, tipos_declarados, tipos_motor,
    sentinelas_numericos, cadenas_ausencia) {
  if (!inherits(lectura, "lupa_lectura_ausencia_dbi")) {
    .detener("La ausencia declarada se decide con `.lectura_ausencia_dbi()`.",
             call. = FALSE)
  }
  vacio <- list(
    envolturas = list(), condiciones = list(), motivos = list(),
    causas = list(), motivos_regla = list(), por_medir = character(),
    texto = character(), canonicas = list(), condiciones_canonicas = list()
  )
  if (!length(columnas) ||
      (!.hay_sentinelas_declarados(sentinelas_numericos) &&
         !length(cadenas_ausencia))) {
    return(vacio)
  }
  prototipo <- lectura$prototipo
  politicas_de <- function(prototipo) {
    if (!.hay_sentinelas_declarados(sentinelas_numericos)) return(list())
    es_numerico <- vapply(seq_along(campos), function(i) {
      tipo <- .atributo_columna_dbi(tipos_declarados, campos[[i]], i) %||%
        .atributo_columna_dbi(tipos_motor, campos[[i]], i) %||% NA_character_
      .es_numerico_dbi(
        .atributo_columna_dbi(prototipo, campos[[i]], i) %||% NA, tipo
      )
    }, logical(1L))
    .politicas_faltantes_dbi(
      conexion, campos, prototipo, tipos_declarados, tipos_motor,
      es_numerico, sentinelas_numericos, cadenas_ausencia,
      para_exclusion = TRUE
    )
  }
  politicas <- politicas_de(prototipo)
  politicas_numeros <- if (length(lectura$numeros)) {
    politicas_de(lectura$prototipo_numeros)
  } else list()
  cerradas <- .ausencia_sin_leer_sqlite_dbi(
    columnas, lectura$almacenamiento, lectura$tipo_mixto,
    sentinelas_numericos, cadenas_ausencia
  )
  salida <- vacio
  for (nombre in unique(as.character(columnas))) {
    indice <- .indice_nombre(nombre, campos)
    if (is.na(indice)) next
    if (nombre %in% names(cerradas)) {
      causa <- cerradas[[nombre]]
      salida$causas[[nombre]] <- causa
      salida$motivos[[nombre]] <- paste0("la columna `", nombre, "` ", causa)
      salida$motivos_regla[[nombre]] <- paste0(
        "la regla lee `", nombre, "`, que tiene ausencia declarada, y el ",
        "resumen no la lee como NA dentro de la regla: la columna ", causa
      )
      next
    }
    leida <- .atributo_columna_dbi(prototipo, campos[[indice]], indice)
    resultado <- .envoltura_ausencia_declarada_dbi(
      conexion, campos[[indice]], leida,
      politicas[[campos[[indice]]]], sentinelas_numericos, cadenas_ausencia,
      politica_numeros = if (
        .nombres_para_operar(nombre) %in% .nombres_para_operar(lectura$numeros)
      ) politicas_numeros[[campos[[indice]]]]
    )
    if ((is.character(leida) || is.factor(leida)) && length(resultado)) {
      salida$texto <- c(salida$texto, nombre)
      escritas <- lectura$escrituras[[campos[[indice]]]]
      if (is.list(escritas)) {
        if (escritas$n > 0L) {
          salida$condiciones[[nombre]] <- escritas$condicion
          salida$envolturas[[nombre]] <- .envoltura_escrituras_dbi(
            escritas$condicion
          )
        }
        next
      }
      if (is.function(resultado$condicion_sin_celdas)) {
        salida$condiciones_canonicas[[nombre]] <- resultado$condicion_sin_celdas
      }
      if (is.function(resultado$envoltura)) {
        salida$canonicas[[nombre]] <- resultado$envoltura
        if (!is.function(resultado$condicion_sin_celdas)) {
          salida$condiciones_canonicas[[nombre]] <- resultado$condicion
        }
        resultado <- list(
          causa = resultado$causa,
          motivo = resultado$motivo_canonica %||% paste0(
            "la regla lee `", nombre, "`, que tiene centinelas declarados en ",
            "un texto, y la corrida no ley\u00f3 enteros sus valores para ",
            "saber si est\u00e1n escritos de otra forma"
          )
        )
      }
    }
    if (length(resultado$motivo)) {
      causa <- .causa_ausencia_declarada_dbi(resultado$causa)
      salida$causas[[nombre]] <- causa
      salida$motivos[[nombre]] <- paste0("la columna `", nombre, "` ", causa)
      salida$motivos_regla[[nombre]] <- resultado$motivo
    } else if (is.function(resultado$envoltura)) {
      salida$envolturas[[nombre]] <- resultado$envoltura
      salida$condiciones[[nombre]] <- resultado$condicion
    }
  }
  if (!isTRUE(lectura$medida) && is.data.frame(lectura$almacenamiento)) {
    salida$por_medir <- .ausencia_por_medir_sqlite_dbi(
      columnas, salida, names(cerradas), sentinelas_numericos, cadenas_ausencia
    )
  }
  salida
}

.envoltura_escrituras_dbi <- function(condicion) {
  force(condicion)
  function(ref, cruda = ref) {
    paste0("CASE WHEN ", condicion(cruda), " THEN NULL ELSE ", ref, " END")
  }
}

# En una lectura sin medir, las columnas con ausencia declarada cuya decision
# cambia segun lo que guarden: las de la lista cerrada, que se cierran porque no
# se midieron, y las que se leen por su tipo declarado, que pueden guardar texto
# o un BLOB. La de texto con cadenas declaradas no depende: no se lee como
# `NULL` guarde lo que guarde.
.ausencia_por_medir_sqlite_dbi <- function(columnas, ausencia, cerradas,
                                           sentinelas_numericos,
                                           cadenas_ausencia) {
  columnas <- unique(as.character(columnas))
  con_declaracion <- vapply(columnas, function(columna) {
    length(tryCatch(.cadenas_de_columna(cadenas_ausencia, columna),
                    error = function(e) NULL)) > 0L ||
      length(tryCatch(.sentinelas_numericos_declarados(
        .sentinelas_de_columna(sentinelas_numericos, columna)
      ), error = function(e) numeric())) > 0L
  }, logical(1L))
  seguras <- setdiff(names(ausencia$motivos), cerradas)
  setdiff(columnas[con_declaracion], seguras)
}

# El recorte de `trimws()` de R -espacio, tabulacion, salto de linea y retorno
# de carro, en los dos bordes- en el SQL del motor. `TRIM()` sin argumentos
# solo recorta el espacio. `NULL` en un motor donde no se escribe igual
# (MySQL y MariaDB recortan una cadena, no un conjunto de caracteres): quien
# lo pide lo declara.
.recorte_blancos_r_dbi <- function(ref, senas) {
  if (grepl("duckdb", senas, fixed = TRUE, useBytes = TRUE)) {
    return(paste0("trim(", ref, ", ' ' || chr(9) || chr(10) || chr(13))"))
  }
  if (grepl("sqlite", senas, fixed = TRUE, useBytes = TRUE)) {
    return(paste0("TRIM(", ref, ", ' ' || char(9) || char(10) || char(13))"))
  }
  if (grepl("postgres|pqconnection", senas, useBytes = TRUE)) {
    return(paste0("btrim(", ref, ", ' ' || chr(9) || chr(10) || chr(13))"))
  }
  NULL
}

# El mismo recorte donde el motor no recorta un conjunto de caracteres: el tramo
# del texto que queda al sacar los blancos de los bordes, medido sobre una copia
# con los cuatro blancos llevados a espacio. Lo del medio sale del texto como
# esta: una tabulacion interior no pasa por un espacio. El largo se cuenta en las
# unidades que usa `SUBSTRING()`, y en SQL Server `LEN()` no cuenta los espacios
# del final.
.recorte_blancos_por_tramo_dbi <- function(ref, senas) {
  motor <- .motor_faltantes_dbi(senas)
  if (!motor %in% c("mysql", "mariadb", "sqlserver")) return(NULL)
  texto <- .sql_texto_binario_faltantes_dbi(ref, motor)
  en_servidor <- identical(motor, "sqlserver")
  blanco <- function(codigo) {
    if (en_servidor) paste0("NCHAR(", codigo, ")") else
      sprintf("CONVERT(0x%02X USING utf8mb4)", codigo)
  }
  llano <- texto
  for (codigo in c(9L, 10L, 13L)) {
    llano <- paste0("REPLACE(", llano, ", ", blanco(codigo), ", ", blanco(32L), ")")
  }
  largo <- function(x) {
    if (en_servidor) paste0("DATALENGTH(", x, ") / 2") else
      paste0("CHAR_LENGTH(", x, ")")
  }
  paste0(
    "SUBSTRING(", texto, ", 1 + ", largo(llano), " - ",
    largo(paste0("LTRIM(", llano, ")")), ", ",
    largo(paste0("LTRIM(RTRIM(", llano, "))")), ")"
  )
}

# Las reglas traducidas de `aplicabilidad` (`.aplicabilidad_sql_resumen_dbi()`)
# con las columnas que leen sin su ausencia declarada: cada columna que una
# regla nombra (`all.vars()`) entra con su envoltura
# (`.envolturas_ausencia_declarada_columnas_dbi()`) y la regla se traduce otra vez, por
# construccion, con el mismo traductor. Se resuelve antes de que la regla entre
# en la expresion de su columna (`.columnas_con_regla_dbi()`): la expresion y
# las cuentas del universo leen el mismo predicado, y la regla que no se puede
# leer asi no entra en ninguna de las dos -queda declarada sin aplicar, con el
# motivo, y las cifras de la columna no se publican desde el SQL-.
.reglas_sin_ausencia_declarada_dbi <- function(
    conexion, aplicabilidad_sql, aplicabilidad, campos, lectura,
    tipos_declarados, tipos_motor, sentinelas_numericos, cadenas_ausencia) {
  retraducir <- attr(aplicabilidad_sql, "retraducir", exact = TRUE)
  if (!length(aplicabilidad_sql) || !is.list(aplicabilidad) ||
      is.null(names(aplicabilidad)) || !is.function(retraducir)) {
    return(aplicabilidad_sql)
  }
  leidas_por <- lapply(aplicabilidad, function(f) {
    nombres <- if (inherits(f, "formula")) all.vars(f) else character()
    campos[.nombres_presentes(campos, nombres)]
  })
  ausencia <- .envolturas_ausencia_declarada_columnas_dbi(
    conexion, unique(unlist(leidas_por)), campos, lectura, tipos_declarados,
    tipos_motor, sentinelas_numericos, cadenas_ausencia
  )
  envolturas <- c(ausencia$envolturas, ausencia$canonicas)
  motivos <- ausencia$motivos_regla[
    setdiff(names(ausencia$motivos_regla), names(ausencia$canonicas))
  ]
  if (!length(envolturas) && !length(motivos)) return(aplicabilidad_sql)
  salida <- if (length(envolturas)) retraducir(envolturas) else aplicabilidad_sql
  for (j in seq_along(aplicabilidad)) {
    indice <- .indice_nombre(names(aplicabilidad)[[j]], campos)
    if (is.na(indice)) next
    campo <- campos[[indice]]
    if (!length(salida[[campo]]$sql)) next
    sin_leer <- intersect(leidas_por[[j]], names(motivos))
    if (length(sin_leer)) {
      salida[[campo]] <- list(motivo = motivos[[sin_leer[[1L]]]])
      next
    }
    salida[[campo]]$por_comprobar <- intersect(
      leidas_por[[j]], names(ausencia$canonicas)
    )
  }
  attr(salida, "retraducir") <- NULL
  salida
}

# Si `perfil_muestra` lee la tabla entera -la lectura por omision,
# `muestra = Inf`, o una muestra que no la recorta-: entonces sus cifras, con la
# regla de `perfilar()`, son las de la tabla. Con una fila de menos no lo son.
# Ni si la tabla cambio entre las lecturas (`preparacion$tabla_cambio`, que pone
# el cierre de estabilidad), aunque tenga la misma cantidad.
.perfil_cubre_tabla_dbi <- function(perfil, preparacion) {
  if (!is.list(perfil) || isTRUE(preparacion$tabla_cambio) ||
      !identical(as.character(preparacion$universo), "tabla_completa")) {
    return(FALSE)
  }
  total <- suppressWarnings(as.numeric(.numero_dbi(preparacion$n_total)))
  leidas <- suppressWarnings(as.numeric(perfil$meta$filas_analizadas))
  length(total) == 1L && length(leidas) == 1L && is.finite(total) &&
    isTRUE(leidas == total) && !isTRUE(perfil$meta$muestreo)
}

# De donde sale una cifra que el SQL no puede decidir solo por la ausencia
# declarada de un texto, o de una columna de SQLite sin afinidad:
# * `"perfil_muestra"`: la muestra de la corrida lee la tabla entera;
# * `"lista"`: la muestra es una parte, pero la corrida leyo enteros los valores
#   distintos de la columna y sabe cuales son ausencia declarada;
# * `"ninguna"`: no se publica, y el motivo dice por que.
.fuente_ausencia_declarada_dbi <- function(cubre_tabla, lista_entera = FALSE) {
  if (isTRUE(cubre_tabla)) {
    "perfil_muestra"
  } else if (isTRUE(lista_entera)) "lista" else "ninguna"
}

# Las cifras que el resumen dejo pendientes por la ausencia declarada, tomadas
# de `perfil_muestra` cuando lee la tabla entera: las filas duplicadas
# (`meta$duplicados_exactos$pendiente`) y las de cada columna cuya regla de
# `aplicabilidad` no se aplico en el SQL (`meta$politica_ausencia$sin_universo`).
# Es el recurso de `.texto_numerico_desde_perfil_dbi()`: `calculado`, con
# `metodo = "perfil_muestra"` y sin otra consulta. Si la muestra es una parte,
# quedan `no_disponible`.
.completar_desde_perfil_dbi <- function(resumen, bloque, preparacion, tabla) {
  if (!is.list(resumen)) return(resumen)
  perfil <- if (is.list(bloque)) bloque$perfil else NULL
  cubre <- identical(
    .fuente_ausencia_declarada_dbi(.perfil_cubre_tabla_dbi(perfil, preparacion)),
    "perfil_muestra"
  )
  duplicados <- resumen$meta$duplicados_exactos
  if (is.list(duplicados) && isTRUE(duplicados$pendiente)) {
    duplicados <- .duplicados_desde_perfil_dbi(
      duplicados, perfil, cubre, cambio = isTRUE(preparacion$tabla_cambio),
      exactas = !identical(bloque$filas_exactas, FALSE)
    )
    resumen$meta$duplicados_exactos <- duplicados
    if (identical(duplicados$estado, "no_disponible")) {
      resumen$cobertura <- rbind(
        resumen$cobertura, .cobertura_duplicados_sin_medir_dbi(duplicados, tabla)
      )
    }
  }
  if (!cubre || !is.data.frame(perfil$columnas) ||
      !is.data.frame(resumen$columnas) || !is.data.frame(resumen$sql)) {
    return(resumen)
  }
  no_logicas <- if (is.data.frame(bloque$aplicabilidad_no_logica)) {
    as.character(bloque$aplicabilidad_no_logica$columna)
  } else character()
  for (campo in as.character(resumen$meta$politica_ausencia$sin_universo)) {
    resumen <- .columna_desde_perfil_dbi(
      resumen, perfil, campo, instante = bloque$instantes[[campo]],
      exacta = !campo %in% bloque$inexactas
    )
    # Una regla que sobre las filas leidas no dio un valor logico no se aplico
    # por ningun camino: las cifras son de todas las filas, y la declara el
    # bloque que la encontro.
    if (length(no_logicas) && !is.na(.indice_nombre(campo, no_logicas))) {
      politica <- resumen$meta$politica_ausencia
      politica$aplicabilidad <- setdiff(politica$aplicabilidad, campo)
      resumen$meta$politica_ausencia <- politica
    }
  }
  resumen
}

# Una cuenta de duplicados hecha con las escrituras que leyo la muestra, cuando la
# tabla cambio: vuelve a quedar pendiente, con el motivo del motor.
.duplicados_sin_confirmar_dbi <- function(duplicados, plan) {
  if (!is.list(duplicados)) return(duplicados)
  for (campo in c("filas_duplicadas", "filas_en_grupos_duplicados")) {
    duplicados[[campo]] <- NA_real_
  }
  duplicados$estado <- "no_disponible"
  duplicados$pendiente <- TRUE
  duplicados$motivo_motor <- plan$motivo_motor
  duplicados
}

.duplicados_desde_perfil_dbi <- function(duplicados, perfil, cubre,
                                         exactas = TRUE, cambio = FALSE) {
  duplicados$pendiente <- NULL
  motor <- duplicados$motivo_motor
  duplicados$motivo_motor <- NULL
  numero <- function(campo) {
    x <- suppressWarnings(as.numeric(perfil$general[[campo]]))
    if (length(x) == 1L && is.finite(x)) x else NA_real_
  }
  if (!cubre) {
    duplicados$motivo <- paste(motor, if (cambio) {
      "La tabla cambi\u00f3 entre las lecturas, y `perfil_muestra` es de otras filas."
    } else "`perfil_muestra` no lee la tabla entera.")
    return(duplicados)
  }
  if (!isTRUE(exactas)) {
    duplicados$motivo <- paste(
      motor, "`perfil_muestra` tampoco: tiene valores que R no distingue, o que",
      "su controlador puede entregar recortados."
    )
    return(duplicados)
  }
  filas <- numero("filas_duplicadas")
  en_grupos <- numero("filas_en_grupos_duplicados")
  if (is.na(filas) || is.na(en_grupos)) {
    duplicados$motivo <- paste(
      motor, "`perfil_muestra`, que lee la tabla entera, tampoco las cuenta."
    )
    return(duplicados)
  }
  duplicados$filas_duplicadas <- filas
  duplicados$filas_en_grupos_duplicados <- en_grupos
  duplicados$estado <- "calculado"
  duplicados$fuente <- "perfil_muestra"
  duplicados$criterio <- paste(
    duplicados$criterio,
    "Contadas en `perfil_muestra`, que lee la tabla entera, con la ausencia",
    "declarada como faltante."
  )
  duplicados$motivo <- NA_character_
  duplicados
}

.cobertura_duplicados_sin_medir_dbi <- function(duplicados, tabla) {
  .registro_cobertura_dbi(
    "resumen_tabla", .texto_tabla_dbi(tabla), "no_disponible",
    paste0("Duplicados exactos no medidos: ", duplicados$motivo),
    "Revisar el motivo en `resumen_tabla$meta$duplicados_exactos`."
  )
}

# Los `tipo_declarado` de `perfilar()` de una columna numerica.
.TIPOS_NUMERICOS_PERFIL_DBI <- c("entero", "doble", "integer64")

# Las cifras de `campo` que `.resultados_sin_universo_dbi()` retiro, con las de
# su fila en `perfil$columnas`, que aplica la regla. Lo que el resumen no midio
# por otra causa conserva su estado. `instante` trae lo que cuenta celdas en una
# columna de fechas (`.instantes_de_muestra_dbi()`). Si R no representa cada
# celda (`exacta`), solo se toma lo que no mira el valor: cuantas hay.
.columna_desde_perfil_dbi <- function(resumen, perfil, campo, instante = NULL,
                                      exacta = TRUE) {
  columnas <- resumen$columnas
  sql <- resumen$sql
  j <- .indice_nombre(campo, as.character(columnas$columna))
  i <- .indice_nombre(campo, as.character(perfil$columnas$columna))
  if (is.na(j) || is.na(i)) return(resumen)
  fila <- perfil$columnas[i, , drop = FALSE]
  del_valor <- setdiff(
    .CAMPOS_UNIVERSO_RESUMEN_DBI, c("n_validos", "n_faltantes", "prop_faltantes")
  )
  if (!exacta) {
    for (nombre in intersect(del_valor, names(fila))) fila[[nombre]][[1L]] <- NA
  }
  numero <- function(nombre) {
    x <- if (nombre %in% names(fila)) {
      suppressWarnings(as.numeric(fila[[nombre]][[1L]]))
    } else NA_real_
    if (length(x) == 1L && is.finite(x)) x else NA_real_
  }
  validos <- numero("n_aplicables") - numero("n_faltantes")
  protegida <- "dato_personal_protegido" %in% names(fila) &&
    isTRUE(fila$dato_personal_protegido[[1L]])
  if (is.list(instante) && !protegida) {
    for (nombre in intersect(names(instante$valores), names(fila))) {
      fila[[nombre]] <- instante$valores[[nombre]]
    }
  } else instante <- NULL
  poner <- function(nombre, valor) {
    if (!nombre %in% names(columnas)) return(invisible(NULL))
    columna <- columnas[[nombre]]
    columna[[j]] <- if (is.integer(columna) && is.numeric(valor) &&
                        isTRUE(valor == trunc(valor)) &&
                        isTRUE(abs(valor) <= .Machine$integer.max)) {
      as.integer(valor)
    } else if (is.character(columna)) as.character(valor) else valor
    columnas[[nombre]] <<- columna
    invisible(NULL)
  }
  retiradas <- which(
    as.character(sql$columna) %in% campo &
      as.character(sql$metrica) %in% .CAMPOS_UNIVERSO_RESUMEN_DBI &
      as.character(sql$estado) %in% "no_disponible" &
      startsWith(ifelse(is.na(sql$motivo), "", as.character(sql$motivo)),
                 .PREFIJO_SIN_UNIVERSO_DBI)
  )
  # Lo que el motor no pudo medir por valores de filas donde la regla no se
  # cumple -un entero que no entra en un doble- si lo mide `perfilar()`: se toma
  # de ahi cuando hay cifra, y si no, conserva su motivo. Solo en una columna
  # numerica: el resumen no publica el desvio de una fecha, y `perfilar()` si.
  numerica <- "tipo_declarado" %in% names(fila) &&
    as.character(fila$tipo_declarado[[1L]]) %in% .TIPOS_NUMERICOS_PERFIL_DBI
  no_medidas <- if (numerica) setdiff(which(
    as.character(sql$columna) %in% campo &
      as.character(sql$metrica) %in% intersect(
        .CAMPOS_UNIVERSO_RESUMEN_DBI, names(fila)
      ) &
      as.character(sql$estado) %in% "no_disponible"
  ), retiradas) else integer()
  no_medidas <- no_medidas[vapply(no_medidas, function(k) {
    valor <- fila[[as.character(sql$metrica[[k]])]][[1L]]
    length(valor) == 1L && !is.na(valor)
  }, logical(1L))]
  for (k in c(retiradas, no_medidas)) {
    metrica <- as.character(sql$metrica[[k]])
    valor <- if (identical(metrica, "n_validos")) {
      validos
    } else if (metrica %in% names(fila)) fila[[metrica]][[1L]] else NA
    con_valor <- length(valor) == 1L && !is.na(valor)
    if (con_valor) {
      poner(metrica, if (is.numeric(valor)) as.numeric(valor) else
        as.character(valor))
    }
    # Una cifra que la memoria no publica sigue como las demas sin valor: el
    # estado lo deciden `.estado_magnitudes_dbi()` y `.declarar_sin_valor_dbi()`
    # (no hay moda, no hay valores, menos de dos para el desvio).
    sql$estado[[k]] <- "calculado"
    sql$motivo[[k]] <- NA_character_
    if (isTRUE(validos == 0)) {
      if (metrica %in% c("moda", "frecuencia_moda")) {
        sql$estado[[k]] <- "sin_valores"
        sql$motivo[[k]] <- .MOTIVO_SIN_NO_NULOS_DBI
      }
    } else if (protegida && (
      identical(as.character(valor), "[valor protegido]") ||
        (!con_valor && metrica %in% c("moda", "minimo", "maximo", "media",
                                      "mediana", "desvio"))
    )) {
      sql$estado[[k]] <- "omitido_por_privacidad"
      sql$motivo[[k]] <- .MOTIVO_COLUMNA_PROTEGIDA_DBI
    } else if (!con_valor && metrica %in% names(instante$motivos)) {
      sql$estado[[k]] <- "no_disponible"
      sql$motivo[[k]] <- instante$motivos[[metrica]]
    } else if (!exacta && metrica %in% del_valor) {
      sql$estado[[k]] <- "no_disponible"
      sql$motivo[[k]] <- .MOTIVO_CELDAS_SIN_DISTINGUIR_DBI
    }
    sql$metodo[[k]] <- "perfil_muestra"
  }
  for (nombre in c("n_aplicables", "n_no_aplica",
                   "n_aplicabilidad_indeterminada",
                   "n_valores_excluidos_resumen")) {
    poner(nombre, numero(nombre))
  }
  resumen$columnas <- columnas
  resumen$sql <- sql
  # La clase de la columna la dice el esquema, como siempre.
  hechos <- .hechos_perfil_muestra_dbi(
    columnas[j, , drop = FALSE], perfil$columnas
  )[[campo]]
  if (is.list(hechos)) {
    hechos$clase <- NULL
    resumen$hechos_columnas[[campo]] <- hechos
  }
  resumen <- .con_vecinos_de_columna_dbi(
    resumen, campo, perfil$meta$centinelas_con_vecinos
  )
  .con_regla_aplicada_dbi(resumen, campo)
}

# `meta$centinelas_con_vecinos` con las filas de `campo` que trae `tabla`: las de la
# cuenta que quedo publicada en esa columna.
.con_vecinos_de_columna_dbi <- function(resumen, campo, tabla) {
  de_ella <- function(x) {
    .nombres_para_operar(as.character(x$columna)) %in% .nombres_para_operar(campo)
  }
  actual <- resumen$meta$centinelas_con_vecinos
  nueva <- rbind(
    actual[!de_ella(actual), , drop = FALSE], tabla[de_ella(tabla), , drop = FALSE]
  )
  rownames(nueva) <- NULL
  resumen$meta$centinelas_con_vecinos <- nueva
  resumen
}

# El resumen, que ya publica las cifras de `campo` con su regla.
.con_regla_aplicada_dbi <- function(resumen, campo) {
  politica <- resumen$meta$politica_ausencia
  politica$sin_universo <- setdiff(as.character(politica$sin_universo), campo)
  if (!length(politica$sin_universo)) politica$sin_universo <- NULL
  if (is.data.frame(politica$sin_aplicar)) {
    politica$sin_aplicar <- politica$sin_aplicar[!(
      as.character(politica$sin_aplicar$politica) %in% "aplicabilidad" &
        as.character(politica$sin_aplicar$columna) %in% campo
    ), , drop = FALSE]
    rownames(politica$sin_aplicar) <- NULL
  }
  politica$aplicabilidad <- union(as.character(politica$aplicabilidad), campo)
  resumen$meta$politica_ausencia <- politica
  resumen
}

# ---- Lo que R distingue de cada celda leida --------------------------------
#
# Una cifra de `perfil_muestra` puede ir en el resumen, en lugar de la del motor,
# solo si R representa cada celda que cuenta: si junta dos, los distintos, la
# moda, su frecuencia, el desvio y los duplicados son de otra columna. Esta es la
# unica regla que lo decide, por celda (`x`) y con el tipo que guarda el motor.
# `TRUE` si la representa, `FALSE` si puede juntarla con otra, `NA` si no se sabe.
# Para reemplazar al motor hace falta un `TRUE`:
#
#   - un texto, un entero de R, un `integer64` o una fecha llegan exactos;
#   - un instante, con `.doble_distingue_instante_dbi()` y la rejilla de su tipo;
#     con mas precision que el microsegundo, solo el infinito. Una duracion, de a
#     cien nanosegundos (`TIME(7)`), salvo un `INTERVAL`, que guarda microsegundos;
#   - un decimal, si sus cifras no pasan de quince: hasta ahi cada uno tiene su
#     doble, y ese doble se escribe como el. Sin escala declarada no se sabe por
#     debajo de 2^53;
#   - un entero que llego como doble, por debajo de 2^53;
#   - un numero de coma flotante del motor es ese doble.
#
# De un tipo que no se conoce, un doble tampoco dice de que valor viene. SQLite guarda
# los decimales como el doble que se lee, salvo los enteros, que pueden ser mas
# anchos. `margen` estrecha la rejilla de los instantes.
.celdas_exactas_dbi <- function(x, tipo, conexion, margen = 1) {
  todas <- rep(TRUE, NROW(x))
  if (!is.double(x) || inherits(x, c("integer64", "Date")) ||
      !is.null(dim(x))) {
    return(todas)
  }
  valor <- as.numeric(x)
  limpio <- if (length(tipo) == 1L && !is.na(tipo)) {
    .minusculas_ascii(trimws(as.character(tipo)))
  } else ""
  flotante <- grepl("^(double|real|float|binary_(double|float))", limpio,
                    useBytes = TRUE)
  sqlite <- !is.null(conexion) &&
    grepl("sqlite", .senas_conexion_dbi(conexion), fixed = TRUE, useBytes = TRUE)
  exactas <- if (inherits(x, "POSIXt")) {
    if (sqlite) return(todas)
    if (.es_tipo_submicro_dbi(tipo)) is.infinite(valor) else {
      .doble_distingue_instante_dbi(
        valor, .rejilla_instante_dbi(tipo, conexion) / margen
      )
    }
  } else if (inherits(x, "difftime")) {
    .doble_distingue_instante_dbi(
      as.numeric(x, units = "secs"),
      if (startsWith(limpio, "interval")) 1e-6 else 1e-7
    )
  } else if (flotante) {
    return(todas)
  } else if (sqlite || .tipo_declarado_entero_ancho_dbi(tipo)) {
    abs(valor) < .MAX_ENTERO_EXACTO_DBI
  } else if (.tipo_decimal_o_moneda_dbi(tipo)) {
    escala <- if (limpio %in% c("money", "smallmoney")) 4L else
      .escala_declarada_dbi(tipo)
    if (is.na(escala)) {
      ifelse(abs(valor) < .MAX_ENTERO_EXACTO_DBI, NA, FALSE)
    } else abs(valor) * 10^escala < 1e15
  } else NA & todas
  exactas[is.na(valor)] <- TRUE
  exactas
}

.MOTIVO_CELDAS_SIN_DISTINGUIR_DBI <- paste(
  "La cifra saldr\u00eda de `perfil_muestra`, y R lee esta columna con un doble",
  "que no distingue todas sus cifras: valores distintos se contar\u00edan como",
  "uno."
)

# Los pares de controlador y tipo cuyo valor llega a R entero, comprobados
# leyendo dos valores vecinos (`test-ausencia-declarada-precision-dbi.R`). Ni el
# tipo ni la celda que llego dicen que el controlador la recorto: `odbc` corta un
# `TIME(3)` al segundo, RMySQL redondea un `FLOAT` a seis cifras. Es una lista
# cerrada: lo que no esta no se comprobo. RSQLite entrega lo que la celda guarda,
# salvo con `extended_types`, que lo convierte. En los servidores no estan los
# instantes ni el `FLOAT` de RMySQL (`test-ausencia-declarada-motores.R` y
# `test-local-ausencia-declarada-mysql.R`).
.TIPOS_FIELES_DUCKDB <- paste0(
  "^(u?(tiny|small|big|huge)int|u?integer|boolean|decimal|float|real|double|",
  "varchar|date|time|timestamp(_s|_ms|_ns)?|timestamp with time zone|uuid|blob)",
  "(\\(.*\\))?$"
)
.TIPOS_FIELES_SERVIDOR <- list(
  RPostgres = c(
    "int2", "int4", "int8", "float4", "float8", "numeric", "bool", "text",
    "varchar", "bpchar", "date"
  ),
  RMariaDB = c(
    "tinyint", "smallint", "mediumint", "int", "bigint", "float", "double",
    "decimal", "char", "varchar", "tinytext", "text", "mediumtext", "longtext",
    "date"
  ),
  odbc = c(
    "tinyint", "smallint", "int", "bigint", "real", "float", "decimal",
    "numeric", "bit", "char", "nchar", "varchar", "nvarchar", "date"
  )
)
.TIPOS_FIELES_SERVIDOR$RMySQL <- setdiff(.TIPOS_FIELES_SERVIDOR$RMariaDB, "float")

.controlador_fiel_dbi <- function(conexion, tipo, x = NULL) {
  senas <- .senas_conexion_dbi(conexion)
  if (grepl("sqlite", senas, fixed = TRUE, useBytes = TRUE)) {
    return(!inherits(x, c("Date", "POSIXt", "difftime")))
  }
  if (length(tipo) != 1L || is.na(tipo)) return(FALSE)
  tipo <- .minusculas_ascii(trimws(as.character(tipo)))
  if (grepl("duckdb", senas, fixed = TRUE, useBytes = TRUE)) {
    return(grepl(.TIPOS_FIELES_DUCKDB, tipo, perl = TRUE))
  }
  controlador <- .controlador_dbi(conexion)
  if (identical(controlador, "odbc") &&
      !identical(.motor_faltantes_dbi(senas), "sqlserver")) {
    return(FALSE)
  }
  length(controlador) == 1L && !is.na(controlador) &&
    trimws(sub("[(].*$", "", tipo)) %in% .TIPOS_FIELES_SERVIDOR[[controlador]]
}

# Si cada celda de las filas leidas es la que guarda el motor: el controlador la
# entrega entera y R la representa. Sin eso la muestra no puede contar filas
# duplicadas, que es el ultimo recurso cuando el motor no las cuenta. Con el
# doble de margen en los
# instantes: vale aunque el controlador redondee la fraccion aparte de los
# segundos.
.filas_exactas_muestra_dbi <- function(conexion, datos, tipos_motor,
                                       tipos_declarados) {
  all(vapply(names(datos), function(campo) {
    x <- datos[[campo]]
    tipo <- .tipo_instante_columna_dbi(
      tipos_motor, tipos_declarados, campo, NA_integer_
    )
    .controlador_fiel_dbi(conexion, tipo, x) &&
      all(.celdas_exactas_dbi(x, tipo, conexion, margen = 2) %in% TRUE)
  }, logical(1L)))
}

# Que celdas de la muestra deja fuera la regla de su columna. `perfilar()` ya la
# evaluo sobre estas filas y dio sus avisos: aca no se repiten.
.fuera_de_la_regla_muestra_dbi <- function(datos, argumentos) {
  suppressWarnings(.mascaras_ausencia_muestra_dbi(
    datos, argumentos, centinelas = FALSE
  ))
}

# De `columnas`, las que tienen entre las filas de su regla alguna celda que R no
# representa, o que su controlador puede no entregar entera. Las de instantes tienen su cuenta por celda
# (`.instantes_de_muestra_dbi()`).
.columnas_inexactas_muestra_dbi <- function(conexion, datos, columnas,
                                            tipos_motor, tipos_declarados,
                                            argumentos) {
  if (!length(columnas)) return(character())
  no_aplica <- .fuera_de_la_regla_muestra_dbi(datos, argumentos)
  columnas[!vapply(columnas, function(campo) {
    x <- datos[[campo]]
    tipo <- .tipo_instante_columna_dbi(
      tipos_motor, tipos_declarados, campo, NA_integer_
    )
    .controlador_fiel_dbi(conexion, tipo, x) && (
      inherits(x, "POSIXt") || all(.celdas_exactas_dbi(
        x[!no_aplica(campo, x)], tipo, conexion
      ) %in% TRUE)
    )
  }, logical(1L))]
}

# ---- Los instantes que la muestra no distingue ----------------------------
#
# Un instante llega a R como un doble, que lejos de 1970 no separa un
# microsegundo: dos celdas de `9999-12-31` pueden ser una sola en la muestra. El
# motor las distingue, y una cifra que sale de `perfil_muestra` en lugar del SQL
# tiene que distinguirlas tambien, o no publicarse. En SQLite el instante es el
# numero que guarda.
.tipo_instante_columna_dbi <- function(tipos_motor, tipos_declarados, campo, i) {
  tipo <- .atributo_columna_dbi(tipos_motor, campo, i) %||% NA_character_
  if (is.na(tipo) || !nzchar(tipo)) {
    tipo <- .atributo_columna_dbi(tipos_declarados, campo, i) %||% NA_character_
  }
  tipo
}

# La proyeccion de la muestra con los instantes que el doble no distingue
# escritos por el motor (`.instante_escrito_muestra_dbi()`), para las columnas
# cuya moda y cuyos distintos saldran de la muestra. La escritura va pegada
# detras de su columna, en el mismo elemento, como las auxiliares de las fechas.
.con_instantes_escritos_dbi <- function(conexion, campos, expresiones, prototipo,
                                        tipos_motor, tipos_declarados,
                                        columnas, marcadas = NULL) {
  alias <- character()
  # En una lista cerca del tope del motor no hay lugar, y pegada detras de una
  # marca le impediria a `.lista_select_dbi()` juntarlas: no se piden, y lo que
  # el doble no distingue queda sin publicar.
  minimos <- attr(marcadas, "minimos", exact = TRUE)
  if (length(campos) + NROW(marcadas) + length(columnas) +
        length(unique(minimos$auxiliar)) > .tope_lista_select_dbi(conexion)) {
    return(list(expresiones = expresiones, alias = alias))
  }
  for (campo in columnas) {
    i <- .indice_nombre(campo, campos)
    if (is.na(i) || length(expresiones) != length(campos)) next
    leida <- .atributo_columna_dbi(prototipo, campos[[i]], i)
    if (!inherits(leida, "POSIXt")) next
    escrita <- .instante_escrito_muestra_dbi(
      conexion, .citar_identificador_dbi(conexion, campos[[i]]), leida,
      .tipo_instante_columna_dbi(tipos_motor, tipos_declarados, campos[[i]], i)
    )
    if (is.null(escrita)) next
    nombre <- paste0("lupa_instante_", i)
    while (.minusculas_ascii(nombre) %in%
           .minusculas_ascii(as.character(campos))) nombre <- paste0(nombre, "_")
    expresiones[[i]] <- paste0(
      expresiones[[i]], ", ", escrita, " AS ",
      .citar_identificador_dbi(conexion, nombre)
    )
    alias[[as.character(campos[[i]])]] <- nombre
  }
  list(expresiones = expresiones, alias = alias)
}

# La moda, su frecuencia y los distintos de las fechas y los instantes de
# `columnas`, contados por celda en la muestra, con la regla del resumen (`.moda_instante_muestra_dbi()`), o el
# motivo con que no se publican. `escritos` son los textos del motor por columna.
.instantes_de_muestra_dbi <- function(conexion, datos, columnas, escritos,
                                      tipos_motor, tipos_declarados,
                                      argumentos) {
  tipo_de <- function(campo) .tipo_instante_columna_dbi(
    tipos_motor, tipos_declarados, campo, NA_integer_
  )
  salida <- list()
  columnas <- columnas[vapply(columnas, function(campo) {
    inherits(datos[[campo]], c("Date", "POSIXt"))
  }, logical(1L))]
  if (length(columnas)) {
    no_aplica <- .fuera_de_la_regla_muestra_dbi(datos, argumentos)
  }
  for (campo in columnas) {
    x <- datos[[campo]]
    cuentan <- !is.na(x) & !no_aplica(campo, x)
    x <- x[cuentan]
    if (!length(x)) next
    tipo <- tipo_de(campo)
    if (.tipo_instante_nanosegundos_dbi(tipo) && is.null(escritos[[campo]])) {
      salida[[campo]] <- list(
        valores = list(moda = NA_character_, frecuencia_moda = NA_real_,
                       n_distintos = NA_real_, tasa_distintos = NA_real_),
        motivos = list(
          moda = .MOTIVO_MODA_NANOSEGUNDOS,
          frecuencia_moda = .MOTIVO_INSTANTES_SIN_DISTINGUIR_DBI,
          n_distintos = .MOTIVO_INSTANTES_SIN_DISTINGUIR_DBI,
          tasa_distintos = .MOTIVO_INSTANTES_SIN_DISTINGUIR_DBI
        )
      )
      next
    }
    escrito <- if (is.null(escritos[[campo]])) {
      rep(NA_character_, length(x))
    } else as.character(escritos[[campo]])[cuentan]
    moda <- .moda_instante_muestra_dbi(x, escrito, tipo, conexion)
    valores <- list(
      # El infinito, como lo escribe el motor.
      moda = sub("^(-?)Inf$", "\\1infinity", moda$moda),
      frecuencia_moda = as.numeric(moda$frecuencia)
    )
    motivos <- list()
    if (!is.null(moda$motivo)) {
      motivos <- list(moda = moda$motivo,
                      frecuencia_moda = .MOTIVO_INSTANTES_SIN_DISTINGUIR_DBI)
    }
    if (inherits(x, "POSIXt")) {
      separadas <- !is.na(escrito) |
        .celdas_exactas_dbi(
          x, .tipo_con_escritura_dbi(tipo, escritos[[campo]]), conexion
        ) %in% TRUE
      n <- if (all(separadas)) {
        as.numeric(length(unique(escrito[!is.na(escrito)])) +
                     length(unique(as.numeric(x)[is.na(escrito)])))
      } else NA_real_
      valores$n_distintos <- n
      valores$tasa_distintos <- n / length(x)
      if (is.na(n)) motivos[c("n_distintos", "tasa_distintos")] <-
        .MOTIVO_INSTANTES_SIN_DISTINGUIR_DBI
    }
    salida[[campo]] <- list(valores = valores, motivos = motivos)
  }
  salida
}

.MOTIVO_INSTANTES_SIN_DISTINGUIR_DBI <- paste(
  "La cifra sale de `perfil_muestra`, y R lee estos instantes con un doble que",
  "no distingue toda la fracci\u00f3n de segundo que guarda el motor: celdas",
  "distintas se contar\u00edan como una."
)

# Lo que el resumen publicaria de cada columna de `cuales`, cuya regla entro en el
# SQL con las escrituras corrientes de un texto y la corrida todavia no confirmo:
# su fila de `columnas`, sus estados y sus hechos, armados con la regla dada por
# aplicada. `leidas`, los textos que cada regla lee (`ausencia$por_comprobar`);
# `disfrazados`, la cuenta de cada una (`.faltantes_dbi_mapa()`).
.cifras_por_confirmar_dbi <- function(cuales, campos, resultados, columnas,
                                      hechos, por_comprobar,
                                      disfrazados = list()) {
  salida <- list()
  for (campo in cuales) {
    i <- .indice_nombre(campo, campos)
    if (is.na(i) || i > length(resultados) || i > nrow(columnas)) next
    salida[[campo]] <- list(
      fila = columnas[i, , drop = FALSE], sql = resultados[[i]]$sql,
      hechos = hechos[[campo]], leidas = por_comprobar[[campo]],
      disfrazados = disfrazados[[campo]]
    )
  }
  salida
}

# De cada texto que leen esas reglas, si en la muestra las escrituras corrientes
# son todas las celdas declaradas, y solo ellas (`.centinelas_canonicos_dbi()`).
# Vale si la muestra leyo la tabla entera.
.textos_canonicos_muestra_dbi <- function(cifras, crudos, datos, argumentos,
                                          texto_guardado = character()) {
  leidas <- unique(unlist(lapply(cifras, `[[`, "leidas"), use.names = FALSE))
  salida <- list()
  for (campo in leidas) {
    j <- .indice_nombre(campo, names(crudos))
    i <- .indice_nombre(campo, names(datos))
    if (is.na(i) || is.na(j)) next
    textos <- .texto_analizable(as.character(datos[[i]]))$valores
    salida[[campo]] <- .centinelas_canonicos_dbi(
      list(crudos = list(
        valores = unique(as.character(crudos[[j]])),
        convencion = .analizar_numeros_texto(textos)$convencion
      )),
      list(
        numericos = .sentinelas_de_columna(
          argumentos[["sentinelas_numericos"]], campo
        ),
        cadenas = .cadenas_de_columna(argumentos[["cadenas_ausencia"]], campo),
        texto_guardado = campo %in% texto_guardado
      )
    )
  }
  salida
}

# El resumen con lo que el motor midio de las columnas cuya regla quedo confirmada:
# todos los textos que lee escriben su ausencia solo de las formas corrientes. Es la
# misma fila, los mismos estados y los mismos hechos que si la corrida lo hubiera
# comprobado antes; confirma y no reemplaza ninguna cifra. Quien lo dijo -la lectura
# de los distintos, la muestra entera o una lectura aparte- no importa: ver
# `.confirmar_textos_dbi()`.
.resumen_con_reglas_confirmadas_dbi <- function(resumen, preparacion,
                                                presupuesto) {
  cifras <- presupuesto$cifras_por_confirmar
  presupuesto$cifras_por_confirmar <- NULL
  if (!length(cifras) || !is.data.frame(resumen$columnas) ||
      !is.data.frame(resumen$sql) || isTRUE(preparacion$tabla_cambio)) {
    return(resumen)
  }
  canonicos <- presupuesto$centinelas_canonicos
  corrientes <- names(Filter(isTRUE, canonicos))
  confirmadas <- names(Filter(function(x) {
    length(x$leidas) > 0L && all(x$leidas %in% corrientes)
  }, cifras))
  # La que se leyo y no se confirma deja de decir que no se leyo.
  for (leida in names(Filter(isFALSE, canonicos))) {
    corregir <- function(x) {
      if (is.data.frame(x) && is.character(x$motivo)) {
        x$motivo <- gsub(
          .motivo_regla_lee_dbi(leida, .CAUSA_ESCRITURAS_SIN_LEER_DBI),
          .motivo_regla_lee_dbi(leida, .CAUSA_ESCRITURA_AJENA_DBI),
          x$motivo, fixed = TRUE
        )
      }
      x
    }
    resumen$sql <- corregir(resumen$sql)
    resumen$cobertura <- corregir(resumen$cobertura)
    sin_aplicar <- resumen$meta$politica_ausencia$sin_aplicar
    if (is.data.frame(sin_aplicar)) {
      resumen$meta$politica_ausencia$sin_aplicar <- corregir(sin_aplicar)
    }
  }
  for (campo in confirmadas) {
    motor <- cifras[[campo]]
    j <- .indice_nombre(campo, as.character(resumen$columnas$columna))
    if (is.na(j)) next
    for (nombre in intersect(names(resumen$columnas), names(motor$fila))) {
      resumen$columnas[[nombre]][[j]] <- motor$fila[[nombre]][[1L]]
    }
    filas <- which(as.character(resumen$sql$columna) %in% campo)
    m <- match(as.character(resumen$sql$metrica[filas]),
               as.character(motor$sql$metrica))
    filas <- filas[!is.na(m)]
    m <- m[!is.na(m)]
    resumen$sql$estado[filas] <- motor$sql$estado[m]
    resumen$sql$motivo[filas] <- motor$sql$motivo[m]
    cuenta <- motor$disfrazados
    if (is.list(cuenta) && isTRUE(cuenta$exacta) && !isTRUE(cuenta$parcial) &&
        "n_faltantes_disfrazados" %in% names(resumen$columnas)) {
      resumen$columnas$n_faltantes_disfrazados[[j]] <- as.numeric(cuenta$n)
      resumen <- .con_vecinos_de_columna_dbi(
        resumen, campo, .tabla_centinelas_con_vecinos(
          stats::setNames(list(cuenta$con_vecinos), campo)
        )
      )
      filas <- .filas_disfrazados_sql_dbi(resumen$sql, campo)
      resumen$sql$estado[filas] <- "calculado"
      resumen$sql$motivo[filas] <- NA_character_
      resumen$ausencia_sin_leer <- resumen$ausencia_sin_leer[
        setdiff(names(resumen$ausencia_sin_leer), campo)
      ]
    }
    resumen$hechos_columnas[[campo]] <- motor$hechos
    resumen <- .con_regla_aplicada_dbi(resumen, campo)
  }
  resumen
}

# Las escrituras declaradas de `columnas` en una muestra que leyo la tabla
# entera, como las deja `.escrituras_ausencia_dbi()`: `crudos` son los valores
# como los entrego el motor y `datos` los que perfilo `perfilar()`, que es
# quien dice cuales son ausencia.
.escrituras_de_muestra_dbi <- function(conexion, columnas, crudos, datos,
                                       tipos_motor, argumentos) {
  salida <- list()
  motor <- .motor_faltantes_dbi(.senas_conexion_dbi(conexion))
  for (campo in columnas) {
    i <- .indice_nombre(campo, names(datos))
    j <- .indice_nombre(campo, names(crudos))
    if (is.na(i) || is.na(j)) next
    mascara <- .mascara_ausencia_declarada_entrada(
      datos[[i]],
      .sentinelas_de_columna(argumentos[["sentinelas_numericos"]], campo),
      .cadenas_de_columna(argumentos[["cadenas_ausencia"]], campo)
    )
    if (length(mascara) != NROW(crudos[[j]])) next
    escrituras <- .escrituras_para_el_motor_dbi(
      unique(as.character(crudos[[j]])[mascara])
    )
    expresion <- local({
      tipo <- .atributo_columna_dbi(tipos_motor, campo) %||% NA_character_
      function(ref) .sql_texto_binario_faltantes_dbi(ref, motor, tipo = tipo)
    })
    salida[[campo]] <- .escrituras_ausencia_dbi(conexion, escrituras, expresion)
  }
  salida
}

# Que escrituras son la ausencia declarada de un texto se sabe en un solo lugar:
# `presupuesto$escrituras_ausencia` (las que hay que leer como `NULL`) y
# `presupuesto$centinelas_canonicos` (si son solo las corrientes). Lo llenan tres
# lecturas, en este orden: la de los valores distintos del resumen, la muestra si
# leyo la tabla entera, y la de aca, que lee aparte los que falten. Lo consultan los
# dos que lo necesitan: la cuenta de filas duplicadas y las cifras de una regla que
# lee ese texto. Con dos lugares, una regla dependia de que hubiera duplicados por
# contar, y una que lee dos textos, de quien habia leido cada uno.
#
# Se decide por lo que la muestra leyo y no por el argumento que la acoto
# (`muestra`, `max_celdas_muestra`, `max_bytes_muestra`). La lectura aparte es una
# consulta por texto, con la cota de los demas, despues de la muestra y solo si el
# tope alcanza para todas las de su uso y para el cierre de estabilidad: no
# desplazan ninguna. Devuelve las consultas de cada uso y, si los duplicados no se
# van a poder contar, la causa y el motivo.
.confirmar_textos_dbi <- function(conexion, preparacion, presupuesto, bloque,
                                  tabla_sql, declaracion) {
  salida <- list(
    duplicados = 0, reglas = 0, causa = NULL, motivo = NULL, muestra = FALSE
  )
  # Sin muestra no se lee ninguna celda: lo confirma, o no, un agregado
  # (`.dudosas_ausencia_dbi()`).
  if (!.solicita_muestra_dbi(preparacion$bloque_muestra)) return(salida)
  plan <- preparacion$plan_duplicados
  de_duplicados <- if (is.list(plan) &&
                       identical(plan$modo, "lista_muestra")) {
    plan$por_lista
  } else character()
  de_reglas <- unique(as.character(unlist(
    lapply(presupuesto$cifras_por_confirmar, `[[`, "leidas"), use.names = FALSE
  )))
  if (.perfil_cubre_tabla_dbi(bloque$perfil, preparacion)) {
    salida$muestra <- TRUE
    for (campo in names(bloque$escrituras)) {
      presupuesto$escrituras_ausencia[[campo]] <- bloque$escrituras[[campo]]
    }
    for (campo in names(bloque$canonicos)) {
      presupuesto$centinelas_canonicos[[campo]] <- bloque$canonicos[[campo]]
    }
    return(salida)
  }
  campos <- preparacion$campos
  tipos_motor <- preparacion$esquema$tipos_motor
  alias <- function(nombre) .citar_identificador_dbi(conexion, nombre)
  politicas <- if (length(de_duplicados) || length(de_reglas)) {
    .politicas_faltantes_dbi(
      conexion, campos, preparacion$prototipo, preparacion$tipos, tipos_motor,
      rep(FALSE, length(campos)), declaracion$sentinelas_numericos,
      declaracion$cadenas_ausencia,
      texto_guardado = .columnas_texto_guardado_perfil_dbi(
        preparacion$tipo_mixto
      )
    )
  }
  leer <- function(campo, etapa) {
    i <- .indice_nombre(campo, campos)
    politica <- politicas[[campo]]
    # Una lista que ya vino cortada por la cota vendria igual.
    if (is.na(i) || !is.list(politica) || !isTRUE(politica$exacta) ||
        campo %in% presupuesto$textos_sobre_la_cota) return(FALSE)
    leida <- preparacion$campos_sql[[i]]
    crudos <- .faltantes_dbi_texto_crudos(
      conexion, tabla_sql, if (isTRUE(politica$texto_guardado)) {
        .expresion_texto_guardado_dbi(preparacion$esquema$campos_sql[[i]])
      } else leida, politica, presupuesto, etapa = etapa,
      universo = preparacion$universo, alias = alias
    )
    if (!is.list(crudos)) return(FALSE)
    presupuesto$centinelas_canonicos[[campo]] <-
      .centinelas_canonicos_dbi(crudos, politica)
    presupuesto$escrituras_ausencia[[campo]] <- .escrituras_ausencia_dbi(
      conexion, .escrituras_de_crudos_dbi(crudos, politica),
      .expresion_crudos_dbi(conexion, campo, leida, politica)
    )
    is.list(presupuesto$escrituras_ausencia[[campo]])
  }
  en_codigo <- function(x) paste0("`", x, "`", collapse = ", ")
  faltan <- de_duplicados[!vapply(de_duplicados, function(campo) {
    is.list(presupuesto$escrituras_ausencia[[campo]])
  }, logical(1L))]
  antes <- presupuesto$usadas
  if (length(faltan)) {
    salida$causa <- "sin_lista"
    if (.saldo_dbi(presupuesto) < length(faltan) + 2) {
      salida$causa <- "sin_tope"
      salida$motivo <- paste0(
        "`max_consultas` no alcanza para leer los valores de ",
        en_codigo(faltan), "."
      )
    } else {
      for (campo in faltan) if (!leer(campo, "duplicados_exactos")) {
        salida$motivo <- paste0(
          "no se pudieron leer enteros los valores distintos de ",
          en_codigo(campo), "."
        )
        break
      }
    }
  }
  salida$duplicados <- presupuesto$usadas - antes
  faltan <- de_reglas[vapply(de_reglas, function(campo) {
    is.null(presupuesto$centinelas_canonicos[[campo]])
  }, logical(1L))]
  antes <- presupuesto$usadas
  # Los duplicados van despues: su consulta tambien tiene que caber.
  if (length(faltan) && .saldo_dbi(presupuesto) >= length(faltan) + 1 +
      (length(de_duplicados) > 0L)) {
    for (campo in faltan) leer(campo, "faltantes_disfrazados")
  }
  salida$reglas <- presupuesto$usadas - antes
  salida
}

# Las filas duplicadas en el modo `"lista_muestra"`: la
# consulta que el resumen no podia escribir, mandada cuando ya se sabe como esta
# escrita la ausencia de cada texto (`.confirmar_textos_dbi()`). Si la muestra leyo
# la tabla entera, su perfil lleva la misma cifra, como cuando el motor la dio antes
# (`.reconciliar_duplicados_muestra_dbi()`). Si falta un texto, si las escrituras
# son demasiadas para mandarlas o si el tope no alcanza para ella y para el cierre de
# estabilidad, no se manda, y la cifra queda pendiente para
# `.completar_desde_perfil_dbi()`.
.duplicados_tras_muestra_dbi <- function(conexion, preparacion, presupuesto,
                                         resumen, bloque, tabla_sql, textos) {
  salida <- list(
    resumen = resumen, bloque = bloque, emitidas = textos$duplicados,
    causa = textos$causa
  )
  plan <- preparacion$plan_duplicados
  if (!is.list(plan) || !identical(plan$modo, "lista_muestra")) return(salida)
  if (length(textos$motivo)) {
    salida$resumen$meta$duplicados_exactos$motivo_motor <- paste(
      "No se cuentan filas duplicadas exactas en el motor:", textos$motivo
    )
  }
  escrituras <- presupuesto$escrituras_ausencia
  if (!all(vapply(plan$por_lista, function(campo) is.list(escrituras[[campo]]),
                  logical(1L)))) {
    salida$causa <- textos$causa %||% "sin_escrituras"
    return(salida)
  }
  if (.saldo_dbi(presupuesto) < 2) {
    salida$causa <- "sin_tope"
    return(salida)
  }
  antes <- presupuesto$usadas
  duplicados <- .calcular_duplicados_exactos_dbi(
    conexion, tabla_sql, .duplicados_con_escrituras_dbi(
      conexion, plan, preparacion$campos, escrituras
    ), preparacion$dialecto, preparacion$universo, presupuesto = presupuesto
  )
  salida$emitidas <- textos$duplicados + presupuesto$usadas - antes
  salida$causa <- if (isTRUE(textos$muestra)) "muestra_entera" else "sin_lista"
  if (!identical(duplicados$estado, "calculado")) {
    duplicados$pendiente <- TRUE
    duplicados$motivo_motor <- duplicados$motivo
    salida$resumen$meta$duplicados_exactos <- duplicados
    return(salida)
  }
  salida$resumen$meta$duplicados_exactos <- duplicados
  if (!isTRUE(textos$muestra)) return(salida)
  perfil <- .actualizar_duplicados_perfil_muestra(
    bloque$perfil, as.integer(duplicados$filas_duplicadas),
    as.integer(duplicados$filas_en_grupos_duplicados),
    preparacion$n_total
  )
  diagnosticos <- perfil$cobertura_diagnosticos
  if (is.data.frame(diagnosticos) && "diagnostico" %in% names(diagnosticos)) {
    diagnosticos <- diagnosticos[
      !as.character(diagnosticos$diagnostico) %in% "filas_duplicadas", ,
      drop = FALSE
    ]
    rownames(diagnosticos) <- NULL
    perfil$cobertura_diagnosticos <- diagnosticos
  }
  salida$bloque$perfil <- perfil
  salida
}

# Quien cuenta los faltantes disfrazados en el motor, y cuando. `"resumen"`: los
# agregados, porque se sabe de antemano que la muestra es una parte de la tabla.
# `"muestra"`: con `muestra = Inf` los cuenta `perfilar()` si la lee entera, y si
# un tope la corta, el motor despues (`.faltantes_tras_muestra_dbi()`); cual de las
# dos se sabe recien al leer. `"nadie"`: no se pidio leer ninguna fila, o no se
# pidio contar en el motor.
.quien_cuenta_faltantes_dbi <- function(preparacion) {
  # `cuentas_tabla_entera = FALSE`: el motor no los cuenta; la muestra, en lo que lee.
  if (isFALSE(preparacion$cuentas_tabla_entera)) return("nadie")
  if (identical(preparacion$universo, "muestra_motor") ||
      is.finite(preparacion$muestra)) {
    "resumen"
  } else if (.solicita_muestra_dbi(preparacion$bloque_muestra)) {
    "muestra"
  } else "nadie"
}

# Las consultas de mas si la muestra se corta, a lo sumo: el lote que cuenta juntos los
# numeros, el de los que van aparte, y las de los textos y las guardas, que son las de
# una `muestra` finita.
# Sin ningun tope no se corta.
.faltantes_tarde_max_dbi <- function(preparacion, politicas, textos, guardas,
                                     topes) {
  if (!any(is.finite(topes))) return(0L)
  planas <- sum(vapply(politicas, function(policy) {
    isTRUE(policy$exacta) && !identical(policy$clase, "textual")
  }, logical(1L)))
  if (!planas && !textos && !guardas) return(0L)
  as.integer(
    2 * ceiling(planas / max(1, preparacion$tamano_lote_planos %||% 1)) +
      textos + guardas
  )
}

# Los faltantes disfrazados de la tabla cuando `muestra = Inf` no la leyo entera
# -la corto `max_celdas_muestra` o `max_bytes_muestra`, o la lectura fallo-: los
# cuenta el motor, como con una `muestra` finita, y con ellos las magnitudes de
# los textos numericos, que salen de la misma lectura.
#
# Es una pasada mas por la tabla, y no puede costar lo que el resumen: las columnas
# numericas se cuentan juntas, con lo que el resumen ya calculo de cada una
# (`numericos`, `.faltantes_numericos_tarde_dbi()`). `ejecutar` arma el resumen de
# las demas: los textos, las que tienen una regla de `aplicabilidad`, las que esas
# reglas leen y las `cerradas`, que se leen por lo que guarda cada fila
# (`.ausencia_sin_leer_sqlite_dbi()`). Devuelve el resumen y cuantas consultas mando.
.faltantes_tras_muestra_dbi <- function(resumen, preparacion, presupuesto,
                                        bloque, aplicabilidad, politicas,
                                        cerradas, numericos, ejecutar) {
  nada <- list(resumen = resumen, emitidas = 0)
  if (!identical(.quien_cuenta_faltantes_dbi(preparacion), "muestra") ||
      !is.data.frame(resumen$columnas) || !nrow(resumen$columnas) ||
      .perfil_cubre_tabla_dbi(bloque$perfil, preparacion)) {
    return(nada)
  }
  # Sin el total de filas -`max_consultas` no alcanzo ni para contarlas- no se sabe
  # si la muestra las leyo todas, y no hay saldo.
  if (!isTRUE(is.finite(.numero_dbi(preparacion$n_total)))) return(nada)
  # Lo que el primer resumen dejo anotado para el final de la corrida.
  anotado <- c(
    "cifras_por_confirmar", "duplicados_sin_lista", "proyeccion_distintos",
    "proyeccion_moda", "proyeccion_mediana", "estimacion_derrame",
    "estimacion_derrame_moda", "estimacion_derrame_mediana"
  )
  previo <- lapply(stats::setNames(anotado, anotado), function(nombre) {
    presupuesto[[nombre]]
  })
  presupuesto$cifras_por_confirmar <- NULL
  antes <- presupuesto$usadas
  presupuesto$etapa_tardia <- "faltantes_disfrazados"
  presupuesto$distintos_sabidos <- .distintos_sabidos_dbi(resumen)
  # El cierre de estabilidad va despues y tambien tiene que caber.
  reserva <- presupuesto$reserva
  presupuesto$reserva <- max(1, reserva %||% 0)
  on.exit({
    presupuesto$etapa_tardia <- presupuesto$distintos_sabidos <- NULL
    presupuesto$reserva <- reserva
  }, add = TRUE)
  preparacion$muestra <- max(1, nrow(resumen$columnas))
  preparacion$plan_duplicados <- NULL
  preparacion$conteo <- list(
    ok = TRUE, valor = preparacion$n_total, motivo = NA_character_,
    sql = resumen$meta$sql_conteo_filas
  )
  politicas <- politicas()
  campos <- names(politicas)
  de_reglas <- if (is.list(aplicabilidad)) c(
    names(aplicabilidad), unlist(lapply(aplicabilidad, function(f) {
      if (inherits(f, "formula")) all.vars(f)
    }), use.names = FALSE)
  )
  aparte <- .nombres_presentes(campos, c(de_reglas, cerradas)) |
    vapply(politicas, function(x) identical(x$clase, "textual"), logical(1L))
  juntas <- numericos(politicas[!aparte], preparacion)
  aparte <- campos[aparte | campos %in% juntas$sin_contar]
  # Un texto sale de la lista de sus valores; un numero, del lote que cuenta sus
  # validos y cada centinela, y su guarda se manda solo si alguno aparece.
  preparacion$metricas_ejecucion <- preparacion$metricas_columna <- if (!all(
    vapply(politicas[aparte], function(x) identical(x$clase, "textual"), logical(1L))
  )) "validos" else character()
  tarde <- .juntar_faltantes_tarde_dbi(
    campos, resumen, juntas,
    if (length(aparte)) ejecutar(preparacion, aparte)
  )
  nuevo <- presupuesto$cifras_por_confirmar
  for (nombre in anotado) presupuesto[[nombre]] <- previo[[nombre]]
  # Las de una regla sin confirmar esperan igual, con lo que ahora se conto. Si la
  # regla ya se confirmo al leer los textos, la cuenta es la de `tarde`.
  for (campo in names(previo$cifras_por_confirmar)) {
    anotada <- previo$cifras_por_confirmar[[campo]]
    otra <- nuevo[[campo]]
    con_texto <- .con_magnitudes_de_texto_dbi(
      list(columnas = anotada$fila, sql = anotada$sql,
           hechos_columnas = stats::setNames(list(anotada$hechos), campo)),
      if (is.null(otra)) tarde else list(
        columnas = otra$fila, sql = otra$sql,
        hechos_columnas = stats::setNames(list(otra$hechos), campo)
      ), campo
    )
    anotada$fila <- con_texto$columnas
    anotada$sql <- con_texto$sql
    anotada["hechos"] <- list(con_texto$hechos_columnas[[campo]])
    anotada$disfrazados <- otra$disfrazados %||%
      tarde$faltantes_disfrazados[[campo]]
    presupuesto$cifras_por_confirmar[[campo]] <- anotada
  }
  list(
    resumen = .resumen_con_faltantes_tarde_dbi(resumen, tarde),
    emitidas = presupuesto$usadas - antes
  )
}

# Si cada columna es numerica para la cuenta, como la decide el resumen.
.numericas_faltantes_dbi <- function(campos, preparacion) {
  salida <- vapply(seq_along(campos), function(i) {
    tipo <- .atributo_columna_dbi(preparacion$tipos, campos[[i]], i) %||%
      .atributo_columna_dbi(preparacion$esquema$tipos_motor, campos[[i]], i) %||%
      NA_character_
    .es_numerico_dbi(
      .atributo_columna_dbi(preparacion$prototipo, campos[[i]], i) %||% NA, tipo
    )
  }, logical(1L))
  stats::setNames(salida, campos)
}

# Cita los alias que arma el paquete, que son letras, cifras y guiones bajos: el motor
# cita uno y los demas salen de ahi. Citar cada uno era la mitad del costo de la cuenta
# en una tabla de 200 columnas.
.citador_de_alias_dbi <- function(conexion) {
  modelo <- .citar_identificador_dbi(conexion, "lupa_l1")
  partes <- strsplit(paste0(modelo, " "), "lupa_l1", fixed = TRUE)[[1L]]
  if (length(partes) != 2L) {
    return(function(nombre) .citar_identificador_dbi(conexion, nombre))
  }
  cierre <- substr(partes[[2L]], 1L, nchar(partes[[2L]]) - 1L)
  function(nombre) paste0(partes[[1L]], nombre, cierre)
}

# Los faltantes disfrazados de las columnas numericas cuando el resumen ya se
# calculo: lo que falta es cuantas veces esta cada centinela, y solo de los que caen
# entre el minimo y el maximo de su columna. Los demas valen 0 sin preguntar. Se
# piden todos juntos, de a `por_lote` columnas, con sumas de una sola pasada.
#
# La decision es la de siempre (`.faltantes_dbi_mapa()`), con las cifras del resumen:
# los distintos, los extremos y la frecuencia de la moda. Los vecinos de cada
# centinela van en la misma pasada. Las frecuencias que siguen a la moda las mira solo
# una numeracion densa, y si ningun valor se repite son todas 1. Una densa con
# repetidos, o una columna de la que el resumen no trae lo que hace falta, va en
# `sin_contar`: la cuenta sale por la via de siempre.
.faltantes_numericos_tarde_dbi <- function(
    conexion, tabla_sql, politicas, resumen, columnas_sql, originales,
    dobles_originales, presupuesto, por_lote, n_total) {
  columnas <- resumen$columnas
  nombres <- as.character(columnas$columna)
  sql <- resumen$sql
  alias <- .citador_de_alias_dbi(conexion)
  sabida <- function(campo, metrica) {
    k <- which(as.character(sql$columna) == campo &
                 as.character(sql$metrica) == metrica)
    # Una columna sin repetidos no tiene moda, y su frecuencia es 1.
    if (!length(k) || !as.character(sql$estado[[k[[1L]]]]) %in%
        c("calculado", "garantizado", "no_aplica")) return(NA_real_)
    i <- .indice_nombre(campo, nombres)
    if (is.na(i) || !metrica %in% names(columnas)) return(NA_real_)
    valor <- suppressWarnings(as.numeric(columnas[[metrica]][[i]]))
    if (length(valor) == 1L && is.finite(valor)) valor else NA_real_
  }
  sin_contar <- character()
  leidos <- resultados <- pedidos <- list()
  for (campo in names(politicas)) {
    policy <- politicas[[campo]]
    i <- .indice_nombre(campo, nombres)
    if (is.na(i)) next
    resultados[[campo]] <- list(fila = as.list(columnas[i, , drop = FALSE]))
    if (!isTRUE(policy$exacta)) next
    columna <- columnas_sql[campo]
    if (length(columna) != 1L || is.na(columna)) {
      sin_contar <- c(sin_contar, campo)
      next
    }
    pedido <- list(presentes = integer(), guardas = character())
    if (!isTRUE(policy$declarados)) {
      cifras <- vapply(
        c("n_validos", "n_distintos", "minimo", "maximo", "frecuencia_moda"),
        sabida, numeric(1L), campo = campo
      )
      candidatos <- as.numeric(policy$candidatos)
      extremos <- cifras[c("minimo", "maximo")]
      if (anyNA(extremos) || is.na(cifras[["n_validos"]])) {
        sin_contar <- c(sin_contar, campo)
        next
      }
      # Con holgura: un `REAL` guarda el centinela redondeado.
      holgura <- 1e-6 * pmax(1, abs(candidatos))
      pedido$presentes <- which(candidatos >= extremos[[1L]] - holgura &
                                  candidatos <= extremos[[2L]] + holgura)
      if (!length(pedido$presentes)) next
      densidad <- cifras[["n_distintos"]] / (extremos[[2L]] - extremos[[1L]] + 1)
      puede_ser_densa <- if (is.na(densidad)) {
        cifras[["n_validos"]] / (extremos[[2L]] - extremos[[1L]] + 1) >=
          .UMBRAL_DENSIDAD_SECUENCIA_ENTERA
      } else {
        # Y casi sin repetir: 120 valores en un millon de filas no son una numeracion.
        densidad >= .UMBRAL_DENSIDAD_SECUENCIA_ENTERA &&
          cifras[["n_distintos"]] >= .MIN_DISTINTOS_SECUENCIA_ENTERA &&
          (is.na(cifras[["frecuencia_moda"]]) || .numeracion_sin_repetir_conteos(
            cifras[["n_distintos"]], cifras[["n_validos"]],
            cifras[["frecuencia_moda"]]
          ))
      }
      if (puede_ser_densa && !identical(unname(cifras[["frecuencia_moda"]]), 1)) {
        sin_contar <- c(sin_contar, campo)
        next
      }
      es_candidato <- function(x) any(abs(candidatos - x) <= holgura)
      pedido$guardas <- c(
        if (es_candidato(extremos[[1L]])) "minimo_sin",
        if (es_candidato(extremos[[2L]])) "maximo_sin",
        if (puede_ser_densa) "n_valores",
        "n_no_enteras", .nombres_vecinos_dbi(pedido$presentes)
      )
      pedido$cifras <- cifras
    }
    pedido$aliases <- aliases <- .aliases_faltantes_dbi(
      policy, alias, 9998L, match(campo, names(politicas)), conexion,
      incluir_guardas = length(pedido$guardas) > 0L, incluir_distintos = FALSE
    )
    todas <- .expresiones_faltantes_dbi(
      conexion, policy, columna, aliases[setdiff(names(aliases), "minimo")],
      tabla_sql, columna_original = originales[[campo]],
      comparar_double_original = campo %in% dobles_originales
    )
    quiere <- c(
      unlist(aliases$candidatos[as.character(pedido$presentes)]),
      if (isTRUE(policy$declarados)) aliases$total
    )
    expresiones <- todas[vapply(todas, function(x) {
      any(endsWith(x, paste0(" AS ", quiere)))
    }, logical(1L))]
    if (length(pedido$guardas)) {
      guardas <- aliases
      attr(guardas, "guardas_pedidas") <- pedido$guardas
      expresiones <- c(expresiones, .expresiones_faltantes_dbi(
        conexion, policy, columna, guardas, tabla_sql, solo_guardas = TRUE,
        columna_original = originales[[campo]],
        comparar_double_original = campo %in% dobles_originales
      ))
    }
    if (length(expresiones) != length(quiere) + length(pedido$guardas)) {
      sin_contar <- c(sin_contar, campo)
      next
    }
    pedido$expresiones <- unname(expresiones)
    pedidos[[campo]] <- pedido
  }
  for (lote in .lotes_columnas_dbi(names(pedidos), max(1, por_lote %||% 1))) {
    sentencia <- paste0(
      "SELECT ", paste(unlist(lapply(pedidos[lote], `[[`, "expresiones"),
                              use.names = FALSE), collapse = ", "),
      " FROM ", tabla_sql
    )
    consulta <- .consultar_dbi(
      conexion, sentencia, presupuesto, etapa = "faltantes_disfrazados"
    )
    for (campo in lote) {
      leida <- .lectura_faltantes_tarde_dbi(
        consulta, sentencia, politicas[[campo]], pedidos[[campo]]
      )
      # Si la sentencia fallo, quizas por otra columna, esta va aparte.
      if (is.null(leida)) sin_contar <- c(sin_contar, campo) else
        leidos[[campo]] <- leida
    }
  }
  propios <- setdiff(names(politicas), sin_contar)
  mapa <- .faltantes_dbi_mapa(
    list(faltantes = leidos, conteos = list(), basicos = list(),
         n_total = n_total),
    resultados, politicas[propios], "tabla_completa"
  )
  list(
    mapa = mapa, sin_contar = sin_contar,
    sql = .registros_faltantes_dbi(
      mapa, leidos, politicas[propios], "tabla_completa", n_total
    )
  )
}

# Lo que la consulta junta trajo de una columna, con la forma que lee
# `.faltantes_dbi_mapa()`: lo que no se pregunto es lo que ya se sabia. `NULL` si
# falta algo.
.lectura_faltantes_tarde_dbi <- function(consulta, sentencia, policy, pedido) {
  aliases <- pedido$aliases
  leer <- function(nombre) .resultado_lote_dbi(consulta, sentencia, nombre, list())
  primero <- if (isTRUE(policy$declarados)) aliases$total else
    aliases$candidatos[[as.character(pedido$presentes[[1L]])]]
  medido <- leer(primero)
  if (!isTRUE(medido$ok)) return(NULL)
  con_valor <- function(valor) {
    medido$valor <- valor
    medido
  }
  if (isTRUE(policy$declarados)) {
    return(list(ok = TRUE, total = medido, candidatos = list(), sql = sentencia,
                validos = medido, metadatos = list()))
  }
  indices <- as.character(seq_along(policy$candidatos))
  candidatos <- stats::setNames(lapply(indices, function(k) {
    if (as.integer(k) %in% pedido$presentes) leer(aliases$candidatos[[k]]) else
      con_valor(0)
  }), indices)
  guardas <- stats::setNames(lapply(pedido$guardas, function(k) {
    leer(aliases$vecinos[[k]] %||% aliases[[k]])
  }), pedido$guardas)
  if (!all(vapply(c(candidatos, guardas), function(x) isTRUE(x$ok), logical(1L)))) {
    return(NULL)
  }
  # Un centinela que no aparece no cambia los extremos, y uno que es el unico valor
  # los deja sin cifra.
  vacio <- function(x) is.na(.numero_faltante_dbi(x))
  if (any(vapply(guardas, vacio, logical(1L)))) return(NULL)
  cifras <- pedido$cifras
  n <- function(nombre, si_no) guardas[[nombre]] %||% con_valor(si_no)
  moda <- if (is.na(cifras[["frecuencia_moda"]])) 1 else cifras[["frecuencia_moda"]]
  distintos <- if (is.na(cifras[["n_distintos"]])) 1 else cifras[["n_distintos"]]
  c(guardas[names(guardas) %in% names(aliases$vecinos)], list(
    ok = TRUE, candidatos = candidatos, sql = sentencia, metadatos = list(),
    total = con_valor(sum(vapply(candidatos, .numero_faltante_dbi, numeric(1L)))),
    validos = con_valor(cifras[["n_validos"]]), distintos = con_valor(distintos),
    minimo = con_valor(cifras[["minimo"]]), maximo = con_valor(cifras[["maximo"]]),
    minimo_sin = n("minimo_sin", cifras[["minimo"]]),
    maximo_sin = n("maximo_sin", cifras[["maximo"]]),
    n_valores = n("n_valores", cifras[["n_validos"]]),
    n_no_enteras = guardas$n_no_enteras, frecuencia_moda = con_valor(moda),
    top = rep(list(con_valor(moda)), .TOPE_SALTO_FRECUENCIAS + 1L)
  ))
}

# Las dos partes de la cuenta tardia, en el orden de las columnas y con la forma de un
# resumen: las que se contaron juntas y las que arma `ejecutar` (`otras`, o `NULL`).
.juntar_faltantes_tarde_dbi <- function(campos, resumen, juntas, otras) {
  cuenta <- "n_faltantes_disfrazados"
  mapa <- c(juntas$mapa, otras$faltantes_disfrazados)
  mapa <- mapa[campos[campos %in% names(mapa)]]
  contadas <- vapply(mapa, function(x) {
    if (isTRUE(x$exacta) && !isTRUE(x$parcial)) as.numeric(x$n) else NA_real_
  }, numeric(1L))
  # El orden de las columnas del resumen, con la cuenta donde va: antes de las de la
  # politica declarada.
  nombres <- names(resumen$columnas)
  despues <- intersect(c(
    "n_valores_excluidos_resumen", "n_aplicables", "n_no_aplica",
    "n_aplicabilidad_indeterminada"
  ), nombres)
  antes <- setdiff(nombres, c(despues, cuenta))
  columnas <- resumen$columnas[
    match(names(mapa), as.character(resumen$columnas$columna)), , drop = FALSE
  ]
  columnas[[cuenta]] <- unname(contadas)
  columnas <- columnas[c(antes, cuenta, despues)]
  for (campo in as.character(otras$columnas$columna)) {
    i <- match(campo, as.character(columnas$columna))
    j <- match(campo, as.character(otras$columnas$columna))
    for (k in intersect(
      c(.MAGNITUDES_CENTINELA_DBI, "n_valores_excluidos_resumen"),
      intersect(names(columnas), names(otras$columnas))
    )) columnas[[k]][i] <- otras$columnas[[k]][j]
  }
  propias <- otras$sql
  if (is.data.frame(propias)) {
    propias <- propias[as.character(propias$metrica) != cuenta, , drop = FALSE]
  }
  registros <- rbind(
    .marcar_nivel_sql_dbi(juntas$sql),
    if (is.data.frame(otras$sql)) {
      otras$sql[as.character(otras$sql$metrica) == cuenta, , drop = FALSE]
    }
  )
  registros <- registros[
    match(names(mapa), as.character(registros$columna)), , drop = FALSE
  ]
  list(
    columnas = columnas, sql = rbind(propias, registros),
    faltantes_disfrazados = mapa, hechos_columnas = otras$hechos_columnas,
    ausencia_sin_leer = otras$ausencia_sin_leer
  )
}

# `resumen` con las magnitudes que `tarde` saco de los textos numericos de
# `campos`: la fila de la columna, las del registro y los hechos.
.con_magnitudes_de_texto_dbi <- function(resumen, tarde, campos) {
  for (campo in campos) {
    i <- .indice_nombre(campo, as.character(resumen$columnas$columna))
    j <- .indice_nombre(campo, as.character(tarde$columnas$columna))
    nuevas <- tarde$sql[
      as.character(tarde$sql$columna) %in% campo &
        as.character(tarde$sql$metrica) %in% .MAGNITUDES_CENTINELA_DBI &
        as.character(tarde$sql$metodo) %in% "texto_numerico", , drop = FALSE
    ]
    if (is.na(i) || is.na(j) || !nrow(nuevas)) next
    for (k in intersect(
      c(.MAGNITUDES_CENTINELA_DBI, "n_valores_excluidos_resumen"),
      intersect(names(resumen$columnas), names(tarde$columnas))
    )) resumen$columnas[[k]][i] <- tarde$columnas[[k]][j]
    viejas <- match(
      paste(campo, nuevas$metrica), paste(resumen$sql$columna, resumen$sql$metrica)
    )
    hay <- !is.na(viejas)
    resumen$sql[viejas[hay], ] <- nuevas[hay, names(resumen$sql), drop = FALSE]
    resumen$hechos_columnas[[campo]] <- tarde$hechos_columnas[[campo]]
  }
  resumen
}

# `resumen` con lo que `tarde` conto: la columna y las filas de los disfrazados, y
# las magnitudes de cada texto numerico con sus filas y sus hechos.
.resumen_con_faltantes_tarde_dbi <- function(resumen, tarde) {
  cuenta <- "n_faltantes_disfrazados"
  if (!is.data.frame(tarde$columnas) || !cuenta %in% names(tarde$columnas)) {
    return(resumen)
  }
  fila <- .indice_nombre(
    as.character(resumen$columnas$columna), as.character(tarde$columnas$columna)
  )
  resumen$columnas[[cuenta]] <- tarde$columnas[[cuenta]][fila]
  orden <- intersect(names(tarde$columnas), names(resumen$columnas))
  resumen$columnas <- resumen$columnas[
    c(orden, setdiff(names(resumen$columnas), orden))
  ]
  resumen <- .con_magnitudes_de_texto_dbi(
    resumen, tarde, as.character(resumen$columnas$columna)
  )
  # Lo que el primer resumen dijo que no contaba ya se conto.
  propias <- tarde$sql[as.character(tarde$sql$metrica) == cuenta, , drop = FALSE]
  resumen$sql <- rbind(
    resumen$sql[as.character(resumen$sql$metrica) != cuenta, , drop = FALSE],
    propias[names(resumen$sql)]
  )
  rownames(resumen$sql) <- NULL
  resumen$ausencia_sin_leer <- tarde$ausencia_sin_leer
  resumen$faltantes_disfrazados <- tarde$faltantes_disfrazados
  resumen$meta["centinelas_con_vecinos"] <- list(.tabla_centinelas_con_vecinos(
    lapply(tarde$faltantes_disfrazados, `[[`, "con_vecinos")
  ))
  resumen
}

# El plan de la corrida cuando las consultas que van despues de la muestra no fueron
# las anunciadas en su clase, con su causa para la conciliacion: menos, o mas si un
# tope recorto la muestra y hubo que leer los textos aparte.
.plan_con_tardias_dbi <- function(plan, preparacion, etapa, previstas, emitidas,
                                  causa) {
  salida <- list(plan = plan, preparacion = preparacion)
  clases <- as.character(plan$clase_consulta)
  clase <- .clase_consulta_por_etapa_dbi(etapa, clases)
  if (is.null(causa) || !is.data.frame(plan) || is.na(clase) ||
      !isTRUE(emitidas != previstas)) return(salida)
  ajustes <- preparacion$ajustes_por_datos %||% numeric()
  de_mas <- emitidas > previstas
  atributo <- if (de_mas) "causas" else "causas_de_menos"
  causas <- attr(ajustes, atributo, exact = TRUE) %||% list()
  causas[[clase]] <- if (de_mas) "muestra_recortada" else stats::setNames(
    previstas - emitidas, causa
  )
  ajustes[[clase]] <- emitidas - previstas
  attr(ajustes, atributo) <- causas
  salida$preparacion$ajustes_por_datos <- ajustes
  salida$preparacion$plan_rehecho <- TRUE
  salida$plan$n_consultas[clases %in% clase] <- emitidas
  attr(salida$plan, "total") <- sum(
    as.numeric(salida$plan$n_consultas), na.rm = TRUE
  )
  salida
}

# La columna como entra a las magnitudes: lo declarado ausente se vuelve `NULL`,
# que es como todos los agregados ya tratan a un faltante. Es la misma idea que
# `.excluir_nan_sql_dbi()`.
.columna_medible_dbi <- function(columna_sql, condicion) {
  if (is.null(condicion) || !length(condicion) || is.na(condicion)) {
    return(columna_sql)
  }
  paste0("CASE WHEN ", condicion, " THEN NULL ELSE ", columna_sql, " END")
}

# La politica de ausencia declarada, resuelta para el resumen SQL de una tabla.
#
# El contrato es el de `perfilar()`, campo por campo: un centinela DECLARADO en
# `sentinelas_numericos` sale de las magnitudes (minimo, maximo, media, mediana,
# desvio, ceros y negativos) y sigue contando en validos, distintos y moda;
# `columnas_opcionales` deja los `NULL` fuera del universo; `aplicabilidad`
# restringe todas las cifras a las filas donde la regla se cumple. Lo que el
# motor no puede aplicar queda en `sin_aplicar`, por columna y con el motivo,
# y la cobertura lo declara.
#
# Devuelve una lista:
# * `activa`: si hay alguna de las tres declaraciones.
# * `columnas_medibles`: por campo, la condicion SQL "es un centinela declarado".
# * `agregados_extra`: por campo, los agregados que hacen falta en el lote de
#   planos para leer el resultado (`n_medibles`).
# * `opcionales`: las columnas declaradas opcionales, con su nombre en la tabla.
# * `sin_aplicar`: politica, columna y motivo de lo que el resumen no aplico.
.politica_ausencia_resumen_dbi <- function(
    conexion, campos, prototipo, tipos_declarados, tipos_motor, es_numerico,
    sentinelas_numericos, cadenas_ausencia, columnas_opcionales, aplicabilidad,
    es_numerico_resumen, sql_de, columna_operacion_de,
    aplicabilidad_sql = NULL) {
  senas <- .senas_conexion_dbi(conexion)
  sin_aplicar <- data.frame(
    politica = character(), columna = character(), motivo = character(),
    stringsAsFactors = FALSE
  )
  salida <- list(
    activa = FALSE, declara_sentinelas = FALSE,
    columnas_medibles = list(), agregados_extra = list(),
    reglas = list(),
    publica_excluidos = FALSE,
    opcionales = character(), aplicadas = character(),
    con_universo = FALSE, sin_aplicar = sin_aplicar,
    sin_universo = character()
  )
  declara_sentinelas <- .hay_sentinelas_declarados(sentinelas_numericos)
  opcionales <- campos[.nombres_presentes(campos, columnas_opcionales)]
  con_regla <- is.list(aplicabilidad) && length(aplicabilidad)
  # El campo cuantitativo pertenece al resumen por columna, no a la politica
  # declarada: una columna no numerica tambien debe decir `NA` cuando el SQL no
  # tiene las magnitudes con las que se podria contar lo excluido.
  publica_excluidos <- TRUE
  if (!declara_sentinelas && !length(opcionales) && !con_regla &&
      !publica_excluidos) return(salida)
  # Publicar el conteo cuantitativo sin declaraciones no convierte la ausencia
  # en una politica declarada. En particular, no debe crear meta$politica_ausencia
  # ni cambiar las celdas de politica solo porque existe un resumen numerico.
  salida$activa <- declara_sentinelas || length(opcionales) > 0L || con_regla
  salida$declara_sentinelas <- declara_sentinelas
  salida$publica_excluidos <- publica_excluidos
  salida$opcionales <- opcionales
  salida$con_universo <- length(opcionales) > 0L || con_regla
  politicas <- if (declara_sentinelas) {
    .politicas_faltantes_dbi(
      conexion, campos, prototipo, tipos_declarados, tipos_motor,
      es_numerico, sentinelas_numericos, cadenas_ausencia,
      para_exclusion = TRUE
    )
  } else list()
  if (con_regla) {
    # La regla se aplica donde llego traducida (`aplicabilidad_sql`, ver
    # `.aplicabilidad_sql_resumen_dbi()`): ahi la expresion de la columna ya es
    # `CASE WHEN <regla> THEN col END`, todas sus cifras son de las filas donde
    # la regla se cumple, y el mismo lote cuenta en cuantas se cumple y en
    # cuantas no. Donde no se pudo traducir se declara por columna, con el
    # motivo; los bloques y la muestra la evaluan en R.
    con_nombre <- campos[.nombres_presentes(campos, names(aplicabilidad))]
    for (campo in con_nombre) {
      # La regla ya lee sus columnas sin la ausencia declarada, como en
      # `perfilar()`: ver `.reglas_sin_ausencia_declarada_dbi()`.
      traducida <- aplicabilidad_sql[[campo]]
      regla <- if (is.list(traducida)) traducida$sql else NULL
      if (length(regla) == 1L && !is.na(regla) && !is.na(sql_de(campo))) {
        salida$aplicadas <- c(salida$aplicadas, campo)
        if (length(traducida$por_comprobar)) {
          salida$por_comprobar[[campo]] <- traducida$por_comprobar
        }
        salida$agregados_extra[[campo]] <- c(
          n_aplicables = .suma_condicion_faltantes_dbi(regla, senas),
          n_no_aplica = .suma_condicion_faltantes_dbi(
            paste0("NOT (", regla, ")"), senas
          )
        )
      } else {
        motivo <- if (is.list(traducida) && length(traducida$motivo) == 1L &&
                      !is.na(traducida$motivo)) {
          as.character(traducida$motivo)
        } else {
          paste(
            "la regla se eval\u00faa en R y este resumen no la traduce al SQL",
            "del motor"
          )
        }
        salida$sin_aplicar[nrow(salida$sin_aplicar) + 1L, ] <- list(
          "aplicabilidad", campo, motivo
        )
        # Sus cifras sobre todas las filas serian de otro universo que el de la
        # regla: no se publican (`.resultados_sin_universo_dbi()`). Salen de la
        # muestra, que la aplica, si lee la tabla entera.
        salida$sin_universo <- c(salida$sin_universo, campo)
      }
    }
  }
  if (declara_sentinelas) {
    for (i in seq_along(campos)) {
      campo <- campos[[i]]
      # Sin magnitudes en el resumen no hay de donde excluir.
      if (!isTRUE(es_numerico_resumen(campo))) next
      declarados <- tryCatch(
        .sentinelas_numericos_declarados(
          .sentinelas_de_columna(sentinelas_numericos, campo)
        ),
        error = function(e) numeric()
      )
      if (!length(declarados)) next
      columna <- sql_de(campo)
      if (is.na(columna)) next
      policy <- politicas[[campo]]
      if (!is.list(policy) || !isTRUE(policy$exacta)) {
        # Una fecha de verdad no cuenta centinelas numericos tampoco en
        # memoria: no hay nada que aplicar. Cualquier otra columna cuya politica
        # no se pudo reproducir se declara.
        prototipo_campo <- .atributo_columna_dbi(prototipo, campo, i)
        if (!inherits(prototipo_campo, c("Date", "POSIXt"))) {
          salida$sin_aplicar[nrow(salida$sin_aplicar) + 1L, ] <- list(
            "sentinelas_numericos", campo,
            if (is.list(policy) && length(policy$motivo) == 1L &&
                !is.na(policy$motivo)) {
              as.character(policy$motivo)
            } else {
              "No se pudo reproducir en SQL la comparaci\u00f3n de la memoria."
            }
          )
        }
        next
      }
      condicion <- .condicion_centinelas_declarados_dbi(
        conexion, policy, columna
      )
      # Sin condicion, ningun centinela declarado puede coincidir con el tipo
      # de la columna: no hay nada que excluir, igual que en memoria.
      if (is.null(condicion)) next
      salida$reglas[[campo]] <- policy$regla %||% NULL
      salida$columnas_medibles[[campo]] <- condicion
      salida$agregados_extra[[campo]] <- c(
        salida$agregados_extra[[campo]],
        n_medibles = .contar_no_nulos_sql_dbi(
          .columna_medible_dbi(columna_operacion_de(campo), condicion), senas
        )
      )
    }
  }
  salida
}

# El resumen de una columna con centinelas declarados: lo que no es magnitud
# -validos, distintos, moda- se resume sobre la columna, y las magnitudes sobre
# la columna medible, con la MISMA maquinaria (`.resumen_columna_dbi()`) y la
# cuenta de medibles en el lugar de la de validos. Asi las guardas que deciden
# por la cuenta y por los extremos -sin valores, un solo valor, el entero ancho,
# los infinitos, la escala de la mediana- valen sobre lo que entra en la cifra,
# sin una regla nueva por metrica. Es la idea de `.magnitudes_finitas_dbi()`.
# `resumir(metricas, agregados, columna_sql)` es la llamada de siempre.
.resumen_columna_con_ausencia_dbi <- function(
    resumir, campo, metricas, agregados, columna_sql, condicion) {
  magnitudes <- intersect(metricas, .METRICAS_NUMERICAS_DBI)
  if (is.null(condicion) || !length(magnitudes)) {
    return(resumir(metricas, agregados, columna_sql))
  }
  otras <- setdiff(metricas, .METRICAS_NUMERICAS_DBI)
  medibles <- agregados$extras[[campo]][["n_medibles"]]
  hay_cuenta <- is.list(medibles) && isTRUE(medibles$ok)
  agregados_m <- agregados
  conteos_m <- agregados_m$conteos[[campo]]
  if (is.null(conteos_m)) conteos_m <- list(consolidada = TRUE)
  conteos_m$validos <- if (hay_cuenta) medibles
  conteos_m$distintos <- NULL
  agregados_m$conteos[[campo]] <- conteos_m
  con_validos <- "validos" %in% metricas && hay_cuenta
  medible <- resumir(
    c(if (con_validos) "validos", magnitudes), agregados_m,
    .columna_medible_dbi(columna_sql, condicion)
  )
  campos_magnitud <- unlist(
    .CAMPOS_METRICA_DBI[.METRICAS_NUMERICAS_DBI], use.names = FALSE
  )
  campos_otros <- unlist(
    .CAMPOS_METRICA_DBI[setdiff(names(.CAMPOS_METRICA_DBI),
                                .METRICAS_NUMERICAS_DBI)],
    use.names = FALSE
  )
  if (length(otras)) {
    salida <- resumir(otras, agregados, columna_sql)
    salida$fila[campos_magnitud] <- medible$fila[campos_magnitud]
    salida$sql <- rbind(
      salida$sql[!as.character(salida$sql$metrica) %in% campos_magnitud, ,
                 drop = FALSE],
      medible$sql[!as.character(medible$sql$metrica) %in% campos_otros, ,
                  drop = FALSE]
    )
    salida$literales <- c(salida$literales, medible$literales)
    salida$cuenta_no_decide <- medible$cuenta_no_decide
    salida$n_finitos <- medible$n_finitos
    salida$finitud_vista <- medible$finitud_vista
  } else {
    salida <- medible
  }
  salida$n_medibles <- if (hay_cuenta) medibles$valor else NA
  salida
}

# Las columnas que el resumen publica cuando hay una politica de ausencia o un
# resumen numerico sin centinelas declarados, con el nombre y la definicion de
# `perfilar()`:
# * `n_valores_excluidos_resumen`: cuantas celdas presentes no entraron en las
#   magnitudes -centinelas declarados, `NaN` e infinitos-. `NA` donde el resumen
#   no tiene magnitudes o no pudo establecerlas.
# * con `columnas_opcionales`: `n_aplicables` y `n_no_aplica`, y la ausencia
#   medida sobre las celdas presentes (`n_faltantes = 0`).
# Un texto numerico con magnitudes (`.magnitudes_texto_numerico_dbi()`) entra a
# la cuenta de excluidos como una columna numerica: con centinelas declarados
# para la columna, la cuenta de los medibles la trae el resultado, como la
# hermana con su condicion de centinela.
.ausencia_con_texto_numerico_dbi <- function(ausencia, campos,
                                             sentinelas_numericos) {
  if (!length(campos) || !isTRUE(ausencia$declara_sentinelas)) {
    return(ausencia)
  }
  for (campo in campos) {
    declarados <- tryCatch(
      .sentinelas_numericos_declarados(
        .sentinelas_de_columna(sentinelas_numericos, campo)
      ),
      error = function(e) numeric()
    )
    if (length(declarados)) {
      ausencia$columnas_medibles[[campo]] <- "texto_numerico"
    }
  }
  ausencia
}

.columnas_ausencia_resumen_dbi <- function(columnas, resultados, agregados,
                                           ausencia, es_numerico_resumen) {
  if (!isTRUE(ausencia$activa) && !isTRUE(ausencia$publica_excluidos)) {
    return(columnas)
  }
  # Sin columnas leidas (el presupuesto se agoto antes de los nombres) la
  # tabla conserva las mismas columnas, vacias.
  if (!nrow(columnas)) {
    if (isTRUE(ausencia$declara_sentinelas) ||
        isTRUE(ausencia$publica_excluidos)) {
      columnas$n_valores_excluidos_resumen <- numeric()
    }
    if (isTRUE(ausencia$con_universo) || length(ausencia$opcionales)) {
      columnas$n_aplicables <- numeric()
      columnas$n_no_aplica <- numeric()
      columnas$n_aplicabilidad_indeterminada <- numeric()
    }
    return(columnas)
  }
  numero <- function(x) {
    if (is.null(x) || !length(x)) return(NA_real_)
    valor <- suppressWarnings(.numero_dbi(x))
    if (length(valor) != 1L) NA_real_ else as.numeric(valor)
  }
  nombres <- as.character(columnas$columna)
  if (isTRUE(ausencia$declara_sentinelas) ||
      isTRUE(ausencia$publica_excluidos)) {
    columnas$n_valores_excluidos_resumen <- vapply(
      seq_along(nombres), function(i) {
        campo <- nombres[[i]]
        if (!isTRUE(es_numerico_resumen(campo))) return(NA_real_)
        sin_aplicar <- ausencia$sin_aplicar
        if (is.data.frame(sin_aplicar) && nrow(sin_aplicar) &&
            any(as.character(sin_aplicar$politica) == "aplicabilidad" &
                as.character(sin_aplicar$columna) == campo, na.rm = TRUE)) {
          return(NA_real_)
        }
        resultado <- resultados[[i]]
        # Un texto con magnitudes leyo todos sus valores: la cuenta es la de
        # la memoria, establecida, con o sin `validos` pedido.
        texto <- suppressWarnings(as.numeric(resultado$excluidos_texto))
        if (length(texto) == 1L) {
          return(if (is.finite(texto)) texto else NA_real_)
        }
        validos <- numero(columnas$n_validos[[i]])
        if (is.na(validos)) return(NA_real_)
        # Si el motor respondio un infinito o un `NaN` y la consulta no los
        # pudo sacar, la cuenta de lo que entro en las magnitudes no se conoce.
        sql <- resultado$sql
        if (is.data.frame(sql) && any(
          as.character(sql$estado) %in% "no_disponible" & (
            grepl(.FRAGMENTO_INFINITO_DBI, as.character(sql$motivo),
                  fixed = TRUE, useBytes = TRUE) |
              grepl(.FRAGMENTO_NAN_DBI, as.character(sql$motivo),
                    fixed = TRUE, useBytes = TRUE)
          ), na.rm = TRUE
        )) return(NA_real_)
        campos_magnitud <- unlist(
          .CAMPOS_METRICA_DBI[.METRICAS_NUMERICAS_DBI], use.names = FALSE
        )
        if (!is.data.frame(sql) ||
            !all(c("metrica", "estado") %in% names(sql))) {
          return(NA_real_)
        }
        magnitudes <- sql[as.character(sql$metrica) %in% campos_magnitud,
                          , drop = FALSE]
        # Una magnitud de texto numerico que la memoria no publica (fuera de
        # precision, un desvio que no cabe en un doble) se decidio con todos
        # los valores: no deja la cuenta sin conocer, como si la deja una que
        # el motor no pudo calcular.
        sin_cifra <- as.character(magnitudes$metrica) %in%
          as.character(resultado$sin_cifra_memoria)
        magnitudes$estado[sin_cifra] <- "calculado"
        # El campo necesita al menos una magnitud pedida: sin ella no existe
        # una cuenta del universo finito sobre la que decidir. Una magnitud
        # individual puede quedar no disponible -por ejemplo, MAX de un
        # BIGINT que el driver entrega sin precision-, pero el resultado aun
        # puede traer `n_finitos` y permitir la cifra de excluidos.
        if (!nrow(magnitudes)) return(NA_real_)
        nan <- agregados$nan[[campo]]
        n_nan <- if (is.list(nan) && isTRUE(nan$ok)) numero(nan$valor) else 0
        if (is.na(n_nan) || campo %in% ausencia$opcionales) n_nan <- 0
        utilizables <- numero(resultado$n_finitos)
        if (is.na(utilizables)) {
          utilizables <- if (!is.null(ausencia$columnas_medibles[[campo]])) {
            # `n_medibles` cuenta lo que no es centinela declarado, con los
            # infinitos y `NaN` que la columna guarde. Es lo que entro en las
            # magnitudes solo si el resumen vio que no los hay (o si no queda
            # ningun valor); si no los pudo ver, la cuenta no se conoce.
            medibles <- numero(resultado$n_medibles)
            if (isTRUE(medibles == 0) || isTRUE(resultado$finitud_vista)) {
              medibles
            } else NA_real_
          } else if (any(
            as.character(magnitudes$estado) %in% c(
              "no_solicitado", "omitida", "omitido_por_costo", "no_disponible",
              "no_medido", "no_aplica"
            ), na.rm = TRUE
          )) {
            NA_real_
          } else validos
        }
        if (is.na(utilizables)) return(NA_real_)
        regla <- ausencia$reglas[[campo]]
        nan_excluido <- .efecto_ausencia(
          regla, "nan", "n_valores_excluidos_resumen",
          predeterminado = TRUE
        )
        infinito_excluido <- .efecto_ausencia(
          regla, "infinito", "n_valores_excluidos_resumen",
          predeterminado = TRUE
        )
        declarado_excluido <- .efecto_ausencia(
          regla, "centinela_declarado", "n_valores_excluidos_resumen",
          predeterminado = TRUE
        )
        if (!nan_excluido && !infinito_excluido && !declarado_excluido) {
          return(0)
        }
        validos + (if (nan_excluido) n_nan else 0) - utilizables
      }, numeric(1L)
    )
  }
  if (isTRUE(ausencia$con_universo) || length(ausencia$opcionales)) {
    opcional <- .nombres_presentes(nombres, ausencia$opcionales)
    validos <- suppressWarnings(as.numeric(columnas$n_validos))
    total <- suppressWarnings(as.numeric(columnas$n))
    columnas$n_aplicables <- ifelse(opcional, validos, total)
    columnas$n_no_aplica <- ifelse(opcional, total - validos, 0)
    columnas$n_aplicabilidad_indeterminada <- ifelse(is.na(total), NA_real_, 0)
    # En una columna opcional la ausencia nunca es defecto: se mide sobre las
    # celdas presentes.
    conocida <- opcional & !is.na(validos)
    columnas$n_faltantes[conocida] <- 0
    columnas$prop_faltantes[conocida] <- ifelse(validos[conocida] > 0, 0, NA_real_)
    # Con una regla aplicada el universo de la columna son las filas donde se
    # cumple: las cuenta el motor, y la ausencia se mide sobre ellas.
    for (campo in as.character(ausencia$aplicadas)) {
      i <- match(campo, nombres)
      if (is.na(i)) next
      # Cada cuenta llega como el resultado de un agregado del lote.
      cuentas <- agregados$extras[[campo]]
      aplicables <- numero(cuentas[["n_aplicables"]]$valor)
      no_aplica <- numero(cuentas[["n_no_aplica"]]$valor)
      # `SUM()` sobre cero filas es `NULL`: en una tabla vacia son cero.
      if (isTRUE(total[[i]] == 0)) {
        if (is.na(aplicables)) aplicables <- 0
        if (is.na(no_aplica)) no_aplica <- 0
      }
      columnas$n_aplicables[[i]] <- aplicables
      columnas$n_no_aplica[[i]] <- no_aplica
      columnas$n_aplicabilidad_indeterminada[[i]] <-
        total[[i]] - aplicables - no_aplica
      if (is.na(aplicables) || is.na(validos[[i]])) {
        columnas$n_faltantes[[i]] <- NA
        columnas$prop_faltantes[[i]] <- NA_real_
        next
      }
      columnas$n_faltantes[[i]] <- aplicables - validos[[i]]
      columnas$prop_faltantes[[i]] <- if (aplicables > 0) {
        (aplicables - validos[[i]]) / aplicables
      } else NA_real_
    }
    # Sin la regla, el universo de la columna no se conoce.
    for (campo in as.character(ausencia$sin_universo)) {
      i <- match(campo, nombres)
      if (is.na(i)) next
      columnas$n_aplicables[[i]] <- NA_real_
      columnas$n_no_aplica[[i]] <- NA_real_
      columnas$n_aplicabilidad_indeterminada[[i]] <- NA_real_
    }
  }
  columnas
}

# Las cifras de una columna cuya regla de `aplicabilidad` el resumen no aplica
# (`ausencia$sin_universo`): quedan `no_disponible`, con el motivo, en vez de
# contar todas las filas. Publicar una cifra sobre otro universo que el
# de la regla, y que el de `perfil_muestra` en la misma corrida, es peor que
# no publicarla. `n` sigue: cuenta la tabla.
.CAMPOS_UNIVERSO_RESUMEN_DBI <- c(
  "n_validos", "n_faltantes", "prop_faltantes", "n_distintos",
  "tasa_distintos", "moda", "frecuencia_moda", "minimo", "maximo", "media",
  "mediana", "desvio", "n_ceros", "n_negativos"
)

# Las magnitudes de una columna numerica cuyos centinelas declarados el SQL no
# pudo excluir (`ausencia$sin_aplicar`, politica `sentinelas_numericos`):
# contarian el centinela como un valor. Quedan `NA` y `no_disponible`, con el
# motivo; las de `perfil_muestra` lo excluyen.
.MAGNITUDES_CENTINELA_DBI <- c(
  "minimo", "maximo", "media", "mediana", "desvio", "n_ceros", "n_negativos"
)

.resultados_centinelas_sin_excluir_dbi <- function(resultados, campos,
                                                   ausencia) {
  sin_aplicar <- ausencia$sin_aplicar
  if (!is.data.frame(sin_aplicar) || !nrow(sin_aplicar) ||
      !length(resultados)) {
    return(resultados)
  }
  de_centinelas <- as.character(sin_aplicar$politica) == "sentinelas_numericos"
  if (!any(de_centinelas)) return(resultados)
  for (i in seq_along(resultados)) {
    k <- which(de_centinelas & as.character(sin_aplicar$columna) == campos[[i]])
    if (!length(k)) next
    fila <- resultados[[i]]$fila
    for (campo in intersect(.MAGNITUDES_CENTINELA_DBI, names(fila))) {
      fila[[campo]] <- fila[[campo]][NA_integer_]
    }
    resultados[[i]]$fila <- fila
    sql <- resultados[[i]]$sql
    if (is.data.frame(sql) && all(c("metrica", "estado", "motivo") %in% names(sql))) {
      filas <- as.character(sql$metrica) %in% .MAGNITUDES_CENTINELA_DBI &
        !as.character(sql$estado) %in% c("no_aplica", "no_solicitado")
      sql$estado[filas] <- "no_disponible"
      sql$motivo[filas] <- paste0(
        "El resumen SQL no pudo excluir los centinelas declarados de la ",
        "columna (`sentinelas_numericos`: ", sin_aplicar$motivo[[k[[1L]]]],
        "): sus magnitudes los contar\u00edan como valores. Las de ",
        "`perfil_muestra`, cuando lo hay, los excluyen."
      )
      resultados[[i]]$sql <- sql
    }
  }
  resultados
}

.COMO_APLICAR_REGLA_DBI <- paste(
  "La aplican en R la muestra que lee la tabla entera (`muestra = Inf`), la",
  "lectura por bloques (`bloque_filas`) y la muestra del motor (`universo =",
  "\"muestra_motor\"`)."
)

.PREFIJO_SIN_UNIVERSO_DBI <- paste(
  "El resumen SQL no aplic\u00f3 la regla de `aplicabilidad` de la columna"
)

# Las reglas traducidas cuya sentencia fallo en el motor: no volvieron ni la
# cuenta de las filas donde se cumple ni la de los validos, que la llevan. Dejan de figurar como aplicadas, quedan declaradas
# con lo que dijo el motor, y las cifras de la columna salen de la muestra si lee
# la tabla entera, como las de una regla que no se tradujo. Un presupuesto
# agotado no es una falla de la regla.
.reglas_fallidas_dbi <- function(ausencia, agregados) {
  for (campo in as.character(ausencia$aplicadas)) {
    if (isTRUE(agregados$extras[[campo]][["n_aplicables"]]$ok)) next
    validos <- agregados$conteos[[campo]]$validos
    motivo <- if (is.list(validos) && isFALSE(validos$ok)) {
      as.character(validos$motivo)[1L]
    } else NA_character_
    if (length(motivo) != 1L || is.na(motivo) || grepl("presupuesto declarado", motivo, fixed = TRUE,
                               useBytes = TRUE)) next
    ausencia$aplicadas <- setdiff(ausencia$aplicadas, campo)
    ausencia$por_comprobar[[campo]] <- NULL
    ausencia$sin_universo <- union(ausencia$sin_universo, campo)
    ausencia$fallidas <- union(ausencia$fallidas, campo)
    ausencia$sin_aplicar[nrow(ausencia$sin_aplicar) + 1L, ] <- list(
      "aplicabilidad", campo, paste0(
        "la sentencia que la lleva fall\u00f3 en el motor: ",
        sub("[.[:space:]]+$", "", gsub("[[:space:]]+", " ", motivo))
      )
    )
  }
  ausencia
}

.resultados_sin_universo_dbi <- function(resultados, campos, ausencia) {
  sin_universo <- as.character(ausencia$sin_universo)
  if (!length(sin_universo) || !length(resultados)) return(resultados)
  motivos <- ausencia$sin_aplicar
  for (i in seq_along(resultados)) {
    campo <- campos[[i]]
    if (!campo %in% sin_universo) next
    fila <- previa <- resultados[[i]]$fila
    for (k in intersect(.CAMPOS_UNIVERSO_RESUMEN_DBI, names(fila))) {
      fila[[k]] <- fila[[k]][NA_integer_]
    }
    resultados[[i]]$fila <- fila
    sql <- resultados[[i]]$sql
    if (is.data.frame(sql) && all(c("metrica", "estado", "motivo") %in% names(sql))) {
      motivo <- motivos$motivo[
        as.character(motivos$politica) == "aplicabilidad" &
          as.character(motivos$columna) == campo
      ]
      # Lo que el resumen no midio porque no se pidio, por su costo, por
      # privacidad o por el tipo de la columna sigue con su estado: no salio de
      # las filas. Lo demas se retira. Que no haya valores, o que haya menos de
      # dos, cuando la regla entro en el SQL y la lectura no la confirmo: se
      # concluyo sobre las filas de esa regla, que no son las de `perfilar()`.
      # Sin la regla en el SQL son todas las filas, y vale para cualquier parte.
      estado <- as.character(sql$estado)
      concluido <- estado == "sin_valores" | (
        estado == "no_aplica" &
          sql$motivo %in% .MOTIVO_DESVIO_MENOS_DE_DOS_DBI
      )
      filas <- as.character(sql$metrica) %in% .CAMPOS_UNIVERSO_RESUMEN_DBI & (
        estado %in% .ESTADOS_MEDIDOS_DBI |
          (concluido & campo %in% names(ausencia$por_comprobar)) |
          (estado == "no_disponible" & campo %in% ausencia$fallidas)
      )
      # Lo concluido que se queda, se queda con su cifra: la frecuencia de la moda
      # de una columna sin valores es 0.
      for (k in intersect(
        as.character(sql$metrica)[estado == "sin_valores" & !filas],
        intersect(.CAMPOS_UNIVERSO_RESUMEN_DBI, names(fila))
      )) resultados[[i]]$fila[[k]] <- previa[[k]]
      sql$estado[filas] <- "no_disponible"
      sql$motivo[filas] <- paste0(
        .PREFIJO_SIN_UNIVERSO_DBI, " (", motivo[1L],
        ") y no publica cifras sobre todas las filas. ", .COMO_APLICAR_REGLA_DBI
      )
      resultados[[i]]$sql <- sql
    }
  }
  resultados
}

# Lo que el resumen no puede decir de una columna cuya regla mira otras filas
# (`reglas`, de `.reglas_que_miran_otras_filas()`): ni en cuantas se aplica ni
# ninguna cifra sobre ellas. El motivo dice que hacer, que no es lo que se
# aconseja para una regla que solo no se tradujo.
.resumen_sin_otras_filas_dbi <- function(resumen, reglas) {
  if (!NROW(reglas) || !is.data.frame(resumen$columnas)) return(resumen)
  motivo <- paste0(.MOTIVO_REGLA_OTRAS_FILAS, ". ", .REMEDIO_REGLA_OTRAS_FILAS)
  for (campo in reglas$columna) {
    i <- .indice_nombre(campo, as.character(resumen$columnas$columna))
    if (is.na(i)) next
    campos <- intersect(c(
      .CAMPOS_UNIVERSO_RESUMEN_DBI, "n_aplicables", "n_no_aplica",
      "n_aplicabilidad_indeterminada", "n_valores_excluidos_resumen",
      "n_faltantes_disfrazados"
    ), names(resumen$columnas))
    for (k in campos) resumen$columnas[[k]][i] <- NA
    sql <- resumen$sql
    if (is.data.frame(sql) && nrow(sql)) {
      filas <- .nombres_presentes(as.character(sql$columna), campo) &
        as.character(sql$metrica) %in% campos & as.character(sql$estado) %in%
          c(.ESTADOS_MEDIDOS_DBI, "sin_valores", "no_disponible")
      resumen$sql$estado[filas] <- "no_disponible"
      resumen$sql$motivo[filas] <- motivo
    }
    politica <- resumen$meta[["politica_ausencia"]]
    if (is.list(politica)) {
      politica$aplicabilidad <- setdiff(politica$aplicabilidad, campo)
      otras <- politica$sin_aplicar
      if (is.data.frame(otras)) {
        otras <- otras[!(as.character(otras$politica) == "aplicabilidad" &
                           as.character(otras$columna) == campo), , drop = FALSE]
      }
      politica$sin_aplicar <- rbind(otras, data.frame(
        politica = "aplicabilidad", columna = campo,
        motivo = .MOTIVO_REGLA_OTRAS_FILAS, stringsAsFactors = FALSE
      ))
      rownames(politica$sin_aplicar) <- NULL
      resumen$meta[["politica_ausencia"]] <- politica
    }
  }
  resumen
}

# La expresion de una columna con su regla de `aplicabilidad` adentro: fuera
# de las filas donde la regla se cumple la columna es `NULL`, y todo agregado
# sobre ella -validos, distintos, moda, magnitudes- cuenta solo esas filas.
.columna_aplicable_dbi <- function(columna_sql, regla) {
  paste0("CASE WHEN ", regla, " THEN ", columna_sql, " END")
}

# Las expresiones de las columnas del resumen, con la regla traducida de cada
# una adentro (`reglas`: por campo, `list(sql = )`; ver
# `.aplicabilidad_sql_resumen_dbi()`).
.columnas_con_regla_dbi <- function(campos, columnas_sql, reglas) {
  if (!length(reglas)) return(columnas_sql)
  for (i in seq_along(campos)) {
    if (i > length(columnas_sql) || is.na(columnas_sql[[i]])) next
    traducida <- reglas[[campos[[i]]]]
    regla <- if (is.list(traducida)) traducida$sql else NULL
    if (length(regla) != 1L || is.na(regla)) next
    columnas_sql[[i]] <- .columna_aplicable_dbi(columnas_sql[[i]], regla)
  }
  columnas_sql
}

# Una columna `NOT NULL` no cuenta sus validos: son todas las filas. Con una
# regla aplicada son las filas donde la regla se cumple, que el lote ya conto.
.validos_con_regla_dbi <- function(agregados, ausencia) {
  for (campo in as.character(ausencia$aplicadas)) {
    validos <- agregados$conteos[[campo]]$validos
    if (!is.list(validos) || !is.list(validos$metadatos) ||
        !identical(validos$metadatos$fuente, "not_null_catalogo")) next
    aplicables <- agregados$extras[[campo]][["n_aplicables"]]$valor
    if (is.null(aplicables) || !length(aplicables)) next
    aplicables <- suppressWarnings(as.numeric(.numero_dbi(aplicables)))
    if (length(aplicables) != 1L) next
    if (is.na(aplicables) && isTRUE(validos$valor == 0)) aplicables <- 0
    agregados$conteos[[campo]]$validos$valor <- aplicables
  }
  agregados
}

# El esquema que pide el traductor de reglas (`.traducir_predicado_dbi()`),
# armado con lo que la preparacion de `perfilar_dbi()` ya leyo y sin otra
# consulta: el prototipo, el tipo de cada columna y el `CREATE TABLE` de donde
# sale su cotejamiento. Es lo mismo que `.esquema_medicion_dbi()` lee del
# catalogo en SQLite y DuckDB; en un servidor, `.esquema_reglas_servidor_dbi()`.
# `NULL` donde eso no alcanza -otro motor, o un tipo que la preparacion no
# leyo-.
.esquema_reglas_preparacion_dbi <- function(conexion, preparacion) {
  senas <- .senas_conexion_dbi(conexion)
  servidor <- .motor_faltantes_dbi(senas)
  if (servidor %in% names(.TIPOS_REGLA_SERVIDOR_DBI)) {
    return(.esquema_reglas_servidor_dbi(conexion, preparacion, servidor))
  }
  motor <- if (grepl("sqlite", senas, fixed = TRUE, useBytes = TRUE)) {
    "sqlite"
  } else if (grepl("duckdb", senas, fixed = TRUE, useBytes = TRUE)) {
    "duckdb"
  } else NA_character_
  campos <- preparacion$campos
  proto <- preparacion$prototipo
  if (is.na(motor) || !is.data.frame(proto) || !length(campos)) return(NULL)
  posiciones <- .indice_nombre(campos, names(proto))
  if (anyNA(posiciones)) return(NULL)
  proto <- proto[posiciones]
  names(proto) <- campos
  fuente_tipos <- if (identical(motor, "sqlite")) {
    preparacion$tipos_pragma
  } else preparacion$tipos
  tipos <- vapply(seq_along(campos), function(i) {
    tipo <- .atributo_columna_dbi(fuente_tipos, campos[[i]], i)
    if (length(tipo) != 1L || is.na(tipo)) return(NA_character_)
    .mayusculas_ascii(as.character(tipo))
  }, character(1L))
  if (anyNA(tipos)) return(NULL)
  names(tipos) <- campos
  crear <- if (identical(motor, "sqlite")) {
    attr(preparacion$catalogo_cardinalidad, "sql_tabla", exact = TRUE)
  } else preparacion$esquema$sql_tabla
  cotejamientos <- if (length(crear) == 1L && !is.na(crear)) {
    .cotejamientos_sql_tabla(
      crear, campos,
      if (identical(motor, "sqlite")) "binary" else "predeterminado"
    )
  } else rep(NA_character_, length(campos))
  cotejamientos <- stats::setNames(as.character(cotejamientos), campos)
  cotejamientos[is.na(cotejamientos)] <- "desconocido"
  sin_dato <- stats::setNames(rep(NA, length(campos)), campos)
  list(
    motor = motor, campos = campos,
    clases = vapply(proto, .clase_r_columna_dbi, character(1L)),
    tipos = tipos,
    tipos_base = stats::setNames(rep(NA_character_, length(campos)), campos),
    cotejamientos = cotejamientos, colacion_determinista = sin_dato,
    colacion_binaria = sin_dato, colacion_no_pad = sin_dato,
    colacion_bin2 = sin_dato, entero64_exacto = TRUE, logico_como_r = TRUE,
    sesion = list(ok = TRUE, motor = motor, n_consultas = 0L),
    n_campos = length(campos), prototipo = .normalizar_columnas_texto(proto)
  )
}

# Los tipos que una regla puede leer en cada servidor, con el nombre que les da
# su catalogo: los que el motor compara como `perfilar()`, comprobado leyendo y
# comparando en el. Es una lista cerrada: una regla que lee otro tipo no se
# traduce y lo declara. El texto se compara por sus bytes
# (`.sql_texto_exacto_dbi()`) y no depende del cotejamiento de la columna; un
# instante con zona, por su epoca, y no depende de la zona de la sesion -el
# `TIMESTAMP` de MySQL y MariaDB, que si, no esta-.
.TIPOS_REGLA_SERVIDOR_DBI <- list(
  postgresql = c(
    int2 = "SMALLINT", int4 = "INTEGER", int8 = "BIGINT",
    float4 = "REAL", float8 = "DOUBLE PRECISION", numeric = "NUMERIC",
    bool = "BOOLEAN", text = "TEXT", varchar = "VARCHAR", bpchar = "CHARACTER",
    date = "DATE", timestamp = "TIMESTAMP", timestamptz = "TIMESTAMPTZ"
  ),
  mysql = c(
    tinyint = "TINYINT", smallint = "SMALLINT", mediumint = "MEDIUMINT",
    int = "INT", bigint = "BIGINT", float = "FLOAT", double = "DOUBLE",
    `tinyint unsigned` = "TINYINT UNSIGNED",
    `smallint unsigned` = "SMALLINT UNSIGNED",
    `mediumint unsigned` = "MEDIUMINT UNSIGNED",
    `int unsigned` = "INT UNSIGNED", `bigint unsigned` = "BIGINT UNSIGNED",
    decimal = "DECIMAL", char = "CHAR", varchar = "VARCHAR",
    tinytext = "TINYTEXT", text = "TEXT", mediumtext = "MEDIUMTEXT",
    longtext = "LONGTEXT", enum = "ENUM", date = "DATE", datetime = "DATETIME"
  ),
  sqlserver = c(
    tinyint = "TINYINT", smallint = "SMALLINT", int = "INT", bigint = "BIGINT",
    real = "REAL", float = "FLOAT", decimal = "DECIMAL", numeric = "NUMERIC",
    bit = "BIT", char = "CHAR", nchar = "NCHAR", varchar = "VARCHAR",
    nvarchar = "NVARCHAR", date = "DATE", datetime = "DATETIME",
    datetime2 = "DATETIME2", smalldatetime = "SMALLDATETIME",
    datetimeoffset = "DATETIMEOFFSET"
  )
)
.TIPOS_REGLA_SERVIDOR_DBI$mariadb <- .TIPOS_REGLA_SERVIDOR_DBI$mysql

# La clase de un numero la dice el catalogo, no lo que trajo el controlador:
# RMariaDB entrega un `BIGINT` como `integer64` si hay filas y como doble si no
# hay ninguna, y la preparacion lee la tabla sin filas. Comparado como doble,
# 2^53 + 1 era igual a 2^53. Un entero sin signo de hasta 32 bits entra en un doble
# y no en un entero de R; uno de 64 se compara como entero, y MySQL y MariaDB lo
# comparan bien contra un negativo y por encima de 2^63, donde R no lo lee.
.CLASE_NUMERO_SERVIDOR_DBI <- c(
  `tinyint unsigned` = "doble", `smallint unsigned` = "doble",
  `mediumint unsigned` = "doble", `int unsigned` = "doble",
  `bigint unsigned` = "entero64",
  int2 = "entero", int4 = "entero", int8 = "entero64", tinyint = "entero",
  smallint = "entero", mediumint = "entero", int = "entero",
  bigint = "entero64", float4 = "doble", float8 = "doble", real = "doble",
  float = "doble", double = "doble", numeric = "doble", decimal = "doble"
)

# El mismo esquema para un servidor. La sesion no se consulta: lo que dependeria
# de ella se compara de una forma que no depende, o no se traduce.
.esquema_reglas_servidor_dbi <- function(conexion, preparacion, motor) {
  campos <- preparacion$campos
  proto <- preparacion$prototipo
  if (!is.data.frame(proto) || !length(campos)) return(NULL)
  posiciones <- .indice_nombre(campos, names(proto))
  if (anyNA(posiciones)) return(NULL)
  proto <- proto[posiciones]
  names(proto) <- campos
  del_motor <- vapply(seq_along(campos), function(i) {
    tipo <- .atributo_columna_dbi(preparacion$esquema$tipos_motor, campos[[i]], i)
    if (length(tipo) != 1L || is.na(tipo)) return(NA_character_)
    .minusculas_ascii(trimws(as.character(tipo)))
  }, character(1L))
  base <- trimws(sub("[(].*$", "", del_motor))
  conocidos <- .TIPOS_REGLA_SERVIDOR_DBI[[motor]]
  por_campo <- function(x) stats::setNames(x, campos)
  sin_dato <- por_campo(rep(NA, length(campos)))
  clases <- vapply(proto, .clase_r_columna_dbi, character(1L))
  de_numero <- unname(.CLASE_NUMERO_SERVIDOR_DBI[base])
  clases[!is.na(de_numero)] <- de_numero[!is.na(de_numero)]
  list(
    motor = motor, campos = campos, clases = clases,
    tipos = por_campo(unname(conocidos[base])), tipos_base = por_campo(base),
    cotejamientos = por_campo(rep("desconocido", length(campos))),
    colacion_determinista = sin_dato, colacion_binaria = sin_dato,
    colacion_no_pad = sin_dato, colacion_bin2 = sin_dato,
    texto_por_bytes = TRUE, entero64_exacto = TRUE, logico_como_r = TRUE,
    sin_comparar = campos[is.na(base) | !base %in% names(conocidos)],
    sesion = list(
      ok = TRUE, motor = motor, n_consultas = 0L, es_utc = FALSE,
      version_num = if (identical(motor, "postgresql")) {
        .version_servidor_postgresql_dbi(conexion)
      } else NA_integer_,
      # `perfilar_dbi()` lee el doble que guarda la columna, en toda version.
      float8_exacto = TRUE,
      es_rmysql = identical(.controlador_dbi(conexion), "RMySQL")
    ),
    n_campos = length(campos), prototipo = .normalizar_columnas_texto(proto)
  )
}

# Una regla puede nombrar un valor de quien la escribio (`~ edad > tope`).
# `perfilar()` lo lee del entorno de la formula al evaluarla; aca se lee igual
# y se escribe en la regla como el literal que es, antes de traducirla: un
# numero, un texto o un logico sin atributos. Un vector entra solo a la derecha
# de `%in%`. Lo que no es eso queda como estaba y el traductor lo declina.
.resolver_constantes_regla_dbi <- function(expr, entorno, campos) {
  if (!is.environment(entorno)) return(expr)
  ausente <- new.env(parent = emptyenv())
  valor_de <- function(nombre) {
    if (!is.na(.indice_nombre(nombre, campos))) return(ausente)
    valor <- get0(nombre, envir = entorno, inherits = TRUE, ifnotfound = ausente)
    if (identical(valor, ausente) || !is.null(attributes(valor)) ||
        !(is.numeric(valor) || is.character(valor) || is.logical(valor)) ||
        !length(valor)) {
      return(ausente)
    }
    valor
  }
  recorrer <- function(x, conjunto = FALSE) {
    if (is.symbol(x)) {
      nombre <- as.character(x)
      if (!nzchar(nombre)) return(x)
      valor <- valor_de(nombre)
      if (identical(valor, ausente)) return(x)
      if (length(valor) == 1L) return(valor)
      if (isTRUE(conjunto) && length(valor) <= 500L) {
        return(as.call(c(list(as.name("c")), as.list(valor))))
      }
      return(x)
    }
    if (!is.call(x)) return(x)
    cabeza <- x[[1L]]
    es_in <- is.symbol(cabeza) && identical(as.character(cabeza), "%in%")
    for (i in seq_along(x)[-1L]) {
      x[[i]] <- recorrer(x[[i]], conjunto = es_in && i == 3L)
    }
    x
  }
  tryCatch(recorrer(expr), error = function(e) expr)
}

# Las reglas de `aplicabilidad` en el SQL del motor, para el resumen de tabla
# completa: por columna, `list(sql = )` con el predicado o `list(motivo = )`
# con lo que impidio traducirla. Traduce `.traducir_predicado_dbi()`, el mismo
# traductor de `medir_dbi()`, con la semantica de `NA` de R; no manda ninguna
# consulta. `NULL` si no hay reglas.
.aplicabilidad_sql_resumen_dbi <- function(conexion, preparacion,
                                           aplicabilidad) {
  if (!is.list(aplicabilidad) || !length(aplicabilidad) ||
      is.null(names(aplicabilidad))) {
    return(NULL)
  }
  campos <- preparacion$campos
  esq <- tryCatch(
    .esquema_reglas_preparacion_dbi(conexion, preparacion),
    error = function(e) NULL
  )
  sin_punto <- function(texto) {
    sub("[.[:space:]]+$", "", as.character(texto), perl = TRUE)
  }
  # `envolturas`: por columna, la expresion con que la regla lee esa columna
  # (`function(ref)`), que el traductor pone donde la regla la nombra
  # (`.columna_sql_medicion()`): la ausencia declarada entra por construccion,
  # sin tocar los literales de la regla. Ver `.reglas_sin_ausencia_declarada_dbi()`.
  traducir <- function(envolturas = NULL) {
    if (!is.null(esq)) esq$ausencia_declarada <- envolturas
    salida <- list()
    for (j in seq_along(aplicabilidad)) {
      indice <- .indice_nombre(names(aplicabilidad)[[j]], campos)
      if (is.na(indice)) next
      campo <- campos[[indice]]
      f <- aplicabilidad[[j]]
      if (is.null(esq)) {
        salida[[campo]] <- list(motivo = paste(
          "en este motor la regla no se traduce todav\u00eda dentro del resumen"
        ))
        next
      }
      ajenas <- intersect(all.vars(f), esq$sin_comparar)
      traducida <- if (length(ajenas)) {
        tipo <- esq$tipos_base[[ajenas[[1L]]]]
        list(motivo = paste0(
          "la regla lee `", ajenas[[1L]], "`, ",
          if (is.na(tipo)) "cuyo tipo el cat\u00e1logo no dice" else
            paste0("de tipo `", tipo, "`"),
          ", y el resumen no comprob\u00f3 que este motor lo compare como R"
        ))
      } else tryCatch({
        expr <- .resolver_constantes_regla_dbi(f[[2L]], environment(f), campos)
        .traducir_predicado_dbi(
          expr, environment(f), as.list(esq$clases), esq, esq$motor, conexion
        )
      }, error = function(e) list(sql = NULL, motivo = conditionMessage(e)))
      salida[[campo]] <- if (length(traducida$sql) == 1L &&
                             !is.na(traducida$sql) &&
                             !length(traducida$guardas)) {
        list(sql = as.character(traducida$sql))
      } else {
        list(motivo = sin_punto(
          traducida$motivo %||% traducida$motivo_guarda %||%
            "la regla no se pudo traducir al SQL del motor"
        ))
      }
    }
    salida
  }
  salida <- traducir()
  if (!is.null(esq)) attr(salida, "retraducir") <- traducir
  salida
}

# Las columnas con una regla de `aplicabilidad` cuyos faltantes disfrazados no
# cuenta el motor, sino la muestra: las de una regla que no entro en el SQL. Los
# de las demas si: la expresion de la columna ya tiene la regla adentro
# (`.columnas_con_regla_dbi()`), y una columna opcional cuenta lo que hay entre
# sus celdas presentes, como cualquiera. Si la regla lee un texto con ausencia
# declarada, la cuenta vale cuando queda confirmada, como las demas cifras de la
# columna (`.reglas_comprobadas_dbi()`).
.reglas_sin_contar_dbi <- function(aplicabilidad, aplicabilidad_sql, campos) {
  if (!is.list(aplicabilidad) || is.null(names(aplicabilidad))) {
    return(character())
  }
  con_regla <- campos[.nombres_presentes(campos, names(aplicabilidad))]
  con_regla[!vapply(con_regla, function(campo) {
    regla <- aplicabilidad_sql[[campo]]
    is.list(regla) && length(regla$sql) == 1L && !is.na(regla$sql)
  }, logical(1L))]
}

# Lo mismo para el plan, que traduce las reglas como la corrida.
.reglas_sin_contar_plan_dbi <- function(conexion, preparacion, aplicabilidad,
                                        sentinelas_numericos,
                                        cadenas_ausencia) {
  campos <- preparacion$campos
  .reglas_sin_contar_dbi(
    aplicabilidad,
    .reglas_sin_ausencia_declarada_dbi(
      conexion,
      .aplicabilidad_sql_resumen_dbi(conexion, preparacion, aplicabilidad),
      aplicabilidad, campos, preparacion$lectura_ausencia, preparacion$tipos,
      preparacion$esquema$tipos_motor, sentinelas_numericos, cadenas_ausencia
    ), campos
  )
}

# Lo que el resumen publica de la politica de ausencia que aplico
# (`resumen_tabla$meta$politica_ausencia`): por politica, las columnas donde se
# aplico y, por columna, lo que no se pudo aplicar y por que. Es lo que leen la
# cobertura, la corroboracion entre bloques y la comparacion entre corridas.
.meta_politica_ausencia_dbi <- function(ausencia) {
  salida <- list(
    sentinelas_numericos = names(ausencia$columnas_medibles),
    columnas_opcionales = as.character(ausencia$opcionales),
    aplicabilidad = as.character(ausencia$aplicadas),
    sin_aplicar = ausencia$sin_aplicar
  )
  # Las columnas sin cifras en el resumen porque su regla no se aplico
  # (`.resultados_sin_universo_dbi()`); solo cuando las hay.
  if (length(ausencia$sin_universo)) {
    salida$sin_universo <- as.character(ausencia$sin_universo)
  }
  salida
}

# La cobertura de lo que el resumen no pudo aplicar de la politica de ausencia:
# una fila por columna y politica, con el motivo. `elemento` es
# `columna::politica`.
.cobertura_politica_sin_aplicar_dbi <- function(sin_aplicar) {
  if (!is.data.frame(sin_aplicar) || !nrow(sin_aplicar)) {
    return(.cobertura_dbi_vacia())
  }
  do.call(rbind, lapply(seq_len(nrow(sin_aplicar)), function(i) {
    politica <- as.character(sin_aplicar$politica[[i]])
    columna <- as.character(sin_aplicar$columna[[i]])
    motivo <- as.character(sin_aplicar$motivo[[i]])
    if (identical(motivo, .MOTIVO_REGLA_OTRAS_FILAS)) {
      .registro_cobertura_dbi(
        "resumen_tabla", paste0(columna, "::", politica), "no_disponible",
        paste0(
          "No se sabe en qu\u00e9 filas se aplica `", columna, "`: ", motivo, "."
        ),
        .REMEDIO_REGLA_OTRAS_FILAS
      )
    } else if (identical(politica, "aplicabilidad")) {
      .registro_cobertura_dbi(
        "resumen_tabla", paste0(columna, "::", politica), "degradado",
        paste0(
          "El resumen SQL no aplic\u00f3 la regla de `aplicabilidad` de `",
          columna, "`: ", motivo, ".",
          " Sus cifras no se publican, porque contar\u00edan todas las",
          " filas; las de `perfil_muestra`, cuando lo hay, cuentan s\u00f3lo",
          " las filas donde la regla se cumple."
        ),
        paste(
          .COMO_APLICAR_REGLA_DBI, "O escribir la regla con comparaciones,",
          "`%in%`, `is.na()`, `&`, `|` y `!` sobre columnas y valores literales."
        )
      )
    } else {
      .registro_cobertura_dbi(
        "resumen_tabla", paste0(columna, "::", politica), "degradado",
        paste0(
          "El resumen SQL no aplic\u00f3 `", politica, "` a `", columna, "`: ",
          motivo,
          if (identical(politica, "sentinelas_numericos")) {
            paste0(
              " Sus magnitudes no se publican, porque contar\u00edan los",
              " valores declarados ausentes; las de `perfil_muestra`, cuando",
              " lo hay, los excluyen."
            )
          } else {
            paste0(
              " Sus magnitudes cuentan los valores declarados ausentes;",
              " las de `perfil_muestra`, cuando lo hay, no."
            )
          }
        ),
        "Usar las cifras de `perfil_muestra` para esta columna."
      )
    }
  }))
}

# Una regla de `aplicabilidad` que sobre las filas leidas no dio un valor
# logico no se aplico en ningun bloque, y quien la encontro ya la declaro para
# su columna (`.cobertura_aplicabilidad_no_logica_dbi()`). Sale de lo que el
# resumen publica como "sin aplicar", igual que la que se resuelve antes de
# leer con el tipo de las columnas: la columna queda con una sola fila de
# cobertura, que dice lo que paso, y la corroboracion compara sus cifras, que
# cuentan las mismas filas en los dos bloques. `reglas` es lo que devuelve
# `.reglas_aplicabilidad_no_logicas()`.
.politica_sin_reglas_no_logicas_dbi <- function(resumen, reglas) {
  if (!is.data.frame(reglas) || !nrow(reglas) || !is.list(resumen) ||
      !is.list(resumen$meta[["politica_ausencia"]])) {
    return(resumen)
  }
  sin_aplicar <- resumen$meta[["politica_ausencia"]][["sin_aplicar"]]
  if (!is.data.frame(sin_aplicar) || !nrow(sin_aplicar)) return(resumen)
  de_la_regla <- as.character(sin_aplicar$politica) == "aplicabilidad" &
    !is.na(.indice_nombre(as.character(sin_aplicar$columna), reglas$columna))
  if (!any(de_la_regla)) return(resumen)
  sin_aplicar <- sin_aplicar[!de_la_regla, , drop = FALSE]
  rownames(sin_aplicar) <- NULL
  resumen$meta[["politica_ausencia"]][["sin_aplicar"]] <- sin_aplicar
  resumen
}

# Los argumentos de la politica de ausencia que valen sobre unas filas ya
# leidas: sin las reglas de `aplicabilidad` que sobre ellas no dan un valor
# logico, que no se aplican en ningun bloque. No declara nada: lo hace quien
# perfila esas filas.
.argumentos_ausencia_sobre_datos_dbi <- function(datos, argumentos,
                                                 parcial = FALSE,
                                                 filas_tabla = NA_real_) {
  if (!is.data.frame(datos) || !is.list(argumentos[["aplicabilidad"]])) {
    return(argumentos)
  }
  .aplicabilidad_sobre_datos_dbi(
    datos, argumentos, parcial, filas_tabla
  )$argumentos
}

# La politica de ausencia de una corrida cuyo resumen sale de `perfilar()`
# sobre las filas leidas -la materializacion de `muestra_motor`-: `perfilar()`
# la aplica entera. Devuelve `NULL` si no hay nada declarado; si lo hay, las
# columnas que el resumen agrega y lo que publica en `meta$politica_ausencia`.
.politica_ausencia_spool_dbi <- function(argumentos, campos) {
  sentinelas <- argumentos[["sentinelas_numericos"]]
  opcionales <- argumentos[["columnas_opcionales"]]
  aplicabilidad <- argumentos[["aplicabilidad"]]
  declara_sentinelas <- !is.null(sentinelas) &&
    .hay_sentinelas_declarados(sentinelas)
  universo <- length(opcionales) > 0L ||
    (is.list(aplicabilidad) && length(aplicabilidad) > 0L)
  if (!declara_sentinelas && !universo) return(NULL)
  con_centinelas <- if (declara_sentinelas) {
    campos[vapply(campos, function(campo) {
      length(tryCatch(
        .sentinelas_numericos_declarados(
          .sentinelas_de_columna(sentinelas, campo)
        ),
        error = function(e) numeric()
      )) > 0L
    }, logical(1L))]
  } else character()
  list(
    campos = c(
      if (declara_sentinelas) "n_valores_excluidos_resumen",
      if (universo) c(
        "n_aplicables", "n_no_aplica", "n_aplicabilidad_indeterminada"
      )
    ),
    meta = list(
      sentinelas_numericos = con_centinelas,
      columnas_opcionales = campos[.nombres_presentes(
        campos, as.character(opcionales)
      )],
      aplicabilidad = campos[.nombres_presentes(
        campos, as.character(names(aplicabilidad))
      )],
      sin_aplicar = data.frame(
        politica = character(), columna = character(), motivo = character(),
        stringsAsFactors = FALSE
      )
    )
  )
}

# Que celdas de las filas leidas quedan fuera de las magnitudes de una columna
# por la politica de ausencia declarada, con las mismas reglas que `perfilar()`:
# las que no aplican (`.resolver_aplicabilidad()`) y los centinelas declarados
# (`.mascara_sentinelas_resumen()`). Devuelve una funcion `(columna, valores)`.
#
# Con `centinelas = FALSE` quedan solo las filas donde la columna no aplica, que
# es lo que mira una cuenta que incluye los centinelas, como la moda: la regla
# igual se resuelve sin la ausencia declarada de las columnas que lee.
.mascaras_ausencia_muestra_dbi <- function(datos, politica, centinelas = TRUE) {
  nada <- function(columna, valores) rep(FALSE, length(valores))
  if (!is.list(politica) || !is.data.frame(datos)) return(nada)
  sentinelas <- politica[["sentinelas_numericos"]]
  opcionales <- politica[["columnas_opcionales"]] %||% character()
  aplicabilidad <- politica[["aplicabilidad"]]
  declara <- isTRUE(centinelas) && !is.null(sentinelas) &&
    .hay_sentinelas_declarados(sentinelas)
  universo <- length(opcionales) > 0L ||
    (is.list(aplicabilidad) && length(aplicabilidad) > 0L)
  if (!declara && !universo) return(nada)
  mascaras <- if (universo) {
    tryCatch(
      .resolver_aplicabilidad(
        datos, names(datos), columnas_opcionales = opcionales,
        aplicabilidad = aplicabilidad, sentinelas_numericos = sentinelas,
        cadenas_ausencia = politica[["cadenas_ausencia"]]
      )$mascaras,
      error = function(e) NULL
    )
  }
  function(columna, valores) {
    fuera <- rep(FALSE, length(valores))
    posicion <- match(columna, names(datos))
    if (!is.na(posicion) && length(mascaras) >= posicion &&
        !is.null(mascaras[[posicion]]) &&
        length(mascaras[[posicion]]) == length(valores)) {
      fuera <- !as.logical(mascaras[[posicion]])
    }
    if (declara) {
      declarados <- tryCatch(
        .sentinelas_numericos_declarados(
          .sentinelas_de_columna(sentinelas, columna)
        ),
        error = function(e) numeric()
      )
      if (length(declarados)) {
        fuera <- fuera | .mascara_sentinelas_resumen(valores, declarados)
      }
    }
    fuera
  }
}

# Que celdas son un centinela declarado para las magnitudes, con la regla de
# `perfilar()`: igualdad de dobles (`.mascara_sentinelas_resumen()`) y, en un
# `integer64`, por sus cifras exactas (`.resumen_integer64()`). Fechas, texto y
# logicos no cuentan centinelas numericos.
.mascara_centinelas_magnitud_dbi <- function(valores, declarados) {
  n <- length(valores)
  if (!length(declarados) || inherits(valores, c("Date", "POSIXt"))) {
    return(rep(FALSE, n))
  }
  if (inherits(valores, "integer64")) {
    # Por las cifras exactas del centinela, no por las del doble que lo
    # redondea (`.mascara_sentinelas_integer64()`).
    return(.mascara_sentinelas_integer64(valores, declarados))
  }
  if (!is.numeric(valores)) return(rep(FALSE, n))
  .mascara_sentinelas_resumen(valores, declarados)
}

# El mapa de distintos sin los centinelas declarados, para reconstruir la
# mediana: se les quita la frecuencia en lugar de la fila, porque recortar una
# columna `integer64` sin `bit64` adjunto reinterpreta sus bits.
.mapa_sin_centinelas_bloques_dbi <- function(mapa, declarados,
                                             es_centinela = NULL) {
  if (!is.data.frame(mapa) || !nrow(mapa) || !length(declarados) ||
      !all(c("representante", "frecuencia") %in% names(mapa))) {
    return(mapa)
  }
  # `es_centinela`: la mascara de la corrida, que en un tipo de 4 bytes busca
  # el `float32` del centinela, como al absorber cada bloque.
  fuera <- if (is.function(es_centinela)) {
    es_centinela(mapa$representante)
  } else .mascara_centinelas_magnitud_dbi(mapa$representante, declarados)
  if (length(fuera) != nrow(mapa)) return(mapa)
  if (any(fuera)) mapa$frecuencia[fuera] <- 0
  mapa
}

# El motivo con que queda sin cifras por bloques una columna cuya regla de
# `aplicabilidad` se supo no logica despues de haber leido filas con ella en
# pie (ver `.politica_ausencia_bloques_dbi()`).
.MOTIVO_REGLA_NO_LOGICA_TARDIA_DBI <- paste0(
  "aplicabilidad_no_logica_tras_bloques_leidos: la regla de `aplicabilidad` de",
  " la columna dio un valor l\u00f3gico en los primeros bloques y otro despu\u00e9s"
)

# Si una columna tiene declarado un universo o un centinela: el motor no le hace
# las sumas exactas de un decimal, y el plan por bloques no las anuncia.
.con_ausencia_declarada_dbi <- function(ausencia, campo) {
  !is.null(ausencia) && (
    isTRUE(ausencia$con_universo(campo)) || length(ausencia$declarados(campo)) > 0L
  )
}

# La politica de ausencia declarada para la lectura por bloques. Los bloques
# llegan a R, asi que se aplica con las reglas de `perfilar()` y no con SQL:
# `.resolver_aplicabilidad()` para el universo de cada columna y
# `.mascara_centinelas_magnitud_dbi()` para los centinelas. Devuelve `NULL` si no
# hay nada declarado. Si una regla no se puede evaluar sobre el bloque, el
# universo no se aplica a ninguna columna y queda declarado con el motivo.
#
# Una regla que sobre las filas de un bloque no da un valor logico no se
# aplica, ni ahi ni en los bloques que siguen, y las demas si: es lo que decide
# la muestra con sus filas (`.aplicabilidad_sobre_datos_dbi()`). Quien recorre
# los bloques la declara una vez (`no_logicas()`). Si eso se supo despues de
# haber leido filas con la regla en pie -una columna cuyo tipo el motor no
# declara llega como logica mientras sus filas son todas `NULL`-, lo acumulado
# de esa columna ya mezcla las dos lecturas: `mascaras()` lo marca con `fallo`
# y la columna queda sin cifras, con ese motivo. Lo mismo una regla que mira otras
# filas (`.vigia_reglas_por_bloques()`): sobre un bloque elige otras que sobre la
# tabla.
# La ausencia declarada de cada celda de un bloque, con la mascara de la
# entrada de `perfilar()` (`.mascara_ausencia_declarada_entrada()`: centinelas
# en numericos, cadenas y centinelas escritos en textos). Devuelve una funcion
# `(datos)` con una mascara por columna con alguna celda declarada, o `NULL`
# si no se declaro nada. El `float32` del centinela se alinea antes, como en
# las magnitudes. Un numero escrito como texto se lee con la convencion del
# bloque.
.declarada_bloques_dbi <- function(argumentos, campos, alinear = NULL) {
  sentinelas <- argumentos[["sentinelas_numericos"]]
  cadenas <- argumentos[["cadenas_ausencia"]]
  if (!.hay_sentinelas_declarados(sentinelas) && !length(cadenas)) return(NULL)
  function(datos) {
    alineados <- if (is.function(alinear)) {
      tryCatch(alinear(datos), error = function(e) datos)
    } else datos
    salida <- list()
    for (campo in campos) {
      posicion <- .indice_nombre(campo, names(alineados))
      if (is.na(posicion)) next
      mascara <- tryCatch(
        .mascara_ausencia_declarada_entrada(
          alineados[[posicion]], .sentinelas_de_columna(sentinelas, campo),
          .cadenas_de_columna(cadenas, campo)
        ),
        error = function(e) NULL
      )
      if (is.logical(mascara) && any(mascara)) salida[[campo]] <- mascara
    }
    salida
  }
}

.politica_ausencia_bloques_dbi <- function(argumentos, campos,
                                           alinear = NULL) {
  base <- .politica_ausencia_spool_dbi(argumentos, campos)
  if (is.null(base)) return(NULL)
  sentinelas <- argumentos[["sentinelas_numericos"]]
  opcionales <- argumentos[["columnas_opcionales"]] %||% character()
  aplicabilidad <- argumentos[["aplicabilidad"]]
  estado <- new.env(parent = emptyenv())
  estado$error <- NULL
  estado$aplicabilidad <- aplicabilidad
  estado$no_logicas <- .reglas_aplicabilidad_no_logicas(NULL, NULL)
  estado$tardias <- character()
  estado$otras_filas <- .reglas_que_miran_otras_filas(NULL, NULL)
  estado$filas_leidas <- 0
  vigia <- .vigia_reglas_por_bloques()
  declarados <- stats::setNames(lapply(campos, function(campo) {
    if (is.null(sentinelas)) return(numeric())
    tryCatch(
      .sentinelas_numericos_declarados(
        .sentinelas_de_columna(sentinelas, campo)
      ),
      error = function(e) numeric()
    )
  }), campos)
  con_universo <- campos[
    .nombres_presentes(campos, as.character(opcionales)) |
      .nombres_presentes(campos, as.character(names(aplicabilidad)))
  ]
  mascaras <- function(datos) {
    salida <- list()
    if (length(estado$aplicabilidad) && is.null(estado$error)) {
      nuevas <- .reglas_aplicabilidad_no_logicas(
        datos, estado$aplicabilidad, sentinelas_numericos = sentinelas,
        cadenas_ausencia = argumentos[["cadenas_ausencia"]]
      )
      if (nrow(nuevas)) {
        estado$no_logicas <- rbind(estado$no_logicas, nuevas)
        if (estado$filas_leidas > 0) {
          estado$tardias <- c(estado$tardias, nuevas$columna)
        }
        estado$aplicabilidad <- .quitar_reglas_aplicabilidad_dbi(
          estado$aplicabilidad, nuevas
        )
      }
    }
    estado$filas_leidas <- estado$filas_leidas + NROW(datos)
    # Un tipo de 4 bytes guarda el `float32` del centinela: se alinea como en
    # la muestra antes de buscarlo (`.ajustar_sentinelas_real_dbi()`).
    alineados <- if (is.function(alinear)) {
      tryCatch(alinear(datos), error = function(e) datos)
    } else datos
    universo <- if (length(con_universo) && is.null(estado$error)) {
      tryCatch({
        # El predicado lee el bloque sin la ausencia declarada, como en
        # `perfilar()`: la fila con el centinela queda indeterminada.
        ausencias <- if (length(estado$aplicabilidad)) {
          .ausencias_declaradas_reglas(
            alineados, names(alineados), estado$aplicabilidad, sentinelas,
            argumentos[["cadenas_ausencia"]]
          )
        }
        otras <- vigia(
          .datos_sin_ausencia_declarada(datos, ausencias), estado$aplicabilidad
        )
        if (nrow(otras)) {
          estado$otras_filas <- rbind(estado$otras_filas, otras)
          estado$aplicabilidad <- .quitar_reglas_aplicabilidad_dbi(
            estado$aplicabilidad, otras
          )
        }
        .resolver_aplicabilidad(
          datos, names(datos), columnas_opcionales = opcionales,
          aplicabilidad = estado$aplicabilidad, ausencias = ausencias
        )$mascaras
      },
        error = function(e) {
          estado$error <- conditionMessage(e)
          NULL
        }
      )
    }
    for (campo in campos) {
      posicion <- .indice_nombre(campo, names(datos))
      if (is.na(posicion)) next
      aplicable <- NULL
      if (!is.null(universo) && length(universo) >= posicion &&
          !is.null(universo[[posicion]])) {
        mascara <- universo[[posicion]]
        aplicable <- as.logical(mascara)
        indeterminados <- attr(
          mascara, "indeterminados_por_fila", exact = TRUE
        )
        if (length(indeterminados) == length(aplicable)) {
          aplicable[indeterminados] <- NA
        }
      }
      centinela <- if (length(declarados[[campo]])) {
        .mascara_centinelas_magnitud_dbi(
          alineados[[posicion]], declarados[[campo]]
        )
      }
      if (!is.null(aplicable) || !is.null(centinela)) {
        salida[[campo]] <- list(aplicable = aplicable, centinela = centinela)
      }
      if (!is.na(.indice_nombre(campo, estado$tardias))) {
        salida[[campo]]$fallo <- .MOTIVO_REGLA_NO_LOGICA_TARDIA_DBI
      }
      if (!is.na(.indice_nombre(campo, estado$otras_filas$columna))) {
        salida[[campo]]$fallo <- paste0(
          .MOTIVO_REGLA_OTRAS_FILAS, ". ", .REMEDIO_REGLA_OTRAS_FILAS
        )
      }
    }
    salida
  }
  list(
    mascaras = mascaras,
    declarados = function(campo) declarados[[campo]] %||% numeric(),
    # Que valores de una columna son un centinela declarado, con la misma
    # alineacion que `mascaras()`: lo usa la mediana, que se reconstruye de los
    # valores distintos y no de las filas.
    centinela = function(campo, valores) {
      propios <- declarados[[campo]] %||% numeric()
      if (!length(propios)) return(rep(FALSE, length(valores)))
      alineados <- valores
      if (is.function(alinear) && is.numeric(valores) &&
          !inherits(valores, "integer64")) {
        suelta <- stats::setNames(
          data.frame(valores, stringsAsFactors = FALSE), campo
        )
        alineados <- tryCatch(alinear(suelta)[[1L]], error = function(e) valores)
        if (length(alineados) != length(valores)) alineados <- valores
      }
      .mascara_centinelas_magnitud_dbi(alineados, propios)
    },
    # Si la columna tiene una regla declarada, se aplique o no sobre estas filas:
    # lo que el plan cuenta antes de leer no puede depender de lo leido.
    con_regla = function(campo) {
      .nombres_presentes(campo, as.character(names(aplicabilidad)))
    },
    con_universo = function(campo) {
      campo %in% con_universo && is.null(estado$error) &&
        is.na(.indice_nombre(campo, estado$no_logicas$columna))
    },
    # Las reglas que sobre las filas leidas no dieron un valor logico: no se
    # aplicaron y quien recorre los bloques las declara.
    no_logicas = function() estado$no_logicas,
    # Las que miran otras filas, que por bloques no se pueden decidir.
    otras_filas = function() estado$otras_filas,
    campos = base$campos,
    meta = function() {
      meta <- base$meta
      meta$aplicabilidad <- meta$aplicabilidad[is.na(.indice_nombre(
        meta$aplicabilidad, c(estado$no_logicas$columna, estado$otras_filas$columna)
      ))]
      if (!is.null(estado$error)) {
        meta$sin_aplicar <- data.frame(
          politica = ifelse(
            con_universo %in% meta$columnas_opcionales,
            "columnas_opcionales", "aplicabilidad"
          ),
          columna = con_universo,
          motivo = rep(paste0(
            "la regla no se pudo evaluar sobre las filas le\u00eddas por bloques: ",
            estado$error
          ), length(con_universo)),
          stringsAsFactors = FALSE
        )
        # La regla que no dio un valor logico ya esta declarada aparte.
        meta$sin_aplicar <- meta$sin_aplicar[is.na(.indice_nombre(
          as.character(meta$sin_aplicar$columna), estado$no_logicas$columna
        )), , drop = FALSE]
        rownames(meta$sin_aplicar) <- NULL
        meta$columnas_opcionales <- character()
        meta$aplicabilidad <- character()
      }
      meta
    }
  )
}

# Las columnas que el resumen por bloques agrega con una politica declarada,
# las mismas que el resumen SQL (`.columnas_ausencia_resumen_dbi()`).
.columnas_ausencia_bloques_dbi <- function(columnas, ausencia, por_columna) {
  if (!nrow(columnas)) return(columnas)
  nombres <- as.character(columnas$columna)
  for (campo_nuevo in ausencia$campos) {
    columnas[[campo_nuevo]] <- vapply(nombres, function(nombre) {
      valor <- por_columna[[nombre]][[campo_nuevo]]
      valor <- suppressWarnings(as.numeric(valor))
      if (length(valor) != 1L) NA_real_ else valor
    }, numeric(1L), USE.NAMES = FALSE)
  }
  columnas
}

# Los agregados que la politica de ausencia pide junto a las magnitudes
# (`n_medibles`, las cuentas de la regla), para la consulta propia de una
# columna que el lote consolidado no pudo medir: las expresiones con su alias.
.extras_ausencia_consulta_dbi <- function(extras_campo, alias) {
  if (!length(extras_campo)) {
    return(list(aliases = list(), expresiones = character()))
  }
  aliases <- stats::setNames(lapply(names(extras_campo), function(nombre) {
    alias(paste0("lupa_", nombre))
  }), names(extras_campo))
  list(
    aliases = aliases,
    expresiones = paste0(
      unname(extras_campo), " AS ", unlist(aliases, use.names = FALSE)
    )
  )
}

# Esos agregados leidos del resultado de la consulta, con la forma en que los
# deja el lote consolidado. `NULL` si la consulta no salio.
.extras_ausencia_resultado_dbi <- function(consulta, aliases, metadatos) {
  if (!length(aliases) || !is.list(consulta) || !isTRUE(consulta$ok)) {
    return(NULL)
  }
  lapply(aliases, function(alias_extra) {
    .resultado_lote_dbi(
      consulta, consulta$sql %||% NA_character_, alias_extra, metadatos
    )
  })
}
