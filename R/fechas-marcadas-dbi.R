# ---- Las fechas que el controlador no sabe leer ---------------------------
#
# Un motor guarda en una columna de fecha valores que no son una fecha del
# calendario de R, y el controlador los entrega como si lo fueran:
#
# * PostgreSQL y DuckDB guardan `infinity` y `-infinity`, el "sin fecha de fin"
#   de tantas tablas. DuckDB los entrega como el ultimo valor que cabe en el tipo
#   (`5881580-07-11` en una `DATE`, `294247-01-10` en un `TIMESTAMP`). RPostgres
#   lee las letras como cifras: da una fecha entre los anos 63848 y 63849 -y
#   `3432-06-30` para `-infinity`- que ademas cambia de una lectura a otra, y de
#   una celda a otra de la misma lectura (medido: 11 valores distintos se
#   contaban como 16 a 20 por bloques, y una relacion entera se perdia en 6 de 8
#   corridas iguales).
# * RPostgres tampoco lee los anos de mas de cuatro cifras (`12000-05-06` llega
#   `1197-04-27`) ni los de antes de Cristo (`0045-03-15 BC` llega `0045-03-15`).
# * RMariaDB lee una fecha sin mes o sin dia -`2024-00-00`, `2024-05-00`, que el
#   `sql_mode` por omision de MariaDB admite- como el ultimo dia del mes
#   anterior, y la fecha cero como una del ano -1.
# * RMariaDB lee un `BIGINT UNSIGNED` en un entero de 64 bits con signo: desde
#   2^63 da la vuelta -`18446744073709551615` llega `-1`- y 2^63 justo llega
#   ausente. No es una fecha, pero es el mismo caso y lleva la misma auxiliar.
#
# Con esas fechas el maximo, la media, la mediana, el desvio, las fechas
# futuras, los periodos y las relaciones salian falsos, y como calculados.
#
# Lo leido no alcanza para reconocerlas: `3432-06-30` es una fecha posible. Lo
# dice el motor. Detras de cada columna de fecha viaja una columna auxiliar, nula
# en las celdas que el controlador lee bien, con lo que la celda guarda: los
# segundos desde 1970 -infinitos para un infinito- o, en MariaDB, su texto. La
# auxiliar se consume donde entra todo valor del motor (`.traer_consulta_dbi()`
# y `.traer_filas_dbi()`), como las de las columnas mezcladas de SQLite: nadie
# la ve despues, ni el perfil, ni los topes de celdas y bytes, ni el archivo de
# la muestra. Con un infinito leido como `Inf`, las cuentas son las de
# `perfilar()` en memoria.

# Si a un servidor del protocolo de PostgreSQL se le puede escribir `infinity`
# como fecha. Antes de la 8.4 una `DATE` no lo admite y la sentencia entera falla.
# Es el caso de Redshift abierto con `RPostgres::Postgres()`: la clase no lo
# nombra y la conexion informa la version 8.0.2. Una version que no se sabe no
# excluye a nadie. Es la unica respuesta: toda via que escribe ese literal
# pregunta aca.
.admite_infinity_postgresql_dbi <- function(version) {
  version <- suppressWarnings(as.numeric(version))
  length(version) != 1L || is.na(version) || version >= 80400
}

.PREFIJO_FECHA_MARCADA_DBI <- "__lupa_fecha_marcada_"
.PREFIJO_SIN_SIGNO_DBI <- "__lupa_sin_signo_"

# El motor que guarda valores de fecha que su controlador lee mal: `NA` en los
# demas, que no llevan auxiliar. En MariaDB depende del controlador: RMySQL
# entrega las fechas como texto y no inventa ninguna.
#
# Un servidor que no admite `infinity` tampoco lleva la marca: ver
# `.admite_infinity_postgresql_dbi()`. La version se lee de la conexion, sin
# preguntarle al motor.
.motor_fecha_marcada_dbi <- function(conexion) {
  if (inherits(conexion, "MariaDBConnection")) return("mariadb")
  senas <- .senas_conexion_dbi(conexion)
  if (grepl("redshift", senas, fixed = TRUE, useBytes = TRUE)) {
    return(NA_character_)
  }
  if (grepl("postgres|pqconnection", senas, perl = TRUE)) {
    version <- .version_servidor_postgresql_dbi(conexion)
    if (!.admite_infinity_postgresql_dbi(version)) return(NA_character_)
    return("postgresql")
  }
  if (grepl("duckdb", senas, fixed = TRUE, useBytes = TRUE)) return("duckdb")
  NA_character_
}

# La expresion de la auxiliar de la columna `x`. La comparacion contra el literal
# vale para todos los tipos de fecha del motor -en DuckDB, tambien los de
# segundos, milisegundos y nanosegundos- y para un dominio sobre ellos.
# `EXTRACT(EPOCH)` no se usa con los infinitos: antes de PostgreSQL 9.6 daba 0.
# Tampoco con una `DATE` (`solo_dia`): en esas versiones la convierte a un
# instante, que no llega tan lejos, y la sentencia entera fallaba.
# La de un entero sin signo es el texto de los valores que el controlador da
# vuelta.
.expresion_fecha_marcada_dbi <- function(motor, x, solo_dia = FALSE,
                                         clase = "fecha") {
  if (identical(clase, "sin_signo")) {
    return(paste0(
      "CASE WHEN ", x, " >= 9223372036854775808 THEN CAST(", x, " AS CHAR) END"
    ))
  }
  infinitos <- function(tipo) paste0(
    "CASE WHEN ", x, " = 'infinity' THEN CAST('Infinity' AS ", tipo, ") WHEN ",
    x, " = '-infinity' THEN CAST('-Infinity' AS ", tipo, ")"
  )
  switch(
    motor,
    duckdb = paste0(infinitos("DOUBLE"), " END"),
    postgresql = paste0(
      infinitos("DOUBLE PRECISION"), " WHEN ", x, " < '0001-01-01' OR ", x,
      " >= '10000-01-01' THEN ", if (isTRUE(solo_dia)) {
        paste0("86400 * CAST(", x,
               " - CAST('1970-01-01' AS DATE) AS DOUBLE PRECISION)")
      } else paste0("CAST(EXTRACT(EPOCH FROM ", x, ") AS DOUBLE PRECISION)"),
      " END"
    ),
    mariadb = paste0(
      "CASE WHEN ", .condicion_fecha_incompleta_dbi(x), " THEN CAST(", x,
      " AS CHAR) END"
    )
  )
}

# La fecha cero y las que no tienen ano, mes o dia, que MySQL y MariaDB guardan.
.condicion_fecha_incompleta_dbi <- function(x) {
  paste0("(YEAR(", x, ") = 0 OR MONTH(", x, ") = 0 OR DAY(", x, ") = 0)")
}

# Las columnas de fecha de una tabla que se leen con auxiliar: una fila por
# columna, con el nombre de su auxiliar -que no coincide con ninguna columna de
# la tabla (`nombres_tabla`)-, si es una fecha sin hora (`solo_dia`) y si es un
# instante sin zona (`sin_zona`). `NULL` si no hay ninguna. Que una columna es de
# fecha lo dice la clase con que la entrega el controlador en la lectura sin
# filas (`prototipo`, ver `.prototipo_temporal_dbi()`): asi entran los dominios
# sobre un tipo de fecha, que PostgreSQL describe con su tipo base. Que es un
# entero sin signo, en cambio, solo lo dice el tipo del motor (`clase`). Para
# comparar valores entre tablas (`comparar`), la columna que guarda alguno que el
# controlador da vuelta se lee con sus cifras, como texto, y no como un doble.
#
# En `attr(, "minimos")` van las columnas enteras de la tabla, que llevan una sola
# auxiliar entre todas: ver `.enteros_minimos_dbi()`.
.fechas_marcadas_dbi <- function(conexion, campos, prototipo,
                                 tipos_motor = NULL, nombres_tabla = campos,
                                 comparar = FALSE) {
  if (is.null(prototipo) || !length(campos)) return(NULL)
  marcadas <- .columnas_marcadas_dbi(
    conexion, campos, prototipo, tipos_motor, nombres_tabla, comparar
  )
  minimos <- .enteros_minimos_dbi(
    conexion, campos, prototipo, tipos_motor, nombres_tabla, comparar
  )
  if (is.null(minimos)) return(marcadas)
  if (is.null(marcadas)) marcadas <- data.frame(columna = character())
  attr(marcadas, "minimos") <- minimos
  marcadas
}

.columnas_marcadas_dbi <- function(conexion, campos, prototipo, tipos_motor,
                                   nombres_tabla, comparar) {
  motor <- .motor_fecha_marcada_dbi(conexion)
  if (is.na(motor)) return(NULL)
  campos <- as.character(campos)
  posicion <- match(
    .nombres_para_operar(campos), .nombres_para_operar(names(prototipo))
  )
  tipos <- vapply(seq_along(campos), function(i) {
    tipo <- .atributo_columna_dbi(tipos_motor, campos[[i]], i) %||% NA_character_
    .minusculas_ascii(trimws(as.character(tipo)[1L]))
  }, character(1L))
  es_fecha <- vapply(seq_along(campos), function(i) {
    !is.na(posicion[[i]]) &&
      inherits(prototipo[[posicion[[i]]]], c("Date", "POSIXct"))
  }, logical(1L))
  sin_signo <- identical(motor, "mariadb") & !is.na(posicion) &
    grepl("^bigint\\b.*\\bunsigned\\b", tipos, perl = TRUE)
  indices <- which(es_fecha | sin_signo)
  if (!length(indices)) return(NULL)
  ocupados <- c(as.character(nombres_tabla), campos)
  auxiliar <- character(length(indices))
  for (clase in c(TRUE, FALSE)) {
    k <- which(es_fecha[indices] == clase)
    auxiliar[k] <- .nombres_auxiliares_tipo_mixto_dbi(
      if (clase) .PREFIJO_FECHA_MARCADA_DBI else .PREFIJO_SIN_SIGNO_DBI,
      length(k), ocupados
    )
  }
  data.frame(
    columna = campos[indices], motor = motor,
    clase = ifelse(es_fecha[indices], "fecha", "sin_signo"),
    solo_dia = vapply(
      posicion[indices], function(p) inherits(prototipo[[p]], "Date"), logical(1L)
    ),
    sin_zona = !grepl("^timestamptz|with time zone", tipos[indices],
                      perl = TRUE),
    comparar = comparar, auxiliar = auxiliar, stringsAsFactors = FALSE
  )
}

# ---- El menor entero -------------------------------------------------------
#
# El entero -2^31 es el faltante de los enteros de R, y -2^63 el de `integer64`: en
# una columna que lo guarda, el controlador entrega un ausente donde hay un valor. El
# perfil de la muestra, y todo el de la lectura por bloques y el de la muestra del
# motor, contaban un faltante de mas y un distinto de menos, con otro minimo y otra
# media. Lo leido no alcanza para saberlo, y lo dice el motor: una sola auxiliar
# para todas las columnas enteras, con un bit por columna, que vale 0 en toda fila sin
# ese valor. Donde aparece, la columna se lee como un doble.
#
# En SQLite lo decide la medicion de los tipos guardados (`entero_minimo` de
# `.detectar_tipo_mixto_sqlite_dbi()`).
#
# La lectura por bloques lleva ademas un bit por columna de instantes (`ancho` 0), de las
# celdas que el doble de R no distingue: con fraccion de segundo lejos de 1970, o mas
# finas que el microsegundo. Ahi no hay valor que reponer: queda dicho en
# `.CONTEXTO_MOTOR$instantes_inexactos`, y quien cuenta en R sabe si puede.
.PREFIJO_ENTERO_MINIMO_DBI <- "__lupa_entero_minimo_"

# Un doble guarda exactos 53 bits: de ahi en mas, otra auxiliar.
.ENTEROS_POR_AUXILIAR_DBI <- 50L

# Los enteros que no llegan a -2^31.
.TIPOS_ENTERO_CHICO_DBI <- c(
  "tinyint", "smallint", "mediumint", "year", "int2", "smallserial", "utinyint",
  "usmallint", "tinyint unsigned", "smallint unsigned", "mediumint unsigned"
)

.enteros_minimos_dbi <- function(conexion, campos, prototipo, tipos_motor,
                                 nombres_tabla, comparar) {
  controlador <- .controlador_dbi(conexion)
  if (!controlador %in% c("RPostgres", "RMariaDB", "RMySQL", "duckdb") &&
      !(identical(controlador, "odbc") && grepl(
        "sql server|microsoft sql|sqlserver|mssql", .senas_conexion_dbi(conexion),
        perl = TRUE
      ))) return(NULL)
  campos <- as.character(campos)
  posicion <- match(
    .nombres_para_operar(campos), .nombres_para_operar(names(prototipo))
  )
  ancho <- vapply(seq_along(campos), function(i) {
    if (is.na(posicion[[i]])) return(NA_integer_)
    x <- prototipo[[posicion[[i]]]]
    tipo <- .atributo_columna_dbi(tipos_motor, campos[[i]], i) %||% NA_character_
    tipo <- .minusculas_ascii(trimws(as.character(tipo)[1L]))
    # En la lectura sin filas, RMariaDB da un `BIGINT` por un doble.
    if (inherits(x, "integer64") ||
        (identical(controlador, "RMariaDB") && tipo %in% "bigint")) return(64L)
    if (inherits(x, "POSIXct") && controlador != "duckdb" &&
        (controlador != "odbc" || .es_tipo_submicro_dbi(tipo))) return(0L)
    if (!is.integer(x) || is.object(x) || tipo %in% .TIPOS_ENTERO_CHICO_DBI) {
      return(NA_integer_)
    }
    32L
  }, integer(1L))
  indices <- which(!is.na(ancho))
  if (!length(indices)) return(NULL)
  grupo <- (seq_along(indices) - 1L) %/% .ENTEROS_POR_AUXILIAR_DBI + 1L
  data.frame(
    columna = campos[indices], ancho = ancho[indices],
    bit = 2^((seq_along(indices) - 1L) %% .ENTEROS_POR_AUXILIAR_DBI),
    auxiliar = .nombres_auxiliares_tipo_mixto_dbi(
      .PREFIJO_ENTERO_MINIMO_DBI, max(grupo), c(as.character(nombres_tabla), campos)
    )[grupo],
    comparar = comparar, stringsAsFactors = FALSE
  )
}

# La condicion de una celda que se marca, por columna citada.
.condicion_minimo_dbi <- function(conexion, x, ancho) {
  if (ancho == 32L) return(paste0(x, " = (-2147483647 - 1)"))
  if (ancho == 64L) return(paste0(x, " = (-9223372036854775807 - 1)"))
  lejos <- paste0("(", x, " < '1698-01-01' OR ", x, " >= '2242-01-01')")
  switch(
    .controlador_dbi(conexion),
    odbc = paste0(
      "DATEPART(NANOSECOND, ", x, ") % 1000 <> 0 OR (", lejos,
      " AND DATEPART(NANOSECOND, ", x, ") <> 0)"
    ),
    RPostgres = paste0(
      lejos, " AND CAST(EXTRACT(MICROSECONDS FROM ", x, ") AS BIGINT) % 1000000 <> 0"
    ),
    paste0(lejos, " AND MICROSECOND(", x, ") <> 0")
  )
}

# Esas auxiliares, para el final de la lista SELECT: las de las columnas que se leen
# tal como estan en la tabla.
.auxiliares_minimos_dbi <- function(conexion, expresiones, marcadas,
                                    instantes = FALSE) {
  minimos <- attr(marcadas, "minimos", exact = TRUE)
  if (is.null(minimos)) return(character())
  expresiones <- as.character(expresiones)
  citadas <- vapply(minimos$columna, function(columna) {
    as.character(.citar_identificador_dbi(conexion, columna))
  }, character(1L), USE.NAMES = FALSE)
  # Un instante puede llevar detras su propia auxiliar.
  presentes <- (instantes | minimos$ancho > 0L) & vapply(citadas, function(citada) {
    any(expresiones == citada | startsWith(expresiones, paste0(citada, ", ")))
  }, logical(1L), USE.NAMES = FALSE)
  vapply(unique(minimos$auxiliar[presentes]), function(auxiliar) {
    k <- which(presentes & minimos$auxiliar == auxiliar)
    paste0(
      paste0("CASE WHEN ", vapply(k, function(j) {
        .condicion_minimo_dbi(conexion, citadas[[j]], minimos$ancho[[j]])
      }, character(1L)), " THEN ", sprintf("%.0f", minimos$bit[k]), " ELSE 0 END",
      collapse = " + "), " AS ", .citar_identificador_dbi(conexion, auxiliar)
    )
  }, character(1L), USE.NAMES = FALSE)
}

# Consume esas auxiliares: la columna que guarda el menor entero sale como un doble, con
# el valor en su lugar. Un entero de 64 bits sigue desde ahi las reglas de uno que el
# controlador entrega como doble, o va con sus cifras si es para comparar.
.armar_enteros_minimos_dbi <- function(datos) {
  minimos <- attr(.CONTEXTO_MOTOR$fechas_marcadas, "minimos", exact = TRUE)
  if (is.null(minimos) || !is.data.frame(datos)) return(datos)
  nombres <- as.character(names(datos))
  quitar <- which(nombres %in% minimos$auxiliar)
  if (!length(quitar)) return(datos)
  for (p in quitar) {
    bits <- as.numeric(datos[[p]])
    hay <- any(bits > 0, na.rm = TRUE)
    for (k in which(minimos$auxiliar == nombres[[p]])) {
      if (!hay && minimos$ancho[[k]] > 0L) next
      filas <- which(bits %/% minimos$bit[[k]] %% 2 == 1)
      if (minimos$ancho[[k]] == 0L) {
        columna <- minimos$columna[[k]]
        .CONTEXTO_MOTOR$instantes_inexactos[[columna]] <- length(filas) > 0L ||
          isTRUE(.CONTEXTO_MOTOR$instantes_inexactos[[columna]])
        next
      }
      i <- match(
        .nombres_para_operar(minimos$columna[[k]]), .nombres_para_operar(nombres)
      )
      if (!length(filas) || is.na(i)) next
      ancho <- minimos$ancho[[k]] == 64L
      con_cifras <- ancho && isTRUE(minimos$comparar[[k]])
      valores <- if (con_cifras) as.character(datos[[i]]) else as.numeric(datos[[i]])
      valores[filas] <- if (con_cifras) "-9223372036854775808" else
        if (ancho) -2^63 else -2^31
      datos[[i]] <- valores
    }
  }
  tipos <- attr(datos, "lupa_tipos_odbc", exact = TRUE)
  if (length(tipos) == length(nombres)) tipos <- tipos[-quitar]
  datos <- datos[-quitar]
  if (!is.null(tipos)) attr(datos, "lupa_tipos_odbc") <- tipos
  datos
}

# Las de una lista de auxiliares que son de fechas, sin las de enteros.
.solo_fechas_marcadas_dbi <- function(marcadas) {
  if (!NROW(marcadas)) return(NULL)
  marcadas[marcadas$clase == "fecha", , drop = FALSE]
}

# La proyeccion de lectura con las auxiliares: cada una va pegada detras de su
# columna, en el mismo elemento, asi quien elige, cuenta o saca columnas por su
# posicion no la ve. Solo la lleva la columna que se lee tal como esta en la
# tabla: una con otra conversion ya tiene su propia lectura.
.proyeccion_fechas_marcadas_dbi <- function(conexion, campos, expresiones,
                                            marcadas) {
  if (!NROW(marcadas) || !length(campos) ||
      length(expresiones) != length(campos)) {
    return(expresiones)
  }
  posiciones <- match(
    .nombres_para_operar(marcadas$columna),
    .nombres_para_operar(as.character(campos))
  )
  for (k in which(!is.na(posiciones))) {
    i <- posiciones[[k]]
    citada <- as.character(
      .citar_identificador_dbi(conexion, marcadas$columna[[k]])
    )
    expresion <- as.character(expresiones[[i]])
    x <- citada
    if (!identical(expresion, citada)) {
      # Un `BIT` se lee como un entero sin signo (`.columnas_bit_dbi()`), con su
      # expresion y su alias.
      alias <- paste0(" AS ", citada)
      if (marcadas$clase[[k]] != "sin_signo" || !endsWith(expresion, alias)) next
      x <- substr(expresion, 1L, nchar(expresion) - nchar(alias))
    }
    expresiones[[i]] <- .con_fecha_marcada_dbi(conexion, expresion, x, marcadas, k)
  }
  expresiones
}

# Las auxiliares de los extremos (`MIN`, `MAX`) de las columnas de fecha de una
# tabla: `marcadas` es la de la tabla, `columnas` las que se miden y `alias` el
# nombre de cada extremo, primero los minimos y despues los maximos.
.fechas_marcadas_rango_dbi <- function(marcadas, columnas, alias) {
  if (!NROW(marcadas)) return(NULL)
  filas <- match(
    .nombres_para_operar(as.character(columnas)),
    .nombres_para_operar(marcadas$columna)
  )
  filas <- c(filas, filas)
  if (all(is.na(filas))) return(NULL)
  salida <- marcadas[filas[!is.na(filas)], , drop = FALSE]
  salida$columna <- alias[!is.na(filas)]
  salida$comparar <- FALSE
  salida$auxiliar <- paste0(.PREFIJO_FECHA_MARCADA_DBI, seq_len(nrow(salida)))
  rownames(salida) <- NULL
  salida
}

# Una expresion de la lista SELECT y, detras, la auxiliar de la fila `k`.
.con_fecha_marcada_dbi <- function(conexion, expresion, x, marcadas, k) {
  paste0(
    expresion, ", ", .expresion_fecha_marcada_dbi(
      marcadas$motor[[k]], x, marcadas$solo_dia[[k]], marcadas$clase[[k]]
    ),
    " AS ", .citar_identificador_dbi(conexion, marcadas$auxiliar[[k]])
  )
}

# Una columna de la lista SELECT de una lectura que arma su propia consulta, por
# su identificador citado: con la auxiliar de la lectura en curso si la lleva.
.columna_leida_con_marca_dbi <- function(x, conexion, alias = "") {
  marcadas <- .CONTEXTO_MOTOR$fechas_marcadas
  k <- if (NROW(marcadas)) which(vapply(marcadas$columna, function(columna) {
    identical(as.character(.citar_identificador_dbi(conexion, columna)),
              as.character(x))
  }, logical(1L)))
  if (length(k) != 1L) return(paste0(x, alias))
  .con_fecha_marcada_dbi(conexion, paste0(x, alias), x, marcadas, k)
}

# Las auxiliares de la lectura en curso. Las fija quien arma la proyeccion,
# mientras lee esa tabla, y devuelve las anteriores: solo se consume una columna
# que este aca, y una del usuario que se llame parecido se lee como cualquiera.
.fijar_fechas_marcadas_dbi <- function(marcadas) {
  previas <- .CONTEXTO_MOTOR$fechas_marcadas
  .CONTEXTO_MOTOR$instantes_inexactos <- list()
  .CONTEXTO_MOTOR$fechas_marcadas <- if (
    NROW(marcadas) || !is.null(attr(marcadas, "minimos", exact = TRUE))
  ) marcadas else NULL
  invisible(previas)
}

.restaurar_fechas_marcadas_dbi <- function(previas) {
  .CONTEXTO_MOTOR$fechas_marcadas <- previas
  invisible(NULL)
}

# ---- El tope de la lista SELECT ---------------------------------------------
#
# PostgreSQL acepta 1664 expresiones en una lista SELECT. Una tabla entra siempre
# -tiene como maximo 1600 columnas-, pero las auxiliares no: 833 columnas `date`
# con su marca piden 1666, y con la escritura del motor para la moda
# (`.instante_escrito_muestra_dbi()`) alcanzan 555 `timestamp`. El motor rechazaba
# la sentencia y se perdia la lectura entera.
#
# Lo decide una sola funcion, sobre la lista ya armada, en el momento de
# escribirla. Si la lista entra, sale como vino. Si no, todas sus auxiliares van en
# una sola columna de texto, nula salvo en la fila que guarda algun valor
# especial, y `.separar_marcas_juntas_dbi()` las vuelve a su lugar al leer: de ahi
# en mas nadie distingue una forma de la otra. Sin ninguna consulta mas.
#
# En los demas motores la cuenta no llega al tope, o la auxiliar no es de este
# archivo: ver `.tope_lista_select_dbi()`.
.TOPE_LISTA_SELECT_POSTGRESQL_DBI <- 1664L
.PREFIJO_MARCAS_JUNTAS_DBI <- "__lupa_marcas_"

.tope_lista_select_dbi <- function(conexion) {
  if (identical(.motor_fecha_marcada_dbi(conexion), "postgresql")) {
    .TOPE_LISTA_SELECT_POSTGRESQL_DBI
  } else Inf
}

# `expresiones` es la lista como se va a pegar: cada columna con su marca detras,
# en el mismo elemento. `marcadas` son las marcas de la tabla (`valor`, si viene,
# es lo que mide cada una: el extremo de una columna y no la columna), y
# `escritas`, los nombres de las auxiliares de texto, que ocupan un elemento cada
# una. Devuelve la lista que hay que escribir.
.lista_select_dbi <- function(conexion, expresiones, marcadas = NULL,
                              escritas = character(), instantes = FALSE) {
  # Con las marcas juntas entran siempre: son una cada cincuenta columnas.
  minimos <- .auxiliares_minimos_dbi(conexion, expresiones, marcadas, instantes)
  tope <- .tope_lista_select_dbi(conexion) - length(minimos)
  if (length(expresiones) > tope && is.null(.corrida_dbi(conexion))) {
    minimos <- character()
  }
  c(.lista_con_marcas_dbi(conexion, expresiones, marcadas, escritas, tope), minimos)
}

.lista_con_marcas_dbi <- function(conexion, expresiones, marcadas, escritas, tope) {
  if (length(expresiones) + NROW(marcadas) <= tope) return(expresiones)
  # Como se juntaron lo guarda la corrida, para separarlas al leer, y se va con
  # ella.
  corrida <- .corrida_dbi(conexion)
  if (is.null(corrida)) return(expresiones)
  citar <- function(x) as.character(.citar_identificador_dbi(conexion, x))
  lista <- as.character(expresiones)
  marcas <- data.frame(posicion = integer(), auxiliar = character())
  piezas <- character()
  for (k in seq_len(NROW(marcadas))) {
    x <- marcadas$valor[[k]] %||% citar(marcadas$columna[[k]])
    expresion <- .expresion_fecha_marcada_dbi(
      marcadas$motor[[k]], x, marcadas$solo_dia[[k]], marcadas$clase[[k]]
    )
    marca <- paste0(", ", expresion, " AS ", citar(marcadas$auxiliar[[k]]))
    i <- which(endsWith(lista, marca))
    if (length(i) != 1L) next
    lista[[i]] <- substr(lista[[i]], 1L, nchar(lista[[i]]) - nchar(marca))
    marcas[nrow(marcas) + 1L, ] <- list(i, marcadas$auxiliar[[k]])
    piezas <- c(piezas, .pieza_marca_junta_dbi(i, "m", expresion))
  }
  posiciones <- integer()
  for (j in seq_along(escritas)) {
    alias <- paste0(" AS ", citar(escritas[[j]]))
    i <- which(endsWith(lista, alias))
    if (length(i) != 1L) next
    posiciones[[length(posiciones) + 1L]] <- i
    piezas <- c(piezas, .pieza_marca_junta_dbi(
      j, "t", substr(lista[[i]], 1L, nchar(lista[[i]]) - nchar(alias))
    ))
  }
  if (length(expresiones) + nrow(marcas) <= tope || !length(piezas)) {
    return(expresiones)
  }
  # Las de texto van detras de todas las columnas: sacarlas no corre a ninguna.
  if (length(posiciones)) lista <- lista[-posiciones]
  auxiliar <- paste0(
    .PREFIJO_MARCAS_JUNTAS_DBI, substr(.md5_textos(paste(piezas, collapse = "")), 1L, 8L)
  )
  while (any(grepl(citar(auxiliar), lista, fixed = TRUE, useBytes = TRUE))) {
    auxiliar <- paste0(auxiliar, "_")
  }
  corrida$marcas_juntas[[auxiliar]] <- list(
    marcas = marcas, escritas = as.character(escritas)
  )
  c(lista, paste0(
    "NULLIF(array_to_string(ARRAY[", paste(piezas, collapse = ", "),
    "], ','), '') AS ", citar(auxiliar)
  ))
}

# Una marca dentro de la columna que las junta: la posicion, la clase y el valor
# en hexadecimal, que no lleva ni la coma que separa ni las letras de la clase.
# `array_to_string()` saltea las nulas, y con la expresion nula la marca es nula.
# Una lista plana y no un `||` por columna, que anida.
#
# El numero pasa por el texto con que lo escribe el motor, que es como lo recibe
# el controlador en la otra forma: antes de PostgreSQL 12 son 15 cifras, y los
# bytes del doble darian otro valor.
.pieza_marca_junta_dbi <- function(posicion, clase, expresion) {
  bytes <- if (identical(clase, "m")) {
    paste0("float8send(CAST(CAST(", expresion, " AS text) AS DOUBLE PRECISION))")
  } else paste0("convert_to(CAST(", expresion, " AS text), 'UTF8')")
  paste0("'", posicion, clase, "' || encode(", bytes, ", 'hex')")
}

# Vuelve a su lugar las auxiliares que se leyeron juntas: detras de cada columna,
# la suya -solo si marco alguna fila: una sin marcas no cambia nada-, y las de
# texto al final, todas, como si se hubieran pedido sueltas.
.separar_marcas_juntas_dbi <- function(conexion, datos) {
  juntas <- .corrida_dbi(conexion)$marcas_juntas
  if (is.null(juntas) || !is.data.frame(datos)) return(datos)
  nombres <- as.character(names(datos))
  p <- which(nombres %in% names(juntas))
  if (length(p) != 1L) return(datos)
  forma <- juntas[[nombres[[p]]]]
  con_marca <- which(!is.na(datos[[p]]))
  leidas <- strsplit(as.character(datos[[p]])[con_marca], ",", fixed = TRUE)
  filas <- rep.int(con_marca, lengths(leidas))
  leidas <- as.character(unlist(leidas, use.names = FALSE))
  clase <- sub("^[0-9]+([mt]).*$", "\\1", leidas)
  posicion <- as.integer(sub("[mt].*$", "", leidas))
  valor <- sub("^[0-9]+[mt]", "", leidas)
  tipos <- attr(datos, "lupa_tipos_odbc", exact = TRUE)
  con_tipos <- length(tipos) == length(nombres)
  columnas <- unclass(datos)
  attributes(columnas) <- NULL
  salida <- list()
  salida_nombres <- salida_tipos <- character()
  agregar <- function(columna, nombre, tipo) {
    salida[[length(salida) + 1L]] <<- columna
    salida_nombres <<- c(salida_nombres, nombre)
    salida_tipos <<- c(salida_tipos, tipo)
  }
  tipo_de <- function(j) if (con_tipos) tipos[[j]] else NA_character_
  for (j in seq_along(columnas)[-p]) {
    agregar(columnas[[j]], nombres[[j]], tipo_de(j))
    de_esta <- clase == "m" & posicion == j
    k <- match(j, forma$marcas$posicion)
    if (is.na(k) || !any(de_esta)) next
    marca <- rep(NA_real_, nrow(datos))
    marca[filas[de_esta]] <- .doble_de_hexadecimal_dbi(valor[de_esta])
    agregar(marca, forma$marcas$auxiliar[[k]], NA_character_)
  }
  for (j in seq_along(forma$escritas)) {
    de_esta <- clase == "t" & posicion == j
    texto <- rep(NA_character_, nrow(datos))
    texto[filas[de_esta]] <- .texto_de_hexadecimal_dbi(valor[de_esta])
    agregar(texto, forma$escritas[[j]], tipo_de(p))
  }
  atributos <- attributes(datos)
  atributos$names <- salida_nombres
  if (con_tipos) atributos$lupa_tipos_odbc <- salida_tipos
  attributes(salida) <- atributos
  salida
}

.bytes_de_hexadecimal_dbi <- function(x) {
  cifras <- as.integer(charToRaw(paste(x, collapse = "")))
  cifras <- cifras - ifelse(cifras >= 97L, 87L, 48L)
  impares <- seq.int(1L, by = 2L, length.out = length(cifras) %/% 2L)
  as.raw(cifras[impares] * 16L + cifras[impares + 1L])
}

.doble_de_hexadecimal_dbi <- function(x) {
  readBin(.bytes_de_hexadecimal_dbi(x), "double", n = length(x), size = 8L,
          endian = "big")
}

.texto_de_hexadecimal_dbi <- function(x) {
  texto <- vapply(x, function(uno) {
    rawToChar(.bytes_de_hexadecimal_dbi(uno))
  }, character(1L), USE.NAMES = FALSE)
  Encoding(texto) <- "UTF-8"
  texto
}

# Consume las auxiliares: pone en cada celda marcada lo que el motor guarda y
# saca la columna. En MariaDB, donde una fecha incompleta no tiene un valor de R,
# deja la celda en el ano -1 -la fecha cero que ya reconoce cada lectura
# (`.columnas_fecha_cero_dbi()`)- y el texto del motor en un atributo, para quien
# puede escribir la columna (`.fecha_cero_a_texto_dbi()`).
.armar_fechas_marcadas_dbi <- function(datos) {
  datos <- .armar_enteros_minimos_dbi(datos)
  marcadas <- .CONTEXTO_MOTOR$fechas_marcadas
  if (!NROW(marcadas) || !is.data.frame(datos) || ncol(datos) < 2L) {
    return(datos)
  }
  nombres <- as.character(names(datos))
  posiciones <- match(marcadas$auxiliar, nombres)
  quitar <- integer()
  escritas <- list()
  for (k in which(!is.na(posiciones) & posiciones > 1L)) {
    p <- posiciones[[k]]
    quitar <- c(quitar, p)
    marca <- datos[[p]]
    con_marca <- !is.na(marca)
    if (!any(con_marca)) next
    x <- datos[[p - 1L]]
    if (identical(marcadas$clase[[k]], "sin_signo")) {
      # Un doble, que no da la vuelta: desde 2^53 no distingue dos enteros
      # vecinos, y cada cifra tiene su regla para eso, como con RMySQL.
      escribir <- if (isTRUE(marcadas$comparar[[k]])) as.character else as.numeric
      valores <- escribir(x)
      valores[con_marca] <- escribir(marca[con_marca])
      datos[[p - 1L]] <- valores
      next
    }
    if (!inherits(x, c("Date", "POSIXct"))) next
    if (identical(marcadas$motor[[k]], "mariadb")) {
      texto <- rep(NA_character_, length(x))
      texto[con_marca] <- as.character(marca[con_marca])
      escritas[[nombres[[p - 1L]]]] <- texto
      segundos <- rep(.SEGUNDO_ANO_UNO_DBI - 86400, sum(con_marca))
    } else {
      segundos <- as.numeric(marca[con_marca])
      if (isTRUE(marcadas$sin_zona[[k]])) {
        segundos <- .segundos_en_huso_dbi(segundos, x)
      }
    }
    valores <- as.numeric(unclass(x))
    valores[con_marca] <- if (inherits(x, "Date")) {
      floor(segundos / 86400)
    } else segundos
    attributes(valores) <- attributes(x)
    datos[[p - 1L]] <- valores
  }
  if (!length(quitar)) return(datos)
  tipos <- attr(datos, "lupa_tipos_odbc", exact = TRUE)
  if (length(tipos) == length(nombres)) tipos <- tipos[-quitar]
  datos <- datos[-quitar]
  if (!is.null(tipos)) attr(datos, "lupa_tipos_odbc") <- tipos
  if (length(escritas)) attr(datos, "lupa_fechas_escritas") <- escritas
  datos
}

# Los segundos de un instante sin zona como los entrega el controlador: RPostgres
# lee la hora escrita en el huso de `timezone_out`, que es el de la columna ya
# leida. El desfase de un ano que R no sabe leer es el del mismo dia de un ano
# del ciclo de 400 -el calendario se repite- que si lee; antes de Cristo, el del
# ano 1, la hora local de antes de los husos.
.segundos_en_huso_dbi <- function(segundos, x) {
  huso <- attr(x, "tzone", exact = TRUE)
  finitos <- is.finite(segundos)
  if (!inherits(x, "POSIXct") || !any(finitos) || !length(huso) ||
      huso[[1L]] %in% c("", "UTC", "GMT", "Etc/UTC", "Etc/GMT")) {
    return(segundos)
  }
  ciclo <- 146097 * 86400
  s <- segundos[finitos]
  referencia <- ifelse(
    s >= 253402300800, s - ciclo * (1 + (s - 253402300800) %/% ciclo),
    pmax(s, .SEGUNDO_ANO_UNO_DBI + 86400)
  )
  escrita <- format(
    as.POSIXct(referencia, origin = "1970-01-01", tz = "UTC"),
    "%Y-%m-%d %H:%M:%S"
  )
  local <- as.numeric(as.POSIXct(
    .strptime_utc(escrita, "%Y-%m-%d %H:%M:%S")
  ))
  en_huso <- as.numeric(as.POSIXct(
    .strptime_utc(escrita, "%Y-%m-%d %H:%M:%S", tz = huso[[1L]])
  ))
  desfase <- en_huso - local
  desfase[is.na(desfase)] <- 0
  segundos[finitos] <- s + desfase
  segundos
}

# Si la celda `x` no es una fecha del calendario, para el motor: un infinito de
# DuckDB, una fecha cero o incompleta de MariaDB. `NULL` en los demas motores.
.condicion_fecha_ilegible_dbi <- function(x, motor) {
  switch(
    motor %||% "",
    duckdb = paste0("NOT isfinite(", x, ")"),
    mariadb = .condicion_fecha_incompleta_dbi(x),
    NULL
  )
}

# Una columna de fecha sin esas celdas, para contar en el motor lo que
# `perfilar()` cuenta en memoria: alli un infinito no es una fecha -no entra en
# el minimo ni en el maximo, no es futura-, una fecha incompleta tampoco, y el
# fin infinito de un periodo es un fin abierto.
.fecha_legible_sql_dbi <- function(x, motor) {
  ilegible <- .condicion_fecha_ilegible_dbi(x, motor)
  if (is.null(ilegible)) return(x)
  paste0("(CASE WHEN ", ilegible, " THEN NULL ELSE ", x, " END)")
}

# Los segundos desde 1970 de una fecha con sus infinitos. `epoca` es la
# expresion que los calcula: `epoch()` de DuckDB da nulo para un infinito, y
# `EXTRACT(EPOCH)` de PostgreSQL daba 0 antes de la 9.6.
.epoca_con_infinitos_dbi <- function(epoca, x, motor, version = NA_real_) {
  tipo <- if (identical(motor, "duckdb")) "DOUBLE" else if (
    identical(motor, "postgresql") && .admite_infinity_postgresql_dbi(version) &&
      !(length(version) == 1L && !is.na(version) && version >= 90600)
  ) "DOUBLE PRECISION" else return(epoca)
  paste0(
    "(CASE WHEN ", x, " = 'infinity' THEN CAST('Infinity' AS ", tipo,
    ") WHEN ", x, " = '-infinity' THEN CAST('-Infinity' AS ", tipo,
    ") ELSE ", epoca, " END)"
  )
}
