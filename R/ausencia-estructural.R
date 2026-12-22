# Una senal que sugiere declarar el universo, sin adivinarlo.
#
# `aplicabilidad` y `columnas_opcionales` resuelven el vacio por diseno, y
# funcionan. Pero exigen que el usuario los use: quien perfila una tabla con
# columnas condicionadas sin declarar nada recibe exactamente el mismo informe
# enganoso que antes -dos columnas al 50 % de ausencia informadas como error-.
# La vineta lo documenta, y eso no es lo mismo que ponerlo delante de quien lo
# necesita.
#
# La deteccion automatica del modelo esta descartada: el paquete no adivina si
# una tabla es entidad-atributo-valor ni reescribe el universo por su cuenta.
# Lo que si puede hacer es medir la evidencia y ofrecerla. Cuando la presencia
# de una columna esta determinada por el valor de otra, o cuando dos columnas se
# reparten las filas sin pisarse, eso es un hecho medible sobre los datos, no
# una interpretacion. Se informa con severidad `ok`, se dice que es una
# sospecha, y se entrega la linea exacta que habria que escribir. Quien decide
# sigue siendo el usuario.

# Cuantas filas hacen falta para que el patron signifique algo. Con menos, dos
# columnas se reparten las filas por casualidad con demasiada frecuencia.
.min_filas_ausencia_estructural <- 30L
# Columnas candidatas que se comparan de a pares. El tope existe porque el costo
# es cuadratico; cuando recorta, se declara.
.max_columnas_ausencia_estructural <- 40L
# Maximo de niveles para que una columna sirva de determinante. Por encima deja
# de ser un discriminador y pasa a ser un identificador.
.max_niveles_determinante <- 20L
# Cuanto puede pisarse un grupo de columnas excluyentes y seguir siendo un
# reparto. No es cero porque un dato real tiene ruido, y el solapamiento
# medido viaja en la evidencia.
.max_solapamiento_ausencia <- 0.01
# Cuanto de la tabla tiene que cubrir el grupo para que el reparto sea un
# reparto y no dos columnas flojas que casualmente no se pisan.
.min_cobertura_ausencia <- 0.95
# Cuan bien tiene que predecir el determinante. Por debajo de esto la relacion
# existe pero no es una regla, y ofrecer una formula seria afirmar de mas.
.min_determinacion_ausencia <- 0.99
# Cuanta ausencia tiene que haber para que valga la pena explicarla. Una columna
# con tres celdas vacias no necesita que le declaren un universo, y ajustar una
# regla a tres filas produce reglas que no significan nada.
.min_ausentes_ausencia <- 10L
.min_prop_ausencia_ausencia <- 0.05
# Un nivel del determinante con dos filas no es una regla: es una anecdota. Y
# una particion donde un lado ocupa el 0,5 % tampoco parte nada.
.min_filas_nivel_determinante <- 5L
# Cuantas columnas se prueban como determinantes. Igual que el tope de
# candidatas, existe porque el examen es de a pares, y cuando recorta se dice.
.max_determinantes_ausencia <- 30L
# Cuantos cortes se prueban al buscar un umbral. Con mas, el costo crece sin que
# la regla mejore: un corte cada medio por ciento de la columna ya la encuentra.
.max_cortes_umbral <- 200L
.min_prop_lado_determinante <- 0.02

# La ausencia que cuenta aca es la total -vacio y disfrazado-, porque una
# columna que no corresponde se llena tanto con `NA` como con cadena vacia o
# con "no corresponde", y las tres significan lo mismo para este patron.
#
# Y es la MISMA ausencia que cuenta el perfil: `is.na()`, tambien sobre una
# lista -el `NA` suelto, y el `NULL` solo donde la clase lo declara ausente,
# como `blob`-. Un `NULL` o un `integer(0)` en una lista sin clase no es un
# faltante para el perfil (decision escrita en `.posiciones_presentes()`, en
# `R/geometrias.R`). Aca la lista tenia su propia regla -largo cero o `NULL`
# era ausencia- y el objeto se contradecia: una lista
# con `integer(0)` en diez de treinta filas publicaba `n_faltantes = 0` y un
# `posible_ausencia_estructural` que "explicaba 10 de las 10 ausencias"; y
# seguir su sugerencia al pie de la letra fabricaba un
# `valor_fuera_de_aplicabilidad` sospechoso sobre las mismas diez celdas.
.mascara_ausencia_columna <- function(x, disfrazados, n) {
  if (is.data.frame(x) || .es_columna_compuesta(x)) return(NULL)
  ausente <- is.na(x)
  if (length(ausente) != n) return(NULL)
  mascara <- disfrazados$mascara
  if (!is.null(mascara) && length(mascara) == n) ausente <- ausente | mascara
  ausente
}

# Tres numeros que separan mascaras distintas sin construir una clave del largo
# de la tabla. Las colisiones se resuelven comparando, asi que la huella puede
# ser barata sin costar exactitud.
.huella_mascara <- function(m) {
  idx <- which(m)
  # `idx * idx` desbordaba el entero a partir de la fila 46.341, y el desborde
  # no se notaba por su aviso sino por lo que hacia: el tercer numero salia `NA`
  # y la huella quedaba con dos, o sea mas debil justo en las tablas grandes,
  # que es donde comparar cuesta. Medido, dos mascaras distintas de una tabla de
  # 60.000 filas daban las dos `2-105000-NA`.
  #
  # Se reduce antes de multiplicar, que es la misma cuenta -`(a*a) mod p` es
  # `((a mod p) * (a mod p)) mod p`- pero sin salirse del rango: el resto es
  # menor que 1.000.003, asi que su cuadrado entra holgado en un doble exacto.
  restos <- as.numeric(idx %% 1000003L)
  paste(
    length(idx),
    sum(restos),
    sum((restos * restos) %% 1000003),
    sep = "-"
  )
}

# El corte es codigo para pegar, no prosa: tiene que ser exacto, ejecutable y no
# depender de la sesion que lo escribio ni de la que lo pega.
.texto_corte_umbral <- function(ajuste) {
  clase <- ajuste$clase_umbral
  if (!is.null(clase) && clase %in% c("Date", "POSIXct", "POSIXt") &&
      !is.na(ajuste$etiqueta_corte)) {
    etiqueta <- .comillas_sin_locale(ajuste$etiqueta_corte, quote = "\"")
    if (identical(clase, "Date")) return(paste0("as.Date(", etiqueta, ")"))
    # Un instante sin zona se lee en la zona de la sesion que lo pega. Medido:
    # `as.POSIXct("2024-03-01")` sobre marcas en UTC ubicaba bien todas las
    # filas con la sesion en UTC y dejaba seis presentes fuera del universo en
    # America/Montevideo. La etiqueta se escribe en la zona del dato -o en UTC si
    # el dato no declara ninguna- y esa zona viaja en la llamada.
    zona <- ajuste$zona_corte
    if (is.null(zona) || is.na(zona) || !nzchar(zona)) zona <- "UTC"
    return(paste0(
      "as.POSIXct(", etiqueta, ", tz = ", .comillas_sin_locale(zona, quote = "\""), ")"
    ))
  }
  # La misma escritura que la etiqueta de un grupo, por la misma razon: tiene que
  # volver al valor del que salio. Fija `OutDec` y `scipen` -con `OutDec = ","`
  # la sugerencia decia `ingreso >= 30122,33`, que no es codigo R- y agrega
  # cifras hasta que el texto vuelve al doble exacto, que las 15 de `format()`
  # no garantizan.
  # `LC_NUMERIC` -la otra perilla- la cubre la misma escritura
  # (`.marca_decimal_c()`): el arreglo que vivia aca con `Sys.localeconv()` paso
  # a `utils.R`, donde escribe para todos los numeros que tienen que volver.
  .etiqueta_numero_reversible(ajuste$corte)
}

.texto_valores_nivel <- function(valores) {
  # Un nivel con comillas o barras daba una sugerencia que no es codigo de R
  # valido, y ademas la proteccion de datos personales reconoce lo citado en la
  # prosa por esas comillas. Se escapan en bytes -el nivel puede no ser UTF-8
  # valido- y se repone la marca, que `useBytes` borra al reemplazar: lo agregado
  # son barras ASCII y no cambia la codificacion.
  marcas <- Encoding(valores)
  valores <- gsub("([\"\\\\])", "\\\\\\1", valores, useBytes = TRUE)
  Encoding(valores) <- marcas
  entrecomillados <- paste0("\"", valores, "\"")
  if (length(valores) == 1L) return(entrecomillados)
  paste0("c(", paste(entrecomillados, collapse = ", "), ")")
}

# Un umbral tambien es una regla, y es la mas frecuente. `edad >= 65` decide si
# hay jubilacion; `fecha_alta >= X` decide si hay un campo que se empezo a pedir
# ese dia; un ingreso por encima de un corte decide si hay un tramo declarado.
# El camino por niveles no la ve: una edad tiene sesenta y tres valores
# distintos y queda descartada como determinante porque parece identificador.
#
# El corte se busca sobre el vector ordenado una sola vez, con sumas
# acumuladas, asi que cada par cuesta O(n) y no O(n log n): el orden se prepara
# junto con el determinante y se reutiliza para todas las columnas candidatas.
.determinacion_umbral <- function(presente, det) {
  orden <- det$orden
  if (is.null(orden)) return(NULL)
  presente_ordenado <- presente[det$usable][orden]
  n <- length(presente_ordenado)
  if (n < .min_filas_ausencia_estructural) return(NULL)
  acumulado <- cumsum(presente_ordenado)
  total_presentes <- acumulado[[n]]
  # Cortes posibles: solo donde el valor cambia, porque partir dentro de un
  # empate produciria una regla que no se puede escribir.
  cortes <- det$cortes
  if (!length(cortes)) return(NULL)
  # Debajo del corte hay `i` filas con `acumulado[i]` presentes; encima hay
  # `n - i` con `total_presentes - acumulado[i]`.
  aciertos_en <- function(posiciones, mayor) {
    presentes_abajo <- acumulado[posiciones]
    if (mayor) {
      (posiciones - presentes_abajo) + (total_presentes - presentes_abajo)
    } else {
      presentes_abajo + ((n - posiciones) - (total_presentes - presentes_abajo))
    }
  }
  # **El corte muestreado se refina al limite exacto.** Con mas de 200 cambios
  # de valor se prueba uno cada medio por ciento, y el corte publicado era el
  # valor siguiente al corte muestreado: sobre un ingreso continuo con la regla
  # exacta `>= 50000` -ausente mas alto 49.989,31, presente mas bajo 50.001,97-
  # se sugeria `>= 49849.27`, que cumple 0,9988, y pegada tal cual dejaba seis
  # faltantes dentro del universo. La sugerencia promete "la linea exacta". El
  # muestreo sigue eligiendo la zona, y despues se prueban TODOS los cambios
  # entre los dos cortes muestreados vecinos: el costo es de un tramo, no de la
  # columna. Los cambios del tramo se recalculan sobre los valores ordenados en
  # vez de guardarlos, que costaria un vector del largo de la tabla por cada
  # determinante.
  mejor_en <- function(mayor) {
    aciertos <- aciertos_en(cortes, mayor)
    j <- which.max(aciertos)
    if (!isTRUE(det$cortes_muestreados)) {
      return(list(aciertos = aciertos[[j]], indice = cortes[[j]]))
    }
    tramo <- seq.int(cortes[[max(1L, j - 1L)]],
                     cortes[[min(length(cortes), j + 1L)]])
    ordenados <- det$valores_ordenados
    vecinos <- tramo[ordenados[tramo] != ordenados[tramo + 1L]]
    aciertos_vecinos <- aciertos_en(vecinos, mayor)
    k <- which.max(aciertos_vecinos)
    list(aciertos = aciertos_vecinos[[k]], indice = vecinos[[k]])
  }
  mayor <- mejor_en(TRUE)
  menor <- mejor_en(FALSE)
  if (mayor$aciertos >= menor$aciertos) {
    aciertos <- mayor$aciertos
    indice <- mayor$indice
    sentido <- ">="
    # Las ausentes que la regla explica son las que quedan del lado donde la
    # columna no corresponde: debajo del corte.
    explicados <- indice - acumulado[[indice]]
  } else {
    aciertos <- menor$aciertos
    indice <- menor$indice
    sentido <- "<"
    explicados <- (n - indice) - (total_presentes - acumulado[[indice]])
  }
  cumplimiento <- aciertos / n
  if (cumplimiento < .min_determinacion_ausencia) return(NULL)
  lado_menor <- min(indice, n - indice)
  if (lado_menor < n * .min_prop_lado_determinante) return(NULL)
  list(
    cumplimiento = cumplimiento,
    n_usables = det$n_usables,
    n_niveles = det$n_niveles,
    corte = det$valores_ordenados[[indice + 1L]],
    clase_umbral = det$clase_umbral,
    zona_corte = det$zona_umbral,
    etiqueta_corte = if (!is.null(det$etiquetas_ordenadas)) {
      det$etiquetas_ordenadas[[indice + 1L]]
    } else NA_character_,
    sentido = sentido,
    n_indeterminados = det$n_indeterminados,
    n_ausentes_explicados = as.integer(explicados),
    # Donde cae el corte en el vector ordenado: es lo que separa el lado donde
    # la columna no corresponde, y con eso se nombran las filas que
    # `n_ausentes_explicados` cuenta. Ver `.filas_ausencia_explicada()`.
    posicion_corte = indice
  )
}

# Un determinante se prepara una sola vez y se contrasta contra todas las
# columnas candidatas. Construir el factor dentro del par lo reconstruye una vez
# por comparacion, y con doscientas columnas eso es la diferencia entre un
# segundo y cuarenta.
.preparar_determinante <- function(x, nombre, n) {
  if (is.data.frame(x) || .es_columna_compuesta(x) || is.list(x)) return(NULL)
  if (length(x) != n) return(NULL)
  usable <- !is.na(x)
  n_usables <- sum(usable)
  if (n_usables < .min_filas_ausencia_estructural) return(NULL)
  # El camino por umbral sirve para lo ordenable, y no le importa cuantos
  # niveles haya: `edad >= 65` es una regla aunque la edad tenga sesenta y tres
  # valores. Se prepara aparte, y el de niveles sigue su propio camino.
  ordenable <- (is.numeric(x) || inherits(x, c("Date", "POSIXt"))) &&
    !is.object(x) || inherits(x, c("Date", "POSIXt"))
  umbral <- NULL
  if (isTRUE(ordenable)) {
    valores <- suppressWarnings(as.numeric(x[usable]))
    if (!anyNA(valores) && length(unique(valores)) >= 2L) {
      orden <- .orden_por_bytes(valores)
      ordenados <- valores[orden]
      cambios <- which(ordenados[-length(ordenados)] != ordenados[-1L])
      muestreados <- length(cambios) > .max_cortes_umbral
      if (muestreados) {
        cambios <- cambios[unique(round(seq(
          1, length(cambios), length.out = .max_cortes_umbral
        )))]
      }
      # La clase viaja con el corte: `as.numeric()` sobre una fecha da los dias
      # desde 1970, y una sugerencia que diga `>= 18628` no se puede pegar.
      # La zona tambien: ver `.texto_corte_umbral()`.
      zona <- NA_character_
      etiquetable <- x[usable]
      if (inherits(x, "POSIXct")) {
        zona <- attr(x, "tzone", exact = TRUE)
        zona <- if (length(zona) && !is.na(zona[[1L]]) && nzchar(zona[[1L]])) {
          zona[[1L]]
        } else "UTC"
        attr(etiquetable, "tzone") <- zona
      }
      umbral <- list(
        orden = orden, valores_ordenados = ordenados, cortes = cambios,
        cortes_muestreados = muestreados,
        clase_umbral = class(x)[[1L]], zona_umbral = zona,
        etiquetas_ordenadas = as.character(etiquetable)[orden]
      )
    }
  }
  # Un vistazo barato antes de construir el factor: si los primeros valores ya
  # traen mas niveles de los admitidos, no hace falta mirar el resto.
  asomo_crudo <- x[usable][seq_len(min(n_usables, 5000L))]
  asomo <- if (is.character(asomo_crudo) || is.factor(asomo_crudo)) {
    unique(.nombres_para_operar(as.character(asomo_crudo)))
  } else unique(asomo_crudo)
  if (length(asomo) > .max_niveles_determinante) {
    if (is.null(umbral)) return(NULL)
    return(c(list(
      nombre = nombre, usable = usable, n_usables = n_usables,
      codigos = integer(), etiquetas = character(), n_niveles = NA_integer_,
      n_por_nivel = integer(), n_indeterminados = n - n_usables,
      solo_umbral = TRUE
    ), umbral))
  }
  niveles <- .factor_por_bytes(.nombres_para_operar(as.character(x[usable])))
  if (nlevels(niveles) < 2L || nlevels(niveles) > .max_niveles_determinante) {
    return(NULL)
  }
  n_por_nivel <- tabulate(as.integer(niveles), nlevels(niveles))
  if (min(n_por_nivel) < .min_filas_nivel_determinante) {
    if (is.null(umbral)) return(NULL)
    return(c(list(
      nombre = nombre, usable = usable, n_usables = n_usables,
      codigos = integer(), etiquetas = character(), n_niveles = NA_integer_,
      n_por_nivel = integer(), n_indeterminados = n - n_usables,
      solo_umbral = TRUE
    ), umbral))
  }
  c(list(
    nombre = nombre, usable = usable, n_usables = n_usables,
    codigos = as.integer(niveles), etiquetas = levels(niveles),
    n_niveles = nlevels(niveles), n_por_nivel = n_por_nivel,
    n_indeterminados = n - n_usables, solo_umbral = FALSE
  ), if (is.null(umbral)) list() else umbral)
}

# Mide si el valor del determinante decide la presencia de la columna. No
# alcanza con que el cumplimiento sea alto: hace falta que el determinante
# **parta** -que haya niveles donde la columna esta y niveles donde no-, porque
# si no, una columna sin ausencias da cumplimiento 1 contra cualquier cosa.
.determinacion_ausencia <- function(presente, det) {
  if (isTRUE(det$solo_umbral)) return(NULL)
  presentes_por_nivel <- tabulate(
    det$codigos[presente[det$usable]], det$n_niveles
  )
  aciertos <- sum(pmax(presentes_por_nivel,
                       det$n_por_nivel - presentes_por_nivel))
  cumplimiento <- aciertos / det$n_usables
  if (cumplimiento < .min_determinacion_ausencia) return(NULL)
  aplica <- presentes_por_nivel * 2L > det$n_por_nivel
  # Sin niveles de los dos lados no hay regla: hay una columna que siempre esta
  # o que nunca esta, que es otro diagnostico.
  if (!any(aplica) || all(aplica)) return(NULL)
  lado_menor <- min(sum(det$n_por_nivel[aplica]),
                    sum(det$n_por_nivel[!aplica]))
  if (lado_menor < det$n_usables * .min_prop_lado_determinante) return(NULL)
  list(
    cumplimiento = cumplimiento,
    n_usables = det$n_usables,
    n_niveles = det$n_niveles,
    niveles_aplica = det$etiquetas[aplica],
    n_indeterminados = det$n_indeterminados,
    # Las ausentes que caen en los niveles donde la columna no corresponde.
    n_ausentes_explicados = as.integer(sum(
      (det$n_por_nivel - presentes_por_nivel)[!aplica]
    )),
    # Los mismos niveles, por codigo: con ellos se nombran esas filas. Ver
    # `.filas_ausencia_explicada()`.
    por_nivel_aplica = aplica
  )
}

# Las filas que cuenta `n_ausentes_explicados`: las ausentes que caen donde la
# regla dice que la columna no corresponde. Salen de las mismas cantidades con
# que se contaron -los codigos de nivel, o la posicion del corte en el vector
# ordenado- y no de la regla publicada: reconstruirlas desde la etiqueta del
# corte o desde los nombres de los niveles seria contar por segunda vez, con
# otra escritura del mismo valor.
#
# Las ausencias que la regla NO explica -las que caen donde la columna si
# corresponde- no van: el hallazgo no las cuenta. Se llega a ellas declarando
# la regla, que deja un `faltantes` con esas filas.
.filas_ausencia_explicada <- function(presente, det, ajuste) {
  usables <- which(det$usable)
  if (is.null(ajuste$posicion_corte)) {
    no_corresponde <- !ajuste$por_nivel_aplica[det$codigos]
  } else {
    # Debajo del corte estan las primeras `posicion_corte` filas del vector
    # ordenado. Con `>=` la columna no corresponde ahi; con `<`, en el resto.
    debajo <- logical(length(usables))
    debajo[det$orden[seq_len(ajuste$posicion_corte)]] <- TRUE
    no_corresponde <- if (identical(ajuste$sentido, ">=")) debajo else !debajo
  }
  usables[no_corresponde & !presente[usables]]
}

# La traza de un hallazgo de ausencia, armada por quien lo conto. Sin tope: lo
# aplica `.trazabilidad_hallazgo()` al publicar, que ademas pone las claves.
# `columnas` viaja en la traza cuando el hallazgo es de varias columnas: el
# campo `columna` no alcanza para separar nombres que llevan comas.
.con_filas_de_ausencia <- function(hallazgo, filas, columnas = NULL) {
  traza <- .trazabilidad_indices(filas, "completo", limite = Inf)
  if (!is.null(columnas)) traza$columnas <- as.character(columnas)
  hallazgo$trazabilidad <- I(list(traza))
  hallazgo
}

# Una regla de presencia en sus tres escrituras: la formula para
# `aplicabilidad`, la condicion en prosa y lo que mide la prediccion. Las
# comparten la ausencia de una columna (`posible_ausencia_estructural`) y la de
# un bloque de columnas (`faltantes_conjuntos`): escritas dos veces, la misma
# regla podria publicarse de dos maneras.
.formula_ausencia_determinada <- function(ajuste, determinante_texto) {
  if (!is.null(ajuste$corte)) {
    paste0("~ ", determinante_texto, " ", ajuste$sentido, " ",
           .texto_corte_umbral(ajuste))
  } else {
    paste0(
      "~ ", determinante_texto,
      if (length(ajuste$niveles_aplica) == 1L) " == " else " %in% ",
      .texto_valores_nivel(ajuste$niveles_aplica)
    )
  }
}

.criterio_ausencia_determinada <- function(ajuste, determinante_texto) {
  paste0(
    determinante_texto,
    if (!is.null(ajuste$corte)) {
      paste0(" ", ajuste$sentido, " ", .texto_corte_umbral(ajuste))
    } else if (length(ajuste$niveles_aplica) == 1L) {
      paste0(" es ", .texto_valores_nivel(ajuste$niveles_aplica))
    } else {
      paste0(" est\u00e1 en ", .texto_valores_nivel(ajuste$niveles_aplica))
    }
  )
}

.medida_ausencia_determinada <- function(ajuste) {
  paste0(
    .formatear_decimal_publicado(100 * ajuste$cumplimiento, 1L),
    " % de ",
    ajuste$n_usables, if (ajuste$n_usables == 1L) " fila" else " filas",
    if (!is.null(ajuste$corte)) {
      ", por un umbral"
    } else {
      paste0(", con ", ajuste$n_niveles,
             if (ajuste$n_niveles == 1L) " valor distinto" else " valores distintos")
    },
    if (ajuste$n_indeterminados > 0L) {
      paste0(" y ", ajuste$n_indeterminados,
             if (ajuste$n_indeterminados == 1L) " fila" else " filas",
             " donde el determinante falta")
    } else {
      ""
    }
  )
}

.hallazgo_ausencia_determinada <- function(columna, determinante, ajuste,
                                           n_ausentes,
                                           columna_texto = columna,
                                           determinante_texto = determinante) {
  formula <- .formula_ausencia_determinada(ajuste, determinante_texto)
  # `n_afectados` cuenta las ausencias que la regla explica: las que caen donde
  # la columna no corresponde. Era `round(cumplimiento * n_ausentes)`, que mezcla
  # el acierto sobre TODAS las filas con un conteo de ausentes y no es ningun
  # conteo verificable: con nueve ausencias al azar dentro del universo daba 108
  # donde la regla explica 100, y con el determinante faltante en 200 filas
  # vacias daba 300 donde explica 100. Las filas con el determinante faltante no
  # cuentan como explicadas, igual que `aplicabilidad` no las cuenta ni como
  # aplicables ni como no aplicables.
  explicados <- ajuste$n_ausentes_explicados
  .nuevo_hallazgo(
    columna, "posible_ausencia_estructural", "ok",
    paste0(
      "La ausencia de esta columna parece por dise\u00f1o y no por error: qu\u00e9 ",
      "filas la tienen queda decidido por el valor de otra columna. Es una ",
      "sospecha medida, no una conclusi\u00f3n; `lupa` no cambia el universo por ",
      "su cuenta."
    ),
    paste0(
      "`", determinante_texto, "` predice la presencia de `", columna_texto,
      "` en ", .medida_ausencia_determinada(ajuste),
      ". La regla explica ", explicados,
      if (n_ausentes == 1L) " ausencia de la columna" else
        paste0(" de las ", n_ausentes, " ausencias de la columna"),
      ". La columna corresponde cuando ",
      .criterio_ausencia_determinada(ajuste, determinante_texto), "."
    ),
    paste0(
      "Si es as\u00ed, declararlo y volver a perfilar: ",
      "`perfilar(datos, aplicabilidad = list(", columna_texto, " = ", formula,
      "))`. Con la regla declarada, la ausencia fuera de ese universo deja de ",
      "contarse como defecto y el alcance queda escrito en ",
      "`cobertura_diagnosticos`."
    ),
    n_ausentes, explicados, "fila"
  )
}

.hallazgo_ausencia_excluyente <- function(columna, grupo, solapamiento,
                                          cobertura, n, n_ausentes,
                                          columna_texto = columna,
                                          grupo_texto = grupo) {
  otras_texto <- grupo_texto[
    !(.nombres_para_operar(grupo) %in% .nombres_para_operar(columna))
  ]
  .nuevo_hallazgo(
    columna, "posible_ausencia_estructural", "ok",
    paste0(
      "La ausencia de esta columna parece por dise\u00f1o y no por error: se ",
      "reparte las filas con otras columnas sin pisarse, que es la forma de ",
      "una tabla con atributos excluyentes. Es una sospecha medida, no una ",
      "conclusi\u00f3n."
    ),
    paste0(
      "`", columna_texto, "` no coincide con ",
      paste0("`", otras_texto, "`", collapse = ", "),
      if (length(grupo) == 1L) ": la columna cubre " else
        paste0(": las ", length(grupo),
               if (length(grupo) == 1L) " columna cubre " else " columnas cubren "),
      .formatear_decimal_publicado(100 * cobertura, 1L),
      if (n == 1L) " % de la fila y se pisa en " else
        " % de las filas y se pisan en ",
      solapamiento, if (solapamiento == 1L) " fila." else " filas."
    ),
    paste0(
      "Si hay una columna que dice cu\u00e1l de las ", length(grupo),
      " corresponde en cada fila, declararla con `aplicabilidad`; si la ",
      "ausencia es por dise\u00f1o y no depende de ninguna otra columna, ",
      "`columnas_opcionales = c(",
      paste0("\"", grupo_texto, "\"", collapse = ", "), ")`."
    ),
    n_ausentes, n_ausentes, "fila"
  )
}

# Las filas que cuenta `regla_silencia_ausencia` salen de la misma mascara que
# su conteo, que no es la misma en los dos origenes. En una columna opcional son
# las de fuera del universo, y un faltante disfrazado NO es una de ellas: ahi el
# universo son las celdas con valor, y `s/d` es un valor. Medido: con 150 `NA` y
# 10 `s/d` el aviso cuenta 150, y la ausencia del perfil -`NA` o disfrazado-
# daria 160. Con `aplicabilidad` son las ausentes de dentro del universo, las
# mismas del `faltantes` que sale al lado.
.filas_regla_silenciosa <- function(origen, x, resultado) {
  aplicable <- resultado$aplicable
  if (!is.logical(aplicable)) return(NULL)
  # Las filas indeterminadas de una regla tambien estan fuera de `aplicable`.
  if (identical(origen, "columnas_opcionales")) return(which(!aplicable))
  ausente <- .mascara_ausencia_columna(
    x, resultado$faltantes_disfrazados, length(aplicable)
  )
  if (is.null(ausente)) return(NULL)
  which(ausente & aplicable)
}

# Un aviso, no un defecto: la regla declarada esta haciendo su trabajo, y por
# eso mismo el perfil sale limpio. Quien no lea `cobertura_diagnosticos` no se
# entera de que una columna casi vacia dejo de contar. El aviso lo pone en la
# misma tabla que todo lo demas.
.hallazgos_regla_silenciosa <- function(nombres, resultados, reglas, umbral,
                                        datos = NULL) {
  if (!nrow(reglas)) return(list())
  salida <- list()
  for (k in seq_len(nrow(reglas))) {
    i <- .indice_nombre(reglas$columna[[k]], nombres)
    if (is.na(i)) next
    fila <- resultados[[i]]$fila
    origen <- reglas$origen[[k]]
    # Una columna declarada opcional tiene, por construccion, cero ausencias
    # dentro de su universo: el universo son las celdas con valor. Medir ahi
    # daria siempre cero y el aviso no existiria nunca. Lo que interesa es
    # cuanto de la columna quedo fuera.
    if (identical(origen, "columnas_opcionales")) {
      n_ausentes <- reglas$n_no_aplica[[k]] + reglas$n_indeterminados[[k]]
      n_aplicables <- n_ausentes + reglas$n_aplicables[[k]]
    } else {
      n_ausentes <- fila$n_faltantes_totales[[1L]]
      n_aplicables <- fila$n_aplicables[[1L]]
    }
    proporcion <- if (n_aplicables > 0L) n_ausentes / n_aplicables else NA_real_
    if (!isTRUE(is.finite(proporcion)) || proporcion < umbral) next
    filas <- if (is.null(datos)) NULL else {
      .filas_regla_silenciosa(origen, datos[[i]], resultados[[i]])
    }
    aviso <- .nuevo_hallazgo(
      reglas$columna[[k]], "regla_silencia_ausencia", "ok",
      paste0(
        "La declaraci\u00f3n del universo evit\u00f3 que esta columna apareciera como ",
        "incompleta, y dentro del universo declarado sigue faltando la mayor ",
        "parte. Puede estar bien; el aviso existe para que la decisi\u00f3n sea ",
        "expl\u00edcita y no un efecto de la declaraci\u00f3n."
      ),
      paste0(
        if (n_ausentes == 1L) "Falta " else "Faltan ", n_ausentes,
        if (n_aplicables == 1L) " de 1 " else paste0(" de ", n_aplicables, " "),
        if (identical(origen, "columnas_opcionales")) {
          if (n_aplicables == 1L) "celda de la columna (" else
            "celdas de la columna ("
        } else {
          if (n_aplicables == 1L) "celda del universo declarado (" else
            "celdas del universo declarado ("
        },
      .formatear_decimal_publicado(100 * proporcion, 1L),
      " %), y la columna se declar\u00f3 con `",
        origen, "`: ", reglas$regla[[k]], "."
      ),
      if (identical(origen, "columnas_opcionales")) {
        paste0(
          "Comprobar que la ausencia sea realmente esperada. Si la columna ",
          "deber\u00eda tener valor en algunas filas, `aplicabilidad` permite ",
          "decir en cu\u00e1les en vez de eximirla entera."
        )
      } else {
        paste0(
          "Comprobar la regla declarada: dentro del universo que define, la ",
          "columna sigue casi vac\u00eda, as\u00ed que o la regla es m\u00e1s ancha que el ",
          "universo real o falta el dato."
        )
      },
      n_aplicables, n_ausentes, "fila"
    )
    if (!is.null(filas)) aviso <- .con_filas_de_ausencia(aviso, filas)
    salida[[length(salida) + 1L]] <- aviso
  }
  salida
}

# El mismo perfil puede informar, sobre la misma ausencia, un `faltantes` de
# severidad `error` y un `posible_ausencia_estructural` de severidad `ok`. Los
# dos son ciertos -uno cuenta celdas vacias, el otro mide que la vacancia sigue
# un patron- pero quien lee el primero sin ver el segundo se lleva un defecto
# que probablemente no lo sea.
#
# La salida NO es degradar la severidad del `faltantes`. Se considero y se
# descarto con un caso concreto: en una tabla pivoteada -meses por anios- la
# correlacion entre el mes y la columna del anio es real, y sin embargo un mes
# sin dato puede ser un hueco genuino. Degradar ahi esconderia el problema, que
# es justo lo que este paquete no hace. Ademas `posible_ausencia_estructural`
# tiene severidad `ok` porque el paquete **no sabe** que la ausencia sea
# estructural: sabe que lo parece. Bajar una severidad real apoyandose en una
# sospecha es decidir por el usuario.
#
# Lo que si corresponde es que el `faltantes` **nombre la senal**: quien lo lee
# se entera de que hay una lectura alternativa y donde encontrarla. Ver y
# decidir sigue siendo suyo.
.cruzar_faltantes_con_estructural <- function(hallazgos, senales) {
  if (!length(senales) || !nrow(hallazgos)) return(hallazgos)
  frases <- c(
    posible_ausencia_estructural = paste0(
      ". Hay adem\u00e1s un hallazgo `posible_ausencia_estructural` sobre esta ",
      "columna: parte de esta ausencia podr\u00eda ser por dise\u00f1o. La ",
      "severidad no se baja por esa sospecha; leer las dos y decidir."
    ),
    faltantes_conjuntos = paste0(
      ". Hay adem\u00e1s un hallazgo `faltantes_conjuntos`: esta columna falta ",
      "junto con otras, lo que puede ser un bloque que no se carg\u00f3 o ",
      "columnas que s\u00f3lo se completan juntas."
    ),
    ausencia_dependiente = paste0(
      ". Hay adem\u00e1s un hallazgo `ausencia_dependiente`: la proporci\u00f3n ",
      "de ausentes cambia seg\u00fan el valor de otra columna, lo que puede ser ",
      "un bloque que no se carg\u00f3 o una columna que s\u00f3lo se completa en ",
      "ciertos grupos."
    )
  )
  for (tipo in names(frases)) {
    senales_tipo <- senales[vapply(senales, function(h) {
      identical(as.character(h$tipo_hallazgo[[1L]]), tipo)
    }, logical(1L))]
    if (!length(senales_tipo)) next
    frase <- frases[[tipo]]
    if (identical(tipo, "ausencia_dependiente")) {
      es_interaccion <- any(vapply(senales_tipo, function(h) {
        traza <- h$trazabilidad[[1L]]
        is.list(traza) && identical(traza$tipo_dependencia, "interaccion")
      }, logical(1L)))
      if (es_interaccion) {
        frase <- paste0(
          ". Hay adem\u00e1s un hallazgo `ausencia_dependiente`: la proporci\u00f3n ",
          "de ausentes cambia seg\u00fan los valores de otras columnas, lo que ",
          "puede ser un bloque que no se carg\u00f3 o una columna que s\u00f3lo se ",
          "completa en ciertos grupos."
        )
      }
    }
    columnas <- unique(unlist(lapply(senales_tipo, function(h) {
      traza <- h$trazabilidad[[1L]]
      if (identical(tipo, "ausencia_dependiente") &&
          is.list(traza) && length(traza$columna_objetivo)) {
        as.character(traza$columna_objetivo)
      } else if (is.list(traza) && length(traza$columnas)) {
        as.character(traza$columnas)
      } else if (identical(tipo, "faltantes_conjuntos")) {
        .separar_nombres_columnas_historico(
          as.character(h$columna[[1L]]), sep = ","
        )
      } else {
        as.character(h$columna[[1L]])
      }
    }), use.names = FALSE))
    if (!length(columnas)) next
    objetivo <- hallazgos$tipo_hallazgo == "faltantes" &
      .nombres_para_operar(as.character(hallazgos$columna)) %in%
        .nombres_para_operar(columnas)
    if (!any(objetivo)) next
    hallazgos$evidencia[objetivo] <- paste0(
      sub("[.[:space:]]*$", "", hallazgos$evidencia[objetivo]),
      frase
    )
  }
  hallazgos
}

# Los tres diagnosticos de la ausencia se encadenan: una columna cubierta por un
# bloque de faltantes conjuntos no se examina como ausencia estructural, ni una
# explicada por esta como ausencia dependiente -ni de objetivo ni de
# determinante-. Por eso el corte de uno decide tambien lo que publican los que
# siguen, y en cualquier columna: el reparto de una que entro se puede completar
# con una que quedo afuera. Medido: dos columnas que faltan juntas, con la
# segunda fuera del tope, se publicaban como dos ausencias estructurales que
# "se resolvian" contra la misma tabla sin el tope.
.alcance_corte_ausencia <- function() {
  .alcance_corte(c("posible_ausencia_estructural", "ausencia_dependiente"))
}

# `dependencia`: el tope que corto el examen, si lo corto uno (la comparacion
# de perfiles no afirma lo que no recorrio entero).
.cobertura_ausencia_estructural <- function(columna, motivo, como,
                                            columnas = columna,
                                            dependencia = NA_character_,
                                            corte = NULL) {
  columnas <- .con_corte_cobertura(as.character(columnas), corte)
  data.frame(
    diagnostico = "posible_ausencia_estructural",
    columna = columna, motivo = motivo, como_resolverlo = como,
    dependencia = dependencia, columnas = I(list(columnas)),
    stringsAsFactors = FALSE
  )
}

# `excluidas`, las columnas que un bloque de faltantes conjuntos cubre entre las
# que se examinaron, y `excluidas_sin_tope`, las que cubre mirandolas todas: si no
# son las mismas, los candidatos de aca tampoco. Con un tope o con otras
# excluidas, se busca tambien sin ellos -reusando lo medido- y la diferencia es lo
# que la comparacion de dos perfiles no puede afirmar
# (`.diferencias_ausencia()`). Devuelve ademas `explicadas_sin_tope` -`NULL` si
# buscar entero cuesta demasiado y no se sabe- y `corte_previo`, lo que cambia por
# un tope que no es de este diagnostico.
.diagnosticar_ausencia_estructural <- function(datos, nombres, resultados,
                                               aplicabilidad_resuelta,
                                               umbral_faltantes_error,
                                               nombres_texto = NULL,
                                               marcas = NULL,
                                               excluidas = character(),
                                               excluidas_sin_tope = excluidas,
                                               medidos = NULL) {
  if (is.null(nombres_texto)) nombres_texto <- .marcar_utf8_textos(nombres)
  avisos <- .hallazgos_regla_silenciosa(
    nombres, resultados, aplicabilidad_resuelta$reglas, umbral_faltantes_error,
    datos = datos
  )
  # Los determinantes que ya preparo la busqueda de faltantes conjuntos, si los
  # trae (`medidos`): se preparan de la misma columna y de la misma manera.
  if (is.null(medidos)) medidos <- new.env(parent = emptyenv())
  buscar <- function(excluidas, tope_columnas, tope_determinantes) {
    .buscar_ausencia_estructural(
      datos, nombres, resultados, aplicabilidad_resuelta, nombres_texto, marcas,
      excluidas, tope_columnas, tope_determinantes, medidos
    )
  }
  con_topes <- buscar(excluidas, .max_columnas_ausencia_estructural,
                      .max_determinantes_ausencia)
  salida <- list(
    hallazgos = c(avisos, con_topes$hallazgos), cobertura = con_topes$cobertura,
    explicadas_sin_tope = .columnas_explicadas_ausencia(con_topes$hallazgos),
    corte_previo = list()
  )
  operativas <- function(x) unique(.nombres_para_operar(x))
  if (!nrow(con_topes$topes) &&
      setequal(operativas(excluidas), operativas(excluidas_sin_tope))) return(salida)
  objetivos <- sum(!con_topes$candidatas %in% operativas(excluidas_sin_tope))
  trabajo <- as.numeric(nrow(datos)) * (
    objetivos * (length(nombres) + objetivos) - length(medidos$ajustes)
  )
  enteros <- if (trabajo <= .TRABAJO_FUERA_DEL_TOPE) {
    buscar(excluidas_sin_tope, Inf, Inf)$hallazgos
  }
  decide <- if (is.null(enteros)) {
    list(.alcance_corte("posible_ausencia_estructural"))
  } else .diferencias_ausencia(con_topes$hallazgos, enteros)
  salida["explicadas_sin_tope"] <- list(
    if (!is.null(enteros)) .columnas_explicadas_ausencia(enteros)
  )
  if (!nrow(con_topes$topes)) {
    salida$corte_previo <- decide
    return(salida)
  }
  topes <- con_topes$topes
  topes$columnas <- I(lapply(
    topes$columnas, .con_corte_cobertura, .corte_cobertura(decide = decide)
  ))
  salida$cobertura <- rbind(salida$cobertura, topes)
  salida
}

.columnas_explicadas_ausencia <- function(hallazgos) {
  unique(unlist(lapply(hallazgos, function(h) as.character(h$columna[[1L]])),
                use.names = FALSE)) %||% character()
}

# Que cambia en los hallazgos de ausencia estructural de mirar con los topes a
# mirar todo, como una lista de `.alcance_corte()`: los que faltan, los que sobran
# y los que tienen otra severidad u otra cuenta. Cada columna tiene uno a lo sumo.
.diferencias_ausencia <- function(con_topes, enteros) {
  resumir <- function(hallazgos) {
    stats::setNames(
      vapply(hallazgos, function(h) {
        paste(as.character(h$severidad[[1L]]), h$n_afectados[[1L]], h$n_evaluados[[1L]])
      }, character(1L)),
      vapply(hallazgos, function(h) as.character(h$columna[[1L]]), character(1L))
    )
  }
  a <- resumir(con_topes)
  b <- resumir(enteros)
  clave <- function(x) .nombres_para_operar(names(x))
  en_b <- match(clave(a), clave(b))
  alcance <- function(columnas, si) {
    if (length(columnas)) {
      list(.alcance_corte("posible_ausencia_estructural", unname(columnas), si = si))
    }
  }
  c(list(),
    alcance(names(b)[!clave(b) %in% clave(a)], "falta"),
    alcance(names(a)[is.na(en_b)], "sobra"),
    alcance(names(a)[!is.na(en_b) & a != b[en_b]], "cambia"))
}

.buscar_ausencia_estructural <- function(datos, nombres, resultados,
                                         aplicabilidad_resuelta, nombres_texto,
                                         marcas, excluidas, tope_columnas,
                                         tope_determinantes, medidos) {
  # Las filas de los topes se publican con lo que el corte pudo cambiar, que sabe
  # quien llama.
  topes <- .cobertura_diagnosticos_vacia()
  cobertura <- .cobertura_diagnosticos_vacia()
  entregar <- function(hallazgos = list(), candidatas = character()) {
    list(hallazgos = hallazgos, cobertura = cobertura, topes = topes,
         candidatas = candidatas)
  }
  n <- nrow(datos)
  if (!length(nombres)) return(entregar())
  pocas_filas <- n < .min_filas_ausencia_estructural

  declaradas <- aplicabilidad_resuelta$reglas$columna
  nombres_operativos <- .nombres_para_operar(nombres)
  declaradas_operativas <- .nombres_para_operar(declaradas)
  # Una marca de `aplicar()` no es un objetivo: su vacio es de diseno
  # (`.grupo_duplicado` es `NA` en las filas sin duplicado) y "predecirla" con
  # otra columna no es una estructura del dato. Se aparta por su posicion: otra
  # columna con el mismo nombre es dato.
  excluidas_operativas <- .nombres_para_operar(excluidas)
  posicion_marca <- seq_along(nombres) %in%
    .posiciones_marcas_limpieza(marcas, nombres)
  ausentes <- vector("list", length(nombres))
  no_atomicas <- character()
  for (i in seq_along(nombres)) {
    mascara <- .mascara_ausencia_columna(
      datos[[i]], resultados[[i]]$faltantes_disfrazados, n
    )
    if (is.null(mascara)) {
      no_atomicas <- c(no_atomicas, nombres[[i]])
      next
    }
    ausentes[[i]] <- mascara
  }

  # Candidata es la que tiene algo presente y algo ausente. Una columna entera o
  # entera vacia no puede repartirse con nadie, y ya tiene su propio hallazgo.
  n_ausentes <- vapply(
    ausentes, function(m) if (is.null(m)) NA_integer_ else sum(m), integer(1L)
  )
  candidata <- !is.na(n_ausentes) & n_ausentes >= .min_ausentes_ausencia &
    n_ausentes < n & n_ausentes >= n * .min_prop_ausencia_ausencia &
    !(nombres_operativos %in% declaradas_operativas) & !posicion_marca
  candidatas <- nombres_operativos[candidata]
  indices <- which(candidata & !(nombres_operativos %in% excluidas_operativas))
  # El piso de filas se declara solo cuando habia algo que examinar. Anunciar en
  # cada tabla de diez filas que no se busco un patron que no tenia candidatos
  # llenaria la tabla de cobertura de avisos vacios, y esa tabla existe para
  # decir que se dejo de medir, no para inventariar lo que no venia al caso.
  if (pocas_filas) {
    if (length(indices)) {
      cobertura <- rbind(cobertura, .cobertura_ausencia_estructural(
        paste(nombres[indices], collapse = ", "),
        paste0(
          "No se busc\u00f3 ausencia estructural: la tabla tiene ", n,
          if (nrow(datos) == 1L) " fila y se necesita al menos " else
            " filas y se necesitan al menos ", .min_filas_ausencia_estructural,
          if (.min_filas_ausencia_estructural == 1L) " para que un reparto entre columnas signifique algo." else
            " para que un reparto entre columnas signifique algo."
        ),
        "Perfilar una tabla con m\u00e1s filas si interesa esta se\u00f1al."
      ))
    }
    return(entregar())
  }
  if (length(indices) > tope_columnas) {
    recortadas <- nombres[.fuera_del_tope(indices, tope_columnas)]
    indices <- indices[seq_len(tope_columnas)]
    topes <- rbind(topes, .cobertura_ausencia_estructural(
      paste(recortadas, collapse = ", "),
      paste0(
        "No se busc\u00f3 ausencia estructural en ", length(recortadas),
        if (length(recortadas) == 1L) " columna: el examen compara columnas de a pares y se detiene en " else
          " columnas: el examen compara columnas de a pares y se detiene en ",
        tope_columnas,
        " para que el costo no crezca al cuadrado."
      ),
      "Perfilar por subconjuntos de columnas si interesa examinarlas todas.",
      columnas = recortadas,
      dependencia = "max_columnas_ausencia_estructural"
    ))
  }
  # El reparto entre columnas necesita dos; la determinacion por otra columna
  # funciona con una sola, asi que el corte va aca y no antes.
  if (!length(indices)) return(entregar(candidatas = candidatas))
  if (length(no_atomicas) && length(indices)) {
    cobertura <- rbind(cobertura, .cobertura_ausencia_estructural(
      paste(no_atomicas, collapse = ", "),
      paste0(
        "No se busc\u00f3 ausencia estructural en ", length(no_atomicas),
        if (length(no_atomicas) == 1L) " columna que no es vector at\u00f3mico: el patr\u00f3n se mide sobre " else
          " columnas que no son vectores at\u00f3micos: el patr\u00f3n se mide sobre ",
        "presencia y ausencia celda a celda."
      ),
      "No corresponde resolverlo; queda declarado."
    ))
  }

  presentes <- lapply(indices, function(i) !ausentes[[i]])
  names(presentes) <- nombres[indices]

  # Primero la determinacion, que es la senal accionable: entrega la formula.
  determinantes <- list()
  for (j in seq_along(nombres)) {
    if (length(determinantes) >= tope_determinantes) {
      topes <- rbind(topes, .cobertura_ausencia_estructural(
        NA_character_,
        paste0(
          "Se examinaron ", tope_determinantes,
          if (tope_determinantes == 1L) " columna como posible determinante de la ausencia y el resto no " else
            " columnas como posibles determinantes de la ausencia y el resto no ",
          "se prob\u00f3: el examen es de a pares y el tope acota el costo."
        ),
        "Perfilar por subconjuntos de columnas si interesa probarlas todas.",
        columnas = character(),
        dependencia = "max_determinantes_ausencia"
      ))
      break
    }
    preparado <- .medir_una_vez(medidos, "determinantes", j, {
      .preparar_determinante(datos[[j]], nombres[[j]], n)
    })
    if (!is.null(preparado)) {
      preparado$indice <- j
      determinantes[[length(determinantes) + 1L]] <- preparado
    }
  }

  hallazgos <- list()
  explicadas <- character()
  # Las marcas de `aplicar()` que se agregaron sobre una columna.
  marcas_propias <- function(columna) {
    if (!is.data.frame(marcas) || !nrow(marcas)) return(integer())
    .posiciones_marcas_limpieza(marcas[
      !is.na(marcas$columna) &
        .nombres_para_operar(marcas$columna) %in% .nombres_para_operar(columna),
      , drop = FALSE
    ], nombres)
  }
  for (k in seq_along(indices)) {
    columna <- nombres[[indices[[k]]]]
    mejor <- NULL
    mejor_det <- NULL
    mejor_nombre <- NA_character_
    mejor_indice <- NA_integer_
    # La marca que `aplicar()` agrego sobre la columna -`.ausente_<x>`- es su
    # ausencia escrita en otra columna: medido, despues de `aplicar()`
    # publicaba que `.ausente_Ozone` "predice la presencia de `Ozone` en 100 %"
    # y "explica 37 de las 37 ausencias". No es una estructura del dato. Se
    # reconoce por el atributo que deja `aplicar()`, no por el nombre: una
    # columna del usuario llamada asi si es una estructura del dato, y callarla
    # era silenciar un hallazgo.
    propias <- marcas_propias(columna)
    for (det in determinantes) {
      if (det$indice == indices[[k]]) next
      if (det$indice %in% propias) next
      ajuste <- .medir_una_vez(medidos, "ajustes", paste(indices[[k]], det$indice), {
        .ajuste_ausencia_estructural(presentes[[k]], det)
      })
      if (is.null(ajuste)) next
      # Entre dos determinantes que explican lo mismo gana el de menos niveles:
      # la regla mas corta es la que el usuario puede leer y confirmar.
      niveles_de <- function(x) {
        if (isTRUE(is.finite(x$n_niveles))) x$n_niveles else 2L
      }
      if (is.null(mejor) || ajuste$cumplimiento > mejor$cumplimiento ||
          (ajuste$cumplimiento == mejor$cumplimiento &&
             niveles_de(ajuste) < niveles_de(mejor))) {
        mejor <- ajuste
        mejor_det <- det
        mejor_nombre <- det$nombre
        mejor_indice <- det$indice
      }
    }
    if (!is.null(mejor)) {
      hallazgos[[length(hallazgos) + 1L]] <- .con_filas_de_ausencia(
        .hallazgo_ausencia_determinada(
          columna, mejor_nombre, mejor, n_ausentes[[indices[[k]]]],
          columna_texto = nombres_texto[[indices[[k]]]],
          determinante_texto = nombres_texto[[mejor_indice]]
        ),
        .filas_ausencia_explicada(presentes[[k]], mejor_det, mejor)
      )
      explicadas <- c(explicadas, columna)
    }
  }

  # Despues el reparto entre columnas, para las que quedaron sin determinante.
  restantes <- which(!(nombres_operativos[indices] %in%
                         .nombres_para_operar(explicadas)))
  if (length(restantes) >= 2L) {
    huellas <- vapply(restantes, function(k) .huella_mascara(presentes[[k]]),
                      character(1L))
    orden <- restantes[.orden_por_bytes(
      vapply(restantes, function(k) sum(presentes[[k]]), integer(1L)),
      decreasing = TRUE
    )]
    tope_solape <- floor(.max_solapamiento_ausencia * n)
    usadas_operativas <- character()
    for (semilla in orden) {
      if (nombres_operativos[indices[[semilla]]] %in% usadas_operativas) next
      grupo <- semilla
      union <- presentes[[semilla]]
      solapamiento <- 0L
      for (otro in orden) {
        if (otro %in% grupo) next
        if (nombres_operativos[indices[[otro]]] %in% usadas_operativas) next
        # Mascaras identicas no son un reparto: son la misma condicion repetida.
        if (huellas[[match(otro, restantes)]] ==
              huellas[[match(semilla, restantes)]] &&
            identical(presentes[[otro]], presentes[[semilla]])) next
        pisada <- sum(union & presentes[[otro]])
        if (pisada > tope_solape) next
        grupo <- c(grupo, otro)
        solapamiento <- solapamiento + pisada
        union <- union | presentes[[otro]]
      }
      if (length(grupo) < 2L) next
      cubierto <- sum(union) / n
      if (cubierto < .min_cobertura_ausencia) next
      nombres_grupo <- nombres[indices[grupo]]
      nombres_grupo_texto <- nombres_texto[indices[grupo]]
      usadas_operativas <- c(usadas_operativas,
                             nombres_operativos[indices[grupo]])
      for (k in grupo) {
        # Aca el hallazgo cuenta todas las ausencias de la columna.
        hallazgos[[length(hallazgos) + 1L]] <- .con_filas_de_ausencia(
          .hallazgo_ausencia_excluyente(
            nombres[[indices[[k]]]], nombres_grupo, solapamiento, cubierto, n,
            n_ausentes[[indices[[k]]]],
            columna_texto = nombres_texto[[indices[[k]]]],
            grupo_texto = nombres_grupo_texto
          ),
          which(!presentes[[k]])
        )
      }
    }
  }

  entregar(hallazgos, candidatas)
}

# El valor de una medida que se pide mas de una vez, guardado en `medidos`.
.medir_una_vez <- function(medidos, que, clave, valor) {
  guardados <- medidos[[que]]
  if (is.null(guardados)) {
    guardados <- new.env(parent = emptyenv())
    assign(que, guardados, envir = medidos)
  }
  clave <- as.character(clave)
  if (!exists(clave, envir = guardados, inherits = FALSE)) {
    assign(clave, valor, envir = guardados)
  }
  get(clave, envir = guardados, inherits = FALSE)
}

# El ajuste de un determinante a la presencia de una columna, por sus niveles o
# por un umbral.
.ajuste_ausencia_estructural <- function(presente, determinante) {
  .determinacion_ausencia(presente, determinante) %||%
    .determinacion_umbral(presente, determinante)
}

# Lo que un tope deja afuera. Con `x[-seq_len(tope)]`, un tope de cero no dejaba
# afuera nada: quitar ningun elemento de `x` es `x[integer()]`.
.fuera_del_tope <- function(x, tope) x[seq_along(x) > tope]

# ---------------------------------------------------------------------------
# Patrones de ausencia que no son una regla casi determinista.
#
# `posible_ausencia_estructural` responde a "esta columna falta porque el valor
# de otra decide donde corresponde". Los tres diagnosticos de abajo responden a
# preguntas distintas y por eso tienen tipo propio: dos columnas que faltan
# juntas, una columna que falta mas en un grupo que en otro, y filas sin ningun
# valor. Los tres comparten la lectura de ausencia del perfil -`NA` y lo ya
# detectado como disfrazado-, porque contar dos veces cosas distintas seria
# publicar un patron que los datos no tienen.
# ---------------------------------------------------------------------------

# Una columna casi siempre vacia hace trivial cualquier coincidencia: con 95 %
# de ausencias, dos columnas independientes comparten 90 % de las filas. El
# techo y el `lift` contra la independencia separan la coincidencia medida de la
# que produce una columna vacia.
.max_prop_ausencia_conjuntos <- 0.90
.min_lift_conjuntos <- 1.5
# Una columna es candidata si tiene algo presente y algo ausente. El piso es
# doble a proposito: el absoluto evita que en una tabla chica una ausencia de
# tres filas entre en la tabla de patrones, y el relativo evita que en una tabla
# enorme veinte filas sueltas lo hagan. Con 5 % una columna que falta en 40 de
# 1.000 quedaba fuera aunque su bloque comun fuera medible; con 20 filas y 2 %
# entra, y el patron conjunto sigue exigiendo sus propios minimos.
.min_ausentes_conjuntos <- 20L
.min_prop_ausencia_conjuntos <- 0.02
.max_columnas_conjuntos <- 40L
# Un patron de ausencia -la combinacion exacta de columnas que faltan en una
# fila- agrupa las filas que lo comparten, como `mice::md.pattern()`. Se exige
# un bloque minimo de filas y una proporcion minima de la tabla: un patron con
# dos filas en una tabla de mil es una casualidad, y uno con diez filas en una
# tabla de un millon no mueve ninguna conclusion. La proporcion es menor que la
# de cada columna porque el bloque comun puede ser una parte chica de las
# ausencias de cada una, que es justo el caso que los pares no ven.
.min_filas_patron_conjuntos <- 10L
.min_prop_patron_conjuntos <- 0.01

# Para la dependencia, el efecto se mide como diferencia de proporciones entre
# grupos. Un p-valor solo no sirve: con muchas filas, una diferencia de dos
# puntos porcentuales es significativa y no es un hallazgo util.
.min_diferencia_ausencia_dependiente <- 0.20
.min_grupo_ausencia_dependiente <- 20L
.max_niveles_ausencia_dependiente <- 20L
.min_ausentes_grupo_dependiente <- 10L
.max_columnas_dependiente <- 40L
.max_determinantes_dependiente <- 40L
# Una interaccion se arma solo con candidatos por niveles: el producto de sus
# cardinalidades acota la grilla y permite exigir soporte en cada celda.
.max_pares_interaccion_ausencia <- 120L
.min_celdas_interaccion_ausencia <- 4L
# Celdas que se leen para saber si lo que un tope dejo sin examinar puede tener
# un hallazgo (`.dependencia_fuera_del_tope()`, `.estructural_fuera_del_tope()`):
# filas por pruebas por columnas. Alrededor de dos segundos; pasado eso no se
# sabe, y la comparacion de dos perfiles no lo afirma.
.TRABAJO_FUERA_DEL_TOPE <- 3e8
.min_prop_celdas_interaccion_ausencia <- 0.50
# El p ajustado debe ser muy pequeno porque la tabla elige una pareja extrema
# entre muchas combinaciones; Bonferroni ya corrige la cantidad de pruebas, y
# este nivel protege el objetivo de falsos positivos en tablas pequenas.
.max_p_ajustado_ausencia_dependiente <- 0.0001
# En parejas, la diferencia sola puede ser grande en una celda elegida al azar;
# V de Cramer exige que la asociacion global tambien tenga magnitud suficiente.
.min_v_cramer_interaccion_ausencia <- 0.23

.cobertura_patron_ausencia <- function(diagnostico, columna, motivo, como,
                                       columnas = NULL,
                                       dependencia = NA_character_,
                                       corte = NULL) {
  if (is.null(columnas)) columnas <- as.character(columna)
  columnas <- .con_corte_cobertura(as.character(columnas), corte)
  data.frame(
    diagnostico = diagnostico,
    columna = if (length(columna)) as.character(columna) else NA_character_,
    motivo = motivo, como_resolverlo = como,
    dependencia = dependencia, columnas = I(list(columnas)),
    stringsAsFactors = FALSE
  )
}

# La tabla de patrones de ausencia, en la misma idea que `mice::md.pattern()`:
# cada fila distinta de la matriz de indicadores es un patron, y se cuenta
# cuantas filas lo comparten. No se usa `mice` ni se agrega a Suggests: cada
# grupo de columnas es una suma de potencias de dos.
.patrones_ausencia <- function(mascaras) {
  k <- length(mascaras)
  if (k < 2L) return(NULL)
  n <- length(mascaras[[1L]])
  if (!n) return(NULL)
  codigos <- rep(1L, n)
  # De a 25 columnas: la clave de cada grupo, junto al codigo de los de antes,
  # entra exacta en un doble.
  for (desde in seq.int(1L, k, by = 25L)) {
    claves <- numeric(n)
    for (i in seq.int(desde, min(desde + 24L, k))) {
      claves <- claves + mascaras[[i]] * 2 ^ (i - desde)
    }
    claves <- claves + (codigos - 1) * 2 ^ 25
    codigos <- match(claves, unique(claves))
  }
  list(
    cuentas = tabulate(codigos, max(codigos)),
    codigos = codigos,
    primeras = which(!duplicated(codigos)),
    n = n, k = k
  )
}

# Los bloques de columnas que faltan juntas: cada combinacion exacta de
# ausencias con filas suficientes y mas frecuente que bajo independencia. Con
# `indices`, los bloques que hay entre esas columnas.
.bloques_faltantes_conjuntos <- function(ausentes, indices, n_ausentes, n, vacias) {
  patrones <- .patrones_ausencia(ausentes[indices])
  if (is.null(patrones)) return(list())
  umbral_filas <- max(
    .min_filas_patron_conjuntos, ceiling(n * .min_prop_patron_conjuntos)
  )
  publicables <- which(patrones$cuentas >= umbral_filas)
  if (!length(publicables)) return(list())
  es_vacia <- logical(n)
  if (length(vacias)) es_vacia[vacias] <- TRUE
  bloques <- lapply(publicables, function(g) {
    primera <- patrones$primeras[[g]]
    faltan <- vapply(ausentes[indices], function(m) m[[primera]], logical(1L))
    indices_grupo <- indices[faltan]
    if (length(indices_grupo) < 2L) return(NULL)
    filas <- which(patrones$codigos == g)
    interseccion <- patrones$cuentas[[g]]
    # Si el patron es exactamente el conjunto de filas vacias, ya lo
    # cuenta `filas_vacias`: publicar ademas un grupo de columnas que
    # faltan juntas por esa causa repetiria el mismo hecho con otra forma.
    if (all(es_vacia[filas])) return(NULL)
    union <- sum(Reduce(`|`, ausentes[indices_grupo]))
    jaccard <- if (union > 0L) interseccion / union else 0
    log_esperada <- sum(log(n_ausentes[indices_grupo])) -
      (length(indices_grupo) - 1L) * log(n)
    esperada <- exp(log_esperada)
    lift <- if (is.finite(esperada) && esperada > 0) {
      interseccion / esperada
    } else {
      Inf
    }
    # La coincidencia de a pares no alcanza para distinguir un bloque
    # comun de una casualidad; el `lift` si: mide el bloque contra lo que
    # produciria la independencia entre las mismas columnas.
    if (lift < .min_lift_conjuntos) return(NULL)
    list(indices = indices_grupo, filas = filas, interseccion = interseccion,
         jaccard = jaccard, lift = lift)
  })
  bloques[!vapply(bloques, is.null, logical(1L))]
}

# Las columnas con todas sus filas ausentes en alguno de los bloques. Solo esas
# se sacan como objetivo de la dependencia: si el bloque explica solo una parte
# de su ausencia, la dependencia sigue midiendo el resto.
.cubiertas_por_bloques <- function(bloques, ausentes) {
  columnas <- which(seq_along(ausentes) %in% unlist(lapply(bloques, `[[`, "indices")))
  Filter(function(j) {
    cubiertas <- logical(length(ausentes[[j]]))
    for (bloque in bloques) if (j %in% bloque$indices) cubiertas[bloque$filas] <- TRUE
    any(ausentes[[j]]) && all(cubiertas[ausentes[[j]]])
  }, columnas)
}

# Que cambio el tope de los faltantes conjuntos, para su fila de cobertura: los
# bloques que hay entre las columnas que entraron, contra los que hay entre
# todas. Un bloque con una omitida que falta en las mismas filas esta incompleto;
# una omitida que no tiene que ver no cambia ninguno. Las columnas que un bloque
# cubre no se examinan en los otros dos diagnosticos de la ausencia: lo que cambia
# en ellos lo miran ellos, con las que cubren los bloques completos.
.conjuntos_fuera_del_tope <- function(bloques, completos, nombres) {
  clave <- function(b) paste(b$indices, collapse = ",")
  claves <- vapply(bloques, clave, character(1L))
  claves_completos <- vapply(completos, clave, character(1L))
  columnas <- function(x) nombres[unique(unlist(lapply(x, `[[`, "indices")))]
  otros <- c(bloques[!claves %in% claves_completos],
             completos[!claves_completos %in% claves])
  otra_cuenta <- Filter(function(b) {
    k <- match(clave(b), claves_completos)
    !is.na(k) && b$interseccion != completos[[k]]$interseccion
  }, bloques)
  c(
    list(),
    if (length(otros)) list(.alcance_corte("faltantes_conjuntos", columnas(otros))),
    if (length(otra_cuenta)) {
      list(.alcance_corte("faltantes_conjuntos", columnas(otra_cuenta), si = "cambia"))
    }
  )
}

# Las filas donde no hay ningun valor. Se exige ausencia real -`is.na()`-, no
# una ausencia disfrazada: un codigo 999 o un "S/D" es un valor presente, y una
# fila llena de ellos no es una fila vacia aunque el perfil los cuente como
# faltantes para otras medidas. En una columna compuesta se exige que todas sus
# celdas esten ausentes. Si una columna no se puede leer, la fila no se acusa
# vacia: callar una fila dudosa es preferible a inventar una fila vacia.
.filas_vacias_perfil <- function(datos, n) {
  if (!n || !ncol(datos)) return(integer())
  vacia <- rep(TRUE, n)
  for (i in seq_along(datos)) {
    x <- datos[[i]]
    mascara <- tryCatch({
      if (is.data.frame(x)) {
        !.filas_completas(x)
      } else if (is.matrix(x) || (is.array(x) && length(dim(x)) > 1L)) {
        dimensiones <- dim(x)
        if (is.null(dimensiones) || dimensiones[[1L]] != n) {
          NULL
        } else {
          celdas <- is.na(x)
          dim(celdas) <- c(n, length(celdas) / n)
          rowSums(celdas) == ncol(celdas)
        }
      } else {
        is.na(x)
      }
    }, error = function(e) NULL)
    if (is.null(mascara) || length(mascara) != n) {
      mascara <- rep(FALSE, n)
    }
    vacia <- vacia & as.logical(mascara)
  }
  which(vacia)
}

# Un determinante se prepara una vez y se contrasta contra todas las columnas
# objetivo. Los niveles se tabulan por codigo; el tope de un numero se compara
# contra el resto. Las dos formas son grupos medidos, no una categoria inventada
# para toda columna numerica.
.preparar_dependencia_ausencia <- function(x, nombre, n, resultado = NULL) {
  if (is.data.frame(x) || .es_columna_compuesta(x) || is.list(x)) return(NULL)
  if (length(x) != n) return(NULL)
  # Un identificador no sirve para agrupar: sus valores casi no se repiten y el
  # tope de un casi unico junta unas pocas filas que no son un universo. La
  # decision no es un umbral propio: `casi_clave` es la clave con colisiones que
  # ya publica el perfil, y `.decision_identificador_numerico()` es su
  # numeracion -densa y casi sin repetir- con las guardas de tipo y secuencia.
  # Una fecha con un tope repetido queda afuera de las dos y sigue agrupando.
  if (!is.null(resultado)) {
    es_identificador <- isTRUE(resultado$casi_clave$es_casi_clave) ||
      isTRUE(.decision_identificador_numerico(resultado$fila)$posible)
    if (es_identificador) return(NULL)
  }
  usable <- !is.na(x)
  n_usables <- sum(usable)
  if (n_usables < 2L * .min_grupo_ausencia_dependiente) return(NULL)
  valores <- x[usable]
  etiquetas <- NULL
  if (is.factor(x) || is.character(x) || is.logical(x)) {
    etiquetas <- as.character(valores)
    distintos <- unique(etiquetas[!is.na(etiquetas)])
  } else {
    distintos <- unique(valores)
  }
  candidatos <- list()
  # El codigo de cada fila de la tabla, 0 donde el determinante falta: se cuentan
  # las ausencias de un objetivo por sus filas, que suelen ser pocas.
  en_la_tabla <- function(codigos) {
    completos <- integer(n)
    completos[usable] <- codigos
    completos
  }

  if (is.factor(x) || is.character(x) || is.logical(x) ||
      is.numeric(x) || inherits(x, c("Date", "POSIXt"))) {
    if (length(distintos) >= 2L &&
        length(distintos) <= .max_niveles_ausencia_dependiente) {
      if (is.null(etiquetas)) etiquetas <- .etiqueta_numero_reversible(valores)
      niveles <- .factor_por_bytes(etiquetas)
      codigos <- as.integer(niveles)
      n_por <- tabulate(codigos, nlevels(niveles))
      if (min(n_por) >= .min_grupo_ausencia_dependiente) {
        candidatos[[length(candidatos) + 1L]] <- list(
          tipo = "niveles", codigos = en_la_tabla(codigos), n_por = n_por,
          etiquetas = levels(niveles)
        )
      }
    }
  }

  if ((is.numeric(valores) || inherits(valores, c("Date", "POSIXt"))) &&
      !inherits(valores, c("difftime", "units"))) {
    maximo <- suppressWarnings(max(valores))
    numerico <- suppressWarnings(as.numeric(maximo))
    if (length(numerico) == 1L && is.finite(numerico)) {
      en_tope <- valores == maximo
      n_tope <- sum(en_tope)
      n_resto <- n_usables - n_tope
      if (n_tope >= .min_grupo_ausencia_dependiente &&
          n_resto >= .min_grupo_ausencia_dependiente) {
        candidatos[[length(candidatos) + 1L]] <- list(
          tipo = "tope",
          codigos = en_la_tabla(ifelse(en_tope, 1L, 2L)),
          n_por = c(n_tope, n_resto),
          etiquetas = c(.etiqueta_numero_reversible(maximo), "resto")
        )
      }
    }
  }

  if (!length(candidatos)) return(NULL)
  list(
    nombre = nombre, usable = usable, n_usables = n_usables,
    candidatos = candidatos
  )
}

# La eleccion de la celda mas alta y la mas baja es descriptiva, no una prueba:
# elegir extremos entre muchos grupos sesga la diferencia hacia arriba. La tabla
# completa se contrasta primero con una prueba global. Se usa Fisher cuando hay
# esperados chicos y chi-cuadrado en el resto; V de Cramer queda basado en el
# mismo estadistico de Pearson y no en el p-valor elegido.
#
# `con_p = FALSE` calcula todo menos el p-valor, que es lo que cuesta cuando hay
# que armar el de Fisher: alcanza para descartar una prueba por su efecto.
.prueba_global_ausencia <- function(n_ausentes, n_totales, con_p = TRUE) {
  if (length(n_ausentes) < 2L || length(n_ausentes) != length(n_totales)) {
    return(NULL)
  }
  n_ausentes <- as.numeric(n_ausentes)
  n_totales <- as.numeric(n_totales)
  presentes <- n_totales - n_ausentes
  if (any(!is.finite(n_ausentes)) || any(!is.finite(n_totales)) ||
      any(n_ausentes < 0) || any(presentes < 0) ||
      any(n_totales <= 0)) {
    return(NULL)
  }
  diferencia <- .diferencia_ausencia(n_ausentes, n_totales)
  # Una diferencia menor al efecto minimo no puede publicar un hallazgo,
  # aunque la tabla tenga un p-valor pequeno por su tamano. Se descarta antes
  # de armar la contingencia y de calcular esperados.
  if (!is.finite(diferencia) ||
      diferencia < .min_diferencia_ausencia_dependiente) {
    return(NULL)
  }
  total <- sum(n_totales)
  total_ausentes <- sum(n_ausentes)
  total_presentes <- total - total_ausentes
  esperado_ausente <- n_totales * total_ausentes / total
  esperado_presente <- n_totales * total_presentes / total
  estadistico <- sum(
    (n_ausentes - esperado_ausente)^2 / esperado_ausente,
    (presentes - esperado_presente)^2 / esperado_presente,
    na.rm = TRUE
  )
  esperados <- c(esperado_ausente, esperado_presente)
  grados_libertad <- length(n_totales) - 1L
  p_chi <- stats::pchisq(estadistico, grados_libertad, lower.tail = FALSE)
  p_valor <- p_chi
  metodo <- "chi-cuadrado"
  if (!con_p) {
    p_valor <- NA_real_
  } else if (any(esperados < 5)) {
    # Fisher solo se arma cuando el soporte esperado es chico; en el camino
    # habitual el chi-cuadrado usa las dos columnas vectorizadas de arriba.
    tabla <- cbind(
      ausentes = n_ausentes,
      presentes = presentes
    )
    fisher <- tryCatch(
      suppressWarnings(stats::fisher.test(
        tabla, hybrid = TRUE, workspace = 2e6
      )),
      error = function(e) NULL
    )
    if (!is.null(fisher) && is.finite(fisher$p.value)) {
      p_valor <- fisher$p.value
      metodo <- "Fisher"
    }
  }
  list(
    p_valor = as.numeric(p_valor),
    estadistico = as.numeric(estadistico),
    v_cramer = sqrt(max(0, estadistico / total)),
    diferencia = diferencia,
    metodo = metodo
  )
}

.extremos_proporcion_ausencia <- function(proporciones) {
  alto <- which.max(proporciones)
  bajo <- which.min(proporciones)
  # Con todas las proporciones iguales `which.max()` y `which.min()` devuelven
  # la misma celda. Se conserva una pareja determinista para que la prueba
  # siga contando y el filtro de efecto sea el que calle el hallazgo.
  if (alto == bajo && length(proporciones) > 1L) {
    bajo <- if (alto == 1L) 2L else 1L
  }
  c(alto = alto, bajo = bajo)
}

# `filas`, las de la tabla donde falta el objetivo.
.ajuste_simple_ausencia <- function(filas, determinante, candidato,
                                    con_p = TRUE) {
  n_ausentes_grupo <- tabulate(
    candidato$codigos[filas],
    length(candidato$n_por)
  )
  prueba <- .prueba_global_ausencia(n_ausentes_grupo, candidato$n_por, con_p)
  if (is.null(prueba)) return(NULL)
  proporciones <- n_ausentes_grupo / candidato$n_por
  extremos <- .extremos_proporcion_ausencia(proporciones)
  alto <- extremos[["alto"]]
  bajo <- extremos[["bajo"]]
  razon <- if (proporciones[[bajo]] > 0) {
    proporciones[[alto]] / proporciones[[bajo]]
  } else {
    Inf
  }
  c(
    list(
      tipo = candidato$tipo,
      etiqueta_alta = candidato$etiquetas[[alto]],
      etiqueta_baja = candidato$etiquetas[[bajo]],
      n_alto = candidato$n_por[[alto]],
      n_bajo = candidato$n_por[[bajo]],
      n_ausentes_alto = n_ausentes_grupo[[alto]],
      n_ausentes_bajo = n_ausentes_grupo[[bajo]],
      proporcion_alta = proporciones[[alto]],
      proporcion_baja = proporciones[[bajo]],
      diferencia = prueba$diferencia,
      razon = razon,
      n_grupos = length(candidato$n_por),
      n_celdas = length(candidato$n_por),
      n_evaluados = determinante$n_usables,
      n_afectados = sum(n_ausentes_grupo),
      detalle = determinante,
      candidato = candidato
    ),
    list(
      p_valor = prueba$p_valor, v_cramer = prueba$v_cramer,
      metodo_prueba = prueba$metodo, p_ajustado = NA_real_
    )
  )
}

.p_ajustado_ausencia_texto <- function(p) {
  if (!is.finite(p)) return("no disponible")
  if (p < 0.0001) return("<0.0001")
  .formatear_decimal_publicado(p, 4L)
}

.evidencia_prueba_ausencia <- function(ajuste, unidad) {
  paste0(
    ". La mayor y la menor proporci\u00f3n se eligieron entre ",
    ajuste$n_grupos, " ", unidad,
    "; prueba global de independencia (", ajuste$metodo_prueba,
    ") con V de Cram\u00e9r ",
    .formatear_decimal_publicado(ajuste$v_cramer, 3L),
    " y p ajustado ", .p_ajustado_ausencia_texto(ajuste$p_ajustado),
    " (Bonferroni sobre ", ajuste$n_pruebas,
    if (ajuste$n_pruebas == 1L) " prueba en la tabla)" else
      " pruebas en la tabla)"
  )
}

# Las parejas se ordenan por el tamano de la grilla antes que por los nombres:
# una tabla de dos binarias es barata y tiene celdas con buen soporte, mientras
# que una grilla de veinte por veinte consume mas y ofrece mas oportunidades de
# encontrar una diferencia por azar. El orden por bytes hace que el tope sea
# reproducible entre locales.
#
# La grilla de cada pareja la arma `.con_grilla_ausencia()`, y solo a las que se
# examinan: con cuarenta determinantes hay 780 parejas y se examinan 120.
.pares_interaccion_ausencia <- function(determinantes) {
  if (length(determinantes) < 2L) return(list())
  tiene_niveles <- vapply(determinantes, function(det) {
    any(vapply(det$candidatos, function(candidato) {
      identical(candidato$tipo, "niveles")
    }, logical(1L)))
  }, logical(1L))
  indices <- which(tiene_niveles)
  if (length(indices) < 2L) return(list())
  nivel <- lapply(determinantes[indices], function(det) {
    det$candidatos[[which(vapply(det$candidatos, function(candidato) {
      identical(candidato$tipo, "niveles")
    }, logical(1L)))[[1L]]]]
  })
  usables <- lapply(determinantes[indices], `[[`, "usable")
  nombres <- vapply(determinantes[indices], `[[`, character(1L), "nombre")
  pares <- list()
  for (i in seq_len(length(indices) - 1L)) {
    for (j in seq.int(i + 1L, length(indices))) {
      pares[[length(pares) + 1L]] <- list(
        primero = indices[[i]], segundo = indices[[j]],
        candidato_primero = nivel[[i]], candidato_segundo = nivel[[j]],
        codigos_primero = nivel[[i]]$codigos,
        codigos_segundo = nivel[[j]]$codigos,
        usable_primero = usables[[i]], usable_segundo = usables[[j]],
        cardinalidad = length(nivel[[i]]$n_por) * length(nivel[[j]]$n_por),
        clave = paste(nombres[[i]], nombres[[j]], sep = "\001")
      )
    }
  }
  if (length(pares) < 2L) return(pares)
  orden <- .orden_por_bytes(
    vapply(pares, `[[`, numeric(1L), "cardinalidad"),
    vapply(pares, `[[`, character(1L), "clave")
  )
  pares[orden]
}

# La celda de la grilla de cada fila donde los dos determinantes de la pareja estan
# presentes. No se guarda: es un vector del largo de la tabla por pareja.
.celdas_pareja_ausencia <- function(par) {
  usable <- par$usable_primero & par$usable_segundo
  list(usable = usable, celdas = (par$codigos_primero[usable] - 1L) *
         length(par$candidato_segundo$n_por) + par$codigos_segundo[usable])
}

# Una pareja con las filas de cada celda de su grilla y si tiene soporte.
.con_grilla_ausencia <- function(par) {
  if (!is.null(par$cache)) return(par)
  n_celdas <- par$cardinalidad
  celdas <- .celdas_pareja_ausencia(par)$celdas
  cache <- list(n_celdas = n_celdas, soporte = FALSE)
  if (length(celdas) >= 2L * .min_grupo_ausencia_dependiente) {
    por_celda <- tabulate(celdas, nbins = n_celdas)
    observadas <- which(por_celda > 0L)
    cache$por_celda <- por_celda
    cache$observadas <- observadas
    cache$soporte <- length(observadas) >= .min_celdas_interaccion_ausencia &&
      length(observadas) >= n_celdas * .min_prop_celdas_interaccion_ausencia &&
      !any(por_celda[observadas] < .min_grupo_ausencia_dependiente)
  }
  par$cache <- cache
  par
}

# Cuantas ausencias tiene cada objetivo en cada celda de la pareja, una columna
# por objetivo; `NULL` si la pareja no tiene soporte. `filas`, las de cada
# objetivo donde falta: son las unicas que suman, y suelen ser pocas.
.conteos_pareja_ausencia <- function(par, filas) {
  if (!isTRUE(par$cache$soporte)) return(NULL)
  n_celdas <- par$cache$n_celdas
  # La celda de cada fila de la tabla, 0 donde falta alguno de los dos.
  celdas <- (par$codigos_primero - 1L) * length(par$candidato_segundo$n_por) +
    par$codigos_segundo
  celdas[par$codigos_primero == 0L | par$codigos_segundo == 0L] <- 0L
  vapply(filas, function(i) {
    as.numeric(tabulate(celdas[i], nbins = n_celdas))
  }, numeric(n_celdas))
}

# Cuanto separa la proporcion de ausencias de los grupos mas lejanos.
.diferencia_ausencia <- function(n_ausentes, n_totales) {
  proporciones <- n_ausentes / n_totales
  max(proporciones) - min(proporciones)
}

# Que objetivos de una pareja separan lo que pide un hallazgo: la primera
# pregunta de la prueba, hecha para todos antes de correrla.
.separan_ausencia <- function(par, conteos) {
  observadas <- par$cache$observadas
  totales <- as.numeric(par$cache$por_celda[observadas])
  vapply(seq_len(ncol(conteos)), function(k) {
    .diferencia_ausencia(conteos[observadas, k], totales)
  }, numeric(1L)) >= .min_diferencia_ausencia_dependiente
}

# El efecto que pide un hallazgo de dependencia, sin su p-valor.
.efecto_elegible_ausencia <- function(ajuste) {
  ajuste$diferencia >= .min_diferencia_ausencia_dependiente &&
    ajuste$n_ausentes_alto >= .min_ausentes_grupo_dependiente &&
    (!identical(ajuste$familia, "interaccion") ||
       ajuste$v_cramer >= .min_v_cramer_interaccion_ausencia)
}

# Evalua una pareja con grilla (`.con_grilla_ausencia()`) sobre las filas donde
# ambos determinantes estan presentes. Las celdas sin filas no se rellenan: una
# interaccion no puede sostenerse en un nivel que no aparecio en la muestra.
# `ausentes`, las ausencias del objetivo en cada celda (`.conteos_pareja_ausencia()`).
.determinacion_interaccion_ausencia <- function(presente, par, ausentes,
                                                con_p = TRUE) {
  if (!isTRUE(par$cache$soporte)) return(NULL)
  candidato_primero <- par$candidato_primero
  candidato_segundo <- par$candidato_segundo
  n_niveles_segundo <- length(candidato_segundo$n_por)
  n_celdas <- par$cache$n_celdas
  por_celda <- par$cache$por_celda
  observadas <- par$cache$observadas
  prueba <- .prueba_global_ausencia(
    ausentes[observadas], por_celda[observadas], con_p
  )
  if (is.null(prueba)) return(NULL)
  proporciones <- ausentes / por_celda
  extremos <- .extremos_proporcion_ausencia(proporciones[observadas])
  alto <- observadas[[extremos[["alto"]]]]
  bajo <- observadas[[extremos[["bajo"]]]]
  diferencia <- prueba$diferencia
  grilla <- .celdas_pareja_ausencia(par)
  usable <- grilla$usable
  celdas <- grilla$celdas
  # La misma pareja de celdas tiene que sostener el efecto en dos mitades
  # alternas de cada celda. La particion evita que la eleccion de la celda mas
  # extrema se justifique solo con las filas que la eligieron; cada mitad
  # conserva la mitad del soporte minimo, sin agregar otra dependencia.
  valida_mitad <- function(mitad) {
    cuenta_mitad <- tabulate(celdas[mitad], nbins = n_celdas)
    if (any(cuenta_mitad[observadas] <
            ceiling(.min_grupo_ausencia_dependiente / 2))) {
      return(FALSE)
    }
    ausentes_mitad <- tabulate(
      celdas[mitad & !presente[usable]], nbins = n_celdas
    )
    diferencia_mitad <- ausentes_mitad[[alto]] / cuenta_mitad[[alto]] -
      ausentes_mitad[[bajo]] / cuenta_mitad[[bajo]]
    diferencia_mitad >= .min_diferencia_ausencia_dependiente &&
      ausentes_mitad[[alto]] >= ceiling(.min_ausentes_grupo_dependiente / 2)
  }
  mitad <- seq_along(celdas) %% 2L == 0L
  if (!valida_mitad(mitad) || !valida_mitad(!mitad)) return(NULL)
  codigo_de_celda <- function(celda) {
    c(
      (celda - 1L) %/% n_niveles_segundo + 1L,
      (celda - 1L) %% n_niveles_segundo + 1L
    )
  }
  indices_alto <- codigo_de_celda(alto)
  indices_bajo <- codigo_de_celda(bajo)
  razon <- if (proporciones[[bajo]] > 0) {
    proporciones[[alto]] / proporciones[[bajo]]
  } else {
    Inf
  }
  list(
    tipo = "interaccion",
    etiqueta_alta = c(
      candidato_primero$etiquetas[[indices_alto[[1L]]]],
      candidato_segundo$etiquetas[[indices_alto[[2L]]]]
    ),
    etiqueta_baja = c(
      candidato_primero$etiquetas[[indices_bajo[[1L]]]],
      candidato_segundo$etiquetas[[indices_bajo[[2L]]]]
    ),
    n_alto = por_celda[[alto]], n_bajo = por_celda[[bajo]],
    n_ausentes_alto = ausentes[[alto]], n_ausentes_bajo = ausentes[[bajo]],
    proporcion_alta = proporciones[[alto]],
    proporcion_baja = proporciones[[bajo]], diferencia = diferencia,
    razon = razon, n_grupos = length(observadas),
    n_celdas = n_celdas, n_evaluados = sum(usable),
    n_afectados = sum(ausentes[observadas]),
    p_valor = prueba$p_valor, v_cramer = prueba$v_cramer,
    metodo_prueba = prueba$metodo, p_ajustado = NA_real_
  )
}

# La condicion que decide donde falta un bloque de faltantes conjuntos, con la
# misma busqueda que `posible_ausencia_estructural` (`.ajuste_ausencia_estructural()`).
# Una columna cuya ausencia cubre entera un bloque no se examina alli de a una
# -dos columnas que faltan juntas salian como dos ausencias estructurales-, y sin
# esto el perfil perdia la regla: con `habilitada = "SI"` decidiendo `importe` y
# `codigo`, la 0.1.2 publicaba la condicion y aca quedaba solo la coincidencia.
#
# El objetivo es la ausencia del bloque entero: las filas donde faltan todas sus
# columnas, tambien las que ademas pierden otra. Con las del patron exacto, un
# patron vecino -las mismas columnas y una mas- contaba como presencia y tumbaba
# una regla que lo explica. `n_explicadas` cuenta solo las filas del bloque, las
# que publica su traza. Las columnas del bloque y las marcas de `aplicar()` no son
# determinante; el resto se prueba en orden y con el tope de la ausencia
# estructural (`cortado`: quedaron columnas sin probar). `NULL` si no hay regla
# y no se corto.
.condicion_faltantes_conjuntos <- function(datos, nombres, ausentes, bloque,
                                          excluir, medidos) {
  n <- nrow(datos)
  presente <- !Reduce(`&`, ausentes[bloque$indices])
  mejor <- NULL
  probados <- 0L
  cortado <- FALSE
  niveles_de <- function(x) if (isTRUE(is.finite(x$n_niveles))) x$n_niveles else 2L
  for (j in seq_along(nombres)) {
    if (j %in% bloque$indices || isTRUE(excluir[j])) next
    if (probados >= .max_determinantes_ausencia) {
      cortado <- TRUE
      break
    }
    det <- .medir_una_vez(medidos, "determinantes", j, {
      .preparar_determinante(datos[[j]], nombres[[j]], n)
    })
    if (is.null(det)) next
    probados <- probados + 1L
    det$indice <- j
    ajuste <- .ajuste_ausencia_estructural(presente, det)
    if (is.null(ajuste)) next
    explicadas <- intersect(
      .filas_ausencia_explicada(presente, det, ajuste), bloque$filas
    )
    if (!length(explicadas)) next
    # La regla se publica como la que decide el bloque, asi que tiene que
    # explicarlo: el 99 % se pide tambien sobre sus filas, no solo sobre la tabla.
    # Medido: con 100.000 filas, un bloque de 2.000 cumplia el 99 % global con 500
    # de sus filas mal predichas, y la linea de `aplicabilidad` sugerida dejaba
    # esas 500 como faltantes.
    if (length(explicadas) < .min_determinacion_ausencia * length(bloque$filas)) next
    # Entre dos que predicen igual gana la de menos niveles, como en la columna.
    if (is.null(mejor) || ajuste$cumplimiento > mejor$ajuste$cumplimiento ||
        (ajuste$cumplimiento == mejor$ajuste$cumplimiento &&
           niveles_de(ajuste) < niveles_de(mejor$ajuste))) {
      mejor <- list(ajuste = ajuste, indice = j,
                    n_explicadas = length(explicadas))
    }
  }
  if (is.null(mejor)) return(if (cortado) list(cortado = TRUE))
  mejor$cortado <- cortado
  mejor
}

.hallazgo_faltantes_conjuntos <- function(nombres_grupo, n_ausentes_grupo,
                                          interseccion, n, jaccard, lift,
                                          columnas_texto,
                                          columnas_extra = character(),
                                          condicion = NULL,
                                          determinante_texto = NULL) {
  conteos <- paste0(
    "`", columnas_texto, "`: ", n_ausentes_grupo,
    ifelse(n_ausentes_grupo == 1L, " ausente", " ausentes"),
    collapse = "; "
  )
  tope <- if (length(columnas_extra)) {
    paste0(
      " Hay ", length(columnas_extra),
      if (length(columnas_extra) == 1L) {
        " columna m\u00e1s que falta en esas mismas filas"
      } else {
        " columnas m\u00e1s que faltan en esas mismas filas"
      },
      "; el tope de ", .max_columnas_conjuntos, " no las examin\u00f3."
    )
  } else {
    ""
  }
  ajuste <- condicion$ajuste
  # La regla va en la evidencia y en la sugerencia del bloque, no en un hallazgo
  # aparte: seria el mismo hecho dos veces, y la comparacion de perfiles cuenta
  # los hallazgos por columna y tipo.
  regla <- if (!is.null(ajuste)) {
    paste0(
      " `", determinante_texto, "` predice la presencia de estas columnas en ",
      .medida_ausencia_determinada(ajuste),
      ". La regla explica ", condicion$n_explicadas, " de las ", interseccion,
      " filas del bloque. Las columnas corresponden cuando ",
      .criterio_ausencia_determinada(ajuste, determinante_texto), "."
    )
  } else if (isTRUE(condicion$en_conflicto)) {
    paste0(
      " Otra columna decide d\u00f3nde falta otro bloque que comparte columnas con ",
      "este, y las dos reglas se contradicen: no se publica ninguna."
    )
  } else if (isTRUE(condicion$cortado)) {
    paste0(
      " Ninguna de las ", .max_determinantes_ausencia, " columnas probadas ",
      "predice d\u00f3nde falta el bloque; el tope dej\u00f3 otras sin probar."
    )
  } else {
    ""
  }
  .nuevo_hallazgo(
    paste(nombres_grupo, collapse = ","),
    "faltantes_conjuntos", "ok",
    paste0(
      "La ausencia de estas columnas coincide en las mismas filas. Puede ser ",
      "un bloque que no se carg\u00f3 o columnas que s\u00f3lo se completan ",
      "juntas: la coincidencia describe la estructura de la ausencia y no ",
      "prueba un defecto."
    ),
    paste0(
      conteos, ". Faltan todas en ", interseccion,
      if (interseccion == 1L) " fila" else " filas",
      " (", .formatear_decimal_publicado(100 * interseccion / n, 1L),
      " % de ", n, "); coincidencia ",
      .formatear_decimal_publicado(jaccard, 2L),
      " y ", .formatear_decimal_publicado(lift, 2L),
      " veces lo esperado si las ausencias fueran independientes.", tope, regla
    ),
    if (is.null(ajuste)) {
      paste0(
        "Si la ausencia conjunta es por dise\u00f1o, declarar `aplicabilidad` o ",
        "`columnas_opcionales`; si es un bloque que no se carg\u00f3, completar ",
        "la carga antes de analizar."
      )
    } else {
      formula <- .formula_ausencia_determinada(ajuste, determinante_texto)
      paste0(
        "Si la ausencia conjunta es por dise\u00f1o, declararlo y volver a ",
        "perfilar: `perfilar(datos, aplicabilidad = list(",
        paste0(columnas_texto, " = ", formula, collapse = ", "),
        "))`; si es un bloque que no se carg\u00f3, completar la carga antes ",
        "de analizar."
      )
    },
    n, interseccion, "fila"
  )
}

.hallazgo_ausencia_dependiente <- function(columna, determinante, ajuste,
                                           columna_texto, determinante_texto) {
  if (identical(ajuste$tipo, "tope")) {
    grupo_alto <- paste0(
      "el m\u00e1ximo de `", determinante_texto, "` (",
      .texto_valores_nivel(ajuste$etiqueta_alta), ")"
    )
    grupo_bajo <- "el resto"
  } else {
    grupo_alto <- paste0(
      "`", determinante_texto, "` = ",
      .texto_valores_nivel(ajuste$etiqueta_alta)
    )
    grupo_bajo <- paste0(
      "`", determinante_texto, "` = ",
      .texto_valores_nivel(ajuste$etiqueta_baja)
    )
  }
  .nuevo_hallazgo(
    columna, "ausencia_dependiente", "ok",
    paste0(
      "La ausencia de esta columna no se reparte igual entre los valores de ",
      "otra: falta m\u00e1s en un grupo que en otro. Puede ser un bloque que no ",
      "se carg\u00f3 o una columna que s\u00f3lo se completa en ciertos grupos; ",
      "la asociaci\u00f3n describe la estructura de la ausencia y no prueba un ",
      "defecto."
    ),
    paste0(
      "En ", grupo_alto, " faltan ", ajuste$n_ausentes_alto, " de ",
      ajuste$n_alto, " (",
      .formatear_decimal_publicado(100 * ajuste$proporcion_alta, 1L),
      " %); en ", grupo_bajo, " faltan ", ajuste$n_ausentes_bajo, " de ",
      ajuste$n_bajo, " (",
      .formatear_decimal_publicado(100 * ajuste$proporcion_baja, 1L),
      " %). Diferencia: ",
      .formatear_decimal_publicado(100 * ajuste$diferencia, 1L),
      " puntos porcentuales; cociente de riesgos: ",
      if (is.finite(ajuste$razon)) {
        .formatear_decimal_publicado(ajuste$razon, 2L)
      } else {
        "infinito"
      },
      .evidencia_prueba_ausencia(ajuste, "grupos"),
      ". Medido sobre ", ajuste$n_evaluados,
      if (ajuste$n_evaluados == 1L) " fila con el determinante presente." else
        " filas con el determinante presente."
    ),
    paste0(
      "Revisar si el grupo con m\u00e1s ausencia es un universo distinto; si lo ",
      "es, declararlo con `aplicabilidad` o `columnas_opcionales`. Si la ",
      "ausencia depende del valor -por ejemplo, un registro que se corta al ",
      "llegar a un tope-, documentarlo antes de imputar o de comparar grupos."
    ),
    ajuste$n_evaluados, ajuste$n_afectados, "fila"
  )
}

.hallazgo_ausencia_interaccion <- function(columna, determinante_primero,
                                           determinante_segundo, ajuste,
                                           columna_texto,
                                           determinante_primero_texto,
                                           determinante_segundo_texto) {
  combinacion <- function(texto_determinante, texto_valor) {
    paste0("`", texto_determinante, "` = ", .texto_valores_nivel(texto_valor))
  }
  grupo_alto <- paste(
    combinacion(determinante_primero_texto, ajuste$etiqueta_alta[[1L]]),
    combinacion(determinante_segundo_texto, ajuste$etiqueta_alta[[2L]]),
    sep = " y "
  )
  grupo_bajo <- paste(
    combinacion(determinante_primero_texto, ajuste$etiqueta_baja[[1L]]),
    combinacion(determinante_segundo_texto, ajuste$etiqueta_baja[[2L]]),
    sep = " y "
  )
  .nuevo_hallazgo(
    columna, "ausencia_dependiente", "ok",
    paste0(
      "La ausencia de esta columna depende de la combinaci\u00f3n de dos columnas: ",
      "falta m\u00e1s en una celda que en otra. Puede ser un bloque que no se carg\u00f3 ",
      "o una columna que s\u00f3lo se completa en ciertos grupos; la asociaci\u00f3n ",
      "describe la estructura de la ausencia y no prueba un defecto."
    ),
    paste0(
      "En la combinaci\u00f3n ", grupo_alto, " faltan ", ajuste$n_ausentes_alto,
      " de ", ajuste$n_alto, " (",
      .formatear_decimal_publicado(100 * ajuste$proporcion_alta, 1L),
      " %); en ", grupo_bajo, " faltan ", ajuste$n_ausentes_bajo, " de ",
      ajuste$n_bajo, " (",
      .formatear_decimal_publicado(100 * ajuste$proporcion_baja, 1L),
      " %). Diferencia: ",
      .formatear_decimal_publicado(100 * ajuste$diferencia, 1L),
      " puntos porcentuales; cociente de riesgos: ",
      if (is.finite(ajuste$razon)) {
        .formatear_decimal_publicado(ajuste$razon, 2L)
      } else {
        "infinito"
      },
      .evidencia_prueba_ausencia(
        ajuste,
        paste0("celdas observadas (de ", ajuste$n_celdas, " posibles)")
      ),
      ". Medido sobre ", ajuste$n_evaluados,
      if (ajuste$n_evaluados == 1L) " fila con ambos determinantes presentes." else
        " filas con ambos determinantes presentes."
    ),
    paste0(
      "Revisar si la ausencia depende de la combinaci\u00f3n observada; si es un ",
      "universo distinto, declararlo con `aplicabilidad` o `columnas_opcionales`.",
      " La se\u00f1al no reemplaza la confirmaci\u00f3n de la regla del dato."
    ),
    ajuste$n_evaluados, ajuste$n_afectados, "fila"
  )
}

# El hallazgo de dependencia de una columna, entre sus pruebas, con la correccion
# de `n_pruebas` de la tabla: el simple de mayor efecto de los que pasan, y si no
# hay, la interaccion. `NULL` si ninguna pasa.
.elegir_ajuste_ausencia <- function(pruebas, n_pruebas) {
  elegible <- function(ajuste) {
    is.finite(ajuste$p_valor) &&
      min(1, ajuste$p_valor * n_pruebas) <= .max_p_ajustado_ausencia_dependiente &&
      .efecto_elegible_ausencia(ajuste)
  }
  for (familia in c("simple", "interaccion")) {
    mejor <- NULL
    for (candidato in pruebas) {
      if (!identical(candidato$familia, familia) || !elegible(candidato)) next
      if (is.null(mejor) || candidato$diferencia > mejor$diferencia ||
          (candidato$diferencia == mejor$diferencia &&
           candidato$n_grupos < mejor$n_grupos)) {
        mejor <- candidato
      }
    }
    if (!is.null(mejor)) return(mejor)
  }
  NULL
}

# Que pueden cambiar los topes de la dependencia, para la fila de cobertura.
# Sin ellos cambian tres cosas: los objetivos, porque los bloques y las ausencias
# estructurales que se sacan pueden ser otros; los determinantes, porque una
# columna explicada no lo es; y la cantidad de pruebas de la correccion de
# Bonferroni. Por objetivo:
# * si sin los topes no se examina, su hallazgo sobra;
# * con las pruebas ya hechas, los determinantes que siguen y la correccion de
#   sin los topes se elige de nuevo: si no es el mismo, falta, sobra o cambia;
# * a cada prueba que no se hizo se le pregunta todo menos el p-valor, que con
#   celdas chicas es el de Fisher y es lo que el tope acota: sin el efecto que se
#   le pide no puede haber hallazgo. Si alguna lo tiene, puede faltar o cambiar.
# Una columna que no es candidata -sin ausencias, o con muy pocas- no puede
# tenerlo nunca.
#
# `objetivos`, los que se examinan sin los topes; `examinados`, los que entraron;
# `sin_preparar`, los determinantes que quedaron afuera (`NULL` los que no
# sirven); `examinaba` y `examina`, si un determinante cuenta con los topes y sin
# ellos; `pruebas`, las hechas, y `publicados`, las que se publicaron.
.dependencia_fuera_del_tope <- function(ausentes, objetivos, examinados,
                                        determinantes, sin_preparar, pares,
                                        pares_omitidos, examinaba, examina,
                                        pruebas, publicados, nombres) {
  alcance <- function(cuales, si = NULL) {
    if (length(cuales)) {
      list(.alcance_corte("ausencia_dependiente", nombres[cuales], si = si))
    }
  }
  objetivo_de <- function(x) {
    vapply(x, function(prueba) as.integer(prueba$objetivo), integer(1L))
  }
  publicados_de <- objetivo_de(publicados)
  sobran <- alcance(setdiff(publicados_de, objetivos), "sobra")
  if (!length(objetivos)) return(c(list(), sobran))
  sin_preparar <- Filter(Negate(is.null), sin_preparar)
  preparados <- length(determinantes)
  contaban <- vapply(determinantes, examinaba, logical(1L))
  cuentan <- vapply(determinantes, examina, logical(1L))
  afuera <- !objetivos %in% examinados
  n_todos <- preparados + length(sin_preparar)
  trabajo <- as.numeric(length(ausentes[[objetivos[[1L]]]])) * length(objetivos) *
    (length(pares_omitidos) +
       length(pares) * (any(afuera) || any(cuentan & !contaban)) +
       if (length(sin_preparar)) choose(n_todos, 2) else 0)
  if (trabajo > .TRABAJO_FUERA_DEL_TOPE) return(c(sobran, alcance(objetivos)))
  # Las pruebas ya hechas con un determinante que tambien cuenta sin los topes.
  indice_de <- function(prueba) {
    if (identical(prueba$familia, "simple")) prueba$detalle$indice else {
      c(determinantes[[prueba$par$primero]]$indice,
        determinantes[[prueba$par$segundo]]$indice)
    }
  }
  siguen <- vapply(determinantes[cuentan], `[[`, integer(1L), "indice")
  pruebas <- Filter(function(prueba) all(indice_de(prueba) %in% siguen), pruebas)
  identidad <- function(prueba) {
    if (!is.null(prueba)) list(prueba$familia, prueba$tipo, indice_de(prueba))
  }
  elegidas <- lapply(publicados, identidad)

  if (length(sin_preparar)) {
    clave <- function(par, dets) {
      paste(dets[[par$primero]]$indice, dets[[par$segundo]]$indice)
    }
    vistas <- vapply(pares, clave, character(1L), determinantes)
    todos <- c(determinantes, sin_preparar)
    pares_todos <- .pares_interaccion_ausencia(todos)
    de_antes <- vapply(pares_todos, clave, character(1L), todos) %in% vistas
    pares <- pares_todos[de_antes]
    pares_omitidos <- pares_todos[!de_antes]
    determinantes <- todos
    contaban <- c(contaban, rep(FALSE, length(sin_preparar)))
    cuentan <- c(cuentan, vapply(sin_preparar, examina, logical(1L)))
  }
  de_los_dos <- function(par, cuales) cuales[[par$primero]] && cuales[[par$segundo]]
  pares <- Filter(function(par) de_los_dos(par, cuentan), pares)
  pares_omitidos <- Filter(function(par) de_los_dos(par, cuentan), pares_omitidos)
  hechos <- vapply(pares, de_los_dos, logical(1L), contaban)
  pares_omitidos <- lapply(c(pares_omitidos, pares[!hechos]), .con_grilla_ausencia)
  pares <- lapply(pares[hechos], .con_grilla_ausencia)

  # `piso`, el efecto del que se elige sin esa prueba: con menos no le gana.
  puede_simple <- function(objetivo, dets, piso) {
    filas <- which(ausentes[[objetivo]])
    for (det in determinantes[dets]) {
      if (det$indice == objetivo) next
      for (candidato in det$candidatos) {
        ajuste <- .ajuste_simple_ausencia(filas, det, candidato, con_p = FALSE)
        if (!is.null(ajuste) && ajuste$diferencia >= piso &&
            .efecto_elegible_ausencia(ajuste)) return(TRUE)
      }
    }
    FALSE
  }
  filas <- lapply(ausentes[objetivos], which)
  por_pareja <- function(parejas, cuales, piso) {
    puede <- rep(FALSE, length(objetivos))
    for (par in parejas) {
      faltan <- which(cuales & !puede)
      if (!length(faltan)) break
      conteos <- .conteos_pareja_ausencia(par, filas[faltan])
      if (is.null(conteos)) next
      separan <- which(.separan_ausencia(par, conteos))
      primero <- determinantes[[par$primero]]
      segundo <- determinantes[[par$segundo]]
      for (k in separan) {
        objetivo <- objetivos[[faltan[[k]]]]
        if (objetivo %in% c(primero$indice, segundo$indice)) next
        ajuste <- .determinacion_interaccion_ausencia(
          !ausentes[[objetivo]], par, conteos[, k], con_p = FALSE
        )
        if (is.null(ajuste)) next
        ajuste$familia <- "interaccion"
        if (ajuste$diferencia >= piso[[faltan[[k]]]] &&
            .efecto_elegible_ausencia(ajuste)) puede[[faltan[[k]]]] <- TRUE
      }
    }
    puede
  }

  # Con las pruebas hechas y la correccion de todas.
  n_simples <- sum(vapply(objetivos, function(objetivo) {
    sum(vapply(determinantes[cuentan], function(det) {
      if (det$indice == objetivo) 0L else length(det$candidatos)
    }, integer(1L)))
  }, numeric(1L)))
  con_soporte <- sum(vapply(c(pares, pares_omitidos), function(par) {
    isTRUE(par$cache$soporte)
  }, logical(1L)))
  total <- n_simples + con_soporte * length(objetivos)
  pruebas_de <- objetivo_de(pruebas)
  nuevas <- lapply(objetivos, function(objetivo) {
    .elegir_ajuste_ausencia(pruebas[pruebas_de == objetivo], total)
  })
  antes <- elegidas[match(objetivos, publicados_de)]
  habia <- objetivos %in% publicados_de
  hay <- !vapply(nuevas, is.null, logical(1L))
  otra <- vapply(seq_along(objetivos), function(k) {
    habia[[k]] && hay[[k]] && !identical(antes[[k]], identidad(nuevas[[k]]))
  }, logical(1L))

  # Una interaccion no se publica si hay una dependencia simple, y una simple le
  # gana a cualquier interaccion.
  simple <- vapply(nuevas, function(x) identical(x$familia, "simple"), logical(1L))
  piso <- vapply(nuevas, function(x) if (is.null(x)) 0 else x$diferencia, numeric(1L))
  puede <- vapply(seq_along(objetivos), function(k) {
    dets <- if (afuera[[k]]) cuentan else cuentan & !contaban
    puede_simple(objetivos[[k]], which(dets), if (simple[[k]]) piso[[k]] else 0)
  }, logical(1L))
  mira <- !puede & !simple
  puede <- puede | por_pareja(pares_omitidos, mira, piso)
  if (any(afuera)) puede <- puede | por_pareja(pares, mira & afuera, piso)

  # Una lista vacia, y no `NULL`, que seria no saber nada.
  c(list(), sobran,
    alcance(objetivos[puede | (hay & !habia)], c("falta", "cambia")),
    alcance(objetivos[habia & !hay], c("sobra", "cambia")),
    alcance(objetivos[otra], "cambia"))
}

# La fila de la cobertura que lleva lo que cambia en un diagnostico por un tope de
# otro anterior: la del primero de `topes` que corto. La comparacion nombra ese.
.sumar_corte_ausencia <- function(cobertura, decide, topes) {
  if (!length(decide)) return(cobertura)
  presentes <- topes[vapply(topes, function(tope) {
    tope %in% cobertura$dependencia
  }, logical(1L))]
  if (!length(presentes)) return(cobertura)
  for (i in which(cobertura$dependencia %in% presentes[[1L]])) {
    columnas <- cobertura$columnas[[i]]
    corte <- attr(columnas, "corte", exact = TRUE)
    cobertura$columnas[[i]] <- .con_corte_cobertura(
      columnas, .corte_cobertura(decide = c(corte$decide, decide), otras = corte$otras)
    )
  }
  cobertura
}

.diagnosticar_patrones_ausencia <- function(datos, nombres, resultados,
                                            aplicabilidad_resuelta,
                                            explicadas = character(),
                                            explicadas_determinante = NULL,
                                            nombres_texto = NULL,
                                            marcas = NULL,
                                            fase = c("todo", "conjuntos",
                                                     "dependencia"),
                                            sin_topes = NULL,
                                            medidos = NULL) {
  # `sin_topes`, en la fase de la dependencia: `explicadas` y
  # `explicadas_determinante` como serian sin los topes de los diagnosticos
  # anteriores, o `NA` si no se sabe. `NULL`, las mismas. `medidos`, los
  # determinantes ya preparados, que comparte con la ausencia estructural.
  fase <- match.arg(fase)
  if (is.null(medidos)) medidos <- new.env(parent = emptyenv())
  hacer_conjuntos <- !identical(fase, "dependencia")
  hacer_dependencia <- !identical(fase, "conjuntos")
  vacio <- list(
    hallazgos = list(), cobertura = .cobertura_diagnosticos_vacia(),
    conjuntas_cubiertas = character(), cubiertas_sin_tope = character(),
    corte_previo = list()
  )
  n <- nrow(datos)
  if (!n || !length(nombres)) return(vacio)
  if (is.null(nombres_texto)) nombres_texto <- .marcar_utf8_textos(nombres)
  nombres_operativos <- .nombres_para_operar(nombres)
  declaradas <- .nombres_para_operar(aplicabilidad_resuelta$reglas$columna)
  explicadas <- unique(.nombres_para_operar(explicadas))
  # Las marcas de `aplicar()` no son objetivo ni determinante, por su posicion.
  posicion_marca <- seq_along(nombres) %in%
    .posiciones_marcas_limpieza(marcas, nombres)
  # Una columna que participa de un bloque conjunto se saca como objetivo para
  # no repetir el bloque como dependencia. Como determinante no se saca: si su
  # ausencia esta contenida en la de otra, el bloque es una implicacion y la
  # dependencia del otro extremo sigue siendo el hallazgo que explica el hecho.
  if (is.null(explicadas_determinante)) {
    explicadas_determinante <- explicadas
  } else {
    explicadas_determinante <- unique(
      .nombres_para_operar(explicadas_determinante)
    )
  }

  ausentes <- vector("list", length(nombres))
  no_atomicas <- character()
  for (i in seq_along(nombres)) {
    mascara <- .mascara_ausencia_columna(
      datos[[i]], resultados[[i]]$faltantes_disfrazados, n
    )
    if (is.null(mascara)) {
      no_atomicas <- c(no_atomicas, nombres[[i]])
    } else {
      ausentes[[i]] <- mascara
    }
  }

  hallazgos <- list()
  cobertura <- .cobertura_diagnosticos_vacia()

  # Las filas vacias se miden siempre: no dependen de un minimo de columnas ni
  # de que la tabla sea ancha. Una sola fila sin valores es un hecho, no una
  # tendencia.
  vacias <- if (hacer_conjuntos) {
    .filas_vacias_perfil(datos, n)
  } else {
    integer()
  }
  # En `perfilar_por()` la rebanada no tiene la columna de agrupacion: una fila
  # puede estar vacia dentro del grupo y tener el grupo en la tabla entera. La
  # tabla entera ya decidio que filas estan vacias; aca solo se conservan esas.
  if (hacer_conjuntos && length(vacias)) {
    del_contexto <- .CONTEXTO_POR$filas_vacias_tabla
    if (!is.null(del_contexto) && length(del_contexto) == n) {
      vacias <- vacias[del_contexto[vacias]]
    }
  }
  if (hacer_conjuntos && length(vacias)) {
    aviso <- .nuevo_hallazgo(
      NA_character_, "filas_vacias", "error",
      paste0(
        "La tabla tiene filas sin ning\u00fan valor. No aportan a ning\u00fan ",
        "an\u00e1lisis y, si son un artefacto de carga, conviene quitarlas del ",
        "origen antes de perfilar."
      ),
      paste0(
        length(vacias), if (length(vacias) == 1L) " fila vac\u00eda de " else
          " filas vac\u00edas de ", n,
        " (", .formatear_decimal_publicado(100 * length(vacias) / n, 1L),
        " %)."
      ),
      paste0(
        "Revisar el origen de esas filas y corregir la carga. El plan de ",
        "limpieza no propone eliminarlas: conservarlas o marcarlas es una ",
        "decisi\u00f3n de quien conoce el dato."
      ),
      n, length(vacias), "fila"
    )
    hallazgos[[length(hallazgos) + 1L]] <-
      .con_filas_de_ausencia(aviso, vacias)
  }

  n_ausentes <- vapply(
    ausentes, function(m) if (is.null(m)) NA_integer_ else sum(m), integer(1L)
  )
  # Candidata: tiene algo presente y algo ausente, no es casi siempre vacia y
  # no fue declarada ni explicada por otro diagnostico. Las columnas declaradas
  # no se examinan: el usuario ya dijo que su ausencia no es un defecto.
  candidata <- !is.na(n_ausentes) &
    n_ausentes >= .min_ausentes_conjuntos &
    n_ausentes >= n * .min_prop_ausencia_conjuntos &
    n_ausentes <= n * .max_prop_ausencia_conjuntos &
    !(nombres_operativos %in% declaradas) &
    !posicion_marca
  indices <- which(candidata & !(nombres_operativos %in% explicadas))
  # Los objetivos y los determinantes que se sacan sin los topes de antes.
  se_sabe <- !identical(sin_topes, NA)
  sin_topes <- if (is.list(sin_topes)) lapply(sin_topes, .nombres_para_operar) else {
    list(explicadas = explicadas, determinante = explicadas_determinante)
  }
  otros_objetivos <- which(candidata & !(nombres_operativos %in% sin_topes$explicadas))
  igual_que_sin_topes <- !hacer_dependencia || hacer_conjuntos || (
    se_sabe && identical(indices, otros_objetivos) &&
      setequal(sin_topes$determinante, explicadas_determinante)
  )

  if (hacer_conjuntos && n < .min_filas_ausencia_estructural &&
      length(indices)) {
    cobertura <- rbind(cobertura, .cobertura_patron_ausencia(
      "faltantes_conjuntos", paste(nombres[indices], collapse = ", "),
      paste0(
        "No se buscaron faltantes conjuntos: la tabla tiene ", n,
        if (n == 1L) " fila y se necesitan al menos " else
          " filas y se necesitan al menos ", .min_filas_ausencia_estructural,
        " para que una coincidencia de ausencias signifique algo."
      ),
      "Perfilar una tabla con m\u00e1s filas si interesa esta se\u00f1al.",
      columnas = nombres[indices]
    ))
  }
  if (hacer_dependencia && n < .min_filas_ausencia_estructural &&
      length(indices)) {
    cobertura <- rbind(cobertura, .cobertura_patron_ausencia(
      "ausencia_dependiente", paste(nombres[indices], collapse = ", "),
      paste0(
        "No se busc\u00f3 dependencia de la ausencia: la tabla tiene ", n,
        if (n == 1L) " fila y se necesitan al menos " else
          " filas y se necesitan al menos ", .min_filas_ausencia_estructural,
        " para comparar grupos."
      ),
      "Perfilar una tabla con m\u00e1s filas si interesa esta se\u00f1al.",
      columnas = nombres[indices]
    ))
  }

  if (hacer_conjuntos && length(no_atomicas) && length(indices)) {
    cobertura <- rbind(cobertura, .cobertura_patron_ausencia(
      "faltantes_conjuntos", paste(no_atomicas, collapse = ", "),
      paste0(
        "No se buscaron faltantes conjuntos en ", length(no_atomicas),
        if (length(no_atomicas) == 1L) {
          " columna que no es un vector at\u00f3mico: la coincidencia se mide celda a celda."
        } else {
          " columnas que no son vectores at\u00f3micos: la coincidencia se mide celda a celda."
        }
      ),
      "No corresponde resolverlo; queda declarado."
    ))
  }

  if (n < .min_filas_ausencia_estructural ||
      (!length(indices) && igual_que_sin_topes)) {
    vacio$hallazgos <- hallazgos
    vacio$cobertura <- cobertura
    return(vacio)
  }

  indices_extra <- integer()
  bloques_completos <- NULL
  if (hacer_conjuntos && length(indices) > .max_columnas_conjuntos) {
    indices_extra <- .fuera_del_tope(indices, .max_columnas_conjuntos)
    recortadas <- nombres[indices_extra]
    bloques_completos <- .bloques_faltantes_conjuntos(
      ausentes, indices, n_ausentes, n, vacias
    )
    indices <- indices[seq_len(.max_columnas_conjuntos)]
    cobertura <- rbind(cobertura, .cobertura_patron_ausencia(
      "faltantes_conjuntos", paste(recortadas, collapse = ", "),
      paste0(
        "No se buscaron faltantes conjuntos en ", length(recortadas),
        if (length(recortadas) == 1L) {
          " columna: la tabla de patrones se detiene en "
        } else {
          " columnas: la tabla de patrones se detiene en "
        },
        .max_columnas_conjuntos,
        " para acotar el costo, y pueden compartir el patr\u00f3n de las examinadas."
      ),
      "Perfilar por subconjuntos de columnas si interesa examinarlas todas.",
      columnas = recortadas,
      dependencia = "max_columnas_conjuntos",
      corte = .corte_cobertura(decide = .conjuntos_fuera_del_tope(
        .bloques_faltantes_conjuntos(ausentes, indices, n_ausentes, n, vacias),
        bloques_completos, nombres
      ))
    ))
  }

  # --- Faltantes conjuntos -------------------------------------------------

  bloques <- if (hacer_conjuntos) {
    .bloques_faltantes_conjuntos(ausentes, indices, n_ausentes, n, vacias)
  } else list()
  # Un identificador no decide donde falta un bloque: `id >= 31` solo dice que el
  # bloque estaba al principio de la carga. Es la misma exclusion que la ausencia
  # dependiente (`.preparar_dependencia_ausencia()`).
  excluir_determinante <- vapply(seq_along(nombres), function(j) {
    r <- resultados[[j]]
    isTRUE(posicion_marca[j]) || (!is.null(r) && (
      isTRUE(r$casi_clave$es_casi_clave) ||
        isTRUE(.decision_identificador_numerico(r$fila)$posible)))
  }, logical(1L))
  condiciones <- lapply(bloques, function(bloque) {
    .condicion_faltantes_conjuntos(
      datos, nombres, ausentes, bloque, excluir_determinante, medidos
    )
  })
  # Una columna en dos bloques no puede recibir dos reglas distintas: las dos
  # lineas de `aplicabilidad` se contradicen. Ninguna de las dos se publica.
  regla_de <- function(k) {
    c <- condiciones[[k]]
    if (is.null(c$ajuste)) NA_character_ else
      paste(c$indice, .formula_ausencia_determinada(c$ajuste, "x"))
  }
  reglas <- vapply(seq_along(bloques), regla_de, character(1L))
  for (j in unique(unlist(lapply(bloques, `[[`, "indices")))) {
    en <- which(vapply(bloques, function(b) j %in% b$indices, logical(1L)) &
                  !is.na(reglas))
    if (length(unique(reglas[en])) > 1L) {
      for (k in en) condiciones[[k]] <- list(cortado = FALSE, en_conflicto = TRUE)
    }
  }
  for (k in seq_along(bloques)) {
    bloque <- bloques[[k]]
    columnas_extra <- nombres[indices_extra[vapply(
      indices_extra, function(j) all(ausentes[[j]][bloque$filas]), logical(1L)
    )]]
    nombres_grupo <- nombres[bloque$indices]
    condicion <- condiciones[[k]]
    hallazgos[[length(hallazgos) + 1L]] <- .con_filas_de_ausencia(
      .hallazgo_faltantes_conjuntos(
        nombres_grupo, n_ausentes[bloque$indices], bloque$interseccion, n,
        bloque$jaccard, bloque$lift, nombres_texto[bloque$indices],
        columnas_extra, condicion = condicion,
        determinante_texto = if (!is.null(condicion$indice)) {
          nombres_texto[[condicion$indice]]
        }
      ),
      bloque$filas,
      columnas = nombres_grupo
    )
  }

  conjuntas_cubiertas <- nombres[.cubiertas_por_bloques(bloques, ausentes)]

  if (!hacer_dependencia) {
    return(list(
      hallazgos = hallazgos, cobertura = cobertura,
      conjuntas_cubiertas = conjuntas_cubiertas,
      cubiertas_sin_tope = if (is.null(bloques_completos)) conjuntas_cubiertas else {
        nombres[.cubiertas_por_bloques(bloques_completos, ausentes)]
      }
    ))
  }

  # --- Ausencia dependiente de otra columna --------------------------------

  excluidas_objetivo <- unique(c(
    .nombres_para_operar(explicadas),
    .nombres_para_operar(conjuntas_cubiertas)
  ))
  excluidas_determinante <- .nombres_para_operar(explicadas_determinante)
  indices_dependencia <- indices[
    !(nombres_operativos[indices] %in% excluidas_objetivo)
  ]
  # Las filas de los topes se publican con lo que el corte pudo esconder, que se
  # sabe al final.
  topes <- .cobertura_diagnosticos_vacia()
  objetivos_todos <- if (hacer_conjuntos) indices_dependencia else otros_objetivos
  if (length(indices_dependencia) > .max_columnas_dependiente) {
    recortadas <- nombres[
      .fuera_del_tope(indices_dependencia, .max_columnas_dependiente)
    ]
    indices_dependencia <- indices_dependencia[
      seq_len(.max_columnas_dependiente)
    ]
    topes <- rbind(topes, .cobertura_patron_ausencia(
      "ausencia_dependiente", paste(recortadas, collapse = ", "),
      paste0(
        "No se busc\u00f3 dependencia de la ausencia en ", length(recortadas),
        if (length(recortadas) == 1L) {
          " columna: el examen es de a pares y se detiene en "
        } else {
          " columnas: el examen es de a pares y se detiene en "
        },
        .max_columnas_dependiente,
        " para acotar el costo."
      ),
      "Perfilar por subconjuntos de columnas si interesa examinarlas todas.",
      columnas = recortadas,
      # El tope interno que corto el examen, como la dependencia.
      dependencia = "max_columnas_dependiente"
    ))
  }

  determinantes <- list()
  sin_preparar <- integer()
  for (j in seq_along(nombres)) {
    if (length(determinantes) >= .max_determinantes_dependiente) {
      topes <- rbind(topes, .cobertura_patron_ausencia(
        "ausencia_dependiente", NA_character_,
        paste0(
          "Se examinaron ", .max_determinantes_dependiente,
          if (.max_determinantes_dependiente == 1L) {
            " columna como posible determinante de la ausencia y el resto no se prob\u00f3."
          } else {
            " columnas como posibles determinantes de la ausencia y el resto no se prob\u00f3."
          }
        ),
        "Perfilar por subconjuntos de columnas si interesa probarlas todas.",
        columnas = character(),
        dependencia = "max_determinantes_dependiente"
      ))
      sin_preparar <- seq.int(j, length(nombres))
      break
    }
    preparado <- .preparar_dependencia_ausencia(
      datos[[j]], nombres[[j]], n, resultados[[j]]
    )
    if (!is.null(preparado)) {
      preparado$indice <- j
      determinantes[[length(determinantes) + 1L]] <- preparado
    }
  }

  # Se guardan todas las tablas con soporte antes de elegir los extremos. Asi
  # la cantidad de pruebas no depende de que una diferencia grande haya ganado
  # la seleccion previa, y el ajuste de Bonferroni cubre simples e interacciones
  # en una sola familia por tabla.
  pruebas <- list()
  n_candidatos_prueba <- 0L
  for (objetivo in indices_dependencia) {
    filas_objetivo <- which(ausentes[[objetivo]])
    for (det in determinantes) {
      if (det$indice == objetivo) next
      if (nombres_operativos[[det$indice]] %in% excluidas_determinante ||
          posicion_marca[[det$indice]]) next
      for (candidato in det$candidatos) {
        n_candidatos_prueba <- n_candidatos_prueba + 1L
        ajuste <- .ajuste_simple_ausencia(filas_objetivo, det, candidato)
        if (is.null(ajuste)) next
        ajuste$familia <- "simple"
        ajuste$objetivo <- objetivo
        pruebas[[length(pruebas) + 1L]] <- ajuste
      }
    }
  }

  # La interaccion es la segunda lectura del mismo indicador de ausencia. Se
  # cuentan todas las parejas con soporte, aunque luego solo se publique una si
  # ninguna dependencia simple pasa los dos filtros.
  pares <- .pares_interaccion_ausencia(determinantes)
  pares_omitidos <- list()
  if (length(pares) > .max_pares_interaccion_ausencia) {
    omitidas <- length(pares) - .max_pares_interaccion_ausencia
    topes <- rbind(topes, .cobertura_patron_ausencia(
      "ausencia_dependiente", NA_character_,
      paste0(
        "Se examinaron ", .max_pares_interaccion_ausencia,
        " parejas de determinantes y se omitieron ", omitidas,
        " de las ", length(pares),
        " parejas posibles para acotar el costo; el orden prioriza las grillas ",
        "con menos combinaciones."
      ),
      "Perfilar por subconjuntos de columnas si interesa probar todas las parejas.",
      columnas = character(),
      dependencia = "max_pares_interaccion_ausencia"
    ))
    pares_omitidos <- .fuera_del_tope(pares, .max_pares_interaccion_ausencia)
    pares <- pares[seq_len(.max_pares_interaccion_ausencia)]
  }
  pares <- lapply(pares, .con_grilla_ausencia)
  if (length(pares) && length(indices_dependencia)) {
    conteos_pares <- lapply(
      pares, .conteos_pareja_ausencia, lapply(ausentes[indices_dependencia], which)
    )
    separan <- lapply(seq_along(pares), function(k) {
      if (!is.null(conteos_pares[[k]])) {
        .separan_ausencia(pares[[k]], conteos_pares[[k]])
      }
    })
    for (objetivo in indices_dependencia) {
      ausente_objetivo <- ausentes[[objetivo]]
      for (indice_par in seq_along(pares)) {
        par <- pares[[indice_par]]
        primero <- determinantes[[par$primero]]
        segundo <- determinantes[[par$segundo]]
        if (nombres_operativos[[primero$indice]] %in% excluidas_determinante ||
            nombres_operativos[[segundo$indice]] %in% excluidas_determinante ||
            posicion_marca[[primero$indice]] || posicion_marca[[segundo$indice]]) {
          next
        }
        if (isTRUE(par$cache$soporte)) {
          n_candidatos_prueba <- n_candidatos_prueba + 1L
        }
        # Si el objetivo es uno de los determinantes, la interseccion ya exige
        # que ese objetivo este presente; no puede aportar una ausencia en esas
        # celdas y probarla solo repite una tabulacion vacia.
        if (objetivo == primero$indice || objetivo == segundo$indice) next
        if (!isTRUE(par$cache$soporte)) next
        cual <- match(objetivo, indices_dependencia)
        if (!isTRUE(separan[[indice_par]][[cual]])) next
        ajuste <- .determinacion_interaccion_ausencia(
          !ausente_objetivo, par, conteos_pares[[indice_par]][, cual]
        )
        if (is.null(ajuste)) next
        ajuste$familia <- "interaccion"
        ajuste$objetivo <- objetivo
        ajuste$par <- par
        pruebas[[length(pruebas) + 1L]] <- ajuste
      }
    }
  }

  n_pruebas <- n_candidatos_prueba
  for (i in seq_along(pruebas)) {
    pruebas[[i]]$p_ajustado <- min(1, pruebas[[i]]$p_valor * n_pruebas)
    pruebas[[i]]$n_pruebas <- n_pruebas
  }
  objetivo_de <- vapply(pruebas, function(x) as.integer(x$objetivo), integer(1L))
  elegidos <- lapply(indices_dependencia, function(objetivo) {
    .elegir_ajuste_ausencia(pruebas[objetivo_de == objetivo], n_pruebas)
  })
  # Primero los simples y despues las interacciones, como se publican.
  de_familia <- function(familia) {
    which(vapply(elegidos, function(x) identical(x$familia, familia), logical(1L)))
  }

  for (k in de_familia("simple")) {
    objetivo <- indices_dependencia[[k]]
    mejor <- elegidos[[k]]
    filas <- which(ausentes[[objetivo]] & mejor$detalle$usable)
    hallazgos[[length(hallazgos) + 1L]] <- .con_filas_de_ausencia(
      .hallazgo_ausencia_dependiente(
        nombres[[objetivo]], mejor$detalle$nombre, mejor,
        nombres_texto[[objetivo]],
        nombres_texto[[mejor$detalle$indice]]
      ),
      filas
    )
  }

  for (k in de_familia("interaccion")) {
    objetivo <- indices_dependencia[[k]]
    mejor <- elegidos[[k]]
    primero <- determinantes[[mejor$par$primero]]
    segundo <- determinantes[[mejor$par$segundo]]
    hallazgo <- .hallazgo_ausencia_interaccion(
      nombres[[objetivo]], primero$nombre, segundo$nombre, mejor,
      nombres_texto[[objetivo]], nombres_texto[[primero$indice]],
      nombres_texto[[segundo$indice]]
    )
    filas <- which(ausentes[[objetivo]] & primero$usable & segundo$usable)
    hallazgo <- .con_filas_de_ausencia(hallazgo, filas,
                                        columnas = c(
                                          nombres[[objetivo]], primero$nombre,
                                          segundo$nombre
                                        ))
    hallazgo$trazabilidad[[1L]]$columna_objetivo <- nombres[[objetivo]]
    hallazgo$trazabilidad[[1L]]$tipo_dependencia <- "interaccion"
    hallazgos[[length(hallazgos) + 1L]] <- hallazgo
  }

  corte_previo <- list()
  if (nrow(topes) || !igual_que_sin_topes) {
    examina <- function(excluidas) {
      function(det) {
        !nombres_operativos[[det$indice]] %in% excluidas &&
          !posicion_marca[[det$indice]]
      }
    }
    decide <- if (!se_sabe) list(.alcance_corte("ausencia_dependiente")) else {
      .dependencia_fuera_del_tope(
        ausentes, objetivos_todos, examinados = indices_dependencia,
        determinantes = determinantes, sin_preparar = lapply(
          sin_preparar, function(j) {
            preparado <- .preparar_dependencia_ausencia(
              datos[[j]], nombres[[j]], n, resultados[[j]]
            )
            if (!is.null(preparado)) preparado$indice <- j
            preparado
          }
        ),
        pares = pares, pares_omitidos = pares_omitidos,
        examinaba = examina(excluidas_determinante),
        examina = examina(sin_topes$determinante), pruebas = pruebas,
        publicados = Filter(Negate(is.null), elegidos), nombres = nombres
      )
    }
    if (nrow(topes)) {
      topes$columnas <- I(lapply(
        topes$columnas, .con_corte_cobertura, .corte_cobertura(decide = decide)
      ))
      cobertura <- rbind(cobertura, topes)
    } else corte_previo <- decide
  }

  list(
    hallazgos = hallazgos, cobertura = cobertura,
    conjuntas_cubiertas = conjuntas_cubiertas,
    cubiertas_sin_tope = conjuntas_cubiertas, corte_previo = corte_previo
  )
}
