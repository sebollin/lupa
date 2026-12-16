# Cada accion del plan sobre una tabla con ausencia declarada, contra la misma
# accion sobre la gemela: la tabla con `NA` en esas celdas. Declara `"S/D"` y
# `-999`.

gemela_plan <- function(d) {
  d[] <- lapply(d, function(x) {
    texto <- tolower(trimws(as.character(x)))
    x[texto %in% c("s/d", "-999", "-999,00")] <- NA
    if (is.factor(x)) droplevels(x) else x
  })
  d
}

tablas_plan <- function() {
  t <- function(...) data.frame(..., stringsAsFactors = FALSE, check.names = FALSE)
  # `estado` es la columna que lee la regla: dos filas de cada tabla la tienen
  # declarada ausente, y otras dos quedan fuera.
  con_estado <- function(d) {
    n <- nrow(d)
    d$estado <- rep("alta", n)
    d$estado[c(n - 1L, n)] <- c("S/D", "s/d")
    d$estado[c(n - 3L, n - 2L)] <- "baja"
    d
  }
  nums <- c(seq(10, 60, length.out = 40), 900, 950, -999, -999, 901, 902, 903, 904)
  acentos <- "Jos\u00e9"
  roto <- rawToChar(as.raw(c(0x4a, 0x6f, 0x73, 0xc3, 0x83, 0xc2, 0xa9)))
  Encoding(roto) <- "UTF-8"
  lapply(list(
    filas = t(x = c("S/D", NA, "b", "S/D", "c", "d", "c", "e"),
              y = c(1, 1, 3, 1, 5, 6, 5, 8)),
    filas_numero = t(x = c(-999, NA, 3, 4, 4, 5, 6, 7),
                     y = c("a", "a", "b", "c", "c", "d", "e", "f")),
    columnas = t(x = c("S/D", "a", "b", "c", "a", "d", "e", "f"),
                 y = c(NA, "a", "b", "c", "a", "d", "e", "f"), z = 1:8),
    clave = t(x = c(-999, 1, 1, 2, -999, 3, 4, 5), y = 1:8),
    constante = t(x = c(rep("u", 5), "S/D", "u", "u"), y = 1:8),
    ausentes = t(x = c("a", NA, "S/D", "b", "c", NA, "S/D", "d"), y = 1:8),
    ausentes_numero = t(x = c(1, NA, -999, 4, 9, NA, -999, 7), y = letters[1:8]),
    atipicos = t(x = nums, y = seq_along(nums)),
    espacios = t(x = c("a ", " S/D ", " b", "c", "d", "e ", "f", " g"), y = 1:8),
    invisibles = t(x = c("a\u200b", "S/D", "b\u00a0c", "c", "d", "e\u200b",
                         "f\u00a0g", "h"), y = 1:8),
    caja = t(x = c("Juan", "JUAN", "juan", "Ana", "ana", "S/D", "s/d", "Ana"),
             y = 1:8),
    entidades = t(x = c("a&amp;b", "S/D", "c&eacute;", "d", "e", "f&amp;g", "h",
                        "i"), y = 1:8),
    separadores = t(x = c("a\nb", "S/D", "c", "d", "e\nf", "\ns/d", "h\ni", "j"),
                    y = 1:8),
    codificacion = t(x = c(roto, "S/D", acentos, "Ana", "Luis", roto, "Eva",
                           "Sol"), y = 1:8),
    numero = t(x = c("1,5", "S/D", "2,25", "3,75", "4,5", "5,5", "6,5", "7,5"),
               y = 1:8),
    tipo = t(x = c("2020-01-02", "S/D", "2020-01-03", "2020-02-04", "2021-05-06",
                   "2021-05-07", "2021-06-08", "2021-07-09"), y = 1:8),
    # Dos formatos, los dos confirmados por dias mayores que doce.
    fecha = t(x = c("2020-01-22", "S/D", "23/01/2020", "2020-02-24", "25/05/2021",
                    "2021-05-27", "28/06/2021", "2021-07-29"), y = 1:8),
    entero_cadena = t(x = c("11", "S/D", "12", "13", "11", "15", "13", "17"),
                      y = 1:8),
    entero = t(x = c("11", "-999", "12", "13", "14", "15", "16", "17"), y = 1:8),
    dependencia = t(x = c(rep("01", 6), rep("02", 6), "01", "S/D", "02", "01"),
                    y = c(rep("Sur", 6), rep("Norte", 6), "S/D", "S/D", NA, "Sur"))
  ), con_estado)
}

# Las estrategias que conoce el ejecutor, leidas de su codigo: lo que compara con
# `estrategia`. Una estrategia nueva aparece sola.
catalogo_ejecutor <- function() {
  espacio <- asNamespace("lupa")
  halladas <- character()
  recorrer <- function(e) {
    if (is.call(e)) {
      funcion <- if (is.name(e[[1L]])) as.character(e[[1L]]) else ""
      if (funcion %in% c("identical", "%in%", "startsWith", "==") &&
          length(e) == 3L && identical(e[[2L]], quote(estrategia))) {
        halladas <<- c(halladas, eval(e[[3L]], espacio))
      }
      for (parte in as.list(e)) if (!missing(parte)) recorrer(parte)
    }
  }
  recorrer(body(get(".ejecutar_accion", espacio)))
  unique(halladas)
}

# Lo que dos acciones esperan del usuario para poder correr.
configurar_plan <- function(plan) {
  for (i in seq_len(nrow(plan))) {
    if (plan$estrategia[[i]] == "convertir_segun_diccionario") {
      # Nombra tambien la declarada, que no es de esta accion.
      plan$parametros[[i]]$diccionario <- c(
        JUAN = "Juan", juan = "Juan", ana = "Ana", "S/D" = "Sin dato",
        "s/d" = "Sin dato"
      )
    } else if (plan$estrategia[[i]] == "conservar_mas_completa") {
      plan$parametros[[i]]$clave <- "x"
    } else next
    plan$estado[[i]] <- "lista"
  }
  plan
}

# El plan con la declaracion y el de la gemela, con las mismas reglas.
planes_gemelos <- function(datos, regla, ..., proteger = FALSE) {
  args <- list(fecha = "2026-01-15", proteger_datos_personales = proteger, ...)
  if (regla) args$aplicabilidad <- list(x = ~ estado != "baja")
  callar <- function(x) suppressWarnings(suppressMessages(x))
  plan <- function(d, ...) callar(planificar_limpieza(
    callar(do.call(perfilar, c(list(d), args, list(...)))), d
  ))
  list(declarada = configurar_plan(plan(
         datos, cadenas_ausencia = "s/d", sentinelas_numericos = -999
       )), gemela = configurar_plan(plan(gemela_plan(datos))), datos = datos)
}

# Una accion sola, o varias. Lo que toco: las filas que quedan, las marcas, las
# columnas retiradas y los valores que cambiaron.
aplicar_una <- function(plan, i, datos) {
  plan$aplicar <- seq_len(nrow(plan)) %in% i
  r <- suppressWarnings(suppressMessages(
    aplicar(plan, datos, permitir_eliminacion = TRUE)
  ))
  list(datos = r$datos, registro = as.data.frame(r$registro))
}
