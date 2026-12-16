# Que prueba de la tabla una muestra de sus filas, para `comparar_perfiles()`.
#
# Una proporcion leida en una muestra no es la de la tabla: es la de las filas
# leidas, y la tabla puede tener otra. Medido: la misma tabla de 40 filas con un
# valor cambiado en otra columna, leida de a 13, sacaba de la muestra una fila y
# entraba otra, y un formato que no cambio pasaba de 10 a 11 de 13 (`modificado`,
# 7,7 puntos). La muestra se sortea por la huella de las filas, asi que cuantos
# casos trae de los que hay en la tabla sigue la hipergeometrica: de ahi sale
# entre que proporciones puede estar la tabla, sin aproximar, tambien con pocas
# filas y con una muestra que es casi toda la tabla.

# Lo menos y lo mas que puede ser en la tabla la proporcion que una lectura midio
# en sus `lectura$leidos` valores, si quedaron `lectura$sin_leer` filas. Con cada
# cota, ver lo que se vio tiene probabilidad mayor que `cola`. Las filas sin leer
# cuentan todas como un valor: si alguna es un ausente, la cota es mas ancha, no
# mas angosta. `minimo` y `maximo` son la misma, salvo que el perfil no diga la
# cuenta exacta.
.proporcion_en_la_tabla_deriva <- function(minimo, maximo, lectura, cola) {
  leidos <- lectura$leidos
  if (!isTRUE(lectura$sin_leer > 0)) return(c(minimo, maximo))
  total <- leidos + lectura$sin_leer
  # La proporcion del perfil por su denominador es un entero, salvo la coma
  # flotante.
  menos <- max(0, floor(minimo * leidos + 1e-6))
  mas <- min(leidos, ceiling(maximo * leidos - 1e-6))
  # La primera cuenta de la tabla, entre `desde` y `hasta`, que cumple `cumple`,
  # que es falso hasta una y cierto desde ahi.
  primero <- function(desde, hasta, cumple) {
    while (desde < hasta) {
      medio <- floor((desde + hasta) / 2)
      if (cumple(medio)) hasta <- medio else desde <- medio + 1
    }
    desde
  }
  abajo <- primero(menos, menos + lectura$sin_leer, function(en_la_tabla) {
    stats::phyper(menos - 1, en_la_tabla, total - en_la_tabla, leidos,
                  lower.tail = FALSE) > cola
  })
  arriba <- primero(mas, mas + lectura$sin_leer + 1, function(en_la_tabla) {
    en_la_tabla > mas + lectura$sin_leer ||
      stats::phyper(mas, en_la_tabla, total - en_la_tabla, leidos) <= cola
  }) - 1
  c(abajo, arriba) / total
}

# La probabilidad de cada cola para que dos intervalos que no se tocan sean tan
# raros como `.Z_RUIDO_DERIVA` errores tipicos de la diferencia, que es el nivel
# del resto de la deriva. Si una sola lectura es una muestra, es la de ese
# valor; si lo son las dos, que fallen a la vez es mas raro que que falle una.
.cola_de_las_lecturas_deriva <- function(lectura_a, lectura_b) {
  error <- vapply(list(lectura_a, lectura_b), function(x) {
    if (!isTRUE(x$sin_leer > 0)) return(0)
    sqrt(x$sin_leer / ((x$leidos + x$sin_leer - 1) * x$leidos))
  }, numeric(1L))
  if (!any(error > 0)) return(0)
  stats::pnorm(-.Z_RUIDO_DERIVA * sqrt(sum(error^2)) / sum(error))
}

# Si el cambio de una proporcion entre dos lecturas es de las tablas y no de las
# filas que cada una leyo: las proporciones que puede tener una tabla y las que
# puede tener la otra no se tocan, en el sentido de `delta`. Con las dos tablas
# leidas enteras, siempre. `lectura` es `leidos`, los valores que entraron en la
# proporcion, y `sin_leer`, las filas de la tabla que no se leyeron. Devuelve
# `probado` y, si no, el motivo para la descripcion de la fila.
.cambio_de_la_tabla_deriva <- function(antes, ahora, delta, lectura_a, lectura_b) {
  si <- list(probado = TRUE, motivo = NA_character_)
  if (!isTRUE(lectura_a$sin_leer > 0) && !isTRUE(lectura_b$sin_leer > 0)) return(si)
  cola <- .cola_de_las_lecturas_deriva(lectura_a, lectura_b)
  a <- .proporcion_en_la_tabla_deriva(antes$minimo, antes$maximo, lectura_a, cola)
  b <- .proporcion_en_la_tabla_deriva(ahora$minimo, ahora$maximo, lectura_b, cola)
  if (isTRUE(if (delta > 0) b[[1L]] > a[[2L]] else a[[1L]] > b[[2L]])) return(si)
  leyo <- function(lectura, cotas, nombre) {
    if (!isTRUE(lectura$sin_leer > 0)) {
      return(paste0("la lectura ", nombre, " ley\u00f3 la tabla entera"))
    }
    paste0(
      "con los ", .texto_numero_deriva(lectura$leidos), " valores que ley\u00f3 la",
      " lectura ", nombre, " su tabla puede tener ",
      .proporcion_entre_deriva(list(minimo = cotas[[1L]], maximo = cotas[[2L]]))
    )
  }
  list(probado = FALSE, motivo = paste0(
    "la diferencia cabe en lo que cambia una muestra de las mismas filas a",
    " otra: ", leyo(lectura_a, a, "anterior"), "; ", leyo(lectura_b, b, "nueva")
  ))
}
