# Que hay en los textos que el tope de largo deja afuera.

# La tabla para clasificar los datos personales. Los textos largos entran todos,
# que es lo que decide si la columna se protege, pero no enteros: un valor es un
# correo, un documento o una fecha por su forma de punta a punta, sin los
# espacios del borde, y esas formas son cortas. Un correo con diez mil espacios
# detras es el correo; de un documento de paginas alcanzan el comienzo y el final,
# que ya no son ninguna de ellas. Lo que haya adentro no cuenta, como en un texto
# corto: la columna se protege si sus valores son personales, no si los mencionan.
.datos_para_clasificar <- function(datos, datos_texto_caro, resultados) {
  for (i in seq_along(resultados)) {
    largo <- resultados[[i]]$texto_largo
    if (!isTRUE(largo$n_valores > 0L)) next
    valores <- as.character(datos[[i]])
    valores[largo$mascara] <- .extremos_para_clasificar(valores[largo$mascara])
    datos_texto_caro[[i]] <- valores
  }
  datos_texto_caro
}

# Caracteres de cada punta: entre las dos pasan por mucho el largo de un correo.
.CARACTERES_PUNTA_CLASIFICAR <- 500L

.extremos_para_clasificar <- function(x) {
  x <- .recortar_borde_texto(x)
  n <- .nchar_texto_seguro(x)
  largos <- which(n > 2L * .CARACTERES_PUNTA_CLASIFICAR)
  x[largos] <- paste0(
    substr(x[largos], 1L, .CARACTERES_PUNTA_CLASIFICAR),
    substr(x[largos], n[largos] - .CARACTERES_PUNTA_CLASIFICAR + 1L, n[largos])
  )
  x
}
