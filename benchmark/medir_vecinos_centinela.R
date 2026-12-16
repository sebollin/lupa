## Mide los dos errores de la regla que decide si un centinela por omision (`999`,
## `-9`) es un valor mas de una columna entera: las claves sanas que se acusan y los
## centinelas de verdad que se dejan de ver. Es la medicion que citan NEWS.md y el
## comentario de `.es_un_valor_mas_conteos()` en R/columnas.R. Usa las funciones del
## paquete, con sus constantes, sobre columnas sorteadas con semilla fija: otra
## corrida da las mismas cifras.
##
##   Rscript benchmark/medir_vecinos_centinela.R [repeticiones]
##
## Deja una fila por grupo en benchmark/datos/medir-vecinos-centinela.csv: `antes` es
## el porcentaje acusado sin mirar los vecinos, que es lo que hacia la 0.1.2.

if (sys.nframe() > 0L) {
  stop("Este script se ejecuta con Rscript benchmark/medir_vecinos_centinela.R.",
       call. = FALSE)
}
options(scipen = 20)
argumentos <- commandArgs(TRUE)
repeticiones <- if (length(argumentos)) as.integer(argumentos[[1L]]) else 60L
if (!requireNamespace("lupa", quietly = TRUE)) {
  stop("Instale lupa antes de ejecutar este benchmark.", call. = FALSE)
}
.descripcion <- utils::packageDescription("lupa")
cat("lupa ", as.character(utils::packageVersion("lupa")), "\n", sep = "")
cat("armado: ", .descripcion$Built, "\n", sep = "")
cat("desde:  ", dirname(dirname(attr(.descripcion, "file"))), "\n\n", sep = "")
interna <- function(nombre) getFromNamespace(nombre, "lupa")
lista <- interna(".numeros_na_locales")
estadisticos <- interna(".estadisticos_guarda_numeracion")
decidir <- interna(".decision_guarda_numeracion")

## Si se acusa `centinela` sin mirar los vecinos y mirandolos, o `NULL` si no esta.
acusado <- function(valores, frecuencias, centinela) {
  presentes <- frecuencias > 0
  valores <- valores[presentes]
  frecuencias <- frecuencias[presentes]
  if (!centinela %in% valores) return(NULL)
  con <- estadisticos(
    valores, sentinelas_numericos = lista, calcular_forma = FALSE,
    distintos = valores, frecuencias = frecuencias
  )
  sin <- con
  sin$vecinos <- NULL
  vapply(list(antes = sin, ahora = con), function(x) {
    centinela %in% decidir(x, list(densa = FALSE), lista)$sentinelas_efectivos
  }, logical(1L))
}
contar <- function(x, centinela) {
  base <- min(x)
  cuentas <- tabulate(x - base + 1)
  acusado(seq_along(cuentas) + base - 1, cuentas, centinela)
}
porciento <- function(x) round(100 * mean(x), 1)

## --- Claves sanas: 999 es un numero mas --------------------------------------
claves <- list()
for (n in c(1e3, 1e4, 1e5)) for (hasta in c(1200, 3000, 20000)) {
  for (presentes in c(1, 0.5, 0.3, 0.1)) for (forma in c("pareja", "lognormal", "zipf")) {
    set.seed(11)
    for (i in seq_len(repeticiones)) {
      numeros <- sort(unique(c(999L, sample.int(hasta, round(hasta * presentes)))))
      peso <- switch(
        forma, pareja = rep(1, length(numeros)),
        lognormal = stats::rlnorm(length(numeros), 0, 1.5),
        zipf = sample(1 / seq_along(numeros))
      )
      cuentas <- tabulate(sample.int(length(numeros), n, TRUE, peso), length(numeros))
      resultado <- acusado(numeros, cuentas, 999)
      if (!is.null(resultado)) claves[[length(claves) + 1L]] <- data.frame(
        filas = n, hasta, presentes = 100 * presentes, forma, t(resultado)
      )
    }
  }
}
claves <- do.call(rbind, claves)

## --- Centinelas de verdad ----------------------------------------------------
redondear <- function(x, multiplo, parte = 1) {
  i <- stats::runif(length(x)) < parte
  x[i] <- round(x[i] / multiplo) * multiplo
  x
}
importe <- function(n) round(stats::rlnorm(n, 6, 1.2))
sueldo <- function(n) round(stats::rlnorm(n, 7, 0.5))
columnas <- list(
  list("edad", 999, function(n) sample(18:95, n, TRUE)),
  list("importe hasta 400", 999, function(n) sample(400, n, TRUE)),
  list("importe", 999, importe),
  list("importe, mitad en multiplos de 50", 999, function(n) redondear(importe(n), 50, 0.5)),
  list("importe, 60 % en decenas", 999, function(n) redondear(importe(n), 10, 0.6)),
  list("sueldo en multiplos de 50", 999, function(n) redondear(sueldo(n), 50)),
  list("sueldo en multiplos de 10", 999, function(n) redondear(sueldo(n), 10)),
  list("sueldo en multiplos de 5", 999, function(n) redondear(sueldo(n), 5)),
  list("cantidad", 999, function(n) round(stats::rlnorm(n, 4.5, 1)) + 1),
  list("conteo de 0 a 15", 999, function(n) stats::rpois(n, 4)),
  list("codigo de 1 a 50", 999, function(n) sample(50, n, TRUE)),
  list("codigo de 100 a 1500", 999, function(n) sample(setdiff(100:1500, 999), n, TRUE)),
  list("codigo de 1 a 5000, 30 %", 999,
       function(n) sample(setdiff(sample(5000, 1500), 999), n, TRUE)),
  list("codigo de 1 a 1500, zipf", 999,
       function(n) sample(setdiff(1:1500, 999), n, TRUE, sample(1 / (1:1499)))),
  list("edad", -9, function(n) sample(18:95, n, TRUE)),
  list("saldo", -999, function(n) round(stats::rnorm(n, 0, 300))),
  list("longitud de -60 a -50", -99, function(n) sample(-60:-50, n, TRUE)),
  list("variacion de -50 a 50", -99, function(n) sample(-50:50, n, TRUE))
)
centinelas <- list()
for (columna in columnas) for (parte in c(0.005, 0.02, 0.1)) for (n in c(1e3, 1e4, 1e5)) {
  set.seed(12)
  for (i in seq_len(repeticiones)) {
    x <- columna[[3L]](n)
    x[sample.int(n, round(n * parte))] <- columna[[2L]]
    centinelas[[length(centinelas) + 1L]] <- data.frame(
      columna = paste0(columna[[1L]], " (", columna[[2L]], ")"),
      parte = 100 * parte, filas = n, t(contar(x, columna[[2L]]))
    )
  }
}
centinelas <- do.call(rbind, centinelas)

## --- Salida ------------------------------------------------------------------
grupos <- function(datos, medida, por) {
  partes <- split(datos, datos[por], drop = TRUE)
  do.call(rbind, lapply(partes, function(x) data.frame(
    medida = medida,
    grupo = paste(por, vapply(x[1L, por, drop = FALSE], as.character, ""),
                  sep = "=", collapse = "; "),
    columnas = nrow(x), antes = porciento(x$antes), ahora = porciento(x$ahora)
  )))
}
claves$todas <- "si"
salida <- rbind(
  do.call(rbind, lapply(c("todas", "forma", "presentes", "filas", "hasta"),
                        grupos, datos = claves, medida = "clave sana")),
  grupos(centinelas, "centinela de verdad", c("parte", "filas")),
  grupos(centinelas, "centinela de verdad", c("columna", "parte", "filas"))
)
rownames(salida) <- NULL
salida$version <- as.character(utils::packageVersion("lupa"))
salida$armado <- .descripcion$Built
generales <- !grepl("columna=", salida$grupo)
print(salida[generales, 1:5], row.names = FALSE)
cat("\nColumnas donde se pierde algun centinela:\n")
print(salida[!generales & salida$ahora < 100, 2:5], row.names = FALSE)
destino <- file.path("benchmark", "datos", "medir-vecinos-centinela.csv")
utils::write.csv(salida, destino, row.names = FALSE)
cat("\nescrito ", destino, "\n", sep = "")
