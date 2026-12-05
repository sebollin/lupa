# Genera `R/escrituras-unicode.R`, el sistema de escritura (Script) de cada punto
# de codigo y las extensiones de escritura (Script_Extensions) de los que las
# tienen, segun la base de datos de Unicode. La reparacion de texto los usa para
# decidir si otra lectura de los mismos bytes vale tanto como la propia: un
# signo de la escritura comun que Unicode ata a un sistema (los cuatro puntos
# mongoles, U+1805, a mongol y phags-pa) solo cuenta si la celda tiene letras de
# ese sistema, igual que una letra.
#
# Se corre desde la raiz del paquete, o con la raiz como argumento:
#   Rscript data-raw/escrituras_unicode.R [raiz] [carpeta con los archivos]
# Lee `Scripts.txt`, `ScriptExtensions.txt` y `PropertyValueAliases.txt` de la
# version `version` de la base de datos de Unicode; los que no esten en la
# carpeta (por omision `data-raw/ucd/<version>`, fuera del paquete y de git) los
# baja de unicode.org. El paquete lleva el resultado como numeros, para no
# depender de la version de Unicode de PCRE (la de R 4.2 no conoce
# `\p{scx=...}`) ni de ninguna biblioteca.

argumentos <- commandArgs(trailingOnly = TRUE)
raiz <- if (length(argumentos) >= 1L) argumentos[[1L]] else "."
version <- "16.0.0"
ucd <- if (length(argumentos) >= 2L) argumentos[[2L]] else
  file.path(raiz, "data-raw", "ucd", version)
archivos <- c("Scripts.txt", "ScriptExtensions.txt", "PropertyValueAliases.txt")
dir.create(ucd, recursive = TRUE, showWarnings = FALSE)
for (archivo in archivos) {
  destino <- file.path(ucd, archivo)
  if (!file.exists(destino)) {
    utils::download.file(
      sprintf("https://www.unicode.org/Public/%s/ucd/%s", version, archivo),
      destino, quiet = TRUE, mode = "wb"
    )
  }
}
leer <- function(archivo) {
  lineas <- readLines(file.path(ucd, archivo), encoding = "UTF-8", warn = FALSE)
  lineas <- trimws(sub("#.*$", "", lineas))
  lineas[nzchar(lineas)]
}
campos <- function(lineas) strsplit(lineas, "[[:space:]]*;[[:space:]]*")
rangos <- function(texto) {
  partes <- strsplit(texto, "..", fixed = TRUE)
  list(inicio = strtoi(vapply(partes, `[[`, "", 1L), 16L),
       fin = strtoi(vapply(partes, function(p) p[[length(p)]], ""), 16L))
}

# Nombres: `sc ; Latn ; Latin`.
alias <- campos(leer("PropertyValueAliases.txt"))
alias <- alias[vapply(alias, `[[`, "", 1L) == "sc"]
corto <- vapply(alias, `[[`, "", 2L)
largo <- vapply(alias, `[[`, "", 3L)

# Script: `0041..005A ; Latin`. Rangos ordenados y, si se tocan con el mismo
# sistema, unidos.
escrituras <- campos(leer("Scripts.txt"))
r <- rangos(vapply(escrituras, `[[`, "", 1L))
codigo <- corto[match(vapply(escrituras, `[[`, "", 2L), largo)]
stopifnot(!anyNA(codigo))
orden <- order(r$inicio)
inicio <- r$inicio[orden]; fin <- r$fin[orden]; codigo <- codigo[orden]
une <- c(FALSE, inicio[-1L] == fin[-length(fin)] + 1L & codigo[-1L] == codigo[-length(codigo)])
grupo <- cumsum(!une)
inicio <- as.integer(tapply(inicio, grupo, min))
fin <- as.integer(tapply(fin, grupo, max))
codigo <- as.character(tapply(codigo, grupo, `[[`, 1L))
nombres <- unique(c("Zyyy", "Zinh", codigo))
indice <- match(codigo, nombres)

# Script_Extensions: `1805 ; Mong Phag`.
extensiones <- campos(leer("ScriptExtensions.txt"))
re <- rangos(vapply(extensiones, `[[`, "", 1L))
codigos <- vapply(extensiones, `[[`, "", 2L)
stopifnot(all(unlist(strsplit(codigos, " ", fixed = TRUE)) %in% corto))
orden <- order(re$inicio)
ext_inicio <- as.integer(re$inicio[orden]); ext_fin <- as.integer(re$fin[orden])
ext_codigos <- codigos[orden]

numeros <- function(nombre, x) {
  grupos <- split(x, ceiling(seq_along(x) / 12L))
  c(paste0(nombre, " <- as.integer(c("),
    paste0("  ", vapply(grupos, paste, "", collapse = ", "),
           c(rep(",", length(grupos) - 1L), "")),
    "))")
}
textos <- function(nombre, x) {
  grupos <- split(paste0("\"", x, "\""), ceiling(seq_along(x) / 8L))
  c(paste0(nombre, " <- c("),
    paste0("  ", vapply(grupos, paste, "", collapse = ", "),
           c(rep(",", length(grupos) - 1L), "")),
    ")")
}
writeLines(c(
  "# Generado por `data-raw/escrituras_unicode.R`; no editar a mano.",
  "#",
  paste0("# Sistema de escritura (Script) y extensiones de escritura ",
         "(Script_Extensions) segun"),
  paste0("# la base de datos de Unicode ", version, ": rangos de puntos de ",
         "codigo en decimal, ordenados,"),
  "# y codigos cortos de ISO 15924. Un punto fuera de los rangos no tiene sistema.",
  paste0("# Datos derivados de Scripts.txt, ScriptExtensions.txt y ",
         "PropertyValueAliases.txt;"),
  paste0("# Copyright (c) 1991-2024 Unicode, Inc., bajo la licencia ",
         "Unicode v3 (ver inst/COPYRIGHTS)."),
  textos(".unicode_escrituras", nombres),
  numeros(".unicode_escritura_inicio", inicio),
  numeros(".unicode_escritura_fin", fin),
  numeros(".unicode_escritura_indice", indice),
  numeros(".unicode_extension_inicio", ext_inicio),
  numeros(".unicode_extension_fin", ext_fin),
  textos(".unicode_extension_codigos", ext_codigos)
), file.path(raiz, "R", "escrituras-unicode.R"))
cat("rangos de escritura:", length(inicio), " sistemas:", length(nombres),
    " rangos de extensiones:", length(ext_inicio), "\n")
