# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

# Una prueba que registra primero la desconexion y despues el borrado de su
# tabla, los dos con `add = TRUE`, borra con la conexion ya cerrada: el error
# queda tapado por `try(silent = TRUE)` y la tabla se acumula en el servidor en
# cada corrida. El borrado tiene que registrarse con `after = FALSE`.

.lad_textos <- function(x) paste(deparse(x), collapse = " ")

.lad_borrados_tardios <- function(expresion) {
  hallados <- character()
  recorrer <- function(e) {
    if (!is.call(e) && !is.expression(e)) return(invisible())
    if (is.call(e) && identical(e[[1L]], as.name("{"))) {
      desconectada <- FALSE
      for (linea in as.list(e)[-1L]) {
        if (!is.call(linea) || !identical(linea[[1L]], as.name("on.exit"))) next
        texto <- .lad_textos(linea)
        desconecta <- grepl("dbDisconnect", texto, fixed = TRUE)
        borra <- grepl("DROP |dbRemoveTable|borrar|quitar\\(|limpiar\\(", texto)
        if (borra && !desconecta && desconectada &&
            !"after" %in% names(linea)) {
          hallados <<- c(hallados, substr(texto, 1L, 90L))
        }
        if (desconecta && !borra) desconectada <- TRUE
      }
    }
    for (parte in as.list(e)) if (!missing(parte)) recorrer(parte)
    invisible()
  }
  recorrer(expresion)
  hallados
}

test_that("ninguna prueba borra su tabla despues de cerrar la conexion", {
  # Los ejemplos van como texto: escritos como codigo, la lectura de abajo los
  # encontraria en este mismo archivo.
  cierre <- "on.exit(DBI::dbDisconnect(con), add = TRUE)"
  borrado <- "on.exit(DBI::dbExecute(con, 'DROP TABLE t'), add = TRUE%s)"
  malo <- str2lang(paste("{", cierre, ";", sprintf(borrado, ""), "}"))
  bueno <- str2lang(paste(
    "{", cierre, ";", sprintf(borrado, ", after = FALSE"), "}"
  ))
  expect_length(.lad_borrados_tardios(malo), 1L)
  expect_length(.lad_borrados_tardios(bueno), 0L)

  archivos <- list.files(test_path("."), pattern = "^test-.*[.]R$",
                         full.names = TRUE)
  expect_gt(length(archivos), 0L)
  hallados <- lapply(archivos, function(archivo) {
    .lad_borrados_tardios(parse(archivo, keep.source = FALSE,
                                encoding = "UTF-8"))
  })
  names(hallados) <- basename(archivos)
  hallados <- hallados[lengths(hallados) > 0L]
  expect_identical(names(hallados), character())
})
