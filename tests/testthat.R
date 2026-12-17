library(testthat)
library(lupa)

# Por que hay un reporte de progreso ademas del del check.
#
# El 2026-09-26, en win-builder R-devel, el check murio asi:
#
#   * checking tests ... ERROR
#   Check process probably crashed or hung up for 20 minutes ... killed
#
# El reporte "check" no imprime NADA hasta el final, y esta suite tarda 29
# minutos en la cola de release de win-builder y 67 en la de oldrelease: pasa
# tramos enteros sin una linea. Un reporte de progreso deja una linea por archivo
# con su tiempo, que es lo que distingue "esta trabajando" de "se colgo" -para el
# vigilante de win-builder y para quien lee el log-.
#
# El reporte del CHECK se conserva: es el que escribe `testthat-problems.txt`.
# Que el check siga fallando ante una prueba roja NO se da por hecho: lo mide un
# guion de desarrollo, `probar-reporte.sh`, que corre el check sobre una copia
# con una prueba que debe fallar y otra vez sin ella.
#
# Que corre en CRAN. En la configuracion de la granja -Suggests instalados, sin
# NOT_CRAN- `checking tests` tardaba 17 minutos aca el 2026-10-23, unos 45 en
# win-builder. Desde entonces empiezan con `testthat::skip_on_cran()` las pruebas
# de regresion (`O*`, `N*`, `regresion-*`), los archivos que tardaban mas de 1 s
# en la medicion sin red y las de la proteccion de datos, que es un complemento
# del paquete y no su cometido: 338 de 415. Siguen corriendo
# enteras en la suite local, en el CI y en R-hub, que usan NOT_CRAN=true. En CRAN
# quedan las pruebas generales de un segundo o menos y cuatro que se conservan por
# lo que cubren: el perfil, el plan y `aplicar()`, el informe HTML y los datos del
# paquete. En win-builder el check de la granja tardaba 562 a 619 s con 85
# archivos; la lista y los tiempos estan en las notas de desarrollo.
#
# Sin colores ni caracteres fuera de ASCII: esto se lee en un log de Windows.
options(cli.unicode = FALSE, crayon.enabled = FALSE,
        testthat.use_colours = FALSE)
# La granja de CRAN es compartida: no mas de dos hilos, tampoco en data.table.
data.table::setDTthreads(2L)


# Sin NOT_CRAN, casi 800 de los 941 archivos empiezan salteandose, y abrirlos y
# analizarlos costaba mas que las pruebas que corren. Esos no se abren.
corren <- NULL
if (!identical(Sys.getenv("NOT_CRAN"), "true")) {
  archivos <- list.files("testthat", pattern = "^test-.*[.][rR]$")
  empieza_salteando <- vapply(file.path("testthat", archivos), function(archivo) {
    lineas <- readLines(archivo, n = 40L, warn = FALSE, encoding = "UTF-8")
    codigo <- lineas[!grepl("^[[:space:]]*(#|$)", lineas, useBytes = TRUE)]
    length(codigo) > 0L &&
      grepl("^(testthat::)?skip_on_cran\\(\\)", codigo[[1L]], useBytes = TRUE)
  }, logical(1L))
  nombres <- sub("[.][rR]$", "", sub("^test-", "", archivos[!empieza_salteando]))
  corren <- paste0("^(", paste(gsub("([.+])", "[\\1]", nombres), collapse = "|"), ")$")
}

test_check("lupa", filter = corren,
           reporter = testthat::MultiReporter$new(reporters = list(
  testthat::CheckReporter$new(),
  testthat::ProgressReporter$new(update_interval = Inf)
)))
