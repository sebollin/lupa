# El metodo de un paquete que lee una opcion de la sesion: el mismo codigo, con
# otra opcion, elige otras filas.

.perfil_opciones <- function(datos, regla, fecha = "2026-01-01") {
  suppressWarnings(suppressMessages(perfilar(
    datos, fecha = as.POSIXct(fecha, tz = "UTC"), analizar_dependencias = FALSE,
    aplicabilidad = list(x = regla)
  )))
}

.comparar_opciones <- function(a, b) {
  as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
}

.sin_afirmar_opciones <- function(r) {
  de_los_datos <- r[!grepl("^configuracion_", r$aspecto), , drop = FALSE]
  all(de_los_datos$cambio %in% "no_comparable")
}

test_that("una opcion que lee un metodo entra en la huella de la regla", {
  skip_on_cran()
  metodo <- function(e1, e2) {
    if (identical(.Generic, "==") && isTRUE(getOption("lupa.prueba.todo"))) {
      return(rep(TRUE, max(length(e1), length(e2))))
    }
    NextMethod(.Generic)
  }
  environment(metodo) <- asNamespace("stats")
  registerS3method("Ops", "clase_con_opcion", metodo, envir = baseenv())
  anterior <- options(lupa.prueba.todo = NULL)
  on.exit({
    options(anterior)
    tabla <- get(".__S3MethodsTable__.", envir = baseenv())
    rm(list = "Ops.clase_con_opcion", envir = tabla)
  }, add = TRUE)
  datos <- data.frame(x = c(rep(10, 94L), NA, NA, 900, 950, 1000, 15, rep(20, 100L)))
  datos$g <- structure(rep(c("a", "b"), each = 100L), class = "clase_con_opcion")
  con <- function(valor, fecha) {
    options(lupa.prueba.todo = valor)
    .perfil_opciones(datos, ~ g == "a", fecha)
  }
  apagada <- con(FALSE, "2026-01-01")
  prendida <- con(TRUE, "2026-02-01")
  expect_false(identical(apagada$columnas$n_aplicables[[1L]],
                         prendida$columnas$n_aplicables[[1L]]))
  r <- .comparar_opciones(apagada, prendida)
  fila <- r[r$aspecto == "configuracion_aplicabilidad", , drop = FALSE]
  expect_identical(fila$cambio, "no_comparable")
  expect_match(fila$valor_anterior, "cambia: lupa.prueba.todo=", fixed = TRUE)
  expect_true(.sin_afirmar_opciones(r))
  # Con la misma opcion, o sin ella en los dos, es la misma regla.
  expect_identical(nrow(.comparar_opciones(prendida, con(TRUE, "2026-02-01"))), 0L)
  expect_identical(nrow(.comparar_opciones(con(NULL, "2026-01-01"), con(NULL, "2026-02-01"))), 0L)
  sin_opcion <- con(NULL, "2026-01-01")$meta$huellas_aplicabilidad$reglas[[1L]]$texto
  expect_match(sin_opcion, "opciones: lupa.prueba.todo=sin_valor", fixed = TRUE)
})

test_that("las opciones se leen del metodo y de lo que llama de su paquete", {
  ambiente <- new.env()
  ambiente$adentro <- function(x) base::getOption("dos", 1) + options("tres")[[1L]]
  ambiente$ajena <- function(x) getOption("de otra")
  metodo <- function(e1, e2, z = getOption("uno"), ...) {
    parte <- e1[, 1]
    options(cuatro = 1)
    getOption(e2)
    switch(e1, a = , b = adentro(parte))
  }
  environment(metodo) <- ambiente
  expect_setequal(.opciones_que_lee_deriva(metodo, ambiente), c("uno", "dos", "tres"))
  # Una recursiva no se mira dos veces.
  ambiente$vuelta <- function(x) if (x) vuelta(FALSE) else getOption("cinco")
  expect_identical(.opciones_que_lee_deriva(ambiente$vuelta, ambiente), "cinco")
})

test_that("una funcion del paquete llamada por su nombre entre comillas tambien", {
  ambiente <- new.env()
  for (i in 1:4) {
    ambiente[[paste0("f", i)]] <- eval(substitute(
      function(x) getOption(opcion), list(opcion = paste0("opcion", i))
    ))
  }
  metodo <- function(x, ...) {
    do.call("f1", list(x))
    otra <- get("f2")
    vapply(x, "f3", numeric(1L))
    "f4"
  }
  # La cuarta es un texto, no una llamada.
  expect_setequal(.opciones_que_lee_deriva(metodo, ambiente),
                  c("opcion1", "opcion2", "opcion3"))
  # Un nombre que se arma al correr no se ve.
  expect_identical(
    .opciones_que_lee_deriva(function(x) do.call(paste0("f", 1), list(x)), ambiente),
    character()
  )
})

test_that("una regla sobre integer64 lleva las opciones de bit64", {
  skip_on_cran()
  skip_if_not_installed("bit64")
  datos <- data.frame(x = c(1:99, 500))
  datos$v <- bit64::as.integer64(rep(1:4, 25L))
  regla <- ~ v == 2L
  a <- .perfil_opciones(datos, regla)
  texto <- a$meta$huellas_aplicabilidad$reglas[[1L]]$texto
  skip_if(is.na(texto) || !grepl("| opciones: ", texto, fixed = TRUE))
  expect_identical(nrow(.comparar_opciones(a, .perfil_opciones(datos, regla, "2026-02-01"))), 0L)
  anterior <- options(bit64.promoteInteger64ToCharacter = TRUE)
  on.exit(options(anterior), add = TRUE)
  otra <- .perfil_opciones(datos, regla, "2026-02-01")
  r <- .comparar_opciones(a, otra)
  expect_identical(sum(r$aspecto == "configuracion_aplicabilidad"), 1L)
  expect_true(.sin_afirmar_opciones(r))
})
