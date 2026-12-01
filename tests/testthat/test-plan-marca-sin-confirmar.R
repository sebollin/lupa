# planificar_limpieza() no propone acciones sobre una columna con nombre de
# marca, y el motivo de `hallazgos_sin_accion` dice lo que se sabe de ella: que
# es la marca que escribio aplicar() solo si su huella coincide. Con un
# registro sin huella, o sin registro -lo que vuelve de un CSV-, dice que no se
# pudo confirmar y como volver a tener un registro con huella: afirmar que era
# una marca contradecia a comparar_perfiles(), que la compara como dato.
testthat::skip_on_cran()

.PPMC_MARCAS <- c(".fila_duplicada", ".grupo_duplicado", ".ausente_x")
.PPMC_CONFIRMADA <- "es una marca que agrega el propio plan"
.PPMC_SIN_CONFIRMAR <- "no se pudo confirmar"
.PPMC_SALIDA <- "quitar las marcas y planificar y aplicar de nuevo"

.ppmc_perfil <- function(d) {
  suppressWarnings(suppressMessages(
    perfilar(d, fecha = as.POSIXct("2026-01-01", tz = "UTC"))
  ))
}

.ppmc_plan <- function(d) {
  suppressWarnings(suppressMessages(planificar_limpieza(.ppmc_perfil(d), d)))
}

.ppmc_datos <- function() {
  set.seed(11)
  n <- 300L
  x <- rnorm(n)
  x[sample(n, 50L)] <- NA
  d <- data.frame(id = c(1:298, 5L, 7L), x = x,
                  g = sample(letters[1:4], n, TRUE),
                  texto = sample(c("a", "b", "c"), n, TRUE),
                  stringsAsFactors = FALSE)
  rbind(d, d[1:15, ])
}

.ppmc_limpiar <- function(d0) {
  plan <- .ppmc_plan(d0)
  plan$aplicar <- as.logical(plan$recomendada)
  suppressWarnings(suppressMessages(aplicar(plan, d0)))$datos
}

.ppmc_sin_huella <- function(d) {
  attr(d, "marcas_limpieza") <- attr(d, "marcas_limpieza")[
    , c("marca", "columna"), drop = FALSE
  ]
  d
}

.ppmc_sin_registro <- function(d) {
  attr(d, "marcas_limpieza") <- NULL
  d
}

# La columna de la marca de grupo reemplazada por un dato del usuario.
.ppmc_usuario <- function(d) {
  d$.grupo_duplicado <- ifelse(d$g == "a", NA_integer_, 1L)
  d
}

.ppmc_estados <- function(d) {
  m <- .ppmc_perfil(d)$general$marcas_limpieza
  stats::setNames(as.character(m$estado), as.character(m$marca))
}

# Los motivos que da el plan sobre una columna, que no tiene que tocar.
.ppmc_motivos <- function(d, columna = ".grupo_duplicado") {
  plan <- .ppmc_plan(d)
  expect_false(any(plan$columna %in% columna))
  sin_accion <- attr(plan, "hallazgos_sin_accion")
  motivos <- as.character(sin_accion$motivo[sin_accion$columna %in% columna])
  expect_true(length(motivos) > 0L)
  motivos
}

.ppmc_dice <- function(texto, fragmento) {
  grepl(fragmento, as.character(texto), fixed = TRUE, useBytes = TRUE)
}

test_that("el plan explica como marca solo la que tiene una huella que coincide", {
  limpio <- .ppmc_limpiar(.ppmc_datos())
  expect_true(all(.ppmc_estados(limpio) == "coincide"))
  motivos <- .ppmc_motivos(limpio)
  expect_true(all(.ppmc_dice(motivos, .PPMC_CONFIRMADA)))
  expect_false(any(.ppmc_dice(motivos, .PPMC_SIN_CONFIRMAR)))
})

test_that("con un registro sin huella el plan dice que no pudo confirmar la marca", {
  limpio <- .ppmc_limpiar(.ppmc_datos())
  # Los dos caminos que dejan un registro sin huella, sobre un dato del usuario
  # puesto bajo el nombre de la marca, y la marca intacta.
  del_perfil <- .ppmc_usuario(limpio)
  attr(del_perfil, "marcas_limpieza") <-
    as.data.frame(.ppmc_perfil(limpio)$general$marcas_limpieza)
  entregas <- list(
    .ppmc_sin_huella(.ppmc_usuario(limpio)), del_perfil, .ppmc_sin_huella(limpio)
  )
  for (d in entregas) {
    expect_identical(unname(.ppmc_estados(d)[".grupo_duplicado"]), "sin_huella")
    motivos <- .ppmc_motivos(d)
    expect_false(any(.ppmc_dice(motivos, .PPMC_CONFIRMADA)))
    expect_true(all(.ppmc_dice(motivos, .PPMC_SIN_CONFIRMAR)))
    expect_true(all(.ppmc_dice(motivos, "registro sin huella")))
    expect_true(all(.ppmc_dice(motivos, .PPMC_SALIDA)))
  }
})

test_that("sin registro el plan dice que no pudo confirmar la columna con nombre de marca", {
  limpio <- .ppmc_limpiar(.ppmc_datos())
  # Lo que vuelve de un CSV: las columnas, sin el atributo. Con la marca
  # intacta y con un dato del usuario bajo su nombre.
  for (d in list(.ppmc_sin_registro(limpio),
                 .ppmc_sin_registro(.ppmc_usuario(limpio)))) {
    expect_null(.ppmc_perfil(d)$general$marcas_limpieza)
    motivos <- .ppmc_motivos(d)
    expect_false(any(.ppmc_dice(motivos, .PPMC_CONFIRMADA)))
    expect_true(all(.ppmc_dice(motivos, .PPMC_SIN_CONFIRMAR)))
    expect_true(all(.ppmc_dice(motivos, "no traen un registro de marcas")))
    expect_true(all(.ppmc_dice(motivos, .PPMC_SALIDA)))
  }
})

test_that("la salida que da el motivo deja marcas que el plan vuelve a confirmar", {
  limpio <- .ppmc_limpiar(.ppmc_datos())
  for (d in list(.ppmc_sin_huella(limpio), .ppmc_sin_registro(limpio))) {
    # Las dos marcas de filas duplicadas se quitan juntas; la de ausentes queda.
    sin_marcas <- d
    sin_marcas$.fila_duplicada <- NULL
    sin_marcas$.grupo_duplicado <- NULL
    rehecho <- .ppmc_limpiar(sin_marcas)
    expect_true(all(.PPMC_MARCAS %in% names(rehecho)))
    estados <- .ppmc_estados(rehecho)
    expect_identical(unname(estados[c(".fila_duplicada", ".grupo_duplicado")]),
                     c("coincide", "coincide"))
    motivos <- .ppmc_motivos(rehecho)
    expect_true(all(.ppmc_dice(motivos, .PPMC_CONFIRMADA)))
    expect_false(any(.ppmc_dice(motivos, .PPMC_SIN_CONFIRMAR)))
  }
})
