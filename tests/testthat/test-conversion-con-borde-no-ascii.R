# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

# Un numero con un espacio duro en el borde se lee como con uno comun, y el plan
# tiene que decir lo mismo de los dos. Si el mismo numero esta tambien sin el
# espacio, la conversion funde dos textos distintos: bloqueada y destructiva.
.cbna_plan <- function(x) {
  datos <- data.frame(x = x, stringsAsFactors = FALSE)
  plan <- suppressWarnings(planificar_limpieza(suppressWarnings(perfilar(datos)), datos))
  accion <- plan[plan$estrategia == "convertir_tipo", ]
  list(
    accion = list(
      estado = as.character(accion$estado), aplicar = accion$aplicar,
      reversible = accion$reversible, destructiva = accion$destructiva,
      n_afectadas = accion$n_afectadas, justificacion = accion$justificacion
    ),
    salida = suppressWarnings(aplicar(plan, datos))$datos$x
  )
}
.cbna_numeros <- as.character(c(30, 30, 41:70))
.cbna_duros <- lapply(c(0xa0, 0x2007, 0x202f, 0x3000), intToUtf8)

test_that("el numero que solo aparece con el espacio se convierte con los demas", {
  comun <- .cbna_plan(c(.cbna_numeros, "99 "))
  expect_identical(comun$accion$estado, "lista")
  for (duro in .cbna_duros) for (x in list(paste0("99", duro), paste0(duro, "99"))) {
    r <- .cbna_plan(c(.cbna_numeros, x))
    expect_identical(r$accion, comun$accion, info = deparse(x))
    expect_identical(r$salida, c(30L, 30L, 41:70, 99L), info = deparse(x))
  }
})

test_that("el mismo numero con y sin el espacio bloquea la conversion por destructiva", {
  comun <- .cbna_plan(c(.cbna_numeros, "30 "))
  expect_identical(comun$accion$estado, "bloqueada")
  expect_true(comun$accion$destructiva)
  expect_false(comun$accion$aplicar)
  for (duro in .cbna_duros) {
    r <- .cbna_plan(c(.cbna_numeros, paste0("30", duro)))
    expect_identical(r$accion, comun$accion, info = deparse(duro))
    expect_identical(r$salida, c(.cbna_numeros, "30"), info = deparse(duro))
  }
})
