# Una fecha escrita en texto con un espacio al borde -el de cifra U+2007, el
# duro U+00A0, los que cuenta `n_espacios_borde`- es la misma fecha: una
# declarada en `centinelas_fecha` cuenta en `n_fechas_centinela_declaradas` y en
# el hallazgo `fecha_centinela`, y el plan la trata como a la limpia. La fecha
# se leia recortando con `trimws()`, que solo quita `[ \t\r\n]`. Un caracter
# que no es espacio para el paquete (U+0085) sigue sin leerse.
testthat::skip_on_cran()

.bfd_u <- function(...) intToUtf8(c(...))
.bfd_borde <- function(x, cp) paste0(.bfd_u(cp), x, .bfd_u(cp))

test_that("la fecha centinela declarada con un espacio de Unicode al borde se cuenta", {
  fechas <- format(as.Date("2024-02-01") + 0:34)
  datos <- data.frame(
    texto = c(.bfd_borde("1960-12-31", 0x2007), "1960-12-31",
              .bfd_borde("1960-12-31", 0x85), .bfd_borde("1960-12-31", 0xa0),
              fechas),
    stringsAsFactors = FALSE
  )
  perfil <- suppressWarnings(perfilar(
    datos, fecha = "2026-10-15", centinelas_fecha = as.Date("1960-12-31"),
    resumen_fechas = TRUE
  ))
  columna <- perfil$columnas[perfil$columnas$columna == "texto", ]
  expect_equal(as.numeric(columna$n_fechas_centinela_declaradas), 3)
  hallazgos <- as.data.frame(perfil$hallazgos)
  centinela <- hallazgos[hallazgos$tipo_hallazgo == "fecha_centinela", ]
  expect_equal(as.numeric(centinela$n_afectados), 3)
  plan <- planificar_limpieza(perfil, datos)
  revisar <- plan[plan$estrategia == "revisar_dominio", ]
  expect_equal(as.numeric(revisar$n_afectadas), 3)
})

test_that("con tabulacion vertical o avance de pagina al borde el plan convierte lo contado", {
  u <- .bfd_u
  for (celda in c(paste0(u(11), "S/D", u(12)), paste0("S/D", u(12)))) {
    datos <- data.frame(x = c(celda, "Ana", "Beto", "Cata", "Dora"),
                        stringsAsFactors = FALSE)
    perfil <- suppressWarnings(perfilar(datos, fecha = "2026-01-15",
                                        analizar_dependencias = FALSE))
    expect_identical(as.integer(perfil$columnas$n_faltantes_disfrazados), 1L)
    salida <- suppressWarnings(aplicar(planificar_limpieza(perfil, datos), datos))
    expect_true(is.na(salida$datos$x[[1L]]))
  }
  # `NA` es tambien un codigo (Namibia): se cuenta y la accion se ofrece sin
  # activar, con o sin borde; activada, convierte la celda contada.
  datos <- data.frame(x = c(paste0(u(11), "NA", u(12)), "Ana", "Beto", "Cata"),
                      stringsAsFactors = FALSE)
  perfil <- suppressWarnings(perfilar(datos, fecha = "2026-01-15",
                                      analizar_dependencias = FALSE))
  plan <- planificar_limpieza(perfil, datos)
  accion <- plan$estrategia == "convertir_ausencias_textuales"
  expect_false(plan$aplicar[accion])
  plan$aplicar[accion] <- TRUE
  expect_true(is.na(suppressWarnings(aplicar(plan, datos))$datos$x[[1L]]))
})
