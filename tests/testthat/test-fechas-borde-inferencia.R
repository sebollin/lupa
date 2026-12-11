# Lo que el lector de fechas lee, la inferencia lo cuenta, el resumen lo resume
# y la conversion del plan lo convierte: el borde es uno, el de
# `n_espacios_borde` (`.recortar_espacios_borde()`). El detector y el lector ya
# recortaban asi, pero la inferencia, el resumen y la conversion recortaban con
# `trimws()`: doce fechas ISO con U+205F al borde se leian 12 de 12 y la
# columna se tipaba `texto`, sin resumen ni conversion, y tres dia/mes con
# U+2028 entre nueve ISO no publicaban `formatos_fecha_mixtos`. Y una fecha
# declarada en `centinelas_fecha` con ese borde se rechazaba como ilegible.
testthat::skip_on_cran()

.fbi_borde <- function(x, cp) paste0(intToUtf8(cp), x, intToUtf8(cp))

test_that("una fecha con un espacio de Unicode al borde se tipa, se resume y se convierte", {
  dias <- as.Date("2024-03-17") + 0:11
  d <- data.frame(
    iso = .fbi_borde(as.character(dias), 0x205f),
    hora = .fbi_borde(paste0(as.character(dias), "T20:11:12.125-03:00"), 0x202f),
    mixto = c(as.character(dias[1:9]),
              .fbi_borde(format(dias[10:12], "%d/%m/%Y"), 0x2028)),
    stringsAsFactors = FALSE
  )
  expect_identical(inferir_tipo(d$iso)$tipo, "fecha")
  expect_identical(inferir_tipo(d$hora)$tipo, "fecha-hora")
  p <- suppressWarnings(perfilar(d, fecha = as.Date("2026-11-21")))
  columnas <- as.data.frame(p$columnas)
  fila <- function(columna, campo) columnas[[campo]][columnas$columna == columna]
  expect_identical(fila("iso", "tipo_inferido"), "fecha")
  expect_identical(fila("hora", "tipo_inferido"), "fecha-hora")
  expect_identical(fila("mixto", "tipo_inferido"), "fecha")
  expect_identical(fila("iso", "minimo_fecha"), "2024-03-17")
  expect_identical(fila("iso", "maximo_fecha"), "2024-03-28")
  expect_identical(fila("mixto", "maximo_fecha"), "2024-03-28")
  hallazgos <- as.data.frame(p$hallazgos)
  expect_true(any(hallazgos$columna == "mixto" &
                    hallazgos$tipo_hallazgo == "formatos_fecha_mixtos"))
  plan <- suppressWarnings(planificar_limpieza(p, d))
  conversiones <- as.data.frame(plan)
  conversiones <- conversiones[conversiones$estrategia %in%
                                 c("convertir_tipo", "convertir_fecha_confirmada"), ]
  expect_setequal(conversiones$columna, c("iso", "hora", "mixto"))
  expect_true(all(conversiones$estado == "lista"))
  plan$aplicar[plan$estrategia %in% c("convertir_tipo", "convertir_fecha_confirmada")] <- TRUE
  aplicado <- suppressWarnings(aplicar(plan, d))$datos
  expect_s3_class(aplicado$iso, "Date")
  expect_s3_class(aplicado$mixto, "Date")
  expect_s3_class(aplicado$hora, "POSIXct")
  expect_identical(aplicado$iso, dias)
  expect_identical(aplicado$mixto, dias)
  expect_false(anyNA(aplicado$hora))
})

test_that("una fecha declarada con un espacio de Unicode al borde se acepta y cuenta", {
  fechas <- c(rep("1962-01-07", 4), as.character(as.Date("2024-03-17") + 0:15))
  d <- data.frame(f = fechas, stringsAsFactors = FALSE)
  limpia <- suppressWarnings(perfilar(d, fecha = as.Date("2026-11-21"),
                                      centinelas_fecha = "1962-01-07",
                                      resumen_fechas = TRUE))
  esperado <- limpia$columnas$n_fechas_centinela_declaradas
  expect_equal(esperado, 4)
  for (cp in c(0x205f, 0x2007, 0x1680, 0x2006, 0x2028, 0xa0)) {
    p <- suppressWarnings(perfilar(d, fecha = as.Date("2026-11-21"),
                                   centinelas_fecha = .fbi_borde("1962-01-07", cp),
                                   resumen_fechas = TRUE))
    expect_equal(p$columnas$n_fechas_centinela_declaradas, esperado,
                 info = sprintf("U+%04X", cp))
  }
  # U+0085 no es borde para el paquete: la declaracion sigue siendo ilegible.
  expect_error(
    perfilar(d, fecha = as.Date("2026-11-21"),
             centinelas_fecha = .fbi_borde("1962-01-07", 0x85)),
    "ilegible"
  )
  # El dominio declarado por columna usa el mismo borde.
  p <- suppressWarnings(perfilar(
    d, fecha = as.Date("2026-11-21"),
    dominios = list(f = list(centinelas = .fbi_borde("1962-01-07", 0x205f))),
    resumen_fechas = TRUE
  ))
  expect_equal(p$columnas$n_fechas_centinela_declaradas, esperado)
})

test_that("la columna de fechas de la proteccion usa el mismo borde", {
  # `.columna_de_fechas()` decide que valores salen del piso de la proteccion:
  # recortaba solo el borde ASCII, y una columna de fechas con espacio duro al
  # borde no era "de fechas" aunque el lector la leia entera.
  dias <- as.character(as.Date("2020-01-01") + 0:9)
  for (cp in c(0xa0, 0x202f, 0x205f)) {
    x <- .fbi_borde(dias, cp)
    expect_true(lupa:::.columna_de_fechas(x), info = sprintf("U+%04X", cp))
    expect_true(all(lupa:::.forma_de_fecha(x)), info = sprintf("U+%04X", cp))
  }
  # Lo que no es borde no se recorta: U+200B sigue sin forma de fecha.
  expect_false(lupa:::.columna_de_fechas(.fbi_borde(dias, 0x200b)))
})
