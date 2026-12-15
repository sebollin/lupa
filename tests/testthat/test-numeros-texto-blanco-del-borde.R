# Una celda de solo espacios no es un valor presente, y los espacios son los del
# paquete: el espacio duro que deja una planilla, la tabulacion vertical y el
# salto de pagina ademas de los de ASCII de siempre. El analisis de los numeros
# escritos como texto los contaba presentes: con una sola celda de espacio duro
# la proporcion bajaba a 6 de 7 y la conversion regional quedaba bloqueada,
# mientras el perfil la contaba como faltante y la conversion la sabia tratar.
testthat::skip_on_cran()

.ntb_blancos <- list(
  comun = " ", tabulador = "\t", duro = intToUtf8(0xA0L),
  ideografico = intToUtf8(0x3000L), vertical = intToUtf8(0x0BL),
  pagina = intToUtf8(0x0CL), mezcla = intToUtf8(c(0x20L, 0xA0L, 0x0CL))
)

.ntb_perfil <- function(d) {
  suppressWarnings(suppressMessages(perfilar(d, fecha = "2026-01-15")))
}

test_that("una celda de solo espacios no bloquea la conversion regional", {
  numeros <- c("10,5", "21,25", "3,75", "48,5", "5,125", "6,5")
  for (nombre in names(.ntb_blancos)) {
    d <- data.frame(x = c(numeros, .ntb_blancos[[nombre]]),
                    stringsAsFactors = FALSE)
    perfil <- .ntb_perfil(d)
    expect_equal(perfil$columnas$proporcion_numeros_texto, 1, info = nombre)
    expect_equal(perfil$columnas$n_faltantes_disfrazados, 1, info = nombre)
    plan <- suppressWarnings(suppressMessages(planificar_limpieza(perfil, d)))
    regional <- plan[plan$estrategia == "convertir_numero_regional", ]
    expect_identical(nrow(regional), 1L, info = nombre)
    expect_true(regional$recomendada, info = nombre)
    limpia <- suppressWarnings(suppressMessages(aplicar(regional, d)))
    limpia <- if (is.data.frame(limpia)) limpia else limpia$datos
    expect_equal(limpia$x, c(10.5, 21.25, 3.75, 48.5, 5.125, 6.5, NA),
                 info = nombre)
  }
})

test_that("las dos lecturas de numeros escritos cuentan los mismos presentes", {
  for (nombre in names(.ntb_blancos)) {
    x <- c(rep("1.234,50", 6L), "2.500,25", rep(.ntb_blancos[[nombre]], 3L), NA)
    directo <- lupa:::.analizar_numeros_texto_directo(x)
    vocabulario <- lupa:::.analizar_numeros_texto(x, vocabulario = unique(x))
    for (campo in c("n", "n_presentes", "proporcion", "convencion")) {
      expect_identical(vocabulario[[campo]], directo[[campo]],
                       info = paste(nombre, campo))
    }
    expect_equal(directo$n_presentes, 7, info = nombre)
    expect_identical(directo$convencion, "decimal_coma", info = nombre)
  }
})

test_that("los demas conteos que siguen a la inferencia usan el mismo blanco", {
  meses <- sprintf("2024-%02d", 1:12)
  for (nombre in names(.ntb_blancos)) {
    blanco <- .ntb_blancos[[nombre]]
    d <- data.frame(x = c(meses, rep(blanco, 3L)), stringsAsFactors = FALSE)
    perfil <- suppressWarnings(suppressMessages(
      perfilar(d, fecha = "2026-01-15", muestra = 14)
    ))
    expect_equal(perfil$columnas$n_fechas_excluidas_granularidad, 12,
                 info = nombre)
    # Si la columna puede ser numerica, en la cuenta de faltantes por el motor.
    expect_true(lupa:::.regla_ausencia_necesita_columna_dbi(
      c("-999", "1", "2", "3", blanco), c(1, 5, 5, 5, 6),
      list(mascara_numerica = c(TRUE, FALSE, FALSE, FALSE, FALSE)), NULL, ""
    ), info = nombre)
  }
})

test_that("lo que no se puede leer es un valor presente", {
  presentes <- lupa:::.presentes_para_convertir
  byte_suelto <- rawToChar(as.raw(0xE9))
  declarado <- paste0(intToUtf8(0xF1L), byte_suelto)
  duro_latin1 <- rawToChar(as.raw(0xA0))
  Encoding(duro_latin1) <- "latin1"
  expect_identical(
    presentes(c("a", byte_suelto, declarado, duro_latin1, intToUtf8(0xA0L),
                intToUtf8(0x200BL), "", " ", NA)),
    c(TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE)
  )
  expect_identical(presentes(factor(c("a", " ", NA))), c(TRUE, FALSE, FALSE))
})
