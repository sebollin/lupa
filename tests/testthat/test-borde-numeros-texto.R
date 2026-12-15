# Un numero escrito con un espacio de planilla (U+00A0, U+3000) al borde se lee
# igual que con uno comun: el mismo borde que cuenta `n_espacios_borde`. Los
# lectores recortaban con `trimws()`, que solo quita los de ASCII: un `-999`
# declarado era un faltante disfrazado y, en el mismo perfil, un texto que no se
# lee como numero; un `1.234,5` quedaba fuera del maximo y de la media.
testthat::skip_on_cran()

.bnt_borde <- function(x, cuales, espacio) {
  x[cuales] <- paste0(espacio, x[cuales], espacio)
  x
}

.bnt_casos <- list(
  centinela = list(x = rep("-999", 10L), cuales = 9:10, sentinelas = -999),
  entero = list(x = c(1:9, "-999"), cuales = c(1L, 9:10), sentinelas = -999),
  todos = list(x = as.character(101:120), cuales = 1:20, sentinelas = numeric()),
  coma = list(x = c("1,5", "2,5", "3,25", "1.234,5", "7,5"), cuales = 4L,
              sentinelas = numeric()),
  centinela_coma = list(x = c("1,5", "2,5", "3,25", "8,75", "-999,00"),
                        cuales = 5L, sentinelas = -999),
  moneda = list(x = c("$ 1.500,50", "$ 2.500,25", "$ 12,75", "$ 80,10"),
                cuales = c(2L, 4L), sentinelas = numeric()),
  ceros = list(x = c("0012", "0034", "0056", "0078", "0090"), cuales = 2:3,
               sentinelas = numeric()),
  moneda_ceros = list(x = c("0012,50 USD", "0034,50 USD", "0056,50 USD"),
                      cuales = 1:3, sentinelas = numeric()),
  ancho = list(x = c("9007199254740993", "5", "7", "9"), cuales = 1L,
               sentinelas = numeric()),
  lista = list(x = c("10,20", "30,40", "10", "20", "30", "40", "50", "60"),
               cuales = c(2L, 5L), sentinelas = numeric())
)

.bnt_espacios <- c(duro = intToUtf8(160L), ideografico = intToUtf8(0x3000L))

# Lo que describe los espacios mismos, y lo que se cuenta o se publica sobre el
# texto tal como esta escrito, si depende de cual espacio es.
.bnt_lectura <- c(
  "tipo_inferido", "minimo", "maximo", "minimo_exacto", "maximo_exacto", "media",
  "mediana", "desvio", "n_ceros", "n_negativos", "n_faltantes",
  "n_faltantes_disfrazados", "n_valores_excluidos_resumen",
  "estado_resumen_cuantitativo", "n_espacios_borde", "numero_texto_convencion",
  "n_numeros_texto"
)

test_that("el borde de un numero escrito no depende de que espacio es", {
  for (nombre in names(.bnt_casos)) {
    caso <- .bnt_casos[[nombre]]
    perfil <- function(espacio) {
      d <- data.frame(x = .bnt_borde(caso$x, caso$cuales, espacio))
      p <- suppressWarnings(perfilar(
        d, fecha = "2026-01-15", sentinelas_numericos = caso$sentinelas
      ))
      acciones <- as.data.frame(planificar_limpieza(p))$estrategia
      list(
        fila = as.data.frame(p$columnas)[
          intersect(.bnt_lectura, names(p$columnas))
        ],
        acciones = setdiff(acciones, "normalizar_espacios_invisibles")
      )
    }
    comun <- perfil(" ")
    for (cual in names(.bnt_espacios)) {
      expect_equal(perfil(.bnt_espacios[[cual]]), comun,
                   info = paste(nombre, cual))
    }
  }
})

test_that("un numero con un espacio de planilla al borde entra en el resumen", {
  x <- .bnt_borde(.bnt_casos$coma$x, 4L, .bnt_espacios[["duro"]])
  fila <- perfilar(data.frame(x = x), fecha = "2026-01-15")$columnas
  expect_equal(fila$maximo, 1234.5)
  expect_equal(fila$media, mean(c(1.5, 2.5, 3.25, 1234.5, 7.5)))
  expect_equal(fila$n_valores_excluidos_resumen, 0)
  x <- .bnt_borde(as.character(1:20), 1:20, .bnt_espacios[["ideografico"]])
  expect_identical(inferir_tipo(x)$tipo, "entero")
  # Un espacio adentro no es el borde.
  adentro <- paste0("1", .bnt_espacios[["duro"]], "5")
  expect_identical(inferir_tipo(rep(adentro, 5L))$tipo, "texto")
  # Y el valor que ahora se publica se protege con el mismo borde.
  expect_identical(
    lupa:::.aparece_en_columnas(
      c(12, 13), list(x = paste0("12", .bnt_espacios[["duro"]])), "x"
    ), c(TRUE, FALSE)
  )
})

test_that("un centinela con un espacio de planilla no es un texto ilegible", {
  .mlo_con_tablas("sqlite", "t", function(con) {
    x <- .bnt_borde(rep("-999", 10L), 10L, .bnt_espacios[["duro"]])
    x <- .bnt_borde(x, 9L, .bnt_espacios[["ideografico"]])
    DBI::dbWriteTable(con, "t", data.frame(id = 1:10, x = x))
    for (via in list(list(), list(universo = "muestra_motor", muestra_motor = 100,
                                  bloque_muestra = "solo_agregados"))) {
      r <- .mlo_callar(do.call(perfilar_dbi, c(
        list(con, "t", fecha = "2026-01-15", sentinelas_numericos = -999,
             cadenas_ausencia = "S/D"), via
      )))
      # Con la tabla entera, los disfrazados estan en el perfil de la muestra.
      z <- (if (length(via)) r$resumen_tabla else r$perfil_muestra)$columnas
      expect_equal(z$n_faltantes_disfrazados[z$columna == "x"], 10)
      sql <- r$resumen_tabla$sql
      motivo <- sql$motivo[sql$columna == "x" & sql$metrica == "media"]
      expect_match(motivo, "son faltantes disfrazados")
      expect_no_match(motivo, "no se leen como")
    }
  })
})
