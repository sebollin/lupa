# Un texto que pasa `max_largo_valor_vocabulario` no siempre llega a R: el motor
# manda en su lugar una marca con su largo y su MD5. Nada de lo que publica el
# perfil puede salir de la marca: ni el largo -61, el de ella-, ni un patron, ni
# la moda, ni el tipo, ni un valor del vocabulario.
testthat::skip_on_cran()

.tsl_marca <- function(i, caracteres = 12000, bytes = caracteres) {
  paste0(.MARCA_TEXTO_SIN_LEER[[1L]], caracteres, .MARCA_TEXTO_SIN_LEER[[2L]],
         bytes, .MARCA_TEXTO_SIN_LEER[[3L]], sprintf("%032x", i))
}

.tsl_perfil <- function(x, ...) {
  suppressWarnings(suppressMessages(perfilar(data.frame(x = x), ...)))
}

# La consulta que arma la marca la lleva escrita: no es un valor.
.tsl_rastros <- function(z) {
  if (is.list(z)) return(any(vapply(unclass(z), .tsl_rastros, logical(1L))))
  is.character(z) && any(grepl(.MARCA_TEXTO_SIN_LEER[[3L]], z, fixed = TRUE) &
                           !grepl("SELECT ", z, fixed = TRUE))
}

test_that("la marca no se publica como si fuera el texto", {
  x <- c(rep(.tsl_marca(1, 12000, 12400), 8), .tsl_marca(2, 15000, 15000),
         rep(c("alta", "baja"), 5), NA)
  p <- .tsl_perfil(x)
  k <- p$columnas
  expect_identical(k$tipo_inferido, "texto")
  expect_equal(k$n_distintos, 4)
  expect_equal(c(k$longitud_minima, k$longitud_maxima), c(4, 15000))
  expect_equal(k$longitud_media, (8 * 12000 + 15000 + 10 * 4) / 19)
  expect_equal(k$n_longitudes_resumidas, 19)
  # La frecuencia se sabe; cual es el texto, no.
  expect_true(is.na(k$moda))
  expect_equal(k$frecuencia_moda, 8)
  expect_identical(p$patrones$x$patron, "a+")
  expect_false(.tsl_rastros(p))

  cobertura <- p$cobertura_diagnosticos
  base <- cobertura[cobertura$diagnostico == "texto_largo_no_evaluado", ]
  expect_match(base$motivo, "9 valores de texto .* 15000 bytes y 15000 car")
  # De un texto que no llego no se sabe nada, tampoco si es un dato personal.
  expect_true(all(c("patron_raro", "espacios_sobrantes", "dato_personal_posible",
                    "moda") %in% cobertura$diagnostico))
})

test_that("una columna con un solo texto sin leer lo cita por lo que mide", {
  p <- .tsl_perfil(rep(.tsl_marca(1, 12000, 12400), 20))
  constante <- p$hallazgos[p$hallazgos$tipo_hallazgo == "constante", ]
  expect_identical(
    constante$evidencia,
    "Valor: texto de 12000 caracteres y 12400 bytes, sin leer; frecuencia: 20"
  )
  expect_false(.tsl_rastros(p))
  expect_false(.tsl_rastros(suppressMessages(planificar_limpieza(p))))
})

test_that("una columna toda de textos sin leer es texto y no un identificador", {
  k <- .tsl_perfil(vapply(1:40, .tsl_marca, ""))
  expect_identical(k$columnas$tipo_inferido, "texto")
  expect_identical(k$hallazgos$tipo_hallazgo[
    k$hallazgos$tipo_hallazgo %in% c("posible_identificador", "texto_truncado",
                                     "casi_duplicados_vocabulario", "patron_raro")
  ], character())
  # Sin repetidos no hay moda que callar.
  expect_false("moda" %in% k$cobertura_diagnosticos$diagnostico)
})

test_that("en memoria un texto largo se lee como siempre", {
  x <- c(rep(strrep("palabra larga ", 900), 8), rep(c("alta", "baja"), 5))
  k <- .tsl_perfil(x)
  expect_equal(k$columnas$longitud_maxima, 12600)
  expect_identical(k$columnas$moda, x[[1L]])
  expect_false("moda" %in% k$cobertura_diagnosticos$diagnostico)
  # Y una frase parecida no es una marca.
  parecida <- .tsl_perfil(rep(c("texto de 12000 caracteres", "otro"), 5))
  expect_equal(parecida$columnas$longitud_maxima, 25)
  expect_false("texto_largo_no_evaluado" %in%
                 parecida$cobertura_diagnosticos$diagnostico)
})

# Las cifras de la columna son las de `perfilar()` sobre la tabla leida, por
# todas las vias de lectura. Solo la moda puede faltar, si es uno de esos textos.
.tsl_contra_memoria <- function(motor) {
  .mlo_con_tablas(motor, "lupa_tsl", function(con) {
    largo <- strrep("palabra larga ", 900)
    d <- data.frame(
      id = 1:24,
      repetido = c(rep(largo, 12), rep("pendiente", 8), rep("final", 4)),
      unico = paste0(largo, 1:24),
      corto = rep(c("alta", "baja", "media"), 8)
    )
    .mlo_callar(DBI::dbWriteTable(con, "lupa_tsl", d))
    memoria <- .mlo_callar(perfilar(d, fecha = "2026-01-15"))$columnas
    iguales <- c("tipo_inferido", "n_distintos", "frecuencia_moda", "longitud_minima",
                 "longitud_maxima", "longitud_media", "n_longitudes_resumidas")
    en_motor <- !motor %in% c("sqlite", "duckdb")
    vias <- list(
      omision = list(), muestra = list(muestra = 24L),
      muestra_motor = list(universo = "muestra_motor", muestra_motor = 24L),
      # DuckDB no da la muestra junto con el resumen por bloques.
      bloques = if (motor != "duckdb") list(bloque_filas = 10L)
    )
    for (via in names(Filter(Negate(is.null), vias))) {
      p <- .mlo_callar(do.call(perfilar_dbi, c(
        list(con, "lupa_tsl", fecha = "2026-01-15"), vias[[via]]
      )))
      muestra <- p$perfil_muestra
      expect_equal(muestra$columnas[iguales], memoria[iguales],
                   ignore_attr = TRUE, label = paste(motor, via))
      expect_false(.tsl_rastros(unclass(muestra)), label = paste(motor, via))
      expect_identical(is.na(muestra$columnas$moda[[2L]]), en_motor,
                       label = paste(motor, via))
      cobertura <- muestra$cobertura_diagnosticos
      expect_setequal(
        cobertura$columna[cobertura$diagnostico == "texto_largo_no_evaluado"],
        c("repetido", "unico")
      )
      # Que falte la moda de un lado no es una divergencia.
      expect_false("divergencia" %in% p$resumen_tabla$cobertura$estado,
                   label = paste(motor, via))
    }
    # Con `Inf` los textos se leen enteros, como dice la ayuda.
    entero <- .mlo_callar(perfilar_dbi(
      con, "lupa_tsl", fecha = "2026-01-15", max_largo_valor_vocabulario = Inf
    ))$perfil_muestra$columnas
    expect_identical(entero$moda[[2L]], largo, label = motor)
  })
}

test_that("un texto largo se publica por lo que mide, en SQLite", {
  .tsl_contra_memoria("sqlite")
})

test_that("un texto largo se publica por lo que mide, en DuckDB", {
  .tsl_contra_memoria("duckdb")
})

test_that("un texto largo se publica por lo que mide, en PostgreSQL", {
  .tsl_contra_memoria("pg")
})

test_that("un texto largo se publica por lo que mide, en SQL Server", {
  .tsl_contra_memoria("mssql")
})
