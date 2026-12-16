# Una columna de texto que `perfilar()` lee como numero tiene magnitudes tambien en el
# resumen de la tabla, sin declarar `cadenas_ausencia`: quedaban en `NA` aunque el paquete
# ya hubiera leido los valores. Donde la memoria no las da, la base tampoco.
testthat::skip_on_cran()

.tsc_datos <- function(n = 300L) {
  i <- seq_len(n)
  casi <- function(p) ifelse((i * 79L) %% 100L < p, as.character(i %% 97L), "x")
  data.frame(
    id = i,
    numero = c(sprintf("%.1f", i[-(1:2)] / 4), "", "x"),
    negativo = as.character(i %% 50L - 25L), casi80 = casi(80L),
    infinito = rep_len(c("1", "2", "Inf", "3.5", "4"), n),
    casi79 = casi(79L), codigo = sprintf("%05d", i),
    documento = paste0("1.", 100L + i %% 90L, ".", 100L + i %% 80L, "-", i %% 10L),
    hora = sprintf("%02d:%02d", i %% 24L, i %% 60L), version = paste0("1.", i %% 9L, ".2"),
    porcentaje = paste0(i %% 100L, "%"), palabra = paste0("c", i %% 12L),
    stringsAsFactors = FALSE
  )
}
.tsc_campos <- c("minimo", "maximo", "media", "mediana", "desvio", "n_ceros",
                 "n_negativos", "n_valores_excluidos_resumen")

.tsc_perfil <- function(con, tabla, ...) {
  .mlo_callar(perfilar_dbi(con, tabla, fecha = "2026-01-15", ...))$resumen_tabla
}

# Las cifras del resumen contra las de `perfilar()`, columna por columna.
.tsc_comparar <- function(resumen, memoria, etiqueta) {
  for (columna in names(.tsc_datos())[-1L]) for (campo in .tsc_campos) {
    esperado <- as.numeric(memoria[[campo]][memoria$columna == columna])
    if (campo == "n_valores_excluidos_resumen" && is.na(
      memoria$media[memoria$columna == columna]
    )) next
    expect_equal(
      as.numeric(resumen$columnas[[campo]][resumen$columnas$columna == columna]),
      esperado, tolerance = 1e-12, label = paste(etiqueta, columna, campo)
    )
  }
}

for (motor in c("sqlite", "duckdb", "pg", "mariadb", "mssql")) {
  test_that(paste("el resumen de la tabla da las cifras de la memoria:", motor), {
    datos <- .tsc_datos()
    memoria <- .mlo_callar(perfilar(datos, fecha = "2026-01-15"))$columnas
    con_cifras <- memoria$columna[!is.na(memoria$media)]
    expect_setequal(con_cifras, c("id", "numero", "negativo", "casi80", "infinito"))
    .mlo_con_tablas(motor, "lupa_altos_tsc", function(con) {
      DBI::dbWriteTable(con, "lupa_altos_tsc", datos)
      vias <- c(list(
        omision = list(), parte = list(muestra = 60),
        motor = list(universo = "muestra_motor", muestra_motor = 1000,
                     bloque_muestra = "solo_agregados")
      ), if (motor != "duckdb") list(
        bloques = list(bloque_filas = 77L),
        bloques_sin_perfil = list(bloque_filas = 77L, bloque_muestra = "solo_agregados")
      ))
      for (via in names(vias)) {
        resumen <- do.call(.tsc_perfil, c(list(con, "lupa_altos_tsc"), vias[[via]]))
        .tsc_comparar(resumen, memoria, paste(motor, via))
        sql <- resumen$sql[resumen$sql$metrica == "media", ]
        esperado <- if (via == "motor") "estimado" else "calculado"
        expect_setequal(sql$estado[sql$columna %in% con_cifras], esperado)
        expect_setequal(sql$estado[!sql$columna %in% con_cifras], "no_aplica")
      }
    })
  })
}

test_that("no cuesta una consulta, y lo que no se leyo sigue sin cifra", {
  skip_if_not_installed("RSQLite")
  .mlo_con_tablas("sqlite", c("numeros", "palabras"), function(con) {
    DBI::dbWriteTable(con, "numeros", data.frame(id = 1:300, v = as.character(1:300 * 7L)))
    DBI::dbWriteTable(con, "palabras", data.frame(id = 1:300, v = paste0("n", 1:300 * 7L)))
    media <- function(r) r$columnas$media[r$columnas$columna == "v"]
    for (muestra in c(Inf, 60)) {
      numeros <- .tsc_perfil(con, "numeros", muestra = muestra)
      palabras <- .tsc_perfil(con, "palabras", muestra = muestra)
      expect_equal(media(numeros), 1053.5)
      expect_true(is.na(media(palabras)))
      expect_identical(numeros$meta$consultas$emitidas, palabras$meta$consultas$emitidas)
    }
    agregados <- .tsc_perfil(con, "numeros", bloque_muestra = "solo_agregados")
    expect_true(is.na(media(agregados)))
    # Con mas distintos que la cota, los que se leyeron dependen del motor.
    testthat::local_mocked_bindings(
      .COTA_CARDINALIDAD_AUSENCIA_DBI = 100L, .package = "lupa"
    )
    truncada <- .tsc_perfil(con, "numeros", muestra = 60)
    expect_true(is.na(media(truncada)))
    expect_identical(
      truncada$sql$estado[truncada$sql$columna == "v" & truncada$sql$metrica == "media"],
      "no_aplica"
    )
  })
})

test_that("una regla que el SQL no aplica no mezcla dos universos en una fila", {
  skip_if_not_installed("RSQLite")
  .mlo_con_tablas("sqlite", "t", function(con) {
    DBI::dbWriteTable(con, "t", data.frame(
      g = c("a", "b", NA, "a"), x = c("1.5", "200", "3", "3.5")
    ))
    de_x <- function(regla, ...) {
      r <- .tsc_perfil(con, "t", aplicabilidad = list(x = regla), ...)$columnas
      r <- r[r$columna == "x", ]
      c(as.numeric(r$n_validos), as.numeric(r$n_no_aplica), r$media)
    }
    # La que el motor entiende vale para la cuenta y para la media.
    expect_equal(de_x(~ g == "a"), c(2, 1, 2.5))
    # La otra la aplica solo `perfil_muestra`. Leyo la tabla entera, y las tres
    # cifras salen de ahi: las filas 1 y 4, como en `perfilar()`.
    expect_equal(de_x(~ grepl("a", g)), c(2, 2, 2.5))
    # Con una parte de la tabla no hay de donde sacarlas, y no se dan las de
    # todas las filas.
    expect_true(all(is.na(de_x(~ grepl("a", g), muestra = 2)[c(1, 3)])))
  })
})

test_that("pasar de no tener la cifra a tenerla no es un cambio de los datos", {
  skip_if_not_installed("RSQLite")
  .mlo_con_tablas("sqlite", "t", function(con) {
    DBI::dbWriteTable(con, "t", .tsc_datos())
    nuevo <- .mlo_callar(perfilar_dbi(con, "t", fecha = "2026-01-15"))
    # Como lo guardaba la version anterior: sin magnitudes en las columnas de texto.
    viejo <- nuevo
    textos <- names(.tsc_datos())[-1L]
    tocar <- viejo$resumen_tabla$columnas$columna %in% textos
    for (campo in .tsc_campos) viejo$resumen_tabla$columnas[[campo]][tocar] <- NA
    filas <- viejo$resumen_tabla$sql$columna %in% textos &
      viejo$resumen_tabla$sql$metrica %in% .METRICAS_DE_MAGNITUD_DBI
    viejo$resumen_tabla$sql$estado[filas] <- "no_aplica"
    for (par in list(list(viejo, nuevo), list(nuevo, viejo))) {
      cambios <- as.data.frame(.mlo_callar(comparar_perfiles(par[[1L]], par[[2L]])))
      expect_false(any(cambios$columna %in% textos))
    }
  })
})
