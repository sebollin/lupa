# El plan de limpieza sobre una tabla con ausencia declarada: lo que propone y
# aplica solo tiene que valer sobre las celdas guardadas, que es lo que encuentra
# al ejecutarse.

plan_declarado <- function(datos, ...) {
  perfil <- suppressWarnings(perfilar(
    datos, fecha = "2026-01-15", analizar_dependencias = FALSE, ...
  ))
  suppressWarnings(suppressMessages(planificar_limpieza(perfil, datos)))
}

aplicar_declarado <- function(plan, datos, ...) {
  suppressWarnings(suppressMessages(aplicar(plan, datos, ...)))
}

test_that("las filas duplicadas que conto el perfil son las que marca el plan", {
  casos <- list(
    cadena = list(
      datos = data.frame(k = c("S/D", NA, "b", "s/d"), x = c(1, 1, 3, 1)),
      args = list(cadenas_ausencia = "s/d"), grupo = c(1, 1, NA, 1)
    ),
    centinela = list(
      datos = data.frame(k = c("a", "a", "b"), x = c(-999, NA, 3)),
      args = list(sentinelas_numericos = -999), grupo = c(1, 1, NA)
    ),
    por_columna = list(
      datos = data.frame(k = c("S/D", NA, "S/D"), x = c(-9, NA, 3)),
      args = list(cadenas_ausencia = list(k = "s/d"),
                  sentinelas_numericos = list(x = -9)), grupo = c(1, 1, NA)
    ),
    texto = list(
      datos = data.frame(t = c("-999,00", "1,5", "2,25", "3,75", "4,5", "5,5",
                               "-999")),
      args = list(sentinelas_numericos = -999),
      grupo = c(1, NA, NA, NA, NA, NA, 1)
    ),
    # El plan tambien cambia el nombre de la columna declarada.
    nombre = list(
      datos = data.frame(` K raro ` = c("S/D", NA, "b"), x = c(1, 1, 3),
                         check.names = FALSE),
      args = list(cadenas_ausencia = list(` K raro ` = "s/d")),
      grupo = c(1, 1, NA)
    )
  )
  for (caso in names(casos)) {
    x <- casos[[caso]]
    plan <- do.call(plan_declarado, c(list(x$datos), x$args))
    accion <- plan[plan$estrategia == "marcar_filas_duplicadas", ]
    expect_identical(nrow(accion), 1L, info = caso)
    expect_true(accion$aplicar, info = caso)
    r <- aplicar_declarado(plan, x$datos)
    registro <- as.data.frame(r$registro)
    expect_identical(unique(registro$estado), "ejecutada", info = caso)
    expect_equal(as.numeric(r$datos$.grupo_duplicado), x$grupo, info = caso)
    # Marcar no toca las celdas declaradas: un centinela espera la decision.
    if (caso == "centinela") expect_equal(r$datos$x, x$datos$x)
  }
  # Quitar las repetidas, si se elige, quita las mismas.
  x <- casos$centinela
  plan <- do.call(plan_declarado, c(list(x$datos), x$args))
  plan$aplicar <- plan$estrategia == "conservar_primera_duplicada"
  r <- aplicar_declarado(plan, x$datos, permitir_eliminacion = TRUE)
  expect_equal(r$datos$k, c("a", "b"))
  # Sin nada declarado la accion no lleva nada nuevo.
  plan <- plan_declarado(data.frame(k = c("a", "a"), x = c(1, 1)))
  accion <- plan[plan$estrategia == "marcar_filas_duplicadas", ]
  expect_named(accion$parametros[[1L]], c("columna_marca", "columna_grupo"))
})

test_that("una conversion que junta dos escrituras del centinela no es reversible", {
  # El centinela espera la decision del usuario: la conversion a numero lo
  # encuentra guardado, y `-999,00` y `-999` quedan iguales.
  datos <- data.frame(t = c("-999,00", "1,5", "2,25", "3,75", "4,5", "5,5",
                            "-999"))
  plan <- plan_declarado(datos, sentinelas_numericos = -999)
  accion <- plan[plan$estrategia == "convertir_numero_regional", ]
  expect_true(accion$destructiva)
  expect_false(accion$reversible)
  expect_false(accion$aplicar)
  expect_equal(aplicar_declarado(plan, datos)$datos$t, datos$t)
  # Con una sola escritura no se pierde nada, y se convierte como siempre.
  datos$t[7] <- "6,5"
  plan <- plan_declarado(datos, sentinelas_numericos = -999)
  accion <- plan[plan$estrategia == "convertir_numero_regional", ]
  expect_true(accion$reversible)
  expect_true(accion$aplicar)
  # Las cadenas si las convierte el plan, antes: no estorban.
  datos <- data.frame(t = c("S/D", "1,5", "2,25", "3,75", "4,5", "5,5", "s/d"))
  plan <- plan_declarado(datos, cadenas_ausencia = "s/d")
  accion <- plan[plan$estrategia == "convertir_numero_regional", ]
  expect_true(accion$aplicar)
  r <- aplicar_declarado(plan, datos)
  expect_equal(r$datos$t, c(NA, 1.5, 2.25, 3.75, 4.5, 5.5, NA))
  expect_identical(unique(as.data.frame(r$registro)$estado), "ejecutada")
})

test_that("con una columna protegida, los duplicados se marcan sin publicar el centinela", {
  publica <- function(x, valor) {
    any(grepl(valor, unlist(lapply(x, function(v) {
      if (is.list(v)) vapply(v, function(w) paste(deparse(w), collapse = ""), "")
      else as.character(v)
    })), ignore.case = TRUE))
  }
  documentos <- c("12345672", "23456785", "34567898", "45678909", "56789012")
  # Repetido cinco veces, como un relleno: se resuelve sobre los datos.
  datos <- data.frame(
    cedula = c(documentos, "99999999", NA, rep("99999999", 4)),
    v = c(1:5, 2, 2, 2, 7:9)
  )
  plan <- plan_declarado(
    datos, sentinelas_numericos = 99999999, proteger_datos_personales = TRUE,
    columnas_personales = "cedula"
  )
  accion <- plan[plan$estrategia == "marcar_filas_duplicadas", ]
  expect_true(accion$aplicar)
  expect_true(accion$parametros[[1L]]$valores_enmascarados)
  expect_false(publica(plan, "99999999"))
  r <- aplicar_declarado(plan, datos)
  expect_equal(as.numeric(r$datos$.grupo_duplicado), c(rep(NA, 5), 1, 1, 1, NA, NA, NA))
  expect_false(publica(as.data.frame(r$registro), "99999999"))
  # Un documento cualquiera declarado centinela no se puede reconstruir.
  datos$cedula[6:11] <- c("67890124", NA, rep("67890124", 4))
  plan <- plan_declarado(
    datos, sentinelas_numericos = 67890124, proteger_datos_personales = TRUE,
    columnas_personales = "cedula"
  )
  accion <- plan[plan$estrategia %in% c(
    "marcar_filas_duplicadas", "conservar_primera_duplicada"
  ), ]
  expect_identical(as.character(accion$estado), rep("bloqueada", 2L))
  expect_false(any(accion$aplicar))
  expect_false(publica(plan, "67890124"))
  # La cadena declarada es vocabulario del usuario: guarda su valor.
  datos$cedula[6:11] <- c("SIN-DOC-77", NA, rep("sin-doc-77", 4))
  plan <- plan_declarado(
    datos, cadenas_ausencia = "SIN-DOC-77", proteger_datos_personales = TRUE,
    columnas_personales = "cedula"
  )
  r <- aplicar_declarado(plan, datos)
  expect_equal(as.numeric(r$datos$.grupo_duplicado), c(rep(NA, 5), 1, 1, 1, NA, NA, NA))
})

test_that("una conversion espera a la cadena declarada que el plan no convierte solo", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  casos <- list(
    convertir_numero_regional = list(
      datos = data.frame(t = c("S/D", "1,5", "2,25", "3,75", "4,5", "5,5",
                               "s/d")),
      cadena = "s/d", queda = c(NA, 1.5, 2.25, 3.75, 4.5, 5.5, NA)
    ),
    convertir_tipo = list(
      datos = data.frame(t = c("01/01/1900", "2020-01-02", "2020-01-03",
                               "2020-02-04", "2021-05-06", "2021-05-07")),
      cadena = "01/01/1900",
      queda = as.Date(c(NA, "2020-01-02", "2020-01-03", "2020-02-04",
                        "2021-05-06", "2021-05-07"))
    )
  )
  for (conversion in names(casos)) {
    x <- casos[[conversion]]
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    DBI::dbWriteTable(con, "t", x$datos)
    # Sin valores de celda, el perfil no dice que textos conto como ausentes.
    perfil <- suppressWarnings(perfilar_dbi(
      con, "t", cadenas_ausencia = x$cadena, incluir_valores = FALSE
    ))$perfil_muestra
    DBI::dbDisconnect(con)
    plan <- suppressWarnings(planificar_limpieza(perfil, x$datos))
    de <- function(e) plan$estrategia == e
    expect_false(plan$aplicar[de("convertir_ausencias_textuales")])
    expect_false(plan$aplicar[de(conversion)], info = conversion)
    expect_false(plan$recomendada[de(conversion)], info = conversion)
    expect_match(plan$justificacion[de(conversion)],
                 "junto con `convertir_ausencias_textuales`", fixed = TRUE)
    r <- aplicar_declarado(plan, x$datos)
    expect_equal(r$datos$t, x$datos$t, info = conversion)
    expect_false("fallida" %in% as.data.frame(r$registro)$estado)
    # Activadas las dos, se convierte.
    plan$aplicar[de("convertir_ausencias_textuales") | de(conversion)] <- TRUE
    r <- aplicar_declarado(plan, x$datos)
    expect_equal(r$datos$t, x$queda, info = conversion)
  }
})
