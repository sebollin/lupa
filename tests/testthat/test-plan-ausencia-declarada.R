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
  # Ni se cuentan entre las que la conversion cambia.
  expect_equal(accion$n_afectadas, 5)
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
                 "necesita que se aplique tambi\u00e9n `convertir_ausencias_textuales`",
                 fixed = TRUE)
    r <- aplicar_declarado(plan, x$datos)
    expect_equal(r$datos$t, x$datos$t, info = conversion)
    expect_false("fallida" %in% as.data.frame(r$registro)$estado)
    # Activadas las dos, se convierte.
    plan$aplicar[de("convertir_ausencias_textuales") | de(conversion)] <- TRUE
    r <- aplicar_declarado(plan, x$datos)
    expect_equal(r$datos$t, x$queda, info = conversion)
  }
})

test_that("cada accion que compara celdas encuentra lo que conto el perfil", {
  v <- c("a", "b", "a", "c", "b", "d", "e", "f")
  n <- c(1, 2, 1, 4, 2, 6, 7, 8)
  casos <- list(
    filas = data.frame(k = c("S/D", NA, "b", "S/D"), x = c(1, 1, 3, 1)),
    columnas = data.frame(a = c("S/D", v), b = c(NA, v), i = 1:9),
    columnas_num = data.frame(a = c(-999, n), b = c(NA, n), i = 1:9),
    columnas_ambas = data.frame(a = c("S/D", v), b = c("s/d", v), i = 1:9),
    clave = data.frame(id = c("S/D", "a", "a", "b", "S/D", "c"), x = 1:6),
    clave_num = data.frame(id = c(-999, 1, 1, 2, -999, 3), x = 1:6),
    constante = data.frame(a = c(rep("x", 8), "S/D", "S/D"), b = 1:10),
    constante_num = data.frame(a = c(rep(5, 8), -999, -999), b = 1:10),
    atipicos = data.frame(
      x = c(-999, -999, seq(10, 60, length.out = 60), 900)
    )
  )
  gemela <- function(d) {
    d[] <- lapply(d, function(x) {
      x[tolower(as.character(x)) %in% c("s/d", "-999")] <- NA
      x
    })
    d
  }
  una <- function(plan, i, datos) {
    plan$aplicar <- seq_len(nrow(plan)) == i
    aplicar_declarado(plan, datos, permitir_eliminacion = TRUE)
  }
  vistas <- character()
  for (caso in names(casos)) {
    datos <- casos[[caso]]
    clave <- if (startsWith(caso, "clave")) list(clave = "id")
    plan <- do.call(plan_declarado, c(list(datos), clave, list(
      cadenas_ausencia = "s/d", sentinelas_numericos = -999
    )))
    par <- gemela(datos)
    plan_par <- do.call(plan_declarado, c(list(par), clave))
    for (i in which(plan$estrategia %in% .ACCIONES_QUE_COMPARAN &
                      plan$estado == "lista")) {
      donde <- paste(caso, plan$estrategia[[i]])
      j <- which(plan_par$estrategia == plan$estrategia[[i]] &
                   plan_par$columna %in% plan$columna[[i]])
      expect_length(j, 1L)
      r <- una(plan, i, datos)
      rp <- una(plan_par, j, par)
      registro <- as.data.frame(r$registro)
      expect_identical(registro$estado, "ejecutada", info = donde)
      expect_equal(registro$n_cambiadas, plan$n_afectadas[[i]], info = donde)
      expect_equal(plan$n_afectadas[[i]], plan_par$n_afectadas[[j]], info = donde)
      # Las mismas filas, columnas y marcas que con `NA` en esas celdas.
      expect_equal(gemela(r$datos), rp$datos, ignore_attr = TRUE, info = donde)
      vistas <- union(vistas, plan$estrategia[[i]])
    }
  }
  # `conservar_mas_completa` necesita una clave que pone el usuario.
  expect_setequal(vistas, setdiff(.ACCIONES_QUE_COMPARAN, "conservar_mas_completa"))
  datos <- data.frame(id = c("a", "a", "S/D", "S/D"), x = c("S/D", "v", "p", "q"))
  mantener <- .conservar_mas_completa(.datos_con_ausencia_del_plan(
    datos, list(cadenas_ausencia = "s/d")
  ), "id")
  expect_identical(mantener, c(FALSE, TRUE, TRUE, TRUE))
})

test_that("el perfil reconoce la marca de grupo con la misma declaracion", {
  datos <- data.frame(k = c("a", "a", "b"), x = c(-999, NA, 3))
  perfil <- perfilar(datos, sentinelas_numericos = -999, fecha = "2026-01-15")
  plan <- planificar_limpieza(perfil, datos)
  r <- aplicar_declarado(plan, datos)
  estado <- function(...) {
    m <- suppressWarnings(perfilar(r$datos, fecha = "2026-01-15", ...))
    m <- m$general$marcas_limpieza
    m$estado[m$marca == ".grupo_duplicado"]
  }
  expect_identical(estado(sentinelas_numericos = -999), "coincide")
  # Sin declararlo, esas dos filas ya no son iguales.
  expect_identical(estado(), "desactualizada")
  # Los ejemplos que se muestran para decidir son los de esas filas, tal como
  # estan guardadas.
  acciones <- plan[plan$hallazgo == "filas_duplicadas", ]
  expect_identical(
    .ejemplos_grupo_crudos(acciones, datos),
    c("fila 1 [grupo 1]: k=\"a\", x=\"-999\"",
      "fila 2 [grupo 1]: k=\"a\", x=<NA>")
  )
})
