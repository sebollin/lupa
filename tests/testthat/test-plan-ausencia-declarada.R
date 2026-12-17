# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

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

test_that("con un centinela tapado, una accion sale lista solo si toca lo mismo", {
  publica <- function(x, valor) {
    any(grepl(valor, unlist(lapply(x, function(v) {
      if (is.list(v)) vapply(v, function(w) paste(deparse(w), collapse = ""), "")
      else as.character(v)
    })), ignore.case = TRUE))
  }
  documentos <- c(12345672, 23456785, 34567898, 45678909, 56789012, 41234567)
  n <- 24L
  fondo <- function(valor) {
    data.frame(
      dni = c(valor, NA, rep(documentos, length.out = n - 2L) + seq_len(n - 2L)),
      cuenta = c(555, 555, rep(888888, 5), seq_len(n - 7L) * 11),
      nombre = c("a", "a", "x", "y", letters[seq_len(n - 4L)])
    )
  }
  casos <- list(
    # Las dos primeras filas son iguales solo por el centinela.
    cambia = list(datos = fondo(12345678), valor = 12345678),
    # Repetido como un relleno, y con otro relleno que nadie declaro.
    relleno = list(datos = {
      d <- fondo(99999999)
      d$dni[c(8:12)] <- 99999999
      d$cuenta[3:7] <- 777777
      d
    }, valor = 99999999),
    # El centinela esta, y ninguna fila se vuelve igual por leerlo.
    no_cambia = list(datos = {
      d <- fondo(12345678)
      d$nombre[2] <- "otra"
      d[5, ] <- d[4, ]
      d
    }, valor = 12345678),
    # El mismo numero, en una columna que no es personal.
    en_otra = list(datos = {
      d <- fondo(12345678)
      d$cuenta[3] <- 12345678
      d$cuenta[20:24] <- c(9000, 9001, 9002, 12345678, 12345678)
      d
    }, valor = 12345678)
  )
  listas <- character()
  for (caso in names(casos)) for (regla in c(FALSE, TRUE)) {
    datos <- casos[[caso]]$datos
    valor <- casos[[caso]]$valor
    args <- c(
      list(sentinelas_numericos = valor, columnas_personales = "dni"),
      if (regla) list(aplicabilidad = list(cuenta = ~ !is.na(dni)))
    )
    plan <- do.call(plan_declarado, c(
      list(datos, proteger_datos_personales = TRUE), args
    ))
    verdad <- do.call(plan_declarado, c(
      list(datos, proteger_datos_personales = FALSE), args
    ))
    expect_false(publica(plan, as.character(valor)), info = caso)
    tratan <- c("convertir_sentinelas_numericos", "convertir_ausencias_textuales")
    for (i in which(as.character(plan$estado) == "lista" &
                      !plan$estrategia %in% tratan)) {
      donde <- paste(caso, regla, plan$estrategia[[i]], plan$columna[[i]])
      j <- which(verdad$estrategia == plan$estrategia[[i]] &
                   verdad$columna %in% plan$columna[[i]])
      expect_length(j, 1L)
      a <- aplicar_una(plan, i, datos)
      b <- aplicar_una(verdad, j, datos)
      expect_equal(a$datos, b$datos, ignore_attr = TRUE, info = donde)
      listas <- c(listas, donde)
    }
    estado <- function(e) as.character(plan$estado[plan$estrategia == e])
    if (caso %in% c("cambia", "relleno")) {
      expect_identical(estado("marcar_filas_duplicadas"), "bloqueada", info = caso)
      expect_identical(estado("conservar_primera_duplicada"), "bloqueada")
    }
  }
  # Lo que se demuestra sigue disponible.
  expect_true("no_cambia FALSE marcar_filas_duplicadas NA" %in% listas)
  expect_true("no_cambia FALSE conservar_primera_duplicada NA" %in% listas)
  # Escrito el valor, la accion bloqueada se ejecuta.
  datos <- casos$cambia$datos
  plan <- plan_declarado(
    datos, sentinelas_numericos = 12345678, columnas_personales = "dni",
    proteger_datos_personales = TRUE
  )
  i <- which(plan$estrategia == "marcar_filas_duplicadas")
  expect_match(plan$justificacion[[i]], "ausencia_declarada", fixed = TRUE)
  plan$parametros[[i]]$ausencia_declarada$sentinelas_numericos <- 12345678
  plan$estado[[i]] <- "lista"
  expect_identical(which(aplicar_una(plan, i, datos)$datos$.grupo_duplicado == 1),
                   c(1L, 2L))
  # La cadena declarada es vocabulario del usuario: guarda su valor.
  datos <- data.frame(
    cedula = c("12345672", "23456785", "34567898", "45678909", "56789012",
               "SIN-DOC-77", NA, rep("sin-doc-77", 4)),
    v = c(1:5, 2, 2, 2, 7:9)
  )
  plan <- plan_declarado(
    datos, cadenas_ausencia = "SIN-DOC-77", proteger_datos_personales = TRUE,
    columnas_personales = "cedula"
  )
  r <- aplicar_declarado(plan, datos)
  expect_equal(as.numeric(r$datos$.grupo_duplicado),
               c(rep(NA, 5), 1, 1, 1, NA, NA, NA))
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

test_that("cada accion del catalogo toca lo mismo que en la gemela con NA", {
  de_tipo <- .estrategias_cambio_de_tipo
  vistas <- character()
  tablas <- tablas_plan()
  for (tabla in names(tablas)) for (regla in c(FALSE, TRUE)) {
    g <- planes_gemelos(tablas[[tabla]], regla,
                        clave = if (tabla == "clave") "x")
    for (i in which(as.character(g$declarada$estado) == "lista")) {
      estrategia <- g$declarada$estrategia[[i]]
      columna <- g$declarada$columna[[i]]
      donde <- paste(tabla, if (regla) "con regla", estrategia, columna)
      vistas <- union(vistas, sub("__.*$", "__", estrategia))
      # Una conversion de tipo cambia la columna entera: va con la de cadenas, que
      # quita antes las declaradas, y sola deja la columna como estaba.
      con <- i
      if (estrategia %in% de_tipo &&
          grepl("necesita que se aplique tambi\u00e9n",
                g$declarada$justificacion[[i]], fixed = TRUE)) {
        sola <- aplicar_una(g$declarada, i, g$datos)
        expect_identical(sola$registro$estado, "fallida", info = donde)
        expect_equal(sola$datos, g$datos, ignore_attr = TRUE, info = donde)
        con <- c(i, which(
          g$declarada$estrategia == "convertir_ausencias_textuales" &
            g$declarada$columna %in% columna
        ))
      }
      a <- aplicar_una(g$declarada, con, g$datos)
      if (estrategia %in% .estrategias_de_la_ausencia) {
        # En la gemela no hay que convertir nada: dejan la tabla como ella.
        expect_equal(a$registro$n_cambiadas, g$declarada$n_afectadas[[i]],
                     info = donde)
        expect_equal(gemela_plan(a$datos), gemela_plan(g$datos),
                     ignore_attr = TRUE, info = donde)
        next
      }
      j <- which(g$gemela$estrategia == estrategia & g$gemela$columna %in% columna)
      expect_length(j, 1L)
      b <- aplicar_una(g$gemela, j, gemela_plan(g$datos))
      propio <- a$registro[a$registro$estrategia == estrategia, ]
      expect_identical(propio$estado, b$registro$estado, info = donde)
      # Las mismas filas, columnas, marcas y valores.
      expect_equal(gemela_plan(a$datos), gemela_plan(b$datos),
                   ignore_attr = TRUE, info = donde)
      # La conversion conserva el valor guardado de un centinela que nadie
      # convirtio a `NA`: es una celda mas de la columna, y la cuenta la incluye.
      if (estrategia %in% de_tipo) next
      expect_equal(g$declarada$n_afectadas[[i]], g$gemela$n_afectadas[[j]],
                   info = donde)
      expect_equal(propio$n_cambiadas, b$registro$n_cambiadas, info = donde)
      # Y una celda declarada queda como estaba.
      if (estrategia %in% .estrategias_por_celda) {
        declaradas <- is.na(gemela_plan(g$datos)$x) & !is.na(g$datos$x)
        expect_identical(a$datos$x[declaradas], g$datos$x[declaradas],
                         info = donde)
      }
    }
    # El plan entero, como sale por omision.
    r <- aplicar_declarado(g$declarada, g$datos)
    expect_false("fallida" %in% as.data.frame(r$registro)$estado, info = tabla)
  }
  # El recorrido llega a todo lo que el ejecutor sabe hacer. Lo que no se compara se
  # nombra aca, con su razon; una estrategia nueva que nadie recorre falla.
  sin_comparar <- c(
    normalizar_nombres = "cambia los nombres: no lee ninguna celda",
    normalizar_nombres_snake_case = "cambia los nombres: no lee ninguna celda"
  )
  catalogo <- catalogo_ejecutor()
  expect_gt(length(catalogo), 25)
  expect_setequal(setdiff(catalogo, vistas), names(sin_comparar))
  expect_setequal(setdiff(vistas, catalogo), character())
})

test_that("una conversion no cuenta con celdas que la regla deja fuera", {
  # La conversion de cadenas respeta la regla, y la de tipo cambia la columna
  # entera: el "S/D" de fuera sigue ahi y no se puede leer.
  datos <- data.frame(
    tipo = c(rep("venta", 6), "regalo"),
    m = c("1,50", "2,50", "3,50", "4,50", "5,50", "6,50", "S/D")
  )
  plan <- plan_declarado(datos, cadenas_ausencia = "S/D",
                         aplicabilidad = list(m = ~ tipo == "venta"))
  accion <- plan[plan$estrategia == "convertir_numero_regional", ]
  expect_identical(as.character(accion$estado), "bloqueada")
  expect_false(accion$aplicar)
  # Tampoco si la regla alcanza a otra, que si se convierte antes.
  datos <- rbind(datos, data.frame(tipo = "venta", m = "s/d"))
  plan <- plan_declarado(datos, cadenas_ausencia = "S/D",
                         aplicabilidad = list(m = ~ tipo == "venta"))
  de <- function(e) plan[plan$estrategia == e, ]
  expect_true(de("convertir_ausencias_textuales")$aplicar)
  expect_identical(as.character(de("convertir_numero_regional")$estado),
                   "bloqueada")
  r <- aplicar_declarado(plan, datos)
  expect_false("fallida" %in% as.data.frame(r$registro)$estado)
  expect_identical(r$datos$m[7:8], c("S/D", NA))
})

test_that("una columna se convierte si lo unico que sobra es lo declarado", {
  fechas <- c("2020-01-22", "S/D", "23/01/2020", "2020-02-24", "25/05/2021",
              "2021-05-27", "28/06/2021", "2021-07-29", "30/08/2021", "31/08/2021")
  accion <- function(x) {
    plan <- plan_declarado(data.frame(f = x), cadenas_ausencia = "s/d")
    plan[plan$estrategia == "convertir_fecha_confirmada", ]
  }
  con <- accion(fechas)
  expect_identical(as.character(con$estado), "lista")
  expect_true(con$aplicar)
  expect_equal(con$n_afectadas, 9)
  # Otro texto, que nadie declaro, la bloquea como siempre.
  fechas[10] <- "pronto"
  expect_identical(as.character(accion(fechas)$estado), "bloqueada")
  # Lo mismo un numero escrito como texto: la accion es la de la gemela.
  enteros <- c("5", "3", "9", "12", "7", "7", "3", "20", "41", "8", "15", "2", "30",
               "5", "9")
  de_tipo <- function(x, ...) {
    plan <- plan_declarado(data.frame(id = seq_along(x), x = x), ...)
    plan <- plan[plan$estrategia == "convertir_tipo", ]
    list(estado = as.character(plan$estado), aplicar = plan$aplicar,
         n = plan$n_afectadas)
  }
  gemela <- de_tipo(c(enteros, NA))
  expect_identical(gemela, list(estado = "lista", aplicar = TRUE, n = 15))
  expect_identical(de_tipo(c(enteros, "s/d"), cadenas_ausencia = "S/D"), gemela)
  # El centinela que nadie convirtio es un entero: se conserva y se cuenta.
  expect_equal(de_tipo(c(enteros, "-999"), sentinelas_numericos = -999)$n, 16)
  expect_identical(
    de_tipo(c(enteros, "pronto"), cadenas_ausencia = "S/D")$estado, "bloqueada"
  )
  expect_identical(
    de_tipo(c(enteros, "pronto", "s/d"), cadenas_ausencia = "S/D")$estado,
    "bloqueada"
  )
})

test_that("una conversion anuncia las celdas que cambia, dentro y fuera de la regla", {
  numeros <- c("1,5", "2,25", "3,75", "4,5", "5,5", "999", "7,5")
  fechas <- c(format(as.Date("2020-01-01") + 1:5), "1900-01-01", "2020-01-08")
  regla <- list(t = ~ estado != "baja")
  casos <- list(
    # Dentro, la convierte antes la accion de cadenas; fuera, sigue guardada.
    list(numeros, 6, cadenas_ausencia = "999"),
    list(numeros, 7, cadenas_ausencia = "999", aplicabilidad = regla),
    list(numeros, 7, sentinelas_numericos = 999),
    list(numeros, 7, sentinelas_numericos = 999, aplicabilidad = regla),
    list(fechas, 6, cadenas_ausencia = "1900-01-01"),
    list(fechas, 7, cadenas_ausencia = "1900-01-01", aplicabilidad = regla),
    list(numeros, 7, aplicabilidad = regla)
  )
  for (i in seq_along(casos)) {
    caso <- casos[[i]]
    datos <- data.frame(t = caso[[1L]], estado = c(rep("alta", 5), "baja", "baja"))
    plan <- do.call(plan_declarado, c(list(datos), caso[-(1:2)]))
    accion <- plan[plan$estrategia %in% .estrategias_cambio_de_tipo, ]
    expect_identical(as.character(accion$estado), "lista", info = i)
    expect_equal(accion$n_afectadas, caso[[2L]], info = i)
    registro <- as.data.frame(aplicar_declarado(plan, datos)$registro)
    expect_equal(registro$n_cambiadas[registro$estrategia == accion$estrategia],
                 caso[[2L]], info = i)
  }
})

test_that("los ejemplos son de las celdas que la accion mira", {
  datos <- data.frame(
    estado = c(rep("alta", 25), "S/D", "S/D", "baja", "baja"),
    monto = c(seq(10, 20, length.out = 22), 500, 600, -999, 900, 950, 980, 990)
  )
  plan <- plan_declarado(
    datos, cadenas_ausencia = "s/d", sentinelas_numericos = -999,
    aplicabilidad = list(monto = ~ estado != "baja")
  )
  acciones <- plan[plan$hallazgo == "outliers", ]
  expect_equal(acciones$n_afectadas[[1L]], 2)
  ejemplos <- .ejemplos_grupo_crudos(acciones, datos)
  expect_identical(as.character(ejemplos), c("\"500\"", "\"600\""))
  # Los de texto, sin la celda declarada ni la que la regla deja fuera.
  datos <- data.frame(
    estado = c("alta", "alta", "alta", "alta", "baja", "S/D"),
    t = c("a ", " S/D ", "c", "d", " e", " f")
  )
  plan <- plan_declarado(datos, cadenas_ausencia = "s/d",
                         aplicabilidad = list(t = ~ estado != "baja"))
  acciones <- plan[plan$estrategia == "recortar_espacios", ]
  expect_equal(acciones$n_afectadas, 1)
  expect_identical(as.character(.ejemplos_grupo_crudos(acciones, datos)),
                   c("\"a \"", "\"c\"", "\"d\""))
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

test_that("guardar con proteccion tapa el centinela tambien en la declaracion del plan", {
  documentos <- c(12345672, 23456785, 34567898, 45678909, 56789012, 41234567)
  datos <- data.frame(
    dni = c(12345678, NA, documentos + 1, documentos + 2, 12345678),
    v = c(1, 1, 3:14, 99)
  )
  analisis <- suppressWarnings(suppressMessages(analizar(
    datos, argumentos_perfil = list(
      sentinelas_numericos = 12345678, columnas_personales = "dni"
    )
  )))
  marcar <- function(a) {
    a$plan_limpieza[a$plan_limpieza$estrategia == "marcar_filas_duplicadas", ]
  }
  expect_identical(
    marcar(analisis)$parametros[[1L]]$ausencia_declarada$sentinelas_numericos,
    12345678
  )
  archivo <- tempfile(fileext = ".rds")
  on.exit(unlink(archivo), add = TRUE)
  suppressWarnings(suppressMessages(guardar_analisis(
    analisis, archivo, proteger_datos_personales = TRUE
  )))
  leido <- leer_analisis(archivo)
  expect_false(any(grepl(
    "12345678", utils::capture.output(dput(unclass(leido$plan_limpieza))),
    fixed = TRUE
  )))
  # Sin el, las dos filas iguales no se encuentran: no queda lista.
  expect_identical(as.character(marcar(leido)$estado), "bloqueada")
  expect_false(marcar(leido)$aplicar)
})
