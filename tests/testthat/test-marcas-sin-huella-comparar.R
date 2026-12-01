# comparar_perfiles() no da por de diseno el hallazgo de una marca cuyo
# registro no trae huella -el de una version anterior, o la tabla
# `general$marcas_limpieza` de un perfil pegada a los datos-. Sin huella no se
# puede confirmar que la columna sea la que escribio aplicar(): perfilar() la
# diagnostica como dato y la comparacion sigue ese diagnostico, con la razon en
# la fila. Que la marca aparezca o desaparezca sigue saliendo `ok`.
testthat::skip_on_cran()

.pmsh_a <- as.POSIXct("2026-01-01", tz = "UTC")
.pmsh_b <- as.POSIXct("2026-02-01", tz = "UTC")

.PMSH_MARCAS <- c(".fila_duplicada", ".grupo_duplicado", ".ausente_x")
.PMSH_ES_MARCA <- "La columna es una marca que agrega el plan"
.PMSH_SIN_HUELLA <- "registro sin huella"
# Las tres razones que puede llevar la fila de una marca sin huella: la
# severidad es la que publico perfilar(), la pone la comparacion, o el nombre
# se repite y no se sabe de cual columna es el hallazgo.
.PMSH_DEL_PERFIL <- "el hallazgo se compara como lo public"
.PMSH_DE_LA_COMPARACION <- "no una que publique"
.PMSH_REPETIDA <- "su nombre se repite en la tabla"

.pmsh_perfil <- function(d, fecha = .pmsh_a, ...) {
  suppressWarnings(suppressMessages(perfilar(d, fecha = fecha, ...)))
}

.pmsh_comparar <- function(a, b) {
  as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(a, b))))
}

.pmsh_datos <- function() {
  set.seed(11)
  n <- 300L
  x <- rnorm(n)
  x[sample(n, 50L)] <- NA
  d <- data.frame(id = c(1:298, 5L, 7L), x = x,
                  g = sample(letters[1:4], n, TRUE),
                  texto = sample(c("a", "b", "c"), n, TRUE),
                  stringsAsFactors = FALSE)
  rbind(d, d[1:15, ])
}

.pmsh_limpiar <- function(d0, ...) {
  plan <- suppressWarnings(suppressMessages(
    planificar_limpieza(.pmsh_perfil(d0, ...), d0)
  ))
  plan$aplicar <- as.logical(plan$recomendada)
  suppressWarnings(suppressMessages(aplicar(plan, d0)))$datos
}

# El registro como lo deja una version que no guardaba la huella.
.pmsh_sin_huella <- function(d) {
  attr(d, "marcas_limpieza") <- attr(d, "marcas_limpieza")[
    , c("marca", "columna"), drop = FALSE
  ]
  d
}

.pmsh_estados <- function(p) {
  m <- p$general$marcas_limpieza
  stats::setNames(as.character(m$estado), as.character(m$marca))
}

.pmsh_hallazgos <- function(cmp, columnas) {
  cmp[cmp$columna %in% columnas &
        cmp$aspecto %in% c("hallazgo", "severidad_hallazgo"), , drop = FALSE]
}

.pmsh_estructura <- function(cmp, columnas) {
  cmp[cmp$columna %in% columnas & cmp$aspecto == "columna", , drop = FALSE]
}

# La severidad que perfilar() le dio, en la entrega actual, al hallazgo del que
# habla cada fila de la comparacion; NA si esa entrega no lo publica (un
# hallazgo resuelto).
.pmsh_publicada <- function(filas, perfil) {
  h <- perfil$hallazgos
  tipo <- ifelse(filas$aspecto == "hallazgo", as.character(filas$valor_actual),
                 as.character(filas$evidencia))
  vapply(seq_len(nrow(filas)), function(i) {
    s <- as.character(h$severidad[
      as.character(h$columna) %in% filas$columna[[i]] &
        as.character(h$tipo_hallazgo) %in% tipo[[i]]
    ])
    if (length(s) == 1L) s else NA_character_
  }, character(1L))
}

.pmsh_dice <- function(texto, fragmento) {
  grepl(fragmento, as.character(texto), fixed = TRUE, useBytes = TRUE)
}

# Los hallazgos que no son `ok` de un perfil sobre unas columnas, como texto.
.pmsh_no_ok <- function(perfil, columnas) {
  h <- perfil$hallazgos
  h <- h[as.character(h$columna) %in% columnas &
           as.character(h$severidad) != "ok", , drop = FALSE]
  paste(h$columna, h$tipo_hallazgo, as.character(h$severidad))
}

test_that("el dato del usuario bajo una marca sin huella se compara como sin registro", {
  limpio <- .pmsh_limpiar(.pmsh_datos())
  antes <- .pmsh_perfil(limpio)
  usuario <- limpio
  usuario$.grupo_duplicado <- ifelse(usuario$g == "a", NA_integer_, 1L)
  firma <- function(f) {
    f <- f[as.character(f$severidad) != "ok", , drop = FALSE]
    paste(f$aspecto, f$cambio, as.character(f$severidad), f$valor_anterior,
          f$valor_actual)
  }
  # El control: la misma columna sin ningun registro.
  sin_registro <- usuario
  attr(sin_registro, "marcas_limpieza") <- NULL
  control <- .pmsh_hallazgos(
    .pmsh_comparar(antes, .pmsh_perfil(sin_registro, .pmsh_b)), ".grupo_duplicado"
  )
  expect_true(length(firma(control)) > 0L)
  # Los dos caminos que dejan un registro sin huella.
  del_perfil <- usuario
  attr(del_perfil, "marcas_limpieza") <- as.data.frame(antes$general$marcas_limpieza)
  for (despues in list(.pmsh_sin_huella(usuario), del_perfil)) {
    perfil <- .pmsh_perfil(despues, .pmsh_b)
    expect_identical(unname(.pmsh_estados(perfil)[".grupo_duplicado"]), "sin_huella")
    filas <- .pmsh_hallazgos(.pmsh_comparar(antes, perfil), ".grupo_duplicado")
    expect_setequal(firma(filas), firma(control))
    expect_false(any(.pmsh_dice(filas$descripcion, .PMSH_ES_MARCA)))
    expect_true(all(.pmsh_dice(filas$descripcion, .PMSH_SIN_HUELLA)))
  }
})

test_that("cada hallazgo de una marca sin huella sale con la severidad que publica perfilar()", {
  d0 <- .pmsh_datos()
  limpio <- .pmsh_limpiar(d0)
  n <- nrow(limpio)
  editada <- limpio
  editada$.ausente_x[] <- TRUE
  fila_reemplazada <- limpio
  fila_reemplazada$.fila_duplicada <- ifelse(seq_len(n) %% 5L < 2L, NA,
                                             fila_reemplazada$g == "a")
  grupo_reemplazado <- limpio
  grupo_reemplazado$.grupo_duplicado <- ifelse(grupo_reemplazado$g == "a",
                                               NA_integer_, 1L)
  texto <- limpio
  texto$.ausente_x <- rep(c("NA", "si", "no"), length.out = n)
  aire <- .pmsh_limpiar(datasets::airquality)
  marcas_aire <- as.character(attr(aire, "marcas_limpieza")$marca)
  expect_true(".outlier_Wind" %in% marcas_aire)
  aire_reemplazada <- aire
  aire_reemplazada$.outlier_Wind <- ifelse(seq_len(nrow(aire)) %% 2L == 0L,
                                           NA_real_, aire$Wind)
  claves0 <- data.frame(id = sprintf("K%03d", c(1:180, 1:20)),
                        valor = seq_len(200L) / 4,
                        stringsAsFactors = FALSE)
  claves <- .pmsh_limpiar(claves0, clave = "id")
  expect_true(".clave_duplicada" %in% names(claves))
  claves_reemplazada <- claves
  claves_reemplazada$.clave_duplicada <- ifelse(seq_len(nrow(claves)) %% 2L == 0L,
                                                NA, TRUE)
  casos <- list(
    list(crudo = d0, limpio = limpio, despues = limpio, marcas = .PMSH_MARCAS),
    list(crudo = d0, limpio = limpio, despues = editada, marcas = .PMSH_MARCAS),
    list(crudo = d0, limpio = limpio, despues = fila_reemplazada,
         marcas = .PMSH_MARCAS),
    list(crudo = d0, limpio = limpio, despues = grupo_reemplazado,
         marcas = .PMSH_MARCAS),
    list(crudo = d0, limpio = limpio, despues = texto, marcas = .PMSH_MARCAS),
    list(crudo = datasets::airquality, limpio = aire, despues = aire_reemplazada,
         marcas = marcas_aire),
    list(crudo = claves0, limpio = claves, despues = claves_reemplazada,
         marcas = ".clave_duplicada", clave = "id")
  )
  for (caso in casos) {
    perfilar_caso <- function(d, fecha) {
      if (is.null(caso$clave)) .pmsh_perfil(d, fecha) else
        .pmsh_perfil(d, fecha, clave = caso$clave)
    }
    despues <- perfilar_caso(.pmsh_sin_huella(caso$despues), .pmsh_b)
    expect_true(all(.pmsh_estados(despues) == "sin_huella"))
    publicado <- .pmsh_no_ok(despues, caso$marcas)
    # Cada caso tiene algo que perfilar() informa sobre una marca.
    expect_true(length(publicado) > 0L)
    # Desde el crudo las marcas no estaban: cada hallazgo que perfilar()
    # publica sobre ellas aparece, con su severidad.
    cmp <- .pmsh_comparar(perfilar_caso(caso$crudo, .pmsh_a), despues)
    filas <- .pmsh_hallazgos(cmp, caso$marcas)
    aparecidos <- filas[as.character(filas$severidad) != "ok", , drop = FALSE]
    expect_true(all(as.character(aparecidos$cambio) == "aparecido"))
    expect_setequal(
      paste(aparecidos$columna, aparecidos$valor_actual,
            as.character(aparecidos$severidad)),
      publicado
    )
    expect_true(all(.pmsh_dice(filas$descripcion, .PMSH_SIN_HUELLA)))
    expect_false(any(.pmsh_dice(filas$descripcion, .PMSH_ES_MARCA)))
    # Desde lo limpio con huella: toda fila de un hallazgo que la entrega
    # publica lleva la severidad que le dio su perfil.
    cmp <- .pmsh_comparar(perfilar_caso(caso$limpio, .pmsh_a), despues)
    filas <- .pmsh_hallazgos(cmp, caso$marcas)
    publicada <- .pmsh_publicada(filas, despues)
    expect_true(any(publicada %in% c("sospechoso", "error")))
    expect_identical(as.character(filas$severidad)[!is.na(publicada)],
                     publicada[!is.na(publicada)])
    expect_false(any(.pmsh_dice(filas$descripcion, .PMSH_ES_MARCA)))
  }
})

test_that("una columna que aparece bajo una marca sin huella sale ok como columna y con sus hallazgos", {
  limpio <- .pmsh_limpiar(.pmsh_datos())
  registro <- attr(.pmsh_sin_huella(limpio), "marcas_limpieza")
  sin_columna <- limpio
  sin_columna$.grupo_duplicado <- NULL
  attr(sin_columna, "marcas_limpieza") <- registro
  usuario <- limpio
  usuario$.grupo_duplicado <- ifelse(usuario$g == "a", NA_integer_, 1L)
  attr(usuario, "marcas_limpieza") <- registro
  despues <- .pmsh_perfil(usuario, .pmsh_b)
  cmp <- .pmsh_comparar(.pmsh_perfil(sin_columna), despues)
  # El limite: aparecer sigue siendo `ok` para una marca registrada, aunque la
  # columna sea del usuario; la evidencia dice que no se pudo confirmar.
  columna <- .pmsh_estructura(cmp, ".grupo_duplicado")
  expect_identical(as.character(columna$cambio), "aparecida")
  expect_identical(as.character(columna$severidad), "ok")
  expect_true(.pmsh_dice(columna$evidencia, .PMSH_SIN_HUELLA))
  # Sus hallazgos no: salen con la severidad del perfil.
  filas <- .pmsh_hallazgos(cmp, ".grupo_duplicado")
  publicada <- .pmsh_publicada(filas, despues)
  expect_false(anyNA(publicada))
  expect_true(any(publicada != "ok"))
  expect_identical(as.character(filas$severidad), publicada)
  # Y la que desaparece.
  regreso <- .pmsh_comparar(.pmsh_perfil(usuario), .pmsh_perfil(sin_columna, .pmsh_b))
  columna <- .pmsh_estructura(regreso, ".grupo_duplicado")
  expect_identical(as.character(columna$cambio), "desaparecida")
  expect_identical(as.character(columna$severidad), "ok")
  expect_true(.pmsh_dice(columna$evidencia, .PMSH_SIN_HUELLA))
})

test_that("lo limpiado sin huella publica el vacio de la marca de grupo como lo publica perfilar()", {
  d0 <- .pmsh_datos()
  limpio <- .pmsh_limpiar(d0)
  crudo <- .pmsh_perfil(d0)
  despues <- .pmsh_perfil(.pmsh_sin_huella(limpio), .pmsh_b)
  expect_setequal(names(.pmsh_estados(despues)), .PMSH_MARCAS)
  expect_true(all(.pmsh_estados(despues) == "sin_huella"))
  cmp <- .pmsh_comparar(crudo, despues)
  fila <- .pmsh_hallazgos(cmp, ".grupo_duplicado")
  fila <- fila[fila$valor_actual %in% "faltantes", , drop = FALSE]
  expect_equal(nrow(fila), 1L)
  publicada <- .pmsh_publicada(fila, despues)
  expect_true(publicada %in% c("sospechoso", "error"))
  expect_identical(as.character(fila$severidad), publicada)
  expect_true(.pmsh_dice(fila$descripcion, .PMSH_SIN_HUELLA))
  expect_false(.pmsh_dice(fila$descripcion, .PMSH_ES_MARCA))
  # Las tres marcas aparecen sin alarma, y la evidencia dice que su registro
  # no trae huella.
  columnas <- .pmsh_estructura(cmp, .PMSH_MARCAS)
  expect_setequal(columnas$columna, .PMSH_MARCAS)
  expect_true(all(as.character(columnas$cambio) == "aparecida"))
  expect_true(all(as.character(columnas$severidad) == "ok"))
  expect_true(all(.pmsh_dice(columnas$evidencia, .PMSH_SIN_HUELLA)))
  # Con la huella, la misma comparacion da las marcas por confirmadas.
  con_huella <- .pmsh_comparar(crudo, .pmsh_perfil(limpio, .pmsh_b))
  filas <- con_huella[con_huella$columna %in% .PMSH_MARCAS, , drop = FALSE]
  expect_true(nrow(filas) > 3L)
  expect_true(all(as.character(filas$severidad) == "ok"))
  expect_false(any(.pmsh_dice(filas$descripcion, .PMSH_SIN_HUELLA)))
  expect_false(any(.pmsh_dice(filas$evidencia, .PMSH_SIN_HUELLA)))
})

test_that("una marca intacta que pierde la huella no publica un cambio de estado", {
  limpio <- .pmsh_limpiar(.pmsh_datos())
  antes <- .pmsh_perfil(limpio)
  expect_true(all(.pmsh_estados(antes) == "coincide"))
  despues <- .pmsh_perfil(.pmsh_sin_huella(limpio), .pmsh_b)
  cmp <- .pmsh_comparar(antes, despues)
  expect_false(any(cmp$columna %in% .PMSH_MARCAS & cmp$aspecto == "columna"))
  # El vacio de la marca de grupo, que con huella era de diseno, pasa a la
  # severidad que le da perfilar() sin ella.
  filas <- .pmsh_hallazgos(cmp, .PMSH_MARCAS)
  expect_true(nrow(filas) > 0L)
  publicada <- .pmsh_publicada(filas, despues)
  expect_false(anyNA(publicada))
  expect_true(any(publicada != "ok"))
  expect_identical(as.character(filas$severidad), publicada)
  expect_true(all(.pmsh_dice(filas$descripcion, .PMSH_SIN_HUELLA)))
})

test_that("un perfil que no publica el estado de las marcas se compara como uno sin huella", {
  d0 <- .pmsh_datos()
  limpio <- .pmsh_limpiar(d0)
  crudo <- .pmsh_perfil(d0)
  sin_huella <- .pmsh_perfil(.pmsh_sin_huella(limpio), .pmsh_b)
  # El perfil de una version anterior: su tabla de marcas no trae `estado` ni
  # `posicion`.
  anterior <- sin_huella
  anterior$general$marcas_limpieza <- anterior$general$marcas_limpieza[
    , c("marca", "columna"), drop = FALSE
  ]
  cmp <- .pmsh_comparar(crudo, anterior)
  expect_identical(cmp, .pmsh_comparar(crudo, sin_huella))
  fila <- .pmsh_hallazgos(cmp, ".grupo_duplicado")
  fila <- fila[fila$valor_actual %in% "faltantes", , drop = FALSE]
  expect_equal(nrow(fila), 1L)
  expect_false(as.character(fila$severidad) == "ok")
  expect_true(.pmsh_dice(fila$descripcion, .PMSH_SIN_HUELLA))
  # Y como entrega anterior, contra lo limpio con huella.
  nuevo <- .pmsh_perfil(limpio, as.POSIXct("2026-03-01", tz = "UTC"))
  expect_identical(.pmsh_comparar(anterior, nuevo), .pmsh_comparar(sin_huella, nuevo))
})

test_that("quitar las marcas y volver a marcar deja un registro con huella", {
  d0 <- .pmsh_datos()
  limpio <- .pmsh_limpiar(d0)
  viejo <- .pmsh_sin_huella(limpio)
  # Un segundo aplicar() no firma lo que llego sin huella.
  expect_true(all(.pmsh_estados(.pmsh_perfil(.pmsh_limpiar(viejo))) == "sin_huella"))
  # La salida: quitar las columnas de marca y volver a planificar y aplicar.
  sin_marcas <- viejo
  for (marca in .PMSH_MARCAS) sin_marcas[[marca]] <- NULL
  expect_null(.pmsh_perfil(sin_marcas)$general$marcas_limpieza)
  rehecho <- .pmsh_limpiar(sin_marcas)
  despues <- .pmsh_perfil(rehecho, .pmsh_b)
  expect_setequal(names(.pmsh_estados(despues)), .PMSH_MARCAS)
  expect_true(all(.pmsh_estados(despues) == "coincide"))
  cmp <- .pmsh_comparar(.pmsh_perfil(d0), despues)
  filas <- cmp[cmp$columna %in% .PMSH_MARCAS, , drop = FALSE]
  expect_true(nrow(filas) > 3L)
  expect_true(all(as.character(filas$severidad) == "ok"))
  expect_false(any(.pmsh_dice(filas$descripcion, .PMSH_SIN_HUELLA)))
  expect_false(any(.pmsh_dice(filas$evidencia, .PMSH_SIN_HUELLA)))
})

test_that("la fila que gradua la comparacion no le atribuye su severidad a perfilar()", {
  # Una columna de texto registrada como marca sin huella, con un hallazgo que
  # solo se evalua sobre texto; en la entrega siguiente es un numero.
  texto <- data.frame(
    v = c(rep("1200%", 8L), "1201%", rep("3400%", 8L), "3401%", "10%", "20%"),
    id = seq_len(20L), stringsAsFactors = FALSE
  )
  names(texto)[[1L]] <- ".grupo_duplicado"
  attr(texto, "marcas_limpieza") <- data.frame(
    marca = ".grupo_duplicado", columna = NA_character_, stringsAsFactors = FALSE
  )
  numero <- texto
  numero$.grupo_duplicado <- as.numeric(sub("%", "", numero$.grupo_duplicado,
                                            fixed = TRUE))
  antes <- .pmsh_perfil(texto, analizar_dependencias = FALSE,
                        casi_duplicados_vocabulario = TRUE)
  despues <- .pmsh_perfil(numero, .pmsh_b, analizar_dependencias = FALSE,
                          casi_duplicados_vocabulario = TRUE)
  expect_identical(unname(.pmsh_estados(despues)), "sin_huella")
  # La entrega actual no publica nada sobre la columna.
  expect_false(any(as.character(despues$hallazgos$columna) %in% ".grupo_duplicado"))
  filas <- .pmsh_hallazgos(.pmsh_comparar(antes, despues), ".grupo_duplicado")
  expect_true(all(c("no_evaluado", "resuelto") %in% as.character(filas$cambio)))
  expect_true(any(as.character(filas$severidad) != "ok"))
  expect_true(all(.pmsh_dice(filas$descripcion, .PMSH_SIN_HUELLA)))
  expect_true(all(.pmsh_dice(filas$descripcion, .PMSH_DE_LA_COMPARACION)))
  expect_false(any(.pmsh_dice(filas$descripcion, .PMSH_DEL_PERFIL)))
})

test_that("la razon nombra a perfilar() solo en las filas que perfilar() publica", {
  d0 <- .pmsh_datos()
  limpio <- .pmsh_limpiar(d0)
  usuario <- limpio
  usuario$.grupo_duplicado <- ifelse(usuario$g == "a", NA_integer_, 1L)
  usuario <- .pmsh_sin_huella(usuario)
  pares <- list(
    list(.pmsh_perfil(d0), .pmsh_perfil(.pmsh_sin_huella(limpio), .pmsh_b)),
    list(.pmsh_perfil(limpio), .pmsh_perfil(usuario, .pmsh_b)),
    list(.pmsh_perfil(usuario), .pmsh_perfil(limpio, .pmsh_b)),
    list(.pmsh_perfil(usuario), .pmsh_perfil(.pmsh_sin_huella(limpio), .pmsh_b))
  )
  vistas <- character()
  for (par in pares) {
    filas <- .pmsh_hallazgos(.pmsh_comparar(par[[1L]], par[[2L]]), .PMSH_MARCAS)
    expect_true(nrow(filas) > 0L)
    expect_true(all(.pmsh_dice(filas$descripcion, .PMSH_SIN_HUELLA)))
    del_perfil <- .pmsh_dice(filas$descripcion, .PMSH_DEL_PERFIL)
    # Una de las dos razones, nunca las dos ni ninguna.
    expect_identical(.pmsh_dice(filas$descripcion, .PMSH_DE_LA_COMPARACION),
                     !del_perfil)
    # Donde la razon nombra a perfilar(), la entrega actual publica ese
    # hallazgo con esa severidad.
    publicada <- .pmsh_publicada(filas, par[[2L]])
    expect_false(anyNA(publicada[del_perfil]))
    expect_identical(as.character(filas$severidad)[del_perfil],
                     publicada[del_perfil])
    # Y donde no la nombra, no lo publica.
    expect_true(all(is.na(publicada[!del_perfil])))
    vistas <- c(vistas, paste(filas$aspecto, filas$cambio))
  }
  # Los pares recorren las dos clases de fila.
  expect_true(all(c("hallazgo aparecido", "severidad_hallazgo agravado",
                    "severidad_hallazgo atenuado", "hallazgo resuelto") %in%
                    vistas))
})

test_that("con el nombre de la marca repetido la fila dice que no se sabe de cual columna es", {
  limpio <- .pmsh_limpiar(.pmsh_datos())
  antes <- .pmsh_perfil(limpio)
  # Una copia del usuario con el nombre de la marca, puesta antes de la marca.
  copia <- data.frame(usuario = ifelse(limpio$g == "a", NA_integer_, 2L))
  doble <- cbind(copia, limpio)
  names(doble)[[1L]] <- ".grupo_duplicado"
  attr(doble, "marcas_limpieza") <- attr(.pmsh_sin_huella(limpio), "marcas_limpieza")
  despues <- .pmsh_perfil(doble, .pmsh_b)
  expect_equal(sum(as.character(despues$columnas$columna) == ".grupo_duplicado"), 2L)
  expect_identical(unname(.pmsh_estados(despues)[".grupo_duplicado"]), "sin_huella")
  filas <- .pmsh_hallazgos(.pmsh_comparar(antes, despues), ".grupo_duplicado")
  expect_true(nrow(filas) > 0L)
  expect_true(any(as.character(filas$severidad) != "ok"))
  expect_true(all(.pmsh_dice(filas$descripcion, .PMSH_REPETIDA)))
  expect_true(all(.pmsh_dice(filas$descripcion, .PMSH_SIN_HUELLA)))
  expect_false(any(.pmsh_dice(filas$descripcion, .PMSH_DEL_PERFIL)))
  expect_false(any(.pmsh_dice(filas$descripcion, .PMSH_ES_MARCA)))
  # Con la huella, las mismas homonimas no llevan esa razon.
  con_huella <- doble
  attr(con_huella, "marcas_limpieza") <- attr(limpio, "marcas_limpieza")
  filas <- .pmsh_hallazgos(
    .pmsh_comparar(antes, .pmsh_perfil(con_huella, .pmsh_b)), ".grupo_duplicado"
  )
  expect_true(nrow(filas) > 0L)
  expect_false(any(.pmsh_dice(filas$descripcion, .PMSH_SIN_HUELLA)))
})
