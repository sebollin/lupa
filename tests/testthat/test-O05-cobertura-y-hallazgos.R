# O05. Un diagnostico declinado por escrito no puede salir "resuelto".
#
# La cobertura declina `proximidad_vocabulario` y el hallazgo que ese
# diagnostico produce se llama `casi_duplicados_vocabulario`. La deriva armaba
# la clave con el primer nombre y la comparaba contra el segundo: nunca
# casaban, y un diagnostico que el perfil nuevo decia no haber evaluado se
# informaba **resuelto, severidad ok**, con `Norte` y `norte` todavia en la
# columna.
#
# No era un sitio sino una familia: al enumerar TODOS los nombres que la
# cobertura escribe, dos tenian hallazgo con otro nombre. La guarda de mas
# abajo recorre esos nombres leyendo las fuentes, asi que un diagnostico nuevo
# que se desencuentre falla aca en vez de callar en la deriva.

# Prueba de regresion: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true; en CRAN se saltea para que el check entre en sus tiempos.
testthat::skip_on_cran()

.o05_raiz <- function() {
  raiz <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
  if (!file.exists(file.path(raiz, "DESCRIPTION"))) return(NULL)
  raiz
}

test_that("un diagnostico que el perfil nuevo declino sale no_evaluado", {
  largo <- paste(rep("X", 10001L), collapse = "")
  antes <- data.frame(v = c("Norte", "norte", "Sur", "sur", "Este", "Oeste"),
                      stringsAsFactors = FALSE)
  despues <- data.frame(v = c("Norte", "norte", "Sur", "sur", "Este", "Oeste", largo),
                        stringsAsFactors = FALSE)
  deriva <- as.data.frame(comparar_perfiles(
    perfilar(antes, analizar_dependencias = FALSE,
             fecha = as.POSIXct("2026-01-01", tz = "UTC")),
    perfilar(despues, analizar_dependencias = FALSE,
             fecha = as.POSIXct("2026-01-02", tz = "UTC"))
  ))
  fila <- deriva[as.character(deriva$aspecto) == "hallazgo" &
                   as.character(deriva$valor_anterior) == "casi_duplicados_vocabulario", ,
                 drop = FALSE]
  expect_equal(nrow(fila), 1L)
  expect_identical(as.character(fila$cambio), "no_evaluado")
})

test_that("cada nombre de la cobertura casa con un hallazgo, esta mapeado o no produce ninguno", {
  # Bajo covr las pruebas corren sobre una copia instalada del paquete, que
  # trae su DESCRIPTION pero no las fuentes: lo que esta prueba lee no esta.
  skip_on_covr()
  raiz <- .o05_raiz()
  skip_if(is.null(raiz), "las fuentes del paquete no estan a la vista")
  fuentes <- vapply(
    list.files(file.path(raiz, "R"), pattern = "[.]R$", full.names = TRUE),
    function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
    character(1L)
  )
  todo <- paste(fuentes, collapse = "\n")

  tipos <- unique(regmatches(
    todo, gregexpr('\\.nuevo_hallazgo\\(\\s*[^,]+?,\\s*"[a-z_]+"', todo, perl = TRUE)
  )[[1L]])
  tipos <- unique(sub('^.*"([a-z_]+)"$', "\\1", tipos))
  # Este constructor usa `paste()` como primer argumento y la busqueda de arriba
  # no intenta resolver comas anidadas. Reconocerlo aqui evita que el mapa
  # central dependa de una forma accidental del analizador de la prueba.
  if (grepl(
    '\\.nuevo_hallazgo\\(\\s*paste\\([^)]*\\),\\s*"relacion_orden_columnas"',
    todo, perl = TRUE
  )) {
    tipos <- unique(c(tipos, "relacion_orden_columnas"))
  }
  # Control de la busqueda: si no leyo nada, todo lo de abajo pasaria en falso.
  expect_true("outliers" %in% tipos)
  expect_gt(length(tipos), 20L)

  # TRES constructores declaran cobertura, no uno. Mirando solo
  # `.nuevo_diagnostico_no_evaluado` se veian 17 de 54 declaraciones:
  # `validez_geometria`, escrita con `agregar_cobertura()`, se desencontraba de
  # `geometria_invalida` sin que esto se enterara. Una guarda con un punto ciego
  # es peor que ninguna, porque da confianza.
  constructores <- c(
    "\\.nuevo_diagnostico_no_evaluado", "agregar_cobertura",
    "\\.registro_cobertura_dbi"
  )
  diagnosticos <- character()
  for (constructor in constructores) {
    encontrados <- regmatches(
      todo, gregexpr(paste0(constructor, '\\(\\s*"[a-z_]+"'), todo, perl = TRUE)
    )[[1L]]
    # Cada constructor tiene que aportar algo: si uno deja de encontrarse, la
    # busqueda dejo de leerlo, y eso no puede pasar en silencio.
    expect_gt(length(encontrados), 0L, label = constructor)
    diagnosticos <- c(diagnosticos, sub('^.*"([a-z_]+)"$', "\\1", encontrados))
  }
  diagnosticos <- unique(diagnosticos)
  expect_true(all(c("proximidad_vocabulario", "validez_geometria") %in% diagnosticos))

  mapeados <- names(lupa:::.hallazgos_por_diagnostico)
  # Declaran cobertura sin producir un hallazgo propio: no hay nada con que
  # desencontrarse. `texto_no_descifrable` en particular NO se mapea: avisa
  # que ciertos valores quedaron fuera de TODOS los diagnosticos de texto, y
  # atarlo a uno solo seria falso.
  sin_hallazgo <- c(
    "relacion_aritmetica_columnas", "texto_no_descifrable",
    "comparar_equivalencia",
    # `detectar_deriva_calidad` declara que una serie de UNA sola medicion no tiene
    # par que comparar. Es una nota de la capa de comparacion, igual que
    # `comparar_equivalencia`: no declina un hallazgo del perfil, porque la deriva no
    # produce hallazgos.
    "detectar_deriva_calidad",
    # Notas PARCIALES: el chequeo se hizo, sobre menos valores o menos
    # dimensiones. No declinan un hallazgo entero.
    "resumen_cuantitativo", "dimensiones_geometria_no_evaluadas",
    # Una de tres condiciones de `posible_identificador`: sin ella el hallazgo
    # igual puede salir por las otras dos. Mapearla haria decir `no_evaluado`
    # sobre algo que tal vez se resolvio, y mapear de mas tambien miente.
    "secuencia_entera",
    # Notas de proceso de la lectura por DBI, sin hallazgo propio.
    "consistencia", "corroboracion", "fuente_bloques", "perfil_muestra",
    "resumen_tabla"
  )

  huerfanos <- setdiff(diagnosticos, c(tipos, mapeados, sin_hallazgo))
  expect_identical(huerfanos, character())

  # Y lo mapeado apunta a hallazgos que existen.
  expect_true(all(unlist(lupa:::.hallazgos_por_diagnostico) %in% tipos))
})

test_that("las dos listas de la familia del vocabulario dicen lo mismo", {
  # `.hallazgos_por_diagnostico` cuelga dos hallazgos de
  # `proximidad_vocabulario` y `.diagnosticos_relacion_textual` nombraba uno
  # solo: `variantes_equifrecuentes_vocabulario` quedaba afuera del motivo de
  # `no_evaluado` por cambio de tipo. Una regla escrita dos veces.
  expect_setequal(
    lupa:::.diagnosticos_relacion_textual,
    lupa:::.hallazgos_por_diagnostico$proximidad_vocabulario
  )
})

test_that("la geometria declinada se mapea a los hallazgos que suprime", {
  mapa <- lupa:::.hallazgos_por_diagnostico
  expect_identical(mapa$validez_geometria, "geometria_invalida")
  expect_identical(mapa$dominio_geometria, "coordenada_fuera_dominio")
  # Sin perfil geometrico no se evalua ninguno.
  expect_setequal(
    mapa$perfil_geometria,
    c("coordenada_fuera_dominio", "crs_no_declarado", "geometria_invalida",
      "geometria_vacia", "tipos_geometria_mixtos")
  )
})

test_that("cada dependencia que escribe la cobertura es un paquete declarado o un tope", {
  # La comparacion no afirma lo que un diagnostico decide en una columna donde
  # la cobertura de alguno de los dos perfiles le pone una dependencia: le
  # falto un paquete opcional o un tope corto su insumo
  # (`.politicas_cortes_deriva()`). Se recorren las llamadas a los
  # constructores de la cobertura y se lee su argumento `dependencia`: cada
  # una es un paquete de DESCRIPTION, un tope -de `perfilar()`, de una opcion o
  # interno- o la marca del texto largo, que es la de
  # `max_largo_valor_vocabulario`.
  skip_on_covr()
  raiz <- .o05_raiz()
  skip_if(is.null(raiz), "las fuentes del paquete no estan a la vista")
  # La firma es la del constructor: con una copia a la que le faltara un
  # argumento, las llamadas que lo usan no casaban y nadie las miraba.
  forma <- lupa:::.nuevo_diagnostico_no_evaluado
  constructores <- c(".nuevo_diagnostico_no_evaluado", "agregar_cobertura")
  dependencias <- character()
  llamadas <- 0L
  recorrer <- function(e) {
    if (!is.call(e)) return(invisible(NULL))
    cabeza <- e[[1L]]
    if (is.name(cabeza) && as.character(cabeza) %in% constructores) {
      llamadas <<- llamadas + 1L
      valor <- match.call(forma, e)$dependencia
      if (is.character(valor)) dependencias <<- c(dependencias, valor)
    }
    for (parte in as.list(e)[-1L]) if (!missing(parte)) recorrer(parte)
    invisible(NULL)
  }
  for (f in list.files(file.path(raiz, "R"), pattern = "[.]R$", full.names = TRUE)) {
    for (e in parse(f, keep.source = FALSE, encoding = "UTF-8")) recorrer(e)
  }
  dependencias <- unique(dependencias[!is.na(dependencias)])
  # Control de la busqueda.
  expect_gt(llamadas, 20L)
  expect_true(all(c("stringdist", "texto_largo_no_evaluado", "max_trabajo_vocabulario") %in%
                    dependencias))
  descripcion <- read.dcf(file.path(raiz, "DESCRIPTION"),
                          fields = c("Imports", "Suggests"))
  paquetes <- trimws(sub("\\(.*$", "", unlist(strsplit(
    paste(descripcion[!is.na(descripcion)], collapse = ","), ","
  ))))
  # Los topes se llaman `max_*` (o `lupa.max_*`, los de una opcion); la tabla
  # de chequeos y topes esta en `test-cobertura-topes-dependencia.R`.
  topes <- dependencias[grepl("^(lupa[.])?max_", dependencias)]
  expect_identical(
    setdiff(dependencias, c(paquetes, topes, "texto_largo_no_evaluado")), character()
  )
})
