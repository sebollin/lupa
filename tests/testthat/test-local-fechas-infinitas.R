# `infinity` y `-infinity`, el "sin fecha de fin" de PostgreSQL y DuckDB. Ningun
# controlador los entrega: DuckDB da la ultima fecha que cabe en el tipo, y
# RPostgres lee las letras como cifras -un ano entre 63848 y 63849, distinto en
# cada lectura-. El maximo, la media, el desvio, las futuras, los periodos y las
# relaciones salian de esas fechas. La propiedad: toda via da lo que da
# `perfilar()`, o `medir()`, sobre la tabla con sus infinitos.
testthat::skip_on_cran()

.lfi_fecha <- as.POSIXct("2026-01-15", tz = "UTC")
.lfi_tipos <- list(
  duckdb = c("DATE", "TIMESTAMP", "TIMESTAMP_S", "TIMESTAMP_MS", "TIMESTAMP_NS",
             "TIMESTAMPTZ"),
  pg = c("date", "timestamp", "timestamptz"),
  pg93 = c("date", "timestamp", "timestamptz")
)
.lfi_valores <- list(
  fin = c("infinity", "infinity", "2024-01-01", "2024-10-04", NA, "2025-03-02"),
  comienzo = c("-infinity", "-infinity", "2024-01-01", "2024-10-04", NA, "2025-03-02"),
  los_dos = c("infinity", "-infinity", "infinity", "2024-10-04", "-infinity", "2025-03-02"),
  solos = c("infinity", "-infinity", "infinity", "infinity")
)
.lfi_vias <- list(
  tabla = list(), bloques = list(bloque_filas = 2L),
  spool = list(universo = "muestra_motor", muestra_motor = 1000)
)

# La columna como la guarda la tabla, en la clase de R de su tipo.
.lfi_columna <- function(x, tipo) {
  dias <- unname(c(infinity = Inf, `-infinity` = -Inf)[x])
  con_fecha <- !is.na(x) & is.na(dias)
  dias[con_fecha] <- as.numeric(as.Date(x[con_fecha], format = "%Y-%m-%d"))
  if (tolower(tipo) == "date") as.Date(dias, origin = "1970-01-01") else {
    as.POSIXct(dias * 86400, origin = "1970-01-01", tz = "UTC")
  }
}

.lfi_crear <- function(con, tabla, tipo, x) {
  .mlo_borrar(con, tabla)
  # Con huso, el instante se escribe entero: el huso de la sesion no es parte de
  # la prueba.
  celdas <- paste0("'", x, ifelse(
    tolower(tipo) == "timestamptz" & grepl("^2", x), " 00:00:00+00", ""
  ), "'")
  DBI::dbExecute(con, paste0(
    "CREATE TABLE ", tabla, " (id INTEGER PRIMARY KEY, ini DATE, x ", tipo, ")"
  ))
  DBI::dbExecute(con, paste0(
    "INSERT INTO ", tabla, " VALUES ", paste0(
      "(", seq_along(x), ", '2023-01-01', ",
      ifelse(is.na(x), "NULL", celdas), ")", collapse = ", "
    )
  ))
  data.frame(id = seq_along(x), ini = as.Date("2023-01-01"),
             x = .lfi_columna(x, tipo))
}

.lfi_fila <- function(d) {
  d <- d[d$columna == "x", , drop = FALSE]
  rownames(d) <- NULL
  d
}

# Los casos de un tipo: todos, y en DuckDB, para los que solo cambian la unidad,
# uno con los dos infinitos.
.lfi_casos <- function(motor, tipo) {
  if (motor == "duckdb" && !tipo %in% c("DATE", "TIMESTAMP")) "los_dos" else {
    names(.lfi_valores)
  }
}

# Lo publicado en algun lugar con el nombre de una columna auxiliar, que no sea
# el texto de una consulta o de una de sus columnas.
.lfi_auxiliares <- function(x) {
  textos <- unlist(rapply(
    unclass(x), function(v) c(as.character(v), names(v)), how = "unlist"
  ), use.names = TRUE)
  textos <- c(unname(textos), names(textos))
  textos[grepl("__lupa_fecha_marcada", textos, fixed = TRUE) &
           !grepl("SELECT |CASE WHEN ", textos)]
}

.lfi_fechas <- c("n_fechas_centinela", "n_fechas_futuras", "ultimo_dato_fecha")

for (motor in names(.lfi_tipos)) local({
  motor <- motor
  test_that(paste("el perfil de una fecha infinita es el de la memoria, en", motor), {
    .mlo_con_tablas(motor, "lupa_lfi", function(con) {
      for (tipo in .lfi_tipos[[motor]]) for (caso in .lfi_casos(motor, tipo)) {
        datos <- .lfi_crear(con, "lupa_lfi", tipo, .lfi_valores[[caso]])
        argumentos <- list(fecha = .lfi_fecha, resumen_fechas = TRUE,
                           periodos = c(inicio = "ini", fin = "x"))
        memoria <- .mlo_callar(do.call(perfilar, c(list(datos), argumentos)))
        esperada <- .lfi_fila(memoria$columnas)
        expect_gt(esperada$n_infinito_positivo + esperada$n_infinito_negativo, 0)
        # DuckDB no se lee por bloques: el resultado no se puede ir trayendo.
        vias <- setdiff(names(.lfi_vias), if (motor == "duckdb") "bloques")
        for (via in vias) {
          etiqueta <- paste(motor, tipo, caso, via)
          leer <- function() .mlo_callar(do.call(perfilar_dbi, c(
            list(con, "lupa_lfi"), argumentos, .lfi_vias[[via]]
          )))
          r <- leer()
          # Lo leido en R: todas las columnas del perfil, y los hallazgos.
          muestra <- r$perfil_muestra
          fila <- .lfi_fila(muestra$columnas)
          comunes <- setdiff(names(esperada), "orden")
          expect_equal(as.list(fila[comunes]), as.list(esperada[comunes]),
                       label = etiqueta)
          expect_identical(
            sort(unique(muestra$hallazgos$tipo_hallazgo[muestra$hallazgos$columna == "x"])),
            sort(unique(memoria$hallazgos$tipo_hallazgo[memoria$hallazgos$columna == "x"])),
            label = etiqueta
          )
          expect_equal(muestra$general$periodos, memoria$general$periodos,
                       label = etiqueta)
          # El resumen: lo que publica es lo de la memoria.
          resumen <- .lfi_fila(r$resumen_tabla$columnas)
          for (campo in intersect(names(resumen), names(esperada))) {
            valor <- resumen[[campo]]
            if (is.list(valor) || is.na(valor) ||
                !campo %in% c("n_distintos", "frecuencia_moda", "desvio", "n_faltantes",
                              "n_infinito_positivo", "n_infinito_negativo",
                              .lfi_fechas)) next
            expect_equal(valor, esperada[[campo]], label = paste(etiqueta, campo),
                         ignore_attr = TRUE)
          }
          moda <- sub(" UTC$", "", resumen$moda)
          if (!is.na(moda) && !is.na(esperada$moda)) {
            expect_identical(sub("^(-?)infinity$", "\\1Inf", moda),
                             sub(" UTC$", "", esperada$moda), label = etiqueta)
          }
          periodos <- r$resumen_tabla$meta$periodos
          if (!is.null(periodos) && identical(periodos$estado, "calculado")) {
            expect_equal(periodos, memoria$general$periodos, label = etiqueta,
                         ignore_attr = TRUE)
          }
          divergencias <- r$resumen_tabla$meta$corroboracion_bloques$divergencias
          expect_true(is.null(divergencias) || is.na(divergencias) || divergencias == 0,
                      label = etiqueta)
          expect_identical(.lfi_auxiliares(r), character(), label = etiqueta)
          # Dos lecturas seguidas de la misma tabla dan lo mismo.
          otra <- leer()
          expect_identical(otra$perfil_muestra$columnas, muestra$columnas, label = etiqueta)
          expect_identical(otra$resumen_tabla$columnas, r$resumen_tabla$columnas,
                           label = etiqueta)
        }
      }
    })
  })

  test_that(paste("medir_dbi() sobre una fecha infinita da lo de medir(), en", motor), {
    nucleo <- metricas_nucleo()
    m <- modelo(
      instanciar(especializar(nucleo$NoNulo, "presente"), "lupa_lfi", "x"),
      instanciar(especializar(nucleo$OportunidadAtributoPorFecha, "oportunidad",
                              fecha_limite = as.Date("2025-01-01")), "lupa_lfi", "x"),
      instanciar(especializar(nucleo$GradoOportunidadAtributoPorFecha, "grado",
                              fecha_solicitud = as.Date("2023-01-01"),
                              fecha_fin_utilidad = as.Date("2026-01-01")),
                 "lupa_lfi", "x")
    )
    .mlo_con_tablas(motor, "lupa_lfi", function(con) {
      for (tipo in .lfi_tipos[[motor]]) for (caso in .lfi_casos(motor, tipo)) {
        datos <- .lfi_crear(con, "lupa_lfi", tipo, .lfi_valores[[caso]])
        memoria <- .mlo_callar(medir(m, list(lupa_lfi = datos), fecha = .lfi_fecha,
                                     detalle = "resumen"))
        for (estrategia in c("no_medible", "bloques")) {
          medido <- .mlo_callar(medir_dbi(m, con, fecha = .lfi_fecha, bloque_filas = 2L,
                                          estrategia_no_sql = estrategia))
          k <- match(medido$metrica, memoria$metrica)
          # Con huso, la comparacion contra una fecha de calendario no va al
          # motor: queda la presencia.
          con_huso <- tolower(tipo) == "timestamptz"
          expect_gte(length(k), if (con_huso) 1L else if (estrategia == "bloques") 3L else 2L)
          expect_equal(medido$resultado, memoria$resultado[k],
                       label = paste(motor, tipo, caso, estrategia))
        }
      }
    })
  })

  test_that(paste("una relacion por fechas infinitas no se pierde ni cambia, en", motor), {
    tablas <- c("lupa_lfi", "lupa_lfi2")
    .mlo_con_tablas(motor, tablas, function(con) {
      for (tipo in .lfi_tipos[[motor]]) for (caso in .lfi_casos(motor, tipo)) {
        for (tabla in tablas) {
          datos <- .lfi_crear(con, tabla, tipo, .lfi_valores[[caso]])
        }
        for (podar in c(FALSE, TRUE)) for (muestra in c(1000, Inf)) {
          z <- .mlo_callar(relaciones_coleccion(
            coleccion(con, data.frame(esquema = NA, tabla = tablas, tipo = "tabla")),
            pares = data.frame(tabla_1 = tablas[[1L]], tabla_2 = tablas[[2L]]),
            umbral_cobertura = 0, podar = podar, muestra = muestra
          ))$relaciones
          z <- z[z$columna_tabla1 == "x" & z$columna_tabla2 == "x", , drop = FALSE]
          etiqueta <- paste(motor, tipo, caso, podar, muestra)
          expect_equal(nrow(z), 1L, label = etiqueta)
          expect_equal(z$n_valores_comunes, length(unique(stats::na.omit(datos$x))),
                       label = etiqueta)
          expect_equal(z$cobertura_tabla1_en_tabla2, 1, label = etiqueta)
        }
      }
    })
  })
})

test_that("PostgreSQL: los anos de mas de cuatro cifras y los de antes de Cristo se leen enteros", {
  escritas <- c("12000-05-06", "0045-03-15 BC", "5874897-12-31", "10000-01-01",
                "9999-12-31", "0001-01-01", "0001-12-31 BC", "2024-02-29")
  dias <- c(3663508, -735525, 2145042905, 2932897, 2932896, -719162, -719163, 19782)
  for (motor in c("pg", "pg93")) .mlo_con_tablas(motor, "lupa_lfi", function(con) {
    for (tipo in c("date", "timestamp", "timestamptz")) {
      entran <- if (tipo == "date") rep(TRUE, 8L) else dias < 1e8
      .lfi_crear(con, "lupa_lfi", tipo, escritas[entran])
      esperadas <- dias[entran]
      for (via in names(.lfi_vias)) {
        r <- .mlo_callar(do.call(perfilar_dbi, c(
          list(con, "lupa_lfi", fecha = .lfi_fecha), .lfi_vias[[via]]
        )))
        fila <- .lfi_fila(r$perfil_muestra$columnas)
        memoria <- .lfi_fila(.mlo_callar(perfilar(data.frame(x = if (tipo == "date") {
          as.Date(esperadas, origin = "1970-01-01")
        } else as.POSIXct(esperadas * 86400, origin = "1970-01-01", tz = "UTC")),
        fecha = .lfi_fecha))$columnas)
        for (campo in c("minimo_fecha", "maximo_fecha", "media_fecha", "mediana_fecha",
                        "desvio", "n_fechas_futuras", "n_distintos")) {
          expect_equal(fila[[campo]], memoria[[campo]], label = paste(motor, tipo, via, campo))
        }
      }
    }
  })
})

test_that("PostgreSQL: un dominio sobre un tipo de fecha se lee igual", {
  for (motor in c("pg", "pg93")) .mlo_con_tablas(motor, "lupa_lfi", function(con) {
    soltar <- function() try(suppressMessages(DBI::dbExecute(
      con, "DROP DOMAIN IF EXISTS lupa_lfi_vigencia CASCADE"
    )), silent = TRUE)
    soltar()
    on.exit({
      .mlo_borrar(con, "lupa_lfi")
      soltar()
    })
    for (tipo in c("date", "timestamptz")) {
      .mlo_borrar(con, "lupa_lfi")
      soltar()
      DBI::dbExecute(con, paste("CREATE DOMAIN lupa_lfi_vigencia AS", tipo))
      datos <- .lfi_crear(con, "lupa_lfi", "lupa_lfi_vigencia", .lfi_valores$los_dos)
      datos$x <- .lfi_columna(.lfi_valores$los_dos, tipo)
      memoria <- .lfi_fila(.mlo_callar(perfilar(datos, fecha = .lfi_fecha))$columnas)
      for (via in names(.lfi_vias)) {
        r <- .mlo_callar(do.call(perfilar_dbi, c(
          list(con, "lupa_lfi", fecha = .lfi_fecha), .lfi_vias[[via]]
        )))
        fila <- .lfi_fila(r$perfil_muestra$columnas)
        for (campo in c("maximo_fecha", "minimo_fecha", "n_infinito_positivo",
                        "n_infinito_negativo", "n_fechas_futuras", "desvio")) {
          expect_equal(fila[[campo]], memoria[[campo]], label = paste(motor, tipo, via, campo))
        }
      }
    }
  })
})

test_that("DuckDB: lo que el resumen no cuenta lo dice, y los topes no ven la auxiliar", {
  .mlo_con_tablas("duckdb", "lupa_lfi", function(con) {
    .lfi_crear(con, "lupa_lfi", "DATE", .lfi_valores$los_dos)
    r <- .mlo_callar(perfilar_dbi(con, "lupa_lfi", fecha = .lfi_fecha, resumen_fechas = TRUE))
    sql <- r$resumen_tabla$sql
    motivo <- sql$motivo[sql$columna == "x" & sql$metrica == "n_fechas_futuras"]
    expect_match(motivo, "4 fechas infinitas", fixed = TRUE)
    expect_identical(sql$motivo[sql$columna == "ini" & sql$metrica == "n_fechas_futuras"],
                     NA_character_)
    # Seis filas por tres columnas: las auxiliares no cuentan como celdas.
    justo <- .mlo_callar(perfilar_dbi(con, "lupa_lfi", fecha = .lfi_fecha,
                                      max_celdas_muestra = 18))
    expect_equal(justo$perfil_muestra$general$filas, 6)
    privado <- .mlo_callar(perfilar_dbi(con, "lupa_lfi", fecha = .lfi_fecha,
                                        incluir_valores = FALSE))
    expect_identical(.lfi_auxiliares(privado), character())
  })
})

test_that("una columna del usuario con el nombre de la auxiliar se lee como cualquiera", {
  .mlo_con_tablas("duckdb", "lupa_lfi", function(con) {
    DBI::dbExecute(con, paste(
      "CREATE TABLE lupa_lfi (x DATE, __lupa_fecha_marcada_1 DOUBLE,",
      "\"__LUPA_FECHA_MARCADA_1_\" INTEGER, y TIMESTAMP)"
    ))
    DBI::dbExecute(con, paste(
      "INSERT INTO lupa_lfi VALUES ('infinity', 1.5, 7, '-infinity'),",
      "('2024-01-01', 2.5, 8, '2024-01-01'), ('2024-01-02', NULL, 9, '2024-01-03')"
    ))
    r <- .mlo_callar(perfilar_dbi(con, "lupa_lfi", fecha = .lfi_fecha))
    muestra <- r$perfil_muestra$columnas
    expect_identical(muestra$columna, c(
      "x", "__lupa_fecha_marcada_1", "__LUPA_FECHA_MARCADA_1_", "y"
    ))
    expect_equal(muestra$media, c(NA, 2, 8, NA))
    expect_equal(muestra$n_infinito_positivo, c(1, 0, 0, 0))
    expect_equal(muestra$n_infinito_negativo, c(0, 0, 0, 1))
  })
})

test_that("un perfil del motor y uno en memoria no difieren por el infinito", {
  .mlo_con_tablas("duckdb", "lupa_lfi", function(con) {
    for (tipo in c("DATE", "TIMESTAMP")) {
      datos <- .lfi_crear(con, "lupa_lfi", tipo, .lfi_valores$fin)
      memoria <- .mlo_callar(perfilar(datos, fecha = .lfi_fecha))
      r <- .mlo_callar(perfilar_dbi(con, "lupa_lfi", fecha = .lfi_fecha))
      expect_equal(nrow(.mlo_callar(comparar_perfiles(memoria, r$perfil_muestra))), 0L,
                   label = tipo)
      # El motor escribe la moda `infinity` y R, `Inf`.
      expect_identical(.lfi_fila(r$resumen_tabla$columnas)$moda, "infinity")
      e <- as.data.frame(comparar_equivalencia(memoria, r, tolerancia = 0))
      expect_identical(
        as.character(e$veredicto[e$columna == "x" & e$campo == "moda"]), "identico",
        label = tipo
      )
    }
  })
})
