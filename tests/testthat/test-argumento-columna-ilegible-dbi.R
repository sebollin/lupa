# Una columna que existe y el motor no deja leer no es una columna inexistente:
# el argumento que la nombra no se le aplica, se declara, y la corrida sigue.
# `dominios` perdia la muestra entera, y los demas abortaban diciendo que la
# columna no estaba en la tabla. Aca, la ilegible es una `UNION` de DuckDB.
testthat::skip_on_cran()

.aci_con <- function() {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(.duckdb_prueba(), dbdir = ":memory:")
  DBI::dbExecute(con, paste(
    "CREATE TABLE t (id INTEGER, v INTEGER, w INTEGER, s VARCHAR,",
    "u UNION(n INTEGER, s VARCHAR), f DATE, g DATE)"
  ))
  # Un duckdb anterior a 1.2 no prepara ninguna sentencia que nombre una `UNION`, y
  # no se puede ni enumerar las columnas.
  if (inherits(try(DBI::dbListFields(con, "t"), silent = TRUE), "try-error")) {
    DBI::dbDisconnect(con)
    skip("Este duckdb no lee una tabla con una columna UNION.")
  }
  DBI::dbExecute(con, paste(
    "INSERT INTO t SELECT i, CASE WHEN i % 3 = 0 THEN NULL ELSE i % 5 END, i % 2,",
    "'x' || (i % 4), i::INTEGER, DATE '2024-01-01' + i::INTEGER, DATE '2024-02-01'",
    "FROM range(1, 41) r(i)"
  ))
  con
}

.aci_perfil <- function(con, ...) {
  avisos <- character()
  r <- withCallingHandlers(
    suppressMessages(perfilar_dbi(con, "t", fecha = "2026-01-15", ...)),
    warning = function(w) {
      avisos <<- c(avisos, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  attr(r, "avisos") <- avisos
  r
}

.aci_cobertura <- function(r, elemento) {
  cobertura <- r$resumen_tabla$cobertura
  cobertura[cobertura$elemento %in% elemento, , drop = FALSE]
}

# Lo publicado de las demas columnas, sin la ilegible.
.aci_cifras <- function(r, sin = "u") {
  lapply(list(r$resumen_tabla$columnas, r$perfil_muestra$columnas), function(z) {
    z <- z[!z$columna %in% sin, , drop = FALSE]
    rownames(z) <- NULL
    z[c("columna", "n_faltantes", "n_distintos", "media", "minimo", "maximo", "moda")]
  })
}

.aci_argumentos <- list(
  columnas_opcionales = list(columnas_opcionales = "u"),
  columnas_codigo = list(columnas_codigo = "u"),
  columnas_sin_ceros = list(columnas_sin_ceros = "u"),
  columnas_no_negativas = list(columnas_no_negativas = "u"),
  sentinelas_numericos = list(sentinelas_numericos = list(u = -1)),
  cadenas_ausencia = list(cadenas_ausencia = list(u = "x")),
  dominios = list(dominios = list(u = list(minimo = 0))),
  periodos = list(periodos = list(a = c(inicio = "f", fin = "u"))),
  aplicabilidad = list(aplicabilidad = list(u = ~ v > 1))
)

test_that("el argumento que nombra una columna ilegible se declara y lo demas sigue", {
  con <- .aci_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  sola <- .aci_perfil(con)
  expect_equal(nrow(.aci_cobertura(sola, names(.aci_argumentos))), 0L)
  for (argumento in names(.aci_argumentos)) {
    r <- do.call(.aci_perfil, c(list(con), .aci_argumentos[[argumento]]))
    expect_identical(.aci_cifras(r), .aci_cifras(sola), info = argumento)
    declarada <- .aci_cobertura(r, argumento)
    expect_equal(nrow(declarada), 1L, info = argumento)
    expect_identical(declarada$estado, "no_disponible", info = argumento)
    expect_match(declarada$motivo, "`u`", fixed = TRUE, info = argumento)
    expect_match(declarada$motivo, "existe", fixed = TRUE, info = argumento)
    expect_true(any(grepl(paste0("`", argumento, "`"), attr(r, "avisos"),
                          fixed = TRUE)), info = argumento)
  }
})

test_that("lo que el argumento dice de las demas columnas se aplica igual", {
  con <- .aci_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  solo_v <- .aci_perfil(con, sentinelas_numericos = list(v = 4),
                        columnas_opcionales = "v", dominios = list(v = list(maximo = 2)))
  con_u <- .aci_perfil(con, sentinelas_numericos = list(v = 4, u = 4),
                       columnas_opcionales = c("u", "v"),
                       dominios = list(u = list(maximo = 2), v = list(maximo = 2)))
  expect_identical(.aci_cifras(con_u), .aci_cifras(solo_v))
  expect_identical(con_u$resumen_tabla$columnas$n_aplicables,
                   solo_v$resumen_tabla$columnas$n_aplicables)
  hallazgos <- function(r) {
    h <- r$perfil_muestra$hallazgos
    paste(h$columna, h$tipo_hallazgo, h$n_afectados)
  }
  expect_identical(hallazgos(con_u), hallazgos(solo_v))
  expect_true(any(grepl("^v .*(dominio|rango)", hallazgos(con_u))))
})

test_that("una columna que no existe sigue siendo un error, con otro mensaje", {
  con <- .aci_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  for (argumentos in list(
    list(columnas_opcionales = "no_esta"), list(columnas_codigo = "no_esta"),
    list(sentinelas_numericos = list(no_esta = 1)),
    list(aplicabilidad = list(no_esta = ~ v > 1)),
    # Y junto a la ilegible.
    list(columnas_opcionales = c("u", "no_esta"))
  )) {
    mensaje <- tryCatch(
      do.call(.aci_perfil, c(list(con), argumentos)), error = conditionMessage
    )
    expect_type(mensaje, "character")
    expect_match(mensaje, "no_esta", fixed = TRUE)
    expect_no_match(mensaje, "`u`", fixed = TRUE)
  }
})

test_that("con la clave ilegible la muestra es la de un perfil sin clave", {
  con <- .aci_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  muestreo <- function(r) {
    r$perfil_muestra$meta$origen_dbi$muestreo[c("metodo", "sql_muestra")]
  }
  sin_clave <- .aci_perfil(con, muestra = 10)
  con_id <- .aci_perfil(con, muestra = 10, clave = "id")
  expect_false(identical(muestreo(con_id), muestreo(sin_clave)))
  expect_equal(nrow(.aci_cobertura(con_id, "clave")), 0L)
  sola <- .aci_perfil(con, muestra = 10, clave = "u")
  expect_identical(muestreo(sola), muestreo(sin_clave))
  declarada <- .aci_cobertura(sola, "clave")
  expect_equal(nrow(declarada), 1L)
  expect_match(declarada$motivo, "sin `clave`", fixed = TRUE)
  expect_no_match(declarada$motivo, "compuesta", fixed = TRUE)
  # El resto de una clave compuesta no se usa como si fuera unica.
  compuesta <- .aci_perfil(con, muestra = 10, clave = c("id", "u"))
  expect_identical(muestreo(compuesta), muestreo(sin_clave))
  expect_null(compuesta$perfil_muestra$meta$muestra_huella)
  expect_match(.aci_cobertura(compuesta, "clave")$motivo, "compuesta", fixed = TRUE)
})

test_that("una regla que lee la ilegible deja a su columna sin cifra y con motivo", {
  con <- .aci_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  # `w` se gobierna con `v`, y `v` con la ilegible: ninguna de las dos se sabe.
  reglas <- list(v = ~ !is.na(u), w = ~ v > 1, id = ~ s != "x1")
  sin_esas <- .aci_perfil(con, aplicabilidad = reglas["id"])
  vias <- list(
    tabla = list(), clave = list(clave = "id", muestra = 10),
    motor = list(universo = "muestra_motor", muestra_motor = 100),
    agregados = list(universo = "muestra_motor", muestra_motor = 100,
                     bloque_muestra = "solo_agregados")
  )
  for (via in names(vias)) {
    r <- do.call(.aci_perfil, c(list(con, aplicabilidad = reglas), vias[[via]]))
    z <- r$resumen_tabla$columnas
    for (columna in c("v", "w")) {
      info <- paste(via, columna)
      fila <- z[z$columna == columna, setdiff(names(z), "columna")]
      cifras <- intersect(c("n_validos", "n_faltantes", "n_distintos", "media",
                            "minimo", "maximo", "moda"), names(fila))
      expect_true(all(is.na(unlist(lapply(fila[cifras], as.character)))), info = info)
      declarada <- .aci_cobertura(r, columna)
      expect_true(any(grepl("aplicabilidad", declarada$motivo, fixed = TRUE)),
                  info = info)
      expect_false(columna %in% r$perfil_muestra$columnas$columna, info = info)
    }
  }
  # La regla que no la lee se aplica, y su columna da lo mismo.
  r <- .aci_perfil(con, aplicabilidad = reglas)
  expect_identical(.aci_cifras(r, c("u", "v", "w")),
                   .aci_cifras(sin_esas, c("u", "v", "w")))
  muestra <- r$perfil_muestra$columnas
  expect_equal(muestra$n_aplicables[muestra$columna == "id"], 30)
})

test_that("el plan y la coleccion aceptan lo mismo que la corrida", {
  con <- .aci_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  callar <- function(x) suppressWarnings(suppressMessages(x))
  for (argumento in intersect(names(.aci_argumentos),
                              names(formals(plan_perfilado_dbi)))) {
    plan <- callar(do.call(plan_perfilado_dbi, c(
      list(con, "t"), .aci_argumentos[[argumento]]
    )))
    expect_s3_class(plan, "plan_perfilado_dbi")
  }
  expect_s3_class(
    callar(plan_perfilado_dbi(con, "t", clave = c("id", "u"), muestra = 10)),
    "plan_perfilado_dbi"
  )
  mensaje <- tryCatch(
    callar(plan_perfilado_dbi(con, "t", columnas_opcionales = "no_esta")),
    error = conditionMessage
  )
  expect_match(mensaje, "no_esta", fixed = TRUE)
})

test_that("una columna ilegible no aborta la muestra del motor con una politica", {
  con <- .aci_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  # La politica es de otra columna: la ilegible solo tiene que estar en la tabla.
  for (politica in list(
    list(aplicabilidad = list(id = ~ s != "x1")), list(columnas_opcionales = "v"),
    list(sentinelas_numericos = list(v = 4)), list(cadenas_ausencia = list(s = "x1"))
  )) {
    r <- do.call(.aci_perfil, c(
      list(con, universo = "muestra_motor", muestra_motor = 100), politica
    ))
    z <- r$resumen_tabla$columnas
    info <- names(politica)
    expect_setequal(z$columna, c("id", "v", "w", "s", "u", "f", "g"))
    expect_identical(as.numeric(z$n_validos[z$columna == "u"]), NA_real_, info = info)
    expect_equal(as.numeric(z$n_distintos[z$columna == "id"]),
                 if ("aplicabilidad" %in% info) 30 else 40, info = info)
  }
})

test_that("en una coleccion la tabla con la columna ilegible no se pierde", {
  con <- .aci_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  # En la otra tabla la columna del mismo nombre se lee, y el argumento se aplica.
  DBI::dbExecute(con, paste(
    "CREATE TABLE otra AS SELECT i::INTEGER AS id, CASE WHEN i % 4 = 0 THEN NULL",
    "ELSE i % 4 END AS u FROM range(1, 21) r(i)"
  ))
  for (argumentos in list(
    list(columnas_opcionales = "u"), list(dominios = list(u = list(minimo = 2))),
    list(clave = "u", muestra = 10)
  )) {
    r <- suppressWarnings(suppressMessages(do.call(perfilar_coleccion, c(
      list(coleccion(con, c("t", "otra")), fecha = "2026-01-15",
           conservar_perfiles = TRUE), argumentos
    ))))
    argumento <- names(argumentos)[[1L]]
    expect_setequal(names(r$perfiles), c("t", "otra"))
    expect_false(is.null(r$perfiles$t$perfil_muestra), info = argumento)
    expect_equal(nrow(.aci_cobertura(r$perfiles$t, argumento)), 1L, info = argumento)
    expect_equal(nrow(.aci_cobertura(r$perfiles$otra, argumento)), 0L, info = argumento)
    if (argumento == "columnas_opcionales") {
      z <- r$perfiles$otra$resumen_tabla$columnas
      expect_equal(as.numeric(z$n_faltantes[z$columna == "u"]), 0)
    }
  }
})

test_that("en una coleccion, la ilegible que ninguna otra tabla tiene es de la suya", {
  con <- .aci_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE otra AS SELECT i::INTEGER AS id FROM range(1, 21) r(i)")
  # En PostgreSQL el listado no trae la columna sin permiso y el catalogo si.
  leer <- .columnas_tabla_coleccion
  consultas <- 0L
  testthat::local_mocked_bindings(
    .columnas_tabla_coleccion = function(conexion, referencia, catalogo = TRUE) {
      r <- leer(conexion, referencia, catalogo = catalogo)
      if (catalogo) consultas <<- consultas + 1L else r$campos <- setdiff(r$campos, "u")
      r
    }, .package = "lupa"
  )
  correr <- function(...) suppressWarnings(suppressMessages(perfilar_coleccion(
    coleccion(con, c("t", "otra")), fecha = "2026-01-15", conservar_perfiles = TRUE, ...
  )))
  for (argumentos in list(list(columnas_opcionales = "u"),
                          list(aplicabilidad = list(u = ~ id > 3)),
                          list(aplicabilidad = list(v = ~ u > 3)))) {
    r <- do.call(correr, argumentos)
    argumento <- names(argumentos)
    expect_setequal(names(r$perfiles), c("t", "otra"))
    for (tabla in names(r$perfiles)) {
      expect_false(is.null(r$perfiles[[tabla]]$perfil_muestra), info = argumento)
    }
    expect_equal(nrow(.aci_cobertura(r$perfiles$t, argumento)), 1L, info = argumento)
    expect_equal(nrow(.aci_cobertura(r$perfiles$otra, argumento)), 0L, info = argumento)
    cobertura <- r$cobertura_coleccion
    expect_identical(
      cobertura$tabla[cobertura$alcance == "declaracion_no_aplicada"], "otra",
      info = argumento
    )
  }
  expect_error(correr(columnas_opcionales = "no_esta"), "ninguna tabla")
  # Si el listado ya trae lo declarado en todas, no se consulta el catalogo.
  consultas <- 0L
  correr(columnas_opcionales = "id")
  expect_identical(consultas, 0L)
})

test_that("una columna sin permiso se trata igual en las tres vias de PostgreSQL", {
  .mlo_con_tablas("pg", "lupa_aci", function(con) {
    rol <- "lupa_aci_lector"
    sacar <- function() {
      DBI::dbExecute(con, "RESET ROLE")
      .mlo_borrar(con, "lupa_aci")
      DBI::dbExecute(con, paste("DROP ROLE IF EXISTS", rol))
    }
    .mlo_callar(sacar())
    on.exit(.mlo_callar(sacar()), add = TRUE)
    DBI::dbExecute(con, "CREATE TABLE lupa_aci (id integer, v integer, w integer, u integer)")
    DBI::dbExecute(con, paste(
      "INSERT INTO lupa_aci SELECT i, CASE WHEN i % 3 = 0 THEN NULL ELSE i % 5 END,",
      "i % 2, i FROM generate_series(1, 40) g(i)"
    ))
    DBI::dbExecute(con, paste("CREATE ROLE", rol))
    DBI::dbExecute(con, paste("GRANT SELECT (id, v, w) ON lupa_aci TO", rol))
    DBI::dbExecute(con, paste("SET ROLE", rol))
    vias <- list(list(), list(bloque_filas = 7L),
                 list(universo = "muestra_motor", muestra_motor = 100))
    for (via in vias) {
      correr <- function(...) .mlo_callar(do.call(perfilar_dbi, c(
        list(con, "lupa_aci", fecha = "2026-01-15", ...), via
      )))
      info <- paste(names(via), collapse = " ")
      r <- correr(columnas_opcionales = c("u", "v"), sentinelas_numericos = list(u = 1, v = 4))
      z <- r$resumen_tabla$columnas
      v <- z[z$columna == "v", ]
      # Lo de `v` se aplica: opcional, sin faltantes, y la media sin el 4.
      expect_equal(as.numeric(v$n_faltantes), 0, info = info)
      esperada <- (1:40 %% 5)[1:40 %% 3 != 0]
      expect_equal(v$media, mean(esperada[esperada != 4]), info = info)
      expect_setequal(r$perfil_muestra$columnas$columna, c("id", "v", "w"))
      expect_equal(nrow(.aci_cobertura(
        r, c("columnas_opcionales", "sentinelas_numericos")
      )), 2L, info = info)
      # La regla que lee `u` no se puede evaluar: `v` queda sin cifra.
      r <- correr(aplicabilidad = list(v = ~ u > 3))
      z <- r$resumen_tabla$columnas
      expect_true(is.na(z$n_validos[z$columna == "v"]), info = info)
      expect_setequal(r$perfil_muestra$columnas$columna, c("id", "w"))
    }
  })
})
