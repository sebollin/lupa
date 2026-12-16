# Con `muestra = Inf` un tope puede cortar la lectura: lo que decide si el resumen
# cuenta en el motor es lo que se leyo y no lo que se pidio. La verdad de cada caso
# es la corrida con una `muestra` finita de las mismas filas.
.tmd_callar <- function(expr) suppressWarnings(suppressMessages(expr))

.tmd_datos <- function(n = 600L) {
  data.frame(
    id = seq_len(n),
    g = rep(c("a", "b", "nada"), length.out = n),
    t = rep(c("uno", "N/D", "dos", "tres", "nada"), length.out = n),
    x = ifelse(seq_len(n) %% 7L == 0L, -999, seq_len(n) / 4),
    m = ifelse(seq_len(n) %% 11L == 0L, "S/D", as.character(seq_len(n) %% 90L)),
    stringsAsFactors = FALSE
  )
}

.tmd_con <- function(motor) {
  if (motor == "sqlite") return(DBI::dbConnect(RSQLite::SQLite(), ":memory:"))
  DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
}

.tmd_motores <- function() {
  c("sqlite"[requireNamespace("RSQLite", quietly = TRUE)],
    "duckdb"[requireNamespace("duckdb", quietly = TRUE)])
}

.tmd_perfil <- function(con, tabla, ...) {
  .tmd_callar(perfilar_dbi(
    con, tabla, fecha = "2026-01-15", analizar_dependencias = FALSE, ...
  ))
}

test_that("cortada por un tope, el resumen es el de una muestra finita", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  skip_if(!length(.tmd_motores()), "Sin SQLite ni DuckDB.")
  datos <- .tmd_datos()
  casos <- list(
    nada = list(),
    declarada = list(cadenas_ausencia = c("nada", "S/D"),
                     sentinelas_numericos = -999),
    regla = list(aplicabilidad = list(x = ~ g == "a", m = ~ t != "uno"),
                 cadenas_ausencia = "nada")
  )
  for (motor in .tmd_motores()) {
    con <- .tmd_con(motor)
    DBI::dbWriteTable(con, "t", datos)
    for (caso in names(casos)) for (tope in c("celdas", "bytes")) {
      cortado <- do.call(.tmd_perfil, c(
        list(con, "t"), casos[[caso]],
        if (tope == "celdas") list(max_celdas_muestra = 200) else
          list(max_bytes_muestra = 12000)
      ))
      leidas <- cortado$perfil_muestra$meta$filas_analizadas
      expect_lt(leidas, nrow(datos))
      finito <- do.call(.tmd_perfil, c(
        list(con, "t"), casos[[caso]], list(muestra = leidas)
      ))
      info <- paste(motor, caso, tope)
      a <- cortado$resumen_tabla
      b <- finito$resumen_tabla
      expect_identical(a$columnas, b$columnas, info = info)
      campos <- c("columna", "metrica", "estado", "motivo", "alcance", "metodo")
      expect_identical(a$sql[campos], b$sql[campos], info = info)
      expect_false(anyNA(a$columnas$n_faltantes_disfrazados), info = info)
      conciliacion <- a$meta$consultas$conciliacion
      expect_identical(conciliacion$estado, "conciliado", info = info)
    }
    DBI::dbDisconnect(con)
  }
})

test_that("leida entera no hay columna ni consultas de mas, y el plan dice el maximo", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- .tmd_con("sqlite")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", .tmd_datos())
  emitidas <- function(...) {
    .tmd_perfil(con, "t", ...)$resumen_tabla$meta$consultas$emitidas
  }
  faltantes <- function(plan) {
    plan[grepl("faltantes disfrazados", plan$clase_consulta), ]
  }
  entera <- .tmd_perfil(con, "t")$resumen_tabla
  expect_false("n_faltantes_disfrazados" %in% names(entera$columnas))
  plan <- .tmd_callar(plan_perfilado_dbi(con, "t"))
  expect_equal(entera$meta$consultas$emitidas, attr(plan, "total"))
  # Un tope puede cortar: entra en el maximo. Sin ningun tope, no.
  expect_identical(as.numeric(faltantes(plan)$n_consultas), 0)
  expect_gt(faltantes(plan)$n_consultas_max, 0)
  expect_lte(emitidas(max_celdas_muestra = 200), sum(plan$n_consultas_max))
  sin_tope <- .tmd_callar(plan_perfilado_dbi(
    con, "t", max_celdas_muestra = Inf, max_bytes_muestra = Inf
  ))
  expect_equal(nrow(faltantes(sin_tope)), 0L)
})

test_that("con cualquier `max_consultas` la cuenta no aborta ni pasa el tope", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- .tmd_con("sqlite")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", .tmd_datos())
  completas <- .tmd_perfil(con, "t", max_celdas_muestra = 200)$resumen_tabla
  total <- completas$meta$consultas$emitidas
  for (tope in c(3:8, seq(10, total - 1, by = 4), total)) {
    r <- .tmd_perfil(
      con, "t", max_celdas_muestra = 200, max_consultas = tope
    )$resumen_tabla
    expect_lte(r$meta$consultas$emitidas, tope)
    n <- r$columnas$n_faltantes_disfrazados
    # Lo que se publica es la cuenta, y lo que no alcanzo queda sin cifra.
    if (!is.null(n)) expect_true(all(
      is.na(n) | n == completas$columnas$n_faltantes_disfrazados
    ), info = tope)
  }
  expect_false(anyNA(n))
})

test_that("comparar_perfiles() ve el deterioro que la lectura cortada no alcanza", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- .tmd_con("sqlite")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  antes <- .tmd_datos()
  antes$t <- rep(c("uno", "dos"), length.out = nrow(antes))
  antes$x <- seq_len(nrow(antes)) / 4
  despues <- antes
  despues$t[400:600] <- "N/D"
  despues$x[400:600] <- -999
  DBI::dbWriteTable(con, "a", antes)
  DBI::dbWriteTable(con, "b", despues)
  r <- as.data.frame(.tmd_callar(comparar_perfiles(
    .tmd_perfil(con, "a", max_celdas_muestra = 200),
    .tmd_perfil(con, "b", max_celdas_muestra = 200)
  )))
  faltantes <- r[r$aspecto == "faltantes", ]
  expect_setequal(faltantes$columna, c("t", "x"))
  expect_true(all(faltantes$cambio == "modificado"))
  expect_true(all(as.character(faltantes$severidad) == "error"))
})

test_that("con `clave`, la lectura que corta un tope se elige por la clave", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- .tmd_con("sqlite")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t", .tmd_datos())
  muestreo <- function(...) {
    r <- .tmd_perfil(con, "t", clave = "id", ...)
    expect_identical(
      r$resumen_tabla$meta$consultas$conciliacion$estado, "conciliado"
    )
    list(perfil = r$perfil_muestra,
         muestreo = r$perfil_muestra$meta$origen_dbi$muestreo)
  }
  finita <- muestreo(muestra = 40L)
  cortada <- muestreo(max_celdas_muestra = 200)
  expect_identical(cortada$perfil$columnas, finita$perfil$columnas)
  expect_identical(cortada$muestreo$metodo, finita$muestreo$metodo)
  expect_true(cortada$muestreo$reproducible)
  # El tope de bytes se conoce despues de elegir las filas, y se dice.
  bytes <- muestreo(max_bytes_muestra = 12000)$muestreo
  expect_false(bytes$reproducible)
  expect_match(bytes$motivo_reproducibilidad, "no se verific", fixed = TRUE)
})

test_that("perfilar_coleccion() cuenta igual la tabla que un tope corta", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- .tmd_con("sqlite")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "grande", .tmd_datos())
  DBI::dbWriteTable(con, "chica", .tmd_datos(20L))
  x <- .tmd_callar(perfilar_coleccion(
    coleccion(con, c("grande", "chica")), max_celdas_muestra = 200,
    conservar_perfiles = TRUE
  ))
  columnas <- lapply(x$perfiles, function(p) p$resumen_tabla$columnas)
  con_cuenta <- vapply(columnas, function(z) {
    "n_faltantes_disfrazados" %in% names(z)
  }, logical(1L))
  expect_identical(sum(con_cuenta), 1L)
  expect_equal(nrow(columnas[[which(con_cuenta)]]), 5L)
  expect_false(anyNA(columnas[[which(con_cuenta)]]$n_faltantes_disfrazados))
})

test_that("la cuenta de las columnas numericas no va de a una", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  skip_if(!length(.tmd_motores()), "Sin SQLite ni DuckDB.")
  n <- 400L
  ancha <- function(valor) {
    as.data.frame(stats::setNames(lapply(1:45, valor), sprintf("c%02d", 1:45)))
  }
  casos <- list(
    # El 999 esta entre el minimo y el maximo: hay que contarlo.
    con_centinela = ancha(function(i) c(999, 999, (seq_len(n - 2L) * 37L * i) %% 5003L)),
    # Ningun centinela cae entre el minimo y el maximo: no se pregunta nada.
    sin_candidatos = ancha(function(i) 200 + (seq_len(n) * i) %% 101L)
  )
  for (motor in .tmd_motores()) for (caso in names(casos)) {
    con <- .tmd_con(motor)
    DBI::dbWriteTable(con, "t", casos[[caso]])
    emitidas <- function(...) {
      .tmd_perfil(con, "t", ...)$resumen_tabla$meta$consultas$emitidas
    }
    de_mas <- emitidas(max_celdas_muestra = 2000) - emitidas()
    # Tres lotes de hasta 20 columnas.
    expect_equal(de_mas, if (caso == "con_centinela") 3 else 0,
                 info = paste(motor, caso))
    DBI::dbDisconnect(con)
  }
})

test_that("una columna de SQLite que se lee por lo que guarda cada fila no se cuenta de mas", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  n <- 300L
  for (tipo in c("", "BLOB", "ANY")) {
    con <- .tmd_con("sqlite")
    DBI::dbExecute(con, paste0("CREATE TABLE t (id INTEGER, num ", tipo, ", mixta ",
                               tipo, ")"))
    num <- ifelse(seq_len(n) %% 7L == 0L, 999L, seq_len(n) * 13L)
    mixta <- ifelse(seq_len(n) %% 3L == 0L, "'nada'", num)
    DBI::dbExecute(con, paste0("INSERT INTO t VALUES ", paste0(
      "(", seq_len(n), ", ", num, ", ", mixta, ")", collapse = ", "
    )))
    finito <- .tmd_perfil(con, "t", muestra = 50, sentinelas_numericos = 999,
                          cadenas_ausencia = "nada")$resumen_tabla
    cortado <- .tmd_perfil(con, "t", max_celdas_muestra = 150,
                           sentinelas_numericos = 999,
                           cadenas_ausencia = "nada")$resumen_tabla
    expect_identical(cortado$columnas, finito$columnas, info = tipo)
    de <- function(r) {
      r$sql[r$sql$metrica == "n_faltantes_disfrazados", c("columna", "estado", "motivo")]
    }
    expect_equal(de(cortado), de(finito), ignore_attr = TRUE, info = tipo)
    DBI::dbDisconnect(con)
  }
})
