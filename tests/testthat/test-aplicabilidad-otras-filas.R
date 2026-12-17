# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

# Una regla de `aplicabilidad` que mira otras filas da otra cosa sobre un bloque que
# sobre la tabla. La verdad de cada caso es la regla sobre la tabla entera contra la
# misma regla evaluada por partes.
.aof_callar <- function(expr) suppressWarnings(suppressMessages(expr))

.aof_datos <- function(n = 60L, ordenada = FALSE) {
  i <- seq_len(n)
  d <- data.frame(
    id = (i * 37L) %% n + 1L, g = c("a", "b", "c")[(i * 7L) %% 5L %% 3L + 1L],
    x = as.numeric((i * 53L) %% 199L + 1L), stringsAsFactors = FALSE
  )
  if (ordenada) d <- d[do.call(order, c(d[c("g", "x")], method = "radix")), ]
  d$f <- format(as.Date("2024-01-01") + d$id %% 90L)
  d$d <- as.Date(d$f)
  rownames(d) <- NULL
  d
}

.aof_tres_menores <- function(v) order(v) <= 3
.aof_media_de <- function(v, k) {
  s <- tapply(v, k, mean)
  unname(s[as.character(k)])
}
.aof_previo <- function(v) c(NA, v[-length(v)])
.aof_frecuente <- function(v) vapply(v, function(z) sum(v == z) > 15, NA)
.aof_mayor_si_pasa <- function(v) if (any(v > 100)) v == max(v) else v > 0
.aof_codigos <- c("a", "c")

.aof_reglas <- function() {
  list(
    miran = list(
      ~ !duplicated(g), ~ order(x) <= 3, ~ rank(x) < 10, ~ ave(x, g) > 100,
      ~ cumsum(x) > 900, ~ .aof_tres_menores(x), ~ .aof_media_de(x, g) > 100,
      ~ .aof_previo(x) < x, ~ seq_along(x) <= 10, ~ x == cummax(x),
      ~ as.integer(factor(g)) == 1, ~ rev(x) > 50, ~ NROW(x) > 30,
      ~ .aof_frecuente(g)
    ),
    por_fila = list(
      ~ x > 50, ~ g == "a", ~ g %in% .aof_codigos, ~ nchar(g) == 1 & x > 50,
      ~ is.na(x) | x < 10, ~ grepl("^a", g), ~ as.Date(f) > as.Date("2024-02-01"),
      ~ ifelse(g == "a", x > 100, x < 20), ~ toupper(g) == "A", ~ TRUE, ~ NA,
      ~ vapply(x, function(v) v %% 2 == 0, NA), ~ d >= as.Date("2024-01-15"),
      ~ substr(f, 1, 7) == "2024-01", ~ findInterval(x, c(0, 50, 150)) == 2,
      ~ rowSums(cbind(x > 1, x > 5)) == 2, ~ xor(x > 1, g == "a")
    )
  )
}

test_that("se reconoce por lo que hace y no por las funciones que nombra", {
  reglas <- .aof_reglas()
  mira <- function(datos, f, filas = nrow(datos)) {
    lupa:::.regla_mira_otras_filas(datos, "x", f, filas)
  }
  for (ordenada in c(FALSE, TRUE)) {
    d <- .aof_datos(ordenada = ordenada)
    # Tambien desde las primeras filas, que en una tabla ordenada se parecen todas.
    for (filas in c(60L, 12L)) {
      parte <- d[seq_len(filas), ]
      for (f in reglas$miran) {
        expect_true(mira(parte, f, 60), info = paste(deparse(f), filas, ordenada))
      }
      for (f in reglas$por_fila) {
        expect_false(mira(parte, f, 60), info = paste(deparse(f), filas, ordenada))
      }
    }
  }
  # Lo que compara con una cantidad que las filas leidas no alcanzan.
  expect_true(mira(d, ~ rank(x) <= 5000, 20000))
  expect_true(mira(d, ~ rank(x) <= 2e5, 1e6))
  # Una regla que falla sobre una parte no se acusa: su error lo da quien la aplica.
  expect_false(mira(d, ~ if (length(x) < 60) stop("no") else x > 3))
})

.aof_motores <- function() {
  c("sqlite"[requireNamespace("RSQLite", quietly = TRUE)],
    "duckdb"[requireNamespace("duckdb", quietly = TRUE)])
}

.aof_con <- function(motor) {
  if (motor == "sqlite") return(DBI::dbConnect(RSQLite::SQLite(), ":memory:"))
  DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
}

test_that("leida por partes, la columna queda sin cifras y dice por que", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  skip_if(!length(.aof_motores()), "Sin SQLite ni DuckDB.")
  datos <- .aof_datos()
  regla <- ~ .aof_tres_menores(x)
  de_x <- function(tabla) tabla[tabla$columna %in% "x", , drop = FALSE]
  for (motor in .aof_motores()) {
    con <- .aof_con(motor)
    DBI::dbWriteTable(con, "t", datos)
    perfil <- function(...) .aof_callar(perfilar_dbi(
      con, "t", aplicabilidad = list(x = regla), analizar_dependencias = FALSE, ...
    ))
    vias <- list(
      muestra = list(muestra = 10L), tope = list(max_celdas_muestra = 50),
      motor = list(universo = "muestra_motor", muestra_motor = 30L),
      motor_entera = list(universo = "muestra_motor", muestra_motor = 60L)
    )
    if (motor == "sqlite") vias$bloques <- list(bloque_filas = 9L)
    for (via in names(vias)) {
      info <- paste(motor, via)
      p <- do.call(perfil, vias[[via]])
      fila <- de_x(p$resumen_tabla$columnas)
      for (campo in c("n_aplicables", "n_validos", "minimo", "maximo", "media",
                      "mediana")) {
        expect_true(is.na(fila[[campo]]), info = paste(info, campo))
      }
      sql <- de_x(p$resumen_tabla$sql)
      media <- sql[sql$metrica == "media", ]
      expect_identical(media$estado, "no_disponible", info = info)
      expect_match(media$motivo, "mira otras filas", fixed = TRUE, info = info)
      expect_match(media$motivo, "Leer la tabla entera", fixed = TRUE, info = info)
      cobertura <- p$resumen_tabla$cobertura
      expect_identical(
        cobertura$estado[cobertura$elemento %in% "x::aplicabilidad"],
        "no_disponible", info = info
      )
      # Las demas columnas no cambian.
      otra <- p$resumen_tabla$columnas
      expect_false(is.na(otra$media[otra$columna == "id"]), info = info)
      if (via == "bloques") next
      muestra <- de_x(p$perfil_muestra$columnas)
      expect_equal(muestra$n_aplicables, 0, info = info)
      expect_equal(muestra$n_aplicabilidad_indeterminada,
                   p$perfil_muestra$meta$filas_analizadas, info = info)
      expect_identical(p$perfil_muestra$meta$reglas_aplicabilidad$x, regla)
    }
    DBI::dbDisconnect(con)
  }
})

test_that("con la tabla leida entera la regla vale como en memoria", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- .aof_con("sqlite")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  datos <- .aof_datos()
  DBI::dbWriteTable(con, "t", datos)
  media <- function(x) x$media[x$columna == "x"]
  for (regla in list(~ !duplicated(g), ~ rank(x) < 10, ~ cumsum(x) > 900)) {
    memoria <- .aof_callar(perfilar(datos, aplicabilidad = list(x = regla)))
    for (via in list(list(), list(muestra = 60L), list(bloque_filas = 100L))) {
      p <- .aof_callar(do.call(perfilar_dbi, c(
        list(con, "t", aplicabilidad = list(x = regla)), via
      )))
      expect_equal(media(p$resumen_tabla$columnas), media(memoria$columnas),
                   info = paste(deparse(regla), names(via)))
    }
    # La muestra del motor que trae todas las filas las trae en otro orden.
    p <- .aof_callar(perfilar_dbi(
      con, "t", aplicabilidad = list(x = regla), universo = "muestra_motor",
      muestra_motor = 60L
    ))
    espera <- if (identical(regla, ~ rank(x) < 10)) media(memoria$columnas) else NA
    expect_equal(media(p$resumen_tabla$columnas), as.numeric(espera),
                 info = deparse(regla))
  }
})

test_that("se descubre tambien si los primeros bloques no lo muestran", {
  vigia <- lupa:::.vigia_reglas_por_bloques()
  # Por debajo de 100 decide cada fila por si sola.
  reglas <- list(x = ~ .aof_mayor_si_pasa(x))
  bloque <- function(desde) data.frame(x = as.numeric(desde + 1:10))
  descubiertas <- lapply(c(0, 10, 20, 200, 300, 400, 500, 600), function(desde) {
    vigia(bloque(desde), reglas)$columna
  })
  # El primero puede ser la tabla entera: no se pregunta. En el segundo alcanzan las
  # filas inventadas, y entre las preguntas no se evalua nada.
  expect_identical(descubiertas[[1L]], character())
  expect_identical(descubiertas[[2L]], "x")
  expect_identical(descubiertas[[3L]], character())
})

test_that("medir_dbi() y perfilar_coleccion() no miden por partes con esa regla", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- .aof_con("sqlite")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  datos <- .aof_datos()
  datos$x[c(2, 20, 40)] <- NA
  DBI::dbWriteTable(con, "t", datos)
  no_nulo <- metricas_nucleo()$NoNulo
  medido <- function(bloque_filas) .aof_callar(medir_dbi(
    modelo(instanciar(especializar(no_nulo, "X"), "t", "x"),
           instanciar(especializar(no_nulo, "G"), "t", "g")),
    con, aplicabilidad = list(x = ~ !duplicated(g)),
    estrategia_no_sql = "bloques", bloque_filas = bloque_filas
  ))
  partes <- medido(9L)
  expect_equal(partes$denominador, 60)
  cobertura <- attr(partes, "cobertura_metricas")
  expect_identical(cobertura$estado, "no_medible")
  expect_match(cobertura$motivo, "mira otras filas", fixed = TRUE)
  expect_setequal(medido(100L)$denominador, c(3, 60))
  x <- .aof_callar(perfilar_coleccion(
    coleccion(con, "t"), aplicabilidad = list(x = ~ !duplicated(g)), muestra = 10L,
    conservar_perfiles = TRUE
  ))
  columnas <- x$perfiles[[1L]]$resumen_tabla$columnas
  expect_true(is.na(columnas$media[columnas$columna == "x"]))
  # El consejo es de la regla y no de los permisos de la credencial.
  k <- x$cobertura_metricas
  k <- k[k$columna %in% "x" & k$metrica %in% "media", ]
  expect_match(k$como_resolverlo, "Leer la tabla entera", fixed = TRUE)
  sin_traducir <- .aof_callar(perfilar_coleccion(
    coleccion(con, "t"), aplicabilidad = list(x = ~ nchar(g) == 1), muestra = 10L
  ))$cobertura_metricas
  sin_traducir <- sin_traducir[sin_traducir$columna %in% "x" &
                                 sin_traducir$metrica %in% "media", ]
  expect_match(sin_traducir$como_resolverlo, "La aplican en R", fixed = TRUE)
})
