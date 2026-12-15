# El plan con `bloque_filas` anunciaba de menos y de mas: la moda de un entero desde
# 2^53 se cobraba a los portones, y quedaba como una consulta no anunciada; y las
# sumas exactas de un decimal con una ausencia declarada se anunciaban y no se
# mandan. Juntas se tapaban y daba `conciliado`; por separado, `desfasado`.
testthat::skip_on_cran()

test_that("cada etapa de la via por bloques tiene su clase en ese plan", {
  clases <- c("portones (esquema y sondas)", "fuente por bloques (dbSendQuery + dbFetch)",
              "moda exacta en el motor",
              "media, mediana y desvio de los decimales en el decimal", "muestra")
  de <- function(etapa, en = clases) .clase_consulta_por_etapa_dbi(etapa, en)
  expect_identical(de("moda"), clases[[3L]])
  expect_identical(de("basicos"), clases[[4L]])
  expect_identical(de("mediana"), clases[[4L]])
  # En el plan de la via SQL, las de siempre.
  sql <- c("portones (esquema y sondas)", "agregados planos", "moda (una por columna)",
           "mediana (una por columna)")
  expect_identical(de("moda", sql), sql[[3L]])
  expect_identical(de("mediana", sql), sql[[4L]])
  expect_identical(de("basicos", sql), sql[[2L]])
})

test_that("la ausencia declarada de una columna se lee de la politica", {
  politica <- .politica_ausencia_bloques_dbi(list(
    sentinelas_numericos = list(a = 999), columnas_opcionales = "b",
    aplicabilidad = list(c = ~ a > 1)
  ), c("a", "b", "c", "d"))
  expect_identical(
    vapply(c("a", "b", "c", "d"), function(campo) {
      .con_ausencia_declarada_dbi(politica, campo)
    }, TRUE, USE.NAMES = FALSE), c(TRUE, TRUE, TRUE, FALSE)
  )
  expect_false(.con_ausencia_declarada_dbi(NULL, "a"))
})

.pbd_probar <- function(motor) {
  .mlo_con_tablas(motor, "lupa_pbd", function(con) {
    centinela <- list(sentinelas_numericos = list(n = 999))
    casos <- list(
      entero = list("g BIGINT", "(9007199254740993), (9007199254740993), (10)", list()),
      centinela = list("n DECIMAL(10,2)", "(1.5), (999), (2.5)", centinela),
      juntos = list("n DECIMAL(10,2), g BIGINT", paste(
        "(1.5, 9007199254740993), (999, 9007199254740993), (2.5, 10)"
      ), centinela),
      dos = list("n DECIMAL(10,2), p DECIMAL(10,2)",
                 "(1.5, 1), (999, 2), (2.5, 4), (3.5, 5)", centinela),
      opcional = list("n DECIMAL(10,2)", "(1.5), (2.5), (NULL)",
                      list(columnas_opcionales = "n")),
      comun = list("n DECIMAL(10,2)", "(1.5), (2.5), (7.25), (8)", list())
    )
    for (caso in names(casos)) {
      x <- casos[[caso]]
      info <- paste(motor, caso)
      .mlo_borrar(con, "lupa_pbd")
      DBI::dbExecute(con, paste0("CREATE TABLE lupa_pbd (", x[[1L]], ")"))
      DBI::dbExecute(con, paste("INSERT INTO lupa_pbd VALUES", x[[2L]]))
      argumentos <- c(list(con, "lupa_pbd", bloque_filas = 2L), x[[3L]])
      plan <- .mlo_callar(do.call(plan_perfilado_dbi, argumentos))
      corrida <- .mlo_callar(do.call(
        perfilar_dbi, c(argumentos, fecha = "2026-01-15")
      ))$resumen_tabla$meta$consultas
      expect_identical(corrida$conciliacion$estado, "conciliado", info = info)
      # Lo unico distinto de lo anunciado es lo que el plan dijo que dependia de
      # los datos.
      expect_true(all(corrida$conciliacion$detalle$direccion == "condicional"),
                  info = info)
      expect_gte(corrida$emitidas, attr(plan, "total_minimo"))
      expect_lte(corrida$emitidas, attr(plan, "total_maximo"))
    }
  })
}

test_that("con bloques el plan y la corrida cuentan lo mismo en PostgreSQL", {
  .pbd_probar("pg")
})

test_that("con bloques el plan y la corrida cuentan lo mismo en MySQL", {
  .pbd_probar("mysql")
})

test_that("con bloques el plan y la corrida cuentan lo mismo en MariaDB", {
  .pbd_probar("mariadb")
})

test_that("con bloques el plan y la corrida cuentan lo mismo en SQL Server", {
  .pbd_probar("mssql")
})
