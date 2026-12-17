# Una columna con infinitos o `NaN` repite sus consultas sobre los valores finitos. Que
# los guarde lo dicen los datos, que el plan no lee: su maximo no las contaba, y con
# varias columnas la corrida mandaba mas consultas que las anunciadas.
testthat::skip_on_cran()

.pnf_tabla <- function(con, tipo, n, valor) {
  DBI::dbExecute(con, paste0("CREATE TABLE lupa_pnf (id INTEGER PRIMARY KEY, ", paste0(
    "c", seq_len(n), " ", tipo, collapse = ", "
  ), ")"))
  for (i in 1:4) DBI::dbExecute(con, paste0("INSERT INTO lupa_pnf VALUES (", i, ", ", paste(
    rep(if (i == 1L) valor else paste0(i, ".5"), n), collapse = ", "
  ), ")"))
}

.pnf_casos <- list(
  sqlite = list(c("REAL", "9e999"), c("INTEGER", "9e999")),
  # Un `DECIMAL` no los guarda, y desde 2^53 su mediana pide otra consulta.
  duckdb = list(c("DOUBLE", "'Infinity'"), c("FLOAT", "'NaN'"),
                c("DECIMAL(20,2)", "9007199254740993.25")),
  # La sentencia del desvio de un `real` no terminaba de planificarse.
  pg = list(c("double precision", "'Infinity'"), c("numeric", "'NaN'"),
            c("numeric", "1e400"), c("real", "'Infinity'"))
)

for (motor in names(.pnf_casos)) {
  test_that(paste("el maximo del plan alcanza, y con el no se pierde nada:", motor), {
    if (motor == "duckdb") .saltar_con_duckdb_viejo()
    metricas <- list(
      omision = NULL, desvio = "desvio", mediana = "mediana",
      varias = c("mediana", "desvio"),
      basicos = c("basicos", "desvio")
    )
    for (caso in .pnf_casos[[motor]]) .mlo_con_tablas(motor, "lupa_pnf", function(con) {
      .pnf_tabla(con, caso[[1L]], 6L, caso[[2L]])
      for (pedidas in names(metricas)) {
        argumentos <- list(con, "lupa_pnf", bloque_muestra = "solo_agregados")
        argumentos$metricas <- metricas[[pedidas]]
        plan <- .mlo_callar(do.call(plan_perfilado_dbi, argumentos))
        maximo <- attr(plan, "total_maximo")
        argumentos$max_consultas <- maximo
        consultas <- .mlo_callar(
          do.call(perfilar_dbi, argumentos)
        )$resumen_tabla$meta$consultas
        info <- paste(motor, caso[[1L]], caso[[2L]], pedidas)
        expect_lte(consultas$emitidas, maximo)
        expect_false(isTRUE(consultas$agotado), info = info)
      }
    })
  })
}

test_that("solo se cuentan las columnas cuyo tipo puede guardarlos", {
  candidatas <- function(motor, tipos) .mlo_con_tablas(motor, character(), function(con) {
    .pueden_guardar_no_finitos_dbi(con, tipos, rep(TRUE, length(tipos)))
  })
  expect_identical(
    candidatas("duckdb", c("DOUBLE", "FLOAT", "DECIMAL(10,2)", "BIGINT", NA)),
    c(TRUE, TRUE, FALSE, FALSE, TRUE)
  )
  expect_identical(candidatas("sqlite", c("REAL", "INTEGER")), c(TRUE, TRUE))
  expect_identical(candidatas("pg", c("float8", "numeric", "int4")), c(TRUE, TRUE, FALSE))
  expect_identical(candidatas("mariadb", c("DOUBLE", "DECIMAL")), c(FALSE, FALSE))
})
