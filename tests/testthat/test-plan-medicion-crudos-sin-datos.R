testthat::skip_on_cran()

# NoNulo con `valores_nulos` de texto: `medir_dbi()` pide al motor los valores
# crudos distintos antes de medir. `plan_medicion_dbi()` no recorre la tabla:
# anuncia esa consulta, y la cuenta del plan es la de la corrida.
testthat::test_that("el plan anuncia la consulta de crudos sin mandarla", {
  testthat::skip_if_not_installed("DBI")
  testthat::skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "d", data.frame(
    x = c("a", "XX", " xx", NA, "b"), y = c(1, 2, 3, 4, 5),
    stringsAsFactors = FALSE
  ))
  nuc <- metricas_nucleo()
  mod <- modelo(
    instanciar(especializar(nuc$NoNulo, "NX", valores_nulos = "xx"), "d", "x"),
    instanciar(especializar(nuc$NoNulo, "NY"), "d", "y")
  )
  enviadas <- character()
  original <- .traer_consulta_dbi
  local_mocked_bindings(.traer_consulta_dbi = function(conexion, sql) {
    enviadas <<- c(enviadas, sql)
    original(conexion, sql)
  })
  plan <- plan_medicion_dbi(mod, con)
  del_plan <- enviadas
  enviadas <- character()
  medida <- medir_dbi(mod, con, id_medicion = "m",
                      fecha = as.POSIXct("2026-01-01", tz = "UTC"))
  testthat::expect_false(any(grepl("lupa_m_raw", del_plan, fixed = TRUE)))
  testthat::expect_true(any(grepl("lupa_m_raw", enviadas, fixed = TRUE)))
  testthat::expect_identical(
    unname(attr(plan, "consultas")[["crudos"]]), 1L
  )
  testthat::expect_identical(
    as.numeric(sum(attr(plan, "consultas"))),
    as.numeric(attr(medida, "ejecucion_dbi")$consultas)
  )
  testthat::expect_identical(
    as.numeric(medida$numerador[medida$metrica_instanciada == "NX@d.x"]), 2
  )
})
