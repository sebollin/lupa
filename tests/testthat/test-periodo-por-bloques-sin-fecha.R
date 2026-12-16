# Un periodo sobre dos columnas de texto se cuenta en R con
# `estrategia_no_sql = "bloques"`. Sin `fecha`, que es opcional, quedaba `no_disponible`
# porque la `fecha` no era valida.
testthat::skip_on_cran()

test_that("el periodo de dos textos se cuenta con `fecha` y sin ella", {
  datos <- data.frame(
    id = 1:5, desde = c("2024-01-01", "2024-02-01", "2024-05-01", NA, "2024-03-01"),
    hasta = c("2024-01-31", "2024-01-15", NA, "2024-06-01", "2024-03-01")
  )
  periodos <- list(inicio = "desde", fin = "hasta")
  cifras <- function(p) p[grepl("^n$|^n_|^prop_", names(p))]
  memoria <- suppressWarnings(perfilar(datos, periodos = periodos))$general$periodos
  for (motor in c("sqlite", "duckdb")) .mlo_con_tablas(motor, "lupa_psf", function(con) {
    DBI::dbWriteTable(con, "lupa_psf", datos)
    contar <- function(...) .mlo_callar(perfilar_dbi(
      con, "lupa_psf", periodos = periodos, estrategia_no_sql = "bloques", ...
    ))$resumen_tabla$meta$periodos
    sin <- contar()
    expect_false("no_disponible" %in% sin$estado, info = motor)
    expect_equal(cifras(sin), cifras(memoria), info = motor, ignore_attr = TRUE)
    expect_identical(sin, contar(fecha = "2026-01-15"), info = motor)
  })
})
