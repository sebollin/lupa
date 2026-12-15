# Un fin que esta escrito y no se lee como fecha (`2024-13-45`) no es un fin
# abierto: el periodo no esta vigente, no se sabe cuando termina. Se contaba entre
# los abiertos sin decirlo, y un inicio ilegible, entre los que no tienen inicio.
testthat::skip_on_cran()

.pfi_datos <- function(inicio = NULL, fin = NULL) {
  n <- 30L
  datos <- data.frame(
    i = format(as.Date("2024-01-01") + seq_len(n)),
    f = format(as.Date("2024-06-01") + seq_len(n)), stringsAsFactors = FALSE
  )
  datos$i[seq_along(inicio)] <- inicio
  datos$f[n + 1L - seq_along(fin)] <- fin
  datos
}

.pfi_periodo <- function(datos, ...) {
  suppressWarnings(suppressMessages(perfilar(
    datos, periodos = c(inicio = "i", fin = "f"), fecha = "2026-01-15", ...
  )))$general$periodos
}

test_that("un fin o un inicio ilegible no entra en ninguna categoria, y se dice", {
  sano <- .pfi_periodo(.pfi_datos())
  expect_equal(sano$n_cerrados_validos, 30)
  expect_true(is.na(sano$aviso))
  fin <- .pfi_periodo(.pfi_datos(fin = c("2024-13-45", "2024-02-31")))
  expect_equal(fin$n, 30)
  expect_equal(fin$n_cerrados_validos, 28)
  expect_equal(fin$n_fin_abierto_nulo, 0)
  expect_equal(fin$prop_fin_abierto, 0)
  expect_match(fin$aviso, "2 filas tienen un inicio o un fin que no se pudo leer")
  inicio <- .pfi_periodo(.pfi_datos(inicio = "2024-00-10"))
  expect_equal(inicio$n_cerrados_validos, 29)
  expect_equal(inicio$n_sin_inicio_con_fin, 0)
  expect_match(inicio$aviso, "1 fila tiene un inicio o un fin")
  # Las dos en la misma fila son una fila.
  datos <- .pfi_datos(inicio = "2024-00-10")
  datos$f[[1L]] <- "2024-13-45"
  expect_match(.pfi_periodo(datos)$aviso, "1 fila tiene")
})

test_that("lo que es una ausencia sigue siendo un fin abierto", {
  for (ausente in c(NA, "", "  ", "s/d", "N/A")) {
    r <- .pfi_periodo(.pfi_datos(fin = c(ausente, ausente)))
    expect_equal(r$n_fin_abierto_nulo, 2, info = ausente)
    expect_true(is.na(r$aviso), info = ausente)
  }
  # Una cadena propia, si se declara; sin declararla no se sabe que es.
  datos <- .pfi_datos(fin = c("vigente", "Vigente"))
  declarada <- .pfi_periodo(datos, cadenas_ausencia = list(f = "vigente"))
  expect_equal(declarada$n_fin_abierto_nulo, 2)
  expect_true(is.na(declarada$aviso))
  expect_equal(.pfi_periodo(datos)$n_fin_abierto_nulo, 0)
  # Un infinito no es un texto ilegible.
  datos <- data.frame(i = as.Date("2024-01-01") + 1:30, f = as.Date("2024-06-01") + 1:30)
  datos$f[[30L]] <- Inf
  expect_equal(.pfi_periodo(datos)$n_fin_abierto_nulo, 1)
})

test_that("el aviso se suma al de las centinelas", {
  datos <- .pfi_datos(fin = c("2024-13-45", "9999-12-31"))
  r <- .pfi_periodo(datos)
  expect_match(r$aviso, "Posible fin abierto sin declarar")
  expect_match(r$aviso, "no se pudo leer como fecha")
})

test_that("leido de SQLite da lo mismo que en memoria", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  datos <- .pfi_datos(fin = c("2024-13-45", "vigente", NA))
  DBI::dbExecute(con, "CREATE TABLE t (i DATE, f DATE)")
  DBI::dbWriteTable(con, "t", datos, append = TRUE)
  r <- suppressWarnings(suppressMessages(perfilar_dbi(
    con, "t", fecha = "2026-01-15", periodos = c(inicio = "i", fin = "f"),
    estrategia_no_sql = "bloques", cadenas_ausencia = list(f = "vigente")
  )))$resumen_tabla
  periodo <- r$meta$periodos %||% r$periodos %||% r$general$periodos
  memoria <- .pfi_periodo(datos, cadenas_ausencia = list(f = "vigente"))
  skip_if(is.null(periodo), "el periodo no se publica en esta via")
  cuentas <- grep("^n", names(memoria), value = TRUE)
  expect_equal(as.numeric(unlist(periodo[cuentas])), as.numeric(unlist(memoria[cuentas])))
  expect_equal(memoria$n_fin_abierto_nulo, 2)
  expect_identical(periodo$aviso, memoria$aviso)
})
