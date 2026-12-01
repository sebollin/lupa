# Una regla de texto ve un doble que vale un entero con sus digitos, sin
# notacion cientifica, y ninguna opcion de R cambia como se escribe.
test_that("un doble entero se escribe con sus digitos, sin opciones", {
  x <- c(1e5, 3e9, 123456789012, 1e15, 2^53 + 2, -3e9, 0, -0, 7)
  esperado <- c("100000", "3000000000", "123456789012", "1000000000000000",
                "9007199254740994", "-3000000000", "0", "0", "7")
  expect_identical(.texto_para_regla(x), esperado)
  for (opciones in list(list(scipen = 100), list(scipen = -5),
                        list(digits = 3), list(digits = 22),
                        list(OutDec = ","))) {
    previas <- do.call(options, opciones)
    expect_identical(.texto_para_regla(x), esperado, info = names(opciones))
    options(previas)
  }
})

test_that("los no enteros no dependen de las opciones", {
  x <- c(2.5, 1 / 3, 0.1 + 0.2, 1e-5, NA)
  base <- .texto_para_regla(x)
  expect_identical(base[c(1, 3)], c("2.5", "0.30000000000000004"))
  for (opciones in list(list(scipen = -5), list(scipen = 100),
                        list(digits = 3), list(OutDec = ","))) {
    previas <- do.call(options, opciones)
    expect_identical(.texto_para_regla(x), base, info = names(opciones))
    options(previas)
  }
  # Las opciones quedan como estaban.
  expect_identical(getOption("OutDec"), ".")
})

test_that("el borde de 2^53 y los demas tipos no cambian", {
  expect_identical(.texto_para_regla(2^53 + 1), "9007199254740992")
  expect_identical(.texto_para_regla(c(1L, NA)), c("1", NA))
  expect_identical(.texto_para_regla(c("a", NA)), c("a", NA))
  expect_identical(.texto_para_regla(Inf), "Inf")
})

test_that("Formato sobre un doble entero da lo mismo con cualquier opcion", {
  nuc <- metricas_nucleo()
  mod <- modelo(instanciar(
    especializar(nuc$Formato, "F", expresion_regular = "^[0-9]+$"), "t", "x"
  ))
  d <- list(t = data.frame(x = c(3e9, 1e5, 2, 2.5)))
  contar <- function() {
    m <- suppressWarnings(suppressMessages(medir(mod, d)))
    sum(m$resultado %in% TRUE | m$resultado %in% 1)
  }
  base <- contar()
  expect_identical(base, 3L)
  for (opciones in list(list(scipen = -5), list(scipen = 100),
                        list(digits = 3), list(OutDec = ","))) {
    previas <- do.call(options, opciones)
    expect_identical(contar(), base, info = names(opciones))
    options(previas)
  }
})

test_that("la misma regla en el motor lee la columna mixta igual que memoria", {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("RSQLite")
  nuc <- metricas_nucleo()
  mod <- modelo(instanciar(
    especializar(nuc$Formato, "F", expresion_regular = "^[0-9]+$"), "t", "x"
  ))
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "CREATE TABLE t (x INTEGER)")
  for (v in c("3000000000", "2.5", "2", "1000000000")) {
    DBI::dbExecute(con, paste0("INSERT INTO t VALUES (", v, ")"))
  }
  m <- suppressWarnings(suppressMessages(medir_dbi(
    mod, con, estrategia_no_sql = "bloques", bloque_filas = 2
  )))
  expect_identical(c(m$numerador, m$denominador), c(3, 4))
})
