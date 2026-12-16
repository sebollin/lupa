# Una columna que se llama como un alias que arma el paquete. En una subconsulta que
# agrega columnas a las de la tabla, el motor tomaba una de las dos: con una que se
# llama `lupa_media_1_2`, el desvio de otra salia 22,05 en vez de 24,49. Y en
# `ORDER BY` el alias le gana a la columna: con una que se llama `frecuencia`, los
# empates de la moda no los decidia el menor valor.
testthat::skip_on_cran()

.cna_callar <- function(expr) suppressWarnings(suppressMessages(expr))

test_that("el desvio de una columna no sale de otra que se llama como un alias", {
  for (motor in c("sqlite", "duckdb")) {
    con <- tryCatch(.mlo_conectar(motor), skip = function(e) NULL)
    if (is.null(con)) next
    for (nombre in c("lupa_media_1_2", "LUPA_MEDIA_1_2", "lupa_media_1_2_")) {
      datos <- data.frame(a = 1:8 + 0, otra = 1:8 * 10, una = 8:1 + 0)
      names(datos)[[1L]] <- nombre
      if (nombre == "lupa_media_1_2_") names(datos)[[3L]] <- "lupa_media_1_2"
      DBI::dbWriteTable(con, "t", datos, overwrite = TRUE)
      r <- .cna_callar(perfilar_dbi(
        con, "t", universo = "muestra_motor", muestra_motor = 100,
        bloque_muestra = "solo_agregados"
      ))$resumen_tabla$columnas
      expect_equal(r$desvio, unname(vapply(datos, stats::sd, numeric(1L))),
                   info = paste(motor, nombre))
    }
    .mlo_desconectar(con)
  }
})

test_that("los empates de la moda los decide el menor valor, con cualquier nombre", {
  for (motor in c("sqlite", "duckdb", "pg", "pg93", "mysql", "mariadb", "mssql")) {
    con <- tryCatch(.mlo_conectar(motor), skip = function(e) NULL)
    if (is.null(con)) next
    .mlo_borrar(con, "lupa_cna")
    citar <- function(x) as.character(DBI::dbQuoteIdentifier(con, x))
    nombres <- c("frecuencia", "n_validos_guard", "valor", "FRECUENCIA_2")
    .mlo_callar(DBI::dbExecute(con, paste0(
      "CREATE TABLE lupa_cna (id INT NOT NULL, ",
      paste0(citar(nombres), c(" VARCHAR(5)", " VARCHAR(5)", " DECIMAL(20,2)", " VARCHAR(5)"),
             collapse = ", "), ")"
    )))
    # Cada valor dos veces; el menor se carga ultimo. `9` es menor que `10`, no como texto.
    textos <- c("c", "c", "b", "b", "a", "a")
    numeros <- c("100.00", "100.00", "10.00", "10.00", "9.00", "9.00")
    .mlo_callar(DBI::dbExecute(con, paste0("INSERT INTO lupa_cna VALUES ", paste0(
      "(", 1:6, ", '", textos, "', '", textos, "', ", numeros, ", '", textos, "')",
      collapse = ", "
    ))))
    for (via in list(list(), list(bloque_muestra = "solo_agregados"))) {
      r <- .mlo_callar(do.call(perfilar_dbi, c(list(con, "lupa_cna"), via)))$resumen_tabla
      moda <- r$columnas$moda[-1L]
      expect_identical(moda[c(1L, 2L, 4L)], c("a", "a", "a"), info = motor)
      expect_equal(as.numeric(moda[[3L]]), 9, info = motor)
      expect_equal(as.numeric(r$columnas$frecuencia_moda[-1L]), rep(2, 4L), info = motor)
      expect_false("divergencia" %in% r$cobertura$estado, info = motor)
    }
    .mlo_borrar(con, "lupa_cna")
    .mlo_desconectar(con)
  }
})

test_that("un alias libre no se llama como ninguna columna", {
  expect_identical(.nombre_libre_dbi("a", c("b", "c")), "a")
  expect_identical(.nombre_libre_dbi("a", c("A", "a_")), "a__")
  expect_identical(.nombre_libre_dbi("a", character()), "a")
})
