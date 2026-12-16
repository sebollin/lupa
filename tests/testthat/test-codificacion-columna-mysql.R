# Lo que la consulta arma para una columna de MySQL o MariaDB en otra
# codificacion que la de la sesion. Sin servidor: contra uno, en
# `test-local-codificaciones-mysql.R`.

test_that("el resumen de un texto largo va en ascii y la columna queda igual", {
  skip_on_cran()
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  testthat::local_mocked_bindings(
    .senas_conexion_dbi = function(conexion) "mariadb", .package = "lupa"
  )
  sql <- .campos_sql_muestra_dbi(
    con, "v", "`v`", list(character()), "varchar", .dialectos_dbi()$limit,
    tipos_motor = "varchar", max_largo_valor_vocabulario = 10000
  )$campos_sql
  expect_match(sql, "CONVERT(MD5(`v`) USING ascii)", fixed = TRUE)
  expect_match(sql, "ELSE `v` END AS `v`", fixed = TRUE)
})

test_that("la columna pasa a utf8mb4 solo ante un literal que puede no entrar", {
  arbol <- paste0(intToUtf8(0xE1), "rbol")
  carita <- intToUtf8(0x1F600)
  ante <- function(textos, cotejamiento, motor = "mariadb") {
    .columna_ante_literales_dbi("`v`", textos, cotejamiento, motor)
  }
  convertida <- "CONVERT(`v` USING utf8mb4) COLLATE utf8mb4_bin"
  for (motor in c("mysql", "mariadb")) {
    expect_identical(ante(c("abc", arbol), "latin1_bin", motor), convertida)
    expect_identical(ante("abc", "latin1_bin", motor), "`v`")
    for (tres in c("utf8mb3_bin", "utf8_bin", "ucs2_bin")) {
      expect_identical(ante(arbol, tres, motor), "`v`")
      expect_identical(ante(c(arbol, carita), tres, motor), convertida)
    }
    for (todo in list("utf8mb4_bin", "utf16_bin", "desconocido", NA, NULL)) {
      expect_identical(ante(carita, todo, motor), "`v`")
    }
  }
  expect_identical(ante(arbol, "latin1_bin", "sqlserver"), "`v`")
  # Con el trato de los espacios finales de la columna.
  expect_match(ante(arbol, "latin1_nopad_bin"), "COLLATE utf8mb4_nopad_bin$")
})

test_that("un entero llevado a texto lleva el juego de la intercalacion", {
  columna <- function(cotejamiento) list(
    tipos_base = list(k = "varchar"), cotejamientos = list(k = cotejamiento)
  )
  for (motor in c("mysql", "mariadb")) {
    expect_identical(
      .cast_entero_a_texto_dbi("n", columna("latin1_bin"), "k", motor),
      "CAST(n AS CHAR CHARACTER SET latin1) COLLATE latin1_bin"
    )
    expect_identical(.cast_entero_a_texto_dbi("n", columna(NA), "k", motor),
                     "CAST(n AS CHAR)")
  }
})
