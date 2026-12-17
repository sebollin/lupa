# PostgreSQL no reparte entre procesos una consulta con `COUNT(DISTINCT)`: los vecinos
# distintos de un centinela se cuentan con un bit por valor de la ventana. Sobre enteros
# es la misma cuenta, y sobre otra cosa no se lee.
testthat::skip_on_cran()

test_that("contar los vecinos con bits da los mismos distintos", {
  .mlo_con_tablas("pg", "lupa_vcb", function(con) {
    expect_true(.cuenta_vecinos_con_bits_dbi(con))
    senas <- .senas_conexion_dbi(con)
    candidatos <- c(-9999, -999, -99, -9, 999)
    nombres <- .nombres_vecinos_dbi(seq_along(candidatos))
    aliases <- stats::setNames(as.list(nombres), nombres)
    contar <- function(con_bits) {
      partes <- .vecinos_centinelas_sql_dbi(
        candidatos, "v", "v NOT IN (-9999, -999, -99, -9, 999)", senas, aliases,
        con_bits = con_bits
      )
      vapply(DBI::dbGetQuery(
        con, paste("SELECT", paste(partes, collapse = ", "), "FROM lupa_vcb")
      ), as.numeric, numeric(1L), USE.NAMES = FALSE)
    }
    for (tipo in c("integer", "bigint", "numeric(8,0)", "numeric(12,2)", "double precision")) {
      for (filas in list(
        "generate_series(-10300, -9700) g", "generate_series(-1250, 1250) g",
        "(SELECT 799 AS g UNION ALL SELECT 1199 UNION ALL SELECT 1199 UNION ALL SELECT 1200) s",
        "(SELECT NULL::int AS g UNION ALL SELECT -1 UNION ALL SELECT -209 UNION ALL SELECT 0) s",
        "(SELECT NULL::int AS g) s", "(SELECT (i * 7919) % 2000 - 1000 AS g FROM generate_series(1, 900) i) s"
      )) {
        .mlo_borrar(con, "lupa_vcb")
        DBI::dbExecute(con, paste0(
          "CREATE TABLE lupa_vcb AS SELECT CAST(g AS ", tipo, ") AS v FROM ", filas
        ))
        bits <- contar(TRUE)
        expect_identical(bits, contar(FALSE), info = paste(tipo, filas))
        expect_false(anyNA(bits))
      }
    }
  })
})

test_that("los disfrazados de una tabla son los de la memoria, con y sin bits", {
  .mlo_con_tablas("pg", "lupa_vcb", function(con) {
    set.seed(7)
    n <- 4000L
    d <- data.frame(
      # Aca el 999 es un codigo mas, tan repetido como sus vecinos.
      codigo = sample(900:1100, n, TRUE),
      edad = c(rep(999L, 60L), sample(18:90, n - 60L, TRUE)),
      importe = c(rep(999, 60L), round(runif(n - 60L, 500, 1500), 2)),
      saldo = c(rep(-99, 40L), sample(-400:400, n - 40L, TRUE))
    )
    DBI::dbWriteTable(con, "lupa_vcb", d)
    memoria <- .mlo_callar(perfilar(d, fecha = "2026-01-15"))$columnas
    contar <- function() {
      r <- .mlo_callar(perfilar_dbi(con, "lupa_vcb", fecha = "2026-01-15", muestra = 100L))
      x <- r$resumen_tabla$columnas
      stats::setNames(x$n_faltantes_disfrazados, x$columna)[names(d)]
    }
    con_bits <- contar()
    expect_equal(unname(con_bits),
                 memoria$n_faltantes_disfrazados[match(names(d), memoria$columna)])
    expect_true(any(con_bits > 0) && any(con_bits == 0))
    testthat::local_mocked_bindings(
      .cuenta_vecinos_con_bits_dbi = function(conexion) FALSE, .package = "lupa"
    )
    expect_identical(contar(), con_bits)
  })
})
