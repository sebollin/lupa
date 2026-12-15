# Entre numeros empatados la moda es el menor, por su valor: la misma en toda via
# (la tabla, la muestra del motor, los bloques), con cualquier combinacion de
# `metricas` y la de `perfilar()`. Un decimal se desempataba por su texto, y de
# diez nueves y diez dieces el resumen publicaba "10", la memoria 9 y la
# corroboracion una divergencia; `DECIMAL(18,0)` daba 9 si solo se pedia la moda.
testthat::skip_on_cran()

# Cada par, con la menor de las dos primero.
.emp_pares <- list(
  entero = c("9", "10"), negativo = c("-10", "-9"), signos = c("-9", "10"),
  fraccion = c("9.5", "10.5"), chico = c("0.05", "0.5"),
  menos_chico = c("-0.5", "-0.05"), largo = c("2", "2.5"),
  # Iguales o casi como dobles.
  ancho = c("99999999999999998.25", "100000000000000000.5"),
  menos_ancho = c("-100000000000000000.5", "-99999999999999998.25")
)

.emp_probar <- function(motor, tipos, enteros, bloques = TRUE) {
  .mlo_con_tablas(motor, "lupa_emp", function(con) {
    solo_enteros <- c("entero", "negativo", "signos")
    casos <- c(
      lapply(tipos, function(tipo) .emp_pares),
      lapply(enteros, function(tipo) .emp_pares[solo_enteros])
    )
    todos <- c(tipos, enteros)
    for (k in seq_along(todos)) {
      pares <- casos[[k]]
      .mlo_borrar(con, "lupa_emp")
      DBI::dbExecute(con, paste0(
        "CREATE TABLE lupa_emp (id INTEGER NOT NULL PRIMARY KEY, ",
        paste(names(pares), todos[[k]], collapse = ", "), ")"
      ))
      # La mayor esta primero en la tabla y las dos seis veces.
      celdas <- vapply(pares, function(p) rep(p[2:1], 6L), character(12L))
      DBI::dbExecute(con, paste0(
        "INSERT INTO lupa_emp VALUES ", paste0(
          "(", 1:12, ", ", apply(celdas, 1L, paste, collapse = ", "), ")",
          collapse = ", "
        )
      ))
      vias <- list(
        omision = list(), moda = list(metricas = "moda"),
        basicos = list(metricas = c("moda", "basicos")),
        muestra = list(universo = "muestra_motor", muestra_motor = 1000),
        muestra_moda = list(universo = "muestra_motor", muestra_motor = 1000,
                            metricas = "moda"),
        agregados = list(universo = "muestra_motor", muestra_motor = 1000,
                         bloque_muestra = "solo_agregados")
      )
      if (bloques) vias$bloques <- list(bloque_filas = 5L)
      esperada <- vapply(pares, `[[`, "", 1L)
      for (via in names(vias)) {
        r <- .mlo_callar(do.call(perfilar_dbi, c(
          list(con, "lupa_emp", fecha = "2026-01-15"), vias[[via]]
        )))
        z <- r$resumen_tabla$columnas
        moda <- stats::setNames(z$moda, z$columna)[names(pares)]
        info <- paste(motor, todos[[k]], via)
        # Publicada, es la menor. Solo un ancho que el doble no separa se calla.
        publicada <- !is.na(moda)
        expect_true(all(publicada[!grepl("ancho", names(pares))]), info = info)
        expect_equal(as.numeric(moda[publicada]),
                     as.numeric(esperada[publicada]), info = info)
        if (.tipo_declarado_decimal_dbi(todos[[k]]) && motor != "sqlite") {
          expect_identical(moda[publicada], esperada[publicada], info = info)
        }
        cb <- r$resumen_tabla$cobertura
        divergen <- cb$elemento[cb$estado == "divergencia"]
        expect_identical(grep("::moda$", divergen, value = TRUE), character(),
                         info = info)
      }
      memoria <- .mlo_callar(perfilar(
        DBI::dbReadTable(con, "lupa_emp"), fecha = "2026-01-15"
      ))$columnas
      normales <- names(pares)[!grepl("ancho", names(pares))]
      expect_equal(
        as.numeric(memoria$moda[match(normales, memoria$columna)]),
        as.numeric(esperada[normales]), info = paste(motor, todos[[k]])
      )
    }
  })
}

test_that("un empate entre numeros lo gana el menor en DuckDB", {
  .emp_probar("duckdb", c("DECIMAL(38,2)", "DECIMAL(20,2)", "DOUBLE"),
              c("DECIMAL(9,0)", "DECIMAL(18,0)", "DECIMAL(38,0)", "BIGINT",
                "HUGEINT", "INTEGER"), bloques = FALSE)
})

test_that("un empate entre numeros lo gana el menor en SQLite", {
  .emp_probar("sqlite", c("DECIMAL(20,2)", "REAL", "NUMERIC"),
              c("INTEGER", "DECIMAL(18,0)"))
})

test_that("un empate entre numeros lo gana el menor en PostgreSQL", {
  .emp_probar("pg", c("numeric", "numeric(20,2)", "double precision"),
              c("numeric(18,0)", "numeric(38,0)", "bigint"))
})

test_that("un empate entre numeros lo gana el menor en PostgreSQL 9.3", {
  .emp_probar("pg93", c("numeric", "numeric(20,2)"), "numeric(18,0)")
})

test_that("un empate entre numeros lo gana el menor en MySQL", {
  .emp_probar("mysql", c("DECIMAL(20,2)", "DOUBLE"), c("DECIMAL(18,0)", "BIGINT"))
})

test_that("un empate entre numeros lo gana el menor en MariaDB", {
  .emp_probar("mariadb", c("DECIMAL(20,2)", "DOUBLE"), c("DECIMAL(18,0)", "BIGINT"))
})

test_that("un empate entre numeros lo gana el menor en SQL Server", {
  .emp_probar("mssql", c("decimal(20,2)", "float"), c("decimal(18,0)", "bigint"))
})

test_that("en `numeric` de PostgreSQL 1.0 y 1.00 son la misma celda", {
  .mlo_con_tablas("pg", "lupa_emp", function(con) {
    DBI::dbExecute(con, "CREATE TABLE lupa_emp (id integer PRIMARY KEY, x numeric)")
    DBI::dbExecute(con, paste(
      "INSERT INTO lupa_emp VALUES (1, 10.0), (2, 10.00), (3, 9.50), (4, 9.5),",
      "(5, 7), (6, 10), (7, 9.500)"
    ))
    for (via in list(list(), list(metricas = "moda"), list(bloque_filas = 2L),
                     list(universo = "muestra_motor", muestra_motor = 1000))) {
      z <- .mlo_callar(do.call(perfilar_dbi, c(
        list(con, "lupa_emp", fecha = "2026-01-15"), via
      )))$resumen_tabla$columnas
      expect_identical(z$moda[z$columna == "x"], "9.5", info = names(via))
      expect_equal(as.numeric(z$frecuencia_moda[z$columna == "x"]), 3)
    }
  })
})

# Desde 2^63 un entero no entra en `integer64`: la muestra lo deja como texto y
# desempataba letra por letra ("18446744073709551615" antes que
# "9223372036854775808"), con una divergencia falsa o, con la muestra del motor,
# dos modas distintas sin aviso.
.emp_desde_2_63 <- function(motor, tipos, bloques = TRUE) {
  .mlo_con_tablas(motor, "lupa_emp", function(con) {
    for (tipo in tipos) {
      .mlo_borrar(con, "lupa_emp")
      DBI::dbExecute(con, paste0(
        "CREATE TABLE lupa_emp (id INTEGER NOT NULL PRIMARY KEY, x ", tipo, ")"
      ))
      celdas <- c(rep(c("18446744073709551615", "9223372036854775808"), 3L), "1")
      DBI::dbExecute(con, paste0(
        "INSERT INTO lupa_emp VALUES ",
        paste0("(", 1:7, ", ", celdas, ")", collapse = ", ")
      ))
      vias <- list(
        omision = list(), bloques = list(bloque_filas = 3L),
        muestra = list(universo = "muestra_motor", muestra_motor = 1000),
        opcional = list(columnas_opcionales = "x")
      )
      for (via in names(vias)[c(TRUE, bloques, TRUE, TRUE)]) {
        r <- .mlo_callar(do.call(perfilar_dbi, c(
          list(con, "lupa_emp", fecha = "2026-01-15"), vias[[via]]
        )))
        info <- paste(motor, tipo, via)
        for (bloque in c("resumen_tabla", "perfil_muestra")) {
          z <- r[[bloque]]$columnas
          z <- z[z$columna == "x", ]
          if (via == "bloques" && bloque == "resumen_tabla" && is.na(z$moda)) next
          expect_identical(z$moda, "9223372036854775808", info = info)
          expect_equal(as.numeric(z$frecuencia_moda), 3, info = info)
        }
        cb <- r$resumen_tabla$cobertura
        expect_false("x::moda" %in% cb$elemento[cb$estado == "divergencia"],
                     info = info)
      }
    }
  })
}

test_that("desde 2^63 el resumen y la muestra dan la misma moda en DuckDB", {
  .emp_desde_2_63("duckdb", c("UBIGINT", "HUGEINT", "DECIMAL(20,0)"),
                  bloques = FALSE)
})

test_that("desde 2^63 el resumen y la muestra dan la misma moda en MySQL", {
  .emp_desde_2_63("mysql", c("BIGINT UNSIGNED", "BIT(64)", "DECIMAL(20,0)"))
})

test_that("desde 2^63 el resumen y la muestra dan la misma moda en MariaDB", {
  .emp_desde_2_63("mariadb", c("BIGINT UNSIGNED", "BIT(64)", "DECIMAL(20,0)"))
})

test_that("desde 2^63 el resumen y la muestra dan la misma moda en PostgreSQL", {
  .emp_desde_2_63("pg", c("numeric", "numeric(20,0)"))
})

test_that("la moda de un numero como texto solo cambia entre empatadas", {
  menor <- "9223372036854775808"
  mayor <- "18446744073709551615"
  ajustar <- function(x, columnas, regla = NULL) {
    datos <- data.frame(id = seq_along(x), x = x, stringsAsFactors = FALSE)
    perfil <- suppressMessages(perfilar(
      datos, fecha = "2026-01-15", aplicabilidad = regla
    ))
    .moda_numeros_como_texto_dbi(
      perfil, datos, columnas, list(aplicabilidad = regla)
    )$columnas[2L, ]
  }
  expect_identical(ajustar(c(mayor, menor, mayor, menor), "x")$moda, menor)
  # La mas repetida sigue siendo la moda, aunque no sea la menor.
  expect_identical(ajustar(c(mayor, menor, mayor), "x")$moda, mayor)
  # Una columna de texto de la tabla no es de numeros: no se toca.
  expect_identical(ajustar(c(mayor, menor, mayor, menor), character())$moda, mayor)
  # Sin repetidas no hay moda.
  expect_identical(ajustar(c(mayor, menor), "x")$moda, NA_character_)
  # Las filas a las que la columna no aplica no cuentan: el 5 no gana.
  expect_identical(ajustar(
    c(mayor, menor, mayor, menor, "5", "5"), "x",
    list(x = ~ id < 5)
  )$moda, menor)
})
