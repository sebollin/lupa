# Un `DOMAIN` de PostgreSQL y un alias de SQL Server son un tipo estandar con
# otro nombre. `medir_dbi()` recibia ese nombre y ninguna regla lo reconocia: un
# dominio sobre `real` media 0 de 3 valores posibles donde la memoria cuenta 2, y
# uno sobre `char(5)`, que se salteaba la guarda del relleno, 2 donde cuenta 0.
testthat::skip_on_cran()

test_that("la consulta de catalogo baja al tipo base", {
  pg <- lupa:::.sql_tipo_base_postgresql_dbi("typname", "t.typname")
  expect_match(pg, "^CASE WHEN t.typtype = 'd' THEN .* ELSE t.typname END$")
  expect_match(pg, "WITH RECURSIVE", fixed = TRUE)
  expect_match(lupa:::.sql_tipo_base_sqlserver_dbi("\"b\"."), "FROM \"b\".sys.types ",
               fixed = TRUE)
})

# `tipos`: por cada uno, su nombre y dos valores distintos.
.tbm_probar <- function(motor, tipos) {
  sqlserver <- motor == "mssql"
  tablas <- c("lupa_tbm_comun", "lupa_tbm_dominio")
  .mlo_con_tablas(motor, tablas, function(con) {
    hacer <- function(...) DBI::dbExecute(con, paste0(...))
    quitar <- function() {
      .mlo_borrar(con, tablas)
      for (tipo in c("lupa_tbm_t2", "lupa_tbm_t1")) {
        .mlo_callar(if (sqlserver) {
          hacer("IF TYPE_ID('", tipo, "') IS NOT NULL DROP TYPE ", tipo)
        } else hacer("DROP DOMAIN IF EXISTS ", tipo))
      }
    }
    on.exit(quitar(), add = TRUE)
    nucleo <- metricas_nucleo()
    cuentas <- function(x) {
      if (nrow(x)) paste0(x$numerador, "/", x$denominador) else "sin medir"
    }
    for (caso in tipos) {
      quitar()
      # En PostgreSQL, un dominio sobre otro dominio.
      if (sqlserver) hacer("CREATE TYPE lupa_tbm_t1 FROM ", caso[[1L]]) else {
        hacer("CREATE DOMAIN lupa_tbm_t1 AS ", caso[[1L]])
        hacer("CREATE DOMAIN lupa_tbm_t2 AS lupa_tbm_t1")
      }
      con_nombre <- if (sqlserver) "lupa_tbm_t1" else "lupa_tbm_t2"
      medidas <- list()
      for (tabla in tablas) {
        tipo <- if (tabla == tablas[[1L]]) caso[[1L]] else con_nombre
        hacer("CREATE TABLE ", tabla, " (id integer, x ", tipo, ", y ", tipo, ")")
        for (i in 1:3) {
          valor <- caso[[if (i == 2L) 3L else 2L]]
          hacer("INSERT INTO ", tabla, " VALUES (", i, ", ", valor, ", ",
                if (i == 3L) "NULL" else valor, ")")
        }
        datos <- stats::setNames(list(DBI::dbReadTable(con, tabla)), tabla)
        x <- datos[[1L]]$x
        sin_relleno <- if (is.character(x)) sub(" +$", "", x[[1L]]) else x[[1L]]
        metricas <- list(
          instanciar(especializar(nucleo$ValoresPosiblesPorExtension, "V",
                                  valores = x[[1L]]), tabla, "x"),
          instanciar(especializar(nucleo$ValoresPosiblesPorExtension, "W",
                                  valores = sin_relleno), tabla, "x"),
          instanciar(especializar(nucleo$ReglaIntegridadIntraEntidad, "R",
                                  regla = eval(substitute(~ x >= V, list(V = x[[2L]])))),
                     tabla, c("id", "x")),
          instanciar(especializar(nucleo$NoNulo, "N"), tabla, "y")
        )
        medidas[[tabla]] <- vapply(metricas, function(metrica) {
          m <- modelo(metrica)
          memoria <- cuentas(.mlo_callar(medir(
            m, datos, fecha = as.Date("2026-01-15"), detalle = "resumen"
          )))
          vapply(c("no_medible", "bloques"), function(estrategia) {
            medido <- cuentas(.mlo_callar(medir_dbi(
              m, con, fecha = as.Date("2026-01-15"), estrategia_no_sql = estrategia
            )))
            # Lo que se publica es lo de la memoria; lo demas queda sin medir.
            expect_true(medido %in% c(memoria, "sin medir"),
                        label = paste(motor, caso[[1L]], tipo, estrategia, medido, memoria))
            medido
          }, character(1L))
        }, character(2L))
      }
      expect_identical(medidas[[2L]], medidas[[1L]], info = paste(motor, caso[[1L]]))
    }
  })
}

.tbm_postgresql <- list(
  c("real", "1.1", "2.5"), c("double precision", "0.1", "2.5"),
  c("numeric(10,2)", "1.10", "2.50"), c("char(5)", "'ab'", "'cd'"),
  c("varchar(5)", "'ab'", "'AB '"), c("bigint", "9007199254740993", "5"),
  c("timestamptz", "'2024-01-02 03:04:05-03'", "'2024-05-06 00:00:00+00'"),
  c("boolean", "true", "false")
)

test_that("un dominio de PostgreSQL mide lo que mide su tipo base", {
  .tbm_probar("pg", .tbm_postgresql)
})

test_that("un dominio de PostgreSQL 9.3 mide lo que mide su tipo base", {
  .tbm_probar("pg93", .tbm_postgresql[c(1L, 3L, 4L)])
})

test_that("un alias de SQL Server mide lo que mide su tipo base", {
  .tbm_probar("mssql", list(
    c("real", "1.1", "2.5"), c("decimal(10,2)", "1.10", "2.50"),
    c("char(5)", "'ab'", "'cd'"), c("bigint", "9007199254740993", "5"),
    c("datetimeoffset", "'2024-01-02T03:04:05-03:00'", "'2024-05-06T00:00:00+00:00'")
  ))
})

test_that("el tipo base se lee tambien con el esquema y la base en el nombre", {
  .mlo_con_tablas("mssql", "lupa_tbm_comun", function(con) {
    quitar <- function() {
      .mlo_borrar(con, "lupa_tbm_comun")
      .mlo_callar(DBI::dbExecute(
        con, "IF TYPE_ID('lupa_tbm_t1') IS NOT NULL DROP TYPE lupa_tbm_t1"
      ))
    }
    quitar()
    on.exit(quitar(), add = TRUE)
    DBI::dbExecute(con, "CREATE TYPE lupa_tbm_t1 FROM decimal(12,3)")
    DBI::dbExecute(con, "CREATE TABLE lupa_tbm_comun (x lupa_tbm_t1, g geography, s sysname)")
    # Lo que leyo del catalogo, tal como lo usan las reglas.
    leido <- NULL
    original <- lupa:::.esquema_medicion_dbi
    testthat::local_mocked_bindings(.esquema_medicion_dbi = function(...) {
      leido <<- original(...)
      leido
    }, .package = "lupa")
    base <- DBI::dbGetQuery(con, "SELECT DB_NAME() AS b")$b
    for (esquema in list(
      "lupa_tbm_comun", DBI::Id(schema = "dbo", table = "lupa_tbm_comun"),
      DBI::Id(catalog = base, schema = "dbo", table = "lupa_tbm_comun")
    )) {
      leido <- NULL
      .mlo_callar(medir_dbi(modelo(instanciar(
        especializar(metricas_nucleo()$NoNulo, "N"), "t", "x"
      )), con, tablas = list(t = esquema)))
      expect_identical(unname(leido$tipos_base[c("x", "s")]), c("decimal", "nvarchar"))
      expect_identical(leido$tipos[["x"]], "DECIMAL(12,3)")
      expect_identical(leido$tipos_base[["g"]], "geography")
    }
  })
})

test_that("un `money` de PostgreSQL se mide por el valor que guarda", {
  for (motor in c("pg", "pg93")) {
    .mlo_con_tablas(motor, "lupa_tbm_comun", function(con) {
      quitar <- function() {
        .mlo_borrar(con, "lupa_tbm_comun")
        .mlo_callar(DBI::dbExecute(con, "DROP DOMAIN IF EXISTS lupa_tbm_t1"))
      }
      quitar()
      on.exit(quitar(), add = TRUE)
      DBI::dbExecute(con, "CREATE DOMAIN lupa_tbm_t1 AS money")
      DBI::dbExecute(con, "CREATE TABLE lupa_tbm_comun (id integer, m money, d lupa_tbm_t1)")
      DBI::dbExecute(con, paste(
        "INSERT INTO lupa_tbm_comun VALUES (1, '1.10', '1.10'), (2, '2500.50', '2500.50'),",
        "(3, '1.10', '1.10'), (4, NULL, NULL)"
      ))
      # La memoria es la de los valores que guarda la tabla.
      nucleo <- metricas_nucleo()
      valor <- c(1.10, 2500.50, 1.10, NA)
      datos <- list(lupa_tbm_comun = data.frame(id = 1:4, m = valor, d = valor))
      for (columna in c("m", "d")) {
        regla <- stats::as.formula(paste0("~ is.na(", columna, ") | ", columna, " > 2"))
        # Esta no se traduce: un valor que se calcula con una funcion de R.
        en_r <- stats::as.formula(paste0(
          "~ is.na(", columna, ") | nchar(format(", columna, ")) > 3"
        ))
        metricas <- list(
          instanciar(especializar(nucleo$NoNulo, "N"), "lupa_tbm_comun", columna),
          instanciar(especializar(nucleo$ValoresPosiblesPorExtension, "V",
                                  valores = 1.10), "lupa_tbm_comun", columna),
          instanciar(especializar(nucleo$ReglaIntegridadIntraEntidad, "R",
                                  regla = regla), "lupa_tbm_comun", c("id", columna)),
          instanciar(especializar(nucleo$ReglaIntegridadIntraEntidad, "F",
                                  regla = en_r), "lupa_tbm_comun", c("id", columna))
        )
        cuentas <- function(x) paste0(x$numerador, "/", x$denominador)
        for (metrica in metricas) {
          m <- modelo(metrica)
          medido <- .mlo_callar(medir_dbi(m, con, estrategia_no_sql = "bloques"))
          memoria <- .mlo_callar(medir(m, datos, detalle = "resumen"))
          expect_identical(cuentas(medido), cuentas(memoria),
                           info = paste(motor, columna, metrica$nombre))
        }
      }
    })
  }
})

test_that("un dominio que queda sin medir dice como se mide", {
  .mlo_con_tablas("pg", "lupa_tbm_comun", function(con) {
    quitar <- function() {
      .mlo_borrar(con, "lupa_tbm_comun")
      .mlo_callar(DBI::dbExecute(con, "DROP DOMAIN IF EXISTS lupa_tbm_t1"))
    }
    quitar()
    on.exit(quitar(), add = TRUE)
    DBI::dbExecute(con, "CREATE DOMAIN lupa_tbm_t1 AS char(5)")
    DBI::dbExecute(con, "CREATE TABLE lupa_tbm_comun (x lupa_tbm_t1)")
    DBI::dbExecute(con, "INSERT INTO lupa_tbm_comun VALUES ('ab'), ('cd')")
    m <- modelo(instanciar(especializar(
      metricas_nucleo()$ValoresPosiblesPorExtension, "V", valores = "ab   "
    ), "lupa_tbm_comun", "x"))
    sin_medir <- attr(.mlo_callar(medir_dbi(m, con)), "cobertura_metricas")
    expect_match(sin_medir$motivo, "char(n)", fixed = TRUE)
    expect_match(sin_medir$como_resolverlo, "estrategia_no_sql = \"bloques\"", fixed = TRUE)
    medido <- .mlo_callar(medir_dbi(m, con, estrategia_no_sql = "bloques"))
    expect_equal(c(medido$numerador, medido$denominador), c(1, 2))
  })
})
