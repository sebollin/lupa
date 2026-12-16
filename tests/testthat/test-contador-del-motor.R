# Un contador de escrituras del motor se mueve tambien solo: MariaDB lo pone en cero
# al recalcular sus estadisticas, unos segundos despues de una carga. Tomar cualquier
# diferencia por un cambio afirmaba que habia cambiado durante la lectura una que
# nadie toco, y dejaba sus duplicados `no_disponible`. Y `TRUNCATE` no lo mueve en
# MySQL ni en SQL Server: una tabla vaciada salia `sin_cambio_observado`.
testthat::skip_on_cran()

test_that("cada contador dice cambio, igual o que no prueba nada", {
  estado <- function(spec, antes, despues) {
    .contrastar_contador_dbi(spec, list(valores = antes), list(valores = despues))
  }
  mariadb <- list(
    mecanismo = "innodb_modified_counter", campos = list(
      list(clave = "inno_mod", etiqueta_dif = "contador"),
      list(clave = "update_time", etiqueta_dif = "update_time"),
      list(clave = "identidad", interno = TRUE), list(clave = "reloj", interno = TRUE)
    )
  )
  creada <- "2026-01-01 10:00:00/"
  t0 <- "2026-01-01 10:00:05"
  t1 <- "2026-01-01 10:00:06"
  m <- function(cuenta, fecha, identidad = creada, reloj = t1) {
    list(inno_mod = cuenta, update_time = fecha, identidad = identidad, reloj = reloj)
  }
  casos <- list(
    # Con la fecha de un segundo anterior, manda la fecha: las estadisticas bajan el
    # contador y un `ROLLBACK` lo sube, sin que se confirme nada.
    list("igual", m("5", t0), m("5", t0)), list("igual", m("5", t0), m("0", t0)),
    list("igual", m("5", t0), m("7", t0)), list("cambio", m("5", t0), m("6", t1)),
    # Una escritura y despues las estadisticas: lo dice la fecha.
    list("cambio", m("5", t0), m("0", t1)), list("cambio", m("5", t0), m("5", t1)),
    # En el mismo segundo la fecha no alcanza.
    list("igual", m("5", t1), m("5", t1)), list("cambio", m("5", t1), m("6", t1)),
    list("sin_prueba", m("5", t1), m("0", t1)),
    # Sin fecha en las dos puntas, una baja no dice nada.
    list("igual", m("0", NA), m("0", NA)), list("cambio", m("0", NA), m("2", NA)),
    list("sin_prueba", m("5", NA), m("0", NA)), list("cambio", m("5", NA), m("0", t1)),
    # Una baja a mas de cero: el reinicio deja un cero, y despues se escribio. Vale
    # tambien para una tabla vaciada y vuelta a llenar.
    list("cambio", m("40", t1), m("1", t1)), list("cambio", m("40", NA), m("1", NA)),
    list("cambio", m("900", t1), m("96", t1, paste0(t1, "/"))),
    list("cambio", m("5", t0), m("2", NA)),
    # Pero no si la fecha dice que en el medio no se confirmo nada.
    list("igual", m("40", t0), m("2", t0)),
    # Reconstruida, o fuera de la memoria del motor.
    list("sin_prueba", m("5", t0), m("0", NA)),
    list("sin_prueba", m("0", NA), m("0", NA, "2026-01-01 10:00:06/")),
    # MyISAM y Aria: no hay contador, y la fecha es la del archivo.
    list("igual", m(NA, t0), m(NA, t0)), list("cambio", m(NA, t0), m(NA, t1)),
    list("sin_prueba", m(NA, t0), m(NA, t1, paste0(creada, t1))),
    list("sin_prueba", m(NA, t0, paste0(creada, t1)), m(NA, t1, paste0(creada, t1)))
  )
  for (i in seq_along(casos)) {
    r <- estado(mariadb, casos[[i]][[2L]], casos[[i]][[3L]])
    expect_identical(r$estado, casos[[i]][[1L]], info = paste("MariaDB", i))
    expect_identical(length(r$diferencias) > 0L, r$estado == "cambio", info = i)
    expect_identical(is.na(r$causa), r$estado != "sin_prueba", info = i)
  }
  escrituras <- list(mecanismo = "dm_db_index_operational_stats", campos = list(
    list(clave = "dml_ops", etiqueta_dif = "contador"),
    list(clave = "identidad", interno = TRUE),
    list(clave = "particiones", interno = TRUE)
  ))
  s <- function(cuenta, identidad = "7", particiones = "1") {
    list(dml_ops = cuenta, identidad = identidad, particiones = particiones)
  }
  expect_identical(estado(escrituras, s("5"), s("5"))$estado, "igual")
  sube <- estado(escrituras, s("5"), s("10"))
  expect_identical(sube$estado, "cambio")
  expect_true(sube$solo_escrituras)
  # Por el numero y no por el texto: "9" > "10".
  expect_identical(estado(escrituras, s("9"), s("10"))$estado, "cambio")
  # A cero no prueba nada; a mas de cero, que se escribio despues del reinicio. Salvo
  # en SQL Server con la tabla reconstruida, que cuenta las filas copiadas, o con
  # varias particiones, que se reinician por separado.
  expect_identical(estado(escrituras, s("10"), s("0"))$estado, "sin_prueba")
  baja <- estado(escrituras, s("10"), s("9"))
  expect_identical(baja$estado, "cambio")
  expect_true(baja$solo_escrituras)
  expect_identical(estado(escrituras, s("1200"), s("300", "8"))$estado, "sin_prueba")
  expect_identical(
    estado(escrituras, s("1200", "7", "3"), s("800", "7", "3"))$estado, "sin_prueba"
  )
  expect_identical(estado(escrituras, s("0"), s("500", "8"))$estado, "sin_prueba")
  xmin <- list(mecanismo = "xmin_mvcc", campos = list(
    list(clave = "xmin_max", etiqueta_dif = "xmin(max)")
  ))
  x <- function(valor) list(xmin_max = valor)
  expect_identical(estado(xmin, x("900"), x("2"))$estado, "sin_prueba")
  expect_identical(estado(xmin, x("2"), x("2"))$estado, "igual")
  expect_identical(estado(xmin, x("2"), x("901"))$estado, "cambio")
  expect_identical(estado(xmin, x("900"), x("880"))$estado, "cambio")
})

test_that("sin prueba en el contador deciden las filas, y el estado lo dice", {
  spec <- list(
    mecanismo = "performance_schema", etiqueta = "contador de escrituras",
    solo_contador_cierre = TRUE,
    campos = list(list(clave = "dml_write", etiqueta_dif = "contador"))
  )
  evaluar <- function(antes, despues, filas) .evaluar_estabilidad_dbi(
    "t", antes = list(
      n_filas = 300, controles = list(), contador_spec = spec,
      contador_antes = list(disponible = TRUE, valores = list(dml_write = antes))
    ), despues = list(
      ok = TRUE, solo_contador = TRUE, n_filas = filas, controles = list(),
      contador_despues = list(disponible = TRUE, valores = list(dml_write = despues))
    )
  )
  r <- evaluar("9", "9", NA_real_)
  expect_identical(r$estado, "sin_cambio_observado")
  r <- evaluar("9", "0", 300)
  expect_identical(r$estado, "sin_cambio_en_los_controles")
  expect_identical(r$cambio_detectado, NA)
  expect_identical(r$controles, "conteo de filas (COUNT(*))")
  expect_match(r$motivo, "de 9 a 0", fixed = TRUE)
  r <- evaluar("9", "0", 0)
  expect_identical(r$estado, "cambio_detectado")
  expect_identical(unname(r$diferencias), "n_filas: 300 -> 0")
  r <- evaluar("9", "9", 0)
  expect_identical(r$estado, "cambio_detectado")
  r <- evaluar("9", "0", NA_real_)
  expect_identical(r$estado, "no_verificada")
  expect_match(r$motivo, "de 9 a 0", fixed = TRUE)
  r <- evaluar("9", "10", NA_real_)
  expect_identical(r$estado, "cambio_detectado")
  expect_match(r$motivo, "ROLLBACK", fixed = TRUE)
})

test_that("dos partes con otro contador de MariaDB no prueban los mismos datos, ni otros", {
  parte <- function(instantanea, n = 60) {
    x <- data.frame(id_medicion = "m")
    attr(x, "lecturas") <- .lectura("m", "t", n, instantanea, "contador_del_motor", "l", "t")
    x
  }
  fecha <- "innodb_update_time:update_time=2026-01-01 10:00:05;n=60"
  cuenta <- "innodb_modified_counter:inno_mod=3;update_time=2026-01-01 10:00:05;n=60"
  juntar <- function(...) .validar_instantaneas_consolidacion(list(...))
  expect_null(juntar(a = parte(fecha), b = parte(fecha)))
  expect_error(juntar(a = parte(cuenta), b = parte(fecha)), "no hay c.mo probar")
  otra <- sub("10:00:05", "10:00:09", fecha, fixed = TRUE)
  expect_error(juntar(a = parte(fecha), b = parte(otra)), "otra instant")
})

# Lo que publica `perfilar_dbi()` si `evento` pasa justo antes del cierre, y lo que
# mide `medir_dbi()` si pasa entre sus dos lecturas del contador.
.cdm_con <- function(motor, probar, opciones = "", clave = TRUE) {
  .mlo_con_tablas(motor, "lupa_cdm", function(con) {
    otra <- .mlo_conectar(motor)
    on.exit(.mlo_desconectar(otra), add = TRUE)
    hacer <- function(sql) {
      if (is.function(sql)) return(sql(otra))
      sql <- gsub("{t}", "lupa_cdm", sql, fixed = TRUE)
      .mlo_callar(if (grepl("^(ANALYZE|CHECK|REPAIR) TABLE", sql)) {
        DBI::dbGetQuery(otra, sql)
      } else if (motor == "mssql") {
        DBI::dbExecute(otra, sql, immediate = TRUE)
      } else DBI::dbExecute(otra, sql))
    }
    .mlo_callar(DBI::dbExecute(con, paste0(
      "CREATE TABLE lupa_cdm (id INT NOT NULL", if (clave) " PRIMARY KEY",
      ", x INT, t VARCHAR(20)) ", opciones
    )))
    filas <- paste0("(", 1:80, ", ", 1:80 %% 7, ", 'a", 1:80, "')", collapse = ", ")
    hacer(paste("INSERT INTO {t} VALUES", filas))
    cerrar <- .consultar_cierre_estabilidad_dbi
    estado <- function(evento, ...) {
      testthat::local_mocked_bindings(
        .consultar_cierre_estabilidad_dbi = function(...) {
          evento()
          cerrar(...)
        }, .package = "lupa"
      )
      r <- .mlo_callar(perfilar_dbi(con, "lupa_cdm", fecha = "2026-01-15", ...))
      c(r$resumen_tabla$meta$estabilidad, list(
        conciliacion = r$resumen_tabla$meta$consultas$conciliacion$estado,
        duplicados = r$resumen_tabla$meta$duplicados_exactos$estado
      ))
    }
    leer <- .leer_contador_aparte_medicion_dbi
    cuentas <- function(evento) {
      lecturas <- 0L
      testthat::local_mocked_bindings(
        .leer_contador_aparte_medicion_dbi = function(...) {
          lecturas <<- lecturas + 1L
          if (lecturas == 2L) evento()
          leer(...)
        }, .package = "lupa"
      )
      r <- .mlo_callar(medir_dbi(modelo(instanciar(especializar(
        metricas_nucleo()$NoNulo, "NN"
      ), "lupa_cdm", "x")), con, fecha = "2026-01-15"))
      list(estado = r$estado_cuentas, contador = attr(r, "ejecucion_dbi")$contador_motor)
    }
    probar(hacer, estado, cuentas)
  })
}

.cdm_escrituras <- c(
  "UPDATE {t} SET x = x + 1 WHERE id = 5", "INSERT INTO {t} VALUES (900, 1, 'z')",
  "DELETE FROM {t} WHERE id = 900", "TRUNCATE TABLE {t}"
)

# `no_dicen`: lo que no toca los datos, con el estado que le corresponde.
.cdm_probar <- function(motor, no_dicen, medir = TRUE, preparar = NULL, ...) {
  .cdm_con(motor, function(hacer, estado, cuentas) {
    if (!is.null(preparar)) hacer(preparar)
    if (motor == "mariadb") Sys.sleep(1.2)
    expect_identical(estado(function() NULL)$estado, "sin_cambio_observado")
    for (sql in names(no_dicen)) {
      r <- estado(function() hacer(sql))
      info <- paste(motor, sql)
      expect_identical(r$estado, no_dicen[[sql]], info = info)
      expect_false(isTRUE(r$cambio_detectado), info = info)
      expect_identical(r$conciliacion, "conciliado", info = info)
      if (!medir) next
      r <- cuentas(function() hacer(sql))
      expect_identical(r$estado, "cierran", info = info)
      if (no_dicen[[sql]] != "sin_cambio_observado") {
        expect_true(isTRUE(r$contador$leido) || nzchar(r$contador$motivo), info = info)
      }
    }
    if (medir) {
      r <- cuentas(function() hacer(.cdm_escrituras[[1L]]))
      expect_identical(r$estado, "no_cierran", info = motor)
    }
    for (sql in .cdm_escrituras) {
      r <- estado(function() hacer(sql))
      info <- paste(motor, sql)
      expect_identical(r$estado, "cambio_detectado", info = info)
      expect_true(r$cambio_detectado, info = info)
      expect_identical(r$conciliacion, "conciliado", info = info)
    }
  }, ...)
}

test_that("MariaDB: las estadisticas no son un cambio y una escritura si", {
  .cdm_probar("mariadb", list(
    "ANALYZE TABLE {t}" = "sin_cambio_observado",
    "ALTER TABLE {t} FORCE" = "sin_cambio_en_los_controles"
  ))
})

test_that("MariaDB: cargar, recalcular las estadisticas y perfilar conserva los duplicados", {
  .cdm_con("mariadb", function(hacer, estado, cuentas) {
    # En el mismo segundo de la carga el contador no alcanza para decir que no cambio.
    r <- estado(function() hacer("ANALYZE TABLE {t}"), cadenas_ausencia = "a3")
    expect_false(isTRUE(r$cambio_detectado))
    expect_identical(r$duplicados, "calculado")
    # Una escritura que se deshizo, pasado ese segundo, tampoco es un cambio.
    Sys.sleep(1.2)
    r <- estado(function() hacer(function(otra) {
      DBI::dbBegin(otra)
      DBI::dbExecute(otra, "UPDATE lupa_cdm SET x = x + 1 WHERE id = 5")
      DBI::dbRollback(otra)
    }))
    expect_identical(r$estado, "sin_cambio_observado")
  })
})

test_that("un contador reiniciado que volvio a subir es una escritura", {
  reinicio <- c(mariadb = "ANALYZE TABLE {t}",
                mysql = "ALTER TABLE {t} ENGINE=InnoDB, ALGORITHM=COPY")
  for (motor in names(reinicio)) .cdm_con(motor, function(hacer, estado, cuentas) {
    una <- "UPDATE {t} SET x = x + 1 WHERE id = 5"
    # Todo en un segundo, que es cuando la fecha de MariaDB no alcanza.
    al_empezar <- function() {
      Sys.sleep(1.05 - as.numeric(Sys.time()) %% 1)
      hacer("UPDATE {t} SET x = x + 1")
    }
    al_empezar()
    r <- estado(function() for (sql in c(reinicio[[motor]], una)) hacer(sql),
                bloque_muestra = "solo_agregados")
    expect_identical(r$estado, "cambio_detectado", info = motor)
    expect_identical(r$conciliacion, "conciliado", info = motor)
    al_empezar()
    r <- cuentas(function() for (sql in c(reinicio[[motor]], una)) hacer(sql))
    expect_identical(r$estado, "no_cierran", info = motor)
    al_empezar()
    r <- estado(function() {
      hacer("TRUNCATE TABLE {t}")
      hacer(paste("INSERT INTO {t} VALUES", paste0("(", 1:80, ", 9, 'b')", collapse = ", ")))
      # La carga puede dejar el de MariaDB en cero: recalcula al pasar el 10 %.
      hacer(una)
    }, bloque_muestra = "solo_agregados")
    expect_identical(r$estado, "cambio_detectado", info = motor)
  })
})

test_that("SQL Server: las filas que copia una reconstruccion no son escrituras", {
  # Sin indice agrupado el contador baja de 320 a 80, que son las filas copiadas.
  .cdm_con("mssql", function(hacer, estado, cuentas) {
    for (i in 1:3) hacer("UPDATE {t} SET x = x + 1")
    r <- estado(function() hacer("ALTER TABLE {t} REBUILD"))
    expect_identical(r$estado, "sin_cambio_en_los_controles")
  }, clave = FALSE)
})

test_that("MariaDB: el mantenimiento de una tabla MyISAM o Aria no es un cambio", {
  for (tabla in c("MyISAM", "Aria")) {
    .cdm_con("mariadb", function(hacer, estado, cuentas) {
      for (sql in c("CHECK TABLE {t}", "REPAIR TABLE {t}", "ALTER TABLE {t} FORCE")) {
        Sys.sleep(1.1)
        r <- estado(function() hacer(sql))
        expect_identical(r$estado, "sin_cambio_en_los_controles", info = paste(tabla, sql))
      }
      Sys.sleep(1.1)
      r <- estado(function() hacer("TRUNCATE TABLE {t}"))
      expect_identical(r$estado, "cambio_detectado", info = tabla)
    }, opciones = paste0("ENGINE=", tabla))
  }
})

test_that("MySQL: un contador reiniciado no es un cambio y vaciar la tabla si", {
  .cdm_probar("mysql", list(
    "ANALYZE TABLE {t}" = "sin_cambio_observado",
    "ALTER TABLE {t} ENGINE=InnoDB, ALGORITHM=COPY" = "sin_cambio_en_los_controles"
  ))
})

test_that("SQL Server: reconstruir la tabla no es un cambio y vaciarla si", {
  for (clave in c(TRUE, FALSE)) .cdm_probar("mssql", clave = clave,
    preparar = "CREATE INDEX lupa_cdm_i ON {t} (x)", no_dicen = list(
    "UPDATE STATISTICS {t}" = "sin_cambio_observado",
    "ALTER INDEX lupa_cdm_i ON {t} REBUILD" = "sin_cambio_observado",
    "ALTER TABLE {t} REBUILD" = "sin_cambio_en_los_controles"
  ))
})

test_that("si el contador alcanza, el cierre no lee la tabla", {
  # Las lecturas que el motor registra de la tabla, antes del cierre y despues.
  lecturas <- list(
    mysql = paste(
      "SELECT COUNT_READ AS n FROM performance_schema.table_io_waits_summary_by_table",
      "WHERE OBJECT_SCHEMA = DATABASE() AND OBJECT_NAME = 'lupa_cdm'"
    ),
    mssql = paste(
      "SELECT SUM(range_scan_count + singleton_lookup_count) AS n FROM",
      "sys.dm_db_index_operational_stats(DB_ID(), OBJECT_ID('lupa_cdm'), NULL, NULL)"
    )
  )
  for (motor in names(lecturas)) .cdm_con(motor, function(hacer, estado, cuentas) {
    leer <- function() hacer(function(otra) {
      as.numeric(.mlo_callar(DBI::dbGetQuery(otra, lecturas[[motor]]))$n)
    })
    antes <- NA_real_
    r <- estado(function() antes <<- leer(), bloque_muestra = "solo_agregados")
    despues <- leer()
    expect_identical(r$estado, "sin_cambio_observado", info = motor)
    expect_gt(antes, 0)
    # MySQL lee una fila para saber si la tabla quedo vacia.
    expect_lte(despues - antes, if (motor == "mysql") 1 else 0)
  })
})

test_that("PostgreSQL: el mantenimiento no es un cambio, tampoco en la 9.3", {
  .cdm_probar("pg", list(
    "VACUUM FREEZE {t}" = "sin_cambio_observado",
    "VACUUM FULL {t}" = "sin_cambio_observado", "ANALYZE {t}" = "sin_cambio_observado"
  ), medir = FALSE)
  .cdm_probar("pg93", list(
    "ANALYZE {t}" = "sin_cambio_observado",
    "VACUUM FREEZE {t}" = "sin_cambio_en_los_controles"
  ), medir = FALSE)
})
