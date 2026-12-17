# Ningun tipo de DuckDB hace abortar `perfilar_dbi()` ni `medir_dbi()`: lo que
# no se sabe medir se declara con su motivo. Una tabla hecha solo de una
# columna que el controlador de R no lee -un arreglo de largo fijo, `UNION`,
# `BIT`, `VARINT`- abortaba `perfilar_dbi()` con "No se pudo leer el esquema",
# aunque la misma columna junto a una entera se declaraba; y `medir_dbi()`
# daba por no disponible la tabla entera, tambien las metricas de sus otras
# columnas. La moda publicada, si la hay, es la de un valor que se repite.
testthat::skip_on_cran()

.tds_tipos <- list(
  lista_int = list("INTEGER[]", c("[1,2]", "[1,2]", "[3]")),
  lista_txt = list("VARCHAR[]", c("['a','b']", "['a','b']", "['c']")),
  lista_anidada = list("INTEGER[][]", c("[[1],[2]]", "[[1],[2]]", "[[3]]")),
  arreglo_fijo = list("INTEGER[2]", c("[1,2]", "[1,2]", "[3,4]")),
  struct = list("STRUCT(a INTEGER, b VARCHAR)",
                c("{'a':1,'b':'uno'}", "{'a':1,'b':'uno'}", "{'a':2,'b':'dos'}")),
  struct_lista = list("STRUCT(a INTEGER[])",
                      c("{'a':[5]}", "{'a':[5]}", "{'a':[6,7]}")),
  map = list("MAP(VARCHAR, INTEGER)",
             c("MAP {'k': 1}", "MAP {'k': 1}", "MAP {'j': 2}")),
  union = list("UNION(num INTEGER, str VARCHAR)",
               c("union_value(num := 7)", "union_value(num := 7)",
                 "union_value(str := 'x')")),
  json = list("JSON", c("'{\"a\":1}'", "'{\"a\":1}'", "'[2]'")),
  enum = list("ENUM_T", c("'b'", "'b'", "'a'")),
  bit = list("BIT", c("'0101'", "'0101'", "'1'")),
  interval = list("INTERVAL", c("INTERVAL 1 DAY", "INTERVAL 1 DAY", "INTERVAL 2 MONTH")),
  interval_mes = list("INTERVAL", c("INTERVAL 1 MONTH", "INTERVAL 1 MONTH", "INTERVAL 3 DAY")),
  uuid = list("UUID", c("'a0eebc99-9c0b-4ef8-bb6d-6bb9bd380a11'",
                        "'a0eebc99-9c0b-4ef8-bb6d-6bb9bd380a11'",
                        "'00000000-0000-0000-0000-000000000001'")),
  hugeint = list("HUGEINT", c("170141183460469231731687303715884105727",
                              "170141183460469231731687303715884105727", "-3")),
  hugeint_chico = list("HUGEINT", c("12", "12", "-3")),
  uhugeint = list("UHUGEINT", c("340282366920938463463374607431768211455",
                                "340282366920938463463374607431768211455", "4")),
  ubigint = list("UBIGINT", c("18446744073709551615", "18446744073709551615", "5")),
  bigint_ancho = list("BIGINT", c("9007199254740993", "9007199254740993",
                                  "9007199254740992")),
  decimal_grande = list("DECIMAL(38,10)",
                        c("1234567890123456789012345678.0123456789",
                          "1234567890123456789012345678.0123456789", "1.5")),
  decimal_18 = list("DECIMAL(18,3)",
                    c("123456789012345.125", "123456789012345.125", "0.001")),
  time = list("TIME", c("'10:00:00'", "'10:00:00'", "'11:30:00'")),
  timetz = list("TIMETZ", c("'10:00:00+02'", "'10:00:00+02'", "'11:30:00+00'")),
  timestamp_ns = list("TIMESTAMP_NS", c("'2020-01-01 00:00:01'",
                                        "'2020-01-01 00:00:01'",
                                        "'2020-01-01 00:00:02'")),
  timestamptz = list("TIMESTAMPTZ", c("'2020-01-01 10:00:00+00'",
                                      "'2020-01-01 10:00:00+00'",
                                      "'2021-01-01 10:00:00+00'")),
  varint = list("VARINT", c("123456789012345678901234567890",
                            "123456789012345678901234567890", "1")),
  blob = list("BLOB", c("'AB'::BLOB", "'AB'::BLOB", "'C'::BLOB")),
  float = list("FLOAT", c("0.1", "0.1", "0.2")),
  double = list("DOUBLE", c("0.30000000000000004", "0.30000000000000004", "0.3")),
  booleano = list("BOOLEAN", c("true", "true", "false"))
)

.tds_tabla <- function(tipo, valores, con_id) {
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  creada <- tryCatch({
    if (identical(tipo, "ENUM_T")) {
      DBI::dbExecute(con, "CREATE TYPE enum_t AS ENUM ('a', 'b', 'c')")
      tipo <- "enum_t"
    }
    DBI::dbExecute(con, paste0(
      "CREATE TABLE t (", if (con_id) "id INTEGER, " else "", "x ", tipo, ")"
    ))
    for (k in seq_along(valores)) {
      DBI::dbExecute(con, paste0(
        "INSERT INTO t VALUES (", if (con_id) paste0(k, ", ") else "",
        valores[[k]], ")"
      ))
    }
    DBI::dbExecute(con, paste0(
      "INSERT INTO t VALUES (", if (con_id) "4, " else "", "NULL)"
    ))
    TRUE
  }, error = function(e) FALSE)
  list(con = con, creada = creada)
}

test_that("ningun tipo de DuckDB hace abortar perfilar_dbi() ni medir_dbi()", {
  .saltar_con_duckdb_viejo()
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  nucleo <- metricas_nucleo()
  creadas <- 0L
  for (nombre in names(.tds_tipos)) {
    for (con_id in c(FALSE, TRUE)) {
      tabla <- .tds_tabla(.tds_tipos[[nombre]][[1L]], .tds_tipos[[nombre]][[2L]],
                          con_id)
      con <- tabla$con
      info <- paste(nombre, if (con_id) "con id" else "sola")
      # JSON necesita una extension que puede no estar instalada.
      if (!tabla$creada) {
        DBI::dbDisconnect(con, shutdown = TRUE)
        next
      }
      creadas <- creadas + 1L
      perfil <- tryCatch(suppressWarnings(suppressMessages(perfilar_dbi(
        con, "t", fecha = "2026-01-15", avisar_costo_distintos = FALSE,
        avisar_costo_moda = FALSE, avisar_costo_mediana = FALSE
      ))), error = function(e) e)
      expect_false(inherits(perfil, "error"), info = info)
      if (!inherits(perfil, "error")) {
        columnas <- perfil$resumen_tabla$columnas
        expect_true("x" %in% columnas$columna, info = info)
        fila <- columnas[columnas$columna == "x", , drop = FALSE]
        expect_equal(as.numeric(fila$n), 4, info = info)
        cobertura <- perfil$resumen_tabla$cobertura
        declarada <- any(cobertura$elemento %in% c("x", "x::moda") &
                           cobertura$estado == "no_disponible")
        # O se mide y la moda es el valor que se repite dos veces, o no se
        # publica y la cobertura dice por que.
        if (!is.na(fila$moda)) {
          expect_equal(as.numeric(fila$frecuencia_moda), 2, info = info)
        } else {
          expect_true(declarada, info = info)
        }
        if (con_id) {
          expect_equal(
            as.numeric(columnas$n_validos[columnas$columna == "id"]), 4,
            info = info
          )
        }
      }
      instancias <- list(instanciar(especializar(nucleo$NoNulo, "NN_x"), "t", "x"))
      if (con_id) {
        instancias <- c(instancias, list(
          instanciar(especializar(nucleo$NoNulo, "NN_id"), "t", "id")
        ))
      }
      medida <- tryCatch(suppressWarnings(medir_dbi(
        do.call(modelo, instancias), con, id_medicion = "m",
        fecha = "2026-01-15"
      )), error = function(e) e)
      expect_false(inherits(medida, "error"), info = info)
      if (!inherits(medida, "error")) {
        no_medidas <- attr(medida, "cobertura_metricas")
        no_medidas <- if (is.data.frame(no_medidas)) no_medidas else
          data.frame(metrica_instanciada = character(), motivo = character())
        # La metrica sobre `x` se mide o se declara, y nunca dice que la tabla
        # no esta.
        expect_true(
          "NN_x@t.x" %in% c(medida$metrica_instanciada,
                            no_medidas$metrica_instanciada),
          info = info
        )
        expect_false(any(grepl("no est\u00e1 disponible", no_medidas$motivo,
                               fixed = TRUE)), info = info)
        # La columna entera de al lado se mide siempre.
        if (con_id) {
          expect_true("NN_id@t.id" %in% medida$metrica_instanciada, info = info)
        }
      }
      DBI::dbDisconnect(con, shutdown = TRUE)
    }
  }
  expect_gt(creadas, 50L)
})
