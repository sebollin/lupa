# Una fecha sin mes o sin dia (`2024-00-00`, `2024-05-00`), que el `sql_mode` por
# omision de MariaDB admite: RMariaDB la lee como el ultimo dia del mes anterior,
# una fecha que la tabla no guarda, y esa fecha entraba en el minimo, el maximo,
# la moda, el ultimo dato, los periodos y las relaciones. La propiedad: lo que se
# publica es lo que `perfilar()` da sobre la columna escrita.
testthat::skip_on_cran()

.lim_fecha <- as.POSIXct("2026-01-15", tz = "UTC")
.lim_fechas <- format(as.Date("2015-01-01") + (1:96) * 37)
.lim_casos <- list(
  una = c("2024-05-00", .lim_fechas),
  ultima = c("2026-01-00", .lim_fechas),
  con_cero = c("2024-05-00", "2024-00-00", rep("0000-00-00", 3L), .lim_fechas),
  muchas = c(rep("2024-05-00", 30L), .lim_fechas[1:66])
)

.lim_crear <- function(con, tabla, tipo, x) {
  .mlo_borrar(con, tabla)
  DBI::dbExecute(con, paste0(
    "CREATE TABLE ", tabla, " (id INT PRIMARY KEY, ini ", tipo, ", x ", tipo, ")"
  ))
  hora <- if (tipo == "DATE") "" else " 10:20:30"
  celdas <- paste0(x, ifelse(x == "0000-00-00", sub("10:20:30", "00:00:00", hora), hora))
  ini <- paste0("2014-01-01", hora)
  DBI::dbExecute(con, paste0(
    "INSERT INTO ", tabla, " VALUES ",
    paste0("(", seq_along(x), ", '", ini, "', '", celdas, "')", collapse = ", ")
  ))
  data.frame(id = seq_along(x), ini = ini, x = celdas, stringsAsFactors = FALSE)
}

.lim_fila <- function(d) d[d$columna == "x", , drop = FALSE]

test_that("el perfil de una columna con fechas incompletas es el de su texto", {
  .mlo_con_tablas("mariadb", "lupa_lim", function(con) {
    for (tipo in c("DATE", "DATETIME")) for (caso in names(.lim_casos)) {
      datos <- .lim_crear(con, "lupa_lim", tipo, .lim_casos[[caso]])
      esperada <- .lim_fila(.mlo_callar(perfilar(
        datos, fecha = .lim_fecha, resumen_fechas = TRUE
      ))$columnas)
      # Con pocas, la columna se sigue leyendo como fechas, con su resumen.
      expect_identical(grepl("^fecha", esperada$tipo_inferido), caso != "muchas")
      for (via in list(list(), list(bloque_filas = 7L),
                       list(universo = "muestra_motor", muestra_motor = 1000))) {
        etiqueta <- paste(tipo, caso, names(via)[1L])
        r <- .mlo_callar(do.call(perfilar_dbi, c(
          list(con, "lupa_lim", fecha = .lim_fecha, resumen_fechas = TRUE), via
        )))
        fila <- .lim_fila(r$perfil_muestra$columnas)
        for (campo in c("tipo_inferido", "n_distintos", "moda", "frecuencia_moda",
                        "minimo_fecha", "maximo_fecha", "media_fecha", "mediana_fecha",
                        "desvio", "n_fechas_resumidas", "n_fechas_futuras",
                        "n_faltantes_disfrazados", "ultimo_dato_fecha")) {
          expect_equal(fila[[campo]], esperada[[campo]], label = paste(etiqueta, campo))
        }
        resumen <- .lim_fila(r$resumen_tabla$columnas)
        if (!is.na(esperada$moda)) {
          expect_identical(sub(" UTC$", "", resumen$moda), esperada$moda, label = etiqueta)
        }
        # El ultimo dato del resumen no es la fecha que el controlador invento.
        if (caso != "muchas" && !is.na(resumen$ultimo_dato_fecha %||% NA)) {
          expect_identical(resumen$ultimo_dato_fecha, esperada$ultimo_dato_fecha,
                           label = etiqueta)
        }
        expect_true(r$resumen_tabla$meta$corroboracion_bloques$divergencias %in% c(0, NA),
                    label = etiqueta)
        cobertura <- r$resumen_tabla$cobertura
        expect_true(any(grepl("sin mes o sin d", cobertura$motivo, fixed = TRUE) &
                          grepl("`x`", cobertura$motivo, fixed = TRUE)), label = etiqueta)
      }
    }
  })
})

test_that("un periodo con fechas cero o incompletas queda sin cifras, con cuantas filas son", {
  .mlo_con_tablas("mariadb", "lupa_lim", function(con) {
    for (tipo in c("DATE", "DATETIME")) for (caso in c("una", "con_cero")) {
      .lim_crear(con, "lupa_lim", tipo, .lim_casos[[caso]])
      for (estrategia in c("no_medible", "bloques")) {
        r <- .mlo_callar(perfilar_dbi(
          con, "lupa_lim", fecha = .lim_fecha, resumen_fechas = TRUE,
          periodos = c(inicio = "ini", fin = "x"), estrategia_no_sql = estrategia
        ))
        p <- r$resumen_tabla$meta$periodos
        etiqueta <- paste(tipo, caso, estrategia)
        expect_identical(p$estado, "no_disponible", label = etiqueta)
        expect_true(is.na(p$n_cerrados_validos), label = etiqueta)
        expect_match(p$motivo, if (caso == "una") " 1 fila " else " 5 filas ",
                     fixed = TRUE, label = etiqueta)
      }
    }
    .lim_crear(con, "lupa_lim", "DATE", .lim_fechas)
    r <- .mlo_callar(perfilar_dbi(con, "lupa_lim", fecha = .lim_fecha,
                                  periodos = c(inicio = "ini", fin = "x")))
    expect_equal(r$resumen_tabla$meta$periodos$n_cerrados_validos, 96)
    expect_identical(r$perfil_muestra$columnas$tipo_declarado[[3L]], "fecha")
  })
})

test_that("medir_dbi() por bloques y las relaciones no usan la fecha inventada", {
  tablas <- c("lupa_lim", "lupa_lim2")
  .mlo_con_tablas("mariadb", tablas, function(con) {
    nucleo <- metricas_nucleo()
    m <- modelo(instanciar(especializar(
      nucleo$GradoOportunidadAtributoPorFecha, "grado",
      fecha_solicitud = as.Date("2014-01-01"), fecha_fin_utilidad = as.Date("2026-01-01")
    ), "lupa_lim", "x"))
    for (tipo in c("DATE", "DATETIME")) {
      .lim_crear(con, "lupa_lim", tipo, c("2024-05-00", "2024-00-00", "2022-02-02"))
      .lim_crear(con, "lupa_lim2", tipo, c("2024-04-30", "2023-11-30", "2022-02-02"))
      medido <- .mlo_callar(medir_dbi(m, con, fecha = .lim_fecha,
                                      estrategia_no_sql = "bloques"))
      expect_equal(nrow(medido), 0L, label = tipo)
      for (muestra in c(1000, Inf)) {
        z <- .mlo_callar(relaciones_coleccion(
          coleccion(con, data.frame(esquema = NA, tabla = tablas, tipo = "tabla")),
          pares = data.frame(tabla_1 = tablas[[1L]], tabla_2 = tablas[[2L]]),
          umbral_cobertura = 0, muestra = muestra
        ))$relaciones
        z <- z[z$columna_tabla1 == "x" & z$columna_tabla2 == "x", , drop = FALSE]
        expect_lte(max(z$n_valores_comunes, 0), 1, label = paste(tipo, muestra))
      }
    }
  })
})

test_that("una fecha cero no hace divergir la moda de un DATETIME", {
  .mlo_con_tablas("mariadb", "lupa_lim", function(con) {
    for (especial in c("0000-00-00", "2024-05-00")) {
      .lim_crear(con, "lupa_lim", "DATETIME",
                 c(especial, rep("2020-02-03", 3L), .lim_fechas[1:20]))
      r <- .mlo_callar(perfilar_dbi(con, "lupa_lim", fecha = .lim_fecha))
      expect_identical(.lim_fila(r$resumen_tabla$columnas)$moda, "2020-02-03 10:20:30 UTC")
      expect_identical(.lim_fila(r$perfil_muestra$columnas)$moda, "2020-02-03 10:20:30")
      expect_equal(r$resumen_tabla$meta$corroboracion_bloques$divergencias, 0,
                   label = especial)
    }
  })
})
