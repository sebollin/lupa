# Pesada para CRAN: corre en la suite completa, en el CI y en R-hub, que usan
# NOT_CRAN=true.
testthat::skip_on_cran()

# RSQLite guarda un `POSIXct` como los segundos desde 1970: diez cifras, que es la
# forma de un documento. Una columna de horas salia `dato_personal_posible`. Lo
# que no puede pasar es lo contrario: un telefono o una cedula sin su senal.
.fhs_inicio <- as.numeric(as.POSIXct("2024-12-27", tz = "UTC"))
.fhs_tipo <- function(x, nombre = "valor") {
  datos <- stats::setNames(data.frame(x, stringsAsFactors = FALSE), nombre)
  suppressWarnings(perfilar(datos))$columnas$tipo_dato_personal
}

test_that("una serie de instantes en segundos no es un documento ni un telefono", {
  series <- list(
    horas = .fhs_inicio + 3600 * (0:59), minutos = .fhs_inicio + 60 * (0:59),
    dias = .fhs_inicio + 86400 * (0:59), desordenada = .fhs_inicio + 60 * c(7, 3, 90, 1, 44, 12, 61, 25, 38),
    con_segundos_fijos = .fhs_inicio + 7 + 60 * (0:59),
    antes_de_2001 = 9e8 + 3600 * (0:59), texto = as.character(.fhs_inicio + 3600 * (0:59)),
    con_centinela = c(.fhs_inicio + 3600 * (0:59), -999, 0, NA)
  )
  for (caso in names(series)) expect_true(is.na(.fhs_tipo(series[[caso]])), info = caso)
})

test_that("en SQLite la fecha-hora no sale como dato personal", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))
  DBI::dbWriteTable(con, "t", data.frame(
    id = 1:60, hora = as.POSIXct(.fhs_inicio, origin = "1970-01-01", tz = "UTC") + 3600 * (0:59)
  ))
  perfil <- suppressWarnings(perfilar_dbi(con, "t"))$perfil_muestra
  expect_false("dato_personal_posible" %in%
                 perfil$hallazgos$tipo_hallazgo[perfil$hallazgos$columna == "hora"])
})

test_that("telefonos y documentos conservan su senal, tambien los que caen en fechas", {
  set.seed(20261216)
  for (vuelta in 1:25) {
    reales <- list(
      # 11 y ocho cifras: como segundos, de 2004 a 2008.
      celular = 1100000000 + sample.int(99999999, 30),
      # Diez cifras que empiezan en 17: como segundos, de 2023 a 2027.
      cedula_diez = 1700000000 + sample.int(99999999, 30),
      cedula_ocho = sample(10000000:60000000, 30), nueve = 600000000 + sample.int(99999999, 30),
      pocos = 1700000000 + sample.int(99999999, 5), texto = as.character(1700000000 + sample.int(99999999, 30))
    )
    for (caso in names(reales)) {
      expect_identical(.fhs_tipo(reales[[caso]]), "documento_identidad", info = paste(caso, vuelta))
    }
  }
  bloques <- list(corridos = 1145550100 + 0:59, de_a_cien = 1140000000 + 100 * (0:59),
                  de_a_mil = 1140000000 + 1000 * (0:59), dos_centrales = c(1145550100 + 0:29, 1720000000 + 0:29))
  for (caso in names(bloques)) {
    expect_identical(.fhs_tipo(bloques[[caso]]), "documento_identidad", info = caso)
  }
})

test_that("los telefonos de una central, terminados en ceros, conservan su senal", {
  # Los cinco son multiplos de 300: el mismo resto por minuto, sin ser instantes.
  expect_identical(.fhs_tipo(1140000000 + 300 * c(1, 5, 14, 33, 71)), "documento_identidad")
  expect_identical(.fhs_tipo(1140000000 + 60 * c(1, 8, 23, 47, 90, 131)), "documento_identidad")
  set.seed(20261216)
  for (redondo in c(10, 100, 1000)) for (n in c(5, 8, 20)) for (vuelta in 1:400) {
    x <- 1100000000 + redondo * unique(floor(stats::runif(n + 3L) * (99999999 %/% redondo)))[seq_len(n)]
    expect_false(.es_serie_de_instantes(as.character(x)), info = paste(redondo, n, vuelta))
  }
})

test_that("el nombre de la columna decide antes que la serie", {
  horas <- .fhs_inicio + 3600 * (0:59)
  expect_identical(.fhs_tipo(horas, "telefono"), "telefono")
  expect_identical(.fhs_tipo(horas, "documento_identidad"), "documento_identidad")
})

test_that("con pocos instantes distintos, o con segundos cualesquiera, la senal queda", {
  expect_true(is.na(.fhs_tipo(rep(.fhs_inicio + 3600 * c(0, 1, 2, 4, 9), 10))))
  expect_true(is.na(.fhs_tipo(rep(.fhs_inicio + 60 * 0:8, 10))))
  expect_identical(.fhs_tipo(rep(.fhs_inicio + 60 * 0:7, 10)), "documento_identidad")
  expect_identical(.fhs_tipo(rep(.fhs_inicio + 3600 * (0:3), 10)), "documento_identidad")
  expect_identical(.fhs_tipo(.fhs_inicio + 3600 * (0:59) + rep(0:1, 30)), "documento_identidad")
})
