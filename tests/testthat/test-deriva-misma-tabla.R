# La misma tabla perfilada con dos ausencias declaradas al azar: nada de lo que
# cambie entre los dos perfiles es de los datos, asi que ningun cambio se puede
# afirmar. Las tablas tienen columnas cuya ausencia explica otra, reglas de
# aplicabilidad que leen la columna declarada y valores declarados donde la regla
# no aplica.

.mt_tabla <- function(n) {
  k <- n %/% 12L
  d <- data.frame(
    id = seq_len(n),
    est = sample(rep(c("baja", "activo", "s/n"), c(k, n - 2L * k, k))),
    g = sample(c("a", "b", "c"), n, TRUE)
  )
  d$a <- ifelse(d$est == "baja", NA, sample(c("c1", "c2"), n, TRUE, prob = c(1, 3)))
  d$b <- round(stats::runif(n, 1, 50), 1)
  d$b[(d$a %in% "c1" & stats::runif(n) < 0.9) | stats::runif(n) < 0.05] <- NA
  d$v <- sample(10:60, n, TRUE)
  d$v[sample(n, k)] <- -7
  # En la mitad de las tablas, el centinela queda solo donde la regla no aplica.
  if (stats::runif(1) < 0.5) d$v[d$g == "a" & d$v == -7] <- 11
  d$w <- d$est
  d[, c("id", sample(setdiff(names(d), "id")))]
}

.mt_declaraciones <- list(
  list(), list(cadenas_ausencia = "baja"), list(cadenas_ausencia = c("baja", "s/n")),
  list(sentinelas_numericos = -7), list(cadenas_ausencia = list(est = "baja")),
  list(cadenas_ausencia = list(w = "s/n"), sentinelas_numericos = list(v = -7))
)

.mt_reglas <- list(
  NULL, list(v = ~ g == "a"), list(v = ~ g == "a", est = ~ g != "b"),
  list(b = ~ est != "baja"), list(v = ~ !is.na(a), w = ~ g == "c")
)

test_that("sobre la misma tabla, otra ausencia declarada no afirma ningun cambio", {
  skip_on_cran()
  perfil <- function(d, regla, declaracion, fecha) {
    suppressWarnings(suppressMessages(do.call(perfilar, c(
      list(d, fecha = as.POSIXct(fecha, tz = "UTC"), nombre = "t",
           analizar_dependencias = FALSE, casi_duplicados_vocabulario = FALSE,
           aplicabilidad = regla), declaracion
    ))))
  }
  set.seed(1216)
  con_diferencias <- 0L
  for (caso in 1:12) {
    d <- .mt_tabla(260L)
    regla <- .mt_reglas[[1L + caso %% length(.mt_reglas)]]
    cuales <- sample(length(.mt_declaraciones), 2L)
    r <- as.data.frame(suppressWarnings(suppressMessages(comparar_perfiles(
      perfil(d, regla, .mt_declaraciones[[cuales[[1L]]]], "2026-01-01"),
      perfil(d, regla, .mt_declaraciones[[cuales[[2L]]]], "2026-02-01")
    ))))
    r <- r[!startsWith(r$aspecto, "configuracion"), , drop = FALSE]
    con_diferencias <- con_diferencias + (nrow(r) > 0L)
    afirmadas <- r[!r$cambio %in% c("no_comparable", "no_evaluado"), , drop = FALSE]
    expect_identical(
      paste(afirmadas$columna, afirmadas$aspecto, afirmadas$cambio,
            afirmadas$valor_anterior, afirmadas$valor_actual),
      character(), info = paste("caso", caso, "declaraciones", toString(cuales))
    )
  }
  # Sin diferencias que frenar, la prueba no probaria nada.
  expect_gt(con_diferencias, 8L)
})
