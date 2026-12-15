# Los ejemplos de un hallazgo se citan con sus escapes a la vista. La cita juntaba
# cada letra al final de un vector: un texto de veinte mil caracteres tardaba mas de
# un segundo, y veinte de prosa, doce.
testthat::skip_on_cran()

.ctl_citar <- function(x, quote = "\"") .comillas_sin_locale(x, quote = quote)

test_that("citar un texto largo no cuesta el cuadrado de su largo", {
  # Con cuarenta mil caracteres, antes unos cinco segundos.
  prosa <- strrep("la casa 1 ", 4000L)
  con_escapes <- strrep("a\nb\\", 10000L)
  invalido <- paste0(rawToChar(as.raw(0xFF)), prosa)
  for (x in c(prosa, con_escapes, invalido)) {
    expect_lt(system.time(.ctl_citar(x))[["user.self"]], 1)
  }
  expect_identical(.ctl_citar(prosa), paste0("\"", prosa, "\""))
  expect_identical(.ctl_citar(con_escapes), paste0("\"", strrep("a\\nb\\\\", 10000L), "\""))
  expect_identical(.ctl_citar(invalido), paste0("\"\\xff", prosa, "\""))
})

test_that("los escapes son los de siempre", {
  expect_identical(.ctl_citar(c("a\"b", "a'b", "", NA)), c("\"a\\\"b\"", "\"a'b\"", "\"\"", "NA"))
  expect_identical(.ctl_citar("a'b", "'"), "'a\\'b'")
  expect_identical(.ctl_citar("\t\001\177", ""), "\\t\\001\\177")
  # Los de Unicode que no se ven, y las letras tal cual.
  expect_identical(.ctl_citar(intToUtf8(c(0x85L, 0x2028L, 0x2029L)), ""),
                   "\\u0085\\u2028\\u2029")
  letras <- intToUtf8(c(0xE1L, 0x20ACL, 0x1F600L, 0x301L, 0xA0L))
  expect_identical(.ctl_citar(letras, ""), letras)
  # Validas al lado de un byte suelto, y latin1.
  mezcla <- rawToChar(as.raw(c(0xC3, 0xB1, 0xFF, 0x0A)))
  expect_identical(.ctl_citar(mezcla, ""), paste0(intToUtf8(0xF1L), "\\xff\\n"))
  latina <- rawToChar(as.raw(c(0x61, 0xF1)))
  Encoding(latina) <- "latin1"
  expect_identical(.ctl_citar(latina, ""), paste0("a", intToUtf8(0xF1L)))
})

test_that("la cita de un texto `bytes` con la comilla adentro no trae nada de mas", {
  # `encodeString(quote = )` lee de mas sobre un texto asi: la cita terminaba con
  # un `\0` y letras que cambiaban de una llamada a otra.
  x <- rawToChar(as.raw(c(0x36, 0xEA, 0x22, 0x22, 0x65)))
  Encoding(x) <- "bytes"
  citas <- vapply(1:200, function(i) .ctl_citar(x), "")
  expect_identical(unique(citas), "\"6\\\\xea\\\"\\\"e\"")
  expect_identical(.ctl_citar(x, "`"), "`6\\\\xea\"\"e`")
  expect_identical(.ctl_citar(x, ""), encodeString(x))
})

test_that("perfilar prosa larga no se va en citar los ejemplos", {
  prosa <- vapply(1:20, function(i) {
    substr(strrep(paste0("la casa ", i, " tiene puertas "), 1100L), 1L, 20000L)
  }, "")
  tiempo <- system.time(suppressWarnings(suppressMessages(perfilar(
    data.frame(t = prosa), fecha = "2026-01-15", casi_duplicados_vocabulario = FALSE
  ))))[["user.self"]]
  # Antes doce segundos; ahora menos de uno.
  expect_lt(tiempo, 5)
})
