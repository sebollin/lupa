# Una columna es personal por la forma de sus valores, tambien los que superan el
# tope de largo de los diagnosticos de texto.

test_that("una columna personal solo por sus textos largos se protege, pesen lo que pesen", {
  skip_on_cran()
  perfil <- function(x) suppressWarnings(suppressMessages(perfilar(
    data.frame(id = seq_along(x), obs = x), fecha = as.POSIXct("2026-01-01", tz = "UTC"),
    proteger_datos_personales = TRUE, analizar_dependencias = FALSE
  )))
  guarda <- function(p, texto) {
    grepl(texto, rawToChar(serialize(p, NULL, ascii = TRUE)), fixed = TRUE)
  }
  # 450 correos con diez mil espacios: 4,5 MB.
  correos <- paste0("persona", 1:450, "@privado.example", strrep(" ", 10000L))
  p <- perfil(c(correos, rep("ok", 20L)))
  expect_true(p$columnas$dato_personal_protegido[[2L]])
  expect_false(guarda(p, "privado.example"))
  # Uno solo entre los que no lo son, al final de una columna pesada: vale lo
  # mismo que entre textos cortos.
  notas <- paste0("nota ", 1:450, strrep(" texto", 1800L))
  p <- perfil(c(notas, paste0("\n\n", "ana@privado.example", strrep("\n", 10000L))))
  expect_true(p$columnas$dato_personal_protegido[[2L]])
  expect_false(guarda(p, "privado.example"))
  # Una nota que lo menciona no hace personal a la columna, como en una corta.
  p <- perfil(paste0(notas, " ana@privado.example"))
  expect_false(p$columnas$dato_personal_protegido[[2L]])
  # Y la cobertura no dice que la clasificacion quedo sin evaluar.
  expect_false("dato_personal_posible" %in% p$cobertura_diagnosticos$diagnostico)
})

test_that("las puntas de un texto largo dicen si es personal como el texto entero", {
  extremos <- lupa:::.extremos_para_clasificar
  espacios <- strrep(" ", 5000L)
  expect_identical(
    extremos(c(paste0(espacios, "ana@x.org"), paste0("1.234.567-8", espacios), NA, "corto")),
    c("ana@x.org", "1.234.567-8", NA, "corto")
  )
  largo <- extremos(paste0("ana@x.org ", strrep("a", 5000L), " beto@x.org"))
  expect_identical(nchar(largo), 1000L)
  expect_true(startsWith(largo, "ana@x.org ") && endsWith(largo, " beto@x.org"))
  expect_false(validar_correo(largo))
})
