# Una columna de texto en otra codificacion que la de la sesion. MariaDB rechaza
# la consulta que mezcla con ella un texto armado por la consulta -el resumen
# MD5 de un texto largo, un literal que no entra, un entero llevado a texto-, y
# la columna quedaba sin tipo, sin patrones y sin hallazgos, o sin medir. Las de
# `utf8mb4` son el control: lo mismo que se publica de ellas.
testthat::skip_on_cran()
skip_if_not_installed("DBI")

.cod_arbol <- paste0(intToUtf8(0xE1), "rbol")
.cod_omega <- intToUtf8(0x03A9)
.cod_carita <- intToUtf8(0x1F600)

.cod_crear <- function(con, tabla, tipo, valores) {
  DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", tabla))
  DBI::dbExecute(con, sprintf(
    "CREATE TABLE %s (id INT PRIMARY KEY, v %s, n INT)", tabla, tipo
  ))
  DBI::dbExecute(con, sprintf("INSERT INTO %s VALUES %s", tabla, paste0(
    "(", seq_along(valores), ", ",
    ifelse(is.na(valores), "NULL", paste0("'", valores, "'")), ", ",
    seq_along(valores) %% 4L, ")", collapse = ", "
  )))
}

# Lo que el perfil dice de la columna, sin lo que nombra a la tabla.
.cod_perfil <- function(con, tabla) {
  p <- .mlo_callar(perfilar_dbi(con, tabla, fecha = "2026-01-15"))
  muestra <- p$perfil_muestra$columnas
  tabla_sql <- p$resumen_tabla$columnas
  list(
    muestra = as.list(muestra[muestra$columna == "v", ]),
    tabla = as.list(tabla_sql[tabla_sql$columna == "v", ]),
    patrones = p$perfil_muestra$patrones$v,
    hallazgos = sort(p$perfil_muestra$hallazgos$tipo_hallazgo[
      p$perfil_muestra$hallazgos$columna %in% "v"
    ])
  )
}

.cod_perfilar <- function(motor) {
  .mlo_con_tablas(motor, "lupa_cod", function(con) {
    con_acentos <- rep(c(.cod_arbol, "abc", "S/D", "xyz 12", NA, ""), 5L)
    en_ascii <- rep(c("arbol", "abc", "S/D", "xyz 12", NA, ""), 5L)
    largo <- "VARCHAR(20) CHARACTER SET "
    for (valores in list(con_acentos, en_ascii)) {
      .cod_crear(con, "lupa_cod", paste0(largo, "utf8mb4"), valores)
      control <- .cod_perfil(con, "lupa_cod")
      expect_identical(control$muestra$tipo_declarado, "texto")
      juegos <- c(
        "latin1", "latin1 COLLATE latin1_spanish_ci", "latin1 COLLATE latin1_bin",
        "latin2", "cp1250", "utf8mb3", "ucs2",
        if (identical(valores, en_ascii)) c("ascii", "gbk")
      )
      for (juego in juegos) {
        .cod_crear(con, "lupa_cod", paste0(largo, juego), valores)
        expect_identical(.cod_perfil(con, "lupa_cod"), control, label = juego)
        leida <- .mlo_callar(DBI::dbReadTable(con, "lupa_cod"))$v
        expect_identical(leida, valores, label = juego)
      }
    }
  })
}

test_that("una columna latin1 se perfila como una utf8mb4, en MariaDB", {
  .cod_perfilar("mariadb")
})

test_that("una columna latin1 se perfila como una utf8mb4, en MySQL", {
  .cod_perfilar("mysql")
})

test_that("un texto largo en latin1 no deja afuera a la columna", {
  .mlo_con_tablas("mariadb", "lupa_cod", function(con) {
    valores <- c(strrep("a", 12000L), strrep("b", 11000L), "abc", .cod_arbol)
    perfiles <- lapply(c("utf8mb4", "latin1", "latin2"), function(juego) {
      .cod_crear(con, "lupa_cod", paste("TEXT CHARACTER SET", juego), valores)
      .cod_perfil(con, "lupa_cod")
    })
    expect_identical(perfiles[[1L]]$muestra$n, 4L)
    expect_identical(perfiles[[2L]], perfiles[[1L]])
    expect_identical(perfiles[[3L]], perfiles[[1L]])
  })
})

# Contra `medir()` sobre lo que entrega el controlador: la misma cifra, y medida
# en la base.
.cod_medir <- function(motor) {
  .mlo_con_tablas(motor, c("lupa_cod", "lupa_cod_r"), function(con) {
    nuc <- metricas_nucleo()
    inst <- function(metrica, nombre, entidad, atributo, ...) {
      instanciar(especializar(nuc[[metrica]], nombre, ...), entidad, atributo,
                 nombre_instancia = nombre)
    }
    lista <- c("abc", .cod_omega, .cod_carita)
    regla <- eval(bquote(~ v %in% .(c(.cod_arbol, .cod_omega))))
    # `?` es lo que queda de una omega llevada a latin1: no es la omega.
    valores <- rep(c(.cod_arbol, "abc", "?", "3", NA), 4L)
    for (cotejamiento in c("latin1_bin", "utf8mb3_bin", "ucs2_bin", "utf8mb4_bin")) {
      tipo <- paste("VARCHAR(20) COLLATE", cotejamiento)
      .cod_crear(con, "lupa_cod", tipo, valores)
      .cod_crear(con, "lupa_cod_r", tipo, c("1", "3"))
      m <- modelo(
        inst("ValoresPosiblesPorExtension", "E", "d", "v", valores = lista),
        inst("Formato", "F", "d", "v", diccionario = c(.cod_arbol, .cod_omega)),
        inst("ReglaIntegridadIntraEntidad", "R", "d", "v", regla = regla),
        inst("ReglaIntegridadInterEntidad", "T", c("r", "d"), c("v", "n")),
        inst("ReglaIntegridadInterEntidad", "N", c("r", "d"), c("n", "v"))
      )
      tablas <- c(d = "lupa_cod", r = "lupa_cod_r")
      base <- .mlo_callar(medir_dbi(m, con, tablas = tablas, fecha = "2026-01-15"))
      datos <- lapply(tablas, function(t) .mlo_callar(DBI::dbReadTable(con, t)))
      memoria <- .mlo_callar(medir(m, datos, fecha = "2026-01-15"))
      for (metrica in c("E", "F", "R", "T", "N")) {
        expect_equal(
          base$resultado[base$metrica_instanciada == metrica],
          mean(memoria$resultado[memoria$metrica_instanciada == metrica]),
          label = paste(motor, cotejamiento, metrica)
        )
      }
    }
  })
}

test_that("un valor declarado que no entra en la columna se mide, en MariaDB", {
  .cod_medir("mariadb")
})

test_that("un valor declarado que no entra en la columna se mide, en MySQL", {
  .cod_medir("mysql")
})
