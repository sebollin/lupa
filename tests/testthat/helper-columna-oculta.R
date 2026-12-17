# Lo que ve una credencial de MySQL o MariaDB con permiso sobre algunas columnas.
.coc_probar <- function(motor) {
  # Lo que se puede saber de una `INVISIBLE` depende del servidor, no del controlador.
  es_mysql <- motor %in% c("mysql", "mysql_rmariadb")
  .mlo_con_tablas(motor, "lupa_coc", function(con) {
    usuario <- "lupa_coc_lector"
    clave <- paste0("Lp", paste(sample(c(letters, 0:9), 24L, TRUE), collapse = ""))
    base <- as.character(.mlo_callar(DBI::dbGetQuery(con, "SELECT DATABASE() AS b"))$b)
    sacar <- function() try(.mlo_callar(DBI::dbExecute(con, paste0(
      "DROP USER IF EXISTS '", usuario, "'@'%'"
    ))), silent = TRUE)
    sacar()
    on.exit(sacar(), add = TRUE)
    # Las dos primeras filas solo difieren en `secreto`.
    DBI::dbExecute(con, paste(
      "CREATE TABLE lupa_coc (id INTEGER, visible VARCHAR(20), secreto VARCHAR(20))"
    ))
    DBI::dbExecute(con, paste(
      "INSERT INTO lupa_coc VALUES (1, 'a', 's1'), (1, 'a', 's2'), (3, 'b', 's3')"
    ))
    creado <- tryCatch({
      DBI::dbExecute(con, paste0(
        "CREATE USER '", usuario, "'@'%' IDENTIFIED BY '", clave, "'"
      ))
      TRUE
    }, error = function(e) FALSE)
    if (!creado) skip("La credencial no puede crear un usuario.")
    servidor <- DBI::dbGetInfo(con)
    con_permiso <- function(permisos, hacer) {
      DBI::dbExecute(con, paste0(
        "REVOKE ALL PRIVILEGES, GRANT OPTION FROM '", usuario, "'@'%'"
      ))
      for (permiso in permisos) DBI::dbExecute(con, paste0(
        "GRANT ", permiso, " ON `", base, "`.`lupa_coc` TO '", usuario, "'@'%'"
      ))
      lector <- DBI::dbConnect(
        .mlo_controlador(if (motor == "mysql") "RMySQL" else "RMariaDB"),
        host = if (motor == "mysql") {
          Sys.getenv("LUPA_MYSQL_HOST", "127.0.0.1")
        } else servidor$host,
        port = as.integer(if (motor == "mysql") {
          Sys.getenv("LUPA_MYSQL_PORT", "33307")
        } else servidor$port),
        dbname = base, username = usuario, password = clave
      )
      on.exit(DBI::dbDisconnect(lector), add = TRUE)
      hacer(lector)
    }
    perfil <- function(lector, ...) .mlo_callar(
      perfilar_dbi(lector, "lupa_coc", fecha = "2026-01-15", ...)
    )$resumen_tabla
    # No ve `secreto`: lo dice, y no cuenta duplicadas las que difieren en ella.
    con_permiso("SELECT (id, visible)", function(lector) {
      for (via in list(list(), list(bloque_filas = 2L), list(max_consultas = 12))) {
        r <- do.call(perfil, c(list(lector), via))
        info <- paste(motor, names(via))
        expect_identical(r$columnas$columna, c("id", "visible"), info = info)
        expect_identical(r$meta$permisos_sin_consultar, "ocultas", info = info)
        cobertura <- r$cobertura[r$cobertura$estado == "degradado", ]
        expect_equal(sum(grepl("una columna m\u00e1s", cobertura$motivo, fixed = TRUE)),
                     1L, info = info)
        expect_false(isTRUE(as.numeric(r$meta$duplicados_exactos$filas_duplicadas) > 0),
                     info = info)
      }
      .coc_sin_fila_entera(lector, motor)
      expect_identical(perfil(lector)$meta$duplicados_exactos$estado, "no_disponible")
      expect_error(perfil(lector, columnas_opcionales = "secreto"),
                   "no ve todas las columnas", class = "lupa_error_argumento_dbi")
    })
    # Con todas a la vista no hay nada que declarar, se den como se den.
    for (permisos in list("SELECT", "SELECT (id, visible, secreto)",
                          c("SELECT", "SELECT (id)"))) {
      con_permiso(permisos, function(lector) {
        r <- perfil(lector)
        info <- paste(motor, paste(permisos, collapse = " + "))
        expect_equal(as.numeric(r$meta$duplicados_exactos$filas_duplicadas), 0, info = info)
        # Salvo en MySQL con permiso por columnas, que no dice si hay una `INVISIBLE`.
        if (es_mysql && !"SELECT" %in% permisos) {
          expect_identical(r$meta$permisos_sin_consultar, "invisibles", info = info)
        } else {
          expect_null(r$meta$permisos_sin_consultar, info = info)
          expect_error(perfil(lector, columnas_opcionales = "nada"), "inexistentes: nada\\.$")
        }
      })
    }
    # La que el catalogo lista sin `SELECT` ya explica el rechazo.
    con_permiso(c("SELECT (id, visible)", "INSERT (secreto)"), function(lector) {
      r <- perfil(lector)
      expect_identical(r$meta$permisos_sin_consultar,
                       if (es_mysql) "invisibles", info = motor)
      expect_true("secreto" %in% r$cobertura$elemento, info = motor)
      expect_identical(r$meta$duplicados_exactos$estado, "no_disponible", info = motor)
    })
    # Una `INVISIBLE` sin permiso no la lista el catalogo, y en MySQL tampoco la rechaza
    # la consulta sobre todas las columnas. Al final no deja un hueco entre las posiciones.
    for (lugar in c("", "AFTER id")) {
      DBI::dbExecute(con, "ALTER TABLE lupa_coc DROP COLUMN secreto")
      DBI::dbExecute(con, paste(
        "ALTER TABLE lupa_coc ADD COLUMN secreto INTEGER INVISIBLE", lugar
      ))
      DBI::dbExecute(con, "UPDATE lupa_coc SET secreto = FLOOR(RAND() * 1000000)")
      con_permiso("SELECT (id, visible)", function(lector) {
        r <- perfil(lector)
        info <- paste(motor, "INVISIBLE", lugar)
        expect_identical(r$columnas$columna, c("id", "visible"), info = info)
        expect_identical(
          r$meta$permisos_sin_consultar,
          if (es_mysql && lugar == "") "invisibles" else "ocultas", info = info
        )
        expect_identical(r$meta$duplicados_exactos$estado, "no_disponible", info = info)
        expect_true(is.na(r$meta$duplicados_exactos$filas_duplicadas), info = info)
        .coc_sin_fila_entera(lector, info)
      })
      con_permiso("SELECT", function(lector) {
        r <- perfil(lector)
        expect_null(r$meta$permisos_sin_consultar)
        expect_true("secreto" %in% r$columnas$columna)
      })
    }
    # Sin filas iguales en lo visible no hay duplicadas, falte la que falte.
    DBI::dbExecute(con, "ALTER TABLE lupa_coc DROP COLUMN secreto")
    DBI::dbExecute(con, "ALTER TABLE lupa_coc ADD COLUMN secreto INTEGER INVISIBLE")
    DBI::dbExecute(con, "DELETE FROM lupa_coc WHERE id = 1")
    if (es_mysql) con_permiso("SELECT (id, visible)", function(lector) {
      r <- perfil(lector)$meta
      expect_identical(r$permisos_sin_consultar, "invisibles")
      expect_equal(as.numeric(r$duplicados_exactos$filas_duplicadas), 0)
    })
  })
}

# Ni la muestra afirma filas repetidas, ni las cuenta, si le falta una columna.
.coc_sin_fila_entera <- function(lector, info) {
  r <- .mlo_callar(perfilar_dbi(lector, "lupa_coc", fecha = "2026-01-15"))$perfil_muestra
  expect_true(is.na(r$general$filas_duplicadas), info = info)
  expect_true(is.na(r$general$filas_completas), info = info)
  expect_false("filas_duplicadas" %in% r$hallazgos$tipo_hallazgo, info = info)
  expect_true("filas_duplicadas" %in% r$cobertura_diagnosticos$diagnostico, info = info)
}
