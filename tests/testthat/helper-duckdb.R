# El controlador de DuckDB para las pruebas, sin el directorio de extensiones
# que comparte con el usuario (`~/.duckdb`). Sin `shared_home = FALSE`, duckdb
# usa ese directorio si existe y avisa en la consola; en CRAN no existe y usa
# uno temporal, asi que la prueba local corria en otro entorno que la de CRAN.
# `shared_home` es de las versiones recientes de duckdb: una anterior, como la
# del contenedor del minimo de R declarado, no lo acepta (aborta con "... must
# be empty"), y ahi no hay directorio compartido que evitar.
.duckdb_prueba <- function(...) {
  if ("shared_home" %in% names(formals(duckdb::duckdb))) {
    duckdb::duckdb(..., shared_home = FALSE)
  } else {
    duckdb::duckdb(...)
  }
}

# Lo que una prueba pide del controlador y no del paquete: duckdb 1.1.3 (enero de
# 2025) no prepara una sentencia que nombre una `UNION`, un `BIT` o un arreglo de
# largo fijo, escribe un `integer64` por sus bits y un texto invalido escapado, y
# corta la media de una columna con infinitos. Con el, el paquete deja la cifra sin
# valor o declara el motivo.
.saltar_con_duckdb_viejo <- function(minimo = "1.2.0") {
  skip_if_not_installed("duckdb")
  skip_if(utils::packageVersion("duckdb") < minimo,
          paste("duckdb anterior a", minimo, "no da lo que pide la prueba"))
}

.saltar_con_r_viejo <- function(minimo = "4.3.0") {
  skip_if(getRversion() < minimo, paste("R anterior a", minimo, "no da lo que pide la prueba"))
}
