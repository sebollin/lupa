# Los controladores de MySQL y MariaDB para las pruebas con un servidor local. Como
# las `test-local-*`, este archivo no viaja en el paquete (`.Rbuildignore`).
.controlador_mysql <- function(paquete) {
  switch(paquete, RMySQL = RMySQL::MySQL(), RMariaDB = RMariaDB::MariaDB())
}
