# Regla interna que describe una declaracion de ausencia por columna.

La estructura es deliberadamente interna: las vias de memoria y DBI
siguen calculando cerca de sus datos, pero consultan la misma
descripcion para clasificar columnas y comparar centinelas.

## Usage

``` r
.regla_ausencia(
  columna,
  clase,
  cadenas_ausencia = NULL,
  sentinelas_numericos = .numeros_na_locales,
  centinelas_fecha = NULL,
  columnas_opcionales = character(),
  aplicabilidad = NULL,
  incorporadas = TRUE,
  fecha_texto = NA,
  numero_texto = NA,
  convencion = NA_character_,
  cotejamiento = NA_character_
)
```
