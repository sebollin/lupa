# Leer un perfil sin depender de su forma

[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
[`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
y
[`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md)
devuelven objetos con formas distintas, y eso convertía la lectura en un
acertijo: `perfil$general$filas` funciona sobre la salida en memoria y
devuelve `NULL` sobre la salida DBI, donde el conteo vive en
`resumen_tabla$meta$filas`. Un `NULL` silencioso en un guion de medición
es la peor forma de fallar: no avisa, y lo que sigue calcula sobre nada.

## Usage

``` r
hallazgos(x, ...)

columnas(x, ...)

cobertura(x, ...)

n_filas(x, ...)

sql_perfil(x, ...)
```

## Arguments

- x:

  Objeto de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
  [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md),
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  o
  [`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md).
  `hallazgos()` acepta además el resultado de
  [`perfilar_por()`](https://sebollin.github.io/lupa/reference/perfilar_por.md),
  que ya es la tabla de hallazgos por grupo.

- ...:

  Sin uso, para compatibilidad de métodos.

## Value

`hallazgos()` devuelve un `data.frame` con una fila por hallazgo —sobre
una colección, los de cada perfil conservado con la identidad de su
tabla adelante (`tabla`, `esquema`, `identificador`), como
`sql_perfil()`; la columna-lista `trazabilidad` conserva, en hallazgos
que involucran varias columnas, el vector original `columnas`; `columna`
sigue siendo el texto legible que se muestra y se puede guardar. si la
colección no conservó los perfiles, una tabla vacía con su aviso—;
`columnas()`, un `data.frame` con una fila por columna de la tabla
perfilada y sus métricas y diagnósticos; `cobertura()` devuelve la tabla
de diagnósticos no evaluados —y, sobre un `perfil_dbi`, la de **métricas
SQL**, que es la cobertura de ese objeto: sus diagnósticos no evaluados
viajan en `x$perfil_muestra$cobertura_diagnosticos`, con el esquema de
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md), y
la impresión del perfil los declara—; `n_filas()` devuelve el conteo de
filas del alcance, o un vector nombrado con un conteo por tabla para una
colección —los nombres son los de `resumen_coleccion$tabla`, en el orden
de la tabla—. Devuelve `NA` con su motivo cuando el objeto no conoce el
conteo. Las tablas de `hallazgos()` y `cobertura()` llevan la clase
`tabla_lupa` delante de `data.frame`, que sólo cambia cómo se imprimen:
como la propuesta de
[`proponer_modelo()`](https://sebollin.github.io/lupa/reference/proponer_modelo.md),
la impresión no aborta con un nombre de columna que no es UTF-8 válido,
que va adentro de sus columnas-lista (`trazabilidad`, `columnas`); los
subconjuntos la conservan y
[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) la quita.
La traen también los campos de donde salen —`perfil$hallazgos` y
`perfil$cobertura_diagnosticos`, y los de `perfil_muestra` en un
`perfil_dbi`— y el atributo `cobertura_diagnosticos` del plan de
[`planificar_limpieza()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md),
así que imprimirlos directo tampoco aborta. El significado de cada campo
de `columnas()` se explica por familias en los detalles de
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md).
`sql_perfil()` devuelve la tabla de consultas emitidas; sobre una
colección incluye la identidad de la tabla y conserva las consultas
aunque no se retengan los perfiles completos.

## Details

Estos accesores no agregan información: le ponen un solo nombre a la que
ya está. La forma concreta de cada objeto sigue disponible y
documentada.

**Lo que no hay, no se inventa.** Un
[`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
sin muestra leída no tiene hallazgos por fila, y `hallazgos()` devuelve
una tabla vacía **con su aviso**, no una tabla que aparente que se midió
y no había nada.

## See also

[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
[`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md),
[`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md),
[`identificar_hallazgos()`](https://sebollin.github.io/lupa/reference/identificar_hallazgos.md),
[`aplicar_decisiones()`](https://sebollin.github.io/lupa/reference/aplicar_decisiones.md)

## Examples

``` r
perfil <- perfilar(datos_administrativos, analizar_dependencias = FALSE)
nrow(hallazgos(perfil))
#> [1] 21
n_filas(perfil)
#> [1] 13
nrow(cobertura(perfil))
#> [1] 8
```
