# lupa

Perfilado y medición de calidad de datos con evidencia. Cada resultado
declara su alcance y lo que no pudo medir.

[![R-CMD-check](https://github.com/sebollin/lupa/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/sebollin/lupa/actions/workflows/R-CMD-check.yaml)
[![Cobertura de las
pruebas](https://codecov.io/gh/sebollin/lupa/graph/badge.svg)](https://app.codecov.io/gh/sebollin/lupa)
[![CI de
motores](https://img.shields.io/github/actions/workflow/status/sebollin/lupa/motores.yaml?branch=main&label=CI%20de%20motores)](https://github.com/sebollin/lupa/actions/workflows/motores.yaml)
[![Estado en
CRAN](https://www.r-pkg.org/badges/version/lupa)](https://CRAN.R-project.org/package=lupa)
[![Descargas en total y del último
mes](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fsebollin%2Fsebollin%2Fbadges%2Flupa-descargas.es.json)](https://CRAN.R-project.org/package=lupa)
[![Dependencias](https://tinyverse.netlify.app/badge/lupa)](https://CRAN.R-project.org/package=lupa)
[![r-universe](https://sebollin.r-universe.dev/lupa/badges/version)](https://sebollin.r-universe.dev/lupa)
[![Preguntar a
DeepWiki](https://img.shields.io/badge/preguntar-DeepWiki-0969DA.svg)](https://deepwiki.com/sebollin/lupa)
[![DOI](https://img.shields.io/badge/DOI-10.5281%2Fzenodo.24117753-1682D4.svg)](https://doi.org/10.5281/zenodo.24117753)
[![R \>=
4.2.0](https://img.shields.io/badge/R-%E2%89%A5%204.2.0-276DC3.svg)](https://cran.r-project.org/)
[![Ciclo de vida:
estable](https://img.shields.io/badge/ciclo%20de%20vida-estable-0D9786.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![Licencia:
GPL-3](https://img.shields.io/badge/licencia-GPL--3-blue.svg)](https://www.gnu.org/licenses/gpl-3.0.html)
[![Estado del repositorio:
activo](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![README in
English](https://img.shields.io/badge/README-English-1f6feb.svg)](https://sebollin.github.io/lupa/README.md)

## 🔎 Qué hace y para quién

`lupa` examina una tabla o una base de datos antes de confiar en ella.
Encuentra lo que un [`summary()`](https://rdrr.io/r/base/summary.html)
no ve:

- faltantes disfrazados de `"S/D"` o de `-99`;
- el mismo dato escrito de varias formas;
- fechas en formatos mezclados;
- valores que no pueden ser: fechas que no existen en el calendario,
  edades o coordenadas fuera de rango, códigos que perdieron los ceros a
  la izquierda;
- filas y columnas repetidas;
- estructura que nadie declaró.

Dice en qué filas está la mayoría de los problemas y qué controles no
pudo hacer. Después ayuda a convertir lo confirmado en mediciones, a
evaluarlas, a limpiar una copia con un plan editable y a comparar
entregas. Es para quien analiza, produce o publica datos tabulares y
necesita saber qué tan confiables son antes de usarlos.

Lo que lo distingue:

- **No resume la calidad en un puntaje.** Cada contradicción trae su
  tipo, su severidad y su evidencia.
- **Cada cifra viaja con su alcance**: las filas que usó y si hubo
  muestra.
- **Lo que no se pudo medir queda declarado**, con su motivo. Nunca
  cuenta como cero.
- **El perfilado no modifica la entrada.**

## Instalación

La versión publicada se instala desde CRAN:

``` r

install.packages("lupa")
```

la versión de desarrollo, ya construida, desde
[r-universe](https://sebollin.r-universe.dev/lupa):

``` r

install.packages(
  "lupa",
  repos = c("https://sebollin.r-universe.dev", "https://cloud.r-project.org")
)
```

o la misma versión de desarrollo, desde GitHub:

``` r

# install.packages("pak")
pak::pak("sebollin/lupa")
```

Depende sólo de [`cli`](https://CRAN.R-project.org/package=cli) y
[`data.table`](https://CRAN.R-project.org/package=data.table). Los
sugeridos habilitan capacidades acotadas:

- [`DBI`](https://CRAN.R-project.org/package=DBI) con un controlador
  ([`RSQLite`](https://CRAN.R-project.org/package=RSQLite),
  [`duckdb`](https://CRAN.R-project.org/package=duckdb),
  [`RPostgres`](https://CRAN.R-project.org/package=RPostgres),
  [`RMariaDB`](https://CRAN.R-project.org/package=RMariaDB),
  [`RMySQL`](https://CRAN.R-project.org/package=RMySQL) u
  [`odbc`](https://CRAN.R-project.org/package=odbc)) para perfilar y
  medir dentro de una base;
- [`stringdist`](https://CRAN.R-project.org/package=stringdist) para
  comparar texto de forma aproximada;
- [`sf`](https://CRAN.R-project.org/package=sf) para geometrías.

La API, la ayuda y las guías están en castellano; los nombres públicos
son parte del contrato. El sitio tiene además una versión en inglés de 5
guías, en [Guides in
English](https://sebollin.github.io/lupa/articles/index.html).

## ⏱ En 30 s

`datos_operativos` viene con el paquete: 13 filas y 10 columnas con
defectos sembrados. Se perfila con una llamada y se empieza por los
hallazgos de severidad `error`:

``` r

library(lupa)
perfil <- perfilar(datos_operativos)
h <- hallazgos(perfil)
errores_primero <- order(h$severidad, decreasing = TRUE)
print(head(h[errores_primero, c("columna", "tipo_hallazgo", "severidad")], 8),
      row.names = FALSE)
#>         columna           tipo_hallazgo  severidad
#>  codigo_usuario   faltantes_disfrazados      error
#>    fecha_evento   faltantes_disfrazados      error
#>    fecha_evento   formatos_fecha_mixtos      error
#>           canal   faltantes_disfrazados      error
#>            <NA>        filas_duplicadas      error
#>  codigo_usuario       alta_cardinalidad sospechoso
#>    fecha_evento       alta_cardinalidad sospechoso
#>    fecha_evento tipo_declarado_distinto sospechoso
```

Una `columna` en `<NA>` es un hallazgo de la tabla entera, como las
filas duplicadas.

Lo que no se pudo medir no desaparece. En esta tabla la cobertura tiene
9 filas, una por diagnóstico y columna donde no pudo correr: la búsqueda
de valores atípicos, por ejemplo, necesita más valores de los que hay.
`cobertura(perfil)` dice cuáles, en qué columna, por qué y cómo
resolverlo:

``` r

as.data.frame(table(diagnostico = cobertura(perfil)$diagnostico), responseName = "columnas")
#>              diagnostico columnas
#> 1               outliers        4
#> 2            patron_raro        1
#> 3 proximidad_vocabulario        3
#> 4   resumen_cuantitativo        1
```

## 🗄️ Tablas y bases de datos

[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
perfila un `data.frame` en memoria.
[`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
perfila una tabla **dentro de la base**: los agregados corren como SQL
en el motor, y a R llegan sólo las filas que entran en los topes. La
misma superficie se mide contra 6 motores reales:

| Motor      | Versión probada | Controlador de R |
|:-----------|:----------------|:-----------------|
| DuckDB     | 1.5             | `duckdb`         |
| MariaDB    | 11              | `RMariaDB`       |
| MySQL      | 8               | `RMySQL`         |
| PostgreSQL | 9.3 y 16        | `RPostgres`      |
| SQL Server | 2022            | `odbc`           |
| SQLite     | —               | `RSQLite`        |

PostgreSQL 16 y MariaDB se miden en cada push ([CI de
motores](https://github.com/sebollin/lupa/actions/workflows/motores.yaml)),
y SQLite y DuckDB en la suite de pruebas de cada plataforma de la CI;
MySQL, SQL Server y PostgreSQL 9.3, contra contenedores locales antes de
cada versión. Oracle debería funcionar pero no está medido, y BigQuery
no está documentado.
[`requisitos_motor()`](https://sebollin.github.io/lupa/reference/requisitos_motor.md)
dice qué necesita cada motor. Las versiones, los controladores y la
fecha de cada corrida están en [Motores y
escala](https://sebollin.github.io/lupa/articles/motores-y-escala.html#motores-probados).

## Lo que `summary()` no muestra

[`summary()`](https://rdrr.io/r/base/summary.html) describe las columnas
una por una. `lupa` compara representaciones, cruza columnas y filas, y
devuelve los hallazgos como una tabla: tipo, severidad, evidencia,
conteos, una sugerencia y la trazabilidad hasta las filas. Un tipo de
hallazgo que no aparece es un diagnóstico que corrió y no encontró nada,
o uno que no corrió: lo que no corrió, y por qué, está en
[`cobertura()`](https://sebollin.github.io/lupa/reference/accesores_perfil.md).

Entre las salidas de esa corrida aparecen:

| Qué deja visible | `tipo_hallazgo` | Evidencia (recorte) |
|----|----|----|
| Faltantes escondidos detrás de códigos | `faltantes_disfrazados` | `<blanco> (1); S/D (1)` |
| Fechas en formatos mezclados | `formatos_fecha_mixtos` | `%Y-%m-%d (4); %d/%m/%Y (4); ...` |
| Espacios sobrantes | `espacios_sobrantes` | `1 valor; ejemplos: "web "` |
| Mayúsculas inconsistentes | `mayusculas_inconsistentes` | `"web"; "Web"` |
| El tipo declarado y el inferido no coinciden | `tipo_declarado_distinto` | `Declarado: texto; inferido: fecha (0.846 compatible); ...` |
| Una columna constante | `constante` | `Valor: principal; frecuencia: 13` |
| Filas duplicadas exactas | `filas_duplicadas` | `2 filas en grupos duplicados (1 excedente)` |
| Columnas repetidas | `columnas_duplicadas` | `id_registro = id_copia; comparadas sobre 13 filas` |

El vocabulario completo, con lo que significa cada tipo de hallazgo y
agrupado por familia, está en el artículo [Alcance y
cobertura](https://sebollin.github.io/lupa/articles/alcance-y-cobertura.html#vocabulario).

## Cómo se lee un perfil

`severidad` es un factor ordenado: `ok < sospechoso < error`.

- `ok` registra una condición informativa, no una aprobación: que una
  columna parezca un identificador es `ok`.
- `sospechoso` pide mirar con contexto: `alta_cardinalidad` en
  `codigo_usuario` sugiere revisar si es texto libre, un identificador o
  una categoría mal normalizada.
- `error` dice que un control cruzó su criterio declarado. Es el único
  nivel que conviene usar como barrera automática, y sólo después de
  aceptar ese criterio.

Con `clave`, cada hallazgo trae los valores que identifican sus filas, y
el caso se busca en el sistema de origen sin abrir la tabla:

``` r

con_clave <- perfilar(datos_operativos, clave = "id_evento")
#> Warning: La clave declarada no es única: entre 13 filas con la clave completa, 1 repite su valor
#> (2 filas participan en colisiones). La clave cumple la ausencia de nulos: no tiene
#> valores ausentes.
h <- hallazgos(con_clave)
fila <- which(h$tipo_hallazgo == "faltantes_disfrazados" &
                h$columna == "fecha_evento")
claves <- h$trazabilidad[[fila]]$claves
claves
#>   id_evento
#> 1    EVT011
datos_operativos[datos_operativos$id_evento %in% claves$id_evento,
                 c("id_evento", "fecha_evento")]
#>    id_evento fecha_evento
#> 13    EVT011         NULL
```

El aviso es parte de la respuesta: `datos_operativos` tiene una fila
duplicada, así que ninguna clave puede ser única, y el perfil lo
registra como hallazgo `clave_no_unica` de severidad `error`.

Lo que no se pudo medir queda registrado, nunca contado como cero. Por
eso una automatización que busca `error` tiene que leer también
[`cobertura()`](https://sebollin.github.io/lupa/reference/accesores_perfil.md):
cero errores con diagnósticos sin evaluar no es un perfil limpio.

Los conteos (filas, faltantes, valores distintos, duplicados exactos y
resúmenes) usan todas las filas; los patrones, los tipos y los formatos
de fecha se infieren sobre una muestra de hasta 100.000 filas
(`muestra`) que no depende del orden de las filas. La guía [Leer un
perfil](https://sebollin.github.io/lupa/articles/leer-un-perfil.html)
explica cada columna de los hallazgos, las claves, las discordancias
entre columnas y el glosario.

## Dónde se ubica

Para resumir y graficar columnas están
[`skimr`](https://CRAN.R-project.org/package=skimr) y
[`DataExplorer`](https://CRAN.R-project.org/package=DataExplorer); para
diagnosticar una tabla y redactar su informe,
[`dlookr`](https://CRAN.R-project.org/package=dlookr) y
[`dataReporter`](https://CRAN.R-project.org/package=dataReporter); para
evaluar reglas que alguien ya escribió,
[`validate`](https://CRAN.R-project.org/package=validate),
[`pointblank`](https://CRAN.R-project.org/package=pointblank),
[`assertr`](https://CRAN.R-project.org/package=assertr) y
[`dataquieR`](https://CRAN.R-project.org/package=dataquieR). `lupa`
trabaja en el tramo anterior a la regla y en el siguiente: encuentra lo
que todavía ninguna regla nombra, propone qué medir sin umbrales de
fábrica y, cuando la regla se confirma, la mide con su alcance, limpia
una copia y compara entregas. Se usa junto a esos paquetes, no en su
lugar.

## Mapa de funciones

| Tarea | Funciones principales | Guía |
|----|----|----|
| Mirar una tabla por primera vez | [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md), [`hallazgos()`](https://sebollin.github.io/lupa/reference/accesores_perfil.md), [`columnas()`](https://sebollin.github.io/lupa/reference/accesores_perfil.md), [`cobertura()`](https://sebollin.github.io/lupa/reference/accesores_perfil.md) | [Empezar en diez minutos](https://sebollin.github.io/lupa/articles/lupa.html), [Leer un perfil](https://sebollin.github.io/lupa/articles/leer-un-perfil.html) |
| Decidir sobre los hallazgos y que valga en la entrega siguiente | [`identificar_hallazgos()`](https://sebollin.github.io/lupa/reference/identificar_hallazgos.md), [`decidir_hallazgos()`](https://sebollin.github.io/lupa/reference/decidir_hallazgos.md), [`guardar_decisiones()`](https://sebollin.github.io/lupa/reference/guardar_decisiones.md), [`leer_decisiones()`](https://sebollin.github.io/lupa/reference/guardar_decisiones.md), [`aplicar_decisiones()`](https://sebollin.github.io/lupa/reference/aplicar_decisiones.md) | [Leer un perfil](https://sebollin.github.io/lupa/articles/leer-un-perfil.html) |
| Explorar columnas y compartir el resultado | [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md), [`distribucion_valores()`](https://sebollin.github.io/lupa/reference/distribucion_valores.md), [`detectar_asociaciones()`](https://sebollin.github.io/lupa/reference/detectar_asociaciones.md), [`analizar_tiempo()`](https://sebollin.github.io/lupa/reference/analizar_tiempo.md), [`reportar()`](https://sebollin.github.io/lupa/reference/reportar.md), [`guardar_analisis()`](https://sebollin.github.io/lupa/reference/persistir_analisis.md) | [Explorar columnas con `analizar()`](https://sebollin.github.io/lupa/articles/explorar-columnas.html) |
| Encontrar estructura y vacíos legítimos | [`detectar_claves()`](https://sebollin.github.io/lupa/reference/detectar_claves.md), [`sugerir_clave()`](https://sebollin.github.io/lupa/reference/sugerir_clave.md), [`detectar_relaciones()`](https://sebollin.github.io/lupa/reference/detectar_relaciones.md), [`detectar_dependencias()`](https://sebollin.github.io/lupa/reference/detectar_dependencias.md), [`detectar_discordancias()`](https://sebollin.github.io/lupa/reference/detectar_discordancias.md), [`perfilar_por()`](https://sebollin.github.io/lupa/reference/perfilar_por.md) | [Estructura no declarada](https://sebollin.github.io/lupa/articles/estructura-no-declarada.html), [El vacío por diseño](https://sebollin.github.io/lupa/articles/vacio-por-diseno.html) |
| Limpiar sin tocar el original | [`planificar_limpieza()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md), [`guiar_limpieza()`](https://sebollin.github.io/lupa/reference/guiar_limpieza.md), [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md); la estrategia `reparar_codificacion` para texto mal codificado | [Limpiar con un plan](https://sebollin.github.io/lupa/articles/limpiar-con-un-plan.html) |
| Definir, medir y evaluar la calidad | [`proponer_modelo()`](https://sebollin.github.io/lupa/reference/proponer_modelo.md), [`marco_calidad()`](https://sebollin.github.io/lupa/reference/marco_calidad.md), [`metrica()`](https://sebollin.github.io/lupa/reference/modelo_calidad.md), [`modelo()`](https://sebollin.github.io/lupa/reference/modelo_calidad.md), [`medir()`](https://sebollin.github.io/lupa/reference/medir.md), [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md), [`plan_medicion_dbi()`](https://sebollin.github.io/lupa/reference/plan_medicion_dbi.md), [`conformidad_dbi()`](https://sebollin.github.io/lupa/reference/conformidad_dbi.md), [`agregar()`](https://sebollin.github.io/lupa/reference/agregar.md), [`evaluar()`](https://sebollin.github.io/lupa/reference/evaluar.md), [`tablero_calidad()`](https://sebollin.github.io/lupa/reference/tablero_calidad.md), [`semaforo_calidad()`](https://sebollin.github.io/lupa/reference/semaforo_calidad.md) | [Del hallazgo a la métrica](https://sebollin.github.io/lupa/articles/del-hallazgo-a-la-metrica.html), [Marcos y modelos de calidad](https://sebollin.github.io/lupa/articles/marcos-y-modelos.html) |
| Comparar entregas y seguir la calidad en el tiempo | [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md), [`comparar_equivalencia()`](https://sebollin.github.io/lupa/reference/comparar_equivalencia.md), [`historico_calidad()`](https://sebollin.github.io/lupa/reference/historico_calidad.md), [`detectar_deriva_calidad()`](https://sebollin.github.io/lupa/reference/detectar_deriva_calidad.md) | [Comparar entregas y seguir la calidad](https://sebollin.github.io/lupa/articles/historico-y-deriva.html) |
| Perfilar una base o una colección de tablas | [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md), [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md), [`requisitos_motor()`](https://sebollin.github.io/lupa/reference/requisitos_motor.md), [`coleccion()`](https://sebollin.github.io/lupa/reference/coleccion.md), [`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md), [`detectar_tablas_codigos()`](https://sebollin.github.io/lupa/reference/detectar_tablas_codigos.md), [`ausencias_desde_propuesta()`](https://sebollin.github.io/lupa/reference/ausencias_desde_propuesta.md) | [Perfilar una base](https://sebollin.github.io/lupa/articles/perfilar-una-base.html), [Colecciones](https://sebollin.github.io/lupa/articles/colecciones.html) |
| Encontrar duplicados aproximados | [`detectar_duplicados_aproximados()`](https://sebollin.github.io/lupa/reference/detectar_duplicados_aproximados.md), [`estimar_costo()`](https://sebollin.github.io/lupa/reference/estimar_costo.md) | [Escala y duplicados aproximados](https://sebollin.github.io/lupa/articles/escala-y-duplicados.html) |

La [referencia](https://sebollin.github.io/lupa/reference/) documenta
cada función.

## Perfilar una base: qué trae a R

[`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
devuelve dos bloques: `resumen_tabla`, con los agregados que el motor
calcula por SQL, y `perfil_muestra`, el perfil por fila de lo que se lee
a R. Por omisión los agregados usan toda la tabla y el perfil por fila
intenta traer **todas** las filas que entran en los topes: no es una
muestra barata.

``` r

con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
DBI::dbWriteTable(con, "eventos", datos_operativos)
en_la_base <- perfilar_dbi(con, "eventos")
names(en_la_base)
#> [1] "resumen_tabla"  "perfil_muestra"
```

| Opción | Agregados SQL sobre | ¿Trae filas a R? |
|----|----|----|
| Por omisión: `universo = "tabla_completa"`, `muestra = Inf` | toda la tabla | Sí: todas las que entran en los topes de celdas y de bytes |
| `muestra = n` | toda la tabla | Sí, hasta `n`: acota la lectura, no los agregados |
| `universo = "muestra_motor"`, `muestra_motor = n` | hasta `n` filas muestreadas por el motor | Sí, las que se materializan después de los topes |
| `bloque_muestra = "solo_agregados"` | lo que diga `universo` | No: sólo agregados, sin hallazgos por fila |

Con `orden_muestra`, la lectura de `muestra = n` se puede rehacer; sin
él también, si el catálogo garantiza una clave o se la declara con
`clave =`. Si no, son las primeras filas que entrega el motor, en un
orden que SQL no garantiza. Lo leído a R se describe en
`perfil_muestra$meta$origen_dbi$muestreo`; `resumen_tabla$meta$muestreo`
existe sólo con `universo = "muestra_motor"`. No hay lectura
instantánea: `resumen_tabla$meta$snapshot` es `FALSE`, porque cada
agregado se mide en su propia consulta y la tabla puede cambiar entre
una y otra. `resumen_tabla$meta$estabilidad` dice si cambió durante la
lectura, y con qué control: el contador de modificaciones del motor
donde lo hay, y si no, el conteo de filas y el máximo de una clave.

Los motores probados son DuckDB, MariaDB, MySQL, PostgreSQL, SQL Server
y SQLite. El recorrido paso a paso está en [Perfilar una
base](https://sebollin.github.io/lupa/articles/perfilar-una-base.html).

## ⚠️ Límites que conviene conocer antes de una corrida grande

- **Topes de muestra.** Lo que se trae o se muestrea en R se corta en
  1.000.000 celdas (`max_celdas_muestra`) y 512 MiB
  (`max_bytes_muestra`), y el recorte queda en
  [`cobertura()`](https://sebollin.github.io/lupa/reference/accesores_perfil.md)
  con el tope que mandó ([Motores y
  escala](https://sebollin.github.io/lupa/articles/motores-y-escala.html#topes)).
  En `muestra_motor`, cada `dbFetch(n)` se dimensiona con un tamaño
  máximo de fila conservador. El texto largo se pide como largo y
  resumen MD5, así que su contenido no puede hacer que una lectura pase
  esa cota; los tipos sin cota conocida se sondean de a una fila.
  Registra las filas pedidas y efectivas, el tamaño medido y la fracción
  real antes de devolver el perfil.
- **Cuentas de la tabla entera.** Además de los agregados,
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  le pide al motor las filas repetidas exactas de toda la tabla y, si lo
  que se lee a R es sólo una parte, los faltantes disfrazados de cada
  columna. Cada cuenta es otra pasada por la tabla: con muchas columnas,
  o en un PostgreSQL anterior a la 13, donde la cuenta ordena para no
  ocupar la memoria del servidor, un perfil puede tardar más que con la
  0.1.2.
  [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
  muestra esas consultas antes de correrlas.
  `cuentas_tabla_entera = FALSE`, en las dos funciones, no las pide:
  `resumen_tabla$meta$duplicados_exactos` queda `no_solicitado`, el
  resumen no trae `n_faltantes_disfrazados` y `perfil_muestra` sigue
  contando los de las filas que leyó.
- **Política de costo.** En
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md),
  `politica_costo = "todas"` (por omisión) mide moda y mediana en todas
  las columnas; `"por_cardinalidad"` omite la moda donde la proporción
  de distintos llega a `umbral_cardinalidad` (0,5), y
  [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
  muestra las consultas antes de correrlas ([Motores y
  escala](https://sebollin.github.io/lupa/articles/motores-y-escala.html#politica-de-costo)).
- **Duplicados aproximados.** Están apagados por omisión.
  [`detectar_duplicados_aproximados()`](https://sebollin.github.io/lupa/reference/detectar_duplicados_aproximados.md)
  compara de forma exacta hasta 50.000.000 pares (`max_pares`). Con la
  estrategia por omisión (`"auto"`), sin muestra y con ese tope, más de
  10.000 filas la llevan a MinHash/LSH, que puede perder pares y lo
  declara (candidatos, bandas y garantía de colisión); con un
  `max_pares` menor o una muestra se queda en la comparación exacta o
  muestreada, y `estrategia = "lsh"` lo fuerza.
  [`estimar_costo()`](https://sebollin.github.io/lupa/reference/estimar_costo.md)
  lo anticipa ([Escala y duplicados
  aproximados](https://sebollin.github.io/lupa/articles/escala-y-duplicados.html)).
- **Tablas anchas.** Desde 100.000 celdas, una sesión interactiva recibe
  un aviso de cuánto puede tardar
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md);
  la estimación usa una referencia del código (5.000 celdas por
  segundo), fijada por debajo de la medición más lenta, con columnas
  numéricas y categóricas y con columnas iguales de códigos de texto;
  las mediciones fechadas están en [Evidencia y
  rendimiento](https://sebollin.github.io/lupa/articles/evidencia-y-rendimiento.html).
- **Millones de filas en memoria.**
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  y
  [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md)
  tardan minutos, no segundos: conviene perfilar una muestra o usar
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md).
  Un [`medir()`](https://sebollin.github.io/lupa/reference/medir.md)
  completo devuelve una fila por celda medida, así que su memoria crece
  con filas por columnas: `medir(detalle = "resumen")` devuelve una fila
  por métrica y objeto, con sus cuentas, y
  [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  mide dentro de la base. Las cifras medidas, con su fecha, están en
  [Evidencia y
  rendimiento](https://sebollin.github.io/lupa/articles/evidencia-y-rendimiento.html).

## 📄 Un informe en un archivo

[`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md)
reúne en un objeto el perfil, las distribuciones, las asociaciones, el
análisis temporal, una propuesta de modelo de calidad con su tablero y
un plan de limpieza;
[`reportar()`](https://sebollin.github.io/lupa/reference/reportar.md) lo
escribe en un HTML autocontenido para compartir.

![Comienzo del informe HTML autocontenido: advertencias de alcance,
resumen del perfil y el principio de la tabla de
hallazgos](reference/figures/informe-html.png)

Comienzo del informe HTML autocontenido: advertencias de alcance,
resumen del perfil y el principio de la tabla de hallazgos

``` r

analisis <- analizar(datos_operativos)
reportar(analisis, archivo = "informe-lupa.html")
```

La propuesta es una sugerencia: los dominios y los patrones aprendidos
de la misma entrega se proponen inactivos y no se miden hasta que
alguien los confirma.
[`guardar_analisis()`](https://sebollin.github.io/lupa/reference/persistir_analisis.md)
y
[`leer_analisis()`](https://sebollin.github.io/lupa/reference/persistir_analisis.md)
conservan el recorrido entero. La guía es [Explorar columnas con
`analizar()`](https://sebollin.github.io/lupa/articles/explorar-columnas.html).

## Qué no hace

`lupa` no convierte el nombre de un marco de calidad en una medición. Un
marco es una taxonomía: un factor se mide cuando los datos aportan
evidencia o cuando se declaran el requisito y la métrica que lo mide.
Esta es la cobertura de los marcos incluidos:

| Marco | Factores | Alcanzables declarando | Fuera de alcance | Los mide [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md) solo |
|----|---:|---:|---:|---:|
| AGESIC | 17 | 12 | 5 | 2 |
| CEPAL | 19 | 6 | 13 | 0 |
| ISO/IEC 25012 | 15 | 15 | 0 | 0 |

Los 13 principios de CEPAL fuera de alcance hablan del sistema
estadístico y de su proceso institucional, no de los valores de una
tabla. ISO/IEC 25012 se cubre entero cuando se declaran sus requisitos y
métricas.
[`cobertura_analisis()`](https://sebollin.github.io/lupa/reference/cobertura_analisis.md)
informa qué factores quedaron medidos; que no haya hallazgos no afirma
que los datos sean buenos.

Tampoco certifica un conjunto de datos ni inventa un puntaje global:
[`indice_calidad()`](https://sebollin.github.io/lupa/reference/indice_calidad.md)
calcula un índice sólo con los pesos que declara el proyecto. Y no
modifica la entrada: ninguna función de análisis altera la tabla que
recibe (ni sus valores, ni sus tipos, ni sus nombres, ni sus atributos),
tampoco un `data.table`. La limpieza devuelve una copia y deja el
original intacto.

## 🧭 El camino de aprendizaje

Las guías se leen en este orden, y las 13 están en el sitio. Las guías 1
a 6 viajan además con el paquete
([`vignette("lupa")`](https://sebollin.github.io/lupa/articles/lupa.md)
abre la primera); de la 7 a la 13 están sólo en el sitio.

1.  [Empezar en diez
    minutos](https://sebollin.github.io/lupa/articles/lupa.html):
    perfilar una tabla, empezar por los errores, ir de un hallazgo a sus
    filas con `clave`, leer la cobertura, guardar un informe y limpiar
    una columna en una copia.
2.  [Leer un
    perfil](https://sebollin.github.io/lupa/articles/leer-un-perfil.html):
    las severidades, qué trae cada hallazgo, los accesores, las claves,
    las contradicciones entre columnas, cómo decidir sobre los hallazgos
    para que valga en la entrega siguiente y el glosario.
3.  [Explorar columnas con
    `analizar()`](https://sebollin.github.io/lupa/articles/explorar-columnas.html):
    qué arma
    [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md)
    en una llamada, cómo se leen patrones, tipos, fechas,
    distribuciones, asociaciones y tiempo, cómo se mide a escala (el
    resumen, el semáforo y la medición dentro de una base) y cómo se
    guarda y se informa.
4.  [Estructura no
    declarada](https://sebollin.github.io/lupa/articles/estructura-no-declarada.html):
    claves candidatas, relaciones entre tablas y dependencias entre
    columnas.
5.  [El vacío por
    diseño](https://sebollin.github.io/lupa/articles/vacio-por-diseno.html):
    celdas vacías que son correctas, la señal que pide declararlas, todo
    lo que se le declara al paquete y cómo una tabla de códigos de la
    base propone qué declarar.
6.  [Limpiar con un
    plan](https://sebollin.github.io/lupa/articles/limpiar-con-un-plan.html):
    qué propone el plan, cómo se aplica sobre una copia y qué deja sin
    cubrir.
7.  [Del hallazgo a la
    métrica](https://sebollin.github.io/lupa/articles/del-hallazgo-a-la-metrica.html):
    de los hallazgos a una propuesta de métricas, que se miden, se
    agregan, se resumen con sus cuentas, se pintan con cortes declarados
    y se evalúan contra un umbral.
8.  [Marcos y modelos de
    calidad](https://sebollin.github.io/lupa/articles/marcos-y-modelos.html):
    un marco propio, métricas en tres niveles, el tablero, un índice con
    pesos declarados y los marcos incluidos.
9.  [Comparar entregas y seguir la
    calidad](https://sebollin.github.io/lupa/articles/historico-y-deriva.html):
    comparar entregas, separar un cambio real de un redondeo, qué prueba
    una muestra y qué no, la deriva de la distribución y la deriva en un
    histórico.
10. [Perfilar una
    base](https://sebollin.github.io/lupa/articles/perfilar-una-base.html):
    los dos bloques de
    [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md),
    qué trae a R cada opción, dónde queda el metadato del muestreo y
    cómo compilar el plan antes de correrlo.
11. [Colecciones](https://sebollin.github.io/lupa/articles/colecciones.html):
    perfilar las tablas de una base, leer lo que no se pudo medir, armar
    el informe de la colección y buscar relaciones entre ellas.
12. [Escala y duplicados
    aproximados](https://sebollin.github.io/lupa/articles/escala-y-duplicados.html):
    pedir la comparación aproximada, estimar su costo, saber cuándo
    entra LSH y qué recorta cada tope.
13. [Cruzar dos
    bases](https://sebollin.github.io/lupa/articles/cruzar-dos-bases.html):
    comparar una tabla de cada una de dos conexiones: perfilar cada lado
    en su motor, leer sólo las claves por bloques y medir la cobertura y
    la integridad referencial en R.

## Para usuarios avanzados

La referencia larga está en cuatro artículos del sitio, en castellano.
Lo que cambia el costo, la memoria o el significado de un resultado
también está en la ayuda de cada función, que viaja con el paquete
([`?perfilar`](https://sebollin.github.io/lupa/reference/perfilar.md),
[`?perfilar_dbi`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md),
[`?plan_perfilado_dbi`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md),
[`?detectar_duplicados_aproximados`](https://sebollin.github.io/lupa/reference/detectar_duplicados_aproximados.md)).

| Tema | Dónde |
|----|----|
| Universos y muestreo en SQL, metadatos, motores probados con versión y fecha, costos, lotes, presupuestos de memoria, consistencia entre consultas, dialectos e hilos | [Motores y escala](https://sebollin.github.io/lupa/articles/motores-y-escala.html) |
| Qué usa todas las filas y qué se muestrea, `no_aplica` y `no_disponible`, unidades y trazabilidad, numeraciones, centinelas, el vocabulario completo de hallazgos y qué se enmascara | [Alcance y cobertura](https://sebollin.github.io/lupa/articles/alcance-y-cobertura.html) |
| Bancos de evidencia, figuras de rendimiento y cifras de producción, cada una con su fecha y su reproductor | [Evidencia y rendimiento](https://sebollin.github.io/lupa/articles/evidencia-y-rendimiento.html) |
| Impresión en cualquier locale y reparación de texto mal codificado | [Codificación y locales](https://sebollin.github.io/lupa/articles/codificacion-y-locales.html) |
| Cada firma, valor por omisión y estructura de retorno | [Referencia](https://sebollin.github.io/lupa/reference/) |

Cada bloque de evidencia dice con qué se reproduce: si se regenera sin
red, si requiere un motor o si depende de un recurso descargado, con su
fecha y su suma de control ([Evidencia y
rendimiento](https://sebollin.github.io/lupa/articles/evidencia-y-rendimiento.html)).

## Cita, licencia y contribuciones

``` r

citation("lupa")
```

En una instalación desde CRAN la cita lleva el DOI que CRAN le asigna al
paquete,
[10.32614/CRAN.package.lupa](https://doi.org/10.32614/CRAN.package.lupa).
Cada versión queda además archivada en Zenodo:
[10.5281/zenodo.24117753](https://doi.org/10.5281/zenodo.24117753)
resuelve siempre a la última, y cada versión tiene allí su propio DOI
para citar una versión exacta.

Las referencias conceptuales son [Batini y Scannapieco
(2016)](https://doi.org/10.1007/978-3-319-24106-7), el [Marco de trabajo
para la Gestión de la Calidad de Datos en Gobierno Digital
v1.6](https://www.gub.uy/agencia-gobierno-electronico-sociedad-informacion-conocimiento/comunicacion/publicaciones/marco-trabajo-para-gestion-calidad-datos)
de AGESIC, el [marco de aseguramiento de la calidad de CEA/CEPAL
(2022)](https://repositorio.cepal.org/handle/11362/47464) e [ISO/IEC
25012:2008](https://www.iso.org/standard/35736.html).

La API pública de `lupa` puede cambiar antes de la 1.0; los cambios
incompatibles se anuncian en
[NEWS](https://github.com/sebollin/lupa/blob/main/NEWS.md), con una
advertencia previa siempre que se pueda. Los contratos estables son las
unidades declaradas, el alcance, el registro de auditoría y, cuando se
pide, la protección de datos personales; los detalles de implementación
y los tiempos pueden cambiar mientras esos contratos sigan siendo
ciertos.

Los errores, las propuestas y las correcciones de documentación van al
[registro de issues](https://github.com/sebollin/lupa/issues), y
[CONTRIBUTING.md](https://github.com/sebollin/lupa/blob/main/CONTRIBUTING.md)
explica cómo contribuir. `lupa` se distribuye bajo la
[GPL-3](https://www.gnu.org/licenses/gpl-3.0.html);
[`inst/COPYRIGHTS`](https://github.com/sebollin/lupa/blob/main/inst/COPYRIGHTS)
detalla el material Apache-2.0 traducido de
[`ftfy`](https://github.com/rspeer/python-ftfy), los datos MIT tomados
de [`naniar`](https://github.com/njtierney/naniar) y los derivados de la
[base de datos de Unicode](https://www.unicode.org/ucd/).
