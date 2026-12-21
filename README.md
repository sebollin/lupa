
<!-- README.md is generated from README.Rmd: edit that file and knit it with data-raw/tejer-readmes.R. -->

# lupa <a href="https://sebollin.github.io/lupa/"><img src="man/figures/logo.png" align="right" height="139" alt="lupa website" /></a>

Data profiling and quality measurement with evidence. Every result states its
scope and what it could not measure.

<!-- badges: start -->

[![R-CMD-check](https://github.com/sebollin/lupa/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/sebollin/lupa/actions/workflows/R-CMD-check.yaml)
[![Codecov test coverage](https://codecov.io/gh/sebollin/lupa/graph/badge.svg)](https://app.codecov.io/gh/sebollin/lupa)
[![Engines CI](https://img.shields.io/github/actions/workflow/status/sebollin/lupa/motores.yaml?branch=main&label=engines%20CI)](https://github.com/sebollin/lupa/actions/workflows/motores.yaml)
[![CRAN status](https://www.r-pkg.org/badges/version/lupa)](https://CRAN.R-project.org/package=lupa)
[![CRAN downloads, total and last month](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fsebollin%2Fsebollin%2Fbadges%2Flupa-descargas.en.json)](https://CRAN.R-project.org/package=lupa)
[![Dependencies](https://tinyverse.netlify.app/badge/lupa)](https://CRAN.R-project.org/package=lupa)
[![r-universe](https://sebollin.r-universe.dev/lupa/badges/version)](https://sebollin.r-universe.dev/lupa)
[![Ask DeepWiki](https://img.shields.io/badge/ask-DeepWiki-0969DA.svg)](https://deepwiki.com/sebollin/lupa)
[![DOI](https://img.shields.io/badge/DOI-10.5281%2Fzenodo.24117753-1682D4.svg)](https://doi.org/10.5281/zenodo.24117753)
[![R \>= 4.2.0](https://img.shields.io/badge/R-%E2%89%A5%204.2.0-276DC3.svg)](https://cran.r-project.org/)
[![Lifecycle: stable](https://img.shields.io/badge/lifecycle-stable-0D9786.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![License: GPL-3](https://img.shields.io/badge/license-GPL--3-blue.svg)](https://www.gnu.org/licenses/gpl-3.0.html)
[![Repo status: active](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![README en español](https://img.shields.io/badge/README-espa%C3%B1ol-2e7d32.svg)](https://github.com/sebollin/lupa/blob/main/README.es.md)
<!-- badges: end -->

## 🔎 What it does and who it is for

`lupa` examines a table or a database before you trust it. It finds what
`summary()` misses:

  - missing values disguised as `"S/D"` (*sin dato*, “no data”) or `-99`;
  - the same value written in several ways;
  - dates in mixed formats;
  - values that cannot be: dates that are not on the calendar, ages or
    coordinates out of range, codes that lost their leading zeros;
  - repeated rows and columns;
  - structure nobody declared.

It says which rows most problems are in and which checks it could not run. Then it
helps turn what was confirmed into measurements, evaluate them, clean a copy with
an editable plan and compare deliveries. It is for anyone who analyzes, produces
or publishes tabular data and needs to know how far it can be trusted.

What sets it apart:

  - **No single score.** Each contradiction comes with its type, severity and
    evidence.
  - **Every figure carries its scope**: the rows it used and whether it sampled.
  - **What could not be measured is declared**, with its reason. It never counts
    as zero.
  - **The input is never modified.**

## Installation

Install the released version from CRAN:

``` r
install.packages("lupa")
```

the development version, already built, from
[r-universe](https://sebollin.r-universe.dev/lupa):

``` r
install.packages(
  "lupa",
  repos = c("https://sebollin.r-universe.dev", "https://cloud.r-project.org")
)
```

or the same development version from GitHub:

``` r
# install.packages("pak")
pak::pak("sebollin/lupa")
```

It depends only on [`cli`](https://CRAN.R-project.org/package=cli) and
[`data.table`](https://CRAN.R-project.org/package=data.table). Suggested packages
enable specific capabilities:

  - [`DBI`](https://CRAN.R-project.org/package=DBI) with a driver
    ([`RSQLite`](https://CRAN.R-project.org/package=RSQLite),
    [`duckdb`](https://CRAN.R-project.org/package=duckdb),
    [`RPostgres`](https://CRAN.R-project.org/package=RPostgres),
    [`RMariaDB`](https://CRAN.R-project.org/package=RMariaDB),
    [`RMySQL`](https://CRAN.R-project.org/package=RMySQL) or
    [`odbc`](https://CRAN.R-project.org/package=odbc)) to profile and measure inside a database;
  - [`stringdist`](https://CRAN.R-project.org/package=stringdist) for approximate
    text comparison;
  - [`sf`](https://CRAN.R-project.org/package=sf) for geometries.

The API, the help pages, the guides and the printed output are in Spanish, and
the public names are part of the contract: the outputs below appear exactly as
`lupa` writes them. The website also has an English version of 5 guides,
under [Guides in English](https://sebollin.github.io/lupa/articles/index.html).

## ⏱ In 30 s

`datos_operativos` ships with the package: 13 rows and
10 columns with planted defects. Profile it in one call
and start with the findings of severity `error`:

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

A `columna` of `<NA>` marks a finding about the whole table, such as the
duplicate rows.

What could not be measured does not disappear. In this table the coverage has
9 rows, one for each diagnostic and column where it could not
run: the outlier search, for instance, needs more values than the table has. `cobertura(perfil)` says which ones, in which column,
why and how to resolve them:

``` r
as.data.frame(table(diagnostico = cobertura(perfil)$diagnostico), responseName = "columnas")
#>              diagnostico columnas
#> 1               outliers        4
#> 2            patron_raro        1
#> 3 proximidad_vocabulario        3
#> 4   resumen_cuantitativo        1
```

## 🗄️ Tables and databases

`perfilar()` profiles a data frame in memory. `perfilar_dbi()` profiles a table
**inside the database**: the aggregates run as SQL on the engine, and only the
rows that fit within the caps come into R. The same surface is measured against
6 real engines:

| Engine     | Version tested | R driver    |
| :--------- | :------------- | :---------- |
| DuckDB     | 1.5            | `duckdb`    |
| MariaDB    | 11             | `RMariaDB`  |
| MySQL      | 8              | `RMySQL`    |
| PostgreSQL | 9.3 and 16     | `RPostgres` |
| SQL Server | 2022           | `odbc`      |
| SQLite     | —              | `RSQLite`   |

PostgreSQL 16 and MariaDB are measured on every push
([engines CI](https://github.com/sebollin/lupa/actions/workflows/motores.yaml)),
and SQLite and DuckDB by the test suite on every CI platform; MySQL, SQL Server
and PostgreSQL 9.3, against local containers before each release. Oracle is
expected to work but has not been measured, and BigQuery is not documented.
`requisitos_motor()` says what each engine needs. The versions, the drivers and
the date of each run are in
[Motores y escala](https://sebollin.github.io/lupa/articles/motores-y-escala.html#motores-probados)
(*Engines and scale*).

## What `summary()` does not show

`summary()` describes columns one at a time. `lupa` compares representations
and cross-checks columns and rows. It returns its findings as a table: type,
severity, evidence, counts, a suggestion and traceability down to the rows.
A finding type that does not appear is a diagnostic that ran and found nothing,
or one that did not run: what did not run, and why, is in `cobertura()`.

Among the outputs of that run are:

| What it reveals                      | `tipo_hallazgo`             | Evidence (excerpt)                                          |
| ------------------------------------ | --------------------------- | ----------------------------------------------------------- |
| Missing values hidden behind codes   | `faltantes_disfrazados`     | `<blanco> (1); S/D (1)`                                     |
| Dates in mixed formats               | `formatos_fecha_mixtos`     | `%Y-%m-%d (4); %d/%m/%Y (4); ...`                           |
| Extra whitespace                     | `espacios_sobrantes`        | `1 valor; ejemplos: "web "`                                 |
| Inconsistent capitalization          | `mayusculas_inconsistentes` | `"web"; "Web"`                                              |
| Declared and inferred types disagree | `tipo_declarado_distinto`   | `Declarado: texto; inferido: fecha (0.846 compatible); ...` |
| A constant column                    | `constante`                 | `Valor: principal; frecuencia: 13`                          |
| Exact duplicate rows                 | `filas_duplicadas`          | `2 filas en grupos duplicados (1 excedente)`                |
| Repeated columns                     | `columnas_duplicadas`       | `id_registro = id_copia; comparadas sobre 13 filas`         |

The full vocabulary, with what each finding type means, grouped by family, is in the article
[Alcance y cobertura](https://sebollin.github.io/lupa/articles/alcance-y-cobertura.html#vocabulario) (*Scope and coverage*).

## How to read a profile

`severidad` (severity) is an ordered factor: `ok < sospechoso < error`.

  - `ok` records an informative condition, not an approval: a column that looks
    like an identifier is `ok`.
  - `sospechoso` (suspicious) asks for a look in context: `alta_cardinalidad`
    (high cardinality) in `codigo_usuario` suggests checking whether the column is
    free text, an identifier or a poorly normalized category.
  - `error` means that a check crossed its declared criterion. It is the only
    level worth using as an automatic gate, and only after accepting that criterion.

With `clave` (key), each finding carries the values that identify its rows, so
the case can be looked up in the source system without opening the table:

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

The warning, which says that the declared key is not unique, is part of the
answer: `datos_operativos` has a duplicated row, so no key can be unique, and
the profile records this as a `clave_no_unica` finding of severity `error`.

What could not be measured is recorded, never counted as zero. That is why an
automated check that looks for `error` must also read `cobertura()`: zero
errors with unevaluated diagnostics is not a clean profile.

Counts (rows, missing values, distinct values, exact duplicates and summaries)
use every row; patterns, types and date formats are inferred from a sample of up
to 100,000 rows (`muestra`) that does not depend on the order of the rows. The guide
[Leer un perfil](https://sebollin.github.io/lupa/articles/leer-un-perfil.html) (*Reading a profile*)
explains each column of the findings, keys, disagreements between columns and
the glossary.

## Where it fits

To summarize and plot columns there are [`skimr`](https://CRAN.R-project.org/package=skimr)
and [`DataExplorer`](https://CRAN.R-project.org/package=DataExplorer); to
diagnose a table and write up its report, [`dlookr`](https://CRAN.R-project.org/package=dlookr)
and [`dataReporter`](https://CRAN.R-project.org/package=dataReporter); to evaluate
rules that someone has already written, [`validate`](https://CRAN.R-project.org/package=validate),
[`pointblank`](https://CRAN.R-project.org/package=pointblank), [`assertr`](https://CRAN.R-project.org/package=assertr)
and [`dataquieR`](https://CRAN.R-project.org/package=dataquieR). `lupa` works on the stretch before the
rule and on the one after it: it finds what no rule names yet, proposes what to
measure without built-in thresholds and, once a rule is confirmed, measures it
with its scope, cleans a copy and compares deliveries. It is meant to be used
alongside those packages, not instead of them.

## Function map

| Task                                                               | Main functions                                                                                                                                                                                             | Guide                                                                                                                                                                                               |
| ------------------------------------------------------------------ | ---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | --------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| Look at a table for the first time                                 | `perfilar()`, `hallazgos()`, `columnas()`, `cobertura()`                                                                                                                                                   | [Empezar en diez minutos](https://sebollin.github.io/lupa/articles/lupa.html), [Leer un perfil](https://sebollin.github.io/lupa/articles/leer-un-perfil.html)                                       |
| Decide on findings and have the decision hold in the next delivery | `identificar_hallazgos()`, `decidir_hallazgos()`, `guardar_decisiones()`, `leer_decisiones()`, `aplicar_decisiones()`                                                                                      | [Leer un perfil](https://sebollin.github.io/lupa/articles/leer-un-perfil.html)                                                                                                                      |
| Explore columns and share the result                               | `analizar()`, `distribucion_valores()`, `detectar_asociaciones()`, `analizar_tiempo()`, `reportar()`, `guardar_analisis()`                                                                                 | [Explorar columnas con `analizar()`](https://sebollin.github.io/lupa/articles/explorar-columnas.html)                                                                                               |
| Find structure and legitimately empty cells                        | `detectar_claves()`, `sugerir_clave()`, `detectar_relaciones()`, `detectar_dependencias()`, `detectar_discordancias()`, `perfilar_por()`                                                                   | [Estructura no declarada](https://sebollin.github.io/lupa/articles/estructura-no-declarada.html), [El vacío por diseño](https://sebollin.github.io/lupa/articles/vacio-por-diseno.html)             |
| Clean without touching the original                                | `planificar_limpieza()`, `guiar_limpieza()`, `aplicar()`; the `reparar_codificacion` strategy for mis-encoded text                                                                                         | [Limpiar con un plan](https://sebollin.github.io/lupa/articles/limpiar-con-un-plan.html)                                                                                                            |
| Define, measure and evaluate quality                               | `proponer_modelo()`, `marco_calidad()`, `metrica()`, `modelo()`, `medir()`, `medir_dbi()`, `plan_medicion_dbi()`, `conformidad_dbi()`, `agregar()`, `evaluar()`, `tablero_calidad()`, `semaforo_calidad()` | [Del hallazgo a la métrica](https://sebollin.github.io/lupa/articles/del-hallazgo-a-la-metrica.html), [Marcos y modelos de calidad](https://sebollin.github.io/lupa/articles/marcos-y-modelos.html) |
| Compare deliveries and track quality over time                     | `comparar_perfiles()`, `comparar_equivalencia()`, `historico_calidad()`, `detectar_deriva_calidad()`                                                                                                       | [Comparar entregas y seguir la calidad](https://sebollin.github.io/lupa/articles/historico-y-deriva.html)                                                                                           |
| Profile a database or a collection of tables                       | `perfilar_dbi()`, `plan_perfilado_dbi()`, `requisitos_motor()`, `coleccion()`, `perfilar_coleccion()`, `detectar_tablas_codigos()`, `ausencias_desde_propuesta()`                                          | [Perfilar una base](https://sebollin.github.io/lupa/articles/perfilar-una-base.html), [Colecciones](https://sebollin.github.io/lupa/articles/colecciones.html)                                      |
| Find approximate duplicates                                        | `detectar_duplicados_aproximados()`, `estimar_costo()`                                                                                                                                                     | [Escala y duplicados aproximados](https://sebollin.github.io/lupa/articles/escala-y-duplicados.html)                                                                                                |

The [reference](https://sebollin.github.io/lupa/reference/) documents every function.

## Profiling a database: what comes into R

`perfilar_dbi()` returns two blocks: `resumen_tabla`, with the aggregates that
the engine computes in SQL, and `perfil_muestra`, the row-level profile of what
is read into R. By default the aggregates use the whole table and the row-level
profile tries to bring in **all** the rows that fit within the caps: it is not a
cheap sample.

``` r
con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
DBI::dbWriteTable(con, "eventos", datos_operativos)
en_la_base <- perfilar_dbi(con, "eventos")
names(en_la_base)
#> [1] "resumen_tabla"  "perfil_muestra"
```

| Option                                                  | SQL aggregates over                  | Brings rows into R?                                    |
| ------------------------------------------------------- | ------------------------------------ | ------------------------------------------------------ |
| Default: `universo = "tabla_completa"`, `muestra = Inf` | the whole table                      | Yes: all that fit within the cell and byte caps        |
| `muestra = n`                                           | the whole table                      | Yes, up to `n`: it bounds the read, not the aggregates |
| `universo = "muestra_motor"`, `muestra_motor = n`       | up to `n` rows sampled by the engine | Yes, the rows effectively materialized after the caps  |
| `bloque_muestra = "solo_agregados"`                     | whatever `universo` says             | No: aggregates only, no row-level findings             |

With `orden_muestra`, a `muestra = n` read can be reproduced; without it too, if the
catalog guarantees a key or one is declared with `clave =`. Otherwise it gets the first
rows the engine returns, in an order SQL does not guarantee. What was read into R is described in `perfil_muestra$meta$origen_dbi$muestreo`;
`resumen_tabla$meta$muestreo` exists only with `universo = "muestra_motor"`. There
is no snapshot: `resumen_tabla$meta$snapshot` is `FALSE`, because each aggregate
is measured in its own query and the table can change from one query to the next.
`resumen_tabla$meta$estabilidad` says whether it changed during the read, and
with which check: the engine’s modification counter where there is one, and
otherwise the row count and the maximum of a key.

The tested engines are DuckDB, MariaDB, MySQL, PostgreSQL, SQL Server and SQLite. The step-by-step walkthrough is
in [Perfilar una base](https://sebollin.github.io/lupa/articles/perfilar-una-base.html)
(*Profiling a database*).

## ⚠️ Limits to know before a large run

  - **Sample caps.** What is read into R, or sampled within R, stops at
    1,000,000 cells (`max_celdas_muestra`) and 512 MiB (`max_bytes_muestra`),
    and the cut is recorded in `cobertura()` together with the cap that triggered it ([Motores y escala](https://sebollin.github.io/lupa/articles/motores-y-escala.html#topes)).
    In `muestra_motor`, each `dbFetch(n)` is sized with a conservative maximum
    row size. Long text is requested as length and MD5 summary, so its
    content cannot make a fetch exceed that bound; unknown types are probed one
    row at a time. It records requested and effective rows, the measured size
    and the real fraction before returning the profile.
  - **Whole-table counts.** Besides the aggregates, `perfilar_dbi()` asks the
    engine for the exact duplicate rows of the whole table and, when the read into
    R covers only part of it, for the disguised missing values of each column.
    Each count is one more pass over the table: with many columns, or on
    PostgreSQL before 13, where the count sorts so as not to use up the server’s
    memory, a profile can take longer than with lupa 0.1.2. `plan_perfilado_dbi()`
    lists those queries before anything runs. `cuentas_tabla_entera = FALSE`, in
    both functions, skips the two counts: `resumen_tabla$meta$duplicados_exactos`
    is then `no_solicitado`, the summary has no `n_faltantes_disfrazados`, and
    `perfil_muestra` still counts those in the rows it read.
  - **Cost policy.** In `perfilar_dbi()`, `politica_costo = "todas"` (the
    default) computes the mode and the median in every column; `"por_cardinalidad"` skips
    the mode where the proportion of distinct values reaches `umbral_cardinalidad` (0.5),
    and `plan_perfilado_dbi()` shows the queries before running them ([Motores y escala](https://sebollin.github.io/lupa/articles/motores-y-escala.html#politica-de-costo)).
  - **Approximate duplicates.** They are off by default. `detectar_duplicados_aproximados()`
    runs an exact comparison of up to 50,000,000 pairs (`max_pares`). With the
    default strategy (`"auto"`), no sample and that cap, more than 10,000 rows
    take it to MinHash/LSH, which can miss pairs and says so (candidates,
    bands and the collision guarantee); with a lower `max_pares` or a sample it
    stays with the exact or sampled comparison, and `estrategia = "lsh"` forces it.
    `estimar_costo()` anticipates the switch ([Escala y duplicados aproximados](https://sebollin.github.io/lupa/articles/escala-y-duplicados.html)).
  - **Wide tables.** From 100,000 cells up, an interactive session
    gets a notice of how long `perfilar()` may take; the estimate relies on a
    code reference (5,000 cells per second), set below the slowest
    wide-table measurement, with numeric and categorical columns and with identical
    columns of text codes; the dated measurements are in [Evidencia y rendimiento](https://sebollin.github.io/lupa/articles/evidencia-y-rendimiento.html).
  - **Millions of rows in memory.** `perfilar()` and `analizar()` take minutes, not
    seconds: profile a sample or use `perfilar_dbi()` instead. A complete `medir()`
    returns one row per measured cell, so its memory grows with rows times
    columns: `medir(detalle = "resumen")` returns one row per metric and object
    with its counts, and `medir_dbi()` measures inside the database. The measured figures,
    with their dates, are in [Evidencia y rendimiento](https://sebollin.github.io/lupa/articles/evidencia-y-rendimiento.html) (*Evidence and performance*).

## 📄 A report in a single file

`analizar()` gathers the profile, the distributions, the associations and the
temporal analysis into one object, together with a proposed quality model, its
dashboard and a cleaning plan; `reportar()` writes it all to a self-contained
HTML file for sharing.

![Top of the self-contained HTML report: scope warnings, the profile summary and the start of the findings table](man/figures/informe-html.png)

``` r
analisis <- analizar(datos_operativos)
reportar(analisis, archivo = "informe-lupa.html")
```

The proposal is only a suggestion: domains and patterns learned from the same
delivery are proposed as inactive and are not measured until someone confirms them.
`guardar_analisis()` and `leer_analisis()` save and restore the whole analysis. The guide
is [Explorar columnas con `analizar()`](https://sebollin.github.io/lupa/articles/explorar-columnas.html) (*Exploring columns with `analizar()`*).

## What it does not do

`lupa` does not turn the name of a quality framework into a measurement. A
framework is a taxonomy: a factor is measured when the data provide evidence for
it or when the requirement and the metric that measures it are declared. This is
the coverage of the included frameworks:

| Framework     | Factors | Reachable by declaring | Out of scope | Measured by `perfilar()` alone |
| ------------- | ------: | ---------------------: | -----------: | -----------------------------: |
| AGESIC        |      17 |                     12 |            5 |                              2 |
| CEPAL         |      19 |                      6 |           13 |                              0 |
| ISO/IEC 25012 |      15 |                     15 |            0 |                              0 |

The 13 CEPAL principles that are out of scope concern the
statistical system and its institutional process, not the values in a
table. ISO/IEC 25012 is fully covered once its requirements and metrics are
declared. `cobertura_analisis()` reports which factors were measured; the
absence of findings is not a claim that the data are good.

Nor does it certify a dataset or invent a global score:
`indice_calidad()` computes an index only from the weights the project declares.
And it does not modify the input: no analysis function alters the table it
receives (not its values, types, names or attributes), not even a
`data.table`. Cleaning returns a copy and leaves the original intact.

## 🧭 The learning path

The guides are meant to be read in this order, and all 13 are on the website.
Guides 1 to 6 also ship with the package (`vignette("lupa")` opens the first
one); 7 to 13 are on the website only.

1.  [Empezar en diez minutos](https://sebollin.github.io/lupa/articles/lupa.html) (*Getting started in ten minutes*): profile a table, start with the errors, go from a finding to its rows with `clave`, read the coverage, save a report and clean a column in a copy.
2.  [Leer un perfil](https://sebollin.github.io/lupa/articles/leer-un-perfil.html) (*Reading a profile*): the severities, what each finding carries, the accessors, keys, contradictions between columns, how to decide on findings so the decision holds in the next delivery, and the glossary.
3.  [Explorar columnas con `analizar()`](https://sebollin.github.io/lupa/articles/explorar-columnas.html) (*Exploring columns with `analizar()`*): what `analizar()` builds in a single call; how to read patterns, types, dates, distributions, associations and time; how to measure at scale, with the summary, the traffic light and inside a database; and how to save and report the result.
4.  [Estructura no declarada](https://sebollin.github.io/lupa/articles/estructura-no-declarada.html) (*Undeclared structure*): candidate keys, relationships between tables and dependencies between columns.
5.  [El vacío por diseño](https://sebollin.github.io/lupa/articles/vacio-por-diseno.html) (*Empty by design*): empty cells that are correct, the signal that asks for them to be declared, everything else that can be declared to the package and how a code table in the database proposes what to declare.
6.  [Limpiar con un plan](https://sebollin.github.io/lupa/articles/limpiar-con-un-plan.html) (*Cleaning with a plan*): what the plan proposes, how it is applied to a copy and what it leaves uncovered.
7.  [Del hallazgo a la métrica](https://sebollin.github.io/lupa/articles/del-hallazgo-a-la-metrica.html) (*From finding to metric*): from findings to a proposed set of metrics, which are measured, aggregated, summarized with their counts, colored with declared cuts and evaluated against a threshold.
8.  [Marcos y modelos de calidad](https://sebollin.github.io/lupa/articles/marcos-y-modelos.html) (*Quality frameworks and models*): a custom framework, metrics at three levels, the dashboard, an index with declared weights and the included frameworks.
9.  [Comparar entregas y seguir la calidad](https://sebollin.github.io/lupa/articles/historico-y-deriva.html) (*Comparing deliveries and tracking quality*): compare deliveries, tell a real change from a rounding difference, what a sample can and cannot prove, drift in the distribution, and drift in a history.
10. [Perfilar una base](https://sebollin.github.io/lupa/articles/perfilar-una-base.html) (*Profiling a database*): the two blocks of `perfilar_dbi()`, what each option brings into R, where the sampling metadata is kept and how to compile the plan before running it.
11. [Colecciones](https://sebollin.github.io/lupa/articles/colecciones.html) (*Collections*): profile the tables of a database, read what could not be measured, build the collection report and look for relationships between them.
12. [Escala y duplicados aproximados](https://sebollin.github.io/lupa/articles/escala-y-duplicados.html) (*Scale and approximate duplicates*): request the approximate comparison, estimate its cost, know when LSH takes over and what each cap trims.
13. [Cruzar dos bases](https://sebollin.github.io/lupa/articles/cruzar-dos-bases.html) (*Crossing two databases*): compare a table from each of two connections: profile each side in its engine, read only the keys in blocks and measure coverage and referential integrity in R. Also in English: [Crossing two databases](https://sebollin.github.io/lupa/articles/crossing-two-databases.html).

## For advanced users

The detailed reference lives in four articles on the website, in Spanish;
[Engines and scale](https://sebollin.github.io/lupa/articles/engines-and-scale.html)
is the English version of the first one.
Whatever changes the cost, the memory use or the meaning of a result is also in
the help page of each function, which ships with the package (`?perfilar`, `?perfilar_dbi`,
`?plan_perfilado_dbi`, `?detectar_duplicados_aproximados`).

| Topic                                                                                                                                                                                | Where                                                                                            |
| ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ | ------------------------------------------------------------------------------------------------ |
| Universes and sampling in SQL, metadata, tested engines with version and date, costs, batches, memory budgets, consistency across queries, dialects and threads                      | [Motores y escala](https://sebollin.github.io/lupa/articles/motores-y-escala.html)               |
| What uses every row and what is sampled, `no_aplica` and `no_disponible`, units and traceability, sequential numberings, sentinels, the full finding vocabulary and what gets masked | [Alcance y cobertura](https://sebollin.github.io/lupa/articles/alcance-y-cobertura.html)         |
| Evidence benchmarks, performance figures and figures from production data, each with its date and its reproducer                                                                     | [Evidencia y rendimiento](https://sebollin.github.io/lupa/articles/evidencia-y-rendimiento.html) |
| Printing in any locale and repairing mis-encoded text                                                                                                                                | [Codificación y locales](https://sebollin.github.io/lupa/articles/codificacion-y-locales.html)   |
| Every signature, default value and return structure                                                                                                                                  | [Reference](https://sebollin.github.io/lupa/reference/)                                          |

Each piece of evidence states how it is reproduced: whether it regenerates
offline, needs a database engine or depends on a downloaded resource, with its
date and checksum ([Evidencia y rendimiento](https://sebollin.github.io/lupa/articles/evidencia-y-rendimiento.html)).

## Citation, license and contributing

``` r
citation("lupa")
```

For a CRAN installation the entry carries the package DOI assigned by CRAN,
[10.32614/CRAN.package.lupa](https://doi.org/10.32614/CRAN.package.lupa).
Every release is also archived on Zenodo:
[10.5281/zenodo.24117753](https://doi.org/10.5281/zenodo.24117753) always
resolves to the latest version, and each version has its own DOI there for
citing an exact release.

The conceptual references are [Batini and Scannapieco (2016)](https://doi.org/10.1007/978-3-319-24106-7),
the [Data Quality Management Framework for Digital Government v1.6](https://www.gub.uy/agencia-gobierno-electronico-sociedad-informacion-conocimiento/comunicacion/publicaciones/marco-trabajo-para-gestion-calidad-datos)
by AGESIC, the [CEA/CEPAL quality assurance framework (2022)](https://repositorio.cepal.org/handle/11362/47464)
and [ISO/IEC 25012:2008](https://www.iso.org/standard/35736.html).

The public API of `lupa` may change before 1.0; breaking changes are
announced in [NEWS](https://github.com/sebollin/lupa/blob/main/NEWS.md), with a deprecation warning
first whenever possible. The stable contracts are the declared units, the
scope, the audit log and, when it is requested, the protection of personal data; implementation
details and timings may change as long as those contracts still hold.

Bugs, proposals and documentation fixes go to the
[issue tracker](https://github.com/sebollin/lupa/issues), and
[CONTRIBUTING.md](https://github.com/sebollin/lupa/blob/main/CONTRIBUTING.md) explains how to contribute. `lupa` is released
under the [GPL-3](https://www.gnu.org/licenses/gpl-3.0.html); [`inst/COPYRIGHTS`](https://github.com/sebollin/lupa/blob/main/inst/COPYRIGHTS)
details the Apache-2.0 material translated from [`ftfy`](https://github.com/rspeer/python-ftfy),
the MIT data taken from [`naniar`](https://github.com/njtierney/naniar) and the data derived
from the [Unicode Character Database](https://www.unicode.org/ucd/).
