## Resubmission

This is a resubmission of 0.1.3. I withdrew the first submission (sources
`6040d773`, sent on 2026-12-18) the same day, before it was reviewed, and the
cancellation was confirmed. That day a user reported that `perfilar_dbi()`
could not profile a SQL Server table read through RJDBC. I reproduced it with
that submission and with 0.1.2: RJDBC's `dbListFields()` sends
`SELECT * FROM t LIMIT 0`, which SQL Server rejects, and the user saw
`attempt to set an attribute on NULL`. The columns are now listed with a
zero-row query that is valid in every engine, and a `bit` column read through
RJDBC is profiled as logical, as it is through ODBC. On that user's production
SQL Server, read through RJDBC, `perfilar_dbi()` now profiles the table; 0.1.2
still fails there.

Besides that fix, the sources got the corrections below. 0.1.2 and this
version were run side by side again on the same eleven production tables, with
no figure against 0.1.2; the condition of columns missing together, the last
documentation corrections and the correction for cells marked UTF-8 (the first
item below) came after that run.

* Cells marked UTF-8 whose bytes are not valid UTF-8, which a latin-1 CSV read
  with the defaults of `readr::read_csv()` or with `read.csv(encoding = "UTF-8")`
  leaves, are treated as unreadable, as unmarked ones already were. With
  `proteger_datos_personales = TRUE`, `perfilar()`, `perfilar_por()` and
  `detectar_duplicados_aproximados()` stopped with "input string 1 is invalid
  UTF-8" on them in the withdrawn submission, while 0.1.2 profiled the same
  table; they now finish, and the text actions of `aplicar()` leave those cells
  as they are instead of failing.
* `comparar_perfiles()`: a value pattern that one side only saw in its sample
  is reported as changed, not as appeared or disappeared, unless the counts
  prove it.
* `perfilar_dbi()`: on PostgreSQL up to 12 the mode is counted by sorting
  rather than by grouping in memory, and the new
  `cuentas_tabla_entera = FALSE` leaves out the two counts that read the whole
  table.
* Type inference: declared missing-value strings no longer decide the type of
  a column, and numbers followed by the same unit are read as quantities.
* Columns that are missing together: the column that decides where a block is
  missing is published only when it explains at least 99 % of the block's
  rows, when it is not an identifier, and when it does not contradict another
  block.
* Documentation: statements in the help pages, the README and the NEWS file
  that did not match the code were corrected.

The NEWS file has each change.

## Update

This is an update from 0.1.2, published on 2026-11-17. It corrects values that
0.1.2 publishes wrong, a crash that 0.1.2 can also have, and the speed of the
most common calls. Before submitting, 0.1.2 and this version were run side by
side on eleven tables of production databases (PostgreSQL and SQL Server, up to
4.5 million rows and 79 columns), and none of the figures this version
publishes on those tables goes against 0.1.2; the first correction below was
found on public open-data tables. The NEWS file opens with what can give a
different result on the same data. The changes a user is most likely to meet:

* **A crash.** A column with three or more very long texts that start the same
  way (the geometries written as `MULTIPOLYGON (((...` of many open-data tables)
  made `perfilar()` end the R session, in 0.1.2 too: `order(method = "radix")`
  exhausts the C stack with them, and `tryCatch()` cannot catch it. Such texts
  are now ordered by pieces, with the same result.
* **Unsigned integers read as negative numbers.** An `INT UNSIGNED` column read
  with RMariaDB, and a PostgreSQL `oid`, came out negative from 2^31 on in the
  minimum, the mode and the sample profile.
* **Text columns left out of the sample.** On a MariaDB server, every `latin1`
  column was missing from the sample profile, because the server rejected the
  package's own query.
* **Length of long texts.** A text of more than 10,000 characters was published
  with `longitud_maxima = 61`, the length of an internal marker.
* **A valid 999 reported as a missing value.** In an integer key that repeats,
  such as a customer number in an order table, `999` was reported as a
  disguised missing value.
* **Declared missing-value codes** are now applied by the statistics that the
  database computes, which 0.1.2 did not do and said so.
* **Speed.** On tables larger than the profiling sample, `perfilar()` takes 1 %
  to 32 % less time than 0.1.2 (`benchmark/medir_costo_huella.R` in the
  repository); a column of 64-bit integers is no longer turned into text one
  value at a time. `perfilar_dbi()` now also counts, by default, duplicate rows
  and disguised missing values over the whole table, and on the largest
  production tables it took up to 1.4 times as long as 0.1.2;
  `cuentas_tabla_entera = FALSE` leaves those two counts out.

New in this version: `medir_dbi()` measures quality metrics inside the
database; `perfilar_dbi()` counts exact duplicate rows and disguised missing
values over the whole table; and `comparar_perfiles()` accepts the objects
returned by `perfilar_dbi()`.

<!-- RELOJ:INICIO -->
On win-builder the check time is 506 s on R-devel, 544 s on R release and
601 s on R oldrelease, each with `Status: 1 NOTE` (the URLs listed below);
0.1.2 took 567 s and 547 s on R-devel and R release. `checking R code for
possible problems` grows with the amount of code (255 s on R-devel), and the
tests that run on CRAN were reduced to compensate: 78 s on R-devel, against
118 s for 0.1.2. These times move with the load of the service: on 2026-12-19
an intermediate build of these sources took 682 and 877 s on R release and 815
and 844 s on R-devel; in the second run every timed step took 1.6 to 1.9 times
as long as on 2026-12-18, `checking R code` included (440 s on R-devel), while
the same checks on this machine did not change.
<!-- RELOJ:FIN -->

## R CMD check results

0 errors | 0 warnings | 1 note

* The incoming check lists URLs that refuse automated clients or did not answer
  (see below); none of them is wrong or dead.

The sources submitted are those of `8e64090df80d44d776f6addc83989a6d0e65d757`.

A local run additionally reports `Skipping checking HTML validation: no command
'tidy' found`, which is a property of that machine: the win-builder runs, which
have `tidy`, report `checking HTML version of manual ... OK`.

### Installed size

<!-- TAMANO:INICIO -->
The local Linux check reports `installed size is 10.8Mb`, of which `R` is
8.8Mb; R 4.6 reports it as INFO, and the R 4.2.0 container as a NOTE. On
win-builder, `checking installed package size` is `OK` on R-devel, R release and
R oldrelease. For 0.1.2 the local check reported 6.3Mb.
<!-- TAMANO:FIN -->

The package has no compiled code. The R directory is the byte-compiled code:
about 158,000 lines of code (90,000 in 0.1.2), 101 exported functions and 47 S3
methods. It grew with the database side (`medir_dbi()`, `conformidad_dbi()`, the
whole-table counts of `perfilar_dbi()` in six engines) and with the checks that
compare deliveries. The rest is mostly the help pages and the 6 vignettes.

### URLs that the incoming check may flag

`checking CRAN incoming feasibility` reaches the network, and some publishers
refuse automated clients. None of these addresses is wrong or dead; each is the
publisher's own page for what the package cites or links to:

* `https://www.iso.org/standard/35736.html`,
  `https://www.iso.org/standard/31531.html` and
  `https://www.iso.org/iso-3166-country-codes.html` (ISO/IEC 25012, ISO/IEC 7064
  and ISO 3166) answer `403` to non-browser clients.
* `https://repositorio.cepal.org/handle/11362/47464` (the CEPAL data quality
  framework that `marco_cepal()` declares) answers `403` to non-browser clients,
  with and without a browser user agent.
* `https://doi.org/10.1109/SEQUEN.1997.666900` (Broder, 1997) resolves to IEEE
  Xplore, which answers `202 Accepted` to an automated client.
* `https://deepwiki.com/sebollin/lupa` (the target of the DeepWiki badge in
  `README.md`, a generated wiki of the repository) answers `429 Too Many
  Requests` to automated clients; the three win-builder runs report it.
* `https://orcid.org/0009-0009-9068-0276` (the maintainer's ORCID, in
  `Authors@R`) answered `403` to the R oldrelease run on win-builder.

## Notes for the reviewer

* Language: the help pages, the vignettes and the messages are in Spanish
  (`Language: es`); the Title, the Description, `README.md` and this letter
  are in English. Argument names that matter for the policies: `archivo` is
  the file, `sobrescribir` is overwrite and `nucleos` is the number of cores.
  `reportar()` writes to `tempfile()` by default; `guardar_historico()` and
  `guardar_analisis()` have no default path and do not overwrite an existing
  file unless `sobrescribir = TRUE`; `nucleos` defaults to
  `getOption("lupa.nucleos", 2L)`.
* Acronyms in the Description: AGESIC, CEA and CEPAL are the Spanish acronyms
  of the Uruguayan Agency for Electronic Government and Information and
  Knowledge Society, of the Statistical
  Conference of the Americas and of the Economic Commission for Latin America
  and the Caribbean (ECLAC in English). The Description gives the full name of
  each institution in English and says that the acronyms are Spanish.
* Third-party material: `R/reparacion-texto.R` translates to R the byte
  tables, character categories, regular expressions and repair functions of
  ftfy 6.3.1 (Apache-2.0, copyright Robyn Speer), and seven test fixtures are
  data exported from it; the exported `sentinelas_naniar` and the default
  missing-value strings reproduce the lists of naniar 1.1.0 (MIT, copyright
  Nicholas Tierney). Both are listed in `Authors@R` as `ctb` and `cph`. New in
  this version: the script and normalization tables used to read text come
  from the Unicode Character Database (Unicode License v3, copyright Unicode,
  Inc.). The `Copyright` field says what each holds, and `inst/COPYRIGHTS`
  reproduces the three notices.
* Random numbers: the functions in `R/` do not use R's random number
  generator and do not read or write `.Random.seed`. The MinHash family and
  the sample of the cost estimate come from a deterministic 32-bit integer
  hash.
* Global state: every `options()` and `Sys.setlocale()` change is undone on
  exit (`.fijar_numerica_c()` registers its `on.exit()` in the caller's frame).
  A user-supplied applicability rule is evaluated between a snapshot and a
  restore of `options()`, `TZ` and the locale, so that a rule that changes them
  leaves the session as it was. The `par()` calls in `R/agregacion.R` and
  `R/acumuladores-bloques.R` are local helpers, not `graphics::par()`. `<<-` is
  only used inside closures. `cat()` and `print()` are only used in print
  methods and their internal helpers; progress bars come from cli's progress
  API, and all other output is a message or a warning condition. In an
  interactive session, `elegir_clave()`, `guiar_limpieza()` and the
  approximate-duplicate detection can ask a question with `readline()` or
  `utils::menu()`; in a non-interactive session none of them does.
* Parallelism: `nucleos` defaults to `getOption("lupa.nucleos", 2L)`; examples,
  vignettes and tests use at most two cores.
* The dependencies are the same as in 0.1.2 (Imports: cli and data.table). New
  exported functions: `medir_dbi()`, `plan_medicion_dbi()`, `conformidad_dbi()`,
  `semaforo_calidad()`, `detectar_tablas_codigos()`, `identificar_hallazgos()`,
  `decidir_hallazgos()`, `guardar_decisiones()`, `leer_decisiones()`,
  `aplicar_decisiones()` and `ausencias_desde_propuesta()`, each with a
  runnable example and a documented value.

## Test environments

<!-- MATRIZ:INICIO -->

<!-- GENERATED by notas-desarrollo/matriz-carta.sh from the logs of 8e64090d.
     Do not edit by hand: it is regenerated. -->

**Sources: `8e64090df80d44d776f6addc83989a6d0e65d757`.**

| environment | result | log |
| --- | --- | --- |
| local, `_R_CHECK_DEPENDS_ONLY_=true` `--as-cran` | Status: 2 NOTEs | `verificacion/2026-12-22/check-depends-only.log` |
| local, `_R_CHECK_CRAN_INCOMING_=false` `--no-manual` | Status: OK | `verificacion/2026-12-22/check-sin-incoming.log` |
| local, container R 4.2.0 (the declared minimum) | Status: 1 ERROR, 1 WARNING, 4 NOTEs | `verificacion/2026-12-22/contenedor-4.2.0.log` |
| full test suite inside the R 4.2.0 container | [ FAIL 0 \| WARN 0 \| SKIP 417 \| PASS 79472 ] | `verificacion/2026-12-22/contenedor-4.2.0-suite.log` |
| local revalidation, all nine steps | Revalidacion local en verde | `verificacion/2026-12-22/revalidacion-completa.log` |
| engine matrix against real engines | motores medidos: 7 de 7 | `verificacion/2026-12-22/matriz-motores.log` |
| utility battery (recall and precision) | bateria: recall 26 de 26 columnas \| falsos positivos no explicados: 0 | `verificacion/2026-12-22/bateria-utilidad.log` |
| GitHub Actions, 4 platforms | platforms with Status: OK: 4 of 4; FAIL 0 \| WARN 0 on all of them; PASS from 81536 to 81599 | `verificacion/2026-12-22/actions-plataformas.log` |
| GitHub Actions, macOS (deps without pak) | Status: OK | `verificacion/2026-12-22/actions-macos.log` |
| R-hub v2, Linux (R-devel) | Status: OK | `verificacion/2026-12-22/rhub-linux.log` |
| R-hub v2, Windows (R-devel) | Status: OK | `verificacion/2026-12-22/rhub-windows.log` |
| R-hub v2, macOS x86_64 (R-devel) | Failed to install qpdf | `verificacion/2026-12-22/rhub-macos.log` |
| win-builder release | Status: 1 NOTE | `verificacion/2026-12-22/winbuilder-release.log` |
| win-builder devel | Status: 1 NOTE | `verificacion/2026-12-22/winbuilder-devel.log` |

> The container's `WARNING` and `ERROR` come from two consecutive
> steps: `checking PDF version of manual` reports the `WARNING`, and
> `checking PDF version of manual without index` reports
> the `ERROR`. The log names the cause inside the second one: that
> image has no LaTeX — `texi2dvi script/program not available` and
> `pdflatex is not available`. Its four NOTEs are the incoming check
> with the URLs listed above, the installed size discussed above,
> "unable to verify current time", which R reports when its time service
> does not answer, and the `lupa-manual.tex` left by the failed PDF build.
> The `ERROR` and the `WARNING` are properties of the image and not of
> the package —the suite inside it reports `FAIL 0`— and they are stated
> here rather than left for you to find.
>
> The R-hub macOS x86_64 row **is not a result about the package**: the
> check never ran there. The runner could not install R-devel itself —
> `Failed to install qpdf`, from Homebrew — before the package was
> downloaded. macOS with R-release **is** measured, in the GitHub Actions
> row. The row is left written rather than omitted.
>
> Three cells quote, verbatim, the wording of the local tool that wrote
> that log; they are reproduced rather than paraphrased, so that the cell
> and its log say the same thing.
>
> **How each row is anchored.** The local rows and the container row carry
> the checksum of the tarball they measured, and the matrix refuses the row
> unless that tarball's sources match the declared commit, ignoring only the
> `Packaged:` stamp. They come from three runs —the revalidation, the
> container and the check without incoming checks—, each of which builds its
> own tarball from the commit, and the rows of one run must share it. The
> external rows cannot: their tarball is built
> by the service from the pushed commit and never exists here. Those rows
> are anchored by commit alone and say so in their own log; writing them a
> checksum derived from the commit would restate the commit under another
> name, which is the false assurance this check exists to prevent.
>
> The external-service rows are filled in by reading each run's own
> `00check.log`, **not** its conclusion nor the time its notice arrived.

<!-- MATRIZ:FIN -->

## Tests on CRAN

The full test suite runs on continuous integration, including macOS on arm64,
and on R-hub, where `NOT_CRAN` is `true`. To keep the check within CRAN's time,
most test files skip on CRAN with `testthat::skip_on_cran()`, and
`tests/testthat.R` passes `test_check()` a `filter` that leaves out the files
whose first statement is that skip, so that they are not parsed either. In
CRAN's configuration (all Suggests installed, `NOT_CRAN` unset) 163 of the 911
test files in the tarball run, with 1,786 assertions. Among them are the tests
that cover profiling, the cleaning plan and its application, the HTML report,
the package data, the `integer64` guard, and the locale and date tests. Examples
and vignettes run on CRAN. Two vignette chunks are shown but not evaluated: they
call the interactive helpers `elegir_clave()` and `guiar_limpieza()`, which wait
for an answer.

<!-- TIEMPOS:INICIO -->

<!-- GENERATED by notas-desarrollo/matriz-carta.sh from the logs of 8e64090d.
     Do not edit by hand: it is regenerated. -->

| environment | `Running 'testthat.R'` | log |
| --- | ---: | --- |
| win-builder, R release | [83s] | `verificacion/2026-12-22/winbuilder-release.log` |
| win-builder, R-devel | [78s] | `verificacion/2026-12-22/winbuilder-devel.log` |
| this machine, Suggests installed, `--as-cran` | [36s/36s] | `verificacion/2026-12-22/check-granja.log` |
| this machine, `_R_CHECK_DEPENDS_ONLY_=true --as-cran` | [30s/30s] | `verificacion/2026-12-22/check-depends-only.log` |

| the suite behind those runs | result | log |
| --- | ---: | --- |
| full suite, this machine | BLOQUES: 6361 FALLOS: 0 ERROR: 0 SKIP: 19 PASS: 108077 | `verificacion/2026-12-22/revalidacion-completa.log` |

> These figures are **not** a guarantee about your machines: they are what
> each run's own log reports, and they move with the load of the machine
> that produced them. The local one is compared against a declared ceiling
> by the revalidation, so it cannot grow unnoticed.

<!-- TIEMPOS:FIN -->

## Reverse dependencies

lupa has no reverse dependencies on CRAN (checked on 2026-12-22 with
`tools::package_dependencies(reverse = TRUE, which = "all")`).
