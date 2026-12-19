# Perfilar una tabla dentro de una base de datos DBI

Perfila una tabla sin traerla entera a R y devuelve dos bloques. En
`resumen_tabla`, el motor calcula en SQL los agregados de cada columna
(conteos, rango, distintos, moda, mediana) y las filas repetidas; en
`perfil_muestra`, las filas que caben en `max_celdas_muestra` y
`max_bytes_muestra` se leen a R y se perfilan con
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md).
Por omisión los agregados recorren la tabla entera y la lectura intenta
traer todas las filas que entran en esos topes: no es una muestra
barata. `muestra` acota sólo la lectura.

## Usage

``` r
perfilar_dbi(
  conexion,
  tabla,
  universo = c("tabla_completa", "muestra_motor"),
  muestra_motor = NULL,
  muestra = Inf,
  orden_muestra = NULL,
  metricas = .METRICAS_DBI,
  estrategia_distintos = "exacta",
  estrategia_mediana = c("exacta", "aproximada_motor"),
  politica_costo = c("todas", "por_cardinalidad"),
  bloque_muestra = c("con_muestra", "solo_agregados"),
  max_consultas = Inf,
  dialecto = "auto",
  incluir_valores = TRUE,
  tamano_lote = NULL,
  tamano_lote_planos = .TAMANO_LOTE_PLANOS_DBI,
  tamano_lote_distintos = .TAMANO_LOTE_DISTINTOS_DBI,
  instrumentar = TRUE,
  umbral_cardinalidad = .UMBRAL_CARDINALIDAD_COSTO_DBI,
  avisar_costo_distintos = TRUE,
  umbral_segundos_aviso_distintos = .UMBRAL_SEGUNDOS_AVISO_DISTINTOS_DBI,
  avisar_costo_moda = TRUE,
  umbral_segundos_aviso_moda = .UMBRAL_SEGUNDOS_AVISO_MODA_DBI,
  avisar_costo_mediana = TRUE,
  umbral_segundos_aviso_mediana = .UMBRAL_SEGUNDOS_AVISO_MEDIANA_DBI,
  avisar_derrame_estimado = TRUE,
  umbral_bytes_aviso_derrame_estimado = .UMBRAL_BYTES_AVISO_DERRAME_ESTIMADO_DBI,
  max_celdas_muestra = .MAX_CELDAS_MUESTRA,
  max_bytes_muestra = .MAX_BYTES_MUESTRA,
  bloque_filas = NULL,
  max_bytes_procesamiento = .MAX_BYTES_MUESTRA,
  max_bytes_materializacion = .MAX_BYTES_MUESTRA,
  columnas_opcionales = character(),
  aplicabilidad = NULL,
  sentinelas_numericos = c(-9, -99, -999, -9999, 999),
  estrategia_no_sql = c("no_medible", "bloques"),
  cuentas_tabla_entera = TRUE,
  ...
)
```

## Arguments

- conexion:

  Conexión abierta compatible con DBI.

- tabla:

  Nombre de tabla o un objeto aceptado por
  [`DBI::dbQuoteIdentifier()`](https://dbi.r-dbi.org/reference/dbQuoteIdentifier.html).

- universo:

  Universo sobre el que se calculan los agregados SQL:
  `"tabla_completa"` (por omisión) o `"muestra_motor"`. En el segundo
  caso, todas las métricas SQL usan la relación muestreada por el motor
  y no se reemplazan silenciosamente por resultados de la tabla
  completa.

- muestra_motor:

  Cantidad positiva y finita de filas que el motor debe tomar cuando
  `universo = "muestra_motor"`. Es obligatorio en ese universo y debe
  quedar `NULL` para `"tabla_completa"`; la función rechaza temprano
  valores no enteros, no positivos o `Inf`. Si una vista falla en una
  fila, el resumen conserva el alcance de la materialización que sí se
  pudo leer: las columnas legibles se perfilan y la columna rota queda
  `no_disponible`; la cobertura no presenta esa lectura parcial como una
  lectura completa de la vista.

- muestra:

  Cantidad positiva de filas solicitadas para el perfil de muestra que
  se trae a R, o `Inf` para traer la tabla entera. Este límite es
  independiente de `universo`: en `muestra_motor`, `muestra_motor`
  decide las filas del resumen SQL y `muestra` decide las filas del
  bloque `perfil_muestra`. En `tabla_completa`, `muestra` no cambia los
  agregados. Cuando `universo = "muestra_motor"`, el resumen usa toda la
  materialización del motor y este argumento solo recorta el diagnóstico
  en R; por eso `meta$materializacion$n_filas` puede ser mayor que
  `perfil_muestra$meta$filas`.

  Sin `orden_muestra`, las filas del bloque en R no son una muestra
  aleatoria garantizada sino las primeras que devuelva el motor. El
  límite también alcanza la muestra común con que se buscan
  dependencias. Use un entero finito para acotar ese trabajo cuando el
  tiempo no sea la restricción.

- orden_muestra:

  Columnas para `ORDER BY`. La salida solo declara orden reproducible
  cuando la combinación es única en toda la tabla. Sin este argumento,
  cuando se recorta una muestra sobre `universo = "tabla_completa"` y
  existe una clave primaria o única de grado `total` en `meta$catalogo`,
  o se declara `clave =` (vía `...`), el motor muestrea automáticamente
  por una huella determinista de esa clave (`md5()` en PostgreSQL,
  MySQL, MariaDB y DuckDB; `HASHBYTES('MD5', ...)` en SQL Server; huella
  aritmética determinista en SQLite) con desempate por la clave y
  prefiltro por umbral en tablas grandes, declarando
  `metodo = "muestra_huella_motor"` y `reproducible = TRUE`. Cuando el
  motor calcula MD5 sobre UTF-8 (PostgreSQL, MySQL, MariaDB, DuckDB y
  SQL Server 2019 o posterior) y todas las columnas de la clave son de
  tipos canónicos (enteros, decimales sin ceros de escala, fechas ISO,
  UUID en minúsculas o texto UTF-8), se publica
  `alcance_reproducibilidad = "entre_motores_md5"`; en SQLite, en SQL
  Server anterior a 2019 o con otros tipos dependientes del motor se
  publica `alcance_reproducibilidad = "motor"` (reproducible en ese
  motor, sin prometer la misma selección en otros motores).
  `perfil_muestra$meta$muestra_huella$regla` nombra la regla que eligió
  las filas (`"sqlite_v2"` en SQLite): dos muestras con la misma regla y
  la misma clave traen las mismas filas de la misma tabla. Las versiones
  de desarrollo anteriores a ese campo elegían en SQLite otras filas. Y
  una base SQLite creada en UTF-16 elige otras que la misma tabla en
  UTF-8 si la clave es de texto. Si no hay clave disponible ni
  `clave =`, DBI no garantiza el orden ni la pertenencia de la muestra
  limitada y `meta` lo declara expresamente. No se usa cuando
  `bloque_muestra = "solo_agregados"`. Con la lectura por bloques, la
  identidad de la fuente por bloques gobierna el recorrido y este pedido
  queda declarado en `meta$orden_muestra` con el motivo estable de que
  no gobierna esa vía. Si el motor falla al evaluar una columna del
  `ORDER BY`, la vía prueba cada componente, recupera las columnas
  legibles sin ese orden cuando puede y publica `alcance_distinto` con
  el motivo de que el orden pedido no se pudo aplicar; no lo presenta
  como si ninguna columna fallara. Además,
  `resumen_tabla$meta$estabilidad` informa si la tabla cambió durante la
  lectura cuando la corrida emite dos o más consultas de datos sobre la
  tabla completa (con o sin recorte de muestra): usa contadores
  síncronos de modificaciones del motor cuando están activos (`xmin` en
  tablas base/particionadas de PostgreSQL, `rowversion` o
  `sys.dm_db_index_operational_stats` en SQL Server,
  `performance_schema` verificando `setup_instruments`,
  `setup_consumers`, `setup_objects`, `setup_actors` (comodín activo sin
  exclusiones) y `threads` (sin hilos no instrumentados) en MySQL,
  `INNODB_SYS_TABLESTATS` y `UPDATE_TIME` en MariaDB) y emite el cierre
  más barato posible (`"sin_cambio_observado"` / `"cambio_detectado"`).
  En PostgreSQL y SQL Server un `UPDATE` que reescribe el mismo valor se
  informa de forma conservadora como `"cambio_detectado"` porque avanza
  la versión física o el contador de escrituras; y en MySQL y SQL
  Server, también una escritura que después se deshizo (`ROLLBACK`), que
  el contador no distingue y el motivo lo dice. Lo que el motor hace
  solo con sus contadores no es un cambio: si los reinicia durante la
  lectura (MariaDB al recalcular las estadísticas de una tabla recién
  cargada, una tabla que se reconstruye, `VACUUM FREEZE` en PostgreSQL
  9.3) y no queda otra prueba, el estado es
  `"sin_cambio_en_los_controles"` y el motivo lo explica. Un contador
  que se reinició y volvió a subir sí prueba escrituras, salvo en una
  tabla de SQL Server reconstruida o con particiones. En PostgreSQL
  sobre tablas de un millón de filas, la selección por huella y la
  verificación por `xmin` agregan en conjunto alrededor de 6 a 10 % al
  tiempo total del perfil completo. Cuando no existe un contador activo
  de modificaciones por tabla (por ejemplo en SQLite, DuckDB, vistas,
  MySQL con `performance_schema` parcial o con hilos/actores sin
  instrumentar, o sin permiso de DMV), el cierre consulta únicamente
  `COUNT(*)` y el máximo de la clave indexada de una columna (nunca
  agregados que barran columnas no indexadas) y publica
  `"sin_cambio_en_los_controles"` con la lista exacta de controles en
  `controles` y `cambio_detectado = NA`, porque un cambio fuera de esos
  controles no se detecta; cuando no se pudo verificar, declara
  `"no_verificada"` con su motivo. Si la consulta con huella falla en el
  motor en cualquier etapa (preparar, leer filas o cerrar), la vía no
  pierde `perfil_muestra`: reintenta la lectura sin orden garantizado
  (y, si hace falta, el descarte por columnas sin huella) con
  `reproducible = FALSE` y el motivo del motor. Como límite de la
  representación
  [`bit64::integer64`](https://bit64.r-lib.org/reference/bit64-package.html)
  en R, el entero de 64 bits `-9223372036854775808` (`-2^63`) comparte
  el patrón de bits de `NA_integer64_`: al materializarse en
  `perfil_muestra` se trata como valor ausente tanto en columnas comunes
  como al evaluar `clave =` sobre la muestra.

- metricas:

  Selección explícita de grupos de métricas: `"validos"`, `"distintos"`,
  `"moda"`, `"basicos"`, `"mediana"` y `"desvio"`. El valor por omisión
  solicita las seis. `c("validos", "basicos", "desvio")` omite
  distintos, moda y mediana, y `"validos"` sólo cuenta los no nulos.

- estrategia_distintos:

  Procedencia explícita para `n_distintos`: `"exacta"` (por omisión)
  emite `COUNT(DISTINCT)`; `"aproximada_motor"` usa una función nativa
  aceptada por el motor y deja la métrica en `no_disponible` si no
  existe; `"catalogo"` lee `pg_stats.n_distinct` en PostgreSQL y publica
  el resultado como `estimado_catalogo`, nunca como medición, cuando
  `universo = "tabla_completa"`. En `muestra_motor` queda
  `no_disponible`, porque el catálogo describe la relación entera y la
  corrida mide un subconjunto; y `"omitida"` no emite ninguna consulta.
  No hay repliegue automático entre estrategias. El resultado publica
  `estrategia_solicitada`, `estrategia_resuelta` y `estado` en
  `meta$estrategia_distintos`, y las dos primeras también en
  `resumen_tabla$sql`. En `pg_stats`, un valor positivo es el conteo
  estimado y uno negativo es una fracción de las filas. Cuando la
  relación tiene descendientes se elige `inherited = TRUE`, porque esa
  fila describe lo que lee una consulta sin `ONLY`; una relación sin
  hijas usa su única fila propia. Las fracciones se convierten con la
  suma de `pg_class.reltuples` de la jerarquía. Si no hay una fila
  utilizable —por ejemplo, antes de `ANALYZE`— o hay ambigüedad, la
  métrica queda `no_disponible`, no en cero.

- estrategia_mediana:

  Preferencia para resolver `mediana`: `"exacta"` (por omisión) o
  `"aproximada_motor"`. La sonda prueba siempre primero una forma nativa
  exacta consolidada, luego una forma exacta por columna y deja las
  funciones nativas aproximadas para el final. Por eso esta opción
  describe la estrategia habilitada, no garantiza el método ejecutado.
  El método que efectivamente corrió está en `resumen_tabla$sql$metodo`,
  en la fila de `metrica = "mediana"` de cada columna, y es la única
  fuente por columna. `meta$estrategia_mediana` publica la resolución de
  la tabla: lo pedido (`estrategia_solicitada`), la forma que el motor
  aceptó para la tabla (`estrategia_resuelta`), su `estado` y su
  `motivo`. No es el método de cada columna: una columna que no puede
  usar esa forma —un `float8` de PostgreSQL, que la deja por la lectura
  exacta, o una columna con extremos— corre por otra (`dos_consultas` en
  la tabla completa, la CTE de ventanas en la muestra) y lo declara en
  su fila de `resumen_tabla$sql`, aunque `meta$estrategia_mediana` siga
  nombrando la consolidada. El `estado` de `meta$estrategia_mediana`
  describe la forma, no la fila: en `universo = "muestra_motor"` la fila
  de cada columna queda `estimado`. Las columnas
  `estrategia_solicitada`, `estrategia_resuelta` y `estado_estrategia`
  de `resumen_tabla$sql` son las de `n_distintos`
  (`meta$estrategia_distintos`), repetidas en todas las filas: en la
  fila de la mediana no describen la mediana. Una mediana resuelta por
  una forma exacta queda `estado = "calculado"` y
  `error_esperado = "no_aplica"`, aunque se haya pedido
  `"aproximada_motor"`; sólo una aproximación ejecutada queda
  `estado = "estimado"`. `universo = "muestra_motor"` combinado con
  `"aproximada_motor"` se rechaza temprano.

- politica_costo:

  Política optativa para las métricas caras. El valor por omisión,
  `"todas"`, conserva moda y mediana para todas las columnas
  solicitadas. `"por_cardinalidad"` resuelve primero las fuentes
  estructurales y mide valores válidos y distintos sólo cuando hace
  falta y la estrategia lo permite. Luego omite, por columna, sólo la
  moda cuando la proporción de distintos alcanza `umbral_cardinalidad`;
  la mediana se conserva porque las mediciones disponibles muestran que
  su costo depende de las filas y no de la cardinalidad. Los únicos
  valores aceptados son `"todas"` y `"por_cardinalidad"`; no hay alias
  históricos.

- bloque_muestra:

  Qué bloques se solicitan: `"con_muestra"` (por omisión) calcula
  también `perfil_muestra`, o `"solo_agregados"` omite su lectura y
  devuelve sólo los agregados SQL. La decisión vale para los dos
  universos: con `muestra_motor`, los agregados siguen usando la
  relación muestreada, pero no se abre el spool ni se leen filas; la
  corrida publica el estado `no_solicitado` y
  `meta$bloques$filas_vistas = 0`. La segunda opción no cambia el
  alcance de esos agregados: eso lo decide `universo`.

- max_consultas:

  Presupuesto declarado de consultas. Al agotarse, las métricas
  restantes quedan en `no_disponible` con ese motivo. Cuenta toda
  sentencia que el perfilado manda al motor —la preparación, las
  lecturas de catálogo, el recorrido por bloques y, por el spool de la
  muestra del motor, la preparación que la corrida repite para publicar
  su plan—, la misma cuenta de
  [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
  y de `resumen_tabla$meta$consultas$emitidas`. No cuentan las
  sentencias de la guarda de transacción (`SAVEPOINT` y, en SQL Server,
  la pregunta por la transacción abierta antes de cada consulta), ni las
  lecturas de `pg_stat_statements` de `instrumentar`, ni las que algunos
  controladores mandan para contestar
  [`DBI::dbGetInfo()`](https://dbi.r-dbi.org/reference/dbGetInfo.html) o
  [`DBI::dbIsValid()`](https://dbi.r-dbi.org/reference/dbIsValid.html):
  duckdb 1.1 pregunta su versión y manda `SELECT 1`, una o dos veces por
  corrida. En DuckDB sí cuentan las dos sentencias con que la llamada
  averigua si hay una transacción abierta (ver la sección Dentro de una
  transacción). La preparación y el recorrido por bloques también
  reservan su lugar antes de mandarse: si no queda saldo no se mandan, y
  las métricas quedan `no_disponible`. En PostgreSQL, MySQL, MariaDB y
  SQL Server, si el tope no alcanza para el esquema completo
  (existencia, nombres, catálogo y proyección), la consulta de cero
  filas comprueba la tabla y da sus nombres y sus tipos en un solo
  viaje. Si el tope no deja leer ni los nombres, el perfil sale sin
  columnas y lo declara (un aviso de clase `lupa_aviso_esquema_dbi`, una
  fila de `resumen_tabla$cobertura` y `meta$nombres_columnas`), con los
  argumentos que nombran columnas sin aplicar; si el motor rechazó la
  lectura de las columnas y no quedó saldo para comprobar cuáles se
  leen, lo dice `meta$lectura_sin_comprobar`. Con
  `max_consultas = attr(plan, "total_maximo")` ninguna métrica queda
  afuera por el presupuesto.

- dialecto:

  Capacidad de acotar filas: `"auto"` la sondea, y `"limit"`, `"top"`,
  `"fetch_first"`, `"rownum"` o `"portable"` la declaran sin sondeo.

- incluir_valores:

  Si publica valores de celda. Con `FALSE` no se emiten las consultas de
  moda, extremos y mediana, y se limpian esos campos en el resumen, la
  muestra, los bloques, la cobertura y los motivos; también se retiran
  ejemplos de patrones, familias de acumuladores y cualquier muestra
  cruda. El mensaje de un error del motor, que cita la celda que lo
  provocó, se publica sin sus literales, como con
  `proteger_datos_personales = TRUE`. Los conteos, proporciones y
  agregados que no son valores de celda pueden seguir publicándose. La
  elección queda en `resumen_tabla$meta$incluir_valores` y
  `perfil_muestra$meta`.

- tamano_lote:

  Cantidad máxima de columnas por consulta consolidada. Se conserva por
  compatibilidad y, si se informa, fija el tamaño de las dos familias.
  Para control separado, usar `tamano_lote_planos` y
  `tamano_lote_distintos`.

- tamano_lote_planos:

  Cantidad máxima de columnas por consulta de agregados planos. En SQL
  Server y en columnas `float8` de PostgreSQL, el desvío conserva su
  cálculo centrado en una segunda pasada del mismo tamaño. El valor por
  omisión es 20.

- tamano_lote_distintos:

  Cantidad máxima de columnas por consulta de cardinalidades exactas. El
  valor por omisión es 2, un supuesto del código medido sobre un
  PostgreSQL de referencia: el motor hace una sola pasada por la tabla
  para todos los conteos de una consulta, así que un lote de uno cuesta
  por columna bastante más que uno de dos; uno de dos cuesta por columna
  casi lo mismo que uno de cuatro y derrama menos, y los lotes mayores
  derraman más porque los conteos compiten por `work_mem`. Una sola
  cardinalidad todavía puede forzar un agregado pesado y derramar mucho
  más que un lote plano.

- instrumentar:

  Si se cronometra cada consulta y las etapas grandes de R y, en
  PostgreSQL, se intenta atribuir el uso de bloques temporales de los
  `COUNT(DISTINCT)` exactos mediante `pg_stat_statements`. Por omisión
  es `TRUE`; agrega `duracion_ms`, `cpu_ms`, `n_filas_resultado`,
  `bytes_resultado_r`, `consulta_id`, `etapa` y `nivel` a
  `resumen_tabla$sql`, y el resumen `resumen_tabla$tiempos`. Con `FALSE`
  se conserva el mismo plan, la misma cantidad y el mismo orden de
  consultas, pero los campos medibles quedan en `NA`. `id_consulta`
  **no** depende de esta opcion: no es una medicion sino un hecho
  estructural sobre que consulta produjo cada metrica, y se publica
  igual con `FALSE`. Las duraciones usan
  [`Sys.time()`](https://rdrr.io/r/base/Sys.time.html) y el CPU del
  cliente usa la suma de `proc.time()[c("user.self", "sys.self")]`.
  `cpu_ms` es cero cuando el proceso no consumió CPU; `NA` significa que
  no se pudo medir. Los intervalos que el reloj no puede resolver no se
  publican como cero. En PostgreSQL, la atribución del derrame lee
  `pg_stat_statements` dos veces —antes y después—, limitado al usuario
  y la base de la conexión, y atribuye solo las consultas cuyas llamadas
  crecieron en esa ventana; una entrada que el catálogo repite —la misma
  consulta de otro usuario o anidada— no se atribuye. Medido con unas
  4.900 filas en el catálogo: sobre una tabla de 23 filas, 0,3 s con
  `TRUE` contra 0,15 s con `FALSE`.

- umbral_cardinalidad:

  Proporción entre valores distintos y válidos que activa la omisión de
  la moda con `politica_costo = "por_cardinalidad"`. El valor por
  omisión es `0.5` sólo cuando esa política se pide explícitamente; se
  puede mover en cada llamada. Este argumento no gobierna la mediana:
  `meta$decisiones_costo` explica la decisión de cada métrica por
  separado. Para pedir todas las métricas use
  `politica_costo = "todas"`.

- avisar_costo_distintos:

  Si es `TRUE`, avisa, después de medir el primer lote y antes del
  segundo, cuando la proyección del costo de `COUNT(DISTINCT)` alcanza
  `umbral_segundos_aviso_distintos`. Por omisión es `TRUE`. Este aviso
  no depende de
  [`interactive()`](https://rdrr.io/r/base/interactive.html): también
  llega en guiones porque el costo se paga en el servidor y puede durar
  decenas de segundos.

- umbral_segundos_aviso_distintos:

  Segundos estimados a partir de los cuales se emite el aviso del costo
  de `COUNT(DISTINCT)`, después del primer lote. Por omisión es `30`, el
  umbral histórico; `Inf` lo desactiva explícitamente. Con un solo lote
  no se publica una proyección porque el costo ya se pagó. El valor no
  cambia la proyección ni la medición que se publica.

- avisar_costo_moda:

  Si es `TRUE`, avisa antes de ejecutar las modas pendientes cuando su
  proyección alcanza `umbral_segundos_aviso_moda`. Por omisión es
  `TRUE`. La tasa se mide con modas anteriores de esta corrida; si falta
  cardinalidad, se declara en la proyección y no se supone.

- umbral_segundos_aviso_moda:

  Segundos estimados a partir de los cuales se emite el aviso de la
  moda. Por omisión es `30`; `Inf` lo desactiva explícitamente. El valor
  no cambia la medición ni la proyección publicada.

- avisar_costo_mediana:

  Si es `TRUE`, avisa antes de ejecutar las medianas pendientes cuando
  su proyección alcanza `umbral_segundos_aviso_mediana`. Por omisión es
  `TRUE`. La proyección sigue las filas, no la cardinalidad.

- umbral_segundos_aviso_mediana:

  Segundos estimados a partir de los cuales se emite el aviso de la
  mediana. Por omisión es `30`; `Inf` lo desactiva explícitamente.
  Cuando no existe una primera medición local, una sola mediana total
  usa la referencia de banco declarada de 68 ms por millón de filas de
  otra corrida. Si la consulta inicial que obtuvo las filas fue medida y
  da una cota mayor, se publica como cota de lectura, no como medición
  de mediana.

- avisar_derrame_estimado:

  Si es `TRUE`, avisa cuando un lote de `COUNT(DISTINCT)` supera la
  memoria efectiva y su tamaño estimado alcanza
  `umbral_bytes_aviso_derrame_estimado`. Por omisión es `TRUE`. Este
  aviso sólo puede aparecer cuando PostgreSQL permite estimar el hash.

- umbral_bytes_aviso_derrame_estimado:

  Tamaño estimado del hash, en bytes, a partir del cual se avisa un
  derrame potencial entre los lotes que ya superan la memoria efectiva.
  Por omisión es `0`, que conserva el aviso para cualquier lote que la
  supere; `Inf` lo desactiva explícitamente. El valor no cambia la
  estimación ni la medición posterior del derrame.

- max_celdas_muestra:

  Máximo de celdas que puede contener el bloque `perfil_muestra`. Por
  defecto es `1000000`; se calcula antes de leer como filas por columnas
  del esquema. Si reduce la muestra,
  `perfil_muestra$cobertura_diagnosticos` usa la misma declaración que
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
  con las celdas solicitadas, el umbral y el tope que mandó. `Inf`
  desactiva este tope. No modifica los agregados SQL. Un tope que no
  deja ni una fila para las columnas del esquema es un error de
  argumento (`lupa_error_argumento_dbi`) que sale al leer el esquema,
  antes del resumen SQL, aunque la tabla esté vacía, y dice el mínimo
  que admite la tabla: una celda por columna leída. Con
  `bloque_muestra = "solo_agregados"` no se usa y no se mira.

- max_bytes_muestra:

  Máximo de bytes de la muestra materializada que alimenta
  `perfil_muestra`. Por defecto es `512 MiB`. En `muestra_motor`, el
  límite se cruza con el presupuesto de materialización y se respeta
  antes de cada `dbFetch(n)`: cuando la cota de tipos es demasiado
  conservadora se lee una fila inicial, se mide lo que ocupa en la
  materialización y los bloques siguientes se piden con el doble de
  margen sobre la fila más grande medida; el spool nunca pasa el tope.
  Si reduce la muestra, `meta$muestreo`, `meta$materializacion` y
  `cobertura_diagnosticos` informan las filas solicitadas, efectivas y
  cuál tope mandó. `meta$muestreo$filas_por_bytes` publica la cantidad
  obtenida de la medicion y `meta$muestreo$filas_por_bytes_fuente` lo
  declara. `Inf` desactiva este tope. No modifica los agregados SQL.

- bloque_filas:

  Entero positivo que activa el recorrido de `tabla_completa` por
  bloques. Se abre un unico result set con `dbSendQuery()` y cada bloque
  se lee con `dbFetch(n = bloque_filas)` antes de liberar la entrada;
  `NULL` conserva la via existente. El resultado publica
  `meta$alcance$orden`, `meta$bloques`, `meta$bytes` y los eventos del
  vigilante. Los drivers sin retencion incremental demostrada (incluido
  DuckDB en esta matriz) quedan `no_disponible` con su motivo y un aviso
  `lupa_aviso_muestra_motor`, sin caer en `dbGetQuery()`. Si se pide
  `moda` o `mediana`, la lectura por bloques inicia tambien el mapa
  central de distintos aunque `n_distintos` no se haya pedido: la
  mediana depende de ese mapa y la fila `n_distintos` conserva
  `no_solicitado`. Las columnas binarias compatibles se solicitan en la
  misma forma que la muestra, `largo:md5`, para que R no materialice los
  bytes crudos; los largos que se publican se reconstruyen desde el
  prefijo y son los largos originales, no el largo de esa cadena. Bajo
  `bloque_filas`, `perfil_muestra` sigue siendo la muestra diagnóstica
  acotada por `muestra`, `max_celdas_muestra` y `max_bytes_muestra`; su
  `general$filas` no es la cobertura, que se publica en
  `meta$bloques$filas_vistas`. Si el recorrido por bloques no puede leer
  una columna de una vista, se vuelve a leer la muestra diagnóstica por
  columnas: las columnas sanas conservan su perfil y sus magnitudes, y
  la columna rota queda en `no_disponible` con el motivo del motor. No
  se publica como privacidad ni como `no_solicitado`.

- max_bytes_procesamiento:

  Límite de bytes del estado retenido por el procesamiento por bloques y
  por la lectura del spool en R. Se comprueba antes de publicar un
  bloque o una pasada; si la materialización cabe pero el objeto que R
  necesita para perfilarla supera el límite, el perfil se descarta y se
  emite el mismo aviso de alcance degradado, con
  `tope_que_mando = "procesamiento"`. `Inf` desactiva este límite.

- max_bytes_materializacion:

  Presupuesto de bytes del spool externo de `muestra_motor`. Se mide por
  chunk antes de cada escritura, dejando espacio para el trailer; si no
  alcanza, se publica `spool_presupuesto_excedido` y se conserva la
  parte que entró como muestra recortada, con
  `muestra_inestable:presupuesto_materializacion`. En `muestra_motor`,
  el primer bloque se acota antes de pedirlo y los siguientes se adaptan
  a los bytes medidos; el resultado conserva `meta$bytes_muestra` y
  `meta$tiempos`. `Inf` desactiva este límite.

- columnas_opcionales:

  Nombres de columnas que sólo son aplicables a parte de las filas. La
  política se aplica al `perfil_muestra` y al resumen de tabla completa,
  que no cuenta sus `NULL` como faltantes (`n_faltantes = 0`) y publica
  `n_aplicables`, `n_no_aplica` y `n_aplicabilidad_indeterminada`: ver
  «Política de ausencia declarada». Un nombre que la tabla no tiene se
  rechaza, como en
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md).
  La corrida no lee los valores distintos de una columna opcional. Si es
  de texto y tiene `cadenas_ausencia`, con una `muestra` que es una
  parte de la tabla los lee para contar las filas duplicadas: una
  consulta más por columna, que el plan anuncia y `max_consultas`
  cuenta. Si el tope no alcanza, `duplicados_exactos` queda
  `no_disponible` con el motivo.

- aplicabilidad:

  Lista nombrada de fórmulas de un solo lado, con una regla por columna.
  Se aplica al `perfil_muestra` y al resumen de tabla completa: todas
  las cifras de la columna son de las filas donde la regla se cumple, y
  el resumen publica `n_aplicables`, `n_no_aplica` y
  `n_aplicabilidad_indeterminada`. Cuando el resumen lee las filas
  —`bloque_filas` o `universo = "muestra_motor"`— evalúa la regla en R.
  Las consultas agregadas la traducen al SQL del motor si está hecha de
  comparaciones, `%in%`, [`is.na()`](https://rdrr.io/r/base/NA.html),
  `&`, `|` y `!` sobre columnas y valores —un valor puede ser un objeto
  de donde se escribió la regla, como `~ edad > tope`—; una regla con
  funciones, aritmética sobre columnas u orden de textos no se traduce:
  el resumen lo declara para esa columna en `resumen_tabla$cobertura`
  (`<columna>::aplicabilidad`) y la corroboración no compara lo que la
  regla cambia. Ver «Política de ausencia declarada». Una regla que no
  da un valor lógico —una columna sola que el motor guarda como 0 y 1,
  como hace SQLite con una lógica: `~ activo`— no se aplica ni en la
  muestra ni en el resumen: se avisa, se declara para su columna en
  `resumen_tabla$cobertura` con cómo escribirla (`~ activo == 1`), y el
  resto del perfil sale igual. Se decide con el tipo de las columnas y,
  si el motor no lo declara, con las filas leídas. Un periodo sobre esa
  columna queda `no_disponible` con ese motivo. Una regla sobre una
  columna que la tabla no tiene, o que nombra algo que no es una columna
  ni un objeto de donde se escribió, se rechaza; también declarar la
  misma columna aquí y en `columnas_opcionales`.

- sentinelas_numericos:

  Vector completo de valores numéricos que se declaran como faltantes en
  el `perfil_muestra`, o la lista por columna de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  —también para `cadenas_ausencia`, que viaja por `...`—: se valida
  contra las columnas de la tabla y la reciben igual el resumen SQL, la
  muestra y la corroboración. Los valores de las dos, en vector o en
  lista, se validan al entrar con la regla de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
  antes de la primera consulta y también sin muestra. Se normaliza como
  un conjunto numérico, por lo que el orden, el tipo entero o doble y
  los duplicados no cambian el resultado. Un valor declarado —una lista
  que no es la de omisión ni `sentinelas_naniar`— sale también de las
  magnitudes del resumen de tabla completa (`minimo`, `maximo`, `media`,
  `mediana`, `desvio`, `n_ceros` y `n_negativos`) y sigue contando en
  `n_validos`, `n_distintos` y la moda, como en
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md);
  el resumen publica cuántos sacó en `n_valores_excluidos_resumen`: ver
  «Política de ausencia declarada». En una columna de 4 bytes —`real`, y
  `FLOAT` en DuckDB, MySQL y MariaDB—, una representación float32 del
  centinela fraccionario se alinea antes de perfilar la muestra, y el
  resumen compara la columna con esa representación; la corroboración la
  reconoce como el mismo centinela.

  Rige la misma reserva que en
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md):
  un valor de la lista **por omisión** que aparece una sola vez y dentro
  del rango de los demás no se señala. Declarar el valor lo vuelve a
  contar.

- estrategia_no_sql:

  Qué hacer, con `resumen_fechas = TRUE`, con una columna de fecha que
  el SQL no cuenta como R la lee: `"no_medible"` (por omisión) la
  declara `no_disponible` en `resumen_tabla$sql` con el motivo, y
  `"bloques"` la lee en R por bloques, con el mismo controlador, y la
  cuenta con la misma regla. Son tres casos: una columna de SQLite que
  guarda las fechas como texto (lo que deja un CSV importado; se mide
  con [`typeof()`](https://rdrr.io/r/base/typeof.html)), instantes a
  menos de un segundo de una fecha centinela lejana con resolución de
  microsegundos (R los lee como esa fecha) y una columna de texto que la
  muestra lee como fecha, cuyos formatos se deciden entonces con la
  columna entera. Rige igual para un `TIMESTAMP` de MariaDB (se lee en
  el huso de la sesión), para los motores donde la cuenta contra
  literales no está medida (fuera de SQLite, DuckDB y MariaDB: toda
  columna de fecha), para una conexión de DuckDB abierta con
  `tz_out_convert = "force"` y un huso distinto de UTC (R recibe
  instantes que no son los que guarda el motor) y para `periodos`:
  columnas que el motor guarda como texto, fechas guardadas como texto
  en SQLite, una columna que no corresponde a todas las filas
  (`aplicabilidad` o `columnas_opcionales`), que la consulta del motor
  no traduce. Un periodo contado en R lo cuenta
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  sobre las columnas leídas enteras, con las mismas declaraciones: da lo
  que da la memoria o no se publica. Si
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  no lee las dos columnas como fechas, o la tabla pasa de cinco millones
  de filas —ahí se deja de leer—, el periodo queda `no_disponible` con
  su motivo. Leer por bloques es lo que R lee en cualquier motor. Mismo
  nombre y valores que en
  [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md).

- cuentas_tabla_entera:

  `TRUE` (por omisión) o `FALSE`. Con `FALSE` el motor no cuenta las
  filas repetidas de la tabla entera (`meta$duplicados_exactos` queda
  `no_solicitado`) ni sus faltantes disfrazados (sin
  `resumen_tabla$columnas$n_faltantes_disfrazados`): son las dos cuentas
  que la recorren otra vez además de los agregados de cada columna, y en
  una tabla ancha o grande pueden ser lo más caro de la corrida.
  `perfil_muestra` sigue contando los suyos sobre lo que lee. El plan
  las lista con cero consultas. Con `universo = "muestra_motor"` o
  `bloque_filas` el motor no las cuenta nunca: el plan las lista con
  cero y el motivo de esa vía, y en la muestra del motor
  `n_faltantes_disfrazados` es la cuenta de la muestra, que sale sin
  otra consulta.

- ...:

  Argumentos enviados a
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  para analizar la muestra. `columnas_codigo` vale además en
  `resumen_tabla`: `media`, `mediana` y `desvio` de una columna
  declarada quedan en `NA`, `no_aplica` con el motivo del código si la
  columna tiene valores, y `resumen_tabla$cobertura` lo declara una vez
  por columna. Sus nombres se validan contra las columnas de la tabla
  aunque no haya muestra. Un nombre abreviado vale lo mismo que el
  entero, como lo completa R al llamar a
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md):
  `proteger = FALSE` es `proteger_datos_personales = FALSE` también para
  `resumen_tabla`. La bandera, `fecha` y los nombres se validan al
  entrar, también con `bloque_muestra = "solo_agregados"`: un nombre que
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  no tiene es un error, no un fallo parcial. También la forma de
  `columnas_codigo`, `columnas_personales` y `cadenas_ausencia`, antes
  de la primera consulta, con la regla de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  y la clase `lupa_error_argumento_dbi`: `columnas_personales = 5` ya no
  se paga con el resumen SQL para perder la muestra. Que las columnas de
  `columnas_personales` existan lo sigue mirando
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  en la muestra. Los demás valores los valida
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  al perfilar la muestra —sin muestra no se validan—, y uno inválido
  deja `perfil_muestra = NULL` con el error de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  como motivo, legible también con la protección: un error que se repite
  sobre la muestra sin filas no cita ninguna celda.

  `resumen_fechas`, `centinelas_fecha`, `periodos` y `dominios` valen
  además en `resumen_tabla`, sobre la tabla completa: con
  `resumen_fechas = TRUE`, `resumen_tabla$columnas` agrega los mismos
  campos de fechas que
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  (con su fila en `resumen_tabla$sql`, etapa `"fechas"`) y
  `resumen_tabla$meta$actualidad` la misma tabla de actualidad; con
  `periodos`, `resumen_tabla$meta$periodos` la misma partición. El motor
  compara contra literales y decide con la misma regla que la memoria;
  sólo en SQLite, DuckDB y MariaDB, donde esa equivalencia está medida
  (en los demás motores y con `universo = "muestra_motor"` se declara y
  se lee de `perfil_muestra`). Con `resumen_fechas` y sin `fecha`, la
  fecha se congela una vez al entrar (al segundo) para el resumen y la
  muestra, y las dos dicen `fecha_declarada = FALSE`. Sin estos
  argumentos el objeto es el de siempre.

## Value

Objeto de clase `perfil_dbi` con dos componentes: `resumen_tabla`, de
alcance completo o muestreado según `universo`, y `perfil_muestra`, un
objeto `perfil` cuyo `meta$origen_dbi` declara tabla, conexión, SQL y
alcance. `perfil_muestra` es `NULL` si la muestra no se pudo obtener o
si se pidió `bloque_muestra = "solo_agregados"`;
`resumen_tabla$cobertura` distingue esos casos con `no_disponible` y
`no_solicitado`, respectivamente. Cuando `universo = "muestra_motor"` y
no se solicitó el bloque, la metadata además declara
`meta$materializacion$estado = "no_solicitado"` y
`meta$bloques$filas_vistas = 0`: las filas no se materializaron y luego
se descartaron. `resumen_tabla$meta$clave` conserva siempre la respuesta
del catálogo de la clave primaria: `columnas`, `fuente`, `motivo`,
`garantia` y `estado`. `garantia` puede ser `garantizada`,
`declarada_no_garantizada`, `desconocida` o `no_declarada`; `estado`
conserva, cuando el motor los expone, `visible`,
`restriccion_diferible`, `universo_incluye_descendientes` e
`indice_no_unico`. Una consulta fallida queda diferenciada de una clave
no declarada. En `muestra_motor`, `resumen_tabla$tiempos` incluye
materialización, lectura del spool y perfilado local;
`perfil_muestra$meta$bytes_muestra` conserva los bytes del spool.
`meta$muestreo$reintentos` y `meta$muestreo$metodo_inicial` describen la
recuperación de una muestra corta. En `muestra_motor` o bajo
`bloque_filas`, las columnas binarias de motores compatibles se
representan como `largo:md5` durante la lectura y el perfil publica sus
largos originales; el contenido no se conserva.
`resumen_tabla$meta$tipos_motor` guarda el tipo de cada columna como lo
declara el motor o su controlador al leer el esquema, que no depende de
las filas leídas, y en SQLite y DuckDB
`resumen_tabla$meta$cotejamientos` el cotejamiento de cada columna,
leído del `CREATE TABLE` en la misma consulta de la clave o del tipo:
`binary`/`predeterminado` o el de su `COLLATE`.
`resumen_tabla$meta$catalogo` amplía la lectura del catálogo por motor
con `identificacion` (clave primaria o restricción/índice único con su
grado `total`, `parcial` o `ninguna`), `clave_primaria`, `claves_unicas`
(incluyendo semántica de `NULL` e índices parciales o filtrados),
`claves_foraneas` (con estado de validación en el motor: `convalidated`
en PostgreSQL, `is_not_trusted` en SQL Server, InnoDB y
`foreign_key_checks` en MySQL/MariaDB, `PRAGMA foreign_keys` en SQLite),
`not_null` (marcando las columnas textuales `NOT NULL` que contienen
blancos y avisando en `resumen_tabla$cobertura`) y `estado_lectura` con
el motivo cuando algo no se pudo leer.
`resumen_tabla$meta$duplicados_exactos` publica el conteo de filas
duplicadas exactas (`filas_duplicadas` y `filas_en_grupos_duplicados`),
su `estado` (`garantizado`, `calculado`, `estimado`, `no_disponible` o
`no_solicitado`), el `criterio` textual de igualdad aplicado y
`regla_columnas` por columna; la misma regla canónica se aplica en la
muestra en R y, si el motor o la muestra no pueden reproducirla sin
perder distinciones, la cifra queda `NA` con su `motivo`. Un tipo del
que no se sabe que su `=` distinga todos sus valores se compara por el
texto con que lo escribe el motor (`texto_del_motor`). `fuente` dice de
dónde sale: desde 100.000 filas, si una columna tiene tantos valores
distintos como filas la tabla, no hay filas repetidas y la consulta no
se manda (`columna_sin_repetidos`). Las cuenta el motor; con ausencia
declarada en un texto, después de la muestra, que si lee la tabla entera
dice cómo está escrita. Sólo si el motor no puede (una columna de SQLite
sin tipo, más escrituras de las que entran en una consulta) sale de
`perfil_muestra`, y ahí únicamente si R representa cada celda y el
controlador la entrega entera. En PostgreSQL,
`resumen_tabla$meta$forma_moda` dice cómo se contó la moda de cada
columna (`agrupada` u `ordenada`) y por qué. Hasta la 12 el servidor no
baja a disco lo que agrupa: se agrupa sólo si los distintos exactos de
la columna, por el ancho de sus valores, entran en la mitad de
`work_mem`; si no, se ordena, que es más lento y da el mismo valor. Una
`fecha` declarada queda también en `resumen_tabla$meta$fecha_hora`, con
`resumen_tabla$meta$fecha_declarada = TRUE`, aunque no haya muestra
(`bloque_muestra = "solo_agregados"`); sin `fecha`, esos campos no
están.

## Details

Con `universo = "muestra_motor"`, los agregados se calculan sobre una
muestra que sortea el motor. Con `bloque_muestra = "con_muestra"`, esa
selección se ejecuta una sola vez y se guarda en una copia temporal del
lado de R, que leen el resumen y
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md).
Con `bloque_muestra = "solo_agregados"` no se traen filas y no hay
`perfil_muestra`.

La función no escribe en tablas del usuario ni crea objetos temporales
para decidir capacidades; `muestra_motor` puede crear una copia temporal
de la sesión, con bytes, checksum, presupuesto y estado. `DBI` es una
dependencia opcional. Cada agregado no disponible queda en `NA` y su
consulta, estado y motivo se conservan en `resumen_tabla$sql`. Las
expresiones se ejecutan como capacidades a comprobar, no como un
dialecto SQL universal.

En `muestra_motor`, `max_celdas_muestra` y `max_bytes_muestra` se
aplican antes de armar la selección y se publican como filas pedidas y
filas efectivas. El spool estima bytes por fila desde el catálogo cuando
el motor lo permite; si la estimación no existe, comienza con un bloque
pequeño y lo adapta. La materialización publica la fuente, la
estimación, el recorte y el presupuesto efectivo en
`meta$materializacion`. Un recorte, un muestreo corto de `TABLESAMPLE` o
una falla de una consulta emiten la clase `lupa_aviso_muestra_motor`,
que se puede capturar o silenciar por clase. Las columnas binarias
compatibles se leen como largo y resumen MD5, por lo que se conservan
faltantes, duplicados y largos sin traer el contenido a R. En SQL Server
anterior a 13, o si la versión no se pudo determinar, el MD5 usa un
prefijo de 8000 bytes y conserva el largo completo; esta decisión queda
en la metadata de `perfil_muestra` y también convierte `image` a
`varbinary(max)` antes de resumirla. Si `TABLESAMPLE` entrega menos de
la mitad de las filas efectivas, se hace un solo reintento con una
fracción mayor. PostgreSQL prefiere `TABLESAMPLE BERNOULLI`; en los
demás motores se conserva el método por bloques y, solo si no existe, se
considera el orden pseudoaleatorio sujeto a la misma guarda de costo. La
metadata publica ambos métodos, la cantidad de reintentos, la guarda y
cuál spool quedó elegido: una falla o una muestra más corta en el
segundo intento conserva la primera muestra válida.

Las fallas de consultas solicitadas se conservan en
`resumen_tabla$meta$consultas$fallas`, con `etapa`, `consulta_id`,
`sqlstate`, `tipo` y `motivo`. Una consulta que el motor canceló —por un
tope de tiempo o a pedido— se publica como `cancelada`; los rechazos
tienen `tipo = "rechazada"`. La cancelación se reconoce en el error
mismo, donde el controlador la escribe: el estado `SQLSTATE` (`57014`,
`HYT00`) o el código del motor si la condición lo trae, y si no el
encabezado de su mensaje, con el SQL y los literales entre comillas
quitados antes. Un nombre de columna o un dato que diga «timeout» o
`57014` no decide nada. Las etapas internas `clave_primaria`,
`proteccion_coleccion`, `sonda_collation_dbi`, `sonda_fuente_bloques`,
`sonda_desvio`, `estimacion_derrame`, `explain_moda`, `sonda_muestreo`,
`sonda_mediana_escalar`, `sonda_mediana_cte_ventana`,
`sonda_mediana_cte_ventana_control_negativo`, `sonda_moda_guardian`,
`sonda_mediana_consolidada`, `sonda_aproximacion`, `sonda_dialecto`,
`consulta`, `cardinalidad_catalogo`, `tipos_guardados`,
`sonda_infinitos`, `sonda_magnitud`, `esquema`, `sonda_lectura_muestra`,
`sonda_bytes_muestra`, `proteccion_fuera_de_muestra`, `porton_tabla` y
`catalogo_bytes_muestra` se conservan aparte en
`resumen_tabla$meta$consultas$sondas_fallidas` y no disparan el aviso de
degradacion. Una forma candidata que el motor rechaza porque no tiene
esa capacidad es su respuesta, y queda ahí sin más. Si en cambio una
prueba de capacidad falla por otra causa —la consulta se canceló, la
credencial no tiene permiso, un interbloqueo, la transacción estaba
abortada—, la corrida sigue como si el motor no la tuviera y lo deja
escrito: una fila en
`resumen_tabla$meta$consultas$sondas_fallidas_detalle`, con la `causa` y
la `estrategia_elegida`, y una fila `capacidad::<etapa>::<consulta>` de
estado `advertido` en `resumen_tabla$cobertura`. No se reintenta, para
conservar la cuenta del plan. El aviso que informa que la muestra no
esta disponible conserva ademas la clase historica
`lupa_muestra_dbi_no_disponible`.
`resumen_tabla$meta$consultas$conciliacion` conserva además el estado de
la cuenta (`"conciliado"` o `"desfasado"`), los totales anunciados y
emitidos y un `detalle` por clase de consulta cuando una clase anunciada
no corrió o la corrida emitió una clase que el plan no tenía. Cada
detalle dice la clase, ambas cantidades y el motivo de la diferencia; la
falla original permanece en `fallas` o `sondas_fallidas`. `plan_corrida`
conserva la misma estructura para la comparación contra el plan que la
corrida publicó en `meta$plan`; permite distinguirla de los campos
históricos de la conciliación. Hay consultas cuya cuenta deciden los
datos: la mediana y el desvío de una columna numérica sin ningún valor
no nulo no hacen falta y no se mandan —también en una tabla vacía o toda
nula—, y los valores cuya magnitud o rango obliga a calcular aparte el
desvío o la mediana —un entero que no cabe exacto en un número de doble
precisión— activan una consulta más. Las magnitudes de una columna que
guarda infinitos o `NaN` se piden de nuevo sobre sus valores finitos.
Pasa con cualquier selección de `metricas`: sin `"validos"` la corrida
no cuenta los valores de cada columna, y entonces un promedio nulo la
hace preguntar si la columna guarda infinitos, y la mediana de una
columna con valores de al menos 2^53 no se paga. En SQLite, una columna
numérica que guarda texto —una fecha ISO en una columna `DATE`— se mide
con una consulta más y su mediana no se manda. En esos casos la cuenta
se concilia con el plan que publica la corrida, y `plan_previo` conserva
lo que se anunció antes de leer los datos, con su diferencia, la clase y
el motivo.

Cuando el catálogo estima al menos `1e8` filas y se pidió
`universo = "tabla_completa"`, la función avisa antes de los agregados
con la clase `lupa_aviso_costo_dbi` y sugiere usar
`universo = "muestra_motor"`. El umbral se llama
`.UMBRAL_FILAS_AVISO_AGREGADOS_DBI` y no afecta tablas menores ni la vía
de muestra. La consulta de ese aviso es interna y no consume el
presupuesto de `max_consultas`, para que el aviso no cambie qué métricas
entran en la corrida.

## Dos tablas se llaman cobertura

El resultado trae dos, y cubren cosas distintas.
`resumen_tabla$cobertura` habla de **métricas SQL**: qué pidió esta
función al motor y qué pasó, con `bloque`, `elemento`, `estado`
—`no_disponible`, `no_solicitado`, `degradado`, `presupuesto_agotado`,
`alcance_distinto`— y la consulta en `sql`. `alcance_distinto` declara
que dos valores exactos incoherentes salieron de grupos de consistencia
distintos: es evidencia de que la tabla cambio durante la corrida, no
una acusacion contra el motor. `perfil_muestra$cobertura_diagnosticos`
habla de **diagnósticos**: qué comprobación no se corrió sobre la
muestra y por qué, con `diagnostico`, `columna`, `motivo` y
`como_resolverlo`, el mismo esquema que devuelve
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md).
Un motor que rechaza una columna aparece en la primera; una prueba
estadística que no corresponde a esa columna, en la segunda. Comparten
la palabra y no el vocabulario, así que conviene mirar cuál se está
leyendo. Si una columna declarada como entero de 64 bits o mas ancho, o
como decimal -`numeric`, `decimal`, con o sin precision-, llega como
doble y contiene un valor con valor absoluto de al menos 2^53,
`resumen_tabla` deja en `no_disponible` las métricas de magnitud que
dependen de un valor que el doble no representa: `minimo`, `maximo`,
`media`, `n_ceros`, `n_negativos` y `desvio`, por la columna. La
`mediana` depende sólo de sus centrales y se decide por su valor: con
una cantidad impar de valores es la central, y se publica si queda por
debajo de 2^53 —una central de al menos 2^53 daría un doble de al menos
2^53—; con una cantidad par promedia dos centrales y su valor no dice si
alguna pasó de 2^53: se publica sólo si las dos quedan entre -2^52 y
2^52, lo que en la tabla completa cuenta una consulta más (cuántos
valores llegan a 2^52 y cuántos bajan de -2^52) y en la muestra del
motor no se puede saber. La misma regla corre cuando la consulta de
básicos desborda (un `HUGEINT` cerca de su tope en DuckDB): la consulta
se repite sin el promedio, la media queda `no_disponible` con su motivo,
y el mínimo, el máximo y los conteos se juzgan como en cualquier otra
columna. En una columna que no pasa de 2^53, la mediana de una cantidad
par tampoco se publica en PostgreSQL si sus extremos distan más de 2^53:
`PERCENTILE_CONT` interpola `bajo + (alto - bajo) * 0.5` en doble y esa
resta redondea. La de un `numeric` no pasa por ahí: es la suma de sus
centrales. Lo que el motor cuenta con exactitud -`n_distintos`, la moda-
se sigue publicando. La moda de un entero ancho que llego como `numeric`
se pide al motor como texto exacto cuando la magnitud cruza 2^53; un
`BIGINT` con valores chicos conserva la moda numerica de siempre. Lo
decide el valor: un decimal desde 2^53 ya no cabe en un doble
-90071992547409001 y 90071992547409002 son el mismo-, y el tipo solo
dice que viene de un decimal: RPostgres lo publica como `numeric` sin
precision y odbc con su codigo ODBC (2 y 3), asi que una regla que
esperara `numeric(20,0)` no se ejerceria. Para la muestra, la seleccion
SQL trae esas columnas como texto y, si `bit64` esta instalado, las
convierte a `integer64` antes de perfilar: `n_distintos`, la moda y los
diagnosticos por identidad conservan los valores exactos. Los
estadisticos de magnitud por encima de 2^53 siguen usando
`estado_resumen_cuantitativo = "omitidos_precision"`, como en memoria, y
la mediana se publica cuando sus una o dos centrales caben en un doble,
como en
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md).
Un decimal entero que la muestra convirtió a `integer64` se resume como
tal. En SQL Server el texto de un decimal de 38 cifras se pide como
`VARCHAR(48)` —`VARCHAR` a secas es `VARCHAR(30)`, y la lectura de la
muestra entera abortaba— y el de `money` con sus cuatro decimales. Si
falta `bit64`, la columna queda como texto y `cobertura_diagnosticos`
explica la limitacion y recomienda instalarlo o pedir `integer64` al
conectar. Las columnas declaradas como `double`, `real` o `float` no
entran en esta guarda. Con `bloque_filas` rige la misma regla, sobre los
valores que el controlador entrega como `integer64` —un `BIGINT` o
`bigserial` de PostgreSQL, un `INTEGER` de SQLite que no entra en 32
bits—: por debajo de 2^53 se opera con el valor exacto, y desde 2^53 las
seis que dependen de toda la columna quedan `no_disponible` con su
motivo y la mediana se decide por su valor, como en el resumen SQL. Un
bloque que el controlador entrega como `integer` y otro como `integer64`
—RSQLite elige la clase por los valores de cada bloque— se unen como
`integer64` antes de contar distintos, moda y mediana. Un decimal o un
entero ancho que llega como doble desde 2^53 deja ademas `n_distintos` y
`tasa_distintos` en `no_disponible`: con bloques se contarian en R sobre
esos dobles, que no distinguen los valores. La moda de un decimal, y la
de un entero ancho entregado como `numeric`, se le pide al motor como
texto exacto en las tres vias, en PostgreSQL, SQL Server, MySQL, MariaDB
y DuckDB; si la via o el adaptador no puede construir esa forma, queda
`no_disponible` con su motivo. Las cifras de `perfil_muestra` de esa
columna salen de los mismos dobles; sin bloques, la corroboracion avisa
la diferencia en `n_distintos` y la moda contra las del motor. Un
decimal por debajo de 2^53 con mas cifras de las que guarda un doble
-`numeric(30,20)`- no entra en esta guarda. Ninguna columna cambia la
clase de un campo de la tabla: `minimo`, `maximo`, `media`, `mediana` y
`desvio` de `resumen_tabla$columnas` son siempre dobles. Cuando
`incluir_valores = FALSE`, la promesa de privacidad alcanza las tres
vias de salida: resumen SQL, `perfil_muestra` y `bloque_filas`. Se
omiten los valores de celda -incluidos moda, extremos, medianas,
centinelas y ejemplos de patrones-, se limpian la cobertura y los
motivos de las metricas que publicarian un valor de celda (los de un
estadistico como la media o el desvio se conservan: no contienen
valores), y no se conservan familias de acumuladores ni una muestra
cruda en el resultado. La limpieza recorre también los atributos de cada
hoja del resultado, incluidos los resúmenes de patrones. Los conteos,
proporciones y agregados que no son valores de celda pueden seguir
publicandose. La marca queda registrada como
`meta$incluir_valores = FALSE` en ambos resultados. Si se omite el
bloque con `bloque_muestra = "solo_agregados"`, la cobertura usa el
estado `no_solicitado`: no es un fallo ni se cuenta como una métrica no
disponible. En `muestra_motor`, la selección materializada se hace una
sola vez antes de las pasadas; el spool se relee y se verifica mediante
su trailer. Un trailer ausente publica
`spool_incompleto:trailer_ausente`; un trailer o checksum que no
coincide publica `spool_checksum_invalido`. Si la lectura materializada
falla, se cierran el resultado DBI y el archivo del spool aun cuando el
error deshaga una transacción; no queda una conexión de archivo abierta
para un finalizador posterior.

## Fallo parcial

Ningún bloque descarta al otro. Si se pide la muestra pero el motor
rechaza su consulta, o si la muestra no se puede perfilar, el resultado
sale igual con `perfil_muestra = NULL` y una fila en
`resumen_tabla$cobertura` que declara el estado `no_disponible`, el
motivo y cómo resolverlo. Si se pide sólo agregados,
`perfil_muestra = NULL` se acompaña de una fila `no_solicitado`: no se
intentó leer la muestra. Si el motor rechaza una columna, esa columna
queda con sus métricas en `no_disponible` y las demás se perfilan
enteras. Lo mismo con una columna cuyo nombre la sesión no puede
escribir: odbc pasa la consulta por la codificación nativa, y bajo el
locale `C` —el de un `Rscript` de cron en Linux— un nombre con tilde no
se puede mandar; mandarlo dejaría la conexión rota y la consulta
siguiente haría caer a R. La consulta no se envía: la columna queda en
`no_disponible` con ese motivo, y una tabla con un nombre así da
`lupa_error_codificacion_dbi`. Para leerlas, correr la sesión con un
locale UTF-8 (`LC_ALL=C.UTF-8`). RPostgres, RSQLite y duckdb reciben la
consulta en UTF-8 y leen esos nombres en cualquier locale. Una columna
que la credencial no puede leer —un `GRANT SELECT` por columnas o un
`DENY SELECT` sobre una columna— se sabe antes de leer, por el catálogo
del motor: en PostgreSQL `pg_attribute` con `has_column_privilege()`,
legibles por cualquier rol (`dbListFields()` de RPostgres no lista esas
columnas), y en SQL Server `sys.columns` con `HAS_PERMS_BY_NAME()`. La
columna aparece en `resumen_tabla$columnas` con sus métricas en
`no_disponible` y una fila de cobertura con el motivo y el remedio, no
se nombra en ninguna consulta, y las demás se perfilan enteras. SQL
Server rechaza además cualquier consulta sobre la tabla, también
`COUNT(*)`, cuando hay una columna sin permiso: la lectura va sobre una
tabla derivada con las columnas legibles, y el SQL publicado lo muestra.
Con `universo = "muestra_motor"` la columna se declara igual, en
`resumen_tabla$columnas` y en la cobertura; `TABLESAMPLE` no se puede
escribir sobre la tabla derivada, así que la muestra del motor usa otra
forma que el motor acepte o se degrada con su motivo (limitación
conocida). Con odbc las consultas se ejecutan sin preparar
(`immediate = TRUE`, como el `dbGetQuery()` de odbc): preparada, una
consulta rechazada por un permiso de columna dejaría la conexión rota y
la siguiente haría caer a R. Lo que el catálogo no ve —un sinónimo, una
tabla de otra base, una tabla temporal— se intenta leer: el rechazo del
motor se declara y la conexión sigue. Y como entonces no se sabe qué
columnas llegan enmascaradas, una fila `degradado` de
`resumen_tabla$cobertura` sobre la tabla lo declara —también si sólo
falló la consulta de `sys.masked_columns`—, y
`resumen_tabla$meta$permisos_sin_consultar` dice qué parte no contestó
(`"columnas"`, `"mascaras"` u `"origen"`, el de una vista que no se pudo
comprobar): una columna enmascarada de esa tabla se mide como si la
máscara fuera el valor. En MySQL y MariaDB el catálogo ni siquiera lista
una columna sin permiso. Se sabe que falta alguna, aunque no cuál: la
misma fila lo declara, con `"ocultas"`, y las filas duplicadas exactas
de la tabla no se cuentan. Y con permiso sobre columnas sueltas, MySQL
no dice si hay una columna `INVISIBLE` que la credencial no puede leer:
la fila lo declara con `"invisibles"`, y las filas duplicadas sólo se
publican si son cero.

Lo que describe la fila entera necesita todas las columnas. Si a
`perfil_muestra` le falta alguna, `general$filas_duplicadas`,
`general$filas_en_grupos_duplicados` y `general$filas_completas` quedan
`NA` cuando no son cero, y los hallazgos `filas_duplicadas` y
`filas_vacias` pasan a `cobertura_diagnosticos` con su motivo.

Un argumento que nombra una columna que existe y no se pudo leer —sin
permiso, o de un tipo que el controlador no trae— no se le aplica, y lo
demás sigue: una fila `no_disponible` de `resumen_tabla$cobertura` con
el nombre del argumento lo dice. Con `clave` la muestra es la de un
perfil sin clave, también si era compuesta: el resto de la clave no
identifica filas. Y si la regla de `aplicabilidad` de otra columna lee
la ilegible, esa columna queda sin cifras y con su motivo, porque no se
sabe a qué filas corresponde. `orden_muestra` se rechaza, y una columna
que la tabla no tiene sigue siendo un error.

Con enmascaramiento dinámico de SQL Server (`MASKED WITH`, 2016+) y una
credencial sin `UNMASK` sobre la columna o la base, el motor devuelve la
máscara y no el dato. La completitud de esa columna se publica —los no
nulos se cuentan con una expresión que el motor no enmascara—;
distintos, moda, extremos, media, mediana y desvío quedan
`no_disponible` con el motivo, la columna no entra en `perfil_muestra`
(una fila `alcance_distinto` lo dice) y `resumen_tabla$cobertura` la
declara. Con `UNMASK` se perfila entera. SQL Server tampoco admite
`COUNT(DISTINCT)`, `GROUP BY`, `ORDER BY` ni `MIN`/`MAX` sobre `text`,
`ntext`, `image`, `xml` y `geography`. El catálogo reconoce esos tipos
antes de armar las consultas: `validos` se conserva con la expresión de
nulos, mientras `n_distintos` y `moda` quedan `no_disponible` con su
motivo y no se manda una sentencia que el motor rechazaría. Si
`orden_muestra` pide una de esas columnas, la llamada se rechaza antes
de enviar el orden. En una vista SQL Server,
`universo = "muestra_motor"` usa el límite pseudoaleatorio compatible en
vez de `TABLESAMPLE`, que sólo acepta tablas locales. Limitación: el
catálogo no resuelve el objeto al que apunta un sinónimo. Si apunta a
una vista, `muestra_motor` prueba `TABLESAMPLE`, el motor lo rechaza y
la vía pasa al límite pseudoaleatorio; si apunta a una tabla con `text`,
`ntext`, `image`, `xml` o `geography`, la vía pide los distintos y la
moda de esas columnas, el motor los rechaza y quedan sin medir. Con
`XACT_ABORT ON` y una transacción abierta, en los dos casos el motor
deshace la transacción, y la vía lo informa con
`lupa_error_transaccion_dbi`. Si la lectura de la muestra falla, la
columna que la hace fallar se busca por descarte leyendo las MISMAS
filas que la muestra con menos columnas —un fallo que está en una fila
que no es la primera, como el `CAST` de un texto sucio en una vista,
también se encuentra—; la muestra sale con las demás y una fila
`alcance_distinto` nombra la culpable. Si una vista falla en una fila
durante `universo = "muestra_motor"` o `bloque_filas`, la vía intenta el
mismo resumen SQL sobre la tabla completa: así conserva las métricas de
las columnas sanas y declara la muestra o el recorrido de bloques como
`no_disponible`, en vez de convertir todas las columnas en `NA`. Si el
resumen completo tampoco puede ejecutarse sobre la vista, sólo se
conservan las métricas que el motor alcanzó a contestar y las demás
quedan `no_disponible`; la cobertura identifica la columna o la consulta
que impidió completar el resumen. El nombre de la tabla se normaliza
antes de la primera llamada a la conexión, también la que comprueba que
existe: un nombre marcado `latin1` —el que da
`read.csv(encoding = "latin1")`— se convierte a UTF-8 y se lee, y uno
con bytes que no son UTF-8 válido y no declaran su codificación
—[`read.csv()`](https://rdrr.io/r/utils/read.table.html) sin
`fileEncoding` sobre un archivo latin1— no se adivina: con odbc da
`lupa_error_codificacion_dbi` antes de tocar la conexión, que así no
queda rota. Una columna de `orden_muestra` que la sesión no puede
escribir da también `lupa_error_codificacion_dbi`, con ese remedio: no
la rechazó el motor, no se le mandó. Los **valores** de texto tienen el
mismo origen. Bajo un locale que no es UTF-8, FreeTDS entrega las
columnas de texto no Unicode (`varchar`, `char`, `text`) en latin1 y
odbc las marca UTF-8 sin convertirlas; las `nvarchar` llegan en UTF-8.
Un valor así se lee como latin1 —lo que es—, y no como texto UTF-8 roto:
no se publica el hallazgo de bytes que no forman UTF-8 válido, que sería
del controlador y no del dato, y los valores entran en los análisis de
texto y en las comparaciones de
[`relaciones_coleccion()`](https://sebollin.github.io/lupa/reference/relaciones_coleccion.md).
Lo que no se puede recuperar es un carácter que no está en latin1 —el
signo del euro—: el controlador lo entrega como `?`. Por eso cada
columna de texto no Unicode leída bajo una sesión así queda en
`resumen_tabla$cobertura` con estado `degradado`, el motivo y el remedio
—correr con un locale UTF-8—, salvo que el controlador haya entregado en
ella texto UTF-8 no ASCII (está configurado en UTF-8). Bajo una sesión
UTF-8, la columna que el controlador entregue en latin1 —un
`ClientCharset` configurado así— se lee igual y se declara igual. Los
[`stop()`](https://rdrr.io/r/base/stop.html) de esta vía llevan clase de
condición propia —todas heredan de `lupa_error_dbi`— para que se puedan
rescatar con [`tryCatch()`](https://rdrr.io/r/base/conditions.html):
`lupa_error_conexion_dbi`, `lupa_error_tabla_dbi`,
`lupa_error_campos_dbi`, `lupa_error_conteo_dbi`,
`lupa_error_esquema_dbi`, `lupa_error_codificacion_dbi`,
`lupa_error_argumento_dbi`, `lupa_error_transaccion_dbi` y
`lupa_error_integer64`. La última sale cuando la lectura por bloques
recibe una columna `integer64` y `bit64` no está instalado: sin él R
iguala entre sí todos los valores negativos. Sin bloques, los agregados
que calcula el motor se devuelven y la muestra no, con un aviso que dice
por qué. Alcanza `bit64` 4.0.5 o posterior.

## Conexión perdida

Si la conexión se pierde mientras se la lee —el servidor termina la
sesión, se corta la red, alguien la cierra—, la llamada se corta con
`lupa_error_conexion_dbi` y no devuelve un perfil parcial. Vale para
toda función que recibe una conexión:
[`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md),
[`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md),
[`plan_medicion_dbi()`](https://sebollin.github.io/lupa/reference/plan_medicion_dbi.md),
[`conformidad_dbi()`](https://sebollin.github.io/lupa/reference/conformidad_dbi.md),
[`coleccion()`](https://sebollin.github.io/lupa/reference/coleccion.md),
[`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md)
—que no saltea la tabla y sigue—,
[`estimar_costo_coleccion()`](https://sebollin.github.io/lupa/reference/estimar_costo_coleccion.md),
[`relaciones_coleccion()`](https://sebollin.github.io/lupa/reference/relaciones_coleccion.md)
y
[`detectar_tablas_codigos()`](https://sebollin.github.io/lupa/reference/detectar_tablas_codigos.md).
Después del corte no se manda ninguna sentencia más por esa conexión,
tampoco las de limpieza: con odbc y FreeTDS la sentencia siguiente a un
corte hace caer a R. El mensaje trae lo que dijo el motor en el primer
error.

La pérdida se reconoce sin mandar nada de más: en el error del
controlador —su código o el encabezado de su mensaje, no el SQL ni los
datos—, en
[`DBI::dbIsValid()`](https://dbi.r-dbi.org/reference/dbIsValid.html)
cuando deja de ser cierto a mitad de la llamada, y en el identificador
de sesión que el controlador guarda del lado del cliente. Esto último
cubre a los controladores que reabren la sesión sin avisar —RPostgres
siempre, RMariaDB con `reconnect = TRUE`—: lo leído después se leería en
otra sesión, sin las tablas temporales ni los ajustes de la primera. El
identificador se compara en cada error que no se reconoce, al cerrar un
resultado, entre una tabla y la siguiente de una colección y al terminar
la llamada; si cambió, la llamada se corta igual.

El paquete no vuelve a usar una conexión en la que reconoció un corte:
una llamada posterior sobre esa misma conexión falla con
`lupa_error_conexion_dbi` sin mandarle ni preguntarle nada al
controlador, también después de cerrada. Vale aunque el controlador la
reabra —RPostgres, RMariaDB con `reconnect = TRUE`—: la sesión nueva ya
no tiene la transacción abierta, las tablas temporales, el esquema o la
base elegidos, el rol ni los parámetros de sesión de la que se cortó, y
un perfil leído ahí saldría de otro lugar sin avisar. Hay que cerrarla
con
[`DBI::dbDisconnect()`](https://dbi.r-dbi.org/reference/dbDisconnect.html)
y abrir otra. La marca va en la conexión misma: la ven todos los nombres
de esa conexión y ninguna otra, no impide que se la recolecte, y una
conexión nueva nunca se toma por perdida.

Un error que el servidor informa no es un corte, diga lo que diga su
texto: si pudo informarlo, la sesión sigue. Importa porque reconocer un
corte cuesta la conexión entera. Con RPostgres deciden la gravedad —sólo
`FATAL` y `PANIC` terminan la sesión— y las frases que escribe el
cliente, que no traen gravedad: una función que levanta un error con el
texto de un corte, o una tabla foránea cuyo servidor remoto se cae a
mitad de la consulta, dan un `ERROR` común y la conexión sigue
sirviendo. Con RSQLite y duckdb el texto se confirma con
[`DBI::dbIsValid()`](https://dbi.r-dbi.org/reference/dbIsValid.html),
que ahí contesta sin mandar nada.

Límites conocidos. Con RMariaDB y RMySQL decide el número del error, y
con odbc y FreeTDS sólo hay texto: esos controladores no dicen, sin
mandar una sentencia, si la conexión sigue abierta. Una rutina que
levanta a propósito el número de un error del cliente
(`SIGNAL ... MYSQL_ERRNO = 2013`), o un lote con
`RAISERROR('Communication link failure', ...)`, se toman por un corte;
las sentencias que manda el paquete a SQL Server no pueden recibir ese
texto, porque ahí una vista o una función no pueden levantar un error
propio. RMySQL no deja reconocer la misma conexión entre una llamada y
otra: ahí no se recuerda nada, y la llamada siguiente vuelve a cortarse
por el error del controlador, que no reabre la sesión. RPostgres no
entrega el estado `SQLSTATE` y el texto del servidor sale en su idioma:
con mensajes que no estén en inglés o en castellano, una cancelación se
publica como `rechazada` y una sesión terminada por el servidor puede no
reconocerse en el error, aunque sí por el identificador de sesión.
FreeTDS entrega siempre el estado `00000`: con SQL Server todo se
reconoce por el texto, en inglés o en castellano. No se midió un
intermediario de conexiones en modo transacción, el controlador ODBC de
Microsoft, psqlODBC, Oracle ni JDBC: ahí sólo vale el estado `SQLSTATE`
cuando la condición lo trae.

## Dentro de una transacción

La vía se puede correr dentro de una transacción abierta por el usuario
—es lo que recomienda el motivo de `consistencia` para una lectura
consistente—. En PostgreSQL un error cualquiera aborta la transacción, y
la vía manda consultas que pueden fallar a propósito —las sondas de
dialecto— o por el dato —una métrica que el motor no calcula sobre un
tipo, una vista rota—: con una transacción abierta, cada sentencia de la
vía va entre un `SAVEPOINT` propio y su `RELEASE`, y si falla se vuelve
con `ROLLBACK TO SAVEPOINT`. La transacción se reconoce por RPostgres
(`dbBegin()`, `dbWithTransaction()`) o por el motor, para un `BEGIN`
mandado a mano. El paquete nunca manda `BEGIN`, `COMMIT` ni `ROLLBACK`
sobre la transacción del usuario; fuera de una transacción no agrega
ninguna sentencia de ese tipo. Lo mismo vale para
[`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md),
[`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md)
y
[`relaciones_coleccion()`](https://sebollin.github.io/lupa/reference/relaciones_coleccion.md).
La única excepción es `compilar = TRUE` de
[`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
y
[`plan_medicion_dbi()`](https://sebollin.github.io/lupa/reference/plan_medicion_dbi.md)
en PostgreSQL sin transacción del usuario: cada sentencia se compila en
una transacción propia que se revierte (ver la sección Compilación de
[`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)).
Si la transacción ya estaba abortada al llamar —en PostgreSQL un error
anterior la deja rechazando toda sentencia hasta que termine—, la
llamada falla con `lupa_error_transaccion_dbi` y lo dice, en lugar de
informar que la tabla no existe: hay que deshacerla con
[`DBI::dbRollback()`](https://dbi.r-dbi.org/reference/transactions.html)
y volver a llamar. La conexión sigue sirviendo. Vale para toda función
que recibe una conexión o una colección. SQL Server puede deshacer la
transacción completa ante un error de ejecución, incluso con
`XACT_ABORT` apagado: antes y después de cada envío y lectura la vía
mide `@TRANCOUNT` y `XACT_STATE()`. Si cambian, levanta
`lupa_error_transaccion_dbi` y no continúa leyendo en autocommit como si
la instantánea siguiera viva. Si la sesión tiene
`IMPLICIT_TRANSACTIONS ON`, el motivo lo declara como una transacción
implícita de la sesión, no como una transacción abierta por el usuario.
`SAVE TRANSACTION` no evita los errores del motor que deshacen la
transacción completa. La etapa publicada en el motivo es la que detectó
el cambio: `dbSendQuery`, `dbFetch` o `dbClearResult`. Las sondas de
sintaxis de otros motores no se ejecutan cuando el controlador ya fue
reconocido; así se evita que `XACT_ABORT ON` aborte la transacción por
una sentencia que no corresponde a ese motor. Un desbordamiento de datos
que el motor no puede aislar puede abortarla igualmente y queda
documentado en `lupa_error_transaccion_dbi`. MySQL, MariaDB y SQLite no
abortan la transacción por el error de una consulta. DuckDB sí la
aborta, por cualquier error del motor —también el de una forma candidata
que el motor no tiene, que es la respuesta esperada de una prueba de
capacidad—, sin avisar: el
[`DBI::dbCommit()`](https://dbi.r-dbi.org/reference/transactions.html)
siguiente devuelve `TRUE` y pierde lo hecho en ella, y DuckDB no tiene
`SAVEPOINT` para aislarlo. Por eso, con una transacción abierta en
DuckDB la llamada se niega con `lupa_error_transaccion_dbi` antes de
leer nada, y también si no puede saberlo (una transacción ya abortada).
Lo averigua con dos sentencias `SELECT CAST(txid_current() AS VARCHAR)`,
que no tocan la transacción ni dependen de cómo la conexión entrega las
fechas o los enteros: son las únicas que la vía manda de más, sólo en
DuckDB, y el plan las cuenta con la clase
`guarda de transaccion abierta (DuckDB)`. Se mandan una vez por llamada:
en una colección, una vez para todas las tablas, y no entran en la
cuenta de ninguna. Lo mismo vale para las demás funciones que reciben
una conexión. Fuera de una transacción, un objeto que falla al leerse
—una vista que convierte un texto sucio— no deja nada abortado.

## Muestra y aproximaciones

`resumen_tabla$columnas` trae `n_faltantes_disfrazados`, contados por el
motor en la tabla entera, si la muestra lee una parte de sus filas: con
una `muestra` finita, o con `muestra = Inf` si `max_celdas_muestra` o
`max_bytes_muestra` cortaron la lectura. El plan cuenta en su máximo las
consultas de este último caso, que se conoce al leer. Si la lectura
alcanzó a la tabla entera, como por omisión, la columna no está: la
cifra es la de `perfil_muestra$columnas`. Con
`bloque_muestra = "solo_agregados"` la trae sólo una `muestra` finita, y
con `bloque_filas` no la trae nunca.

La cuenta de faltantes disfrazados de la tabla completa se publica
separada del perfil de muestra:
`resumen_tabla$columnas$n_faltantes_disfrazados` y la fila homonima de
`resumen_tabla$sql` describen el universo que figura en `alcance` y
`universo`. `perfil_muestra` conserva sus propios conteos, hallazgos y
severidades, y no se reemplaza con esta cifra. La cuenta SQL se publica
como `calculado` solo cuando reproduce las guardas de
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md);
si no, queda `NA` y `resumen_tabla$cobertura` explica la degradacion.
Una columna sin ningún centinela aplicable, o lógica, cuenta 0. Si el
resumen no puede contar los de una columna, la cifra sale de
`perfil_muestra`: `calculado` si la muestra lee todas las filas donde la
columna se aplica, `estimado` si la eligió la huella de la clave
(llevada a esas filas de la tabla) y `no_disponible`, con lo que contó
la muestra, si son las primeras filas, si no se sabe en cuántas se
aplica la columna o si no vio ninguno. Las filas duplicadas exactas y
las cifras de una columna cuya regla de `aplicabilidad` lee un texto con
ausencia declarada dependen de cómo está escrita cada celda (`S/D` y
`s/d`, `999` y `999.0`). La regla entra en el SQL con las escrituras
corrientes —la cadena como se declaró, en minúsculas, en mayúsculas y
con la inicial en mayúscula; el número, sin ceros de más— y sus cifras
se publican si los valores que la corrida leyó en la columna confirman
que no hay otra. Si no, y para los duplicados, salen de `perfil_muestra`
con `muestra = Inf` o una muestra que alcanza a toda la tabla
(`metodo = "perfil_muestra"` en `resumen_tabla$sql`, sin otra consulta).
Con una parte de la tabla, los duplicados se cuentan en el motor con las
escrituras leídas y la regla sin confirmar queda `no_disponible`. Los
valores de un texto de `columnas_opcionales` con cadenas declaradas no
se leen para otra cosa: en ese caso se piden aparte, una consulta por
columna, si `max_consultas` alcanza para todas y para cerrar la corrida.
`universo = "muestra_motor"` sondea las formas declaradas por el
adaptador y usa `TABLESAMPLE` cuando el motor lo acepta, o una función
pseudoaleatoria con el límite del dialecto. Si ninguna forma es
compatible, las métricas SQL quedan en `no_disponible`: no se sustituyen
por resultados de la tabla completa. La estimación de bytes de SQL
Server usa `sys.partitions` y `sys.allocation_units`, que no requieren
`VIEW DATABASE STATE` para una tabla accesible al usuario. Si el
catálogo no se puede leer, esa consulta interna queda en la metadata sin
convertirse en una falla de consulta solicitada. Cada registro publica
`alcance`, `universo`, `tamano_muestra`, `fraccion`, `metodo` y
`error_esperado`. En `resumen_tabla$meta$muestreo`, `tamano_muestra`
conserva el nombre historico y declara el tamano efectivo solicitado a
la consulta; `filas_solicitadas` y `filas_pedidas` declaran el pedido
original y `filas_obtenidas` las filas que devolvio el spool. La
materializacion publica `muestra_id`, `snapshot_id`, `orden_id`,
`n_filas`, `bytes`, `checksum`, backend, version y presupuesto en
`meta$materializacion`; las pasadas publican el mismo `muestra_id`.
También publica la estimación de bytes por fila del catálogo, los bytes
medidos, la fracción real materializada y `tope_que_mando` cuando un
tope recortó la copia. La estimación sólo fija el primer bloque: el
tamaño medido gobierna los siguientes y la parte que entra se conserva
cuando el presupuesto se agota. El contrato de `perfil_muestra` es campo
por campo: `meta$filas_analizadas` es la cantidad efectivamente
entregada a los diagnósticos; `hallazgos` solo contiene familias
disponibles; y `cobertura_diagnosticos` tiene una fila por familia no
evaluada. `meta$origen_dbi$muestreo` conserva filas solicitadas,
entregadas, reproducibilidad, `muestra_id`, `snapshot_id` y checksum. El
método de impresión remite a esa cobertura cuando el campo no está
disponible; no reemplaza la ausencia con `NULL` silencioso. Cuando el
orden de la muestra del motor no se demostró estable, cada traza de
`hallazgos` se publica `no_disponible` con
`alcance = "orden_muestra_no_estable"`, sin índices ni claves y con su
total; los patrones raros conservan su cantidad y retiran sus nombres.
Bajo `bloque_filas`, `perfil_muestra` sigue siendo la muestra
diagnóstica acotada por `muestra`, `max_celdas_muestra` y
`max_bytes_muestra`; no es la cobertura completa. Por eso
`perfil_muestra$general$filas` es el tamaño de esa muestra y la
cobertura se lee en `meta$bloques$filas_vistas`. En `muestra_motor`,
todas las metricas SQL salvo `n` describen la relacion muestreada; `n`
es el total de la tabla completa y esta marcado con
`alcance = "tabla_completa"`, `metodo = "conteo_universo"` y
`error_esperado = "no_aplica"`. Los conteos `n_validos`, `n_faltantes`,
`prop_faltantes`, `n_distintos`, `tasa_distintos`, `n_ceros`,
`n_negativos` y `frecuencia_moda` son observaciones de esa muestra, no
extrapolaciones al universo. Sus motivos declaran la escala local y el
denominador `n_total_consulta` cuando corresponde. `TABLESAMPLE SYSTEM`
es la fuente preferida cuando el adaptador la declara y la sonda la
acepta; publica `metodo_muestreo = "tablesample_system"`,
`sesgo_muestreo = "por_bloques"` y el motivo estable
`sesgo_muestreo:tablesample_system_por_bloques`. Si se usa el fallback
`random_limit` con `NEWID()`, la metadata publica
`metodo_muestreo = "random_limit"`, `funcion_muestreo = "newid"`,
`sesgo_muestreo = "por_fila"` y
`sesgo_muestreo:random_limit_newid_por_fila`. Ese fallback se acepta
solo si la politica de costo conserva `n_total`, la proyeccion, la tasa
y sus tres umbrales; si no, la mediana queda `no_disponible` con
`capacidad_no_aceptada:newid_costo_excede_presupuesto` aunque se
silencien los avisos. Si `TABLESAMPLE` devuelve cero o menos de la mitad
de las filas pedidas, se intenta una vez con una forma de muestreo más
amplia. Si el reintento logra una muestra suficiente, se conservan en
`meta$muestreo` ambos métodos y no se emite un aviso por la escasez
transitoria. Si la muestra final sigue corta, se publica el aviso y las
métricas de alcance quedan con el estado correspondiente. Un
`random_limit` que devuelve cero conserva el motivo
`muestra_vacia:random_limit_sin_filas` (o el método efectivo
equivalente). Esto no permite concluir que la columna esté vacía, por lo
que no se publica cero ni se dispara la cascada `sin_valores`. Una
muestra no vacía sin valores válidos usa
`muestra_inestable:sin_valores_validos`; una capacidad no aceptada usa
`capacidad_no_aceptada:...`. `n` conserva el conteo de la tabla
completa. Hay dos excepciones, en las que lo perfilado no es la muestra
pedida: si la materialización queda recortada por
`max_bytes_materializacion`, o si no se puede leer y lo que queda es el
perfil aislado de las columnas legibles, `n` es la cantidad de filas
perfiladas, para que las demás cuentas se lean contra ellas y no contra
el total de la tabla.

Con `bloque_muestra = "solo_agregados"` cada sentencia sobre la muestra
del motor sortea la suya. Lo que decide los agregados de una columna -la
cuenta de sus valores, su magnitud, la media y el desvío- sale del lote
de agregados, una sola sentencia: si la magnitud pide la media o el
desvío escalados (valores de más de `1e150` o de menos de `1e-150` en
valor absoluto), no se recalculan en otra consulta, que sortearía otra
muestra, y quedan `no_disponible` con su motivo. La moda, la mediana y
los distintos se calculan cada uno en su sentencia, sobre su propia
muestra; las cotas de la moda y de los distintos se comprueban dentro de
esa sentencia (ver el `consulta_id`). Con `"con_muestra"` todo sale de
la única muestra materializada en el spool.

Un estado que afirma un valor (`calculado`, `estimado`,
`observado_muestra`) nunca se publica con el valor ausente. Si el valor
falta, el registro dice por qué: `sin_valores` cuando la columna no
tiene valores no nulos en la tabla completa (en la muestra,
`no_disponible` con `muestra_inestable:sin_valores_validos`; si tiene
valores no nulos y ninguno entra en las magnitudes, el motivo dice qué
hay: faltantes disfrazados, `NaN` o infinitos, o textos que no se leen
como número); `no_aplica` para una métrica numérica sobre una columna
que no lo es, para el desvío con menos de dos valores y para la moda
cuando ningún valor de la tabla se repite; `no_disponible` en cualquier
otro caso, también la moda de una muestra sin repetidos, porque la tabla
puede tenerla.

Una columna de texto que
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
lee como número tiene magnitudes, declare o no `cadenas_ausencia`.
Reusan la lectura de valores crudos de la regla de ausencia, sin otra
consulta, y publican `metodo = "texto_numerico"` con el `consulta_id` de
esa lectura. Con `muestra = Inf`, la lectura por omisión, la tabla
entera ya está en el perfil de la muestra y la regla de ausencia no
manda esa lectura: las magnitudes salen del perfil de
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
sobre todas las filas, con `metodo = "perfil_muestra"`, como en la
muestra del motor. Con `bloque_filas` salen de los valores distintos que
la lectura ya reúne para los distintos y la moda, también con
`metodo = "texto_numerico"`. Si la columna tiene más de los que esa
lectura guarda, o no se pidieron, las da el perfil de la muestra cuando
lee la tabla entera, y si no, quedan `no_disponible` y la cobertura lo
dice. Sus estados son los de una columna numérica: `calculado`,
`estimado` u `observado_muestra` según el universo, `no_solicitado` para
lo no pedido en `metricas`, `sin_valores` sin valores y `no_aplica` para
el desvío con menos de dos valores. Una columna que la memoria no lee
como número conserva su `no_aplica`. Cada valor distinto se lee y se
agrega como en
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md):
la media y el desvío son el doble más cercano de los exactos, y un
entero que un doble no sostiene, entre los valores que entran en las
magnitudes, deja sus cifras sin publicar (`omitidos_precision`) aunque
la columna se lea como `doble` o tenga valores no finitos. El signo de
un cero (`-0` frente a `0`) en el mínimo, el máximo o la mediana puede
diferir del de
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
que conserva el del primer cero en el orden de las filas. Con más filas
que las que
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
usa para inferir el tipo, lo decide su inferencia sobre una muestra
uniforme de filas de ese tamaño, sacada de los valores y sus cuentas; si
con las cuentas la decisión puede cambiar según qué filas caen en la
muestra, las magnitudes quedan `no_disponible` y el motivo dice qué la
cambia. La decisión supone que la muestra de
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md) no
depende de los valores de la columna:
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md) la
elige por la huella de la tabla entera, y una tabla construida para
inclinar esa huella puede llevar a que el motor publique cifras (las
correctas de la tabla entera) donde
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
sobre la tabla leída clasifica distinto. Con más de 100.000 valores
distintos se leen los más frecuentes, el `NULL` primero, y la columna
conserva su `no_aplica` sólo si ninguna fila no leída la haría numérica;
sin `cadenas_ausencia` declaradas lo conserva siempre. Con
`bloque_muestra = "solo_agregados"` y `muestra = Inf` en la tabla
completa no se lee ningún valor, y un texto con números conserva su
`no_aplica`.

El estado de cada magnitud sigue una precedencia, la misma en las tres
vías: `no_solicitado`, `omitido_por_privacidad`, el `no_aplica` de una
columna no numérica, sin valores, `columnas_codigo`, el desvío con menos
de dos valores y la cifra.

En una muestra, `error_esperado` vale `no_estimado` para metricas cuyo
error podria calcularse bajo un plan probabilistico pero no se calculo,
`no_estimable` para la moda, la mediana y la cardinalidad observada, que
no tienen una cota simple sin supuestos o un estimador declarado, y
`no_aplica` cuando no hubo muestreo efectivo. El `motivo` de cada
registro explica la distincion. `metodo`, `tamano_muestra` y `fraccion`
conservan las condiciones de la corrida; no se publica una cota numerica
sin una formula justificada. Si la materialización completa falla y sólo
se puede construir un perfil aislado de las columnas legibles, ese
perfil queda como diagnóstico. Las métricas SQL del resumen pasan a
`no_disponible`, con `tamano_muestra` y `fraccion` en `NA`, y la
cobertura nombra que la muestra aislada no representa la materialización
solicitada. Los distintos de una muestra se publican como cardinalidad
de la muestra, no como cardinalidad del universo. `estrategia_distintos`
es explicita y vale `"exacta"` por omision: calcula `COUNT(DISTINCT)`
sobre las filas de la corrida. `"aproximada_motor"` sondea una funcion
nativa y, si no hay una capacidad aceptada, deja la metrica
`no_disponible`; nunca ejecuta el conteo exacto como repliegue.
`"catalogo"` lee `pg_stats.n_distinct` y publica `estimado_catalogo`
sólo cuando `universo = "tabla_completa"`. Con
`universo = "muestra_motor"` queda `no_disponible`, porque el catálogo
describe la relación entera y la corrida mide un subconjunto; no se
inventa una equivalencia entre universos. `"omitida"` no emite la
consulta. Cada resultado y el atributo `meta$estrategia_distintos`
separan `estrategia_solicitada`, `estrategia_resuelta` y `estado`.

Las comparaciones que tienen una cota dura usan solo valores del mismo
grupo de consistencia. El grupo queda probado por el `consulta_id` que
ya se registra en `resumen_tabla$sql`: dos metricas con el mismo
identificador salieron de la misma sentencia. La consulta exacta de
distintos trae el conteo de no nulos `AS n_validos_guard` junto a
`COUNT(DISTINCT columna)`. Si una capacidad aproximada sólo construye
una consulta completa y no puede traer ese guardian, la cota no se
comprueba y el motivo lo declara; no se atribuye un valor imposible al
motor. La consulta de la moda intenta traer
`SUM(COUNT(*)) OVER () AS n_validos_guard` junto a su frecuencia. La
forma se sondea antes de usarla; si el motor la rechaza, se conserva la
consulta anterior y `meta$moda_guardian` publica el repliegue. Cuando la
sonda pasa, la cota `frecuencia_moda <= n_validos` se comprueba dentro
de la misma sentencia y el motivo de la métrica lo declara.
`meta$snapshot` queda en `FALSE`, siguiendo la declaracion de
colecciones: no hubo lectura instantanea del motor. `snapshot_id`
identifica positivamente la materializacion cliente, pero solo se
publica evidencia positiva de snapshot transaccional cuando el adaptador
la demuestra. La cobertura agrega una entrada concreta solo si
`n_validos` y `n_distintos` son exactos, incoherentes y provienen de
grupos distintos; su motivo conserva ambas sentencias. La mediana
muestral que no tiene una forma consolidada o escalar, y la de cada
columna que no puede usar la consolidada (un decimal, un `float8` de
PostgreSQL o una columna con extremos), usa una sola CTE con
`COUNT(*) OVER ()`, `ROW_NUMBER() OVER` y el promedio de las posiciones
centrales, elegidas sin dividir; con extremos, el promedio no desborda y
sigue en la misma sentencia. La sonda barata repite esa construccion
sobre `SELECT 1.0 UNION ALL ... SELECT 4.0`, exige `2.5` y un control
negativo que falle; no se sondea la tabla de produccion. Si esa
capacidad falla, la mediana se publica como `no_disponible` con
`capacidad_no_aceptada:sonda_mediana_cte_ventana`, nunca como
`dos_consultas` bajo `muestra_motor`. Si la preparación no la probó
—porque hay mediana consolidada— y una columna decimal o un `float8` de
PostgreSQL la van a necesitar,
[`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
cuenta esa prueba y su control negativo entre los portones; la que deja
la consolidada por sus extremos depende de los datos y no se anticipa.

Las cotas de error no documentadas de una aproximacion nativa quedan
como `"desconocido"`. Una aproximacion solo se consolida cuando entrega
una expresion que se puede incrustar en el `SELECT`; si solo construye
una consulta completa, se emite por separado. Una consulta no emitida o
sin un valor utilizable queda `no_disponible`.

## Motores medidos

El camino principal es PostgreSQL por RPostgres, en la 9.3 y en la 16, y
SQL Server 2022 por odbc con el controlador FreeTDS, en sesiones UTF-8 y
bajo el locale `C` de un `Rscript` de cron. Los siete motores
—PostgreSQL 9.3 y 16, SQL Server 2022, MySQL y MariaDB (RMariaDB),
SQLite (RSQLite) y duckdb— se verifican contra el motor real con el
guion `benchmark/verificar_motor.R`, y SQLite y duckdb se ejercitan
además en las pruebas del paquete. Con otro motor, otro controlador u
otra versión la función corre por la vía portable (ver «Dialecto») y
declara en la cobertura lo que no pudo medir, pero sus cifras no están
comprobadas contra ese motor. Las configuraciones avanzadas —una
transacción abierta por el usuario, permisos por columna,
enmascaramiento dinámico, `universo = "muestra_motor"`, `bloque_filas`—
tienen sus limitaciones conocidas en «Fallo parcial» y «Dentro de una
transacción».

## Dialecto

Acotar filas no es SQL estándar. En vez de suponer `LIMIT`, la función
sondea el motor con una consulta de cero filas y elige la primera
capacidad que acepte: `LIMIT n [OFFSET k]`, `TOP (n)` y
`OFFSET … FETCH NEXT`, `FETCH FIRST … ROWS ONLY`, o `ROWNUM`. Si ninguna
sirve queda la vía portable, que acota en el cliente con `dbSendQuery()`
y `dbFetch(n)`; en ese caso la mediana exacta se declara no disponible
en vez de traer media tabla a memoria. El alias de subconsulta se
escribe con `AS` o sin él según el motor, y los alias de columna van
comillados y se comparan sin distinguir caja, porque hay motores que los
pliegan a mayúsculas. Para los motores del dialecto `limit`, la mediana
exacta usa una sola sentencia: el `COUNT` queda como subconsulta escalar
de la consulta que ordena y recorta. La forma se sondea antes de usarla;
en SQLite y PostgreSQL se usan `%` y `/` con division entera. Bajo
`muestra_motor`, los dialectos sin una forma escalar ni consolidada usan
la CTE de ventanas descrita arriba y no degradan a `dos_consultas`. En
`tabla_completa` se conserva el camino previo, incluido `dos_consultas`
si es el que resuelve ese dialecto; `PERCENTILE_CONT` no cambia.
`dos_consultas` necesita el conteo de valores no nulos para el salto: si
`metricas` no incluye `"validos"`, la mediana lo cuenta en una consulta
propia y sale igual que con todas las métricas. La mediana consolidada
tambien se sondea antes de usarla; en SQL Server requiere nivel de
compatibilidad \>= 110. Se sondea; estos son los motivos conocidos de
que no se active: la funcion no esta disponible, el motor rechaza la
sonda o devuelve el percentil sin todas sus cifras. La prueba lee una
fila con un valor de más de 1e8 y otro de menos de 1e-10 y exige los dos
idénticos: MariaDB tipa `PERCENTILE_CONT` como `double(18,10)`, que
satura en 1e8 y redondea a diez decimales, y por eso usa la mediana por
columna como MySQL. En ese caso el mensaje del motor queda en
`meta$mediana_consolidada$motivo` —sin sus literales con la protección
activa, entero sin ella, como todo mensaje del motor: ver «Datos
personales»—, y se conserva la mediana por columna. La mediana de un
decimal no entra en la consolidada: en MySQL, MariaDB, SQL Server,
PostgreSQL y DuckDB se piden, en el tipo de la columna, la suma de sus
una o dos filas centrales y cuántas son, y R divide: es el doble más
cercano de la mediana exacta, por la tabla completa y por la muestra del
motor. Cuesta una consulta por columna decimal, que el plan cuenta. Con
`bloque_filas` y en el resumen de la muestra del motor con
`bloque_muestra = "con_muestra"` (el spool), la mediana de un decimal
que el controlador entrega como doble también es la del decimal: por
bloques, con una cantidad impar la central es un valor y su doble es el
más cercano, y con dos centrales que caen en el mismo doble la mediana
cae en él; con dos centrales distintas se le piden al motor como texto,
con el mismo salto que la vía de dos consultas —una consulta ordenada
por columna—, y R las suma. `money` de SQL Server se pide siempre,
porque odbc no lo lee al doble más cercano. El spool ya trae cada
decimal como texto y la calcula de ahí. `PERCENTILE_CONT` interpola en
doble, y la de un decimal quedaba a un ulp del doble más cercano (la de
0,10 y 0,20 daba 0,15000000000000002, el promedio de los dobles); en
DuckDB, además, interpola un `DECIMAL` en su propia escala y trunca, y
convierte a doble un decimal de más de 18 cifras sin dar el más cercano:
ahí la suma se lee por su texto. `AVG(x * 1.0)` necesita una cifra de
escala más que la columna y en la escala máxima del motor —30 en MySQL,
38 en MariaDB— se recortaba (la mediana de 1e-30 y 2e-30 salía 2e-30).
La mediana consolidada de las demás columnas numéricas interpola en
doble y puede quedar a una unidad de la última cifra del doble más
cercano.

## Lo que el motor guarda distinto que R

El resumen SQL describe lo que el motor tiene delante, y en estos casos
eso no es lo mismo que la tabla en R:

- **Fechas en SQLite.** SQLite no tiene tipo fecha: RSQLite guarda un
  `Date` como número de días desde 1970 y un `POSIXct` como segundos, y
  sin más información el motor los describe como números
  —`minimo = 17956`—. Con
  `DBI::dbConnect(RSQLite::SQLite(), ..., extended_types = TRUE)` la
  columna se declara temporal y `perfilar_dbi()` no le aplica agregados
  cuantitativos, y lo dice.

- **Fecha cero en MariaDB.** El `sql_mode` por omisión de MariaDB admite
  `0000-00-00` en una columna `DATE` (y `0000-00-00 00:00:00` en
  `DATETIME`), y RMariaDB la lee como la fecha `-1-11-30`.
  `perfilar_dbi()` la entrega como texto, `0000-00-00`, que es lo que
  lee RMySQL: se cuenta como fecha centinela en `perfil_muestra` —igual
  que sobre texto en
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)—
  y se publica como moda tal como está guardada;
  `resumen_tabla$cobertura` dice qué columnas llegaron como texto por
  eso (`degradado`). Con `bloque_filas` y con
  `medir_dbi(estrategia_no_sql = "bloques")` la fuente por bloques queda
  `no_disponible` (la regla, no medible) con ese motivo. Una fecha con
  el mes o el día en cero (`2024-05-00`) sigue la misma regla: RMariaDB
  la lee como el último día del mes anterior, y acá llega como texto,
  `2024-05-00`. No se cuenta como fecha, y el resto de la columna se
  perfila como fechas mientras esas celdas sean pocas, como cualquier
  texto con fechas. Un periodo contado en el motor sobre una columna con
  fechas cero o incompletas queda `no_disponible`, con cuántas filas las
  tienen.

- **`BIT` en MySQL y MariaDB.** Una columna `BIT(1)` es un lógico y una
  de más bits, el número entero que guarda, con cualquiera de los dos
  controladores: se leen con `CAST(columna AS UNSIGNED)`
  (`resumen_tabla$meta$lectura_convertida` nombra las columnas). Sin eso
  RMySQL entrega `0` en todo `BIT(1)` y los bytes como texto en los
  demás, y RMariaDB un BLOB. Más de 53 bits siguen las reglas de un
  `BIGINT UNSIGNED`.

- **`INT UNSIGNED` con RMariaDB, y `oid` en PostgreSQL.** El controlador
  los guarda en un entero con signo: desde 2^31 llegan negativos, y 2^31
  justo, ausente. Se leen como un doble, que los guarda exactos, y
  `resumen_tabla$meta$lectura_convertida` nombra las columnas
  (`entero_sin_signo`).

- **`BIGINT UNSIGNED` desde 2^63 con RMariaDB.** El controlador lo
  entrega en un entero con signo, que da la vuelta:
  `18446744073709551615` llega `-1`, y 2^63 justo, ausente. La moda es
  la celda que guarda el motor; las magnitudes, que un doble no
  representa, quedan `no_disponible`; y donde las filas se leen en R
  esos valores no se cuentan como negativos ni como faltantes.
  [`relaciones_coleccion()`](https://sebollin.github.io/lupa/reference/relaciones_coleccion.md)
  los compara por sus cifras.

- **Fechas infinitas en PostgreSQL y DuckDB.** `infinity` y `-infinity`
  —el «sin fecha de fin» de muchas tablas— se leen como `Inf` y `-Inf`,
  y se cuentan como en
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md):
  en `n_infinito_positivo` y `n_infinito_negativo`, con el hallazgo
  `valores_no_finitos`, fuera del mínimo, el máximo, la media, la
  mediana y el desvío, sin ser fechas futuras, y como fin abierto de un
  periodo. Ninguno de los dos controladores los entrega —duckdb da la
  última fecha que cabe en el tipo y RPostgres una fecha inventada,
  distinta en cada lectura—, así que cada columna de fecha se lee con
  una columna auxiliar que dice qué guarda el motor; se ve en el SQL
  publicado y no en los datos. En PostgreSQL la misma auxiliar trae los
  años de más de cuatro cifras y los de antes de Cristo, que RPostgres
  tampoco lee. La moda del resumen SQL es la celda del motor
  (`infinity`) y la de lo leído en R, `Inf`: son el mismo valor para la
  corroboración.

- **`NaN` en duckdb y PostgreSQL.** Ambos motores pueden conservar
  `NaN`, pero `perfilar_dbi()` lo lleva a la misma regla que
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md):
  cuenta como faltante, no cuenta como válido, distinto ni moda, y queda
  fuera de mínimo, máximo, media, mediana y desvío. Una columna sólo de
  `NaN` queda `sin_valores`, con moda `NA` y frecuencia 0. El hallazgo
  `valores_no_finitos` se conserva. SQLite ya entrega `NaN` como `NULL`;
  SQL Server, MySQL y MariaDB no lo guardan.

- **Infinitos.** SQLite, PostgreSQL y duckdb admiten `Inf` y `-Inf` en
  una columna de punto flotante, y el motor los cuenta en `MIN`, `MAX`,
  `AVG` y el orden de la mediana. Los estadísticos de magnitud se
  calculan sólo con valores finitos, como en
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  y con `bloque_filas`: cuando el motor responde un infinito, `minimo`,
  `maximo`, `media`, `mediana`, `desvio`, `n_ceros` y `n_negativos` se
  vuelven a pedir sobre una subconsulta que deja afuera los infinitos, y
  su `sql` lo muestra. Donde la consulta no sabe escribir el infinito, o
  sobre una muestra del motor, esas métricas quedan `no_disponible` con
  ese motivo. Un infinito es un número: no se informa como un valor que
  no se pudo leer como número.

- **`money` y `real` en PostgreSQL.** RPostgres lee `0` en toda celda
  `money`, sin avisar, y un `real` por el texto con que lo escribe el
  servidor, mientras el motor opera sobre el binario guardado
  —21.299999237060547—. Las dos columnas se leen convertidas en el
  motor: `money` como `CAST(x AS NUMERIC)` y `real` por la forma decimal
  más corta que vuelve al valor guardado —`21.3`, la cifra que lee R
  desde PostgreSQL 12—, que se calcula en el motor redondeando a 6, 7, 8
  y 9 cifras. No se toma del texto de la sesión: antes de PostgreSQL 12,
  o con `extra_float_digits` de 0 o menos en cualquier versión, ese
  texto tiene seis cifras y 1234501 se escribe `1.2345e+06` —200 valores
  distintos se leerían como 21, con un mínimo que no está en la
  columna—. Así la lectura da el valor guardado en cualquier versión y
  con cualquier `extra_float_digits` desde -6, sin tocar el estado de la
  sesión; en un empate de la última cifra puede elegir la otra forma
  corta, que vuelve al mismo `real`. Por debajo de -6 el servidor
  escribe todo doble con menos de nueve cifras, y ninguna lectura
  —tampoco la de un `double precision`— llega entera a R. La conversión
  vale para toda lectura —la muestra, `bloque_filas`, `muestra_motor`— y
  el resumen SQL calcula sus agregados sobre esa misma lectura, así que
  las vías publican la misma cifra. Las columnas convertidas y su
  expresión quedan en `resumen_tabla$meta$lectura_convertida`. Se
  reconocen por el tipo que publica
  [`DBI::dbColumnInfo()`](https://dbi.r-dbi.org/reference/dbColumnInfo.html)
  de RPostgres; con otro controlador no se convierte nada. Para
  `double precision`, PostgreSQL 12 o posterior con
  `extra_float_digits >= 1` conserva la lectura nativa: el servidor ya
  escribe una representación redonda de 17 cifras y no se agrega una
  reconstrucción que pueda cambiar el valor ni encarecer cada consulta.
  En PostgreSQL 9.3, en versiones anteriores a la 12 o con
  `extra_float_digits <= 0`, la lectura usa `float8send()` para
  decodificar los ocho bytes IEEE-754 y formar el valor exacto como
  `NUMERIC`; esto conserva también los dobles vecinos bajo una potencia
  de dos, los valores desde `2^53` y los extremos finitos. `NaN` e
  infinitos se representan por sentinelas numéricos que RPostgres vuelve
  a leer como sus valores originales. La expresión de lectura se
  mantiene sin alias para poder entrar en una consulta derivada; sólo la
  lista de proyección le agrega el alias original. Esa misma distinción
  se usa en el resumen SQL, la muestra, los bloques, las expresiones
  anidadas y las relaciones de una colección. Los agregados de esa misma
  lectura excluyen `NaN` e infinitos con sentinelas de `NUMERIC`; la
  media se escala en `NUMERIC` para no desbordar ni perder subnormales
  por underflow. La lectura nativa de PostgreSQL 12+ con 17 cifras no
  pasa por esa reconstrucción. En PostgreSQL 9.3 y en sesiones con pocas
  cifras la decodificación exacta es más costosa que la lectura nativa;
  se conserva ese costo para no publicar cifras falsas y se aplica sólo
  cuando la sesión no garantiza los 17 dígitos. Cuando la media o el
  desvío de esa lectura vuelven por una sesión de PostgreSQL 9.3 o con
  `extra_float_digits <= 0`, el resultado se decodifica por sus ocho
  bytes antes de publicarse. Así no queda recortado a 15 cifras por el
  transporte; la aritmética del motor todavía puede diferir de R en unos
  ulps, y esa diferencia se conserva como tal en la corroboración.

  **`datetimeoffset` en SQL Server.** FreeTDS puede entregar a `odbc` un
  `datetimeoffset` con desplazamiento distinto de `+00:00` ya convertido
  a UTC. Una vez perdido el desplazamiento, Lupa no puede reconstruirlo
  desde el valor recibido: la corroboración lo deja como divergencia de
  una fecha, no como diferencia de cotejamiento. Para conservar el
  desplazamiento hay que leer la columna como texto o normalizarla en la
  consulta de origen.

- **Extremos y equivalencia entre motores.** SQL Server puede desbordar
  al agregar un `float` que contiene `-DBL_MAX` o `+DBL_MAX`; en ese
  caso las métricas que desbordan quedan `no_disponible` con el mensaje
  del motor, aunque la muestra conserve el valor, y el desvío se
  recalcula escalado (ver «Magnitudes extremas»). El mismo `real` puede
  mostrar una última cifra distinta entre PostgreSQL y SQL Server porque
  RPostgres lee la forma decimal corta y FreeTDS/odbc entrega el
  `float32`; cada resumen es coherente con los valores que su
  controlador devolvió, pero la comparación entre motores puede
  declararlo `materialmente_distinto`. En un `real`, un centinela
  fraccionario se alinea a `float32`; si el valor declarado tiene más
  precisión que la representación binaria almacenada, no se considera el
  mismo centinela y no se cuentan faltantes disfrazados. La lista
  explícita de centinelas conserva además la reserva documentada de los
  valores por omisión: declarar un valor lo vuelve a contar incluso si
  aparece una sola vez. En PostgreSQL anterior a la 12, o con
  `extra_float_digits <= 0`, una combinación de `+DBL_MAX` o `-DBL_MAX`
  con infinitos se calcula sobre los finitos que sobreviven la limpieza.
  En PostgreSQL 12 o posterior con la sesión por omisión, esa misma
  combinación hace desbordar el motor y el mínimo, el máximo, la media y
  el desvío quedan `no_disponible`, con el error del motor como motivo:
  se declara, no se calcula. Si una columna que conserva ambos extremos
  finitos hace desbordar la suma de cuadrados, el desvío se recalcula
  escalado.

- **Magnitudes extremas.** Cuando el mínimo y el máximo ya medidos dejan
  el mayor valor absoluto fuera de `[1e-150, 1e150]` —donde los
  cuadrados desbordan o caen en subnormales y pierden cifras—, el desvío
  se le pide al motor sobre `x / 2^k`, centrado en la media de esos
  mismos valores, y se multiplica por `2^k`: escalar por una potencia de
  dos es exacto, y no cuesta una consulta para decidirlo. También se
  escala cuando el rango —el máximo menos el mínimo— es tan chico que
  sus cuadrados caerían en subnormales, y la magnitud se conoce aunque
  no se pidan los básicos ni se publiquen los valores. En MySQL, MariaDB
  y SQL Server la media de esas columnas sale igual,
  `AVG(x / 2^k) * 2^k`, porque la suma de `AVG()` desborda; la mediana
  de dos centrales enormes se promedia como `a / 2 + b / 2`; y por
  encima de `1e65` el centro va como doble, porque un `DECIMAL` tiene 65
  cifras. Una columna constante da `0`. Si el motor no puede, la métrica
  queda `no_disponible` con su falla en `meta$consultas$fallas` y el
  aviso: no se publica `Inf` ni un `0` sobre valores distintos.
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  y `perfilar_dbi(..., bloque_filas = n)` suman los cuadrados sin error
  en una unidad que es potencia de dos —la que deja el mayor valor en
  2^400— y que sube cuando llega un bloque que no cubre: el desvío es el
  doble más cercano también en esas magnitudes, salvo cuando el desvío
  verdadero ya no cabe en un doble (dos valores de ±1,7e308 lo tienen en
  2,4e308): ahí queda `NA`, igual que en el motor, y no `Inf`. Las
  columnas de magnitud común no cambian de consulta ni de cifra.

- **La media en coma flotante.** Cada lado suma a su modo; sobre una
  columna que mezcla magnitudes muy distintas —`1e20` junto a `1`— las
  medias pueden diferir entre motores y con la de R. La media y el
  desvío de R
  —[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
  `perfil_muestra` y `bloque_filas`— son los dobles más cercanos de la
  media y el desvío exactos de los dobles que leyó. La media y el desvío
  de un decimal que el controlador entrega como doble son los del
  decimal, los dobles más cercanos de los exactos, por la tabla
  completa, por `bloque_filas` y por la muestra del motor, con
  `bloque_muestra = "con_muestra"` y con `"solo_agregados"`. El motor
  suma en el tipo de la columna, y devuelve como texto, la columna y los
  cuadrados de sus diferencias con la media escrita en su escala —o de
  los valores, donde no hay media o las diferencias pasan de 38 cifras—,
  con expresiones elegidas para que no desborden ni redondeen con las
  cifras del tipo, las de los extremos y las filas: en SQL Server y
  duckdb la parte entera y la fracción por separado, porque la suma de
  un `decimal(38,30)` desborda; en duckdb el cuadrado con un factor de
  19 cifras, que lo lleva a 128 bits —el de dos `DECIMAL(15,0)`
  desbordaba en 64—; y donde nada de eso entra, en trozos de nueve
  cifras. R divide y saca la raíz con aritmética entera, sin
  cancelación. La muestra leída en R hace lo mismo con el texto de cada
  valor. Por la tabla completa y bajo la muestra del motor las sumas van
  en la misma consulta que los demás agregados, sin consultas de más y,
  bajo la muestra, sobre las mismas filas; por bloques, en lotes de
  hasta `tamano_lote_planos` columnas, con las expresiones que acepta el
  motor (1.664 en PostgreSQL). Un lote que el motor rechaza se parte
  hasta aislar la columna, y las demás siguen. Entran con cualquier
  `metricas`, con `incluir_valores = FALSE` —la media es un literal que
  sale de los datos, y el SQL publicado la lleva tapada— y con valores
  de 2^53 o más; en PostgreSQL, `NaN` e `Infinity` quedan fuera, como en
  la media de la tabla completa. En duckdb la media y el desvío del
  motor de esas columnas se piden sobre el doble: `x * 1.0` de un
  `DECIMAL(38,30)` desborda. Las sumas reemplazan la media y el desvío
  del motor, que los calculaba en doble: en MySQL, MariaDB y SQL Server
  promediaba el doble de cada valor, y con valores que se cancelan la
  media salía lejos (`999999999999999.99`, `-999999999999999.98`,
  `0.01`, `0.02`, `0.03` y `-0.04` daban 0,00333 por 0,005); el desvío,
  y la media con escala 30, quedaban a un ulp. Si las sumas no llegan
  —el presupuesto, o el motor rechaza el lote aun con la columna sola—,
  por la tabla completa la del motor queda sólo si su error cabe en una
  parte en mil millones (el desvío, con la guarda de los dobles; la
  media, si `n` redondeos del mayor valor no pasan de esa parte de la
  media), y si no queda `no_disponible` con el motivo; por bloques, la
  media y el desvío quedan `no_disponible`, como si la suma del motor no
  es la de lo que leyeron los bloques. Sin escala declarada —un decimal
  que el catálogo no describe— el desvío por bloques sale de los dobles,
  con su guarda; la de una tabla temporal la leen el catálogo de
  `tempdb` en SQL Server y `SHOW COLUMNS` en MySQL y MariaDB. La media y
  el desvío de una columna de coma flotante o entera que calcula el
  motor salen de su aritmética y no son, en general, el doble más
  cercano del exacto: medido sobre columnas de cuatro a nueve valores en
  los siete motores, por la tabla completa, la media quedó a uno o dos
  ulps en hasta 19 de 112 columnas (SQL Server) y el desvío a un ulp en
  6 a 11 de cada 21 a 112; con más filas la diferencia puede crecer, y
  con valores que se cancelan, más: `1e20`, `1`, `-1e20` y `2` dan 0,5
  por 0,75 en MySQL, MariaDB, SQL Server y duckdb. La corroboración
  cruzada la tolera hasta `1e-10` relativa y la declara cuando pasa de
  ahí. La media y el desvío se le piden al motor como doble donde su
  aritmética decimal los recortaría: en SQL Server
  `AVG(CAST(x AS FLOAT))`, porque `AVG` de un `numeric` devuelve seis
  decimales, y en PostgreSQL `STDDEV_SAMP(CAST(x AS DOUBLE PRECISION))`,
  porque sobre magnitudes grandes el desvío de un `numeric` sale con
  cuatro; en MySQL y MariaDB `AVG(x * 1e0)`, porque `AVG` de un
  `DECIMAL` devuelve cinco decimales. En los demás motores, `x * 1.0`.

- **El desvío de una sola pasada.** `STDEV` de SQL Server —y, con menos
  pérdida, el desvío nativo de SQLite, duckdb, MariaDB y MySQL— acumula
  en una sola pasada, y cuando la media es muy grande frente al ancho de
  la columna pierde las cifras del desvío: sobre marcas de tiempo en
  milisegundos de una ventana de un segundo, SQL Server responde `0`. El
  desvío no cambia si a cada valor se le resta una constante, así que se
  le pide al motor sobre los valores centrados en la media ya calculada:
  siempre en la consulta por columna, y en la consulta compartida —donde
  la media sale de la misma sentencia— se vuelve a pedir centrado cuando
  la media supera diez veces el desvío, o cuando respondió `0` sobre una
  columna con valores distintos, con una consulta más que el plan no
  anticipa porque depende de los datos. Su fila de `sql` lo dice. La
  resta se hace en un tipo que no pierde cifras: en SQL Server y duckdb
  una columna `real` (`FLOAT` en duckdb) restaría en 24 bits —en T-SQL
  `real - decimal` es `real`— y el desvío centrado se apartaría del de
  los valores guardados, así que se convierte a doble antes de restar;
  en SQL Server el centro de una columna de coma flotante va como
  literal `float`, que no tiene el tope de 38 cifras de un decimal. Una
  columna decimal o entera resta en su tipo, que es exacto; en SQL
  Server, si la resta pasa de 38 cifras el motor recorta la escala y
  redondea, y un empate se redondearía hacia lados distintos según el
  signo, así que el centro de un decimal nunca termina en 5. Con
  `bloque_filas` los momentos se acumulan centrados, sobre los dobles
  que entrega el controlador. El desvío de un decimal sale de las sumas
  exactas del motor (ver «La media en coma flotante»): la resta con la
  media escrita en la escala de la columna es exacta (medido en SQL
  Server, con compatibilidad 160 y 100, y en MySQL hasta
  `decimal(38,30)` y `DECIMAL(65,30)`). Sin escala declarada en SQL
  Server, MySQL y MariaDB, el de los dobles: si es tan grande frente a
  su desvío que el redondeo de cada valor a doble puede moverlo más de
  una parte en mil millones (`max |x| / desvio * 2^-53`) queda
  `no_disponible`, salvo que el tipo declare escala 0 —`numeric(18,0)`,
  `decimal(38,0)`— y los valores queden por debajo de 2^53: ahí los
  dobles son los valores. La escala la publican PostgreSQL, MySQL,
  MariaDB, DuckDB y el catálogo de SQL Server, también la de una tabla
  temporal. Bajo `muestra_motor`, la media y el desvío se piden en la
  misma consulta, sobre las mismas filas de una sola evaluación de la
  muestra: una relación derivada calcula la media de esas filas con una
  ventana (`AVG(x) OVER ()`) y el desvío se pide centrado en ella; esa
  misma evaluación da las filas obtenidas y decide el reintento. En
  SQLite, que suma los cuadrados en la consulta, se resta además
  `n * (media - centro)^2` (las dos pasadas corregidas), porque la media
  de la ventana no es la exacta. En SQL Server, MySQL, MariaDB y duckdb
  esa media y la resta son dobles; la media y el desvío de un decimal
  salen de sus sumas exactas, pedidas en la misma consulta (ver «La
  media en coma flotante»). Con `bloque_muestra = "con_muestra"` el
  resumen de un decimal sale del texto que la muestra trae de cada
  valor: el desvío es el doble más cercano del exacto, de las sumas sin
  redondeo de las diferencias con una de sus centrales y de sus
  cuadrados. El de `perfil_muestra` lo calcula
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  sobre lo leído, que para un decimal es el doble de su texto, y rige la
  regla de los dobles en todas las vías, también por la tabla completa,
  donde el de `resumen_tabla` es el exacto: no se publica (queda `NA`) y
  la columna queda en `perfil_muestra$meta$desvio_decimal_doble`. No se
  fija una semilla ni se toca el generador de números aleatorios de R.
  Como red en todas las vías, un desvío `0` sobre una columna con dos
  valores distintos —un mínimo menor que el máximo— es imposible y queda
  `no_disponible` con su motivo.

- **El cotejamiento.** El resumen SQL agrupa y ordena con el
  cotejamiento de la columna: sobre una `COLLATE NOCASE` de SQLite o una
  colación ICU no determinista de PostgreSQL, "Montevideo" y
  "montevideo" son un valor, y `n_distintos`, la moda y su frecuencia
  salen de esa cuenta. Con `bloque_filas` las filas se leen y se
  comparan en R, byte a byte, como el perfil de muestra. Cada
  `resumen_tabla` lo dice en `meta$criterio_comparacion` y
  `meta$criterio_moda`. La corroboración no llama divergencia a la
  diferencia que ese criterio explica —menos distintos en el resumen
  SQL, con la moda y la frecuencia que de ahí se siguen, o una moda
  empatada que cada lado desempata con su orden—: la deja en una fila
  `no_corroborada` con ese motivo. Lo mismo hace cuando el controlador
  entrega la columna con menos cifras de las que guarda la base —un
  decimal de más de quince, que llega como doble—: `perfil_muestra`
  junta celdas distintas, y sus distintos, su moda y su frecuencia son
  los de lo leído. Entre números empatados la moda es el menor por su
  valor, como en
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
  cualquiera sea el tipo, la vía y las `metricas` pedidas. En SQL
  Server, el resumen SQL aplica la igualdad de texto que ignora los
  espacios finales; la vía por bloques compara en R los valores que
  recibió y, por eso, puede contar `"A1"` y `"A1 "` como distintos en
  `n_distintos`. Esa diferencia de alcance se publica como criterio de
  comparación y no se corrige inventando una equivalencia en R.

- **`datetimeoffset` en SQL Server.** FreeTDS/odbc puede entregar un
  `datetimeoffset` con desplazamiento distinto de `+00:00` como
  `POSIXct` en UTC y perder el desplazamiento original. La lectura no lo
  puede recuperar después; la corroboración no lo excusa como un
  cotejamiento y deja la divergencia publicada. Para conservar el
  instante y el desplazamiento, leer la columna como texto con el
  desplazamiento o normalizarla en el origen antes de perfilar.

- **Una columna que mezcla tipos de almacenamiento.** SQLite admite
  texto en cualquier columna, y RSQLite decide la clase de lo que lee
  por el primer valor que llega: un texto que llega después de un número
  se lee como `0` (y lo avisa, "mixed type"), y el mismo texto que llega
  primero hace que se lea todo como texto. El resumen SQL ve los valores
  guardados —la moda puede ser el texto, y las métricas de magnitud
  quedan `no_disponible` porque el motor devolvió algo que no se lee
  como número—. Una columna que guarda valores de tipos distintos se
  detecta en el motor —una sentencia por tabla cuenta con
  [`typeof()`](https://rdrr.io/r/base/typeof.html) los tipos de cada
  columna, y el plan la cuenta; corre siempre, mezcle o no la tabla,
  porque cualquier columna de SQLite puede guardar otro tipo— y se lee
  de una sola forma, la misma en cualquier orden y con
  `universo = "muestra_motor"`, `bloque_filas` y
  `medir_dbi(estrategia_no_sql = "bloques")`. Vale para la columna sin
  tipo declarado (o `BLOB`), y también para la que tiene tipo declarado
  y guarda texto que su afinidad no convierte —un `'ND'` en una columna
  `INTEGER` o `NUMERIC`, un `'si'` en una `BOOLEAN`, la rama de texto de
  una columna generada `INTEGER`— o un `BLOB`. La afinidad se decide por
  las reglas de SQLite sobre el tipo declarado, y lo que cuenta es lo
  que el motor guarda: una columna con tipo declarado que guarda un solo
  tipo se lee como siempre, y sus enteros y reales siguen entregándose
  como doble, salvo un entero que no entra en 32 bits junto a un real
  —el controlador truncaría el real—, que se lee como doble y se
  declara. Una columna `ANY` de una tabla `STRICT` se trata como sin
  tipo declarado. Una columna sin tipo declarado que guarda solo números
  se lee como doble (si algún entero pasa de 2^53, que un doble no
  representa, sus cifras de magnitud no se publican, como en un entero
  ancho); la que guarda números y texto, como texto —cada entero con sus
  dígitos, cada real escrito por R (`1`, `1.0` y `1e15` real valen lo
  mismo que el entero) y cada texto tal cual; un texto que se escribe
  igual que un número, `'2'` o `'Inf'`, cuenta como ese valor, y `'2.0'`
  no es `2`—, y se perfila como texto; la que guarda algún `BLOB`, como
  BLOB, sin cortar bytes. `resumen_tabla$cobertura` declara cada
  columna, su forma de lectura y de dónde salen sus cifras, y
  `resumen_tabla$meta$lectura_tipo_mixto` la publica, con la afinidad de
  la columna. El resumen SQL sigue sobre los valores guardados.
  **Limitación conocida:** un texto que R sí lee como número —`'0x10'`,
  hexadecimal, que [`as.numeric()`](https://rdrr.io/r/base/numeric.html)
  lee 16— pasa la sonda de magnitud como un número, y el resumen SQL
  publica `maximo = 16` sobre una columna `NUMERIC` cuyo máximo numérico
  es otro; las divergencias de la corroboración son la señal.

- **Lo que la corroboración compara.** Sólo las métricas que los dos
  bloques calculan con la misma semántica. No compara lo que una
  declaración o una guarda hacen distinto a propósito, porque esa
  diferencia no es del motor, del controlador ni de un snapshot: la
  `media`, la `mediana` y el `desvio` de una columna de
  `columnas_codigo`, que no se calculan; lo que el resumen no pudo
  aplicar de la política de ausencia declarada —`n_faltantes` de una
  columna con `aplicabilidad`, y todas sus métricas si la muestra dejó
  afuera valores presentes; lo que sí aplicó mide lo mismo que la
  muestra y se compara—; las de un entero ancho desde 2^53, que el
  resumen no publica; y el `desvio` de un decimal que la muestra leyó
  como doble y no publicó (causa `decimal_doble`, ver
  `perfil_muestra$meta$desvio_decimal_doble`). Tampoco lo que un bloque
  no calculó: una métrica que `resumen_tabla$sql` declara
  `no_disponible` —el motor rechazó la consulta sobre el tipo (`json`,
  `xml` o `point` de PostgreSQL; `text`, `ntext`, `image` o `geography`
  de SQL Server), una guarda la retuvo—, la moda que la muestra no pudo
  contar —una columna de blobs— y las métricas de una columna compuesta,
  que la muestra no analiza: su motivo ya está publicado, y una
  relectura daría lo mismo. Un `NaN` o un infinito sí se compara, y un
  valor guardado como texto en una columna numérica también: es la
  diferencia del motor que la corroboración existe para declarar. La
  excepción es una columna de SQLite declarada de fecha (`DATE`,
  `DATETIME`, `TIMESTAMP`) que guarda sólo texto y que la muestra leyó
  entera como fechas: su `desvio` y sus ceros son los de las fechas. Lo
  que no se comparó queda en
  `resumen_tabla$meta$corroboracion_bloques$no_comparadas`, una fila por
  columna y métrica con su causa. Con una muestra que no cubre la tabla,
  una métrica que la muestra no tiene porque no trajo con qué calcularla
  —ningún valor, uno solo para el `desvio`, ninguno repetido para la
  moda— no es una divergencia: se cuenta con las que no se pudieron
  corroborar. Un `NA` que las cuentas de la muestra no explican sí lo
  es. La tolerancia está en `meta$corroboracion_bloques$tolerancia`:
  `1e-10` absoluta más `64` épsilon de máquina relativos para los
  valores leídos —`minimo`, `maximo`, `mediana`, la moda—, y `1e-10`
  relativa para `media` y `desvio`, que cada lado acumula con su
  algoritmo y en su orden. Medido en SQL Server, la diferencia de la
  acumulación llega a 2e-13; una divergencia real es de otro orden y
  sigue saliendo. Limitación conocida: la tolerancia absoluta se suma
  siempre, tambien a `desvio`; por eso puede ocultar diferencias en
  columnas cuyos valores no son pequeños pero cuyo desvio es menor que
  `1e-4`. En valores menores que `1e-10` —p-valores, concentraciones en
  unidades del sistema internacional— la corroboración tampoco distingue
  dos lecturas.

## Política de ausencia declarada

`sentinelas_numericos`, `columnas_opcionales` y `aplicabilidad` dicen
qué valores y qué filas no cuentan. El resumen de tabla completa las
aplica con la regla de
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
campo por campo, o dice por columna que no pudo:

- **Centinelas declarados.** Salen de `minimo`, `maximo`, `media`,
  `mediana`, `desvio`, `n_ceros` y `n_negativos`; siguen en `n_validos`,
  `n_faltantes`, `n_distintos` y la moda. Una columna que es toda
  centinela queda sin magnitudes. `n_valores_excluidos_resumen` cuenta
  las celdas presentes que quedaron fuera de las magnitudes: los
  centinelas, los `NaN` y los infinitos. La lista por omisión y
  `sentinelas_naniar` no se excluyen: sólo se usan para señalar
  faltantes disfrazados.

- **Columnas opcionales.** Sus `NULL` no son faltantes: `n_faltantes` y
  `prop_faltantes` valen 0 y `n_aplicables` es la cantidad de celdas con
  valor.

- **Aplicabilidad.** Todas las cifras de la columna son de las filas
  donde la regla se cumple; `n_no_aplica` cuenta las filas donde no se
  cumple y `n_aplicabilidad_indeterminada` aquellas donde no se sabe,
  porque la columna que discrimina falta. Con `bloque_filas` o
  `universo = "muestra_motor"` el resumen evalúa la regla en R sobre las
  filas que lee. Las consultas agregadas la traducen al SQL de los siete
  motores con la semántica de `NA` de R y sin consultas nuevas. Un texto
  se compara por sus bytes: `g == "a"` distingue mayúsculas, acentos y
  espacios finales aunque el cotejamiento de la columna no los distinga,
  que es lo común en MySQL, MariaDB y SQL Server. Un lógico vale 1 o 0,
  como en R, lo guarde el motor como lógico o como entero. Si la
  sentencia que lleva la regla falla en el motor, la columna lo declara
  como una regla sin aplicar. La regla que no se puede traducir —una
  función, aritmética sobre columnas, el orden de un texto, una
  comparación entre tipos que R convierte y el motor no, o un tipo del
  servidor que no se comprobó, como `TIMESTAMP` de MySQL— no se aplica a
  medias: las cifras de esa columna salen de `perfil_muestra` si lee la
  tabla entera (`muestra = Inf`, el valor por omisión) y, si lee una
  parte, quedan `NA` y `no_disponible`, con el motivo. `bloque_filas` y
  `universo = "muestra_motor"` aplican cualquier regla que decida cada
  fila por sí sola. La que mira otras filas —`~ !duplicated(g)`,
  `~ rank(x) <= 10`, `~ ave(x, g) > 100` o una función propia que lo
  haga— da otro resultado según cuáles se lean juntas, y vale sólo si se
  lee la tabla entera de una vez. Con `bloque_filas`, una `muestra`
  parcial o `muestra_motor` la columna queda sin cifras: `no_disponible`
  en el resumen y, en `perfil_muestra`, con todas sus filas en
  `n_aplicabilidad_indeterminada`. No se reconoce por el nombre de las
  funciones: se evalúa sobre las filas leídas en otro orden, por partes,
  repetidas y junto a otras, sin consultas de más. Una que sólo difiere
  de un modo que esas pruebas no provocan se aplica como cualquiera. Con
  `muestra_motor`, si la muestra trae la tabla entera, sólo importa la
  que depende del orden. La regla que no da un valor lógico (ver
  `aplicabilidad`) no se aplica por ningún camino y no figura en
  `meta$politica_ausencia`: tiene una sola fila en
  `resumen_tabla$cobertura`, la de su columna en el bloque
  `perfil_muestra`. Si con `bloque_filas` eso se supo después de haber
  leído filas —una columna sin tipo declarado cuyas primeras filas son
  todas `NULL`—, las cifras por bloques de esa columna no se publican.

`n_valores_excluidos_resumen` aparece para cada columna de
`resumen_tabla$columnas`, aun sin una política de ausencia declarada.
Cuenta, con la regla de
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
los valores presentes que no entraron en las magnitudes: los centinelas
declarados, los `NaN` y los infinitos. Publica `NA`, nunca un cero por
omisión, cuando el SQL no puede establecer esa cuenta: la columna no
tiene magnitudes SQL (un texto con números, por ejemplo, salvo que el
perfil haya leído sus valores: entonces las magnitudes y esta cuenta
salen de esos valores con la regla de
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md), y
la cuenta se publica con o sin `"validos"` y aunque las magnitudes
pedidas sean privadas, porque se leyeron todos los valores); no se
pidieron magnitudes; sin centinelas declarados, una magnitud no pedida o
que quedó sin calcular —porque el motor no pudo, o porque queda
`no_aplica`, como el desvío cuando una `aplicabilidad` deja un solo
valor finito—, salvo que el motor haya contado aparte los valores
finitos (lo hace cuando encuentra infinitos); una `aplicabilidad` quedó
sin aplicar; o, con centinelas declarados, el resumen no leyó los
extremos de una columna que puede guardar infinitos (sin `"basicos"` ni
`"desvio"` y con `incluir_valores = FALSE`, por ejemplo). Coincide con
la cifra de
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
sobre la tabla leída en R salvo donde el controlador entrega otra cosa
que lo guardado. Un centinela declarado en una columna `FLOAT`/`REAL` de
4 bytes se compara en el motor con el valor en precisión simple, que R
recibe ensanchado (`-9.899999618530273`) y
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md) ya
no reconoce: en DuckDB, MariaDB y SQL Server el SQL cuenta ese centinela
y la memoria no. Un `BIGINT` que el controlador lee como doble (DuckDB
por omisión, MySQL) se compara exacto en el motor, mientras la memoria
compara los dobles redondeados, donde valores distintos desde 2^53
coinciden con el centinela. En SQLite, una columna numérica que el
controlador lee como `integer64` (porque sus primeras filas traen
enteros de valor absoluto desde 2^53) convierte un `Inf` posterior en el
máximo de `integer64` y un `-Inf` en `NA`: el SQL cuenta esos infinitos
guardados y la memoria ya no los ve. La lectura por bloques
(`bloque_filas`) y el universo `"muestra_motor"` lo publican sólo cuando
se declaró una política de ausencia. `n_aplicables`, `n_no_aplica` y
`n_aplicabilidad_indeterminada` aparecen sólo cuando se declaró
`columnas_opcionales` o `aplicabilidad`. Son conteos: se calculan cuando
`metricas` incluye `"validos"` —y `n_valores_excluidos_resumen`, además,
las magnitudes— y quedan en `NA` si no. Una columna `NOT NULL` con una
regla de `aplicabilidad` cuenta sus válidos en lugar de tomarlos del
catálogo. `resumen_tabla$meta$politica_ausencia` dice a qué columnas se
aplicó cada una y, en `sin_aplicar`, a cuáles no y por qué; cada una de
esas tiene su fila `degradado` en `resumen_tabla$cobertura`, con
`elemento = "<columna>::<política>"`. Sin política declarada no se crea
`meta$politica_ausencia`, pero el conteo cuantitativo de excluidos sigue
formando parte del resumen. La política no agrega consultas: la
exclusión viaja dentro de los mismos agregados.

Entre un objeto guardado por una versión que calculaba el resumen sin la
política y uno que la aplica,
[`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
y
[`comparar_equivalencia()`](https://sebollin.github.io/lupa/reference/comparar_equivalencia.md)
no comparan las cifras que la política cambia: las dejan `no_comparable`
con el motivo `politica_ausencia:sin_aplicar_vs_aplicada`.

## Costo

Además de los agregados por columna, el perfil cuenta en el motor, sobre
la tabla entera, las filas repetidas exactas
(`resumen_tabla$meta$duplicados_exactos`) y, si la lectura a R cubre
sólo una parte de las filas, los faltantes disfrazados de cada columna
(`resumen_tabla$columnas$n_faltantes_disfrazados`). Cada cuenta es otra
pasada por la tabla, y
[`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
las lista como «duplicados exactos (GROUP BY)» y «conteos de faltantes
disfrazados». Con muchas columnas, o en un PostgreSQL anterior a la 13,
donde la cuenta ordena para no ocupar la memoria del servidor, un perfil
puede tardar más que con la versión 0.1.2. En SQLite y DuckDB, un perfil
por omisión manda además una consulta por los tipos que guarda cada
columna (SQLite) o por la transacción abierta (DuckDB), y otra por la
estabilidad de la tabla (`resumen_tabla$meta$estabilidad`). Con
`cuentas_tabla_entera = FALSE` no se piden las 2 cuentas de la tabla
entera: `duplicados_exactos` queda `no_solicitado`,
`resumen_tabla$columnas` no trae `n_faltantes_disfrazados`, y
`perfil_muestra` sigue contando los de las filas que leyó.

Los agregados de una tabla ancha se emiten por lotes; `muestra` acota lo
que se trae a R, no el trabajo del motor. `bloque_muestra` decide si se
trae esa muestra; `universo`, `metricas`, `tamano_lote_planos`,
`tamano_lote_distintos` y `max_consultas` acotan el trabajo SQL.
[`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
dice cuántas consultas se van a emitir antes de emitirlas. El orden de
degradación es agregados planos, total del universo cuando hace falta,
distintos, moda y mediana. Los agregados planos sobre la misma tabla y
filtro —el conteo de no nulos, mínimos, máximos, medias, ceros,
negativos y desvío— comparten una consulta por lote y cada consulta que
trae `n_validos` lleva además `COUNT(*) AS n_total_consulta` en la misma
sentencia. La completitud usa ese denominador local, no el total de otro
lote. Los no nulos se cuentan en PostgreSQL con `COUNT(col)`, para no
contar como faltante un tipo compuesto cuyos campos sean todos nulos. En
SQL Server y en los motores que rechazan `COUNT()` sobre `text`, `ntext`
e `image` se usa una expresión CASE; la pregunta por el nulo se contesta
sin publicar el valor enmascarado. La fusión conserva la medición, no
una identidad bit a bit entre agrupamientos: la media y el desvío pueden
diferir en el último bit según cómo se agrupen las sumas, porque la suma
en punto flotante no es asociativa.

El total del universo se conserva por separado cuando el perfil se
calcula sobre una muestra. Si el lote completo es rechazado, sus mitades
se sondean por bisección: los grupos aceptados se reutilizan como
mediciones y las columnas culpables se reintentan por métrica, con su
denominador local. Las fuentes `TABLESAMPLE` que necesitan el total del
universo para escribir un porcentaje lo cuentan antes.
`COUNT(DISTINCT ...)` queda en una clase separada y usa su propio tamaño
de lote, conservador por omisión porque una cardinalidad puede derramar
mucho más que veinte agregados planos; la consulta exacta trae su
`n_validos_guard` compañero. Cuando se pide `mediana` o `desvio` sin
pedir `basicos`, cada columna que el esquema expone como numérica paga
además una sonda propia de magnitud. Usa `MIN` para comprobar que el
motor no está coaccionando texto a cero; la fila `sonda_magnitud` queda
declarada en `resumen_tabla$sql`, con su estado y la etapa
`sonda_magnitud`. Si la sonda no entra en `max_consultas`, las métricas
dependientes quedan `no_disponible` con el motivo del presupuesto.
Cuando `incluir_valores = FALSE`, el motivo no publica el valor que
devolvió el motor. Bajo `universo = "muestra_motor"` con
`bloque_muestra = "solo_agregados"`, si se pide también `validos` o
`desvio`, la sonda no es una consulta aparte: va en el lote de
agregados, la misma sentencia y la misma muestra que el desvío, y su
fila `sonda_magnitud` comparte el `consulta_id` del lote. La proyección
temporal no usa esos agregados planos: si hay más de un lote y
`instrumentar = TRUE`, se mide el primer lote de distintos y, después de
ejecutarlo, se multiplica su mediana por la cantidad total de lotes. El
aviso llega antes del segundo lote, en la unidad que se va a evitar; con
un solo lote no hay nada que proyectar. Si la duración no se pudo medir,
el resultado declara la proyección como no disponible. La moda tiene
otro canal: después de cada moda medida se obtiene una tasa en ms por
distinto y se usa para proyectar las modas pendientes. La cardinalidad
se toma del agregado de la corrida, de una clave garantizada o de la
estimación de catálogo que esté disponible; si falta, `meta$costo_moda`
lo declara y no inventa un número. El aviso llega antes de la siguiente
moda. La mediana se proyecta en ms por fila. La primera mediana medida
en esta corrida sirve para proyectar las restantes y el aviso precede a
ese trabajo. Si no existe una primera medición local para una mediana
total, usa la referencia declarada de otra corrida de 68 ms por millón
de filas. Si la consulta inicial que obtuvo las filas fue medida y
resulta una cota mayor, se publica también esa cota de lectura —no como
medición de mediana— para no subestimar una tabla grande recién cargada.
Las dos proyecciones quedan separadas en `meta$costo_moda` y
`meta$costo_mediana`; apagar el aviso no apaga su medición ni su
metadata. Antes de la primera consulta exacta se estima, cuando
PostgreSQL expone `pg_stats`, el tamaño de los hashes con `n_distinct`,
`avg_width` y `pg_class.reltuples`; `SHOW work_mem` y, desde PostgreSQL
13, `SHOW hash_mem_multiplier` dan el límite efectivo.
`meta$estimacion_derrame` y `attr(meta$plan, "estimacion_derrame")`
conservan el diagnóstico, siempre rotulado como estimación y nunca como
derrame medido. Si supera el límite se avisa antes de pagar
`COUNT(DISTINCT)` y se recomienda subir `work_mem` en la sesión; el
paquete no lo modifica. Una estadística ausente, un permiso insuficiente
o una versión sin el parámetro dejan la parte correspondiente como no
disponible. `n_distinct` es una estimación de muestra y puede quedar
corta; si luego `pg_stat_statements` mide un derrame, esa medición
manda. La misma corrida publica `meta$estimacion_derrame_moda` y
`meta$estimacion_derrame_mediana`. La moda deriva `metodo` del plan
exacto mediante `EXPLAIN (FORMAT JSON, COSTS OFF)` sin `ANALYZE`; la
mediana usa siempre un sort contra `work_mem`, con pisos de 32 bytes
para tipos fijos y 42 para `numeric`. El plan usa `n_validos` de
catálogo. En la meta y en el aviso, cuando se pidió la familia
`validos`, ese denominador se reemplaza por el medido en los agregados
planos y se conserva también el valor de catálogo; si no se midió, el
motivo declara que se retuvo el catálogo. Ese reemplazo alcanza solo al
denominador: si la estimación publicada marca `supera_memoria = TRUE`,
el aviso se emite también con catálogo y declara su fuente. La
consolidada decide por el máximo de columna y publica la suma de tapes
sólo como `estado_io_total_bytes` informativo.

Los avisos de esta vía son deliberadamente distintos de los de
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md):
`perfilar_dbi()` los emite también en guiones no interactivos porque el
costo relevante ocurre en el servidor y puede consumir decenas de
segundos antes de que el llamador pueda hacer algo. En cambio, el aviso
de tabla ancha de
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
estima trabajo local sobre una tabla ya en R y queda limitado a sesiones
interactivas para no convertir la salida de un guion en ruido. Cada
aviso DBI tiene su propio interruptor y umbral porque sus unidades no
son comparables —segundos frente a bytes— y silenciar uno no debe
ocultar el otro. Apagar un aviso no apaga ninguna medición:
`meta$costo_distintos`, `meta$costo_moda`, `meta$costo_mediana`,
`meta$derrame` y `meta$estimacion_derrame` se publican igual. Lo que no
entra en el presupuesto queda en `no_disponible` con su motivo, nunca en
cero. `meta$tamano_lote_funciono` conserva el mayor lote aceptado
durante esa corrida; no se guarda estado global asociado a la conexión.

## Instrumentación

`resumen_tabla$sql` conserva una fila por métrica y agrega la duración
de la consulta que la respalda, las filas devueltas y los bytes que ese
resultado ocupa en R. `consulta_id` identifica el intento dentro de la
corrida y `duracion_ms` es la duración de la consulta, repetida en cada
fila que esa consulta produjo; no es una duración por métrica. La
columna `nivel` marca qué filas se pueden sumar: la primera fila de cada
`consulta_id` queda en `nivel = 1` y sus repeticiones en `nivel = 2`.
Por eso una suma segura usa sólo `duracion_ms[nivel == 1]` (con
`na.rm = TRUE` si corresponde), no la columna completa. `id_consulta`
identifica la consulta de datos que produjo la medición: dos métricas
con el mismo identificador vieron exactamente las mismas filas y se
pueden comparar directamente. `NA` declara que esa garantía no se puede
hacer; en particular, las métricas por columna —moda, frecuencia de la
moda y mediana— no comparten filas con otras métricas. `etapa` permite
agruparlo (`conteos`, `moda`, `basicos`, `mediana`, `desvio`,
`lectura_muestra` y las sondas). Las métricas no solicitadas o que no
emitieron consulta conservan esos campos y los dejan en `NA`; en
particular, `NA` no significa cero.

`resumen_tabla$sql$memoria_trabajo` agrega el eje del estado de trabajo
del motor: se deriva en orden como `NA` para una fila sin medición,
`acotado` para una muestra con `fraccion < 1` y, en los demás alcances
efectivos, según el método resuelto del registro; una muestra saturada
(`fraccion = 1`) cae a este último caso porque su tope es vacuo y se
clasifica como tabla completa. Sus únicos valores son `"creciente"`,
`"acotado"` y `NA`.

En PostgreSQL, con `instrumentar = TRUE`, se toma una foto de
`pg_stat_statements` antes y después de la ventana que cubre los
agregados exactos instrumentables de distintos, moda y mediana. Las
firmas se filtran por texto y se normalizan en el paquete: cada literal
numérico o de cadena se reemplaza por su parámetro posicional y los
identificadores entre comillas dobles se conservan. Sólo se publica un
derrame cuando una consulta coincide y su contador aumentó en al menos
una llamada dentro de la ventana. En ese caso, `resumen_tabla$sql`
agrega `derrame`, `bloques_temporales_leidos`,
`bloques_temporales_escritos` y `fuente_derrame`, además de
`llamadas_en_ventana`; `resumen_tabla$meta$derrame` conserva el resumen
y la fuente. Cuando el contador aumentó más de una vez, el motivo
declara que los bloques son un agregado de ese texto exacto y pueden
incluir otra sesión o llamada concurrente. Si la extensión no está
disponible o la instrumentación está apagada, el estado queda
`no_disponible` o `no_medido`: el paquete no deduce un derrame del
tiempo ni modifica `work_mem`.

`resumen_tabla$meta$estimacion_derrame` es un diagnóstico distinto:
conserva la estimación de memoria y siempre la rotula como no medida.
Puede quedar parcial o no disponible por permisos, falta de `ANALYZE`,
particiones sin estadísticas o un motor que no sea PostgreSQL. Si ambos
diagnósticos existen, `meta$derrame` es la evidencia posterior y
prevalece sobre la estimación; una estimación que no superó el límite no
contradice un derrame medido. `meta$estimacion_derrame_moda` y
`meta$estimacion_derrame_mediana` siguen la misma regla, con el método
del plan de la moda y el sort de la mediana; `n_validos_medido` sólo
aparece con valor cuando la familia `validos` fue solicitada y sus
agregados planos lo pudieron medir.

`resumen_tabla$tiempos` reúne las etapas grandes del cliente en las
mismas unidades (`duracion_ms`): `lectura_muestra`, `perfilado_muestra`,
`perfilado_columnas`, y los análisis opcionales cuando se solicitan. Una
etapa apagada queda con estado `no_solicitado`; si la instrumentación se
apaga queda con estado `no_medido` y duración `NA`. La columna `nivel`
dice cuáles se pueden sumar: las de `nivel = 1` son disjuntas entre sí,
y las de nivel mayor están contenidas en alguna de ellas.
`perfilado_muestra` es inclusivo -contiene el perfilado por columna, las
dependencias y los casi-duplicados-, así que sumar la columna entera da
más que la corrida.

## Datos personales

`proteger_datos_personales` viaja en `...` hacia
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md) y
vale `FALSE` por omisión: la protección es un complemento que se pide.
Con `TRUE` alcanza a los dos bloques: en `resumen_tabla` se reemplaza la
moda de las columnas clasificadas como personales, se ocultan sus
estadísticos de orden y sus momentos, se sanean los datos de conexión y
el SQL guardado no contiene ningún valor derivado de los datos. La
clasificación se toma del perfil de la muestra; si la muestra no se pudo
leer, la protección se aplica a todas las columnas y `meta` lo declara.
Lo que se oculta no queda `calculado`: su fila de `resumen_tabla$sql`
dice `omitido_por_privacidad`, con un motivo que distingue la columna
clasificada como personal de la que se cerró porque, sin muestra, no se
pudo clasificar. Una columna que no se protege publica sus estadísticos
aunque comparta el tipo personal con una protegida, como en
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md):
un importe entero de siete cifras o un número de factura clasificado
`documento_identidad` débil. Una copia del documento la tapa el piso por
valor, que corre con la tabla entera, y la que lo copia sin su
verificador se clasifica como columna personal con la regla de
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
sobre la muestra. Por la vía por bloques eso incluye `meta$familias`,
que guarda cada valor distinto de toda columna no protegida: una columna
`debil` —las cédulas sin su verificador de OTRAS personas, como las de
un garante— publica ahí cada uno de sus valores, donde
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
publica sus dos extremos. Limitación conocida: como la clasificación es
sobre la muestra, con una muestra que ve menos de tres valores distintos
de la copia —chica y ordenada sobre una tabla agrupada por persona— la
copia no se clasifica, y el resumen de la tabla entera publica sus
extremos, que pueden ser documentos de personas que la muestra no vio;
por bloques, cada valor distinto en `meta$familias`. Una muestra mayor o
aleatoria lo evita, y también declararla en `columnas_personales`. Lo
mismo vale para una columna cuya palabra el resto del nombre califica y
que decide por sus valores —`celular_estado`, `contacto_alta`,
`usuario_baja`, `nombre_departamento`—: rala, con una muestra que no
trae ninguno de sus valores o unos pocos sin su forma, no se protege, y
por bloques publica cada valor en `meta$familias`. No se cierra
protegiendo por la palabra a la columna sin valores, porque en
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
taparía la evidencia de toda columna vacía con un nombre así. Un
documento por el nombre, en cambio, se protege aunque la muestra no
traiga valores —una columna rala de documentos, `cedula_conyuge`,
`ci_tutor`—: se publica sólo si la muestra trae veinte valores o más, de
dos distintos, que lo desmientan. El desvío se oculta como la media,
como en
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md);
también en `resumen_tabla$meta$familias`, donde la vía por bloques
(`bloque_filas`) guarda lo que devolvió cada acumulador: ahí se tapan
los extremos, la media y el desvío de las columnas protegidas, y cada
valor distinto. Y por la vía por bloques corre el mismo piso por valor
que sin ella —con los valores de la muestra y, si la muestra no cubre la
tabla, con los de la tabla entera—, sobre **todas** las columnas: una
cédula copiada en una columna de códigos o un nombre citado en un texto
libre se tapan en `resumen_tabla$columnas`, en la corroboración y en
`meta$familias` igual que sin `bloque_filas`; la misma tabla publica lo
mismo por las dos vías. Lo que el piso tapa en la tabla de columnas —un
extremo que es un documento, y la media y el desvío que lo reconstruyen—
se tapa también en `meta$familias`. Si la muestra se recorta, la
clasificación personal sólo cubre esas filas: las cifras de valor del
resumen SQL completo quedan marcadas en `resumen_tabla$cobertura` y, con
la protección activa, se ocultan hasta que la clasificación cubra el
mismo alcance. La corroboración no repite esas cifras dudosas en su
anotación. Y cuando la muestra no cubre la tabla, se traen los valores
distintos de las columnas protegidas de la tabla entera —de texto o
numéricas, una consulta por columna— y se protege con ellos lo que se
publica, con la misma regla que
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md) en
memoria: tildes, caja, separadores, el documento parcial, los campos
numéricos y la evidencia de los hallazgos. Un valor de una persona que
sólo está fuera de la muestra se tapa igual. El **relleno** que sale del
piso en memoria —el dígito repetido cinco veces o más en una columna que
sin él es casi una clave— se decide sobre la tabla entera, no sobre la
muestra: en la muestra de una tabla de movimientos los clientes que se
repiten casi no se repiten, y la cédula válida de un cliente con
seiscientos movimientos saldría como moda de otra columna. Con la tabla
leída completa decide la muestra, que es la tabla; si no, la confirman
los conteos exactos de la tabla —`n_distintos` y `n_validos`
calculados—, y sin ellos el relleno sigue en el piso. Con
`universo = "muestra_motor"` no hay tabla entera que lo confirme —los
conteos son los de la muestra del motor, y con `muestra = Inf` la
muestra en R es esa misma relación—: el relleno sigue en el piso. Y sale
del piso sólo en su columna, como en memoria: si otra columna protegida
tiene el mismo valor —el `1.111.111-1` de relleno de `cedula` es la
cédula de un cónyuge—, ese valor se sigue tapando. Y la protección es
**por tabla**: un valor protegido de otra tabla escrito en ésta no se
conoce;
[`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md)
los cruza. Se traen hasta dos millones de valores; si hay más, o si la
consulta no se puede hacer, se tapan todos los valores de celda de las
columnas no personales —moda, extremos, ejemplos y, por la vía por
bloques, cada valor distinto y los extremos de `meta$familias`— y la
evidencia de sus hallazgos, y
`resumen_tabla$meta$proteccion_personal$fuera_de_muestra` dice por qué.
Salvo un valor igual al nombre de la tabla o de su esquema, que es
estructura: se publica en `meta`, en cada SQL guardada y en
[`print()`](https://rdrr.io/r/base/print.html), y un valor de celda
igual a él no se tapa —taparlo taparía el nombre en todo el objeto—; lo
mismo cuando sin muestra se cierran todas las columnas. Limitación
conocida: un valor igual al nombre de una **columna** sí se tapa, porque
un nombre de columna puede ser el de una persona —una planilla con una
columna por docente—, y tapa también ese nombre en la descripción de las
sondas de dialecto (`meta$dialecto$sondas`) y, con `bloque_filas`, en la
de la fuente por bloques (`meta$fuente_bloques`, `meta$plan`); en
`columnas$columna` y en la SQL guardada queda. En SQLite los valores se
leen como texto, porque una columna de afinidad numérica guarda texto y
el controlador lo convertiría en número; también sin muestreo, cuando la
muestra es la tabla entera: ahí se releen como texto, con una consulta,
las columnas protegidas que el controlador no leyó como texto. Y el
motivo de una cifra que no se pudo leer como número no cita el valor de
una columna protegida. Tampoco el **mensaje de un error del motor**, que
es texto ajeno y cita la celda que hizo fallar la consulta
—`invalid input syntax for type bigint: "4.685.467-9"`, en una vista que
castea una cédula escrita con puntos—: ese valor nunca se leyó, así que
el piso no lo conoce y puede ser de cualquier columna. Con la protección
activa, todo mensaje de error que se publica —en `sql`, `cobertura`,
`meta`, en la colección y en los avisos— lleva sus literales entre
comillas —simples, dobles, tipográficas, bajas como las del polaco,
angulares— cambiados por `[literal omitido]`; también un identificador
entre comillas, salvo el nombre de la tabla o de una de sus columnas. Y
fuera de las comillas el mensaje publica **sólo lo permitido**: el
vocabulario de los mensajes de los motores, en inglés y en castellano,
las palabras de SQL, los nombres de tipo, los nombres de la tabla y de
sus columnas, los códigos SQLSTATE, los signos y los números de menos de
seis cifras —el piso de la protección: la línea, la posición, un
código—; todo lo demás sale `[literal omitido]`. Un número se cuenta con
sus separadores: `4.685.467-9` es uno de ocho cifras, y se lee como lo
lee el piso de la protección, con los mismos separadores —un espacio
duro o uno fino, el punto medio, una raya, `" - "`, dos espacios, un
tabulador o un salto de línea entre los grupos: `"099 - 123 - 456"` es
uno de nueve—. El mensaje se lee como lo dijo el motor: odbc lo arma con
cli, que pone una viñeta después de cada salto de línea y corta las
líneas al ancho de la consola, y un número partido en dos líneas
—`"2901\n1234"`— quedaría partido por la viñeta; se toman las líneas que
guarda la condición, unidas por el salto que puso el motor, y así se
publican, sin las viñetas. Tampoco llevan los colores ni los enlaces que
cli pone en una consola a color —la de RStudio—: las secuencias ANSI
quedarían guardadas en el motivo y, con protección, pegadas a los
marcadores. Lo que cli agrega dentro de una línea no se distingue del
texto del motor y queda: sin color, cli cita entre comillas el archivo
del controlador (`'nanodbc/nanodbc.cpp:1802'`) y con protección esa cita
sale `[literal omitido]`; con color se publica. Así se tapa también el
valor que el motor cita sin comillas —duckdb:
`Type INT64 with value 59899123456 can't be cast`, y la cadena que
`strptime` repite en otra línea, que se tapa entera; SQL Server con la
sesión en sueco o neerlandés— y la cola de un valor que lleva una
comilla adentro. Y el mensaje pasa también por el piso con los valores
protegidos que la llamada ya leyó —en
[`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md),
los de todas sus tablas—, antes de las dos pasadas, con el valor entero
a la vista, y otra vez al final: un valor escrito sólo con lo permitido
—los apellidos `"Campos Cadena"`, dos palabras del vocabulario, o un
nombre cuyas palabras son columnas de otra tabla— se tapa entero, y el
nombre de una columna que es también uno de esos valores —la docente
`"Florencia"` de una planilla con una columna por docente— deja de
exceptuarse, con la comparación del piso. En
[`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md)
cada mensaje se vuelve a leer al final, desde como llegó, con todo lo
que la colección leyó: con una vista perfilada antes que su tabla base,
el piso todavía no conoce el nombre cuando llega el mensaje, y releer el
texto ya tapado dejaría su resto —`"De Los Campos"` de
`"María De Los Campos"`—. Lo que queda abierto: un valor que la llamada
**no** leyó —la celda que hizo fallar la lectura de la muestra, de una
columna que la vista castea— escrito sólo con lo permitido, o igual al
nombre de una columna, se publica, porque el mensaje no tiene cómo
distinguirlo del vocabulario ni de un nombre. Un mensaje en otro idioma
conserva su SQL, sus tipos y sus nombres y se lee peor, que es el lado
cerrado. Quedan una palabra de SQL entre comillas
—`Incorrect syntax near 'LIMIT'` dice que el motor no acepta ese
dialecto— y un signo suelto. El texto que PostgreSQL cita sin comillas
al no poder leer un JSON (`CONTEXT: JSON data, line 1: ...`) se tapa
hasta el fin de la línea, en PostgreSQL, en duckdb y en SQL Server.
**Sin protección** (`proteger_datos_personales = FALSE`) el mensaje del
motor se publica entero, en todas esas salidas: el literal que hizo
fallar la lectura y el SQL de esa lectura, sólo sin las viñetas, los
cortes ni los colores que agrega cli. El diagnóstico es el cometido del
paquete
—`Conversion failed when converting the nvarchar value 'N/D' to data type int`
dice que la columna trae un faltante disfrazado—, y sin protección ya se
publican valores de todas las columnas —modas, ejemplos, patrones—:
omitirlo ahí no protegería nada y quitaría el diagnóstico. Vale igual en
[`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md),
que pasa la bandera a cada tabla y la aplica a sus propios motivos.
[`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md),
[`coleccion()`](https://sebollin.github.io/lupa/reference/coleccion.md),
[`estimar_costo_coleccion()`](https://sebollin.github.io/lupa/reference/estimar_costo_coleccion.md)
y
[`relaciones_coleccion()`](https://sebollin.github.io/lupa/reference/relaciones_coleccion.md)
no tienen la bandera: llamadas por su cuenta, tapan el mensaje como con
la protección activa. `incluir_valores = FALSE` va más lejos: no emite
las consultas de moda ni de mediana y no informa mínimo ni máximo, útil
cuando la tabla es un padrón y la moda de un identificador único es un
documento real. Si se pidió `desvio`, la sonda de magnitud que ese
cálculo necesita puede emitirse, pero su motivo nunca publica el valor
devuelto por el motor.

## Valores de texto extensos

En PostgreSQL, SQL Server, MySQL y MariaDB, un texto que supera
`max_largo_valor_vocabulario` (10.000 caracteres por omisión) no se
trae: el motor manda su largo en caracteres, su largo en bytes y un
resumen MD5. Así el tamaño máximo de una fila se conoce antes de
`dbFetch(n)`. Sus faltantes, distintos, duplicados y longitudes entran
en las cifras de `perfil_muestra`. Los diagnósticos que leen el
contenido no lo ven, y la cobertura lo declara con
`texto_largo_no_evaluado`. La moda de la columna queda en `NA`, también
declarada, si es uno de esos textos. Con
`max_largo_valor_vocabulario = Inf` se leen enteros.

## Progreso

Traer la tabla entera puede tardar minutos sobre una tabla grande, y una
corrida callada no se distingue de una colgada. En una sesión
interactiva se muestra una barra que avanza contra las consultas que el
plan dice que se van a emitir —un total conocido, no una estimación—, y
no aparece cuando la corrida es de menos de una docena de consultas,
porque termina antes de que sirva.

`options(lupa.progreso = TRUE)` la fuerza y `FALSE` la apaga; fuera de
una sesión interactiva está apagada, para que la salida de un guion no
traiga ruido que despues haya que filtrar. No cambia ningún valor de lo
que se mide: hay una prueba que compara el perfil con la barra y sin
ella.

## See also

[`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md),
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
[`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md),
[`plan_medicion_dbi()`](https://sebollin.github.io/lupa/reference/plan_medicion_dbi.md)

## Examples

``` r
if (requireNamespace("DBI", quietly = TRUE) &&
    requireNamespace("RSQLite", quietly = TRUE)) {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  DBI::dbWriteTable(con, "ejemplo", data.frame(id = 1:10, valor = 11:20))
  resultado <- perfilar_dbi(con, "ejemplo", muestra = 5, orden_muestra = "id")
  DBI::dbDisconnect(con)
}
```
