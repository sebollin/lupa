# Changelog

## lupa (development version)

### Perfilado

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  publica las magnitudes de una columna de texto con números y
  `cadenas_ausencia` declaradas (mínimo, máximo, media, mediana, desvío,
  ceros, negativos y excluidos) con los valores crudos que ya leyó la
  regla de ausencia, sin consultas nuevas, y son las de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  sobre la tabla leída en R. Cada valor distinto se lee con la lectura
  de la memoria (convención decimal de la columna, notación científica,
  espacios, centinelas y cadenas numéricas declaradas, la guarda de los
  enteros que un doble no sostiene: `omitidos_precision` deja esas
  cifras sin publicar) y se agrega como ella: la media y el desvío son
  el doble más cercano de los exactos, también con valores enormes, y la
  mediana promedia las dos centrales como
  [`median()`](https://rdrr.io/r/stats/median.html). Llevan los estados
  de una columna numérica (`calculado`, `estimado` u `observado_muestra`
  según el universo, `no_solicitado` según `metricas`, `sin_valores`,
  `no_aplica` para el desvío con un solo valor) y el `sql` de la
  consulta que las respalda. Con más filas que las que
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  usa para inferir el tipo, el tipo lo decide su inferencia sobre una
  muestra uniforme de filas del mismo tamaño, sacada de los pares
  (valor, cuenta) sin reconstruir la columna, con la convención decimal
  de la columna entera; si con las cuentas la decisión puede cambiar
  según qué filas caen en la muestra (una proporción de números cerca
  del 80 %, unos pocos `sí`/`no` en una bandera 0/1, una letra suelta
  que sólo es un literal lógico si su par cae en la muestra, la
  proporción de valores distintos de un código cerca de la de un
  identificador), las magnitudes se declaran `no_disponible` con esa
  causa. Cada condición se decide con la probabilidad del muestreo sin
  reposición, exacta o acotada, y no con una aproximación; las dos de un
  identificador (estructura y distintos) se acotan juntas. Con
  `muestra = Inf`, la lectura por omisión, la tabla entera ya está en el
  perfil de la muestra: las magnitudes de un texto numérico con
  `cadenas_ausencia` declaradas salen de ese perfil, como en la muestra
  del motor, en lugar de quedar en el `no_aplica` del controlador. El
  signo de un cero (`-0` frente a `0`) en el mínimo, el máximo o la
  mediana puede diferir del de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
  que conserva el del primer cero en el orden de las filas; el valor es
  el mismo. La decisión supone que la muestra de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  no depende de los valores de la columna:
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  la elige por la huella de la tabla entera, y una tabla construida para
  inclinar esa huella (con otra columna cuyos valores eligen qué filas
  entran) puede llevar a que el motor publique cifras —las correctas de
  la tabla entera— donde
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  sobre la tabla leída clasifica distinto. Con más de 100.000 valores
  distintos se leen los más frecuentes —el `NULL` primero—, los mismos
  en todos los motores, y sólo se decide lo que vale para cualquier
  resto; si la consulta leyó todas las filas, se decide con todas. Una
  columna categórica, toda `NULL` o de una tabla vacía sigue en
  `no_aplica`, y un byte que no es UTF-8 válido ya no interrumpe el
  perfil. `n_valores_excluidos_resumen` es la cifra de la memoria: el
  texto lee todos sus valores, así que la cuenta se publica con o sin
  `validos` y aunque las magnitudes pedidas sean privadas (la columna
  numérica la deja en `NA` donde el motor no la puede establecer). Las
  filas privadas no llevan sentencia ni identificador de consulta.

- [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md):
  la guarda de los enteros escritos como texto que un doble no
  representa mira los valores que entran en las magnitudes, sin importar
  el tipo inferido ni lo que se excluyó. Una cadena de ausencia
  declarada (`S/D`), un decimal declarado como ausencia (`10.1` en
  `cadenas_ausencia` o en `sentinelas_numericos`, que hacía inferir
  `doble`), un texto que no se lee como número o un valor que no es
  finito (`Inf`, `NaN`, `1e400`) ya no la apagan. Se publicaba
  `9007199254740992` como máximo de una columna cuyo máximo es
  `9007199254740993`; ahora el máximo exacto va en `maximo_exacto` y las
  medidas en doble quedan sin cifra (`omitidos_precision`). Con
  decimales entre esos valores no hay extremos exactos que publicar, y
  todo queda sin cifra. La guarda decide solo lo que el redondeo cambia:
  el desglose de los no finitos (`n_nan`, `n_infinito_positivo`,
  `n_infinito_negativo`) y el hallazgo `valores_no_finitos` se
  conservan, y los límites de Tukey (con sus hallazgos) se evalúan si
  sus cuartiles y límites no dependen de valores de 2^53 o más. Un
  entero escrito con más cifras de las que un doble alcanza es un valor
  y no un infinito, en el resumen, en los límites de Tukey y en la traza
  de los hallazgos. Vale también para el resumen y el perfil de la
  muestra de
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md).

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  ya no pierde el perfil de la muestra entero cuando una columna de
  `periodos` no se lee como fecha en ella (una fecha guardada como
  número en SQLite, un texto que no es fecha): cada periodo se decide
  por separado, con la lectura de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  (`aplicabilidad` y `columnas_opcionales` incluidas) y la misma clase
  de fecha que el resumen; sólo se quita el periodo que no se lee, y la
  cobertura lo nombra. No se adivina una fecha por el tamaño de un
  número. Por la vía de la muestra del motor, una tabla vacía conserva
  la clase de cada columna (una fecha sigue siendo fecha y su periodo da
  cero filas, también en MariaDB), y una regla de `aplicabilidad` que no
  da un valor lógico sobre la tabla materializada se declara una vez, en
  vez de dejar el resumen sin cifras.

- En el resumen SQL, el estado de cada magnitud sigue una sola
  precedencia en las tres vías (directa, muestra del motor y por
  bloques): no pedida, privada, columna no numérica, sin valores,
  `columnas_codigo`, desvío con un solo valor y la cifra. La decide una
  sola función con lo que cada vía sabe de la columna —el tipo que
  infiere para un texto, cuántos valores tiene aunque `validos` no se
  haya pedido y cuántos quedaron fuera de las magnitudes—, y no con lo
  que quedó publicado. Las magnitudes de una columna numérica de
  `columnas_codigo` que no se publican (media, mediana, desvío) quedan
  `no_aplica` con el motivo del código si la columna tiene valores; una
  columna de fechas no es un código y conserva sus cifras; una columna
  sin valores no publica ceros ni negativos, como la memoria, y si
  ninguno de sus valores no nulos entra en las magnitudes el motivo dice
  qué hay (faltantes disfrazados, no finitos o textos que no se leen
  como número, cada valor en una sola clase); el conteo de faltantes
  disfrazados nunca hereda el estado de una magnitud (con `con_muestra`
  y con `solo_agregados`); la declaración se aplica una vez y su fila de
  cobertura no se repite.

- [`print()`](https://rdrr.io/r/base/print.html) de un plan de
  [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
  con `bloque_filas` ya no aborta: el plan por bloques no guardaba
  cuántas columnas perfila ni el dialecto, que el encabezado lee. Ahora
  los guarda, como el plan SQL.

- El resumen SQL de
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  publica `n_valores_excluidos_resumen` en cada columna, aun sin una
  ausencia declarada. Cuenta con la regla de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  los centinelas declarados, `NaN` e infinitos (SQLite guarda `NaN` como
  `NULL`: en su base no hay `NaN` que contar), y queda en `NA` donde el
  SQL no la puede establecer con esa regla —un texto con números sin la
  lectura de valores crudos de la regla de ausencia, `metricas` sin
  magnitudes, una `aplicabilidad` que no se traduce, magnitudes que el
  motor no pudo calcular o una columna con centinelas declarados cuyos
  extremos no leyó—, en vez de un cero que no se midió o, con centinelas
  declarados, una cuenta que dejaba afuera los infinitos.
  [`?perfilar_dbi`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  dice dónde difiere de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  sobre la tabla leída en R (un `FLOAT` de 4 bytes, un `BIGINT` leído
  como doble, un infinito que RSQLite convierte al leer como `integer64`
  una columna con enteros desde 2^53). Con `bloque_filas` o
  `universo = "muestra_motor"` se sigue publicando sólo con una ausencia
  declarada.

- En el resumen SQL de
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md),
  la moda de una columna `FLOAT` igual a un centinela declarado sale
  como el centinela (`-9.9`, no `-9.899999618530273`), como en la
  muestra que lee R, también con `muestra` finita; y una columna lógica
  sin agregados cuantitativos lo dice con su motivo.

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  y
  [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  reservan el presupuesto antes de las consultas medibles y de sus
  sondas, sin convertir un saldo bajo en un aborto: las columnas
  visibles se conservan y la lectura por bloques cuenta su costo real
  aunque las métricas restantes queden sin medir. La estabilidad exige
  las dos cuentas (también cuando la muestra no coincide: con una de las
  dos ausente queda `no_verificada`), y la conciliación compara el plan
  anunciado antes de correr con lo emitido, así que una corrida que el
  tope recorta queda `desfasado` en lugar de conciliarse contra sí
  misma. Una tabla que no existe vuelve a dar el error de tabla
  inexistente aunque el tope sea bajo.

- Con un tope bajo,
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  gasta el saldo en leer la tabla. En PostgreSQL, MySQL, MariaDB y SQL
  Server el esquema completo son cuatro viajes (existencia, nombres,
  catálogo y proyección): si `max_consultas` no alcanza para eso, la
  consulta de cero filas comprueba la tabla y da sus nombres y sus tipos
  en un solo viaje, y el perfil lo declara como presupuesto agotado. La
  prueba del localizador de fila de la lectura por bloques (y la de
  `ROW_NUMBER()`) sólo se manda si queda saldo para usarlo. Así, con
  `max_consultas = 4`, una tabla de PostgreSQL se perfila por bloques
  dentro del tope; antes la moda salía de dos consultas enviadas fuera
  de él. En DuckDB, con un tope que deja un solo viaje después de su
  guarda, se publican las columnas visibles. En SQLite el esquema se
  sigue leyendo entero: el tipo declarado no dice si una columna guarda
  texto, y leer la tabla sin saberlo publicaba con tope bajo una media
  que contaba ese texto como cero.

- Con el presupuesto agotado, el perfil de
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  conserva todas sus columnas y sus campos: lo que no se leyó sale en
  `NA` o declarado con el motivo del presupuesto, en lugar de
  desaparecer. En la lectura por bloques, `resumen_tabla$columnas`
  mantiene `n_nan`, `n_infinito_positivo`, `n_infinito_negativo` y las
  longitudes; `meta$familias` publica cada familia como no disponible,
  con los campos de su resultado; `meta$clave`, `meta$catalogo`,
  `meta$fuente_bloques$clave` y las pruebas de capacidad de la moda y la
  mediana salen declaradas (garantía `"desconocida"`); y un registro
  `sql` sin columnas leídas conserva sus columnas.

- Con un tope bajo,
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  no aborta por lo que no pudo comprobar. Un `DBI::Id(...)` también lee
  el esquema en un viaje, como un nombre de texto, y ya no gasta el
  último viaje en `dbExistsTable()`. Un nombre de texto con un punto
  (`"base.tabla"`) va por la comprobación del literal y después de la
  forma calificada; si el tope no deja terminarla, el perfil sale sin
  columnas leídas en lugar de decir que la tabla no existe: eso sólo se
  dice cuando se comprobó. Una credencial con permiso sobre algunas
  columnas, a la que el motor le rechaza la consulta de cero filas,
  sigue con las columnas que el catálogo dice que puede leer, con el
  saldo que quede. Si el catálogo no lista ninguna (la credencial no
  tiene permiso sobre la tabla, o la tabla no existe o no se ve), es el
  error del motor, como con un tope alto; si el saldo no dejó
  consultarlo, el perfil lo declara.

- Un perfil de
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  sin columnas porque el tope no dejó leer sus nombres ya no lo calla:
  lo dice un aviso, una fila de `resumen_tabla$cobertura` y
  `meta$nombres_columnas`. Una sola regla vale para todo argumento que
  nombra columnas (`clave`, `orden_muestra`, `columnas_codigo`,
  `columnas_opcionales`, `aplicabilidad`, `cadenas_ausencia` y
  `sentinelas_numericos` por columna, `periodos`, `dominios`,
  `columnas_sin_ceros`, `columnas_no_negativas`, `columnas_personales`),
  en la corrida y en
  [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md):
  sin los nombres leídos o confirmados, lo que nombra una columna
  desconocida no se aplica y se declara, en lugar de abortar diciendo
  que una columna que existe no existe; también por bloques. La forma de
  esos argumentos (también la de `dominios`) se valida siempre, antes de
  leer, igual en el plan y en la corrida, y los errores de argumentos de
  [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
  llevan la clase `lupa_error_argumento_dbi`.

- En MySQL y MariaDB, una columna es legible sólo si la credencial tiene
  `SELECT` sobre ella: `information_schema.columns` lista también las
  que sólo tienen `INSERT`, `UPDATE` o `REFERENCES`, y `PRIVILEGES` dice
  cuáles. Esas columnas ya no entran en la lectura del esquema (que el
  motor rechazaba, y con un tope bajo la corrida abortaba) y se declaran
  ilegibles; sin ninguna legible es el error, también con un tope bajo,
  en lugar de un perfil con columnas que no se leen. Con el saldo
  agotado después del catálogo, lo que el catálogo dijo que no se lee se
  declara igual (también en PostgreSQL); si el motor rechaza la lectura
  conjunta del esquema y no queda saldo para probar las columnas una por
  una, el perfil lo declara en lugar de abortar. Si el motor rechaza
  leer las columnas que el catálogo dice legibles (una vista de SQL
  Server con la cadena de propiedad rota, una vista de PostgreSQL cuyo
  dueño no puede leer la tabla de base), se prueban una por una: se
  perfilan las que se leen y es el error sólo si no se lee ninguna. Si
  no quedó saldo para probarlas, el perfil declara ese rechazo, no sólo
  el presupuesto (`meta$lectura_sin_comprobar`). Si la consulta de cero
  filas de un tope bajo falla por otra causa que una tabla inexistente
  (una columna de un tipo que el controlador no lee), el perfil sigue
  por la vía común con el saldo que quede y lo declara; ninguna salida
  pierde ese rechazo. Sin recorrido por bloques, `meta$filas` es `NA` y
  no 0.

- En MySQL, una tabla temporal que tapa a una permanente sobre la que la
  credencial tiene permiso por columnas ya no pierde columnas:
  `SHOW COLUMNS` lista sólo las que ese permiso nombra, y las que la
  consulta de cero filas sobre la temporal ve se suman. Las columnas
  `INVISIBLE`, que `SELECT *` no trae, salen de `SHOW COLUMNS` y de
  `SHOW CREATE TABLE` (que las dice aunque el permiso de la permanente
  las calle) y se nombran aparte en esa consulta. `SHOW CREATE TABLE` se
  lee con identificadores entre tildes invertidas, entre comillas dobles
  (`ANSI_QUOTES`) o sin citar (`sql_quote_show_create = OFF`), y
  `INVISIBLE` cuenta sólo como atributo de la columna, no dentro de una
  expresión, un texto o un nombre; lo que no se reconoce no confirma
  nombres. Si el tope no deja saber qué columnas `INVISIBLE` tiene la
  tabla, o si el esquema se leyó en un viaje con `SELECT *` (en MySQL y
  MariaDB), el perfil declara que puede haber columnas que no se
  publican, también con más saldo que el que las calla.
  [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  mide también una columna `INVISIBLE` que la credencial puede leer, en
  lugar de avisar que no existe; la que no tiene `SELECT`, o cuya
  lectura falla, se declara como no medida sin dejar de medir las demás.
  En MariaDB desde la 11.2 el catálogo lista las temporales de la
  sesión, y su marca decide si un nombre es de una temporal sin
  `SHOW CREATE TABLE`: un viaje menos por tabla permanente.

- El error de una tabla que la credencial no puede ver ya no afirma que
  la tabla existe cuando el motor no lo dijo: MySQL y MariaDB contestan
  «command denied» también para una tabla que no existe, y PostgreSQL
  rechaza el esquema sin buscar la tabla. Al revés, una tabla no se da
  por inexistente sin que el motor lo diga de ella: un error de columna,
  una vista cuya tabla de base ya no está o una tabla de otra base dicen
  que no se leyó, con el texto del motor, y un perfil sin nombres no
  afirma que la tabla tenga columnas. `meta$corroboracion_bloques`
  declarada sin muestra trae `no_corroboradas` y el motivo de la tabla.

- Con `universo = "muestra_motor"` y un `max_consultas` finito,
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  ya no pasa el tope. El plan que la corrida publica en `meta$plan` se
  arma preparando la tabla otra vez, y esas consultas se contaban
  después, por encima del tope (con `max_consultas = 5` viajaban diez).
  Ahora esa preparación sólo usa el saldo que la corrida dejó.

- En MySQL, la verificación de estabilidad de una tabla temporal con
  clave primaria ya no falla con «Can’t reopen table»: el conteo y el
  máximo de la clave se leen en una sola referencia a la tabla.

- Si `dbListFields()` falla (PostgreSQL 9.3, o `RMySQL` con una comilla
  invertida en el nombre), un tope bajo conserva las columnas que da la
  consulta de cero filas, y en MariaDB una temporal con su propia
  `PRIMARY KEY` publica esa clave.
  [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  ya no pierde una regla que no pudo medir: sale `no_medible` con su
  motivo y su vía; y cuando el saldo no alcanza para la consulta de
  datos y las dos lecturas de un contador de estabilidad optativo, gana
  la consulta de datos.

- La traza de `faltantes_disfrazados` publica `marcadores_contados` y
  `centinelas_fecha_contados` en un orden fijo (por bytes). Antes salían
  en el orden en que aparecían en la muestra, y con una muestra de orden
  inestable (la del motor en SQLite) dos corridas sobre los mismos datos
  publicaban la misma lista en otro orden. Lo que se cuenta no cambia.

- Una cadena declarada en `cadenas_ausencia` que se lee como número
  (`"-1"`, `"0"`) cuenta como faltante disfrazado y ya no entra en las
  magnitudes de la columna. Antes se contaba como faltante y, a la vez,
  como un valor más para el mínimo, la media, la mediana, el desvío y
  los negativos; ahora sale de ellos, como un centinela numérico, y se
  cuenta en `n_valores_excluidos_resumen`. Los hallazgos de negativos,
  ceros y valores atípicos la dejan afuera de la cuenta y de la traza
  por igual, y lo mismo vale para enteros de más de 2^53 escritos como
  texto.

- Los dominios leen los valores de ausencia de la misma regla que el
  resto del perfil. Con un centinela declarado en una columna de dominio
  (por ejemplo `8888` en una edad, o `"8888"` en `cadenas_ausencia`), el
  hallazgo de valor fuera del dominio ya no lo cuenta, no lo muestra en
  la traza, no lo propone como código de ausencia ni lo usa para sugerir
  que la columna está expresada en días o multiplicada por 100.

- En SQLite, una columna declarada con un tipo de afinidad numérica
  (`INTEGER`, `NUMERIC`, `REAL`, `BOOLEAN`, `DATE`, `JSON`, `STRING`…)
  guarda como texto lo que no puede convertir. Antes
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  contaba 0 faltantes disfrazados donde
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  contaba los marcadores,
  [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  dejaba `NoNulo` como `no_medible`, y las demás reglas leían la columna
  como número: cada texto pasaba a `0` y se publicaban cifras falsas
  (cinco duplicados donde había dos, una clave foránea sin ninguna
  coincidencia donde había tres). Ahora esa columna se lee como texto
  con la conversión del propio SQLite (`CAST(x AS TEXT)`: `1.0e+20`,
  `-9.0`, `1.0`), que no depende del orden de las filas, y cada cifra es
  la que dan
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  y [`medir()`](https://sebollin.github.io/lupa/reference/medir.md)
  sobre esa lectura: los faltantes disfrazados, `NoNulo` con marcadores
  de texto, los duplicados, los dominios de texto y la clave foránea
  entre dos columnas que se comparan como texto. Lo que necesita números
  sobre esa columna —un rango, un dominio de números, `NoNulo` con
  centinelas numéricos, una regla que la compara con un número— se
  declara `no_medible` con ese motivo, también con
  `estrategia_no_sql = "bloques"`; y también una regla que compara una
  columna que guarda texto con otra que sólo guarda números, salvo la
  clave contra otra tabla, que se mide si los dos lados se escriben
  igual (texto contra entero) y se declara contra un doble. Un orden
  entre fechas ISO guardadas como texto en una columna `DATE` se mide
  por bytes, y se declara si alguna fila guarda otro texto.

- Donde la columna no guarda texto nada cambia: ni el estado, ni las
  cifras, ni las sentencias que miden, ni la vía del plan. Para saberlo,
  [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  manda una sentencia por tabla (con
  [`typeof()`](https://rdrr.io/r/base/typeof.html)), sólo si alguna
  regla mira el valor de una columna de afinidad numérica; entra en
  `max_consultas`, y si el presupuesto la corta la regla queda
  `no_medible` con ese motivo. Lo que dijo queda en
  `attr(x, "ejecucion_dbi")$texto_guardado`.
  [`plan_medicion_dbi()`](https://sebollin.github.io/lupa/reference/plan_medicion_dbi.md)
  no lee la tabla: anuncia esa sentencia (`tipos_mezclados`) y, en
  `attr(plan, "condicional")`, lo que hará cada regla si la columna
  guarda texto, con las consultas de esa rama en
  `attr(plan, "consultas_si_texto")`. En
  [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
  la consulta que cuenta los faltantes de esa columna como texto queda
  en el techo de los conteos de faltantes disfrazados. Una columna que
  guarda sólo texto no se declara como mezcla en la cobertura ni en los
  pares de
  [`relaciones_coleccion()`](https://sebollin.github.io/lupa/reference/relaciones_coleccion.md),
  y se compara como texto aunque su primera fila sea nula. Las columnas
  sin tipo, `BLOB` y `ANY` siguen como antes, y también una columna que
  el controlador entrega como fecha, hora o instante (`DATE`,
  `DATETIME`, `TIME` con `extended_types = TRUE`). La sentencia con que
  la lectura por bloques mide la mezcla de las columnas que lee también
  se anuncia en el plan y se cuenta en sus consultas. Una regla que lee
  varias de esas columnas tiene, en `attr(plan, "ramas_parciales")`, una
  fila por cada combinación de columnas que guardan texto, con su vía y
  las consultas de la corrida en ese caso; una clave contra otra tabla
  se decide par por par. Si el saldo de `max_consultas` no alcanza para
  leer una columna como texto (sus valores crudos y la consulta que
  mide), la corrida no empieza esa lectura y deja la regla `no_medible`
  con ese motivo, como lo anuncia el plan.

- En SQLite, la clave foránea y los referenciales del motor que comparan
  una clave de texto con una entera ya no publican una cifra cuando la
  entera guarda el entero -2^31 (que R lee como faltante) o un real
  (`1e20` en una columna `INTEGER`, que SQLite escribe `1.0e+20` y R
  `1e+20`): una guarda cuenta esas filas y, con alguna, la regla se
  declara, o se compara en R si se pidió
  `estrategia_no_sql = "bloques"`.

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  en MySQL y MariaDB ya no avisa una falla del desvío cuando el motor
  aceptó `STDDEV_SAMP`: el aviso queda sólo cuando ninguna forma fue
  aceptada, con el motivo que dio el motor.

- En MySQL y MariaDB,
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  reconoce una tabla temporal que tapa a una permanente del mismo nombre
  y publica las columnas de la temporal, no las de la permanente. El
  plan anuncia la consulta de más que hace falta para saberlo
  (`SHOW CREATE TABLE`, salvo que el catálogo marque la tabla como
  temporal) y la corrida la emite. Si `max_consultas` no alcanza para
  esa consulta, no se publican columnas ni tipos tomados de la
  permanente: las métricas quedan sin medir, con ese motivo.

- La misma decisión vale para todo lo que
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  lee del catálogo de esa tabla. Una temporal que tapa a una permanente
  con `PRIMARY KEY` o `UNIQUE` ya no hereda su clave: antes se publicaba
  la clave como garantizada, los distintos de la permanente y cero
  duplicados exactos sin contarlos. Ahora la garantía queda desconocida
  y los duplicados se cuentan. En MariaDB, si la versión no marca las
  temporales en el catálogo, se pregunta con `SHOW CREATE TABLE`; los
  nombres de tabla con comilla invertida o con un punto se leen enteros;
  y cuando `max_consultas` corta esa pregunta, se declara el presupuesto
  agotado en lugar de leer la tabla como permanente.

- La tabla que se pide se identifica una sola vez —base, esquema y
  nombre, con `DBI::Id(catalog = ...)` o un nombre con un punto literal—
  y esa misma identificación sirve para las columnas, las garantías, las
  estadísticas, la lectura por bloques, los contadores de estabilidad y
  [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md).
  Antes un `Id` con otra base o un nombre con un punto podían mezclar
  las columnas de una tabla con la clave y los distintos de otra,
  también con `RMySQL`. Los contadores de estabilidad de una temporal no
  se toman de la permanente: si la temporal no tiene los suyos, la
  estabilidad se declara. Que una tabla es temporal se acepta sólo
  cuando el catálogo lo marca; si no lo marca, se pregunta con
  `SHOW CREATE TABLE`, contado en el plan. `lupa` no escribe en la
  sesión para averiguarlo, no guarda la conexión entre llamadas y no
  toca el generador de números aleatorios. Toda consulta de catálogo
  reserva su lugar en `max_consultas` antes de enviarse: con un tope de
  1 o 2, MySQL y MariaDB devuelven el perfil con las métricas sin medir,
  como los demás motores, en vez de abortar. Un `DECIMAL ... UNSIGNED`
  conserva su precisión y su escala.

- El desvío ya no se calcula con una función `STDEV` en MySQL, MariaDB,
  DuckDB ni PostgreSQL: ahí ese nombre sólo puede ser una rutina del
  usuario, y una rutina que devolvía otra cosa daba un desvío falso
  cuando `STDDEV_SAMP` fallaba. Esos motores sondean sólo `STDDEV_SAMP`
  (una consulta menos por perfil); SQL Server y SQLite, donde `STDEV` es
  del motor, siguen probando las dos formas.

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  y
  [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  comparan los faltantes disfrazados y los blancos de columnas
  `NOT NULL` con la misma regla binaria que
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md).
  El tipo declarado del motor decide las conversiones necesarias antes
  de comparar, por lo que tipos como `ENUM`, `name` y `sql_variant` no
  confunden cadenas distintas ni dependen de la colación de la base.

- Las cuentas de faltantes disfrazados en columnas numéricas de
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  usan los mismos estadísticos y umbrales que
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md).
  Así los centinelas repetidos no se pierden cuando la tabla se consulta
  en SQLite o DuckDB.

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  en DuckDB: el cliente de R entrega el entero `-2147483648` de una
  columna `INTEGER` como faltante. Cuando el mínimo de una columna
  `INTEGER` llega sin valor habiendo valores no nulos, la cobertura lo
  declara con su causa y la muestra no publica como calculado lo que
  depende de ese valor (mínimo, máximo, faltantes, distintos y moda);
  `BIGINT` y las columnas sin ese valor no cambian.
  [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  no lee esa declaración como un cambio de los datos: el faltantes, la
  cardinalidad y el rango de esa columna salen `no_comparable`, con el
  motivo `entero_minimo_duckdb`, entre perfiles de versiones distintas y
  entre entregas con y sin el valor.

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  en SQLite: una columna que guarda el entero `-2147483648` (el faltante
  de los enteros de R, que RSQLite entrega como `NA`) publicaba su
  mínimo, máximo y moda como no disponibles. El resumen de la tabla la
  lee ahora como doble, la misma lectura que ya usaba la muestra; las
  columnas que no lo guardan, y las que guardan un entero mayor que
  2^53, se leen como antes.

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  en SQLite: el motivo de `no_aplica` de las magnitudes de una columna
  sin tipo declarado ya no dice que DBI «expuso la columna como
  `logical`», que describía una tabla sin filas y no lo que la columna
  guarda (por ejemplo enteros mayores que 2^53 y reales). Dice que la
  columna no declara tipo (una columna sin tipo o la expresión de una
  vista) y que el controlador no dice qué valores devuelve; vale para
  una tabla y para una vista. Las columnas de texto, BLOB y las de otros
  motores conservan su texto.

- [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  informa cuatro problemas de exactitud y consistencia: `texto_truncado`
  (sospechoso: valores cortados a mitad de palabra en un largo que se
  comporta como tope de campo, sin valores más largos y en una columna
  de texto libre sin patrón dominante; si son URL con esquema en un tope
  de 250 caracteres o más, avisa de la columna como `ok`, porque puede
  ser un corte o un largo fijo del sistema que las genera),
  `apilamiento` (sospechoso: exceso de valores en múltiplos de 5 o 10 en
  edades y magnitudes medidas a mano —peso, talla, perímetros, presión
  arterial—, medido con el índice de Whipple sobre la resolución que
  tienen los datos y con las categorías de Naciones Unidas),
  `serie_acumulada_retrocede` (sospechoso: una columna acumulada por su
  nombre que baja; un reinicio que vuelve al nivel inicial y los tramos
  apilados no se acusan) y `escala_mixta` (`ok`: una minoría de valores
  separada del resto por una potencia de diez, que puede ser una mezcla
  de unidades o dos poblaciones).

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  lee del catálogo, además de la clave primaria, las restricciones e
  índices únicos (con su semántica de `NULL`; los parciales o filtrados
  son una garantía parcial), las claves foráneas y si el motor las
  valida, y las columnas `NOT NULL`, cada una con su grado y, si no se
  pudo leer, el motivo (`resumen_tabla$meta$catalogo`). Las usa: una
  tabla con índice único ya no se describe como «sin clave»; una columna
  `NOT NULL` no cuenta `NULL` —ahorra la consulta— pero sus blancos y
  faltantes disfrazados se siguen contando y se dicen como tales; la
  unicidad garantizada no se vuelve a medir.
  [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
  cuenta las mismas consultas.

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  cuenta en el motor las filas repetidas exactas con una regla publicada
  en `resumen_tabla$meta$duplicados_exactos`, igual en R y en los seis
  motores: el texto se compara byte a byte (sin intercalaciones que
  igualen mayúsculas ni espacios finales), `CHAR` sin el relleno, los
  decimales y las fechas con su valor exacto. Antes la muestra pasaba
  los decimales anchos a `double` y podía unir valores distintos. Donde
  el motor no puede reproducir la regla, la cifra queda `NA` con el
  motivo.

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  con `muestra` cuenta en el motor, sobre la tabla entera, los faltantes
  disfrazados (centinelas numéricos como `-99` y cadenas de ausencia
  como `"N/D"`) y los publica en
  `resumen_tabla$columnas$n_faltantes_disfrazados`, dentro de la
  consulta que ya contaba los `NULL`. Antes se contaban sólo en las
  filas de la muestra: un `"N/D"` que aparecía fuera de ella no se veía
  y
  [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  callaba el deterioro. La cuenta sigue las reglas de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  (la convención decimal, la guarda de la numeración densa, las cadenas
  ambiguas con vocabulario grande); donde un motor no puede
  reproducirlas con exactitud —el texto en MySQL, MariaDB y SQL Server,
  las cadenas no ASCII en SQLite, los números con separador de miles— la
  cifra queda `NA` con el motivo, y nunca se publica un cero que no se
  contó. Sin muestra no cambia nada: la tabla ya se lee entera.

- [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  informa las horas y fechas escritas como texto que no existen
  (`hora_invalida`, `fecha_invalida`, sospechosos: `"12:61"`,
  `"2022-02-30"`, con los bisiestos; también con año de dos cifras,
  fechas parciales, fechas con hora, formatos minoritarios de la
  columna, la forma compacta `AAAAMMDD` —cuando la columna es sin duda
  razonable una fecha compacta, en texto o en enteros— y el nombre del
  mes en castellano o en inglés; el segundo intercalar `23:59:60` es
  válido), con sus filas, en las columnas que el perfil lee como hora o
  fecha. Un valor hecho sólo de ceros o de nueves con forma de fecha
  (`00-00-00`, `9999-99-99`, `00000000`) que se repite es una marca de
  «sin dato» y sale como `faltantes_disfrazados`; una aparición sola
  sigue siendo una fecha imposible. `24:00` se acepta como fin del día,
  y una hora de 24 o más con minutos válidos sólo se acusa si el nombre
  de la columna dice hora del día (puede ser una duración).
  `umbral_patron_raro = 0` los apaga.

- [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  informa las columnas casi constantes (`casi_constante`, `ok`: un valor
  ocupa el 99 % o más de los presentes, con al menos 100 valores; la
  evidencia da la razón de frecuencias y el porcentaje de valores
  únicos, como `nearZeroVar()` del paquete caret) y los identificadores
  de texto con hasta un 10 % de faltantes (`identificador_con_ausentes`,
  `ok`; también numéricos enteros cuyo nombre se lee como clave, sea
  `1..n` o disperso: el nombre decide. Un número de algo en plural es un
  conteo —`num_votos`, `number_of_items`—, y uno en singular un
  identificador —`num_documento`, `order_number`—; `nro_orden` no se
  acusa porque en castellano también es una posición, y `costo` o `cost`
  vuelven magnitud un nombre de clave. Si es la clave de la tabla,
  declararla con `clave =` la acusa como `clave_con_ausentes`). Los dos
  cuentan sobre el universo aplicable y, con
  `universo = "muestra_motor"`, se declaran en la cobertura.

- [`detectar_dependencias()`](https://sebollin.github.io/lupa/reference/detectar_dependencias.md)
  y
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  ya no informan una dependencia trivial hacia una columna casi
  constante cuando el determinante es casi único y sólo lo explican
  valores que aparecen una vez; una dependencia con un determinante de
  pocos valores (`ciudad -> pais`) se sigue informando.
  `casi_duplicados_vocabulario` ya no toma dos valores de un solo
  carácter como errata uno del otro.

- [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  informa los patrones de ausencia: `faltantes_conjuntos` cuando varias
  columnas comparten un bloque de filas ausentes (se lee de la tabla de
  patrones de ausencia por fila, como `md.pattern()` del paquete mice,
  con un mínimo de 10 filas y el 1 % de la tabla),
  `ausencia_dependiente` cuando la proporción de faltantes de una
  columna cambia entre los grupos de otra, en el tope de una numérica o
  en la combinación de dos columnas cuando ninguna sola la explica (con
  el efecto, el cociente de riesgos y una prueba global de independencia
  con Bonferroni sobre todas las comparaciones de la tabla: entre muchas
  columnas siempre aparece alguna diferencia por azar, y esa no se
  publica), y `filas_vacias` cuando una fila no tiene ningún valor. Los
  dos primeros son informativos (`ok`): describen la estructura de la
  ausencia —un bloque que no se cargó, o columnas que sólo se completan
  juntas— y no prueban un defecto; `filas_vacias` es `error`. Los tres
  traen las filas afectadas y se apagan con
  `ausencia_estructural = FALSE`. Un identificador casi clave no se usa
  para explicar la ausencia. En
  [`perfilar_por()`](https://sebollin.github.io/lupa/reference/perfilar_por.md)
  una fila es vacía sólo si lo es en la tabla entera. El plan de
  limpieza no propone borrar filas por estos hallazgos.

- [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  infiere por el nombre el dominio de edades, porcentajes, coordenadas y
  fechas (nacimientos, registros, vigencias) y dice lo que cae afuera
  (`valor_fuera_dominio`, `fecha_futura`, `fecha_centinela`). Lo que
  ninguna unidad admite —una edad o un porcentaje negativos, un
  nacimiento futuro, una latitud fuera de \[-90, 90\], una longitud
  fuera de toda convención— se acusa por fila (`sospechoso`) en
  cualquier proporción. Lo que depende de la escala (una edad mayor que
  130, un porcentaje mayor que 100) se acusa por fila mientras es una
  minoría; si es buena parte de la columna, un aviso de columna (`ok`)
  lo describe y nombra como posibilidad todo factor que la lleva al
  dominio (potencias de diez; en una edad, meses, semanas, días u
  horas), los valores repetidos que pueden ser códigos de ausencia
  (`999`, `-1`) y el resto de lo de afuera. Las convenciones legítimas
  avisan de la columna sin acusar filas: la longitud de 0 a 360 (un
  valor que no cabe en ninguna convención se acusa solo), la mezcla de
  las dos convenciones de longitud y el `9999-12-31` de una vigencia
  «sin fin». Un porcentaje con `de`, `del` o `por` en el nombre sólo
  avisa de la columna; los relativos (`of`, `sobre`, `respecto`) y los
  nombres que anuncian otra unidad (`edad_dias`, `longitud_cable`) no
  infieren. `lat`, `lon`, `lng` y `long` infieren junto a su columna
  pareja (también con calificativos como `wgs84` o `geo`); `lat`, `lon`
  y `lng` sueltas, sólo si sus valores tienen decimales de coordenada, y
  sólo avisan (`long` sola no infiere: puede ser un largo). Cuando las
  fechas futuras forman una grilla regular sin huecos, el aviso dice que
  puede ser un calendario o un pronóstico. Las edades reconocen más
  nombres de parientes y oficios.
  [`perfilar_por()`](https://sebollin.github.io/lupa/reference/perfilar_por.md)
  decide con la tabla entera y lo dice en el texto;
  [`print()`](https://rdrr.io/r/base/print.html) y
  [`reportar()`](https://sebollin.github.io/lupa/reference/reportar.md)
  cuentan estos avisos aparte de los correctos;
  [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  informa el paso de filas a columna. `dominios` declara la regla de una
  columna o, con `FALSE`, apaga la inferencia; de las fechas centinela
  declaradas, la evidencia nombra sólo las que aparecen en la columna.

- [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  informa los códigos que perdieron los ceros a la izquierda
  (`largo_codigo_inconsistente`, sospechoso): en una columna de texto
  con forma de código cuyo largo dominante se escribe con ceros a la
  izquierda, nombra los valores con menos dígitos (`"00123"` frente a
  `"123"`, `"AB-00001"` frente a `"AB-1"`), con la traza de filas. Acusa
  los valores con menos dígitos sólo si, rellenados con ceros, empiezan
  como empiezan los valores del largo dominante: un departamento `7`
  junto a `01`… `09` se acusa, y un fijo `21234567` junto a celulares
  `09…`, o un número local junto a otros con prefijo internacional
  `00598`, no. Hace falta más de un valor rellenado, y los valores
  cortos de una columna de documentos que cumplen su verificador no se
  acusan. Cuando el largo distinto puede ser otra numeración u otro
  formato válido (facturas que crecieron de cinco a seis dígitos,
  códigos postales de dos países), la sugerencia lo dice.
  `umbral_patron_raro = 0` lo apaga.

- [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  informa los documentos que no cumplen su dígito verificador
  (`digito_verificador_invalido`, sospechoso): en una columna de
  documentos, nombra las filas que no cumplen el verificador del
  catálogo que la clasificó cuando lo cumple la mitad o más. Antes de
  validar se limpia lo que agrega una exportación (`.0`, puntos, comas,
  guion); un valor que cumple el verificador de otro documento del
  catálogo, uno de otra forma (letras, otra cantidad de cifras) o un
  centinela como `00000000` no se cuenta como inválido, y la evidencia
  dice cuántos quedaron aparte. La evidencia no lleva valores.
  `validadores_personales = FALSE` lo apaga.

- [`perfilar_por()`](https://sebollin.github.io/lupa/reference/perfilar_por.md)
  informa una columna enteramente ausente en toda la tabla. Dentro de
  cada grupo se descartan, como antes, las columnas que faltan en ese
  grupo (en una tabla entidad-atributo-valor, la columna de valor de
  otro atributo), pero una columna vacía en todas las filas no la
  nombraba ningún hallazgo, mientras
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  la informaba como `faltantes`. Ahora va una sola vez en
  `attr(, "hallazgos_tabla")`, con el esquema, los umbrales y la traza
  de los hallazgos de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  (también `valores_no_finitos` si es toda `NaN`, y
  `regla_silencia_ausencia` si una `aplicabilidad` la declara), y la
  sugerencia agrega la otra lectura posible: la columna de valor de un
  atributo que el extracto no trae. Al ejecutar, un mensaje nombra las
  primeras columnas. Los grupos siguen sin informarla y
  `cobertura_grupos$columnas_descartadas` la declara. No se agrega
  ninguna fila a la tabla de grupos, así que las cuentas por grupo no
  cambian. Como `cobertura_grupos`, es un atributo:
  [`subset()`](https://rdrr.io/r/base/subset.html), `[`,
  [`merge()`](https://rdrr.io/r/base/merge.html), un CSV y
  [`rbind()`](https://rdrr.io/r/base/cbind.html) no lo llevan. Con 20
  columnas vacías en un millón de filas, el tiempo es el mismo que
  antes.

- La muestra de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  ya no depende del orden de las filas. Con más filas que `muestra`
  (100.000 por omisión), los patrones, los tipos, los formatos de fecha,
  las escalas y las dependencias se calculaban sobre una muestra
  sistemática por posición: la misma tabla leída de una base sin
  `ORDER BY` daba otro perfil (en una tabla real, 15 diferencias en
  `patron_raro` y `relacion_funcional_columnas`), una rareza periódica
  que caía entre los pasos de la rejilla no se veía nunca, y agregar un
  10 % de filas al final cambiaba el 91 % de la muestra. Ahora se usan
  las filas de menor prioridad según un hash determinista de los valores
  de cada fila y de su número de aparición: la muestra es la misma con
  las filas y las columnas en cualquier orden, y con ella el perfil, la
  rareza periódica se ve en la proporción que tiene, y agregar filas
  conserva la mayor parte de la muestra. En una tabla que se lee entera,
  los ejemplos de cada patrón siguen el orden de aparición, como antes.
  Con `clave`, sólo sus columnas entran en el hash, y las filas que
  repiten la clave se ordenan entre sí por el resto de sus valores:
  entre ellas, agregar o quitar una columna puede cambiar cuáles entran.
  Sin `clave`, agregar o quitar una columna cambia la muestra.
  `meta$muestra_huella` declara el método (`huella_v2`) y las columnas
  que entraron; las que no se reducen a un valor por fila (listas,
  matrices) quedan fuera. Una tabla que se lee entera da los mismos
  hallazgos y las mismas cifras que antes; sólo cambia el orden de los
  ejemplos que cita una evidencia, que ahora sigue el valor y no la
  aparición. Cuando la muestra deja filas afuera, el perfil puede
  diferir del de la versión anterior porque mira otras filas: con más
  filas que `muestra`, cuando `max_celdas_muestra` o `max_bytes_muestra`
  recortan una tabla más chica, y en las asociaciones de
  [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md),
  que usan su propia muestra de `muestra_asociacion` filas (10.000 por
  omisión).

- Una tabla que no supera `muestra` y cabe en `max_celdas_muestra` y en
  `max_bytes_muestra` se lee entera sin medir antes una sonda; entonces
  `meta$bytes_sonda` queda en `NA`. Cuando un tope recorta, la muestra
  es el prefijo más largo de la huella que cabe en los dos topes:
  primero se mide el candidato entero, y la sonda de cien filas sólo
  elige por dónde empezar la búsqueda cuando el candidato no cabe. Antes
  la sonda fijaba el techo, y una columna `factor` con muchos niveles
  hacía que sus 100 filas parecieran pesar como miles, porque cada
  subconjunto arrastra todos los niveles (lo mismo con textos largos
  repetidos): 50.000 filas con un factor de 50.000 niveles se perfilaban
  sobre 16.631, con 512 MB de tope para una tabla de 4 MB, y una de
  60.000 × 20 sobre 14.733 cuando el tope de celdas permitía 50.000.
  Ahora la primera se lee entera y la segunda llega a las 50.000,
  también con más filas que `muestra`. Cuando un tope recorta una tabla
  que no supera `muestra`, todos los diagnósticos miran las mismas
  filas, elegidas por la huella, y `meta$muestra_huella` lo declara.

- [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md)
  calcula esa selección una sola vez y la comparten todos sus
  diagnósticos, y las funciones de diagnóstico llamadas solas
  ([`descubrir_patrones()`](https://sebollin.github.io/lupa/reference/descubrir_patrones.md),
  [`inferir_tipo()`](https://sebollin.github.io/lupa/reference/inferir_tipo.md),
  [`detectar_formatos_fecha()`](https://sebollin.github.io/lupa/reference/detectar_formatos_fecha.md),
  [`clasificar_variables()`](https://sebollin.github.io/lupa/reference/clasificar_variables.md),
  [`distribucion_valores()`](https://sebollin.github.io/lupa/reference/distribucion_valores.md),
  [`detectar_asociaciones()`](https://sebollin.github.io/lupa/reference/detectar_asociaciones.md))
  usan la misma regla. Una tabla que se lee entera tarda lo mismo que
  antes. En una que supera `muestra`, o que un tope recorta, la huella
  recorre todas sus filas:
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  y
  [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md)
  tardan entre un 1 y un 12 % más (de 236 a 259 segundos con 3.000.000
  de filas), y su pico de memoria va de un 10 % menos a un 29 % más (de
  368 a 476 MB con 1.000.000 de filas y `muestra = 1000`). Una llamada
  directa a una de esas funciones sobre millones de valores distintos
  tarda más, porque calcula la huella:
  [`descubrir_patrones()`](https://sebollin.github.io/lupa/reference/descubrir_patrones.md)
  sobre 2.000.000 de textos distintos pasa de 0,2 a 6,5 segundos y de 50
  a 498 MB. Son medianas en Linux de `benchmark/medir_costo_huella.R`.

- [`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md)
  tiene un informe de colección.
  [`summary()`](https://rdrr.io/r/base/summary.html) y
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) sobre
  el perfil de colección devuelven tablas planas, sin columnas lista y
  listas para [`write.csv()`](https://rdrr.io/r/utils/write.table.html):
  el índice de tablas con su estado (`perfilada`, `vacia`,
  `medicion_incompleta`, `con_error` o `no_medida`), el motivo que
  registró la cobertura y cuántas métricas no medidas no se listaron por
  `tope_cobertura_metricas` (`parte = "tablas"`, por omisión); la matriz
  de tablas por dimensión y factor del marco, con el estado de
  [`cobertura_analisis()`](https://sebollin.github.io/lupa/reference/cobertura_analisis.md)
  de cada perfil (`"matriz"` y, en largo, `"dimensiones"`); lo no medido
  con el motivo de cada cobertura (`"no_medido"`); y los hallazgos de
  cada tabla (`"hallazgos"`). Ninguna parte calcula un puntaje: no se
  promedian factores, dimensiones ni tablas.
  [`reportar()`](https://sebollin.github.io/lupa/reference/reportar.md)
  acepta un perfil de colección (antes lo rechazaba) y publica las
  mismas tablas en una sección propia.

- Un número con una unidad de medida conocida pegada (`4197.38ml`) se
  lee como número escrito como texto y no como identificador; su
  conversión se ofrece sin marcar, porque puede ser un código o una
  versión, salvo que el resto de la columna establezca la misma unidad.
  Con la unidad separada por un espacio, una lista cerrada de unidades
  comunes (longitud, masa, volumen, energía, presión, electricidad,
  tiempo, pantalla y datos) decide qué conversión se marca por omisión:
  `120 kcal` sí, `1.0 beta` no.

- El código de moneda (`USD 35`) acepta el espacio duro o fino entre el
  código y el número, como ya lo aceptaba el símbolo, y un espacio duro
  dentro de un importe ya no se acusa como control invisible (dos
  espacios, uno al borde o junto a otro invisible, o uno en texto libre,
  se siguen acusando). Un importe con ceros a la izquierda
  (`USD 000101`, `$ 000101`) ofrece su conversión sin marcar, porque
  puede ser un código de documento, salvo que el resto de la columna
  sean importes de la misma moneda.

- [`decidir_hallazgos()`](https://sebollin.github.io/lupa/reference/decidir_hallazgos.md),
  [`guardar_decisiones()`](https://sebollin.github.io/lupa/reference/guardar_decisiones.md),
  [`leer_decisiones()`](https://sebollin.github.io/lupa/reference/guardar_decisiones.md),
  [`aplicar_decisiones()`](https://sebollin.github.io/lupa/reference/aplicar_decisiones.md)
  e
  [`identificar_hallazgos()`](https://sebollin.github.io/lupa/reference/identificar_hallazgos.md)
  permiten decidir una vez sobre los hallazgos y que la decisión valga
  en la entrega siguiente: un hallazgo se acepta como defecto, o se
  descarta como falso positivo o como propiedad legítima del dato, con
  su motivo, quién y cuándo, en un CSV que se edita y se versiona
  (UTF-8, con coma o punto y coma, y que una planilla abre). Cada
  hallazgo tiene una identidad que no depende del orden de las filas: la
  tabla calificada con su esquema, el grupo, la columna y el tipo.
  [`aplicar_decisiones()`](https://sebollin.github.io/lupa/reference/aplicar_decisiones.md)
  funciona sobre
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
  [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md),
  [`perfilar_por()`](https://sebollin.github.io/lupa/reference/perfilar_por.md),
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  y
  [`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md);
  [`hallazgos()`](https://sebollin.github.io/lupa/reference/accesores_perfil.md)
  acepta ahora el resultado de
  [`perfilar_por()`](https://sebollin.github.io/lupa/reference/perfilar_por.md).
  Lo decidido no desaparece:
  [`hallazgos()`](https://sebollin.github.io/lupa/reference/accesores_perfil.md)
  lo muestra con su `estado_decision` y su motivo, y
  [`print()`](https://rdrr.io/r/base/print.html),
  [`summary()`](https://rdrr.io/r/base/summary.html) y
  [`reportar()`](https://sebollin.github.io/lupa/reference/reportar.md)
  lo cuentan aparte de lo pendiente.

- Una decisión nunca se aplica en silencio sobre un hallazgo que cambió
  o que no se pudo comprobar. Cada tipo de hallazgo se verifica con lo
  que puede cambiar sin que cambie la cuenta: los valores afectados
  (pasando `datos` o con `analizar(conservar_datos = TRUE)`), las filas
  afectadas (con una `clave`), la estructura de las columnas o un
  detalle que el perfil ya publica, como los centinelas de los faltantes
  o el valor constante. Si algo de eso cambió, el hallazgo vuelve como
  `revisar`; si no se pudo comparar, queda como `decidido_sin_verificar`
  con lo que faltó en `verificacion`. Sobre un
  [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md),
  las acciones del plan de limpieza de un hallazgo descartado quedan sin
  aplicar (también las de un descarte sin verificar, con una nota que
  pide revisarlo), el plan se recalcula siempre desde las decisiones
  vigentes y conserva las ediciones a mano;
  [`planificar_limpieza()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  las respeta igual.
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  con un [`DBI::Id`](https://dbi.r-dbi.org/reference/Id.html) publica
  ahora `meta$tabla` calificada con su esquema (antes publicaba la
  descripción de la clase).

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  con `muestra` y una clave (la declarada con `clave =`, o la primaria o
  un índice único de grado total leídos del catálogo) elige las filas
  por una huella de la clave calculada en el motor: dos corridas sobre
  la misma tabla leen las mismas filas, y PostgreSQL, MySQL, MariaDB,
  SQL Server y DuckDB eligen las mismas para los mismos datos (en
  SQLite, o donde la codificación de la clave depende del motor, `meta`
  dice que es reproducible en ese motor). Si la huella falla en
  cualquier etapa, la muestra se conserva con la lectura de siempre,
  `reproducible = FALSE` y el motivo. Con un millón de filas en
  PostgreSQL cuesta entre un 8 y un 10 % más.
  `resumen_tabla$meta$estabilidad` dice si la tabla cambió durante la
  lectura con los contadores de modificaciones del motor (`xmin` en
  PostgreSQL, `rowversion` o las estadísticas de índice en SQL Server,
  `performance_schema` en MySQL cuando cuenta todas las escrituras, los
  contadores de InnoDB en MariaDB) y, donde no los hay, con `COUNT(*)` y
  el máximo de una clave indexada: entonces dice `cambio_detectado = NA`
  con la lista de lo controlado, nunca que no cambió lo que no pudo ver.
  [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
  cuenta esas consultas.

- `plan_perfilado_dbi(..., compilar = TRUE)` compila cada consulta del
  plan en el motor sin ejecutarla ni leer filas (`EXPLAIN` en SQLite,
  DuckDB y PostgreSQL, dentro de una transacción propia que se revierte
  y con un tope de tiempo; `PREPARE` en MySQL y MariaDB; `SET NOEXEC ON`
  en SQL Server, con la conexión restaurada y comprobada al terminar) y
  publica por sentencia en `attr(plan, "compilacion")` si compiló y, si
  no, el mensaje del motor: un error de sintaxis, de nombre o de
  permisos aparece antes de una corrida larga. Nunca toca la transacción
  del usuario: en DuckDB, con una abierta, se niega antes de mandar
  nada. Una interrupción restaura la sesión y se vuelve a señalar. La
  sección «Compilación» de la ayuda dice lo que compilar no puede
  garantizar. Por omisión nada cambia. Verificada en los siete motores.

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  concilia las consultas que emitió con las que anunció el plan:
  `resumen_tabla$meta$consultas$conciliacion` dice cuántas se anunciaron
  y cuántas se emitieron, por clase de consulta, y por qué difieren (un
  sondeo de capacidad que prueba sus formas candidatas, una consulta que
  depende del dato, una tabla vacía o sin valores, una falla y su vía de
  respaldo, o el presupuesto agotado, que nunca queda conciliado), en
  las tres vías de lectura. La corrida rehace el plan con lo que los
  datos deciden —columnas sin valores o que sólo guardan infinitos,
  texto que la muestra lee como fecha, el reintento de una muestra del
  motor que salió corta— y concilia contra él; lo anunciado antes de
  leer queda en `plan_previo`, con la clase y la causa de cada
  diferencia. Una falla sólo explica la diferencia de su propia clase:
  el rechazo esperado de un sondeo de capacidad no deja sin conciliar a
  las demás. Una tabla sana concilia por omisión en los siete motores,
  con cualquier selección de `metricas`.
  [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
  publica las consultas que dependen del dato con un mínimo y un máximo
  estimados antes de leer la tabla, y
  [`print()`](https://rdrr.io/r/base/print.html) lo dice.

- La capa que trata las fallas de consulta se rehízo. Toda llamada al
  controlador pasa por un solo lugar, y lo que se hace ante una falla
  depende de lo que el motor dijo, no de la función que la recibió:

  - **Conexión perdida.** Si la conexión se pierde mientras se la lee,
    toda función que recibe una conexión se corta con
    `lupa_error_conexion_dbi`, en lugar de devolver un perfil parcial
    con consultas rechazadas
    ([`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md),
    [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md))
    o saltear la tabla y seguir
    ([`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md)),
    y no se manda nada más por esa conexión. Una conexión en la que el
    paquete reconoció un corte no se vuelve a usar: la llamada siguiente
    falla sin mandarle nada, hasta que se la cierre y se abra otra. Vale
    también con los controladores que reabren la sesión dentro del mismo
    objeto (RPostgres, y RMariaDB con `reconnect = TRUE`): la sesión
    reabierta ya no tiene la transacción abierta, las tablas temporales,
    el esquema elegido, el rol ni los parámetros de sesión, y una
    colección que seguía después del corte perfilaba ahí otras tablas.
    Con SQL Server por FreeTDS, la llamada siguiente a un corte hacía
    caer a R. Con RMySQL no hay cómo reconocer la conexión de una
    llamada a otra: la siguiente vuelve a cortarse por el error del
    controlador.
  - **Lo que no es un corte.** Un error que el servidor informa no se
    toma por una conexión perdida aunque su texto lo parezca (una
    función que levanta «server closed the connection», una tabla
    foránea cuyo servidor remoto se cae): con RPostgres decide la
    gravedad del mensaje; con RSQLite y duckdb, el texto se confirma con
    [`DBI::dbIsValid()`](https://dbi.r-dbi.org/reference/dbIsValid.html).
    Con RMariaDB decide el número del error, y con odbc por FreeTDS, el
    texto: un error levantado a propósito con el número o el texto de un
    corte sigue cortando.
  - **Transacción.** Dentro de una transacción que ya estaba abortada,
    las funciones que reciben una conexión fallan con
    `lupa_error_transaccion_dbi` y dicen cómo seguir
    ([`DBI::dbRollback()`](https://dbi.r-dbi.org/reference/transactions.html)),
    en lugar de informar que la tabla no existe. Con DuckDB se niegan,
    con la misma clase, si la conexión tiene una transacción abierta: un
    error cualquiera del motor la abortaba sin aviso y el `dbCommit()`
    siguiente perdía lo hecho. Para saberlo se mandan dos sentencias
    `txid_current()` por llamada, que
    [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md),
    [`plan_medicion_dbi()`](https://sebollin.github.io/lupa/reference/plan_medicion_dbi.md)
    y `max_consultas` cuentan: el total del plan sube en 2.
  - **Cancelada o rechazada.** Una falla es `cancelada` sólo si el motor
    lo dijo en su código o en el encabezado de su mensaje; un nombre de
    columna o un dato con «timeout», «cancel» o `57014` ya no la vuelve
    `cancelada`. Si una prueba de capacidad falla por una causa que no
    es la falta de esa capacidad —un permiso, un interbloqueo, una
    cancelación—, `resumen_tabla$meta$consultas$sondas_fallidas_detalle`
    y una fila `capacidad::…` de `resumen_tabla$cobertura` dicen la
    causa y la estrategia que la corrida usó.
  - **Huella del lugar (cambia).** La identidad del servidor en
    `attr(conformidad_dbi(), "identidad")$servidor` y en el sello de un
    referencial del motor la dice ahora el motor: cambia para toda base
    de PostgreSQL, MySQL, MariaDB y SQL Server, y para un archivo de
    SQLite abierto por una ruta relativa. Una batería de conformidad
    guardada antes no se reconoce como de la misma base en esos motores:
    hay que volver a correr
    [`conformidad_dbi()`](https://sebollin.github.io/lupa/reference/conformidad_dbi.md).
    Cuesta una sentencia por llamada.
  - **Otros.** Un permiso negado de MySQL o MariaDB, también sobre una
    columna o una rutina, y el de un servidor en castellano se reconocen
    como permiso; un inicio de sesión fallido y `ORA-00942` ya no. Una
    interrupción mientras se comprueba la tabla sale como interrupción.
    Una columna `money` de PostgreSQL conserva su tipo. Una conexión que
    se suelta sin cerrar se recolecta después de usarla con el paquete:
    el manejador del último error que guardan los controladores la
    retenía.

- [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  gana tres argumentos para las fechas. `centinelas_fecha` declara
  fechas centinela para toda columna de fecha: se suman a las cuatro que
  el paquete sospecha por omisión sin quitarles su reserva, se acusan
  desde una aparición como `error` y no esconden a las incorporadas al
  medir su separación. `periodos` declara pares inicio–fin y publica en
  `general$periodos` la partición de sus filas: cerrados válidos, fin
  antes del inicio, fin abierto (ausente o una fecha de `fin_abierto`),
  fin con centinela declarada y fin con una fecha que suele ser
  centinela sin declarar, que se avisa como posible fin abierto y no se
  cuenta como cerrado. `resumen_fechas = TRUE` agrega a `columnas` las
  cuentas de fechas centinela y futuras con su lectura y el último dato,
  y `general$actualidad` la actualidad de cada columna de fecha, con la
  `fecha` declarada como hoy. Sin ellos el perfil no cambia.

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  publica lo mismo sobre la tabla completa (`resumen_tabla$columnas`,
  `resumen_tabla$meta$actualidad` y `resumen_tabla$meta$periodos`),
  contando en el motor contra literales y decidiendo con la misma regla
  que la memoria, en SQLite y DuckDB. Lo que el SQL no puede contar como
  lo lee R —fechas guardadas como texto en SQLite, instantes a
  microsegundos de una centinela lejana, texto que la muestra lee como
  fecha— se declara, o se cuenta en R por bloques con el argumento nuevo
  `estrategia_no_sql = "bloques"`. Por bloques, un periodo lo cuenta
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  sobre las columnas leídas: no depende del orden de las filas ni del
  tamaño del bloque, y si
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  no lee las dos columnas como fechas queda `no_disponible` con su
  motivo. Un periodo sobre una columna con `aplicabilidad` o
  `columnas_opcionales` se declara en lugar de contarse sobre la tabla
  entera, y por bloques se cuenta sobre el mismo universo que
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md).
  Una regla de `aplicabilidad` que no da un valor lógico —una columna
  que el motor guarda como 0 y 1— no se aplica: se avisa, se declara con
  cómo escribirla (`~ activo == 1`) y el resto del perfil sale igual. En
  DuckDB `infinity` cuenta como lo lee R; un periodo entre dos columnas
  de tipos distintos con infinitos se declara, o se cuenta en R por
  bloques. Las lecturas por bloques cortan en su tope.
  [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
  recibe los mismos argumentos y cuenta esas consultas en todas las
  vías, también con `bloque_filas`.
  [`comparar_equivalencia()`](https://sebollin.github.io/lupa/reference/comparar_equivalencia.md)
  compara los campos del resumen de fechas; los que dependen de la fecha
  de la corrida, sólo entre corridas con la misma fecha
  (`fecha_de_corrida_distinta`).

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  aplica en el resumen de la tabla completa la política de ausencia
  declarada, con la regla de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  (cambia una cifra publicada). Los `sentinelas_numericos` declarados
  salen de `minimo`, `maximo`, `media`, `mediana`, `desvio`, `n_ceros` y
  `n_negativos`, y siguen contando en `n_validos`, `n_distintos` y la
  moda: sobre `c(-9, 1, 2, NULL)` con `-9` declarado el resumen daba
  mínimo -9 y media -2, y ahora da 1 y 1,5. Los `NULL` de una columna de
  `columnas_opcionales` no son faltantes. Vale para las consultas
  agregadas, para `bloque_filas` y para `universo = "muestra_motor"`, en
  los siete motores. Una regla de `aplicabilidad` restringe todas las
  cifras de su columna a las filas donde se cumple: los bloques y la
  muestra del motor la evalúan en R, y las consultas agregadas de SQLite
  y DuckDB la traducen al SQL del motor si está hecha de comparaciones,
  `%in%`, [`is.na()`](https://rdrr.io/r/base/NA.html), `&`, `|` y `!`
  sobre columnas y valores. La que no se puede traducir, y toda regla en
  los motores de servidor, no se aplica a medias en las agregadas: se
  declara para esa columna. La lista por omisión y `sentinelas_naniar`
  se siguen señalando sin excluir: sin declaración nada cambia.
  `resumen_tabla$columnas` gana `n_valores_excluidos_resumen` y, con
  universo declarado, `n_aplicables`, `n_no_aplica` y
  `n_aplicabilidad_indeterminada`;
  `resumen_tabla$meta$politica_ausencia` dice a qué columnas se aplicó
  cada política y a cuáles no. La fila `degradado` de la cobertura es
  ahora por columna (`<columna>::<política>`) y sólo de lo que no se
  aplicó, y la corroboración vuelve a comparar el resto con la muestra.
  La política no agrega sentencias de otra clase.

- [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  y
  [`comparar_equivalencia()`](https://sebollin.github.io/lupa/reference/comparar_equivalencia.md)
  no informan como cambio las cifras de un resumen calculado sin la
  política contra uno calculado con ella: quedan `no_comparable`, con el
  motivo `politica_ausencia:sin_aplicar_vs_aplicada`.

- [`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md)
  reparte `columnas_opcionales` y `aplicabilidad` por tabla: cada tabla
  recibe las que nombran columnas suyas. Donde una no corresponde, la
  tabla se perfila completa —antes conservaba el resumen y perdía la
  muestra—, `cobertura_coleccion` lo dice con el alcance
  `declaracion_no_aplicada` y la colección avisa. Una columna que no
  está en ninguna tabla se rechaza antes de leer.

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  rechaza, como
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
  un nombre de `columnas_opcionales` o de `aplicabilidad` que la tabla
  no tiene, la misma columna declarada de las dos formas y una regla que
  nombra una columna inexistente. Antes el resumen se devolvía calculado
  y la muestra sin perfil.
  [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
  rechaza lo mismo.

- `sentinelas_numericos` y `cadenas_ausencia` aceptan una lista por
  columna, `list(edad = 99)`, en
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md),
  [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md),
  [`perfilar_por()`](https://sebollin.github.io/lupa/reference/perfilar_por.md),
  [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md),
  [`detectar_dependencias()`](https://sebollin.github.io/lupa/reference/detectar_dependencias.md)
  y
  [`detectar_asociaciones()`](https://sebollin.github.io/lupa/reference/detectar_asociaciones.md),
  y una lista por tabla en
  [`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md).
  Cada entrada vale para su columna lo que el vector valdría para ella;
  las columnas que la lista no nombra reciben el valor por omisión, y
  una lista que nombra una columna repetida en los datos se detiene y
  pide renombrar. El plan de limpieza, las relaciones entre columnas y
  [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  usan la entrada de cada columna. Con vectores no cambia nada.

- Nuevas
  [`detectar_tablas_codigos()`](https://sebollin.github.io/lupa/reference/detectar_tablas_codigos.md)
  y
  [`ausencias_desde_propuesta()`](https://sebollin.github.io/lupa/reference/ausencias_desde_propuesta.md):
  encuentran las tablas de códigos de una colección (una tabla es
  candidata si otra la referencia con la cobertura de
  `umbral_cobertura`; por la forma sola queda como posible), leen sus
  etiquetas y proponen —sin aplicar nada— qué códigos declarar como
  ausencia en cada columna que los usa, con cuántas filas lo usan.

- [`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md)
  reanuda una corrida cortada. Con `directorio_reanudacion`, cada tabla
  que se perfila sin consultas fallidas se guarda en cuanto termina, y
  si la corrida se corta —el proceso muere, se lo interrumpe, o la
  conexión se cae y las tablas que siguen fallan— la misma llamada con
  `reanudar = TRUE` sigue desde ahí: las tablas guardadas no vuelven a
  consultar la base, y se vuelven a perfilar las que faltan, las que
  tuvieron alguna consulta fallida y las que no se pudieron perfilar. El
  objeto es el mismo que el de una corrida sin cortes, salvo los tiempos
  y el `momento` de cada tabla, y `meta$reanudacion` dice qué se reusó y
  qué se perfiló y por qué. La corrida reanudada usa la `fecha` de la
  original, y se niega si la base cambió desde el corte (otro tamaño o
  fecha de modificación del archivo), porque la colección quedaría con
  tablas de dos estados de la base. Por ahora con SQLite y DuckDB en
  archivo; se rechaza con una base en memoria, con un motor de servidor
  y con `proteger_datos_personales = TRUE` o `incluir_valores = FALSE`,
  con un error de clase `lupa_error_reanudacion` que dice por qué. Un
  bloqueo impide que dos procesos sigan la misma corrida. Sin
  `directorio_reanudacion` nada cambia.

- SQL Server: una columna con enmascaramiento dinámico (`MASKED WITH`)
  se declara también cuando la tabla está en otra base
  (`DBI::Id(catalog = , schema = , table = )`) o es una vista cuyo
  origen se ve:
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md),
  [`coleccion()`](https://sebollin.github.io/lupa/reference/coleccion.md),
  [`relaciones_coleccion()`](https://sebollin.github.io/lupa/reference/relaciones_coleccion.md)
  y
  [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  ya no publican la máscara (`xxxx`) como dato. Manda el permiso
  `UNMASK` efectivo de la columna: un `GRANT UNMASK` de la base no tapa
  un `DENY` de columna o de esquema. Cuando el catálogo no permite saber
  si una columna depende de otra enmascarada (vista cuyo origen no se
  ve, sinónimo, `DENY VIEW DEFINITION`), se mide como siempre y se
  declara:
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  en la cobertura y
  [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  en `attr(, "mascara_sin_comprobar")` y con un aviso.
  `medir_dbi(estrategia_no_sql = "bloques")` no lee por bloques una
  columna enmascarada (`no_medible`, con el motivo); las reglas que
  traduce el motor miden el dato real, porque la máscara se aplica sólo
  a lo que el motor devuelve.

- [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  lee la escala de una proporción (`proporcion`, `participacion`; no
  `prop`, ni un nombre que diga porcentaje, como `pct`, `porcentual` o
  `tanto_por_ciento`). Por los valores solos la escala es ambigua (una
  proporción con valores mal cargados, un porcentaje de valores chicos y
  una razón dan los mismos números), así que no se decide: si la mayoría
  de los valores que no son 0 ni 1 está entre 0 y 1 y hay valores entre
  1 y 100, un `valor_fuera_dominio` propio, aviso `ok` de la columna que
  no acusa filas, dice cuántos hay en cada tramo y las dos lecturas (si
  la escala es de 0 a 1 están fuera de su dominio; si es de 0 a 100,
  no). Se cuenta con el valor exacto (1,00004 no es 1) y no cuentan los
  0, los 1 ni los centinelas que el perfil ya contó como faltantes
  disfrazados. El aviso no cambia lo que publican los hallazgos de
  `[0, 100]` y no repite las filas que ellos o `escala_mixta` ya
  nombran. El perfil guarda sus cuentas en
  `meta$dominios$escala_unitaria`, y
  [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  lo compara con el de la otra entrega: si desaparece pero sus valores
  siguen, el cambio es `modificado`, no `resuelto`; la columna se aparea
  por posición, y contra un perfil que no evaluó esta lectura (de una
  versión anterior, o con el dominio apagado) la fila es
  `no_comparable`. Su id de decisión nombra su lectura, así que el de un
  hallazgo que ya estaba no cambia cuando aparece.

- Los valores de afuera de un dominio que con cuatro cifras se
  escribirían como su borde sin serlo (100,004 contra un máximo de 100)
  se escriben con las cifras que hagan falta.

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md):
  la cuenta de faltantes disfrazados de una columna de texto agrupa en
  el motor por el valor crudo, con cotejamiento binario, y decide cada
  valor distinto en R con la regla de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md):
  la lista incorporada, `cadenas_ausencia`, los centinelas escritos como
  texto con la convención decimal de la columna, las marcas de fecha y
  la guarda de la numeración, que dependen del tipo inferido de la
  columna (con las filas que
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  lee enteras para inferirlo: 100.000 o menos si la tabla es ancha; por
  encima, cuando esas partes pueden cambiar la cuenta, se declara). La
  cifra es la de la memoria o queda declarada: SQLite ya no declara las
  columnas con texto no ASCII, MySQL, MariaDB y SQL Server publican la
  cifra en vez de declararla, y PostgreSQL, SQLite y DuckDB dejan de
  publicar cifras distintas de la memoria con fechas centinela escritas
  como texto.
  [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md):
  `NoNulo` con `valores_nulos` de texto compara el valor crudo contra
  los valores que R decide;
  [`plan_medicion_dbi()`](https://sebollin.github.io/lupa/reference/plan_medicion_dbi.md)
  anuncia esa consulta (`crudos`) sin mandarla.

### Medir la calidad

- [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  ya no aborta con `RatioCobertura` cuando la tabla de entidad está
  vacía, la clave queda toda en `NULL` o la `aplicabilidad` no deja
  filas: la métrica queda `sin_valores` con el motivo de
  [`medir()`](https://sebollin.github.io/lupa/reference/medir.md), en el
  mismo orden en que
  [`medir()`](https://sebollin.github.io/lupa/reference/medir.md) lo
  decide (referencial sin claves, entidad vacía, universo aplicable
  vacío, atributos sin valores), y el resto de la medición sigue.

- `Formato` y `DesactualizacionPorFormato` con `expresion_regular` ven
  un doble que vale un entero con sus dígitos: `3e9` se evalúa como
  `3000000000` y no como `3e+09`, así que `^[0-9]+$` lo acepta, en
  memoria y en el motor
  ([`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  con una columna de SQLite que se lee como doble). **Cambio de
  conducta:** un número se escribe siempre igual antes de aplicarle la
  expresión, sin mirar `scipen`, `digits` ni `OutDec`: punto decimal,
  sin notación científica y con las cifras que hacen falta para
  recuperar su valor exacto (`3e9` es `3000000000`, `1e20` es
  `100000000000000000000`, `2.5` es `2.5` aunque la sesión use
  `OutDec = ","`, y `2.9999999999999996` ya no se escribe `3`). Una
  expresión escrita para la convención de la sesión —coma decimal,
  notación científica— cambia de veredicto: `^[0-9]+,[0-9]+$` ya no
  reconoce `2.5` bajo `OutDec = ","`; hay que escribirla para el punto
  decimal. La ayuda de
  [`modelo_calidad()`](https://sebollin.github.io/lupa/reference/modelo_calidad.md)
  lo dice.

- [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  en MySQL: una tabla temporal que tapa a la permanente del mismo nombre
  ya no toma sus tipos ni su identidad (el catálogo de MySQL no lista
  las temporales). Se pregunta con `SHOW CREATE TABLE`, una sentencia
  más por tabla en MySQL; MariaDB, que sí las lista, no cambia. La
  temporal queda sin tipos del catálogo ni identidad, como en MariaDB.

- [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  en SQL Server lee los tipos y la identidad de una tabla con un punto
  dentro del nombre (`[ventas.2024]`): la consulta de columnas buscaba
  `ventas.2024` como la tabla `2024` del esquema `ventas`, no la
  encontraba y la tabla perdía sus tipos y su identidad. Ahora la busca
  con el mismo nombre citado con que se la lee.

- **Cambia una cifra publicada.** En la pertenencia por valor —los
  dominios de `ValoresPosiblesPorExtension` y de `Formato` con
  diccionario, y los `valores_nulos` de `NoNulo`— `TRUE` es `1` y
  `FALSE` es `0` entre un lógico y un número sin clase (entero, doble o
  `integer64`), en las dos direcciones, como `%in%` de R base. Un
  dominio lógico sobre una columna numérica cuenta sus `1`:
  `c(1L, 0L, NA, 2L)` con `valores = TRUE` da 1 de 3 (antes 0 de 3), y
  un `BOOLEAN`/`TINYINT(1)` de MySQL o MariaDB que el controlador lee
  entero, con `1, 0, NULL`, da 1 de 2 en
  [`medir()`](https://sebollin.github.io/lupa/reference/medir.md), en
  [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  —en el motor y por bloques— y en
  [`conformidad_dbi()`](https://sebollin.github.io/lupa/reference/conformidad_dbi.md)
  (antes 0 de 2 en R, y la regla no se medía en el motor). Un dominio
  numérico sobre una columna lógica cuenta sus `TRUE`:
  `c(TRUE, FALSE, NA, TRUE)` con `valores = 1L` da 2 de 3 (antes 0 de
  3). Un lógico o un número con clase (`I(TRUE)`, `haven_labelled`,
  `units`), el texto, los factores, las fechas y `difftime` no se
  igualan: `"1"` no es `TRUE`. En el motor esas reglas se miden sobre
  las columnas que el controlador lee como entero o doble; un `BIGINT`
  que se lee como `integer64` sigue `no_medible` en el motor en
  PostgreSQL, MariaDB y SQL Server (se mide en memoria y por bloques).
  El sello de las reglas con un conjunto lógico, o numérico con un `0` o
  un `1`, lleva la versión de la regla: por una vez, las mediciones
  anteriores de esas reglas no se comparan con las nuevas (se publica
  que cambió la definición), también cuando su cifra no cambió.

- [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md):
  una columna que el controlador no lee con fidelidad tampoco se lee por
  bloques: un `BIT` de MySQL leído con RMySQL llega como `0` aunque el
  bit esté encendido, y una regla sobre sus valores queda `no_medible`
  también con `estrategia_no_sql = "bloques"`.
  [`medir()`](https://sebollin.github.io/lupa/reference/medir.md) sobre
  una tabla leída así mide esos `0`.

- `medir(..., detalle = "resumen")` devuelve una `medicion_resumen`: una
  fila por métrica y objeto, con numerador, denominador, no evaluados y
  su motivo, sin una fila por celda. Con 1.000.000 de filas y 20
  columnas, la medición completa tarda unos 150 s y ocupa 5,5 GB; el
  resumen, unos 16 s y 30 KB. El tablero, el índice y la cobertura del
  marco dan con el resumen lo mismo que con la medición completa;
  [`evaluar()`](https://sebollin.github.io/lupa/reference/evaluar.md),
  [`agregar()`](https://sebollin.github.io/lupa/reference/agregar.md),
  [`historico_calidad()`](https://sebollin.github.io/lupa/reference/historico_calidad.md)
  y
  [`reportar()`](https://sebollin.github.io/lupa/reference/reportar.md)
  lo rechazan con un mensaje que dice qué hacer.

- [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  y
  [`plan_medicion_dbi()`](https://sebollin.github.io/lupa/reference/plan_medicion_dbi.md)
  miden un modelo de calidad dentro de la base, con el mismo resumen:
  completitud, dominios, rangos, oportunidad, reglas de fila, claves
  repetidas e integridad referencial, varias por consulta. El motor
  calcula lo que R calcularía con el dato tal como R lo lee (los
  decimales y los enteros grandes se comparan en doble, como los lee R);
  lo que no puede reproducir queda `no_medible` con su motivo, nunca con
  otra cifra, o, con `estrategia_no_sql = "bloques"`, se mide en R
  leyendo por bloques sólo esas columnas. La traducción está verificada
  regla por regla en los seis motores (SQLite, DuckDB, PostgreSQL,
  MySQL, MariaDB y SQL Server), con la guarda que cada una necesita: el
  huso de la sesión, intercalaciones binarias o deterministas, espacios
  finales, la lógica de tres valores, cómo lee el controlador los
  enteros grandes y sin signo; los tipos que el controlador lee con
  fidelidad (`REAL`, `timestamptz` con cualquier huso, `DATETIMEOFFSET`,
  `BIT`, `TINYINT(1)`) se miden en el motor como los ve R. Los rangos de
  texto no se traducen: su orden depende del locale en R y de la
  intercalación en el motor.

- `ReglaIntegridadIntraEntidad()` acepta una fórmula de fila
  (`regla = ~ is.na(inicio) | is.na(fin) | inicio <= fin`), que se
  interpreta como un árbol cerrado de columnas, literales y operadores,
  sin ejecutar código ni buscar nombres en el entorno.

- El `ratio` de
  [`agregar()`](https://sebollin.github.io/lupa/reference/agregar.md) y
  del tablero se calcula como numerador sobre denominador, para que el
  resumen y la medición completa coincidan exactamente.

- Cada medición lleva un sello de definición,
  `attr(, "sello_metricas")`: por métrica, la versión de lupa, una
  huella de su definición (especificación, parámetros, regla,
  referencial, aplicabilidad y orden del texto) y cuánto certifica esa
  huella (`certificacion`): `completa` cuando todo lo que entra es dato,
  `parcial` en cuanto entra una función del usuario o de otro paquete, o
  un valor que la huella ve a medias, y `no_certificable` cuando lee de
  forma dinámica. Sellar nunca ejecuta código del usuario ni hace fallar
  una medición. El sello guarda además el entorno que puede cambiar lo
  medido (`scipen`, `OutDec`, el locale, la zona horaria y la versión de
  R). [`rbind()`](https://rdrr.io/r/base/cbind.html),
  [`historico_calidad()`](https://sebollin.github.io/lupa/reference/historico_calidad.md),
  [`acumular_historico()`](https://sebollin.github.io/lupa/reference/historico_calidad.md)
  y
  [`comparar_evaluaciones()`](https://sebollin.github.io/lupa/reference/comparar_evaluaciones.md)
  avisan cuando una métrica cambió de definición entre dos corridas, e
  informan (con un mensaje, no una advertencia) cuando la definición es
  la misma y el entorno otro, y
  [`detectar_deriva_calidad()`](https://sebollin.github.io/lupa/reference/detectar_deriva_calidad.md)
  publica `no_comparable` si el cambio de definición no está declarado
  en la configuración. Una corrida guardada sin sello se compara como
  antes y se dice.

- `orden_texto = c("idioma", "bytes")` en
  [`medir()`](https://sebollin.github.io/lupa/reference/medir.md),
  [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  y
  [`plan_medicion_dbi()`](https://sebollin.github.io/lupa/reference/plan_medicion_dbi.md):
  con `"bytes"`, un rango o una comparación de orden sobre texto no
  depende del locale de la sesión (orden por punto de código: `Z` antes
  que `a`, `ñ` después de `z`), y el motor la traduce con una
  intercalación binaria (SQLite y DuckDB verificados contra la memoria;
  los demás motores quedan escritos y sin medir). `aplicable` y la
  aplicabilidad se evalúan con R tal como están escritas. Con
  `"idioma"`, por omisión, nada cambia.

- `conformidad_dbi(conexion, modelo)` comprueba en el servidor del
  usuario que el motor cuenta igual que R: corre, sólo con `SELECT`
  sobre valores límite inventados con el tipo y la intercalación de las
  columnas reales (leídos del catálogo), cada regla del modelo que
  [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  traduce, y dice regla por regla si conforma, se abstiene, no conforma
  o no se pudo evaluar. `medir_dbi(..., conformidad = )` recibe ese
  resultado: lo que no conformó queda no medible en el motor, o se mide
  por bloques en R con `estrategia_no_sql = "bloques"`; una batería de
  otra conexión, otro modelo u otra configuración se rechaza con aviso.
  Corre en SQLite, DuckDB, PostgreSQL (también 9.3), MySQL, MariaDB y
  SQL Server: cada valor inventado se escribe con `CAST` al tipo de la
  columna real y con su intercalación, y una columna que la tabla no
  tiene es la que el servidor crearía, con la intercalación de la base;
  un tipo al que el motor no convierte un literal (`YEAR` en MariaDB)
  queda `no_evaluada` con el motivo. En MySQL y MariaDB encuentra que
  [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  cuenta `TRUE` sobre una columna `BOOLEAN` distinto que R, y con la
  batería esa regla deja de contarse en el motor.

- `plan_medicion_dbi(..., compilar = TRUE)`, como
  [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md),
  compila las consultas del plan sin ejecutarlas.

- [`referencial()`](https://sebollin.github.io/lupa/reference/referencial.md)
  acepta una tabla del motor, con un
  [`DBI::Id()`](https://dbi.r-dbi.org/reference/Id.html) o su nombre, y
  no la copia a R.
  [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  mide `CorrectitudSemFuerte`, `CorrectitudSemDebil` y `RatioCobertura`
  contra ella en SQLite y DuckDB, contando lo mismo que
  [`medir()`](https://sebollin.github.io/lupa/reference/medir.md) con
  las tablas leídas; lo que el motor no escribe igual se declara, y con
  `estrategia_no_sql = "bloques"` se compara en R sobre los valores
  distintos (también para un referencial en R, que antes quedaba
  `no_medible`). El sello de esas métricas incluye la ubicación de la
  base, así que medir el mismo modelo en otra base avisa que cambió la
  definición.
  [`conformidad_dbi()`](https://sebollin.github.io/lupa/reference/conformidad_dbi.md)
  comprueba en el servidor el pliegue que usa.

- El resumen de
  [`medir()`](https://sebollin.github.io/lupa/reference/medir.md) y de
  [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  dice si las cuentas de cada cifra cierran: `estado_cuentas` es
  `no_cierran` cuando la métrica dio más medidas que su universo, cuando
  lo no evaluado no es lo que la métrica declara no evaluar (los vacíos,
  para una de validez) o cuando dos lecturas de la misma tabla en una
  corrida vieron otra tabla; `parcial` cuando la cifra se calculó sobre
  una parte declarada (un vocabulario truncado por `max_valores`);
  `sin_cuentas` cuando no hay cuentas de su universo. El resumen publica
  además `n_sin_valor`, `n_filas_leidas` y, en la referencial, la tabla
  referida y sus filas; `attr(resumen, "lecturas")` lista cada lectura
  de cada tabla, con la tabla que resuelve el motor: en SQLite y DuckDB,
  con su orden de búsqueda, los nombres del catálogo y, si la base es un
  archivo, el archivo y no el alias con que se adjuntó; un referencial
  en R se identifica por su nombre y la huella de sus datos. Dos nombres
  de la misma tabla son una tabla. Donde el motor no ofrece un contador
  de modificaciones que lupa lea, el control de lecturas dice que es
  limitado: ve una fila agregada o quitada entre lecturas, no un
  `UPDATE` que no cambia el número de filas; si la tabla de una lectura
  no se puede resolver, o la lectura viene de una versión de desarrollo
  anterior, el control es `desconocido`. Una parte medida en memoria y
  otra en el motor sobre la misma entidad se comparan por sus filas. Un
  resumen al que le faltan columnas se imprime igual;
  [`tablero_calidad()`](https://sebollin.github.io/lupa/reference/tablero_calidad.md),
  [`indice_calidad()`](https://sebollin.github.io/lupa/reference/indice_calidad.md),
  [`semaforo_calidad()`](https://sebollin.github.io/lupa/reference/semaforo_calidad.md)
  y [`rbind()`](https://rdrr.io/r/base/cbind.html) lo rechazan con
  `lupa_resumen_incompleto`, nombrando lo que falta.

- Nueva
  [`semaforo_calidad()`](https://sebollin.github.io/lupa/reference/semaforo_calidad.md):
  clasifica cada celda en niveles con cortes que declara quien mide, por
  dimensión o por métrica. Sólo pinta cifras cuyas cuentas cierran; una
  métrica de validez evalúa su propio universo —los valores presentes— y
  tiene color aunque la columna tenga vacíos. No combina dimensiones ni
  trae cortes de fábrica; las métricas no acotadas quedan fuera con su
  motivo, y la columna `control_lecturas` dice qué celdas con color se
  leyeron en varias consultas sin contador del motor.

- `rbind(motor = a, memoria = b, prioridad = c("motor", "memoria"))`
  junta partes de una misma corrida —mismo `id_medicion` y misma `fecha`
  declarada— resolviendo la misma celda por la parte de mayor prioridad
  (columna `fuente`) y conservando lo descartado. Sólo junta lo
  comparable: el sello de cada parte con la misma huella para cada
  métrica compartida, y la misma instantánea de cada tabla leída por más
  de una parte. Si no se puede probar, no se junta y se dice por qué.

### Comparar entregas

- [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  ya no afirma lo que decide una política que cambió entre los dos
  perfiles. Con los mismos datos, `normalizar = FALSE` publicaba
  `casi_duplicados_vocabulario` como `resuelto / ok` debajo de una fila
  `configuracion_normalizacion` que decía que eso no era una mejora;
  `distinguir_mayusculas = FALSE`, el `patron_raro` de unas mayúsculas;
  y declarar un centinela, un dominio, una cadena de ausencia, una
  columna opcional o una regla de aplicabilidad hacía aparecer,
  resolverse o agravarse hallazgos sin que cambiara un dato. Ahora, si
  la fila de configuración de una política se publica, un hallazgo que
  esa política decide en una columna que alcanza y que está en un solo
  perfil, o cuya severidad o cuenta cambió, sale `no_comparable` con sus
  dos valores —`sospechoso` si era del perfil anterior, con su severidad
  si es del nuevo— y la descripción nombra la fila. Cada política frena
  sólo lo que puede tocar: `distinguir_mayusculas` y `expandir`, el
  patrón raro y el texto truncado; `normalizar`, el vocabulario y los
  duplicados aproximados donde cambió la normalización; `dominios`, los
  hallazgos de dominio donde cambió la regla declarada; el umbral de los
  duplicados aproximados, sus pares, y su largo máximo sólo si algún
  valor lo supera; las columnas opcionales, lo que se cuenta sobre las
  filas de la columna —faltantes, constancia, faltantes disfrazados— y
  la ausencia conjunta, no los atípicos ni el vocabulario; la
  aplicabilidad, todo lo de las columnas donde la regla cambió; y los
  centinelas numéricos, las cadenas de ausencia y las fechas centinela,
  todo lo de las columnas donde puede estar uno de los valores que las
  dos listas tratan distinto. Ese valor se busca entero y con el pliegue
  de la detección: declarar `cadenas_ausencia = "nana"` ya no frena una
  columna con `banana`, ni `"baja"` una que tiene `N/D` y no `baja`, ni
  un centinela `-500` una columna entre 10 y 20, ni un `-9` que sólo
  está donde la columna no aplica, ni una fecha anterior a la más vieja
  de la columna. Lo que el perfil no dice —un vocabulario que no guardó,
  un número dentro del rango— cuenta como presente. Un hallazgo de la
  tabla, como las filas repetidas, y lo que se arregla en otra columna
  se siguen afirmando, y la muestra no frena el patrón raro: eso lo
  decide la regla de lo que una muestra no puede probar. Lo que se
  enciende o se declara sigue saliendo `aparecido` con su causa, y lo
  que se apaga, `no_evaluado`.

- [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  declara cambios de política que no veía: la normalización de una
  columna (`normalizar = list(ciudad = FALSE)`), la regla de una columna
  que cambia de nombre (`list(ciudad = FALSE)` contra
  `list(Ciudad = FALSE)`, o un dominio declarado en otra columna) y otra
  regla de aplicabilidad en una columna que ya la tenía. Publicaban
  hallazgos `resuelto` o `aparecido` sobre los mismos datos sin fila de
  configuración. La misma regla de aplicabilidad escrita de otro modo
  trivial (`~ g == "a"` y `~ "a" == g`, paréntesis, el orden de `&`) es
  la misma y no frena nada; otra regla en las mismas columnas sale
  `no_comparable` con severidad `error`, y una regla que lee un valor de
  su entorno (`~ g <= k`) es otra si ese valor cambió, aunque el texto
  sea el mismo. Una columna cuyo nombre no es UTF-8 válido con una regla
  de aplicabilidad ya no hace fallar la comparación. Y una política que
  uno de los dos perfiles no registra —un perfil de una versión que no
  guardaba ese campo— sale `no_comparable` en su fila, con
  `no_registrado` del lado que no lo tiene, en vez de compararse como si
  fuera la misma; ya lo hacían los dominios.

- [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  y
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  registran `meta$dominios` aunque ninguna columna tenga un dominio. Sin
  nada que inferir lo omitían, y
  [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  no distinguía ese perfil de uno de una versión que no infería
  dominios: una fecha de DuckDB contra la misma guardada como número en
  SQLite, con la misma configuración, dejaba de afirmar la fecha
  centinela que se resolvió.

- [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  entre un objeto de
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  y un perfil en memoria que muestreó aplica la regla de lo que una
  muestra no puede probar, que hasta ahora sólo corría entre dos
  perfiles en memoria. Una tabla de DuckDB leída entera contra la misma
  en memoria con `muestra = 100` publicaba
  `tipo_inferido texto -> doble / error`, el rango y el alcance del
  resumen como cambios y dos hallazgos `aparecido` que salían de la
  muestra en memoria, sin la fila `muestra`. El objeto de la base entra
  con su perfil de muestra, que leyó `meta$muestra_efectiva` de las
  `filas_totales_fuente` de su tabla: lo que la muestra en memoria no
  prueba sale `no_comparable`, con la fila `muestra`. Entre dos objetos
  de una base no cambia nada.

- [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  compara las fechas declaradas en `centinelas_fecha` por su valor y no
  por su texto, con la misma lectura que usa la regla de los centinelas:
  `2002-1-1` y `2002-01-01` ya no publican una fila
  `configuracion_centinelas_fecha / modificado`. Otra fecha, una
  agregada o una quitada se siguen publicando; un texto que la regla no
  lee no se iguala a otro. Esa lectura toma la fecha y no mira la hora
  (`2002-01-01 12:00:00` es `2002-01-01`), así que dos centinelas con la
  misma fecha y otra hora son el mismo para el paquete y para la
  comparación.

- [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md),
  con dos perfiles en memoria de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
  ya no afirma lo que una muestra no puede probar. Cuando una lectura no
  cubre su tabla (`meta$muestra_efectiva` menor que
  `meta$filas_totales`), un valor que esa muestra no leyó no es un valor
  que se fue ni uno que llegó. Lo que no se afirma tampoco se quita:
  sale `no_comparable` con sus dos valores, el motivo en la descripción
  y de qué filas salió cada lado (`universo_anterior`,
  `universo_actual`). Dos lecturas que cubren su tabla comparan como
  antes.

  - **Un hallazgo que está en un solo perfil.** Sale `resuelto` o
    `aparecido` sólo si la otra lectura cubrió las filas sobre las que
    se calcula su diagnóstico: leyó su tabla entera, o el diagnóstico se
    calcula sobre la columna entera aunque el perfil muestree (la
    mayoría: faltantes, atípicos, duplicados, vocabulario). Los que leen
    la muestra —el dominio, los patrones, los formatos de fecha, el tipo
    inferido— y los que no se midieron salen `no_comparable`: el del
    perfil nuevo conserva su severidad, y el del anterior queda
    `sospechoso`. Vale con cualquier cantidad de filas leídas: una tabla
    que crece con la misma `muestra` ya no publica `resuelto` un valor
    fuera de dominio que sigue ahí.
  - **Un patrón que está en un solo perfil.** Sale `aparecido` sólo si
    la lectura anterior cubría su tabla, y `desaparecido` sólo si la
    cubre la nueva. También con la misma cantidad de filas leídas: dos
    muestras del mismo tamaño no son las mismas filas cuando la tabla
    cambió. La fila que no se afirma conserva su severidad: un formato
    que desaparece de toda la columna sigue siendo un `error`.
  - **Lo que el perfil decide sobre la muestra.** En una columna cuyo
    tipo se infiere de sus valores —texto o factor, también con otra
    clase encima, como `glue`—, el tipo inferido y los formatos de fecha
    detectados, cada uno con su estado (`candidato` o `confirmado`),
    salen de la muestra y condicionan qué diagnósticos corren y cómo se
    leen las fechas. Si no son los mismos en los dos perfiles, lo que
    condicionan no se afirma aunque se calcule sobre la columna entera,
    ni aunque la otra lectura cubra su tabla —un hallazgo que nace de lo
    que decidió una muestra puede no estar en su tabla entera—: los
    hallazgos de esa columna —los que están en un solo perfil, y el
    cambio de severidad o de cuenta de los que están en los dos—, su
    rango, el alcance del resumen, la deriva, la proporción de faltantes
    y el propio cambio de tipo. Una columna de texto con el 80 % de
    números ya no publica `resuelto` unos atípicos que siguen ahí, ni
    una de fechas el centinela `0000-00-00`, las fechas imposibles de un
    formato que la otra muestra no vio o un rango que sólo cambió porque
    una muestra confirmó el formato y la otra no. Los hallazgos que se
    midieron iguales con cualquiera de esas decisiones —espacios,
    caracteres invisibles, codificación, mayúsculas, columnas
    duplicadas— se comparan como siempre.
  - **Otra cantidad de filas leídas.** Si las dos lecturas no leyeron la
    misma cantidad y alguna es una muestra (otra `muestra`, otro
    `max_celdas_muestra`, otra cantidad de columnas, una tabla que cruzó
    el tope), la salida agrega la fila `muestra / no_comparable`, con
    las filas leídas y el total de cada tabla.

- [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  compara por separado dos hallazgos del mismo tipo que cuentan filas en
  una columna (un `valor_fuera_dominio` por filas y otro de columna, o
  dos centinelas de fecha), cada uno con su par de la otra entrega, y
  publica `conteo_hallazgo` cuando empeora o mejora; antes, con dos
  hallazgos del mismo tipo en una columna, no publicaba ninguna cuenta.
  Solo los separa cuando el emparejamiento no tiene duda en las dos
  entregas —la misma lectura, de filas o de columna, el mismo límite o
  los mismos centinelas, una columna sin nombre repetido y la misma
  configuración de ausencia, con las declaraciones comparadas sin
  importar el orden—; si no, el grupo se compara como antes.

- [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  mide la deriva de la distribución entre dos entregas, en filas que se
  filtran por `aspecto`: `deriva_media` (diferencia de medias
  estandarizada, con los cortes 0,2 y 0,8 de Cohen; una columna
  constante que pasa a otra constante se publica sin medida),
  `deriva_dispersion` (razón de desvíos, 1,5 y 2) y `deriva_categorias`
  (índice de estabilidad poblacional sobre los valores presentes en las
  dos entregas, 0,1 y 0,25). Cada fila exige además que la diferencia
  supere el ruido de muestreo (nivel 0,001), y la comparación se
  abstiene, columna por columna, cuando no puede decidir que las cifras
  miden lo mismo: unidad, política de centinelas, aplicabilidad o
  columnas opcionales distintas, campos que un perfil de otra versión no
  trae o un lado que es muestra. Cuando la grilla de los valores (el
  paso del redondeo, estimado por los decimales de los extremos y de la
  moda) cambia entre las entregas, la media y la dispersión se comparan
  descontando lo que el redondeo puede explicar, y la fila lo dice; con
  20 a 49 valores por lado, la dispersión usa el error típico de
  Bonett (2006) y se abstiene si un lado tiene una cola (un centinela
  que no se reconoció); y una categoría que crece en una tabla chica se
  prueba contra el resto con la exacta de Fisher. Antes una media
  corrida 25 con desvío 15 salía sólo como cambio de rango, y un reparto
  50/50 que pasaba a 80/20 no salía.

- [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  publica `conteo_hallazgo` cuando un hallazgo sigue con la misma
  severidad pero afecta a una proporción de filas materialmente distinta
  (al menos `umbral_cambio` y por encima del ruido). Quedan fuera los
  hallazgos que dependen de la fecha de la corrida, de cómo están
  escritos los valores o del tamaño de la tabla (duplicados,
  concentración).

- [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  acepta objetos de
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md).
  Antes había que pasar `$perfil_muestra`, y lo que la muestra no leía
  no se comparaba: un aumento de faltantes en filas fuera de la muestra
  no aparecía, y dos muestras de las mismas filas podían dar una deriva
  de faltantes. Ahora, cuando la muestra de un lado no cubre la tabla,
  el rango de las columnas numéricas y la cardinalidad salen del resumen
  SQL de tabla entera, y los faltantes suman los `NULL` que cuenta el
  motor y los disfrazados estimados sobre la muestra. Lo que no se puede
  comparar se declara en una fila `no_comparable` por aspecto, con su
  motivo: una cifra que un lado no calculó sobre la tabla entera, el
  rango o la cardinalidad entre tipos distintos, la cardinalidad de un
  texto con otro cotejamiento (que
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  lee en SQLite y DuckDB), las filas sin el total de la fuente. Ninguna
  fila se rotula como de tabla entera si su cifra sale de la muestra, y
  `tipo_inferido` no se compara entre muestras. Un objeto de
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  sin muestra se rechaza nombrando `bloque_muestra`.

- **Cambio de esquema:** toda deriva trae dos columnas nuevas,
  `universo_anterior` y `universo_actual`, que dicen si la cifra de cada
  lado describe la tabla entera (`"tabla_completa"`), sólo las filas
  leídas (`"muestra"`) o la combinación de las dos (`"mixto"`); son `NA`
  en las filas de configuración.
  [`rbind()`](https://rdrr.io/r/base/cbind.html) une una deriva guardada
  antes con ellas en `NA`.

- [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  compara el vocabulario de las columnas categóricas: una entrega que
  cambiaba todos sus valores por otros de la misma forma (`A` y `B` por
  `X` e `Y`) salía sin ninguna fila.
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  guarda en `general$vocabulario` los valores y su frecuencia en las
  columnas de texto o `factor` de hasta 20 valores distintos (no las
  protegidas ni las de valores todos distintos), y la fila `vocabulario`
  se gradúa por la proporción de filas de la entrega (con sus faltantes)
  que llevan valores que la otra no tenía. Un valor que está en una sola
  entrega no gradúa la fila si sus apariciones pueden haber caído todas
  de un lado por azar, y se nombra en la evidencia; un vocabulario que
  cambió sólo en espacios del borde o en mayúsculas y minúsculas (lo que
  deja `recortar_espacios`) sale `ok` y lo dice; un faltante disfrazado
  (`"NA"` escrito, un centinela) no cuenta como valor, porque ya se
  informa en los faltantes. Las columnas con valores de más de 64
  caracteres no guardan vocabulario. Contra un perfil anterior, sin ese
  campo, se declara no comparable.

- [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  reconoce las marcas que agrega
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  (`.fila_duplicada`, `.grupo_duplicado`, `.ausente_<columna>`,
  `.outlier_<columna>`): comparar antes y después de limpiar ya no las
  publica como columnas nuevas con severidad `error`, y
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  ya no informa como `posible_ausencia_estructural` la ausencia de una
  columna explicada por su propia marca, ni la de la marca misma
  (`.grupo_duplicado` está vacía por diseño en las filas sin duplicado).
  Las reconoce por el atributo `marcas_limpieza` que deja
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  (y que
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  guarda en `general$marcas_limpieza`), no por el nombre: una columna
  del usuario llamada `.fila_duplicada` sigue siendo del usuario. El
  atributo se pierde si la tabla pasa por un CSV o por un
  [`merge()`](https://rdrr.io/r/base/merge.html), y entonces las marcas
  vuelven a contarse como columnas.

- Con `proteger_datos_personales = TRUE`, el vocabulario de una columna
  que no es personal no guarda un valor protegido de seis caracteres o
  más copiado de una columna personal; los más cortos, como un centinela
  compartido, se publican como hasta ahora.

- [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  acepta objetos de
  [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md)
  y compara su perfil.

- Dos perfiles que buscaron sus patrones en toda la tabla ya no se
  declaran `configuracion_patrones / no_comparable` porque declaren otra
  `muestra`: con los valores por omisión (`1e5` en
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
  `Inf` en
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md))
  una base contra un archivo nunca comparaba patrones.

- `configuracion_patrones` compara también `max_celdas_muestra`,
  `max_bytes_muestra` y la regla con que se eligieron las filas. Un
  hallazgo que aparecía o desaparecía porque se cambió un tope salía
  `nuevo` o `resuelto` sin una fila de configuración que lo explicara. Y
  cuando los dos lados muestrean con otra regla (un perfil guardado por
  la 0.1.2, que muestreaba por posición, contra uno nuevo; una columna
  agregada o quitada sin `clave`; otra `clave`), las dos muestras son
  casi otras filas, y la deriva publicaba como patrones aparecidos y
  desaparecidos lo que era otro sorteo: ahora la fila lo dice en la
  evidencia. Lo que no cambió las filas no cuenta: la regla y los topes
  de un lado que se leyó entero y, cuando lo declarado difiere, lo que
  no decidió cuántas filas entraron (un tope que no llegó a recortar
  porque mandaba `muestra` u otro tope, una `muestra` que no recortó
  porque mandaba un tope, o dos topes de celdas que dejan las mismas
  filas). La fila compara lo declarado y no cuántas filas entraron: una
  tabla que pasa de `muestra` filas a una más, o que el mismo tope
  recorta distinto en otra entrega, sigue comparando sus patrones.

- [`comparar_equivalencia()`](https://sebollin.github.io/lupa/reference/comparar_equivalencia.md)
  aplica la misma regla a las cifras de
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md):
  una cifra sin valor, medida sobre otras filas o de otro modo que la
  del otro lado sale `no_comparable` con el motivo. La misma tabla en
  `tabla_completa` y en `muestra_motor` publicaba `n_validos` 3000
  contra 400 como `materialmente_distinto`, y dos muestras
  independientes de la misma tabla se comparaban como si fueran las
  mismas filas.

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  guarda la `fecha` declarada en `resumen_tabla$meta`, también con
  `bloque_muestra = "solo_agregados"`, donde antes se validaba y se
  descartaba, y el tipo que declara el motor para cada columna
  (`resumen_tabla$meta$tipos_motor`).

### Limpieza

- La reparación de texto ya no da por `reparado` lo que sólo existe en
  la lectura que arma la propia reparación: una vocal acentuada, un
  espacio duro y una ligadura OE ya no se convierten en un ideograma o
  en los puntos suspensivos mongoles, sino que quedan como propuesta
  (`reparado_parcialmente`). Una segunda pasada sostiene `reparado` si
  lo que lee es mojibake que el detector reconoce o si arma texto que
  escriben las tablas web, como una palabra rota dos veces o una tilde
  suelta, o marcas de combinación (un signo árabe o hebreo) sin consumir
  un espacio duro ni un guion blando. Un control C1 que continúa una
  secuencia UTF-8 válida deja dos lecturas sólo si la celda trae otra
  prueba de que el control es un dato; sin esa prueba, la lectura que lo
  consume es la única, así que `Ångström`, `ąžuolas`, `хорошо`, `محمد` o
  `Café™` rotos una vez con latin-1 o Windows-1252 se siguen reparando.
  Tampoco se da por reparada una celda con MacRoman, cp437 o KOI8-R como
  tabla del paso cuando una unidad de dos bytes que el detector no acusa
  sola empieza con un separador o una puntuación, ni cuando un símbolo
  común desaparece de la salida y la escritura que se pierde está en la
  parte legítima de la celda, fuera del mojibake; una palabra rota dos
  veces en MacRoman y la K y la O mayúsculas cirílicas de KOI8-R se
  siguen reparando. Una celda que se repara por partes no queda como
  propuesta sólo porque una parte no terminó por el camino que
  decodifica lo acusado: esa parte se juzga entera, así que el árabe, el
  georgiano o el vietnamita rotos con MacRoman y con otra tabla se
  reparan. La celda sigue como propuesta si esa lectura no es de una
  sola escritura, si consume un espacio duro o un guion blando que el
  otro camino dejaba, o si otra parte de la celda consumió un control C1
  o todavía se lee con alguna tabla. Un control C1 que cierra una
  secuencia lo decide la regla del C1 aunque el tramo traiga un espacio
  duro en otra letra de la misma escritura (una palabra hebrea con
  puntos o un agudo combinante rotos dos veces). El registro de
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  avisa, en la justificación de la acción, cuántas celdas reparadas
  todavía tienen un tramo que se lee como roto al menos dos veces —una
  tabla de las que usa la reparación, también KOI8-R, cp437 o MacRoman,
  o una de cp866, cp850, Windows-1256, ISO-8859-5 e ISO-8859-7, lo lee
  tal como está escrito, sin tomar un espacio duro escrito en la salida
  como parte de un carácter roto, y lo que lee se vuelve a leer sin
  armar un control C1—, como una palabra rota dos veces con KOI8-R
  pegada a una palabra hebrea que sí se reparó. El aviso no cambia el
  estado: un diagrama con cuadros o una etiqueta cirílica con espacio
  duro se leen igual, y la prosa rusa con espacio duro después de las
  palabras de una letra no se avisa. Cuenta las celdas que la acción
  cambió, ya restringida a su aplicabilidad, una vez por valor distinto,
  y un valor que no es UTF-8 en otra fila no la hace fallar. Puede caer
  sobre texto que no está roto: un diagrama con cuadros, caracteres de
  uso privado o una etiqueta con un signo suelto de otra escritura. No
  avisa lo roto una sola vez ni lo roto con otras tablas. Un tramo de
  cuatro bytes empezado con `F4` que arma un carácter del plano 16
  detrás del mojibake queda como propuesta. Ninguna de estas reglas sube
  una celda a `reparado`: sólo la bajan, así que lo que antes salía como
  propuesta sigue saliendo así. En los casos dudosos la celda no se
  aplica sola.

- [`planificar_limpieza()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  convierte en `convertir_ausencias_textuales` exactamente los textos
  que
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  decidió como faltantes disfrazados, también las fechas centinela
  escritas (`0000-00-00`, `00000000`). El perfil los publica en la traza
  del hallazgo (`marcadores_contados` y `centinelas_fecha_contados`) y
  el plan los lee de ahí, en lugar de volver a buscarlos en `datos`.
  Antes, en una columna de fechas con `0000-00-00` la acción quedaba sin
  esa fecha —o vacía, y fallaba al aplicar—; con `aplicabilidad`, un
  marcador de fuera del universo entraba en la lista o la volvía
  ambigua; y con datos distintos de los del perfil convertía otros
  textos. Las fechas centinela van en `parametros$fechas_centinela` y se
  comparan tal como se escribieron. Sobre una columna protegida como
  dato personal, la traza visible no muestra esos textos —un texto del
  catálogo puede ser el valor real de la columna— y la decisión viaja
  aparte, en el atributo `ausencias_decididas` de la traza, que no se
  imprime; el plan la ejecuta igual, también con `cadenas_ausencia`
  declaradas por columna. Con un perfil guardado por una versión
  anterior, o hecho con `incluir_valores = FALSE` en
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md),
  que no traen esas listas, la acción lo declara y queda para activar a
  mano.

- La reparación de texto ya no publica como `reparado` una celda cuyo
  texto bien escrito está pegado al mojibake por un espacio duro, un
  guion blando, un signo o un emoji. `cafÃ©`, un espacio duro y `PÅ` con
  otro espacio duro salían `café` y `PŠ`: el detector miraba todo lo no
  ASCII seguido como un solo tramo, y el mojibake de al lado alcanzaba
  para cambiar la `Å`. Ahora cada parte se mira sola, y la celda sale
  `reparado_parcialmente` con la reparación entera como propuesta. Lo
  mismo cuando una tabla como MacRoman decodificaba la celda entera por
  la letra de al lado (`cafÃ©`, un espacio duro y una `ñ` salían como
  una marca de combinación y una letra extendida), y cuando el contexto
  de un tramo entraba en el de al lado a través de un solo carácter. Con
  los mismos bytes, una `Š` rota de verdad también se declara: no se
  pierde su reparación, pero deja de aplicarse sola.

- Una celda que mezcla mojibake de dos tablas ya no sale `reparado` con
  una de ellas sin reparar: en `cafÃ© Ĺ`, un espacio duro y `KOLA` se
  reparaba `café` y la `Ĺ` quedaba como estaba, aunque en Windows-1250
  la `Ĺ` y el espacio duro son la `Š` de `ŠKOLA`. Las secuencias que
  quedan sin decodificar se leen con todas las tablas de la reparación
  por subcadenas (Windows-1250, 1251, 1253, 1254, 1257 e ISO-8859-2,
  además de latin-1 y Windows-1252), también la primera letra griega o
  báltica rota después de un espacio duro, que esa reparación dejaba
  como estaba. Y `normalizar_espacios_invisibles` y
  `eliminar_controles_invisibles` ya no separan esos bytes: antes
  volvían espacio común el espacio duro de la `Ĺ`, y la letra quedaba
  sin reparación posible. Una secuencia leída así cuenta salvo que lo
  que lee no pueda ser texto en ninguna versión de Unicode (un no
  carácter). Lo que lee puede ser una letra de otro alfabeto, una marca
  de combinación, un dígito, una moneda, un control o un carácter más
  nuevo que la versión de Unicode de PCRE, y con los mismos bytes el
  texto bien escrito y el roto leen lo mismo: el acento del vietnamita
  escrito descompuesto, roto en Windows-1251, es una `М` y una `Ѓ`, y
  una palabra cirílica seguida de un espacio duro y una raya (`Москва`)
  lee una marca samaritana. Las dos celdas se declaran, y el espacio
  duro de la segunda queda sin limpiar. Y la decisión ya no depende del
  largo de la celda: detrás de más de 256 caracteres no ASCII seguidos,
  la misma letra griega sin decodificar salía `reparado`, porque la
  corrida era demasiado larga para alinearla con la salida; ahora una
  corrida así se mira en la salida.

- Siguen sin poder decidirse dos casos, que se reparan como antes: una
  letra pegada al mojibake sin nada en el medio (`cafÃ©ÉŽ`), o cuyo
  separador forma con ella una secuencia (una `ß` y un espacio duro), y
  una segunda pasada que lee junto lo que la reparación por subcadenas
  ya reparó y el signo que le sigue (`Sí…` y un euro).

- La reparación de texto ya no publica como `reparado` una celda cuyos
  bytes tienen otra lectura que vale tanto como la reparada; la celda
  sale `reparado_parcialmente`, con la reparación como propuesta. Son
  tres casos. Otra tabla que lee la misma corrida y da otro texto: la
  `ą`, la `č` y la `ę` lituanas rotas en Windows-1257 se leían en
  Windows-1252, que se prueba antes, y la `č` salía `Ĩ`; un nombre
  hebreo roto en ISO-8859-2 junto a palabras latinas salía como dos
  puntos sin asignar. Una pasada más que la salida todavía admite:
  `Œuvre` y `Île` rotas dos veces quedaban, tras la primera pasada, con
  la `Å’` o la `ÃŽ` que el detector no acusa solas, y `¿italiano?`,
  `«café»` o `¡italiano!` rotos dos veces en Windows-1250, Windows-1253
  o ISO-8859-2 salían con `Âż` o `ÂŤ` en lugar del signo. Y un control
  C1 suelto junto al mojibake, que puede ser el signo de Windows-1252
  leído como latin-1 o un control que estaba en el dato: `x`, un U+0082
  y `Ã©` salía `x‚é`, y una corrida larga de mojibake con un C1 delante
  de una letra china rota salía con otra letra china. Una celda cuyo
  único arreglo son sus C1 (comillas o apóstrofos de Windows-1252 leídos
  como latin-1) sigue saliendo `reparado`. También se declara la celda
  con una letra de Windows-1250 seguida de un espacio común
  (`cafÃ© Ĺ KOLA`, la `Š` rota con el espacio duro vuelto común), y la
  que deja sin tocar una secuencia que el detector acusaba al entrar
  mientras repara otra, y aquella en la que la reparación arma un punto
  sin asignar que la celda no traía. Otra lectura cuenta salvo que
  traiga un no carácter, un control o un punto sin asignar. Un signo de
  la escritura común (la puntuación, los dígitos, las marcas que
  comparten todos los sistemas) cuenta siempre; una letra, o un signo
  que Unicode ata a ciertos sistemas en sus extensiones de escritura,
  cuenta si el resto de la celda tiene letras de ese sistema, o si la
  lectura propia tampoco las tiene. Una vocal acentuada, un espacio duro
  y una raya o unos puntos suspensivos entre palabras latinas no cuentan
  como una letra china o como los cuatro puntos mongoles rotos, y el
  mojibake común de una sola tabla se sigue reparando como antes. El
  sistema y las extensiones de escritura de cada carácter salen de la
  base de datos de Unicode 16.0.0, no de la versión de PCRE de la
  plataforma; `inst/COPYRIGHTS` lleva el aviso de su licencia, también
  para las tablas de
  [`normalizacion()`](https://sebollin.github.io/lupa/reference/normalizacion.md),
  que salen de los datos de Unicode 14.0.

- La reparación de texto ya no publica como `reparado` una celda en la
  que cambió texto que el detector no acusa. Una celda con mojibake
  (`cafÃ©`) puede tener al lado texto bien escrito que, leído como
  bytes, también es UTF-8 válido: `PÅ` y un espacio duro son los bytes
  de la `Š` de `MILOŠ`, y `GÅ PÅ SKI` salía `GŠPŠSKI`. Con los mismos
  bytes el texto solo no dice cuál de las dos lecturas vale. La celda se
  sigue reparando entera, pero sale `reparado` sólo si esa reparación no
  cambió nada que el detector no acuse, no dejó ninguna secuencia sin
  decodificar —tampoco cuando se repara por subcadenas— y el detector ya
  no acusa nada en la celda. Si no, sale `reparado_parcialmente`: el
  plan no la aplica sola y la reparación entera queda como propuesta,
  que se aplica con `aplicar_parciales = TRUE`. Vale para cualquier
  tabla y para secuencias de dos, tres y cuatro bytes. No se pierde
  ninguna reparación, pero una celda de mojibake con un tramo que el
  detector no acusa (una `Š` mayúscula, `Şanlıurfa`) deja de aplicarse
  sola: hay que mirar la propuesta, que puede acertar o cambiar una
  letra bien escrita. Una letra con un espacio duro o un signo detrás
  que daría una marca de combinación (`SNÖ` y un espacio duro) se sigue
  conservando.

- `clave_no_unica` tiene acción:
  [`planificar_limpieza()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  propone `marcar_claves_duplicadas`, que agrega `.clave_duplicada` y
  marca todas las filas que colisionan en la clave declarada, sin
  eliminar filas ni cambiar valores. La marca se calcula sobre los datos
  que entrega
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md),
  después de las demás acciones: dos claves que quedan iguales al
  recortar espacios salen marcadas, y una fila que quedó sola tras
  desduplicar, no.

- [`reportar()`](https://sebollin.github.io/lupa/reference/reportar.md)
  acepta el resultado de
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md),
  solo o con el perfil y el plan: qué acciones corrieron, cuáles
  fallaron y por qué, cuántas celdas cambió cada una y qué filas o
  columnas se retiraron, cada cifra por separado.
  [`summary()`](https://rdrr.io/r/base/summary.html) del resultado da
  esa tabla por acción y columna.
  [`print()`](https://rdrr.io/r/base/print.html) del resultado también
  separa las celdas cambiadas de las filas marcadas: antes, marcar
  cuatro filas duplicadas se imprimía como «4 cambios contados por las
  acciones»; ahora, «0 celdas cambiadas» y «4 filas marcadas».

- Las acciones de celda sobre una columna `factor` la devuelven
  `factor`, y no `character`: los niveles se limpian en su orden, los
  que se funden quedan en el lugar del primero, y se conservan los
  niveles sin uso y un nivel `NA` explícito. Un factor ordenado conserva
  su orden salvo que la limpieza funda dos niveles no contiguos;
  entonces queda sin orden y la justificación lo dice. Si todos sus
  valores pasan a faltantes, queda como texto.

- [`detectar_asociaciones()`](https://sebollin.github.io/lupa/reference/detectar_asociaciones.md),
  y por ella
  [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md),
  agrega al final `asociacion_con_signo`, el coeficiente con su
  dirección; las columnas que ya publicaba no cambian.

- Las marcas de
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  se reconocen por una huella.
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  agrega al atributo `marcas_limpieza` la columna `huella`: un md5 de
  cada marca tal como la devuelve (sus valores, su clase y su cantidad
  de filas) y, en `.ausente_<x>` y `.outlier_<x>`, también de `x`.
  Código que le haga [`rbind()`](https://rdrr.io/r/base/cbind.html) al
  atributo con un `data.frame` de dos columnas deja de funcionar.
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md):
  el `faltantes` de `.grupo_duplicado` sale `ok`, con la razón, cuando
  la marca es la que escribió
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  y sus grupos siguen siendo las filas duplicadas de hoy;
  [`planificar_limpieza()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  lo sigue listando en `hallazgos_sin_accion`. `general$marcas_limpieza`
  publica el `estado` de cada marca (`coincide`, `desactualizada`,
  `no_coincide`, `sin_huella`) y su `posicion`. Una marca que no
  coincide (filas agregadas, quitadas, ordenadas o editadas, la marca o
  su columna cambiadas, el atributo de otra tabla) se diagnostica como
  cualquier columna, y la descripción lo dice; una columna con el nombre
  de una marca en otra posición es dato.
  [`print()`](https://rdrr.io/r/base/print.html) nombra las marcas que
  ya no describen los datos. Lo limpiado con una versión anterior se
  diagnostica como antes.
  [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md):
  un hallazgo de una marca sale `ok` sólo si la marca es `coincide` en
  cada entrega donde está, y una marca común que cambia de estado tiene
  su fila (`aspecto = "columna"`, `cambio = "modificado"`). Un registro
  sin huella (el de una versión anterior, o la tabla
  `general$marcas_limpieza` de un perfil pegada a los datos) no permite
  confirmar la marca: sus hallazgos se comparan con la severidad que les
  dio
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  en cada entrega, como los de cualquier columna, y la descripción de la
  fila lo dice; que la marca aparezca o desaparezca sigue saliendo `ok`.
  [`planificar_limpieza()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  sigue sin proponer acciones sobre una columna con nombre de marca,
  pero si no la puede confirmar (registro sin huella, o sin registro —lo
  que vuelve de un CSV—) el motivo en `hallazgos_sin_accion` dice que no
  se pudo confirmar, en vez de explicarla como una marca del plan. Para
  tener un registro con huella hay que quitar las columnas de marca
  (`.fila_duplicada` y `.grupo_duplicado` van juntas) y volver a
  planificar y aplicar.

- [`planificar_limpieza()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  vuelve a ofrecer `winsorizar_outliers` en las columnas con
  `escala_mixta`, como en 0.1.2, sin recomendarla ni aplicarla por
  omisión: su justificación advierte que la columna puede mezclar
  escalas y que recortarla antes de reescalar cambiaría valores válidos.

### Documentación

- «Comparar entregas y seguir la calidad» explica el sello de definición
  y sus avisos; «Perfilar una base» muestra cómo compilar un plan antes
  de correrlo, y «Motores y escala», cómo comprobar con
  [`conformidad_dbi()`](https://sebollin.github.io/lupa/reference/conformidad_dbi.md)
  que el servidor cuenta igual que R. Las dos últimas también en inglés.
- La viñeta «Leer un perfil» muestra cómo decidir sobre los hallazgos y
  que la decisión valga en la entrega siguiente.
- El sitio publica «Cruzar dos bases», una guía para comparar una tabla
  de cada una de dos conexiones: perfilar cada lado en su motor con
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md),
  leer sólo las claves por bloques y medir la cobertura y la integridad
  referencial en R con
  [`detectar_relaciones()`](https://sebollin.github.io/lupa/reference/detectar_relaciones.md)
  y [`medir()`](https://sebollin.github.io/lupa/reference/medir.md) con
  `ReglaIntegridadInterEntidad`. También está en inglés, como «Crossing
  two databases».
- El artículo de colecciones muestra el informe de colección: el índice,
  la matriz por dimensión y lo no medido.

### Correcciones

- Las columnas BLOB (la clase `blob` de RSQLite, una lista de `raw` como
  la que entrega DuckDB, sin clase, con
  [`I()`](https://rdrr.io/r/base/AsIs.html) o con la clase `list`, o una
  `vctrs_list_of` de `raw`) se leen igual en todo el paquete. El `NULL`
  es un faltante, también en una columna toda `NULL`; todas esas formas
  son la misma columna para el perfil, las columnas duplicadas y las
  claves; y un BLOB sólo es igual a otro BLOB de los mismos bytes, nunca
  a un texto o a un número, aunque el texto escriba sus bytes.
  [`detectar_relaciones()`](https://sebollin.github.io/lupa/reference/detectar_relaciones.md),
  [`relaciones_coleccion()`](https://sebollin.github.io/lupa/reference/relaciones_coleccion.md),
  [`detectar_claves()`](https://sebollin.github.io/lupa/reference/detectar_claves.md),
  [`sugerir_clave()`](https://sebollin.github.io/lupa/reference/sugerir_clave.md),
  [`detectar_discordancias()`](https://sebollin.github.io/lupa/reference/detectar_discordancias.md),
  [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md),
  los dominios de
  [`medir()`](https://sebollin.github.io/lupa/reference/medir.md) y
  `AtributoDuplicado`/`EntidadDuplicada` cuentan lo que cuenta el motor.
  Antes, dos BLOB sin valores comunes daban una relación `m:m`,
  [`as.character()`](https://rdrr.io/r/base/character.html) igualaba
  todos los valores de la clase `blob` (cero discordancias entre
  columnas distintas, un dominio `"<raw>"` que declaraba conforme
  cualquier BLOB, dos filas repetidas de tres), y una lista de `raw`
  contaba su `NULL` como un valor.
  [`referencial()`](https://sebollin.github.io/lupa/reference/referencial.md)
  acepta columnas BLOB en la clave y en los valores, y los dominios de
  [`medir()`](https://sebollin.github.io/lupa/reference/medir.md)
  (`valores`, `valores_nulos`, `diccionario`) aceptan una lista BLOB; un
  vector `raw` sigue siendo un byte por posición. `Formato` y
  `DesactualizacionPorFormato` con `expresion_regular`,
  `EntidadContradictoria` y el rango de `ValoresPosiblesPorComprension`
  sobre un BLOB se declaran no medibles, con el motivo;
  `EntidadDuplicada` con atributos compara un BLOB por sus bytes. La
  moda de un BLOB no se publica (se publicaba cortada en el primer `00`)
  y el motivo queda en la cobertura; el resumen SQL de
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  publica la `frecuencia_moda` que cuenta el motor. DuckDB declara el
  tipo `blob` como SQLite, también en una tabla vacía.

- [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  en MySQL y MariaDB mide con un usuario que solo tiene `SELECT` sobre
  la tabla: el contador de modificaciones que el motor puede negar
  (`performance_schema` en MySQL, `INNODB_SYS_TABLESTATS` en MariaDB,
  `sys.dm_db_index_operational_stats` en SQL Server) se lee en una
  sentencia aparte, que el plan anuncia, y si el motor lo niega solo
  baja `control_lecturas`, con el motivo. Antes, con ese usuario, cuatro
  de cada cinco reglas quedaban `no_medible` en MySQL y MariaDB.

- [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  registra en PostgreSQL, MySQL, MariaDB y SQL Server la tabla de cada
  lectura (`attr(, "lecturas")$tabla`), como en SQLite y DuckDB, con su
  servidor, su base, su esquema y su nombre: dos rótulos de la misma
  tabla son una tabla, dos llamadas sobre la misma tabla unidas con
  [`rbind()`](https://rdrr.io/r/base/cbind.html) ya no cierran si la
  tabla cambió entre ellas, y el `control_lecturas` de
  [`semaforo_calidad()`](https://sebollin.github.io/lupa/reference/semaforo_calidad.md)
  deja de ser `desconocido` en esos motores. El servidor sale de lo que
  la conexión declara, sin consultas: dos conexiones al mismo servidor
  por rutas distintas (socket y TCP) se tratan como tablas distintas. Un
  `DBI::Id(catalog = )` en MySQL y MariaDB, o
  `DBI::Id(catalog = , schema = )` en SQL Server, se describe con su
  base: sus tipos son los de esa tabla (antes, los de la homónima de la
  base actual, y en SQL Server sin `rowversion` la medición abortaba).
  En MariaDB, una tabla temporal que tapa a una permanente queda sin
  identidad; MySQL no lista las temporales en su catálogo y la registra
  como la permanente (documentado). Si la consulta de catálogo falla, el
  motivo de `no_medible` dice el error del motor y no que la tabla no
  está.

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md):
  en SQLite, una columna que guarda valores de tipos distintos se lee de
  una sola forma, la misma en cualquier orden de filas, con cualquier
  historial de la conexión y por cualquier vía (`perfil_muestra`,
  `universo = "muestra_motor"`, `bloque_filas` y
  `medir_dbi(estrategia_no_sql = "bloques")`), tenga o no tipo
  declarado. RSQLite la tipaba por la primera fila que llegaba: un
  `'ND'` en una columna sin tipo, `INTEGER`, `NUMERIC` o `BOOLEAN`, o en
  una generada, se leía como `0`, un real como entero, y la cifra
  publicada cambiaba de una corrida a otra. La mezcla se mide en el
  motor con una sentencia por tabla: la afinidad del tipo declarado se
  decide por las reglas de SQLite (`ANY`, desconocida) y solo cuenta lo
  que ella no resuelve (números con texto, números con BLOB, texto con
  BLOB, o un entero que no entra en 32 bits junto a un real, que el
  controlador leía como `integer64` truncando el real, o un
  `-2147483648`, que R toma por faltante). La de solo números se lee
  como doble (con un entero de más de 2^53 sus magnitudes no se
  publican, y
  [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  declara `no_medible` sobre esa columna las reglas que comparan
  valores, porque el doble no representa el entero), la de números y
  texto como texto, con cada número escrito por R a partir de su valor,
  y la que guarda algún `BLOB` como BLOB, sin cortar bytes.
  `resumen_tabla$cobertura` declara cada columna y su forma de lectura,
  y `resumen_tabla$meta$lectura_tipo_mixto` la publica, con su
  `afinidad`. Las tablas de SQLite emiten una sentencia más (la
  medición): quien fija `max_consultas` justo debe sumarla.

- [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
  anuncia esa sentencia sin ejecutarla: el plan no lee filas (antes
  recorría la tabla cuando había columnas sin tipo) y la corrida
  concilia con él.

- [`relaciones_coleccion()`](https://sebollin.github.io/lupa/reference/relaciones_coleccion.md):
  en SQLite, una columna que guarda valores de tipos distintos, tenga o
  no tipo declarado, se compara con la misma lectura única que
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md):
  ningún texto se lee como `0` (un `'ND'` coincidía con el `0` de otra
  tabla según la primera fila que llegara) y un `BLOB` solo aparea con
  un `BLOB` de los mismos bytes. Se compara por valor, como entre
  columnas con tipo (`2.0` y `'2'` son el mismo valor), y
  `cobertura_pares` lo declara, porque en el motor un REAL y un TEXT de
  una columna sin afinidad no son iguales. Sus extremos no entran en la
  poda por `rangos_disjuntos`. Solo la columna de enteros y reales con
  un entero que un doble no representa queda en `cobertura_podas`, con
  motivo `tipo_mixto`.

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md):
  en MariaDB, la fecha cero (`0000-00-00`) de una columna `DATE` o
  `DATETIME` se cuenta como fecha centinela, como en MySQL y en
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
  en lugar de leerse como la fecha `-1-11-30`, publicarse como moda y
  callar los faltantes; `resumen_tabla$cobertura` dice qué columnas
  llegaron como texto por eso. Con `bloque_filas` y con
  `medir_dbi(estrategia_no_sql = "bloques")` la fuente por bloques queda
  `no_disponible`, con ese motivo.

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md):
  la guarda de numeración de los faltantes disfrazados usa los mismos
  umbrales que
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  (20 distintos y densidad 0,8). Antes, con una densidad entre 0,5 y
  0,8, el motor callaba centinelas repetidos que la memoria contaba: en
  `c(1:1000, 999, 999, 999, -999)` publicaba 1 faltante disfrazado donde
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  publica 5.

- [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  y
  [`plan_medicion_dbi()`](https://sebollin.github.io/lupa/reference/plan_medicion_dbi.md)
  rechazan una `aplicabilidad` sin nombres con el mismo error que
  [`medir()`](https://sebollin.github.io/lupa/reference/medir.md), antes
  de consultar; antes medían la tabla entera sin avisar. En las
  dependencias, un centinela redondo declarado (`100000`, `1e6`) sobre
  una columna `integer64` se enmascara como sobre un doble: antes se
  comparaba con su escritura `1e+05` y no se reconocía.

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md),
  [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
  y
  [`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md)
  validan al entrar, antes de la primera consulta y también con
  `bloque_muestra = "solo_agregados"`, la forma de
  `sentinelas_numericos`, `cadenas_ausencia`, `columnas_codigo` y
  `columnas_personales`, con la regla y el mensaje de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  y la clase `lupa_error_argumento_dbi`: antes
  `sentinelas_numericos = "a"` o `columnas_personales = 5` pagaban el
  resumen SQL entero para perder la muestra, y sin muestra pasaban en
  silencio.
  [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  mira la forma de `columnas_personales` antes de planificar. Un
  `columnas_codigo` que la tabla no tiene sale con esa clase al leer el
  esquema; en una colección con `proteger_datos_personales = TRUE`, el
  motivo de la tabla que no la tiene ya no tacha las palabras del
  mensaje y dice qué argumento falló.

- **Cambia lo que devuelven dos llamadas.** Un `max_celdas_muestra` que
  no deja una fila para las columnas que lee la muestra es un error de
  argumento (`lupa_error_argumento_dbi`) al leer el esquema, antes del
  resumen SQL, en
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  y en
  [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md),
  que antes devolvía el plan. Sobre una tabla vacía
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  daba un perfil, y con `bloque_filas` en DuckDB (sin lectura por
  bloques) `perfil_muestra = NULL` sin decir por qué: ahora las dos dan
  ese error. El mensaje dice el mínimo que admite la tabla, una celda
  por columna leída (también en
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)).
  Con `bloque_muestra = "solo_agregados"` el tope no se mira.

- Con una columna aislada de la muestra del motor y
  `politica_costo = "por_cardinalidad"`, el plan rehecho anunciaba la
  moda de esa columna —le tocaba la decisión de otra, por un reciclado
  que además dejaba dos avisos de R— y la conciliación salía
  `desfasado`: ahora cuenta las modas que corren y concilia.

- [`relaciones_coleccion()`](https://sebollin.github.io/lupa/reference/relaciones_coleccion.md)
  con una tabla cuyo nombre no se puede escribir en la consulta (bytes
  que no son UTF-8 válido y no declaran su codificación) mandaba al
  motor `SELECT ... FROM NA`, y si la base tenía una tabla llamada `NA`
  calculaba las relaciones sobre esa otra tabla. Ahora la lectura de esa
  tabla se declara fallida con el motivo y no se manda nada.

- [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
  anunciaba un máximo que la corrida podía pasar: con
  `metricas = "mediana"`, una columna entera ancha o con un infinito
  mandaba hasta tres sentencias más que `total_maximo`, y quien lo
  pasaba como `max_consultas` se quedaba sin presupuesto en esas
  columnas. Ahora el máximo incluye lo que los datos pueden activar y el
  mínimo descuenta lo que una tabla sin valores no manda; la cuenta
  esperada y las sentencias no cambian.

- [`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md)
  con `directorio_reanudacion` y `sentinelas_numericos` o
  `cadenas_ausencia` declarados por tabla no perfilaba ninguna tabla
  («nombra columnas inexistentes»): la lista por tabla le llegaba entera
  a cada una. Ahora cada tabla recibe lo suyo, con directorio y al
  reanudar.

- En DuckDB, MySQL, MariaDB y SQL Server, un centinela con fracción
  declarado sobre una columna de punto flotante de 4 bytes (`FLOAT`,
  `REAL`) no se reconocía: tres `-9.9` con `-9.9` declarado daban 0
  faltantes disfrazados y el mínimo seguía en -9,9. Se compara en el
  tipo de la columna.

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  contaba de más los faltantes disfrazados de una columna entera de 64
  bits con el centinela en el borde: con `2^53` declarado,
  `9007199254740993` contaba como centinela. La comparación es ahora
  entre enteros, también en MySQL y MariaDB.

- En PostgreSQL anterior a la 12, el resumen calcula una vez por fila la
  lectura exacta de cada columna doble, en lugar de una vez por mención,
  con centinelas declarados o sin ellos: sobre 200.000 filas por 20
  columnas la corrida con la política pasó de 2,4 a 0,5 veces el tiempo
  de la corrida sin ella, y sobre 50.000 filas por 20 columnas la
  corrida sin política pasó de 207 a 100 segundos en 9.3. Desde la 12 la
  consulta no cambia.

- El motivo del resumen de fechas de
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  para una columna `TIMESTAMP`, `DATETIME` o `DATE` de MySQL que el
  controlador entrega como texto nombra su tipo en el motor; antes decía
  que era texto en el motor.

- `ReglaIntegridadInterEntidad` cuenta un `NaN` de la clave foránea como
  vacío y no como huérfano, igual que
  [`is.na()`](https://rdrr.io/r/base/NA.html), `NoNulo` y los rangos.
  Cambia la cobertura publicada: en una columna de 10 filas con 2 `NA`,
  un `NaN` y 4 valores encontrados pasa de 4/8 a 4/7, en memoria y en
  [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md).

- [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  arma cada fila con una sola lectura: la consulta dedicada publicaba
  `n_no_evaluados = -1` cuando la tabla cambiaba entre ella y la
  consolidada; y partida una consulta tras un error, cada mitad conserva
  sus filas.

- [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md):
  un `NoNulo` con fechas en `valores_nulos` sobre una columna de SQLite
  que guarda las fechas como texto ya no se da por cumplido: la
  comparación contra el literal no veía ese texto y publicaba 1 donde
  [`medir()`](https://sebollin.github.io/lupa/reference/medir.md) daba
  0,85. Se declara, o se mide en R con `estrategia_no_sql = "bloques"`.

- `OportunidadEntPorFecha` y `OportunidadEntPorIntervalo` cuentan como
  vacías, y no como sin medida, las filas con la fecha de la vigencia
  vacía; `CorrectitudSemDebil` cuenta su universo en filas y no en
  celdas.

- [`rbind()`](https://rdrr.io/r/base/cbind.html) de resúmenes rechaza
  dos fechas en una corrida y una métrica medida en una parte y no
  medida en otra (antes publicaba las dos cosas).

- `ReglaIntegridadInterEntidad(muestra = )` avisa que no tiene efecto:
  la cobertura se mide sobre la tabla entera.

- El resumen de `RatioCobertura` (`medir(detalle = "resumen")` y
  [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md))
  publica las claves cubiertas en `numerador` y las del universo en
  `denominador`; antes salían `NA`. `cobertura_metricas` lleva la
  `dimension` y el `factor` de cada métrica sin medir.

- [`medir_dbi()`](https://sebollin.github.io/lupa/reference/medir_dbi.md)
  compara el texto con intercalación binaria explícita en SQLite y
  DuckDB, como R: sobre una vista de SQLite que hereda `COLLATE NOCASE`,
  un dominio contaba 3 de 3 donde R cuenta 2 de 3, y en DuckDB la regla
  quedaba sin medir.

- Un centinela declarado como entero de 64 bits, o escrito como texto
  con más de 15 cifras significativas en cualquier notación, se compara
  con el valor exacto en el perfil, el plan,
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md),
  [`perfilar_por()`](https://sebollin.github.io/lupa/reference/perfilar_por.md)
  y
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md):
  `9007199254740992` ya no arrastra a su vecino `…993`, y
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  ya no lo borra.

- Un desvío que no cabe en un doble (valores cercanos a ±1,7e308) se
  publica `NA` con su fila de cobertura, en memoria y en
  `perfil_muestra` de
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md),
  en vez de `Inf`.

- La normalización de espacios invisibles cambia exactamente las celdas
  que el plan anuncia.

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  publicaba en `resumen_tabla$meta$mediana_consolidada`, y
  [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
  en su atributo del mismo nombre, las funciones que arman el SQL de la
  mediana, con el entorno donde nacieron: en DuckDB un perfil de 200
  filas pesaba 15 MB serializado en vez de 75 KB. Se publica lo que se
  decidió y por qué, como ya se hacía con la moda y la mediana escalar.

- [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
  anunciaba menos consultas de las que
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  emitía en tablas vacías, de una fila o con columnas numéricas toda
  `NULL` (MySQL, MariaDB, SQL Server y `float8` de PostgreSQL), y en
  MySQL y MariaDB cuando el motor rechazaba la consulta de la mediana
  por la sintaxis de `LIMIT`/`OFFSET`: el desvío de una columna con
  menos de dos valores ya no se consulta, la mediana escalar no se
  intenta donde el motor no la acepta, y el número emitido coincide con
  el planificado.

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  en PostgreSQL 9.3, o con `extra_float_digits <= 0`, lee un `double`
  como `numeric` exacto a partir de sus ocho bytes, y esa lectura no era
  exacta: `1 / 2^k` salía redondeado a unas veinte cifras y `-99`
  llegaba como `-99.0000000000000000179…`. Las sumas y las medias no se
  notaban, pero una comparación con un valor exacto daba falso. Ahora el
  cociente tiene la escala exacta.

- Los límites que se dan como enteros (`max_celdas_muestra`,
  `max_bytes_muestra`, `umbral_celdas_aviso_tabla_ancha`,
  `max_filas_huerfanas` y los de
  [`detectar_duplicados_aproximados()`](https://sebollin.github.io/lupa/reference/detectar_duplicados_aproximados.md))
  aceptan valores mayores que 2^31 - 1. Antes se convertían en `NA` con
  un aviso de coerción, y `perfilar(max_bytes_muestra = 2^31 + 1)`
  abortaba con «valor ausente donde TRUE/FALSE es necesario».

- Las relaciones aritméticas entre columnas ya no se publican como
  cumplidas escondiendo las filas que no las cumplen. Con datos
  redondeados la constante se lee de los datos, y una lectura gruesa
  podía correrse lo justo para tragarse las filas rotas: con un IVA del
  22 % en 20 filas y tres rotas salía `x ~= y * 4.5` «en todas las
  filas», y con un tipo de cambio truncado, `cant ~= y * 0.025`. Ahora,
  cuando una lectura más fina explica al menos el 80 % de las filas, se
  publica la fina como relación que «se rompe en una minoría de las
  filas comparables», con las filas que deja afuera señaladas: en el
  ejemplo, `y ~= x * 0.22` con las tres rotas. Lo mismo con constantes
  como `0.25` o `3.75`, que antes se leían `3.99995` o `3.75000000018`,
  acusaban una fila sana y callaban dos rotas. La fina tiene que ser
  exacta en las filas que explica, y las que deja afuera no se acusan si
  son un redondeo a un paso más grueso (0,05, 0,1, 0,25, 0,5, 1, 5…):
  filas cargadas a enteros o a cinco centésimos entre otras a centavos
  siguen siendo sanas. Una minoría con otra constante, como un segundo
  tipo de cambio o un recargo que no se aplicó, sí queda señalada. Un
  tipo de cambio de cuatro decimales se lee directo
  (`y ~= x * 39.8734`), y no como la recíproca corta que acusaba una
  fila sana (`y ~= x / 0.02508`). Medido sobre más de 5.000 tablas de
  constantes, redondeos y truncados y sobre 400 tablas al azar: ninguna
  tabla señala menos filas rotas ni acusa más sanas que la 0.1.2, y
  ninguna relación sana deja de publicarse.

- Cuando las filas que una proporcionalidad deja afuera comparten otra
  constante exacta —otro tipo de cambio, un recargo que no se aplicó,
  otra tasa de IVA—, la evidencia lo dice con la misma forma que la
  relación: «Las 8 filas de afuera siguen `y ~= x * 41`». Se dice desde
  cuatro filas, si la segunda constante se separa de la principal más
  que el doble de su tolerancia relativa (con un piso de 0,1 %) y si las
  filas la siguen dentro de esa tolerancia. No cambia qué se publica ni
  qué filas se señalan.

- La limpieza por omisión ya no destruye letras rotas que el detector no
  reconoce. «Škoda» leída como latin-1 es `Å`, un espacio duro y `koda`:
  el detector no la ve, y `normalizar_espacios_invisibles` cambiaba el
  espacio duro por uno común, con lo que la letra quedaba sin reparación
  posible, ni siquiera volviendo a leer el origen; lo mismo con el guion
  blando de una `ŭ`. Ahora un espacio duro después de `Ä`, `Å` o `Æ`
  (que forman `Ġ`, `Š` y `Ơ`) y un guion blando después de `Ä` o `Å`
  (`ĭ` y `ŭ`) no se tocan, y `controles_invisibles` avisa que esas
  celdas no se pudieron decidir. En un texto nórdico con `Å` seguida de
  un espacio duro, ese espacio queda sin normalizar. Después de
  cualquier otra letra, como en `JOSÉ PÉREZ`, se normaliza como antes.

- El armenio leído como Windows-1252 o latin-1 se detecta y se repara.
  Cada letra queda escrita como una `Ô`, `Õ` u `Ö` seguida de un signo
  (`Õ¡Õ¹`), y ninguna regla del detector lo reconocía: la celda no tenía
  hallazgo y, si una letra traía un guion blando como segundo byte (la
  `խ`, muy común), `eliminar_controles_invisibles` lo borraba y la
  palabra ya no se podía reparar. Ahora dos letras armenias seguidas
  escritas así cuentan como texto roto, como ftfy hace con el árabe. Una
  letra sola en su celda sigue sin reconocerse, y una `Ô`, `Õ` u `Ö`
  seguida de un signo que no forma una letra armenia (un apóstrofo, una
  comilla, una raya, un guion blando o un espacio duro, aunque se
  repitan, como en `SNÖ Ö X` con espacios duros) sigue siendo texto bien
  escrito.

- Las acciones que cambian mayúsculas y minúsculas usan la misma
  protección que las de invisibles: con `reparar_codificacion`
  desmarcada, `convertir_minusculas` cambiaba `MÃœNCHEN` (una `Ü` rota)
  a `mÃŒnchen`, que reparado después daba otra letra. Y tratan `Ș`/`ș` y
  `Ț`/`ț` del rumano, que quedaban con caja mixta.

- Con `proteger_datos_personales = TRUE` en una sesión bajo el locale
  `C`, un mensaje del motor con letras no ASCII ya no se tapa entero. La
  sustitución de los valores protegidos le quitaba la marca UTF-8, y el
  paso siguiente lo leía como bytes inválidos: los motivos que publica
  [`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md)
  quedaban en «\[literal omitido\]» y perdían el diagnóstico. En UTF-8
  no cambia nada.

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  cuenta `NaN` igual que
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md).
  En DuckDB y PostgreSQL, que guardan `NaN` en una columna de punto
  flotante (y PostgreSQL también en `numeric`), lo contaba como un valor
  presente y distinto: entraba en `n_validos` y en `n_distintos`, y una
  columna toda `NaN` publicaba sus `NaN` como válidos y la moda
  `no_disponible`, donde en memoria salía `sin_valores`. En DuckDB,
  además, con un solo `NaN` el mínimo, el máximo, la media, la mediana y
  el desvío salían `no_disponible`. Ahora cuenta como faltante, no entra
  en los distintos ni en la moda, y esos agregados se calculan sobre los
  demás valores, como en memoria; el hallazgo `valores_no_finitos` se
  conserva. El filtro y el conteo de los `NaN` van dentro de las mismas
  consultas, también con `universo = "muestra_motor"`, donde se cuentan
  sobre las filas de la muestra: no se agrega ninguna consulta ni otra
  lectura de la tabla, y
  [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
  anuncia las mismas que antes. SQLite ya lo entregaba como `NULL`, y
  SQL Server, MySQL y MariaDB no lo guardan. Los infinitos no cambian.

## lupa 0.1.2

CRAN release: 2026-11-17

### Trazabilidad

- Los tres hallazgos de formato de fecha (`formatos_fecha_mixtos`,
  `formato_fecha_ambiguo` y `anio_de_dos_digitos`) traen en su
  `trazabilidad` las filas con el problema; antes decían `no_aplica`. La
  traza se arma sobre la columna entera, también cuando la tabla de
  formatos, la evidencia y `n_afectados` son de una muestra, y puede
  nombrar filas escritas en formatos que la muestra no llegó a ver.
  `n_afectados` sigue contando formatos, así que el `total` de la traza
  cuenta filas. Esa segunda lectura de la columna se hace sólo cuando
  alguno de los tres hallazgos sale, una vez por columna.
  `anio_de_dos_digitos` traza toda fila cuya escritura sólo admite
  lecturas con el año de dos cifras; `formato_fecha_ambiguo`, toda fila
  escrita en una lectura que la columna entera no puede resolver;
  `formatos_fecha_mixtos`, todas las filas con fecha, primero las de las
  escrituras que no son la más frecuente, con el reparto de
  `casi_duplicados_vocabulario` (`n_filas_formas_variantes`,
  `n_filas_formas_dominantes`); con empate en el primer lugar no hay
  dominante y todas cuentan como variantes.
- `posible_ausencia_estructural` y `regla_silencia_ausencia` traen en su
  `trazabilidad` las filas que cuentan: las ausentes que caen donde la
  regla dice que la columna no corresponde, y las que la declaración del
  universo dejó de contar.
- La advertencia `lupa_trazabilidad_incoherente` revisa también esos
  cinco: avisa si al construir el perfil un hallazgo de formato no trae
  filas o un informativo que cuenta filas no las nombra. Un perfil
  guardado por una versión anterior se publica sin aviso.

### Relaciones

- Una dependencia funcional que casi se cumple es ahora el hallazgo
  `relacion_funcional_columnas` (severidad `sospechoso`, unidad `fila`):
  uno por cada fila de `perfil$dependencias` que no es exacta, y uno por
  sentido, con `columna = "determinante,dependiente"`, `n_afectados`
  igual a sus violaciones y, en la `trazabilidad`, las filas que la
  rompen (las de la tabla si la dependencia se recalculó sobre ella; las
  de la muestra, con `alcance = "muestra_dependencias"`, si no). Con
  empate en la moda de un grupo, rompen las filas del valor que aparece
  después.
  [`detectar_dependencias()`](https://sebollin.github.io/lupa/reference/detectar_dependencias.md)
  y `perfil$dependencias` no cambian, y el plan no propone una acción:
  la relación es observada, no una regla del dominio.
- [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md):
  apagar `analizar_dependencias` o recortar la búsqueda publica esos
  hallazgos como `no_evaluado`, y `umbral_dependencia` y
  `umbral_casi_clave_dependencia` se declaran en
  `configuracion_umbrales`. Comparar un perfil de una versión anterior
  con uno nuevo de los mismos datos publica `aparecido` por cada
  dependencia casi exacta, en cada sentido.
- [`detectar_relaciones()`](https://sebollin.github.io/lupa/reference/detectar_relaciones.md)
  dice cuántas filas quedan huérfanas y cuáles. Cada par comparado
  publica `n_filas_huerfanas_tabla1`, `n_filas_huerfanas_tabla2`,
  `n_valores_huerfanos_tabla1` y `n_valores_huerfanos_tabla2` —lo que la
  cobertura deja afuera; un valor ausente no es huérfano—, y las
  columnas-lista `huerfanas_tabla1` y `huerfanas_tabla2` nombran las
  filas con la forma de la trazabilidad de un hallazgo (`indices_fila`,
  `total`, `truncado`). Las filas se nombran en el lado casi cubierto
  (cobertura entre `umbral_cobertura` y 1), hasta `max_filas_huerfanas`
  (1000 por omisión); por debajo del umbral se cuentan y no se nombran.
  Los valores huérfanos no se publican: con los índices están a una
  línea para quien tiene la tabla.
- [`relaciones_coleccion()`](https://sebollin.github.io/lupa/reference/relaciones_coleccion.md)
  publica los mismos cuatro conteos, sobre las filas leídas. No nombra
  las filas, que serían posiciones de la lectura, ni agrega consultas.
- Los conteos y las filas cuentan en `tope_memoria_mb`: con un tope
  finito, el mismo presupuesto compara menos pares que antes, y los que
  quedan sin comparar salen declarados como siempre. Quien leía una
  columna del resultado abreviando su nombre (`rel$n_valores` por
  `n_valores_comunes`) recibe ahora `NULL`, porque hay más de una que
  empieza así.

### Documentación

- `citation("lupa")` lleva el DOI que CRAN le asignó al paquete,
  `10.32614/CRAN.package.lupa`, cuando el paquete se instaló desde CRAN,
  como la cita que R arma sola para un paquete sin archivo de cita
  propio. Los dos README lo dicen junto al DOI de Zenodo.
- La portada del sitio vuelve a ser la misma que el README en
  castellano: le faltaban las insignias de CRAN y de Zenodo y la frase
  del DOI de Zenodo.
- El título del paquete dice que perfila tablas y bases de datos: «Data
  Profiling and Quality Measurement for Tables and Databases». La cita
  (`citation("lupa")` y `CITATION.cff`) lleva el mismo.
- Los dos README muestran también la instalación de la versión de
  desarrollo desde r-universe, ya construida, además de la de GitHub.
- La ayuda de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  dice que la muestra se toma por posición: en una tabla de más filas
  que `muestra`, lo que se mide sobre ella depende del orden de las
  filas, y la misma tabla leída de una base sin `ORDER BY` puede dar dos
  perfiles distintos.

### Rendimiento

- [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  es entre seis y ocho veces más rápido sobre columnas de texto con
  números. Sobre 200.000 filas, en Linux, pasa de 321 a 38 segundos con
  diez columnas de decimales con coma, de 418 a 67 con diez de importes
  con moneda y de 164 a 27 con una mezcla de listas, códigos e importes;
  perfilar `datos_operativos` pasa de 0,128 a 0,119 segundos por
  llamada. Son medianas de tres corridas alternadas contra la 0.1.1, que
  rehace `benchmark/medir_texto_numerico.R`. Las respuestas no cambian.
  Lo que cambió:
  - la detección de celdas con varios valores (`celdas_multivaluadas`)
    mira la columna entera en cada paso: preguntaba celda por celda si
    era un número escrito con coma decimal o con miles y partía cada
    celda por separado;
  - lo que sólo puede leer o cambiar letras no ASCII —declarar la
    codificación, bajar a minúsculas las letras acentuadas, la tabla de
    descomposición, la protección de `ñ` y `ü`— recorre sólo las celdas
    con algún carácter no ASCII; las entidades HTML se buscan sólo donde
    hay un `&`, y los controles e invisibles sólo en las celdas que
    traen alguno. Bastaba un símbolo de moneda en la columna para que
    cada celda pasara por su propia pregunta, cada una con un costo fijo
    que en Windows es de unos 47 microsegundos;
  - el mapa de valores distintos —el que da `n_distintos` y la moda—
    agrega de una vez los valores nuevos de cada bloque, en vez de
    copiar el vector y medir el estado entero por cada uno; si el estado
    pasaría el tope de memoria, corta en el mismo valor que antes;
  - el vocabulario de los casi duplicados se normaliza una vez por valor
    distinto y no por fila, la columna se lee como número una vez para
    la secuencia, los faltantes disfrazados y el resumen, y los
    faltantes disfrazados se detectan una sola vez cuando no hay
    centinelas declarados.
- [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  es más rápido sobre columnas grandes con pocas celdas que cambiar.
  Quitar controles invisibles y normalizar espacios Unicode recorren
  sólo las celdas que pueden traerlos, y la cuenta de lo que una acción
  pierde arma grupos sólo con los valores de las celdas que cambiaron.
  Sobre una columna de dos millones de filas con 401 celdas que tocar,
  en Linux, reparar la codificación y quitar los controles pasa de 38 a
  10 segundos. Es el costo de las mismas acciones: con el plan por
  omisión,
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  puede tardar más en total que con la 0.1.1, porque ahora aplica
  reparaciones de codificación que la 0.1.1 dejaba sin marcar.

### Correcciones

- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  publicaba con estado `no_disponible` —«La consulta terminó sin un
  valor para la métrica»— la moda de una columna de texto cuando esa
  moda es la cadena vacía `""`, aunque el valor y su frecuencia salían
  en `resumen_tabla$columnas` y
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  decía `moda = ""`: leía la cadena vacía como el `NULL` de SQL. Ahora
  sale `calculado` (o `estimado` sobre una muestra del motor).
- La descripción de `clave_con_ausentes` y de `clave_no_unica` nombra la
  clave declarada como la muestra la consola (`ciudad\xa0`) cuando su
  nombre no es UTF-8 válido: pegaba el byte crudo junto al texto del
  paquete y la frase quedaba marcada UTF-8 sin serlo.
- En
  [`detectar_duplicados_aproximados()`](https://sebollin.github.io/lupa/reference/detectar_duplicados_aproximados.md),
  dos textos iguales —tal cual o tras la normalización— publican
  distancia 0. `stringdist` puede devolver ruido de coma flotante en
  lugar del cero (3.3e-17 en macOS sobre arm64, y lo mismo en Linux con
  un R compilado con multiplicación fusionada), y la evidencia del par
  decía `distancia 0.0000000000000000333`.
- Una celda sin marca de codificación con un byte que no es UTF-8 válido
  —lo que deja [`read.csv()`](https://rdrr.io/r/utils/read.table.html)
  sin `fileEncoding` sobre un CSV en latin-1 o Windows-1252: el espacio
  duro como separador de miles, un grado, un byte suelto— hacía abortar
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  entero en una sesión UTF-8 con «input string N is invalid UTF-8»
  cuando la columna tenía números o fechas escritos como texto;
  [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md)
  abortaba igual, y
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  y
  [`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md)
  perdían la muestra con un aviso. Ahora el perfil describe el resto de
  la columna, la celda queda contada en `n_codificacion_invalida` con su
  hallazgo, y la evidencia de `tipo_declarado_distinto` dice que la
  conversión no lee esa celda en vez de afirmar que no se pierde ningún
  valor. Tampoco abortan ya
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  con una cadena así en `cadenas_ausencia`, ni
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  cuando la moda de una columna es una de ellas.
- La comparación de orden entre columnas lee una columna con bytes que
  no son UTF-8 válido como el resto del perfil: en una sesión UTF-8 la
  dejaba fuera sin declararlo en `meta$orden_columnas`, y bajo
  `LC_ALL=C` contaba esas celdas como valores que no se pudieron
  convertir y descartaba el par.
- [`print()`](https://rdrr.io/r/base/print.html) de
  [`hallazgos()`](https://sebollin.github.io/lupa/reference/accesores_perfil.md)
  y de
  [`cobertura()`](https://sebollin.github.io/lupa/reference/accesores_perfil.md)
  ya no aborta en una sesión UTF-8 cuando un nombre de columna trae, sin
  marca, bytes que no son UTF-8 válido —lo que deja
  [`data.table::fread()`](https://rdrr.io/pkg/data.table/man/fread.html)
  sobre un CSV en latin-1 con encabezados acentuados—. El nombre viaja
  dentro de sus columnas-lista y
  [`print.data.frame()`](https://rdrr.io/r/base/print.dataframe.html) no
  podía formatearlo: escribir `cobertura(p)` en la consola abortaba con
  «invalid multibyte string». Las dos tablas llevan ahora la clase
  `tabla_lupa` delante de `data.frame`, que las imprime como el resto de
  las salidas del paquete, con el byte escapado (`ciudad\240`). Ningún
  valor cambia, y
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html)
  devuelve la tabla sin la clase. La llevan también los campos de donde
  salen —`p$hallazgos` y `p$cobertura_diagnosticos`, los de
  `perfil_muestra` en
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)—
  y el atributo `cobertura_diagnosticos` del plan, adonde manda su
  impresión: imprimirlos directo abortaba igual. Lo mismo con un
  subconjunto de
  [`proponer_modelo()`](https://sebollin.github.io/lupa/reference/proponer_modelo.md)
  sin las columnas de la propuesta. Venía de la 0.1.1. Bajo un locale
  que no puede representar un carácter, esas tablas escriben su punto de
  código (`a<U+00F1>o`), como ya lo hacía
  [`print()`](https://rdrr.io/r/base/print.html) del perfil.
- [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  y
  [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md)
  abortaban la tabla entera sobre una tabla con columnas de año, mes y
  día cuya primera fila no formaba una fecha —un mes `0`, un 30 de
  febrero, un `NA`—, porque la búsqueda de fechas partidas dejaba que R
  adivinara el formato por el primer elemento;
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  perdía la muestra por lo mismo. Ahora lo que no es una fecha cuenta
  como no válido y el resto de la búsqueda sigue.
- [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  publica `no_evaluado`, y no `resuelto`, cuando un hallazgo de la tabla
  —como `fecha_partida_columnas`— desaparece porque el perfil nuevo
  declaró recortada esa búsqueda en `cobertura_diagnosticos`.
- [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md):
  un grupo de columnas iguales comparado con una entrega sin filas salía
  `resuelto` con severidad `ok`. La cobertura del perfil vacío declina
  `columnas_duplicadas` sin nombrar columna, y eso ahora quiere decir
  «en ninguna columna»: sale `no_evaluado`, como el hallazgo de una
  columna cuyo diagnóstico se declinó. Y con
  `sentinelas_numericos = numeric(0)` en uno de los perfiles, la fila
  `configuracion_sentinelas_numericos` publicaba la lista vacía como
  `""`; ahora dice `ninguna`, como las demás políticas que son listas.
- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md),
  [`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md)
  y
  [`relaciones_coleccion()`](https://sebollin.github.io/lupa/reference/relaciones_coleccion.md):
  si el catálogo de permisos de SQL Server o PostgreSQL no contesta —un
  sinónimo, una tabla de otra base, un catálogo que la credencial no
  lee—, la lectura sigue siendo la de siempre, pero ahora se declara:
  una fila `degradado` en `resumen_tabla$cobertura` (y
  `resumen_tabla$meta$permisos_sin_consultar`), una fila de alcance
  `permisos_columnas` en `cobertura_coleccion` y el motivo de la lectura
  en `meta$lecturas`. Una columna enmascarada de esa tabla se mide como
  si la máscara fuera el valor, y antes no se decía. Con
  `columnas_candidatas`,
  [`relaciones_coleccion()`](https://sebollin.github.io/lupa/reference/relaciones_coleccion.md)
  consultaba además el catálogo dos veces por tabla; ahora la validación
  y la lectura comparten lo consultado.
- [`relaciones_coleccion()`](https://sebollin.github.io/lupa/reference/relaciones_coleccion.md)
  se detiene con `lupa_error_transaccion_dbi` cuando el motor deshace la
  transacción del usuario mientras se consultan las columnas y los
  permisos de una tabla, como ya hacían
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  y
  [`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md).
  Antes seguía leyendo con `SELECT *`, fuera de la transacción, y podía
  relacionar dos columnas enmascaradas.
- [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  abortaba la tabla entera, con «subíndice fuera de los límites», cuando
  una columna tenía listas escritas con dos delimitadores y las de uno
  tenían una cantidad de valores que las del otro no tenían
  (`"12, 15, 18"` con `"16; 17"`). Ahora publica `celdas_multivaluadas`
  con los dos delimitadores y cuántas celdas tienen cada cantidad de
  valores.
- Un identificador numérico con huecos, como 3.159 valores entre 1 y
  4.557 guardados como texto, recibía a la vez `posible_identificador`,
  `tipo_declarado_distinto` (con la propuesta de convertirlo a número) y
  `patron_raro` por sus valores de una cifra; el mismo identificador sin
  huecos recibía sólo el primero. Dentro del perfil, la pregunta «¿es
  una numeración?» tiene ahora una sola respuesta, la misma que deja a
  una numeración fuera de los límites de Tukey: con ella sale
  `posible_identificador`, no se propone la conversión a número y los
  valores de una cifra no son un patrón raro. Una numeración guardada
  como `integer64` se reconoce igual que guardada como doble.
- [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  registra como `ejecutada`, con `n_cambiadas = 0` y sin `error`, una
  acción de texto que no cambia nada porque una acción anterior del
  mismo plan ya resolvió el problema que la motivó, como
  `recortar_espacios` después de que `convertir_ausencias_textuales`
  vació sus celdas. El resumen impreso no la cuenta entre las fallidas.
  Antes quedaba `fallida` aunque los datos quedaran limpios. Si el
  problema sigue en los datos, o nunca estuvo en los que recibe
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md),
  la acción sigue `fallida`.
- El plan por omisión ya no deja espacios al borde.
  `normalizar_espacios_invisibles` corre antes que `recortar_espacios`,
  y un espacio Unicode al borde —el duro (U+00A0), el fino (U+202F) y
  los demás separadores de Unicode, además de la tabulación vertical y
  el avance de página— cuenta en `n_espacios_borde` y lo quita
  `recortar_espacios`, igual que en los validadores. Antes el recorte
  corría primero y el espacio duro del borde se volvía un espacio común
  que nadie quitaba, o el plan ni ofrecía el recorte: después de
  aplicarlo, el perfil volvía a publicar `espacios_sobrantes`. El
  espacio duro que es la mitad de una letra mal convertida se conserva.
  La sugerencia del hallazgo ya no dice que alcanza con
  [`trimws()`](https://rdrr.io/r/base/trimws.html), que no quita esos
  espacios.
- `n_codificacion_normalizada` ya no cuenta una celda que queda ASCII
  después de la acción, como `a` con un espacio de ancho cero que se
  quita: ya no tiene codificación que cambiar.
- [`planificar_limpieza()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md):
  una conversión de tipo (`convertir_tipo`, `convertir_numero_regional`,
  `convertir_fecha_confirmada`) sobre una columna con `aplicabilidad` o
  declarada en `columnas_opcionales` anuncia en `n_afectadas` los
  valores presentes de la columna, que son los que
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  cambia. Antes contaba como presentes las celdas vacías fuera del
  universo: sobre 70 filas aplicables con 10 faltantes y 30 vacías
  fuera, prometía 90 cambios donde
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  hacía 60. Tampoco contaba los presentes de las filas donde la regla no
  se pudo decidir. Sin universo declarado, el plan no cambia.
- [`planificar_limpieza()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  y
  [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md)
  con `proteger_datos_personales = TRUE` ya no abortan con «subíndice
  fuera de los límites» cuando una columna protegida tiene una regla de
  `aplicabilidad`. El barrido que tapa las fechas de los parámetros
  borraba un parámetro `NULL` (`cadenas_ausencia` sin declarar) y corría
  los que venían detrás. Sin la regla no abortaba, pero el plan
  protegido perdía ese parámetro sin avisar; ahora cada acción trae los
  mismos parámetros que sin protección.
- Un importe con el símbolo de la moneda detrás del número
  (`1.234,56 €`, `1.234,56€`, `1.234,56 $`) se reconoce igual que con el
  símbolo delante: cuenta en `n_numeros_texto`, publica
  `numero_texto_moneda`, recibe `numero_como_texto` y el plan lo
  convierte. Lo mismo vale para `U$S35` pegado y para el espacio duro o
  el fino entre el símbolo y el número. `€ 10` y `20 €` son la misma
  moneda.
- Un valor con moneda delante y detrás (`$ 35 $`, `USD 35 EUR`,
  `$ 35 USD`) no es un número: `USD 35 EUR` se convertía en 35 y se
  perdía el `EUR`.
- [`perfilar_por()`](https://sebollin.github.io/lupa/reference/perfilar_por.md):
  sobre una columna que en la tabla entera es una numeración densa, cada
  grupo cuenta los faltantes disfrazados con la guarda de la columna
  entera, como
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md).
  Un `999` dentro de `1:2000` ya no se suma al hallazgo `faltantes` del
  grupo: un grupo de 50 filas con 4 `NA` y dos `999` publicaba «4
  ausentes reales y 2 disfrazados (0.120 del total)» y cruzaba el
  umbral. Tampoco entra en `faltantes_disfrazados` ni en la proporción.
  Lo protegido se declara en `cobertura_diagnosticos`
  (`centinelas_numericos`), con el motivo y si contado habría cruzado el
  umbral.
- `convertir_sentinelas_numericos` convierte exactamente las celdas que
  el perfil contó en `n_faltantes_disfrazados_numericos`. En la 0.1.1 el
  plan leía la lista de la evidencia del hallazgo: con más marcas en la
  columna de las que la evidencia muestra, con una marca declarada que
  contiene `;` o con `proteger_datos_personales = TRUE`, la lista volvía
  al catálogo entero y
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  podía convertir también el `999` legítimo de una numeración. Ahora el
  hallazgo `faltantes_disfrazados` publica en su `trazabilidad` el campo
  `sentinelas_contados`, tomado de las mismas celdas que el conteo, y el
  plan arma la lista con él. Donde el perfil no lo trae (un perfil
  guardado por una versión anterior, o un hallazgo cuya evidencia tapó
  la protección de datos personales, donde el campo queda `NA`),
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  acota la lista corriendo el mismo detector sobre los datos que recibe;
  si el perfil contó dentro de un universo de `aplicabilidad` y la
  acción ya no trae esa regla, termina `fallida` y dice por qué.
- La misma acción ya no toca las celdas que el perfil contó como marca
  textual declarada en `cadenas_ausencia`: con
  `cadenas_ausencia = "999"`, `"999"` es de
  `convertir_ausencias_textuales` y sólo `"999.0"` es de esta acción.
- Sobre otra entrega de la misma tabla, la acción convierte los
  centinelas que su lista nombra y ningún otro; antes, el catálogo
  entero.
- [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  cuenta lo mismo en una numeración guardada como `integer`, `difftime`
  o `units`: en las dos últimas la guarda de la numeración no corría y
  el `999` de `1:1000` salía como faltante disfrazado. Y
  `convertir_sentinelas_numericos` acepta duraciones y medidas con
  unidad (antes terminaba `fallida`) y conserva la clase y la unidad de
  la columna.
- [`comparar_equivalencia()`](https://sebollin.github.io/lupa/reference/comparar_equivalencia.md)
  y
  [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  comparan la moda y el centinela conjeturado de una columna numérica
  por su valor y no por cómo los imprimió la sesión. La misma tabla
  perfilada con `options(OutDec = ",")` y con punto salía
  `materialmente_distinto` en `moda` (`2245,63` contra `2245.63`) al
  lado de `identico` en `media`. Una columna de texto se sigue
  comparando como texto, y un cambio verdadero de la moda se sigue
  informando.
- [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  ya no informa como modificada la política de centinelas numéricos
  cuando uno de los dos perfiles no la registra, como pasa con un perfil
  guardado por una versión anterior: sin registro no hay evidencia de un
  cambio. Una política que de verdad cambió
  (`sentinelas_numericos = numeric()` contra la de omisión) se sigue
  informando.
- Una columna que se llama literalmente `<tabla>` ya no se confunde, en
  [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md),
  con los hallazgos que son de la tabla entera: su fila salía con
  `columna = NA`.
- [`relaciones_coleccion()`](https://sebollin.github.io/lupa/reference/relaciones_coleccion.md)
  consulta el esquema de cada tabla una vez; lo consultaba dos.
- El mensaje de una columna de geometrías con el presupuesto recortado
  (`max_geometrias`) cuenta sobre los valores que se intentaron
  convertir: decía «1 de 2 valores presentes» cuando había tres
  presentes y se habían intentado dos.
- [`perfilar_por()`](https://sebollin.github.io/lupa/reference/perfilar_por.md)
  toma una sola vez, con el código de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
  las tres decisiones que dependen de la columna entera —el centinela
  numérico que la columna conjetura, la numeración densa que impide
  tomar por ausencia un código como `999`, y el identificador que
  excluye a una columna de la ley de Benford—, y las aplica también a
  las columnas de texto y `factor` que se leen como números. Antes, un
  grupo de una numeración escrita como texto publicaba
  `faltantes_disfrazados` por un `999` que la tabla entera no acusa, o
  un `posible_centinela_numerico` distinto del de la columna, sin fila
  en la cobertura; y un grupo publicaba `desviacion_benford` sobre una
  columna que
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  excluye por identificador. Lo que un grupo deja de publicar por estas
  decisiones queda declarado en `cobertura_diagnosticos`
  (`centinelas_numericos`, `ley_benford`). Todo lo demás —los valores
  extremos, `posible_identificador`, las ausencias escritas con texto—
  lo sigue decidiendo cada grupo con sus filas.
- [`perfilar_por()`](https://sebollin.github.io/lupa/reference/perfilar_por.md)
  sobre `integer64`: una numeración cuya moda sobresale (cincuenta `999`
  en `1:2000`) publica esos `999` en cada grupo, como
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  y como la misma columna en `double`; antes los grupos los declaraban
  en la cobertura.
- [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  sobre `integer64`: un centinela de la lista declarada (por omisión
  `-9999`, `-999`, `999`) se publica como `faltantes_disfrazados`, igual
  que en `double`, y ya no además como `posible_centinela_numerico`;
  `centinela_valor`, `centinela_repeticiones` y `densidad_sin_centinela`
  quedan `NA`, como en `double`.
- Un valor con un sufijo en mayúsculas ya no se convierte a número
  perdiendo el sufijo. `c("1.5TB", "500GB", "250MB", "2TB")` y
  `c("850K", "1,5M", "2M", "300K")` publicaban `n_numeros_texto = 1`
  —sólo el valor con separador decimal— y el plan proponía
  `convertir_numero_regional` activada, que dejaba 1.5, 500, 250 y 2. El
  perfil contaba con una regla (un sufijo es una unidad sólo si termina
  en minúscula) y la conversión leía con otra (cualquier tramo de
  letras). Ahora es una sola: lo que acompaña a un número es una unidad
  (`%` o una abreviatura que termina en minúscula) o una moneda, y si
  no, el valor no se convierte. `12 KG`, `12A`, `1.5TB` y `850K` no
  cuentan en `n_numeros_texto` ni en `proporcion_numeros_texto`, y una
  columna que mezcla esos valores con números no se convierte:
  `c("1,5", "2,5", "3", "12 KG")` dejaba 12 donde decía `12 KG`. Siguen
  escritos como números, y junto a otros no apagan `numero_como_texto`
  para la columna: el hallazgo nombra `1,5` y `2,5`, su evidencia cuenta
  aparte los valores con un sufijo o un código que no se convierte, y la
  conversión queda bloqueada mientras haya alguno.
- Tres mayúsculas junto a un número son una moneda sólo si son un código
  ISO 4217, con la lista de
  [`validar_iso4217()`](https://sebollin.github.io/lupa/reference/validadores_formato.md).
  `LEY 18331` se publicaba con `numero_texto_moneda = "LEY"` y se
  convertía a 18331. Como con el sufijo, `ABC 13` junto a `USD 12` no se
  convierte ni apaga `numero_como_texto` para el importe.
- `USD 12\nkg` —un código ISO 4217, un número y una unidad separados por
  un salto de línea— se lee como `USD 12 kg`, igual que `$ 35\nkg`: la
  moneda publicada era el valor entero y `monedas_mixtas` contaba una
  moneda falsa por cada valor así.
- En una columna que el perfil infiere como `identificador` (`101a`,
  `102a`), `convertir_numero_regional` queda `lista` sin activar:
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  dejaba 101, 102 y la letra del código se perdía sin que nadie lo
  pidiera.
- La inferencia del tipo, el resumen y `convertir_tipo` leen los números
  escritos como texto con la misma función y la misma convención
  decimal.
  `c(".5", ".5", ".5", "1.234,56", "1.234,56", "1.234,56", "1.234,56", "7", "12,5")`
  se infería `doble` con compatibilidad 1 mientras el resumen dejaba
  cuatro de los nueve valores afuera; `c("1e3", "2,5", "3.5e2", "4")`
  contaba cuatro números y resumía tres; y `convertir_tipo` convertía
  `12.500` en 12,5 en una columna de coma decimal cuyo resumen publicaba
  12500.
- Un separador decimal que abre el número (`.5`, `,5`) se lee igual que
  `0.5` y `0,5` y aporta la misma evidencia de convención:
  `c(",5", ",25", "1.500", "2,75")` leía `1.500` como 1,5 y su gemela
  con el cero escrito como 1500.
- La notación científica es un número cualquiera sea el signo del
  exponente: `c("1.2E-05", "3.4E-07", "5.6E-03", "2.2E-04")` y
  `c("1e5", "2e5", "3e5", "4e5")` se inferían `identificador`, sin
  resumen, y `1E+05` se infería `doble`. Un exponente que desborda el
  doble (`1e400`) no es un número.
- Con un decimal entre enteros el tipo inferido es `doble`, que es el
  que cubre todos los valores. `c("10", "12", "9", "15", "9,5")` se
  infería `entero` con compatibilidad 0,8 y el hallazgo decía «convertir
  dejaría 1 de 5 valores en NA» sobre una columna que el plan convertía
  sin ningún `NA`. Lo mismo con un número en notación científica entre
  enteros (`1e5`, `1E+05`).
- La evidencia de `tipo_declarado_distinto` dice «la conversión no
  pierde ningún valor» sólo cuando el plan propone una conversión
  `lista`. La decía sobre un entero que no entra en `integer`
  (`3000000000`), sobre una columna con una celda de espacios y sobre
  una columna con notación científica cuya conversión regional queda
  bloqueada, al lado de un plan que no convertía.
- Una celda vacía o de espacios no bloquea `convertir_tipo`: el perfil
  ya la cuenta como ausencia y la conversión la deja en `NA`, como hace
  `convertir_numero_regional`.
- La justificación de una conversión con `%` ya no dice que los valores
  «quedan como proporción en \[0, 1\]»: `150%` queda en 1,5.
- Las acciones de texto del plan respetan con una sola regla lo que la
  reparación de la codificación necesita. Sobre una celda que el perfil
  señala como rota y reparable, una acción se conserva sólo si conmuta
  con la reparación —reparar y después aplicarla da el mismo texto que
  aplicarla y después reparar—; si no, la celda queda como estaba y no
  cuenta entre las cambiadas. Vale para `convertir_mayusculas`,
  `convertir_minusculas`, `convertir_titulo`,
  `convertir_segun_diccionario` y `convertir_ausencias_textuales`, que
  no pasaban por la protección: con `reparar_codificacion` desmarcada,
  `MÃœNCHEN` en minúsculas quedaba `mãœnchen`, ya sin arreglo. Y para
  `decodificar_entidades_html`: decodificar `&#233;` junto a una palabra
  rota (`&#233; cÅ“ur`) dejaba la celda sin reparación posible; ahora la
  acción, sola, no toca esa celda, y después de la reparación sí.
- Una comilla tipográfica, un guion o un emoji rotos con un símbolo
  pegado delante (un espacio duro, un `°`) ya no pierden su último byte
  con `eliminar_controles_invisibles`. La protección reconoce un byte de
  continuación también como el carácter que Windows-1252 pone en su
  lugar (`€` por `0x80`). Era uno de los dos casos que la 0.1.1
  declaraba sin cubrir.
- Un espacio duro o un guion blando agregados después de la mala
  conversión —el `&nbsp;` de una página web delante, detrás o entre
  palabras rotas— ya no impiden reparar la celda entera. Con un espacio
  duro delante, «Şanlıurfa» mal leída quedaba con la `Ş` rota, el
  registro decía `reparado` y el perfil siguiente ya no la señalaba;
  ahora sale entera, como con un espacio común.
- Texto bien escrito que la heurística tomaba por mojibake deja de
  señalarse y de «repararse»: una palabra en mayúsculas terminada en `Ã`
  antes de un espacio duro o de un signo que la volvería minúscula
  («IRMÃ» + espacio duro
  - «DE» salía «IRMàDE»), y un ordinal antes de una comilla («3º”»,
    «1º»»), que además dejaba la celda protegida y su espacio duro sin
    normalizar. Una mayúscula que sale de una comilla tipográfica
    («IRMÃ”» → «IRMÔ») se sigue reparando: es también el mojibake de
    «AVÔ».
- La «ŭ» y la «ĭ» leídas como `Å` o `Ä` más un guion blando, detrás de
  una minúscula («ankaŭ»), se reconocen, se protegen de las acciones de
  invisibles y se reparan. Sigue sin cubrir el otro caso que la 0.1.1
  declaraba: «Š» leída como `Å` más un espacio duro (y «Ġ», «Ơ»), porque
  «Å» + espacio duro + una palabra es también noruego o sueco bien
  escrito.
- Las acciones de invisibles ya no vuelven reparable, por su cuenta, una
  celda que la reparación no puede tocar: quitar un control C1 suelto
  pegado a una letra rota («Mar» + U+0081 + «Ã» + guion blando + «a»)
  cambiaba el resultado según la acción corriera antes o después de
  `reparar_codificacion`. Ahora la celda queda como está y sigue
  señalada, y el plan no ofrece la acción por ella. La 0.1.1 decía que
  esos controles se siguen quitando: se quitan salvo en ese caso.
- Una celda que la reparación de codificación arregla sólo en parte ya
  no deja sin reparar a las demás de su columna. Bastaba una parcial
  para que `reparar_codificacion` saliera sin marcar, y el plan por
  omisión no reparaba ninguna celda, aunque las otras se repararan
  enteras. Ahora, si la columna tiene celdas que se reparan enteras, la
  acción sale marcada con `aplicar_parciales = FALSE`: repara ésas, deja
  las parciales como están, `n_afectadas` cuenta sólo las enteras y la
  justificación dice cuántas parciales quedan. Se piden poniendo
  `aplicar_parciales = TRUE` en `parametros`. Una columna que sólo tiene
  parciales no cambia: la acción queda `lista` sin marcar, y marcarla
  aplica las parciales. Quien marcaba la acción a mano en una columna
  con las dos necesita ahora `aplicar_parciales = TRUE` para aplicar
  también las parciales.
- Una celda marcada `latin1` y la misma celda en UTF-8 cuentan como un
  solo valor también cuando traen uno de los cinco bytes que
  Windows-1252 no define (0x81, 0x8D, 0x8F, 0x90, 0x9D). `n_distintos`,
  las filas y las columnas duplicadas y `n_no_reversibles` las contaban
  como dos —en una columna con las dos marcas, o entre una columna
  `latin1` y su copia en UTF-8—, y daban la celda `latin1` por igual al
  texto de cuatro letras `<81>`, que es otro dato. Ahora leen el texto
  como lo leen las acciones de texto.
- [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  informa, y `eliminar_controles_invisibles` quita, los operadores
  invisibles de la matemática (U+2061 a U+2064), los controles de
  formato en desuso (U+206A a U+206F), los rellenos del hangul (U+115F,
  U+1160, U+3164 y U+FFA0) y la etiqueta de idioma U+E0001: ningún
  contador los veía y ninguna acción los tocaba. Las etiquetas U+E0020 a
  U+E007F, que arman las banderas de Inglaterra, Escocia y Gales,
  cuentan entre los controles invisibles y se conservan; el hallazgo lo
  dice.
- El hallazgo `controles_invisibles` de una celda cuyo control ninguna
  acción quita —porque sin él la celda se leería como una letra mal
  convertida— ya no recomienda eliminarlo: dice que el plan no trae una
  acción para eso.
- [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  corre `decodificar_entidades_html` antes que `convertir_minusculas`,
  `convertir_titulo` y `convertir_mayusculas` de su columna, aunque un
  `orden` editado la ponga detrás: `jos&eacute;` pasaba a `Jos&Eacute;`
  y se decodificaba con la E mayúscula, y `&amp;` quedaba en `&Amp;`.
  Con el orden del plan ya era así.
- El plan cuenta, para cada acción de texto, las filas que la acción
  puede cambiar. Donde quitar un invisible o recortar el borde cambia lo
  que la reparación reconoce, la celda no se cuenta y la acción no se
  ofrece por ella, así que ninguna acción marcada por omisión termina
  `fallida` por celdas protegidas. `espacios_sobrantes` deja de contar
  el espacio del borde que es lo que permite reconocer una letra rota
  (`ÃŒ` seguido de un espacio): recortarlo dejaba la celda rota y sin
  señalar; se informa después de reparar.
- [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  cuenta en `n_codificacion_rota` y en el hallazgo `codificacion_rota`
  el texto mal convertido que el motor no puede reparar (`"Œ "`, una
  letra seguida de U+0081). Antes quedaba sólo en
  `n_codificacion_no_se_pudo`, suelto o repetido, y una columna sin
  ninguna celda reparable no tenía hallazgo: `rep("Œ ", 10)` publicaba
  `n_codificacion_no_se_pudo = 10`, `n_codificacion_rota = 0` y ninguno.
  Repetir las filas de una columna multiplica los conteos y no cambia
  los estados ni los hallazgos.
- La evidencia de `codificacion_rota` cita valores distintos —repetía el
  mismo hasta cinco veces cuando el valor se repetía en la columna— y no
  dice «carácter de reemplazo» de un valor que no lo trae.
- Una columna cuyas celdas rotas se reparan sólo en parte ofrece
  `reparar_codificacion` `lista` y sin marcar, como dice la ayuda; salía
  `recuperar_codificacion_en_origen`, informativa, y la reparación
  parcial no se podía aplicar. La justificación de
  `recuperar_codificacion_en_origen` distingue los bytes perdidos
  (U+FFFD) del texto que el motor reconoce mal convertido y no puede
  reparar.
- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md):
  con una columna que el motor no deja leer, las columnas a su derecha
  se juzgaban con el tipo de la omitida. Un `DECIMAL(18,2)` después de
  un `BLOB` ilegible salía con `tipo_declarado = "texto"` en el perfil
  de la muestra, y bajo `universo = "muestra_motor"` con
  `bloque_muestra = "solo_agregados"` el desvío de una columna sana
  salía `no_disponible`. Los atributos de cada columna viajan ahora
  juntos y la columna rota no cambia el perfil de las demás.
- `perfilar_dbi(metricas = "desvio")`, sin `"validos"`, ya no aborta con
  «missing value where TRUE/FALSE needed» cuando el motor devuelve una
  magnitud infinita: la métrica queda `no_disponible` con su motivo.
- En SQLite y en DuckDB el desvío de una columna con dobles cerca del
  máximo representable (`1e308`) o muy chicos salía `Inf` o `0` con
  estado `calculado`. Ahora se calcula escalado, como ya se hacía en
  PostgreSQL, SQL Server, MySQL y MariaDB, y si el motor igual no
  devuelve un desvío finito no se publica como calculado.
- Cuando la lectura por bloques falla y
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  responde con el resumen SQL por columna, la segunda corrida respeta lo
  que se pidió: pisaba `max_consultas`, `dialecto`, los topes de la
  muestra y los avisos, y la cobertura publicaba dos veces
  `columnas_opcionales`. Si esa segunda corrida también falla, su
  mensaje queda en la cobertura.
- `perfilar_dbi(universo = "muestra_motor")`: cuando la materialización
  queda recortada por `max_bytes_materializacion`, o no se puede leer
  por una columna que el motor rechaza y se perfilan las demás,
  `resumen_tabla$columnas$n` es la cantidad de filas perfiladas y no el
  total de la tabla, que quedaba al lado de los válidos de unas pocas
  filas (`n = 5` con `n_validos = 2`). En una corrida sin recortes `n`
  sigue siendo el total de la tabla.
  [`print()`](https://rdrr.io/r/base/print.html) de ese resultado ya no
  aborta con «Multiple quantities for pluralization».
- Tras reintentar una muestra que salió corta,
  `meta$muestreo$fraccion_solicitada` conserva la fracción pedida;
  publicaba la del reintento (0,25 o 1 donde se había pedido 0,5).
- Con `politica_costo = "por_cardinalidad"`, la corrida declara el mismo
  máximo de consultas (`n_consultas_max`) que
  [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md);
  declaraba dos de más.
- Un error de la fuente de la muestra se publica con su mensaje original
  y no como `capacidad_no_aceptada`, y una columna ilegible conserva sus
  filas en `resumen_tabla$sql` aunque no quede ninguna métrica por
  ejecutar.
- `normalizar_espacios_invisibles` y `reemplazar_separadores`, aplicadas
  con `reparar_codificacion` desmarcada sobre una columna que mezcla una
  celda rota con una limpia terminada en `Â` o `Ã` y un espacio
  tipográfico, ya no tocan la celda limpia: quedaba `Â` más un espacio
  común, que el perfil siguiente leía como una letra rota, y la acción
  cambiaba una fila más de las que el plan contaba. Con el plan por
  omisión no ocurría.

## lupa 0.1.1

CRAN release: 2026-11-12

### Perfilado

- `columnas_duplicadas` publica un hallazgo por **grupo** de columnas
  con el mismo contenido, no uno por par: `columna` es la primera del
  grupo en el orden de los datos, la evidencia las nombra a todas
  (`A = B = C; comparadas sobre 5 filas`) y `n_afectados` las cuenta a
  todas, como `filas_duplicadas` con sus filas. Con dos columnas el
  hallazgo es el de siempre. Si un nombre no se puede leer suelto
  —vacío, repetido, con espacios al borde o con `=`, `;`, `,` o
  comillas—, la evidencia cita todos los del grupo y el repetido lleva
  su posición (`"X" (columna 1) = "X" (columna 2)`). Dos columnas son
  iguales en lo que el perfil lee como contenido: dos factores sin orden
  con los mismos niveles en otro orden son la misma columna, y un entero
  y un doble no. Sin filas no se compara: no hay hallazgo, y
  `general$columnas_duplicadas`, que tiene una fila por columna repetida
  junto a la primera de su grupo, queda vacía.
  [`planificar_limpieza()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  propone una decisión por grupo —marcarlo, o eliminar las repetidas y
  conservar la primera— y
  [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  compara los grupos por las igualdades que afirman: si C deja de ser
  igual a `A = B`, publica un resuelto y no dos; si un grupo se separa
  sólo porque una columna cambió de tipo declarado, publica
  `no_evaluado`, porque el diagnóstico no volvió a compararlas; y un
  perfil guardado con la forma por pares se compara sin deriva falsa.
  Con 1.000 columnas iguales eran 499.500 hallazgos:
  [`planificar_limpieza()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md),
  [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  y
  [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md)
  no terminaban en 5 minutos y ahora tardan 2, 3 y 22 s, y
  [`print()`](https://rdrr.io/r/base/print.html) del perfil pasa de 37 s
  a 0,6 s.

### Documentación

- Los guiones de `benchmark/` que publican cifras dejan su CSV en
  `benchmark/datos/` con fecha, entorno y huella del código; el de Raha
  agrega el SHA-256 de cada insumo, y el del tope de largo mide
  Jaro-Winkler con el mismo `p` que el paquete (el margen publicado para
  `max_largo_valor = 10000` era mayor que el real).
- El README muestra una captura del informe HTML de
  [`reportar()`](https://sebollin.github.io/lupa/reference/reportar.md),
  rehecha con `scripts/capturar-informe-html.R`. «El vacío por diseño» y
  «Marcos y modelos de calidad» empiezan por el ejemplo y dejan la
  explicación para después.
- La guía «Escala y duplicados aproximados» termina en los lotes sin
  pérdida y resume cada tope en una línea. El detalle de los topes y del
  aviso de tabla ancha pasa a «Motores y escala», y el de los hilos a
  «Evidencia y rendimiento».
- Las 6 guías que trae el paquete y los 10 artículos del sitio tienen
  frases más cortas, cifras en dígitos y listas donde había
  enumeraciones, con la misma información y el mismo código. Los
  artículos van en impersonal. `CONTRIBUTING.md` reúne las reglas de
  redacción de la documentación.
- Las cifras de los artículos que el paquete define (umbrales, motores
  de la matriz, dependencias, métricas, topes) se calculan al construir
  el sitio, no se escriben a mano. Al atarlas salieron 2 frases falsas
  en «Alcance y cobertura»: sin `bit64` el perfil de una columna
  `integer64` se detiene con un error, no deja 5 medidas en `NA`; y un
  documento sin su dígito verificador necesita 7 cifras, no 6. La tabla
  de motores del README nombra también PostgreSQL 9.3.
- El sitio tiene una versión en inglés de 4 guías («Guides in English»):
  *Getting started*, *Profiling a database*, *Engines and scale* y *From
  findings to metrics*. Viven sólo en el sitio, y
  `data-raw/comparar-guias.R` comprueba antes de construirlo que cada
  una tenga los mismos trozos, el mismo código y las mismas cifras en
  línea que su pareja en castellano.
- El logo y los íconos del sitio usan el hexágono regular: lados iguales
  y bordes a 30°. El anterior era más alto que ancho de la cuenta.

### Rendimiento

- Las tablas chicas se arman sin el costo por columna de
  [`data.frame()`](https://rdrr.io/r/base/data.frame.html), la detección
  de fechas no prueba los formatos que no pueden casar con ningún valor,
  y
  [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md)
  clasifica una sola vez los datos personales de la tabla que mide. Con
  la protección pedida, el barrido que decide qué campos guardan nombres
  de columna no intenta partir un valor sin coma, y la fila de una
  columna del perfil se arma sin pasar por `[.data.frame`. El pliegue
  con que la protección compara los valores protegidos con el texto
  publicado ya no arma su tabla de tres mil caracteres en cada llamada:
  un texto ASCII sólo baja la caja, y uno corto usa la parte del mapa
  que trae. Sobre la tabla de ejemplo de 13 filas,
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  tarda 0,11 s y
  [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md)
  0,21 s en una sesión ya iniciada, y 0,19 s y 0,34 s en la primera
  llamada de una sesión nueva. Con la protección pedida,
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  tarda 0,23 s y 0,37 s, y
  [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md)
  0,60 s y 0,78 s. Las cifras son de `benchmark/medir_costo_fijo.R` y
  quedan en `benchmark/datos/medir-costo-fijo.csv`.
- [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  sobre tablas anchas con muchas columnas iguales o de códigos de texto
  es varias veces más rápido. La búsqueda de casi duplicados del
  vocabulario no calcula la mitad de la matriz de distancias que no lee,
  y `columnas_duplicadas` publica un hallazgo por grupo (ver
  «Perfilado»). Las columnas iguales se buscan agrupándolas por una
  huella y comparando cada una con un representante, no par por par. Con
  500 filas y 1.000 columnas iguales, de 379 a 387 s pasa a 28 a 30 s
  (los 2 CSV fechados de `benchmark/medir_topes_valores_ancho.R` en
  `benchmark/datos/`).
- [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  repara una sola vez cada valor mal codificado: lo reparaban, por
  separado, el diagnóstico de la codificación y el armado de los
  hallazgos. En una columna de 100.000 valores distintos con mojibake
  tarda una cuarta parte menos.

### Requisitos

- R 4.2.0 o posterior. Las columnas `integer64` necesitan además bit64,
  desde la 4.0.5. Con bit64 anterior a 4.6.0,
  [`match()`](https://rdrr.io/r/base/match.html) de R iguala entre sí
  todos los valores negativos: `lupa` empareja esos valores por su
  texto, con su propio [`match()`](https://rdrr.io/r/base/match.html) y
  su `%in%`, y da el mismo perfil que con bit64 nuevo. Sin bit64 se
  niega con la condición `lupa_error_integer64` en lugar de publicar
  distintos, modas y medianas equivocados. Las pruebas de `integer64`
  corren todas con bit64 4.0.5 en R 4.2.0, y una prueba falla si alguna
  función de base que compara por debajo
  ([`merge()`](https://rdrr.io/r/base/merge.html),
  [`factor()`](https://rdrr.io/r/base/factor.html),
  [`setdiff()`](https://rdrr.io/r/base/sets.html),
  [`order()`](https://rdrr.io/r/base/order.html)…) recibe del paquete
  una columna `integer64`.

### Correcciones

- [`planificar_limpieza()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  no convierte un número escrito como texto que el perfil no lee: un
  teléfono como `099.123.456` entre importes con coma decimal, que el
  perfil deja fuera del resumen, hacía que el plan propusiera la
  conversión y
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  escribiera 99123456. Ahora la conversión queda `bloqueada`, como con
  cualquier valor que no responde al formato, hasta que se decida qué
  hacer con él. Con columnas iguales en las que algún nombre se repite
  en la tabla, el plan no propone acción —proponía dos `bloqueada` sin
  saber sobre cuál columna actuar— y el hallazgo queda en
  `hallazgos_sin_accion_por_columna_ambigua`, con el remedio.
- [`inferir_tipo()`](https://sebollin.github.io/lupa/reference/inferir_tipo.md)
  y
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  leen como número un importe con los miles agrupados (`1.234,56`,
  `1,234.56`, `12.500.000`) con la convención de la columna: quedaba
  `texto` y sin resumen, aunque la fila publicaba la convención, y la
  misma columna sin los puntos de miles se resumía. Si la columna aporta
  las dos convenciones, cada valor se lee con la que trae. Sin evidencia
  de convención —una columna de `1.234.567`— sigue como texto, y un
  primer grupo de miles que empieza con cero (`099.123.456`, la forma de
  un teléfono) no se lee como número en ninguna. El resumen lee sólo lo
  que la inferencia cuenta como número, también fuera de su muestra: lo
  demás —un teléfono, `0x1A`, `5.`— queda afuera y lo declara
  `n_valores_excluidos_resumen`. Un importe con moneda o unidad
  (`USD 1,234.56`, `12 kg`) sigue siendo un número escrito como texto:
  `numero_como_texto` lo señala y
  [`planificar_limpieza()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  lo convierte.
- La evidencia de `tipo_declarado_distinto` ya no dice que la conversión
  «no pierde ningún valor» cuando pierde algo: nombra el cero inicial de
  un código (`007`), la precisión, la convención sin decidir o las
  fechas de lectura ambigua, las mismas razones por las que el plan no
  convierte. `fecha_nacimiento_fuera_rango` y
  `fecha_fallecimiento_fuera_rango` cuentan las filas fuera de rango,
  que publicaban como `NA`, y su traza las nombra.
- [`detectar_formatos_fecha()`](https://sebollin.github.io/lupa/reference/detectar_formatos_fecha.md)
  reconoce la `t` y la `z` minúsculas de RFC 3339 y cuenta la fecha
  civil distinta en UTC de un `POSIXlt` como la de su `POSIXct` (daba
  0).
- [`validar_ci_uy()`](https://sebollin.github.io/lupa/reference/validadores_uy.md)
  completa con ceros la cédula guardada como número (`1236` es
  `00001236`, y daba `FALSE`) y rechaza el cuerpo `0000000`, el relleno
  de muchas planillas.
  [`validar_url()`](https://sebollin.github.io/lupa/reference/validadores_formato.md)
  rechaza la contrabarra y los invisibles de formato (U+200B, U+FEFF,
  U+200D, marcas de dirección): un escape de su clase de caracteres
  dejaba pasar `https://ejemplo.com\@otro.com`.
- Las relaciones aritméticas aditivas entre columnas con decimales fijos
  cuentan como rota una diferencia de medio cuanto o más mientras los
  valores tengan menos de 15 cifras significativas en ese cuanto: con
  centavos, importes de hasta 1e12; con enteros, hasta 1e14. Con la
  tolerancia relativa por omisión, `comision + neto = bruto` con 30
  filas rotas por centavos salía `ok` con 0 filas sobre importes de 1e8,
  y contaba 21 de 30 sobre importes de 1e6. Por encima de ese límite un
  decimal guardado no se distingue del redondeo de un texto de 15
  cifras: la tolerancia relativa manda y la evidencia dice cuánto
  tolera. Con más de la mitad de las filas rotas por un cuanto la
  identidad no se publica como sana: se descarta, se cuenta en
  `meta$aritmetica_columnas$identidades_descartadas_cuanto` y deja una
  fila en `cobertura_diagnosticos` con la relación y el motivo. En una
  suma, la tolerancia se mide también sobre los sumandos: `a = 1e9 + x`,
  `b = -1e9 + y`, `c = x + y` acusaba 16 de 300 filas sanas. La
  evidencia declara la cota. Una columna que varía menos que la
  tolerancia relativa de su magnitud —los sumandos de `1e11 + x` y
  `-1e11 + y`— se evalúa con la cota del cuanto si sus tres columnas
  guardan decimales fijos; si no, `cobertura_diagnosticos` dice qué
  relación reconocía la tolerancia y por qué no se publicó (antes se
  descartaba sin rastro desde 1e11). Una suma con un total calculado en
  R cuyos sumandos se cancelan (`0.30 - 0.29` no es el doble de `0.01`)
  conserva sus centavos: sobre importes de 1e6 a 1e10 sus filas corridas
  un centavo salían `ok`.
- Las proporcionalidades entre importes con decimales fijos cuentan los
  centavos: `iva = round(neto * 0.22, 2)` con 30 filas corridas uno o
  treinta centavos salía `ok` con 0 filas desde netos de 1e9, y sobre
  netos de 1e7 un producto sano acusaba 8 filas. Con la tolerancia por
  omisión, si la tolerancia relativa supera la mitad del cuanto de la
  columna redondeada, esa mitad, inclusiva, es la tolerancia de todas
  las filas, y en `k` cada cifra de más tiene que explicar al menos una
  fila más: una constante larga no se traga las filas rotas de los
  importes grandes, y un tipo de cambio largo no se trunca para acusar
  los importes grandes sanos; una fila rota suelta no paga una cifra —en
  un empate, la más larga gana sólo si las filas que agrega son de las
  de mayor magnitud—, y entre dos del mismo largo gana la que deja más
  filas justo en el empate del redondeo (`0.0725` y no `0.0724` en
  `round(cant * 0.0725, 2)`). La evidencia publica también la mediana.
  La columna redondeada se lee como respuesta:
  `pesos = round(dolares * 39.8734, 2)` se publica
  `pesos ~= dolares * 39.8734`, y `resp ~= base * 1.22` no se lee al
  revés con `0.8196...`; si las dos lecturas caben y la tolerancia de
  una es el doble o más que la de la otra, se comparan con la fina —una
  fila que sólo cae adentro con la gruesa no cuenta, y las cifras de la
  constante se cuentan en la fina—. Con centavos llega a importes de
  1e12, como la identidad. Un neto y un iva redondeados por separado
  cuentan como discrepantes las filas donde el iva no es el redondeo del
  neto guardado. La que la tolerancia relativa reconoce y ninguna
  resolución explica se descarta, se cuenta en
  `meta$aritmetica_columnas$proporcionalidades_descartadas_cuanto` y
  deja una fila en `cobertura_diagnosticos`; si la resolución de alguna
  de las dos columnas es compatible con la relación, se publica con la
  tolerancia relativa.
- El cuanto de una proporcionalidad es la resolución del redondeo que la
  columna muestra, no la potencia de diez de sus decimales: una
  respuesta redondeada a múltiplos de 0,05 —100 filas sanas con residuo
  de hasta 0,024— se descartaba porque la cota quedaba en medio centavo,
  y con 0,25, 0,5, 5 o 25 no se publicaba nunca. La resolución se mide
  sobre los valores distintos y sin el cero: primero la de todos y, si
  con ella no alcanza el criterio, la de al menos el 90 % de las filas,
  y sólo si esa retícula no se explica por azar —contado en registros
  distintos: un registro repetido cuenta una vez, y cien importes que el
  redondeo junta en cinco valores cuentan cien—: unas filas rotas fuera
  de ella no la hacen caer —tampoco cuando son las únicas con más
  decimales que las demás—, y un valor que no es múltiplo de la
  resolución cuenta como discrepante aunque su residuo quede debajo de
  medio cuanto. Las identidades siguen con la potencia de diez de sus
  decimales, que entre valores de una misma retícula separa igual lo
  sano de lo roto.
- Un producto redondeado con respuestas chicas frente a su cuanto —un
  iva a centavos sobre netos de 10 a 1.000, o una respuesta a 0,05 de
  unos miles—, que la tolerancia relativa no reconocía, se lee con la
  mitad del cuanto si hay al menos 20 bases y 20 respuestas distintas y
  la relación explica más filas que la moda de la respuesta. Sin esas
  dos condiciones, entre columnas independientes con decimales fijos se
  publicaban proporcionalidades espurias (una binaria «era» la mitad de
  una columna casi siempre 1; una base estrecha «explicaba» la moda de
  la respuesta); con ellas, en las tablas de `datasets` y las del
  paquete no aparece ninguna relación nueva.
- Una proporcionalidad se sostiene en las filas que distinguen la
  constante: con `x` e `y` en cero en 180 de 200 filas y sin relación en
  las otras 20 se publicaba `x ~= y * 0.095` `sospechoso`, con las 20
  filas que podían decir algo todas en contra; lo mismo con 180 filas en
  un mismo par de valores. Ahora tiene que alcanzar el criterio en las
  filas con base distinta de cero, donde el par más repetido pesa a lo
  sumo una de cada diez; una relación real con muchos ceros, como un iva
  sobre netos en cero, se sigue publicando, y una con más de una fila de
  cada diez rota entre las que no son cero no se publica. La que alcanza
  el criterio sin ese soporte se cuenta en
  `meta$aritmetica_columnas$proporcionalidades_descartadas_soporte`,
  también cuando una identidad entre las mismas columnas la vuelve
  redundante.
- Una relación cuya constante es la inversa de un número corto se lee
  con la división: `y = round(x / 7, 2)` se publica `y ~= x / 7` y no
  `y ~= x * 0.143`, que acusaba dos filas sanas, y `y = round(x / 3, 2)`
  con una sola fila grande, `y ~= x / 3` y no `0.3334`, que acusaba la
  grande sana o callaba la rota. La recíproca cuesta las cifras de su
  forma corta. Con las tolerancias de las dos lecturas parecidas,
  `y = round(x / 1.105)` en enteros se lee `y ~= x / 1.105` y no
  `x ~= y * 1.105`, que acusaba las filas sanas cuyo residuo cae entre
  las dos tolerancias (lo mismo con 1,09, 1,18 y 1,22), y
  `y = round(0.9 * x)` en enteros, `y ~= x * 0.9`: las filas que R
  redondea al par quedan en el medio cuanto y no se acusan. Una
  constante truncada que deja afuera filas sanas por un pelo ya no gana
  el empate a la entera: `y = round(x / 1.609344)` se lee con `0.62137`
  y no con `0.6214`, que acusaba dos sanas y callaba la rota, y
  `round(x / 0.9144, 2)` con `0.9144`. Con una tolerancia el doble de la
  otra, una fila corrida un cuanto ya no pasa por empate del redondeo:
  `y = x / 10` con tres filas corridas cinco centavos las acusa. En
  magnitudes angostas los datos pueden no distinguir una constante larga
  de una recíproca corta (`0.012345` de `1/81`, `0.393701` de `1/2.54`):
  gana la corta y puede acusar una fila sana.
- Una conversión que el plan no puede ejecutar dice cuántos valores no
  se leen: `n_no_reversibles` publicaba 0 al lado de un perfil que
  contaba los valores que la conversión dejaría en `NA` (un teléfono
  entre importes, `0x1A`, una columna `raw`), y su motivo cerraba con
  «se conserva como acción destructiva no recomendada» también sobre una
  acción `bloqueada` o no destructiva. Ahora termina con el estado:
  bloqueada, o lista sin activar hasta configurarla.
- [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  ya no aborta el plan entero cuando una acción de nombres no
  corresponde a los datos (un perfil con dos `x` y datos con una): la
  registra `fallida` con su motivo y sigue con las demás, como toda
  acción `lista` que falla; y el plan, con los datos, la bloquea antes.
  Una columna de nombre vacío que falta en los datos bloquea su grupo de
  columnas iguales. El lector de las columnas de un hallazgo usa la
  trazabilidad antes que el texto: una relación entre `a` y `b` ya no se
  confunde con una columna llamada `a,b`; un hallazgo de una columna sin
  nombre ya no se llama «de la tabla», y uno de varias columnas con una
  sin nombre va a la lista de columnas no identificables. Una acción
  cuyos parámetros no tienen la forma que espera —un vector, `NULL`—
  queda `fallida` con ese motivo, no con un error de R.
- Toda acción del plan sobre una columna que no está en los datos, y las
  de `columnas_duplicadas` cuando una columna del grupo no está en el
  perfil, quedan `bloqueada` con el motivo: con un perfil de otra
  versión de la tabla salían recomendadas y
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  las registraba `fallida`.
- El plan ya no declara un hallazgo de varias columnas —una relación
  aritmética en `neto,iva,total`, una de orden en `inicio,fin`— como de
  «columna ambigua» con el motivo «el nombre de columna se repite en la
  tabla», que era falso, también para las relaciones `ok`. Uno así va a
  `hallazgos_sin_accion` con su razón, nombrando sus columnas; un `ok`
  no entra a ninguna lista sin acción; uno de la tabla ya no habla de
  «esta columna»; y una columna que no está en el perfil lo dice en vez
  de decir que se repite.
- [`detectar_claves()`](https://sebollin.github.io/lupa/reference/detectar_claves.md)
  con muchas copias de un identificador ya no arma las combinaciones que
  contienen una clave simple: con 100 copias tardaba 36 s y con 1.000
  [`combn()`](https://rdrr.io/r/utils/combn.html) no entraba en memoria;
  ahora 0,2 s y 6 s, con la misma salida.
- [`detectar_dependencias()`](https://sebollin.github.io/lupa/reference/detectar_dependencias.md)
  toma la muestra de una fila por tramo de la tabla, en una posición que
  sale de un hash determinista del tramo, y no a paso fijo: el paso fijo
  se alineaba con un panel mensual y tomaba sólo dos meses de cada doce.
  Sigue siendo la misma en cada corrida, sin azar.
- `desviacion_benford` dice si la desviación la producen los faltantes
  disfrazados que no se declararon, con la prueba sin ellos: 200 valores
  `999` entre 4.000 importes daban p = 1e-45, y sin ellos p = 0,22.
- Con `sentinelas_numericos` declarado, `valor_concentrado` deja afuera
  lo declarado, como el resumen: publicaba como moda el `-99` que el
  resumen excluía.
- [`detectar_dependencias()`](https://sebollin.github.io/lupa/reference/detectar_dependencias.md)
  no publica un par cuyo determinante no acierta más filas que la moda
  del dependiente (con un `estado` al 99,66 % salían cinco dependencias
  que no decían nada), y lo que encuentra en la muestra lo recalcula
  sobre la tabla completa: una muestra alineada con la estructura de los
  datos publicaba 0,996 de cumplimiento donde la tabla da 0,899.
  [`detectar_relaciones()`](https://sebollin.github.io/lupa/reference/detectar_relaciones.md)
  calcula las coberturas sobre las columnas completas (con una muestra
  alineada publicaba 1 donde era 0,5) y `muestra` ya no recorta.
  [`clasificar_variables()`](https://sebollin.github.io/lupa/reference/clasificar_variables.md)
  cuenta `n_niveles_observados` sobre la columna entera también sin
  perfil, y `meta$aritmetica_columnas` se publica también cuando la
  única identidad candidata se descarta.
- La identidad de filas ya no desborda en R anterior a 4.6. Con dos o
  más columnas de decenas de miles de valores distintos,
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  con `conservar_primera_duplicada` podía borrar filas legítimas (23.673
  de 60.100 en una tabla con 200 repetidas), y `EntidadDuplicada`,
  [`referencial()`](https://sebollin.github.io/lupa/reference/referencial.md)
  y las acciones de duplicados contaban grupos equivocados. Una matriz o
  una tabla anidada como columna se aplana para esa identidad, como en
  el perfil.
- [`medir()`](https://sebollin.github.io/lupa/reference/medir.md) ya no
  se cae con una columna lista —lo que un motor devuelve para una
  columna binaria— cuando una métrica no puede producir medidas: la
  métrica queda `no_medible`. Una tabla anidada, una matriz de listas o
  un entorno en una celda tampoco la hacen caer, y
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  ya no publica más filas completas que filas con una matriz de listas.
- `NoNulo` compara `valores_nulos` con la misma normalización que
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md):
  sin los blancos de los bordes y sin distinguir mayúsculas. Una celda
  de solo blancos o un tabulador cuentan como nulos para los dos.
- [`agregar()`](https://sebollin.github.io/lupa/reference/agregar.md) de
  `instanciaEntidad` a `entidad` conserva la instancia en el nombre
  (`agregada:ratio:ClaveDuplicada@t.a.b`): dos claves compuestas de la
  misma tabla ya no se funden en una sola fila con un resultado
  mezclado. De `instanciaAtributo` a `atributo`, dos instancias de una
  métrica sobre la misma columna llevan la instancia en el nombre solo
  en ese caso. Más arriba, el nombre conserva la instancia que traen
  todas las partes, y
  [`agregar()`](https://sebollin.github.io/lupa/reference/agregar.md) se
  niega a promediar dos instancias de una misma tabla o columna, que la
  harían pesar doble, y dice cómo seguir.
- [`medir()`](https://sebollin.github.io/lupa/reference/medir.md) arma
  su tabla de medidas de una sola vez, sin una tabla intermedia por
  métrica: sobre una tabla de 80.764 filas y 153 columnas de texto con
  100 métricas, bajó de 133 s a 56 s y su pico de memoria de 4,9 GB a
  3,5 GB, que es del orden de la tabla de medidas que devuelve (8
  millones de filas).
- En
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  con `universo = "tabla_completa"`, el desvío de las columnas de SQL
  Server y de `double precision` de PostgreSQL se calcula en lotes,
  centrado en la media que ya trajeron los básicos, y no en una consulta
  por columna. Sobre una tabla de un millón de filas y 27 columnas
  numéricas, el desvío pasó de 27 consultas a 2 y de 1,42 millones de
  lecturas lógicas a 105 mil en SQL Server, con las mismas cifras. En un
  motor que lee del disco, cada consulta de desvío recorría la tabla
  entera.
- El desvío de una columna cuyo mayor valor absoluto queda fuera de
  `[1e-150, 1e150]` se calcula sobre sus valores divididos por una
  potencia de dos y centrados en su propia media, en los cinco motores y
  en
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md).
  Cerca del máximo del doble (±1,8e308), SQL Server, MySQL y MariaDB
  dejaban el desvío en `NA` sin avisar y
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  publicaba `Inf`; con valores del orden de `1e-160` todos perdían
  cifras (error de hasta 7e-4), con `1e-200`
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  publicaba `0`, y en PostgreSQL 16, por encima de `1e150`, el desvío
  pasaba por un `numeric` de 15 cifras (error de 4e-5). Ahora queda a
  menos de 1e-14 de la cifra exacta, o `no_disponible` con su falla y el
  aviso. Las columnas de magnitud común conservan la consulta y la
  cifra.
- En MySQL y MariaDB, el desvío de una columna con media entre `1e65` y
  `1e150` perdía cifras (error de hasta 9e-5): el centro se escribía
  como un decimal de más de 65 cifras. Y cuando la suma desbordaba,
  MySQL publicaba la media en `0` y MariaDB en `NA`, sin avisar; ahora
  la media también se calcula escalada.
- Con `RMySQL`, un perfil ya no suelta decenas de avisos del controlador
  (`Decimal MySQL column imported as numeric`): lupa pide en el SQL el
  tipo que lee, con las mismas cifras. Un `error while fetching rows`
  del controlador cuenta como falla de la consulta y no como un
  resultado vacío.
- En MySQL y MariaDB, un `DECIMAL` con valores de 2^53 o más ya no
  publica mínimo, máximo, media, mediana ni desvío con cifras falsas
  (`12345678901234567168` por `12345678901234567890`): quedan
  `no_disponible` con su motivo, como en PostgreSQL y SQL Server. Con
  `metricas` explícitas, ese motivo decía «no se pidió».
- La moda de una columna binaria se publica como su largo y su MD5
  (`400:63f9…`), la misma representación que usa la muestra, en
  minúsculas en todos los motores; la corroboración ya no la marca
  `no_corroborada`, y en el perfil de la muestra la columna figura como
  `blob`. Con `universo = "muestra_motor"`, una columna `char(n)` de SQL
  Server ya no publica la moda con los espacios de relleno.
- Una muestra que el tope de bytes deja en cero filas publica
  `filas_obtenidas = 0` y el aviso dice cero filas, no `NA`. Con
  `TABLESAMPLE` o `RANDOM()`, `meta$orden_muestra` declara que
  `orden_muestra` no gobierna la selección.
- Una moda de frecuencia 1 sobre dos o más valores ya no se publica
  cuando `n_distintos` no se midió —no se pidió, o su consulta se cortó
  por tiempo—: ningún valor se repite.
- Con `universo = "muestra_motor"`, un `max_consultas` chico ya no hace
  abortar el perfil. Con valores de 1 a 12, según el motor, la corrida
  terminaba en error: el presupuesto se agotaba al leer el esquema, o al
  contar la tabla que `TABLESAMPLE` necesita para escribir su
  porcentaje. Ahora degrada y lo declara en `meta$consultas$agotado`,
  con las métricas que no entraron como no calculadas, la cobertura y el
  aviso.
- Con un tope de bytes bajo, la muestra ya no queda vacía por una cota
  que no es la real: para `text` o `bytea` sin largo declarado se
  estimaban unos 125 KB por fila, y con `max_bytes_muestra = 100000`
  sobre filas de 3,7 KB llegaba una. Ahora se lee una fila, se mide lo
  que ocupa y se sigue en bloques sin pasar el tope —en ese caso, unas
  25 filas—, y `meta$muestreo$filas_por_bytes_fuente` lo declara.
- Con `universo = "muestra_motor"`, el desvío se pide centrado en la
  media de las mismas filas y en la misma consulta: una relación
  derivada sobre la muestra calcula esa media con una ventana
  (`AVG(x) OVER ()`). Sin centrar, en SQL Server unos montos de un
  millón daban el desvío con un error de 2,3e-3, y en PostgreSQL 16
  valores casi constantes, de 5e-3; en MySQL y MariaDB pasaba también
  con `metricas = "desvio"` en `tabla_completa`. Esa misma evaluación de
  la muestra da las filas obtenidas, decide el reintento y entra en los
  agregados: con `TABLESAMPLE SYSTEM`, algunas corridas dejaban la media
  y el desvío no disponibles mientras declaraban 300 filas obtenidas.
- El desvío extremo se escala aunque no se pidan los básicos ni se
  publiquen los valores (`incluir_valores = FALSE`), y también cuando el
  rango es tan chico que sus cuadrados caerían en subnormales. Antes
  MariaDB llegaba a publicar `1.7976931348623157e+308` como desvío y
  MySQL una media de 0. Con un solo valor válido, el desvío es
  `no_aplica` y no dispara un repliegue.
- En SQL Server, la media de una columna cuya suma desborda, y en los
  cinco motores la mediana de dos centrales enormes, se calculan
  escaladas en lugar de quedar no disponibles; MySQL publicaba esa
  mediana en 0.
- Con `bloque_filas`, el desvío y la media de valores extremos ya no
  salen `Inf`, `0` ni `NA` como calculados: el estado se reescala por
  una potencia de dos cuando llega un bloque que la escala vigente no
  cubre. La moda de una columna binaria también sale en esa vía, como
  largo y MD5, y una columna `image` de SQL Server publica su moda.
- Sin el paquete opcional `stringdist`, el diagnóstico de proximidad del
  vocabulario deja una sola fila de cobertura por columna, la que dice
  que falta el paquete. Antes agregaba otra que hablaba de un
  presupuesto agotado («se comparó entre sí a las 0 primeras») y
  recomendaba subir `max_trabajo_vocabulario`, que no arreglaba nada.
- Con `bloque_filas` y un controlador sin lectura incremental demostrada
  —DuckDB, o uno que no está en la matriz—, el perfil sigue sin caer en
  `dbGetQuery()`, pero ahora lo avisa (`lupa_aviso_muestra_motor`):
  antes todas las métricas quedaban `no_disponible` y el motivo solo
  estaba en la cobertura.
- Con `universo = "muestra_motor"`, `estado` y `error_esperado` se
  deciden por métrica y con la misma regla en las dos vías, como dice la
  ayuda. Antes, con `bloque_muestra = "solo_agregados"`, los distintos y
  la mediana de la muestra salían `error_esperado = "no_aplica"`, lo que
  se publica cuando no hubo muestreo; y con `"con_muestra"` todas las
  métricas salían `no_estimable` —también la media y los conteos— y los
  estadísticos `observado_muestra` en vez de `estimado`. Los valores no
  cambian.
- Los mensajes, avisos, evidencias e informes concuerdan en número («1
  fila», «1 valor») en todo el paquete, llevan sus tildes y dan las
  indicaciones en forma impersonal («revisar», «aumentar») en lugar de
  «usted». Los valores que el paquete publica como dato —estados,
  motivos codificados, unidades, las marcas de protección y las clases
  de consulta del plan— no cambian.
- [`n_filas()`](https://sebollin.github.io/lupa/reference/accesores_perfil.md)
  de una colección devuelve el vector con el nombre de cada tabla.
- El aviso de tabla ancha proyecta con 5.000 celdas por segundo, por
  debajo de todas las mediciones de `benchmark/medir_referencias.R`; los
  10.000 de antes eran más rápidos que lo medido (unas 5.200 con 50
  columnas), así que la espera anunciada se quedaba corta.
  `meta$costo_tabla_ancha$fuente` nombra los 2 guiones que la sostienen:
  ese y `benchmark/medir_topes_valores_ancho.R`, con columnas iguales de
  códigos de texto.
- La ayuda de `estrategia` en
  [`detectar_duplicados_aproximados()`](https://sebollin.github.io/lupa/reference/detectar_duplicados_aproximados.md)
  dice exactamente cuándo `"auto"` pasa a LSH (más de 10.000 filas,
  `muestra = Inf` y `max_pares` de 50.000.000 o más), y el aviso de LSH
  ya no llama «piso» a una referencia de la comparación aislada.
- Con `bloque_filas`, las columnas binarias se leen como largo y MD5,
  igual que en la muestra: con RMySQL el controlador ya no las trunca
  (un aviso por fila, y largos y distintos falsos), y en PostgreSQL, SQL
  Server y MariaDB los distintos y los largos dejan de quedar no
  disponibles.
- La moda de un entero de 2^53 o más que el controlador entrega como
  doble —en DuckDB `BIGINT`, `UBIGINT`, `HUGEINT` y `UHUGEINT`, y con
  RMySQL— ya no sale con cifras falsas (`1234567890123456768` por
  `1234567890123456789`): se pide como texto exacto, también con
  `bloque_filas`. En DuckDB, un `UHUGEINT` de esa magnitud ya no publica
  mínimo, máximo, media ni mediana falsos, y la mediana de un `HUGEINT`
  cerca de su tope, cuya consulta de básicos desborda en el motor, queda
  no disponible en vez de publicarse como un doble.
- Con `bloque_filas`, una columna de un solo valor o vacía ya no publica
  `NA` como calculado: el desvío queda `no_aplica` y las métricas de una
  columna vacía, `sin_valores`. Y con RMariaDB un `bigint unsigned`
  mayor que 2^63, que el controlador entrega dado vuelta a negativo, ya
  no se publica como calculado: queda no disponible con su motivo.
- En MariaDB, la mediana de valores extremos ya no sale `100000000` o
  `0` como calculada.
- La moda de un decimal de 2^53 o más ya no sale con cifras falsas
  (`12345678901234567168` por `12345678901234567890`): se le pide al
  motor como texto exacto en PostgreSQL, SQL Server, MySQL, MariaDB y
  DuckDB. Con `incluir_valores = FALSE`, el motivo de precisión de esas
  columnas ya no se reemplaza por uno de privacidad.
- En PostgreSQL, un `NaN` en la columna ya no deja el mínimo, el máximo,
  la media y el desvío sin calcular: se miden sobre los finitos, como en
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md).
  Con el presupuesto agotado, `n` queda `no_disponible` con su motivo y
  no `NA` como calculado.
- En R anterior a 4.6, [`match()`](https://rdrr.io/r/base/match.html)
  sobre fechas era cientos de veces más lento, y una columna `Date`
  hacía tardar minutos el perfil: 100.000 fechas pasaron de 171 s a 1,3
  s en R 4.5.2. `Date`, `POSIXct`, `difftime`, los factores e
  `integer64` se comparan por una clave sin clase, con el mismo
  resultado.
- Los valores de texto de más de `max_largo_valor_vocabulario` (10.000
  caracteres o bytes) quedan fuera solo de las operaciones textuales
  caras —normalización, patrones, reconocedores de datos personales,
  casi duplicados—, y la cobertura lo declara con
  `texto_largo_no_evaluado` y una fila por diagnóstico afectado, para
  que
  [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  diga `no_evaluado` y no `resuelto`. Los conteos, la inferencia de
  tipo, los blancos, los centinelas y las dependencias siguen leyendo el
  valor entero. Sobre 700 filas de cuatro columnas de 14 KB, el perfil
  pasó de 23 s a 5 s.
- Un nombre de columna con coma ya no rompe la traza: los hallazgos de
  pares de columnas llevan las columnas como vector en
  `trazabilidad$columnas`, y la cobertura en una columna `columnas`. Una
  clave con un nombre así se pide con un vector.
- [`cobertura_analisis()`](https://sebollin.github.io/lupa/reference/cobertura_analisis.md)
  acepta el resultado de
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md):
  analiza la muestra y dice que la cobertura es de la muestra; con
  `bloque_muestra = "solo_agregados"`, usa el resumen de la tabla.
- Con `universo = "muestra_motor"`, los topes de bytes y de celdas
  (`max_bytes_materializacion`, `max_bytes_muestra`,
  `max_celdas_muestra`) mandan antes de leer. Cada `dbFetch()` se pide
  con un tamaño máximo de fila conocido de antemano: los textos de más
  de `max_largo_valor_vocabulario` y las columnas binarias (`bytea`,
  `varbinary`, `image`, `blob`) se piden como largo y resumen MD5, con
  los distintos, los duplicados, los faltantes y los largos exactos. Si
  el presupuesto se agota, se conserva lo que entró. Antes, una columna
  binaria o de textos largos podía traer varios GB a R antes de mirar el
  tope.
- Una muestra del motor que vuelve corta se reintenta una vez, con
  `BERNOULLI` en PostgreSQL o una fracción mayor por bloques, sin
  ordenar la tabla entera; el aviso sale solo si la muestra final sigue
  corta o la recortó un tope.
- Las consultas pedidas que el motor rechaza o cancela quedan en
  `resumen_tabla$meta$consultas$fallas` y en la cobertura como
  `degradado`, con un aviso de clase `lupa_aviso_muestra_motor` que
  nombra ese camino completo (antes decía `meta$consultas$fallas`, que
  sobre el resultado da `NULL`); las consultas internas del paquete
  (capacidades, catálogo, configuración) no avisan. La muestra del motor
  publica también sus tiempos, sus bytes y el tope que mandó.
- Por JDBC, SQL Server se reconoce como motor por los metadatos de la
  conexión.
- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  avisa (`lupa_aviso_costo_dbi`) antes de recorrer con agregados una
  tabla que el catálogo estima en 100 millones de filas o más, y sugiere
  `universo = "muestra_motor"`.
- La mediana de MariaDB ya no sale de `PERCENTILE_CONT`, que ese motor
  devuelve con 10 decimales y un tope en 1e8: con
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  por omisión, una columna de montos del orden de 1e12 publicaba 1e8,
  una de valores del orden de 1e-12 publicaba 0 y un doble común perdía
  desde el décimo decimal, todo como `calculado`. La prueba de capacidad
  del percentil exige ahora que vuelvan todas las cifras, y MariaDB
  calcula la mediana por columna (tabla completa) o con la CTE de
  ventanas (muestra), como MySQL. Vale también con
  `estrategia_mediana = "aproximada_motor"` y con RMySQL contra un
  servidor MariaDB.
- Con `universo = "muestra_motor"` y
  `bloque_muestra = "solo_agregados"`, la mediana sale en MySQL, en un
  `float8` de PostgreSQL y en una columna con valores extremos de
  cualquier motor: la calcula la CTE de ventanas sobre la misma muestra,
  como con `con_muestra`. La consulta de prueba de esa CTE usaba una
  construcción que MySQL rechaza.
- Con `metricas` sin la cuenta de valores válidos, la mediana de la
  tabla completa cuenta esos valores en una consulta propia y sale igual
  que con todas las métricas. Con `dialecto = "portable"`, que no tiene
  salto de filas, sale de la CTE de ventanas si el motor la acepta.
- Ningún registro de
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  afirma un valor ausente: un estado `calculado`, `estimado` u
  `observado_muestra` con el valor en `NA` pasa a decir por qué falta.
  Es `sin_valores` si la columna está vacía (en la muestra,
  `no_disponible` con `muestra_inestable:sin_valores_validos`), y
  `no_aplica` para una métrica numérica sobre una columna que no lo es,
  para el desvío de menos de 2 valores y para la moda de una columna sin
  repetidos (en la muestra, `no_disponible`, porque la tabla puede tener
  moda).
- En SQL Server, la mediana de un `decimal` con 36 cifras de precisión o
  más ya no pierde decimales: `AVG(valor * 1.0)` recortaba la escala a
  6, y en un `decimal(38,7)` la mediana de 0,0000001 y 0,0000003
  salía 0. Con compatibilidad menor que 110, sin `PERCENTILE_CONT`, ese
  era el camino de todo `decimal`. Ahora el motor suma las una o dos
  centrales en el tipo de la columna, y R divide esa suma por cuántas
  son: la mediana es el doble más cercano de la exacta. Convertirlas a
  doble en el servidor la dejaba a un ulp, y promediar en R el doble de
  cada central tampoco es exacto (la de 0,10 y 0,20 daba
  0,15000000000000002). Lo mismo en MySQL y MariaDB, donde
  `AVG(valor * 1.0)` necesita una cifra de escala más que la columna y
  en la escala máxima del motor (30 y 38) se recortaba: la mediana de
  1e-30 y 2e-30 salía 2e-30.
- En PostgreSQL 9.3 con `dialecto = "portable"`, y en la muestra con la
  subconsulta escalar, la mediana de una cantidad par de `float8`
  coincide con [`median()`](https://rdrr.io/r/stats/median.html):
  difería en 1 ulp en 427 de 3.000 pares. Usa el mismo promedio que la
  vía de dos consultas.
- En
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
  una errata de texto (`Montevideo`/`Montevido`) ya no queda callada
  porque la misma columna tenga una familia de códigos numerados con
  frecuencias desparejas. La familia sigue declarando que el diagnóstico
  no aplica a las formas con números; los grupos sin números se juzgan
  con el mismo límite y contra el mismo vocabulario entero de la
  columna: salen igual que si la familia no se encadenara.
- La búsqueda de casi duplicados del vocabulario ya no depende de que la
  columna tenga, antes de una pareja, dos formas que se normalizan igual
  (`ALFA` y `Alfa`). Con una de esas clases delante, el filtro de marcas
  de formato leía otro par: en una columna de horas publicaba como casi
  duplicados pares `a.m.`/`p.m.` que tiene que descartar y perdía el
  hallazgo real; la fila de cobertura «N grupos de formas cercanas no se
  formaron…» desaparecía, y el diagnóstico de variantes equifrecuentes
  nombraba formas que no son pareja. Sin esas clases, o con la clase
  después de la pareja, la salida es la misma.
- En
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
  una pareja cercana cuyas formas normalizadas empatan en frecuencia ya
  no queda sin declarar porque uno de sus lados junte grafías que se
  normalizan igual (`Montevideo` y `MONTEVIDEO`, 25 cada una, contra
  `Montevido`, 50). Se publicaba sólo el grupo de esas grafías, y la
  pareja no aparecía en la fila de cobertura «N grupos de formas
  cercanas no se formaron…» ni, con
  `variantes_equifrecuentes_vocabulario = TRUE`, como hallazgo. Ahora se
  declara igual que sin esas grafías, y el grupo equifrecuente las lista
  todas con su frecuencia; su asimetría es la de las formas normalizadas
  (`MONTEVIDEO` 10 y `Montevideo` 40 contra `Montevido` 50 da 1, no 5).
- En
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
  una pareja que `casi_duplicados_vocabulario` ya publica no se cuenta
  además en la fila de cobertura «N grupos de formas cercanas no se
  formaron…», ni sale otra vez como
  `variantes_equifrecuentes_vocabulario` con el detector encendido. Con
  los valores por omisión pasaba en el borde: `Montevideo` (50) contra
  `Montevido` (25) tiene asimetría 2, que llega al piso de
  `min_asimetria_vocabulario` y no pasa el tope de
  `max_asimetria_equifrecuente_vocabulario`, y la salida publicaba la
  pareja y decía a la vez que no se había formado. Lo mismo con las
  variantes de igual frecuencia de un grupo publicado (`Zona B` …
  `Zona O` alrededor de `Zona A`). Lo que el piso de asimetría deja
  afuera se sigue contando. Y la cantidad de pares que esa fila declara
  («Se identificaron M pares cercanos…») es la de los grupos que cuenta:
  sumaba también los de los grupos ya publicados y los de las cadenas
  que el tope de asimetría o el límite del vocabulario dejan afuera.
- En
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
  cada par cercano del vocabulario se declara una sola vez también
  cuando el grupo de formas cercanas toca, por otra de sus formas, un
  grupo que `casi_duplicados_vocabulario` publica. Con `Montevideo`
  (100), `Montevido` (50) y `Montividoo` (50) se publicaba \[Montevideo
  / Montevido\] y la fila de cobertura decía a la vez «1 grupo de formas
  cercanas no se formó… Se identificaron 2 pares», contando esa misma
  pareja; con `variantes_equifrecuentes_vocabulario = TRUE` la pareja
  salía otra vez dentro de \[Montevideo / Montevido / Montividoo\].
  Ahora la fila cuenta 1 par y el grupo equifrecuente es \[Montevido /
  Montividoo\]: la forma que comparten se nombra en los dos grupos y
  cada uno declara sus pares. Un par que quedaba sin declarar porque la
  pareja publicada llevaba la asimetría del grupo por encima de
  `max_asimetria_equifrecuente_vocabulario` ahora se cuenta, y dos
  grupos que sólo se tocaban por una pareja publicada salen separados.
  Los grupos de `casi_duplicados_vocabulario` no cambian.
- En la fila de cobertura de `proximidad_vocabulario`, los pares
  cercanos que forman cadenas cuya asimetría de punta a punta supera
  `max_asimetria_equifrecuente_vocabulario` se declaran aparte: con
  `Montevideo` (25), `Montevido` (20) y `Montividoo` (10), a 1,25 y 2 de
  a pares y a 2,5 de punta a punta, la fila dice «…2 pares cercanos, con
  asimetría \<= 2.0 entre ellos, forman cadenas cuya asimetría de punta
  a punta supera 2.0 y no se agrupan». Antes no se declaraban en ningún
  lado. El tope por grupo no cambia.
- La mediana de una columna entera o decimal con valores de 2^53 o más
  se decide por su valor y no por la columna, con la misma regla en los
  siete motores: con una cantidad impar se publica si la central queda
  por debajo de 2^53 (la de `{1, 2, 2^63 - 1}` en `BIGINT` es 2, y
  quedaba `no_disponible`); con una par, si las dos centrales quedan
  entre -2^52 y 2^52, lo que en la tabla completa cuesta una consulta
  más. En DuckDB, la de un `HUGEINT` cerca de su tope con una cantidad
  par ya no sale del promedio de dos dobles redondeados (2,5 por 2). La
  misma regla siguen
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  sobre `integer64` o sobre enteros escritos como texto,
  `perfil_muestra` y la muestra del motor, que tienen las centrales a la
  vista: la corroboración ya no acusa una divergencia entre el resumen
  SQL, que publicaba la mediana, y la muestra, que la negaba por la
  columna.
- En DuckDB, la mediana de un `DECIMAL` ya no se trunca a la escala de
  la columna: la de 1,00 y 1,01 en `DECIMAL(10,2)` salía 1,00.
- En PostgreSQL, la mediana de una cantidad par cuyas centrales distan
  más de 2^53 ya no se publica con el redondeo de `PERCENTILE_CONT` (-1
  por -0,5).
- Con `bloque_filas` en SQLite, una columna `INTEGER` cuyos primeros
  bloques entran en 32 bits y otros no ya no cuenta mal `n_distintos`,
  la moda ni la mediana (`{1, 2, 3e9, 3e9}` daba 4 distintos, ninguna
  moda y mediana 0,5).
- En SQL Server con compatibilidad 110 o más, el desvío de un
  `decimal(38, s)` ya no sale mal cuando la media termina en la mitad de
  la última unidad: `{1, 2, 3, 4}` en `decimal(38,0)` daba 1,8257 por
  1,2910.
- Con `bloque_filas`, y por la muestra del motor, el desvío de un
  decimal que el doble no representa ya no sale de esos dobles: un
  `numeric(18,2)` de 5e14 con desvío 3 daba 3,1115 por 3,1047, y con la
  muestra leída en R (`bloque_muestra = "con_muestra"`) se publicaba
  movido en una parte en 300. Por la tabla completa y por bloques, el
  motor suma en el tipo de la columna, y devuelve como texto, la columna
  y los cuadrados de sus diferencias con la media escrita en su escala,
  y R saca el desvío exacto: es el doble más cercano. Con la muestra
  leída en R sale del texto de cada valor, que la muestra ya traía. Por
  la muestra del motor con `bloque_muestra = "solo_agregados"` sale de
  las mismas sumas, pedidas en la sentencia de los agregados. Un decimal
  de escala 0 con valores por debajo de 2^53 se publica en todas las
  vías: ahí los dobles son los valores, y la escala la dicen los
  catálogos de PostgreSQL, MySQL, MariaDB, DuckDB y SQL Server, que
  ahora publica la precisión y la escala de un decimal (`decimal(18,0)`
  y no `decimal`).
- Con `bloque_filas` y con la muestra leída en R, la media y la mediana
  de un decimal que el controlador entrega como doble son el doble más
  cercano de las del decimal, y no las de esos dobles: la de 0,0001 y
  0,0002 daba 0,00015000000000000001, a un ulp en 14 de 112 medias y 9
  de 112 medianas de SQL Server y en 4 y 2 de 46 de PostgreSQL, MySQL,
  MariaDB y DuckDB, y con valores de hasta 1e12 con seis decimales que
  se cancelan, una media por bloques de `numeric(20,6)` en PostgreSQL
  quedaba a 1.447 ulps. Por bloques el motor suma la columna en su tipo,
  en una consulta para todas las columnas decimales, y devuelve como
  texto las dos centrales cuando caen en dobles distintos (una consulta
  ordenada por columna; `money` de SQL Server siempre, porque odbc no lo
  lee al doble más cercano). La muestra leída en R ya traía cada decimal
  como texto.
- La media y el desvío de un decimal por la tabla completa son los
  dobles más cercanos de los exactos. MySQL, MariaDB y SQL Server
  promediaban el doble de cada valor, y con valores que se cancelan la
  media salía lejos: `999999999999999.99`, `-999999999999999.98`,
  `0.01`, `0.02`, `0.03` y `-0.04` daban 0,00333 por 0,005; y el desvío
  de los cinco motores con decimales, y la media con escala 30, quedaban
  a un ulp. El motor suma la columna y sus cuadrados en su tipo y los
  devuelve como texto, en la misma consulta que los demás agregados, y R
  divide y saca la raíz con aritmética entera. Por bloques, el desvío de
  un decimal sale de una consulta de sumas, sin consultas de más: el de
  500000000000006.60 y sus vecinos quedaba a un ulp, y el de `1.10`,
  `2.20` y `3.30`, también. Con `incluir_valores = FALSE`, el SQL
  publicado lleva la media tapada.
- Las sumas exactas de los decimales van por lotes de
  `tamano_lote_planos` columnas —por la tabla completa y la muestra del
  motor, los de los agregados; por bloques, los suyos, con las
  expresiones que acepta cada motor— y cada expresión se elige para que
  no desborde ni redondee con las cifras del tipo y las filas. Con una
  sola consulta para toda la tabla, 600 columnas `numeric(18,2)` pasaban
  el límite de 1.664 expresiones de PostgreSQL y por bloques no quedaba
  ninguna media; en DuckDB el cuadrado de un `DECIMAL(15,0)` desbordaba
  en 64 bits y todas las columnas de la tabla quedaban con la media y el
  desvío del motor; y un `decimal(38,30)` de SQL Server con valores de
  -1e8 a 1e8 no tenía cuadrado exacto y quedaba el `STDEV` del motor, a
  uno o dos ulps. Un lote que el motor rechaza se parte hasta aislar la
  columna, y el plan cuenta los lotes y, como máximo, los reintentos.
  Las sumas salen ahora con cualquier `metricas` (con
  `c("basicos", "desvio")` o sólo `"desvio"` la tabla completa publicaba
  la del motor: en PostgreSQL 9.3, 1,63 por 0,1425), con
  `incluir_valores = FALSE`, con un `max_consultas` igual al total del
  plan, con valores de 2^53 o más —cuya media y desvío quedaban
  `no_disponible`— y bajo la muestra del motor con
  `bloque_muestra = "solo_agregados"`, en la misma sentencia que los
  demás agregados (la media de un `DECIMAL(18,2)` cambiaba con el orden
  de las filas). En DuckDB la media y el desvío del motor de esas
  columnas se piden sobre el doble: `x * 1.0` de un `DECIMAL(38,30)` de
  9e7 desbordaba y tumbaba la consulta de los agregados, con las sumas
  adentro. Por bloques, `NaN` e `Infinity` de PostgreSQL quedan fuera de
  las sumas, como en la tabla completa. Si las sumas no llegan, la media
  y el desvío del motor por la tabla completa quedan sólo si su error
  cabe en una parte en mil millones; si no, `no_disponible`, con el
  motivo de por qué no llegaron: el motor rechazó la consulta con las
  sumas, con su mensaje, o no hubo presupuesto. Si llegan sin valores,
  el estado sale de la cuenta: una columna toda `NULL` queda
  `sin_valores` y el desvío de una sola fila, `no_aplica`. La escala de
  un decimal de una tabla temporal la leen el catálogo de `tempdb` en
  SQL Server y `SHOW COLUMNS` en MySQL y MariaDB: sin ella, el desvío
  quedaba a un ulp o `no_disponible`.
- Sin `validos` en `metricas`, el mínimo, el máximo, la media y el
  desvío de un doble o un entero no sabían cuántos valores vieron: una
  columna toda `NULL` daba la media `no_disponible` con «La consulta
  terminó sin un valor para la métrica» y el desvío `no_aplica`, y el
  desvío de una sola fila `no_disponible`, donde la ayuda promete
  `sin_valores` y `no_aplica`. La cuenta de los no nulos va ahora en la
  misma consulta de los agregados, sin consulta nueva, y decide como la
  de las sumas exactas de un decimal. Por el spool, una tabla sin filas
  publicaba `n_validos`, `n_faltantes` y `n_distintos` en cero como
  `observado_muestra`; ahora, como una muestra vacía de una tabla con
  filas, `no_disponible` con `muestra_vacia:<método>`.
- La cuenta que decide si hay valores es la de los valores finitos, los
  que usan las métricas de magnitud. Sin `validos` en `metricas`, una
  columna de PostgreSQL con `(NaN, NULL)` publicaba el desvío
  `no_aplica` mientras el mínimo, el máximo y la media decían
  `sin_valores`, y un `numeric` sólo `NaN` decía «La columna no contiene
  valores no nulos», que es falso. Ahora la columna que mostró `NaN` o
  infinitos la decide la vía de los valores finitos, con su motivo, y si
  la magnitud no se pudo establecer queda declarada con ese motivo.
- Una columna `real` de PostgreSQL con `NaN` o infinitos ya no deja una
  sentencia girando: la expresión exacta de los valores finitos se
  multiplicaba al fundirse las subconsultas, y el planificador tardaba
  minutos aun sobre tres filas, sin atender a `statement_timeout`.
- Con `universo = "muestra_motor"` y
  `bloque_muestra = "solo_agregados"`, cada sentencia sortea su muestra,
  y lo que decidía los agregados de una columna podía salir de otra. La
  sonda de magnitud era una consulta propia: si le tocaba una muestra
  vacía, el desvío se publicaba `no_aplica` con un lote de cien valores.
  En SQL Server, con `metricas = "desvio"`, cada columna de coma
  flotante forzaba un repliegue que sorteaba otra muestra: publicaba el
  desvío de filas que la corrida no publica, o `no_disponible`. Ahora la
  magnitud viaja en el lote de agregados, la misma sentencia que el
  desvío, y
  [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
  ya no la cuenta aparte. Bajo la muestra no hay repliegue escalado de
  la media ni del desvío: una columna con valores de más de 1e150 o de
  menos de 1e-150 en valor absoluto queda `no_disponible` con su motivo,
  en lugar de publicar el valor de otra muestra.
- En MySQL y MariaDB, con `metricas = "desvio"`, una tabla sin filas por
  la muestra del motor publicaba el desvío `no_aplica` («requiere al
  menos dos valores»): al pedirse el desvío solo, la consulta perdía el
  total del lote. Ahora queda `no_disponible` con
  `muestra_vacia:<método>`, como en los demás motores, y
  `meta$filas_obtenidas_muestra` dice 0.
- Con `incluir_valores = FALSE`, el SQL publicado del desvío centrado de
  un entero o un doble lleva la media tapada: publicaba la media como
  literal (`STDDEV_SAMP((b - 731946280004.333) * 1.0)`), en los siete
  motores.
- [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
  cuenta lo que la corrida emite también sin `validos`: los agregados
  llevan el `COUNT(*)` del total, que se pedía aparte y el plan no
  contaba (13 contra 14 consultas con
  `metricas = c("basicos", "desvio")` en PostgreSQL), y las sondas de
  magnitud se cuentan con la regla de la corrida, que no las pide para
  un entero chico con sólo `desvio` (dos de más por tabla).
- [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
  cuenta la consulta de prueba de la CTE de ventanas, y su control
  negativo, que la muestra del motor corre cuando una columna decimal, o
  un `float8` de PostgreSQL, deja la mediana consolidada: dos consultas
  que el plan no anticipaba.
- [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
  anuncia lo que
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  manda al motor en cada vía, contado sentencia por sentencia en los
  siete motores. Por `bloque_filas` contaba sólo el recorrido —1
  consulta donde se mandaban de 8 a 24— y ahora cuenta la preparación,
  las consultas de prueba de la fuente, la segunda pasada del
  localizador, la moda exacta, la media de los decimales y la muestra,
  con la mediana por centrales y el desvío centrado de un decimal en
  `total_maximo`, porque los piden los datos. Por la muestra del motor
  sin bloque de filas contaba consultas del desvío que no se emiten, y
  no la lectura de comprobación de la muestra; con el bloque de filas
  contaba los agregados SQL, que el spool no corre. En PostgreSQL y SQL
  Server la estimación de filas del catálogo del aviso de costo, y en
  PostgreSQL `SHOW extra_float_digits`, se mandaban sin contarse.
  `max_consultas` y `meta$consultas$emitidas` cuentan lo mismo que el
  plan, y por bloques lo que el total anuncia tiene su lugar reservado:
  con `max_consultas = attr(plan, "total")` la media de un decimal y
  `perfil_muestra` ya no quedan afuera; con `total_maximo` no queda
  afuera nada. Con un `max_consultas` más chico que el plan pueden
  entrar menos métricas que antes: esas consultas ya llegaban al motor,
  sin contarse.
- [`planificar_limpieza()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  sobre un perfil guardado por una versión anterior, con un hallazgo por
  par de columnas iguales, ya no compara cada hallazgo con todas las
  columnas: con 1.000 columnas iguales (499.500 hallazgos), de 87 s a 4
  s, con el mismo plan.
- El desvío de un decimal que la muestra lee como doble (5e14 con
  centavos) ya no se publica en `perfil_muestra`, en ninguna vía, y la
  corroboración no lo cuenta como divergencia: queda en
  `perfil_muestra$meta$desvio_decimal_doble` y en las no comparadas con
  la causa `decimal_doble`. Pasaba por la vía por omisión en los seis
  motores con decimales, y
  [`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md)
  subía la tabla a `alcance = "divergencias"`. Un desvío que el motor
  calcula mal sigue siendo divergencia.
- Con `universo = "muestra_motor"`, una muestra pedida mayor que la
  tabla ya no se juzga corta: lo efectivo es lo pedido acotado por el
  total que trae la primera consulta. Con
  `bloque_muestra = "solo_agregados"` se reintentaba y se avisaba una
  degradación falsa en SQLite, MySQL, MariaDB y PostgreSQL 9.3; en
  DuckDB el reintento escribía `TABLESAMPLE BERNOULLI (100)`, que el
  motor rechaza (ahí un número sin unidad es una cantidad de filas), y
  todas las métricas de la tabla quedaban `no_disponible`. `BERNOULLI`
  se escribe en DuckDB con `PERCENT`.
- Con `incluir_valores = FALSE`, el mensaje de un error del motor (una
  conversión fallida, un desborde) ya no cita la celda en `motivo`,
  `meta$consultas$fallas`, la muestra ni los bloques: pasa por el mismo
  piso que con la protección pedida. PostgreSQL, SQL Server y DuckDB lo
  publicaban entero.
- La media de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
  de `perfil_muestra`, de `bloque_filas` y de la muestra del motor es el
  doble más cercano de la media exacta. Se acumulaba en doble, centrada
  en la media del primer bloque, y se equivocaba sin aviso cuando los
  valores se cancelan: `c(-2^51, 1, 2, 2^51)` daba 0,6875 por 0,75;
  quince mil valores de 2^51, quince mil de -2^51 y `1:3`, una media de
  signo cambiado; y en `perfil_muestra` la corroboración lo contaba como
  divergencia contra el `AVG` del motor. También sin cancelación:
  `rnorm(2e6)` quedaba a 19 ulps, y cuarenta enteros chicos por
  `bloque_filas = 7`, a ocho. Cada bloque se suma ahora sin redondeo,
  sin depender del `long double` de
  [`sum()`](https://rdrr.io/r/base/sum.html), con el mismo costo.
- El desvío de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
  de `perfil_muestra`, de `bloque_filas` y de la muestra del motor es el
  doble más cercano del desvío exacto (con `n - 1`). Se acumulaba con
  Welford en doble y quedaba a uno, dos o tres ulps:
  `((1:25) %% 7 - 3) * 0.3` a uno en memoria (como
  [`sd()`](https://rdrr.io/r/stats/sd.html)), y por `bloque_filas = 7` a
  dos. Ahora la suma de los cuadrados es exacta o tiene una cota
  demostrada, y el redondeo se decide comparando contra los puntos
  medios con aritmética exacta, sin depender del `long double` de
  [`sum()`](https://rdrr.io/r/base/sum.html); el resumen de una columna
  común de 2 millones de filas no tarda más. La media también es la más
  cercana en una columna con valores de más de 2^900 junto a otros
  diminutos (con 2^1000, -2^1000 y valores de 2^-1000 salía 0). Y la
  rama de texto de un entero que pasa de 2^53 saca los centinelas
  declarados como `integer64` —no entraban en los extremos exactos, los
  conteos ni la mediana— y lee `"-0"` como el cero. Un centinela así
  escrito se reconoce por sus cifras también donde R lee ese texto a un
  ulp del valor (macOS sobre arm64, cuyo `long double` es un doble):
  `"1152921504606846976"` con `2^60` declarado quedaba en el resumen y
  la media salía 2,9e17.
- La mediana de un decimal en SQL Server (compatibilidad 110 o más),
  PostgreSQL 9.4 o más y DuckDB es el doble más cercano de la exacta,
  por la tabla completa y por la muestra del motor: el motor suma sus
  una o dos centrales, como ya en MySQL, MariaDB y SQL Server con
  compatibilidad 100, en lugar de `PERCENTILE_CONT`, que interpola en
  doble y la dejaba a un ulp. En DuckDB la suma se lee por su texto (el
  controlador convierte un decimal de más de 18 cifras a un doble que no
  es el más cercano), y en SQL Server el `money` se suma como
  `decimal(38,4)`, que no desborda. Cuesta una consulta por columna
  decimal, que
  [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
  cuenta.
- En SQL Server, la muestra del motor lee el texto de un decimal de más
  de 30 cifras (`CAST(... AS VARCHAR)` es `VARCHAR(30)`, y la lectura de
  toda la muestra abortaba) y `money` con sus cuatro decimales: 0,0001
  se leía 0, y el mínimo, la media y el desvío de una columna de 0,0001
  a 0,0004 salían 0.
- En DuckDB, cuando la media de un `HUGEINT` o `UHUGEINT` cerca de su
  tope desborda, la consulta de mínimo, máximo y conteos se repite sin
  el promedio: esas métricas se juzgan como en cualquier columna que
  pasa de 2^53, y la media queda `no_disponible` con su propio motivo.
  Antes caían todas con el error del motor por motivo, que citaba el
  valor de la celda aun con `incluir_valores = FALSE`.
- En SQLite, el desvío de la muestra del motor ya no pierde cifras con
  valores grandes (`{2^53 - 2, 2^53 - 1}` daba 1 por 0,7071).
- [`requisitos_motor()`](https://sebollin.github.io/lupa/reference/requisitos_motor.md)
  declara PostgreSQL «9.3 y 16», las dos versiones que se miden.
- Un centinela declarado en `sentinelas_numericos` cuenta como ausencia
  también en las dependencias funcionales de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  y en las asociaciones de
  [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md):
  la fila que lo tiene no se evalúa en el par, como con un `NA`, y
  `n_evaluados` y `n_pares` lo dicen. Con un `-999` declarado en una
  columna de palabras, el perfil perdía `x -> y`, porque el centinela
  era un tercer valor; con un `-999` en una columna numérica, la media
  salía sin él y
  [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md)
  no publicaba una asociación de 0,92.
  [`detectar_dependencias()`](https://sebollin.github.io/lupa/reference/detectar_dependencias.md)
  y
  [`detectar_asociaciones()`](https://sebollin.github.io/lupa/reference/detectar_asociaciones.md)
  reciben el mismo argumento. La lista por omisión sigue sin sacar nada
  de ningún cálculo.
- En una columna de texto, un centinela declarado se reconoce por el
  número que escribe la celda: `"-999"`, `"-999.0"`, `"-9.99e2"` o, con
  coma decimal, `"-999,0"` son el mismo `-999`. El resumen, el detector
  de faltantes disfrazados y la conversión de
  [`planificar_limpieza()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  usan esa misma regla. Antes el resumen reconocía por sus cifras sólo
  la forma entera, y el detector y el plan comparaban el doble leído: en
  macOS sobre arm64, donde R lee `"1152921504606846976"` como 2^60 −
  128, `2^60` declarado y escrito con `.0` quedaba en la media, el
  perfil no lo contaba como disfrazado y
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  registraba la conversión `fallida`. Un texto con más cifras de las que
  distingue un doble es el centinela sólo si lo escribe exacto: en
  Linux, `"1152921504606846976.4"` caía en el doble de `2^60` y se
  sacaba como si lo fuera.
- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  y
  [`plan_perfilado_dbi()`](https://sebollin.github.io/lupa/reference/plan_perfilado_dbi.md)
  leen las señas de la conexión una vez por corrida. Las consultaban al
  armar cada sentencia, 184 veces sobre una tabla de tres columnas, y en
  duckdb 1.1 cada lectura manda `pragma_version()` al motor: 176
  sentencias que el plan no anunciaba y `max_consultas` no contaba. La
  ayuda declara fuera de la cuenta las que un controlador manda para
  contestar
  [`DBI::dbGetInfo()`](https://dbi.r-dbi.org/reference/dbGetInfo.html) o
  [`DBI::dbIsValid()`](https://dbi.r-dbi.org/reference/dbIsValid.html),
  una o dos por corrida.
- [`cobertura_analisis()`](https://sebollin.github.io/lupa/reference/cobertura_analisis.md)
  y
  [`marco_agesic()`](https://sebollin.github.io/lupa/reference/marco_calidad.md)
  recomiendan para cada factor de AGESIC la vía que el paquete
  implementa. Para «No-contradicción» decían «Requiere un backend o
  referencial especializado que no integra esta versión.», aunque
  `EntidadContradictoria` está implementada. La indicación
  (`como_resolverlo`) sale ahora de las métricas que
  [`catalogo_agesic()`](https://sebollin.github.io/lupa/reference/catalogo_agesic.md)
  marca implementadas o por agregación: una receta por métrica, con la
  cadena entera
  ([`especializar()`](https://sebollin.github.io/lupa/reference/modelo_calidad.md),
  [`instanciar()`](https://sebollin.github.io/lupa/reference/modelo_calidad.md),
  [`medir()`](https://sebollin.github.io/lupa/reference/medir.md)), el
  contrato en la llamada que lo recibe y cada propiedad con el nombre
  que el código acepta. Varias venían mal desde 0.1.0: mandaban a
  instanciar una métrica sin especializarla, a escribir `método`,
  «expresión», `Comprension` o `dominio`, a declarar
  [`vigencia()`](https://sebollin.github.io/lupa/reference/contratos_medicion.md)
  en las métricas de oportunidad por atributo, que no la aceptan, o a
  crear `referencial(completo = TRUE)` sin `alcance`, que aborta. El
  texto y la prueba que recorre cada receta hasta una medición salen de
  los mismos pasos.
- Un carácter que la reparación de la codificación reemplaza —el segundo
  byte de una letra mal codificada— ya no cuenta como invisible, y
  ninguna otra acción del plan lo toca. El texto UTF-8 leído como
  latin-1 deja, en el segundo byte de muchas letras, un control C1 («Á»
  queda `Ã` más U+0081), un guion blando («í», U+00AD) o un espacio duro
  («à», U+00A0); y un C1 suelto puede ser un carácter de Windows-1252
  (U+0080 por `€`).
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  publicaba `controles_invisibles` además de `codificacion_rota` por un
  solo defecto. Si en el plan se desmarcaba `reparar_codificacion`,
  `eliminar_controles_invisibles` y `normalizar_espacios_invisibles`
  borraban ese byte y dejaban «MarÃa» o «ÃREA», ya sin arreglo y sin
  hallazgo. Con las dos acciones marcadas,
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  registraba `fallida` la eliminación, que no tenía nada que hacer.
  Ahora las posiciones protegidas salen de la misma reparación, y
  `recortar_espacios`, `reemplazar_separadores` y
  `decodificar_entidades_html` también las respetan. Si el motor no
  puede reparar una celda, sus letras rotas tampoco las toca ninguna
  acción, y la celda sigue señalada. Quedan dos casos sin cubrir. Una
  comilla tipográfica, un guion o un emoji rotos que tienen pegado
  delante un símbolo que impide la reparación (un espacio duro, un `°`)
  todavía pierden su último byte con `eliminar_controles_invisibles`; la
  celda sigue señalada. Y una letra rota que el motor no reconoce como
  tal —«Š» leída como `Å` más un espacio duro— no tiene protección ni
  hallazgo, como antes. Un control que la reparación deja como está,
  como un U+0081 suelto o un guion blando junto a una letra rota, se
  sigue detectando y quitando. El perfil cuenta un invisible sólo donde
  la acción puede quitarlo, así que el plan ya no ofrece por esa causa
  una acción que después termina `fallida`.
- [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  corre `reparar_codificacion` antes que las demás acciones de su
  columna, aunque el `orden` editado la ponga después. Con el orden por
  omisión ya era así. Si se la reordenaba detrás de
  `convertir_mayusculas`, la conversión operaba sobre el mojibake:
  «María» mal leída quedaba «MARíA», con la letra reparada en minúscula.
- Las acciones de texto de
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  y los detectores de
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  leen bien las celdas declaradas `latin1` que tienen un byte de 0x80 a
  0x9F. R traduce `latin1` como Windows-1252, que no define 0x81, 0x8D,
  0x8F, 0x90 ni 0x9D: `recortar_espacios` fallaba con «input string is
  invalid UTF-8» y la columna quedaba sin recortar, y otros detectores
  avisaban o leían esos bytes como el texto `<81>`. Es lo que deja un
  CSV de Windows-1252 leído con `encoding = "latin1"`, o uno en UTF-8
  leído así: «ÁREA» (`C3 81`) ahora se repara. Una celda que una acción
  cambia queda en UTF-8, como documenta
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md).
  Y la marca no decide nada: una columna declarada `latin1` y la misma
  columna en UTF-8 dan las mismas cuentas en el perfil, las mismas
  acciones en el plan y los mismos valores al aplicarlo, con la
  reparación marcada o desmarcada. Sólo cambia
  `n_codificacion_normalizada`, que cuenta las celdas `latin1` que una
  acción dejó en UTF-8.
- [`planificar_limpieza()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  arma `convertir_sentinelas_numericos` con los centinelas que el perfil
  contó en esa columna, y no con el catálogo entero.
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  decide por columna cuáles cuentan —un `999` dentro de una numeración
  de 1 a 2000 no es un centinela; diez `-9`, sí—, pero la acción llevaba
  la lista completa: al marcarla,
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  convertía también el `999` legítimo, y el registro decía 11 celdas
  donde el plan anunciaba 10. Ahora la lista se lee de la evidencia del
  hallazgo, más lo que se declaró en `sentinelas_numericos`. Si la
  evidencia no alcanza a nombrar todo lo contado —una columna de texto
  con muchas marcas de ausencia distintas—, si una marca declarada en
  `cadenas_ausencia` contiene `;` o si el perfil se hizo con
  `proteger_datos_personales = TRUE`, la lista sigue siendo el catálogo
  entero, como antes.

## lupa 0.1.0

CRAN release: 2026-11-10

Primera versión publicada.

### Perfilado

- [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  describe cada columna de un `data.frame`: el tipo implícito, los
  faltantes reales y los disfrazados (códigos y centinelas), los
  patrones de formato, los formatos de fecha mixtos, los valores
  extremos, las filas duplicadas, las dependencias funcionales y las
  claves. Lo que no puede medir lo declara, con su motivo, en vez de
  dejarlo en cero.
- [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  hace el perfil dentro del motor, por DBI, con una consulta por lote y
  no una por columna, muestras del motor y presupuestos de trabajo
  declarados. Está probado contra PostgreSQL (16 y 9.3), SQL Server
  2022, MySQL 8.4, MariaDB 11.8, SQLite y DuckDB.
  [`perfilar_coleccion()`](https://sebollin.github.io/lupa/reference/perfilar_coleccion.md)
  y
  [`relaciones_coleccion()`](https://sebollin.github.io/lupa/reference/relaciones_coleccion.md)
  perfilan varias tablas y proponen las relaciones entre ellas, y
  [`estimar_costo()`](https://sebollin.github.io/lupa/reference/estimar_costo.md)
  anticipa lo que va a costar una corrida.
- [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md)
  hace el recorrido completo: el perfil, las distribuciones, las
  asociaciones, el análisis temporal, la clasificación de las variables
  y una propuesta de modelo de medición.
- Cada diagnóstico también se puede pedir por separado:
  [`detectar_duplicados_aproximados()`](https://sebollin.github.io/lupa/reference/detectar_duplicados_aproximados.md),
  [`detectar_claves()`](https://sebollin.github.io/lupa/reference/detectar_claves.md),
  [`detectar_relaciones()`](https://sebollin.github.io/lupa/reference/detectar_relaciones.md),
  [`detectar_dependencias()`](https://sebollin.github.io/lupa/reference/detectar_dependencias.md),
  [`detectar_formatos_fecha()`](https://sebollin.github.io/lupa/reference/detectar_formatos_fecha.md),
  [`descubrir_patrones()`](https://sebollin.github.io/lupa/reference/descubrir_patrones.md),
  [`inferir_tipo()`](https://sebollin.github.io/lupa/reference/inferir_tipo.md)
  y
  [`distribucion_valores()`](https://sebollin.github.io/lupa/reference/distribucion_valores.md).

### Medición de la calidad

- Marcos de calidad con dimensiones y factores que declara el usuario
  ([`marco_calidad()`](https://sebollin.github.io/lupa/reference/marco_calidad.md)),
  y los de ISO/IEC 25012, CEPAL y AGESIC listos para usar.
- Métricas reutilizables con su granularidad explícita
  ([`metrica()`](https://sebollin.github.io/lupa/reference/modelo_calidad.md),
  [`metricas_nucleo()`](https://sebollin.github.io/lupa/reference/modelo_calidad.md)),
  modelos de medición
  ([`modelo()`](https://sebollin.github.io/lupa/reference/modelo_calidad.md),
  [`especializar()`](https://sebollin.github.io/lupa/reference/modelo_calidad.md),
  [`instanciar()`](https://sebollin.github.io/lupa/reference/modelo_calidad.md)),
  mediciones
  ([`medir()`](https://sebollin.github.io/lupa/reference/medir.md)),
  agregación tipada
  ([`agregar()`](https://sebollin.github.io/lupa/reference/agregar.md))
  y perfiles de evaluación
  ([`perfil_evaluacion()`](https://sebollin.github.io/lupa/reference/reglas_evaluacion.md),
  [`evaluar()`](https://sebollin.github.io/lupa/reference/evaluar.md)).
- Validadores de formato: la cédula y el RUT de Uruguay, el correo, la
  URL, ISO 3166, ISO 4217, Luhn y mod 97.
- Históricos versionados
  ([`acumular_historico()`](https://sebollin.github.io/lupa/reference/historico_calidad.md),
  [`guardar_historico()`](https://sebollin.github.io/lupa/reference/guardar_historico.md)),
  la comparación de dos perfiles
  ([`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md))
  y la detección de deriva
  ([`detectar_deriva_calidad()`](https://sebollin.github.io/lupa/reference/detectar_deriva_calidad.md)).

### Limpieza

- [`planificar_limpieza()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  propone un plan editable de acciones, cada una con su justificación y
  la severidad de lo que la motivó.
  [`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
  lo ejecuta sobre una copia y deja el registro de lo que cambió, y
  [`guiar_limpieza()`](https://sebollin.github.io/lupa/reference/guiar_limpieza.md)
  muestra ejemplos para decidir. `lupa` nunca modifica los datos que
  recibe.

### Informes

- [`reportar()`](https://sebollin.github.io/lupa/reference/reportar.md)
  escribe un informe HTML autocontenido, sin depender de software
  externo para generarlo.

### Documentación

- El paquete trae las guías 1 a 6, el camino básico: de la primera tabla
  al plan de limpieza. Las guías 7 a 12 (métricas, marcos, histórico,
  bases de datos, colecciones y escala) y los 4 artículos de referencia
  están en el sitio, <https://sebollin.github.io/lupa/>.

### Rendimiento

- La tabla de formatos de fecha se arma una vez, al instalar el paquete,
  y no en cada columna; el enmascarado de datos personales pasa a
  pedirse (ver abajo); y en los caminos que más se repiten se evitan las
  llamadas a expresiones regulares PCRE, que en Windows cuestan unos 47
  µs cada una aunque el vector sea corto. Sobre la tabla de ejemplo de
  13 filas,
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
  bajó de 0,63 s a 0,16 s (0,26 s con la protección pedida) y
  [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md)
  de 1,36 s a 0,33 s.

### Requisitos

- R 4.2.0 o posterior. Las columnas `integer64` necesitan además bit64
  4.6.0 o posterior: con versiones anteriores,
  [`match()`](https://rdrr.io/r/base/match.html) de R iguala entre sí
  todos los valores negativos, y `lupa` se niega con la condición
  `lupa_error_integer64` en lugar de publicar distintos, modas y
  medianas equivocados.

### Datos personales

- La clasificación de posibles datos personales (documentos, nombres,
  fechas de nacimiento) corre siempre, como diagnóstico. Su reemplazo en
  lo que el paquete publica es un complemento que se pide con
  `proteger_datos_personales = TRUE`: publicar o no los valores de una
  base es decisión de quien la usa.
