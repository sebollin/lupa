# Detectar pares de filas con similitud aproximada

Compara filas seleccionadas de una tabla con `stringdist` y devuelve
pares cuya distancia esta bajo el umbral. El resultado describe
similitud, distancia, medida y alcance; nunca afirma que dos filas
representen la misma entidad. Por omision se combinan como maximo dos
columnas de texto o factores, despues de excluir nombres que parecen
identificadores (`id`, `codigo`, `uuid`, entre otros). Si quedan mas de
dos columnas, la funcion pide indicar `columnas` explicitamente en vez
de mezclar campos que pueden diluir la similitud. La medida
predeterminada es Jaro–Winkler (`"jw"`), con `p = 0.1`: Winkler favorece
coincidencias con el mismo prefijo y, por eso, premia una errata al
final mas que una al comienzo. El umbral predeterminado es `0.10`, que
apunta a una precisión prudente y no es una calibración fina. Ambos
argumentos se pueden cambiar.

## Usage

``` r
detectar_duplicados_aproximados(
  datos,
  columnas = NULL,
  metodo = "jw",
  umbral = 0.1,
  p = 0.1,
  muestra = Inf,
  max_pares = 50000000L,
  max_resultados = 100L,
  normalizar = NULL,
  perfil = NULL,
  proteger_datos_personales = FALSE,
  bloque = 1000L,
  estrategia = "auto",
  lsh_bandas = 12L,
  lsh_filas = 3L,
  lsh_q = 3L,
  lsh_max_cubeta = 1000L,
  lsh_muestra_estimacion = 400000L,
  presupuesto_pares = Inf,
  bloquear_por = NULL,
  lotes = FALSE,
  tamano_lote = 1000L,
  directorio_lotes = NULL,
  nucleos = getOption("lupa.nucleos", 2L),
  max_largo_valor = .MAX_LARGO_VALOR_CASI_DUPLICADOS
)
```

## Arguments

- datos:

  Tabla con una fila por entidad observada.

- columnas:

  Columnas atomicas a combinar. `NULL` aplica la seleccion automatica
  descrita arriba; no se incluyen matrices ni listas. **El orden forma
  parte de la comparación**: los valores de cada fila se miden
  concatenados en el orden declarado, así que `c("nombre", "domicilio")`
  y `c("domicilio", "nombre")` son dos comparaciones distintas y pueden
  publicar pares distintos con el mismo umbral —medido: 6 pares contra
  10 sobre las mismas cinco filas—. Con `NULL`, el orden es el que
  tienen las columnas en `datos`. El objeto publica en `columnas` el
  vector que usó, en ese orden, así que el resultado se puede rehacer;
  declararlo a mano lo vuelve independiente de cómo estén ordenadas las
  columnas del archivo.

  **Cómo se concatena, para poder rehacer la distancia.** Los valores se
  unen con `" | "`; dentro de cada valor, cada barra invertida `\` se
  escribe `\\` y cada `|` se escribe `\|`. Los escapes no son
  cosméticos: sin el de `|`, `c1 = "x | y", c2 = "z"` y
  `c1 = "x", c2 = "y | z"` producirían la misma cadena y dos filas que
  **no comparten ningún valor** saldrían `exacto_normalizado` a
  distancia `0`; el de `\` es el que deja leer ese `\|` de una sola
  manera, y el que distingue un valor declarado `bytes` del literal de
  su escape. Con los dos, la distancia publicada de una comparación de
  varias columnas se rehace así —y la de una sola, con el mismo
  `escapar()` y sin pegar—:

      escapar <- function(v) {
        gsub("|", "\\|", gsub("\\", "\\\\", v, fixed = TRUE), fixed = TRUE)
      }
      fila <- function(i) paste(escapar(datos$c1[i]), escapar(datos$c2[i]), sep = " | ")
      stringdist::stringdist(fila(1), fila(2), method = "jw", p = 0.1)

  Fuera de esos dos escapes, el texto corriente se compara tal cual. Un
  valor con marca `bytes` entra con cada byte alto escrito `\xHH` —su
  clave de bytes; esas barras son del escape y no se duplican—, y un
  mismo texto en `latin1` y en UTF-8 entra igual. Un doble entra con la
  escritura más corta que vuelve a su valor: la de
  [`as.character()`](https://rdrr.io/r/base/character.html) cuando sus
  15 cifras alcanzan —`0.1` es `"0.1"` y `1e15`, `"1e+15"`— y 16 o 17
  cuando no —`1e15 + 1` es `"1000000000000001"` y `0.1 + 0.2`,
  `"0.30000000000000004"`—, así que dos números que R distingue no se
  comparan como el mismo texto. La evidencia los cita con esa misma
  escritura.

  Si dos columnas de texto **tienen el mismo nombre**, la comparación no
  corre: identifica las columnas por nombre y no podría decir cuál
  compara. No se compara un subconjunto —sacar una columna cambia el
  significado de la comparación—: el objeto sale sin pares, con el
  motivo en `razon`.

- metodo:

  Medida admitida por
  [`stringdist::stringdistmatrix()`](https://rdrr.io/pkg/stringdist/man/stringdist.html).
  Por defecto, `"jw"`.

- umbral:

  Distancia maxima para informar un par. Por defecto `0.10`.

- p:

  Factor de prefijo de Jaro–Winkler, entre 0 y 0.25. Por defecto `0.1`;
  sólo tiene efecto con `metodo = "jw"`.

- muestra:

  Máximo de filas candidatas. En el camino exacto queda sujeto a
  `max_pares`; con LSH, `Inf` usa todas las filas.

- max_pares:

  Máximo de pares comparados en el camino exacto. Por defecto
  `50000000`, que permite recorrer exhaustivamente hasta 10.000 filas
  con el método y el bloque predeterminados; se puede reducir para
  limitar el tiempo. En LSH el alcance se expresa con candidatos y
  cubetas, por lo que este límite no se usa para recortar filas; el
  resultado lo marca explícitamente.

- max_resultados:

  Maximo de pares devueltos. Por defecto `100`. Se conservan los mas
  cercanos; entre pares empatados en distancia, el desempate usa el
  orden canonico de los valores y no la posicion de las filas, de modo
  que reordenar la tabla no cambia que pares sobreviven. Un corte que
  cae dentro de un empate deja afuera pares igual de cercanos, y eso se
  declara en `alcance$corte_en_empate`.

- normalizar:

  Perfil de comparación. `TRUE` conserva el perfil predeterminado,
  `FALSE` desactiva sus pasos configurables, `"amplio"` activa
  puntuación, ligaduras y ancho, y
  [`normalizacion()`](https://sebollin.github.io/lupa/reference/normalizacion.md)
  permite declarar cada paso. Una lista nombrada puede resolver perfiles
  por columna. `NULL` hereda el perfil guardado en `perfil`; si no se
  recibe uno, usa `TRUE`. La normalización cambia sólo la representación
  usada para comparar, no los datos guardados. El umbral se aplica sobre
  esa cadena normalizada. La **descomposición canónica no es un paso
  configurable**: corre también con `FALSE`, y es lo que hace que dos
  escrituras del mismo texto —`café` precompuesto y `café` con acento
  combinante— sean el mismo texto. Como la distancia se mide sobre esa
  forma, un acento cuenta como un carácter aparte: con
  `normalizar = FALSE`, `café` y `cafe` distan `0.04` —y entran en un
  umbral de `0.1`—, mientras la misma distancia sobre las cadenas tal
  como se guardaron daría `0.117`. Para reproducir un número publicado
  hay que descomponer primero.

  **Hasta dónde llega esa descomposición.** La tabla que usa `lupa`
  cubre el **subconjunto latino** —el mismo límite que declara
  [`normalizacion()`](https://sebollin.github.io/lupa/reference/normalizacion.md)—,
  así que fuera de él dos escrituras canónicamente equivalentes **no**
  colapsan: medido, el mismo nombre griego en NFC y en NFD sale
  `aproximado` a `0.124` donde `café` precompuesto y descompuesto salen
  `exacto_normalizado` a `0`. No es un descuido de la comparación: es el
  alcance de la tabla, y se dice acá porque afecta la receta de
  reproducción. Para un texto fuera del subconjunto latino, el número
  publicado se rehace **sin** descomponer, sobre los valores tal como
  están guardados. Si necesita que colapsen, normalice la entrada a una
  sola forma antes de comparar —por ejemplo con
  [`stringi::stri_trans_nfc()`](https://rdrr.io/pkg/stringi/man/stri_trans_nf.html)—.
  El informe de fusiones sólo se calcula cuando algún paso configurable
  está activo; con `FALSE` se omite. Si se entrega `perfil`, se
  reutiliza su informe ya calculado.

- perfil:

  Perfil de los mismos datos para reutilizar su clasificacion de datos
  personales y no volver a inferirla. La tabla se lee con la ausencia
  que el perfil declara en `NA`, como la lee el perfil.

- proteger_datos_personales:

  Si la evidencia de columnas protegidas se reemplaza por
  `[valor protegido]`. La supresion queda indicada en cada par. `FALSE`
  por omision.

- bloque:

  Cantidad de filas por tesela de comparación. Por defecto `1000`;
  controla la memoria temporal, no el número de pares comparados.

- estrategia:

  Estrategia de comparación: `"auto"` (por omisión), `"teselas"`,
  `"muestra"` o `"lsh"`. Con `"auto"`, MinHash/LSH se activa exactamente
  cuando hay más de 10.000 filas, `muestra = Inf` y `max_pares` es `Inf`
  o es mayor o igual que 50.000.000. Si falla cualquiera de esas
  condiciones, se conserva el camino exacto por teselas o el muestreado
  que corresponda; `"lsh"` lo fuerza.

- lsh_bandas:

  Número de bandas del esquema LSH. Por defecto, 12. Con más bandas se
  ven más pares y se comparan más candidatos. Calculado con la
  probabilidad teórica de colisión sobre textos sintéticos con una o dos
  erratas, no medido: con 12 se ve el 73,4 % de esos pares; con 20, el
  78,0 %, comparando un 54 % más de candidatos en un padrón de nombres.
  El costo real depende de los datos: medido en un padrón sintético de
  12.000 nombres, pasar de 12 a 20 duplicó los candidatos y el tiempo.

- lsh_filas:

  Número de filas de firma por banda. Por defecto, 3.

- lsh_q:

  Longitud de los q-gramas usados para MinHash. Por defecto, 3.

- lsh_max_cubeta:

  Umbral a partir del cual una cubeta se considera grande y se procesa
  por el mismo troceo acotado del camino exhaustivo. No se descartan
  pares por este umbral; el alcance informa cuántas cubetas y cuántos
  pares se procesaron de esta forma. Por defecto, 1000.

- lsh_muestra_estimacion:

  Cantidad máxima de pares de filas usados para estimar la proporción de
  candidatos, el tiempo del camino LSH y, si hay `bloquear_por`, la
  pérdida de candidatos del bloqueo. La muestra es interna, reproducible
  y su tamaño efectivo queda en `alcance`. Por defecto se intentan
  400.000 pares.

- presupuesto_pares:

  Presupuesto de pares candidatos. Por defecto es `Inf`; si la
  estimación previa lo supera, una sesión no interactiva aborta antes
  del recorrido y una interactiva pregunta si se continúa. También
  limita la comparación exacta: allí el número de pares se conoce antes
  de empezar.

- bloquear_por:

  Nombre de una columna declarada por el usuario para restringir la
  comparación a filas con la misma clave. La clave no tiene significado
  incorporado en `lupa`; sus tamaños, ausentes y pares que quedan fuera
  se registran en `alcance`. Los `NA` forman un bloque propio.

- lotes:

  Si es `TRUE`, procesa la comparación exacta por pares de grupos de
  filas y guarda cada resultado parcial en RDS. Por omisión es `FALSE`;
  el camino LSH ya administra sus cubetas en memoria y no admite este
  modo.

- tamano_lote:

  Cantidad de filas por grupo de trabajo cuando `lotes` es `TRUE`. Por
  defecto, `1000`.

- directorio_lotes:

  Directorio base elegido por el usuario para los parciales. Si es
  `NULL`, se crea un subdirectorio dentro de
  [`tempdir()`](https://rdrr.io/r/base/tempfile.html); nunca se escribe
  en el directorio de trabajo por omisión. Los parciales no son
  reanudables y se conservan al terminar para auditoría; si el
  directorio base fue elegido por el usuario, éste debe eliminarlos
  cuando ya no los necesite. Su ruta, cantidad y tamaño quedan en
  `resultado$lotes`.

- nucleos:

  Cantidad máxima de hilos que `stringdist` puede usar. Por defecto es
  `getOption("lupa.nucleos", 2L)`; `NULL` usa esa misma opción y un
  valor mayor que los núcleos disponibles se limita de forma segura. El
  resultado no depende de esta cantidad, pero el tiempo sí. El valor
  efectivo queda declarado en `alcance$nucleos_usados`.

- max_largo_valor:

  Maximo de caracteres permitido en cada valor de las columnas
  combinadas, **medido sobre la cadena que de verdad se compara**: las
  columnas ya unidas y ya normalizadas. Las dos mitades importan. Dos
  columnas de 9.000 caracteres estan las dos por debajo de un tope de
  10.000 y llegan a 18.003 una vez unidas; y la normalizacion `amplio`
  expande ligaduras tipograficas -la de f-f-l es un solo caracter que se
  convierte en tres-, asi que un valor puede estar por debajo del tope
  guardado y por encima del comparado. Por defecto es `10000`, umbral
  elegido porque la distancia normalizada deja de distinguir de forma
  estable una diferencia local de muchas diferencias en textos largos.
  Si una columna supera el tope, la combinacion completa se declara
  fuera de alcance en `alcance$columnas_excluidas_largo`, y
  `alcance$largo_maximo` publica el largo comparado; no se recortan
  valores en silencio. Con el tope en `Inf` no se mide ningun largo y
  `largo_maximo` vale `NA`, no cero. `Inf` quita el tope.

## Value

Lista de clase `duplicados_aproximados` con `pares`, `hallazgos`,
`alcance`, `pares_con_fila_comun`, `columnas`, `metodo`, `umbral`,
`disponible`, `razon` y `estimacion`. `pares_con_fila_comun` cuenta, por
tipo de par y entre todos los hallados, cuántas veces dos pares
comparten una fila: cero si todos son sueltos, tres en un grupo de tres
filas iguales.
[`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
lo usa para saber cuánto puede variar la cantidad de pares sin que los
datos hayan cambiado. `alcance` es reproducible; en el camino LSH,
`estimacion$tiempo_determinista` es `FALSE` y reúne la velocidad,
duración y tiempo de referencia medidos en esa corrida. El campo
`estimacion$tiempo_estimado_etapa` indica que esa referencia cubre sólo
la comparación `stringdist`, no la firma, las cubetas ni el troceo. En
el camino exacto o cuando no se puede comparar, `estimacion` es `NULL`.
Si `lotes = TRUE`, se agrega `lotes` con el directorio, los archivos
RDS, sus tamaños, el estado de completitud y `reanudable = FALSE`. El
loteo cruza todos los grupos, por lo que no pierde pares; su resultado
de `pares`, `hallazgos` y `alcance` es el mismo que el recorrido exacto
sin lotes. Cada fila de `hallazgos` declara `n_evaluados`, `n_afectados`
y `unidad_conteo`; los conteos desconocidos son `NA`, nunca cero.

## Details

`tipo_par = "exacto"` indica que los textos guardados son iguales en las
columnas comparadas; una celda ausente (`NA`) y una cadena vacía cuentan
como el mismo texto vacío, que es como entran a la comparación, así que
esa diferencia no se atribuye a la normalización. Dos dobles son iguales
si lo son sus valores, no su escritura con 15 cifras.
`tipo_par = "exacto_normalizado"` indica que coinciden despues de la
normalizacion declarada, aunque los textos guardados difieran. Los
restantes son `"aproximado"`. La columna logica `igualo_normalizar` es
`TRUE` unicamente para el segundo caso. La clasificacion no depende de
que una medida de distancia devuelva cero: por ejemplo, `soundex` puede
dar distancia cero para textos distintos. Ningun par demuestra
identidad.

Como la normalizacion por omision iguala mayusculas, espacios, acentos y
comillas, el objeto conserva esta distincion tanto en `pares` como en
los hallazgos. `duplicados_exactos_normalizados` es un tipo de hallazgo
propio: no afirma que los valores guardados sean iguales y tampoco
oculta la causa de la coincidencia bajo `duplicados_aproximados`.

Una fila cuyos valores en las columnas comparadas son **todos**
ausentes, cadena vacía o solo blancos —espacios, también los de Unicode
como el espacio duro, tabulaciones, saltos de línea— no entra en la
comparación, con o sin normalización; tampoco la que sólo tiene
caracteres que no se ven —un espacio de ancho cero, una marca de orden
de bytes, un guion optativo— o la que la normalización deja vacía: no
hay texto que medir, y dos filas vacías no son un duplicado sino dos
ausencias. `alcance$n_filas_validas` cuenta las que sí entraron —contra
`n_filas_total`— y, si no quedan dos, `razon` lo dice. Una cadena vacía
**sí** es una clave válida en `bloquear_por`: ahí no se compara su
texto, se agrupa por él.

En `alcance`, `n_pares_exactos` cuenta solo textos guardados iguales,
`n_pares_exactos_normalizados` cuenta coincidencias producidas por la
normalizacion y `n_pares_aproximados` cuenta los pares restantes. Son
conteos disjuntos y explican `n_pares_hallados`.

La comparacion usa teselas de `bloque` filas: cada matriz temporal se
descarta antes de continuar, por lo que la memoria no crece con el
tamaño de la tabla. El recorrido es exacto para las filas seleccionadas.
`muestra` y `max_pares` recortan el camino exacto; en el camino LSH,
`muestra = Inf` conserva todas las filas y `max_pares` no se aplica a
las comparaciones. En ese camino `alcance$limite_pares` es `NA`,
mientras `limite_pares_configurado` conserva el valor pedido como
referencia y `limite_pares_aplica` permite distinguir ambos casos sin
inferirlo. El objeto informa cuantos pares eran posibles, cuantos se
compararon, el modo, el tamaño de las teselas o los parámetros LSH y los
que quedaron fuera. Solo se muestran `max_resultados` coincidencias; el
truncamiento tambien queda declarado.

El recorte conserva los pares mas cercanos y, entre los empatados en
distancia, desempata por el **rango canonico del valor** con una clave
simetrica. Es la misma regla que gobierna el recorte del vocabulario, y
existe por lo mismo: desempatar por posición de fila haría que los pares
que sobreviven dependieran de cómo viene ordenado el archivo. Con la
clave simétrica, el mismo archivo en cualquier orden de filas conserva
los mismos pares.

Lo que ningun orden evita es que un corte dentro de un empate deje
afuera pares igual de cercanos, asi que se declara. `alcance` publica
`distancia_corte` —la distancia donde cayo el corte—,
`n_en_distancia_corte` —cuantos de los conservados la comparten— y
`corte_en_empate`, que **no** es `truncado` con otro nombre: vale
`FALSE` cuando el corte cae en una distancia unica. Si vale `TRUE`,
subir `max_resultados` por encima del empate devuelve todos los pares de
esa distancia.

**Queda un limite que ningun orden puede sacar**: si varias filas tienen
el mismo valor en la columna comparada, sus pares empatan tambien en el
rango, y ahi el desempate cae en la posicion. Medido: con cuatro filas y
solo dos valores distintos, el conjunto de **pares de valores** es
identico en los cinco ordenes, pero **cuales instancias de fila** los
representan cambia. Es irreducible: dos filas con el mismo valor son
indistinguibles en esa columna, y su unica identidad es la posicion, que
es justamente lo que varia al reordenar. Si importa que instancia se
informa, hace falta una clave que las distinga.

En el camino LSH, que un par llegue a ser **candidato** depende sólo de
sus dos textos: cada q-grama se numera por su contenido, y las mismas
dos celdas se ven siempre o no se ven nunca, en cualquier tabla, con las
filas en cualquier orden, en cualquier idioma de sesión y sistema. Dos
corridas con los mismos `lsh_bandas`, `lsh_filas` y `lsh_q` se pueden
comparar: un par que está en una y no en la otra entró o salió de los
datos. `alcance$lsh_version_busqueda` dice con qué numeración se buscó.
Lo que LSH no ve, no lo ve en ninguna: la proporción de pares que
encuentra según su parecido es la de `lsh_garantia_jaccard_*`. Hasta la
0.1.2 se numeraban por orden de aparición, y el mismo par se veía en
unas tablas y en otras no.

**Cuánto no ve depende del largo del texto.** Una errata cambia hasta
cuatro trozos de tres letras: pocos en un nombre completo y la mitad en
un código corto. Medido en tablas de 11.000 filas, con pares a una
errata:

|                                              |                  |
|----------------------------------------------|------------------|
| Texto                                        | Pares que ve LSH |
| nombre y apellidos, correo                   | más del 99 %     |
| expediente (`2024-12-1-1234567`)             | 97 %             |
| documento con puntos y guion (`1.234.567-8`) | 79 %             |
| celular, código (`ABC-12345`)                | 63 %             |
| ocho cifras seguidas                         | 50 %             |

En una columna de documentos, teléfonos o códigos de más de 10.000 filas
conviene pedir la comparación de todos los pares, con los dos
argumentos: `estrategia = "teselas", max_pares = Inf`. Con `"teselas"`
sola, `max_pares` recorta la tabla a una muestra. Tarda más, y el tiempo
crece con el cuadrado de las filas: con 11.000 documentos de ocho
cifras, 16 segundos contra 3.
[`estimar_costo()`](https://sebollin.github.io/lupa/reference/estimar_costo.md)
dice antes cuántos pares son.

`stringdist` es una dependencia opcional. Si no esta instalado, la
funcion devuelve un objeto con `disponible = FALSE`, una tabla vacia y
el motivo explicito; no falla ni presenta silencio como si se hubieran
comparado todos los pares. En ese caso —y cuando la comparación no corre
por un valor que supera `max_largo_valor`, por dos columnas con el mismo
nombre o por no haber columnas comparables— los conteos de `alcance` que
salen de comparar filas (`n_filas_validas`, `n_pares_hallados`,
`n_pares_exactos`, `n_pares_exactos_normalizados` y
`n_pares_aproximados`) son `NA`, no cero: nadie los midió. Si las filas
se recorrieron y no quedaron dos válidas, cero pares sí es lo medido.

Las comparaciones que delegan en `stringdist` usan `nucleos` hilos como
máximo. El valor por omisión es `getOption("lupa.nucleos", 2L)`, se
limita a los núcleos disponibles y se publica como
`alcance$nucleos_usados`. Cambiar la cantidad de hilos no cambia los
pares ni los hallazgos, aunque sí puede cambiar el tiempo de ejecución.
`p` es el factor de prefijo de Jaro–Winkler y admite valores entre 0 y
0.25; sólo tiene efecto cuando `metodo = "jw"`. Para los demás métodos
se valida pero `stringdist` no lo utiliza. El aviso interactivo señala
esta perilla: subir `nucleos` puede acortar la etapa de comparación,
pero la ganancia depende de la máquina y de los datos.

`estrategia = "auto"` usa MinHash con bandas LSH sobre todas las filas
exactamente cuando se cumplen estas tres condiciones: hay más de 10.000
filas, `muestra = Inf` y `max_pares` es `Inf` o es mayor o igual que
50.000.000. Si falla cualquiera de ellas, conserva el camino exacto por
teselas o el muestreado que corresponda. La salida declara las bandas,
las filas por banda, las cubetas descartadas y la probabilidad teorica
de colision. Esa probabilidad se refiere al Jaccard de los q-gramas, no
a la medida final (`metodo`). `estrategia = "lsh"` fuerza este camino;
`"teselas"` y `"muestra"` fuerzan el camino exacto por teselas o el
muestreado. Las cubetas que superan `lsh_max_cubeta` se procesan
igualmente por lotes; el parámetro identifica cubetas potencialmente
costosas, pero no descarta sus pares. El alcance separa
`lsh_teselas_cubetas_grandes` (matrices del primer tramo) de
`lsh_lotes_cubetas_grandes` (lotes de filas de las bandas posteriores),
pues no son la misma unidad. Los pares aceptados por ambos recorridos
entran al resumen de Jaccard. Si alguna implementación futura descarta
una cubeta, la garantía se devuelve como `NA` y `lsh_garantia_estado` lo
deja explícito. La familia MinHash usa un hash entero biyectivo y
determinista del vocabulario, con una semilla distinta por función de
hash. No usa el generador de números aleatorios de R ni toca su estado:
el resultado no depende de
[`set.seed()`](https://rdrr.io/r/base/Random.html) ni de
[`RNGkind()`](https://rdrr.io/r/base/Random.html), y la muestra de la
estimación sale del mismo hash. La tabla de consulta de cada hash evita
repetir trabajo para cada celda de la matriz de q-gramas. Antes de
recorrer las bandas se toma una muestra interna y se publica una
estimación reproducible de candidatos. El cronómetro de la medida se
ejecuta durante al menos 50 ms y queda en `resultado$estimacion`,
separado de `alcance` y marcado como no determinista. Es una referencia
de la medida aislada y no estima la firma, las cubetas ni el troceo;
sólo se muestra como aviso en una sesión interactiva. Fuera de una
sesión interactiva se señala una condición silenciosa de clase
`lupa_tiempo_lsh`, sólo en el camino LSH: no se imprime en `stdout` ni
`stderr`. Se puede capturar con
`withCallingHandlers(resultado <- detectar_duplicados_aproximados(...), lupa_tiempo_lsh = function(c) { ... })`.
Como hereda de `message`, un `tryCatch(..., message = ...)` puede
interrumpir la corrida y devolver el valor del manejador; para observar
sin interrumpir use `withCallingHandlers` y, si corresponde,
`invokeRestart("muffleMessage")`. `presupuesto_pares` permite rechazar
el recorrido antes de iniciarlo; sólo se pregunta en una sesión
interactiva. El diagnóstico de Jaccard puede quedar limitado a los
primeros pares del recorrido determinista; `lsh_jaccard_alcance` lo dice
literalmente y no presenta ese prefijo como una muestra representativa.
Con `bloquear_por`, `alcance` separa los pares estructuralmente fuera
del bloqueo de una estimación de los candidatos que se habrían informado
y que quedaron fuera según una muestra determinista. La segunda cantidad
es una estimación, no una cuenta exacta.

## References

Broder, A. Z. (1997)
[doi:10.1109/SEQUEN.1997.666900](https://doi.org/10.1109/SEQUEN.1997.666900)
. On the resemblance and containment of documents. En *Compression and
Complexity of Sequences*, 21–29. Leskovec, J., Rajaraman, A. y Ullman,
J. D. (2020)
[doi:10.1017/9781108684163](https://doi.org/10.1017/9781108684163) .
*Mining of Massive Datasets* (3.ª ed.), capítulo 3.

## See also

[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
[`reportar()`](https://sebollin.github.io/lupa/reference/reportar.md),
[`planificar_limpieza()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)

## Examples

``` r
datos <- data.frame(
  nombre = c("Ana Perez", "Ana Peres", "Luis Diaz"),
  domicilio = c("Calle 1", "Calle 1", "Calle 9")
)
pares <- detectar_duplicados_aproximados(datos)
if (!pares$disponible) pares$razon
```
