# Comparar dos perfiles y detectar deriva estructural

Compara entregas sin exigir que tengan las mismas columnas. Devuelve
cambios de esquema, tipos, faltantes, cardinalidad, rango, patrones y
hallazgos como un objeto de datos filtrable.

## Usage

``` r
comparar_perfiles(anterior, actual, umbral_cambio = 0.05, umbral_error = 0.2)
```

## Arguments

- anterior, actual:

  Objetos producidos por
  [`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  o
  [`analizar()`](https://sebollin.github.io/lupa/reference/analizar.md).
  De un análisis se compara su perfil, `$perfil`: sus mediciones y su
  evaluación tienen su propia serie en
  [`historico_calidad()`](https://sebollin.github.io/lupa/reference/historico_calidad.md).
  Un objeto de
  [`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
  tiene que traer su perfil de muestra
  (`bloque_muestra = "con_muestra"`, el valor por omisión): sin él no
  hay tipos de columna ni nada medido sobre las filas, y se rechaza.

- umbral_cambio:

  Diferencia mínima para considerar significativo un cambio de
  proporción, cardinalidad o rango relativo. Cinco puntos porcentuales
  evita elevar variaciones pequeñas a hallazgo.

- umbral_error:

  Diferencia a partir de la cual un aumento de faltantes o un cambio de
  patrón —uno que aparece, desaparece o cambia de proporción— se
  clasifica como `error`.

## Value

Data frame `deriva_perfil`. `severidad` usa el factor ordenado
`ok < sospechoso < error`; los cambios menores permanecen como filas
`ok` para que la serie sea exportable sin ocultar diferencias. El
atributo `campos_protegidos` declara lo que no se comparó porque la
protección de datos personales lo tapa: un data frame con `columna`,
`campo` y `lado` —`anterior` o `actual`—, la misma forma que usa
[`comparar_equivalencia()`](https://sebollin.github.io/lupa/reference/comparar_equivalencia.md).
Los campos que pueden figurar son `rango` y `vocabulario`. Está siempre,
vacío si no hay nada que declarar, y
[`rbind()`](https://rdrr.io/r/base/cbind.html) une los de todas las
derivas.

`universo_anterior` y `universo_actual` dicen de qué filas sale la cifra
de cada lado: `"tabla_completa"` —un perfil en memoria, una muestra que
cubre la tabla o un agregado SQL calculado sobre la tabla entera—,
`"muestra"` —sólo las filas leídas, o los patrones y el tipo inferido
que
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
buscó en una `muestra` menor que la tabla— o `"mixto"` —los faltantes de
un objeto de
[`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
cuya muestra no cubre la tabla y cuyo resumen no contó los disfrazados:
los `NULL` que cuenta el motor más los disfrazados estimados sobre la
muestra—. Las columnas presentes son las del esquema. El conteo de filas
es de la tabla entera: el total de la fuente o el de un perfil que la
cubre; sin ninguno de los dos —el presupuesto de consultas no alcanzó
para el `COUNT(*)`— la fila `filas` sale `no_comparable`, porque lo que
queda es el tamaño de la muestra. El tipo declarado y la unidad salen de
la clase con que R leyó las filas: de un perfil que no cubre la tabla se
rotulan `muestra`, salvo que el tipo que declara el motor respalde el
cambio. Son `NA` en las filas de configuración, en la fila `muestra` y
en las que declaran algo que no se comparó. La fila de una columna que
no se afirma —`no_comparable`— los conserva: que el cambio no se afirme
no quita de qué filas salió cada lado. Un hallazgo se rotula con las
filas del perfil; el diagnóstico que trabaja sobre una submuestra lo
declara en `cobertura_diagnosticos`.
[`rbind()`](https://rdrr.io/r/base/cbind.html) une una deriva guardada
antes de que existieran estas columnas con ellas en `NA`.

## Details

Los patrones se comparan sobre el resumen acotado que conserva cada
perfil, no sobre los valores originales ni una distribución completa. Si
las dos corridas usaron configuraciones de patrones diferentes, se
informa un error de comparabilidad y esa parte de la comparación se
omite; si lo que cambió es `distinguir_mayusculas` o `expandir`, los
hallazgos que salen de los patrones —el patrón raro y el texto truncado—
tampoco se afirman (ver abajo lo que decide una política). Dos perfiles
que buscaron sus patrones en todas las filas de la tabla tienen la misma
configuración aunque declaren otra `muestra`: con 400 filas, el `1e5` de
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md) y
el `Inf` que
[`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
le pasa a su muestra miden lo mismo. La fila publica lo declarado.

Un perfil DBI con `meta$origen_dbi$muestreo` o con
`meta$alcance$universo_id = "muestra_motor"` describe una muestra de la
tabla fuente. Si uno de los perfiles es de ese tipo, las filas se
comparan con `filas_totales_fuente` cuando está disponible, pero rangos,
cardinalidades, patrones y hallazgos de la muestra no se interpretan
como cambios de la tabla completa. La proporción de faltantes sí se
estima sobre las filas observadas y se compara, con
`universo = "muestra"`. La salida agrega una fila
`muestra / no_comparable`, cuya evidencia dice cómo se leyó cada lado
—el método y si la lectura es reproducible—, y deja fuera esos aspectos;
una muestra distinta no se convierte en un cambio ni en un hallazgo
resuelto. Con el objeto entero de
[`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md),
esos aspectos se toman del resumen SQL: ver la sección siguiente.

[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
también muestrea: cuando la tabla supera `muestra` o
`max_celdas_muestra / columnas` filas (`meta$muestra_efectiva` contra
`meta$filas_totales`), una parte de sus diagnósticos —el dominio, los
patrones, los formatos de fecha, el tipo inferido— lee sólo las filas
elegidas, y el resto sigue leyendo la columna entera. Lo que una lectura
no vio no es algo que se fue ni algo que llegó.

**Una muestra prueba que lo que leyó existe, nunca que algo falta, y de
una proporción —o de lo que el perfil decide con ella: una severidad, un
tipo, que un patrón sea raro— sólo lo que vale para todas las tablas de
las que pudo salir.** Lo que sigue vale entre dos perfiles en memoria y
entre un objeto de
[`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
y un perfil en memoria: el de la base entra con su perfil de muestra,
que leyó `meta$muestra_efectiva` de las `filas_totales_fuente` de su
tabla. Con dos perfiles en memoria, un hallazgo que está en uno solo
sale `resuelto` o `aparecido` sólo si la otra lectura cubrió las filas
sobre las que se calcula su diagnóstico: si cubre su tabla, o si el
diagnóstico se calcula sobre la columna entera —su tipo está entre los
que se midieron así, o en el perfil que trae el hallazgo evaluó más
filas o valores que las filas de su muestra—. Si no, la fila sale
`no_comparable` con sus dos valores, conserva de qué filas salió cada
lado (`universo_anterior`, `universo_actual`) y la descripción dice qué
leyó la otra lectura: con severidad `sospechoso` si el hallazgo era del
perfil anterior, y con la del hallazgo si es del nuevo —existe en la
entrega nueva; lo que no se afirma es que sea nuevo—. Un tipo de
hallazgo cuyo diagnóstico no se midió leyendo la columna entera se trata
como de muestra. La regla es la misma con cualquier cantidad de filas
leídas: dos muestras del mismo tamaño no son las mismas filas cuando la
tabla cambió.

En una columna cuyo tipo se infiere de sus valores —la que R guarda como
texto o como factor, con la clase que traiga encima (`glue`,
`noquote`)—, además, hay decisiones que el perfil toma sobre la muestra
y que condicionan lo que después se calcula sobre la columna entera: el
tipo inferido —decide si corren los diagnósticos numéricos y de fechas,
si se busca el centinela de fecha y si se calculan el rango, la media y
lo demás del resumen— y los formatos de fecha detectados, cada uno con
su estado —las fechas se leen sólo con los formatos `confirmado`, y una
muestra que no ve ninguna fecha inequívoca deja en `candidato` el
formato que otra confirma—. Todo queda publicado
(`columnas$tipo_inferido` y `formatos_fecha`). Si alguna lectura
muestreó y esas decisiones no son las mismas en los dos perfiles, lo que
condicionan no se afirma aunque su diagnóstico lea la columna entera, ni
aunque la otra lectura cubra su tabla —un hallazgo que nace de lo que
decidió una muestra puede no estar en su tabla entera—: los hallazgos de
esa columna que están en un solo perfil —atípicos, centinelas, fechas
imposibles, faltantes disfrazados y todo tipo de hallazgo que no se
midió igual con cualquiera de ellas—, el cambio de severidad o de cuenta
de los que están en los dos, su rango, el alcance del resumen, la deriva
de la media y la dispersión y la proporción de faltantes salen
`no_comparable` con sus dos valores y su severidad, y el cambio de tipo
inferido también. Los hallazgos que se midieron iguales con cualquiera
de ellas —espacios, caracteres invisibles, codificación, mayúsculas,
formas Unicode, columnas duplicadas— se comparan como siempre. En las
demás columnas el tipo es el de su clase, que no depende de los valores,
y se compara como siempre.

Que los dos perfiles decidan lo mismo tampoco alcanza: con el 79 % de
una columna de texto en números, dos muestras pueden inferir `doble` y
la tabla entera es de texto. El perfil trae con qué saberlo, porque el
resumen se calcula sobre la columna entera y cuenta los valores que no
cumplen el tipo (`n_valores_excluidos_resumen`). Si lo cumple menos del
80 % que exige
[`inferir_tipo()`](https://sebollin.github.io/lupa/reference/inferir_tipo.md),
o esas cuentas no lo deciden y la muestra tampoco lo prueba, lo que sólo
existe con ese tipo sale `no_comparable`: el rango, el alcance del
resumen, la media y la dispersión, los atípicos, las fechas y las horas
inválidas y los demás diagnósticos de números y de fechas —con un tipo
de fecha, también los faltantes, que suman los centinelas de fecha
escritos—. Los que salen igual con cualquier tipo, como la cardinalidad
alta o un número escrito como texto, se comparan como siempre.

Si además las dos lecturas son de distinta cantidad de filas y alguna es
una muestra —otra `muestra`, otro `max_celdas_muestra`, otra cantidad de
columnas, o una tabla que cruzó el tope—, la salida agrega la fila
`muestra / no_comparable`, con las filas leídas y el total de cada
tabla. Nada se quita. Rangos, cardinalidades, faltantes, vocabulario y
derivas salen de la columna entera y se comparan como siempre, con la
salvedad de esas decisiones. También la severidad y la cuenta de un
hallazgo que sigue, si su diagnóstico lee la columna entera. Las de uno
que lee la muestra —un valor fuera de dominio, una fecha futura— salen
de la proporción de lo leído, y su cambio se afirma con la regla de las
proporciones (abajo). Cinco valores son los que hacen falta para decidir
si una regla de dominio inferida falla en valores sueltos o en la
columna entera: de una muestra con menos no se afirma el cambio de una
lectura a la otra, ni si con las cotas de su proporción la tabla puede
quedar del otro lado del tope que las separa.

Los patrones se buscan en las filas leídas, así que uno que está en un
solo perfil sale `aparecido` sólo si la lectura anterior cubría su tabla
y `desaparecido` sólo si la cubre la nueva. Si no, y las cotas de las
dos lecturas (abajo) prueban que su proporción cambió en las tablas,
sale `modificado` con el patrón en los dos valores: la tabla que no se
leyó entera puede tenerlo en las filas que no se leyeron. Si no lo
prueban, o el cambio no llega a `umbral_cambio`, sale `no_comparable`
con sus dos valores, y no es un `error`. Vale también con la misma
cantidad de filas leídas, y entonces sin fila `muestra`: dos muestras
del mismo tamaño no son las mismas filas cuando la tabla cambió —una
fila vieja sale de la muestra desplazada por una nueva, y entra cuando
otras cambian o se van—. La proporción de uno que está en los dos es la
de las filas leídas: con esa cuenta, la de la tabla puede estar entre
dos cotas, y el cambio se afirma si las de una entrega y las de la otra
no se tocan (al nivel 0,001, con la distribución hipergeométrica: cuenta
cuántas filas quedaron sin leer). Si se tocan, la diferencia cabe en lo
que cambia una muestra de las mismas filas a otra, y la fila sale
`no_comparable` con su `delta`, su severidad y las cotas. Con 100.000
filas leídas, la `muestra` por omisión, las cotas están a menos de un
punto; con 35, a más de veinte. La severidad de un cambio afirmado es la
del cambio que esas cotas prueban y no la de `delta`: si la muestra ve
20,2 puntos y prueba 17,5, es `sospechoso`, y `evidencia` lo dice.

Que un patrón sea **raro** también es un juicio sobre esa proporción: el
que es el 4 % de una muestra puede ser el 6 % de la tabla, y no ser
raro. Un `patron_raro` de una muestra sale `aparecido` o `resuelto`,
contra una lectura que cubre su tabla, sólo si alguno de sus patrones es
raro y el dominante lo es con las cotas del 99 %; y el cambio de su
cuenta, si las de una entrega y las de la otra no se tocan.

Los nombres de columnas y las configuraciones que contienen texto del
usuario se comparan por sus bytes, no por la marca de codificación ni
por la intercalación del locale.

Eso alcanza mientras los bytes lleguen intactos, y hay un caso en que no
llegan y **no depende de este paquete**: el formato RDS 3 —el de
[`saveRDS()`](https://rdrr.io/r/base/readRDS.html) por omisión— anota la
codificación nativa de quien escribe, y al leer *traduce* desde ella el
texto que no declara la suya. Un perfil guardado bajo `LC_CTYPE=C` y
releído bajo otro locale puede volver con el texto cambiado; en Windows
el cambio es silencioso, porque ahí la conversión no falla.

Cuando eso pasa, el perfil releído **está** alterado, y conviene saber
qué alcanza a ver esta función. Compara las **propiedades medidas** de
cada columna, los hallazgos, el alcance del resumen y las
configuraciones declaradas —no los valores uno por uno—: la columna
`aspecto` del resultado nombra, fila por fila, qué se comparó, y es la
enumeración viva. **Un cambio de texto que no altera ninguna propiedad
medida no aparece**: por ejemplo, si la moda de una columna de texto
libre pasa de `"Basico"` a `"Casico"` —mismo largo, misma forma de
patrón, mismos conteos—, la comparación devuelve cero filas. En una
columna categórica sí aparece, porque su vocabulario se compara (ver más
abajo), pero sólo ahí. Por eso el remedio ante una relectura sospechosa
no es confiar en la comparación para detectarla.

El remedio es una línea, `saveRDS(perfil, archivo, version = 2)`, porque
ese formato no anota codificación nativa y por lo tanto no traduce nada.
La persistencia propia del paquete
—[`guardar_historico()`](https://sebollin.github.io/lupa/reference/guardar_historico.md)
y
[`guardar_analisis()`](https://sebollin.github.io/lupa/reference/persistir_analisis.md)—
ya lo usa. Las claves internas que agrupan hallazgos también se
normalizan por bytes; por eso dos perfiles idénticos no emiten avisos
espurios bajo C.

Que la **moda** no se compare es una **decisión**, no un pendiente: la
moda es un valor, no una propiedad medida, y cambia con cualquier
corrimiento normal de los datos, así que compararla llenaría la deriva
de filas que no son deterioro. Quien necesite detectar una relectura
corrompida tiene el remedio de una línea que está más arriba, que la
evita en lugar de detectarla.

El **vocabulario** de una columna categórica sí se compara: el conjunto
de sus valores, que
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
guarda en `general$vocabulario` para las columnas de texto o factor de
hasta 20 valores distintos de hasta 64 caracteres. Un faltante
disfrazado —`"NA"` escrito, un centinela— no es un valor del
vocabulario: la comparación lo informa en los faltantes y no lo cuenta
dos veces. Una entrega que cambia todos sus valores con la misma forma
—`A`/`B` por `X`/`Y`, en las mismas proporciones— no mueve la
cardinalidad, los faltantes ni los patrones, y salía sin ninguna fila.
La fila `vocabulario / modificado` nombra los valores que aparecieron y
los que desaparecieron con su proporción, y `delta` es la proporción de
filas que llevan valores que la otra entrega no tenía, la mayor de las
dos direcciones, sobre **todas** las filas de la entrega, con sus
faltantes: un valor cambiado en 1 de 1000 filas pesa 0,001 aunque las
otras 999 falten. `sospechoso` desde `umbral_cambio`, `error` desde
`umbral_error`, y `ok` por debajo, sin dejar de publicarse.

Un valor que está en una sola entrega **no cuenta para la severidad si
puede faltar de la otra por azar**: con `k` filas del valor, `n` filas
en la entrega donde aparece y `m` en la otra, si las dos salen de la
misma población las `k` caen todas del mismo lado con probabilidad
`(n / (n + m))^k`; por encima de 0,01 el valor se nombra en la evidencia
—«puede faltar del otro lado por azar»— y no gradúa la fila. Medido
sobre réplicas de una misma población —30 contra 300 filas con una
categoría del 5 %, 40 contra 40 con dos del 4 y el 6 %—, la fila pasa de
`ok` en menos del 1 % de ellas. El precio está entre entregas chicas:
una categoría nueva real del 10 % llega a `sospechoso` en menos de una
de cada diez entregas de 40 filas por lado, y en todas desde 200. Si los
dos vocabularios son el mismo salvo espacios en los bordes y mayúsculas
—lo que deja `recortar_espacios`—, la fila sale `ok` y la evidencia dice
que el vocabulario cambió sólo de forma. Por **decisión**, el
corrimiento de proporciones entre valores que siguen en las dos entregas
no gradúa la fila —sólo se informa en la evidencia, como distancia de
variación total—: la misma distribución de cuatro categorías
remuestreada en 200 filas lo mueve 0,06 de mediana, y esa alarma sería
del azar; por eso dos valores que intercambian su peso sin que aparezca
ni desaparezca ninguno no dan fila de vocabulario. El cambio de la
distribución lo mide `deriva_categorias`, más abajo. No se compara el
vocabulario de una columna con cardinalidad alta —con el mismo criterio
que su hallazgo `alta_cardinalidad`— ni el de una cuyos valores son
todos distintos, que es un identificador y renueva sus valores en cada
entrega, ni el de una con valores de más de 64 caracteres, que es texto.
**Límite declarado**: el vocabulario se guarda hasta 20 valores
distintos. Si un lado tiene más de 20, la fila dice `no_comparable` con
severidad `ok`; si los dos tienen más de 20 no hay fila de vocabulario,
así que una columna de 21 valores que reemplaza uno solo de ellos, o
todos por otros de la misma forma, puede no dar ninguna fila. Un perfil
sin `general$vocabulario` se declara con la fila de campos ausentes:
`sospechoso` si es de la 0.1.2 o anterior, que no lo guardaban, y
`error` si su versión sí. El de una columna protegida o sin valores
publicados (`incluir_valores = FALSE`) no se guarda y se declara en
`campos_protegidos`.

### Deriva de la distribución

Una media que se corre 25 con desvío 15, o un reparto 50/50 que pasa a
80/20, no mueven el rango, los faltantes ni la cardinalidad. Se miden
con lo que el perfil ya guarda —media, desvío, cantidad de valores y
frecuencias del vocabulario—, con una medida de **tamaño de efecto** y
no con un p-valor: con muchas filas cualquier diferencia es
«significativa» (Lin, Lucas y Shmueli, 2013), y la pregunta es si es
grande. Pero con pocas filas el tamaño solo es ruido, así que cada fila
exige además que la diferencia supere el ruido de muestreo con z = 3,29
(p = 0,001 bilateral). Las filas, con `cambio = "modificado"`, `delta`
en la medida y su valor, los umbrales y el ruido en `evidencia`:

- `deriva_media`: diferencia de medias estandarizada,
  `(media actual - media anterior) / sqrt((desvío anterior^2 + desvío actual^2) / 2)`
  (Cohen, 1988; Austin, 2009). `sospechoso` desde 0,2 y `error` desde
  0,8, en cualquier sentido. Ruido: error típico de Welch. Si la grilla
  en la que caen los valores (el paso del redondeo, estimado por los
  decimales de los extremos y de la moda) cambia cuatro veces o más
  entre las entregas, o una no la tiene, y la de un lado es gruesa
  (valores repetidos y un paso mayor que su desvío), el corrimiento se
  evalúa descontando lo que el redondeo puede explicar, a lo sumo la
  mitad del paso en cada media, y la fila lo dice. Enteros dispersos en
  un rango ancho tienen la misma grilla que enteros juntos: no cuentan
  como un cambio.

- `deriva_dispersion`: razón entre los desvíos. `delta` es desvío actual
  sobre anterior; `sospechoso` desde 1,5 veces (o 1/1,5) y `error`
  desde 2. Mira el cambio de varianza sin cambio de media. El perfil no
  guarda la curtosis, y el ruido de un desvío depende de ella: se la
  acota con los extremos y el desvío del propio perfil (una cota, así
  que no subestima el ruido). No se compara con menos de 20 valores por
  lado; entre 20 y 49 el error típico usa la varianza de Bonett (2006)
  con un piso de 6 para la curtosis, y se pide que cada lado tenga al
  menos tres valores distintos. Tampoco si un solo valor explica más de
  la cuarta parte de la suma de cuadrados (una columna casi constante
  con un valor lejano: su desvío es ese valor). Si la grilla de los
  valores cambia cuatro veces o más entre las entregas (otra resolución
  o un redondeo distinto), la razón se evalúa descontando lo que el
  redondeo puede explicar, a lo sumo la mitad del paso en cada desvío
  (desigualdad de Minkowski), y la fila lo dice; si el paso medio entre
  valores distintos no se calcula en un lado, no se compara. Con menos
  de 50 valores o con otro paso, tampoco se compara si algún lado tiene
  al menos dos atípicos de Tukey y el 2 % o más de sus valores (un
  centinela o una cola pesada que cae en una muestra y no en la otra), y
  el paso sólo se descuenta en un lado con valores repetidos.

- `deriva_categorias`: PSI (índice de estabilidad poblacional;
  Siddiqi, 2006) del reparto entre los valores que están en las dos
  entregas, con los cortes convencionales 0,1 (`sospechoso`) y 0,25
  (`error`). Los valores que aparecen o desaparecen los dice la fila
  `vocabulario`, y no se cuentan dos veces. Las clases que esperarían
  menos de cinco filas por lado se juntan (Cochran, 1954). El PSI
  equivale, a segundo orden, al chi-cuadrado de homogeneidad reescalado
  por `1/n1 + 1/n2` (Yurdakul, 2018), así que el ruido esperado es
  `qchisq(0,999, k - 1) * (1/n1 + 1/n2)`; la evidencia lo informa junto
  a la distancia de variación total. Cuando esa vía calla porque una
  entrega tiene pocas filas, cada categoría se prueba contra el resto
  con la prueba exacta de Fisher, con Bonferroni sobre las categorías
  para sostener el nivel 0,001 de la columna, y con el PSI de esa
  categoría contra el resto (mismos cortes) como tamaño del efecto.

- `conteo_hallazgo`: un hallazgo que sigue con la misma severidad pero
  afecta a más (o menos) filas, `agravado` o `atenuado`. Se compara la
  proporción de filas afectadas, y sólo si cambia al menos
  `umbral_cambio` y por encima del ruido de dos proporciones: de 1 fila
  en 100 a 2 en 100 no hay fila; de 50 % a 60 % de 2.000 filas sí. Sube:
  `sospechoso`, `error` desde `umbral_error`; baja: `ok`. No se comparan
  así los hallazgos que ya tienen su aspecto —`faltantes`,
  `faltantes_disfrazados`, `alta_cardinalidad`—, ni `outliers`, cuyos
  límites de Tukey se mueven con los datos de cada entrega, ni los que
  cuentan cómo están escritos los valores —`espacios_sobrantes`,
  `mayusculas_inconsistentes`, `normalizacion_unicode`—, ni los que
  cuentan coincidencias entre filas —`filas_duplicadas`, `casi_clave`,
  `valor_concentrado`: con la misma distribución, más filas son más
  coincidencias, y la proporción crece con el tamaño de la tabla—, ni
  `fecha_futura` cuando las dos corridas tienen fechas distintas (cuenta
  contra la fecha de la corrida). Tampoco se compara un conteo si cambió
  su universo: los faltantes de la columna (o de cualquiera, en un
  hallazgo de la tabla) o la resolución de una columna numérica, que
  cambia los repetidos. De los pares de `duplicados_aproximados` —cada
  uno es un hallazgo— se compara cuántos hay: los pares por fila, con
  los mismos umbrales, y sólo si el cambio también supera el que explica
  el tamaño de la tabla (los pares por par posible, que tienen que
  cambiar al menos 1,25 veces) y el que explica cómo se agrupan: una
  fila más en un grupo de cincuenta iguales son cincuenta pares más. Si
  un perfil de una versión anterior no dice cómo se agrupan, la fila
  sale `no_comparable`. Cuentan todos los que halló la búsqueda, no los
  que el perfil muestra (`max_resultados`): que los más cercanos dejen a
  los demás fuera de los que se muestran no los hace `resuelto`. Con LSH
  del lado que tiene menos, si el otro no buscó igual, la fila sale
  `no_comparable`.

Nada de esto se publica si cambió el tipo declarado o la unidad de la
columna, si la comparación ya publica para esa columna una fila
`no_comparable`, si la columna está protegida, si un lado es una muestra
de la tabla (la fila `muestra` lo declara) o si un perfil no trae un
campo que la decisión necesita. La abstención es **por columna**: la
política de centinelas distinta o no registrada saca las columnas con
faltantes numéricos disfrazados; una aplicabilidad o columnas opcionales
distintas, las columnas que cambiaron de declaración; un perfil de una
versión anterior sin `unidad`, las columnas cuya unidad declara el otro
(si ninguno la declara, se compara). Una columna constante que pasa a
otra constante se publica como `deriva_media`, sin medida estandarizada
(`delta` es `NA`). Los valores que difieren sólo en espacios de los
bordes o en mayúsculas son el mismo valor para `deriva_categorias`, como
en la fila `vocabulario`. La media dice lo observado: si la columna no
declara su unidad en los dos perfiles, la descripción avisa que puede
ser un cambio de unidad. La dispersión no se compara si cambió la
resolución de la columna (el paso medio entre sus valores distintos
cambia cuatro veces o más, o sólo uno de los lados tiene menos de tres
valores distintos: una entrega a 2 decimales y otra a 0), una heurística
con lo que el perfil guarda, no una medición de los decimales.
**Límites**: el perfil no guarda cuantiles ni histograma, así que no hay
prueba de Kolmogórov-Smirnov ni PSI numérico con cortes por deciles; un
cambio de forma que deja iguales la media y el desvío —un corrimiento de
cola que se compensa— no se ve, y el rango y los hallazgos son lo que
queda. El umbral no es un argumento: son las convenciones citadas. Quien
no quiera estas filas las filtra por su `aspecto`: `deriva_media`,
`deriva_dispersion`, `deriva_categorias` y `conteo_hallazgo`.

Referencias: Cohen, J. (1988), *Statistical Power Analysis for the
Behavioral Sciences*, Erlbaum; Austin, P. C. (2009), *Statistics in
Medicine* 28(25); Siddiqi, N. (2006), *Credit Risk Scorecards*, Wiley;
Yurdakul, B. (2018), *Statistical Properties of Population Stability
Index*, Western Michigan University; Lin, M., Lucas, H. C. y Shmueli, G.
(2013), *Information Systems Research* 24(4); Cochran, W. G. (1954),
*Biometrics* 10(4); Bonett, D. G. (2006), *Applied Psychological
Measurement* 30(5).

Las **marcas del plan de limpieza** —`.fila_duplicada`,
`.grupo_duplicado`, `.ausente_<columna>` y `.outlier_<columna>`— se
reconocen por lo que deja
[`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md),
no por el nombre: el atributo `marcas_limpieza` de sus datos nombra cada
marca que agregó, y
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md) lo
guarda en `general$marcas_limpieza`. Una marca que aparece o desaparece
se publica con severidad `ok`, porque la tabla cambió de forma por la
limpieza que se pidió y no por la entrega, y un hallazgo sobre una marca
—los `NA` de `.grupo_duplicado` significan que la fila no está en ningún
grupo— también, con la razón en la descripción. Una columna del usuario
con uno de esos nombres es una columna del usuario: si desaparece, es
`error`, como cualquiera. Una marca cuya huella ya no coincide con la
que guardó
[`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md)
en alguna de las dos entregas —la tabla cambió después de limpiar, por
ejemplo al quedarse con algunas filas o al ordenarla— sigue publicándose
con `ok` al aparecer o desaparecer, y la evidencia lo dice. Un cambio de
`hallazgo` o `severidad_hallazgo` sobre una columna sale `ok` solo si la
columna es marca `coincide` en cada entrega donde está, según el estado
que publica `general$marcas_limpieza` por posición, y su nombre no se
repite en un perfil que publica la posición: en las dos, si la columna
está en las dos; en la que la tiene, si aparece o desaparece. Si es
marca en una sola de dos entregas que tienen la columna —la otra volvió
de un CSV, de [`merge()`](https://rdrr.io/r/base/merge.html),
[`cbind()`](https://rdrr.io/r/base/cbind.html) o
[`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md),
o usa ese nombre para una columna del usuario—, o es `desactualizada`,
`no_coincide` o `sin_huella` en alguna, sus hallazgos se comparan como
los de cualquier columna, con su severidad. Una marca que está en las
dos entregas y cambió de estado —de `coincide` a `desactualizada` o a
`no_coincide`, o al revés— tiene su fila, `aspecto = "columna"` y
`cambio = "modificado"`, con los dos estados y severidad `sospechoso` si
dejó de coincidir. Un registro sin huella —el de una versión anterior, o
uno armado con la tabla `general$marcas_limpieza` de un perfil— no
permite confirmar la marca, y la comparación sigue lo que diagnosticó
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md) en
cada entrega: los hallazgos de la columna se comparan con la severidad
que tienen en su perfil, como los de cualquier columna, y la descripción
de la fila dice que el registro no trae huella. Las filas que gradúa la
comparación y no el perfil —un hallazgo `resuelto`, `no_evaluado` o
`no_comparable`— lo dicen también, sin atribuirle la severidad a
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
—salvo la del hallazgo que sólo trae el perfil nuevo y no se afirma
`aparecido` porque la lectura anterior fue una muestra, que conserva la
severidad de su perfil—; y si el nombre de la columna se repite en la
tabla, la fila dice que no se sabe de cuál de las columnas es el
hallazgo. Que la marca aparezca o desaparezca sigue saliendo `ok`, como
cuando la marca no coincide, y la evidencia dice que no se pudo
confirmar; una marca sin huella no tiene estado que comparar y no
publica la fila `modificado`. Para que la comparación vuelva a
reconocerla hay que rehacer la marca sobre los datos de hoy: quitar las
columnas de marca —`.fila_duplicada` y `.grupo_duplicado` van juntas— y
volver a planificar y aplicar la limpieza las marca de nuevo, con
huella. El atributo sobrevive a quedarse con algunas filas
(`datos[filas, ]`, [`head()`](https://rdrr.io/r/utils/head.html),
ordenar), a [`rbind()`](https://rdrr.io/r/base/cbind.html) y a cambiar o
quitar una columna con `$<-` o `[[<-`; lo pierden la selección de
columnas con `[` (`datos[, columnas]`, `datos[columnas]`),
[`cbind()`](https://rdrr.io/r/base/cbind.html),
[`merge()`](https://rdrr.io/r/base/merge.html),
[`subset()`](https://rdrr.io/r/base/subset.html),
[`transform()`](https://rdrr.io/r/base/transform.html) y un viaje por
CSV. Sin el atributo, las marcas se comparan como columnas del usuario
—ruido, no silencio—; por eso conviene perfilar el objeto que devolvió
[`aplicar()`](https://sebollin.github.io/lupa/reference/planificar_limpieza.md).

Entre las propiedades comparadas está la **unidad** en la que la columna
publica sus cifras, con la misma severidad que un cambio de tipo: dos
entregas con los mismos valores y la unidad cambiada de `m` a `km` son
un cambio real —la cifra dejó de significar lo mismo— y la comparación
lo informa en una fila. Un perfil guardado por una versión anterior del
paquete, que no registra la unidad, no hace mentir la comparación: esa
parte se declara **no comparable**, como el resto de los campos
ausentes.

El **rango** se compara por los valores de sus extremos, no por su texto
impreso: un cambio chico sale como fila `ok` y uno que alcanza
`umbral_cambio` —medido contra el ancho del rango anterior— como
`sospechoso`, sin que `options(scipen)` ni `digits` muevan el veredicto.
Cuando el perfil conserva los extremos exactos de un entero que no entra
en un doble —un `integer64` por encima de 2^53, o un entero escrito como
texto—, esos extremos se comparan con aritmética exacta. Los números se
publican con la escritura más corta que vuelve al valor, así que dos
extremos distintos nunca se imprimen iguales; la marca decimal sigue a
`OutDec`, y con coma decimal los extremos se separan con punto y coma
(`[1,5; 3]`).

Una columna **protegida** no publica su rango, y la comparación tampoco
lo compara: lo declara en el atributo `campos_protegidos`, con la misma
regla que
[`comparar_equivalencia()`](https://sebollin.github.io/lupa/reference/comparar_equivalencia.md).
Si la protección de una columna cambia entre las corridas con la misma
política —por ejemplo, porque la proporción de documentos válidos cruzó
el umbral de verificación—, el cambio se informa con una fila propia,
`aspecto = "proteccion"` y severidad `sospechoso`, en lugar de un cambio
de rango que no ocurrió en los datos. Si lo que cambió es la política
entera, ya lo dice la fila `configuracion_proteccion` y no se repite por
columna.

Además de los patrones que aparecen y desaparecen, se informa el
**cambio de proporción** de un patrón que sigue en el resumen cuando
alcanza `umbral_cambio`: `sospechoso`, o `error` desde `umbral_error`,
en las dos direcciones. Que los cambios menores no generen fila es una
**decisión**, a diferencia de los faltantes: serían una fila por patrón
en cada entrega. Si el resumen de un lado estaba **lleno** —la columna
tenía más formas que `max_patrones`—, un patrón que falta en él pudo
quedar por debajo del corte, y no se afirma que apareció o desapareció:
la fila dice `no_comparable`, con severidad `ok`, salvo que el cambio
que sí se puede garantizar —contra la menor proporción que guardaba ese
resumen— alcance el umbral; entonces dice `modificado` y `delta` es esa
cota. De un patrón que no está en ninguno de los dos resúmenes no se
sabe nada: si alguno puede tener `umbral_cambio` de los valores o más,
una fila `no_comparable` de la columna, sin patrón, lo dice con lo que
puede tener a lo sumo. Con los veinte patrones por omisión no pasa.

La **cardinalidad** no tiene una dirección buena: que caiga la tasa de
valores distintos de un identificador es un deterioro, y que suba la de
una columna de categorías también. Por **decisión**, un cambio
significativo de cardinalidad es `sospechoso` en los dos sentidos. Los
faltantes sí la tienen: que bajen es una mejora y queda `ok`.

Una columna que cambia de **familia de tipo** —una fecha que llega como
los días que la cuentan, un lógico como 0 y 1— tiene su fila de tipo,
con severidad `error`. No tiene otro rango ni otros problemas: son otros
los diagnósticos que corren. El rango sale `no_comparable` con los dos
valores, porque días y fechas no se comparan, y también los hallazgos
que sólo encuentra uno de los dos tipos, como una fecha futura o un
posible dato personal. Los que salen iguales con cualquiera —faltantes,
constantes, atípicos, claves repetidas— se comparan como siempre. Pasa
al comparar una tabla de SQLite, que guarda fechas y lógicos como
números, con la misma en memoria o en otro motor. Una columna que llegó
sin ningún valor no tiene tipo, y se compara como siempre.

Las columnas que aparecen o desaparecen generan cambios estructurales de
severidad `error`, pero no impiden comparar las columnas compartidas. Un
hallazgo de una columna retirada no se presenta como resuelto.

Un hallazgo que ya no aparece se informa como `resuelto` sólo si el
diagnóstico volvió a evaluarse. La lectura de la escala de 0 a 1 de una
proporción (ver `dominios` en
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)),
además, sólo si la columna ya no tiene valores en `(1, 100]`: si siguen
—la escala de 0 a 1 dejó de ser plausible o los nombra `escala_mixta`—,
el cambio es `modificado`, con severidad `sospechoso` y las cuentas del
perfil nuevo, que el perfil guarda en `meta$dominios$escala_unitaria`
aunque no publique el aviso. La columna se identifica por su posición,
apareada como el resto de la comparación (las homónimas, por su orden),
y se leen las cuentas de esa columna. Si no se puede ubicar o aparear, o
si el perfil nuevo no dejó constancia de haber evaluado la lectura en
ella (`meta$dominios$lectura_escala_unitaria`: un perfil de una versión
anterior del paquete, o una regla declarada o apagada), el cambio es
`no_comparable`, con el motivo, y no `resuelto`. Si el perfil nuevo lo
declinó —y lo dice en su `cobertura_diagnosticos`—, el cambio se informa
como `no_evaluado` con severidad `sospechoso`, porque no se sabe si el
hallazgo sigue: dejar de mirar no es lo mismo que arreglar. Una fila de
esa cobertura sin columna declina el diagnóstico en toda la tabla,
también en cada columna: un grupo de columnas iguales comparado con una
entrega sin filas sale `no_evaluado`, no `resuelto`. Lo mismo si el
perfil nuevo apagó el diagnóstico con su argumento o retiró la
declaración que lo habilita, cosa que se lee en `meta`:
`casi_duplicados_vocabulario = FALSE`, `ausencia_estructural = FALSE`,
`variantes_equifrecuentes_vocabulario = FALSE`,
`analizar_dependencias = FALSE`, una `clave` retirada o declarada sobre
otras columnas, una columna retirada de `columnas_sin_ceros`,
`columnas_no_negativas`, `columnas_personales` o `aplicabilidad`, y
`duplicados_aproximados` apagado o corrido sobre otras columnas —lo que
corrió queda en `perfil$duplicados_aproximados`; si corrió sobre las
mismas columnas con otros parámetros, también con otro `bloquear_por` o
con las columnas en otro orden, la fila
`configuracion_duplicados_aproximados` lo declara y lo que encontraron
no se afirma—; la descripción nombra el argumento. Con la estrategia
LSH, la que usa `"auto"` con más de 10.000 filas, un par cercano que no
está puede ser uno que LSH no vio. Que vea un par depende sólo de sus
dos textos, así que entre dos perfiles que buscaron igual —la misma
`lsh_version_busqueda` y los mismos parámetros, en
`perfil$duplicados_aproximados$alcance`— se afirma que apareció o que se
resolvió, de los que esa búsqueda ve. Contra la comparación de todos los
pares, que es la de una tabla más chica, o contra un perfil de la 0.1.2
o anterior, no se afirma. Al revés, un hallazgo que aparece porque el
perfil nuevo encendió o declaró lo que lo habilita sigue saliendo
`aparecido`, y su descripción dice que el anterior no lo evaluaba. Lo
que un diagnóstico decide en una columna donde la cobertura de alguno de
los dos perfiles dice que no recorrió todo su insumo —le faltaba un
paquete opcional, como `stringdist`, o un tope lo cortó:
`max_largo_valor_vocabulario`, que deja afuera los textos más largos y
forma los patrones sin ellos, `max_trabajo_vocabulario`, los topes de la
búsqueda de dependencias funcionales, de las relaciones de orden y
aritméticas, de la ausencia estructural y de la geometría (la lista, en
`cobertura_diagnosticos` de
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md))—
se afirma sólo si el perfil que no lo tiene prueba que tampoco estaba en
lo que no miró. Sin esa prueba, un hallazgo que aparece, se resuelve o
cambia, y los patrones de esa columna, salen `no_comparable` con el
motivo, y uno que ya no está, `no_evaluado`; la cobertura nombra lo que
faltó en `dependencia`. Que los dos perfiles hayan dejado afuera lo
mismo no es una prueba: el mismo documento con `&amp;` en las dos
entregas esconde la misma entidad en las dos. De los textos más largos
que `max_largo_valor_vocabulario` la prueba la da el perfil: guarda, por
diagnóstico, si alguno puede tener un carácter de control, un salto de
línea, una entidad HTML, texto mal decodificado, una forma Unicode
partida o una variante de mayúsculas —con la misma búsqueda que usa el
diagnóstico para descartar valores, que se equivoca sólo hacia «puede»—,
y los patrones que tienen, sin decir ningún valor. Un documento limpio
no frena nada. La proporción de un patrón es la de la columna entera,
con los textos que no entraron: es la que se compara, y por eso puede no
ser la que muestra el resumen del perfil; la cuenta de `patron_raro`,
igual. Se guardan los cincuenta patrones más frecuentes de esos textos,
de hasta cien caracteres, y de los demás una huella y cuántas filas los
tienen: alcanza para saber si uno apareció, se fue o cambió su
proporción, y la fila lo dice sin escribirlo
(`[patrón que el perfil no escribe]`). Si uno que se compara puede ser
de los que no entraron en la lista o no se leyeron enteros, o quedó por
debajo de un resumen lleno, se afirma lo menos que cambió, si alcanza el
umbral, y si no sale `no_comparable`. Ningún cambio que alcance
`umbral_cambio` queda sin una fila: si uno de los perfiles no guarda con
qué comparar —una columna protegida, una versión anterior— y esos textos
pesan lo bastante, una fila lo dice. En una columna protegida no se
guarda nada que distinga un texto de otro: ni sus patrones ni qué puede
haber en ellos, y lo que el corte decide no se afirma. No hay prueba de
los duplicados aproximados en un texto largo, ni del vocabulario
recortado por `max_trabajo_vocabulario`, ni de la geometría recortada
por su presupuesto, ni en un perfil guardado por una versión que no la
registraba. La 0.1.2 y las anteriores escribían la fila de cobertura sin
nombrar el tope: si su motivo dice que la búsqueda no llegó al final,
frena ese diagnóstico en las columnas que nombra (los de la ausencia, en
toda la tabla); si explica que no aplicaba, o por qué no publicó algo
que sí miró, no frena nada. De los topes de la ausencia la prueba es
correr lo que quedó afuera sin su p-valor, que es lo que cuesta: un par
de columnas que no alcanza el efecto mínimo no puede dar el hallazgo, ni
una columna sin ausencias suficientes, ni cambia un bloque de faltantes
conjuntos una que no falta en sus filas. Si una columna que quedó afuera
cambia lo que un diagnóstico le deja al siguiente —la cubre un bloque, o
la explica otra—, se frenan las columnas donde eso cambia el hallazgo y
no toda la tabla. En una tabla muy grande no se prueba y no se afirma.
Si a los dos perfiles les faltó el mismo paquete opcional, se compara lo
que los dos buscaron. Un corte frena sólo lo que pudo esconder, inventar
o contar mal. El presupuesto de geometrías decide las inválidas y las
que caen fuera del dominio; el CRS sin declarar, los tipos mezclados y
las vacías se leen de la columna entera y se comparan, salvo que la
columna llegue como texto o WKB, donde deja valores sin leer. Un texto
largo que aparece no frena el carácter de control, la entidad HTML o la
variante de mayúsculas que se encontró en los otros valores. El
presupuesto de pares de las dependencias frena los pares que no comparó,
en el sentido en que no los comparó. Y el tope de un diagnóstico de la
ausencia frena también los que corren después de él: una columna que no
entró en los faltantes conjuntos se publica como ausencia estructural.
Un hallazgo de varias columnas —un grupo de columnas duplicadas, una
relación entre columnas— se compara por el contenido de sus columnas, no
por sus posiciones en la tabla: reordenar columnas no hace aparecer ni
desaparecer un grupo. Sólo no se presenta como resuelto si alguna de sus
columnas desapareció. Un grupo de columnas duplicadas que se separa sólo
porque una de sus columnas cambió de tipo declarado —un entero que llega
como doble— se publica `no_evaluado`, con severidad `sospechoso`: el
diagnóstico sólo iguala columnas del mismo tipo y no volvió a
compararlas, salvo que el perfil nuevo ya muestre valores distintos
(otros faltantes, otra cantidad de distintos, otro mínimo o máximo); y
uno que aparece sólo por un cambio de tipo sale `aparecido` con esa
causa en la descripción. Si el tope de un diagnóstico deja un hallazgo
fuera del alcance nuevo, se publica `no_evaluado` con el motivo de
cobertura. La proximidad de vocabulario también puede dejar pares con
frecuencias parejas bajo su piso de asimetría sin emitir un hallazgo;
esa cobertura parcial se conserva como `no_evaluado` al comparar, aunque
el diagnóstico haya recorrido todos sus valores. Cada argumento de
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
tiene su lugar en la comparación: habilita un diagnóstico, es una vara
—su cambio se declara en la fila `configuracion_umbrales`, que incluye
los umbrales de las relaciones de orden y aritméticas entre columnas y
de las dependencias funcionales, los del vocabulario y
`datos_personales_permitidos`, `validadores_personales`,
`umbral_documento_verificado` y `muestra_validadores`—, tiene su propia
fila de configuración, acota el trabajo y lo declara en
`cobertura_diagnosticos` —su cambio, en la fila `configuracion_limites`,
si cortó en alguno de los dos perfiles—, o no cambia los hallazgos. Una
vara que uno de los dos perfiles no registra —todas las versiones
publicadas las registran— no se compara en esa fila: se declara en otra,
`no_registrado`, y no se afirma ningún hallazgo (no se sabe cuál movió).
Una política que decide todo en una columna decide también sus medidas,
y las que puede mover salen `no_comparable` con sus dos valores si su
fila se publica. La regla de aplicabilidad las mueve todas: el rango, la
cardinalidad, los faltantes, el vocabulario, los patrones, el tipo
inferido y la deriva de la distribución. Una lista de centinelas o de
cadenas de ausencia, los faltantes, el alcance del resumen, el
vocabulario, los patrones y la distribución; la cardinalidad y el tipo,
no, porque se miden sobre la celda guardada. El rango, sólo si mueve un
extremo: si el valor declarado es el mínimo o el máximo del perfil que
no lo declara, o si cae fuera del rango del que lo declara, que no lo
muestra porque lo sacó. Uno de adentro no lo mueve, esté o no en la
columna. Una columna opcional mueve sólo los faltantes, y una fecha
centinela, ninguna medida. Sobre la misma tabla, otra regla mueve la
media y las categorías sin que cambien los datos. La regla de
aplicabilidad, y una columna opcional, deciden las medidas sólo por las
filas que eligen, y sin regla el universo es la tabla entera: en una
columna donde los dos perfiles registran que no hubo filas `no_aplica`
ni indeterminadas —con dos reglas, con una de un solo lado, o opcional
en uno y sin celdas vacías en ninguno—, los dos leyeron la tabla entera,
y las medidas y la deriva de su distribución se comparan; sus hallazgos
siguen la política. La misma cantidad de filas afuera no alcanza, porque
pueden ser otras. Que dos columnas sean iguales lo decide sólo una
ausencia declarada que cambió en una de ellas, porque esas celdas se
leen como `NA`. Es un límite que una lista de centinelas que cambia con
un número dentro del rango de una columna, y ausente de sus datos, frene
sus hallazgos y la deriva de su distribución: el perfil no dice qué
valores hay entre el mínimo y el máximo, y un `outliers` que se resolvió
de verdad sale `no_comparable`. Lo mismo con una fecha declarada y
`fecha_centinela`. Una política con fila propia decide qué hallazgos se
emiten, y que su fila avise no alcanza: si la fila se publica, un
hallazgo que esa política decide en una columna que alcanza y que está
en un solo perfil, o cuya severidad o cuenta cambió, sale
`no_comparable` con sus dos valores —`sospechoso` si era del perfil
anterior, con su severidad si es del nuevo— y la descripción nombra la
fila. Con los mismos datos, `normalizar = FALSE` ya no resuelve los casi
duplicados que la normalización encuentra ni
`distinguir_mayusculas = FALSE` el patrón raro de unas mayúsculas. Qué
decide cada una y dónde: `distinguir_mayusculas` y `expandir`, el patrón
raro y el texto truncado; `normalizar`, el vocabulario y los duplicados
aproximados —no los exactos, que son los mismos con cualquier
normalización— en las columnas donde cambió la normalización que se usa,
la general o la propia de la columna
(`normalizar = list(ciudad = FALSE)` también se declara, y la regla de
una columna vale para la columna que nombra: `list(ciudad = FALSE)` y
`list(Ciudad = FALSE)` son dos políticas distintas); `dominios`, los
hallazgos de dominio de las columnas cuya regla declarada cambió,
también por el nombre de su columna, con los centinelas de la regla en
cualquier orden; el umbral, el método y `p` de `duplicados_aproximados`,
sus pares aproximados, y su largo máximo, también los exactos, salvo que
el largo máximo de las dos lecturas no supere ninguno de los dos topes
(con el tope en `Inf` el perfil no mide ese largo, y se acota con el
largo de cada columna por lo más que su normalización alarga un
carácter); `columnas_opcionales`, en las columnas que entraron o
salieron de la declaración y tienen algún faltante, lo que se cuenta
sobre las filas —los faltantes y lo que los explica, la constancia, los
faltantes disfrazados, los espacios sobrantes, las fechas inválidas—, no
lo que se mide sobre los valores —atípicos, mayúsculas, patrones,
cardinalidad, Benford, dominio, ceros, negativos, fechas centinela o
futuras—; `aplicabilidad`, todos los hallazgos de las columnas que
entraron, salieron o siguen con otra regla; y `sentinelas_numericos`,
`cadenas_ausencia` y `centinelas_fecha`, los hallazgos de las columnas
donde puede estar uno de los valores que las dos listas tratan distinto
—todos para los centinelas; para las cadenas, todos salvo los espacios
sobrantes y los invisibles, que se cuentan sobre el texto de cada celda;
para las fechas, todos salvo los atípicos, las fechas futuras o
inválidas, la cardinalidad, los casi duplicados y el tipo, que una fecha
centinela no cambia—. Ese valor se busca entero y con el pliegue de la
detección —sin mayúsculas ni blancos en los bordes; `nana` no está en
`banana`—: uno que el perfil contó como faltante disfrazado o centinela
está; uno que su lista declara y no contó, no está; uno que no declara
está si cae entre el mínimo y el máximo, entre las fechas extremas o en
el vocabulario de la columna (un número de más de quince cifras escrito
como texto, sólo si se escribe exacto, como lo cuenta el perfil); y si
el perfil no lo dice —el vocabulario no se guardó, la evidencia muestra
sólo los más frecuentes—, la columna se alcanza. Una cadena incorporada
(`N/D`) se cuenta con cualquier lista y no alcanza nada; un centinela
que está en las dos listas alcanza sólo si una lo declara y la otra es
la lista por omisión, que lo trata con otra reserva; y lo que está fuera
del universo aplicable no entra en ninguna cifra. Dos listas de cadenas
que la detección pliega igual (`"baja"` y `"BAJA"`) son la misma
política y no publican la fila; fuera de eso, una política se compara
exacta —un `maximo` de 100 contra uno de 100 + 1e-7 es otra—. Las
columnas de un hallazgo de varias columnas se leen de su lista y no de
su nombre, que las une con comas: una columna `"a "` o `"a,b"` es la que
es. Las cinco políticas que deciden qué es una ausencia —columnas
opcionales, aplicabilidad, centinelas, cadenas y fechas centinela—
cambian también lo que relaciona la ausencia de varias columnas: contar
`"baja"` como ausencia en `estado` mueve un grupo de faltantes conjuntos
y quita la explicación de la ausencia de otra columna que dependía de
`estado`. Fuera de las columnas que alcanzan, frenan la ausencia
explicada (`posible_ausencia_estructural`, `ausencia_dependiente`) de
una columna cuya evidencia nombra una alcanzada, y todos los faltantes
conjuntos si alguna de esas columnas puede entrar en la cuenta de grupos
—puede tener suficientes ausencias en alguno de los dos perfiles, con su
configuración o con la del otro—, y con ellos la ausencia explicada de
las columnas de un grupo, que deja de explicarse aparte al entrar en él.
Una columna opcional con una sola ausencia no frena ningún grupo. Los
grupos se cuentan por patrón de filas, y el perfil no guarda las filas
de lo que una política cuenta en el otro perfil: no se frena menos sin
afirmar de más. Una regla de aplicabilidad sólo se da por la misma que
otra si se puede certificar, y
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
registra al perfilar, en `meta$huellas_aplicabilidad`, su nivel y su
forma: nivel a si lee sólo columnas de un tipo de base y constantes
atómicas y llama sólo operadores y funciones de R base puras —primitivas
o sin [`UseMethod()`](https://rdrr.io/r/base/UseMethod.html), cuyo
resultado depende sólo de sus argumentos y no del locale, de las
opciones ni del azar: comparaciones, `!`, `&`, `|`, aritmética, `%in%`,
[`match()`](https://rdrr.io/r/base/match.html),
[`is.na()`](https://rdrr.io/r/base/NA.html),
[`is.finite()`](https://rdrr.io/r/base/is.finite.html),
[`c()`](https://rdrr.io/r/base/c.html), `:`,
[`seq_len()`](https://rdrr.io/r/base/seq.html),
[`length()`](https://rdrr.io/r/base/length.html),
[`abs()`](https://rdrr.io/r/base/MathFun.html),
[`round()`](https://rdrr.io/r/base/Round.html),
[`sqrt()`](https://rdrr.io/r/base/MathFun.html),
[`ifelse()`](https://rdrr.io/r/base/ifelse.html), `[`,
[`names()`](https://rdrr.io/r/base/names.html) y pocas más—; nivel b si
además toma de afuera nombres que al perfilar valían un valor atómico
sin clase, que se escriben en la forma como constantes; nivel c todo lo
demás —una función del usuario o de otro paquete, una fórmula o una
función escrita dentro de la regla, una asignación,
[`get()`](https://rdrr.io/r/base/get.html), un método propio, una
columna de otra clase que no sea un vector atómico de base, ordenar
textos (depende del locale; una fecha contra un texto escrito no:
`Ops.Date` lo lee como fecha), un texto contra un número no entero (el
número se escribe como texto según `scipen` y `OutDec`; un entero no),
una fecha-hora contra un texto, una columna de texto o un factor, o en
`%in%` (depende de la zona horaria), una fecha contra una columna de
texto ([`as.Date()`](https://rdrr.io/r/base/as.Date.html) elige el
formato con el primer valor, así que depende del orden de las filas), un
texto no ASCII sin marca de codificación (R lo lee según la sesión),
[`nchar()`](https://rdrr.io/r/base/nchar.html) (depende de la
codificación), una fecha contra una fecha-hora bajo un método de un
paquete, también con una cuenta en un lado (`fe + 1 > h`,
`trunc(fe) <= h`: el de `lubridate` lleva la fecha a la zona de la
fecha-hora, que sin zona es la de la sesión)—. `%in%`,
[`match()`](https://rdrr.io/r/base/match.html) o
[`is.element()`](https://rdrr.io/r/base/sets.html) sobre algo con clase
sin [`mtfrm()`](https://rdrr.io/r/base/mtfrm.html) propio, salvo un
factor —una `difftime`, también dentro de
[`abs()`](https://rdrr.io/r/base/MathFun.html), una columna etiquetada
de `haven`, una clase sobre enteros— comparan los textos que escribe
[`as.character()`](https://rdrr.io/r/base/character.html): su método
para esa clase entra por su identidad. La regla se evalúa como en R, con
las opciones de la sesión —al perfilar, en la muestra de
[`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md),
en la remediación y al medir sus partes—, y lo que elige son sus
valores: un lógico con clase se lee sin ella; lo que
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
evalúa del usuario —una regla, un método de la clase de una columna— no
deja cambiadas las opciones de la sesión, ni la zona horaria (`TZ`) ni
el locale. Una opción que agrega se quita, salvo que en el medio se haya
cargado un paquete, que puede agregar las suyas al cargarse y
necesitarlas. `scipen` y `OutDec` escriben los números como texto:
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
los registra con cada regla certificada, y si con ellos la regla eligió
sobre sus datos otras filas que con los neutros (`scipen = 0`,
`OutDec = "."`). La identidad no sale de los datos: dos perfiles con las
mismas opciones tienen la misma regla, elija lo que elija cada entrega.
Con otras opciones, la fila declara la regla con otra identidad
(`cambia: OutDec=,, scipen=999`) sólo si en alguno de los dos perfiles
cambiaron lo que eligió; si no, cada uno eligió lo que habría elegido
con los neutros, y se comparan. Saberlo cuesta evaluar la regla una vez
más con los neutros, sólo con otras opciones en la sesión. La clase y el
tipo de cada parte de la regla no se deducen de cómo se escribe: al
perfilar, cada parte se evalúa sobre las primeras mil filas de los datos
(sin `[`, que en una clase puede devolver otra) y lo que se decide —los
métodos, qué se reescribe, qué se compara como texto— se decide con la
clase que da; una parte que sobre ellas no se puede evaluar
(`x[[1200]]`) se evalúa sobre los datos enteros, y lo que tampoco así
deja la regla en nivel c. Una clase que depende de filas posteriores a
esas mil no se ve. Los métodos que la regla despacha sobre esas clases
—los de cada función que llama y su grupo, y
[`as.Date.character()`](https://rdrr.io/r/base/as.Date.html) para una
fecha contra un texto escrito— entran en la forma por su identidad. Lo
que despacha cada función no se escribe a mano: se enumeró por
construcción, con una clase que define un método para cada genérica de R
y conserva la clase en lo que devuelve, para ver también lo que se
despacha después —`[` tras [`rep()`](https://rdrr.io/r/base/rep.html) en
[`ifelse()`](https://rdrr.io/r/base/ifelse.html), `!` tras `|` en
[`xor()`](https://rdrr.io/r/base/Logic.html),
[`mtfrm()`](https://rdrr.io/r/base/mtfrm.html) y `[` en
[`is.element()`](https://rdrr.io/r/base/sets.html),
[`as.Date()`](https://rdrr.io/r/base/as.Date.html) en
[`c()`](https://rdrr.io/r/base/c.html)—; sola y sobre `Date`, `POSIXct`,
`difftime` y `factor`, con uno y con dos argumentos con clase, en R
4.2.0 a 4.6.2. Una prueba lo rehace. Uno de R base no se anota; uno de
un paquete, con el paquete, su versión, la huella de su código y la
identidad de la instalación del paquete: el md5 de los archivos de su
carpeta instalada que su código puede ejecutar o leer —su base de código
R con `sysdata.rda`, el compilado, `data/` y lo que vino de `inst/`, con
sus archivos ocultos— y la misma identidad de cada paquete de `Depends`
e `Imports` de su `DESCRIPTION`, hasta el final de la cadena. También
las opciones de la sesión que el método lee con `getOption("x")` u
`options("x")`, en su código o en el de las funciones de su paquete que
llama —también con el nombre entre comillas, como en
`do.call("f", ...)`—, con la huella del valor que tenían al perfilar:
`bit64`, por ejemplo, lee `integer64_semantics`. Una opción o una
función cuyo nombre se calcula al correr no se ve. Entran también
`doc/`, `html/`, `INDEX`, las noticias y lo que el paquete escribe en su
carpeta después de instalado: el código puede leerlos, y si lo escrito
cambia, la fila declara (de las 422 carpetas instaladas de una máquina
de trabajo, 2 escriben adentro). No entra lo que cambia cada vez que se
instala el mismo fuente —medido instalándolo dos veces—: la ayuda
(`help/`, que guarda la carpeta temporal de la instalación),
`Meta/package.rds`, los campos del `DESCRIPTION` que dicen cuándo y cómo
se construyó o instaló (`Built`, `Packaged`, `Date/Publication`,
`Repository`, los `Remote*`) y el archivo `MD5`. Es un límite: un método
que lea su ayuda o esos campos puede cambiar sin que cambie la
identidad. Un archivo de más en la raíz de la carpeta instalada cuenta
como lo que vino de `inst/`, porque no se distingue de él y el código lo
puede leer con
[`system.file()`](https://rdrr.io/r/base/system.file.html). Sale sólo de
lo instalado: lo que esté cargado en la sesión, un método que otro
paquete registre para otra clase o el locale no la cambian; un método
que otro paquete registre para la clase que la regla usa, sí. Dos
instalaciones que se comportan distinto dan otra. Reinstalar el mismo
fuente en la misma biblioteca da la misma identidad a la base de código
R; el compilado sale igual si se compila en la misma carpeta, y distinto
desde un paquete comprimido (la carpeta temporal donde se compila queda
en el compilado). El mismo fuente instalado en otra biblioteca da otra
base de código R, porque guarda la carpeta donde se instaló. En los dos
casos la fila declara. No cubre el estado de la sesión que un método lee
—una opción con un nombre calculado, variables de entorno, la zona
horaria, el idioma y el orden de los textos, la semilla—, lo que lea
fuera de su carpeta y de las de sus dependencias declaradas —un paquete
sólo de `Suggests` o que no declara, un archivo del sistema—, un método
que otro paquete registre para una genérica que el método llama por
dentro, una función del paquete cambiada en la sesión (con
[`assignInNamespace()`](https://rdrr.io/r/utils/getFromNamespace.html))
que no sea el método mismo, un paquete reinstalado mientras la sesión lo
tiene cargado (la identidad sale de los archivos y lo que corre, de lo
cargado), ni R mismo (`lubridate`, por ejemplo, registra `==.Date`); uno
escrito fuera de un paquete deja la regla en nivel c, porque su entorno
puede cambiar sin que cambie su código. Igual una función de la lista
que un paquete adjunto tapa (`bit64` tapa `%in%`,
[`match()`](https://rdrr.io/r/base/match.html),
[`is.element()`](https://rdrr.io/r/base/sets.html) y `:`; `terra`,
`%in%`, [`match()`](https://rdrr.io/r/base/match.html),
[`isTRUE()`](https://rdrr.io/r/base/Logic.html) e
[`isFALSE()`](https://rdrr.io/r/base/Logic.html) con genéricas S4):
entra por su identidad y por la del método que despacha para las clases
de sus argumentos; [`base::match()`](https://rdrr.io/r/base/match.html)
es siempre la de base. Y una columna con una clase de un paquete sobre
un vector atómico de base —`IDate` de `data.table`, una fecha sobre
enteros; no un objeto S4, cuyos métodos S4 no se revisan— se lee como el
tipo de base que hereda, con los métodos que la regla despacha para su
clase. La misma regla con otro método —otro paquete, otra versión o sin
él— es otra. Dos reglas certificadas son la misma si su forma canónica
es el mismo texto: sin paréntesis ni llaves de sobra, con los lados de
`==` y `!=` y las partes de `&` y `|` en cualquier orden, `x > 0` igual
a `0 < x`, `!(x <= 50)` igual a `50 < x`, y `x > 0L` igual a `x > 0` si
`x` es numérica. Una comparación se reescribe sólo si sus dos lados
despachan las comparaciones de R base: un método de un paquete puede
decidir por la operación (que `!=` no sea la contraria de `==`), así que
con `lubridate` cargado `fe > 20458` y `20458 < fe` son dos reglas. Cada
constante entra como la huella de su valor, que distingue el tipo, `NA`
de `NaN`, los atributos, el signo del cero (`1/0` no es `1/-0`) y la
marca `bytes` de un texto, que R compara byte a byte; `latin1` y UTF-8
son el mismo texto, porque R los traduce al comparar. Una regla de nivel
c no se compara nunca, aunque se escriba igual: la fila sale
`no_comparable` con severidad `error` y dice que la regla usa algo que
no se puede comparar, y lo que decide en su columna no se afirma. Un
perfil de una versión anterior, sin la huella, sólo certifica el nivel a
sobre columnas sin clase: lo que la regla tomó de su entorno, y los
métodos de un factor, una fecha o una fecha-hora, no se pueden leer como
eran al perfilar; si la regla se escribe igual en los dos, la fila sale
`no_comparable` con severidad `sospechoso` y dice
`huella: no_registrado` del lado que no la tiene, no que la regla
cambió. Escrita igual y con la misma forma, si sólo cambia lo que lee
—un método de un paquete con otra identidad u otra opción—, la fila sale
`no_comparable` con severidad `sospechoso`, dice que la regla es la
misma y pone en cada valor lo que cambió (`cambia:`): el método con su
identidad o, si su código es el mismo, el paquete de la cadena de sus
dependencias que cambió, con su versión. Con las mismas columnas y otra
regla certificada, la fila sale igual `no_comparable` con severidad
`error`: casi siempre es otro universo, pero el texto no lo prueba —dos
reglas distintas pueden elegir las mismas filas—. Ninguna decide un
hallazgo de la tabla —filas repetidas o vacías, una clave repetida—, ni
lo que pasa en columnas que no alcanza, salvo lo que relaciona
ausencias. `muestra` y sus topes sólo deciden qué filas se leen: lo que
una lectura que muestreó no puede probar lo decide la regla de la
lectura. La protección de datos personales y `max_patrones` no cambian
qué hallazgos se emiten. Una política que uno de los dos perfiles no
registra —un perfil de una versión que no guardaba ese campo de `meta`—
no se sabe si cambió: su fila sale `no_comparable`, con `no_registrado`
del lado que no la tiene, y lo que decide no se afirma.
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md) y
[`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
registran los dominios aunque ninguna columna tenga uno: un perfil sin
`meta$dominios` es de una versión anterior. La fila de dominios compara
la política —si se infieren y las reglas declaradas—; las reglas que se
infirieron de los datos son parte de la lectura y no la publican.
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
registra las fechas centinela siempre, vacías si no se declara ninguna:
un perfil sin el campo es de una versión anterior —que sólo lo guardaba
si se declaraba alguna— y su fila sale `no_comparable` con
`no_registrado`, como la de los dominios. Lo mismo con la declaración
por columna de `sentinelas_numericos` y `cadenas_ausencia`
(`meta$ausencias_por_columna`), que se registra vacía si no se declaró
nada por columna. Cada campo de `meta` que un perfil registra y el otro
no frena exactamente lo que decide: lo de su política en las columnas
que alcanza, y lo que habilitan `clave`, `columnas_sin_ceros`,
`columnas_no_negativas`, `ausencia_estructural`,
`analizar_dependencias`, `casi_duplicados_vocabulario`,
`variantes_equifrecuentes_vocabulario` y `columnas_personales`, que se
declaran en la fila `configuracion_declaraciones`, cada vara, en la fila
`configuracion_umbrales`, y `duplicados_aproximados`, que el perfil
guarda sólo si se pidió (un perfil con sus hallazgos y sin el registro
no dice sobre qué columnas corrió). Guardado sin haber comparado todo lo
pedido —sin `stringdist`, con una columna excluida porque un valor
supera `max_largo_valor`, o sobre una muestra de filas, que es como
corta el tope de pares— tampoco dice qué habría encontrado: en
cualquiera de los dos perfiles, su fila dice `no_corrio` con la razón y
sus hallazgos no se afirman. Las filas sin texto no cuentan como un
corte. Un campo que todas las versiones publicadas registran —todos
salvo los dominios, las fechas centinela, la declaración por columna de
ausencias y la huella de las reglas— tampoco se sabe qué decía si falta
en los dos perfiles. Sin la declaración por columna, alcanza las
columnas donde ese perfil contó un faltante disfrazado que el otro no
contaría con su lista; una entrada por columna que quitaba un valor de
la lista no deja rastro en lo que se midió y no se frena. Un perfil de
la 0.1.2 o anterior es otro caso: las fechas centinela y la declaración
por columna no existían, así que se sabe que no declaró ninguna, y lo
que deciden se compara. Lo que se encendió o se declaró sigue saliendo
`aparecido` como se dice arriba, y lo que se apagó, `no_evaluado`. La
ausencia declarada (`cadenas_ausencia`, `sentinelas_numericos`) se lee
hoy como `NA` en toda la tabla, y cada perfil lo registra en
`meta$lectura_ausencia`. Un perfil que no lo registra es de una versión
que la leía de otro modo, y sobre los mismos datos cuenta distinto. Si
alguna columna con una declaración guarda celdas declaradas
—`n_faltantes_disfrazados`— en alguno de los dos perfiles, la fila
`configuracion_lectura_ausencia` lo dice y lo que esas celdas deciden
sale `no_comparable`, una fila por columna y aspecto; las demás columnas
se comparan como siempre. Volver a perfilar los datos anteriores lo
resuelve. El `NULL` de una columna de lista se cuenta hoy como un
faltante, y cada perfil lo registra en `meta$lectura_listas`. Contra un
perfil que no lo registra, lo que cambió en una columna que ése leyó
como lista sale `no_comparable`. Un centinela de la lista por omisión
que un perfil no contó por ser un valor más de su columna (ver
`sentinelas_numericos` en
[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md))
queda en `meta$centinelas_con_vecinos`. Contra un perfil que lo contaba
—todos los de la 0.1.2— se suma, para leer los dos con la misma regla:
que los faltantes bajen sólo por eso no es un cambio, y los hallazgos
que esa cuenta decide salen `no_comparable`.

Cada perfil registra además, en `meta$hallazgos_buscados`, qué tipos de
hallazgo sabe buscar la versión que lo hizo. Uno que está en un perfil y
que la versión del otro no buscaba sale `no_comparable` y la descripción
lo dice: no se sabe si es nuevo en los datos. De un perfil que no lo
registra se lee `meta$version`: la 0.1.2 no buscaba dieciséis de los de
hoy (entre ellos `fecha_futura`, `valor_fuera_dominio`,
`faltantes_conjuntos`, `ausencia_dependiente` y `texto_truncado`), y las
anteriores tampoco `relacion_funcional_columnas`. Un hallazgo que las
dos buscaban sigue saliendo `aparecido` o `resuelto`. Dos de ellos,
contra un perfil de la 0.1.2, pueden salir por un cambio del paquete y
no de los datos: `outliers` `aparecido` en una columna de texto con
enteros de más de 2^53, que antes no se miraba, y
`casi_duplicados_vocabulario` `resuelto` entre dos valores de una sola
letra, que ya no se agrupan. Y una `posible_ausencia_estructural` de la
0.1.2 sale `no_comparable`, y no `resuelto`, si el perfil nuevo tiene
bloques de `faltantes_conjuntos`: una columna que un bloque cubre ya no
se examina de a una, y la condición que la decidía va en la evidencia
del bloque.

Los hallazgos que cuentan filas de la tabla y no pertenecen a una
columna concreta tampoco se declaran resueltos si aparecieron o
desaparecieron columnas entre las corridas: cambio el universo que
define esas filas. En ese caso se publica `no_comparable`, con severidad
`error`, y se nombran las columnas cambiadas. Con las mismas columnas,
el veredicto `resuelto` se conserva.

## Perfiles de una base de datos

Un objeto de
[`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
trae dos bloques con universos distintos: el resumen SQL
(`resumen_tabla`), que calcula el motor, y el perfil de muestra
(`perfil_muestra`), que calcula R sobre las filas leídas. Con
`muestra = Inf` —el valor por omisión— la muestra cubre la tabla y la
comparación es la misma que entre sus dos perfiles de muestra. Contra un
perfil en memoria que muestreó, el perfil de muestra del objeto de la
base es una de las dos lecturas: lo que la muestra en memoria no puede
probar —el tipo inferido de una columna de texto y lo que condiciona,
los patrones, un hallazgo que sólo vio una de las dos— sale
`no_comparable` como entre dos perfiles en memoria, con la fila
`muestra`.

Si la muestra de algún lado no cubre la tabla, cada aspecto se toma del
universo más amplio que lo mide. El rango de las columnas numéricas y la
cardinalidad salen del resumen SQL cuando la cifra tiene estado
`calculado` sobre la tabla completa en los dos lados; del lado de un
perfil en memoria, de ese perfil. Los faltantes conservan su definición
—los `NULL` y los disfrazados—, y los dos los cuenta el motor sobre la
tabla entera: uno que entra en filas que la muestra no lee también se
ve. Con `aplicabilidad` o `columnas_opcionales`, la proporción es sobre
las filas donde la columna se aplica. Si el resumen no trae los
disfrazados de una columna —porque no los pudo contar, o porque se leyó
con `bloque_filas`—, se estiman sobre la muestra y se suman a los `NULL`
del motor (`mixto`). Si el resumen no dice que aplicó la declaración
(`resumen_tabla$meta$politica_ausencia`) —una regla que el motor no
traduce, o un objeto de una versión que no lo hacía—, queda la
proporción de la muestra, rotulada `muestra`, y **un faltante disfrazado
que entra en filas que la muestra no lee no aparece**; la fila `muestra`
lo dice.

En esos dos casos el cambio se afirma sólo si es de las tablas enteras.
Las primeras filas de una tabla no son un sorteo: lo que se empezó a
cargar como `S/D` está al final. Cuántos disfrazados puede haber sale de
lo que el motor sí contó: un lógico y una fecha no tienen, un marcador
no se repite más que la moda, y si la muestra vio todos los valores
distintos no hay otros. Si con eso el cambio no llega a `umbral_cambio`,
la fila sale `no_comparable` con las dos proporciones, y dice cuánto
cambiaron los `NULL`, que sí se contaron; si los `NULL` solos llegan, se
afirma ese cambio, como máximo `sospechoso`. Le pasa a un objeto
guardado por la 0.1.2, que no contaba los disfrazados: volver a perfilar
esa entrega lo resuelve.

Los patrones y los hallazgos sólo los mide la muestra, y no se comparan
como cambios de la tabla: lo dice la fila `muestra`. El tipo inferido de
una columna de texto también sale de la muestra: si no es el mismo, su
fila queda `no_comparable`, con los dos valores. Los extremos de una
fecha —también la que se guarda como texto— se compararían si el resumen
SQL los calculara en los dos lados; no los calcula, y la fila
`rango / no_comparable` lo dice con el motivo
`sin_cifra_sql:el_resumen_sql_no_calcula_minimo_fecha_ni_maximo_fecha`.
El vocabulario tampoco: el resumen SQL no guarda valores, y sus columnas
se declaran en una fila `vocabulario / no_comparable` con el motivo
`sin_cifra_sql:el_resumen_sql_no_guarda_valores`.

Una cifra SQL que en algún lado no se calculó sobre la tabla completa
—`no_disponible`, `no_solicitado`, `omitido_por_costo`, `estimado_motor`
(también contra otra estimación del motor), las de
`universo = "muestra_motor"`— no se compara: una fila `no_comparable`
por aspecto, con `columna` en `NA`, nombra en `evidencia` cada columna
con su motivo, `estado_sql:<anterior>_vs_<actual>` o
`universo_distinto:<anterior>_vs_<actual>`, con lo que el motor dijo de
la cifra y, si un lado no la pidió, la métrica de
[`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
que falta (por ejemplo `basicos` para el rango). La que la protección
omitió se declara en `campos_protegidos`. Hasta la 0.1.2,
[`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
contaba como faltante el entero `-2^31`, que es el faltante de los
enteros de R. Contra un perfil de esas versiones, los faltantes, la
cardinalidad y el rango de una columna que lo guarda
(`resumen_tabla$meta$entero_minimo`) no se comparan, y una fila
`no_comparable` por aspecto lo dice con el motivo `entero_minimo`.

El rango y la cardinalidad del resumen SQL se comparan sólo entre
columnas de la misma familia de tipo —número, texto, fecha, lógico—: un
booleano contra un entero `0/1`, o un entero que pasa a texto con las
mismas cifras, no tienen un rango que comparar, y el motivo es
`tipo_distinto:<anterior>_vs_<actual>`; la fila de `tipo_declarado` ya
dice el cambio.

La cardinalidad de una columna de texto sólo se compara entre dos
objetos del mismo controlador cuya columna tiene el mismo cotejamiento:
el motor cuenta valores distintos con el cotejamiento de la columna —que
puede ignorar mayúsculas o acentos— y R por bytes, y los mismos datos
con `COLLATE NOCASE` y con `COLLATE BINARY` darían una deriva falsa.
[`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md)
lee el cotejamiento de cada columna en SQLite y en DuckDB
(`meta$cotejamientos` del resumen); en otro motor, o contra un perfil en
memoria, la cardinalidad de texto se declara `no_comparable` con el
motivo `cotejamiento_no_verificado:...`, y con cotejamientos distintos,
`cotejamiento_distinto:<anterior>_vs_<actual>`.

Para comparar una entrega en la base con otra en un archivo, conviene
leer el archivo con los tipos de la base: un número entero en un CSV se
relee como entero, y el cambio de tipo se publica aunque los datos sean
los mismos.

## See also

[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md),
[`detectar_deriva_calidad()`](https://sebollin.github.io/lupa/reference/detectar_deriva_calidad.md),
[`reportar()`](https://sebollin.github.io/lupa/reference/reportar.md),
[`comparar_equivalencia()`](https://sebollin.github.io/lupa/reference/comparar_equivalencia.md)

## Examples

``` r
anterior <- perfilar(data.frame(codigo = c("AA1", "AA2")),
                     fecha = as.POSIXct("2026-01-01", tz = "UTC"))
actual <- perfilar(data.frame(codigo = c("AA1", "B-2"), nueva = 1:2),
                   fecha = as.POSIXct("2026-02-01", tz = "UTC"))
comparar_perfiles(anterior, actual)
#>   columna aspecto     cambio severidad valor_anterior valor_actual delta
#> 1   nueva columna  aparecida     error           <NA>        nueva    NA
#> 2  codigo  patron  aparecido     error           <NA>          A-9   0.5
#> 3  codigo  patron modificado     error            A+9          A+9  -0.5
#>   cambio_relativo significativo fecha_anterior fecha_actual
#> 1              NA          TRUE     2026-01-01   2026-02-01
#> 2              NA          TRUE     2026-01-01   2026-02-01
#> 3              NA          TRUE     2026-01-01   2026-02-01
#>                                                        descripcion
#> 1       Apareció una columna que no estaba en la entrega anterior.
#> 2                             Apareció un patrón de formato nuevo.
#> 3 Cambió la proporción de un patrón de formato que sigue presente.
#>                                        evidencia universo_anterior
#> 1 No existe una base anterior para sus métricas.    tabla_completa
#> 2                      Proporción actual: 0.5000    tabla_completa
#> 3                  Proporción: 1.0000 -> 0.5000.    tabla_completa
#>   universo_actual
#> 1  tabla_completa
#> 2  tabla_completa
#> 3  tabla_completa
```
