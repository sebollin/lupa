# 9. Comparar entregas y seguir la calidad

Llega la entrega de febrero de una tabla que ya se revisó en enero. ¿Qué
cambió? Y si se mide todos los meses, ¿la calidad mejora o empeora?

> **En esta guía:**
>
> - comparar los perfiles de 2 entregas con
>   [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md);
> - ver un cambio en la distribución que el rango no muestra;
> - saber qué prueba una comparación cuando el perfil leyó una muestra;
> - separar un cambio real de una diferencia de redondeo con
>   [`comparar_equivalencia()`](https://sebollin.github.io/lupa/reference/comparar_equivalencia.md);
> - comparar 2 evaluaciones con
>   [`comparar_evaluaciones()`](https://sebollin.github.io/lupa/reference/comparar_evaluaciones.md);
> - reunir varias corridas en un histórico y buscar deriva con
>   [`detectar_deriva_calidad()`](https://sebollin.github.io/lupa/reference/detectar_deriva_calidad.md);
> - guardar el histórico y ampliarlo con cada entrega.

## Las 2 entregas de la misma tabla

La entrega de enero es `datos_operativos`. La de febrero se arma a
partir de ella, con 4 cambios:

- otros 2 canales llegan como `"S/D"`;
- un código de usuario también llega como `"S/D"`;
- el monto de la fila 4, que en enero era el centinela `-99`, llega
  corregido;
- aparece una columna nueva, `sucursal`.

``` r

library(lupa)

enero <- datos_operativos
febrero <- datos_operativos
febrero$canal[c(2, 7)] <- "S/D"
febrero$codigo_usuario[6] <- "S/D"
febrero$monto[4] <- 1500
febrero$sucursal <- "central"
```

## 🔎 Qué cambió entre las 2 entregas

Cada entrega se perfila con su fecha y con el mismo nombre, `entrega`.
Es el nombre de la tabla en las mediciones de más abajo.
[`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
no exige que las 2 tengan las mismas columnas.

``` r

perfil_enero <- perfilar(enero, nombre = "entrega", fecha = "2026-01-31")
perfil_febrero <- perfilar(febrero, nombre = "entrega", fecha = "2026-02-28")
deriva <- comparar_perfiles(perfil_enero, perfil_febrero)
deriva[, c("columna", "aspecto", "cambio", "severidad")]
#>           columna      aspecto     cambio  severidad
#> 1        sucursal      columna  aparecida      error
#> 2  codigo_usuario    faltantes modificado sospechoso
#> 3  codigo_usuario cardinalidad modificado sospechoso
#> 4           canal    faltantes modificado sospechoso
#> 5           canal cardinalidad modificado sospechoso
#> 6           monto    faltantes modificado         ok
#> 7           monto        rango modificado         ok
#> 8           canal  vocabulario modificado         ok
#> 9  codigo_usuario       patron modificado sospechoso
#> 10 codigo_usuario       patron modificado sospechoso
#> 11          canal       patron modificado sospechoso
#> 12          canal       patron modificado sospechoso
#> 13 codigo_usuario     hallazgo  aparecido sospechoso
#> 14       sucursal     hallazgo  aparecido sospechoso
#> 15          monto     hallazgo   resuelto         ok
```

Cada fila es un cambio, y `aspecto` dice de qué tipo. La columna nueva
es un cambio de esquema (`columna`, `aparecida`). Las demás filas son
cambios sobre columnas que están en las 2 entregas:

- la proporción de faltantes;
- la cardinalidad;
- el rango;
- el vocabulario de las columnas de pocos valores;
- los patrones de formato;
- los hallazgos que aparecieron o se resolvieron.

`severidad` es un factor ordenado, `ok < sospechoso < error`, así que la
tabla se filtra como cualquier otra. Los cambios menores quedan como
filas `ok`: no desaparecen. Estos son los faltantes que empeoraron:

``` r

peores <- deriva[deriva$severidad >= "sospechoso" & deriva$aspecto == "faltantes", ]
peores[, c("columna", "aspecto", "evidencia")]
#>          columna   aspecto                           evidencia
#> 2 codigo_usuario faltantes Cambio de +0.0769 en escala [0, 1].
#> 4          canal faltantes Cambio de +0.1538 en escala [0, 1].
```

La comparación usa las propiedades medidas de cada columna, no los
valores uno por uno. Un perfil comparado consigo mismo no produce ningún
cambio:

``` r

nrow(comparar_perfiles(perfil_enero, perfil_enero))
#> [1] 0
```

Lo que la protección de datos personales tapa no se compara. Queda
declarado en el atributo `campos_protegidos` de la deriva; el detalle
está en el artículo [Alcance y
cobertura](https://sebollin.github.io/lupa/articles/alcance-y-cobertura.html).

Un perfil guardado con una versión anterior también se compara. Lo que
esa versión no medía, o leía de otro modo, sale `no_comparable`: volver
a perfilar los datos anteriores lo resuelve.

## Cuando cambia la distribución y no el rango

Una entrega puede traer los mismos extremos, sin faltantes nuevos, y
otra distribución. Acá el importe medio sube de 80 a 105 y los pagos por
la web pasan de la mitad al 80 %:

``` r

set.seed(7)
pagos <- function(media, parte_web) {
  importe <- pmin(pmax(round(stats::rnorm(600, media, 15)), 20), 180)
  importe[1:2] <- c(20, 180)
  data.frame(
    importe = importe,
    canal = rep(c("web", "caja"), times = round(600 * c(parte_web, 1 - parte_web)))
  )
}
deriva_pagos <- comparar_perfiles(perfilar(pagos(80, 0.5)), perfilar(pagos(105, 0.8)))
medidas <- deriva_pagos[startsWith(deriva_pagos$aspecto, "deriva_"), ]
medidas[, c("columna", "aspecto", "severidad", "delta")]
#>   columna           aspecto severidad     delta
#> 2 importe      deriva_media     error 1.5338171
#> 3   canal deriva_categorias     error 0.4142628
writeLines(strwrap(medidas$evidencia[medidas$columna == "importe"], 88))
#> Diferencia de medias estandarizada = 1.5338 (umbrales: 0.2000 sospechoso, 0.8000
#> error); distancia a su ruido de muestreo: 26.5665 errores típicos (se exige 3.2987).
```

Son 3 aspectos, y `delta` trae la medida de cada uno:

- `deriva_media`, la diferencia de medias contada en desvíos;
- `deriva_dispersion`, la razón entre los desvíos;
- `deriva_categorias`, el cambio del reparto entre los valores que están
  en las 2 entregas.

Con muchas filas cualquier diferencia es significativa, y con pocas
cualquier diferencia parece grande. Por eso una fila sale sólo si el
cambio supera un tamaño y también el ruido de muestreo. Los cortes están
en
[`?comparar_perfiles`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md).

## Qué prueba una muestra

[`perfilar()`](https://sebollin.github.io/lupa/reference/perfilar.md)
busca los patrones, los tipos y los formatos de fecha en una muestra si
la tabla pasa de 100.000 filas (`muestra`) o de un millón de celdas. Una
muestra prueba que lo que leyó existe. No prueba que algo falte, y de
una proporción sólo prueba lo que vale para todas las tablas de las que
pudo salir.

En esta columna de códigos, los que llegan sin guion pasan de 120 a 260
sobre 2.000. Se compara leyendo 150 valores y leyendo todos:

``` r

set.seed(8)
codigos <- function(sin_guion) {
  x <- sprintf("AB-%02d", sample(60, 2000, replace = TRUE))
  x[sample(2000, sin_guion)] <- "AB7"
  data.frame(codigo = x)
}
primera <- codigos(120)
segunda <- codigos(260)
comparar_leyendo <- function(muestra) {
  comparar_perfiles(
    perfilar(primera, muestra = muestra), perfilar(segunda, muestra = muestra)
  )
}
parcial <- comparar_leyendo(150)
entera <- comparar_leyendo(Inf)
campos <- c("aspecto", "cambio", "delta", "universo_anterior", "universo_actual")
parcial[, campos]
#>   aspecto        cambio       delta universo_anterior universo_actual
#> 1  patron no_comparable -0.07333333           muestra         muestra
#> 2  patron no_comparable  0.07333333           muestra         muestra
entera[, campos]
#>   aspecto     cambio delta universo_anterior universo_actual
#> 1  patron modificado -0.07    tabla_completa  tabla_completa
#> 2  patron modificado  0.07    tabla_completa  tabla_completa
writeLines(strwrap(parcial$descripcion[2], 88))
#> No se afirma que cambió la proporción de un patrón de formato: la diferencia cabe en lo
#> que cambia una muestra de las mismas filas a otra: con los 150 valores que leyó la
#> lectura anterior su tabla puede tener entre 0.0210 y 0.1100; con los 150 valores que
#> leyó la lectura nueva su tabla puede tener entre 0.0730 y 0.2000.
```

Con 150 valores la diferencia puede ser de la muestra, y la fila lo dice
en lugar de afirmarla. Leída entera, es un cambio. Si la muestra prueba
un cambio, la severidad es la del cambio que prueba: puede ser menor que
la de `delta`.

Un hallazgo que se busca en la muestra y que sólo vio una de las 2
lecturas sale `no_comparable`, y no `aparecido` ni `resuelto`, salvo que
la otra haya leído su tabla entera. Los que se buscan en la columna
entera, como los faltantes, se afirman aunque el perfil haya leído una
muestra.

`universo_anterior` y `universo_actual` dicen de qué filas salió la
cifra de cada lado: `tabla_completa`, `muestra` o `mixto`. En memoria,
los faltantes, los distintos, el rango y los atípicos salen siempre de
la columna entera.

También se comparan 2 objetos de
[`perfilar_dbi()`](https://sebollin.github.io/lupa/reference/perfilar_dbi.md).
Con una `muestra` finita:

- los faltantes, el rango de los números y la cardinalidad salen de lo
  que el motor contó sobre la tabla entera, en las filas donde la
  columna se aplica;
- si el motor no pudo contar los faltantes disfrazados de una columna,
  se estiman en las filas leídas (`mixto`);
- los patrones y los hallazgos salen sólo de las filas leídas, y no se
  comparan: lo dice una fila `muestra`.

## Un cambio real o una diferencia de redondeo

A veces la pregunta no es qué cambió en los datos, sino si 2 procesos
produjeron lo mismo. Por ejemplo:

- la tabla que exporta un sistema nuevo frente a la del que reemplaza;
- la misma consulta corrida en 2 motores.

En este ejemplo, el sistema nuevo guarda un monto con menos decimales y
trae una fila más, vacía.

``` r

sistema_anterior <- data.frame(monto = c(1250, 1600, 1425.0004, 1750, 1810))
sistema_nuevo <- data.frame(monto = c(1250, 1600, 1425, 1750, 1810, NA))
perfil_anterior <- perfilar(
  sistema_anterior, fecha = "2026-01-31", analizar_dependencias = FALSE
)
perfil_nuevo <- perfilar(
  sistema_nuevo, fecha = "2026-01-31", analizar_dependencias = FALSE
)
equivalencia <- comparar_equivalencia(
  perfil_anterior, perfil_nuevo, tolerancia = 0.01
)
table(equivalencia$veredicto)
#> 
#>               identico            equivalente materialmente_distinto 
#>                     41                      2                      7 
#>          no_comparable 
#>                     23
```

[`comparar_equivalencia()`](https://sebollin.github.io/lupa/reference/comparar_equivalencia.md)
devuelve una fila por columna y campo compartidos. Los conteos se
comparan con igualdad exacta. La tolerancia la declara quien compara.
Sólo vale para los campos de punto flotante, como la media y el desvío.
Un campo sin valor medible en los 2 lados queda como `no_comparable` y
no cuenta como acuerdo.

``` r

campos <- c("n", "n_faltantes", "maximo", "media", "desvio")
equivalencia[
  match(campos, equivalencia$campo),
  c("campo", "valor_anterior", "valor_actual", "veredicto", "tipo_eje")
]
#>          campo valor_anterior valor_actual              veredicto tipo_eje
#> 3            n              5            6 materialmente_distinto   exacto
#> 8  n_faltantes              0            1 materialmente_distinto   exacto
#> 33      maximo           1810         1810               identico   exacto
#> 34       media     1567.00008         1567            equivalente flotante
#> 36      desvio   231.4518.... 231.4519....            equivalente flotante
```

En la salida:

- la fila de más es un cambio real: `n` y `n_faltantes` salen
  `materialmente_distinto`;
- la media y el desvío se movieron por el redondeo y salen
  `equivalente`, dentro de la tolerancia;
- el máximo no cambió.

En los ejes exactos, `equivalente` es inalcanzable: el conteo cambiado
sigue siendo `materialmente_distinto` con cualquier tolerancia.

``` r

tolerancias <- c(0, 0.01, 0.5, 10)
veredicto_n <- vapply(tolerancias, function(tolerancia) {
  comparacion <- comparar_equivalencia(perfil_anterior, perfil_nuevo, tolerancia)
  as.character(comparacion$veredicto[comparacion$campo == "n"])
}, character(1))
data.frame(tolerancia = tolerancias, veredicto_n = veredicto_n)
#>   tolerancia            veredicto_n
#> 1       0.00 materialmente_distinto
#> 2       0.01 materialmente_distinto
#> 3       0.50 materialmente_distinto
#> 4      10.00 materialmente_distinto
```

La tolerancia se publica en cada fila y no entra en ninguna regla del
paquete: el comparador devuelve datos, no decisiones.

## Una diferencia entre 2 evaluaciones

Para seguir la calidad medida, y no sólo el perfil, se repite cada mes
la evaluación de [7. Del hallazgo a la
métrica](https://sebollin.github.io/lupa/articles/del-hallazgo-a-la-metrica.md).
Mide la completitud de las columnas con faltantes disfrazados, agregada
por columna y comparada con un 90 %. El modelo sale de la propuesta de
enero y queda fijo. Si se recalculara con cada entrega, una diferencia
podría venir del modelo y no de los datos.

``` r

propuesta <- proponer_modelo(perfil_enero, enero)
propuesta$incluir <- propuesta$metrica == "NoNulo"
modelo_completitud <- modelo_desde_propuesta(propuesta)
publicable <- perfil_evaluacion(
  "Publicable",
  regla_evaluacion("Completitud de al menos 90 %", function(x) x >= 0.9)
)

evaluar_entrega <- function(datos, id_medicion, fecha) {
  medicion <- medir(
    modelo_completitud, datos, id_medicion = id_medicion, fecha = fecha
  )
  evaluar(agregar(medicion, "atributo", "ratio"), publicable)
}
evaluacion_enero <- evaluar_entrega(enero, "enero", "2026-01-31")
evaluacion_febrero <- evaluar_entrega(febrero, "febrero", "2026-02-28")

cambio <- comparar_evaluaciones(evaluacion_enero, evaluacion_febrero)
cambio[, c("perfil", "resultado_anterior", "resultado_actual", "delta")]
#>       perfil resultado_anterior resultado_actual delta
#> 1 Publicable               0.75              0.5 -0.25
```

En enero, 3 de las 4 columnas alcanzaban el 90 %. En febrero lo alcanzan
2, porque `canal` y `codigo_usuario` sumaron faltantes disfrazados. El
monto corregido no alcanza a compensarlo: ya cumplía. Si 2 corridas no
se pudieran comparar, por ejemplo porque cambió el modelo, la columna
`comparacion` diría por qué falta el delta.

## Una serie de corridas

Llega marzo, con los canales y el código de usuario corregidos. Para más
de 2 corridas,
[`historico_calidad()`](https://sebollin.github.io/lupa/reference/historico_calidad.md)
reúne las evaluaciones en un `data.frame` plano y versionado:

``` r

marzo <- febrero
marzo$canal[c(2, 5, 7)] <- c("telefono", "web", "telefono")
marzo$codigo_usuario[6] <- "USR-006"
evaluacion_marzo <- evaluar_entrega(marzo, "marzo", "2026-03-31")

historico <- historico_calidad(
  evaluacion_enero, evaluacion_febrero, evaluacion_marzo
)
historico[, c("id_medicion", "fecha", "nivel", "resultado")]
#>   id_medicion      fecha             nivel resultado
#> 1       enero 2026-01-31  evaluacion_regla      0.75
#> 2       enero 2026-01-31 evaluacion_perfil      0.75
#> 3     febrero 2026-02-28  evaluacion_regla      0.50
#> 4     febrero 2026-02-28 evaluacion_perfil      0.50
#> 5       marzo 2026-03-31  evaluacion_regla      1.00
#> 6       marzo 2026-03-31 evaluacion_perfil      1.00
```

Cada corrida deja una fila por regla y una por perfil. El histórico se
puede escribir como CSV o llevarse a una tabla de base de datos sin
desarmar listas anidadas.

Cada corrida lleva su configuración: la tabla, el marco y los tipos de
resultado. La configuración viaja en las columnas `identidad_tabla` y
`configuracion_*` de las filas `evaluacion_perfil`. Por eso un histórico
releído de un CSV separa las tablas y corta los cambios de marco igual
que el objeto original.

[`detectar_deriva_calidad()`](https://sebollin.github.io/lupa/reference/detectar_deriva_calidad.md)
compara corridas consecutivas, ordenadas por fecha dentro de cada
perfil. Marca los cambios que superan el umbral en la escala `[0, 1]`:

``` r

saltos <- detectar_deriva_calidad(historico, umbral = 0.05)
saltos[, c("id_medicion_anterior", "id_medicion_actual", "delta", "direccion",
           "severidad")]
#>   id_medicion_anterior id_medicion_actual delta direccion severidad
#> 1                enero            febrero -0.25 deterioro     error
#> 2              febrero              marzo  0.50    mejora        ok
```

La caída de febrero es un deterioro, con severidad `error` y el mismo
delta que dio
[`comparar_evaluaciones()`](https://sebollin.github.io/lupa/reference/comparar_evaluaciones.md).
La recuperación de marzo es una mejora, con severidad `ok`.

## Guardar y ampliar el histórico

En el uso de todos los meses, el histórico se guarda y se amplía con
cada corrida.
[`acumular_historico()`](https://sebollin.github.io/lupa/reference/historico_calidad.md)
agrega la nueva y no duplica una corrida idéntica:

``` r

hasta_febrero <- historico_calidad(evaluacion_enero, evaluacion_febrero)
ampliado <- acumular_historico(hasta_febrero, evaluacion_marzo)
identical(ampliado, historico)
#> [1] TRUE
nrow(acumular_historico(historico, evaluacion_marzo)) == nrow(historico)
#> [1] TRUE
```

La persistencia usa RDS y no agrega dependencias.
[`guardar_historico()`](https://sebollin.github.io/lupa/reference/guardar_historico.md)
no reemplaza un archivo existente salvo que se pida con
`sobrescribir = TRUE`:

``` r

archivo <- tempfile(fileext = ".rds")
guardar_historico(historico, archivo)
identical(leer_historico(archivo), historico)
#> [1] TRUE
tryCatch(guardar_historico(historico, archivo), error = conditionMessage)
#> [1] "El archivo ya existe; usar `sobrescribir = TRUE` para reemplazarlo."
unlink(archivo)
```

## Qué se midió, con qué definición

Una cifra de febrero sólo se compara con la de enero si las dos miden lo
mismo. Cada
[`medir()`](https://sebollin.github.io/lupa/reference/medir.md) deja en
`attr(, "sello_metricas")` una fila por métrica con la versión de
`lupa`, una huella de su definición (la especificación, los parámetros,
la regla, el referencial, la aplicabilidad) y cuánto certifica esa
huella. Guarda también el entorno de la sesión que puede cambiar lo
medido: `scipen`, `OutDec`, el locale, el huso y la versión de R.

``` r

dominio <- data.frame(estado = c("A", "B", "C", "A", "Z", "B"))
modelo_dominio <- function(permitidos) {
  modelo(instanciar(
    especializar(metricas_nucleo()$ValoresPosiblesPorExtension, "Dominio",
                 valores = permitidos),
    "dominio", "estado"
  ))
}
sellado <- medir(
  modelo_dominio(c("A", "B", "C")), dominio,
  id_medicion = "enero", fecha = "2026-01-31"
)
sello <- attr(sellado, "sello_metricas")
sello[, c("metrica_instanciada", "version_lupa", "certificacion")]
#>      metrica_instanciada version_lupa certificacion
#> 1 Dominio@dominio.estado        0.1.3      completa
```

`certificacion` es `completa` cuando todo lo que entra en la definición
es dato, como acá; `parcial` en cuanto entra una función tuya o de otro
paquete, porque la huella ve su texto pero no todo lo que esa función
puede leer; y `no_certificable` cuando la definición se lee de forma
dinámica. Una huella igual con certificación completa quiere decir que
la definición no cambió; con una parcial, que no se sabe. Sellar no
ejecuta tu código ni hace fallar una medición.

Ahora febrero, con un valor más en el dominio permitido: la columna y
los datos son los mismos, pero la regla no. Al juntar las corridas, el
histórico avisa:

``` r

medir_dominio <- function(permitidos, id, fecha) {
  medicion <- medir(
    modelo_dominio(permitidos), dominio, id_medicion = id, fecha = fecha
  )
  evaluar(agregar(medicion, "atributo", "ratio"), publicable)
}
dominio_enero <- medir_dominio(c("A", "B", "C"), "enero", "2026-01-31")
dominio_febrero <- medir_dominio(c("A", "B", "C", "Z"), "febrero", "2026-02-28")

aviso <- NULL
dominio_historico <- withCallingHandlers(
  historico_calidad(dominio_enero, dominio_febrero),
  warning = function(w) {
    aviso <<- conditionMessage(w)
    invokeRestart("muffleWarning")
  }
)
writeLines(strwrap(aviso, 88))
#> historico_calidad(): una métrica cambió de definición de una corrida a la siguiente, y
#> sus resultados no miden lo mismo: `Dominio@dominio.estado` entre `enero` y `febrero`
#> (huella ea0d845ae578, lupa 0.1.3 -> huella db2707301428, lupa 0.1.3). El sello de cada
#> corrida está en `attr(historico, "configuracion_evaluacion")$sello_metricas`.
```

El aviso nombra la métrica y las dos huellas.
[`detectar_deriva_calidad()`](https://sebollin.github.io/lupa/reference/detectar_deriva_calidad.md)
tampoco lo deja pasar como un delta más: publica una fila
`definicion_metrica` con severidad `error`. Y si el cambio sólo lo ve el
sello y la configuración del modelo no lo declara, el cambio es
`no_comparable` y la fila del resultado no se publica. Acá el modelo
también cambió, y la configuración lo declara: por eso la fila del
resultado se conserva y aparece además `configuracion_modelo`.

``` r

detectar_deriva_calidad(dominio_historico, umbral = 0.05)[
  , c("aspecto", "severidad")
]
#>                aspecto severidad
#> 1            resultado        ok
#> 2   definicion_metrica     error
#> 3 configuracion_modelo     error
```

Con la misma definición y otro entorno (otro locale, otro `OutDec`, otra
versión de R) el aviso dice «misma definición, otro entorno»: la cifra
se compara como siempre, pero con la salvedad. Una corrida guardada con
una versión anterior, sin sello, también se compara como antes y se
dice. El sello no certifica que la cifra sea correcta: certifica que dos
corridas pueden leerse como medidas de lo mismo.

## Resumen

- [`comparar_perfiles()`](https://sebollin.github.io/lupa/reference/comparar_perfiles.md)
  compara 2 entregas sin exigir las mismas columnas y separa los cambios
  de esquema de los cambios sobre columnas comparables.
- `deriva_media`, `deriva_dispersion` y `deriva_categorias` miden un
  cambio de la distribución, y sólo si es grande y supera el ruido de
  muestreo.
- Lo que una muestra no prueba sale `no_comparable`; `universo_anterior`
  y `universo_actual` dicen de qué filas salió cada cifra.
- [`comparar_equivalencia()`](https://sebollin.github.io/lupa/reference/comparar_equivalencia.md)
  aplica la tolerancia declarada sólo a los campos de punto flotante: un
  conteo distinto es siempre `materialmente_distinto`.
- Para comparar evaluaciones, el modelo y la regla quedan fijos y cada
  corrida lleva su `id_medicion` y su fecha.
- [`historico_calidad()`](https://sebollin.github.io/lupa/reference/historico_calidad.md)
  reúne las corridas en una tabla plana, y
  [`detectar_deriva_calidad()`](https://sebollin.github.io/lupa/reference/detectar_deriva_calidad.md)
  marca los deterioros y las mejoras entre corridas consecutivas.
- [`acumular_historico()`](https://sebollin.github.io/lupa/reference/historico_calidad.md)
  y
  [`guardar_historico()`](https://sebollin.github.io/lupa/reference/guardar_historico.md)
  mantienen la serie entre sesiones.
- Cada medición lleva un sello de definición
  (`attr(, "sello_metricas")`): al comparar corridas, un cambio de
  definición o de entorno se avisa y no se confunde con un cambio de los
  datos.

## 🧭 Paso siguiente

[10. Perfilar una
base](https://sebollin.github.io/lupa/articles/perfilar-una-base.md): el
mismo examen dentro de un motor de base de datos, eligiendo cuánto de la
tabla se trae a R.
