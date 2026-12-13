# Modelos de ecuaciones estructurales (SEM)

El análisis **Modelos de ecuaciones estructurales** (botón SEM de la cinta de Análisis) estima relaciones entre variables observadas y latentes: un **modelo de medida** (cada variable latente con sus indicadores, como en el AFC) y un **modelo estructural** (efectos directos, covarianzas y efectos indirectos entre las variables). Sin variables latentes, es un análisis de rutas (*path analysis*). Se estima con lavaan (Rosseel, 2012).

## Cómo se especifica el modelo

1. **Variables.** En «Indicadores de las variables latentes», los ítems que miden las latentes; en «Variables observadas del modelo estructural», las que entran tal cual.
2. **Modelo de medida.** «Variables latentes y sus indicadores»: cada latente con su nombre y sus indicadores (el nombre no puede coincidir con el de una variable de los datos).
3. **Papeles.** Cada variable (latente u observada) tiene un papel:
   - **exógena:** solo produce efectos; se dibuja a la izquierda;
   - **mediadora:** recibe y produce efectos; en el centro, en columnas según el camino más largo que llega a ella (en X → M1 → M2 → Y, M2 queda a la derecha de M1);
   - **endógena:** solo recibe efectos; a la derecha.
4. **Efectos y covarianzas.** Se elige el tipo («Efecto →» o «Covarianza ↔»), uno o varios orígenes y destinos, y «Añadir» crea todas las combinaciones con sentido. Solo se ofrecen efectos de exógenas o mediadoras a mediadoras o endógenas, sin ciclos. También se crea un efecto **arrastrando en el diagrama** de una variable a otra.
5. **Igualdades.** Con dos o más efectos marcados en la lista, «Igualar» los estima iguales (llevan la misma letra en la lista y en la tabla); «Liberar» quita la igualdad.

El **diagrama** se dibuja en el visor mientras se especifica el modelo, sin estimar. Debajo se indican los grados de libertad. Las variables con papel pero sin ningún efecto no entran en el modelo (se avisa).

## Identificación

COMET comprueba al momento, sin datos, si el modelo está identificado: calcula el rango de la matriz de derivadas de las varianzas y covarianzas implicadas respecto de los parámetros libres, en valores aleatorios de los parámetros. Si el rango no es completo, el modelo no está identificado y los parámetros afectados se pintan **en rojo** en el diagrama, con una nota que dice cuáles son y la causa probable (por ejemplo, una latente con dos indicadores sin relación con otras variables, o un efecto directo y una covarianza entre las mismas variables). La no identificación empírica, que depende de los datos (por ejemplo, una carga casi nula), solo se ve al estimar: lavaan avisa de varianzas negativas o de matrices no definidas positivas, y COMET lo indica en una nota.

## Estimación

El modelo **no se estima con cada cambio**, a diferencia de los demás análisis: se estima al pulsar **Estimar** (o Ctrl + Intro en las opciones). Mientras tanto, el diagrama y la identificación se actualizan solos. Si se cambia el modelo después de estimarlo, hay que volver a pulsar Estimar; las opciones de la salida (qué tablas se muestran) no lo necesitan.

- **Estimador:** automático (ML; ULSMV si alguna variable es ordinal), ML, MLR, ULSMV o WLSMV.
- **Escala de las latentes:** primera carga fijada en 1 (por defecto) o varianza fijada en 1.
- **Covarianzas entre las exógenas:** libres por defecto, como en lavaan; se pueden fijar en 0.
- Las varianzas residuales de las mediadoras y endógenas no se correlacionan si no se pide una covarianza.
- **Efectos indirectos:** COMET enumera todos los caminos de una variable a otra que pasan por mediadoras (también en serie) y da cada efecto indirecto (el producto de los efectos del camino), el indirecto total y el total. Sus IC son *bootstrap* por defecto (1000 réplicas, percentil o BCa, con semilla); con *bootstrap*, todos los IC de la salida son *bootstrap*. Sin *bootstrap*, *ET* por el método delta.

## Opciones

<!-- comet:opciones sem -->

## Resultados

- **Diagrama del modelo:** con los coeficientes estandarizados (o sin estandarizar) y asteriscos de significación, y la *R*² de las mediadoras y endógenas.
- **Ajuste:** χ², gl, *p*, CFI, TLI, RMSEA [IC 90 %] y SRMR (corregidos con estimadores robustos); opcionales, el SRMR insesgado, los índices tradicionales, AIC y BIC.
- **Modelo de medida:** cargas (*B*, *ET*, *z*, *p*, IC y λ estandarizada) y fiabilidad (ω) de cada latente, con la varianza implicada por el modelo (incluye las correlaciones entre errores) y la varianza total de la latente.
- **Efectos directos**, **varianza explicada** (*R*²) y **efectos indirectos y totales**.
- Opcionales: covarianzas y varianzas residuales, índices de modificación (los que superan el mínimo, de mayor a menor) y la sintaxis de lavaan.

### Ejemplo

El apoyo social y la edad predicen la resolución de problemas, que a su vez predice el bienestar emocional (con un efecto directo del apoyo social sobre el bienestar):

<!-- comet:resultado {"analysis": "sem", "options": {"items": ["apo1", "apo2", "apo3", "apo4", "pro1", "pro2", "pro3", "pro4", "bie_emo1", "bie_emo2", "bie_emo3", "bie_emo4"], "observed": ["edad"], "factors": [{"name": "Apoyo social", "items": ["apo1", "apo2", "apo3", "apo4"]}, {"name": "Resolución", "items": ["pro1", "pro2", "pro3", "pro4"]}, {"name": "Bienestar emocional", "items": ["bie_emo1", "bie_emo2", "bie_emo3", "bie_emo4"]}], "exogenous": ["Apoyo social", "edad"], "mediators": ["Resolución"], "endogenous": ["Bienestar emocional"], "paths": [{"from": "Apoyo social", "to": "Resolución"}, {"from": "edad", "to": "Resolución"}, {"from": "Resolución", "to": "Bienestar emocional"}, {"from": "Apoyo social", "to": "Bienestar emocional"}], "boot": false, "estimate": "auto"}} -->

El efecto indirecto del apoyo social sobre el bienestar a través de la resolución de problemas es el producto de sus dos efectos directos; en el ejemplo, con *ET* por el método delta (sin *bootstrap*, para que el manual se abra deprisa).
