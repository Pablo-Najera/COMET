# Modelos de ecuaciones estructurales (SEM)

El análisis **Modelos de ecuaciones estructurales** (botón SEM de la cinta de Análisis) estima relaciones entre variables observadas y latentes: un **modelo de medida** (cada variable latente con sus indicadores, como en el AFC) y un **modelo estructural** (efectos directos, covarianzas y efectos indirectos entre las variables). Sin variables latentes, es un análisis de rutas (*path analysis*). Se estima con lavaan (Rosseel, 2012).

## Cómo se especifica el modelo

1. **Variables.** En «Indicadores de las variables latentes», los ítems que miden las latentes; en «Variables observadas del modelo estructural», las que entran tal cual (también nominales, que entran como variables ficticias (variables *dummy*): ver más abajo); en «Grupos», si se quiere, la variable de grupo (multigrupo, más abajo).
2. **Modelo de medida.** «Variables latentes y sus indicadores»: cada latente con su nombre y sus indicadores (el nombre no puede coincidir con el de una variable de los datos).
3. **Papeles.** Cada variable (latente u observada) se pone en una de dos cajas, que dan su papel de partida:
   - **exógena:** no recibe efectos; se dibuja a la izquierda;
   - **endógena:** recibe efectos; a la derecha. Si además produce efectos, actúa como **mediadora** y se dibuja en el centro, en columnas según el camino más largo que llega a ella (en X → M1 → M2 → Y, M2 queda a la derecha de M1).

   El papel se ajusta solo a los efectos: si una exógena recibe un efecto, pasa a ser endógena (se avisa: sus covarianzas con las exógenas dejan de estimarse y su varianza pasa a ser residual), y si lo deja de recibir, vuelve a ser exógena. Las endógenas de la caja lo siguen siendo aunque aún no reciban efectos. Las variables **nominales** no pueden recibir efectos: entran como variables ficticias, que solo pueden ser predictoras o moderadoras.
4. **Efectos y covarianzas.** Se elige el tipo («Efecto →», «Covarianza ↔» o «Interacción ×», en el punto 6), uno o varios orígenes y destinos, y «Añadir» crea todas las combinaciones con sentido. Se puede añadir un efecto entre dos variables cualesquiera del modelo, salvo hacia una nominal y sin ciclos. También se crea un efecto **arrastrando en el diagrama** de una variable a otra.
   - **Covarianzas entre exógenas:** están todas **por defecto** (como en lavaan y Mplus), porque quitar una supone que esas dos variables no se relacionan en la población; en una moderación, X, W y X × W deben covariar. Aparecen en la lista como «por defecto» y se quitan una a una con × (o con Correlacionar en el diagrama); con tres o más exógenas, «Quitar todas» y «Poner todas» lo hacen de una vez. Si se quita alguna entre variables observadas, sus varianzas y covarianzas se estiman (`fixed.x = FALSE`), lo que supone normalidad también en las exógenas.
   - **Correlaciones entre residuos:** con «Covarianza ↔» entre dos endógenas, se correlacionan sus residuos (por ejemplo, de dos mediadoras en paralelo). No se puede correlacionar una exógena con el residuo de una endógena.
5. **Igualdades.** En «Igualdades» están todos los parámetros del modelo que se pueden igualar, con filtros por tipo (efectos, cargas, covarianzas, errores correlacionados, varianzas, intersecciones y medias con multigrupo, y umbrales con indicadores ordinales) y un buscador. Con dos o más parámetros del **mismo tipo** marcados, «Igualar» los estima iguales (llevan la misma letra); «Liberar» quita la igualdad. Igualar cargas sirve, por ejemplo, para un modelo tau-equivalente; igualar varianzas de error, para indicadores paralelos.
6. **Interacciones.** Con el tipo «Interacción ×» se eligen la variable focal, la **moderadora** y el destino; se añaden el producto y, si faltan, los dos efectos principales. Entre observadas, el producto se calcula con las variables centradas en la media (opción por defecto). Con alguna latente, la latente producto se mide con **indicadores producto** con doble centrado: emparejados si las dos latentes tienen el mismo número de indicadores y todos con todos si no (con los errores de los que comparten un indicador de una latente correlacionados).
7. **Multigrupo.** Con una variable en «Grupos», el modelo se estima en cada grupo. «Igual en los grupos» fija un efecto igual en todos ellos.

El **diagrama** se dibuja en el visor mientras se especifica el modelo, sin estimar. Las moderaciones se dibujan con una flecha de la moderadora al centro del efecto que modera. En la esquina del diagrama, **Conectar**, **Correlacionar** o **Mover**; **Recolocar** vuelve a la colocación automática; **Deshacer** y **Rehacer** (Ctrl + Z y Ctrl + Y) son los mismos de la barra superior: deshacen o repiten el último cambio, también los del diagrama, y **Estimar** estima el modelo sin volver al panel de opciones.

- **Seleccionar:** clic en una variable o un indicador; arrastrando por una zona vacía se dibuja un rectángulo que selecciona todo lo que toca. Con Ctrl (o Mayús) pulsado, cada clic o rectángulo añade a la selección (y un clic en algo ya seleccionado lo quita). Clic en una zona vacía o Esc quitan la selección.
- **Conectar:** arrastrar de una variable a otra crea un efecto; si se arrastra desde una variable seleccionada, se crea desde todas las seleccionadas. Dibujar un efecto que ya existe **lo quita**, y dibujarlo al revés **lo invierte**. Soltar sobre una **flecha** (se resalta al pasar por encima) hace que las variables arrastradas **moderen** ese efecto: se añaden la interacción y el efecto directo de la moderadora. Soltarla otra vez sobre la misma flecha quita solo la moderación; dibujar otra vez el efecto directo quita solo ese efecto (se avisa: sin el efecto directo, la interacción es difícil de interpretar y depende del centrado; el efecto quitado no se dibuja).
- **Correlacionar:** arrastrar entre dos exógenas quita (o vuelve a poner) su covarianza; entre dos endógenas, pone o quita la correlación de sus residuos; entre dos **indicadores**, la correlación de sus errores.
- **Quitar:** un clic sobre una flecha (efecto, covarianza o correlación) la selecciona; con Ctrl se seleccionan varias, y **Supr** las quita.
- **Mover:** arrastrar coloca la variable o el indicador donde se suelte; con varias seleccionadas, se mueven todas a la vez. Los indicadores acompañan a su latente. Cada arco (covarianza o correlación entre errores) tiene un punto en su centro: arrastrarlo aleja o acerca el arco, por ejemplo para que no se solapen los valores. Las posiciones y los arcos se guardan con el proyecto; **Recolocar** los devuelve a su forma automática.
- **Covarianzas tenues** (activado por defecto): dibuja en gris las covarianzas entre las exógenas. Los arcos van siempre por detrás de las variables. En las opciones también se pueden dejar sin dibujar. Nada de esto cambia el modelo.

Con «Mostrar los indicadores» desactivado, solo se dibujan las latentes (útil con muchos ítems). Como todos los gráficos, se puede redimensionar arrastrando su esquina inferior derecha. Debajo se indican los grados de libertad. Las variables con papel pero sin ningún efecto no entran en el modelo (se avisa).

### Importar el modelo de medida y escribir la sintaxis

- **Importar de un Análisis factorial…** copia el modelo de medida de uno o varios análisis factoriales del proyecto (del AFC, sus factores; del AFE, cada ítem en el factor en el que más carga), con las correlaciones entre errores y el estimador. En la ventana, cada análisis aparece con los nombres de sus factores. Si dos factores se llaman igual, el segundo se renombra («apo (2)»); si un ítem queda en más de un factor, se avisa. Es una copia: si después cambia el Análisis factorial, el modelo de SEM no cambia.
- **Sintaxis de lavaan.** Si se escribe el modelo en sintaxis de lavaan (con los nombres de las variables), sustituye al constructor; los papeles se deducen de los efectos, y los parámetros definidos con `:=` salen en la tabla de efectos indirectos. El constructor se oculta pero conserva lo que tenía: **Volver al constructor de COMET** quita la sintaxis y lo recupera como estaba (los cambios hechos en la sintaxis no pasan al constructor; con Deshacer se vuelve a ella). **Pasar a sintaxis de lavaan** escribe el modelo del constructor en sintaxis, para retocarlo a mano (salvo las interacciones con variables latentes, que necesitan indicadores producto, y las variables categóricas, que necesitan sus variables ficticias (variables *dummy*): estas solo se especifican con el constructor).

## Identificación

COMET comprueba al momento, sin datos, si el modelo está identificado: calcula el rango de la matriz de derivadas de las varianzas y covarianzas implicadas respecto de los parámetros libres, en valores aleatorios de los parámetros. Si el rango no es completo, el modelo no está identificado y los parámetros afectados se pintan **en rojo** en el diagrama, con una nota que dice cuáles son y la causa probable (por ejemplo, una latente con dos indicadores sin relación con otras variables, o un efecto directo y una covarianza entre las mismas variables). La no identificación empírica, que depende de los datos (por ejemplo, una carga casi nula), solo se ve al estimar: lavaan avisa de varianzas negativas o de matrices no definidas positivas, y COMET lo indica en una nota.

## Estimación

El modelo **no se estima con cada cambio**, a diferencia de los demás análisis: se estima al pulsar **Estimar**, en las opciones o en la esquina del diagrama, o con **Ctrl + Intro**. Ctrl + Intro estima el análisis donde está el cursor (sus opciones o su resultado) o, si no, el análisis abierto en el panel de opciones; no hace falta tener el ratón encima. Mientras tanto, el diagrama y la identificación se actualizan solos. Si se cambia el modelo después de estimarlo, hay que volver a pulsar Estimar; las opciones de la salida (qué tablas se muestran) no lo necesitan.

- **Estimador:** automático (ML; ULSMV si alguna variable es ordinal), ML, MLR, ULSMV o WLSMV.
- **Escala de las latentes:** varianza fijada en 1 (por defecto) o primera carga fijada en 1. El ajuste, los coeficientes estandarizados y las *R*² son los mismos; cambian las unidades de los coeficientes sin estandarizar. En las latentes que reciben efectos se fija la varianza residual. En multigrupo, si las cargas son iguales entre grupos, la varianza solo se fija en el primero y en los demás se estima. Si se igualan efectos que parten de latentes distintas, la restricción sí depende de la escala.
- **Latentes con un solo indicador:** como en lavaan, la varianza de error del indicador se fija en 0 (se supone medido sin error, lo que sesga sus efectos hacia 0), con una nota. Si se conoce su fiabilidad (p. ej., su α), en *Fiabilidad de los indicadores únicos* se fija en (1 − fiabilidad) × su varianza (Hayduk y Littvay, 2012).
- **Covarianzas entre las exógenas:** libres por defecto, como en lavaan; se pueden fijar en 0.
- Las varianzas residuales de las endógenas no se correlacionan si no se pide una covarianza.
- **Efectos indirectos:** COMET enumera todos los caminos de una variable a otra que pasan por mediadoras (también en serie) y da cada efecto indirecto (el producto de los efectos del camino), el indirecto total y el total. Por defecto, sus *ET* y *p* se calculan por el método delta y sus IC por Monte Carlo (20 000 simulaciones, con semilla; Preacher y Selig, 2012): se simulan los parámetros con su distribución normal estimada, así que el IC es asimétrico como el del producto de efectos, y no hace falta reestimar el modelo. También se pueden pedir IC simétricos del método delta o IC *bootstrap* (1000 réplicas por defecto, percentil o BCa), que tardan más; con *bootstrap*, todos los IC de la salida son *bootstrap*.

### Igualdades

«Igualar» e «Igual en los grupos» fijan iguales los efectos **sin estandarizar**, como lavaan, Mplus o AMOS: las restricciones se aplican a los parámetros del modelo, y los coeficientes estandarizados se calculan después con las varianzas de las variables. Por eso dos efectos iguales pueden tener β distintos. Igualar tiene sentido cuando las variables comparten métrica (por ejemplo, el mismo efecto en dos momentos o en dos grupos); con métricas distintas, conviene tipificar antes las variables observadas o fijar en 1 la varianza de las latentes.

### Interacciones y mediación moderada

- **Efectos condicionados (pendientes simples):** el efecto de la variable focal en −1 DT, la media y +1 DT de la moderadora (sus DT, de los datos si es observada y del modelo si es latente). La moderadora tiene que ser exógena.
- **Mediación moderada:** si algún tramo de un camino indirecto está moderado, el efecto indirecto se da también en esos tres valores de la moderadora, y, si el moderado es un solo tramo, el **índice de mediación moderada** (Hayes, 2015): el cambio del efecto indirecto por unidad de la moderadora.
- **Gráfico de pendientes simples** (opcional): valor predicho de la variable que recibe el efecto según la focal, en los tres valores de la moderadora.

### Variables categóricas

Una variable nominal del modelo estructural (o una ordinal, con «Ordinales exógenas como categóricas») entra como **variables ficticias** (variables *dummy*): una por categoría salvo la de referencia (la primera o la última, según «Categoría de referencia»). En el constructor y en el diagrama es una sola variable; en las tablas, cada ficticia aparece como «variable = categoría» y su coeficiente compara esa categoría con la de referencia.

- Solo puede ser **exógena**: predictora o moderadora. Una nominal endógena necesitaría una regresión multinomial, que lavaan no estima.
- **Efecto principal:** un coeficiente por categoría y, con tres o más categorías, una **prueba conjunta** de Wald de que todos valen 0 (tabla «Pruebas conjuntas de las variables categóricas»).
- **Moderadora de un efecto concreto** (tipo «Interacción ×», con la categórica como moderadora): el efecto de la variable focal **en cada categoría**, en lugar de en −1 DT, la media y +1 DT; la prueba conjunta de la interacción; y, si el efecto forma parte de un camino indirecto, el efecto indirecto en cada categoría y su diferencia con la categoría de referencia (el índice de mediación moderada de cada categoría). Si la focal es latente, los indicadores producto se forman con cada ficticia, como con cualquier observada.
- **Predictora de un efecto indirecto:** efectos indirectos relativos, de cada categoría frente a la de referencia (Hayes y Preacher, 2014).
- Las ficticias no se centran: el efecto de la otra variable de la interacción es su efecto en la categoría de referencia.
- Su β tipifica también la ficticia, como en la regresión lineal.

**Interacción o multigrupo.** Con una variable de grupos (multigrupo), el modelo entero se estima por separado en cada grupo: todos los efectos, las varianzas residuales y, sin invarianza, el modelo de medida pueden cambiar; es la opción para comparar el modelo completo o comprobar la invarianza. Con la variable categórica como moderadora, solo cambian los efectos que modera, con las varianzas y el modelo de medida comunes: es más parsimonioso y tiene más potencia cuando la pregunta es si el grupo modera un efecto concreto.

Las **ordinales exógenas** que no se tratan como categóricas entran como cuantitativas, con sus códigos (lavaan no admite predictoras ordinales); las ordinales que son indicadores, mediadoras o endógenas se tratan como ordinales (con ULSMV, si el estimador es automático). «Pasar a sintaxis» no está disponible con variables categóricas, porque sus ficticias no están en los datos (se pueden crear con Calcular).

### Multigrupo

1. **Invarianza de medida** paso a paso (configural, métrica, escalar y, si se pide, estricta), con el modelo de medida, como en el [Análisis factorial](#cap-factorial): mismas pruebas, criterios e invarianza parcial.
2. **Modelo final** con las igualdades del nivel elegido (escalar por defecto) y los efectos estructurales libres en cada grupo, salvo los marcados como «Igual en los grupos».
3. **Comparación de los efectos:** prueba de Wald de la igualdad de cada efecto en los grupos, con la corrección de Holm, y prueba conjunta (todos los efectos iguales frente a libres, diferencia de χ²). Los efectos indirectos de cada grupo, con la diferencia respecto del primero.

Cada grupo tiene su diagrama, y las tablas llevan la columna Grupo.

## Opciones

<!-- comet:opciones sem -->

## Resultados

- **Diagrama del modelo:** con los coeficientes estandarizados (o sin estandarizar) y asteriscos de significación, y la *R*² de las mediadoras y endógenas.
- **Ajuste:** χ², gl, *p*, CFI, TLI, RMSEA [IC 90 %] y SRMR (corregidos con estimadores robustos) y SRMR insesgado con IC (Maydeu-Olivares, 2017); opcionales, los índices tradicionales, AIC y BIC.
- **Modelo de medida:** cargas (*B*, *ET*, IC, *z*, *p* y λ estandarizada; la carga fijada en 1 no tiene *ET* ni IC) y fiabilidad (ω) de cada latente, con la varianza implicada por el modelo (incluye las correlaciones entre errores) y la varianza total de la latente.
- **Efectos directos**, **varianza explicada** (*R*²) y **efectos indirectos y totales**. Los efectos igualados llevan su letra («(a)») y, en multigrupo, los iguales en los grupos llevan «[=]».
- Con variables categóricas: **pruebas conjuntas** de sus efectos (con tres o más categorías).
- Con interacciones: **efectos condicionados** en −1 DT, la media y +1 DT de la moderadora (o en cada categoría, si es categórica), efectos indirectos condicionados e índice de mediación moderada, y el gráfico de pendientes simples (opcional).
- En multigrupo: todas las tablas por grupo, la **invarianza de medida** (si se pide) y la **comparación de los efectos** entre grupos.
- **Informe APA** (opcional): un párrafo con el ajuste y los efectos principales, como en los demás análisis.
- **Correlaciones entre errores:** siempre que las haya, con *B* (la covarianza), *ET*, IC, *z*, *p* y *r* (la correlación). En el diagrama, con los indicadores a la vista, su valor va junto a la flecha.
- Opcionales: covarianzas y varianzas residuales, índices de modificación (los que superan el mínimo, de mayor a menor) y la sintaxis de lavaan.

### Ejemplo

El apoyo social y la edad predicen la resolución de problemas, que a su vez predice el bienestar emocional (con un efecto directo del apoyo social sobre el bienestar):

<!-- comet:resultado {"analysis": "sem", "options": {"items": ["apo1", "apo2", "apo3", "apo4", "pro1", "pro2", "pro3", "pro4", "bie_emo1", "bie_emo2", "bie_emo3", "bie_emo4"], "observed": ["edad"], "factors": [{"name": "Apoyo social", "items": ["apo1", "apo2", "apo3", "apo4"]}, {"name": "Resolución", "items": ["pro1", "pro2", "pro3", "pro4"]}, {"name": "Bienestar emocional", "items": ["bie_emo1", "bie_emo2", "bie_emo3", "bie_emo4"]}], "exogenous": ["Apoyo social", "edad"], "mediators": ["Resolución"], "endogenous": ["Bienestar emocional"], "paths": [{"from": "Apoyo social", "to": "Resolución"}, {"from": "edad", "to": "Resolución"}, {"from": "Resolución", "to": "Bienestar emocional"}, {"from": "Apoyo social", "to": "Bienestar emocional"}], "boot": false, "estimate": "auto"}} -->

El efecto indirecto del apoyo social sobre el bienestar a través de la resolución de problemas es el producto de sus dos efectos directos; en el ejemplo, con *ET* por el método delta e IC de Monte Carlo (la opción por defecto).

Con una interacción: la edad modera el efecto de la ansiedad previa sobre la ansiedad posterior (variables observadas, centradas en la media):

<!-- comet:resultado {"analysis": "sem", "options": {"observed": ["ansiedad_pre", "edad", "ansiedad_post"], "exogenous": ["ansiedad_pre", "edad"], "endogenous": ["ansiedad_post"], "paths": [{"from": "ansiedad_pre", "to": "ansiedad_post"}, {"from": "edad", "to": "ansiedad_post"}, {"from": ["ansiedad_pre", "edad"], "to": "ansiedad_post"}], "boot": false, "estimate": "auto"}} -->

El efecto condicionado es el de la ansiedad previa en tres valores de la edad (−1 DT, la media y +1 DT); si la interacción no es significativa, los tres no difieren más de lo esperable por azar.

Con una moderadora categórica: el grupo (control o tratamiento) modera solo el efecto de la ansiedad previa sobre la posterior:

<!-- comet:resultado {"analysis": "sem", "options": {"observed": ["ansiedad_pre", "grupo", "ansiedad_post"], "exogenous": ["ansiedad_pre", "grupo"], "endogenous": ["ansiedad_post"], "paths": [{"from": "ansiedad_pre", "to": "ansiedad_post"}, {"from": "grupo", "to": "ansiedad_post"}, {"from": ["ansiedad_pre", "grupo"], "to": "ansiedad_post"}], "boot": false, "estimate": "auto"}} -->

La tabla de efectos condicionados da el efecto de la ansiedad previa en cada grupo; el coeficiente de la interacción es su diferencia entre el tratamiento y el control (la categoría de referencia).

## Referencias

Hayduk, L. A. y Littvay, L. (2012). Should researchers use single indicators, best indicators, or multiple indicators in structural equation models? *BMC Medical Research Methodology, 12*, 159.

Hayes, A. F. (2015). An index and test of linear moderated mediation. *Multivariate Behavioral Research, 50*(1), 1–22.

Hayes, A. F. y Preacher, K. J. (2014). Statistical mediation analysis with a multicategorical independent variable. *British Journal of Mathematical and Statistical Psychology, 67*(3), 451–470.

Preacher, K. J. y Selig, J. P. (2012). Advantages of Monte Carlo confidence intervals for indirect effects. *Communication Methods and Measures, 6*(2), 77–98.

Rosseel, Y. (2012). lavaan: An R package for structural equation modeling. *Journal of Statistical Software, 48*(2), 1–36.
