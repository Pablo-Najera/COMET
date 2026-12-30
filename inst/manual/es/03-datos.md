# Datos

La pestaña **Datos** muestra la **hoja de datos** (un caso por fila, una variable por columna) y, a la derecha, el **panel de variable**, con la información de la variable seleccionada.

![Hoja de datos con la información de una variable](img/hoja.png)

## Importar

El botón **Abrir** de la cinta (o *Importar datos…*, en el menú Archivo) lee:

- **CSV, TSV y TXT:** detecta el separador (coma, punto y coma o tabulador), la coma decimal y la codificación (UTF-8 o Latin-1).
- **Excel (.xlsx, .xls):** la primera hoja, con los nombres de las variables en la primera fila.
- **SPSS (.sav):** con las etiquetas de las variables y de los valores y los códigos de valores perdidos.

Al abrir otros datos se cierran los análisis abiertos; para conservarlos, guarda antes el proyecto.

## La hoja de datos

La hoja funciona como una hoja de cálculo:

- Se escribe directamente en las casillas; escribir en la primera columna vacía crea una variable nueva.
- Se seleccionan rangos con el ratón o con Mayús y las flechas, y se copian y pegan desde otros programas.
- El botón derecho del ratón ofrece insertar o eliminar casos y variables, y editar la variable.
- Los botones **Nueva variable** y **Nuevo caso** de la cinta añaden una columna o una fila.
- El botón **Etiquetas** alterna entre los códigos y sus etiquetas de valor (por ejemplo, 1 o *Mujer*).

## Información de cada variable

Al pulsar la cabecera de una columna, el panel de variable muestra y permite cambiar:

| Campo | Uso |
|---|---|
| Nombre | El nombre de la variable en COMET y en la sintaxis de R. |
| Nombre para los resultados | Si se rellena, aparece en las tablas, figuras e informes en lugar del nombre. |
| Descripción | Texto libre; se muestra en la lista de variables. |
| Nivel de medida | Continua, ordinal, nominal o identificador. |
| Etiquetas de valores | Etiqueta de cada código; su orden es el orden de las categorías. |
| Decimales | Solo cambia cómo se ve en la hoja; el valor se guarda completo. |
| Valores perdidos | Códigos que se tratan como perdidos (por ejemplo, 9 o 99). |

Debajo, el panel muestra un resumen: casos válidos y perdidos, valores distintos y tipo de dato (numérico o texto).

### Nivel de medida

El nivel de medida decide en qué cajas de los análisis puede entrar una variable y cómo se trata:

- **Continua:** números con los que tiene sentido calcular medias (puntuaciones, tiempos, edades).
- **Ordinal:** categorías ordenadas (por ejemplo, baja, media y alta). El orden es el de las etiquetas de valores.
- **Nominal:** categorías sin orden (grupo, sexo).
- **Identificador:** etiqueta de cada caso; no entra en los análisis.

Al importar, COMET propone un nivel: continua para las variables numéricas, nominal para el texto y para las variables de SPSS con etiquetas de valor, e identificador para las columnas de texto sin valores repetidos. Conviene revisarlo, porque los ítems tipo Likert, por ejemplo, se importan como continuos.

## Calcular variables

El botón **Calcular** abre la ventana Calcular, que crea una variable a partir de una fórmula con la sintaxis de R. Las variables se escriben por su nombre; los valores perdidos son `NA` y las variables categóricas se usan con sus códigos. Por ejemplo:

```
(ans1 + ans2 + ans3) / 3
log(tiempo)
ifelse(edad >= 18, 1, 0)
```

La ventana muestra las variables y una lista de funciones agrupadas por tipo (por casos, con toda la columna, operaciones, condiciones y texto); al pasar el ratón por una función se ve qué hace y un ejemplo. **Puntuación de una escala** calcula la media o la suma de unos ítems, con un mínimo de respuestas válidas por caso.

![Calcular una variable](img/calcular.png)

Las variables calculadas se **vuelven a calcular** cuando cambian los datos de los que dependen, y sus casillas no se editan a mano. Desde el panel de variable se puede editar la fórmula o **convertirla en valores fijos**, que conserva los valores actuales y deja de recalcularla.

## Transformar variables

El botón **Transformar** abre una ventana con tres operaciones, que pueden guardar el resultado en una variable nueva o en la misma variable:

- **Recodificar:** reglas de valor antiguo a valor nuevo. El valor antiguo puede ser un valor (`3`), un rango con los extremos incluidos (`1:3`, `lo:17`, `18:hi`) o `missing`; un valor nuevo vacío o `NA` es un perdido. Cada caso recibe la primera regla que cumple; el resto de valores se copia, pasa a perdido o recibe un valor fijo.
- **Invertir ítems:** cada valor *x* pasa a ser mínimo + máximo − *x*. El mínimo y el máximo son, por defecto, los de las etiquetas de valores o, si no las hay, los observados.
- **Agrupar en intervalos:** crea una variable ordinal (1, 2…) con etiquetas como «≤ 10», por puntos de corte (cada punto queda en el intervalo inferior) o en grupos de tamaño parecido (por cuantiles).

Como las calculadas, las variables transformadas se actualizan cuando cambian sus variables de origen.

## Filtrar casos

El botón **Filtrar** abre la ventana Filtrar, que limita los análisis a los casos que cumplen una condición. La condición se construye por filas (*es igual a*, *es mayor que*, *es uno de*, *es un valor perdido*…) combinadas con AND, OR y NOT, o se escribe con la sintaxis de R (por ejemplo, `edad >= 18 & grupo == "Tratamiento"`). La ventana indica cuántos casos la cumplen.

Con el filtro activo, los casos excluidos se ven atenuados en la hoja, la barra de estado indica cuántos casos se usan y cada resultado lo recuerda en una nota. El filtro se puede desactivar sin perder la condición.

![Filtrar casos](img/filtro.png)

## Segmentar el archivo

El botón **Segmentar** repite los análisis y los gráficos en cada grupo de una o varias variables nominales u ordinales. Con dos variables, se repiten en cada combinación. Los resultados se ordenan de dos formas:

- **Por grupos:** todos los resultados de un grupo y después los del siguiente.
- **Por tablas:** cada tabla o gráfico de todos los grupos, uno detrás de otro, para compararlos.

Los casos sin valor en esas variables no se usan. Las variables que guardan los análisis (residuos, puntuaciones…) se calculan dentro de cada grupo.

Segmentar describe cada grupo por separado, pero no contrasta si los grupos difieren. Que un efecto sea significativo en un grupo y no en otro no demuestra que sea distinto: para eso hace falta incluir la interacción en el modelo.

## Ponderar casos

El botón **Ponderar** hace que cada fila cuente tantas veces como indica una variable. Sirve para analizar datos ya agrupados. Por ejemplo, una tabla de 2 × 2 se escribe con cuatro filas y una columna con los recuentos:

| tratamiento | mejora | n |
|---|---|---|
| A | sí | 30 |
| A | no | 10 |
| B | sí | 18 |
| B | no | 22 |

Al ponderar por `n`, los análisis usan 80 casos. Los resultados son exactamente los que darían los 80 casos escritos uno a uno.

Son **pesos de frecuencia**, así que tienen que ser números enteros. Los pesos de muestreo de una encuesta suelen tener decimales y necesitan otros errores típicos; COMET no los admite y lo indica. Las filas con peso 0 o sin peso no se usan.

## Reestructurar: ancho y largo

Los mismos datos se pueden guardar de dos formas:

- **Ancho:** una fila por caso y una columna por medida (`pre`, `post`, `seguimiento`). Es el formato de las pruebas t relacionadas y del ANOVA de medidas repetidas.
- **Largo:** una fila por medida, con una columna que indica cuál es (`tiempo`). Es el formato de los modelos mixtos.

El botón **Reestructurar** pasa de uno a otro.

![Reestructurar los datos](img/reestructurar.png)

**De ancho a largo.** Escribe el nombre de la variable nueva y elige las columnas que reúne, en el orden de las medidas. Después, indica qué las distingue y sus niveles: `tiempo(pre, post, seguimiento)`. Con dos factores, separados por punto y coma, el último cambia más deprisa: `tiempo(pre, post); tarea(A, B)`. Se pueden apilar varias variables a la vez, con el mismo número de columnas; si sus nombres siguen un patrón (`ans_pre`, `ans_post`, `dep_pre`, `dep_post`), la ventana ofrece separarlas. El resto de variables se repite en todas las filas del caso.

**De largo a ancho.** Elige la variable que identifica a cada caso, la que distingue sus filas y las que se reparten en columnas. Las demás se conservan si no cambian dentro del caso; si cambian, se descartan y la ventana lo avisa.

Antes de aplicar el cambio se ven el tamaño de la base resultante, sus primeras filas y los avisos. Hay dos formas de terminar:

- **Sustituir los datos:** cambia los datos actuales. Se puede deshacer. Los análisis abiertos se conservan, pero pierden las variables que dejan de existir.
- **Guardar como proyecto nuevo:** guarda el resultado en otro archivo y deja los datos como están.

Las variables calculadas pasan a valores fijos.

## Combinar con otro archivo

El botón **Combinar** añade a los datos los de otro archivo (CSV, Excel, SPSS o un proyecto de COMET).

- **Añadir casos:** las filas del otro archivo se ponen debajo. Las variables se emparejan por su nombre, y las que solo están en uno de los dos quedan vacías en los casos del otro. Se puede crear una variable que indique de qué archivo viene cada caso.
- **Añadir variables:** las columnas del otro archivo se ponen a la derecha. Los casos se emparejan por una o varias variables que los identifican (no hace falta que se llamen igual en los dos archivos) o por el orden de las filas. Se elige si quedan todos los casos actuales, solo los que están en los dos archivos o los de cualquiera de los dos.

En el otro archivo, cada identificador solo puede aparecer una vez. En los datos actuales puede repetirse, como en el formato largo: todas las filas del caso reciben los mismos valores.

La ventana muestra el resultado antes de aplicarlo y avisa de lo que conviene revisar: casos sin pareja, variables repetidas, etiquetas distintas para un mismo código o números que pasan a texto. Si un código es un valor perdido en un archivo y no en el otro, sus casillas quedan vacías, para que no se confunda con un valor válido.
