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
