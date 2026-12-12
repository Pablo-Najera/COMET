# La interfaz

![La ventana de COMET con un análisis](img/interfaz.png)

## Barra superior y cinta

La barra superior tiene el menú **Archivo** y tres pestañas:

- **Datos:** la hoja de datos y la información de cada variable.
- **Análisis:** los análisis estadísticos.
- **Visualización:** los gráficos.

A la derecha están el **manual** (el libro) y las **opciones del programa** (la rueda dentada).

Bajo la barra, la **cinta** reúne los botones de la pestaña activa. En Análisis, cada botón abre un menú con los análisis de una familia; los análisis previstos para próximas versiones aparecen en gris. El **buscador** encuentra un análisis por su nombre o por términos relacionados (por ejemplo, «Brown-Forsythe» lleva a la prueba t para muestras independientes y al ANOVA).

## Panel de opciones

El panel de la izquierda muestra los análisis abiertos, uno debajo de otro. El que se está editando (el análisis activo) aparece desplegado y marcado con una barra amarilla; al pulsar sobre otro análisis o sobre su resultado, pasa a ser el activo.

Las opciones de cada análisis se agrupan en secciones, que aparecen plegadas salvo **Variables**:

| Sección | Contenido |
|---|---|
| Variables | Las variables del análisis. |
| Especificaciones iniciales | Valores perdidos, nivel de confianza, tablas descriptivas e informe APA. |
| Hipótesis | Hipótesis alternativa y valores de prueba. |
| Supuestos | Comprobación de supuestos y pruebas alternativas. |
| Tamaños del efecto | Índices del tamaño del efecto y sus intervalos de confianza. |
| Opciones avanzadas | Cálculo de los *p* exactos y otras opciones poco habituales. |
| Gráficos | Gráficos del análisis. |
| Guardar | Variables que el análisis añade a los datos (puntuaciones, residuos…). |

Algunas opciones solo aparecen cuando tienen sentido: por ejemplo, el centro de la prueba de Levene solo se muestra si la prueba de Levene está marcada. El icono **?** junto a una opción explica qué hace.

### Elegir las variables

Las variables se llevan a sus cajas de dos formas:

- Escribiendo o eligiendo en la propia caja.
- Con la **lista de variables** (botón *Mostrar lista de variables*), que permite seleccionar varias a la vez (Ctrl o Cmd y Mayús, como en un explorador de archivos; Ctrl + A, todas) y llevarlas a una caja arrastrándolas o con la flecha de la caja. Con doble clic, una variable va a la primera caja que la admite.

Cada caja admite solo variables de determinados niveles de medida, indicados con iconos junto a su nombre. Si se intenta llevar una variable que no admite, la lista lo indica.

![Lista de variables desplegada](img/lista-variables.png)

## Resultados

Los resultados de todos los análisis forman un único documento, en el orden del panel de opciones. En cada análisis:

- **El título** se puede cambiar pulsando sobre él.
- **Copiar, duplicar y eliminar:** con los botones del análisis o con el botón derecho del ratón.
- **Plegar:** la flecha junto al título pliega el resultado.
- **Reordenar:** arrastrando el análisis en el panel de opciones.

Si se cambian los datos (por ejemplo, se corrige un valor o se aplica un filtro), los análisis afectados se vuelven a calcular.

## Opciones del programa

La rueda dentada abre las opciones generales, que se aplican al momento y se recuerdan entre sesiones:

| Opción | Efecto |
|---|---|
| Idioma del programa | Español o inglés. |
| Idioma de los resultados y gráficos | Puede ser distinto del idioma del programa. |
| Separador decimal | Punto (APA) o coma. |
| Zoom | Tamaño de toda la interfaz. |
| Letra del programa | IBM Plex Sans, Atkinson Hyperlegible (diseñada para facilitar la lectura), Source Sans 3 o la del sistema. |
| Letra de los resultados y gráficos | La de las tablas, las notas y los gráficos. |
| Decimales y decimales de los valores *p* | Decimales con que se muestran los estadísticos (2 por defecto) y los *p* (3 por defecto). |
| Mostrar la sintaxis de R | Añade a cada análisis el código de R que reproduce el resultado. |
| Actualizar los resultados automáticamente | Si se desactiva, cada análisis se calcula al pulsar *Actualizar*; útil con bases de datos grandes o análisis lentos. |
| Estilo de los gráficos | Tamaño de la letra, tema, cuadrícula, leyenda, paleta y colores de todos los gráficos, con vista previa. |

![Opciones del programa](img/opciones.png)
