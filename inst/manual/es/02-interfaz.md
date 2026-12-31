# La interfaz

Cada parte de la ventana de COMET tiene un nombre, que es el mismo en el programa y en todo este manual. Las dos capturas siguientes los numeran; las tablas que las acompañan dicen qué es cada parte.

## Pestañas Análisis y Visualización {#partes-analisis}

![Partes de la ventana en la pestaña Análisis](img/partes-analisis.png)

| Nº | Nombre | Qué es |
|---|---|---|
| 1 | **Barra superior** | La franja oscura de arriba, siempre visible: el logo, el menú Archivo, las pestañas, el manual y las preferencias. |
| 2 | **Menú Archivo** | Proyectos (nuevo, abrir, guardar y guardar como), importar datos, exportar resultados (Word, PDF o página web) y *Acerca de COMET*. |
| 3 | **Pestañas** | *Datos*, *Análisis* y *Visualización*. Cada pestaña tiene su cinta. |
| 4 | **Cinta** | La franja de botones bajo la barra superior. Cambia con la pestaña. |
| 5 | **Menú** | Botón de la cinta que despliega una lista de análisis de la misma familia (por ejemplo, el menú *Pruebas t*). En la pestaña Visualización, los menús despliegan gráficos. |
| 6 | **Próximamente** | Menú en gris con los análisis previstos, que estarán disponibles en próximas versiones. |
| 7 | **Asistente** | *¿Qué análisis hago?* (en Análisis) o *¿Qué gráfico uso?* (en Visualización): propone análisis o gráficos según el objetivo y las variables. |
| 8 | **Módulo** | Una parte de COMET con su propia ventana y su propio manual, separada de los análisis por dos rayas: **QUALIA**, para el análisis cualitativo. El botón está en amarillo si el proyecto abierto lo usa. |
| 9 | **Buscador** | Encuentra un análisis o un gráfico por su nombre o por términos relacionados. |
| 10 | **Deshacer, Rehacer y Guardar** | Deshacen o repiten lo último hecho en COMET (Ctrl + Z y Ctrl + Y) y guardan el proyecto (Ctrl + S). A su izquierda, con la ventana de QUALIA abierta, está el botón para ir a ella. |
| 11 | **Manual** | Abre la ventana de este manual. La ventana no bloquea el programa: se puede leer mientras se eligen las opciones, moverla por su barra superior, cambiar su tamaño por los bordes y maximizarla con doble clic en la barra. |
| 12 | **Preferencias** | Opciones generales del programa: idioma, decimales, letras, tema, estilo de los gráficos… |
| 13 | **Panel de opciones** | A la izquierda: los análisis abiertos, uno debajo de otro, con sus opciones. |
| 14 | **Cabecera del análisis** | Título del análisis en el panel de opciones, con los botones del manual, duplicar y eliminar. El **análisis activo** es el que está desplegado, marcado con una barra amarilla. |
| 15 | **Lista de variables** | A la izquierda de las cajas: las variables de los datos (sus nombres; la descripción, al pasar el ratón), para llevarlas a las cajas. Las que ya están en alguna caja salen en gris. |
| 16 | **Caja de variables** | A la derecha de la lista: donde se ponen las variables de un papel concreto (por ejemplo, *Variables dependientes*). Las variables se apilan una debajo de otra y la caja crece. |
| 17 | **Sección** | Cada bloque plegable de opciones del análisis (*Especificaciones iniciales*, *Hipótesis*…). |
| 18 | **Panel de resultados** | A la derecha: los resultados de todos los análisis abiertos, como un único documento. |
| 19 | **Resultado** | Lo que produce un análisis: sus tablas, notas, gráficos e informe APA. |
| 20 | **Tabla** | Cada tabla del resultado, con su título, sus notas y el botón *Copiar*. |

Dos distinciones que conviene tener presentes:

- **Preferencias** son las opciones generales del programa (rueda dentada de la barra superior). **Opciones del análisis** son las de cada análisis, en el panel de opciones.
- Un **análisis** es un procedimiento de un menú (por ejemplo, la *Prueba t para muestras independientes*). Un **análisis abierto** es cada uso de ese procedimiento en el panel de opciones; se pueden abrir varios del mismo tipo, con opciones distintas. En la pestaña Visualización, lo equivalente son los **gráficos**.

## Pestaña Datos {#partes-datos}

![Partes de la ventana en la pestaña Datos](img/partes-datos.png)

| Nº | Nombre | Qué es |
|---|---|---|
| 1 | **Cinta** de Datos | Botones para abrir datos, añadir variables y casos, mostrar etiquetas, calcular, transformar, filtrar, segmentar, ponderar, reestructurar y combinar. |
| 2 | **Hoja de datos** | Un caso por fila y una variable por columna. |
| 3 | **Cabecera de columna** | Nombre de la variable, con el icono de su nivel de medida. Al pulsarla se selecciona la variable. |
| 4 | **Número de caso** | Número de fila. |
| 5 | **Panel de variable** | Información de la variable seleccionada: nombre, descripción, nivel de medida, etiquetas, perdidos… |
| 6 | **Barra de estado** | Nombre de los datos, número de casos y de variables y, si los hay, el filtro, la segmentación y la ponderación (al pulsarlos se abre su ventana). A la derecha, la versión de COMET, que abre *Acerca de COMET*. Se ve en las tres pestañas. |

Los botones *Calcular*, *Transformar* y *Filtrar* abren **ventanas** (la ventana Calcular, la ventana Filtrar…), que se cierran con *Aceptar* o *Cancelar*.

## Deshacer y rehacer {#deshacer}

**Deshacer** quita el último cambio hecho en COMET y **Rehacer** lo repite: celdas y variables, casos, filtros, análisis añadidos o eliminados, su orden, sus opciones y lo hecho en el diagrama de SEM. Guarda hasta 100 pasos. El historial empieza de nuevo al abrir otros datos u otro proyecto, y se pierde al cerrar COMET. QUALIA tiene su propio historial, en su ventana.

Con el cursor en un cuadro de texto escrito, Ctrl + Z deshace solo lo escrito en ese cuadro.

| Acción | Windows y Linux | Mac |
|---|---|---|
| Deshacer | Ctrl + Z | ⌘Z |
| Rehacer | Ctrl + Y | ⇧⌘Z |
| Guardar proyecto | Ctrl + S | ⌘S |

## La cinta y los menús

En la pestaña Análisis, cada menú reúne una familia de análisis: Descriptivos, Frecuencias, Pruebas t, ANOVA, Regresión, Modelos mixtos, Psicometría y SEM. Un menú con un solo análisis (Descriptivos, Modelos mixtos o SEM) lo abre directamente. Los análisis previstos están en el menú **Próximamente**, en gris: Clasificación, Agrupación, Meta-análisis, TRI, MDC (modelos de diagnóstico cognitivo), Caso único y Modelos de estado-espacio.

Al final de la cinta, tras dos rayas, está **QUALIA**. No es un análisis más, sino un **módulo**: se abre en su propia ventana y tiene su propio manual (véase el capítulo [QUALIA](#cap-quali)).

El buscador encuentra los análisis por su nombre y por términos relacionados: por ejemplo, «Brown-Forsythe» lleva a la prueba t para muestras independientes y al ANOVA, y «omega» al análisis de ítems y escalas y al análisis factorial.

## El panel de opciones

Al elegir un análisis en un menú, se abre en el panel de opciones y pasa a ser el análisis activo. Pulsar la cabecera de otro análisis, o su resultado, lo convierte en el activo. Las cabeceras se pueden arrastrar para cambiar el orden de los análisis, que es también el orden de sus resultados.

El botón «« de la cabecera **Opciones** repliega el panel para dejar todo el espacio a los resultados (como en jamovi). Queda una franja a la izquierda con el icono del menú de cada análisis abierto; al pasar el ratón se ve su nombre. Pulsar un icono, o el botón »», vuelve a desplegar el panel (con ese análisis abierto). COMET recuerda si el panel estaba replegado.

![Panel de opciones replegado](img/panel-replegado.png)

Las opciones del análisis se agrupan en **secciones**, que aparecen plegadas salvo *Variables*. Las secciones son las mismas en todos los análisis, aunque cada uno usa solo las que necesita:

| Sección | Contenido |
|---|---|
| Variables | Las cajas de variables del análisis. |
| Especificaciones iniciales | Valores perdidos, nivel de confianza, tablas descriptivas e informe APA. |
| Hipótesis | Hipótesis alternativa y valores de prueba. |
| Supuestos | Comprobación de supuestos y pruebas alternativas. |
| Tamaños del efecto | Índices del tamaño del efecto y sus intervalos de confianza. |
| Opciones avanzadas | Cálculo de los *p* exactos y otras opciones poco habituales. |
| Gráficos | Gráficos del análisis. |
| Guardar | Variables que el análisis añade a los datos (puntuaciones, residuos…). |

Dentro de una sección, las opciones pueden estar en **grupos** con título (por ejemplo, *Comprobación* y *Pruebas* en Supuestos). Algunas opciones solo aparecen cuando tienen sentido: el centro de la prueba de Levene, por ejemplo, solo se muestra si la prueba de Levene está marcada. El icono **?** junto a una opción explica qué hace.

### Elegir las variables

Las variables se llevan a sus cajas de dos formas:

- Escribiendo o eligiendo en la propia caja. Las variables ya elegidas siguen en la lista desplegable, marcadas: se pueden ir pulsando varias seguidas, y pulsar otra vez una elegida la quita.
- Con la lista de variables, a la izquierda de las cajas (como en jamovi y JASP), que permite seleccionar varias a la vez (Ctrl o Cmd y Mayús, como en un explorador de archivos; Ctrl + A, todas) y llevarlas a una caja arrastrándolas o con la flecha que hay junto a cada caja. Con doble clic, una variable va a la primera caja que la admite.

La lista y las cajas ocupan el mismo ancho. El panel de opciones se abre con unos 460 píxeles; se puede ensanchar o estrechar arrastrando su borde (doble clic: ancho inicial). Si se estrecha mucho, la lista pasa encima de las cajas.

Cada caja admite solo variables de determinados niveles de medida, indicados con iconos junto a su nombre. Si se intenta llevar una variable que no admite, la lista lo indica.

![Lista de variables y cajas](img/lista-variables.png)

**Grupos de ítems** (subescalas, factores del análisis factorial, variables latentes de SEM): cada grupo tiene un nombre y sus ítems.
- Arriba están los ítems **sin asignar**: se marcan con un clic (con Ctrl, varios; con Mayús, un rango) y se arrastran a un grupo, o se pulsa la flecha ↓ de un grupo para añadir allí los marcados.
- Desde la lista de variables también se puede arrastrar a un grupo.
- Soltar en **«Suelta aquí para crear uno nuevo»** crea un grupo con los ítems soltados.
- Entre grupos, arrastrar **mueve** los ítems; con Ctrl pulsado al soltar, los **copia** (un ítem puede estar en varios grupos). Dentro de un grupo, Ctrl + clic marca varios; **Supr** los quita, y arrastrarlos a «Sin asignar» también.
- **Agrupar por nombre** crea un grupo por cada prefijo común de los ítems sin asignar (apo1, apo2… → «apo»).
- En la lista de variables, cada ítem muestra la letra de su grupo.

## El panel de resultados

Los resultados de todos los análisis abiertos forman un único documento, en el orden del panel de opciones. En cada resultado:

- **El título** se puede cambiar pulsando justo sobre el nombre.
- **Copiar, duplicar y eliminar:** con los botones del resultado o con el botón derecho del ratón. *Copiar* copia una tabla o un gráfico con su formato, listo para pegar en un procesador de textos.
- **Plegar:** pulsar en la cabecera, fuera del nombre, pliega o despliega el resultado, como en el panel de opciones. La flecha de la derecha hace lo mismo. Si el resultado está plegado, pulsar su análisis en el panel de opciones despliega los dos.
- **Software utilizado:** al final de cada análisis, un recuadro con COMET, R y los paquetes de R con los que se ha calculado, su versión, lo que aporta cada uno y su cita. COMET existe gracias a esos paquetes: si publicas los resultados, cita COMET y los paquetes. «Copiar las citas» las copia con formato.

Al abrir un análisis o un gráfico nuevo, el panel de resultados va directamente a él. Cuando cambian otros resultados (porque se recalculan), lo que se está viendo no se mueve. Los resultados se pueden exportar a Word, PDF o página web desde el menú Archivo (véase [Primeros pasos](#cap-primeros-pasos)).

Si cambian los datos (se corrige un valor, se recalcula una variable o se aplica un filtro), los análisis afectados se vuelven a calcular. Mientras un análisis se calcula, su resultado lo indica y el cálculo se puede cancelar.

## Preferencias {#preferencias}

La rueda dentada de la barra superior abre las preferencias. Se aplican al momento y se recuerdan entre sesiones.

| Preferencia | Efecto |
|---|---|
| Idioma del programa | Español o inglés. El manual se muestra en el idioma del programa. |
| Idioma de los resultados y gráficos | Puede ser distinto del idioma del programa. |
| Formato de publicación | APA 7 (por defecto; ciencias sociales y educación), AMA 11 (medicina y ciencias de la salud) o Chicago autor-fecha (sociología, economía, humanidades). Cambia los números (APA y Chicago quitan el cero inicial de los valores que no pasan de 1, como *p* o *r*; AMA, solo en las probabilidades, y escribe *P* con mayúscula), las tablas (AMA y Chicago: «Tabla 1. Título»), las figuras (AMA y Chicago: el título debajo), las notas y las referencias (AMA: numeradas, al estilo Vancouver; Chicago: autor-fecha). |
| Separador decimal | Punto (APA) o coma. |
| Decimales y decimales de los valores *p* | Decimales con que se muestran los estadísticos (2 por defecto) y los *p* (3 por defecto). |
| Tema | Claro u oscuro. En el tema oscuro, los gráficos se muestran sobre fondo blanco, como se exportan. |
| Letra del programa | IBM Plex Sans, Atkinson Hyperlegible (diseñada para facilitar la lectura), Source Sans 3 o la del sistema. |
| Letra de los resultados y gráficos | La de las tablas, las notas y los gráficos. Los títulos de los resultados y el informe APA van siempre con serifa. |
| Zoom | Tamaño de toda la interfaz. |
| Mostrar la sintaxis de R de cada análisis | Añade a cada resultado el código de R que lo reproduce. |
| Actualizar los resultados automáticamente | Si se desactiva, cada análisis se calcula al pulsar *Actualizar*; útil con bases de datos grandes o análisis lentos. |
| Estilo de los gráficos | Tamaño de la letra, tema, cuadrícula, leyenda, paleta y colores de todos los gráficos, con vista previa (capítulo [Visualización](#cap-visualizacion)). |

![Preferencias](img/preferencias.png)
