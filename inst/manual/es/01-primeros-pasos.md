# Primeros pasos

COMET es un programa de análisis estadístico basado en R, con una interfaz de menús. Cada análisis se calcula con R y con paquetes de R contrastados; el programa muestra los resultados en formato APA y puede mostrar la sintaxis de R que los reproduce.

Este capítulo recorre el flujo de trabajo completo: abrir unos datos, hacer un análisis, leer el resultado y guardar el trabajo. Los nombres de cada parte de la ventana (cinta, menú, panel de opciones…) se explican en el capítulo [La interfaz](#cap-interfaz).

## Abrir los datos

Al arrancar, COMET muestra la pantalla de bienvenida, con tres botones:

- **Abrir:** un archivo CSV, TSV o TXT, Excel (.xlsx, .xls) o SPSS (.sav).
- **Ejemplo:** los datos de ejemplo que se usan en este manual.
- **Hoja vacía:** para escribir los datos a mano.

![Pantalla de bienvenida](img/bienvenida.png)

Los datos de ejemplo son 120 participantes de un estudio ficticio de intervención (grupo control y grupo de tratamiento) con medidas de ansiedad antes, después y en el seguimiento, y tres cuestionarios:

| Variables | Contenido |
|---|---|
| `id`, `grupo`, `sexo`, `edad` | Identificador, condición experimental, sexo y edad. |
| `ansiedad_pre`, `ansiedad_post`, `ansiedad_seguimiento` | Ansiedad en los tres momentos (puntuaciones continuas). |
| `satisfaccion` | Satisfacción con la intervención (ordinal: baja, media, alta). |
| `ans1`–`ans6` | Escala de ansiedad, unidimensional (ítems de 1 a 5). |
| `apo1`–`evi4` | Cuestionario de afrontamiento: apoyo social, resolución de problemas y evitación (tres factores correlacionados). |
| `bie_emo1`–`bie_psi4` | Escala de bienestar, con estructura bifactor: un factor general y tres específicos (emocional, social y psicológico). |

Hay algunos valores perdidos, como en unos datos reales, y en `ans4` el código 9 está definido como «no contesta».

## Hacer un análisis

1. Pulsa la pestaña **Análisis** y elige el análisis en un menú de la cinta (por ejemplo, en el menú **Pruebas t**, la **Prueba t para muestras independientes**). También puedes escribir su nombre, o un término como «Welch», en el buscador de la cinta.
2. El análisis se abre en el **panel de opciones**, a la izquierda. Lleva las variables a sus cajas: `ansiedad_post` a **Variables dependientes** y `grupo` a **Variable de agrupación**.
3. El resultado aparece en el **panel de resultados**, a la derecha, en cuanto las opciones obligatorias están completas, y se actualiza con cada cambio.

Si no sabes qué análisis corresponde a tu pregunta, el asistente **¿Qué análisis hago?**, en la cinta, propone los análisis que encajan con tu objetivo y tus variables, y explica por qué los demás no encajan.

## Leer y usar los resultados

Cada análisis produce un **resultado** con tablas, notas y, si se piden, gráficos, en formato APA:

- Las tablas llevan título en cursiva y notas debajo que explican lo necesario para interpretarlas (qué se contrasta, cómo se calcula el tamaño del efecto, qué se ha excluido).
- El botón **Copiar** de cada tabla la copia con su formato, lista para pegar en un procesador de textos.
- La opción **Mostrar el informe APA**, en la sección Especificaciones iniciales, añade al final un párrafo de resultados redactado y las referencias de los procedimientos usados (el software utilizado, con sus citas, aparece siempre en su propio recuadro).

## Guardar el trabajo

En el menú **Archivo**:

- Un **proyecto** es un archivo `.comet` con los datos (con la información de las variables), los análisis con sus opciones y sus resultados y, si lo hay, el análisis cualitativo del módulo [QUALIA](#cap-quali). **Abrir proyecto…** lo recupera tal cual; en el programa instalado, también se abre con doble clic en el archivo.
- **Guardar como…** pregunta dónde guardar el proyecto y con qué nombre.
- **Guardar** (o **Ctrl + S**) guarda los cambios en el archivo del proyecto sin preguntar; si el proyecto todavía no tiene archivo, hace lo mismo que *Guardar como…*. El nombre del proyecto aparece en el título de la ventana.
- Al usar COMET desde R, en un navegador distinto de Edge o Chrome, el proyecto se descarga en la carpeta de descargas.
- Si se cierra la ventana con cambios sin guardar, COMET pregunta antes: **Guardar** guarda el proyecto y cierra, **No guardar** cierra sin guardar y **Cancelar** vuelve al programa. Importar datos no cuenta como cambio, porque ya están en su archivo; sí cuentan los análisis, las opciones y los cambios en los datos.
- **Exportar resultados…** guarda los resultados en un documento. Se elige el formato y qué análisis y gráficos se exportan (todos, por defecto):
  - **Word (.docx):** tablas APA editables, con su número, título y nota; figuras con su número, título y nota; informes APA y referencias. Cada análisis empieza en una página nueva.
  - **PDF:** lo mismo, maquetado en A4 con números de página. El programa instalado lo crea por sí solo; si se usa COMET desde R, hace falta Google Chrome o Microsoft Edge.
  - **Página web (.html):** un único archivo que se abre en cualquier navegador, con los botones de copiar de cada tabla, figura e informe.

Un proyecto guardado con otra versión de COMET se abre recalculando los análisis, para que los resultados correspondan a la versión instalada.
