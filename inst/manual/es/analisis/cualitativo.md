# Análisis cualitativo

El botón **Cualitativo** de la cinta de Análisis abre otra ventana de COMET para analizar entrevistas, diarios, grupos focales u otros textos. Sirve para codificar los documentos, organizar el libro de códigos, explorar los resultados y llevar la información a la hoja de datos.

Las dos ventanas comparten el proyecto: al guardar, el archivo `.comet` incluye los documentos y la codificación. La primera vez se guarda desde la ventana principal; después, también con **Ctrl + S** en la cualitativa. Si COMET se cierra sin guardar, al volver a abrirlo ofrece recuperar el trabajo.

> El archivo `.comet` contiene los textos completos. Si tienen datos personales, seudonimízalos antes de importarlos o de compartir el proyecto. COMET no envía nada fuera del ordenador.

## Términos

| Término | Qué es |
|---|---|
| Segmento | Fragmento de texto con uno o más códigos |
| Código | Etiqueta que resume lo que dice un segmento |
| Categoría | Código que contiene otros códigos |
| Código con escala | Código con niveles ordenados (p. ej., intensidad baja, media o alta) |
| Atributo | Dato del documento o del participante (edad, grupo, centro) |
| Memo | Nota del investigador sobre un segmento, un código, un documento o el proyecto |
| Relación | Vínculo entre dos segmentos, con un tipo (p. ej., «provoca») |

## Documentos

**Importar** admite Word (`.docx`), OpenDocument (`.odt`), PDF, texto (`.txt`) y Markdown (`.md`). También se pueden soltar los archivos en la ventana o pegar un texto. De cada documento se toma solo el texto, por párrafos. En un PDF, COMET une las líneas de cada párrafo; conviene revisarlo. Un PDF escaneado no tiene texto y necesita antes un reconocimiento de texto (OCR).

Cada documento tiene un estado: *Sin codificar*, *Transcripción revisada*, *En codificación* o *Codificado*. Al crear el primer segmento pasa a *En codificación*; los demás cambios los hace el investigador. El estado importa en los resultados: solo entran los documentos en codificación o codificados.

En **Datos del documento** están el participante, los atributos y el memo. **Corregir texto** solo está disponible mientras el documento no tiene segmentos, para que no se descoloquen.

### Codificar

Selecciona un fragmento con el ratón. En la ventana que aparece, escribe para buscar un código o crear uno nuevo y pulsa Intro. También puedes pulsar un código del panel de la derecha o, con el cuadro vacío, su número (1 a 9). **En vivo** crea un código con las propias palabras del texto.

Un segmento puede tener varios códigos y solaparse con otros. Al pulsarlo se editan sus códigos, su nivel, su memo y sus relaciones. **Supr** lo elimina y **Ctrl + Z** deshace cualquier cambio.

### Relacionar

En el modo **Relacionar**, arrastra de un segmento a otro y elige el tipo de relación. Si está lejos o en otro documento, pulsa el primero y después el segundo. Las relaciones entre documentos se indican con un icono.

## Códigos

El árbol muestra el libro de códigos. Arrastra un código para ordenarlo o meterlo en una categoría. La ficha recoge su definición, cuándo se usa y cuándo no, un ejemplo, la escala y todos sus segmentos. **Fusionar con** pasa los segmentos a otro código.

En **Tipos de relación** se gestionan los tipos, direccionales o bidireccionales.

## Análisis

| Análisis | Pregunta |
|---|---|
| Segmentos recuperados | ¿Qué dicen exactamente? Con cualquiera de los códigos o donde coinciden todos |
| Frecuencia de los códigos | ¿Qué aparece y en cuántos documentos o participantes? |
| Códigos por documento | ¿Qué dice cada uno? |
| Comparar grupos | ¿Hablan de lo mismo los grupos de un atributo? |
| Coocurrencias | ¿Qué códigos aparecen juntos? |
| Relaciones entre códigos | ¿Cómo se conectan? |
| Línea de los documentos | ¿En qué momento sale cada código? |
| Libro de códigos | Tabla de definiciones para un anexo |
| Palabras más frecuentes, nube y palabra en contexto | ¿Qué palabras se usan y cómo? |

Las coocurrencias cuentan los pares de segmentos que coinciden o se solapan. Una relación entre dos segmentos cuenta para cada par de códigos, uno de cada segmento.

Las frecuencias describen la codificación; no indican por sí solas la importancia de un tema. En algunos enfoques, como el análisis temático reflexivo, no se recomienda darlas como resultado (Braun y Clarke, 2021).

## Llevar a COMET

Crea una base con una fila por documento o participante. Incluye los atributos, el número de palabras y las medidas elegidas de cada código: si aparece, número de segmentos, segmentos por 1000 palabras y porcentaje del texto. Los códigos con escala dan además su nivel medio. De cada tipo de relación se cuentan las que parten de los segmentos del caso.

La base se abre como nueva o se añade a la que esté abierta, por un identificador. Al repetir la unión se actualizan las mismas variables.

- Los documentos que no están *Codificados* tienen valores perdidos, no ceros.
- Con textos de longitud muy distinta, usa los segmentos por 1000 palabras.
- Para contrastar diferencias, usa el participante como unidad: los segmentos de una misma persona no son independientes.

## Referencia

Braun, V., y Clarke, V. (2021). One size fits all? What counts as quality practice in (reflexive) thematic analysis? *Qualitative Research in Psychology, 18*(3), 328–352. https://doi.org/10.1080/14780887.2020.1769238
