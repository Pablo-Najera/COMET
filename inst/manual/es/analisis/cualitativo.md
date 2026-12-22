# Análisis cualitativo

El botón **Cualitativo** de la cinta de Análisis abre otra ventana de COMET para analizar entrevistas, diarios, grupos focales u otros textos. Sirve para codificar los documentos, organizar el libro de códigos, explorar los resultados y llevar la información a la hoja de datos.

Las dos ventanas comparten el proyecto: al guardar, el archivo `.comet` incluye los documentos y la codificación. La primera vez se guarda desde la ventana principal; después, también con **Ctrl + S** en la cualitativa. Si COMET se cierra sin guardar, al volver a abrirlo ofrece recuperar el trabajo.

> El archivo `.comet` contiene los textos completos. Si tienen datos personales, usa **Seudonimizar** antes de compartir el proyecto. COMET no envía nada fuera del ordenador.

## Términos

| Término | Qué es |
|---|---|
| Segmento | Fragmento de texto con uno o más códigos |
| Código | Etiqueta que resume lo que dice un segmento |
| Categoría | Código que contiene otros códigos |
| Código con escala | Código con niveles ordenados (p. ej., intensidad baja, media o alta) |
| Atributo | Dato del documento o del participante (edad, grupo, centro) |
| Memo | Nota del investigador sobre un segmento, un código, un documento o el proyecto |
| Relación entre segmentos | Vínculo entre dos partes del texto, con un tipo (p. ej., «provoca»). Es la evidencia |
| Relación entre códigos | Flecha del mapa. Es la interpretación del investigador |

## Documentos

**Importar** admite Word (`.docx`), OpenDocument (`.odt`), PDF, texto (`.txt`) y Markdown (`.md`). También se pueden soltar los archivos en la ventana o pegar un texto. De cada documento se toma solo el texto, por párrafos. En un PDF, COMET une las líneas de cada párrafo; conviene revisarlo. Un PDF escaneado no tiene texto y necesita antes un reconocimiento de texto (OCR).

Cada documento tiene un estado: *Sin codificar*, *Transcripción revisada*, *En codificación* o *Codificado*. Al crear el primer segmento pasa a *En codificación*; los demás cambios los hace el investigador. El estado importa en los resultados: por defecto, solo entran los documentos codificados.

En **Datos del documento** están el participante, los atributos y el memo. **Corregir texto** solo está disponible mientras el documento no tiene segmentos, para que no se descoloquen.

El buscador encuentra documentos por su nombre, participante o atributos. El botón del embudo abre los filtros por estado y atributo (en los numéricos, por un rango), y permite ordenar y agrupar la lista. Aquí solo cambia lo que se ve, no los resultados.

### Codificar

Selecciona un fragmento con el ratón. En la ventana que aparece, escribe para buscar un código o crear uno nuevo y pulsa Intro. También puedes pulsar un código del panel de la derecha o, con el cuadro vacío, su número (1 a 9). **En vivo** crea un código con las propias palabras del texto.

Un segmento puede tener varios códigos y solaparse con otros. Al pulsarlo se editan sus códigos, su nivel, su memo y sus relaciones. **Supr** lo elimina y **Ctrl + Z** deshace cualquier cambio.

### Relacionar

En el modo **Relacionar**, arrastra de un segmento a otro y elige el tipo de relación. Si está lejos o en otro documento, pulsa el primero y después el segundo. Las relaciones entre documentos se indican con un icono. Si un segmento tiene varios códigos, puedes indicar a cuál se refiere la relación; si no, cuenta para todos, salvo los que tienen escala.

### Seudonimizar

COMET propone interlocutores, nombres propios, correos, teléfonos y documentos de identidad. Revisa la lista, elige etiquetas o nombres ficticios y añade los términos que falten. Se sustituyen en los documentos, atributos, códigos y memos, y los segmentos siguen en su sitio.

- La tabla de equivalencias se descarga aparte y no se guarda en el proyecto.
- Los archivos que importaste y las copias anteriores del proyecto siguen teniendo los datos originales.
- Es una ayuda, no una garantía: no detecta a quien se reconoce por el contexto.

## Códigos

El árbol muestra el libro de códigos. Arrastra un código para ordenarlo o meterlo en una categoría. La ficha recoge su definición, cuándo se usa y cuándo no, un ejemplo, la escala y todos sus segmentos. **Fusionar con** pasa los segmentos a otro código. **Dividir** reparte los segmentos entre códigos nuevos: el original queda como categoría, con los que no repartas.

### Mapa

Marca los códigos que quieres en el mapa. En el modo **Mover** se colocan y en el modo **Relacionar** se arrastra de uno a otro para dibujar una flecha. El número junto al tipo es su respaldo: las relaciones del mismo tipo entre segmentos con esos códigos (o los que contienen). Pulsa la flecha para leerlas, cambiar el tipo o escribir un memo.

En **Tipos de relación** se gestionan los tipos, direccionales o bidireccionales.

## Análisis

**Documentos que se incluyen** decide qué entra en los resultados y en la base que se lleva a COMET. Por defecto, los codificados; se puede filtrar por estado y atributos, y añadir o quitar documentos sueltos.

| Análisis | Pregunta |
|---|---|
| Segmentos recuperados | ¿Qué dicen exactamente? Con cualquiera de los códigos o donde coinciden todos |
| Frecuencia de los códigos | ¿Qué aparece y en cuántos documentos o participantes? |
| Códigos por documento | ¿Qué dice cada uno? |
| Tabla cruzada | ¿Cómo se combinan los códigos entre sí, con sus niveles o con los atributos? |
| Coocurrencias | ¿Qué códigos aparecen juntos? |
| Mapa de códigos | ¿Cómo se conectan, según el investigador, y qué respaldo tiene cada relación? |
| Relaciones entre segmentos | ¿Qué relaciones se han dibujado en los textos? |
| Línea de los documentos | ¿En qué momento sale cada código? |
| Libro de códigos | Tabla de definiciones para un anexo |
| Palabras más frecuentes, nube y palabra en contexto | ¿Qué palabras se usan y cómo? |

Las coocurrencias cuentan los pares de segmentos que coinciden o se solapan.

En la tabla cruzada, las filas y las columnas pueden ser los códigos marcados, los de una categoría, los niveles de un código con escala o los valores de un atributo. Se cuentan segmentos, documentos o participantes. Por segmentos, cada celda cuenta los de la fila que coinciden o se solapan con los de la columna.

Las frecuencias describen la codificación; no indican por sí solas la importancia de un tema. En algunos enfoques, como el análisis temático reflexivo, no se recomienda darlas como resultado (Braun y Clarke, 2021).

## Llevar a COMET

Crea una base con una fila por documento o participante. Incluye los atributos, el número de palabras y las medidas elegidas de cada código: si aparece, número de segmentos, segmentos por 1000 palabras y porcentaje del texto. Los códigos con escala dan además las mismas medidas de cada nivel. De cada tipo de relación se cuentan las que parten de los segmentos del caso.

La base se abre como nueva o se añade a la que esté abierta, por un identificador. Al repetir la unión se actualizan las mismas variables.

- Entran los documentos elegidos en **Documentos que se incluyen**. Al unir con otra base, los demás casos tienen valores perdidos, no ceros.
- Con textos de longitud muy distinta, usa los segmentos por 1000 palabras.
- Para contrastar diferencias, usa el participante como unidad: los segmentos de una misma persona no son independientes.

## Referencia

Braun, V., y Clarke, V. (2021). One size fits all? What counts as quality practice in (reflexive) thematic analysis? *Qualitative Research in Psychology, 18*(3), 328–352. https://doi.org/10.1080/14780887.2020.1769238
