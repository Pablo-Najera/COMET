# Documentos y participantes

## Importar

**Importar** admite Word (`.docx`), OpenDocument (`.odt`), PDF, texto (`.txt`) y Markdown (`.md`). También puedes soltar los archivos en la ventana o usar **Pegar texto**.

De cada documento se toma solo el texto, por párrafos. En un PDF, QUALIA une las líneas de cada párrafo; conviene revisarlo. Un PDF escaneado no tiene texto y necesita antes un reconocimiento de texto (OCR).

### Cómo preparar las transcripciones

No hace falta ningún formato especial, pero tres costumbres ahorran trabajo:

- Empieza cada intervención en un **párrafo nuevo**, con quien habla y dos puntos: `E: ¿Cómo lo vives?`, `Lucía: Regular`. QUALIA reconoce esas marcas para proponer los nombres al seudonimizar y para dejar fuera de las búsquedas y del recuento de palabras a quien entrevista.
- Usa siempre la **misma marca** para la misma persona.
- Pon **un documento por entrevista**. Si una persona tiene varias, se unen después con su identificador.

## Estado

Cada documento está *Sin codificar*, con la *Transcripción revisada*, *En codificación* o *Codificado*. Al crear el primer segmento pasa a *En codificación*; los demás cambios los haces tú.

> El estado importa: por defecto, en los resultados solo entran los documentos **Codificados**.

## Datos del documento

El botón **Datos del documento** abre su nombre, el participante, los atributos y el memo. La papelera roja lo elimina con sus segmentos (se puede deshacer).

![Datos del documento: nombre, participante, atributos y memo](img/quali-datos.png)

**Añadir atributo** crea uno nuevo, de texto o de número, para todos los documentos. El tipo importa: con uno numérico, como la edad, se puede filtrar por un intervalo (de 18 a 25); con uno de texto, por sus valores. La × junto al nombre lo quita de todos los documentos.

## Corregir el texto

**Corregir texto** permite arreglar erratas en cualquier momento, también con el documento ya codificado: al guardar, los segmentos se recolocan solos.

- Lo que se escribe dentro de un segmento queda dentro; lo que se añade justo antes o justo después, fuera.
- Si el cambio borra todo el texto de un segmento, QUALIA avisa antes de eliminarlo.
- Si el texto nuevo es muy distinto, no se puede recolocar: impórtalo como otro documento.

## Participantes

El **participante** es el identificador de la persona (p. ej., P001). Si dos documentos llevan el mismo, son de la misma persona: por ejemplo, una entrevista antes y otra después de una intervención.

**Participantes**, al final del panel izquierdo, abre una tabla con todos y sus atributos:

![Tabla de participantes con sus atributos](img/quali-participantes.png)

- Lo que escribes vale para todos los documentos de esa persona. *(varios valores)* indica que sus documentos tienen datos distintos.
- Puedes **pegar varias celdas** copiadas de Excel o de otra hoja de cálculo.
- **Traer de la base de COMET** copia variables de la base abierta. Elige la variable con el identificador y las que quieres traer. Las que tienen etiquetas de valor toman la etiqueta.

> Un documento solo puede tener un participante. En un grupo focal, usa un identificador para el grupo.

## Encontrar documentos

El buscador mira el nombre, el participante y los atributos. El embudo filtra por estado y atributos, y permite ordenar y agrupar. Solo cambia lo que se ve en la lista, no los resultados.
