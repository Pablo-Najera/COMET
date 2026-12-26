# Exportar y llevar a COMET

Al exportar cualquier cosa, el programa pregunta dónde guardarla y con qué nombre, y avisa cuando termina. Si se usa COMET desde R, el PDF necesita Chrome o Edge; el programa instalado, no.

## Exportar resultados

En Análisis, **Exportar resultados** guarda en Word, PDF o página web los resultados que hay a la vista. Desmarca los que no quieras. En Word, las tablas se pueden editar.

## Exportar documentos codificados

Al final del panel izquierdo de Documentos. Cada documento sale con sus segmentos en color y, al final, una nota con lo que significa cada color.

![Opciones para exportar los documentos codificados](img/quali-exportar.png)

- Como los códigos suelen compartir el color de su categoría, detrás de cada segmento va también el **nombre del código**.
- En Word, los códigos pueden ir en su lugar como **comentarios al margen**.
- Con **Incluir los memos** se añaden los del documento y sus segmentos.

Donde se solapan varios colores, el PDF y la página web muestran una franja de cada uno. Word no lo permite: el fondo es del segmento más corto y el subrayado, del siguiente.

## Llevar a COMET

![Sección Llevar a COMET, en la pestaña Análisis](img/quali-llevar.png)

Crea una base con una fila por documento o por participante, para describirla o analizarla en COMET. Incluye los atributos, el número de palabras y las medidas que marques de cada código:

| Medida | Cuándo usarla |
|---|---|
| Aparece o no | Para saber en cuántos casos está |
| Número de segmentos | Con textos de longitud parecida |
| Segmentos por 1000 palabras | Con textos de longitud distinta |
| Porcentaje del texto | Para saber cuánto espacio ocupa |

Los códigos con escala dan además las mismas medidas de cada nivel. De cada tipo de relación se cuentan las que parten del caso.

- **Abrir como base nueva** la pone en COMET.
- **Añadir a la base abierta** une por un identificador. Quien no está en QUALIA queda con valores perdidos, no ceros. Al repetir la unión se actualizan las mismas variables.
- **Descargar CSV** la guarda para otros programas.

### Un ejemplo

Con las tres entrevistas codificadas del ejemplo, la base tiene tres filas. Cada variable se llama como su código, con un final que indica la medida:

| participante | curso | edad | físicas_p | físicas_n |
|---|---|---|---|---|
| P001 | Primero | 18 | 1 | 2 |
| P002 | Tercero | 21 | 0 | 0 |
| P003 | Tercero | 22 | 1 | 1 |

`_p` indica si aparece (1) o no (0) y `_n`, cuántos segmentos hay. Con más participantes, se podría comparar en COMET si las manifestaciones físicas aparecen por igual en los dos cursos, con una tabla de contingencia, o añadirlas a una base con cuestionarios de las mismas personas.

> Un 0 significa que no se ha codificado, no que la persona no lo viva: puede que no se le preguntara.
