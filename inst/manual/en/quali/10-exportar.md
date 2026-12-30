# Export and send to COMET

Whenever you export something, the program asks where to save it and under what name, and tells you when it is done. When COMET is used from R, PDF requires Chrome or Edge; the installed program does not.

## Export results

In Analysis, **Export results** saves the results on screen as Word, PDF or a web page. Clear those you do not want. In Word, tables can be edited.

## Export coded documents

At the bottom of the left panel in Documents. Each document comes with its segments in color and, at the end, a note explaining each color.

- Codes usually share the color of their category, so the **code name** also follows each segment.
- In Word, codes can go in **margin comments** instead.
- **Include memos** adds those of the document and its segments.

Where several colors overlap, PDF and web pages show a stripe of each. Word cannot do this: the background belongs to the shortest segment and the underline to the next one.

![Options for exporting the coded documents](img/en/quali-exportar.png)

## Send to COMET

![Send to COMET section, in the Analysis tab](img/en/quali-llevar.png)

Creates a dataset with one row per document or participant, to describe or analyze in COMET. It includes the attributes, the number of words and the measures you select for each code:

| Measure | When to use it |
|---|---|
| Present or absent | To know in how many cases it appears |
| Number of segments | With texts of similar length |
| Segments per 1000 words | With texts of different length |
| Percentage of text | To know how much space it takes up |

Codes with a scale also give the same measures for each level. For each relation type, those starting in the case are counted.

- **Open as new data** puts it in COMET.
- **Add to the open data** joins by an identifier. People who are not in QUALIA get missing values, not zeros. Repeating the join updates the same variables.
- **Download CSV** saves it for other programs.

### An example

With the three coded interviews of the example, the data set has three rows. Each variable is named after its code, with an ending that shows the measure:

| participante | curso | edad | físicas_p | físicas_n |
|---|---|---|---|---|
| P001 | Primero | 18 | 1 | 2 |
| P002 | Tercero | 21 | 0 | 0 |
| P003 | Tercero | 22 | 1 | 1 |

`_p` shows whether it appears (1) or not (0), and `_n`, how many segments there are. With more participants, you could check in COMET whether physical signs appear equally in both years, with a contingency table, or add them to a data set with questionnaires from the same people.

> A 0 means that it was not coded, not that the person does not experience it: perhaps they were not asked.
