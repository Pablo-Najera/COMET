# Export and send to COMET

Whenever you export something, the program asks where to save it and under what name, and tells you when it is done. When COMET is used from R, PDF requires Chrome or Edge; the installed program does not.

## Export results

In Analysis, **Export results** saves the results on screen as Word, PDF or a web page. Clear those you do not want. In Word, tables can be edited.

## Export coded documents

At the bottom of the left panel in Documents. Each document comes with its segments in colour and, at the end, a note explaining each colour.

- Codes usually share the colour of their category, so the **code name** also follows each segment.
- In Word, codes can go in **margin comments** instead.
- **Include memos** adds those of the document and its segments.

Where several colours overlap, PDF and web pages show a stripe of each. Word cannot do this: the background belongs to the shortest segment and the underline to the next one.

## Send to COMET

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
