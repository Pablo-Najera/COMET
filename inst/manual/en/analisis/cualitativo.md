# Qualitative analysis

The **Qualitative** button on the Analyses ribbon opens another COMET window for interviews, diaries, focus groups or other texts. Use it to code documents, organize the codebook, explore the results and take the information to the data sheet.

Both windows share the project: when you save, the `.comet` file includes the documents and the coding. Save from the main window the first time; after that, **Ctrl + S** also works in the qualitative window. If COMET closes without saving, it offers to recover the work the next time it opens.

> The `.comet` file contains the full texts. If they include personal data, use **Pseudonymize** before sharing the project. COMET sends nothing outside the computer.

## Terms

| Term | What it is |
|---|---|
| Segment | A piece of text with one or more codes |
| Code | A label that summarizes what a segment says |
| Category | A code that contains other codes |
| Scaled code | A code with ordered levels (e.g., low, medium or high intensity) |
| Attribute | A fact about the document or participant (age, group, site) |
| Memo | The researcher's note on a segment, code, document or project |
| Relation between segments | A link between two parts of the text, with a type (e.g., “causes”). It is the evidence |
| Relation between codes | An arrow on the map. It is the researcher's interpretation |

## Documents

**Import** accepts Word (`.docx`), OpenDocument (`.odt`), PDF, text (`.txt`) and Markdown (`.md`). You can also drop files on the window or paste a text. Only the text is taken from each document, by paragraphs. In a PDF, COMET joins the lines of each paragraph; check the result. A scanned PDF has no text and needs text recognition (OCR) first.

Each document has a status: *Not coded*, *Transcript checked*, *Being coded* or *Coded*. The first segment changes it to *Being coded*; the researcher makes the other changes. The status matters in the results: by default, only coded documents are included.

**Document details** holds the participant, the attributes and the memo. **Edit text** is available only while the document has no segments, so that they stay in place.

The search box finds documents by name, participant or attributes. The funnel button opens the filters by status and attribute (numeric ones by range), and lets you sort and group the list. This changes only what you see, not the results.

### Coding

Select a piece of text with the mouse. In the pop-up, type to find a code or create one and press Enter. You can also click a code in the right-hand panel or, with the box empty, press its number (1 to 9). **In vivo** creates a code from the words of the text.

A segment can have several codes and overlap with others. Click it to edit its codes, level, memo and relations. **Delete** removes it and **Ctrl + Z** undoes any change.

### Relating

In **Relate** mode, drag from one segment to another and choose the relation type. If it is far away or in another document, click the first and then the second. Relations between documents are shown with an icon. If a segment has several codes, you can say which one the relation refers to; otherwise it counts for all of them, except the scaled ones.

### Pseudonymize

COMET suggests speakers, proper names, emails, phone numbers and identity documents. Review the list, choose labels or fictitious names and add any missing terms. They are replaced in the documents, attributes, codes and memos, and the segments stay in place.

- The key table is downloaded separately and is not saved in the project.
- The files you imported and earlier copies of the project still contain the original data.
- It is an aid, not a guarantee: it does not detect people recognizable from the context.

## Codes

The tree shows the codebook. Drag a code to sort it or put it in a category. Its card holds the definition, when to use it and when not to, an example, the scale and all its segments. **Merge with** moves its segments to another code. **Split** shares its segments out among new codes: the original becomes a category and keeps those you leave out.

### Map

Check the codes you want on the map. Place them in **Move** mode and, in **Relate** mode, drag from one to another to draw an arrow. The number next to the type is its support: the relations of the same type between segments with those codes (or the codes they contain). Click the arrow to read them, change the type or write a memo.

**Relation types** manages the types, directed or two-way.

## Analysis

**Documents included** decides what goes into the results and the data sent to COMET. By default, the coded ones; you can filter by status and attributes, and add or remove single documents.

| Analysis | Question |
|---|---|
| Retrieved segments | What do they say exactly? With any of the codes or where all coincide |
| Code frequencies | What appears, and in how many documents or participants? |
| Codes by document | What does each one say? |
| Cross table | How do codes combine with each other, with their levels or with the attributes? |
| Co-occurrences | Which codes appear together? |
| Code map | How are they connected, according to the researcher, and what support does each relation have? |
| Relations between segments | Which relations have been drawn in the texts? |
| Document timeline | When does each code come up? |
| Codebook | Table of definitions for an appendix |
| Most frequent words, word cloud and word in context | Which words are used, and how? |

Co-occurrences count the pairs of segments that coincide or overlap.

In the cross table, rows and columns can be the selected codes, those in a category, the levels of a scaled code or the values of an attribute. It counts segments, documents or participants. By segments, each cell counts those of the row that coincide or overlap with those of the column.

Frequencies describe the coding; on their own they do not show how important a theme is. Some approaches, such as reflexive thematic analysis, advise against reporting them as results (Braun & Clarke, 2021).

## Send to COMET

Creates a data set with one row per document or participant. It includes the attributes, the number of words and the chosen measures of each code: presence, number of segments, segments per 1000 words and percentage of the text. Scaled codes also give the same measures for each level. For each relation type, it counts those that start from the segments of the case.

The data open as a new data set or are added to the open one, by an identifier. Repeating the merge updates the same variables.

- It uses the documents chosen in **Documents included**. When merged with other data, the remaining cases have missing values, not zeros.
- If the texts differ a lot in length, use the segments per 1000 words.
- To test differences, use the participant as the unit: segments from the same person are not independent.

## Reference

Braun, V., & Clarke, V. (2021). One size fits all? What counts as quality practice in (reflexive) thematic analysis? *Qualitative Research in Psychology, 18*(3), 328–352. https://doi.org/10.1080/14780887.2020.1769238
