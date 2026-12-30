# Analysis

![Analysis tab: options on the left and results on the right](img/en/quali-analisis.png)

The options are on the left, in sections that open when you click them, and the results change at once.

At first no analysis is selected: choose the ones you need in **Analyses**.

## What is included

**Documents included** decides what enters the results and the dataset sent to COMET. By default, *Coded* documents. You can filter by status and attributes, and add or remove single documents.

**Count by** only appears if some participant has several documents. *Documents* counts each one; *Participants* counts each person once. If someone mentions the grant in both of their interviews, that is 2 documents and 1 participant.

## What you can ask for

| Analysis | Question |
|---|---|
| Retrieved segments | What exactly do they say? With any of the codes or where all of them coincide |
| Code frequencies | What appears, and in how many documents or participants? |
| Codes by document | What does each one say? |
| Cross table | How do codes combine with each other, with their levels or with attributes? |
| Co-occurrences | Which codes appear together? |
| Code map | How are they connected, in your interpretation, and with what support? |
| Relations between segments | Which relations were drawn in the texts? |
| Document timeline | At what point does each code come up? |
| Codebook | Table of definitions, for an appendix |
| Summary matrix | What does each case say about each topic? |
| Quotes for the report | Which passages illustrate each code? |
| Words | Which words are used, and in what context? |

Press a segment or a word in context to go to its place in the text. Resize figures by **dragging their corner**; the size is kept in the project and when exporting.

## Reading the tables

**Code frequencies.** In the example, *Físicas* (physical) appears in 2 of 3 documents (66.7 %), with 3 segments that take up 7.9 % of the text. These are three different questions: in how many cases it is, how many times and how much space it takes. A category includes the segments of the codes it contains, and counts only once those they share: *Manifestaciones* (signs) has 6, although *Físicas* has 3 and *Cognitivas* 4.

**Cross table.** Choose what goes in the rows and in the columns: codes, levels of a code with a scale or values of an attribute.

![Cross table of the signs of anxiety by their intensity](img/en/quali-cruzada.png)

Here, of the 3 segments of *Físicas*, 2 were coded with high intensity (66.7 %) and 1 with medium. The 4 of *Cognitivas* have one at each level; the fourth has no intensity, which is why the row does not add up to the total. With so few segments you cannot conclude that physical signs are more intense, but the table shows where to read again.

**Co-occurrences.** *In the same segment (or overlapping)* finds topics that go together in what people say; *In the same document*, topics that a person shares even if they mention them at different times.

**Retrieved segments.** *Where all coincide* returns only the passages with all the selected codes: for example, the physical signs of high intensity.

## How it is computed

- **% of text:** coded characters over the total. Overlaps count once.
- **Co-occurrences:** pairs of segments that coincide or overlap.
- **Cross table by segments:** each cell counts the row's segments that coincide or overlap with the column's. That is why a row can add up to more than its total.
- A code and the category that contains it always coincide: they are not crossed.
- **Words:** without stop words (articles, prepositions…), unless you change it. The options also apply to the cloud.

## How to interpret it

Frequencies describe the coding; on their own they do not show how important a topic is. Some approaches, such as reflexive thematic analysis, advise against reporting them as findings (Braun & Clarke, 2021).

Segments from the same person are not independent. To test differences between groups, send the dataset to COMET with the participant as the unit.

## Reference

Braun, V., & Clarke, V. (2021). One size fits all? What counts as quality practice in (reflexive) thematic analysis? *Qualitative Research in Psychology, 18*(3), 328–352. https://doi.org/10.1080/14780887.2020.1769238
