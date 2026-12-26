# Documents and participants

## Importing

**Import** accepts Word (`.docx`), OpenDocument (`.odt`), PDF, text (`.txt`) and Markdown (`.md`). You can also drop files on the window or use **Paste text**.

Only the text is taken, paragraph by paragraph. In a PDF, QUALIA joins the lines of each paragraph; check the result. A scanned PDF has no text and needs optical character recognition (OCR) first.

### Preparing transcripts

No special format is needed, but three habits save work:

- Start each turn in a **new paragraph**, with the speaker and a colon: `I: How do you feel about it?`, `Lucía: So-so`. QUALIA recognizes these marks to suggest names when pseudonymizing, and to leave the interviewer out of searches and word counts.
- Always use the **same mark** for the same person.
- Use **one document per interview**. If a person has several, their identifier joins them later.

## Status

Each document is *Not coded*, *Transcript checked*, *Being coded* or *Coded*. Creating the first segment moves it to *Being coded*; you make the other changes.

> Status matters: by default, only **Coded** documents enter the results.

## Document details

The **Document details** button opens the name, participant, attributes and memo. The red bin deletes the document with its segments (this can be undone).

![Document details: name, participant, attributes and memo](img/en/quali-datos.png)

**Add attribute** creates a new one, text or number, for all documents. The type matters: a numeric one, such as age, can be filtered by range (18 to 25); a text one, by its values. The × next to the name removes it from all documents.

## Correcting the text

**Edit text** lets you fix errors at any time, even in a coded document: when you save, segments are repositioned.

- What you type inside a segment stays inside; what you add right before or after it stays outside.
- If the change removes all the text of a segment, QUALIA warns you before deleting it.
- If the new text is very different, segments cannot be repositioned: import it as another document.

## Participants

The **participant** is the person's identifier (e.g., P001). Two documents with the same identifier belong to the same person: for example, interviews before and after an intervention.

**Participants**, at the bottom of the left panel, opens a table with all of them and their attributes:

![Participants table with their attributes](img/en/quali-participantes.png)

- What you type applies to all of that person's documents. *(several values)* means their documents have different data.
- You can **paste several cells** copied from Excel or another spreadsheet.
- **Bring from the COMET dataset** copies variables from the open dataset. Choose the identifier variable and those you want. Variables with value labels take the label.

> A document can only have one participant. For a focus group, use an identifier for the group.

## Finding documents

The search box looks at name, participant and attributes. The funnel filters by status and attributes, and lets you sort and group. This only changes what the list shows, not the results.
