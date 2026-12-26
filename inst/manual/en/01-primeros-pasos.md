# Getting started

COMET is a statistical analysis program based on R, with a menu interface. Each analysis is computed with R and with well-tested R packages; the program shows the results in APA format and can show the R syntax that reproduces them.

This chapter walks through the whole workflow: opening some data, running an analysis, reading the result and saving the work. The names of each part of the window (ribbon, menu, options panel…) are explained in the chapter [The interface](#cap-interfaz).

## Opening the data

When it starts, COMET shows the welcome screen, with three buttons:

- **Open:** a CSV, TSV or TXT file, Excel (.xlsx, .xls) or SPSS (.sav).
- **Example:** the example data used in this manual.
- **Blank sheet:** to type the data by hand.

![Welcome screen](img/en/bienvenida.png)

The example data are 120 participants from a fictitious intervention study (control group and treatment group) with anxiety measured before, after and at follow-up, and three questionnaires:

| Variables | Content |
|---|---|
| `id`, `grupo`, `sexo`, `edad` | Identifier, experimental condition, sex and age. |
| `ansiedad_pre`, `ansiedad_post`, `ansiedad_seguimiento` | Anxiety at the three time points (continuous scores). |
| `satisfaccion` | Satisfaction with the intervention (ordinal: low, medium, high). |
| `ans1`–`ans6` | Anxiety scale, unidimensional (items from 1 to 5). |
| `apo1`–`evi4` | Coping questionnaire: social support, problem solving and avoidance (three correlated factors). |
| `bie_emo1`–`bie_psi4` | Well-being scale, with a bifactor structure: a general factor and three specific ones (emotional, social and psychological). |

The variable names are in Spanish because the example data come from a Spanish study. There are some missing values, as in real data, and in `ans4` the code 9 is defined as "no answer".

## Running an analysis

1. Click the **Analyses** tab and choose the analysis from a ribbon menu (for example, in the **T-tests** menu, the **Independent samples t-test**). You can also type its name, or a term such as "Welch", in the ribbon's search box.
2. The analysis opens in the **options panel**, on the left. Move the variables to their boxes: `ansiedad_post` to **Dependent variables** and `grupo` to **Grouping variable**.
3. The result appears in the **results panel**, on the right, as soon as the required options are complete, and it is updated with every change.

If you do not know which analysis fits your question, the **Which analysis?** assistant, in the ribbon, suggests the analyses that fit your goal and your variables, and explains why the others do not.

## Reading and using the results

Each analysis produces a **result** with tables, notes and, if requested, plots, in APA format:

- Tables have an italic title and notes below that explain what is needed to interpret them (what is tested, how the effect size is computed, what has been excluded).
- The **Copy** button of each table copies it with its formatting, ready to paste into a word processor.
- The option **Show the APA report (with the references)**, in the Initial specifications section, adds at the end a written results paragraph and the references of the procedures used (the software used, with its citations, always appears in its own box).

## Saving the work

In the **File** menu:

- A **project** is a `.comet` file with the data (with the information about the variables), the analyses with their options and their results and, if there is one, the qualitative analysis of the [QUALIA](#cap-quali) module. **Open project…** restores it as it was; in the installed program, it also opens by double-clicking the file.
- **Save as…** asks where to save the project and under what name.
- **Save** (or **Ctrl + S**) saves the changes to the project file without asking; if the project does not have a file yet, it does the same as *Save as…*. The project name appears in the window title.
- When COMET is used from R, in a browser other than Edge or Chrome, the project is downloaded to the downloads folder.
- If the window is closed with unsaved changes, COMET asks first: **Save** saves the project and closes, **Don't save** closes without saving, and **Cancel** goes back to the program. Importing data does not count as a change, because the data are already in their file; analyses, options and changes to the data do.
- **Export results…** saves the results in a document. You choose the format and which analyses and plots are exported (all of them, by default):
  - **Word (.docx):** editable APA tables, with their number, title and note; figures with their number, title and note; APA reports and references. Each analysis starts on a new page.
  - **PDF:** the same, laid out on A4 with page numbers. The installed program creates it on its own; when COMET is used from R, Google Chrome or Microsoft Edge is needed.
  - **Web page (.html):** a single file that opens in any browser, with the copy buttons of each table, figure and report.

A project saved with another version of COMET is opened by recomputing the analyses, so that the results correspond to the installed version.
