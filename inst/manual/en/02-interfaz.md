# The interface

Each part of the COMET window has a name, which is the same in the program and throughout this manual. The next two screenshots number them; the tables that go with them say what each part is.

## Analyses and Visualization tabs {#partes-analisis}

![Parts of the window in the Analyses tab](img/en/partes-analisis.png)

| No. | Name | What it is |
|---|---|---|
| 1 | **Top bar** | The dark strip at the top, always visible: the logo, the File menu, the tabs, the manual and the preferences. |
| 2 | **File menu** | Projects (new, open, save and save as), import data, export results (Word, PDF or web page) and *About COMET*. |
| 3 | **Tabs** | *Data*, *Analyses* and *Visualization*. Each tab has its own ribbon. |
| 4 | **Ribbon** | The strip of buttons below the top bar. It changes with the tab. |
| 5 | **Menu** | Ribbon button that opens a list of analyses of the same family (for example, the *T-tests* menu). In the Visualization tab, the menus open plots. |
| 6 | **Coming soon** | Menu in gray with the planned analyses, which will be available in future versions. |
| 7 | **Assistant** | *Which analysis?* (in Analyses) or *Which chart should I use?* (in Visualization): suggests analyses or plots according to the goal and the variables. |
| 8 | **Module** | A part of COMET with its own window and its own manual, separated from the analyses by two lines: **QUALIA**, for qualitative analysis. The button is yellow if the open project uses it. |
| 9 | **Search box** | Finds an analysis or a plot by its name or by related terms. |
| 10 | **Undo, Redo and Save** | They undo or repeat the last thing done in COMET (Ctrl + Z and Ctrl + Y) and save the project (Ctrl + S). To their left, when the QUALIA window is open, is the button that takes you to it. |
| 11 | **Manual** | Opens the window of this manual. The window does not block the program: you can read it while choosing the options, move it by its top bar, resize it by its edges and maximize it by double-clicking the bar. |
| 12 | **Preferences** | General options of the program: language, decimals, fonts, theme, plot style… |
| 13 | **Options panel** | On the left: the open analyses, one below the other, with their options. |
| 14 | **Analysis header** | Title of the analysis in the options panel, with the manual, duplicate and delete buttons. The **active analysis** is the expanded one, marked with a yellow bar. |
| 15 | **Variable list** | To the left of the boxes: the variables in the data (their names; the description, on hover), to move them to the boxes. Those already in a box are shown in gray. |
| 16 | **Variable box** | To the right of the list: where the variables with a given role go (for example, *Dependent variables*). The variables are stacked one below the other and the box grows. |
| 17 | **Section** | Each collapsible block of options of the analysis (*Initial specifications*, *Hypothesis*…). |
| 18 | **Results panel** | On the right: the results of all the open analyses, as a single document. |
| 19 | **Result** | What an analysis produces: its tables, notes, plots and APA report. |
| 20 | **Table** | Each table of the result, with its title, its notes and the *Copy* button. |

Two distinctions worth keeping in mind:

- **Preferences** are the general options of the program (gear icon in the top bar). **Analysis options** are those of each analysis, in the options panel.
- An **analysis** is a procedure in a menu (for example, the *Independent samples t-test*). An **open analysis** is each use of that procedure in the options panel; several of the same type can be open, with different options. In the Visualization tab, the equivalent are the **plots**.

## Data tab {#partes-datos}

![Parts of the window in the Data tab](img/en/partes-datos.png)

| No. | Name | What it is |
|---|---|---|
| 1 | Data **ribbon** | Buttons to open data, add variables and cases, show labels, compute, transform, filter, split, weight, restructure and merge. |
| 2 | **Data sheet** | One case per row and one variable per column. |
| 3 | **Column header** | Name of the variable, with the icon of its measurement level. Clicking it selects the variable. |
| 4 | **Case number** | Row number. |
| 5 | **Variable panel** | Information about the selected variable: name, description, measurement level, labels, missing values… |
| 6 | **Status bar** | Name of the data, number of cases and variables and, if any, the filter, the split and the weights (pressing them opens their window). On the right, the COMET version, which opens *About COMET*. It is visible in all three tabs. |

The *Compute*, *Transform* and *Filter* buttons open **windows** (the Compute window, the Filter window…), which are closed with *OK* or *Cancel*.

## Undo and redo {#deshacer}

**Undo** reverts the last change made in COMET and **Redo** repeats it: cells and variables, cases, filters, analyses added or removed, their order, their options and what is done in the SEM diagram. It keeps up to 100 steps. The history starts again when you open other data or another project, and is lost when COMET is closed. QUALIA has its own history, in its window.

With the cursor in a text box with text in it, Ctrl + Z only undoes what was typed in that box.

| Action | Windows and Linux | Mac |
|---|---|---|
| Undo | Ctrl + Z | ⌘Z |
| Redo | Ctrl + Y | ⇧⌘Z |
| Save project | Ctrl + S | ⌘S |

## The ribbon and the menus

In the Analyses tab, each menu groups a family of analyses: Descriptives, Frequencies, T-tests, ANOVA, Regression, Mixed models, Psychometrics and SEM. A menu with a single analysis (Descriptives, Mixed models or SEM) opens it directly. Planned analyses are in the **Coming soon** menu, in gray: Classification, Clustering, Meta-analysis, IRT, CDM (cognitive diagnosis models), Single case and State-space models.

At the end of the ribbon, after two lines, is **QUALIA**. It is not one more analysis but a **module**: it opens in its own window and has its own manual (see the chapter [QUALIA](#cap-quali)).

The search box finds analyses by their name and by related terms: for example, "Brown-Forsythe" leads to the independent samples t-test and to ANOVA, and "omega" to item and scale analysis and to factor analysis.

## The options panel

When an analysis is chosen in a menu, it opens in the options panel and becomes the active analysis. Clicking the header of another analysis, or its result, makes it the active one. The headers can be dragged to change the order of the analyses, which is also the order of their results.

The «« button in the **Options** header collapses the panel to leave all the space to the results (as in jamovi). A strip remains on the left with the menu icon of each open analysis; hovering over it shows its name. Clicking an icon, or the »» button, expands the panel again (with that analysis open). COMET remembers whether the panel was collapsed.

![Collapsed options panel](img/en/panel-replegado.png)

The analysis options are grouped in **sections**, which appear collapsed except *Variables*. The sections are the same in all analyses, although each one uses only those it needs:

| Section | Content |
|---|---|
| Variables | The variable boxes of the analysis. |
| Initial specifications | Missing values, confidence level, descriptive tables and APA report. |
| Hypothesis | Alternative hypothesis and test values. |
| Assumptions | Assumption checks and alternative tests. |
| Effect sizes | Effect size indices and their confidence intervals. |
| Advanced options | Computation of exact *p* values and other less common options. |
| Plots | Plots of the analysis. |
| Save | Variables that the analysis adds to the data (scores, residuals…). |

Within a section, the options can be in **groups** with a title (for example, *Checks* and *Tests* in Assumptions). Some options only appear when they make sense: the center of Levene's test, for example, is only shown if Levene's test is checked. The **?** icon next to an option explains what it does.

### Choosing the variables

The variables are moved to their boxes in two ways:

- By typing or choosing in the box itself. The variables already chosen remain in the drop-down list, marked: several can be clicked in a row, and clicking a chosen one again removes it.
- With the variable list, to the left of the boxes (as in jamovi and JASP), which lets you select several at once (Ctrl or Cmd and Shift, as in a file explorer; Ctrl + A, all of them) and move them to a box by dragging them or with the arrow next to each box. With a double click, a variable goes to the first box that accepts it.

The list and the boxes have the same width. The options panel opens at about 460 pixels; it can be widened or narrowed by dragging its edge (double click: initial width). If it is made very narrow, the list goes above the boxes.

Each box only accepts variables of certain measurement levels, shown with icons next to its name. If you try to move a variable it does not accept, the list says so.

![Variable list and boxes](img/en/lista-variables.png)

**Groups of items** (subscales, factors of the factor analysis, latent variables of SEM): each group has a name and its items.
- At the top are the **unassigned** items: select them with a click (with Ctrl, several; with Shift, a range) and drag them to a group, or press the ↓ arrow of a group to add the selected ones there.
- You can also drag from the variable list to a group.
- Dropping on **"Drop here to create a new one"** creates a group with the dropped items.
- Between groups, dragging **moves** the items; holding Ctrl when dropping **copies** them (an item can be in several groups). Within a group, Ctrl + click selects several; **Delete** removes them, and so does dragging them to "Unassigned".
- **Group by name** creates a group for each common prefix of the unassigned items (apo1, apo2… → "apo").
- In the variable list, each item shows the letter of its group.

## The results panel

The results of all the open analyses form a single document, in the order of the options panel. In each result:

- **The title** can be changed by clicking right on the name.
- **Copy, duplicate and delete:** with the buttons of the result or with the right mouse button. *Copy* copies a table or a plot with its formatting, ready to paste into a word processor.
- **Collapse:** pressing the header, outside the name, collapses or expands the result, as in the options panel. The arrow on the right does the same. If the result is collapsed, pressing its analysis in the options panel expands both.
- **Software used:** at the end of each analysis, a box with COMET, R and the R packages it was computed with, their version, what each contributes and its citation. COMET exists thanks to those packages: if you publish the results, please cite COMET and the packages. "Copy citations" copies them with their formatting.

When a new analysis or plot is opened, the results panel goes straight to it. When other results change (because they are recomputed), what you are looking at does not move. The results can be exported to Word, PDF or a web page from the File menu (see [Getting started](#cap-primeros-pasos)).

If the data change (a value is corrected, a variable is recomputed or a filter is applied), the affected analyses are computed again. While an analysis is being computed, its result says so and the computation can be canceled.

## Preferences {#preferencias}

The gear icon in the top bar opens the preferences. They are applied at once and remembered between sessions.

| Preference | Effect |
|---|---|
| Program language | Spanish or English. The manual is shown in the program language. |
| Results and plots language | It can be different from the program language. |
| Publication style | APA 7 (default; social sciences and education), AMA 11 (medicine and health sciences) or Chicago author-date (sociology, economics, humanities). It changes the numbers (APA and Chicago drop the leading zero of values that cannot exceed 1, such as *p* or *r*; AMA only in probabilities, and writes *P* in capitals), the tables (AMA and Chicago: "Table 1. Title"), the figures (AMA and Chicago: the title below), the notes and the references (AMA: numbered, Vancouver style; Chicago: author-date). |
| Decimal separator | Point (APA) or comma. |
| Decimal places and decimal places for p-values | Decimals with which the statistics (2 by default) and the *p* values (3 by default) are shown. |
| Theme | Light or dark. In the dark theme, plots are shown on a white background, as they are exported. |
| Program font | IBM Plex Sans, Atkinson Hyperlegible (designed to make reading easier), Source Sans 3 or the system font. |
| Results and plots font | That of the tables, the notes and the plots. The titles of the results and the APA report always use a serif font. |
| Zoom | Size of the whole interface. |
| Show the R syntax of each analysis | Adds to each result the R code that reproduces it. |
| Update results automatically | If turned off, each analysis is computed when *Update* is pressed; useful with large datasets or slow analyses. |
| Plot style | Font size, theme, grid, legend, palette and colors of all plots, with a preview (chapter [Visualization](#cap-visualizacion)). |

![Preferences](img/en/preferencias.png)
