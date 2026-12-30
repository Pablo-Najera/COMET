# Data

The **Data** tab shows the **data sheet** (one case per row, one variable per column) and, on the right, the **variable panel**, with the information of the selected variable.

![Data sheet with the information of a variable](img/en/hoja.png)

## Importing

The **Open** button of the ribbon (or *Import data…*, in the File menu) reads:

- **CSV, TSV and TXT:** it detects the separator (comma, semicolon or tab), the decimal comma and the encoding (UTF-8 or Latin-1).
- **Excel (.xlsx, .xls):** the first sheet, with the variable names in the first row.
- **SPSS (.sav):** with the variable and value labels and the missing value codes.

Opening other data closes the open analyses; to keep them, save the project first.

## The data sheet

The sheet works like a spreadsheet:

- You type directly in the cells; typing in the first empty column creates a new variable.
- Ranges are selected with the mouse or with Shift and the arrow keys, and they can be copied and pasted from other programs.
- The right mouse button offers to insert or delete cases and variables, and to edit the variable.
- The **New variable** and **New case** buttons of the ribbon add a column or a row.
- The **Labels** button switches between the codes and their value labels (for example, 1 or *Mujer*).

## Information about each variable

When the header of a column is clicked, the variable panel shows, and lets you change:

| Field | Use |
|---|---|
| Name | The name of the variable in COMET and in the R syntax. |
| Name in results | If filled in, it appears in tables, figures and reports instead of the name. |
| Description | Free text; it is shown in the variable list. |
| Measurement level | Continuous, ordinal, nominal or ID. |
| Value labels | Label of each code; their order is the order of the categories. |
| Decimals | It only changes how it looks in the sheet; the full value is kept. |
| Missing values | Codes treated as missing (for example, 9 or 99). |

Below, the panel shows a summary: valid and missing cases, distinct values and data type (numeric or text).

### Measurement level

The measurement level decides which boxes of the analyses a variable can go into and how it is treated:

- **Continuous:** numbers for which it makes sense to compute means (scores, times, ages).
- **Ordinal:** ordered categories (for example, low, medium and high). The order is that of the value labels.
- **Nominal:** categories without order (group, sex).
- **ID:** label of each case; it does not enter the analyses.

When importing, COMET suggests a level: continuous for numeric variables, nominal for text and for SPSS variables with value labels, and ID for text columns without repeated values. It is worth checking it, because Likert-type items, for example, are imported as continuous.

## Computing variables

The **Compute** button opens the Compute window, which creates a variable from a formula in R syntax. Variables are written by their name; missing values are `NA` and categorical variables are used with their codes. For example:

```
(ans1 + ans2 + ans3) / 3
log(tiempo)
ifelse(edad >= 18, 1, 0)
```

The window shows the variables and a list of functions grouped by type (by case, with the whole column, operations, conditions and text); hovering over a function shows what it does and an example. **Scale score** computes the mean or the sum of some items, with a minimum number of valid answers per case.

![Computing a variable](img/en/calcular.png)

Computed variables are **recomputed** when the data they depend on change, and their cells cannot be edited by hand. From the variable panel you can edit the formula or **Convert to fixed values**, which keeps the current values and stops recomputing it.

## Transforming variables

The **Transform** button opens a window with three operations, which can save the result in a new variable or in the same variable:

- **Recode:** rules from old value to new value. The old value can be a value (`3`), a range including its ends (`1:3`, `lo:17`, `18:hi`) or `missing`; an empty new value or `NA` is a missing value. Each case gets the first rule it meets; the remaining values are copied, set to missing or given a fixed value.
- **Reverse items:** each value *x* becomes minimum + maximum − *x*. The minimum and maximum are, by default, those of the value labels or, if there are none, the observed ones.
- **Group into intervals:** creates an ordinal variable (1, 2…) with labels such as "≤ 10", by cut points (each point falls in the lower interval) or in groups of similar size (by quantiles).

Like computed variables, transformed variables are updated when their source variables change.

## Filtering cases

The **Filter** button opens the Filter window, which restricts the analyses to the cases that meet a condition. The condition is built by rows (*is equal to*, *is greater than*, *is one of*, *is missing*…) combined with AND, OR and NOT, or it is written in R syntax (for example, `edad >= 18 & grupo == "Tratamiento"`). The window shows how many cases meet it.

With the filter active, the excluded cases are dimmed in the sheet, the status bar shows how many cases are used and each result reminds it in a note. The filter can be turned off without losing the condition.

![Filtering cases](img/en/filtro.png)

## Splitting the file

The **Split** button repeats the analyses and graphs in each group of one or more nominal or ordinal variables. With two variables, they are repeated in each combination. The results can be ordered in two ways:

- **By group:** all the results of one group, then those of the next.
- **By table:** each table or graph for all the groups, one after another, to compare them.

Cases with no value in those variables are not used. The variables saved by the analyses (residuals, scores…) are computed within each group.

Splitting describes each group separately, but it does not test whether the groups differ. An effect being significant in one group and not in another does not show that it is different: for that, the interaction must be included in the model.

## Weighting cases

The **Weight** button makes each row count as many times as a variable says. It is meant for data that are already grouped. For example, a 2 × 2 table is written with four rows and a column with the counts:

| treatment | improved | n |
|---|---|---|
| A | yes | 30 |
| A | no | 10 |
| B | yes | 18 |
| B | no | 22 |

When weighting by `n`, the analyses use 80 cases. The results are exactly those the 80 cases would give if written one by one.

These are **frequency weights**, so they must be whole numbers. The sampling weights of a survey usually have decimals and need other standard errors; COMET does not accept them and says so. Rows with a weight of 0 or no weight are not used.

## Restructuring: wide and long

The same data can be stored in two ways:

- **Wide:** one row per case and one column per measurement (`pre`, `post`, `followup`). It is the format of paired t tests and repeated measures ANOVA.
- **Long:** one row per measurement, with a column saying which one it is (`time`). It is the format of mixed models.

The **Restructure** button goes from one to the other.

![Restructuring the data](img/en/reestructurar.png)

**From wide to long.** Write the name of the new variable and choose the columns it gathers, in the order of the measurements. Then say what distinguishes them and their levels: `time(pre, post, followup)`. With two factors, separated by a semicolon, the last one changes fastest: `time(pre, post); task(A, B)`. Several variables can be stacked at once, with the same number of columns; if their names follow a pattern (`anx_pre`, `anx_post`, `dep_pre`, `dep_post`), the window offers to separate them. The remaining variables are repeated in all the rows of the case.

**From long to wide.** Choose the variable that identifies each case, the one that distinguishes its rows and the ones spread into columns. The others are kept if they do not change within the case; if they do, they are discarded and the window says so.

Before applying the change you can see the size of the resulting data, its first rows and the warnings. There are two ways to finish:

- **Replace the data:** changes the current data. It can be undone. Open analyses are kept, but they lose the variables that no longer exist.
- **Save as a new project:** saves the result in another file and leaves the data as they are.

Computed variables become fixed values.

## Merging with another file

The **Merge** button adds the data of another file (CSV, Excel, SPSS or a COMET project) to the current data.

- **Add cases:** the rows of the other file are placed below. Variables are matched by name, and those present in only one file are left empty for the cases of the other. A variable can be created with the file each case comes from.
- **Add variables:** the columns of the other file are placed on the right. Cases are matched by one or more variables that identify them (they need not have the same name in both files) or by row order. You choose whether to keep all the current cases, only those in both files or those in either.

In the other file, each identifier can appear only once. In the current data it can be repeated, as in the long format: all the rows of the case receive the same values.

The window shows the result before applying it and warns about what is worth checking: unmatched cases, repeated variables, different labels for the same code or numbers that become text. If a code is a missing value in one file and not in the other, its cells are left empty, so that it is not mistaken for a valid value.
