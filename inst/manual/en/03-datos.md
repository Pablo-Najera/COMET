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
