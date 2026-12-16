# Norms

The **Norms** analysis (Psychometrics menu) builds the table of equivalences between the observed raw scores and the derived scores (percentiles, *z*, *T*, IQ, stanines and stens), for scores already computed or for the sum of some items, with one norms table per group if split.

## Variables

- **Scores:** scores already computed (for example, the total of a test).
- **Items:** alternative to the scores; norms are built for the sum of the items and, if subscales are defined, for that of each one. Reversed items are reversed as in [item analysis](#cap-items).
- **Split by:** one norms table for each category.

## Computation

- **Percentile:** percentile rank of the midpoint, 100 (*F*~below~ + *f*/2)/*n*, rounded and limited to 1–99.
- **Linear standard scores:** *z* = (*X* − *M*)/*SD* (with *n* − 1). **Normalized:** *z* = Φ⁻¹(percentile rank/100), with the unrounded rank.
- ***T*** = 50 + 10*z*; **IQ** = 100 + 15*z*; **stanines** = 2*z* + 5, from 1 to 9; **stens** = 2*z* + 5.5, from 1 to 10, rounded.

## Options

<!-- comet:opciones norms -->

## Results

### Example

Norms of the anxiety scale (sum of `ans1`–`ans6`), by sex:

<!-- comet:resultado {"analysis": "norms", "options": {"items": ["ans1", "ans2", "ans3", "ans4", "ans5", "ans6"], "group": ["sexo"]}} -->

Each row is a raw score observed in the normative group, with its derived scores.
