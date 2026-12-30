# Item and scale analysis

The **Item and scale analysis** (Psychometrics menu) brings together item analysis and scale reliability: statistics of each item, statistics of the scale and of each subscale, reliability coefficients, distractor analysis and, in multiple-choice exams, the score corrected for guessing.

## Variables and item types

- **Items:** the variables of the scale.
- **Item type:** polytomous (Likert-type, by default), dichotomous (0 = wrong, 1 = right) or multiple choice with an **answer key** (the correct answer of each item, in order, separated by semicolons).
- **Subscales:** each one with its name and its items. With subscales, what depends on the score (item-rest, *D*, α and ω if deleted) is computed within the subscale of each item, and the scale table gives one row per subscale and the stratified α of the total.
- **Reversed items:** they are reversed as minimum + maximum − response, with the minimum and maximum of the response scale (if left blank, those observed in all the items).

Categorical variables take their numeric codes or, if they have none, their order (1, 2…).

## Computation

- **Difficulty:** proportion correct (*p*), not corrected for guessing; for polytomous items, the mean.
- **Item-rest:** correlation of the item with the sum of the other items of its (sub)scale.
- ***D* index** (Kelley, 1939): proportion correct (or mean) of the 27 % of cases with the highest score minus that of the lowest 27 %. Ties at the boundary enter with a fractional weight, so that the result does not depend on the order of the rows. For polytomous items, it is divided by the range of the response scale.
- **Distractors:** proportion choosing each option in the total and in the extreme groups, and correlation of choosing it with the score on the rest of the items.
- **Cronbach's α** with the covariance matrix and Feldt's (1965) CI, like `psych::alpha()`.
- **ω total** (McDonald, 1999) from a one-factor CFA fitted by maximum likelihood, with unstandardized loadings, like JASP. It refers to the sum of the items as they are, the same score as α (Flora, 2020). As an option, minimum residual with standardized items, like `psych::omega()` and jamovi; if the items have similar standard deviations, the two values barely differ.
- **Ordinal α** (Zumbo et al., 2007): standardized α with the polychoric correlation matrix. It estimates the reliability of the latent variables assumed behind the items, not that of the observed score (Chalmers, 2018).
- **KR-20**, Guttman's (1945) **λ~2~** and **λ~6~** and **split-half** (odd and even), with Spearman-Brown and Guttman (Rulon).
- **Stratified α** (Cronbach et al., 1965), with subscales without shared items.
- **Exam score:** right − wrong/(*k* − 1), with *k* response options; omissions do not subtract. The score is the maximum × the corrected score / number of questions; negative scores are kept.

## Options

<!-- comet:opciones items -->

## Results

### Example

The anxiety scale (`ans1`–`ans6`), with the default options:

<!-- comet:resultado {"analysis": "items", "options": {"items": ["ans1", "ans2", "ans3", "ans4", "ans5", "ans6"]}} -->

The items table gives, for each one, its mean, *SD*, item-rest correlation and α if deleted; an item with a low item-rest correlation, or whose α if deleted exceeds the α of the scale, deserves a review. The scale table gives its descriptives and its reliability.

## References

Chalmers, R. P. (2018). On misconceptions and the limited usefulness of ordinal alpha. *Educational and Psychological Measurement, 78*(6), 1056–1071.

Cronbach, L. J. (1951). Coefficient alpha and the internal structure of tests. *Psychometrika, 16*(3), 297–334.

Cronbach, L. J., Schönemann, P., & McKie, D. (1965). Alpha coefficients for stratified-parallel tests. *Educational and Psychological Measurement, 25*(2), 291–312.

Feldt, L. S. (1965). The approximate sampling distribution of Kuder-Richardson reliability coefficient twenty. *Psychometrika, 30*(3), 357–370.

Flora, D. B. (2020). Your coefficient alpha is probably wrong, but which coefficient omega is right? A tutorial on using R to obtain better reliability estimates. *Advances in Methods and Practices in Psychological Science, 3*(4), 484–501.

Guttman, L. (1945). A basis for analyzing test-retest reliability. *Psychometrika, 10*(4), 255–282.

Kelley, T. L. (1939). The selection of upper and lower groups for the validation of test items. *Journal of Educational Psychology, 30*(1), 17–24.

McDonald, R. P. (1999). *Test theory: A unified treatment*. Lawrence Erlbaum.

Zumbo, B. D., Gadermann, A. M., & Zeisser, C. (2007). Ordinal versions of coefficients alpha and theta for Likert rating scales. *Journal of Modern Applied Statistical Methods, 6*(1), 21–29.
