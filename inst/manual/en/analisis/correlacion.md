# Correlation

The **Correlation** analysis (Regression menu) computes the correlation matrix of several variables with Pearson's, Spearman's, Kendall's tau-b and polychoric coefficients (with their tetrachoric, polyserial and biserial variants), partial correlations and the comparison of correlations between groups or within the same sample.

## Variables

- **Variables:** continuous, ordinal (with their codes) or dichotomous nominal.
- **Control for (partial correlations):** variables whose influence is removed from all correlations.
- **Compare correlations across the groups of:** nominal or ordinal variable; it tests whether each Pearson correlation is the same in all groups.

## Computation

- **Pearson:** like R's `cor.test()`, with the *p* from Student's *t*.
- **Spearman and Kendall:** their *p* values are permutation ones (exact with very small samples and, otherwise, Monte Carlo), valid with ties; the asymptotic *p* of `cor.test()` can be added in another column.
- **Confidence intervals:** by Fisher's transformation, with the standard error of each coefficient (Bonett & Wright, 2000): 1/√(*n* − 3) for Pearson, √((1 + *r*²/2)/(*n* − 3)) for Spearman and √(0.437/(*n* − 4)) for Kendall, also subtracting the number of control variables.
- **Partial:** correlation of the residuals of each variable on the control ones (for Spearman, on the ranks); its *p* uses the *t* with *df* = *n* − 2 − *k*. Kendall's is not computed as partial.
- **Polychoric and tetrachoric:** two-step estimation, like `psych::polychoric()`: the thresholds from the marginal proportions and the correlation by maximum likelihood given the thresholds. With a quantitative variable, **polyserial** (with an ordinal one) and **biserial** (with a dichotomous one), with the estimator of Olsson et al. (1982). They have no *p* or CI.
- **Correction for multiple comparisons:** none by default (as in SPSS and jamovi). Benjamini-Hochberg, Benjamini-Yekutieli, Holm or Bonferroni are applied over all the correlations of each coefficient, and the column says so (e.g., "*p* (BH)"); the confidence intervals are not corrected.
- **Comparison of correlations (Pearson):** between independent groups, Fisher's *z* with two groups and χ² of homogeneity with more; in the same sample, Williams' *t* if the two correlations share a variable and Steiger's (1980) *Z* if not, like `psych::r.test()`.
- **Assumptions:** Shapiro-Wilk for each variable and Mardia's multivariate normality (skewness χ² and kurtosis *z*, with the complete cases), like `psych::mardia()`.

## Options

<!-- comet:opciones correlation -->

## Results

### Example

Correlations between the three anxiety measures and age, with Pearson and Spearman and the heatmap:

<!-- comet:resultado {"analysis": "correlation", "options": {"vars": ["ansiedad_pre", "ansiedad_post", "ansiedad_seguimiento", "edad"], "spearman": true, "plot_heatmap": true}} -->

In the APA matrix, the variables are numbered and each cell of the lower triangle gives the coefficient, its *p* and its confidence interval. With *List of pairs*, each correlation is a row.

## References

Benjamini, Y., & Hochberg, Y. (1995). Controlling the false discovery rate: A practical and powerful approach to multiple testing. *Journal of the Royal Statistical Society: Series B, 57*(1), 289–300.

Bonett, D. G., & Wright, T. A. (2000). Sample size requirements for estimating Pearson, Kendall and Spearman correlations. *Psychometrika, 65*(1), 23–28.

Mardia, K. V. (1970). Measures of multivariate skewness and kurtosis with applications. *Biometrika, 57*(3), 519–530.

Olsson, U., Drasgow, F., & Dorans, N. J. (1982). The polyserial correlation coefficient. *Psychometrika, 47*(3), 337–347.

Steiger, J. H. (1980). Tests for comparing elements of a correlation matrix. *Psychological Bulletin, 87*(2), 245–251.
