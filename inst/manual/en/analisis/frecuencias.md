# Frequencies

The **Frequencies** menu brings together four analyses of categorical variables: the binomial test, the χ² goodness-of-fit test, the χ² test of independence (contingency tables) and the McNemar test for related variables.

Exact tests use the same criterion as the rest of the program: by default, exact *p* if feasible and, otherwise, Monte Carlo, with its confidence interval.

## Binomial test {#binomial}

It tests, in each nominal or ordinal variable, the proportion of **each category against the rest** against a test proportion (0.5 by default), like jamovi.

- **Exact *p*** from the binomial, like R's `binom.test()`; two-sided or one-sided hypothesis.
- **Confidence interval:** Wilson by default, with an average coverage closer to the nominal level; Clopper-Pearson guarantees at least that coverage, but is wider (Brown et al., 2001).
- **Cohen's *h*:** 2·arcsin(√*p*) − 2·arcsin(√*p*~0~), with the CI transformed from that of the proportion.

<!-- comet:opciones binomial -->

<!-- comet:resultado {"analysis": "binomial", "options": {"vars": ["sexo"], "plot": true}} -->

## χ² goodness-of-fit test {#chisq_gof}

It tests whether the frequencies of a variable fit some expected proportions: equal, by default, or custom.

- **Custom proportions:** proportions or weights in the order of the categories, separated by semicolons; they are rescaled to add up to 1 (for example, `1; 2; 1`).
- **Exact multinomial test:** adds up the probabilities of the outcomes no more probable than the observed one (full enumeration, or Monte Carlo if there are too many outcomes). It is advisable with small expected frequencies; the program warns if any is below 5.
- **Cohen's *w*:** with CI from the noncentral χ².
- **Residuals:** standardized, (*O* − *E*)/√*E*, and adjusted standardized ones, which approximately follow a standard normal.

<!-- comet:opciones chisq_gof -->

<!-- comet:resultado {"analysis": "chisq_gof", "options": {"var": "satisfaccion", "plot": true}} -->

## χ² test of independence {#chisq_ind}

Contingency table of two variables (rows and columns), optionally split by a third one (layers), with the tests of independence and the measures of association.

- **Tests:** Pearson's χ² always; Yates' correction (2 × 2), likelihood ratio *G*², Fisher's exact test (with its two-sided *p* and Lancaster's, 1961, mid-*p*), linear-by-linear association (ordinal) and Mantel-Haenszel (with layers), like R's `chisq.test()`, `fisher.test()` and `mantelhaen.test()`.
- **Nominal measures:** Cramér's *V* by default; φ, contingency coefficient and bias-corrected *V* (Bergsma, 2013), which avoids the overestimation with large tables and few cases. CI from the noncentral χ²; their *p* is that of Pearson's χ².
- **Ordinal measures:** gamma, Kendall's tau-b and tau-c and Somers' *d* (in both directions), with asymptotic standard errors like SPSS (Agresti, 2010).
- **Risk (2 × 2):** odds ratio (Woolf CI), relative risk (log CI) and risk difference (Newcombe CI by default, or Wald). The risk is the proportion of the category of interest (columns; by default, the first one) in each row, and the group compared (rows; by default, the first one) against the other; with zero cells, 0.5 is added.

<!-- comet:opciones chisq_ind -->

<!-- comet:resultado {"analysis": "chisq_ind", "options": {"rows": ["grupo"], "cols": ["satisfaccion"], "c_row": true, "c_adj": true, "gamma": true}} -->

## McNemar test {#mcnemar}

It compares proportions in related categorical variables (for example, the same answer at two time points). The test depends on the variables:

| Variables | Test |
|---|---|
| Two dichotomous | McNemar, with the OR of the discordant pairs. |
| Two with the same *k* > 2 categories | Bowker's symmetry. |
| Three or more dichotomous | Cochran's *Q* (with the proportion of the first category of each variable). |

In McNemar, the default test is the **exact mid-*p*** from the binomial of the discordant pairs, the one recommended by Fagerland et al. (2013): the conventional exact test is too conservative and the χ² fails with few discordant pairs. The OR of the discordant pairs has an exact CI.

<!-- comet:opciones mcnemar -->

## References

Agresti, A. (2010). *Analysis of ordinal categorical data* (2nd ed.). Wiley.

Bergsma, W. (2013). A bias-correction for Cramér's *V* and Tschuprow's *T*. *Journal of the Korean Statistical Society, 42*(3), 323–328.

Brown, L. D., Cai, T. T., & DasGupta, A. (2001). Interval estimation for a binomial proportion. *Statistical Science, 16*(2), 101–133.

Cochran, W. G. (1950). The comparison of percentages in matched samples. *Biometrika, 37*(3–4), 256–266.

Cohen, J. (1988). *Statistical power analysis for the behavioral sciences* (2nd ed.). Lawrence Erlbaum.

Fagerland, M. W., Lydersen, S., & Laake, P. (2013). The McNemar test for binary matched-pairs data: Mid-p and asymptotic are better than exact conditional. *BMC Medical Research Methodology, 13*, 91.

Lancaster, H. O. (1961). Significance tests in discrete distributions. *Journal of the American Statistical Association, 56*(294), 223–234.

Newcombe, R. G. (1998). Interval estimation for the difference between independent proportions: Comparison of eleven methods. *Statistics in Medicine, 17*(8), 873–890.
