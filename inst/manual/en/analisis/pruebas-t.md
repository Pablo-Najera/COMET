# T-tests

They compare a mean with a reference value or two means with each other. COMET has three, in the **T-tests** menu:

| Analysis | Question | Nonparametric alternatives |
|---|---|---|
| One-sample t-test | Does the mean differ from a test value? | Wilcoxon signed-rank |
| Independent samples t-test | Do the means of two groups differ? | Mann-Whitney U |
| Paired samples t-test | Do the means of two measures of the same cases differ? | Wilcoxon signed-rank and sign test |

In all three, several variables can be analyzed at once: each variable (or pair of variables) is a row of the tables.

## Variables

- **One sample:** one or more continuous dependent variables.
- **Independent samples:** one or more continuous dependent variables and a nominal or ordinal grouping variable. If the grouping variable has more than two categories, the two to compare are chosen in *Groups to compare*; group 1 is the first in the order of the categories. Cases from other groups or without a group are excluded, with a note.
- **Paired samples:** two lists of continuous variables, *First measure* and *Second measure*, which are paired by order: the first of one list with the first of the other, and so on. Both lists must have the same number of variables.

## Computation

### Tests

- **Student's *t*:** with the pooled variance for independent samples; *df* = *n*~1~ + *n*~2~ − 2.
- **Welch's *t*** (independent samples): it does not assume equal variances; the *df* are computed with the Welch-Satterthwaite approximation and are usually not integers. COMET shows Welch and Student by default, Welch first, because Welch keeps the Type I error rate when the variances and the group sizes differ and hardly loses power when they are equal (Delacre et al., 2017). Choosing between them according to Levene's test is not advisable (Zimmerman, 2004).
- **Wilcoxon signed-rank** (one sample and paired), **Mann-Whitney U** (independent) and **sign test** (paired). For one sample, Wilcoxon tests the differences from the test value. Their *p* is **exact** by default (full permutation distribution) or, if the exact computation is not feasible, **Monte Carlo**, with its confidence interval. Other programs give the normal approximation by default; the option *Also show the asymptotic p (normal approximation)* adds it in another column. The sign test is an exact binomial test on the non-zero differences.

The results have been validated against R's `t.test()`, `wilcox.test()` and `binom.test()`, against the coin package (exact *p* with ties) and against effectsize (effect sizes).

### Assumptions

- **Normality:** Shapiro-Wilk test of each variable (one sample), of each variable in each group (independent) or of the differences (paired).
- **Homogeneity of variances** (independent): Levene's test, centered by default on the median (Brown & Forsythe, 1974), more robust to non-normality than the version centered on the mean (Levene, 1960).

Both tests appear in a single table. Their *p* indicates whether there is evidence against the assumption, not whether the assumption holds: with large samples they detect irrelevant departures and with small samples they miss important ones. The Q-Q plot helps to judge the shape of the distribution.

### Effect sizes

- **Cohen's *d*:** difference of means divided by a standard deviation that depends on the design:
  - One sample: (*M* − test value) / *SD*.
  - Independent with Student's *t*: the pooled *SD*. With Welch's *t*: the square root of the mean of the two variances, which does not assume equal variances.
  - Paired: the mean of the two *SD*s (*d*~av~, by default), comparable with the *d* of a between-groups design and in meta-analyses, or the *SD* of the differences (*d*~z~), which grows with the correlation between the measures (Lakens, 2013).
- **Hedges' *g*** (by default): *d*, which overestimates the effect in small samples, with the exact bias correction, *J*(*df*) = Γ(*df*/2) / (√(*df*/2) · Γ((*df* − 1)/2)), instead of the usual approximation.
- **Rank-biserial correlation** (*r*~rb~), with the nonparametric tests: the proportion of favourable pairs minus that of unfavourable ones (Kerby, 2014). Zero differences are discarded, as in Wilcoxon.

The confidence intervals of *d* and *g* are obtained from the noncentral *t* distribution; that of *d*~av~, by BCa bootstrap with 5000 replicates and a fixed seed (Efron, 1987); that of *r*~rb~, by Fisher's transformation.

### One-sided hypotheses

With a one-sided alternative hypothesis, the *p* values are one-sided and so are the confidence intervals, in line with the hypothesis (one end is infinite), as in R and effectsize. A note says so below the table.

## Options

<!-- comet:opciones ttest_one ttest_ind ttest_paired -->

## Results

### Example: independent samples

Does anxiety after the intervention differ between the control group and the treatment group? With `ansiedad_post` as the dependent variable, `grupo` as the grouping variable and the default options:

<!-- comet:resultado {"analysis": "ttest_ind", "options": {"vars": ["ansiedad_post"], "group": "grupo"}} -->

How to read the tables:

1. **Descriptives by group:** *n*, mean, *SD*, standard error and confidence interval of the mean of each group. The *n*s do not add up to 120 because there are three missing values in `ansiedad_post`.
2. **Assumption checks:** neither Shapiro-Wilk nor Levene give evidence against the assumptions but, as Welch does not need them, the result does not depend on them.
3. **t-test:** each row is a test. The *difference* is the mean of group 1 minus that of group 2, with its standard error and its confidence interval. The *g* of each row uses the standardizer of its test (that is why they may differ slightly).

One way to report it: "Anxiety after the intervention was lower in the treatment group than in the control group, Welch's *t*(104.55) = 2.46, *p* = .015, *g* = 0.45, 95 % CI [0.09, 0.82]". The option *Show the APA report* writes such a paragraph with the references.

### Example: paired samples

Does anxiety change between before and after the intervention? With `ansiedad_pre` as the first measure, `ansiedad_post` as the second, Wilcoxon checked and the means plot with individual lines:

<!-- comet:resultado {"analysis": "ttest_paired", "options": {"vars1": ["ansiedad_pre"], "vars2": ["ansiedad_post"], "wilcoxon": true, "plot_means": true, "plot_lines": true}} -->

The difference is first measure minus second: a positive difference means that anxiety went down. *d*~z~ refers to the variability of the differences, which depends on the correlation between the measures; to compare with independent-groups studies, *d*~av~ is preferable.

## References

Brown, M. B., & Forsythe, A. B. (1974). Robust tests for the equality of variances. *Journal of the American Statistical Association, 69*(346), 364–367.

Delacre, M., Lakens, D., & Leys, C. (2017). Why psychologists should by default use Welch's *t*-test instead of Student's *t*-test. *International Review of Social Psychology, 30*(1), 92–101.

Efron, B. (1987). Better bootstrap confidence intervals. *Journal of the American Statistical Association, 82*(397), 171–185.

Kerby, D. S. (2014). The simple difference formula: An approach to teaching nonparametric correlation. *Comprehensive Psychology, 3*, 11.IT.3.1.

Lakens, D. (2013). Calculating and reporting effect sizes to facilitate cumulative science: A practical primer for *t*-tests and ANOVAs. *Frontiers in Psychology, 4*, 863.

Levene, H. (1960). Robust tests for equality of variances. In I. Olkin (Ed.), *Contributions to probability and statistics* (pp. 278–292). Stanford University Press.

Pratt, J. W. (1959). Remarks on zeros and ties in the Wilcoxon signed rank procedures. *Journal of the American Statistical Association, 54*(287), 655–667.

Zimmerman, D. W. (2004). A note on preliminary tests of equality of variances. *British Journal of Mathematical and Statistical Psychology, 57*(1), 173–181.
