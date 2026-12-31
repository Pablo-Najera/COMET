# MANOVA

The **MANOVA** analysis (ANOVA menu) tests the effect of between-subjects factors on several dependent variables at once, with or without covariates (MANCOVA). If the dependent variables are measured in several within-subjects conditions, it runs the **doubly multivariate MANOVA**, like SPSS's repeated measures one.

It shares with [ANOVA](#cap-anova) the design notation, the estimated marginal means, the multiple comparisons and the plots, which are applied to each dependent variable.

## Variables

- **Dependent variables:** at least two continuous variables. With within factors, one column for each dependent variable and each level: first all those of the first dependent variable, then those of the second, and so on.
- **Within-subjects factors (optional):** as in ANOVA, for example `tiempo(pre, post)`.
- **DV names (with within factors):** the names of the dependent variables, separated by semicolons and in the order of the columns.
- **Between-subjects factors** and **Covariates**, as in ANOVA.

## Computation

- **Model:** the same multivariate linear model as ANOVA, with one hypothesis matrix per effect. In the doubly multivariate design, between-subjects effects use the mean of the cells of each dependent variable and within effects the contrasts of each one.
- **Multivariate tests:** Pillai's trace and Wilks' lambda (by default), Hotelling-Lawley trace and Roy's largest root, with the *F* approximations of R's `summary.manova()`. Pillai's is the most robust to heterogeneity of the covariance matrices (Olson, 1974).
- **Effect sizes:** multivariate ω²~p~ (by default) and η²~p~, from the approximate *F* of each test, with CI from the noncentral *F*. η² overestimates the effect, the more so with more dependent variables and fewer cases; ω² corrects it (Kim & Olejnik, 2005).
- **Assumptions:** Box's *M* (equality of covariance matrices), Levene for each dependent variable (with covariates, for its residuals), multivariate normality of the residuals (Mardia), Shapiro-Wilk for each dependent variable, correlations between the dependent variables and homogeneity of slopes with covariates.
- **Follow-up analyses:** the ANOVA of each dependent variable, with corrected *p* values (Holm by default), and the descriptive discriminant analysis of each effect: eigenvalues, canonical correlations, Bartlett's dimension reduction, standardized and structure coefficients and centroids (Huberty & Morris, 1989).
- **Post hoc comparisons:** multivariate pairwise comparisons (Hotelling's *T*² on the marginal means, with exact *F* and Holm's correction) and, in each dependent variable, the ANOVA comparisons.

## Options

<!-- comet:opciones manova -->

## Results

### Example

Do the groups differ in the three anxiety measures considered together? With the three measures as dependent variables and `grupo` as the between-subjects factor:

<!-- comet:resultado {"analysis": "manova", "options": {"dv": ["ansiedad_pre", "ansiedad_post", "ansiedad_seguimiento"], "between": ["grupo"]}} -->

The multivariate tests are read first; if the effect is clear, the ANOVAs of each dependent variable and the discriminant analysis show in which variables, and in which combination of them, the groups differ.

## References

Box, G. E. P. (1949). A general distribution theory for a class of likelihood criteria. *Biometrika, 36*(3–4), 317–346.

Huberty, C. J., & Morris, J. D. (1989). Multivariate analysis versus multiple univariate analyses. *Psychological Bulletin, 105*(2), 302–308.

Kim, S., & Olejnik, S. (2005). Bias and precision of measures of association for a fixed-effect multivariate analysis of variance model. *Multivariate Behavioral Research, 40*(4), 401–421.

Mardia, K. V. (1970). Measures of multivariate skewness and kurtosis with applications. *Biometrika, 57*(3), 519–530.

Olson, C. L. (1974). Comparative robustness of six tests in multivariate analysis of variance. *Journal of the American Statistical Association, 69*(348), 894–908.

Pillai, K. C. S. (1955). Some new test criteria in multivariate analysis. *The Annals of Mathematical Statistics, 26*(1), 117–121.
