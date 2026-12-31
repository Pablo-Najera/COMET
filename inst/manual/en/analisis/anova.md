# ANOVA

The **ANOVA** analysis (ANOVA menu) compares means in between-subjects, repeated measures and mixed designs, with or without covariates (ANCOVA). A single analysis covers all designs: the type is inferred from the chosen variables, and the results begin with a line that describes it (for example, "Design: ANOVA AB-CR-RM. A = grupo (2 levels, between-subjects); B = tiempo (3 levels, within-subjects)").

COMET uses a compact design notation: **CR** (completely randomized: independent groups, between-subjects factor) and **RM** (repeated measures: within-subjects factor); in Spanish, CA and MR. Each factor gets a letter: *A-CR* is one between-subjects factor, *A-RM* one within factor and *AB-CR-RM* a mixed design with two factors.

## Variables

- **Dependent variable:** one continuous variable if there are no repeated measures. With repeated measures, one variable for each level of the within factor (or for each combination of levels, if there are several within factors).
- **Between-subjects factors:** nominal or ordinal variables.
- **Within-subjects factors:** written as text, with the name of each factor and its levels in brackets: `tiempo(pre, post, seguimiento)`. With several factors, separated by semicolons: `tiempo(pre, post); tarea(A, B)`. The dependent variables must be in the order in which the last factor changes fastest (pre-A, pre-B, post-A, post-B). If left empty, a factor *Measure* is created with one level per variable. The results include the table matching variables and levels.
- **Covariates:** continuous variables (ANCOVA). They are centered on their mean, as in the afex package.

Cases with any missing value in the variables of the analysis are excluded.

## Computation

- **Model:** multivariate linear model of the repeated measures on the between-subjects design, with sum-to-zero contrasts. The within effects are tested with an orthonormal basis of their contrasts, like `aov()` with `Error()` and the afex package.
- **Sums of squares:** type III by default, like SPSS and `car::Anova()`; type II or I as an option.
- **Sphericity:** Mauchly's test and the Greenhouse-Geisser (by default) and Huynh-Feldt corrections (with Lecoutre's correction, as in R and car).
- **Equality of variances:** Levene's test centered on the median (Brown-Forsythe) or on the mean. With covariates it is computed on the model residuals, since the assumption concerns the error variance; as an option, on the dependent variable.
- **Alternatives** (one between-subjects factor, without covariates): Welch's *F* (by default) and Brown-Forsythe's; Kruskal-Wallis, with ε²; Friedman (one within factor), with Kendall's *W*. The *p* values of Kruskal-Wallis and Friedman are exact or Monte Carlo, as in the other nonparametric tests.
- **Effect sizes:** ω²~p~ by default, less biased than η²~p~ (Olejnik & Algina, 2003). With within-subjects factors, η²~G~ (generalized; Bakeman, 2005) is always given too, and it is the one in the APA report: ω²~p~ and η²~p~ depend on the design and are not comparable with those of between-subjects designs. Also η²~p~, ω² and η². Confidence intervals are obtained by inverting the noncentral *F*; negative ω² values are truncated at 0.
- **Estimated marginal means:** with their standard errors and confidence intervals from the model, like emmeans; with covariates, adjusted to their mean.
- **Post hoc comparisons:** by factor, with Tukey (by default), Bonferroni, Holm, Scheffé, Benjamini-Hochberg, Benjamini-Yekutieli or uncorrected; Games-Howell and Dunn in A-CR; Durbin-Conover in A-RM. Nonparametric comparisons use exact or Monte Carlo *p* values, with the same corrections. The *d* of each comparison is the difference divided by the residual *SD*.
- **Simple effects:** the effect of each factor at each level of the other, in both directions (joint *F* and pairwise comparisons, with Holm by default), and the comparison of the simple effects with each other (differences of differences), like `emmeans::contrast(..., interaction = )`. With three factors, the first two are compared at each level of the third.
- **Error bars with within factors:** by default, within-subjects (Cousineau, 2005; Morey, 2008), which remove individual differences as the ANOVA itself does.

The results have been validated against R's `anova()`, `aov()` with `Error()`, `mauchly.test()`, `TukeyHSD()`, `oneway.test()`, `kruskal.test()` and `friedman.test()` and against the car, afex, emmeans and effectsize packages.

## Options

<!-- comet:opciones anova -->

## Results

### Example: mixed design

Does anxiety change between before, after and follow-up, and differently in each group? With the three measures as the dependent variable, `tiempo(pre, post, seguimiento)` as the within factor, `grupo` as the between-subjects factor and the simple effects of the interaction:

<!-- comet:resultado {"analysis": "anova", "options": {"dv": ["ansiedad_pre", "ansiedad_post", "ansiedad_seguimiento"], "within": "tiempo(pre, post, seguimiento)", "between": ["grupo"], "se_factors": ["tiempo", "grupo"], "plot_means": true, "plot_x": ["tiempo"], "plot_lines": ["grupo"]}} -->

How to read it:

1. **Design:** the first line and the matching table confirm which variable each level is.
2. **Estimated marginal means:** of each factor and of their combinations.
3. **Assumptions:** with a within factor of more than two levels, Mauchly's test; the ANOVA table gives the within effects with the Greenhouse-Geisser correction.
4. **ANOVA:** one row per effect, with its ω²~p~ and confidence interval.
5. **Simple effects:** the effect of time in each group and that of group at each time point, and the comparison of the changes between groups.

## References

Bakeman, R. (2005). Recommended effect size statistics for repeated measures designs. *Behavior Research Methods, 37*(3), 379–384.

Brown, M. B., & Forsythe, A. B. (1974). The small sample behavior of some statistics which test the equality of several means. *Technometrics, 16*(1), 129–132.

Cousineau, D. (2005). Confidence intervals in within-subject designs: A simpler solution to Loftus and Masson's method. *Tutorials in Quantitative Methods for Psychology, 1*(1), 42–45.

Greenhouse, S. W., & Geisser, S. (1959). On methods in the analysis of profile data. *Psychometrika, 24*(2), 95–112.

Lecoutre, B. (1991). A correction for the ε̃ approximate test in repeated measures designs with two or more independent groups. *Journal of Educational Statistics, 16*(4), 371–372.

Morey, R. D. (2008). Confidence intervals from normalized data: A correction to Cousineau (2005). *Tutorials in Quantitative Methods for Psychology, 4*(2), 61–64.

Olejnik, S., & Algina, J. (2003). Generalized eta and omega squared statistics: Measures of effect size for some common research designs. *Psychological Methods, 8*(4), 434–447.

Welch, B. L. (1951). On the comparison of several mean values: An alternative approach. *Biometrika, 38*(3–4), 330–336.
